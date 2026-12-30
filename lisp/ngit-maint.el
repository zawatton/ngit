;;; ngit-maint.el --- packs, pruning, refs and reflogs -*- lexical-binding: t; -*-

;;; Commentary:

;; Repository maintenance shares the object enumerator and pack writer.  A
;; `gc' run keeps its reachability closure alive across repack and prune; the
;; real-repository corpus is large enough that walking it twice is material.

;;; Code:

(defvar ngit--replace-disabled)
(require 'ngit-objects)
(require 'ngit-write)
(require 'ngit-commit)
(require 'ngit-pack nil t)

(declare-function ngit-pack-write "ngit-pack")

(defconst ngit-maint--max-time #x7fffffffffffffff)
(defconst ngit-maint--sys-unlink 87)

(defvar ngit-maint--path-memory nil)
(defvar ngit-maint--stat-memory nil)
(defvar ngit-maint--gc-reachable nil)
(defvar ngit-maint--record-mtimes nil)
(defvar ngit-maint--pack-kept-objects nil)
(defvar ngit-maint--keep-unreachable nil)
(defvar ngit-maint--repack-filter nil)
(defvar ngit-maint--write-pack-bitmap nil)
(defvar ngit-maint--force-repack nil)
(defvar ngit-maint--preserve-repack-midx nil)
(defvar ngit-maint--max-repack-cruft-size nil)
(defvar ngit-maint--defer-pack-retirement nil)
(defvar ngit-maint--repack-produced nil)

(declare-function ngit-multi-pack-index--write-pack-bitmap "ngit-multi-pack-index" (repo index))

(defun ngit-maint--write-repack-bitmap (repo index)
  (require 'ngit-multi-pack-index)
  (ngit-multi-pack-index--write-pack-bitmap repo index))

(defvar ngit-maint--delta-islands nil)

;;;; Files and object listings

(defvar ngit-maint--kept-pack nil
  "Basename of the pack gc --keep-largest-pack leaves as it is.")

(defun ngit-maint--largest-pack (repo)
  "The largest of REPO's packs that is not a cruft pack, or nil."
  (let ((size 0) best)
    (dolist (pack (ngit-repo-packs repo))
      (let* ((base (file-name-sans-extension (aref pack 1)))
             (bytes (file-attribute-size (file-attributes (concat base ".pack")))))
        (when (and bytes (> bytes size) (not (file-exists-p (concat base ".mtimes"))))
          (setq size bytes best pack))))
    best))

(defun ngit-maint--without-pack (pack oids)
  "OIDS without the objects PACK holds."
  (let* ((n (aref pack 2))
         (names (ngit-native-read-bytes (aref pack 1) 1032 (* ngit-hash-raw n)))
         (held (make-hash-table :test 'equal)))
    (dotimes (i n)
      (puthash (ngit-hex (substring names (* i ngit-hash-raw) (* (1+ i) ngit-hash-raw))) t held))
    (seq-remove (lambda (hex) (gethash hex held)) oids)))

(defun ngit-maint--without-protected-packs (repo oids)
  "Return OIDS excluding packs protected from this repack."
  (dolist (pack (ngit-repo-packs repo))
    (let ((base (file-name-sans-extension (aref pack 1))))
      (when (or (equal base ngit-maint--kept-pack)
                (and (not ngit-maint--pack-kept-objects)
                     (file-exists-p (concat base ".keep"))))
        (setq oids (ngit-maint--without-pack pack oids)))))
  oids)

(defun ngit-maint--check-commit-graph-parents (repo)
  "Reject invalid parent positions in REPO's single-file commit-graph."
  (let ((path (expand-file-name "objects/info/commit-graph"
                                (ngit-repo-commondir repo))))
    (when (file-exists-p path)
      (let* ((size (ngit-native-file-size path))
             (data (ngit-native-read-file path size))
             (chunks (and (>= size 8) (aref data 6)))
             (fanout nil) (cdat nil) (i 0))
        (when (and chunks (>= size (+ 8 (* 12 (1+ chunks)) ngit-hash-raw))
                   (equal (substring data 0 4) "CGPH"))
          (while (< i chunks)
            (let* ((at (+ 8 (* 12 i)))
                   (id (substring data at (+ at 4)))
                   (offset (+ (* 4294967296 (ngit--be32 data (+ at 4)))
                               (ngit--be32 data (+ at 8)))))
              (cond ((equal id "OIDF") (setq fanout offset))
                    ((equal id "CDAT") (setq cdat offset)))
              (setq i (1+ i))))
          (when (and fanout cdat (<= (+ fanout 1024) size))
            (let* ((count (ngit--be32 data (+ fanout 1020)))
                   (stride (+ ngit-hash-raw 16))
                   (pos 0))
              (when (<= (+ cdat (* count stride)) size)
                (while (< pos count)
                  (let* ((at (+ cdat (* pos stride)))
                         (p1 (ngit--be32 data (+ at ngit-hash-raw)))
                         (p2 (ngit--be32 data (+ at ngit-hash-raw 4))))
                    (dolist (parent (list p1 p2))
                      (when (and (/= parent #x70000000)
                                 (< parent #x80000000) (>= parent count))
                        (ngit--die-with 128 "fatal: invalid parent position %d" parent)))
                    (setq pos (1+ pos))))))))))))

(defun ngit-maint--filter-repack-oids (repo oids)
  "Apply the supported object filter, retaining explicit index roots."
  (if (equal ngit-maint--repack-filter "blob:none")
      (let ((explicit (make-hash-table :test 'equal)))
        (dolist (hex (ngit-pack-roots repo nil t))
          (puthash hex t explicit))
        (seq-filter
         (lambda (hex)
           (not (and (not (gethash hex explicit))
                     (eq (car (ngit-read-object repo (ngit-unhex hex))) 'blob))))
         oids))
    oids))

(defun ngit-maint--write-c-string (text)
  "Write TEXT as a NUL-terminated native string and return its address."
  (let ((bytes (encode-coding-string text 'utf-8)))
    (unless (and ngit-maint--path-memory
                 (> (aref ngit-maint--path-memory 3) (length bytes)))
      (when ngit-maint--path-memory
        (nl-ffi-memory-release ngit-maint--path-memory))
      (setq ngit-maint--path-memory
            (nl-ffi-memory-allocate (max 4096 (1+ (length bytes))))))
    (let ((addr (nl-ffi-memory-address ngit-maint--path-memory)))
      (ptr-write-bytes addr bytes)
      (ptr-write-u8 addr (length bytes) 0)
      addr)))

(defun ngit-maint--stat (path)
  "Return [MODE SIZE BLOCKS MTIME] from lstat(2), or nil."
  (unless ngit-maint--stat-memory
    (setq ngit-maint--stat-memory (nl-ffi-memory-allocate 256)))
  (let ((sa (nl-ffi-memory-address ngit-maint--stat-memory)))
   (if (ngit-windows-p)
       (let ((info (ngit-win-stat path sa)))
         (when info
           ;; Git for Windows uses logical sizes (NO_ST_BLOCKS_IN_STRUCT_STAT).
           ;; The block slot is unused by the Windows accounting path.
           (vector (aref info 0) (aref info 2) 0 (aref info 3))))
    (and (>= (syscall-direct 6 (ngit-maint--write-c-string path) sa 0 0 0 0) 0)
         (vector (ptr-read-u32 sa 24) (ptr-read-u64 sa 48)
                 (ptr-read-u64 sa 64) (ptr-read-u64 sa 88))))))

(defun ngit-maint--regular-p (stat)
  (= (logand (aref stat 0) #o170000) #o100000))

(defun ngit-maint--loose-path (repo hex)
  (ngit--loose-path repo hex))

(defun ngit-maint--delete-empty-parents (dir stop)
  "Delete empty directories from DIR up to, but excluding, STOP."
  (let ((dir (directory-file-name dir)) (stop (directory-file-name stop)))
    (while (and (string-prefix-p (concat stop "/") dir)
                (file-directory-p dir)
                (null (directory-files dir nil "\\`[^.]\\|\\`\\.[^.]")))
      (ngit-delete-directory dir)
      (setq dir (directory-file-name (file-name-directory dir))))))

(defun ngit-maint--delete-loose (repo hex &optional keep-directory)
  (let ((path (ngit-maint--loose-path repo hex)))
    (when (file-exists-p path)
      (ngit-delete-file path)
      (unless keep-directory
        (ngit-maint--delete-empty-parents
         (file-name-directory path) (ngit--objects-dir repo))))))

(defun ngit-maint--invalidate-packs (repo &optional preserve-midx)
  (setq preserve-midx (or preserve-midx ngit-maint--preserve-repack-midx))
  (aset repo 3 nil)
  (ngit--midx-forget repo)
  (let* ((packdir (expand-file-name "pack" (ngit--objects-dir repo)))
         (midx (expand-file-name "multi-pack-index" packdir)))
    ;; Git keeps the existing MIDX when a repack only adds packs.  Callers
    ;; that remove an indexed pack use the default and discard it.
    (unless preserve-midx
      (when (file-exists-p midx) (ngit-delete-file midx)))
    (when (and (not preserve-midx) (file-directory-p packdir))
      (dolist (path (directory-files packdir t
                                     "\\`multi-pack-index-[0-9a-f]+\\.bitmap\\'"))
        (ngit-delete-file path))))
  (setq ngit--pack-order nil)
  (clrhash ngit-native--sizes)
  (ngit-abbrev-forget))

(defvar ngit--cg)

(defun ngit-maint--invalidate-commit-graphs (repo)
  "Remove optional commit-graph caches before objects can disappear."
  ;; ngit does not rewrite graphs.  Leaving an expired commit in either graph
  ;; format makes native Git's fsck fail after its last object copy is removed.
  (let* ((info (expand-file-name "objects/info" (ngit-repo-commondir repo)))
         (split (expand-file-name "commit-graphs" info)))
    ;; Unpublish the split chain before removing any of its graph files.
    (dolist (path (list (expand-file-name "commit-graph" info)
                        (expand-file-name "commit-graph-chain" split)))
      (when (file-exists-p path) (ngit-delete-file path)))
    (when (file-directory-p split)
      (dolist (path (directory-files split t "\\`graph-[0-9a-f]+\\.graph\\'"))
        (ngit-delete-file path))))
  ;; A walk later in this process must not use the graph it read before.
  (setq ngit--cg nil))

(defun ngit-maint--pack-files (repo)
  "Return existing pack basenames, without extensions."
  (let ((dir (expand-file-name "objects/pack" (ngit-repo-commondir repo))) out)
    (when (file-directory-p dir)
      (dolist (path (directory-files dir t "\\.pack\\'"))
        (push (substring path 0 -5) out)))
    out))

(defun ngit-maint--remove-pack (base)
  ;; A .keep file protects its pack from both repacking and deletion.  The
  ;; writer may still duplicate its reachable objects, which is harmless.
  (unless (or (file-exists-p (concat base ".keep"))
              (equal base ngit-maint--kept-pack))
    ;; The mark goes last: a promisor pack must never be seen unmarked.
    (dolist (ext '(".pack" ".idx" ".rev" ".bitmap" ".mtimes" ".promisor"))
      (let ((path (concat base ext)))
        (when (file-exists-p path) (ngit-delete-file path))))))

(defun ngit-maint--prune-packed-display-path (repo path)
  "Return PATH as Git displays a loose-object path for REPO."
  (let* ((objects (ngit--objects-dir repo))
         (relative (file-relative-name path objects))
         (top (ngit-repo-toplevel repo))
         (common (ngit-repo-commondir repo)))
    (cond
     ((null top) (concat "./objects/" relative))
     ((not (equal (file-truename (ngit-repo-gitdir repo))
                  (file-truename common)))
      path)
     (t (concat (file-relative-name common (file-name-as-directory top))
                "objects/" relative)))))

(defun ngit-maint--prune-packed (repo dry-run &optional known cutoff)
  "Remove loose objects already present in a pack.
KNOWN is a membership table for a pack successfully written by this command.
When CUTOFF is non-nil, remove only objects at or before that mtime."
  (let (dirs)
    (dolist (hex (ngit-pack-loose-oids repo t))
      (let* ((path (ngit-maint--loose-path repo hex))
             (stat (and cutoff (ngit-maint--stat path))))
        (when (and (or (null cutoff) (and stat (<= (aref stat 3) cutoff)))
                   (or (and known (gethash hex known))
                       (ngit--find-packed repo (ngit-unhex hex))))
          (if dry-run
              (ngit--emit "rm -f " (ngit-maint--prune-packed-display-path repo path) "\n")
            ;; The loose listing already supplied PATH.  Unlink directly;
            ;; another process removing it first is harmless (ENOENT).
            (let ((rc (if (ngit-windows-p) -38
                        (syscall-direct ngit-maint--sys-unlink
                                        (ngit-maint--write-c-string path) 0 0 0 0 0))))
              (cond
               ((= rc -38)
                (when (file-exists-p path) (ngit-delete-file path)))
               ((not (or (= rc 0) (= rc -2)))
                (error "ngit: cannot remove %s (errno %d)" path (- rc)))))
            (let ((prefix (substring hex 0 2)))
              (unless (equal prefix (car dirs)) (push prefix dirs)))))))
    (unless dry-run
      ;; Names are sorted, so each touched fanout appears once.  Avoid
      ;; rescanning its shrinking directory after every object deletion.
      (dolist (prefix dirs)
        (ngit-maint--delete-empty-parents
         (concat (ngit--objects-dir repo) prefix) (ngit--objects-dir repo)))
      (ngit-forget-loose-names))))

;;;; Repack

(defun ngit-maint--partial-reachable (repo roots)
  "Return locally knowable reachability from ROOTS in partial clone REPO.
Missing promised commits, trees, and tags have no local outgoing edges."
  (let ((pending (mapcar (lambda (hex) (cons nil hex)) roots))
        (seen (make-hash-table :test 'equal)) out)
    (while pending
      (let* ((edge (pop pending)) (hex (downcase (cdr edge))))
        (unless (gethash hex seen)
          (puthash hex t seen)
          (if (eq (car edge) 'blob)
              (push hex out)
            (let ((obj (condition-case nil
                           (ngit-read-object repo (ngit-unhex hex))
                         (error nil))))
              ;; An absent object in a partial clone is promised.  It has no
              ;; locally inspectable outgoing edges to walk.
              (when obj
                (push hex out)
                (dolist (link (ngit-object-links obj))
                  (push link pending))))))))
    (nreverse out)))

(defun ngit-maint--reachable (repo reflogs)
  (or ngit-maint--gc-reachable
      (setq ngit-maint--gc-reachable
            (if (ngit--partial-p repo)
                (ngit-maint--partial-reachable
                 repo (ngit-pack-roots repo reflogs t))
              (ngit-pack-reachable repo (ngit-pack-roots repo reflogs t))))))

(defun ngit-maint--check-repack-metadata (repo oids &optional on-missing-parent)
  (when (and (ngit-config-bool repo "core.multiPackIndex" t)
             (file-exists-p (expand-file-name "pack/multi-pack-index" (ngit--objects-dir repo)))
             (null (ngit--midx-table repo)))
    (let ((table (ngit--midx-table repo t)))
      (when table
        ;; A bad checksum does not license a writer to discard objects.
        ;; Diagnose missing parent entries before retiring any source pack.
        (let* ((names (aref table 0))
               (packs (seq-filter (lambda (pack)
                                    (member (file-name-nondirectory (aref pack 1)) names))
                                  (ngit-repo-packs repo)))
               (missing (make-hash-table :test 'equal)) bad-parent)
          (dolist (oid oids)
            (let ((bin (ngit-unhex oid)))
              (when (and (not (ngit--midx-find-local-packed repo bin table))
                         (not (ngit--find-loose-path repo oid))
                         (seq-some (lambda (pack) (ngit--pack-find pack bin)) packs))
                (puthash oid t missing))))
          (when (> (hash-table-count missing) 0)
            (dolist (oid oids)
              (when (and (not bad-parent) (not (gethash oid missing))
                         (eq (ngit--object-type repo oid) 'commit))
                (setq bad-parent (seq-find (lambda (parent) (gethash parent missing))
                                          (ngit-commit-parents repo oid)))))
            (when bad-parent
              (dolist (log (ngit-object-log-files repo))
                (when (seq-some
                       (lambda (line)
                         (let ((columns (split-string line " " t)))
                           (or (gethash (car columns) missing)
                               (gethash (cadr columns) missing))))
                       (split-string (ngit--read-file (cdr log)) "\n" t))
                  (ngit-native-write-stderr
                   (format "warning: reflog of '%s' references pruned commits\n" (car log)))))
              (ngit--die "error: Could not read %s\nfatal: revision walk setup failed" bad-parent)))))))
  (ngit-pack--check-selected-graph repo oids on-missing-parent))

(defun ngit-maint--protected-reachable (repo cutoff)
  "Return normal reachability plus recent loose objects and their closure."
  (let ((roots (ngit-pack-roots repo t t)) recent)
    (dolist (hex (ngit-pack-loose-oids repo))
      (let ((stat (ngit-maint--stat (ngit-maint--loose-path repo hex))))
        (when (and stat (> (aref stat 3) cutoff)) (push hex recent))))
    ;; Visit typed ref edges first, so blobs reached there are never inflated
    ;; when the same names also occur among the untyped recent roots.
    (ngit-pack-reachable repo (append roots (nreverse recent)))))

(defun ngit-maint--pack-mtimes (pack)
  "Return PACK's validated mtimes bytes, or nil when it has none."
  (let* ((n (aref pack 2)) (path (aref pack 0))
         (mtimes-path (concat (substring path 0 -5) ".mtimes"))
         (mtimes (and (file-exists-p mtimes-path) (ngit--read-file mtimes-path))))
    (when mtimes
      (let* ((trailer (+ 12 (* 4 n)))
             (pack-stat (ngit-maint--stat path))
             (pack-hash (and pack-stat
                             (ngit-native-read-bytes
                              path (- (aref pack-stat 1) ngit-hash-raw)
                              ngit-hash-raw))))
        (unless (and (= (length mtimes) (+ trailer (* 2 ngit-hash-raw)))
                   (string= (substring mtimes 0 4) "MTME")
                   (= (ngit--be32 mtimes 4) 1)
                   (= (ngit--be32 mtimes 8) (if (= ngit-hash-raw 32) 2 1)))
          (error "fatal: invalid pack mtimes file"))
        (unless (and (string= (substring mtimes trailer (+ trailer ngit-hash-raw)) pack-hash)
                     (string= (substring mtimes (+ trailer ngit-hash-raw))
                              (ngit-native-hash (substring mtimes 0 (+ trailer ngit-hash-raw)))))
          (error "fatal: pack mtimes checksum mismatch"))))
    mtimes))

(defun ngit-maint--include-packed (repo oids cutoff)
  "Protect packed objects newer than CUTOFF and all their dependencies."
  (let ((seen (make-hash-table :test 'equal)) out)
    (dolist (hex oids) (puthash hex t seen) (push hex out))
    (dolist (pack (ngit-repo-packs repo))
      (let* ((n (aref pack 2))
             (path (aref pack 0))
             (mtimes (ngit-maint--pack-mtimes pack))
             (mtime (aref (ngit-maint--stat path) 3))
             (names (ngit-native-read-bytes (aref pack 1) 1032 (* ngit-hash-raw n)))
             (i 0))
        (while (< i n)
          (when (> (if mtimes (ngit--be32 mtimes (+ 12 (* 4 i))) mtime) cutoff)
            (let ((hex (ngit-hex (substring names (* i ngit-hash-raw) (* (1+ i) ngit-hash-raw)))))
              (unless (gethash hex seen)
                (puthash hex t seen)
                (push hex out))))
          (setq i (1+ i)))))
    ;; A retained packed tree or commit can refer to an old loose object;
    ;; protecting only the packed names would lose that dependency.
    (ngit-pack-reachable repo (nreverse out))))

(defun ngit-maint--object-mtimes (repo oids fallback)
  "Return an OID-to-mtime table for OIDS before their source packs change."
  (let ((wanted (make-hash-table :test 'equal))
        (mtimes (make-hash-table :test 'equal)))
    (dolist (hex oids) (puthash hex t wanted))
    (dolist (hex (ngit-pack-loose-oids repo))
      (when (gethash hex wanted)
        (let ((stat (ngit-maint--stat (ngit-maint--loose-path repo hex))))
          (when stat (puthash hex (aref stat 3) mtimes)))))
    (dolist (pack (ngit-repo-packs repo))
      (let* ((n (aref pack 2)) (pack-mtimes (ngit-maint--pack-mtimes pack))
             (pack-mtime (aref (ngit-maint--stat (aref pack 0)) 3))
             (names (ngit-native-read-bytes (aref pack 1) 1032 (* ngit-hash-raw n)))
             (i 0))
        (while (< i n)
          (let* ((hex (ngit-hex (substring names (* i ngit-hash-raw) (* (1+ i) ngit-hash-raw))))
                 (mtime (if pack-mtimes
                            (ngit--be32 pack-mtimes (+ 12 (* 4 i)))
                          pack-mtime)))
            ;; Git also keeps the newest observation when an object occurs in
            ;; more than one input source.
            (when (and (gethash hex wanted)
                       (> mtime (or (gethash hex mtimes) 0)))
              (puthash hex mtime mtimes)))
          (setq i (1+ i)))))
    (dolist (hex oids)
      (unless (gethash hex mtimes) (puthash hex fallback mtimes)))
    mtimes))

(defun ngit-maint--write-pack-mtimes (repo base sha mtimes)
  "Write the MTME sidecar for BASE-SHA using object times from MTIMES."
  (let* ((idx (concat base "-" sha ".idx"))
         (n (ngit--be32 (ngit-native-read-bytes idx 1028 4) 0))
         (names (ngit-native-read-bytes idx 1032 (* ngit-hash-raw n)))
         (parts nil)
         (i 0))
    (while (< i n)
      (let ((hex (ngit-hex (substring names (* i ngit-hash-raw) (* (1+ i) ngit-hash-raw)))))
        (push (ngit--be32-bytes (or (gethash hex mtimes) 0)) parts))
      (setq i (1+ i)))
    (setq parts (nreverse parts))
    (let* ((body (concat "MTME" (ngit--be32-bytes 1)
                         (ngit--be32-bytes (if (= ngit-hash-raw 32) 2 1))
                         (mapconcat #'identity parts "") (ngit-unhex sha)))
           (data (concat body (ngit-native-hash body)))
           (path (concat base "-" sha ".mtimes"))
           (shared (ngit-repo-shared-mode repo))
           (lock (ngit-lock path)))
      (unwind-protect
          (if shared
              (progn
                (ngit-write-file lock data)
                (set-file-modes lock (ngit-native-creation-mode #o444))
                (ngit--adjust-shared-permissions lock shared)
                (ngit-rename-file lock path t))
            (ngit-commit-lock lock data))
        (ngit-unlock lock)))))

(defun ngit-maint--cruft-batches (repo oids max-size)
  "Split OIDS into MAX-SIZE approximate uncompressed object batches."
  (if (or (null max-size) (<= max-size 0))
      (list oids)
    (let ((used 0) (batch nil) out)
      (dolist (hex oids)
        (let ((size (length (cdr (ngit-read-object repo (ngit-unhex hex))))))
          (when (and batch (> (+ used size) max-size))
            (push (nreverse batch) out)
            (setq batch nil used 0))
          (push hex batch)
          (setq used (+ used size))))
      (when batch (push (nreverse batch) out))
      (nreverse out))))

(defvar ngit--rv-repo)
(defvar ngit--commit-table)
(declare-function ngit-commit "ngit-log" (hex))
(declare-function ngit--parse "ngit-log" (c))
(declare-function ngit--sort-by-date "ngit-log" (list))
(declare-function ngit--topo-sort "ngit-log" (list &optional force-graph-order))

(declare-function ngit-pack-planning--reachable "ngit-pack-planning"
                  (repo oids window depth &optional retained))

(defun ngit-maint--island-family-order (entries preferred)
  (let ((bases (make-hash-table :test 'equal))
        (children (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        (ranks (make-hash-table :test 'equal))
        (rank 0))
    (dolist (record entries)
      (when (aref record 10)
        (puthash (ngit-hex (aref record 8)) (ngit-hex (aref record 10)) bases)))
    (dolist (oid (reverse preferred))
      (let ((base (gethash oid bases)))
        (when base (push oid (gethash base children)))))
    (dolist (oid preferred)
      (unless (gethash oid seen)
        (let ((root oid) base)
          (while (setq base (gethash root bases)) (setq root base))
          (let ((queue (list root)))
            (while queue
              (let ((member (pop queue)))
                (puthash member t seen)
                (puthash member rank ranks)
                (setq rank (1+ rank)
                      queue (nconc queue (copy-sequence (gethash member children))))))))))
    ranks))

(defun ngit-maint--tagged-island-ranks (repo oids)
  "Order the entries of a complete source pack for an island-aware walk."
  (when (and ngit-maint--delta-islands (not ngit-maint--force-repack))
    (let ((packs (ngit-repo-packs repo)))
      (when (and (car packs) (not (cdr packs)) (= (aref (car packs) 2) (length oids)))
        (let* ((entries (ngit-pack--scan (aref (car packs) 0)))
               (types (make-hash-table :test 'equal))
               (tags (make-hash-table :test 'equal))
               (ngit--rv-repo repo)
               (ngit--commit-table (make-hash-table :test 'equal))
               commits commit-order staged staged-full trees blobs)
          (let ((full (make-hash-table :test 'equal)))
            (dolist (entry entries)
              (let ((oid (ngit-hex (aref entry 8))))
                (puthash oid (aref entry 6) types)
                (unless (aref entry 10) (puthash oid t full))))
            (dolist (view (ngit-object-worktrees repo))
              (let ((index (aref (ngit-read-index view) 0)))
                (dotimes (i (length index))
                  (let ((oid (ngit-hex (aref (aref index i) 1))))
                    (when (eq (gethash oid types) 'blob)
                      (if (gethash oid full) (push oid staged-full) (push oid staged))))))))
          (when (seq-every-p (lambda (oid) (gethash oid types)) oids)
            (require 'ngit-log)
            (dolist (entry entries)
              (let ((oid (ngit-hex (aref entry 8))))
                (pcase (aref entry 6)
                  ('commit (push (ngit--parse (ngit-commit oid)) commits))
                  ('tag
                   (let ((target (ngit-header (ngit-parse-commit (aref entry 7)) "object")))
                     (push oid (gethash target tags)))))))
            (setq commits (ngit--topo-sort (ngit--sort-by-date (nreverse commits)) t))
            (dolist (commit commits)
              (let ((oid (aref commit 0)))
                (push oid commit-order)
                (dolist (tag (gethash oid tags)) (push tag commit-order))))
            (dolist (oid (ngit-pack-reachable repo (mapcar (lambda (c) (aref c 4)) commits)))
              (pcase (gethash oid types)
                ('tree (push oid trees))
                ('blob (push oid blobs))))
            (ngit-maint--island-family-order
             entries (delete-dups (append (nreverse commit-order) (nreverse staged-full) (nreverse trees)
                                          (nreverse staged) (nreverse blobs) (copy-sequence oids))))))))))

(defun ngit-maint--island-ranks (repo oids)
  "Return ranks for retaining the entries of a complete source pack."
  (when (and ngit-maint--delta-islands (not ngit-maint--force-repack))
    (let ((packs (ngit-repo-packs repo)))
      (when (and (car packs) (not (cdr packs)) (= (aref (car packs) 2) (length oids)))
        (if (seq-some (lambda (ref) (string-prefix-p "refs/tags/" (car ref)))
                      (ngit-list-refs repo))
            (ngit-maint--tagged-island-ranks repo oids)
          (require 'ngit-pack-planning)
          (let ((retained (make-hash-table :test 'equal))
                (ranks (make-hash-table :test 'equal))
                (rank 0))
            (dolist (entry (ngit-pack--scan (aref (car packs) 0)))
              (when-let* ((base (aref entry 10)))
                (puthash (ngit-hex (aref entry 8)) (list (ngit-hex base)) retained)))
            (dolist (oid (car (ngit-pack-planning--reachable repo oids 0 0 retained)))
              (puthash oid rank ranks)
              (setq rank (1+ rank)))
            ranks))))))

(defvar ngit-maint--plan-reachable-deltas nil)

(defun ngit-maint--repack-depth-exceeded-p (repo oids depth)
  "Return whether a selected object has an existing delta deeper than DEPTH."
  (when depth
    (let ((selected (make-hash-table :test 'equal)))
      (dolist (oid oids) (puthash oid t selected))
      (seq-some
       (lambda (pack)
         (seq-some (lambda (entry)
                     (and (> (or (aref entry 9) 0) depth)
                          (gethash (ngit-hex (aref entry 8)) selected)))
                   (ngit-pack--scan (aref pack 0))))
       (ngit-repo-packs repo)))))

(defun ngit-maint--reachable-plan-mode (repo oids all depth)
  (or ngit-maint--plan-reachable-deltas
      (and (ngit-pack-small-store-p repo) (ngit-maint--full-plan-mode repo oids all depth))))

(defun ngit-maint--full-plan-mode (repo oids all depth)
  "Say how a full repack of a small REPO chooses its deltas, or nil."
  (or
      (and all (not ngit-maint--keep-unreachable) (null (ngit--all-packs repo)) 'recompress)
      (when (and all (not ngit-maint--keep-unreachable) (not ngit-maint--repack-filter))
        (cond ((eq ngit-maint--force-repack 'objects) 'recompress)
              ((or (eq ngit-maint--force-repack 'deltas)
                   (ngit-maint--repack-depth-exceeded-p repo oids depth))
               'reuse-full)))))

(declare-function ngit-multi-pack-index--check-pack-bitmap "ngit-multi-pack-index" (repo oids))

(defun ngit-maint--write-reachable-pack (repo oids base window depth)
  "Write OIDS, using path-aware packing when deltas are recomputed."
  (when (and ngit-maint--write-pack-bitmap ngit-maint--repack-filter)
    (require 'ngit-multi-pack-index)
    (condition-case failure
        (ngit-multi-pack-index--check-pack-bitmap repo oids)
      (ngit-fatal
       ;; Keep the staged pack, reverse index and temporary index on bitmap
       ;; failure. Canonical pack names and advertisements remain untouched.
       (let* ((ngit-maint--write-pack-bitmap nil)
              (directory (file-name-directory base))
              (stage (expand-file-name
                      (format ".tmp-%d-%s" (emacs-pid) (file-name-nondirectory base))
                      directory))
              (hash (ngit-maint--write-reachable-pack repo oids stage window depth))
              (index (concat stage "-" hash ".idx")))
         (ngit-pack--write-reverse-index repo index)
         (ngit-rename-file index (ngit-pack--staging-file directory "tmp_idx_") t))
       (signal (car failure) (cdr failure)))))
  (if (not ngit-maint--plan-reachable-deltas)
      (ngit-pack-write repo oids base window depth t)
    (require 'ngit-pack-planning)
    (let* ((plan (ngit-pack-planning--reachable repo oids (or window 10) (or depth 50)))
           (ngit-pack--delta-plan (cdr plan))
           (ngit-pack--plan-offsets t)
           (ngit-pack--no-reuse-objects t)
           (ngit-pack--ordered-reuse
            (when (eq ngit-maint--plan-reachable-deltas 'reuse-full)
              (let ((sources (make-hash-table :test 'equal))
                    full)
                (dolist (oid (car plan))
                  (unless (gethash oid ngit-pack--delta-plan)
                    (when-let* ((entry (ngit--find-packed repo (ngit-unhex oid))))
                      (puthash oid (car entry) sources)
                      (push oid full))))
                (cdr (ngit-pack--plan-ordered-reuse full sources t))))))
      (ngit-pack-write repo (car plan) base window depth t))))

(defun ngit-maint--repack-cruft (repo cutoff quiet window depth &optional max-size all delete)
  "Write reachable and unexpired unreachable objects to separate packs."
  (let* ((reachable-all (ngit-maint--reachable repo t))
         (_ (ngit-maint--check-repack-metadata repo reachable-all))
         (all-oids (ngit-pack-all-oids repo))
         (reachable-set (make-hash-table :test 'equal))
         (reachable (ngit-maint--filter-repack-oids
                     repo (seq-filter (lambda (hex) (member hex reachable-all)) all-oids)))
         (loose-set (make-hash-table :test 'equal))
         (old (ngit-maint--pack-files repo))
         (base (expand-file-name "objects/pack/pack" (ngit-repo-commondir repo)))
         new sha primary)
    (dolist (hex (ngit-pack-loose-oids repo))
      (unless (ngit--find-packed repo (ngit-unhex hex))
        (puthash hex t loose-set)))
    (unless ngit-maint--pack-kept-objects
      (let ((filtered (ngit-maint--without-protected-packs repo reachable)))
        (setq reachable filtered all-oids
              (ngit-maint--without-protected-packs repo all-oids))))
    (unless all
      (setq reachable (seq-filter (lambda (hex) (gethash hex loose-set)) reachable)))
    ;; The cruft pass excludes objects covered by the primary pack. A
    ;; reachable object excluded by the primary filter may still enter cruft.
    (dolist (hex (if ngit-maint--repack-filter reachable reachable-all))
      (puthash hex t reachable-set))
    (let* ((unreachable (seq-filter (lambda (hex) (not (gethash hex reachable-set))) all-oids))
           (mtimes (ngit-maint--object-mtimes repo unreachable (floor (float-time))))
           (cruft (seq-filter (lambda (hex) (> (gethash hex mtimes 0) cutoff)) unreachable))
           (batches (ngit-maint--cruft-batches repo cruft max-size)))
      (when reachable
        (let ((ngit-maint--plan-reachable-deltas (ngit-maint--reachable-plan-mode repo reachable all depth))
              (ngit-pack--entry-ranks (ngit-maint--island-ranks repo reachable))
              (ngit-pack--no-reuse-objects (eq ngit-maint--force-repack 'objects))
              (ngit-pack--no-reuse-deltas (eq ngit-maint--force-repack 'deltas)))
          (setq sha (ngit-maint--write-reachable-pack repo reachable base window depth)))
        (aset repo 3 nil)
        (ngit--midx-forget repo)
        (setq primary sha)
        (push (concat base "-" sha) new)
        (ngit-pack--write-reverse-index repo (concat base "-" sha ".idx"))
        (when ngit-maint--write-pack-bitmap
          (ngit-maint--write-repack-bitmap repo (concat base "-" sha ".idx"))))
      (when (and (> cutoff 0) cruft)
        (ngit-maint--report-graph-fanout repo cruft))
      (dolist (batch batches)
        (when batch
          ;; Cruft packing keeps reusable entries even when the reachable
          ;; pass was told to regenerate compressed objects or deltas.
          (let ((ngit-pack--no-reuse-objects nil)
                (ngit-pack--no-reuse-deltas nil))
            (setq sha (ngit-pack-write repo batch base window depth t)))
          (push (concat base "-" sha) new)
          (ngit-maint--write-pack-mtimes repo base sha mtimes)
          (ngit-pack--write-reverse-index repo (concat base "-" sha ".idx"))
        ))
      (ngit-maint--invalidate-packs repo (not (and delete all)))
      (when ngit-maint--defer-pack-retirement
        (setq ngit-maint--repack-produced (append new ngit-maint--repack-produced)))
      (when (and delete all (not ngit-maint--defer-pack-retirement))
        (dolist (pack old)
          (unless (or (member pack new) (equal pack ngit-maint--kept-pack))
            (ngit-maint--remove-pack pack))))
      (ngit-maint--invalidate-packs repo (not (and delete all)))
      (when (and delete all (not ngit-maint--defer-pack-retirement))
        (ngit-maint--prune-packed repo nil))
      (unless (or quiet reachable) (ngit--emit "Nothing new to pack.\n"))
      (or primary sha))))

(declare-function ngit-commit-graph--failure-staging-closure "ngit-commit-graph"
                  (repo path roots))

(defun ngit-maint--repack-no-cruft (repo cutoff quiet window depth &optional delete)
  "Write unreachable objects from retiring packs loose if newer than CUTOFF."
  (let* ((reachable (ngit-maint--reachable repo t))
         (failure
          (catch 'ngit-maint--unavailable-parent
            (ngit-maint--check-repack-metadata
             repo reachable
             (lambda (path parent)
               (throw 'ngit-maint--unavailable-parent (cons path parent))))
            nil))
         (staging-reachable
          (if failure
              (condition-case nil
                  (ngit-commit-graph--failure-staging-closure
                   repo (car failure) (ngit-pack-roots repo t t))
                (error reachable))
            reachable))
         (retiring (ngit-maint--pack-files repo))
         (live (make-hash-table :test 'equal))
         (explode (make-hash-table :test 'equal))
         survivors)
    (dolist (oid staging-reachable) (puthash oid t live))
    (dolist (pack (ngit--all-packs repo))
      (let ((path (aref pack 0)))
        (if (not (member (file-name-sans-extension path) retiring))
            (push pack survivors)
          (let ((time (time-convert (file-attribute-modification-time
                                     (file-attributes path)) 'integer)))
            (when (> time cutoff)
              (dolist (entry (ngit-pack--idx-info pack))
                (let ((oid (aref entry 3)))
                  (unless (gethash oid live)
                    (puthash oid (max time (gethash oid explode 0)) explode)))))))))
    (maphash
     (lambda (oid time)
       (let ((bin (ngit-unhex oid)))
         (unless (or (ngit--find-loose-path repo oid)
                     (seq-some (lambda (pack) (ngit--pack-find pack bin)) survivors))
           (let ((object (ngit-read-object repo bin)))
             (ngit-write-object repo (symbol-name (car object)) (cdr object) nil t)
             (ngit-native-set-file-times (ngit--loose-path repo oid) time)))))
     explode)
    (when failure
      ;; The writer opens its staging pack before discovering the missing
      ;; commit. The failed walk leaves the unflushed staging file behind.
      (let ((directory (expand-file-name "pack" (ngit--objects-dir repo))))
        (ngit-repo-make-directory repo directory)
        (ngit-pack--staging-file directory "tmp_pack_"))
      (ngit--die "fatal: unable to read %s" (cdr failure)))
    (ngit-maint--repack repo t delete quiet reachable window depth)))

(defun ngit-maint--promisor-pack-p (base)
  (file-exists-p (concat base ".promisor")))

(defun ngit-maint--repack-promisor (repo delete window depth)
  "Combine REPO's promisor packs into one promisor pack.
No object is judged: everything those packs hold is kept, and loose
objects and other packs stay as they are.  A reachability walk would
have to cross objects that were only promised."
  (let ((old (seq-filter #'ngit-maint--promisor-pack-p (ngit-maint--pack-files repo)))
        (base (expand-file-name "objects/pack/pack" (ngit-repo-commondir repo)))
        (sources (make-hash-table :test 'equal)) oids)
    (when old
      (dolist (pack (ngit-repo-packs repo))
        (when (ngit-maint--promisor-pack-p (file-name-sans-extension (aref pack 1)))
          (let ((names (ngit-native-read-bytes (aref pack 1) 1032
                                               (* ngit-hash-raw (aref pack 2)))))
            (dotimes (i (aref pack 2))
              (let ((hex (ngit-hex (substring names (* ngit-hash-raw i) (* ngit-hash-raw (1+ i))))))
                (unless (gethash hex sources)
                  (puthash hex pack sources)
                  (push hex oids)))))))
      (setq oids (nreverse oids))
      (let* ((plan (unless ngit-maint--force-repack
                     (ngit-pack--plan-ordered-reuse oids sources)))
             (ngit-pack--ordered-reuse (cdr plan))
             (sha (ngit-pack-write repo (or (car plan) oids) base window depth t))
             (marker (concat base "-" sha ".promisor")))
        (ngit-pack--write-reverse-index repo (concat base "-" sha ".idx"))
        ;; Mark the new pack before any old one goes away.
        (unless (file-exists-p marker) (ngit-write-file marker ""))
        (ngit-maint--invalidate-packs repo)
        (when ngit-maint--defer-pack-retirement
          (push (concat base "-" sha) ngit-maint--repack-produced))
        (when (and delete (not ngit-maint--defer-pack-retirement))
          (dolist (pack old)
            (unless (string= pack (concat base "-" sha)) (ngit-maint--remove-pack pack)))
          (ngit-maint--invalidate-packs repo))
        sha))))

(defun ngit-maint--repack (repo all delete quiet &optional objects window depth)
  "Perform a supported repack and return its new pack checksum, or nil."
  (let ((ngit-pack--compression-level-override
         (ngit-config-compression-level
          repo "pack.compression"
          (ngit-config-compression-level repo "core.compression" -1)))
        (ngit-pack--no-reuse-objects (eq ngit-maint--force-repack 'objects))
        (ngit-pack--no-reuse-deltas (eq ngit-maint--force-repack 'deltas)))
    (if (ngit--partial-p repo)
        (if all
            (ngit-maint--repack-promisor repo delete window depth)
          ;; Without -a, repack only loose objects reachable from local roots.
          ;; In particular, keep unreachable loose objects and leave existing
          ;; promisor packs alone; --delete can then prune packed duplicates.
          (ngit-maint--repack-full repo nil delete quiet objects window depth))
      (ngit-maint--repack-full repo all delete quiet objects window depth))))

(defun ngit-maint--geometry (packs factor)
  "Return (ROLLUP SURVIVORS) needed to make PACKS grow by FACTOR."
  (let* ((ordered (sort (copy-sequence packs) (lambda (a b) (< (aref a 2) (aref b 2)))))
         (tail ordered) (index 2) (count 0) (sum 0))
    (while (cdr tail)
      (when (< (aref (cadr tail) 2) (* factor (aref (car tail) 2)))
        (setq count index))
      (setq tail (cdr tail) index (1+ index)))
    (setq tail ordered)
    (dotimes (_ count) (setq sum (+ sum (aref (pop tail) 2))))
    (while (and tail (< (aref (car tail) 2) (* sum factor)))
      (setq sum (+ sum (aref (pop tail) 2)) count (1+ count)))
    (list (seq-take ordered count) (nthcdr count ordered))))

(defun ngit-maint--repack-geometric (repo packs factor window depth quiet)
  "Write the geometric rollup and return (NEW-PACK ROLLED-UP-PACKS PREFERRED-PACK)."
  (let* ((eligible (seq-remove
                    (lambda (pack)
                      (let ((base (file-name-sans-extension (aref pack 1))))
                        (or (equal base ngit-maint--kept-pack)
                            (and (not ngit-maint--pack-kept-objects)
                                 (file-exists-p (concat base ".keep"))))))
                    packs))
         (geometry (ngit-maint--geometry eligible factor))
         (rolled (car geometry))
         (kept (cadr geometry))
         (preferred (car (last kept)))
         (oids (ngit-pack-loose-oids repo t)) new)
    (setq oids (seq-remove (lambda (hex) (ngit--find-packed repo (ngit-unhex hex))) oids))
    (dolist (pack rolled)
      (dolist (info (ngit-pack--idx-info pack)) (push (aref info 3) oids)))
    (if oids
        (setq new (ngit-maint--write-repack-pack repo (delete-dups oids) window depth))
      (unless quiet (ngit--emit "Nothing new to pack.\n")))
    (list new (mapcar (lambda (pack) (file-name-sans-extension (aref pack 1))) rolled)
          (and preferred (file-name-nondirectory (aref preferred 0))))))

(defun ngit-maint--write-repack-pack (repo oids window depth)
  (let* ((ngit-pack--compression-level-override
          (ngit-config-compression-level
           repo "pack.compression"
           (ngit-config-compression-level repo "core.compression" -1)))
         (ngit-pack--no-reuse-objects (eq ngit-maint--force-repack 'objects))
         (ngit-pack--no-reuse-deltas (eq ngit-maint--force-repack 'deltas))
         (prefix (expand-file-name "pack/pack" (ngit--objects-dir repo)))
         (base (concat prefix "-" (ngit-pack-write repo oids prefix window depth t))))
    (ngit-pack--write-reverse-index repo (concat base ".idx"))
    (ngit-maint--invalidate-packs repo t)
    base))

(defun ngit-maint--repack-full (repo all delete quiet objects window depth)
  "Repack a repository that holds every object it refers to."
  (let* ((reachable (or objects (ngit-maint--reachable repo t)))
         (_ (ngit-maint--check-repack-metadata repo reachable))
         (oids (if (and objects (not ngit-maint--keep-unreachable))
                   objects
                 (if all
                     (if (and delete ngit-maint--keep-unreachable)
                         (ngit-pack-all-oids repo)
                       reachable)
                 (let ((loose (make-hash-table :test 'equal)) out)
                   (dolist (hex (ngit-pack-loose-oids repo))
                     (unless (ngit--find-packed repo (ngit-unhex hex))
                       (puthash hex t loose)))
                   (dolist (hex reachable)
                     (when (gethash hex loose) (push hex out)))
                   (nreverse out)))))
         (_ (setq oids (ngit-maint--without-protected-packs repo oids)))
         (_ (setq oids (ngit-maint--filter-repack-oids repo oids)))
         ;; Stable object ordering lets an unchanged full set reuse its
         ;; existing pack name across repeated forced repacks.
         (_ (setq oids (sort oids #'string<)))
         (old (ngit-maint--pack-files repo))
         (base (expand-file-name "objects/pack/pack" (ngit-repo-commondir repo)))
         (mtimes (and ngit-maint--record-mtimes
                      (ngit-maint--object-mtimes
                       repo oids ngit-maint--record-mtimes)))
         (ngit-pack--entry-ranks (and all (ngit-maint--island-ranks repo oids)))
         (ngit-maint--plan-reachable-deltas (ngit-maint--reachable-plan-mode repo oids all depth))
         (sha nil))
    (if (null oids)
        (progn
          (unless quiet (ngit--emit "Nothing new to pack.\n"))
          ;; A full deleting repack must also remove an input pack when every
          ;; object in it expired.  There is no replacement pack in this case.
          (when (and delete all (not ngit-maint--defer-pack-retirement))
            (dolist (pack old) (ngit-maint--remove-pack pack))
            (ngit-maint--invalidate-packs repo))
          (when (and delete (not ngit-maint--defer-pack-retirement))
            (ngit-maint--prune-packed repo nil)))
      (ngit-repo-make-directory repo (file-name-directory base))
      (let ((existing
             (seq-find
              (lambda (pack)
                ;; Not one that `maintenance' named loose-NAME.pack.
                (and (string-prefix-p "pack-" (file-name-nondirectory (aref pack 0)))
                     (equal oids
                            (mapcar (lambda (info) (aref info 3))
                                    (ngit-pack--idx-info pack)))))
              (ngit-repo-packs repo))))
        (setq sha
              (if (and existing (not ngit-maint--force-repack) (not ngit-pack--entry-ranks)
                       (not ngit-maint--plan-reachable-deltas))
                  (let ((name (file-name-nondirectory (aref existing 0))))
                    (substring name 5 (- (length name) 5)))
                (ngit-maint--write-reachable-pack repo oids base window depth))))
      (when mtimes (ngit-maint--write-pack-mtimes repo base sha mtimes))
      (ngit-pack--write-reverse-index repo (concat base "-" sha ".idx"))
      (when ngit-maint--write-pack-bitmap
        (ngit-maint--write-repack-bitmap repo (concat base "-" sha ".idx")))
      (ngit-maint--invalidate-packs repo (not delete))
      (when ngit-maint--defer-pack-retirement
        (push (concat base "-" sha) ngit-maint--repack-produced))
      (when (and delete all (not ngit-maint--defer-pack-retirement))
        (let ((new (concat base "-" sha)))
          (dolist (pack old)
            (unless (string= pack new) (ngit-maint--remove-pack pack))))
        (ngit-maint--invalidate-packs repo))
      (when (and delete (not ngit-maint--defer-pack-retirement))
        (ngit-maint--prune-packed
         repo nil (and (consp ngit-object--closure)
                       (eq oids (car ngit-object--closure))
                       (cdr ngit-object--closure)))))
    sha))

(declare-function ngit-multi-pack-index--write-packs "ngit-multi-pack-index"
                  (repo selected stdin-packs bitmap preferred-pack))

(defun ngit-maint--write-filtered-pack (repo old-packs outputs window depth)
  (let (oids)
    (dolist (pack old-packs)
      (let ((base (file-name-sans-extension (aref pack 1))))
        (unless (or (equal base ngit-maint--kept-pack) (file-exists-p (concat base ".keep")))
          (dolist (entry (sort (ngit-pack--idx-info pack)
                               (lambda (a b) (< (aref a 2) (aref b 2)))))
            (push (aref entry 3) oids)))))
    (dolist (output outputs)
      (let ((pack (ngit--open-pack (concat output ".idx"))))
        (setq oids (ngit-maint--without-pack pack oids))))
    (ngit-maint--write-repack-pack repo (delete-dups (nreverse oids)) window depth)))

(declare-function ngit-commit-graph--fanout-diagnostic "ngit-commit-graph" (path))

(defun ngit-maint--report-graph-fanout (repo &optional commits-from)
  (let ((path (expand-file-name "info/commit-graph" (ngit--objects-dir repo))))
    (when (and (file-exists-p path) (ngit-config-bool repo "core.commitgraph" t))
      (require 'ngit-commit-graph)
      (let ((message (ngit-commit-graph--fanout-diagnostic path)))
        (when (and message
                   (or (not commits-from)
                       (seq-some (lambda (oid)
                                   (eq 'commit (car (ngit-read-object repo (ngit-unhex oid)))))
                                 commits-from)))
          (ngit-native-write-stderr message))))))

(defun ngit-maint--repack-server-info (repo duplicate-packs &optional existing written first-midx)
  (require 'ngit-update-server-info)
  (ngit-cmd-update-server-info repo nil existing written t first-midx)
  (when duplicate-packs
    (let* ((info (expand-file-name "info/packs" (ngit--objects-dir repo)))
           (old (ngit-native-read-file info (file-attribute-size (file-attributes info))))
           (lines (delete-dups (split-string old "\n" t)))
           (duplicates (seq-filter (lambda (line) (member line lines))
                                   (mapcar (lambda (name) (concat "P " name))
                                           duplicate-packs))))
      (ngit-write-file info (concat (mapconcat #'identity (append lines duplicates) "\n")
                                    (if lines "\n\n" "\n"))))))

(defun ngit-cmd-repack (repo args)
  (let ((ngit--replace-disabled t) (all nil) (all-mode nil) (delete nil) (quiet nil)
        (no-server-info (not (ngit-config-bool repo "repack.updateServerInfo" t)))
        (window nil) (depth nil) (window-memory nil) (threads nil)
        (max-pack-size nil) (keep-unreachable nil) (pack-kept-objects 'default)
        (force-repack nil)
        (cruft nil) (cruft-expiration nil) (unpack-unreachable nil)
        (keep-pack nil) (filter nil) (geometric nil)
        (write-midx nil) (write-bitmap nil) (delta-islands nil))
    (while args
      (setq args (ngit--short-options args "repack" "aAdflnqkib" "" nil))
      (let ((a (pop args)))
        (cond
         ((member a '("-a" "--all")) (setq all t))
         ((equal a "-A") (setq all t all-mode 'unpack))
         ((member a '("-k" "--keep-unreachable")) (setq keep-unreachable t))
         ((equal a "--no-keep-unreachable") (setq keep-unreachable nil))
         ((equal a "--pack-kept-objects") (setq pack-kept-objects t))
         ((equal a "--no-pack-kept-objects") (setq pack-kept-objects nil))
         ((equal a "--cruft") (setq cruft t))
         ((equal a "--no-cruft") (setq cruft nil))
         ((equal a "-i") (setq delta-islands t))
         ((equal a "--no-delta-islands") (setq delta-islands nil))
         ((equal a "-b") (setq write-bitmap t))
         ((equal a "--write-bitmap-index") (setq write-bitmap t))
         ((equal a "--no-write-bitmap-index") (setq write-bitmap nil))
         ((equal a "--write-midx") (setq write-midx t))
         ((equal a "--no-write-midx") (setq write-midx nil))
         ((string= a "-d") (setq delete t))
         ((member a '("-F" "--no-reuse-object")) (setq force-repack 'objects))
         ((member a '("-f" "--no-reuse-delta"))
          (unless force-repack (setq force-repack 'deltas)))
         ((string= a "-n") (setq no-server-info t))
         ((or (string= a "-q") (string= a "--quiet")) (setq quiet t))
         ((or (string= a "-l") (string= a "--local")) nil)
         ((string-prefix-p "--window=" a) (setq window (string-to-number (substring a 9))))
         ((string-prefix-p "--depth=" a) (setq depth (string-to-number (substring a 8))))
         ((string-prefix-p "--window-memory=" a) (setq window-memory (substring a 16)))
         ((string-prefix-p "--threads=" a) (setq threads (string-to-number (substring a 10))))
         ((string-prefix-p "--max-pack-size=" a) (setq max-pack-size (substring a 16)))
         ((string-prefix-p "--cruft-expiration=" a)
          (setq cruft-expiration (substring a 19)))
         ((string-prefix-p "--unpack-unreachable=" a)
          (setq unpack-unreachable (substring a 21)))
         ((string-prefix-p "--keep-pack=" a) (setq keep-pack (substring a 12)))
         ((string-prefix-p "--filter=" a) (setq filter (substring a 9)))
         ((string-prefix-p "--geometric=" a) (setq geometric (string-to-number (substring a 12))))
         ((member a '("--window" "--depth"))
          (let ((value (or (pop args)
                           (ngit--die-with 129 "error: option '%s' requires a value" a))))
            (if (string= a "--window") (setq window (string-to-number value))
              (setq depth (string-to-number value)))))
         ((member a '("--window-memory" "--threads" "--max-pack-size"
                      "--cruft-expiration" "--unpack-unreachable" "--keep-pack"
                      "--filter" "--geometric"))
          (let ((value (or (pop args)
                           (ngit--die-with 129 "error: option '%s' requires a value" a))))
            (pcase a
              ("--window-memory" (setq window-memory value))
              ("--threads" (setq threads (string-to-number value)))
              ("--max-pack-size" (setq max-pack-size value))
              ("--cruft-expiration" (setq cruft-expiration value))
              ("--unpack-unreachable"
               (setq unpack-unreachable value))
              ("--keep-pack" (setq keep-pack value))
              ("--filter" (setq filter value))
              ("--geometric" (setq geometric (string-to-number value)))))
          nil)
         ((string-prefix-p "-" a)
          (ngit--die-with 129 "error: unsupported repack option %s" a))
         (t (ngit--die-with 129 "usage: git repack [<options>]")))))
    (let ((unpack (or (eq all-mode 'unpack) unpack-unreachable))
          (full (or all cruft)))
      (cond
       ((and unpack keep-unreachable cruft)
        (ngit--die "fatal: options '-A', '-k/--keep-unreachable', and '--cruft' cannot be used together"))
       ((and unpack keep-unreachable)
        (ngit--die "fatal: options '-A' and '-k/--keep-unreachable' cannot be used together"))
       ((and unpack cruft)
        (ngit--die "fatal: options '-A' and '--cruft' cannot be used together"))
       ((and keep-unreachable cruft)
        (ngit--die "fatal: options '-k/--keep-unreachable' and '--cruft' cannot be used together")))
      (when (and filter (not (equal filter "blob:none")))
        (ngit--die "fatal: invalid filter-spec '%s'" filter))
      (when (and write-bitmap (not (or full write-midx)))
        (ngit--die
         "fatal: Incremental repacks are incompatible with bitmap indexes.  Use\n--no-write-bitmap-index or disable the pack.writeBitmaps configuration."))
      ;; Pack preparation follows early option checks and precedes geometry.
      (when (ngit-config-bool repo "core.multiPackIndex" t)
        (ngit--midx-table repo))
      (when (and geometric full)
        (ngit--die "fatal: options '--geometric' and '-A/-a' cannot be used together"))
      (when (and geometric filter)
        (ngit--die "fatal: cannot use --filter with --stdin-packs"))
      (ignore window-memory threads max-pack-size)
      (ngit-ref-check-all repo "fatal: bad object %s")
      (unless geometric (ngit-maint--report-graph-fanout repo))
      (let* ((ngit-maint--gc-reachable nil)
             (ngit-maint--pack-kept-objects
              (if (eq pack-kept-objects 'default)
                  (and write-bitmap (not write-midx))
                pack-kept-objects))
             (ngit-maint--keep-unreachable (and full delete keep-unreachable))
             (ngit-maint--repack-filter filter)
             (ngit-maint--write-pack-bitmap (and write-bitmap (not write-midx)))
             (ngit-maint--force-repack (and (ngit-pack-small-store-p repo) force-repack))
             (ngit-maint--delta-islands delta-islands)
             (ngit-maint--preserve-repack-midx t)
             (ngit-maint--kept-pack
              (and keep-pack
                   (expand-file-name (file-name-sans-extension (file-name-nondirectory keep-pack))
                                     (expand-file-name "pack" (ngit--objects-dir repo)))))
             (old-packs (ngit-repo-packs repo))
             (old-names (mapcar (lambda (pack) (file-name-nondirectory (aref pack 0))) old-packs))
             (write-midx-advertisements
              (when (and write-midx (not no-server-info))
                (let ((packdir (expand-file-name "pack" (ngit--objects-dir repo))))
                  (when (file-directory-p packdir)
                    (mapcar (lambda (name) (concat (substring name 0 -4) ".pack"))
                            (nreverse (directory-files packdir nil "\\.idx\\'" t)))))))
             (prior (ngit--midx-table repo))
             (partial (ngit--partial-p repo))
             (stage-filter (and filter (not partial)))
             (ngit-maint--defer-pack-retirement (or write-midx stage-filter))
             (ngit-maint--repack-produced nil)
             (cutoff (and (or cruft-expiration unpack-unreachable)
                          (ngit-maint--expiry (or cruft-expiration unpack-unreachable)
                                               (floor (float-time)))))
             (geometry (and geometric
                            (ngit-maint--repack-geometric repo old-packs geometric window depth quiet)))
             (sha (unless geometric
                    (cond
                     (partial (ngit-maint--repack repo full delete quiet nil window depth))
                     (cruft (ngit-maint--repack-cruft repo (or cutoff 0) quiet window depth
                                                      ngit-maint--max-repack-cruft-size t delete))
                     ((and all delete unpack (not stage-filter))
                      (ngit-maint--repack-no-cruft repo (or cutoff -1) quiet window depth t))
                     (t (ngit-maint--repack repo all delete quiet nil window depth)))))
             (main (or (car geometry)
                       (and sha (expand-file-name (concat "pack/pack-" sha)
                                                  (ngit--objects-dir repo)))))
             (filtered (and stage-filter
                            (progn
                              (ngit-maint--report-graph-fanout repo)
                              (ngit-maint--write-filtered-pack
                               repo old-packs ngit-maint--repack-produced window depth))))
             (retire
              (when delete
                (cond
                 (geometric (cadr geometry))
                 ((and full ngit-maint--defer-pack-retirement)
                  (let ((bases (mapcar (lambda (pack) (file-name-sans-extension (aref pack 1)))
                                       old-packs)))
                    (if partial (seq-filter #'ngit-maint--promisor-pack-p bases) bases)))))))
        (setq retire
              (seq-remove (lambda (base)
                            (or (member base (list main filtered ngit-maint--kept-pack))
                                (member base ngit-maint--repack-produced)
                                (file-exists-p (concat base ".keep"))))
                          retire))
        (when write-midx
          (let* ((packs (ngit-repo-packs repo))
                 (names (mapcar (lambda (pack) (file-name-nondirectory (aref pack 1)))
                                (seq-remove
                                 (lambda (pack)
                                   (let ((base (file-name-sans-extension (aref pack 1))))
                                     (or (member base retire)
                                         (and (member base (cadr geometry))
                                              (not (equal base (car geometry)))))))
                                 packs)))
                 (preferred (or (nth 2 geometry)
                                (and (or filtered main)
                                     (concat (file-name-nondirectory (or filtered main)) ".pack")))))
            (when names
              (require 'ngit-multi-pack-index)
              (ngit-multi-pack-index--write-packs repo names t write-bitmap preferred))))
        (when retire
          (dolist (base retire) (ngit-maint--remove-pack base))
          (ngit-maint--invalidate-packs repo t))
        (when (and delete (not (and partial full))
                   (or geometric ngit-maint--defer-pack-retirement))
          (ngit-maint--prune-packed repo nil))
        (let ((current (mapcar (lambda (pack) (file-name-nondirectory (aref pack 1)))
                               (ngit-repo-packs repo))))
          (when (and prior (not write-midx)
                     (seq-some (lambda (name) (not (member name current))) (aref prior 0)))
            (let ((ngit-maint--preserve-repack-midx nil)) (ngit-maint--invalidate-packs repo))
            (setq prior nil))
          (unless no-server-info
            (unless stage-filter (ngit-maint--report-graph-fanout repo))
            (ngit-maint--repack-server-info
             repo (cond (write-midx (unless (cadr geometry) write-midx-advertisements))
                        (t
                         (let ((names (if prior (aref prior 0)
                                        (when (file-exists-p
                                               (expand-file-name "pack/multi-pack-index"
                                                                 (ngit--objects-dir repo)))
                                          (require 'ngit-multi-pack-index)
                                          (ngit-multi-pack-index--advertised-packs repo current)))))
                           (mapcar (lambda (name) (concat (substring name 0 -4) ".pack"))
                                   names))))
             (if (and write-midx (cadr geometry))
                 (seq-remove
                  (lambda (name)
                    (seq-some (lambda (base) (equal name (concat (file-name-nondirectory base) ".pack")))
                              (cadr geometry)))
                  old-names)
               old-names)
             (mapcar (lambda (base) (concat (file-name-nondirectory base) ".pack"))
                     (delete-dups (delq nil (append (list main)
                                                   (reverse ngit-maint--repack-produced)
                                                   (list filtered (and write-midx (car geometry)))))))
             (and write-midx (not prior) (not geometric))))))
      0)))

(defun ngit-maint--packable-ref-p (name)
  (and (string-prefix-p "refs/" name)
       (not (string-prefix-p "refs/bisect/" name))
       (not (string-prefix-p "refs/worktree/" name))))

(defun ngit-maint--packed-ref-line (repo ref)
  (let* ((name (nth 0 ref)) (hex (nth 1 ref))
         (obj (ngit-ref-read-object repo hex)))
    (concat hex " " name "\n"
            (if (eq (car obj) 'tag)
                (concat "^" (ngit-peel repo hex nil) "\n")
              ""))))

(defun ngit-maint--pack-refs (repo prune)
  (let* ((common (ngit-repo-commondir repo))
         (path (expand-file-name "packed-refs" common))
         (refs nil) (loose nil))
    (dolist (ref (ngit-list-refs repo))
      (when (and (ngit-maint--packable-ref-p (car ref))
                 (null (nth 2 ref)))
        (let ((file (ngit--ref-file repo (car ref))))
          (cond ((not (file-regular-p file)) (push ref refs))
                ((ngit-object-exists-p repo (ngit-unhex (nth 1 ref)))
                 (push ref refs)
                 (push (cons (car ref) file) loose))
                (t (ngit-native-write-stderr
                    (format "error: %s does not point to a valid object!\n" (car ref))))))))
    ;; A packed entry outlives a loose file that cannot be packed: it may be
    ;; the only good value left.
    (let ((taken (make-hash-table :test 'equal)))
      (dolist (ref refs) (puthash (car ref) t taken))
      (dolist (packed (ngit--packed-refs repo))
        (when (and packed (not (gethash (car packed) taken)))
          (puthash (car packed) t taken)
          (push (list (car packed) (downcase (cdr packed)) nil) refs))))
    (setq refs (sort refs (lambda (a b) (string< (car a) (car b)))))
    (let ((lock (ngit-repo-lock repo path)) input)
      (unwind-protect
          (progn
            (when (ngit-hook-exists-p repo "reference-transaction")
              (setq input (ngit-ref-prepare
                           repo (delq nil
                                      (mapcar (lambda (ref)
                                                (when (assoc (car ref) loose)
                                                  (list nil (cadr ref) (car ref))))
                                              refs)) nil (list lock))))
            (ngit-commit-lock
             lock
             (concat "# pack-refs with: peeled fully-peeled sorted \n"
                     (mapconcat (lambda (ref) (ngit-maint--packed-ref-line repo ref))
                                refs "")))
            (setq lock nil)
            (ngit-ref-finish repo input))
        (when lock (ngit-unlock lock))))
    (when prune
      (dolist (item loose)
        (let ((value (ngit--trim-eol (ngit--read-file (cdr item))))
              (packed (cdr (assoc (car item)
                                  (mapcar (lambda (r) (cons (car r) (cadr r))) refs)))))
          (when (and packed (string= value packed))
            (let ((ref-lock (ngit-lock (cdr item))) input)
              (unwind-protect
                  (progn
                    (setq input (ngit-ref-prepare repo (list (list value nil (car item)))
                                                  nil (list ref-lock)))
                    (ngit-delete-file (cdr item))
                    (ngit-unlock ref-lock)
                    ;; refs/heads and its like stay, as in git.
                    (when (string-match "\\`refs/[^/]+/" (car item))
                      (ngit-maint--delete-empty-parents
                       (file-name-directory (cdr item))
                       (expand-file-name (match-string 0 (car item)) common)))
                    (ngit-ref-finish repo input))
                (ngit-unlock ref-lock)))))))
    (aset repo 4 nil)))

(defun ngit-cmd-pack-refs (repo args)
  (let ((all nil) (prune t))
    (dolist (a args)
      (cond ((string= a "--all") (setq all t))
            ((string= a "--prune") (setq prune t))
            ((string= a "--no-prune") (setq prune nil))
            (t (ngit--die-with 129 "error: unsupported pack-refs option %s" a))))
    (unless all
      (ngit--die-with 129 "error: ngit pack-refs currently requires --all"))
    (ngit-maint--pack-refs repo prune)
    0))

;;;; Expiry dates

(defun ngit-maint--expiry (value now &optional error-description)
  "Parse the expiry date VALUE, using NOW for relative forms."
  (cond
   ((member value '("never" "false")) 0)
   ((member value '("all" "now")) (if (string= value "all") ngit-maint--max-time now))
   ((string-match "\\`@?\\([0-9]+\\)\\'" value)
    (string-to-number (match-string 1 value)))
   ((string-match
     "\\`\\([0-9]+\\)\\.\\(seconds?\\|minutes?\\|hours?\\|days?\\|weeks?\\|months?\\|years?\\)\\.ago\\'"
     value)
    (let* ((n (string-to-number (match-string 1 value)))
           (unit (match-string 2 value))
           (seconds (cond ((string-prefix-p "second" unit) 1)
                          ((string-prefix-p "minute" unit) 60)
                          ((string-prefix-p "hour" unit) 3600)
                          ((string-prefix-p "day" unit) 86400)
                          ((string-prefix-p "week" unit) 604800)
                          ((string-prefix-p "month" unit) 2592000)
                          (t 31536000))))
      (- now (* n seconds))))
   (t
    (condition-case nil
        (string-to-number (car (split-string (ngit--parse-date value) " ")))
      (error (ngit--die "fatal: %s '%s'" (or error-description "invalid expiry date") value))))))

;;;; Reflogs

(defun ngit-maint--log-time (line)
  "Return LINE's reflog timestamp, or zero for a malformed line."
  (let ((tab (string-search "\t" line)) (right nil) (left nil))
    (if (not tab)
        0
      (setq right (1- tab))
      (while (and (>= right 0) (/= (aref line right) ?\s))
        (setq right (1- right)))
      (setq left (1- right))
      (while (and (>= left 0) (/= (aref line left) ?\s))
        (setq left (1- left)))
      (if (< left 0) 0 (string-to-number (substring line (1+ left) right))))))

(defun ngit-maint--log-message (line)
  (let ((tab (string-search "\t" line)))
    (if tab (substring line (1+ tab)) "")))

(defun ngit-maint--commit-name (repo hex)
  (and (ngit-hex-p hex ngit-hash-hex)
       (not (string= hex ngit-hash-null))
       (condition-case nil (ngit-peel repo hex 'commit) (error nil))))

(defun ngit-maint--commit-reachable (repo roots)
  "Return a set of commits reachable from ROOTS."
  (let ((pending nil) (seen (make-hash-table :test 'equal)))
    (dolist (hex roots)
      (let ((commit (ngit-maint--commit-name repo hex)))
        (when commit (push commit pending))))
    (while pending
      (let ((hex (pop pending)))
        (unless (gethash hex seen)
          (puthash hex t seen)
          (dolist (parent (ngit-commit-parents repo hex)) (push parent pending)))))
    seen))

(defun ngit-maint--reflog-reachable (repo name)
  (if (string= name "HEAD")
      (let (roots)
        (dolist (ref (ngit-list-refs repo)) (push (nth 1 ref) roots))
        (let ((head (ngit-resolve-ref repo "HEAD"))) (when head (push head roots)))
        (ngit-maint--commit-reachable repo roots))
    (let ((tip (ngit-resolve-ref repo name)))
      (and tip (ngit-maint--commit-reachable repo (list tip))))))

(defun ngit-maint--line-unreachable-p (repo line reachable always)
  (if always
      t
    (let* ((width ngit-hash-hex)
           (old (and (>= (length line) width) (substring line 0 width)))
           (new (and (>= (length line) (+ 1 (* 2 width)))
                     (substring line (1+ width) (+ 1 (* 2 width)))))
           (oc (and old (ngit-maint--commit-name repo old)))
           (nc (and new (ngit-maint--commit-name repo new))))
      (or (and oc (not (gethash oc reachable)))
          (and nc (not (gethash nc reachable)))))))

(defun ngit-maint--rewrite-old (line old)
  (if (>= (length line) ngit-hash-hex)
      (concat old (substring line ngit-hash-hex))
    line))

(defun ngit-maint--write-log (repo path lines)
  (let ((lock (ngit-repo-lock repo path)))
    (unwind-protect
        (progn
          (ngit-commit-lock lock (mapconcat (lambda (line) (concat line "\n")) lines ""))
          (setq lock nil))
      (when lock (ngit-unlock lock)))))

(defun ngit-maint--expire-log (repo name path total unreachable dry verbose rewrite)
  (let* ((lines (split-string (ngit--read-file path) "\n" t))
         (reachable nil) (reachable-ready nil)
         (previous ngit-hash-null) out changed)
    (dolist (line lines)
      (let* ((stamp (ngit-maint--log-time line))
             (prune (or (< stamp total)
                        (and (< stamp unreachable)
                             (progn
                               (unless reachable-ready
                                 (setq reachable
                                       (ngit-maint--reflog-reachable repo name)
                                       reachable-ready t))
                               (ngit-maint--line-unreachable-p
                                repo line reachable (null reachable)))))))
        (when verbose
          (ngit--emit (cond ((not prune) "keep ") (dry "would prune ") (t "prune "))
                      (ngit-maint--log-message line) "\n"))
        (if prune
            (setq changed t)
          (let ((kept (if rewrite (ngit-maint--rewrite-old line previous) line)))
            (push kept out)
            (when (>= (length kept) (+ 1 (* 2 ngit-hash-hex))) (setq previous (substring kept (1+ ngit-hash-hex) (+ 1 (* 2 ngit-hash-hex)))))))))
    (setq out (nreverse out))
    (when (and changed (not dry)) (ngit-maint--write-log repo path out))
    out))

(defun ngit-maint--reflog-defaults (repo name now explicit-total explicit-unreachable
                                          total unreachable)
  (let ((total (or total
                   (and (not (string= name "refs/stash"))
                        (ngit-maint--expiry
                         (or (ngit-config-get repo "gc.reflogexpire") "90.days.ago") now))
                   0))
        (unreachable (or unreachable
                         (and (not (string= name "refs/stash"))
                              (ngit-maint--expiry
                               (or (ngit-config-get repo "gc.reflogexpireunreachable")
                                   "30.days.ago") now))
                         0)))
    (ignore explicit-total explicit-unreachable)
    (cons total unreachable)))

(defun ngit-maint--select-log (repo spec logs)
  (let* ((name (if (member spec '("@" "HEAD")) "HEAD"
                 (let ((ref (ngit-dwim-ref repo spec))) (and ref (car ref)))))
         (name (or name spec)))
    (assoc name logs)))

(defun ngit-maint--reflog-expire (repo args)
  (let ((all nil) (dry nil) (verbose nil) (rewrite nil)
        (total nil) (unreachable nil) (refs nil) (now (floor (float-time))))
    (while args
      (let ((a (pop args)))
        (cond
         ((string= a "--all") (setq all t))
         ((member a '("-n" "--dry-run")) (setq dry t))
         ((string= a "--verbose") (setq verbose t))
         ((string= a "--rewrite") (setq rewrite t))
         ((string-prefix-p "--expire=" a)
          (setq total (ngit-maint--expiry (substring a 9) now)))
         ((string-prefix-p "--expire-unreachable=" a)
          (setq unreachable (ngit-maint--expiry (substring a 21) now)))
         ((member a '("--expire" "--expire-unreachable"))
          (let ((value (or (pop args)
                           (ngit--die-with 129 "error: option '%s' requires a value" a))))
            (if (string= a "--expire")
                (setq total (ngit-maint--expiry value now))
              (setq unreachable (ngit-maint--expiry value now)))))
         ((string-prefix-p "-" a)
          (ngit--die-with 129 "error: unsupported reflog expire option %s" a))
         (t (push a refs)))))
    (let ((logs (ngit-object-log-files repo)) selected)
      (if all
          (setq selected logs)
        (dolist (spec (nreverse refs))
          (let ((log (ngit-maint--select-log repo spec logs)))
            (if log (push log selected)
              (ngit-native-write-stderr (format "error: %s points nowhere!\n" spec)))))
        (setq selected (nreverse selected)))
      (dolist (log selected)
        (let ((limits (ngit-maint--reflog-defaults
                       repo (car log) now (not (null total)) (not (null unreachable))
                       total unreachable)))
          (ngit-maint--expire-log repo (car log) (cdr log) (car limits) (cdr limits)
                                  dry verbose rewrite))))
    0))

(defun ngit-maint--set-ref-tip (repo name hex)
  (let* ((raw (ngit-read-ref repo name))
         (name (if (and raw (string-prefix-p "ref: " raw)) (substring raw 5) name))
         (path (ngit--ref-file repo name)))
    (ngit-repo-make-directory repo (file-name-directory path))
    ;; Reflog expiry updates its ref directly in the files backend.
    (let ((lock (ngit-repo-lock repo path)))
      (unwind-protect
          (ngit-commit-lock lock (concat hex "\n"))
        (ngit-unlock lock)))
    (aset repo 4 nil)))

(defun ngit-maint--delete-log-spec (repo logs spec dry verbose rewrite update)
  "Delete one reflog SPEC and return zero, or one after a diagnostic."
  (if (not (string-match "\\`\\(.+\\)@{\\([0-9]+\\)}\\'" spec))
      (progn
        (ngit-native-write-stderr (format "error: not a reflog: %s\n" spec))
        1)
    (let* ((base (match-string 1 spec))
           (number (string-to-number (match-string 2 spec)))
           (log (ngit-maint--select-log repo base logs)))
      (if (not log)
          (progn
            (ngit-native-write-stderr (format "error: no reflog for '%s'\n" spec))
            1)
        (let* ((lines (split-string (ngit--read-file (cdr log)) "\n" t))
               (index (- (length lines) 1 number)))
          (if (or (< index 0) (>= index (length lines)))
              (progn
                (ngit-native-write-stderr
                 (format "error: log for '%s' only has %d entries\n"
                         base (length lines)))
                1)
            (let ((i 0) (previous ngit-hash-null) out)
              (dolist (line lines)
                (if (= i index)
                    (when verbose
                      (ngit--emit (if dry "would prune " "prune ")
                                  (ngit-maint--log-message line) "\n"))
                  (let ((kept (if rewrite (ngit-maint--rewrite-old line previous) line)))
                    (push kept out)
                    (when (>= (length kept) (+ 1 (* 2 ngit-hash-hex)))
                      (setq previous (substring kept (1+ ngit-hash-hex) (+ 1 (* 2 ngit-hash-hex)))))))
                (setq i (1+ i)))
              (setq out (nreverse out))
              (unless dry
                (ngit-maint--write-log repo (cdr log) out)
                (when (and update (= index (1- (length lines))) out)
                  (ngit-maint--set-ref-tip
                   repo (car log) (substring (car (last out)) (1+ ngit-hash-hex)
                                   (+ 1 (* 2 ngit-hash-hex))))))
              0)))))))

(defun ngit-maint--reflog-delete (repo args)
  (let ((dry nil) (verbose nil) (rewrite nil) (update nil) specs)
    (dolist (a args)
      (cond ((member a '("-n" "--dry-run")) (setq dry t))
            ((string= a "--verbose") (setq verbose t))
            ((string= a "--rewrite") (setq rewrite t))
            ((string= a "--updateref") (setq update t))
            ((string-prefix-p "-" a)
             (ngit--die-with 129 "error: unsupported reflog delete option %s" a))
            (t (push a specs))))
    (if (null specs)
        (progn
          (ngit-native-write-stderr "error: no reflog specified to delete\n")
          1)
      (let ((logs (ngit-object-log-files repo)) (status 0))
        (dolist (spec (nreverse specs))
          (setq status
                (logior status (ngit-maint--delete-log-spec
                                repo logs spec dry verbose rewrite update))))
        status))))

(declare-function ngit-reflog-show "ngit-reflog-show" (repo args))

(declare-function ngit-reflog-command "ngit-reflog-show" (repo sub args))

(defun ngit-cmd-reflog (repo args)
  (let ((sub (car args)))
    (cond ((equal sub "expire") (ngit-maint--reflog-expire repo (cdr args)))
          ((equal sub "delete") (ngit-maint--reflog-delete repo (cdr args)))
          ((member sub '("list" "exists"))
           (require 'ngit-reflog-show)
           (ngit-reflog-command repo sub (cdr args)))
          (t
           (require 'ngit-reflog-show)
           (ngit-reflog-show repo (if (equal sub "show") (cdr args) args))))))

;;;; Prune

(defun ngit-maint--prune (repo cutoff dry verbose &optional extra-roots reachable)
  ;; Prune is local-only: a missing promised object is not itself a candidate
  ;; for deletion, and local loose objects can still be checked against roots.
  (let ((loose (ngit-pack-loose-oids repo)))
    ;; A recent unreachable object protects the objects reachable from it.
    (unless reachable
      (let ((roots (append extra-roots (ngit-pack-roots repo t t))) recent)
        (dolist (hex loose)
          (let ((stat (ngit-maint--stat (ngit-maint--loose-path repo hex))))
            (when (and stat (> (aref stat 3) cutoff)) (push hex recent))))
        (when (and recent (null extra-roots))
          (ngit-maint--report-graph-fanout repo recent))
        (setq reachable
              (if (ngit--partial-p repo)
                  (ngit-maint--partial-reachable repo (append roots (nreverse recent)))
                (ngit-pack-reachable repo (append roots (nreverse recent)))))))
    (let* ((cached (and (consp ngit-object--closure)
                        (eq reachable (car ngit-object--closure))
                        (cdr ngit-object--closure)))
           (seen (or cached (make-hash-table :test 'equal))))
      ;; The closure is immutable and belongs to this exact list.  gc has
      ;; already walked it; copying every name again can dominate pruning.
      (unless cached (dolist (hex reachable) (puthash hex t seen)))
      (dolist (hex loose)
        (let* ((path (ngit-maint--loose-path repo hex))
               (stat (ngit-maint--stat path)))
          (when (and stat (<= (aref stat 3) cutoff) (not (gethash hex seen)))
            (when (or dry verbose)
              (let ((type (condition-case nil
                              (symbol-name (car (ngit-read-object repo (ngit-unhex hex))))
                            (error "unknown"))))
                (ngit--emit hex " " type "\n")))
            (unless dry (ngit-maint--delete-loose repo hex))))))
    (ngit-maint--prune-packed repo dry)
    (unless dry (ngit-forget-loose-names))))

(defconst ngit-prune--usage
  (concat "usage: git prune [-n] [-v] [--progress] [--expire <time>] [--] [<head>...]\n\n"
          "    -n, --[no-]dry-run    do not remove, show only\n"
          "    -v, --[no-]verbose    report pruned objects\n"
          "    --[no-]progress       show progress\n"
          "    --[no-]expire <expiry-date>\n"
          "                          expire objects older than <time>\n"
          "    --[no-]exclude-promisor-objects\n"
          "                          limit traversal to objects outside promisor packfiles\n\n"))

(defun ngit-cmd-prune (repo args)
  (when (member "-h" args)
    (ngit--emit ngit-prune--usage)
    (ngit--die-with 129 ""))
  (let ((ngit--replace-disabled t) (dry nil) (verbose nil) (cutoff ngit-maint--max-time)
        (now (floor (float-time))) roots)
    (while args
      (setq args (ngit--short-options args "prune" "nv" "" nil))
      (let ((a (pop args)))
        (cond ((member a '("-n" "--dry-run")) (setq dry t))
              ((member a '("-v" "--verbose")) (setq verbose t))
              ((string-prefix-p "--expire=" a)
               (setq cutoff (ngit-maint--expiry (substring a 9) now "malformed expiration date")))
              ((string= a "--expire")
               (setq cutoff (ngit-maint--expiry
                             (or (pop args)
                                 (ngit--die-with 129 "error: option 'expire' requires a value"))
                             now "malformed expiration date")))
              ((member a '("--progress" "--no-progress")) nil)
              ((string-prefix-p "-" a)
               (ngit--die-with 129 "error: unsupported prune option %s" a))
              (t (push (ngit-rev-parse repo a) roots)))))
    (when roots (ngit-maint--report-graph-fanout repo))
    (ngit-ref-check-all repo "fatal: unable to parse object: %s")
    (let ((ngit-maint--gc-reachable nil))
      (ngit-maint--prune repo cutoff dry verbose (nreverse roots)))
    0))

;;;; count-objects

(defun ngit-maint--pack-garbage (repo)
  "Return (COUNT . SIZE) of loose and pack-directory garbage."
  (let* ((objects (ngit--objects-dir repo))
         (dir (expand-file-name "pack" objects))
         (bases (make-hash-table :test 'equal)) files count size)
    (dolist (sub (directory-files objects nil nil t))
      (let ((subdir (concat objects sub)))
        (when (and (ngit-hex-p sub 2) (file-directory-p subdir))
          (dolist (name (directory-files subdir nil nil t))
            (unless (member name '("." ".."))
              (let* ((path (expand-file-name name subdir))
                     (stat (ngit-maint--stat path)))
                (unless (and (ngit-hex-p name (- ngit-hash-hex 2)) stat
                             (ngit-maint--regular-p stat))
                  (ngit-native-write-stderr
                   (format "warning: garbage found: %s\n"
                           (ngit-maint--prune-packed-display-path repo path)))
                  (setq count (1+ (or count 0))
                        size (+ (or size 0) (if stat (aref stat 1) 0))))))))))
    (when (file-directory-p dir)
      (dolist (path (directory-files dir t nil t))
        (unless (member (file-name-nondirectory path) '("." ".."))
          (push path files))
        (let ((ext (file-name-extension path t)))
          (when (member ext '(".pack" ".idx"))
            (let ((base (substring path 0 (- (length ext)))))
              (puthash base (cons ext (gethash base bases)) bases)))))
      (dolist (path files)
        (let* ((ext (file-name-extension path t))
               (base (if ext (substring path 0 (- (length ext))) path))
               (both (gethash base bases))
               (name (file-name-nondirectory path))
               (pack-file (member ext '(".pack" ".idx" ".rev" ".bitmap" ".mtimes" ".keep" ".promisor")))
               (paired (and (member ".pack" both) (member ".idx" both))))
          (unless (or (and paired pack-file)
                      (string= name "multi-pack-index")
                      (and (string-prefix-p "multi-pack-index-" name)
                           (member ext '(".bitmap" ".rev")))
                      (string= name "packs"))
            (let ((stat (ngit-maint--stat path))
                  (reason (cond ((equal ext ".pack") "no corresponding .idx")
                                ((equal ext ".idx") "no corresponding .pack")
                                (pack-file "no corresponding .idx or .pack")
                                (t "garbage found"))))
              (ngit-native-write-stderr
               (format "warning: %s: %s\n" reason
                       (ngit-maint--prune-packed-display-path repo path)))
              (setq count (1+ (or count 0))
                    size (+ (or size 0) (if stat (aref stat 1) 0))))))))
    (cons (or count 0) (or size 0))))

(defun ngit-cmd-count-objects (repo args)
  (let ((verbose nil))
    (dolist (a args)
      (cond ((or (string= a "-v") (string= a "--verbose")) (setq verbose t))
            (t (ngit--die-with 129 "error: unsupported count-objects option %s" a))))
    (let ((loose 0) (loose-size 0) (packable 0) (packed 0) (pack-size 0)
          (packs (ngit-repo-packs repo)))
      (dolist (hex (ngit-pack-loose-oids repo))
        (let ((stat (ngit-maint--stat (ngit-maint--loose-path repo hex))))
          (when (and stat (ngit-maint--regular-p stat))
            (setq loose (1+ loose)
                  loose-size (+ loose-size (if (ngit-windows-p) (aref stat 1)
                                            (* 512 (aref stat 2)))))
            (when (ngit--find-packed repo (ngit-unhex hex))
              (setq packable (1+ packable))))))
      (dolist (pack packs)
        (let ((pack-stat (ngit-maint--stat (aref pack 0)))
              (idx-stat (ngit-maint--stat (aref pack 1))))
          (setq packed (+ packed (aref pack 2))
                pack-size (+ pack-size (if pack-stat (aref pack-stat 1) 0)
                             (if idx-stat (aref idx-stat 1) 0)))))
      (if verbose
          (let ((garbage (ngit-maint--pack-garbage repo)))
            (ngit--emit "count: " (number-to-string loose) "\n"
                        "size: " (number-to-string (/ loose-size 1024)) "\n"
                        "in-pack: " (number-to-string packed) "\n"
                        "packs: " (number-to-string (length packs)) "\n"
                        "size-pack: " (number-to-string (/ pack-size 1024)) "\n"
                        "prune-packable: " (number-to-string packable) "\n"
                        "garbage: " (number-to-string (car garbage)) "\n"
                        "size-garbage: " (number-to-string (/ (cdr garbage) 1024)) "\n"))
        (ngit--emit (number-to-string loose) " objects, "
                    (number-to-string (/ loose-size 1024)) " kilobytes\n")))
    0))

;;;; gc

(defconst ngit-maint--gc-usage
  (concat "usage: git gc [<options>]\n\n"
          "    -q, --[no-]quiet      suppress progress reporting\n"
          "    --[no-]prune[=<date>] prune unreferenced objects\n"
          "    --[no-]cruft          pack unreferenced objects separately\n"
          "    --max-cruft-size <n>  with --cruft, limit the size of new cruft packs\n"
          "    --[no-]aggressive     be more thorough (increased runtime)\n"
          "    --[no-]auto           enable auto-gc mode\n"
          "    --[no-]detach         perform garbage collection in the background\n"
          "    --[no-]force          force running gc even if there may be another gc running\n"
          "    --[no-]keep-largest-pack\n"
          "                          repack all other packs except the largest pack\n")
  "Git's usage text for invalid gc arguments.")

(defun ngit-maint--auto-pack-refs-p (repo)
  "Apply the files backend's packed-size versus loose-ref threshold."
  (let* ((path (expand-file-name "packed-refs" (ngit-repo-commondir repo)))
         (size (if (file-exists-p path) (ngit-native-file-size path) 0))
         (number (/ size 100)) (power 0) (count 0))
    (while (> number 1) (setq number (ash number -1) power (1+ power)))
    (dolist (ref (ngit-list-refs repo))
      (when (and (null (nth 2 ref)) (ngit-maint--packable-ref-p (car ref))
                 (file-regular-p (ngit--ref-file repo (car ref))))
        (setq count (1+ count))))
    (>= count (max 16 (* 5 power)))))

(defvar ngit-maint--after-refetch nil
  "Whether auto GC is being run after a fetch without negotiation.")

(defun ngit-maint-after-refetch (repo quiet)
  "Consolidate the pack written by a refetch when auto maintenance permits."
  (when (and (ngit-config-bool repo "maintenance.auto" t)
             (ngit-config-bool repo "maintenance.gc.enabled" t))
    (let ((ngit-maint--after-refetch t))
      (ngit-cmd-gc repo (if (or quiet (ngit-config-bool repo "gc.autodetach" t))
                            '("--auto" "--quiet")
                          '("--auto"))))))

(defun ngit-maint--auto-needed (repo)
  "Return `packs', `loose' or nil using git gc's automatic thresholds."
  (let* ((auto (ngit-config-int repo "gc.auto" 6700))
         (pack-limit (ngit-config-int repo "gc.autopacklimit" 50))
         (count-packs (and (> auto 0) (> pack-limit 0))))
    (when (and count-packs ngit-maint--after-refetch) (setq pack-limit 1))
    (when (> auto 0)
      (cond
       ((and count-packs
             (if ngit-maint--after-refetch
                 (ngit-repo-packs repo)
               (> (length (ngit-repo-packs repo)) pack-limit)))
        'packs)
       (t
        (let* ((dir (expand-file-name "objects/17" (ngit-repo-commondir repo)))
               (limit (/ (+ auto 255) 256)) (count 0))
          (when (file-directory-p dir)
            (dolist (name (directory-files dir nil nil t))
              (when (ngit-hex-p name (- ngit-hash-hex 2)) (setq count (1+ count)))))
          (and (> count limit) 'loose)))))))

(defun ngit-maint--parse-cruft-size (value &optional warn)
  "Parse Git's non-negative integer size VALUE for cruft pack limits."
  (unless (string-match "\\`\\([0-9]+\\)\\([kKmMgG]?\\)\\'" value)
    (ngit--die-with
     129 "error: option `max-cruft-size' expects a non-negative integer value with an optional k/m/g suffix"))
  (let* ((number (string-to-number (match-string 1 value)))
         (suffix (downcase (match-string 2 value)))
         (factor (pcase suffix ("k" 1024) ("m" (* 1024 1024))
                         ("g" (* 1024 1024 1024)) (_ 1)))
         (size (* number factor)))
    (if (< size (* 1024 1024))
        (progn
          (when warn
            (ngit-native-write-stderr "warning: minimum pack size limit is 1 MiB\n"))
          (* 1024 1024))
      size)))

(defun ngit-maint--gc-repack (repo prune cutoff now cruft quiet aggressive max-cruft-size)
  (let* ((ngit-maint--max-repack-cruft-size max-cruft-size)
         (ngit-maint--plan-reachable-deltas (and aggressive (ngit-pack-small-store-p repo)))
         (options (append
                   '("-d" "-l") (and quiet '("-q"))
                   (and aggressive
                        (list "-f"
                              (concat "--depth=" (or (ngit-config-get repo "gc.aggressivedepth") "50"))
                              (concat "--window=" (or (ngit-config-get repo "gc.aggressivewindow") "250"))))
                   (cond ((>= cutoff now) '("-a"))
                         (cruft (append '("--cruft")
                                        (unless (equal prune "never")
                                          (list (concat "--cruft-expiration=" prune)))))
                         (t (append '("-A")
                                    (unless (equal prune "never")
                                      (list (concat "--unpack-unreachable=" prune))))))
                   (and ngit-maint--kept-pack
                        (list (concat "--keep-pack="
                                      (file-name-nondirectory ngit-maint--kept-pack) ".pack"))))))
    (condition-case failure
        (ngit-cmd-repack repo options)
      (ngit-fatal (ngit--die "%s\nfatal: failed to run repack" (cadr failure))))))

(defun ngit-cmd-gc (repo args)
  (let ((auto nil) (quiet nil) (prune nil) (keep-largest nil) (cruft nil)
        (cruft-set nil) (max-cruft-size nil) (now (floor (float-time))) aggressive)
    (dolist (a args)
      (cond ((string= a "--auto") (setq auto t))
            ((member a '("-q" "--quiet")) (setq quiet t))
            ((string= a "--prune") (setq prune "2.weeks.ago"))
            ((string-prefix-p "--prune=" a) (setq prune (substring a 8)))
            ((string= a "--no-prune") (setq prune "never"))
            ((string= a "--no-quiet") (setq quiet nil))
            ((string= a "--no-auto") (setq auto nil))
            ((string= a "--cruft") (setq cruft t cruft-set t))
            ((string= a "--no-cruft") (setq cruft nil cruft-set t))
            ((string= a "--keep-largest-pack") (setq keep-largest t))
            ((string= a "--no-keep-largest-pack") (setq keep-largest nil))
            ;; These choose how objects are stored and whether --auto goes
            ;; to the background, not which objects there are.
            ((equal a "--aggressive") (setq aggressive t))
            ((equal a "--no-aggressive") (setq aggressive nil))
            ((member a '("--detach" "--no-detach" "--force" "--no-force")))
            ((string= a "--no-max-cruft-size") (setq max-cruft-size nil))
            ((string= a "--max-cruft-size")
             (unless args
               (ngit--die-with 129 "error: option `max-cruft-size' requires a value"))
             (setq max-cruft-size (ngit-maint--parse-cruft-size (pop args) t)))
            ((string-prefix-p "--max-cruft-size=" a)
             (setq max-cruft-size (ngit-maint--parse-cruft-size (substring a 17) t)))
            (t (ngit--die-with 129 ngit-maint--gc-usage))))
    (let ((need (and auto (or ngit-maint--after-refetch (not (ngit--partial-p repo)))
                     (ngit-maint--auto-needed repo))))
      ;; Automatic collection is optional; a partial clone skips it.
      (unless (and auto (or (null need)
                            (/= 0 (ngit-hook-run repo "pre-auto-gc"))))
        (when (and auto (not quiet))
          (ngit-native-write-stderr
           (concat "Auto packing the repository "
                   (if (ngit-config-bool repo "gc.autodetach" t) "in background " "")
                   "for optimum performance.\nSee \"git help gc\" for manual housekeeping.\n")))
        (setq cruft (if cruft-set cruft (ngit-config-bool repo "gc.cruftPacks" t)))
        (setq prune (or prune
                        (ngit-config-get repo (if cruft "gc.cruftExpire" "gc.pruneExpire"))
                        "2.weeks.ago"))
        (setq max-cruft-size
              (or max-cruft-size
                  (and cruft (< (ngit-maint--expiry prune now) now)
                       (let ((value (ngit-config-get repo "gc.maxCruftSize")))
                         (and value (ngit-maint--parse-cruft-size value t))))))
        (setq ngit-maint--kept-pack
              (let ((pack (and keep-largest (ngit-maint--largest-pack repo))))
                (and pack (file-name-sans-extension (aref pack 1)))))
        (let ((pack-refs (ngit-config-get repo "gc.packrefs")))
          (when (and (or (not auto) (ngit-maint--auto-pack-refs-p repo))
                     (cond ((null pack-refs) t)
                           ((equal pack-refs "notbare") (ngit-repo-toplevel repo))
                           (t (ngit-config-bool repo "gc.packrefs" t))))
            (condition-case failure
                (ngit-maint--pack-refs repo t)
              (ngit-fatal (ngit--die "%s\nfatal: failed to run pack-refs" (cadr failure)))))
          (ngit-maint--report-graph-fanout repo)
          (condition-case failure
              (ngit-maint--reflog-expire repo '("--all"))
            (ngit-fatal (ngit--die "%s\nfatal: failed to run reflog" (cadr failure))))
          (ngit-ref-check-all repo "fatal: bad object %s\nfatal: failed to run repack")
          ;; Replacements must not hide the objects they stand in for.
          (let ((ngit--replace-disabled t) (cutoff (ngit-maint--expiry prune now)))
            (cond
             ((ngit--partial-p repo)
              (ngit-maint--repack repo t t quiet)
              (ngit-maint--repack-server-info repo nil))
             ((not auto)
              (ngit-maint--gc-repack repo prune cutoff now cruft quiet aggressive max-cruft-size)
              (ngit-maint--prune repo cutoff nil nil))
             (t
              (let* ((incremental (eq need 'loose))
                     (protected (if incremental (ngit-maint--reachable repo t)
                                  (ngit-maint--protected-reachable repo cutoff)))
                     (ngit-maint--gc-reachable
                      (if (and (not incremental) (< cutoff now))
                          (ngit-maint--include-packed repo protected cutoff)
                        protected))
                     (ngit-maint--record-mtimes nil))
                (ngit-maint--repack repo (not incremental) t quiet ngit-maint--gc-reachable)
                (ngit-maint--prune repo cutoff nil nil nil ngit-maint--gc-reachable)
                (ngit-maint--repack-server-info repo nil)))))
          (when (ngit-rerere-enabled-p repo)
            (require 'ngit-rerere)
            (ngit-rerere-gc repo))
          (when (and auto (eq (ngit-maint--auto-needed repo) 'loose))
            (ngit-native-write-stderr
             "warning: There are too many unreachable loose objects; run 'git prune' to remove them.\n"))
          (when (and (ngit-config-bool repo "gc.writecommitgraph" t)
                     (not (ngit-replace-any-p repo)))
            (require 'ngit-commit-graph)
            (ngit-cmd-commit-graph repo '("write" "--reachable")))
          )))
    0))

(provide 'ngit-maint)

;;; ngit-maint.el ends here
