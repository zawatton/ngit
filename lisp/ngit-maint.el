;;; ngit-maint.el --- packs, pruning, refs and reflogs -*- lexical-binding: t; -*-

;;; Commentary:

;; Repository maintenance shares the object enumerator and pack writer.  A
;; `gc' run keeps its reachability closure alive across repack and prune; the
;; real-repository corpus is large enough that walking it twice is material.

;;; Code:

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
  (unless (or (string-prefix-p "loose-" (file-name-nondirectory base))
              (file-exists-p (concat base ".keep"))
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

(defun ngit-maint--repack-cruft (repo cutoff quiet window depth &optional max-size all delete)
  "Write reachable and unexpired unreachable objects to separate packs."
  (let* ((reachable-all (ngit-maint--reachable repo t))
         (all-oids (ngit-maint--filter-repack-oids repo (ngit-pack-all-oids repo)))
         (reachable-set (make-hash-table :test 'equal))
         (reachable (seq-filter (lambda (hex) (member hex reachable-all)) all-oids))
         (loose-set (make-hash-table :test 'equal))
         (old (ngit-maint--pack-files repo))
         (base (expand-file-name "objects/pack/pack" (ngit-repo-commondir repo)))
         new sha)
    (dolist (hex reachable-all) (puthash hex t reachable-set))
    (dolist (hex (ngit-pack-loose-oids repo))
      (unless (ngit--find-packed repo (ngit-unhex hex))
        (puthash hex t loose-set)))
    (unless ngit-maint--pack-kept-objects
      (let ((filtered (ngit-maint--without-protected-packs repo reachable)))
        (setq reachable filtered all-oids
              (ngit-maint--without-protected-packs repo all-oids))))
    (unless all
      (setq reachable (seq-filter (lambda (hex) (gethash hex loose-set)) reachable)))
    (let* ((unreachable (seq-filter (lambda (hex) (not (gethash hex reachable-set))) all-oids))
           (mtimes (ngit-maint--object-mtimes repo unreachable (floor (float-time))))
           (cruft (seq-filter (lambda (hex) (> (gethash hex mtimes 0) cutoff)) unreachable))
           (batches (ngit-maint--cruft-batches repo cruft max-size)))
      (when reachable
        (let ((ngit-pack--no-reuse-objects ngit-maint--force-repack))
          (setq sha (ngit-pack-write repo reachable base window depth t)))
        (aset repo 3 nil)
        (ngit--midx-forget repo)
        (push (concat base "-" sha) new)
        (ngit-pack--write-reverse-index repo (concat base "-" sha ".idx"))
        (when ngit-maint--write-pack-bitmap
          (ngit-write-file (concat base "-" sha ".bitmap") "" nil nil #o444))
        (when ngit-maint--repack-filter
          (ngit-write-file (concat base "-" sha ".promisor") "" nil nil #o444)))
      (dolist (batch batches)
        (when batch
          (let ((ngit-pack--no-reuse-objects ngit-maint--force-repack))
            (setq sha (ngit-pack-write repo batch base window depth t)))
          (push (concat base "-" sha) new)
          (ngit-maint--write-pack-mtimes repo base sha mtimes)
          (ngit-pack--write-reverse-index repo (concat base "-" sha ".idx"))
        ))
      (ngit-maint--invalidate-packs repo (not (and delete all)))
      (when (and delete all)
        (dolist (pack old)
          (unless (or (member pack new) (equal pack ngit-maint--kept-pack))
            (ngit-maint--remove-pack pack))))
      (ngit-maint--invalidate-packs repo (not (and delete all)))
      (when (and delete all) (ngit-maint--prune-packed repo nil))
      (unless (or quiet reachable cruft) (ngit--emit "Nothing new to pack.\n"))
      sha)))

(defun ngit-maint--repack-no-cruft (repo cutoff quiet window depth &optional delete)
  "Pack reachable objects and leave recent unreachable objects loose."
  (let* ((reachable (ngit-maint--reachable repo t))
         (all (ngit-pack-all-oids repo))
         (seen (make-hash-table :test 'equal))
         (now (floor (float-time))))
    (dolist (hex reachable) (puthash hex t seen))
    (let* ((unreachable (seq-filter (lambda (hex) (not (gethash hex seen))) all))
           (mtimes (ngit-maint--object-mtimes repo unreachable now))
           (recent (seq-filter (lambda (hex) (> (gethash hex mtimes 0) cutoff)) unreachable))
           (objects (mapcar (lambda (hex)
                              (cons hex (ngit-read-object repo (ngit-unhex hex))))
                            recent)))
      (ngit-maint--repack repo t delete quiet reachable window depth)
      (dolist (item objects)
        (let ((hex (car item)) (object (cdr item)))
          (unless (ngit-object-exists-p repo (ngit-unhex hex))
            (ngit-write-object repo (symbol-name (car object)) (cdr object))))))))

(defun ngit-maint--promisor-pack-p (base)
  (file-exists-p (concat base ".promisor")))

(defun ngit-maint--repack-promisor (repo delete window depth)
  "Combine REPO's promisor packs into one promisor pack.
No object is judged: everything those packs hold is kept, and loose
objects and other packs stay as they are.  A reachability walk would
have to cross objects that were only promised."
  (let ((old (seq-filter #'ngit-maint--promisor-pack-p (ngit-maint--pack-files repo)))
        (base (expand-file-name "objects/pack/pack" (ngit-repo-commondir repo)))
        (seen (make-hash-table :test 'equal)) oids)
    (when (cdr old)
      (dolist (pack (ngit-repo-packs repo))
        (when (ngit-maint--promisor-pack-p (file-name-sans-extension (aref pack 1)))
          (let ((names (ngit-native-read-bytes (aref pack 1) 1032
                                               (* ngit-hash-raw (aref pack 2)))))
            (dotimes (i (aref pack 2))
              (let ((hex (ngit-hex (substring names (* ngit-hash-raw i) (* ngit-hash-raw (1+ i))))))
                (unless (gethash hex seen)
                  (puthash hex t seen)
                  (push hex oids)))))))
      (let ((sha (ngit-pack-write repo (nreverse oids) base window depth)))
        ;; Mark the new pack before any old one goes away.
        (ngit-write-file (concat base "-" sha ".promisor") "")
        (ngit-maint--invalidate-packs repo)
        (when delete
          (dolist (pack old)
            (unless (string= pack (concat base "-" sha)) (ngit-maint--remove-pack pack)))
          (ngit-maint--invalidate-packs repo))
        sha))))

(defun ngit-maint--repack (repo all delete quiet &optional objects window depth)
  "Perform a supported repack and return its new pack checksum, or nil."
  (let ((ngit-pack--compression-level-override
         (if ngit-maint--force-repack
             1
           (ngit-config-compression-level
            repo "pack.compression"
            (ngit-config-compression-level repo "core.compression" -1))))
        (ngit-pack--no-reuse-objects ngit-maint--force-repack))
    (if (ngit--partial-p repo)
        (if all
            (ngit-maint--repack-promisor repo delete window depth)
          ;; Without -a, repack only loose objects reachable from local roots.
          ;; In particular, keep unreachable loose objects and leave existing
          ;; promisor packs alone; --delete can then prune packed duplicates.
          (ngit-maint--repack-full repo nil delete quiet objects window depth))
      (ngit-maint--repack-full repo all delete quiet objects window depth))))

(defun ngit-maint--repack-geometric (repo factor window depth)
  "Repack the smallest geometric prefix of REPO packs using FACTOR."
  (let* ((packs (ngit-repo-packs repo))
         (sizes (sort (mapcar (lambda (pack)
                                (cons (ngit-native-file-size (aref pack 0)) pack))
                              packs)
                      (lambda (a b) (< (car a) (car b)))))
         (selected nil) (total 0) oids)
    (while (and sizes
                (or (= total 0) (<= (caar sizes) (* factor total))))
      (push (cdar sizes) selected)
      (setq total (+ total (caar sizes)) sizes (cdr sizes)))
    (when (> (length selected) 1)
      (dolist (pack selected)
        (dolist (info (ngit-pack--idx-info pack))
          (push (aref info 3) oids)))
      ;; A normal repack also consumes reachable loose objects.  The
      ;; geometric fallback combines selected packs directly, so add those
      ;; loose roots to the replacement pack here.
      (let ((roots (make-hash-table :test 'equal)))
        (dolist (hex (ngit-maint--reachable repo t)) (puthash hex t roots))
        (dolist (hex (ngit-pack-loose-oids repo))
          (when (gethash hex roots) (push hex oids))))
      (let* ((base (expand-file-name "pack/pack" (ngit--objects-dir repo)))
             (sha (ngit-pack-write repo oids base window depth t))
             (idx (concat base "-" sha ".idx")))
        (ngit-pack--write-reverse-index repo idx)
        (ngit-maint--invalidate-packs repo t)))))

(defun ngit-maint--repack-full (repo all delete quiet objects window depth)
  "Repack a repository that holds every object it refers to."
  (let* ((head (and (not all) (not objects) (not ngit-maint--repack-filter)
                    (ngit-resolve-ref repo "HEAD")))
         (reachable (or objects
                        (if (or all ngit-maint--repack-filter)
                            (ngit-maint--reachable repo t)
                          (and head (ngit-pack-reachable repo (list head))))))
         (oids (if (and objects (not ngit-maint--keep-unreachable))
                   objects
                 (if all
                   (if ngit-maint--keep-unreachable
                       (ngit-pack-all-oids repo)
                     (if ngit-maint--kept-pack
                         (ngit-pack-all-oids repo)
                       reachable))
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
         (sha nil))
    (if (null oids)
        (progn
          (unless quiet (ngit--emit "Nothing new to pack.\n"))
          ;; A full deleting repack must also remove an input pack when every
          ;; object in it expired.  There is no replacement pack in this case.
          (when (and delete all)
            (dolist (pack old) (ngit-maint--remove-pack pack))
            (ngit-maint--invalidate-packs repo))
          (when delete (ngit-maint--prune-packed repo nil)))
      (ngit-repo-make-directory repo (file-name-directory base))
      (let ((existing
             (seq-find
              (lambda (pack)
                (equal oids
                       (mapcar (lambda (info) (aref info 3))
                               (ngit-pack--idx-info pack))))
              (ngit-repo-packs repo))))
        (setq sha
              (if (and existing (not ngit-maint--force-repack))
                  (let ((name (file-name-nondirectory (aref existing 0))))
                    (substring name 5 (- (length name) 5)))
                (ngit-pack-write repo oids base window depth t))))
      (when mtimes (ngit-maint--write-pack-mtimes repo base sha mtimes))
      (ngit-pack--write-reverse-index repo (concat base "-" sha ".idx"))
      (when ngit-maint--write-pack-bitmap
        (ngit-write-file (concat base "-" sha ".bitmap") "" nil nil #o444))
      (ngit-maint--invalidate-packs repo (not delete))
      (when (and delete (or all ngit-maint--kept-pack))
        (let ((new (concat base "-" sha)))
          (dolist (pack old)
            (unless (string= pack new) (ngit-maint--remove-pack pack))))
        (ngit-maint--invalidate-packs repo))
      (when delete
        (ngit-maint--prune-packed
         repo nil (and (consp ngit-object--closure)
                       (eq oids (car ngit-object--closure))
                       (cdr ngit-object--closure)))))
    sha))

(defun ngit-cmd-repack (repo args)
  (let ((all nil) (all-mode nil) (delete nil) (quiet nil) (no-server-info nil)
        (window nil) (depth nil) (window-memory nil) (threads nil)
        (max-pack-size nil) (keep-unreachable nil) (pack-kept-objects nil)
        (force-repack nil)
        (cruft nil) (cruft-expiration nil) (unpack-unreachable nil)
        (keep-pack nil) (filter nil) (geometric nil)
        (write-midx nil) (write-bitmap nil) (delta-islands nil))
    (while args
      (setq args (ngit--short-options args "repack" "aAdflnqkib" "" nil))
      (let ((a (pop args)))
        (cond
         ((member a '("-a" "--all")) (setq all t all-mode 'all))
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
         ((member a '("-f" "-F" "--no-reuse-delta" "--no-reuse-object"))
          (setq force-repack t))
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
    (when (and (or (eq all-mode 'unpack) unpack-unreachable)
               keep-unreachable cruft)
      (ngit--die-with
       128 "fatal: options '-A', '-k/--keep-unreachable', and '--cruft' cannot be used together"))
    (when (and cruft unpack-unreachable)
      (ngit--die-with 128 "fatal: options '-A' and '--cruft' cannot be used together"))
    (when (and keep-unreachable cruft)
      (ngit--die-with
       128 (if (eq all-mode 'unpack)
               "fatal: options '-A', '-k/--keep-unreachable', and '--cruft' cannot be used together"
             "fatal: options '-k/--keep-unreachable' and '--cruft' cannot be used together")))
    (when (and keep-unreachable (or (eq all-mode 'unpack) unpack-unreachable))
      (ngit--die-with 128 "fatal: options '-A' and '-k/--keep-unreachable' cannot be used together"))
    (when (and cruft (eq all-mode 'unpack))
      (ngit--die-with 128 "fatal: options '-A' and '--cruft' cannot be used together"))
    (when (and geometric (or all (eq all-mode 'unpack)))
      (ngit--die-with 128 "fatal: options '--geometric' and '-A/-a' cannot be used together"))
    (when (and geometric cruft)
      (ngit--die-with 128 "fatal: options '--geometric' and '-A/-a' cannot be used together"))
    (when (and geometric write-bitmap)
      (ngit--die-with 128 "fatal: Incremental repacks are incompatible with bitmap indexes.  Use\n--no-write-bitmap-index or disable the pack.writeBitmaps configuration."))
    (when (and keep-unreachable write-bitmap)
      (ngit--die-with 128 "fatal: Incremental repacks are incompatible with bitmap indexes.  Use\n--no-write-bitmap-index or disable the pack.writeBitmaps configuration."))
    (when (and geometric filter)
      (ngit--die-with 128 "fatal: cannot use --filter with --stdin-packs"))
    (ngit-maint--check-commit-graph-parents repo)
    (require 'ngit-multi-pack-index)
    (ngit-multi-pack-index--check-existing-fanout
     (expand-file-name "pack/multi-pack-index" (ngit--objects-dir repo)))
    (ngit-ref-check-all repo "fatal: bad object %s")
    (when (or force-repack write-bitmap) (setq force-repack t window 0))
    (let* ((packdir (expand-file-name "pack" (ngit--objects-dir repo)))
           (midx-path (expand-file-name "multi-pack-index" packdir))
           (had-midx (file-exists-p midx-path))
           (old-pack-files (directory-files packdir nil "\\.pack\\'" t))
           (ngit-maint--gc-reachable nil)
           (ngit-maint--pack-kept-objects pack-kept-objects)
           (ngit-maint--keep-unreachable keep-unreachable)
           (ngit-maint--repack-filter filter)
           (ngit-maint--write-pack-bitmap (and write-bitmap (not write-midx)))
           (ngit-maint--force-repack force-repack)
           (ngit-maint--kept-pack
            (and keep-pack
                 (expand-file-name
                  (file-name-sans-extension (file-name-nondirectory keep-pack))
                  (expand-file-name "pack" (ngit--objects-dir repo)))))
           (cutoff (and (or cruft-expiration unpack-unreachable)
                        (ngit-maint--expiry (or cruft-expiration unpack-unreachable)
                                            (floor (float-time))))))
      (cond
       ((and geometric (not cruft-expiration))
        (require 'ngit-multi-pack-index)
        (if (file-exists-p (expand-file-name "pack/multi-pack-index"
                                             (ngit--objects-dir repo)))
            (ngit-cmd-multi-pack-index
             repo (list "repack" (concat "--geometric=" (number-to-string geometric))))
          (ngit-maint--repack-geometric repo geometric window depth)))
      ((or cruft cruft-expiration)
        (ngit-maint--repack-cruft repo (or cutoff 0) quiet window depth nil t delete))
       ((eq all-mode 'unpack)
        (ngit-maint--repack-no-cruft repo (or cutoff -1) quiet window depth delete))
      ((and unpack-unreachable (not all))
       (ngit-maint--repack repo all delete quiet nil window depth))
       (t (ngit-maint--repack repo all delete quiet nil window depth)))
      ;; Git writes an empty pack when a filter request produced no new pack
      ;; but an existing pack set still needs a filtered-pack marker.
      (when (and filter (ngit-repo-packs repo)
                 (not (seq-some (lambda (path)
                                  (not (member path old-pack-files)))
                                (directory-files packdir nil "\\.pack\\'" t))))
        (let* ((base (expand-file-name "pack/pack" (ngit--objects-dir repo)))
               (empty-pack (concat base "-"
                                   (ngit-pack-write repo nil base 10 50))))
          (ngit-pack--write-reverse-index repo (concat empty-pack ".idx"))))
      (ignore window-memory threads max-pack-size delta-islands)
      (let ((current-pack-files (directory-files packdir nil "\\.pack\\'" t)))
        ;; When a filtered repack keeps a named pack and then requests a MIDX,
        ;; Git's preferred-pack selection can land on its empty filtered pack.
        ;; Match that diagnosed failure before publishing an invalid MIDX.
        (when (and write-midx keep-pack filter)
          (let* ((base (expand-file-name "pack/pack" (ngit--objects-dir repo)))
                 (sha (ngit-pack-write repo nil base 10 50))
                 (empty-pack (concat base "-" sha ".pack")))
            (ngit-pack--write-reverse-index repo (concat base "-" sha ".idx"))
            (ngit-maint--invalidate-packs repo t)
            (require 'ngit-multi-pack-index)
            (ngit-cmd-multi-pack-index
             repo (list "write" (concat "--preferred-pack="
                                        (file-name-nondirectory empty-pack))))))
        (cond
         ((and write-midx current-pack-files)
          (require 'ngit-multi-pack-index)
          (ngit-cmd-multi-pack-index
           repo (if write-bitmap '("write" "--bitmap") '("write"))))
         ((and had-midx
               (or (not (file-exists-p midx-path))
                   (not (cl-every (lambda (path) (member path current-pack-files))
                                 old-pack-files))))
          ;; Git keeps an existing MIDX when repack only adds packs, and
          ;; rewrites it when repack removes an indexed pack.
          (if current-pack-files
              (progn
                (require 'ngit-multi-pack-index)
                (ngit-cmd-multi-pack-index repo '("write")))
            (when (file-exists-p midx-path) (ngit-delete-file midx-path))
            (dolist (path (directory-files packdir t
                                           "\\`multi-pack-index-.*\\.bitmap\\'"))
              (ngit-delete-file path))))))
    (unless no-server-info
      (require 'ngit-update-server-info)
      (let* ((objects (ngit--objects-dir repo))
             (packdir (expand-file-name "pack" objects))
             (current-pack-files (directory-files packdir nil "\\.pack\\'" t))
             (info (expand-file-name "info/packs" objects))
             (prior (and (file-exists-p info)
                         (split-string
                          (decode-coding-string
                           (ngit-native-read-file info (ngit-native-file-size info)) 'utf-8)
                          "\n" t))))
        ;; --write-midx retains old pack advertisements before the newly
        ;; generated listing, including repeated entries for surviving packs.
        (unless (and prior
                     (equal
                      (sort
                       (delete-dups
                        (seq-filter
                         #'identity
                         (mapcar (lambda (line)
                                   (when (string-match "\\`P \\(.*\\)\\.pack\\'" line)
                                     (concat (match-string 1 line) ".pack")))
                                 prior)))
                       #'string<)
                      (mapcar #'file-name-nondirectory current-pack-files)))
          (ngit-cmd-update-server-info repo nil))
        (when (and (or (and write-midx (not geometric))
                       (and unpack-unreachable (not delete)
                            (not (equal old-pack-files current-pack-files)))
                       (and delete (not all) (not keep-unreachable)
                            (not (or cruft cruft-expiration))))
                   prior)
         (let* ((current-names (directory-files packdir nil "\\.pack\\'" t))
                (retained
                  (seq-filter
                   (lambda (line)
                     (and (string-match "\\`P \\(.*\\)\\.pack\\'" line)
                          (member (concat (match-string 1 line) ".pack")
                                  current-names)))
                   prior))
                 (current (mapcar (lambda (path)
                                    (concat "P " (file-name-nondirectory path)))
                                  (directory-files packdir t "\\.pack\\'" t)))
                 (entries (append retained current)))
            (when entries
              (when (file-exists-p info) (ngit-delete-file info))
              (ngit-write-file info
                               (concat (mapconcat #'identity entries "\n") "\n\n")))))))
    0)))

;;;; pack-refs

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
                    (ngit-maint--delete-empty-parents
                     (file-name-directory (cdr item)) (expand-file-name "refs" common))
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

(defun ngit-maint--expiry (value now)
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
      (error (ngit--die "fatal: invalid expiry date '%s'" value))))))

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
          (when (and stat (<= (aref stat 3) cutoff) (not (gethash hex seen))
                     (not (ngit--find-packed repo (ngit-unhex hex))))
            (when (or dry verbose)
              (let ((type (condition-case nil
                              (symbol-name (car (ngit-read-object repo (ngit-unhex hex))))
                            (error "unknown"))))
                (ngit--emit hex " " type "\n")))
            (unless dry (ngit-maint--delete-loose repo hex))))))
    (ngit-maint--prune-packed repo dry)
    (unless dry (ngit-forget-loose-names))))

(defun ngit-cmd-prune (repo args)
  (let ((dry nil) (verbose nil) (cutoff ngit-maint--max-time)
        (now (floor (float-time))) roots)
    (while args
      (setq args (ngit--short-options args "prune" "nv" "" nil))
      (let ((a (pop args)))
        (cond ((member a '("-n" "--dry-run")) (setq dry t))
              ((member a '("-v" "--verbose")) (setq verbose t))
              ((string-prefix-p "--expire=" a)
               (setq cutoff (ngit-maint--expiry (substring a 9) now)))
              ((string= a "--expire")
               (setq cutoff (ngit-maint--expiry
                             (or (pop args)
                                 (ngit--die-with 129 "error: option 'expire' requires a value"))
                             now)))
              ((member a '("--progress" "--no-progress")) nil)
              ((string-prefix-p "-" a)
               (ngit--die-with 129 "error: unsupported prune option %s" a))
              (t (push (ngit-rev-parse repo a) roots)))))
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
               (paired (and (member ".pack" both) (member ".idx" both))))
          (unless (or (and paired (member ext '(".pack" ".idx" ".rev" ".bitmap"
                                                ".mtimes" ".keep" ".promisor")))
                      (string= name "multi-pack-index")
                      (string= name "packs"))
            (let ((stat (ngit-maint--stat path)))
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

(defun ngit-maint--auto-needed (repo)
  "Return `packs', `loose' or nil using git gc's automatic thresholds."
  (let* ((auto (ngit-config-int repo "gc.auto" 6700))
         (pack-limit (ngit-config-int repo "gc.autopacklimit" 50)))
    (when (> auto 0)
      (cond
       ((and (> pack-limit 0) (> (length (ngit-repo-packs repo)) pack-limit)) 'packs)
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

(defun ngit-cmd-gc (repo args)
  (let ((auto nil) (quiet nil) (prune nil) (keep-largest nil) (cruft nil)
        (cruft-set nil) (max-cruft-size nil) (now (floor (float-time)))
        (had-midx (file-exists-p
                   (expand-file-name "pack/multi-pack-index"
                                     (ngit--objects-dir repo))))
        (old-pack-files (directory-files
                         (expand-file-name "pack" (ngit--objects-dir repo))
                         nil "\\.pack\\'" t)))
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
            ((member a '("--aggressive" "--no-aggressive"
                         "--detach" "--no-detach" "--force" "--no-force")))
            ((string= a "--no-max-cruft-size") (setq max-cruft-size nil))
            ((string= a "--max-cruft-size")
             (unless args
               (ngit--die-with 129 "error: option `max-cruft-size' requires a value"))
             (setq max-cruft-size (ngit-maint--parse-cruft-size (pop args) t)))
            ((string-prefix-p "--max-cruft-size=" a)
             (setq max-cruft-size (ngit-maint--parse-cruft-size (substring a 17) t)))
            (t (ngit--die-with 129 ngit-maint--gc-usage))))
    (let ((need (and auto (not (ngit--partial-p repo)) (ngit-maint--auto-needed repo))))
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
            (ngit-maint--pack-refs repo t))
          (ngit-maint--reflog-expire repo '("--all"))
          (ngit-ref-check-all repo "fatal: bad object %s\nfatal: failed to run repack")
          (if (ngit--partial-p repo)
              ;; Nothing is pruned: see `ngit-maint--repack-promisor'.
              (ngit-maint--repack repo t t quiet)
            (let ((cutoff (ngit-maint--expiry prune now)))
              (if (and cruft (not auto))
                  (progn
                    (ngit-maint--repack-cruft repo cutoff quiet nil nil max-cruft-size t t)
                    (ngit-maint--prune repo cutoff nil nil))
                (if (not auto)
                    (progn
                      (ngit-maint--repack-no-cruft repo cutoff quiet nil nil t)
                      (ngit-maint--prune repo cutoff nil nil))
                (let* ((incremental (and auto (eq need 'loose)))
                       (protected (if incremental (ngit-maint--reachable repo t)
                                    (ngit-maint--protected-reachable repo cutoff)))
                       (ngit-maint--gc-reachable
                        (if (and (not incremental) (< cutoff now))
                            (ngit-maint--include-packed repo protected cutoff)
                          protected))
                       (ngit-maint--record-mtimes nil)
                       (all (or (not auto) (eq need 'packs))))
                  (ignore max-cruft-size)
                  (ngit-maint--repack repo all t quiet ngit-maint--gc-reachable)
                  (ngit-maint--prune repo cutoff nil nil nil ngit-maint--gc-reachable))))))
          (require 'ngit-update-server-info)
          (ngit-cmd-update-server-info repo nil)
          (when (and had-midx
                     (or (not (file-exists-p
                               (expand-file-name "pack/multi-pack-index"
                                                 (ngit--objects-dir repo))))
                         (not (equal old-pack-files
                                     (directory-files
                                      (expand-file-name "pack" (ngit--objects-dir repo))
                                      nil "\\.pack\\'" t)))))
            (let* ((packdir (expand-file-name "pack" (ngit--objects-dir repo)))
                   (current-pack-files
                    (directory-files packdir nil "\\.pack\\'" t))
                   (midx-path (expand-file-name "multi-pack-index" packdir)))
              (ignore keep-largest)
              (if (and (not (equal old-pack-files current-pack-files))
                       (<= (length current-pack-files) 1)
                       (not (and (boundp 'ngit-maintenance--midx-created-in-run)
                                 ngit-maintenance--midx-created-in-run))
                       (not (and (boundp 'ngit-maintenance--incremental-ran-in-run)
                                 ngit-maintenance--incremental-ran-in-run)))
                  (progn
                    (when (file-exists-p midx-path) (ngit-delete-file midx-path))
                    (dolist (path (directory-files packdir t
                                                   "\\`multi-pack-index-.*\\.bitmap\\'"))
                      (ngit-delete-file path)))
                (when (and (file-exists-p midx-path)
                           (> (length current-pack-files) 1)
                           (not (equal old-pack-files current-pack-files)))
                  (require 'ngit-multi-pack-index)
                  (ngit-cmd-multi-pack-index repo '("write"))))))
          (when (ngit-rerere-enabled-p repo)
            (require 'ngit-rerere)
            (ngit-rerere-gc repo))
          (when (and auto (eq (ngit-maint--auto-needed repo) 'loose))
            (ngit-native-write-stderr
             "warning: There are too many unreachable loose objects; run 'git prune' to remove them.\n"))
          (when (ngit-config-bool repo "gc.writecommitgraph" t)
            (require 'ngit-commit-graph)
            (ngit-cmd-commit-graph repo '("write" "--reachable")))
          )))
    0))

(provide 'ngit-maint)

;;; ngit-maint.el ends here
