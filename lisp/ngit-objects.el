;;; ngit-objects.el --- object enumeration and reachability -*- lexical-binding: t; -*-

;;; Commentary:

;; Maintenance walks objects, rather than paths.  Cache commit/tag edges,
;; avoid retaining historical trees' duplicate edges, and never inflate a
;; known blob just to discover that it has no outgoing edges.

;;; Code:

(require 'ngit-rev)
(require 'ngit-index)

(defvar ngit-object--links (make-hash-table :test 'equal))
(defvar ngit-object--hex-cache (make-hash-table :test 'equal))
(defvar ngit-object--roots-valid nil
  "Canonical OIDs already validated while collecting ref/index roots.")
(defvar ngit-object--chunk-cache-limit 32768
  "Maximum processed tree windows retained by one reachability walk.")
(defvar ngit-object--chunk-cache-clears 0)
(defvar ngit-object--closure nil
  "Last successful (OID-LIST . MEMBERSHIP-TABLE), for the pack writer.
The list and table are immutable after publication; only exact list identity
permits reuse, so filtered or independently assembled lists take the normal
writer validation path.")

(defun ngit-object--hex (bin)
  "Intern the hex spelling of BIN across repeated entries in old trees."
  (or (gethash bin ngit-object--hex-cache)
      (puthash bin (ngit-hex bin) ngit-object--hex-cache)))

(defun ngit-object-tree-each (data function &optional chunks)
  "Call FUNCTION with (TREEP BIN) for each non-gitlink entry in DATA.
Search small byte windows.  Native substring/search convert their input
strings, so passing a large flat tree for every entry costs quadratically.
CHUNKS, when supplied, belongs to one reachability walk: identical windows
have already contributed all their complete entries to that walk."
  (let ((at 0) (end (length data)) (window 2048))
    (while (< at end)
      (let* ((chunk (substring data at (min end (+ at window))))
             (known (and chunks (gethash chunk chunks)))
             (limit (- (length chunk) 1 ngit-hash-raw)) (pos 0) nul)
        (if known (setq pos known)
          (while (and (< pos limit)
                      (setq nul (string-search "\0" chunk pos)) (<= nul limit))
            (unless (= (aref chunk (1+ pos)) ?6)
              (funcall function (= (aref chunk pos) ?4)
                       (substring chunk (1+ nul) (+ nul 1 ngit-hash-raw))))
            (setq pos (+ nul 1 ngit-hash-raw)))
          (when (and chunks (> pos 0) (<= window 8192))
            (when (>= (hash-table-count chunks) ngit-object--chunk-cache-limit)
              (clrhash chunks)
              (setq ngit-object--chunk-cache-clears
                    (1+ ngit-object--chunk-cache-clears)))
            (puthash chunk pos chunks)))
        (if (> pos 0) (setq at (+ at pos) window 2048)
          (if (= (+ at (length chunk)) end)
              (error "ngit: malformed tree object")
            (setq window (* 2 window))))))))

(defun ngit-object-links (obj)
  "Return typed (TYPE . HEX) edges from (TYPE . DATA) OBJ.
Gitlinks point into another repository and are not graph edges here."
  (let ((type (car obj)) (data (cdr obj)) out)
    (cond
     ((eq type 'tree)
      (ngit-object-tree-each
       data (lambda (tree bin)
              (push (cons (if tree 'tree 'blob) (ngit-object--hex bin)) out))))
     ((eq type 'commit)
      (let ((parsed (ngit-parse-commit data)))
        (when (ngit-header parsed "tree")
          (push (cons 'tree (ngit-header parsed "tree")) out))
        (dolist (hex (ngit-header-all parsed "parent"))
          (push (cons 'commit hex) out))))
     ((eq type 'tag)
      (let* ((parsed (ngit-parse-commit data))
             (hex (ngit-header parsed "object"))
             (kind (ngit-header parsed "type")))
        (when hex (push (cons (and kind (intern kind)) hex) out)))))
    (nreverse out)))

(defun ngit-object-missing-edge (repo roots)
  "Find the first missing (TYPE . HEX) edge below ROOTS in REPO."
  (let ((pending (mapcar (lambda (oid) (cons nil oid)) (delq nil (copy-sequence roots))))
        (seen (make-hash-table :test 'equal))
        missing)
    (while (and pending (not missing))
      (let* ((edge (pop pending))
             (oid (cdr edge))
             (bin (ngit-unhex oid)))
        (unless (gethash oid seen)
          (puthash oid t seen)
          (if (not (ngit-object-exists-p repo bin))
              (setq missing edge)
            (unless (eq (car edge) 'blob)
              (let* ((object (ngit-read-object repo bin))
                     (links (ngit-object-links object)))
                (when (and (eq (car object) 'commit) (ngit-shallow-p repo oid))
                  (setq links (seq-remove (lambda (link) (eq (car link) 'commit)) links)))
                (setq pending (nconc links pending))))))))
    missing))

(defun ngit-pack-loose-oids (repo &optional unordered)
  "Return loose object names in REPO; UNORDERED uses Git traversal order."
  (let* ((dir (ngit--objects-dir repo))
         (subs (seq-filter (lambda (name) (and (ngit-hex-p name 2)
                                               (file-directory-p (concat dir name))))
                           (directory-files dir nil nil t)))
         (out nil))
    ;; for_each_loose_object walks fanout directories by byte value, then
    ;; leaves order within each directory to readdir.
    (when unordered (setq subs (sort subs #'string<)))
    (dolist (sub subs)
      (dolist (name (if unordered
                        (nreverse (directory-files (concat dir sub) nil nil t))
                      (directory-files (concat dir sub) nil nil nil)))
        (when (ngit-hex-p name (- ngit-hash-hex 2)) (push (concat sub name) out))))
    (if unordered (nreverse out) (sort out #'string<))))

(defun ngit-object--all-loose-oids (repo unordered)
  (let ((stores (cons repo (ngit--repo-alternates repo))))
    (apply #'append (mapcar (lambda (store) (ngit-pack-loose-oids store unordered))
                           stores))))

(defun ngit-pack-all-oids (repo &optional unordered)
  "Return distinct object names in REPO; UNORDERED follows Git traversal."
  (let ((seen (make-hash-table :test 'equal))
        (packs (ngit--all-packs repo)) out)
    (if unordered
        (progn
          ;; builtin/cat-file.c visits loose objects before packed objects.
          (dolist (hex (ngit-object--all-loose-oids repo t))
            (unless (gethash hex seen) (puthash hex t seen) (push hex out)))
          ;; PACK_ORDER is pack-file offset order; index names are oid-sorted.
          (dolist (pack packs)
            (let* ((n (aref pack 2))
                   (width ngit-hash-raw)
                   (names (ngit-native-read-bytes (aref pack 1) 1032 (* width n)))
                   (entries nil))
              (dotimes (i n)
                (push (cons (ngit--pack-offset pack i)
                            (ngit-hex (substring names (* i width) (* (1+ i) width))))
                      entries))
              (dolist (entry (sort entries (lambda (a b) (< (car a) (car b)))))
                (unless (gethash (cdr entry) seen)
                  (puthash (cdr entry) t seen) (push (cdr entry) out)))))
          (nreverse out))
      (progn
        (dolist (hex (ngit-object--all-loose-oids repo nil))
          (unless (gethash hex seen) (puthash hex t seen) (push hex out)))
        (dolist (pack packs)
          (let* ((n (aref pack 2))
                 (width ngit-hash-raw)
                 (names (ngit-native-read-bytes (aref pack 1) 1032 (* width n))))
            (dotimes (i n)
              (let ((hex (ngit-hex (substring names (* i width) (* (1+ i) width)))))
                (unless (gethash hex seen) (puthash hex t seen) (push hex out))))))
        (sort out #'string<)))))

(defun ngit-object-log-files (repo)
  "Return (REFNAME . PATH) entries for REPO's reflogs, in name order."
  (let ((dir (expand-file-name "logs" (ngit-repo-commondir repo))) out)
    (when (file-directory-p dir)
      (dolist (name (ngit--loose-ref-names dir "" nil))
        (push (cons name (expand-file-name name dir)) out)))
    (let ((head (expand-file-name "logs/HEAD" (ngit-repo-gitdir repo))))
      (when (and (file-exists-p head) (not (assoc "HEAD" out)))
        (push (cons "HEAD" head) out)))
    (sort out (lambda (a b) (string< (car a) (car b))))))

(defun ngit-object-worktrees (repo)
  "Return repository views for the main and linked worktree gitdirs."
  (let* ((common (ngit-repo-commondir repo))
         (dir (expand-file-name "worktrees" common))
         (out (list (ngit--make-repo common nil))))
    (when (file-directory-p dir)
      (dolist (name (directory-files dir nil nil t))
        (let ((path (expand-file-name name dir)))
          (when (and (not (member name '("." "..")))
                     (file-directory-p path) (file-exists-p (expand-file-name "HEAD" path)))
            (push (ngit--make-repo (file-name-as-directory path) nil) out)))))
    out))

(defun ngit-object-index-extension-roots (repo index)
  "The objects that the extensions of REPO's INDEX name and that exist.
These are the trees of the cache-tree and the stages that resolve-undo
keeps: git's cleaning commands keep them as well."
  (let (out)
    (when-let* ((table (ngit-index-cache-tree index)))
      (maphash (lambda (_ node) (when (cdr node) (push (cdr node) out))) table))
    (let* ((undo (or (aref index 8) "")) (pos 0) (n (length undo)))
      (while (< pos n)
        (let ((stages 0) (nul (ngit--byte-pos undo 0 pos)))
          (setq pos (1+ nul))
          (dotimes (_ 3)
            (setq nul (ngit--byte-pos undo 0 pos))
            (unless (= (string-to-number (substring undo pos nul) 8) 0) (setq stages (1+ stages)))
            (setq pos (1+ nul)))
          (dotimes (_ stages)
            (push (substring undo pos (+ pos ngit-hash-raw)) out)
            (setq pos (+ pos ngit-hash-raw))))))
    (mapcar #'ngit-object--hex
            (seq-filter (lambda (bin) (ngit-object-exists-p repo bin)) out))))

(defun ngit-pack-roots (repo &optional reflogs index)
  "Return object names rooted by refs and HEAD in REPO.
Include reflog old/new names with REFLOGS, and index objects with INDEX."
  (let ((seen (make-hash-table :test 'equal)) roots)
    (dolist (ref (ngit-list-refs repo)) (push (nth 1 ref) roots))
    (dolist (view (ngit-object-worktrees repo))
      (let ((head (ngit-resolve-ref view "HEAD"))) (when head (push head roots)))
      ;; A waiting autostash holds the user's only copy of those changes.
      (dolist (name '("MERGE_AUTOSTASH" "rebase-merge/autostash"))
        (let ((file (expand-file-name name (ngit-repo-gitdir view))))
          (when (file-exists-p file)
            (push (string-trim (ngit--read-file file)) roots))))
      ;; Worktree-private bisect refs and detached HEADs are roots too.
      (let ((dir (expand-file-name "refs" (ngit-repo-gitdir view))))
        (when (file-directory-p dir)
          (dolist (name (ngit--loose-ref-names dir "refs/" nil))
            (let ((hex (ngit-resolve-ref view name))) (when hex (push hex roots)))))))
    (when reflogs
      (let ((logs (mapcar #'cdr (ngit-object-log-files repo))))
        (dolist (view (ngit-object-worktrees repo))
          (let ((path (expand-file-name "logs/HEAD" (ngit-repo-gitdir view))))
            (when (and (file-exists-p path) (not (member path logs))) (push path logs))))
        (dolist (path logs)
          (dolist (line (split-string (ngit--read-file path) "\n" t))
            (let ((width ngit-hash-hex))
              (when (>= (length line) (+ 1 (* 2 width)))
                (let ((old (substring line 0 width))
                      (new (substring line (1+ width) (+ 1 (* 2 width)))))
                  (when (ngit-hex-p old width) (push (downcase old) roots))
                  (when (ngit-hex-p new width) (push (downcase new) roots)))))))))
    (when index
      (dolist (view (ngit-object-worktrees repo))
        (let* ((ix (ngit-read-index view)) (entries (aref ix 0)))
          (dotimes (i (length entries))
            (let ((e (aref entries i)))
              (unless (= (aref e 2) #o160000)
                (push (ngit-object--hex (aref e 1)) roots))))
          (dolist (hex (ngit-object-index-extension-roots view ix)) (push hex roots)))))
    (let (out)
      ;; Traverse refs before the index: their typed tree edges mark blobs
      ;; without reading them, including the usual clean index's contents.
      (dolist (hex (nreverse roots))
        ;; Ref resolution validates textual names; index names are exactly
        ;; twenty binary bytes.  Avoid a regexp for every index entry here.
        (unless (or (string= hex ngit-hash-null)
                    (gethash hex seen))
          (puthash hex t seen) (push hex out)))
      (setq ngit-object--roots-valid seen)
      (nreverse out))))

(defvar ngit-object--keep-binary-closure nil)
(defvar ngit-object--binary-closure nil)

(declare-function ngit--die "ngit-cli" (fmt &rest args))

(defvar ngit-object--strict nil
  "Non-nil makes `ngit-pack-reachable' refuse as a push does.")

(defun ngit-pack-reachable (repo roots &optional excluded)
  "Return the object closure of ROOTS without traversing EXCLUDED object IDs."
  (let ((ngit--replace-disabled t)
        (ngit--pack-cache-limit 32768)
        (ngit-object--chunk-cache-clears 0)
        (pending (mapcar (lambda (hex)
                           (unless (or (and ngit-object--roots-valid
                                            (gethash hex ngit-object--roots-valid))
                                       (and ngit-object--closure
                                            (gethash hex (cdr ngit-object--closure))))
                             (unless (ngit-hex-p hex ngit-hash-hex)
                               (error "fatal: bad object %s" hex))
                             (setq hex (downcase hex)))
                           (cons nil hex)) roots))
        (seen (if excluded (copy-hash-table excluded) (make-hash-table :test 'equal)))
        (binary-seen (make-hash-table :test 'equal))
        (chunks (make-hash-table :test 'equal))
        (prefix (ngit-repo-commondir repo))
        (profile (equal (getenv "NGIT_PROFILE") "1"))
        (start (float-time)) (count 0) out)
    (when profile (ngit-native-write-stderr "profile/reachable-start\n"))
    (while pending
      ;; The car of an edge is its type, or the binary name of a tree that
      ;; came from another tree, which then needs no hex decoding.
      (let* ((edge (pop pending)) (hex (cdr edge)))
        (unless (gethash hex seen)
          (puthash hex t seen) (push hex out)
          (unless (eq (car edge) 'blob)
            (let* ((bin (if (stringp (car edge)) (car edge) (ngit-unhex hex)))
                   (obj (ngit-read-object repo bin)))
              (setq count (1+ count))
              (when (and profile (= (% count 1000) 0))
                (ngit-native-write-stderr
                 (format "profile/reachable %d objects, %.3fs\n"
                         count (- (float-time) start))))
              (puthash bin t binary-seen)
              (if (eq (car obj) 'tree)
                  ;; Most entries in a historical tree have already been
                  ;; visited.  Test their binary names before allocating hex
                  ;; strings or graph edges, and do not retain whole trees'
                  ;; duplicate edge lists for the lifetime of gc.
                  (ngit-object-tree-each
                   (cdr obj)
                   (lambda (tree child)
                     (unless (gethash child binary-seen)
                       (puthash child t binary-seen)
                       (let ((name (ngit-object--hex child)))
                         (unless (gethash name seen)
                           (if tree (push (cons child name) pending)
                             (puthash name t seen) (push name out))))))
                   chunks)
                (let* ((key (concat prefix hex))
                       (links (gethash key ngit-object--links 'unknown)))
                  (when (eq links 'unknown)
                    (setq links (ngit-object-links obj))
                    ;; The pack writer trusts this closure.  Commit/tag
                    ;; headers are textual input, unlike binary tree/index
                    ;; names, and must be checked before hex decoding.
                    (when (and ngit-object--strict (eq (car obj) 'commit)
                               (not (assq 'tree links)))
                      (ngit--die "fatal: bad object nil"))
                    (dolist (link links)
                      (unless (ngit-hex-p (cdr link) ngit-hash-hex)
                        (if ngit-object--strict
                            (ngit--die "fatal: bad object %s" (cdr link))
                          (error "fatal: bad object %s" (cdr link))))
                      (setcdr link (downcase (cdr link))))
                    (puthash key links ngit-object--links))
                  (let ((shallow (and (eq (car obj) 'commit) (ngit-shallow-p repo hex))))
                    (dolist (link links)
                      (unless (and shallow (eq (car link) 'commit))
                        (push link pending)))))))))))
    (when profile
      (ngit-native-write-stderr
       (format "profile/tree-windows: %d cached, %d clears\n"
               (hash-table-count chunks) ngit-object--chunk-cache-clears)))
    (setq out (nreverse out)
          ngit-object--closure (cons out seen))
    (when ngit-object--keep-binary-closure
      (setq ngit-object--binary-closure binary-seen))
    out))

(provide 'ngit-objects)

;;; ngit-objects.el ends here
