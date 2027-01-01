;;; ngit-index.el --- the git index (dircache) -*- lexical-binding: t; -*-

;;; Commentary:

;; Reads index versions 2, 3 and 4 and the TREE (cache-tree) extension.
;; Entries are vectors [NAME BIN MODE STAGE POS FLAGS] where NAME is the
;; unibyte path, BIN the 20-byte object name, MODE an integer such as
;; #o100644, POS the entry offset in the raw index (stat data is decoded
;; lazily from there) and FLAGS a list that may contain `ita' (intent to
;; add) and `skip-worktree'.  Decoding costs ~10 µs per primitive in
;; NeLisp, so only the fields every caller needs are decoded eagerly.

;;; Code:

(require 'ngit-store)

(declare-function ngit-config-bool "ngit-config")
(declare-function ngit--die "ngit-core")
(declare-function ngit-sparse-load "ngit-sparse")
(declare-function ngit-sparse-clear-present "ngit-sparse")
(declare-function ngit-sparse-expand "ngit-sparse")

(defvar ngit-ignore-sparse) ; ngit-match

(defun ngit-index-file (repo)
  (let ((env (getenv "GIT_INDEX_FILE")))
    (if (and env (not (string= env "")))
        (ngit--setup-path env
                          (if (ngit-repo-invocation-inside-worktree-p repo)
                              (ngit-repo-toplevel repo)
                            default-directory))
      (expand-file-name "index" (ngit-repo-gitdir repo)))))

(defsubst ngit--be16 (s pos)
  (+ (* (aref s pos) 256) (aref s (1+ pos))))

(defun ngit--index-varint (s pos)
  "Decode git's offset varint in S at POS; return (VALUE . NEXT-POS)."
  (let* ((c (aref s pos)) (val (logand c 127)))
    (while (>= c 128)
      (setq pos (1+ pos) c (aref s pos)
            val (+ (ash (1+ val) 7) (logand c 127))))
    (cons val (1+ pos))))

(defun ngit--index-name (raw pos hdr nlen version prev)
  "Decode the name of the entry at POS with header size HDR.
Return (NAME . NEXT-ENTRY-POS)."
  (if (= version 4)
      (let* ((v (ngit--index-varint raw (+ pos hdr)))
             (nul (ngit--byte-pos raw 0 (cdr v))))
        (cons (concat (substring prev 0 (- (length prev) (car v)))
                      (substring raw (cdr v) nul))
              (1+ nul)))
    (when (= nlen #xfff)
      (setq nlen (- (ngit--byte-pos raw 0 (+ pos hdr)) pos hdr)))
    (cons (substring raw (+ pos hdr) (+ pos hdr nlen))
          (+ pos (logand (+ hdr nlen 8) (lognot 7))))))

(defun ngit--parse-ascii-int (s pos)
  "Parse an optionally negative decimal at POS; return (VALUE . NEXT-POS)."
  (let ((neg (= (aref s pos) ?-)) (val 0))
    (when neg (setq pos (1+ pos)))
    (while (and (>= (aref s pos) ?0) (<= (aref s pos) ?9))
      (setq val (+ (* val 10) (- (aref s pos) ?0)) pos (1+ pos)))
    (cons (if neg (- val) val) pos)))

(defun ngit--parse-cache-tree (s pos end table prefix)
  "Parse one cache-tree node at POS under PREFIX into TABLE; return the
position after it and its subtrees.  TABLE maps \"dir/\" (\"\" for the
root) to (ENTRY-COUNT . BIN-OR-NIL)."
  (let* ((nul (ngit--byte-pos s 0 pos))
         (name (substring s pos nul))
         (path (if (string= prefix "") (if (string= name "") "" (concat name "/"))
                 (concat prefix name "/")))
         (cnt (ngit--parse-ascii-int s (1+ nul)))
         (subs (ngit--parse-ascii-int s (1+ (cdr cnt))))
         (p (1+ (cdr subs))))
    (if (>= (car cnt) 0)
        (progn (puthash path (cons (car cnt) (substring s p (+ p ngit-hash-raw))) table)
               (setq p (+ p ngit-hash-raw)))
      (puthash path (cons (car cnt) nil) table))
    (dotimes (_ (car subs))
      (when (< p end)
        (setq p (ngit--parse-cache-tree s p end table path))))
    p))

(defvar ngit-index-read-observer nil
  "Optional function called with each newly allocated index vector.")

(defun ngit-index-release-native (index)
  "Release INDEX's native owner once, preserving all existing index slots."
  (when (and (> (length index) 10) (aref index 10))
    (nl-ffi-memory-release (aref index 10))
    (aset index 10 nil)
    (aset index 6 nil)))

(defun ngit-index-extra (index)
  "Return the property list of INDEX's rarely used data, or nil."
  (and (> (length index) 11) (aref index 11)))

(defun ngit-index-put (index key value)
  "Record VALUE under KEY in INDEX's rarely used data."
  (aset index 11 (plist-put (aref index 11) key value)))

(defvar ngit-index--merged nil
  "(BYTES MTIME VERSION SHARED-HEX) while a split index is read.")

(autoload 'ngit-split-read "ngit-split-index")

(defun ngit-read-index (repo)
  "Return REPO's index as [ENTRIES RAW VERSION CACHE-TREE MTIME-S MTIME-NS
NATIVE-ADDRESS TREE-RANGE RESOLVE-UNDO UNMERGED NATIVE-OWNER EXTRA], or an
empty index when
the file does not exist.  Cached in the repo.  TREE-RANGE is (POS . LEN)
of the TREE extension data in RAW, or nil.  RESOLVE-UNDO holds raw REUC
data; UNMERGED lists the original stage 1-3 entries in index order."
  (or (aref repo 6)
      (aset repo 6
            (let ((file (ngit-index-file repo)))
              (if (not (or ngit-index--merged (file-exists-p file)))
                  (vector [] "" 2 nil 0 0 nil nil nil nil nil nil)
                (let* ((merged ngit-index--merged)
                       (size (if merged (length (car merged))
                               (file-attribute-size (file-attributes file))))
                       ;; The index stays in native memory too: its NUL-padded
                       ;; names serve directly as C paths for fstatat(2).
                       (native (nl-ffi-memory-allocate (max size 1)))
                       (raw nil) (mtime nil) (result nil))
                  (unwind-protect
                   (progn
                    (setq raw (progn (if merged
                                         (ngit-native--write-bytes
                                          (nl-ffi-memory-address native) (car merged))
                                       (ngit-native--pread file native 0 size))
                                     (ngit-native-lisp-copy (nl-ffi-memory-address native) size))
                          mtime (if merged (nth 1 merged) (ngit--file-mtime file)))
                  (unless (string= (substring raw 0 4) "DIRC")
                    (error "fatal: index file corrupt"))
                  (let* ((version (ngit--be32 raw 4))
                         (count (ngit--be32 raw 8))
                         (entries (make-vector count nil))
                         (extra nil)
                         (pos 12) (k 0) (prev "") (tree nil) (undo nil) (unmerged nil)
                         (end (- (length raw) ngit-hash-raw))
                         ;; Entry offsets: 40 bytes of stat data, the
                         ;; name, two bytes of flags, then the path.
                         (flags-at (+ 40 ngit-hash-raw))
                         (name-at (+ 42 ngit-hash-raw))
                         (long-name-at (+ 44 ngit-hash-raw))
                         (sparse-dirs nil))
                    (unless (memq version '(2 3 4))
                      (error "fatal: index file has unsupported version %d" version))
                    (while (< k count)
                      ;; Inlined decoding: each function call costs
                      ;; microseconds in the NeLisp interpreter.  The
                      ;; flags are split with arithmetic, not bit
                      ;; operations (see `ngit--be32').
                      (let* ((high (aref raw (+ pos flags-at)))
                             (nlen (+ (* (% high 16) 256) (aref raw (+ pos flags-at 1))))
                             (stage (% (/ high 16) 4))
                             (name nil) (next nil) (eflags nil))
                        (if (< (% high 128) 64)
                            (if (and (< nlen #xfff) (/= version 4))
                                (setq name (substring raw (+ pos name-at) (+ pos name-at nlen))
                                      next (+ pos (* 8 (/ (+ name-at 8 nlen) 8))))
                              (let ((r (ngit--index-name raw pos name-at nlen version prev)))
                                (setq name (car r) next (cdr r))))
                          (let ((ef (ngit--be16 raw (+ pos name-at))))
                            (setq eflags (delq nil (list (and (/= 0 (logand ef #x2000)) 'ita)
                                                         (and (/= 0 (logand ef #x4000))
                                                              'skip-worktree)))))
                          (let ((r (ngit--index-name raw pos long-name-at nlen version prev)))
                            (setq name (car r) next (cdr r))))
                        (aset entries k
                              (vector name (substring raw (+ pos 40) (+ pos flags-at))
                                      (+ (* (aref raw (+ pos 26)) 256) (aref raw (+ pos 27)))
                                      stage pos eflags))
                        (when (/= 0 stage)
                          (push (aref entries k) unmerged))
                        (setq prev name pos next k (1+ k))))
                    (while (<= (+ pos 8) end)
                      (let ((sig (substring raw pos (+ pos 4)))
                            (len (ngit--be32 raw (+ pos 4))))
                        ;; Parsed on demand by `ngit-index-cache-tree'.
                        (when (string= sig "TREE")
                          (setq tree (cons (+ pos 8) len)))
                        (when (string= sig "REUC")
                          (setq undo (substring raw (+ pos 8) (+ pos 8 len))))
                        ;; A lower case signature marks an extension that a
                        ;; reader must understand.
                        (cond
                         ((member sig '("TREE" "REUC" "EOIE" "IEOT")))
                         ((string= sig "UNTR") (setq extra (plist-put extra :untr t)))
                         ((string= sig "FSMN")
                          (setq extra (plist-put extra :fsmn (cons (+ pos 8) len))))
                         ((string= sig "sdir") (setq sparse-dirs t))
                         ((string= sig "link") (setq extra (plist-put extra :link t)))
                         ((<= ?a (aref sig 0) ?z)
                          (ngit-native-write-stderr
                           (format "error: index uses %s extension, which we do not understand\n"
                                   sig))
                          (ngit--die "fatal: index file corrupt"))
                         (t (ngit-native-write-stderr
                             (format "ignoring %s extension\n" sig))))
                        (setq pos (+ pos 8 len))))
                    (if (plist-get extra :link)
                        ;; The result owns its own copy of the merged file.
                        (progn (nl-ffi-memory-release native)
                               (setq native nil
                                     result (ngit-split-read repo raw mtime)))
                    (let ((index (vector entries raw (if merged (nth 2 merged) version)
                                         tree (car mtime) (cdr mtime)
                                         (nl-ffi-memory-address native) tree undo
                                         (nreverse unmerged) native
                                         (if merged
                                             (plist-put extra :split (nth 3 merged))
                                           extra))))
                      (when sparse-dirs
                        (require 'ngit-sparse)
                        (ngit-sparse-expand repo index))
                      (when (and (ngit-repo-toplevel repo)
                                 (ngit-config-bool repo "core.sparseCheckout" nil)
                                 (not (ngit-config-bool
                                       repo "sparse.expectFilesOutsideOfPatterns" nil)))
                        (require 'ngit-sparse)
                        (ngit-sparse-clear-present repo index)
                        (setq ngit-ignore-sparse (cons repo (aref index 0))))
                      (when ngit-index-read-observer
                        (funcall ngit-index-read-observer index))
                      (setq result index)))))
                   (ngit-native-close file)
                   (unless (or result (null native)) (nl-ffi-memory-release native)))))))))

(defvar ngit-merge--restoring-local nil
  "Non-nil while a stash is applied: uncommitted changes are written out
wherever they are, sparse checkout or not.")

(defun ngit-sparse-if-enabled (repo)
  "Return REPO's sparse matcher, or nil when the checkout is not sparse."
  (and (ngit-config-bool repo "core.sparseCheckout" nil)
       (progn (require 'ngit-sparse) (ngit-sparse-load repo))))

(autoload 'ngit-sparse-in-p "ngit-sparse")
(defvar ngit-sparse--per-path) ; ngit-sparse
(autoload 'ngit-sparse-after "ngit-sparse")
(autoload 'ngit-sparse-restored "ngit-sparse")
(autoload 'ngit-sparse-withhold "ngit-sparse")
(autoload 'ngit-sparse-mark-entry "ngit-sparse")

(defun ngit-index-entries (repo) (aref (ngit-read-index repo) 0))

(defun ngit-index-cache-tree (index)
  "Return INDEX's cache-tree table (see `ngit--parse-cache-tree'), or nil."
  (let ((tree (aref index 3)))
    ;; NeLisp hash tables also satisfy consp; only raw ranges need parsing.
    (if (and (consp tree) (not (hash-table-p tree)))
        (aset index 3
              (let ((table (make-hash-table :test 'equal)))
                (when (> (cdr tree) 0)
                  (ngit--parse-cache-tree (aref index 1) (car tree)
                                          (+ (car tree) (cdr tree)) table ""))
                ;; Never trust a cache-tree node covering unmerged entries.
                ;; Other subtrees retain their fast path.
                (dolist (e (aref index 9))
                  (let ((name (aref e 0)) (pos 0) (slash nil))
                    (remhash "" table)
                    (while (setq slash (ngit--byte-pos name ?/ pos))
                      (remhash (substring name 0 (1+ slash)) table)
                      (setq pos (1+ slash)))))
                table))
      tree)))

(defun ngit-index-group (entries pos)
  "Return (NEXT . STAGES) for the unmerged path at POS in ENTRIES.
STAGES is a four-slot vector indexed by stage, with nil for absent sides."
  (let* ((name (aref (aref entries pos) 0))
         (stages (make-vector 4 nil)) (n (length entries)))
    (while (and (< pos n) (string= name (aref (aref entries pos) 0)))
      (let ((e (aref entries pos))) (aset stages (aref e 3) e))
      (setq pos (1+ pos)))
    (cons pos stages)))

(defun ngit-index-stage-mask (stages)
  "Return git's three-bit presence mask for STAGES."
  (logior (if (aref stages 1) 1 0) (if (aref stages 2) 2 0)
          (if (aref stages 3) 4 0)))

(defun ngit-index-assume-p (index entry)
  "Non-nil when ENTRY of INDEX is marked assume-unchanged.
Commands that compare with the work tree take such an entry as unchanged."
  (let ((pos (aref entry 4)))
    (if pos
        (>= (aref (aref index 1) (+ pos 40 ngit-hash-raw)) 128)
      (memq 'assume-unchanged (aref entry 5)))))

(defun ngit-index-stat (index entry)
  "Return the cached stat data of ENTRY as [CTIME MTIME MTIME-NS INO SIZE]."
  (let ((raw (aref index 1)) (pos (aref entry 4))
        (stat (and (> (length entry) 6) (aref entry 6))))
    (if pos
        (vector (ngit--be32 raw pos) (ngit--be32 raw (+ pos 8)) (ngit--be32 raw (+ pos 12))
                (ngit--be32 raw (+ pos 20)) (ngit--be32 raw (+ pos 36)))
      (vector (ngit--be32 stat 0) (ngit--be32 stat 8) (ngit--be32 stat 12)
              (ngit--be32 stat 20) (ngit--be32 stat 36)))))

(defun ngit-index-find (entries name)
  "Return the position of the first entry >= NAME in sorted ENTRIES."
  (let ((lo 0) (hi (length entries)))
    (while (< lo hi)
      (let ((mid (ash (+ lo hi) -1)))
        (if (string< (aref (aref entries mid) 0) name)
            (setq lo (1+ mid))
          (setq hi mid))))
    lo))

(defun ngit-index-lookup (entries name)
  "Return the stage-0 (or first) entry named NAME, or nil."
  (let ((i (ngit-index-find entries name)))
    (and (< i (length entries))
         (string= (aref (aref entries i) 0) name)
         (aref entries i))))

(defun ngit-index-dir-p (entries dir)
  "Non-nil when some entry lies under DIR (which ends in \"/\")."
  (let ((i (ngit-index-find entries dir)))
    (and (< i (length entries))
         (string-prefix-p dir (aref (aref entries i) 0)))))

(defun ngit--file-mtime (file)
  (let ((m (file-attribute-modification-time (file-attributes file))))
    ;; (HIGH LOW USEC PSEC) or (TICKS . HZ); reduce to seconds and nanoseconds.
    (cond ((and (consp m) (integerp (cdr m)) (not (listp (cdr m))))
           (let ((ticks (car m)) (hz (cdr m)))
             (cons (/ ticks hz) (/ (* (mod ticks hz) 1000000000) hz))))
          ((consp m)
           (cons (+ (ash (nth 0 m) 16) (nth 1 m))
                 (+ (* 1000 (or (nth 2 m) 0)) (/ (or (nth 3 m) 0) 1000))))
          (t (cons (truncate (float-time m)) 0)))))

(provide 'ngit-index)

;;; ngit-index.el ends here
