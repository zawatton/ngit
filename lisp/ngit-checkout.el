;;; ngit-checkout.el --- checkout index and tree paths -*- lexical-binding: t; -*-

;;; Commentary:

;; Path checkout and the work-tree update primitive shared by hard reset.
;; Checkout uses work-tree attributes with an index fallback; hard reset
;; dynamically selects index-first attributes while installing its target
;; entries in the repository index.

;;; Code:

(require 'ngit-command-paths)
(require 'ngit-log)
(require 'ngit-add)
(require 'ngit-write)

(defvar ngit--checkout-attr-direction 'worktree-first
  "Attribute source order for work-tree writes.
Hard reset binds this to `index-first'; path checkout uses worktree first.")

(defvar ngit--checkout-attr-cache nil)

(defvar ngit--checkout-attr-removed nil
  "Attribute preimages removed from the index during patch checkout.")

(defvar ngit--checkout-attr-target nil
  "Planned worktree entries used as the source of checkout attributes.")

(defconst ngit--checkout-sys-write 1)
(defconst ngit--checkout-o-wronly-creat-excl-cloexec #o2000301)

(defvar ngit-submodule-recursing nil
  "Non-nil when the running command moves submodules with the superproject.")
(declare-function ngit-submodule-recurse-plan "ngit-submodule-recurse"
                  (repo old removed writes all force style &optional rev))
(declare-function ngit-submodule-recurse-remove "ngit-submodule-recurse" (plan))
(declare-function ngit-submodule-recurse-update "ngit-submodule-recurse" (plan))

(defun ngit--recurse-args (repo args)
  "Split --recurse-submodules off ARGS: return (RECURSE . REST).
Without the option submodule.recurse of REPO decides."
  (let (flag rest)
    (while args
      (let ((a (pop args)))
        (cond ((equal a "--") (setq rest (append (reverse (cons a args)) rest) args nil))
              ((equal a "--recurse-submodules") (setq flag 'yes))
              ((equal a "--no-recurse-submodules") (setq flag 'no))
              ((string-prefix-p "--recurse-submodules=" a)
               (let ((value (downcase (substring a 21))))
                 (cond ((member value '("yes" "true" "on" "1")) (setq flag 'yes))
                       ((member value '("no" "false" "off" "0" "")) (setq flag 'no))
                       (t (ngit--die "fatal: bad recurse-submodules argument: %s"
                                     (substring a 21))))))
              (t (push a rest)))))
    (cons (if flag (eq flag 'yes) (ngit-config-bool repo "submodule.recurse" nil))
          (nreverse rest))))

(defun ngit--submodule-plan (&rest args)
  "`ngit-submodule-recurse-plan' with ARGS, when the command recurses."
  (when ngit-submodule-recursing
    (require 'ngit-submodule-recurse)
    (apply #'ngit-submodule-recurse-plan args)))

(defun ngit--submodule-remove (moves)
  (when moves (ngit-submodule-recurse-remove moves)))

(defvar ngit--submodule-failed nil
  "Non-nil when a submodule could not be updated.")

(defun ngit--submodule-update (moves)
  (when (and moves (ngit-submodule-recurse-update moves))
    (setq ngit--submodule-failed t)))

(defun ngit--gitlink-obstructions (repo old paths)
  "Return the files in submodule directories that PATHS would overwrite.
OLD is the index entry vector.  Such files are untracked in REPO, but the
untracked walk does not enter the directory of a gitlink."
  (let (found)
    (dolist (path paths)
      (let ((start 0) (inside nil) (slash nil) (done nil))
        (while (and (not done) (setq slash (ngit--byte-pos path ?/ start)))
          (let* ((prefix (substring path 0 slash))
                 (entry (and (not inside) (ngit-index-lookup old prefix))))
            (cond
             (entry (when (= (aref entry 2) ngit-mode-gitlink)
                      (setq inside t)
                      (ngit-wt-setup (ngit-repo-toplevel repo))))
             (inside
              (let ((st (and (ngit--checkout-leading-clear-p prefix)
                             (ngit-wt-lstat prefix))))
                (when (and st (/= (ngit-wt-mode st) ngit-mode-tree))
                  (push prefix found)
                  (setq done t)))))
            (setq start (1+ slash))))
        (when (and inside (not done)
                   (ngit--checkout-leading-clear-p path)
                   (ngit-wt-lstat path))
          (push path found))))
    (delete-dups found)))

(defun ngit--keep-displaced (removed targets)
  "Drop from REMOVED what a path checkout of TARGETS leaves in place.
An index entry that gives way to a gitlink, or a gitlink that gives way to
files, is not removed from the work tree."
  (if (null removed)
      removed
    (seq-remove
     (lambda (old)
       (let ((path (aref old 0))
             (link (= (aref old 2) ngit-mode-gitlink)))
         (seq-some (lambda (new)
                     (or (and (= (aref new 2) ngit-mode-gitlink)
                              (string-prefix-p (concat (aref new 0) "/") path))
                         (and link (string-prefix-p (concat path "/") (aref new 0)))))
                   targets)))
     removed)))

(defvar ngit--checkout-attr-fallback nil
  "Prior index entries consulted for attribute files missing from the target.")

(defun ngit--checkout-index-attr-data (repo name)
  (let ((e (unless (member name ngit--checkout-attr-removed)
             (or (ngit-index-lookup (or ngit--checkout-attr-target (ngit-index-entries repo)) name)
                 (and ngit--checkout-attr-fallback
                      (ngit-index-lookup ngit--checkout-attr-fallback name))))))
    (when (and e (= (aref e 3) 0)
               (= (logand (aref e 2) #o170000) #o100000))
      (let ((obj (ngit-read-object repo (aref e 1))))
        (and (eq (car obj) 'blob) (cdr obj))))))

(defun ngit--checkout-worktree-attr-data (repo name)
  (let* ((top (ngit-repo-toplevel repo))
         (file (and top (expand-file-name (decode-coding-string name 'utf-8) top))))
    (and file (ngit--worktree-nofollow-p file name)
         (file-regular-p file) (ngit--read-worktree-file file name))))

(defun ngit--checkout-attr-data (repo name)
  (if (eq ngit--checkout-attr-direction 'index-first)
      (or (ngit--checkout-index-attr-data repo name)
          (ngit--checkout-worktree-attr-data repo name))
    (or (ngit--checkout-worktree-attr-data repo name)
        (ngit--checkout-index-attr-data repo name))))

(defun ngit--checkout-attr-stack (repo dir)
  "Return checkout attribute rules for DIR, highest precedence first."
  (or (and ngit--checkout-attr-cache (gethash dir ngit--checkout-attr-cache))
      (let ((stack
             (if (string= dir "")
                 (let* ((global (ngit-read-attr-file (ngit--attr-global-file repo) ""))
                        (data (ngit--checkout-attr-data repo ".gitattributes"))
                        (root (and data (ngit--parse-attr-data data "" ".gitattributes")))
                        (info (ngit-read-attr-file
                               (expand-file-name "info/attributes" (ngit-repo-commondir repo)) "")))
                   (ngit--attr-make-stack info root global))
               (let* ((parent-dir (or (file-name-directory (substring dir 0 -1)) ""))
                      (parent (ngit--checkout-attr-stack repo parent-dir))
                      (name (concat dir ".gitattributes"))
                      (data (ngit--checkout-attr-data repo name)))
                 (ngit--attr-extend-stack parent (and data (ngit--parse-attr-data data dir name)))))))
        (when ngit--checkout-attr-cache (puthash dir stack ngit--checkout-attr-cache))
        stack)))

(defun ngit--checkout-attrs (repo path names)
  (ngit--attrs #'ngit--checkout-attr-stack repo path names))

(defun ngit--checkout-smudge (repo path data)
  "Convert DATA using the destination's checkout attributes."
  (ngit-convert-to-worktree repo path data #'ngit--checkout-attr-stack))

(defvar ngit--checkout-leading-cache nil
  "Operation-local cache of leading directory checks, cleared on mutations.")

(defun ngit--checkout-leading-clear-p (path)
  "Non-nil when every existing leading component of PATH is a directory."
  (let* ((dir (file-name-directory path))
         (cached (and ngit--checkout-leading-cache dir
                      (gethash dir ngit--checkout-leading-cache))))
    (if cached
        (eq cached 'clear)
      (let ((start 0) (slash nil) (clear t))
        (while (and clear (setq slash (ngit--byte-pos path ?/ start)))
          (let ((st (ngit-wt-lstat (substring path 0 slash))))
            (when (and st (/= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
              (setq clear nil)))
          (setq start (1+ slash)))
        (when (and ngit--checkout-leading-cache dir)
          (puthash dir (if clear 'clear 'blocked) ngit--checkout-leading-cache))
        clear))))

(defun ngit--checkout-delete-path (repo path st)
  "Delete PATH itself without following it.  Directories must be empty."
  (when (ngit-windows-p) (ngit-win-validate-worktree-path path))
  (let ((abs (expand-file-name (decode-coding-string path 'utf-8)
                               (ngit-repo-toplevel repo))))
    (if (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)
        (ngit-delete-directory abs)
      (ngit-delete-file abs))))

(defun ngit--checkout-leading-dirs (repo path)
  "Create PATH's leading directories, replacing file and symlink blockers."
  (when (ngit-windows-p) (ngit-win-validate-worktree-path path))
  (let ((start 0) (slash nil) (top (ngit-repo-toplevel repo)))
    (while (setq slash (ngit--byte-pos path ?/ start))
      (let* ((prefix (substring path 0 slash))
             (st (ngit-wt-lstat prefix)))
        (when (and st (/= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
          (ngit--checkout-delete-path repo prefix st)
          (setq st nil))
        (unless st
          (ngit-make-directory (expand-file-name (decode-coding-string prefix 'utf-8) top))))
      (setq start (1+ slash)))))

(defun ngit--checkout-entry-data (repo entry)
  (let ((obj (ngit-read-object repo (aref entry 1))))
    (unless (eq (car obj) 'blob)
      (error "fatal: object %s is not a blob" (ngit-hex (aref entry 1))))
    (cdr obj)))

(defun ngit--checkout-write-file (path data mode)
  "Create work-tree PATH exclusively with DATA and creation MODE."
  (if (ngit-windows-p)
      (ngit-win-write-file (ngit-wt-absolute path) data t nil)
   (let ((fd (syscall-direct ngit-native--sys-open (ngit-wt--set-path path)
                            ngit--checkout-o-wronly-creat-excl-cloexec
                            (ngit-native-creation-mode mode) 0 0 0)))
    (when (< fd 0)
      (error "ngit: cannot create %s (errno %d)" path (- fd)))
    (unwind-protect
        (let* ((owner (ngit-native--buffer 0 (length data)))
               (addr (nl-ffi-memory-address owner))
               (done 0))
          (ptr-write-bytes addr data)
          (while (< done (length data))
            (let ((n (syscall-direct ngit--checkout-sys-write fd (+ addr done)
                                     (- (length data) done) 0 0 0)))
              (when (<= n 0)
                (error "ngit: cannot write %s (errno %d)" path (if (< n 0) (- n) 0)))
              (setq done (+ done n)))))
      (syscall-direct ngit-native--sys-close fd 0 0 0 0 0)))))

(autoload 'ngit-worktree-replace-directory "ngit-worktree-shape")

(defvar ngit--checkout-symlinks-memo nil
  "Cons of a parsed config cache and its core.symlinks value.")

(defun ngit--checkout-symlinks (repo)
  "Return core.symlinks, looked up once for each parsed configuration."
  (if (and ngit--config-cache
           (eq (car ngit--checkout-symlinks-memo) ngit--config-cache)
           (eq (car ngit--config-cache) repo))
      (cdr ngit--checkout-symlinks-memo)
    (let ((value (ngit-config-bool repo "core.symlinks" t)))
      (setq ngit--checkout-symlinks-memo (cons ngit--config-cache value))
      value)))

(defun ngit-checkout-entry (repo entry &optional overwrite-directory raw-data)
  "Write ENTRY and return a refreshed entry.
OVERWRITE-DIRECTORY allows a nonempty directory at the destination.
RAW-DATA supplies already prepared work-tree bytes for a regular file."
  (when (ngit-windows-p) (ngit-win-validate-worktree-path (aref entry 0)))
  (when ngit--checkout-leading-cache (clrhash ngit--checkout-leading-cache))
  (when (and (ngit-windows-p) (= (aref entry 2) ngit-mode-symlink))
    (error "ngit: Windows symbolic link checkout is unsupported"))
  (let* ((path (aref entry 0)) (mode (aref entry 2))
         (fmt (logand mode #o170000))
         (top (ngit-repo-toplevel repo))
         ;; Only directories and links need the Lisp name; expanding it for
         ;; every file is costly.
         (abs (and (memq fmt (list ngit-mode-gitlink ngit-mode-symlink))
                   (expand-file-name (decode-coding-string path 'utf-8) top)))
         (symlinks (ngit--checkout-symlinks repo)))
    (ngit-wt-setup top)
    (ngit--checkout-leading-dirs repo path)
    (let ((st (ngit-wt-lstat path)))
      (unless (and (= fmt ngit-mode-gitlink) st
                   (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
        (when st
          (if (and overwrite-directory
                   (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
              (ngit-worktree-replace-directory repo path)
            (ngit--checkout-delete-path repo path st)))))
    (cond
     ((= fmt ngit-mode-gitlink)
      (unless (ngit-wt-lstat path) (ngit-make-directory abs)))
     ((and (= fmt ngit-mode-symlink) symlinks)
      (make-symbolic-link (decode-coding-string (ngit--checkout-entry-data repo entry) 'utf-8) abs))
     (t
      (let ((data (or raw-data (ngit--checkout-entry-data repo entry))))
        (when (and (not raw-data) (= fmt #o100000))
          (setq data (ngit--checkout-smudge repo path data)))
        (ngit--checkout-write-file
         path data (if (= mode #o100755) #o777 #o666)))))
    (let ((st (or (ngit-wt-lstat path) (error "ngit: checkout did not create %s" path))))
      (ngit-make-entry path (aref entry 1) mode (ngit-wt-stat-block mode) (aref entry 5)))))

(defun ngit--checkout-stat-clean-p (repo index entry &optional options)
  "Check ENTRY's mode, stat data and racy contents against INDEX.
OPTIONS, when non-nil, is [FILEMODE SYMLINKS] with work-tree setup done."
  (unless options (ngit-wt-setup (ngit-repo-toplevel repo)))
  (let ((pos (aref entry 4)) (raw (aref index 1))
        (mode (aref entry 2))
        (filemode (if options (aref options 0)
                    (ngit-config-bool repo "core.filemode" t))))
    (and pos (ngit--checkout-leading-clear-p (aref entry 0))
         (let ((st (ngit-entry-lstat index entry)))
           (and st
                (let ((wmode (ngit-wt-mode st)))
                  (when (or (and (not filemode)
                                 (= (logand mode #o170000) #o100000)
                                 (= (logand wmode #o170000) #o100000))
                            (and (= mode ngit-mode-symlink) (= wmode #o100644)
                                 (not (if options (aref options 1)
                                        (ngit-config-bool repo "core.symlinks" t))))
                            (and (= mode ngit-mode-gitlink) (= wmode ngit-mode-tree)))
                    (setq wmode mode))
                  (and (= wmode mode)
                       (ngit--stat-match-p raw pos st)
                       (or (= mode ngit-mode-gitlink)
                           (/= 0 (logand (aref st 2) #xffffffff))
                           (equal (aref entry 1) (ngit-unhex ngit-hash-empty-blob)))
                       (not (ngit--racily-modified-p repo index entry filemode)))))))))

(defun ngit--checkout-stat-identical-p (index entry)
  "After a clean stat check, test the remaining on-disk stat fields."
  (let ((raw (aref index 1)) (pos (aref entry 4))
        (sa (nl-ffi-memory-address ngit-wt--stat)))
    (and (= (ngit--be32 raw (+ pos 16)) (logand (ptr-read-u64 sa 0) #xffffffff))
         (= (ngit--be32 raw (+ pos 28)) (ptr-read-u32 sa 28))
         (= (ngit--be32 raw (+ pos 32)) (ptr-read-u32 sa 32)))))

(defun ngit--checkout-content-clean-p (repo index entry)
  "Compare ENTRY to canonical work-tree content as in refresh_cache_ent."
  (let* ((path (aref entry 0)) (mode (aref entry 2))
         (fmt (logand mode #o170000))
         (symlinks (ngit-config-bool repo "core.symlinks" t)))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (and (ngit--checkout-leading-clear-p path)
         (let ((st (ngit-wt-lstat path)))
           (and st
                (cond
                 ((= fmt ngit-mode-gitlink)
                  (and (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)
                       (let ((head (ngit--gitlink-head repo path)))
                         (or (null head) (equal head (aref entry 1))))))
                 ((= fmt ngit-mode-symlink)
                  (if symlinks
                      (and (= (logand (aref st 0) ngit-s-ifmt) ngit-s-iflnk)
                           (equal (ngit-wt-readlink path)
                                  (ngit--checkout-entry-data repo entry)))
                    (and (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifreg)
                         (equal (ngit-wt-read path (aref st 2))
                                (ngit--checkout-entry-data repo entry)))))
                 (t
                  (and (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifreg)
                       (or (eq (/= 0 (logand (aref st 0) #o100)) (= mode #o100755))
                           (not (ngit-config-bool repo "core.filemode" t)))
                       (let* ((pos (aref entry 4))
                              (size (if pos (ngit--be32 (aref index 1) (+ pos 36)) 0)))
                         (and (or (= size 0) (= size (logand (aref st 2) #xffffffff)))
                              (equal (ngit-hash-blob (ngit-wt-content repo path st))
                                     (aref entry 1))))))))))))

(defvar ngit--invocation-directory)

(defun ngit--unlink-entry (repo entry &optional warn)
  "Delete ENTRY's work-tree path and now-empty parent directories safely."
  (when ngit--checkout-leading-cache (clrhash ngit--checkout-leading-cache))
  (let ((path (aref entry 0)) (top (ngit-repo-toplevel repo)))
    (ngit-wt-setup top)
    (when (ngit--checkout-leading-clear-p path)
      (let ((st (ngit-wt-lstat path)))
        (when st
          (if (and (/= (aref entry 2) ngit-mode-gitlink)
                   (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
              (when (if (functionp warn) (funcall warn path) warn)
                (ngit-native-write-stderr
                 (format "warning: unable to unlink '%s': Is a directory\n" path)))
            (condition-case err
                (ngit--checkout-delete-path repo path st)
              (file-error
               (ngit-native-write-stderr
                (format "warning: unable to %s '%s': %s\n"
                       (if (= (aref entry 2) ngit-mode-gitlink) "rmdir" "unlink") path
                        (or (nth 2 err) (error-message-string err)))))))))
      (let ((slash (let ((i (1- (length path))))
                     (while (and (>= i 0) (/= (aref path i) ?/)) (setq i (1- i))) i))
            (cwd (or ngit--invocation-directory default-directory)))
        (while (>= slash 0)
          (let ((dir (expand-file-name (decode-coding-string (substring path 0 slash) 'utf-8) top)))
            (if (equal (file-name-as-directory dir) cwd)
                (setq slash -1)
              (condition-case nil
                  (progn
                    (ngit-delete-directory dir)
                    (setq slash
                          (let ((i (1- slash)))
                            (while (and (>= i 0) (/= (aref path i) ?/)) (setq i (1- i)))
                            i)))
                (file-error (setq slash -1))))))))))

(defun ngit--checkout-update-index-stat (index updates)
  "Patch INDEX's old entry stat blocks from (POS . STAT) UPDATES."
  (when updates
    (let ((raw (aref index 1)) (parts nil) (at 0))
      (dolist (one (sort (copy-sequence updates)
                         (lambda (a b) (< (car a) (car b)))))
        (push (substring raw at (car one)) parts)
        (push (cdr one) parts)
        (setq at (+ (car one) 40)))
      (push (substring raw at) parts)
      (aset index 1 (apply #'concat (nreverse parts))))))

(defun ngit--checkout-match-p (items path)
  (eq (ngit-command-path-class items path nil) 'full))

(defun ngit--checkout-item-matches (items path matched)
  (let ((i 0))
    (dolist (item items)
      (when (eq (ngit-command-path-class (list item) path nil) 'full)
        (aset matched i t))
      (setq i (1+ i)))))

(defun ngit--checkout-walk-source (repo tree prefix emit)
  "Visit only source subtrees relevant to `ngit--rv-paths'."
  (dolist (entry (ngit-tree-items repo tree))
    (let* ((mode (nth 0 entry)) (path (concat prefix (nth 1 entry)))
           (dirp (= mode ngit-mode-tree)) (class (ngit-command-path-class ngit--rv-paths path dirp)))
      (cond
       ((and dirp (eq class 'full))
        (ngit--flatten-tree repo (nth 2 entry) (concat path "/") emit))
       ((and dirp class)
        (ngit--checkout-walk-source repo (nth 2 entry) (concat path "/") emit))
       (class (funcall emit path mode (nth 2 entry)))))))

(defun ngit--checkout-source-entries (repo tree items matched)
  (let* ((out nil) (old (ngit-index-entries repo))
         (seen (make-hash-table :test 'equal))
         (ngit--rv-paths items)
         (ngit-pathspec-tree-walk t)
         (emit
          (lambda (path mode bin)
            (unless (gethash path seen)
              (puthash path t seen)
              (let ((old-e (ngit-index-lookup old path)))
                (unless (and old-e (= (aref old-e 3) 0)
                             (not (memq 'ita (aref old-e 5)))
                             (memq 'skip-worktree (aref old-e 5))
                             (= (aref old-e 2) mode) (equal (aref old-e 1) bin))
                  (ngit--checkout-item-matches items path matched)
                  (push (ngit-make-entry path bin mode (make-string 40 0)) out)))))))
    (if (seq-some #'cdr items)
        (ngit--checkout-walk-source repo tree "" emit)
      ;; Literal paths are resolved directly, including directory pathspecs.
      (dolist (item items)
        (let* ((path (car item)) (entry (ngit--literal-entry repo tree path)))
          (when entry
            (if (= (car entry) ngit-mode-tree)
                (ngit--flatten-tree repo (cdr entry)
                                    (if (string= path "") "" (concat path "/")) emit)
              (funcall emit path (car entry) (cdr entry)))))))
    (sort out #'ngit--entry-less)))

(defun ngit--checkout-index-entries (entries items matched)
  "The merged ENTRIES that ITEMS select, noting in MATCHED which items did."
  (let ((out nil) (i 0)
        (ordered (ngit-command-path-ordered
                  items (delete-dups (mapcar (lambda (e) (aref e 0)) entries)))))
    (while (< i (length entries))
      (let ((e (aref entries i)))
        (when (and (= (aref e 3) 0)
                   (or ngit--checkout-skip-bits-ignored
                       (not (memq 'skip-worktree (aref e 5)))))
          (ngit--checkout-item-matches items (aref e 0) matched)
          (when (if ordered (gethash (aref e 0) ordered)
                  (ngit--checkout-match-p items (aref e 0)))
            (push e out))))
      (setq i (1+ i)))
    (nreverse out)))

(defun ngit--checkout-overlay (old targets &optional removed)
  "Overlay sorted TARGETS on OLD, removing only topology conflicts."
  (ngit-index-overlay old targets nil removed))

(defvar ngit--checkout-as-restore nil)
(defvar ngit--checkout-stage-removals nil)
(defvar ngit--checkout-force nil
  "Non-nil under -f: unmerged paths are skipped with a warning.")
(defvar ngit--checkout-recreated 0
  "Number of conflicts which checkout -m recreated.")
(defvar ngit--checkout-skip-bits-ignored nil
  "Non-nil under --ignore-skip-worktree-bits.")
(defvar ngit--checkout-merge-failed nil
  "Non-nil once a merge driver failed for a path of checkout -m.")

(defun ngit--checkout-unresolve (repo index items)
  "Recreate selected conflict stages from resolve-undo, consuming their records."
  (let* ((undo (aref index 8)) (old (aref index 0))
         (root (ngit-ct-root index))
         (pos 0) (limit (length (or undo "")))
         (targets nil) (kept nil) (drop (make-hash-table :test 'equal)))
    (while (< pos limit)
      (let* ((start pos) (nul (ngit--byte-pos undo 0 pos))
             (name (substring undo pos nul)) (current (ngit-index-lookup old name))
             (selected (and (or (null current) (= (aref current 3) 0))
                            (ngit--checkout-match-p items name)))
             (modes (make-vector 4 0)))
        (setq pos (1+ nul))
        (dotimes (i 3)
          (setq nul (ngit--byte-pos undo 0 pos))
          (aset modes (1+ i) (string-to-number (substring undo pos nul) 8))
          (setq pos (1+ nul)))
        (dotimes (i 3)
          (let* ((stage (1+ i)) (mode (aref modes stage)))
            (unless (= mode 0)
              (when selected
                (let ((entry (ngit-make-entry name (substring undo pos (+ pos ngit-hash-raw)) mode
                                               (concat (make-string 24 0) (ngit--be32-bytes mode)
                                                       (make-string 12 0)))))
                  (aset entry 3 stage)
                  (push entry targets)))
              (setq pos (+ pos ngit-hash-raw)))))
        (if selected (progn (puthash name t drop) (when root (ngit-ct-invalidate root name)))
          (push (substring undo start pos) kept))))
    (when targets
      (aset index 8 (apply #'concat (nreverse kept)))
      (aset index 0 (ngit-index-overlay old targets drop)))
    (aref index 0)))

(defun ngit--checkout-conflict-entry (repo path stages style)
  "Recreate a work-tree conflict from the index's three versions.
Return nil after reporting a failed merge driver (checkout_merged)."
  (require 'ngit-merge-driver)
  (let* ((base (aref stages 1)) (ours (aref stages 2)) (theirs (aref stages 3))
         (merged (ngit-ll-merge repo path
                                (if base (ngit--checkout-entry-data repo base) "")
                                (ngit--checkout-entry-data repo ours)
                                (ngit--checkout-entry-data repo theirs)
                                '("base" "ours" "theirs") :style (intern style))))
    (when (eq (car merged) 'binary)
      (ngit-native-write-stderr (concat "warning: Cannot merge binary files: " path " (ours vs. theirs)\n")))
    (if (or (eq (car merged) 'error) (null (cdr merged)))
        (progn (ngit-native-write-stderr (format "error: path '%s': cannot merge\n" path))
               (setq ngit--checkout-merge-failed t)
               nil)
      (ngit-make-entry path (ngit-write-object repo "blob" (cdr merged)) (aref ours 2)
                       (make-string 40 0)))))

(defvar ngit--checkout-unmerged-errors nil
  "Messages for the unmerged paths which cannot be checked out.")

(defun ngit--checkout-unmerged-targets (repo old items matched stage merge style overlay)
  "Preflight selected unmerged entries and return their work-tree versions."
  (let ((i 0) (targets nil) (errors nil)
        (ordered 'unread))
    (while (< i (length old))
      (let* ((e (aref old i)) (path (aref e 0)))
        (if (= (aref e 3) 0) (setq i (1+ i))
          (let* ((group (ngit-index-group old i)) (stages (cdr group)))
            (setq i (car group))
            (when (eq ordered 'unread)
              (setq ordered (ngit-command-path-ordered
                             items (delete-dups (mapcar (lambda (e) (aref e 0)) old)))))
            (when (if ordered (gethash path ordered) (ngit--checkout-match-p items path))
              (ngit--checkout-item-matches items path matched)
              (cond
               (stage
                (if (aref stages stage) (push (aref stages stage) targets)
                  (if (not overlay)
                      (push e ngit--checkout-stage-removals)
                    (push (format "error: path '%s' does not have %s version\n" path (if (= stage 2) "our" "their")) errors))))
               (merge
                (if (and (aref stages 2) (aref stages 3))
                    (let ((entry (ngit--checkout-conflict-entry repo path stages style)))
                      (when entry
                        (setq ngit--checkout-recreated (1+ ngit--checkout-recreated))
                        (push entry targets)))
                  (push (format "error: path '%s' does not have all necessary versions\n" path) errors)))
               (ngit--checkout-force
                (ngit-native-write-stderr (format "warning: path '%s' is unmerged\n" path)))
               (t (push (format "error: path '%s' is unmerged\n" path) errors))))))))
    ;; The caller reports these after any unmatched path.
    (setq ngit--checkout-unmerged-errors (nreverse errors))
    (nreverse targets)))

(defun ngit--checkout-parse (repo args &optional resolution)
  "Return (TREE SOURCE PATHS EXPLICIT QUIET) for checkout ARGS."
  (let ((quiet nil) (before nil) (after nil) (explicit nil) (overlay t) (stage nil) (merge nil) (force nil) (skip-bits nil)
        (style (or (ngit-config-get repo "merge.conflictstyle") "merge")))
    (while args
      (setq args (ngit--short-options args "checkout" "qfm23" "" nil))
      (let ((a (pop args)))
        (cond ((string= a "--") (setq explicit t after args args nil))
              ((ngit--end-of-options-p a)
               (let ((separator (member "--" args)))
                 (dolist (operand args)
                   (unless (or explicit (equal operand "--")) (push operand before))
                   (when (equal operand "--") (setq explicit t)))
                 (setq after (cdr separator) args nil)))
              ((member a '("-q" "--quiet")) (setq quiet t))
              ((string= a "--no-quiet") (setq quiet nil))
              ((string= a "--no-merge") (setq merge nil))
              ((string= a "--no-force") (setq force nil))
              ((member a '("--progress" "--no-progress" "--overwrite-ignore"
                           "--no-overwrite-ignore" "--ignore-other-worktrees"
                           "--no-ignore-other-worktrees"))
               nil)
              ((string= a "--ignore-skip-worktree-bits") (setq skip-bits t))
              ((string= a "--no-ignore-skip-worktree-bits") (setq skip-bits nil))
              ((string= a "--overlay") (setq overlay t))
              ((string= a "--no-overlay") (setq overlay nil))
              ((member a '("-2" "--ours")) (setq stage 2))
              ((member a '("-3" "--theirs")) (setq stage 3))
              ((member a '("-m" "--merge")) (setq merge t))
              ((string-prefix-p "--conflict=" a)
               (setq merge t style (substring a 11))
               (unless (member style '("merge" "diff3" "zdiff3"))
                 (ngit--die-with 129 "error: unknown conflict style '%s'" style)))
              ((member a '("-f" "--force")) (setq force t))
              ((member a '("--guess" "--no-guess")) nil)
              ((and (not (string= a "-")) (string-prefix-p "-" a))
               (ngit--die-with 129 "error: checkout option '%s' is not supported" a))
              (t (push a before)))))
    (when (or (and stage merge) (and force (or stage merge)))
      (ngit--die "fatal: %s: --ours/--theirs, --force and --merge are incompatible when\nchecking out of the index."
                 (if ngit--checkout-as-restore "git restore" "git checkout")))
    (unless (member style '("merge" "diff3" "zdiff3"))
      (ngit--die "fatal: unknown style '%s' given for 'merge.conflictstyle'" style))
    (let ((result (append (or resolution (list nil nil (if explicit after (nreverse before)) explicit))
                          (list quiet))))
      (when (and (car result) (or stage merge))
        (ngit--die "fatal: '--merge', '--ours', or '--theirs' cannot be used when checking out of a tree"))
      (append result (list overlay stage merge style skip-bits force)))))

(defun ngit--checkout-path-command (repo args &optional resolution)
  (let* ((parsed (ngit--checkout-parse repo args resolution))
         (tree (nth 0 parsed)) (source (nth 1 parsed))
         (paths (nth 2 parsed)) (explicit (nth 3 parsed)) (quiet (nth 4 parsed))
         (overlay (nth 5 parsed)) (stage (nth 6 parsed)) (merge (nth 7 parsed)) (style (nth 8 parsed))
         (ngit--checkout-stage-removals nil)
         (ngit--checkout-merge-failed nil)
         (ngit--checkout-recreated 0)
         (ngit--checkout-force (nth 10 parsed))
         (ngit--checkout-skip-bits-ignored (nth 9 parsed)))
    (when (member "" paths)
      (ngit--die "fatal: empty string is not a valid pathspec. please use . instead if you meant to match all paths"))
    (unless paths
      (if stage
          (ngit--die "fatal: '--ours/--theirs' needs the paths to check out")
        (ngit--die-with 1 "fatal: you must specify path(s) to restore")))
    (let* ((items (ngit-command-path-items repo paths))
           (matched (vconcat (mapcar (lambda (item)
                                       (and (not tree) (vectorp (car item))
                                            (aref (car item) 4))) items)))
           (index (ngit-read-index repo))
           (old (if (and merge (not tree) (aref index 8))
                    (ngit--checkout-unresolve repo index items)
                  (aref index 0)))
           (targets (if tree
                        (ngit--checkout-source-entries repo tree items matched)
                      (ngit--checkout-index-entries old items matched)))
           (selected (and tree (not overlay) (ngit--checkout-index-entries old items matched)))
           ;; The source tree is read by plain matching, the work tree written
           ;; in one pass over the new index.  Targets from the index have
           ;; been through that pass.
           (ordered (and tree
                         (ngit-command-path-ordered
                          items
                          (let ((names (mapcar (lambda (e) (aref e 0)) targets)))
                            (if overlay names
                              (sort (delete-dups
                                     (append (mapcar (lambda (e) (aref e 0)) old) names))
                                    #'string<))))))
           (mi 0) (misses nil))
      (unless tree
        (setq targets (append targets (ngit--checkout-unmerged-targets repo old items matched stage merge style overlay))))
      ;; Exclusions count as matched only beside a matching positive item.
      (unless (or tree (let ((i -1))
                         (seq-some (lambda (item)
                                     (setq i (1+ i))
                                     (and (aref matched i)
                                          (not (and (vectorp (car item)) (aref (car item) 4)))))
                                   items)))
        (fillarray matched nil))
      (dolist (path paths)
        (unless (aref matched mi)
          (push (format "error: pathspec '%s' did not match any file(s) known to git\n" path) misses))
        (setq mi (1+ mi)))
      (when misses
        (ngit-native-write-stderr (apply #'concat (nreverse misses)))
        (ngit--die-with 1 ""))
      (when (and (not tree) ngit--checkout-unmerged-errors)
        (ngit-native-write-stderr (apply #'concat ngit--checkout-unmerged-errors))
        (ngit--die-with 1 ""))
      (let* ((removed ngit--checkout-stage-removals)
             (drop (and tree (not overlay) (make-hash-table :test 'equal)))
             (_ (when drop
                  (dolist (e selected)
                    (unless (or (seq-find (lambda (target) (string= (aref target 0) (aref e 0))) targets)
                                (and ordered (not (gethash (aref e 0) ordered))))
                      (puthash (aref e 0) t drop)
                      (push e removed)))))
             (entries (if tree
                          (ngit-index-overlay old targets drop (lambda (e) (push e removed)))
                        old))
             (root (ngit-ct-root index))
             (checked (make-hash-table :test 'eql))
             (updates nil) (count 0)
             (_ (progn (ngit-win-validate-worktree-records old)
                       (ngit-win-validate-worktree-records removed)
                       (ngit-win-validate-worktree-records targets)
                       (ngit-win-validate-worktree-records entries)))
             (_ (setq removed (ngit--keep-displaced removed targets)))
             (moves (ngit--submodule-plan
                     repo old (mapcar (lambda (e) (aref e 0)) removed)
                     (if ordered
                         (seq-filter (lambda (e) (gethash (aref e 0) ordered)) targets)
                       targets)
                     nil t 'path))
             (lock (ngit-repo-lock repo (ngit-index-file repo)))
             (ngit--checkout-attr-cache (make-hash-table :test 'equal)))
        (unwind-protect
            (progn
              (ngit--submodule-remove moves)
              ;; Topology conflicts disappear from the overlay.  Remove
              ;; their tracked work-tree paths before creating replacements.
              (dolist (e (sort (delete-dups removed) #'ngit--entry-less))
                (when root (ngit-ct-invalidate root (aref e 0)))
                (ngit--unlink-entry repo e))
              (aset index 0 entries)
              (dolist (target targets)
               (if (and ordered (not (gethash (aref target 0) ordered)))
                   ;; In the source tree but not in the pass: index only.
                   (let* ((name (aref target 0)) (old-e (ngit-index-lookup old name)))
                     (if (and old-e (= (aref old-e 3) 0) (not (memq 'ita (aref old-e 5)))
                              (= (aref old-e 2) (aref target 2))
                              (equal (aref old-e 1) (aref target 1)))
                         (aset entries (ngit-index-find entries name) old-e)
                       (aset target 6 (concat (make-string 24 0) (ngit--be32-bytes (aref target 2))
                                              (make-string 12 0)))
                       (when root (ngit-ct-invalidate root name))))
                (let* ((name (aref target 0))
                       (pos (ngit-index-find entries name))
                       (old-pos (ngit-index-find old name))
                       (old-e (and (< old-pos (length old)) (aref old old-pos)))
                       (same (and old-e (= (aref old-e 3) 0)
                                  (not (memq 'ita (aref old-e 5)))
                                  (string= (aref old-e 0) name)
                                  (= (aref old-e 2) (aref target 2))
                                  (equal (aref old-e 1) (aref target 1))))
                       (stat-clean (and same (ngit--checkout-stat-clean-p repo index old-e)))
                       (fresh (if stat-clean
                                  (ngit-make-entry name (aref target 1) (aref target 2)
                                                   (ngit-wt-stat-block (aref target 2))
                                                   (aref target 5))
                                (setq count (1+ count))
                                (ngit-checkout-entry repo target t))))
                  (if (and (not tree) old-e (/= (aref old-e 3) 0)) nil
                  (if (and same (aref old-e 4))
                      (progn
                        (push (cons (aref old-e 4) (aref fresh 6)) updates)
                        (puthash (aref old-e 4) t checked)
                        (aset entries pos old-e))
                    (aset entries pos fresh)
                    (when root (ngit-ct-invalidate root name)))))))
              (ngit--submodule-update moves)
              (ngit--checkout-update-index-stat index updates)
              (ngit-commit-lock lock (ngit-index-bytes repo index entries root checked))
              (setq lock nil)
              (aset repo 6 nil))
          (when lock (ngit-unlock lock)))
        (when ngit--submodule-failed (ngit--die-with 255 ""))
        (when (and (not quiet) (not explicit))
          (when (> ngit--checkout-recreated 0)
            (ngit-native-write-stderr
             (format "Recreated %d merge conflict%s\n" ngit--checkout-recreated
                     (if (= ngit--checkout-recreated 1) "" "s")))
            (setq count (- count ngit--checkout-recreated)))
          (when (or tree (> count 0) (= ngit--checkout-recreated 0))
            (ngit-native-write-stderr
             (format "Updated %d %s from %s\n" count
                     (if (= count 1) "path" "paths")
                     (if tree (ngit-abbrev repo source) "the index")))))
        (let ((status
               (let ((head (ngit-resolve-ref repo "HEAD")))
                 (unless ngit--checkout-as-restore (ngit-hook-run repo "post-checkout"
                                (list (or head ngit-hash-null)
                                      (or head ngit-hash-null) "0"))))))
          ;; checkout_paths ors in checkout_merged's -1.
          (if ngit--checkout-merge-failed 255 status))))))

(defun ngit-cmd-checkout (repo args)
  "Run checkout, loading branch switching only when this command needs it."
  (require 'ngit-switch)
  (ngit-dispatch-checkout repo args))

(provide 'ngit-checkout)

;;; ngit-checkout.el ends here
