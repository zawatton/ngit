;;; ngit-read-tree.el --- Merge trees into the index -*- lexical-binding: t; -*-

(autoload 'ngit-sparse-mark-index "ngit-sparse")
(require 'ngit-reset)
(require 'ngit-worktree-unpack)
(require 'ngit-add)
(eval-when-compile (require 'subr-x))

(declare-function ngit--option-help "ngit-cli" (command))
(declare-function ngit--option-missing "ngit-cli" (command arg))

(defvar ngit-sparse--per-path) ; ngit-sparse

(defvar ngit-read-tree--sparse nil
  "Matcher of the sparse checkout that the current read-tree applies.")

(defun ngit-read-tree--ancestors (path visit)
  (let ((start 0) slash)
    (while (setq slash (ngit--byte-pos path ?/ start))
      (funcall visit (substring path 0 slash))
      (setq start (1+ slash)))))

(defun ngit-read-tree--validate-path (path)
  (when (seq-some (lambda (part)
                    (member (downcase part) '("" "." ".." ".git")))
                  (split-string path "/"))
    (ngit--die "error: invalid path '%s'" path))
  (when (ngit-windows-p) (ngit-win-validate-worktree-path path)))

(defun ngit-read-tree--tree (repo name prefix paths)
  (let* ((empty (equal name (ngit-hex (ngit-unhex ngit-hash-empty-tree))))
         (hex (condition-case _err (if empty name (ngit-rev-parse repo name))
                (ngit-rev-unknown-name (ngit--die "fatal: Not a valid object name %s" name))))
         (tree (cond
                (empty name)
                ;; A full object name is accepted and fails when read.
                ((ngit-hex-p name ngit-hash-hex)
                 (condition-case err (ngit-peel repo hex 'tree t)
                   ((error ngit-fatal)
                    (unless (equal (cadr err) (format "fatal: Not a valid object name %s" hex))
                      (signal (car err) (cdr err)))
                    nil)))
                (t (ngit-peel repo hex 'tree t))))
         (entries (make-hash-table :test 'equal)))
    (unless tree (ngit--die "fatal: failed to unpack tree object %s" name))
    (puthash "" (ngit-unhex tree) entries)
    (unless empty
      (ngit--flatten-tree
     repo (ngit-unhex tree) prefix
     (lambda (path mode bin)
       (ngit-read-tree--validate-path path)
       (puthash path (ngit-make-entry path bin mode
                                     (concat (make-string 24 0) (ngit--be32-bytes mode)
                                             (make-string 12 0))) entries)
       (puthash path t paths)
       (ngit-read-tree--ancestors path
         (lambda (dir) (unless (gethash dir entries) (puthash dir 'directory entries)))))))
    entries))

(defun ngit-read-tree--cache (repo tree)
  (let ((count 0) subs)
    (dolist (item (ngit-tree-items repo tree))
      (if (= (car item) ngit-mode-tree)
          (let ((sub (ngit-read-tree--cache repo (nth 2 item))))
            (setq count (+ count (aref sub 0)))
            (push (cons (nth 1 item) sub) subs))
        (setq count (1+ count))))
    (vector count tree (sort subs (lambda (a b) (ngit--ct-less (car a) (car b)))))))

(defun ngit-read-tree--side (tree path)
  (or (gethash path tree)
      (let (blocked)
        (ngit-read-tree--ancestors path
          (lambda (parent)
            (when (vectorp (gethash parent tree)) (setq blocked 'directory))))
        blocked)))

(defun ngit-read-tree--same (a b)
  (or (eq a b)
      (and (vectorp a) (vectorp b)
           (= (aref a 2) (aref b 2)) (equal (aref a 1) (aref b 1)))))

(defun ngit-read-tree--shown (path)
  "PATH as messages show it from inside a recursing superproject."
  (concat (getenv "NGIT_SUPER_PREFIX") path))

(defun ngit-read-tree--reject (path)
  (ngit--die "error: Entry '%s' would be overwritten by merge. Cannot merge."
             (ngit-read-tree--shown path)))

(defun ngit-read-tree--two (path old head remote initial)
  (cond
   ((and initial (null old)) remote)
   ((ngit-read-tree--same head remote) old)
   ((and old (ngit-read-tree--same old remote)) old)
   ((ngit-read-tree--same old head) remote)
   ((and (null old) (null remote)) nil)
   (t (ngit-read-tree--reject path))))

(defun ngit-read-tree--three (path old bases head remote aggressive)
  (let* ((h (and (vectorp head) head))
         (r (and (vectorp remote) remote))
         (head-match (and h (seq-some (lambda (base) (ngit-read-tree--same h base)) bases)))
         (remote-match (and r (seq-some (lambda (base) (ngit-read-tree--same r base)) bases))))
    (cond
     ((and r (not (eq head 'directory)) (or head-match (and (null h) (memq nil bases)))
           (not remote-match))
      (when (and old (not (or (ngit-read-tree--same old h) (ngit-read-tree--same old r))))
        (ngit-read-tree--reject path))
      r)
     (t
      (when (and old (not (ngit-read-tree--same old h))) (ngit-read-tree--reject path))
      (cond
       ((and h (ngit-read-tree--same h r)) h)
       ((and h remote-match (not head-match)) h)
       ((and (not h) (not r) (memq nil bases)) nil)
       ((and h (null remote) (memq nil bases)) h)
       ((and aggressive
             (or (and (null h) (null r)) (and (null h) remote-match)
                 (and (null r) head-match))) nil)
       (t
        (let (staged)
          ;; Different ancestors support both sides, so neither belongs
          ;; in stage one of the resulting add/add conflict.
          (cl-loop for entry in (list (unless (and head-match remote-match)
                                        (seq-find #'vectorp bases))
                                      h r)
                   for stage from 1
                   when entry do
                   (let ((entry (copy-sequence entry)))
                     (aset entry 3 stage)
                     (push entry staged)))
          (nreverse staged))))))))

(defun ngit-read-tree--walk (children parent)
  (cl-loop for child in
           (sort (gethash parent children) (lambda (a b) (string< (car a) (car b))))
           for path = (cdr child)
           append (cons path (ngit-read-tree--walk children path))))

(defun ngit-read-tree--order (trees paths current prefix &optional directories)
  ;; Tree traversal visits matching cache entries before draining the unused index.
  (let ((children (make-hash-table :test 'equal))
        (nodes (make-hash-table :test 'equal)))
    (maphash
     (lambda (path _present)
       (puthash path 'file nodes)
       (ngit-read-tree--ancestors path
         (lambda (dir) (unless (gethash dir nodes) (puthash dir 'directory nodes)))))
     paths)
    (maphash
     (lambda (path kind)
       (let* ((slash (ngit--last-slash path))
              (parent (if slash (substring path 0 slash) ""))
              (key (if (eq kind 'directory) (concat path "/") path)))
         (push (cons key path) (gethash parent children))))
     nodes)
    (append
     (seq-filter (lambda (path)
                   (or directories (gethash path paths)
                       (and (gethash path current)
                            (or (not prefix) (string-prefix-p prefix path))
                            (seq-some (lambda (tree) (gethash path tree)) trees))))
                 (ngit-read-tree--walk children ""))
     (sort (seq-remove (lambda (path)
                         (and (gethash path nodes)
                              (or (gethash path paths) (not prefix)
                                  (string-prefix-p prefix path))))
                       (hash-table-keys current))
           #'string<))))

(defun ngit-read-tree--bind (path old incoming)
  (when (and old incoming)
    (ngit--die "error: Entry '%s' overlaps with '%s'.  Cannot bind."
               (if (vectorp incoming) path "") path))
  (or old (and (vectorp incoming) incoming)))

(defun ngit-read-tree--excluded-p (path top ignores directory)
  (when ignores
    (let ((stack (car ignores)) (cache (cdr ignores)) ignored)
      (cl-labels ((read-rules (base)
                    (let ((rules (gethash base cache 'unread)))
                      (when (eq rules 'unread)
                        (let ((file (expand-file-name
                                     (concat (decode-coding-string base 'utf-8) ".gitignore")
                                     top)))
                          (setq rules (ngit-read-ignore-file file base t)
                                rules (and rules (ngit-compile-ignore rules)))
                          (puthash base rules cache)))
                      (when rules (push rules stack)))))
        (read-rules "")
        (ngit-read-tree--ancestors
         path (lambda (dir)
                (unless ignored
                  (setq ignored (ngit-excluded-p
                                 stack dir (length (file-name-directory dir)) t))
                  (unless ignored (read-rules (concat dir "/"))))))
        (or ignored (ngit-excluded-p stack path (length (file-name-directory path))
                                    directory))))))

(defun ngit-read-tree--nested-repo-p (directory)
  (let ((dotgit (expand-file-name ".git" directory)))
    (and (not (file-symlink-p dotgit))
         (cond
          ((file-directory-p dotgit) (ngit--git-directory-p dotgit))
          ((file-regular-p dotgit)
           (let ((data (ngit--trim-eol (ngit--read-file dotgit))))
             (and (> (length data) 8) (string-prefix-p "gitdir: " data)
                  (ngit--git-directory-p
                   (ngit--discovery-expand (substring data 8) directory)))))))))

(defun ngit-read-tree--directory-safe-p (path top old ignores)
  (let ((abs (expand-file-name (decode-coding-string path 'utf-8) top)))
    (and (not (ngit-read-tree--nested-repo-p abs))
         (seq-every-p
          (lambda (name)
            (let* ((child (concat path "/" name))
                   (st (ngit-wt-lstat child))
                   (directory (and st (= (ngit-wt-mode st) ngit-mode-tree))))
              (or (equal name ".git") (null st)
                  (ngit-index-lookup old child)
                  (ngit-read-tree--excluded-p child top ignores directory)
                  (and directory (ngit-read-tree--directory-safe-p child top old ignores)))))
          (ngit--dir-names abs)))))

(defun ngit-read-tree--verify-uptodate (repo index entry)
  (let ((path (aref entry 0)))
    (unless (or (= (aref entry 2) ngit-mode-gitlink)
                (= (ngit-wt-lstat-result path) -2)
                (and (ngit--checkout-leading-clear-p path)
                     (ngit--reset-uptodate-p repo index entry)))
      (ngit--die "error: Entry '%s' not uptodate. Cannot merge." (ngit-read-tree--shown path)))))

(defun ngit-read-tree--assume-unchanged-p (index entry)
  (let ((pos (aref entry 4)))
    (and pos (/= 0 (logand #x80 (aref (aref index 1) (+ pos 40 ngit-hash-raw)))))))

(defun ngit-read-tree--index-descendants (index path)
  (let* ((entries (aref index 0))
         (prefix (concat path "/"))
         (i (ngit-index-find entries prefix))
         descendants)
    (while (and (< i (length entries))
                (string-prefix-p prefix (aref (aref entries i) 0)))
      (push (aref entries i) descendants)
      (setq i (1+ i)))
    (nreverse descendants)))

(defun ngit-read-tree--verify-clean-subdirectory (repo index path ignores)
  (dolist (old (ngit-read-tree--index-descendants index path))
    (ngit-read-tree--verify-uptodate repo index old))
  (unless (ngit-read-tree--directory-safe-p path (ngit-repo-toplevel repo) (aref index 0) ignores)
    (ngit--die "error: Updating '%s' would lose untracked files in it" (ngit-read-tree--shown path))))

(defun ngit-read-tree--consume-directory (repo index path ignores)
  (let ((st (and (ngit--checkout-leading-clear-p path) (ngit-wt-lstat path))))
    (when (and st (= (ngit-wt-mode st) ngit-mode-tree)
               (not (ngit-read-tree--excluded-p path (ngit-repo-toplevel repo) ignores t)))
      (ngit-read-tree--index-descendants index path))))

(defun ngit-read-tree--verify-absent (repo index path removals reset ignores operation
                                          &optional entry directory-only)
  "Check PATH before OPERATION, returning a directory that ENTRY must replace.
DIRECTORY-ONLY limits a tracked deletion's absence check to directories."
  (let ((top (ngit-repo-toplevel repo)) blocker)
    (ngit-read-tree--ancestors
     path (lambda (dir)
            (unless blocker
              (let ((st (ngit-wt-lstat dir)))
                (when (and st (/= (ngit-wt-mode st) ngit-mode-tree))
                  (setq blocker dir))))))
    (let* ((actual (or blocker path))
           (st (ngit-wt-lstat actual))
           (directory (and st (= (ngit-wt-mode st) ngit-mode-tree))))
      (cond
       ((or (not st) (and directory-only (not directory))) nil)
       ((and directory entry (= (aref entry 2) ngit-mode-gitlink)) nil)
       (directory
        (when entry
          (let ((abs (expand-file-name (decode-coding-string path 'utf-8) top)))
            (when (equal (ngit--reset-original-cwd) (directory-file-name (file-truename abs)))
              (ngit--die "error: Refusing to remove '%s' since it is the current working directory." path))))
        (unless (or reset (eq (gethash path removals) 'gitlink)
                    (ngit-read-tree--excluded-p path top ignores t))
          (ngit-read-tree--verify-clean-subdirectory repo index path ignores))
        (and entry path))
       ((or reset (gethash actual removals)
            (ngit-read-tree--excluded-p actual top ignores nil)) nil)
       (t
        (ngit--die "error: Untracked working tree file '%s' would be %s by merge."
                   (ngit-read-tree--shown actual) operation))))))

(defun ngit-read-tree--apply (repo index entries removed writes unmerged update reset dry
                                  absent-removals ignores ordered-paths errors all)
  (ngit-wt-setup (ngit-repo-toplevel repo))
  (let ((removals (make-hash-table :test 'equal))
        (pending-removals (make-hash-table :test 'equal))
        (targets (make-hash-table :test 'equal))
        (checks (make-hash-table :test 'equal))
        (updated (make-hash-table :test 'equal))
        (absent (make-hash-table :test 'equal))
        dirs moves)
    (dolist (entry removed)
      (let ((path (aref entry 0)))
        (ngit-read-tree--validate-path path)
        (puthash path (if (= (aref entry 2) ngit-mode-gitlink) 'gitlink t) pending-removals)
        (puthash path entry checks)))
    (dolist (entry unmerged) (puthash (aref entry 0) entry checks))
    (when update
      (dolist (entry writes) (puthash (aref entry 0) entry targets))
      (dolist (path absent-removals) (puthash path t absent)))
    (dolist (path ordered-paths)
      (let ((old (gethash path checks))
            (new (gethash path targets))
            (failure (assoc path errors)))
        (when failure (ngit--die "%s" (cdr failure)))
        (when (gethash path pending-removals)
          (puthash path (gethash path pending-removals) removals))
        ;; A tracked deletion checks for untracked contents before comparing
        ;; the cached file's stat data. A new file checks for any blocker.
        (when (and update (not new)
                   (or (gethash path absent) (gethash path pending-removals)))
          (ngit-read-tree--verify-absent repo index path removals reset
                                        ignores "removed" nil
                                        (not (gethash path absent))))
        (when (and old
                   (or (not reset)
                       (and (not (ngit-read-tree--same old new))
                            (or (memq 'skip-worktree (aref old 5))
                                (ngit-read-tree--assume-unchanged-p index old)))))
          (ngit-read-tree--verify-uptodate repo index old))
        (when new
          (let ((dir (ngit-read-tree--verify-absent
                      repo index path removals reset ignores "overwritten" new)))
            (when dir (push dir dirs)))
          (unless (= (aref new 2) ngit-mode-gitlink)
            (ngit--checkout-entry-data repo new)))))
    (when (or update dry)
      (setq moves (ngit--submodule-plan
                   repo (aref index 0) (mapcar (lambda (e) (aref e 0)) removed) writes
                   ;; Only a one-tree reset also moves unchanged gitlinks.
                   all reset 'read-tree)))
    (when update
      (unless dry
        (ngit--submodule-remove moves)
        (dolist (entry (reverse removed))
          (let ((path (aref entry 0)))
            (cond
             ((/= (aref entry 2) ngit-mode-gitlink)
              (let ((st (and (ngit--checkout-leading-clear-p path) (ngit-wt-lstat path))))
                (if (and st (= (ngit-wt-mode st) ngit-mode-tree))
                    (unless (gethash path targets)
                      (ngit-native-write-stderr
                       (format "warning: unable to unlink '%s': Is a directory\n" path)))
                  (ngit--unlink-entry repo entry))))
             ((and (not (member path dirs))
                   (not (gethash path targets))
                   (ngit--checkout-leading-clear-p path))
              (let ((st (ngit-wt-lstat path)))
                (when st
                  (condition-case _err
                      (ngit--checkout-delete-path repo path st)
                    (file-error
                     (ngit-native-write-stderr
                      (format "warning: unable to rmdir '%s': Directory not empty\n" path))))))))))
        (dolist (path dirs)
          (let ((st (and (ngit--checkout-leading-clear-p path) (ngit-wt-lstat path)))
                (abs (expand-file-name (decode-coding-string path 'utf-8)
                                       (ngit-repo-toplevel repo))))
            (when (and st (= (ngit-wt-mode st) ngit-mode-tree))
              (ngit-delete-directory abs t))))
        (dolist (entry writes)
          (puthash (aref entry 0)
                   (or (and ngit-read-tree--sparse
                            (ngit-sparse-withhold
                             repo index ngit-read-tree--sparse
                             (ngit-index-lookup (aref index 0) (aref entry 0)) entry))
                       (ngit-checkout-entry repo entry))
                   updated))
        (ngit--submodule-update moves)
        (dotimes (i (length entries))
          (let ((replacement (gethash (aref (aref entries i) 0) updated)))
            (when replacement (aset entries i replacement))))))))

(defun ngit-read-tree--options (args)
  (let (options names stop)
    (while args
      (let* ((arg (pop args))
             (switch (assoc arg '(("-m" . merge) ("--reset" . reset) ("-u" . update)
                                  ("-i" . index-only) ("-n" . dry) ("--dry-run" . dry)
                                  ("--empty" . empty) ("--aggressive" . aggressive)
                                  ("--trivial" . trivial) ("--no-sparse-checkout" . no-sparse)))))
        (cond
         ((or stop (not (string-prefix-p "-" arg))) (push arg names))
         ((equal arg "--") (setq stop t))
         (switch (push (cons (cdr switch) t) options))
         ((member arg '("--prefix" "--index-output"))
          (push (cons (if (equal arg "--prefix") 'prefix 'output)
                      (or (pop args) (ngit--option-missing "read-tree" arg))) options))
         ((string-prefix-p "--prefix=" arg) (push (cons 'prefix (substring arg 9)) options))
         ((string-prefix-p "--index-output=" arg) (push (cons 'output (substring arg 15)) options))
         ((or (equal arg "--exclude-per-directory")
              (string-prefix-p "--exclude-per-directory=" arg))
          (let ((value (if (equal arg "--exclude-per-directory")
                           (or (pop args) (ngit--option-missing "read-tree" arg))
                         (substring arg 24))))
            (unless (alist-get 'update options)
              (ngit--die "fatal: --exclude-per-directory is meaningless unless -u"))
            (unless (equal value ".gitignore")
              (ngit--die "fatal: --exclude-per-directory argument must be .gitignore"))))
         ((member arg '("-v" "--verbose" "--no-verbose" "-q" "--quiet" "--no-quiet")))
         ((equal arg "--no-debug-unpack") (push '(debug) options))
         ((equal arg "--debug-unpack") (push '(debug . t) options))
         ((equal arg "-h") (ngit--option-help "read-tree"))
         ((equal arg "--sparse-checkout") (push '(no-sparse) options))
         ((member arg '("--no-reset" "--no-empty" "--no-dry-run" "--no-aggressive" "--no-trivial"))
          (push (list (intern (if (equal arg "--no-dry-run") "dry" (substring arg 5)))) options))
         ((and (string-match-p "^-[muinvq]+$" arg) (> (length arg) 2))
          (setq args (append (mapcar (lambda (ch) (string ?- ch)) (substring arg 1)) args)))
         (t
          (ngit-native-write-stderr (format "error: unknown option %c%s'\n" 96 (string-trim-left arg "-+")))
          (ngit--option-help "read-tree")))))
    (cons (nreverse names) options)))

(defun ngit-read-tree--validate-modes (options trees)
  "Check the option combinations for reading TREES."
  (let ((merge (alist-get 'merge options))
        (reset (alist-get 'reset options))
        (prefix (alist-get 'prefix options))
        (update (alist-get 'update options))
        (index-only (alist-get 'index-only options))
        (empty (alist-get 'empty options)))
    (when (> (length (delq nil (list merge reset prefix))) 1)
      (ngit--die "fatal: Which one? -m, --reset, or --prefix?"))
    (when (and prefix (string-prefix-p "/" prefix))
      (ngit--die "fatal: Invalid prefix, prefix cannot start with '/'"))
    (setq merge (or merge reset prefix))
    (when (and merge (null trees))
      (ngit--die "fatal: you must specify at least one tree to merge"))
    (when (and empty trees)
      (ngit--die "fatal: passing trees as arguments contradicts --empty"))
    (when (and update index-only)
      (ngit--die "fatal: -u and -i at the same time makes no sense"))
    (when (and (or update index-only) (not merge))
      (ngit--die "fatal: %s is meaningless without -m, --reset, or --prefix"
                 (if update "-u" "-i")))))

(defun ngit-read-tree-resolve-arguments (options)
  "Return the read-tree switches for the resolve strategy's OPTIONS."
  (append '("-u" "-m" "--aggressive")
          (mapcar (lambda (option) (concat "--" option)) options)))

(defun ngit-read-tree-resolve-options (options)
  "Parse OPTIONS for resolve's read-tree -u -m, or return :invalid."
  (let (parsed failure)
    (let ((usage (with-output-to-string
                   (condition-case err
                       (progn
                         (setq parsed
                               (cdr (ngit-read-tree--options
                                     (ngit-read-tree-resolve-arguments options))))
                         (ngit-read-tree--validate-modes parsed t))
                     (ngit-fatal (setq failure (cadr err)))))))
      (unless (equal usage "") (ngit-native-write-stderr usage))
      (when (and failure (not (equal failure "")))
        (ngit-native-write-stderr (concat failure "\n")))
      (if failure :invalid parsed))))

(defun ngit-cmd-read-tree (repo args)
  (let* ((split (ngit--recurse-args repo args))
         (ngit-submodule-recursing (car split))
         (parsed (ngit-read-tree--options (cdr split)))
         (names (car parsed))
         (options (cdr parsed))
         (prefix (alist-get 'prefix options))
         (reset (alist-get 'reset options))
         (merge (alist-get 'merge options))
         (update (alist-get 'update options))
         (index-only (alist-get 'index-only options))
         (empty (alist-get 'empty options))
         (debug (alist-get 'debug options))
         (dry (alist-get 'dry options))
         (trivial (alist-get 'trivial options))
         (aggressive (alist-get 'aggressive options))
         (output (alist-get 'output options)))
    (ngit-read-tree--validate-modes options names)
    (setq merge (or merge reset prefix))
    (when (and (or update (and merge (not index-only))) (not (ngit-repo-toplevel repo)))
      (ngit--die "fatal: this operation must be run in a work tree"))
    (when (and (null names) (not empty))
      (ngit-native-write-stderr
       "warning: read-tree: emptying the index with no arguments is deprecated; use --empty\n"))
    (let* ((file (ngit-index-file repo))
           (lock (ngit-add--hold-index-lock repo)))
      (unwind-protect
          (let ((ngit-read-tree--sparse
                 (and merge (not (alist-get 'no-sparse options))
                      (ngit-sparse-if-enabled repo))))
            (ngit-read-tree--locked repo names prefix merge reset update index-only
                                    dry trivial aggressive output lock (not (file-exists-p file)) debug))
        (ngit-unlock lock)))))

(autoload 'ngit-read-tree-debug "ngit-read-tree-debug")

(cl-defun ngit-read-tree--locked (repo names prefix merge reset update index-only
                                  dry trivial aggressive output lock initial debug)
  (let* ((index (ngit-read-index repo))
         (old (aref index 0))
         (paths (make-hash-table :test 'equal))
         (current (make-hash-table :test 'equal))
         (base (if (or (not prefix) (equal prefix "")) ""
                 (encode-coding-string (file-name-as-directory prefix) 'utf-8)))
         (trees (mapcar (lambda (name) (ngit-read-tree--tree repo name base paths)) names))
         (count (length trees))
         (binding (and prefix (= count 1)))
         (destination (and output (ngit--setup-path output
                                                    (or (ngit-repo-toplevel repo) default-directory))))
         entries removed writes unmerged conflicts absent-removals errors ordered ignores
         (sparse ngit-read-tree--sparse))
    (when (seq-some (lambda (entry) (= (aref entry 2) ngit-mode-tree)) old)
      (ngit--die "fatal: sparse index is unsupported by ngit read-tree"))
    (when (and merge (not reset) (aref index 9))
      (ngit--die "fatal: You need to resolve your current index first"))
    (when (> count 8) (ngit--die "fatal: I cannot read more than 8 trees"))
    (when merge
      (cl-loop for entry across old do
        (let ((path (aref entry 0)))
          (unless (gethash path current) (puthash path entry current)))))
    (when debug
      (unless binding (ngit-read-tree-debug trees paths current merge))
      (cl-return-from ngit-read-tree--locked 0))
    (setq ordered (ngit-read-tree--order trees paths current (and binding base)))
    (when (and update (not reset))
      (ngit-wt-setup (ngit-repo-toplevel repo))
      (setq ignores (cons (ngit-ignore-global-patterns repo) (make-hash-table :test 'equal))))
    (dolist (path ordered)
      (let* ((prior (gethash path current))
             (old-entry (and prior (= (aref prior 3) 0) prior))
             (sides (mapcar (lambda (tree) (ngit-read-tree--side tree path)) trees))
             (first (car sides))
             (result
              (condition-case err
                  (cond
                   ((not merge)
                    (seq-find #'vectorp (reverse sides)))
                   (binding
                    (ngit-read-tree--bind path old-entry
                                          (and (string-prefix-p base path)
                                               (gethash path (car trees)))))
                   ((= count 1) (and (vectorp first) first))
                   ((= count 2)
                    (ngit-read-tree--two path old-entry (and (vectorp first) first)
                                         (and (vectorp (cadr sides)) (cadr sides)) initial))
                   (t
                    (let ((tip (last sides 2)))
                      (ngit-read-tree--three path old-entry (butlast sides 2)
                                             (car tip) (cadr tip) aggressive))))
                (ngit-fatal
                 (push (cons path (cadr err)) errors)
                 'rejected))))
        (cond
         ((eq result 'rejected) nil)
         ((and (vectorp result) (ngit-read-tree--same old-entry result)
               (not (and (= count 1) reset update
                         (not (memq 'skip-worktree (aref old-entry 5)))
                         (not (ngit--checkout-stat-clean-p repo index old-entry)))))
          (push old-entry entries))
         ((vectorp result)
          (when old-entry
            (when (memq 'skip-worktree (aref old-entry 5))
              (aset result 5 (cons 'skip-worktree (aref result 5))))
            (when (and (ngit-read-tree--same old-entry result)
                       (ngit-read-tree--assume-unchanged-p index old-entry))
              (aset result 5 (cons 'assume-unchanged (aref result 5)))))
          (when prior (push prior removed))
          (push result entries)
          (push result writes))
         (t
          (if result
              (progn
                (when prior (push prior unmerged))
                (setq conflicts t)
                (dolist (entry result) (push entry entries)))
            (cond
             (prior (push prior removed))
             ((and merge (not binding)
                   (or (and (= count 2) (vectorp first) (not (vectorp (cadr sides))))
                       (and (> count 2) aggressive (vectorp (nth (- count 2) sides)))))
              (push path absent-removals))))))
        ;; verify_clean_subdirectory takes these entries out of the source
        ;; walk so the recursive callback sees only the incoming trees.
        (when (and update (not reset)
                   (or (and (vectorp result) (not (ngit-read-tree--same old-entry result))
                            (/= (aref result 2) ngit-mode-gitlink))
                       (and (not result) (or prior (equal path (car absent-removals))))))
          (dolist (entry (ngit-read-tree--consume-directory repo index path ignores))
            (when (gethash (aref entry 0) current)
              (remhash (aref entry 0) current)
              (push entry removed))))))
    ;; A retained descendant takes precedence over a stage-zero file at
    ;; its parent. Conflict stages may coexist with either shape.
    (let ((dirs (make-hash-table :test 'equal)))
      (dolist (entry entries)
        (when (= (aref entry 3) 0)
          (ngit-read-tree--ancestors (aref entry 0)
            (lambda (dir) (puthash dir t dirs)))))
      (setq entries
            (seq-remove
             (lambda (entry)
               (and (= (aref entry 3) 0) (gethash (aref entry 0) dirs)))
             entries)
            writes (seq-remove (lambda (entry) (gethash (aref entry 0) dirs)) writes)))
    (setq entries (vconcat (sort entries #'ngit--entry-less)))
    (if (and merge (not index-only))
        (ngit-read-tree--apply repo index entries removed
                               (sort writes #'ngit--entry-less) unmerged update reset
                               (or dry (and trivial conflicts))
                               absent-removals ignores ordered errors
                               (and reset (= count 1)))
      (when errors (ngit--die "%s" (cdr (car (last errors))))))
    (when (and trivial conflicts) (ngit--die "error: Merge requires file-level merging"))
    (when (and destination (not dry)
               (or (file-directory-p destination)
                   (not (file-directory-p (file-name-directory destination)))))
      (ngit--die "fatal: unable to write new index file"))
    (unless dry
      (let ((root (cond
                   ((or (= count 0)
                        (and (= count 1) (equal (gethash "" (car trees)) (ngit-unhex ngit-hash-empty-tree))))
                    (vector 0 (ngit-unhex ngit-hash-empty-tree) nil))
                   ((and (= count 1) (not prefix))
                    (ngit-read-tree--cache repo (gethash "" (car trees)))))))
        (if destination
            (condition-case _err
                (progn
                  (ngit-write-file lock (ngit-index-bytes repo index entries root))
                  (ngit-rename-file lock destination t)
                  (aset repo 6 nil))
              (file-error (ngit--die "fatal: unable to write new index file")))
          (ngit-write-index repo index entries root nil lock)))
      (when (and sparse (not destination))
        (if (and merge (not index-only))
            (let ((ngit-sparse--per-path t)) (ngit-sparse-after repo))
          (ngit-sparse-mark-index repo sparse)))
      (ngit-hook-run repo "post-index-change" '("1" "0")))
    0))

(defun ngit-read-tree-resolve-output (repo options base head remote)
  "Run resolve's read-tree step to trace it or write an alternate index."
  (condition-case err
      (ngit-cmd-read-tree
       repo (append (ngit-read-tree-resolve-arguments options)
                    (list (or base ngit-hash-empty-tree) head remote)))
    (ngit-fatal
     (unless (equal (cadr err) "")
       (ngit-native-write-stderr (concat (cadr err) "\n")))
     2)))

(provide 'ngit-read-tree)
;;; ngit-read-tree.el ends here
