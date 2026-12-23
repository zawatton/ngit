;;; ngit-worktree-cmd.el --- linked worktree command -*- lexical-binding: t; -*-

;;; Commentary:

;; Implements the core linked-worktree operations.  Administrative files are
;; written in the same form as Git's files backend; checkout itself reuses the
;; existing hard-reset path so index encoding and work-tree filters stay
;; consistent with the rest of ngit.

;;; Code:

(require 'ngit-switch)
(require 'subr-x)

(declare-function ngit-cli--option-error-usage "ngit-cli-usage" (command))
(declare-function ngit-setup--realpath "ngit-setup-cold" (path &optional missing-last))

(defun ngit-worktree-cmd--realpath (path)
  (require 'ngit-setup-cold)
  (if (ngit-windows-p) (file-truename path)
    (ngit-setup--realpath path t)))

(defun ngit-worktree-cmd--main-path (repo)
  (string-remove-suffix "/.git"
                        (directory-file-name (or (ngit-worktree-cmd--realpath (ngit-repo-commondir repo))
                                                 (ngit-repo-commondir repo)))))

(defun ngit-worktree-cmd--admin-root (repo)
  (expand-file-name "worktrees" (ngit-repo-commondir repo)))

(defun ngit-worktree-cmd--linked-records (repo &optional skip-head)
  "Return linked worktree records [PATH ADMIN ID RAW-HEAD HEX LOCK-REASON]."
  (let ((root (ngit-worktree-cmd--admin-root repo)) (records nil))
    (when (file-directory-p root)
      (dolist (id (ngit-worktree-cmd--entries root))
        (let* ((admin (file-name-as-directory (expand-file-name id root)))
               (gitdir-file (expand-file-name "gitdir" admin))
               (gitfile (and (file-regular-p gitdir-file) (file-readable-p gitdir-file)
                             (ngit--read-file gitdir-file)))
               (path (and gitfile (not (equal gitfile ""))
                          (string-remove-suffix "/.git" (string-trim-right gitfile))))
               (head-file (expand-file-name "HEAD" admin))
               (raw (and (not skip-head) (file-readable-p head-file)
                         (ngit--trim-eol (ngit--read-file head-file))))
               (view (ngit--make-repo admin path))
               (hex (and raw (ngit-resolve-ref view "HEAD")))
               (locked-file (expand-file-name "locked" admin))
               (locked (and (file-readable-p locked-file)
                            (string-trim (ngit--read-file locked-file)))))
          (when path (push (vector path admin id raw hex locked) records)))))
    (nreverse records)))

(defun ngit-worktree-cmd--entries (root)
  (let ((names (directory-files root nil nil t)))
    ;; Unsorted directory-files includes dot entries in reverse readdir order.
    (if (member "." names) (delete "." (delete ".." (nreverse names))) names)))

(defun ngit-worktree-cmd--usage (command &optional message)
  (require 'ngit-cli-usage)
  (ngit-native-write-stderr
   (concat (and message (concat message "\n")) (ngit-cli--option-error-usage command)))
  (ngit--die-with 129 ""))

(defun ngit-worktree-cmd--unknown (command arg)
  (or (ngit--option-error command arg "error: unknown option %s" arg)
      (ngit-worktree-cmd--usage command)))

(defun ngit-worktree-cmd--no-options (command args)
  (when (equal args '("-h")) (ngit--option-help command))
  (let (paths)
    (while args
      (let ((arg (pop args)))
        (cond ((member arg '("--" "--end-of-options"))
               (setq paths (append (reverse args) paths) args nil))
              ((and (not (equal arg "-")) (string-prefix-p "-" arg))
               (ngit-worktree-cmd--unknown command arg))
              (t (push arg paths)))))
    (nreverse paths)))

(declare-function ngit-worktree-add "ngit-worktree-add" (repo args))
(declare-function ngit-worktree-inspect-list "ngit-worktree-inspect" (repo args))
(declare-function ngit-worktree-inspect-prune "ngit-worktree-inspect" (repo args))
(declare-function ngit-worktree-repair "ngit-worktree-repair" (repo args))

(defun ngit-worktree-cmd--directory-empty-p (path)
  (and (file-directory-p path)
       (null (delq nil
                   (mapcar (lambda (name)
                             (unless (member name '("." "..")) name))
                           (directory-files path nil nil t))))))

(defmacro ngit-worktree-cmd--with-child (view &rest body)
  "Run BODY in VIEW with the worktree child's environment."
  (declare (indent 1) (debug t))
  `(let* ((default-directory (ngit-repo-toplevel ,view))
          (ngit--invocation-directory default-directory)
          (process-environment process-environment)
          (ngit--bare-option nil))
     (ngit-hook-setenv "GIT_DIR" (expand-file-name ".git"))
     (ngit-hook-setenv "GIT_WORK_TREE" ".")
     (aset ,view 1 (ngit--common-directory (ngit-repo-gitdir ,view) default-directory))
     (let ((objects (getenv "GIT_OBJECT_DIRECTORY")))
       (when objects
         (aset ,view 5 (file-name-as-directory (ngit--setup-path objects default-directory)))))
     ,@body))

(defun ngit-worktree-cmd--check-index (view &optional removal)
  (let* ((override (getenv "GIT_INDEX_FILE"))
         (errno (and override (ngit--config-access-error (ngit-index-file view)))))
    (when (and errno (/= errno 0) (/= errno 2))
      (let ((message (format "fatal: %s: index file open failed: %s"
                             override (ngit--config-access-message errno))))
        (if removal
            (ngit--die "%s\nfatal: failed to run 'git status' on '%s', code 128: Success"
                       message removal)
          (ngit--die "%s" message))))))

(defun ngit-worktree-cmd--delete-directory (directory)
  (let ((root (directory-file-name directory)))
    (if (file-symlink-p root) (ngit-delete-file root)
      (dolist (path (directory-files root t nil t))
        (unless (member (file-name-nondirectory path) '("." ".."))
          (if (and (not (file-symlink-p path)) (file-directory-p path))
              (ngit-worktree-cmd--delete-directory path)
            (ngit-delete-file path))))
      (ngit-delete-directory root))))

(defun ngit-worktree-cmd--find (repo arg)
  (let* ((absolute (ngit-worktree-cmd--realpath (expand-file-name arg)))
         (main (ngit-worktree-cmd--main-path repo))
         (records (cons (vector main nil nil nil nil nil)
                        (ngit-worktree-cmd--linked-records repo)))
         (suffix (concat "/" arg))
         (matches (seq-filter (lambda (record)
                                (or (equal arg (aref record 0))
                                    (string-suffix-p suffix (aref record 0))))
                              records)))
    (if (= (length matches) 1) (car matches)
      (seq-find (lambda (record)
                  (and absolute (equal absolute (ngit-worktree-cmd--realpath (expand-file-name (aref record 0))))))
                records))))

(defun ngit-worktree-cmd--candidate (repo target display force command)
  (when (and (or (file-exists-p target) (file-symlink-p target))
             (not (ngit-worktree-cmd--directory-empty-p target)))
    (ngit--die "fatal: '%s' already exists" display))
  (let* ((resolved (ngit-worktree-cmd--realpath target))
         (existing (and resolved
                        (seq-find
                         (lambda (record)
                           (equal resolved (ngit-worktree-cmd--realpath (expand-file-name (aref record 0)))))
                         (ngit-worktree-cmd--linked-records repo t)))))
    (when existing
      (let ((locked (aref existing 5)) (admin (aref existing 1)))
        (cond
         ((and locked (< force 2))
          (ngit--die "fatal: '%s' is a missing but locked worktree;\nuse '%s -f -f' to override, or 'unlock' and 'prune' or 'remove' to clear"
                     display command))
         ((= force 0)
          (ngit--die "fatal: '%s' is a missing but already registered worktree;\nuse '%s -f' to override, or 'prune' or 'remove' to clear"
                     display command))
         ((not (file-regular-p (expand-file-name "commondir" admin)))
          (ngit--die "fatal: unusable worktree destination '%s'" display))
         (t
          (condition-case err
              (ngit-worktree-cmd--delete-directory admin)
            (file-error
             (ngit-native-write-stderr
              (format "error: failed to delete '%s': %s\n"
                      (ngit-worktree-cmd--admin-display repo admin) (nth 2 err)))
             (ngit--die "fatal: unusable worktree destination '%s'" display)))))))))

(defun ngit-worktree-cmd--admin-display (repo admin)
  (directory-file-name
   (if (equal (ngit-repo-gitdir repo) (ngit-repo-commondir repo))
       (file-relative-name admin (or (ngit-repo-toplevel repo) default-directory))
     admin)))

(defun ngit-worktree-cmd--path-arg (repo path)
  (let ((top (ngit-repo-toplevel repo)))
    (if (or (file-name-absolute-p path) (not top) (equal default-directory top)) path
      (concat (file-name-as-directory (file-relative-name default-directory top)) path))))

(defun ngit-worktree-cmd--validate-location (repo record operation)
  "Check RECORD's gitfile backlink before OPERATION."
  (let* ((path (aref record 0)) (admin (aref record 1))
         (gitfile (expand-file-name ".git" path)))
    (unless (file-name-absolute-p path)
      (ngit--die "fatal: validation failed, cannot %s working tree: '%s/gitdir' file does not contain absolute path to the working tree location"
                 operation (ngit-worktree-cmd--admin-display repo admin)))
    (unless (or (file-exists-p path) (equal operation "move")
                (file-regular-p (expand-file-name "commondir" admin)))
      (ngit--die "fatal: validation failed, cannot %s working tree: '%s' is not a .git file, error code 7"
                 operation gitfile))
    (when (or (equal operation "move") (file-exists-p path))
      (unless (file-exists-p gitfile)
        (ngit--die "fatal: validation failed, cannot %s working tree: '%s' does not exist" operation gitfile))
      (let* ((data (and (file-regular-p gitfile) (ngit--read-file gitfile)))
             (target (and data (string-prefix-p "gitdir: " data)
                          (ngit--trim-eol (substring data 8))))
             (resolved (and target (not (string= target ""))
                            (expand-file-name target path)))
             (code (cond ((not data) 2)
                         ((not target) 5)
                         ((not resolved) 6)
                         ((not (ngit--git-directory-p (file-name-as-directory resolved))) 7)
                         ((and (equal (ngit-worktree-cmd--realpath resolved)
                                      (ngit-worktree-cmd--realpath admin))
                               (not (file-regular-p (expand-file-name "commondir" admin)))) 7))))
        (when code
          (ngit--die "fatal: validation failed, cannot %s working tree: '%s' is not a .git file, error code %d"
                     operation gitfile code))
        (unless (equal (ngit-worktree-cmd--realpath resolved)
                       (ngit-worktree-cmd--realpath admin))
          (ngit--die "fatal: validation failed, cannot %s working tree: '%s' does not point back to '%s'"
                     operation path (ngit-worktree-cmd--admin-display repo admin)))))))

(defun ngit-worktree-cmd--validate-no-submodules (view)
  (let ((top (ngit-repo-toplevel view)))
    (when (or (file-directory-p (expand-file-name "modules" (ngit-repo-gitdir view)))
              (seq-some (lambda (entry)
                          (and (= (aref entry 2) ngit-mode-gitlink)
                               (file-exists-p
                                (expand-file-name
                                 (concat (decode-coding-string (aref entry 0) 'utf-8) "/.git")
                                 top))))
                        (ngit-index-entries view)))
      (ngit--die "fatal: working trees containing submodules cannot be moved or removed"))))

(defun ngit-worktree-cmd--remove (repo args)
  (when (equal args '("-h")) (ngit--option-help "worktree remove"))
  (let ((force 0) (path nil))
    (while args
      (setq args (ngit--short-options args "worktree remove" "f" "" nil))
      (let ((arg (pop args)))
      (cond ((member arg '("-f" "--force")) (setq force (1+ force)))
            ((equal arg "--no-force") (setq force 0))
            ((member arg '("--" "--end-of-options"))
             (unless (and (not path) (= (length args) 1))
               (ngit-worktree-cmd--usage "worktree remove"))
             (setq path (pop args)))
            ((string= arg "-ff") (setq force (+ force 2)))
            ((string-prefix-p "-" arg)
             (or (ngit--option-error "worktree remove" arg "error: unknown option '%s'"
                                     (string-remove-prefix "--" (string-remove-prefix "-" arg)))
                 (ngit--die-with 129 "error: unknown option `%s'" arg)))
            (path (ngit-worktree-cmd--usage "worktree remove"))
            (t (setq path arg)))))
    (unless path (ngit-worktree-cmd--usage "worktree remove"))
    (let ((record (ngit-worktree-cmd--find repo path)))
      (unless record (ngit--die "fatal: '%s' is not a working tree" path))
      (unless (aref record 2) (ngit--die "fatal: '%s' is a main working tree" path))
      (let ((locked (expand-file-name "locked" (aref record 1))))
        (when (and (< force 2) (file-exists-p locked))
          (let ((reason (string-trim (ngit--read-file locked))))
            (ngit--die "fatal: cannot remove a locked working tree%s\nuse 'remove -f -f' to override or unlock first"
                       (if (string= reason "") ";" (concat ", lock reason: " reason))))))
      (ngit-worktree-cmd--validate-location repo record "remove")
      (when (and (file-exists-p (aref record 0)) (= force 0))
        (let ((view (ngit--make-repo (aref record 1)
                                     (file-name-as-directory (aref record 0)))))
          (ngit-with-other-repo (ngit-worktree-cmd--validate-no-submodules view))
          (ngit-worktree-cmd--with-child view
            (aset view 6 nil)
            (ngit-worktree-cmd--check-index view path)
            (when (ngit-repo-dirtiness view)
              (ngit--die
               "fatal: '%s' contains modified or untracked files, use --force to delete it"
               path)))))
      (let* ((target (aref record 0))
             (symlink (file-symlink-p target)))
        (if symlink
            (ngit-native-write-stderr (format "error: failed to delete '%s': Not a directory\n" target))
          (when (file-directory-p target) (ngit-worktree-cmd--delete-directory target)))
        (ngit-worktree-cmd--delete-directory (aref record 1))
        (let ((root (ngit-worktree-cmd--admin-root repo)))
          (when (and (file-directory-p root) (null (ngit-worktree-cmd--entries root)))
            (ngit-delete-directory root)))
        (if symlink 255 0)))))

(defun ngit-worktree-cmd--move (repo args)
  (when (equal args '("-h")) (ngit--option-help "worktree move"))
  (let ((force 0) paths)
    (while args
      (setq args (ngit--short-options args "worktree move" "f" "" nil))
      (let ((arg (pop args)))
        (cond
         ((member arg '("-f" "--force")) (setq force (1+ force)))
         ((equal arg "--no-force") (setq force 0))
         ((member arg '("--" "--end-of-options"))
          (setq paths (append (reverse args) paths) args nil))
         ((string-prefix-p "-" arg)
          (ngit--option-error "worktree move" arg "error: unknown option '%s'" arg))
         (t (push arg paths)))))
    (unless (= (length paths) 2)
      (ngit-worktree-cmd--usage "worktree move"))
    (let* ((source (cadr paths))
           (record (ngit-worktree-cmd--find repo source))
           (destination (ngit-worktree-cmd--path-arg repo (car paths)))
           (target (expand-file-name (car paths))))
      (unless record (ngit--die "fatal: '%s' is not a working tree" source))
      (unless (aref record 2) (ngit--die "fatal: '%s' is a main working tree" source))
      (when (file-directory-p target)
        (let ((basename (file-name-nondirectory (aref record 0))))
          (setq target (expand-file-name basename target)
                destination (concat (directory-file-name destination) "/" basename))))
      (ngit-worktree-cmd--candidate repo target destination force "move")
      (ngit-with-other-repo
        (ngit-worktree-cmd--validate-no-submodules
         (ngit--make-repo (aref record 1) (file-name-as-directory (aref record 0)))))
      (let ((reason (aref record 5)))
        (when (and reason (< force 2))
          (ngit--die "fatal: cannot move a locked working tree%s\nuse 'move -f -f' to override or unlock first"
                     (if (string= reason "") ";" (concat ", lock reason: " reason)))))
      (ngit-worktree-cmd--validate-location repo record "move")
      (let ((lock (ngit-lock (expand-file-name "gitdir" (aref record 1))))
            (moved nil))
        (unwind-protect
            (progn
              (condition-case err
                  (ngit-rename-file (aref record 0) target t)
                (file-error
                 (ngit--die "fatal: failed to move '%s' to '%s': %s"
                            (aref record 0) destination (nth 2 err))))
              (setq moved t)
              (let ((recorded (ngit-worktree-cmd--realpath target)))
                (unless recorded (ngit--die "fatal: could not resolve '%s'" destination))
                (if (equal recorded (aref record 0)) (ngit-unlock lock)
                  (ngit-commit-lock lock (concat (expand-file-name ".git" recorded) "\n")))
                (setq lock nil)))
          (when lock
            (ngit-unlock lock)
            (when moved (ngit-rename-file target (aref record 0)))))))
    0))

(defun ngit-worktree-cmd--lock (repo args unlock)
  (let ((command (if unlock "worktree unlock" "worktree lock")) reason paths)
    (if unlock (setq paths (ngit-worktree-cmd--no-options command args))
      (when (equal args '("-h")) (ngit--option-help command))
      (while args
        (let ((arg (pop args)))
          (cond
           ((equal arg "--reason")
            (unless args
              (ngit--option-missing command arg))
            (setq reason (pop args)))
           ((string-prefix-p "--reason=" arg) (setq reason (substring arg 9)))
           ((equal arg "--no-reason") (setq reason nil))
           ((member arg '("--" "--end-of-options"))
            (setq paths (append (reverse args) paths) args nil))
           ((and (not (equal arg "-")) (string-prefix-p "-" arg))
            (ngit-worktree-cmd--unknown command arg))
           (t (push arg paths))))))
    (unless (= (length paths) 1) (ngit-worktree-cmd--usage command))
    (let* ((path (car paths)) (record (ngit-worktree-cmd--find repo path)))
      (unless record (ngit--die "fatal: '%s' is not a working tree" path))
      (unless (aref record 2) (ngit--die "fatal: The main working tree cannot be locked or unlocked"))
      (let ((old (aref record 5)) (file (expand-file-name "locked" (aref record 1))))
        (if unlock
            (progn
              (unless old (ngit--die "fatal: '%s' is not locked" path))
              (ngit-delete-file file))
          (when old
            (ngit--die "fatal: '%s' is already locked%s" path
                       (if (equal old "") "" (concat ", reason: " old))))
          (ngit-write-file file (if (and reason (not (equal reason "")) (not (string-suffix-p "\n" reason)))
                                    (concat reason "\n") (or reason "")))))))
  0)

;;;###autoload
(defun ngit-cmd-worktree (repo args)
  "Implement linked worktree commands."
  (when (equal args '("-h")) (ngit--option-help "worktree"))
  (setq args (ngit--short-options args "worktree" "" "" nil))
  (let ((sub (pop args)))
    (when (and sub (string-prefix-p "-" sub))
      (ngit--option-error "worktree" sub "error: unknown option '%s'"
                          (string-remove-prefix "--" (string-remove-prefix "-" sub))))
    (cond ((string= sub "add")
           (require 'ngit-worktree-add) (ngit-worktree-add repo args))
          ((string= sub "list")
           (require 'ngit-worktree-inspect) (ngit-worktree-inspect-list repo args))
          ((string= sub "remove") (ngit-worktree-cmd--remove repo args))
          ((string= sub "move") (ngit-worktree-cmd--move repo args))
          ((string= sub "lock") (ngit-worktree-cmd--lock repo args nil))
          ((string= sub "unlock") (ngit-worktree-cmd--lock repo args t))
          ((string= sub "repair")
           (require 'ngit-worktree-repair) (ngit-worktree-repair repo args))
          ((string= sub "prune")
           (require 'ngit-worktree-inspect) (ngit-worktree-inspect-prune repo args))
          (t (ngit-worktree-cmd--usage
              "worktree" (if sub (format "error: unknown subcommand: %c%s'" 96 sub)
                           "error: need a subcommand"))))))

(provide 'ngit-worktree-cmd)

;;; ngit-worktree-cmd.el ends here
