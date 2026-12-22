;;; ngit-setup-cold.el --- uncommon repository setup paths -*- lexical-binding: t; -*-

(require 'ngit-store)
(require 'ngit-config)

(declare-function ngit--discovery-chdir "ngit-discovery-kernel" (path cwd))
(declare-function ngit--discovery-raw-file-p "ngit-discovery-kernel" (path))

(define-error 'ngit-dubious-ownership "Dubious repository ownership")

(defun ngit-setup--warn-bogus-worktree ()
  (ngit-native-write-stderr "warning: core.bare and core.worktree do not make sense\n"))

(defun ngit-setup--die-worktree (bogus)
  (error "%s" (if bogus "fatal: unable to set up work tree using invalid config"
                "fatal: this operation must be run in a work tree")))

(defun ngit-setup--realpath (path &optional missing-last)
  "Resolve PATH component by component, as Git's real_pathdup does."
  (let ((parts (split-string path "/" t))
        (resolved nil)
        (links 0))
    (catch 'invalid
      (while parts
        (let* ((part (pop parts))
               (name (concat "/" (mapconcat #'identity (reverse (cons part resolved)) "/")))
               (target (file-symlink-p name)))
          (cond
           ((equal part "."))
           ((equal part "..") (pop resolved))
           (target
            (setq links (1+ links))
            (when (> links 33) (throw 'invalid nil))
            (when (string-prefix-p "/" target) (setq resolved nil))
            (setq parts (append (split-string target "/" t) parts)))
           (t
            (unless (if parts (file-directory-p name)
                      (or missing-last (file-exists-p name)))
              (throw 'invalid nil))
            (push part resolved)))))
      (concat "/" (mapconcat #'identity (nreverse resolved) "/")))))

(defun ngit--discovery-worktree-path (path cwd)
  (let* ((raw (if (and (file-name-absolute-p path) (not (string-prefix-p "~" path)))
                  path (concat cwd path)))
         (result (if (ngit-windows-p) (expand-file-name raw)
                   (ngit-setup--realpath raw t))))
    (unless result
      (let ((parent raw) missing failed)
        (while (and (not (file-directory-p parent)) (not failed))
          (setq missing parent
                parent (directory-file-name (file-name-directory parent))
                failed (and (file-exists-p parent) (not (file-directory-p parent)))))
        (ngit--die "fatal: Invalid path '%s': %s"
                   (if failed raw missing) (if failed "Not a directory" "No such file or directory"))))
    (file-name-as-directory result)))

(defun ngit-setup--ceiling (value cwd)
  (let ((literal nil) best)
    (dolist (part (split-string value (if (ngit-windows-p) ";" ":")))
      (cond
       ((equal part "") (setq literal t))
       ((file-name-absolute-p part)
        (let* ((path (if (or literal (ngit-windows-p)) part
                       (ngit-setup--realpath part t)))
               (directory (and path (file-name-as-directory path))))
          (when (and directory (not (equal directory cwd))
                     (string-prefix-p directory cwd)
                     (or (null best) (> (length directory) (length best))))
            (setq best directory))))))
    best))

(defun ngit-setup--across-filesystems-p (value)
  (ngit--config-boolean-value value "GIT_DISCOVERY_ACROSS_FILESYSTEM" t))

(defun ngit-setup--mount-boundary (parent)
  (ngit--die "fatal: not a git repository (or any parent up to mount point %s)\nStopping at filesystem boundary (GIT_DISCOVERY_ACROSS_FILESYSTEM not set)."
             (directory-file-name parent)))

(defun ngit-setup--user-home (name)
  (with-temp-buffer
    (when (and (executable-find "getent")
               (eql 0 (call-process "getent" nil t nil "passwd" name)))
      (nth 5 (split-string (buffer-string) ":")))))

(defun ngit-setup--safe-path (value)
  (cond
   ((string-prefix-p "%(prefix)/" value)
    ;; Git expands the install prefix before realpath.
    (concat "/usr/" (substring value 10)))
   ((string-prefix-p "~/" value)
    (concat (file-name-as-directory (or (getenv "HOME") "~")) (substring value 2)))
   ((string-prefix-p "~" value)
    (let* ((end (string-search "/" value))
           (name (substring value 1 end))
           (home (ngit-setup--user-home name)))
      (unless home (ngit--die "fatal: failed to expand user dir in: '%s'" value))
      (concat home (and end (substring value end)))))
   (t value)))

(defun ngit-setup--safe-directory-p (path)
  (let ((real (ngit-setup--realpath path)) safe)
    (when real
      (dolist (entry (ngit--config-load nil t))
        (when (equal (car entry) "safe.directory")
          (let ((value (cdr entry)))
            (cond
             ((or (not (stringp value)) (equal value "")) (setq safe nil))
             ((equal value "*") (setq safe t))
             (t
              (let ((allowed (ngit-setup--safe-path value)))
                (if (or (string-prefix-p "/" allowed) (equal allowed "."))
                    (let ((normal (ngit-setup--realpath
                                   (if (equal allowed ".") default-directory allowed) t)))
                      (when (and normal
                                 (if (string-suffix-p "/*" normal)
                                     (string-prefix-p (substring normal 0 -1) real)
                                   (equal normal real)))
                        (setq safe t)))
                  (ngit-native-write-stderr
                   (format "warning: safe.directory '%s' not absolute\n" allowed))))))))))
    safe))

(defun ngit-setup--check-ownership (test uid gitfile worktree gitdir)
  (unless (or (and test
                   (not (ngit--config-boolean-value test "GIT_TEST_ASSUME_DIFFERENT_OWNER" t))
                   (or (null gitfile) (ngit--path-owner-p gitfile uid))
                   (or (null worktree) (ngit--path-owner-p worktree uid))
                   (ngit--path-owner-p gitdir uid))
              (ngit-setup--safe-directory-p (or worktree gitdir)))
    (let* ((path (directory-file-name (or worktree gitdir)))
           (quoted (if (string-match-p "[^a-zA-Z0-9_./-]" path)
                       (concat "'" (replace-regexp-in-string "'" "'\\''" path t t) "'")
                     path)))
      (signal 'ngit-dubious-ownership
              (list (format "fatal: detected dubious ownership in repository at '%s'\nTo add an exception for this directory, call:\n\n\tgit config --global --add safe.directory %s"
                            path quoted))))))

(defun ngit--other-repo-environment (&optional keep-config)
  "Return the subprocess environment without repository-local overrides."
  (let ((local '("GIT_ALTERNATE_OBJECT_DIRECTORIES" "GIT_CONFIG"
                 "GIT_CONFIG_PARAMETERS" "GIT_CONFIG_COUNT" "GIT_OBJECT_DIRECTORY"
                 "GIT_DIR" "GIT_WORK_TREE" "GIT_IMPLICIT_WORK_TREE" "GIT_GRAFT_FILE"
                 "GIT_INDEX_FILE" "GIT_NO_REPLACE_OBJECTS" "GIT_REPLACE_REF_BASE"
                 "GIT_PREFIX" "GIT_SHALLOW_FILE" "GIT_COMMON_DIR"))
        kept)
    (dolist (entry process-environment)
      (let* ((end (string-search "=" entry))
             (name (if end (substring entry 0 end) entry)))
        (when (or (not (member name local))
                  (and keep-config (member name '("GIT_CONFIG_COUNT" "GIT_CONFIG_PARAMETERS"))))
          (push entry kept))))
    (nreverse kept)))

(defun ngit--setup-path (path cwd)
  "Expand a repository path, preserving symlink traversal before dotdot."
  (let ((raw (if (and (file-name-absolute-p path) (not (string-prefix-p "~" path)))
                 path (concat cwd path))))
    (or (when (and (not (ngit-windows-p))
                   (or (string-search "/../" raw) (string-suffix-p "/.." raw)))
          (ngit-setup--realpath raw t))
        (expand-file-name raw cwd))))

(defun ngit-setup--explicit (env cwd)
  (when (string= env "")
    (ngit--die "fatal: not a git repository: ''"))
  (let* ((raw-path (if (file-name-absolute-p env) env (concat cwd env)))
         (_kernel (when ngit--bare-option
                    (require 'ngit-discovery-kernel)))
         (path (if ngit--bare-option
                   (let ((checked (ngit--discovery-chdir env cwd)))
                     (cond
                      ((aref checked 0)
                       (file-name-as-directory (aref checked 1)))
                      ((ngit--discovery-raw-file-p raw-path)
                       (file-name-as-directory raw-path))
                      (t (error "%s" (format "fatal: not a git repository: '%s'" env)))))
                 (file-name-as-directory (ngit--setup-path env cwd))))
         (gitfile (directory-file-name path))
         (gitdir (if (file-regular-p gitfile)
                     (ngit--gitdir-from-file gitfile
                                             (file-name-directory gitfile))
                   path)))
    ;; setup_explicit_git_dir: an explicit GIT_DIR must be a repository.
    (unless (ngit--git-directory-p gitdir cwd)
      (error "%s" (format "fatal: not a git repository: '%s'" env)))
    (ngit--setup-repo gitdir cwd nil t)))

(defun ngit-setup--read-worktree-config (repo bare worktree)
  (dolist (entry (ngit--config-read
                  (expand-file-name "config.worktree" (ngit-repo-gitdir repo))
                  repo nil))
    (cond
     ((string= (car entry) "core.bare") (setq bare (cdr entry)))
     ((string= (car entry) "core.worktree") (setq worktree (cdr entry)))))
  (cons bare worktree))

(provide 'ngit-setup-cold)
