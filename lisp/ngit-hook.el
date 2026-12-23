;;; ngit-hook.el --- shared Git hook runner -*- lexical-binding: t; -*-

;;; Commentary:

;; Hooks are discovered lazily by ngit-config.el.  This file is loaded only
;; when the requested hook exists and is executable.  Execution uses the raw
;; transport process substrate so stdout and stderr can share fd 2 without an
;; Emacs process filter changing bytes or output order.

;;; Code:

(require 'ngit-config)
(unless (featurep 'ngit-transport-process)
  (load (expand-file-name "ngit-transport-process.el" ngit-native--dir) nil t))

(defvar ngit-hook-output-function nil
  "When set, pass the hook's combined output to this function.")

(defun ngit-hook--capture (argv environment cwd input)
  (let ((path (make-temp-file "ngit-hook-")))
    (unwind-protect
        (let* ((command (append (list "/bin/sh" "-c" "out=$1; shift; exec \"$@\" >\"$out\" 2>&1"
                                      "ngit-hook" path)
                                argv))
               (status (ngit-transport-run-command command environment cwd input))
               (size (ngit-native-file-size path))
               (offset 0))
          (while (< offset size)
            (let* ((count (min 65515 (- size offset)))
                   (chunk (ngit-native-read-bytes path offset count)))
              (unless (= (length chunk) count) (error "ngit: short read from hook output"))
              (funcall ngit-hook-output-function chunk)
              (setq offset (+ offset count))))
          status)
      (ngit-native-close path)
      (remhash path ngit-native--sizes)
      (ngit-delete-file path))))

(defun ngit-hook--env-name (entry)
  (let ((equal (string-search "=" entry)))
    (if equal (substring entry 0 equal) entry)))

(defun ngit-hook--env-apply (base changes)
  "Apply CHANGES to complete environment BASE.
An entry `KEY=value' sets KEY and a bare `KEY' removes it."
  (dolist (change changes)
    (let ((name (ngit-hook--env-name change)) kept)
      (dolist (entry base)
        (unless (equal name (ngit-hook--env-name entry))
          (push entry kept)))
      (setq base (nreverse kept))
      (when (string-search "=" change)
        (setq base (append base (list change))))))
  base)

(defun ngit-hook--env-value (environment name)
  "Return NAME's value in complete ENVIRONMENT, or nil when absent."
  (let ((prefix (concat name "=")) value)
    (dolist (entry environment)
      (when (string-prefix-p prefix entry)
        (setq value (substring entry (length prefix)))))
    value))

(defun ngit-hook--prefix (repo)
  "Return GIT_PREFIX for REPO at the current invocation directory."
  (let ((worktree (ngit--hook-worktree repo)))
    (if (null worktree) ""
      (let ((cwd (file-name-as-directory (expand-file-name default-directory)))
            (worktree (file-name-as-directory (expand-file-name worktree))))
        (cond
         ((equal cwd worktree) "")
         ((string-prefix-p worktree cwd)
          (file-name-as-directory (substring cwd (length worktree))))
         (t ""))))))

(defun ngit-hook--gitdir (repo)
  "Return the GIT_DIR spelling for a hook running in REPO."
  (let* ((explicit (getenv "GIT_DIR"))
         (top (ngit-repo-toplevel repo))
         (gitdir (directory-file-name (ngit-repo-gitdir repo)))
         (cwd (file-name-as-directory (expand-file-name default-directory))))
    (cond
     ((and explicit (not (string= explicit "")))
      (cond
       ((or (file-regular-p explicit)
            (and top (not (equal cwd top)) (ngit-repo-invocation-inside-worktree-p repo)))
        gitdir)
       ((or (file-name-absolute-p explicit) (equal cwd (ngit--hook-cwd repo))) explicit)
       ;; chdir_notify retains the original spelling of relative git paths.
       (t (concat cwd explicit))))
     ((null top) ".")
     ((equal gitdir (expand-file-name ".git" top)) nil)
     (t gitdir))))

(defun ngit-hook--repository-env (repo)
  "Return repository context changes Git exports for REPO's hooks."
  (let* ((gitdir (ngit-hook--gitdir repo))
         (changes (list (if gitdir (concat "GIT_DIR=" gitdir) "GIT_DIR")
                        (concat "GIT_PREFIX=" (ngit-hook--prefix repo)))))
    (when (getenv "GIT_WORK_TREE")
      (setq changes (append changes (list "GIT_WORK_TREE=."))))
    changes))

(defun ngit-hook--run (repo name args input env)
  "Implementation for the lazy `ngit-hook-run' entry point."
  (require 'ngit-exec-path)
  (ngit-exec-path-setup)
  (let* ((absolute (ngit--hook-path repo name))
         (environment (ngit-hook--env-apply
                       (ngit-hook--env-apply process-environment
                                             (ngit-hook--repository-env repo))
                       env))
         (effective-gitdir (ngit-hook--env-value environment "GIT_DIR"))
         (path (ngit--hook-command-path
                repo name absolute
                (and effective-gitdir
                     (file-name-absolute-p effective-gitdir))))
         (args (or args nil))
         (argv (cons path args))
         (fallback (if (and (fboundp 'ngit-windows-p) (ngit-windows-p))
                       (let ((shell (getenv "NGIT_WINDOWS_SHELL")))
                         (and shell (append (list shell path) args)))
                     (append (list "/bin/sh" path) args))))
    (cond ((null path) 0)
          (ngit-hook-output-function
           (ngit-hook--capture argv environment (ngit--hook-cwd repo) input))
          (t (ngit-transport-run-command argv environment (ngit--hook-cwd repo)
                                        input fallback (equal name "pre-push"))))))

(provide 'ngit-hook)

;;; ngit-hook.el ends here
