;;; ngit-exec-path.el --- lazy Git executable path setup -*- lexical-binding: t; -*-

;;; Commentary:

;; git_exec_path() selects the path and setup_path() prepends it for child
;; processes. Keep this setup out of the ordinary builtin command path.

;;; Code:

(require 'ngit-store)

(defvar ngit-exec-path--prepared nil
  "Non-nil after this invocation's subprocess search path was prepared.")

(defun ngit-exec-path--cwd ()
  "Return the invocation directory used to resolve relative exec paths."
  (or (and (boundp 'ngit--invocation-directory) ngit--invocation-directory)
      default-directory))

(defun ngit-exec-path-value ()
  "Return the effective executable path for this invocation."
  (let ((explicit (and (boundp 'ngit--exec-path-option)
                       ngit--exec-path-option)))
    (if explicit
        explicit
      (let ((environment (getenv "GIT_EXEC_PATH")))
        (if (and environment (not (string= environment "")))
            environment
          (expand-file-name "../bin" ngit-native--dir))))))

(defun ngit-exec-path-setup ()
  "Export Git's effective executable path and prepend it to PATH.
Git's setup_path() adds the exec directory before other PATH entries."
  (unless ngit-exec-path--prepared
    (let* ((explicit (and (boundp 'ngit--exec-path-option)
                          ngit--exec-path-option))
           (path (ngit-exec-path-value))
           (cwd (ngit-exec-path--cwd)))
      (ngit-hook-setenv "GIT_EXEC_PATH" path)
      (let* ((windows (and (fboundp 'ngit-windows-p) (ngit-windows-p)))
             (path-name (if (and windows (null (getenv "PATH"))) "Path" "PATH"))
             (old-path (getenv path-name)))
        (cond
         ((and explicit (string= explicit ""))
          (unless old-path
            (ngit-hook-setenv path-name (if windows "" "/usr/bin:/bin"))))
         (t
          (let ((absolute (if (and (file-name-absolute-p path)
                                   (not (string-prefix-p "~" path)))
                              path (concat (file-name-as-directory cwd) path))))
            (ngit-hook-setenv path-name
                              (concat absolute (if windows ";" ":")
                                      (or old-path (if windows "" "/usr/bin:/bin"))))))))
      (setq ngit-exec-path--prepared t))))

(defun ngit-exec-path-find-command (name)
  "Find executable NAME in the prepared PATH, skipping directories."
  (ngit-exec-path-setup)
  (if (and (fboundp 'ngit-windows-p) (ngit-windows-p))
      (progn
        (require 'ngit-windows-process)
        (ngit-win-process-executable name))
    (let ((directories (parse-colon-path (or (getenv "PATH") ""))) found)
      (while (and directories (not found))
        (let* ((directory (or (car directories) ""))
               (prefix (if (and (file-name-absolute-p directory)
                                (not (string-prefix-p "~" directory)))
                           directory
                         (concat (file-name-as-directory (ngit-exec-path--cwd))
                                 directory)))
               (prefix (file-name-as-directory prefix))
               (directory
                (if (string-search "/../" prefix)
                    (progn
                      (require 'ngit-discovery-kernel)
                      (let ((result (ngit--discovery-chdir prefix
                                                           (ngit-exec-path--cwd))))
                        (and (aref result 0) (file-name-as-directory (aref result 1)))))
                  prefix))
               (candidate (and directory (concat directory name))))
          (when (and candidate (file-regular-p candidate)
                     (file-executable-p candidate))
            (setq found candidate)))
        (setq directories (cdr directories)))
      found)))

(defun ngit-cli--external-command-path (name)
  "Find the executable for external Git command NAME, if one is visible."
  (when (stringp name)
    (ngit-exec-path-find-command (concat "git-" name))))

(provide 'ngit-exec-path)

;;; ngit-exec-path.el ends here
