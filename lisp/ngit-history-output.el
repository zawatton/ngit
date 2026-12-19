;;; ngit-history-output.el --- shared history output-file support -*- lexical-binding: t; -*-

;;; Commentary:

;; Lazy helpers for output-file handling in log/show/format-patch.

;;; Code:

(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-write-file "ngit-write" (path data &optional excl append mode))

(defvar ngit--invocation-directory)
(defvar ngit--out-externals)
(declare-function ngit-diff-helper-expand "ngit-diff-helper" (text &optional divert))

(defun ngit-history-output-write-file (path data)
  "Write DATA to PATH relative to the command invocation directory.
Report file-open errors in Git's diagnostic form."
  (when ngit--out-externals (setq data (ngit-diff-helper-expand data t)))
  (require 'ngit-write)
  (let ((target (expand-file-name path (or ngit--invocation-directory default-directory))))
    (cond
     ((file-directory-p target)
      (ngit--die "fatal: could not open '%s' for writing: Is a directory" path))
     ((not (file-directory-p (file-name-directory target)))
      (ngit--die "fatal: could not open '%s' for writing: No such file or directory" path))
     (t
      (condition-case err
          (ngit-write-file target data)
        (error
         (ngit--die "fatal: could not open '%s' for writing: %s"
                    path (error-message-string err))))))))

(provide 'ngit-history-output)

;;; ngit-history-output.el ends here
