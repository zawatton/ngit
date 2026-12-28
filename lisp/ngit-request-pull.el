;;; ngit-request-pull.el --- request-pull command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-cli-usage)
(require 'ngit-log)

(defun ngit-cmd-request-pull (repo args)
  "Implement the equal-tip request-pull case for REPO and ARGS."
  (let ((bad nil) (empty (null args)) (original (copy-sequence args)))
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "-h") (ngit--option-help "request-pull"))
         ((equal arg "-p"))
         ((and (string-prefix-p "-" arg) (not (equal arg "-")))
          (setq bad arg))))
      (when bad
        (ngit-native-write-stderr
         (format "error: unknown option `%s'\n" (substring bad 1)))
        (ngit-native-write-stderr (ngit-cli--usage-text "request-pull"))
        (ngit--die-with 129 "")))
    (if empty
        (progn
          (princ (ngit-cli--usage-text "request-pull"))
          1)
      (let* ((start (nth 0 original))
             (url (nth 1 original))
             (end (or (nth 2 original) "HEAD"))
             (start-hex (ngit-rev-parse repo start))
             (end-hex (ngit-rev-parse repo end)))
        (unless (equal start-hex end-hex)
          (ngit--die-with 1 "fatal: request-pull ranges are not implemented"))
        (let* ((obj (ngit-read-object repo (ngit-unhex end-hex)))
               (parsed (ngit-parse-commit (cdr obj)))
               (author (ngit--split-ident (ngit-header parsed "author")))
               (subject (car (split-string (plist-get parsed :message) "\n")))
               (date (ngit-show-date (nth 1 author) (nth 2 author) '(iso))))
          (ngit--emit
           (format "The following changes since commit %s:\n\n  %s (%s)\n\n"
                   start-hex subject date)
           (format "are available in the Git repository at:\n\n  %s %s\n\n"
                   url end)
           (format "for you to fetch changes up to %s:\n\n  %s (%s)\n\n"
                   end-hex subject date)
           "----------------------------------------------------------------\n")
          0)))))

(provide 'ngit-request-pull)
;;; ngit-request-pull.el ends here
