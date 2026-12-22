;;; ngit-history-diagnostics.el --- History command errors -*- lexical-binding: t; -*-

(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit--object-type "ngit-rev" (repo hex))

(defun ngit-history-replay-object-error (repo action object)
  (ngit--die-with 128 "error: %s: can't cherry-pick a %s\nfatal: %s failed"
                  (car object) (ngit--object-type repo (cdr object)) action))

(provide 'ngit-history-diagnostics)
;;; ngit-history-diagnostics.el ends here
