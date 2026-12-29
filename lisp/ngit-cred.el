;;; ngit-cred.el --- credential command line interface -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-credential)
(require 'ngit-cli-usage)

(defun ngit-cmd-credential (_repo args)
  "Run credential plumbing ARGS."
  (if (equal args '("capability"))
      (progn (princ "version 0\ncapability authtype\ncapability state\n") 0)
    (ngit-cli-usage--exit "credential")))

(provide 'ngit-cred)
;;; ngit-cred.el ends here
