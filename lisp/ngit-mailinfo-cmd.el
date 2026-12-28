;;; ngit-mailinfo-cmd.el --- mailinfo command for ngit -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-mailinfo "ngit-mailinfo" (mail &optional scissors quoted-cr keep message-id raw))

(defun ngit-mailinfo--usage ()
  "Report the mailinfo usage line and stop."
  (ngit-native-write-stderr "usage: git mailinfo [<options>] <msg> <patch> < mail\n")
  (ngit--die-with 129 ""))

(defun ngit-cmd-mailinfo (_repo args)
  "Extract mail metadata, message and patch from stdin using ARGS."
  (require 'ngit-mailinfo)
  (let ((scissors nil) (quoted-cr nil) (keep nil) (message-id nil) (raw nil)
        (operands nil) (rest args) (encoding nil))
    (while rest
      (let ((arg (pop rest)))
        (cond
         ((equal arg "-h") (ngit-mailinfo--usage))
         ((equal arg "-k") (setq keep t))
         ((equal arg "-b") (setq keep 'brackets))
         ((member arg '("-m" "--message-id")) (setq message-id t))
         ((equal arg "--no-message-id") (setq message-id nil))
         ((equal arg "--scissors") (setq scissors t))
         ((equal arg "--no-scissors") (setq scissors nil))
         ((equal arg "-n") (setq raw t))
         ((equal arg "-u") (setq raw nil))
         ((or (string-prefix-p "--quoted-cr=" arg) (equal arg "--quoted-cr"))
          (setq quoted-cr (if (string-match "=" arg) (substring arg (1+ (string-match "=" arg)))
                            (pop rest))))
         ((or (string-prefix-p "--encoding=" arg) (equal arg "--encoding"))
          (setq encoding (if (string-match "=" arg) (substring arg (1+ (string-match "=" arg)))
                           (pop rest))))
         ((string-prefix-p "-" arg) (ngit--die-with 129 "unknown option: %s" arg))
         (t (push arg operands)))))
    (setq operands (nreverse operands))
    (unless (= (length operands) 2) (ngit-mailinfo--usage))
    (when (and quoted-cr (not (member quoted-cr '("strip" "warn" "nowarn" "abort"))))
      (ngit--die-with 129 "invalid quoted-cr action: %s" quoted-cr))
    (let* ((mail (ngit-native-read-stdin))
           (info (ngit-mailinfo mail scissors (and quoted-cr (intern quoted-cr)) keep message-id raw))
           (name (aref info 0)) (email (aref info 1)) (subject (aref info 2))
           (date (aref info 3)) (log (aref info 4)) (patch (aref info 5))
           (metadata nil))
      (dolist (item (list (cons "Author" name) (cons "Email" email)
                          (cons "Subject" subject) (cons "Date" date)))
        (when (cdr item) (push (concat (car item) ": " (cdr item) "\n") metadata)))
      (when metadata (princ (concat (apply #'concat (nreverse metadata)) "\n")))
      (write-region log nil (car operands) nil 'silent)
      (write-region patch nil (cadr operands) nil 'silent)
      (if (aref info 7) 1 0))))

(provide 'ngit-mailinfo-cmd)
;;; ngit-mailinfo-cmd.el ends here
