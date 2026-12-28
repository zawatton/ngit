;;; ngit-mail-cmd.el --- Mail plumbing commands for ngit -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-mailsplit "ngit-mailinfo" (data &optional keep-cr mboxrd single))
(declare-function ngit-cli-options--usage-error "ngit-cli-options" (command fmt &rest args))

(defun ngit-cmd-mailsplit (_repo args)
  "Split mbox input ARGS into numbered message files."
  (require 'ngit-mailinfo)
  (let ((prefix "4") (first 1) (outdir ".") (keep-cr nil) (mboxrd nil)
        (inputs nil) (rest args) (bad nil))
    (while rest
      (let ((arg (pop rest)))
        (cond
         ((member arg '("-h" "--help"))
          (ngit-native-write-stderr "usage: git mailsplit [-b] [-d<prec>] [-f<n>] [-o<directory>] [--keep-cr] [--mboxrd] <mbox>...\n")
          (throw 'ngit-command-exit 0))
         ((equal arg "-b") nil)
         ((equal arg "--keep-cr") (setq keep-cr t))
         ((equal arg "--mboxrd") (setq mboxrd t))
         ((string-prefix-p "-d" arg)
          (let ((v (if (> (length arg) 2) (substring arg 2) (pop rest))))
            (if (and v (string-match-p "\\`[0-9]+\\'" v)) (setq prefix v) (setq bad t))))
         ((string-prefix-p "-f" arg)
          (let ((v (if (> (length arg) 2) (substring arg 2) (pop rest))))
            (if (and v (string-match-p "\\`[0-9]+\\'" v)) (setq first (string-to-number v)) (setq bad t))))
         ((string-prefix-p "-o" arg)
          (let ((v (if (> (length arg) 2) (substring arg 2) (pop rest))))
            (if v (setq outdir v) (setq bad t))))
         ((string-prefix-p "-" arg) (setq bad t))
         (t (push arg inputs)))))
    (when (or bad (null inputs)) (ngit-cli-options--usage-error "mailsplit" ""))
    (setq inputs (nreverse inputs))
    (unless (file-directory-p outdir) (make-directory outdir t))
    (let ((number first))
      (dolist (file inputs)
        (let ((messages (ngit-mailsplit (with-temp-buffer
                                          (set-buffer-multibyte nil)
                                          (insert-file-contents-literally file)
                                          (buffer-string)) keep-cr mboxrd)))
          (dolist (mail messages)
            (let ((path (expand-file-name (format (concat "%0" prefix "d") number) outdir)))
              (write-region mail nil path nil 'silent)
              (setq number (1+ number))))))
      (princ (number-to-string (- number first))) (terpri)
      0)))

(provide 'ngit-mail-cmd)
;;; ngit-mail-cmd.el ends here
