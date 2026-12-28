;;; ngit-mail-cmd.el --- Mail plumbing commands for ngit -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-mailsplit "ngit-mailinfo" (data &optional keep-cr mboxrd single))

(defconst ngit-mailsplit--usage
  "usage: git mailsplit [-d<prec>] [-f<n>] [-b] [--keep-cr] -o<directory> [(<mbox>|<Maildir>)...]\n")

(defun ngit-mailsplit--usage-error (&optional unknown)
  "Report mailsplit usage, or UNKNOWN option error."
  (if unknown
      (ngit--die-with 128 "fatal: unknown option: %s" unknown)
    (ngit-native-write-stderr ngit-mailsplit--usage)
    (ngit--die-with 129 "")))

(defun ngit-mailsplit--input-files (inputs)
  "Expand mbox INPUTS to (PATH . MAILDIR-P) entries."
  (apply #'append
         (mapcar (lambda (file)
                   (if (file-directory-p file)
                       (let ((cur (expand-file-name "cur" file))
                             (new (expand-file-name "new" file)))
                         (append (and (file-directory-p cur)
                                      (mapcar (lambda (x) (cons x t))
                                              (directory-files cur t "^[^.].*")))
                                 (and (file-directory-p new)
                                      (mapcar (lambda (x) (cons x t))
                                              (directory-files new t "^[^.].*")))))
                     (list (cons file nil))))
                 inputs)))

(defun ngit-cmd-mailsplit (_repo args)
  "Split mbox and Maildir input ARGS into numbered message files."
  (require 'ngit-mailinfo)
  (catch 'done
    (let ((prefix 4) (first 1) (outdir nil) (keep-cr nil) (allow-single nil)
          (inputs nil) (rest args))
      (while rest
        (let ((arg (pop rest)))
          (cond
           ((member arg '("-h" "--help"))
            (ngit-native-write-stderr ngit-mailsplit--usage)
            (ngit--die-with 129 ""))
           ((equal arg "-b") (setq allow-single t))
           ((equal arg "--keep-cr") (setq keep-cr t))
           ((string-prefix-p "-d" arg)
            (let ((v (if (> (length arg) 2) (substring arg 2) (pop rest))))
              (if (and v (string-match-p "\\`[0-9]+\\'" v)
                       (<= 3 (string-to-number v) 9))
                  (setq prefix (string-to-number v))
                (ngit-mailsplit--usage-error))))
           ((string-prefix-p "-f" arg)
            (let ((v (if (> (length arg) 2) (substring arg 2) (pop rest))))
              (if (and v (string-match-p "\\`[0-9]+\\'" v))
                  (setq first (1+ (string-to-number v)))
                (ngit-mailsplit--usage-error))))
           ((string-prefix-p "-o" arg)
            (let ((v (if (> (length arg) 2) (substring arg 2) (pop rest))))
              (if v (setq outdir v) (ngit-mailsplit--usage-error))))
           ((string-prefix-p "-" arg)
            (ngit-mailsplit--usage-error arg))
           (t (push arg inputs)))))
      (setq inputs (nreverse inputs))
      (unless (and inputs outdir) (ngit-mailsplit--usage-error))
      (let ((number first))
        (dolist (input (ngit-mailsplit--input-files inputs))
          (let* ((file (car input)) (maildir (cdr input))
                 (data (with-temp-buffer
                         (set-buffer-multibyte nil)
                         (insert-file-contents-literally file)
                         (buffer-string)))
                 (first-line-end (or (ngit--byte-pos data ?\n 0) (length data)))
                 (messages (ngit-mailsplit data keep-cr nil maildir)))
            (when (and (not allow-single) (not maildir) (> (length data) 0)
                       (not (ngit-mailsplit--from-line-p (substring data 0 first-line-end))))
              (ngit--die-with 1 "corrupt mailbox"))
            (dolist (mail messages)
              (let ((path (concat (file-name-as-directory outdir)
                                  (format (format "%%0%dd" prefix) number))))
                (when (file-exists-p path)
                  (ngit--die "fatal: unable to create '%s': File exists" path))
                (write-region mail nil path nil 'silent)
                (setq number (1+ number))))))
        (princ (number-to-string (- number first)))
        (terpri)
        0))))

(provide 'ngit-mail-cmd)
;;; ngit-mail-cmd.el ends here
