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
          (mboxrd nil) (inputs nil) (rest args) (options t) (old-style nil))
      (while rest
        (let ((arg (pop rest)))
          (cond
           ((and options (equal arg "--")) (setq options nil))
           ((and options (member arg '("-h" "--help")))
            (ngit-native-write-stderr ngit-mailsplit--usage)
            (ngit--die-with 129 ""))
           ((and options (equal arg "-b")) (setq allow-single t))
           ((and options (equal arg "--mboxrd")) (setq mboxrd t))
           ((and options (equal arg "--keep-cr")) (setq keep-cr t))
           ((and options (string-prefix-p "-d" arg))
            (let ((v (if (> (length arg) 2) (substring arg 2) (pop rest))))
              (if (and v (string-match-p "\\`[0-9]+\\'" v)
                       (<= 3 (string-to-number v) 9))
                  (setq prefix (string-to-number v))
                (ngit-mailsplit--usage-error))))
           ((and options (string-prefix-p "-f" arg))
            (let ((v (if (> (length arg) 2) (substring arg 2) (pop rest))))
              (if (and v (string-match-p "\\`[0-9]+\\'" v))
                  (setq first (1+ (string-to-number v)))
                (ngit-mailsplit--usage-error))))
           ((and options (string-prefix-p "-o" arg) (> (length arg) 2))
            (setq outdir (substring arg 2)))
           ((and options (equal arg "-") outdir)
            (ngit-mailsplit--usage-error arg))
           ((and options (string-prefix-p "-" arg) (not (equal arg "-")))
            (ngit-mailsplit--usage-error arg))
           (t (push arg inputs)))))
      (setq inputs (nreverse inputs))
      (when (and (null outdir) inputs)
        (setq outdir (pop inputs) old-style t))
      (unless outdir (ngit-mailsplit--usage-error))
      (when (null inputs) (setq inputs (list nil)))
      (let ((number first))
        (dolist (input (if (and (= (length inputs) 1) (null (car inputs)))
                           (list (cons nil nil))
                         (ngit-mailsplit--input-files inputs)))
          (let* ((file (car input)) (maildir (cdr input))
                 (data (cond ((null file) (ngit-native-read-stdin))
                             ((equal file "-")
                              (if old-style "" (ngit-native-read-stdin)))
                             (t
                              (condition-case nil
                                  (with-temp-buffer
                                    (set-buffer-multibyte nil)
                                    (insert-file-contents-literally file)
                                    (buffer-string))
                                (file-missing
                                 (ngit--die-with 1 "error: cannot stat %s: No such file or directory" file))))))
                 (first-line-end (or (ngit--byte-pos data ?\n 0) (length data)))
                 (messages (ngit-mailsplit data keep-cr mboxrd maildir)))
            (when (and (not allow-single) (not maildir) (not (equal file "-")) (> (length data) 0)
                       (not (ngit-mailsplit--from-line-p (substring data 0 first-line-end))))
              (ngit--die-with 1 "corrupt mailbox"))
            (dolist (mail messages)
              (let ((path (concat (file-name-as-directory outdir)
                                  (format (format "%%0%dd" prefix) number))))
                (when (file-exists-p path)
                  (ngit--die "fatal: unable to create '%s': File exists" path))
                (unless (file-directory-p (file-name-directory path))
                  (ngit--die "fatal: unable to create '%s': No such file or directory" path))
                (condition-case nil (write-region mail nil path nil 'silent)
                  (error (ngit--die "fatal: unable to create '%s': Permission denied" path)))
                (setq number (1+ number))))))
        (princ (number-to-string (- number first)))
        (terpri)
        0))))

(provide 'ngit-mail-cmd)
;;; ngit-mail-cmd.el ends here
