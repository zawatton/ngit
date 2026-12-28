;;; ngit-mailinfo-cmd.el --- mailinfo command for ngit -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-mailinfo "ngit-mailinfo" (mail &optional scissors quoted-cr keep message-id raw))

(defconst ngit-mailinfo--usage-text
  (concat "usage: git mailinfo [<options>] <msg> <patch> < mail >info\n\n"
          "    -k                    keep subject\n"
          "    -b                    keep non patch brackets in subject\n"
          "    -m, --[no-]message-id copy Message-ID to the end of commit message\n"
          "    -u                    re-code metadata to i18n.commitEncoding\n"
          "    -n                    disable charset re-coding of metadata\n"
          "    --encoding <encoding> re-code metadata to this encoding\n"
          "    --[no-]scissors       use scissors\n"
          "    --quoted-cr <action>  action when quoted CR is found\n\n"))

(defun ngit-mailinfo--usage (&optional help)
  "Report the mailinfo usage line and stop."
  (if help (princ ngit-mailinfo--usage-text)
    (ngit-native-write-stderr ngit-mailinfo--usage-text))
  (ngit--die-with 129 ""))

(defun ngit-mailinfo--long-option (name)
  "Resolve unique option prefix NAME to a mailinfo long option."
  (let ((matches (seq-filter (lambda (one) (string-prefix-p name one))
                             '("--message-id" "--no-message-id" "--scissors"
                               "--no-scissors" "--quoted-cr" "--encoding"))))
    (and (= (length matches) 1) (car matches))))

(defun ngit-mailinfo--unknown-option (arg)
  "Report unknown mailinfo option ARG and its usage."
  (let ((long (string-prefix-p "--" arg))
        (name (if (string-prefix-p "--" arg) (substring arg 2) (substring arg 1))))
    (ngit-native-write-stderr
     (format "error: unknown %s `%s'\n" (if long "option" "switch") name))
    (ngit-mailinfo--usage)))

(defun ngit-cmd-mailinfo (repo args)
  "Extract mail metadata, message and patch from stdin using ARGS."
  (require 'ngit-mailinfo)
  (let ((scissors nil) (scissors-explicit nil) (quoted-cr nil) (keep nil) (message-id nil) (raw nil)
        (operands nil) (rest args) (encoding nil))
    (while rest
      (let ((arg (pop rest)))
          (when (and (> (length arg) 2) (string-prefix-p "-" arg)
                     (not (string-prefix-p "--" arg)))
            (setq rest (append (mapcar (lambda (c) (concat "-" (char-to-string c)))
                                       (string-to-list (substring arg 1))) rest)
                  arg (pop rest)))
        (let* ((equal-at (string-match "=" arg))
               (name (if equal-at (substring arg 0 equal-at) arg))
               (long (and (string-prefix-p "--" name)
                          (ngit-mailinfo--long-option name))))
        (cond
         ((equal arg "-h") (ngit-mailinfo--usage t))
         ((equal arg "-k") (setq keep t))
         ((equal arg "-b") (setq keep 'brackets))
         ((or (equal arg "-m") (equal long "--message-id")) (setq message-id t))
         ((equal long "--no-message-id") (setq message-id nil))
         ((equal long "--scissors") (setq scissors t scissors-explicit t))
         ((equal long "--no-scissors") (setq scissors nil scissors-explicit t))
         ((equal arg "-n") (setq raw t))
         ((equal arg "-u") (setq raw nil))
         ((equal long "--quoted-cr")
          (unless (or equal-at rest)
            (ngit--die-with 129 "error: option `quoted-cr' requires a value"))
          (setq quoted-cr (if equal-at (substring arg (1+ equal-at)) (pop rest))))
         ((equal long "--encoding")
          (unless (or equal-at rest)
            (ngit--die-with 129 "error: option `encoding' requires a value"))
          (setq encoding (if equal-at (substring arg (1+ equal-at)) (pop rest))))
         ((string-prefix-p "-" arg) (ngit-mailinfo--unknown-option arg))
         (t (push arg operands))))))
    (setq operands (nreverse operands))
    (unless (= (length operands) 2) (ngit-mailinfo--usage))
    (when (and quoted-cr (not (member quoted-cr '("strip" "warn" "nowarn"))))
      (ngit--die-with 129 "error: bad action '%s' for '--quoted-cr'" quoted-cr))
    (when encoding (setq raw t))
    (let ((ngit-mailinfo--target (or encoding "UTF-8")))
     (let* ((mail (ngit-native-read-stdin))
           (info (ngit-mailinfo mail (if scissors-explicit scissors (ngit-config-bool repo "mailinfo.scissors" nil)) (and quoted-cr (intern quoted-cr)) keep message-id raw))
           (name (aref info 0)) (email (aref info 1)) (subject (aref info 2))
           (date (aref info 3)) (log (aref info 4)) (patch (aref info 5))
           (metadata nil))
      (dolist (item (list (cons "Author" name) (cons "Email" email)
                          (cons "Subject" subject) (cons "Date" date)))
        (when (cdr item) (push (concat (car item) ": " (cdr item) "\n") metadata)))
      (condition-case err
          (progn
            (write-region log nil (car operands) nil 'silent)
            (write-region patch nil (cadr operands) nil 'silent))
        (error (ngit--die-with 1 "error: cannot write mailinfo output: %s"
                               (error-message-string err))))
      (when metadata (princ (concat (apply #'concat (nreverse metadata)) "\n")))
      (if (or (aref info 7)
              (and (not name) (not email) (not subject) (not date)
                   (string-empty-p log) (string-empty-p patch)))
          (progn
            (when (and (not (aref info 7)) (not name) (not email)
                       (not subject) (not date) (string-empty-p log)
                       (string-empty-p patch))
              (ngit-native-write-stderr (format "error: empty patch: '%s'\n" (cadr operands))))
            1)
        0)))))

(provide 'ngit-mailinfo-cmd)
;;; ngit-mailinfo-cmd.el ends here
