;;; ngit-refs-command.el --- reference maintenance commands -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-cmd-refs (repo args)
  "Implement the supported refs subcommands for REPO."
  (let ((sub (pop args)))
    (cond
     ((equal sub "verify")
      (when (and args (not (member (car args) '("--strict" "--no-strict" "--verbose" "--no-verbose" "-h"))))
        (ngit--die-with 129 "usage: 'git refs verify' takes no arguments"))
      (let ((verbose nil))
        (dolist (arg args)
          (cond
           ((equal arg "--verbose") (setq verbose t))
           ((equal arg "--no-verbose") (setq verbose nil))
           ((member arg '("--strict" "--no-strict")))
           ((equal arg "-h") (ngit--option-help "refs verify"))
           (t (ngit--option-error "refs verify" arg
                                  "error: unknown option `%s'"
                                  (if (string-prefix-p "--" arg)
                                      (substring arg 2) (substring arg 1))))))
        (when verbose
          (ngit-native-write-stderr "Checking references consistency\n")
          (dolist (ref (ngit-list-refs repo "refs/"))
            (ngit-native-write-stderr (format "Checking %s\n" (car ref)))))
        0))
     ((equal sub "migrate")
      (let ((format nil) (dry-run nil))
        (while args
          (let* ((arg (pop args))
                 (eqpos (and (string-prefix-p "--" arg) (string-search "=" arg)))
                 (name (if eqpos (substring arg 0 eqpos) arg)))
            (cond
             ((equal name "--dry-run") (setq dry-run t))
             ((equal name "--no-dry-run") (setq dry-run nil))
             ((equal name "--ref-format")
              (setq format (if eqpos (substring arg (1+ eqpos))
                             (or (pop args) (ngit--option-missing "refs migrate" arg)))))
             ((equal arg "-h") (ngit--option-help "refs migrate"))
             ((string-prefix-p "-" arg)
              (ngit--option-error "refs migrate" arg "error: unknown option `%s'"
                                  (if (string-prefix-p "--" arg)
                                      (substring arg 2) (substring arg 1))))
             (t (ngit--option-error "refs migrate" arg
                                    "error: unexpected argument '%s'" arg)))))
        (unless format
          (ngit-native-write-stderr "usage: missing --ref-format=<format>\n")
          (ngit--die-with 129 ""))
        (cond
         ((equal format "reftable")
          (ngit--die-with 128 "fatal: ngit does not support reftable reference storage"))
         ((equal format "files")
          (ngit--die-with 255 "error: repository already uses 'files' format"))
         (t (ngit--die-with 255 "error: unknown ref storage format '%s'" format)))))
     ((equal sub "-h") (ngit--option-help "refs"))
     ((and sub (string-prefix-p "-" sub))
      (ngit-native-write-stderr
       (format "error: unknown option `%s'\n"
               (if (string-prefix-p "--" sub) (substring sub 2) (substring sub 1))))
      (require 'ngit-cli-usage)
      (ngit-native-write-stderr (ngit-cli--usage-text "refs"))
      (ngit--die-with 129 ""))
     (t (ngit--option-help "refs")))))

(provide 'ngit-refs-command)
;;; ngit-refs-command.el ends here
