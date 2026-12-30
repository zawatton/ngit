;;; ngit-credential-cache-daemon.el --- foreground credential cache service -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-credential-cache)
(require 'ngit-cli-usage)

(defun ngit-cmd-credential-cache-daemon (_repo args)
  "Serve a credential cache on the Unix socket named by ARGS."
  (let ((rest args) done)
    (while (and rest (not done))
      (let ((arg (car rest)))
        (cond
         ((member arg '("-h" "--help"))
          (princ (ngit-cli--usage-text "credential-cache--daemon"))
          (ngit--die-with 129 ""))
         ((equal arg "--") (pop rest) (setq done t))
         ((or (and (string-prefix-p "--" arg) (> (length arg) 2)
                   (string-prefix-p (substring arg 2) "debug"))
              (and (string-prefix-p "--no-" arg) (> (length arg) 5)
                   (string-prefix-p (substring arg 5) "debug")))
          (pop rest))
         ((string-prefix-p "-" arg)
          (ngit-native-write-stderr (format "error: unknown option `%s'\n"
                                             (replace-regexp-in-string "\\`-+" "" arg)))
          (ngit-cli-usage--exit "credential-cache--daemon"))
         (t (setq done t)))))
    (unless (= (length rest) 1) (ngit-cli-usage--exit "credential-cache--daemon"))
    (let* ((owner (nl-ffi-memory-allocate 300000))
           (ngit-credential-cache--memory (nl-ffi-memory-address owner))
           (ngit-credential-cache--socket (car rest)))
      (unwind-protect
          (let ((listener (ngit-credential-cache--listen)))
            (unless listener (ngit--die "fatal: cache socket is already in use"))
            (princ "ok\n")
            (ngit-credential-cache--daemon listener))
        (nl-ffi-memory-release owner))))
  0)

(provide 'ngit-credential-cache-daemon)
;;; ngit-credential-cache-daemon.el ends here
