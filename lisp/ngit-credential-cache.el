;;; ngit-credential-cache.el --- credential-cache command surface -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-cli-usage)

(defun ngit-cmd-credential-cache (_repo args)
  "Run the credential-cache helper's usage and option checks."
  (let ((rest args) done)
    (while (and rest (not done))
      (let ((arg (car rest)))
        (cond
         ((member arg '("-h" "--help"))
          (setq done t)
          (princ (concat "usage: git credential-cache [<options>] <action>\n\n"
                         "    --[no-]timeout <n>    number of seconds to cache credentials\n"
                         "    --[no-]socket <path>  path of cache-daemon socket\n\n"))
          (ngit--die-with 129 ""))
         ((or (member arg '("--timeout" "--socket"))
              (string-match-p "\\`--\\(?:timeout\\|socket\\)=" arg)
              (and (> (length arg) 2)
                   (or (string-prefix-p (substring arg 2) "timeout")
                       (string-prefix-p (substring arg 2) "socket"))))
          (let* ((name (if (string-prefix-p "--t" arg) "timeout" "socket"))
                 (value (if (string-match "\\`--[^=]+=\\(.*\\)\\'" arg)
                            (match-string 1 arg)
                          (progn (setq rest (cdr rest)) (car rest)))))
            (unless (and value (not (equal value "")))
              (ngit--die-with 129 (format "error: option `%s' requires a value" name)))
            (setq rest (cdr rest))))
         ((or (string-match-p "\\`--no-timeout\\'" arg)
              (string-match-p "\\`--no-socket\\'" arg)
              (and (> (length arg) 5) (string-prefix-p "--no-" arg)
                   (or (string-prefix-p (substring arg 5) "timeout")
                       (string-prefix-p (substring arg 5) "socket"))))
          (setq rest (cdr rest)))
         ((string-prefix-p "-" arg)
          (ngit-native-write-stderr
           (format "error: unknown option `%s'\n"
                   (replace-regexp-in-string "\\`-+" "" arg)))
          (ngit-cli-usage--exit "credential-cache"))
         (t (setq done t)))))
    (unless (and (= (length rest) 1)
                 (member (car rest) '("get" "store" "erase" "exit")))
      (ngit-cli-usage--exit "credential-cache"))
    ;; Git treats exit against a missing daemon as successful.
    (if (equal (car rest) "exit") 0
      (ngit-cli-usage--exit "credential-cache"))))

(provide 'ngit-credential-cache)
;;; ngit-credential-cache.el ends here
