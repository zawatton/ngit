;;; ngit-hook-command.el --- git hook subcommands -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-cmd-hook (repo args)
  "Run a hook subcommand from ARGS in REPO."
  (unless (equal (pop args) "run")
    (ngit--option-help "hook"))
  (let ((ignore-missing nil) (stdin nil) (hook nil) (hook-args nil)
        (literal nil))
    (while args
      (let* ((arg (pop args))
             (eqpos (and (string-prefix-p "--" arg) (string-search "=" arg)))
             (name (if eqpos (substring arg 0 eqpos) arg)))
        (cond
         ((and (not literal) (equal arg "--")) (setq literal t))
         ((and (not literal) (equal arg "-h")) (ngit--option-help "hook run"))
         ((and (not literal) (equal name "--ignore-missing"))
          (setq ignore-missing t))
         ((and (not literal) (equal name "--no-ignore-missing"))
          (setq ignore-missing nil))
         ((and (not literal) (equal name "--to-stdin"))
          (setq stdin (if eqpos (substring arg (1+ eqpos))
                        (or (pop args) (ngit--option-missing "hook run" arg)))))
         ((and (not literal) (string-prefix-p "-" arg))
          (ngit--option-error "hook run" arg "error: unknown option `%s'"
                              (if (string-prefix-p "--" arg)
                                  (substring arg 2) (substring arg 1))))
         ((not hook) (setq hook arg))
         (t (push arg hook-args)))))
    (unless hook
      (ngit-native-write-stderr
       (concat "usage: git hook run [--ignore-missing] [--to-stdin=<path>] <hook-name> [-- <hook-args>]\n\n    --[no-]ignore-missing silently ignore missing requested <hook-name>\n    --[no-]to-stdin <path>\n"
               (make-string 12 ? ) "file to read into hooks' stdin\n\n"))
      (ngit--die-with 129 ""))
    (setq hook-args (nreverse hook-args))
    (if (not (ngit-hook-exists-p repo hook))
        (if ignore-missing 0
          (progn
            (ngit-native-write-stderr
             (format "error: cannot find a hook named %s\n" hook))
            1))
      (ngit-hook-run repo hook hook-args
                     (and stdin
                          (with-temp-buffer
                            (insert-file-contents-literally stdin)
                            (buffer-string)))))))

(provide 'ngit-hook-command)
;;; ngit-hook-command.el ends here
