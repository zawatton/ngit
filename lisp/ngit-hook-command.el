;;; ngit-hook-command.el --- git hook subcommands -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-hook-command--subcommand-error (message)
  "Report a root hook subcommand error MESSAGE with Git's usage line."
  (ngit-native-write-stderr
   (format "error: %s\nusage: git hook run [--ignore-missing] [--to-stdin=<path>] <hook-name> [-- <hook-args>]\n\n"
           message))
  (ngit--die-with 129 ""))

(defun ngit-hook-command--stdin (path)
  "Read hook input from PATH, preserving Git's open failure diagnostics."
  (condition-case err
      (with-temp-buffer
        (insert-file-contents-literally path)
        (buffer-string))
    (file-error
     (ngit-native-write-stderr
      (format "fatal: could not open '%s' for reading: %s\n"
              path (or (nth 2 err) "No such file or directory")))
     (ngit--die-with 128 ""))))

(defun ngit-hook-command--run-usage ()
  "Write error usage for `hook run' and stop with Git's status."
  (require 'ngit-cli-usage)
  (ngit-native-write-stderr (ngit-cli--usage-text "hook run"))
  (ngit--die-with 129 ""))

(defun ngit-cmd-hook (repo args)
  "Run a hook subcommand from ARGS in REPO."
  (let ((subcommand (pop args)))
    (unless (equal subcommand "run")
      (ngit-hook-command--subcommand-error
       (if subcommand (format "unknown subcommand: `%s'" subcommand)
         "need a subcommand"))))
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
         (literal (push arg hook-args))
         (t (ngit-hook-command--run-usage)))))
    (unless hook (ngit-hook-command--run-usage))
    (setq hook-args (nreverse hook-args))
    (if (not (ngit-hook-exists-p repo hook))
        (if ignore-missing 0
          (progn
            (ngit-native-write-stderr
             (format "error: cannot find a hook named %s\n" hook))
            1))
      (ngit-hook-run repo hook hook-args
                     (and stdin
                          (ngit-hook-command--stdin stdin))))))

(provide 'ngit-hook-command)
;;; ngit-hook-command.el ends here
