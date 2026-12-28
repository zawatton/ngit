;;; ngit-for-each-repo.el --- run ngit commands in configured repos -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-cli--dispatch-command "ngit-cli" (args))

(defun ngit-cmd-for-each-repo (repo args)
  "Run the ngit command in ARGS in each REPO configured by --config."
  (let ((key nil) (keep nil) (command nil) (literal nil))
    (while args
      (let* ((arg (pop args))
             (eqpos (and (string-prefix-p "--" arg) (string-search "=" arg)))
             (name (if eqpos (substring arg 0 eqpos) arg)))
        (cond
         ((and (not literal) (equal arg "--")) (setq literal t))
         ((and (not literal) (equal arg "-h")) (ngit--option-help "for-each-repo"))
         ((and (not literal) (equal name "--keep-going")) (setq keep (not (equal name "--no-keep-going"))))
         ((and (not literal) (equal name "--no-keep-going")) (setq keep nil))
         ((and (not literal) (equal name "--config"))
          (setq key (if eqpos (substring arg (1+ eqpos))
                      (or (pop args) (ngit--option-missing "for-each-repo" arg)))))
         ((and (not literal) (not command))
          (setq command (list arg)))
         ((not literal) (setq command (append command (list arg))))
         ((and (not literal) (string-prefix-p "-" arg))
          (ngit--option-error "for-each-repo" arg "error: unknown option `%s'"
                              (if (string-prefix-p "--" arg) (substring arg 2)
                                (substring arg 1))))
         (t (push arg command)))))
    (setq command (nreverse command))
    (unless key (ngit--option-missing "for-each-repo" "--config"))
    (unless command (ngit--option-help "for-each-repo"))
    (let ((status 0)
          (paths (ngit-config-get-all repo key)))
      (catch 'ngit-for-each-repo-stop
        (dolist (path paths)
          (let ((default-directory (directory-file-name
                                    (ngit--discovery-expand path default-directory))))
            (if (not (assoc (car command) ngit--commands))
                (progn
                  (ngit-native-write-stderr
                   (format "git: '%s' is not a git command. See 'git --help'.\n"
                           (car command)))
                  (setq status 1))
              (setq status (ngit-cli--dispatch-command command)))
            (when (and (/= status 0) (not keep))
              (throw 'ngit-for-each-repo-stop nil)))))
      status)))

(provide 'ngit-for-each-repo)
;;; ngit-for-each-repo.el ends here
