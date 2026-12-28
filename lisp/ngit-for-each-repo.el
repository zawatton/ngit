;;; ngit-for-each-repo.el --- run ngit commands in configured repos -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-cli--dispatch-command "ngit-cli" (args))

(defun ngit-for-each-repo--validate-key (key)
  "Validate a config KEY with Git's for-each-repo diagnostics."
  (let* ((dot (string-search "." key))
         (last (let ((i (1- (length key))))
                 (while (and (>= i 0) (/= (aref key i) ?.))
                   (setq i (1- i)))
                 i))
         (problem
          (cond
           ((or (null dot) (= dot 0))
            (concat "key does not contain a section: " key))
           ((= last (1- (length key)))
            (concat "key does not contain a variable name: " key))
           ((not (and (string-match-p "\\`[-A-Za-z0-9]+\\." key)
                      (string-match-p "\\.[A-Za-z][-A-Za-z0-9]*\\'" key)))
            (concat "invalid key: " key)))))
    (when problem
      (require 'ngit-cli-usage)
      (ngit-native-write-stderr
       (concat "error: " problem "\n"
               (format "fatal: got bad config --config=%s\n\n" key)
               (ngit-cli--usage-text "for-each-repo")))
      (ngit--die-with 129 ""))))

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
         ((and (not literal) (not command) (string-prefix-p "-" arg))
          (ngit--option-error "for-each-repo" arg "error: unknown option `%s'"
                              (if (string-prefix-p "--" arg) (substring arg 2)
                                (substring arg 1))))
         ((not command) (setq command (list arg)))
         (command (setq command (append command (list arg))))
         (t (setq command (append command (list arg)))))))
    (unless key (ngit--die-with 129 "fatal: missing --config=<config>"))
    (ngit-for-each-repo--validate-key key)
    (let ((status 0)
          (paths (ngit-config-get-all repo key)))
      (when (and paths (not command)) (ngit--option-help "for-each-repo"))
      (catch 'ngit-for-each-repo-stop
        (dolist (path paths)
          (let* ((expanded (ngit--discovery-expand path default-directory))
                 (default-directory (directory-file-name expanded))
                 (repo-status
                  (cond
                   ((not (file-directory-p expanded))
                    (ngit-native-write-stderr
                     (format "fatal: cannot change to '%s': No such file or directory\n"
                             path))
                    (if keep 1 128))
                   ((not (assoc (car command) ngit--commands))
                    (ngit-native-write-stderr
                     (format "git: '%s' is not a git command. See 'git --help'.\n"
                             (car command)))
                    1)
                   (t (ngit-cli--dispatch-command command)))))
            (when (/= repo-status 0)
              (setq status repo-status)
              (unless keep (throw 'ngit-for-each-repo-stop nil))))))
      status)))

(provide 'ngit-for-each-repo)
;;; ngit-for-each-repo.el ends here
