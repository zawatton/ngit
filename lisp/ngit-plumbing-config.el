;;; ngit-plumbing-config.el --- Validate config for text plumbing -*- lexical-binding: t; -*-

(require 'ngit-cli)
(require 'ngit-config)

(defun ngit-plumbing-config--error (entry message)
  (let* ((key (car entry))
         (origin (gethash entry ngit--config-entry-origins))
         (where (if (consp origin) (car origin) origin)))
    (if (equal where "command line:")
        (ngit--die "error: %s\nfatal: unable to parse '%s' from command-line config" message key)
      (ngit--die "error: %s\nfatal: bad config variable '%s' in file '%s' at line %s"
                 message key (if (and where (string-prefix-p "file:" where)) (substring where 5) where)
                 (or (cdr-safe origin) "?")))))

(defun ngit-plumbing-config--string (entry)
  (or (and (stringp (cdr entry)) (cdr entry))
      (ngit-plumbing-config--error entry (format "missing value for '%s'" (car entry)))))

(defun ngit-plumbing-config--entry (entry command)
  (let ((key (car entry)))
    (ngit--config-validate-entry entry (gethash entry ngit--config-entry-origins) command)
    (cond
     ((member key '("core.commentchar" "core.commentstring"))
      (when (equal (ngit-plumbing-config--string entry) "")
        (ngit-plumbing-config--error entry (concat key " must have at least one character"))))
     ((member key '("core.editor" "core.excludesfile" "core.attributesfile"
                    "user.name" "user.email" "author.name" "author.email"
                    "committer.name" "committer.email"))
      (ngit-plumbing-config--string entry)))))

(defun ngit-plumbing-config--get (repo key)
  (let (value)
    (dolist (entry (ngit-config-entries repo))
      (when (equal (car entry) key)
        (setq value (ngit-plumbing-config--string entry))))
    value))

(provide 'ngit-plumbing-config)
;;; ngit-plumbing-config.el ends here
