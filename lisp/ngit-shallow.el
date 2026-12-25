;;; ngit-shallow.el --- shallow repository boundaries -*- lexical-binding: t; -*-

(require 'ngit-store)

(defvar ngit-shallow--cache nil)

(defun ngit-shallow-file (repo)
  (or (getenv "GIT_SHALLOW_FILE")
      (expand-file-name "shallow" (ngit-repo-commondir repo))))

(defun ngit-shallow-read (repo)
  (let ((path (ngit-shallow-file repo)))
    (when (file-exists-p path)
      (let ((oids (split-string (ngit--read-file path) "\n" t)))
        (dolist (oid oids)
          (unless (ngit-hex-p oid ngit-hash-hex)
            (error "fatal: invalid shallow line: %s" oid)))
        (mapcar #'downcase oids)))))

(defun ngit-shallow-oids (repo)
  (let ((cached (assq repo ngit-shallow--cache)))
    (if cached (cdr cached)
      (let ((oids (ngit-shallow-read repo)))
        (push (cons repo oids) ngit-shallow--cache)
        oids))))

(defun ngit-shallow-p (repo oid)
  (member oid (ngit-shallow-oids repo)))

(defun ngit-shallow-forget (repo)
  (setq ngit-shallow--cache (assq-delete-all repo ngit-shallow--cache)))

(provide 'ngit-shallow)
;;; ngit-shallow.el ends here
