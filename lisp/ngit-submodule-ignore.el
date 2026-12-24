;;; ngit-submodule-ignore.el --- which submodule changes to ignore -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded only when a gitlink is compared.  --ignore-submodules wins over
;; submodule.NAME.ignore (configuration, then .gitmodules), which wins over
;; diff.ignoreSubmodules.  A mode is `all', `dirty', `untracked' or nil.

;;; Code:

(require 'ngit-changes)
(require 'ngit-submodule-common)

(declare-function ngit--die "ngit-cli" (fmt &rest args))

(defvar ngit-submodule-ignore--modules nil
  "The last (REPO . MODULES) read.")

(defun ngit-submodule-ignore--symbol (value)
  (setq value (downcase value))
  (unless (member value '("all" "dirty" "untracked" "none"))
    (ngit--die "fatal: bad --ignore-submodules argument: %s" value))
  (unless (equal value "none") (intern value)))

(defun ngit-submodule-ignore-configured (repo)
  "Return the mode that diff.ignoreSubmodules of REPO asks for."
  (let ((value (ngit-config-get repo "diff.ignoreSubmodules")))
    (and value (ngit-submodule-ignore--symbol value))))

(defun ngit-submodule-ignore--own (repo path)
  "Return the setting of the submodule at PATH: a string or nil."
  (unless (eq (car ngit-submodule-ignore--modules) repo)
    (setq ngit-submodule-ignore--modules (cons repo (ngit-submodule-modules repo))))
  (let ((module (ngit-submodule-by-path (cdr ngit-submodule-ignore--modules) path)))
    (when module
      (let ((own (ngit-submodule-config repo (plist-get module :name) "ignore")))
        (if (stringp own) own (plist-get module :ignore))))))

(defun ngit-submodule-ignore-mode (repo path fallback)
  "Return the mode for the submodule at PATH; FALLBACK is the default mode."
  (if ngit-submodule-ignore-argument
      (ngit-submodule-ignore--symbol ngit-submodule-ignore-argument)
    (let ((own (ngit-submodule-ignore--own repo path)))
      (if own (ngit-submodule-ignore--symbol own) fallback))))

(defun ngit-submodule-ignore-filter (repo changes fallback)
  "Drop from CHANGES the gitlinks of REPO that are ignored altogether.
FALLBACK is as in `ngit-submodule-ignore-mode', or `config' to read it."
  (when (eq fallback 'config)
    (setq fallback (ngit-submodule-ignore-configured repo)))
  (seq-remove (lambda (c)
                (and (ngit-submodule-change-p c)
                     ;; A conflict is reported whatever is ignored.
                     (not (eql (aref c 1) ?U))
                     (eq (ngit-submodule-ignore-mode repo (aref c 0) fallback) 'all)))
              changes))

(provide 'ngit-submodule-ignore)
;;; ngit-submodule-ignore.el ends here
