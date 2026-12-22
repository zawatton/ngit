;;; ngit-checkout-errors.el --- cold checkout diagnostics -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-checkout--unreadable-tree (hex)
  (ngit--die "fatal: unable to read tree (%s)" hex))

(defun ngit-checkout--noncommit (name)
  (ngit--die "fatal: Cannot switch branch to a non-commit '%s'" name))

(defun ngit-checkout--branch-paths (repo paths detach create source track)
  (ngit-command-path-items repo paths)
  (cond
   ((and create (null (cdr paths)) (null source))
    (ngit--die "fatal: '%s' is not a commit and a branch '%s' cannot be created from it"
               (car paths) create))
   (detach
    (ngit--die "fatal: git checkout: --detach does not take a path argument '%s'" (car paths)))
   ((and track (not (eq track 'default)))
    (ngit--die "fatal: '--track' cannot be used with updating paths"))
   (create
    (ngit--die "fatal: Cannot update paths and switch to branch '%s' at the same time." create))))

(declare-function ngit-command-path-items "ngit-command-paths" (repo paths &optional scoped))
(declare-function ngit--die "ngit-cli" (fmt &rest args))

(provide 'ngit-checkout-errors)

;;; ngit-checkout-errors.el ends here
