;;; ngit-pull-unborn.el --- pull into an unborn branch -*- lexical-binding: t; -*-

;;; Commentary:

;; pull.c:pull_into_void.

;;; Code:

(require 'ngit-switch)
(require 'ngit-commit)

(defvar ngit-convert-filter-revision)

(defun ngit-tr--pull-into-void (repo heads)
  "Check out the only commit of HEADS into the unborn branch of REPO.
Local files and staged changes are kept; the checkout refuses to
overwrite them before anything is written."
  (when (cdr heads)
    (ngit--die "fatal: Cannot merge multiple branches into empty head."))
  (let ((incoming (car heads)))
    (let ((ngit-convert-filter-revision (cons nil incoming)))
      (ngit--switch-twoway repo nil (ngit--switch-tree repo incoming) "merge"))
    (ngit-update-head repo incoming nil (ngit-ident repo "COMMITTER") "initial pull" t))
  0)

(provide 'ngit-pull-unborn)
;;; ngit-pull-unborn.el ends here
