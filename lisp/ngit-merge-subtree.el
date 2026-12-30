;;; ngit-merge-subtree.el --- Subtree strategy helper -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-recursive)

(defun ngit-cmd-merge-subtree (repo args)
  "Run the subtree helper for a merge whose trees share a path layout."
  (ngit-merge-recursive-run repo args "merge-subtree"))

(provide 'ngit-merge-subtree)
;;; ngit-merge-subtree.el ends here
