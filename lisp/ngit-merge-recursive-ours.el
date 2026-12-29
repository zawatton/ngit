;;; ngit-merge-recursive-ours.el --- Recursive ours helper -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-recursive)

(defun ngit-cmd-merge-recursive-ours (repo args)
  "Run recursive merge with the ours conflict preference."
  (ngit-merge-recursive-run repo args "merge-recursive-ours" 'ours))

(provide 'ngit-merge-recursive-ours)
;;; ngit-merge-recursive-ours.el ends here
