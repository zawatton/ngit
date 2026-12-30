;;; ngit-merge-recursive-ours.el --- Recursive strategy alias -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-recursive)

(defun ngit-cmd-merge-recursive-ours (repo args)
  "Run the merge-recursive-ours helper."
  (ngit-merge-recursive-run repo args "merge-recursive-ours"))

(provide 'ngit-merge-recursive-ours)
;;; ngit-merge-recursive-ours.el ends here
