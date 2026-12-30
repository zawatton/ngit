;;; ngit-merge-recursive-theirs.el --- Recursive strategy alias -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-recursive)

(defun ngit-cmd-merge-recursive-theirs (repo args)
  "Run the merge-recursive-theirs helper."
  (ngit-merge-recursive-run repo args "merge-recursive-theirs"))

(provide 'ngit-merge-recursive-theirs)
;;; ngit-merge-recursive-theirs.el ends here
