;;; ngit-merge-recursive-theirs.el --- Recursive theirs helper -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-recursive)

(defun ngit-cmd-merge-recursive-theirs (repo args)
  "Run recursive merge with the theirs conflict preference."
  (ngit-merge-recursive-run repo args "merge-recursive-theirs" 'theirs))

(provide 'ngit-merge-recursive-theirs)
;;; ngit-merge-recursive-theirs.el ends here
