;;; ngit-merge-ours.el --- no-op merge strategy helper -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-changes)

;;;###autoload
(defun ngit-cmd-merge-ours (repo args)
  "Run the merge-index helper that keeps the current side."
  (when (equal args '("-h"))
    (ngit-native-write-stderr "usage: git merge-ours <base>... -- HEAD <remote>...\n")
    (ngit--die-with 129 ""))
  (let ((head (ngit-resolve-ref repo "HEAD")))
    (unless head
      (let* ((raw (ngit-read-ref repo "HEAD"))
             (branch (if (and raw (string-prefix-p "ref: refs/heads/" raw))
                         (substring raw 16) "(no branch)")))
        (ngit--die "fatal: your current branch '%s' does not have any commits yet" branch)))
    (if (ngit-diff-tree-index repo (ngit-unhex (ngit-rev-lookup-tree repo head))) 2 0)))

(provide 'ngit-merge-ours)

;;; ngit-merge-ours.el ends here
