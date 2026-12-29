;;; ngit-merge-recursive.el --- Recursive merge strategy helper -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-tree)
(require 'ngit-merge-tree-cmd)
(require 'ngit-rev)
(require 'cl-lib)

(defvar ngit-merge-favor)

(defun ngit-merge-recursive--usage (command)
  (ngit-native-write-stderr
   (format "usage: git %s <base>... -- <head> <remote> ...\n" command))
  (ngit--die-with 129 ""))

(defun ngit-merge-recursive-run (repo args command &optional favor)
  "Run recursive merge helper COMMAND with optional conflict FAVOR."
  (let ((separator (cl-position "--" args :test #'equal)))
    (when (and (null separator) (= (length args) 3))
      (ngit--die-with 128 "fatal: not handling anything other than two heads merge."))
    (unless (and separator (> separator 0) (= (- (length args) separator) 3))
      (ngit-merge-recursive--usage command))
    (let ((bases (cl-subseq args 0 separator)))
      (dolist (name (append bases (list (nth (1+ separator) args)
                                        (nth (+ separator 2) args))))
        (unless (ngit-rev-try repo name)
          (ngit--die "fatal: could not parse object '%s'" name)))
    )
    (let* ((bases (cl-subseq args 0 separator))
           (head-name (nth (1+ separator) args))
           (remote-name (nth (+ separator 2) args))
           (head (ngit-merge-tree-cmd--commit repo head-name))
           (remote (ngit-merge-tree-cmd--commit repo remote-name))
           (head-hex (ngit--c-hex head))
           (remote-hex (ngit--c-hex remote))
           (ours-tree (ngit-unhex (ngit--c-tree head)))
           (theirs-tree (ngit-unhex (ngit--c-tree remote)))
           (base-tree (ngit-merge-base-tree repo head-hex remote-hex))
           (ngit-merge-favor favor)
           (result nil))
      (dolist (base bases) (ngit-merge-tree-cmd--commit repo base))
      (setq result
            (ngit-merge-trees repo base-tree ours-tree theirs-tree
                              (ngit-abbrev repo head-hex)
                              (ngit-abbrev repo remote-hex)))
      ;; The standalone helper is invoked after its caller has staged the
      ;; common base. Refuse an ordinary branch checkout whose index is still
      ;; the head tree, as git-merge-recursive does.
      (ngit-merge-apply repo result base-tree nil 128)
      (if (or (plist-get result :conflicts) (plist-get result :conflicted)) 1 0))))

(defun ngit-cmd-merge-recursive (repo args)
  "Run the recursive merge strategy helper."
  (ngit-merge-recursive-run repo args "merge-recursive"))

(provide 'ngit-merge-recursive)
;;; ngit-merge-recursive.el ends here
