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

(defun ngit-merge-recursive--verbose (repo head-name remote-name head-hex remote-hex)
  "Print direct merge-recursive diagnostics for HEAD-NAME and REMOTE-NAME."
  (require 'ngit-branch)
  (require 'ngit-log)
  (let* ((head (ngit-commit head-hex)) (remote (ngit-commit remote-hex))
         (bases (ngit-merge-bases repo head (list remote))))
    (ngit--emit "Merging " head-name " with " remote-name "\n"
                "Merging:\n" (ngit-abbrev repo head-hex) " " (ngit--subject-of repo head-hex) "\n"
                (ngit-abbrev repo remote-hex) " " (ngit--subject-of repo remote-hex) "\n"
                "found " (number-to-string (length bases)) " common ancestor"
                (if (= (length bases) 1) "" "s") ":\n")
    (dolist (base bases)
      (let ((hex (ngit--c-hex base)))
        (ngit--emit (ngit-abbrev repo hex) " " (ngit--subject-of repo hex) "\n")))))

(defun ngit-merge-recursive-run (repo args command &optional favor)
  "Run recursive merge helper COMMAND with optional conflict FAVOR."
  (let ((separator (cl-position "--" args :test #'equal)))
    (when (and (null separator) (= (length args) 3))
      (ngit--die-with 128 "fatal: not handling anything other than two heads merge."))
    (when (and separator (/= (- (length args) separator) 3))
      (ngit--die-with 128 "fatal: not handling anything other than two heads merge."))
    (unless (and separator (= (- (length args) separator) 3))
      (ngit-merge-recursive--usage command))
    (let ((top (ngit-repo-toplevel repo)))
      (when (and top
                 (not (equal (file-name-as-directory (file-truename top))
                             (file-name-as-directory (file-truename default-directory)))))
        (ngit-native-write-stderr
         "You need to run this command from the toplevel of the working tree.\n")
        (ngit--die-with 1 "")))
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
           (ngit-merge-verbosity (ngit-config-int repo "merge.verbosity" 2))
           (ngit-merge-favor favor)
           (result nil))
      (dolist (base bases) (ngit-merge-tree-cmd--commit repo base))
      (when (>= ngit-merge-verbosity 5)
        (ngit-merge-recursive--verbose repo head-name remote-name head-hex remote-hex))
      (ngit-merge--refuse
       (mapcar (lambda (change) (aref change 0))
               (ngit-diff-tree-index repo base-tree))
       nil nil 128
       (and (>= ngit-merge-verbosity 5)
            (format "error: merging of trees %s and %s failed"
                    (ngit--c-tree head) (ngit--c-tree remote))))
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
