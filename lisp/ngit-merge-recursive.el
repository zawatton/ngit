;;; ngit-merge-recursive.el --- Recursive merge strategy helper -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-tree)
(require 'ngit-merge-tree-cmd)
(require 'ngit-rev)
(require 'ngit-merge-xopts)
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

(defun ngit-merge-recursive--local-changes (repo ours base theirs)
  "Find staged changes and stale stats on paths touched by the incoming side."
  (let* ((paths (mapcar (lambda (change) (aref change 0)) (ngit-diff-tree-index repo ours)))
         (top (ngit-repo-toplevel repo)))
    (when top
      (ngit-wt-setup top)
      (let* ((index (ngit-read-index repo))
             (entries (aref index 0))
             (raw (aref index 1))
             (minimal (equal (ngit-config-get repo "core.checkStat") "minimal"))
             (trust-ctime (ngit-config-bool repo "core.trustctime" t)))
        (dolist (change (ngit-diff-trees repo base theirs))
          (let* ((path (aref change 0))
                 (entry (ngit-index-lookup entries path))
                 (pos (and entry (aref entry 4))))
            (when (and pos
                       (/= (aref entry 2) ngit-mode-gitlink)
                       (not (memq 'skip-worktree (aref entry 5)))
                       (not (and (= (aref entry 2) (aref change 4))
                                 (equal (aref entry 1) (aref change 5)))))
              (let ((stat (ngit-wt-lstat path)))
                (unless (and stat
                             (= (ngit--be32 raw (+ pos 8)) (logand (aref stat 3) #xffffffff))
                             (= (ngit--be32 raw (+ pos 36)) (logand (aref stat 2) #xffffffff))
                             (or (not trust-ctime)
                                 (= (ngit--be32 raw pos) (logand (aref stat 5) #xffffffff)))
                             (or minimal
                                 (and (= (ngit--be32 raw (+ pos 12)) (aref stat 4))
                                      (= (ngit--be32 raw (+ pos 20))
                                         (logand (aref stat 1) #xffffffff)))))
                  (push path paths))))))))
    paths))

(defun ngit-merge-recursive-run (repo args command)
  "Run the recursive strategy helper COMMAND."
  (let ((separator (cl-position "--" args :test #'equal)))
    (when (or (and (null separator) (= (length args) 3))
              (and separator (/= (- (length args) separator) 3)))
      (ngit--die-with 128 "fatal: not handling anything other than two heads merge."))
    (unless separator (ngit-merge-recursive--usage command))
    (let* ((head-name (nth (1+ separator) args))
           (remote-name (nth (+ separator 2) args))
           (ngit-merge-verbosity (ngit-config-int repo "merge.verbosity" 2))
           (ngit-merge-recursive-order t)
           (ngit-merge-skip-conflict-tree t)
           (ngit-merge-subtree-shift (and (equal command "merge-subtree") ""))
           bases options)
      (dolist (arg (cl-subseq args 0 separator))
        (if (string-prefix-p "--" arg)
            (push (substring arg 2) options)
          (push (ngit-merge-recursive--commit repo arg) bases)))
      (let* ((head (ngit-merge-recursive--commit repo head-name))
             (remote (ngit-merge-recursive--commit repo remote-name))
             (head-hex (ngit--c-hex head))
             (remote-hex (ngit--c-hex remote))
             (ours-tree (ngit-unhex (ngit--c-tree head)))
             (theirs-tree (ngit-unhex (ngit--c-tree remote)))
             (ancestor (if bases (ngit-merge--collapse-bases repo bases 0)
                         (ngit-merge--base repo head remote 0 t)))
             (base-tree (car ancestor))
             (ngit-merge-ancestor-label (if (and bases (not (cdr bases)))
                                            "constructed merge base"
                                          (cdr ancestor))))
        (ngit-merge--require-resolved-index repo)
        (when (>= ngit-merge-verbosity 5)
          (ngit-merge-recursive--verbose repo head-name remote-name head-hex remote-hex))
        (ngit-merge--refuse
         (ngit-merge-recursive--local-changes repo ours-tree base-tree theirs-tree)
         nil nil 128
         (and (>= ngit-merge-verbosity 5)
              (format "error: merging of trees %s and %s failed"
                      (ngit--c-tree head) (ngit--c-tree remote))))
        (let* ((result
                (ngit-merge-xopts-call
                 command (nreverse options) 'recursive-helper
                 (lambda ()
                   (ngit-merge-trees repo base-tree ours-tree theirs-tree
                                     head-name remote-name))))
               (failed (or (plist-get result :conflicts) (plist-get result :conflicted))))
          (when (>= ngit-merge-verbosity 2)
            (let ((tree (plist-get result :tree)))
              (if (equal base-tree theirs-tree)
                  (ngit--emit "Already up to date.\n")
                (when tree
                  (let (removed)
                    (dolist (change (ngit-diff-trees repo ours-tree tree))
                      (when (= (aref change 1) ?D)
                        (push (concat "Removing " (aref change 0)) removed)))
                    (when removed
                      (setq result (plist-put result :messages
                                              (nconc (nreverse removed)
                                                     (plist-get result :messages))))))))))
          (ngit-merge-apply repo (plist-put result :keep-auto-merge t) ours-tree nil 128)
          (if failed 1 0))))))

(defun ngit-merge-recursive--commit (repo name)
  (unless (ngit-rev-try repo name)
    (ngit--die "fatal: could not parse object '%s'" name))
  (ngit-merge-tree-cmd--commit repo name))

(defun ngit-cmd-merge-recursive (repo args)
  "Run the recursive merge strategy helper."
  (ngit-merge-recursive-run repo args "merge-recursive"))

(provide 'ngit-merge-recursive)
;;; ngit-merge-recursive.el ends here
