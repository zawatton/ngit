;;; ngit-pull-unborn.el --- pull into an unborn branch -*- lexical-binding: t; -*-

;;; Commentary:

;; pull.c: pulling into an unborn branch, and a pull that found nothing
;; to merge.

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

(defvar ngit-tr--pull-names)
(autoload 'ngit-remote--names "ngit-remote")

(defun ngit-tr--die-no-candidates (repo rebase)
  "Say why a pull into REPO found nothing to merge, or to REBASE onto."
  (let* ((branch (ngit-tr--branch repo))
         (key (and branch (concat "branch." (ngit-refname-text branch) ".")))
         (own (and key (ngit-config-get repo (concat key "remote"))))
         (merge (and key (ngit-config-get repo (concat key "merge"))))
         (named (car ngit-tr--pull-names))
         (which (concat "Please specify which branch you want to "
                        (if rebase "rebase against.\n" "merge with.\n")
                        "See git-pull(1) for details.\n\n    git pull <remote> <branch>\n\n"))
         (remotes (ngit-remote--names repo)))
    (ngit-native-write-stderr
     (cond
      ((cdr ngit-tr--pull-names)
       (concat (if rebase "There is no candidate for rebasing against"
                 "There are no candidates for merging")
               " among the refs that you just fetched.\n"
               "Generally this means that you provided a wildcard refspec which had no\n"
               "matches on the remote end.\n"))
      ((and named branch (not (equal named own)))
       (concat "You asked to pull from the remote '" (ngit-refname-bytes named)
               "', but did not specify\na branch. Because this is not the default configured remote\n"
               "for your current branch, you must specify a branch on the command line.\n"))
      ((null branch) (concat "You are not currently on a branch.\n" which))
      ((null merge)
       (concat "There is no tracking information for the current branch.\n" which
               "If you wish to set tracking information for this branch you can do so with:\n\n"
               "    git branch --set-upstream-to="
               (if (and remotes (null (cdr remotes))) (ngit-refname-bytes (car remotes)) "<remote>")
               "/<branch> " (ngit-refname-bytes branch) "\n\n"))
      (t (concat "Your configuration specifies to merge with the ref '" (ngit-refname-bytes merge)
                 "'\nfrom the remote, but no such ref was fetched.\n"))))
    (ngit--die-with 1 "")))

(provide 'ngit-pull-unborn)
;;; ngit-pull-unborn.el ends here
