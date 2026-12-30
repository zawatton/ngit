;;; ngit-pull-fork.el --- fork point of a rebasing pull -*- lexical-binding: t; -*-

;;; Commentary:

;; `git pull --rebase' replays only what was committed since the branch left
;; the reflog of its remote-tracking branch.  Commits that a forced update
;; removed from the remote branch are then not brought back.

;;; Code:

(require 'ngit-log)
(require 'ngit-rev)
(require 'ngit-merge-base)

(defvar ngit--rv-repo)

(declare-function ngit-tr--branch "ngit-transport" (repo))
(declare-function ngit-tr--config-all "ngit-transport" (repo key))
(declare-function ngit-tr--refspec "ngit-transport" (text))
(declare-function ngit-tr--match "ngit-transport" (pattern name))
(declare-function ngit-tr--expand "ngit-transport" (pattern capture))
(declare-function ngit-tr--fetch-dst "ngit-transport" (name))

(defun ngit-pull-fork--upstream (repo remote branch)
  "Return the tracking ref of BRANCH's upstream unless it is not on REMOTE."
  (let* ((key (concat "branch." (ngit-refname-text branch) "."))
         (own (or (ngit-config-get repo (concat key "remote")) "origin"))
         (value (ngit-config-get repo (concat key "merge")))
         (merge (and value (ngit-refname-bytes value))))
    (when (and merge (or (null remote) (equal remote own)))
      (if (equal own ".") merge
        (catch 'found
          (dolist (spec (ngit-tr--config-all repo (concat "remote." own ".fetch")))
            (let* ((parsed (ngit-tr--refspec spec))
                   (capture (ngit-tr--match (car parsed) merge)))
              (when (and capture (nth 1 parsed))
                (throw 'found (ngit-tr--fetch-dst
                               (ngit-tr--expand (nth 1 parsed) capture)))))))))))

(defun ngit-pull-fork--tracking (remote spec)
  "Return the usual tracking ref on REMOTE for the source of refspec SPEC."
  (let* ((source (car (split-string (string-remove-prefix "+" spec) ":")))
         (name (cond ((member source '("" "HEAD")) "HEAD")
                     ((string-prefix-p "refs/heads/" source) (substring source 11))
                     ((string-prefix-p "heads/" source) (substring source 6))
                     ((string-match-p "\\`\\(?:refs\\|tags\\|remotes\\)/" source) nil)
                     (t source))))
    (when name
      (if (equal remote ".") (concat "refs/heads/" name)
        (concat "refs/remotes/" remote "/" name)))))

(defun ngit-pull-fork-point (repo remote specs)
  "Return the commit the current branch forked from, or nil.
REMOTE and SPECS are the arguments of the pull."
  (let* ((ngit--rv-repo repo)
         (branch (ngit-tr--branch repo))
         (head (and branch (ngit-resolve-ref repo "HEAD")))
         (ref (and head (if specs (ngit-pull-fork--tracking remote (car specs))
                          (ngit-pull-fork--upstream repo remote branch))))
         (fork (and ref (ngit-resolve-ref repo ref)
                    (ngit-merge-base--fork-point repo ref (ngit-merge-base--peel repo head)))))
    (and fork (ngit--c-hex fork))))

(defun ngit-pull-fork-upstream (repo fork head incoming)
  "Return the upstream of a rebase of HEAD onto INCOMING, given its FORK point.
A fork point that all three have in common says nothing new."
  (if (null fork) incoming
    (let* ((ngit--rv-repo repo)
           (bases (ngit-merge-base--reduce
                   (ngit-merge-base--octopus
                    repo (mapcar (lambda (hex) (ngit-merge-base--peel repo hex))
                                 (list head incoming fork))))))
      (if (and bases (equal (ngit--c-hex (car bases)) fork)) incoming fork))))

(provide 'ngit-pull-fork)

;;; ngit-pull-fork.el ends here
