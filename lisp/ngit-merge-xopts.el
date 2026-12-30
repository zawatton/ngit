;;; ngit-merge-xopts.el --- merge strategy options  -*- lexical-binding: t; -*-

;;; Commentary:
;; `-X<option>' and `--strategy=<name>' as taken by merge, pull, rebase,
;; cherry-pick and revert.  ngit merges as git's ort strategy only.

;;; Code:

(require 'ngit-cli)
(require 'ngit-xdiff)
(require 'ngit-merge-tree)

(defvar ngit-xdiff-algorithm)
(defvar ngit-xdiff--whitespace-options)
(defvar ngit-merge-rename-minimum)
(defvar ngit-merge-rename-selection)

(autoload 'ngit--parse-rename-score "ngit-diff")

(defun ngit-merge-strategy-check (command strategy)
  "Refuse STRATEGY of COMMAND unless ngit merges as it does."
  (unless (member strategy '(nil "ort" "recursive"))
    (ngit--die "ngit: %s: unsupported merge strategy `%s'" command strategy)))

(defun ngit-merge-xopts-call (command options strict function)
  "Call FUNCTION with the strategy OPTIONS of COMMAND in force.
STRICT makes an unknown option fatal, as merge does; git's sequencer
ignores one."
  (let ((ngit-merge-favor ngit-merge-favor)
        (ngit-xdiff-algorithm ngit-xdiff-algorithm)
        (ngit-xdiff--whitespace-options ngit-xdiff--whitespace-options)
        (ngit-merge-rename-minimum nil)
        (ngit-merge-rename-selection ngit-merge-rename-selection)
        (ngit-merge-renormalize ngit-merge-renormalize)
        (ngit-merge-subtree-shift ngit-merge-subtree-shift))
    (dolist (option options)
      (cond
       ((equal option "ours") (setq ngit-merge-favor 'ours))
       ((equal option "theirs") (setq ngit-merge-favor 'theirs))
       ((member option '("patience" "histogram"))
        (setq ngit-xdiff-algorithm (intern option)))
       ((member option '("diff-algorithm=myers" "diff-algorithm=default"
                         "diff-algorithm=minimal" "diff-algorithm=patience"
                         "diff-algorithm=histogram"))
        (let ((name (substring option 15)))
          (setq ngit-xdiff-algorithm
                (intern (if (equal name "default") "myers" name)))))
       ((member option '("ignore-space-change" "ignore-all-space"
                         "ignore-space-at-eol" "ignore-cr-at-eol"))
        (push (intern option) ngit-xdiff--whitespace-options))
       ((equal option "find-renames")
        (setq ngit-merge-rename-minimum nil ngit-merge-rename-selection t))
       ((string-match "\\`\\(?:find-renames\\|rename-threshold\\)=\\([0-9]*\\(?:\\.[0-9]*\\)?%?\\)\\'" option)
        (let ((threshold (match-string 1 option)))
          (setq ngit-merge-rename-minimum
                (unless (equal threshold "") (ngit--parse-rename-score threshold))
                ngit-merge-rename-selection t)))
       ((equal option "no-renames") (setq ngit-merge-rename-selection nil))
       ((equal option "no-renormalize") (setq ngit-merge-renormalize nil))
       ((equal option "renormalize") (setq ngit-merge-renormalize t))
       ((equal option "subtree") (setq ngit-merge-subtree-shift ""))
       ((string-prefix-p "subtree=" option)
        (setq ngit-merge-subtree-shift (substring option 8)))
       (strict
        (ngit--die (if (eq strict 'recursive-helper) "fatal: unknown option --%s"
                     "fatal: unknown strategy option: -X%s") option))))
    (funcall function)))

(provide 'ngit-merge-xopts)
;;; ngit-merge-xopts.el ends here
