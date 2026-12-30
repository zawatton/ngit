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
(defvar ngit-merge-renormalize nil)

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
        (ngit-merge-renormalize ngit-merge-renormalize))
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
       ((or (string-match "\\`find-renames\\(?:=\\([0-9.]+%?\\)\\)?\\'" option)
            (string-match "\\`rename-threshold=\\([0-9.]+%?\\)\\'" option))
        (setq ngit-merge-rename-minimum
              (and (match-string 1 option)
                   (ngit--parse-rename-score (match-string 1 option)))))
       ;; git's ort detects renames even under no-renames.
       ((member option '("no-renames" "no-renormalize"))
        (when (equal option "no-renormalize") (setq ngit-merge-renormalize nil)))
       ((equal option "renormalize") (setq ngit-merge-renormalize t))
       ((string-match-p "\\`subtree\\(?:=.*\\)?\\'" option) nil)
       (strict
        (if (eq strict 'read-tree)
            (progn
              (require 'ngit-cli-usage)
              (ngit-native-write-stderr
               (format "error: unknown option `%s'\n"
                       (string-remove-prefix "-X" option)))
              (ngit-native-write-stderr (ngit-cli--usage-text "read-tree"))
              (ngit-native-write-stderr
               (format "fatal: unknown strategy option: -X%s\n" option))
              (ngit--die-with 128 ""))
          (ngit--die "fatal: unknown strategy option: -X%s" option)))))
    (funcall function)))

(provide 'ngit-merge-xopts)
;;; ngit-merge-xopts.el ends here
