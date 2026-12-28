;;; ngit-range-diff.el --- range-diff command -*- lexical-binding: t; -*-

;;; Commentary:

;; The command starts with the empty-range case.  Its range parsing and
;; revision validation use ngit's revision and diff code directly.

;;; Code:

(require 'ngit-diff)
(require 'ngit-cherry)

(defun ngit-range-diff--usage (&optional stdout)
  "Print range-diff usage and stop with status 129."
  (require 'ngit-cli-usage)
  (if stdout
      (princ (ngit-cli--usage-text "range-diff"))
    (ngit-native-write-stderr (ngit-cli--usage-text "range-diff")))
  (ngit--die-with 129 ""))

(defun ngit-cmd-range-diff (repo args)
  "Compare two patch ranges in REPO."
  (let ((ranges nil) (args (copy-sequence args)))
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "-h") (ngit-range-diff--usage t))
         ((equal arg "--")
          (setq ranges (append ranges args) args nil))
         ((and (> (length arg) 1) (= (aref arg 0) ?-))
          (ngit--option-error "range-diff" arg ""))
         (t (push arg ranges)))))
    (setq ranges (nreverse ranges))
    (unless (= (length ranges) 3) (ngit-range-diff--usage))
    (let* ((commits
            (mapcar (lambda (name)
                      (let* ((hex (ngit-rev-try repo name))
                             (commit (and hex (ngit-rev-lookup-commit repo hex t))))
                        (unless commit (ngit--die "fatal: unknown commit %s" name))
                        commit))
                    ranges))
           (base (car commits))
           (old-tip (cadr commits))
           (new-tip (caddr commits)))
      (unless (equal old-tip new-tip)
        (ngit--die-with 129 "fatal: different ranges are not supported yet"))
      (let ((series (ngit-cherry--walk repo old-tip (list base)))
            (number 0)
            (abbrev (ngit-default-abbrev repo)))
        (dolist (commit series)
          (setq number (1+ number))
          (ngit-parse-commit-object repo commit)
          (let ((id (ngit-abbrev repo (ngit--c-hex commit) abbrev)))
            (ngit--emit (format "%d:  %s = %d:  %s %s\n"
                               number id number id
                               (ngit-pretty-builtin commit 'oneline nil)))))))
    0))

(provide 'ngit-range-diff)

;;; ngit-range-diff.el ends here
