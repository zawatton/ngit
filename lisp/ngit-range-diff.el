;;; ngit-range-diff.el --- range-diff command -*- lexical-binding: t; -*-

;;; Commentary:

;; The command starts with the empty-range case.  Its range parsing and
;; revision validation use ngit's revision and diff code directly.

;;; Code:

(require 'ngit-diff)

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
    (let ((commits
           (mapcar (lambda (name)
                     (let* ((hex (ngit-rev-try repo name))
                            (commit (and hex (ngit-rev-lookup-commit repo hex t))))
                       (unless commit (ngit--die "fatal: unknown commit %s" name))
                       (ngit--c-hex commit)))
                   ranges)))
      (unless (and (equal (car commits) (cadr commits))
                   (equal (cadr commits) (caddr commits)))
        (ngit--die-with 129 "fatal: non-empty range-diff ranges are not supported yet")))
    0))

(provide 'ngit-range-diff)

;;; ngit-range-diff.el ends here
