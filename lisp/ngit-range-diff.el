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

(defun ngit-range-diff--resolve (repo name)
  "Resolve NAME to a commit object name in REPO."
  (let* ((hex (ngit-rev-try repo name))
         (commit (and hex (ngit-rev-lookup-commit repo hex t))))
    (unless commit (ngit--die "fatal: unknown commit %s" name))
    commit))

(defun ngit-range-diff--range (repo spec)
  "Resolve two-dot range SPEC to a pair of commit object names."
  (let ((range (ngit-diff--range repo spec)))
    (unless (and (consp range) (= (length range) 2))
      (ngit--die-with 129 "fatal: range-diff requires two <base>..<tip> ranges"))
    range))

(defun ngit-range-diff--emit-identical (repo old-range new-range)
  "Emit the identity comparison of OLD-RANGE and NEW-RANGE in REPO."
  (let* ((old (ngit-cherry--walk repo (cadr old-range) (list (car old-range))))
         (new (ngit-cherry--walk repo (cadr new-range) (list (car new-range))))
         (number 0)
         (abbrev (ngit-default-abbrev repo))
         (same t)
         (a old) (b new))
    (unless (and old new)
      (ngit--die-with 129 "fatal: need two commit ranges"))
    (while (and a b)
      (unless (equal (ngit--c-hex (car a)) (ngit--c-hex (car b)))
        (setq same nil))
      (setq a (cdr a) b (cdr b)))
    (unless (and same (null a) (null b))
      (ngit--die-with 129 "fatal: non-identical patch ranges are not supported yet"))
    (while old
      (setq number (1+ number))
      (let* ((commit (pop old))
             (id (ngit-abbrev repo (ngit--c-hex commit) abbrev)))
        (ngit-parse-commit-object repo commit)
        (ngit--emit (format "%d:  %s = %d:  %s %s\n"
                            number id number id
                            (ngit-pretty-builtin commit 'oneline nil)))))))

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
    (pcase (length ranges)
      (2 (ngit-range-diff--emit-identical
          repo (ngit-range-diff--range repo (car ranges))
          (ngit-range-diff--range repo (cadr ranges))))
      (3 (ngit-range-diff--emit-identical
          repo (list (ngit-range-diff--resolve repo (car ranges))
                     (ngit-range-diff--resolve repo (cadr ranges)))
          (list (ngit-range-diff--resolve repo (car ranges))
                (ngit-range-diff--resolve repo (caddr ranges)))))
      (_ (ngit-range-diff--usage)))
    0))

(provide 'ngit-range-diff)

;;; ngit-range-diff.el ends here
