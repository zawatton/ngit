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

(defun ngit-range-diff--symmetric-ranges (repo spec)
  "Resolve three-dot SPEC into the two ranges it denotes in REPO."
  (let ((sym (ngit-diff--range repo spec)))
    (unless (and (consp sym) (eq (car sym) 'symmetric))
      (ngit--die-with 129 "fatal: expected a symmetric commit range"))
    (let ((base (ngit-diff--merge-base repo sym)))
      (list (list base (nth 3 sym)) (list base (nth 4 sym))))))

(defun ngit-range-diff--emit-identical (repo old-range new-range)
  "Emit the identity comparison of OLD-RANGE and NEW-RANGE in REPO."
  (let* ((old (ngit-cherry--walk repo (cadr old-range) (list (car old-range))))
         (new (ngit-cherry--walk repo (cadr new-range) (list (car new-range))))
         (abbrev (ngit-default-abbrev repo))
         (same t)
         (a old) (b new)
         (old-number 0) (new-number 0)
         (out nil))
    (unless (and old new)
      (ngit--die-with 129 "fatal: need two commit ranges"))
    (while (and a b)
      (setq old-number (1+ old-number) new-number (1+ new-number))
      (let* ((left (car a)) (right (car b))
             (left-id (ngit--c-hex left)) (right-id (ngit--c-hex right)))
        (ngit-parse-commit-object repo left)
        (ngit-parse-commit-object repo right)
        (unless (and (equal (ngit-commit-patch-key repo left)
                            (ngit-commit-patch-key repo right))
                     (equal (ngit-pretty-builtin left 'oneline nil)
                            (ngit-pretty-builtin right 'oneline nil)))
          (setq same nil))
        (when same
          (push (format "%d:  %s = %d:  %s %s\n"
                        old-number (ngit-abbrev repo left-id abbrev)
                        new-number (ngit-abbrev repo right-id abbrev)
                        (ngit-pretty-builtin right 'oneline nil)) out)))
      (setq a (cdr a) b (cdr b)))
    (unless (and same (null a) (null b))
      (ngit--die-with 129 "fatal: non-identical patch ranges are not supported yet"))
    (dolist (line (nreverse out)) (ngit--emit line))))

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
      (1 (let ((pair (ngit-range-diff--symmetric-ranges repo (car ranges))))
           (ngit-range-diff--emit-identical repo (car pair) (cadr pair))))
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
