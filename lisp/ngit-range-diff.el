;;; ngit-range-diff.el --- range-diff command -*- lexical-binding: t; -*-

;;; Commentary:

;; The command starts with the empty-range case.  Its range parsing and
;; revision validation use ngit's revision and diff code directly.

;;; Code:

(require 'ngit-diff)
(require 'ngit-cherry)

(defun ngit-range-diff--usage (&optional stdout message)
  "Print range-diff usage and stop with status 129."
  (require 'ngit-cli-usage)
  (if stdout
      (princ (ngit-cli--usage-text "range-diff"))
    (ngit-native-write-stderr
     (concat (or message "") (ngit-cli--usage-text "range-diff"))))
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

(defun ngit-range-diff--emit-identical (repo old-range new-range &optional paths color)
  "Emit the identity comparison of OLD-RANGE and NEW-RANGE in REPO."
  (let* ((old (ngit-cherry--walk repo (cadr old-range) (list (car old-range)) paths))
         (new (ngit-cherry--walk repo (cadr new-range) (list (car new-range)) paths))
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
          (let ((line (format "%d:  %s = %d:  %s %s"
                              old-number (ngit-abbrev repo left-id abbrev)
                              new-number (ngit-abbrev repo right-id abbrev)
                              (ngit-pretty-builtin right 'oneline nil))))
            (push (if color (concat "\033[33m" line "\033[m\n")
                    (concat line "\n")) out))))
      (setq a (cdr a) b (cdr b)))
    (unless (and same (null a) (null b))
      (ngit--die-with 129 "fatal: non-identical patch ranges are not supported yet"))
    (dolist (line (nreverse out)) (ngit--emit line))))

(defun ngit-cmd-range-diff (repo args)
  "Compare two patch ranges in REPO."
  (let* ((all-args (copy-sequence args))
         (ranges nil) (args (copy-sequence all-args))
        (paths nil)
        (creation-factor 60) (dual-color t) (left-only nil) (right-only nil)
        (notes nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "-h") (ngit-range-diff--usage t))
         ((equal arg "--")
          (setq paths args args nil))
         ((and (> (length arg) 1) (= (aref arg 0) ?-))
          (let* ((eq (string-search "=" arg))
                 (name (substring arg 0 eq))
                 (value (and eq (substring arg (1+ eq))))
                 (all '("--creation-factor" "--no-creation-factor"
                        "--no-dual-color" "--dual-color" "--color" "--no-color"
                        "--notes" "--no-notes"
                        "--left-only" "--no-left-only" "--right-only"
                        "--no-right-only"))
                 (matches (if (member name all) (list name)
                            (seq-filter (lambda (option) (string-prefix-p name option)) all))))
            (unless (= (length matches) 1) (ngit--option-error "range-diff" arg ""))
            (setq name (car matches))
            (when (and (equal name "--creation-factor") (not value))
              (unless args (ngit--option-error "range-diff" arg ""))
              (setq value (pop args)))
            (when (and value (not (member name '("--creation-factor" "--notes" "--color"))))
              (ngit--option-error "range-diff" arg ""))
            (pcase name
              ("--creation-factor"
               (unless (and (string-match-p "\\`[0-9]+\\'" value)
                            (<= 1 (string-to-number value) 999))
                 (ngit--die-with 129 "fatal: invalid creation factor: %s" value))
               (setq creation-factor (string-to-number value)))
              ("--no-creation-factor" (setq creation-factor 60))
              ("--no-dual-color" (setq dual-color nil))
              ("--dual-color" (setq dual-color t))
              ("--color")
              ("--no-color")
              ("--notes" (setq notes value))
              ("--no-notes" (setq notes nil))
              ("--left-only" (setq left-only t right-only nil))
              ("--no-left-only" (setq left-only nil))
              ("--right-only" (setq right-only t left-only nil))
              ("--no-right-only" (setq right-only nil))
              )))
         (t (push arg ranges)))))
    (setq ranges (nreverse ranges))
    (when paths (setq paths (ngit--log-pathspec repo paths)))
    (ignore creation-factor dual-color left-only right-only notes)
    (let ((color (ngit--diff-color repo all-args)))
    (pcase (length ranges)
      (1 (let ((pair (ngit-range-diff--symmetric-ranges repo (car ranges))))
           (ngit-range-diff--emit-identical repo (car pair) (cadr pair) paths color)))
      (2 (ngit-range-diff--emit-identical
          repo (ngit-range-diff--range repo (car ranges))
          (ngit-range-diff--range repo (cadr ranges)) paths color))
      (3 (ngit-range-diff--emit-identical
          repo (list (ngit-range-diff--resolve repo (car ranges))
                     (ngit-range-diff--resolve repo (cadr ranges)))
          (list (ngit-range-diff--resolve repo (car ranges))
                (ngit-range-diff--resolve repo (caddr ranges))) paths color))
      (_ (ngit-range-diff--usage nil "fatal: need two commit ranges\n\n")))
    0)))

(provide 'ngit-range-diff)

;;; ngit-range-diff.el ends here
