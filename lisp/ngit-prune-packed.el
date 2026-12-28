;;; ngit-prune-packed.el --- remove loose objects duplicated in packs -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-maint)
(require 'seq)

(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit-native-write-stderr "ngit-native" (text))

(defconst ngit-prune-packed--usage
  (concat "usage: git prune-packed [-n | --dry-run] [-q | --quiet]\n\n"
          "    -n, --[no-]dry-run    dry run\n"
          "    -q, --[no-]quiet      be quiet\n\n"))

(defun ngit-prune-packed--long-option (arg)
  "Expand a unique long option prefix ARG, returning its canonical spelling."
  (let ((candidates (seq-filter (lambda (option) (string-prefix-p arg option))
                                '("--dry-run" "--no-dry-run" "--quiet" "--no-quiet"))))
    (and (= (length candidates) 1) (car candidates))))

(defun ngit-cmd-prune-packed (repo args)
  "Remove loose objects whose names are already in a pack."
  (let ((dry nil) (quiet nil) (end nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help"))
          (ngit--emit ngit-prune-packed--usage)
          (ngit--die-with 129 ""))
         ((and (not end) (string= arg "--")) (setq end t))
         ((and (not end) (string-prefix-p "--" arg))
          (let ((option (ngit-prune-packed--long-option arg)))
            (cond ((equal option "--dry-run") (setq dry t))
                  ((equal option "--no-dry-run") (setq dry nil))
                  ((equal option "--quiet") (setq quiet t))
                  ((equal option "--no-quiet") (setq quiet nil))
                  (t
                   (ngit-native-write-stderr
                    (concat (format "error: unknown option `%s'\n" (substring arg 2))
                            ngit-prune-packed--usage))
                   (ngit--die-with 129 "")))))
         ((and (not end) (string-prefix-p "-" arg) (> (length arg) 1))
          (let ((letters (substring arg 1)))
            (while (> (length letters) 0)
              (pcase (aref letters 0)
                (?n (setq dry t))
                (?q (setq quiet t))
                (_
                 (ngit-native-write-stderr
                  (concat (format "error: unknown switch `%c'\n" (aref letters 0))
                          ngit-prune-packed--usage))
                 (ngit--die-with 129 "")))
              (setq letters (substring letters 1)))))
         (t
          (ngit-native-write-stderr
           (concat "fatal: too many arguments\n\n" ngit-prune-packed--usage))
          (ngit--die-with 129 "")))))
    (ignore quiet)
    (ngit-maint--prune-packed repo dry)
    0))

(provide 'ngit-prune-packed)
;;; ngit-prune-packed.el ends here
