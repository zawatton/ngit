;;; ngit-merge-index.el --- run a merge program on unmerged paths -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-merge-index--usage ()
  (ngit-native-write-stderr
   "usage: git merge-index [-o] [-q] <merge-program> (-a | [--] [<filename>...])\n")
  (ngit--die-with 129 ""))

(defun ngit-cmd-merge-index (repo args)
  "Run a merge program for each selected unmerged index path."
  (let ((stop nil) (quiet nil) (program nil) (all nil) (paths nil))
    (while (and args (not program))
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help")) (ngit-merge-index--usage))
         ((member arg '("-o" "--stop-on-failure")) (setq stop t))
         ((member arg '("-q" "--quiet")) (setq quiet t))
         ((string-prefix-p "-" arg)
          (ngit--die-with 129 "error: unknown option `%s'" (string-remove-prefix "-" arg)))
         (t (setq program arg)))))
    (unless program (ngit-merge-index--usage))
    (cond
     ((equal args '("-a")) (setq all t))
     ((and args (not (equal (car args) "--")))
      (ngit-merge-index--usage))
     ((equal args '("--")) (ngit-merge-index--usage))
     (args (setq paths (cdr args)))
     (t (ngit-merge-index--usage)))
    (require 'ngit-pathspec)
    (require 'ngit-diff-helper)
    (let ((items (and (not all) (ngit-pathspec-items repo paths)))
          (entries (ngit-index-entries repo)) (i 0) (failed nil))
      (unless all
        (dolist (path paths)
          (unless (cl-some (lambda (entry) (equal path (aref entry 0))) entries)
            (ngit--die-with 128 "fatal: git merge-index: %s not in the cache" path))))
      (while (and (< i (length entries)) (not (and failed stop)))
        (let* ((group (ngit-index-group entries i))
               (stages (cdr group))
               (path (aref (aref entries i) 0)))
          (when (and (> (ngit-index-stage-mask stages) 0)
                     (or all (ngit-pathspec-match-p items path)))
            (let* ((base (aref stages 1)) (ours (aref stages 2)) (theirs (aref stages 3))
                   (zero (make-string ngit-hash-hex ?0))
                   (result
                    (ngit-diff-helper--run
                     repo program
                     (list (if base (ngit-hex (aref base 1)) zero)
                           (if ours (ngit-hex (aref ours 1)) zero)
                           (if theirs (ngit-hex (aref theirs 1)) zero)
                           path
                           (if base (format "%o" (aref base 2)) "0")
                           (if ours (format "%o" (aref ours 2)) "0")
                           (if theirs (format "%o" (aref theirs 2)) "0"))))
                   (status (car result)) (output (cdr result)))
              (unless (or quiet (equal output "")) (ngit--emit output))
              (unless (and status (= status 0)) (setq failed t))))
          (setq i (car group))))
      (when failed
        (if quiet
            (ngit--die-with 1 "")
          (ngit-native-write-stderr "fatal: merge program failed\n")
          (ngit--die-with 128 "")))
      0)))

(provide 'ngit-merge-index)

;;; ngit-merge-index.el ends here
