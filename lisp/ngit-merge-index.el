;;; ngit-merge-index.el --- run a merge program on unmerged paths -*- lexical-binding: t; -*-

;;; Code:

(autoload 'ngit-diff-helper--run "ngit-diff-helper")
(autoload 'ngit-cmd-merge-one-file "ngit-merge-one-file")

(defun ngit-merge-index--run (repo program args)
  (if (equal program "git-merge-one-file")
      (condition-case err
          (ngit-cmd-merge-one-file repo args)
        (ngit-fatal
         (unless (equal (cadr err) "")
           (ngit-native-write-stderr (concat (cadr err) "\n")))
         (or (nth 2 err) 128)))
    (let ((result (ngit-diff-helper--run repo program args)))
      (unless (equal (cdr result) "") (ngit--emit (cdr result)))
      (car result))))

(defun ngit-merge-index--usage ()
  (ngit-native-write-stderr
   "usage: git merge-index [-o] [-q] <merge-program> (-a | [--] [<filename>...])\n")
  (ngit--die-with 129 ""))

(defun ngit-merge-index--stage-oid (entry)
  (if entry (ngit-hex (aref entry 1)) ""))

(defun ngit-merge-index--stage-mode (entry)
  (if entry (format "%o" (aref entry 2)) ""))

(defun ngit-merge-index--try (repo program path stages quiet keep-going)
  "Invoke PROGRAM for PATH with its STAGES, returning whether it succeeded."
  (let* ((base (aref stages 1)) (ours (aref stages 2)) (theirs (aref stages 3))
         (status (ngit-merge-index--run
                  repo program
                  (list (ngit-merge-index--stage-oid base)
                        (ngit-merge-index--stage-oid ours)
                        (ngit-merge-index--stage-oid theirs)
                        path
                        (ngit-merge-index--stage-mode base)
                        (ngit-merge-index--stage-mode ours)
                        (ngit-merge-index--stage-mode theirs)))))
    (when (and (not (equal status 0)) (not keep-going))
      (ngit-merge-index--failed quiet 1))
    (equal status 0)))

(defun ngit-merge-index--failed (quiet failures)
  (if quiet
      (ngit--die-with failures "")
    (ngit--die-with 128 "fatal: merge program failed")))

(defun ngit-cmd-merge-index (repo args)
  "Run a merge program for each selected unmerged index path."
  (let ((failures 0) keep-going quiet literal groups)
    (while (member (car args) '("-o" "-q"))
      (if (equal (pop args) "-o") (setq keep-going t) (setq quiet t)))
    (let ((program (pop args)))
      (when (or (not program) (not args) (equal program "-h"))
        (ngit-merge-index--usage))
      (let ((entries (ngit-index-entries repo))
            (by-path (make-hash-table :test 'equal))
            (position 0))
        (while (< position (length entries))
          (let* ((group (ngit-index-group entries position))
                 (path (aref (aref entries position) 0))
                 (stages (cdr group)))
            (setq position (car group))
            (puthash path stages by-path)
            (when (> (ngit-index-stage-mask stages) 0)
              (push (cons path stages) groups))))
        (setq groups (nreverse groups))
        (dolist (arg args)
          (cond
           ((and (not literal) (equal arg "--")) (setq literal t))
           ((and (not literal) (equal arg "-a"))
            (dolist (group groups)
              (unless (ngit-merge-index--try repo program (car group) (cdr group) quiet keep-going)
                (setq failures (1+ failures)))))
           (t
            (let* ((path (ngit-refname-bytes arg))
                   (stages (gethash path by-path)))
              (unless stages
                (ngit--die-with 128 "fatal: git merge-index: %s not in the cache" arg))
              (when (> (ngit-index-stage-mask stages) 0)
                (unless (ngit-merge-index--try repo program path stages quiet keep-going)
                  (setq failures (1+ failures))))))))
        (when (> failures 0) (ngit-merge-index--failed quiet failures))))
    0))

(provide 'ngit-merge-index)

;;; ngit-merge-index.el ends here
