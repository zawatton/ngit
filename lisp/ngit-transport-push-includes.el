;;; ngit-transport-push-includes.el --- Push lease reachability -*- lexical-binding: t; -*-

(require 'ngit-rev-reflog)

(declare-function ngit--in-merge-bases "ngit-branch" (repo commit reference))

(defun ngit-tr--push-log-entries (repo ref)
  "Read REF's valid reflog entries, newest first."
  (let ((file (ngit-rev--log-file repo ref)))
    (when (file-regular-p file)
      (let (entries)
        (dolist (line (split-string (ngit--read-file file) "\n" t))
          (when (string-match-p
                 "\\`[[:xdigit:]]\\{40,64\\} [[:xdigit:]]\\{40,64\\} .* [0-9]+ [+-][0-9]\\{4\\}\\(?:\t\\|\\'\\)"
                 line)
            (push (cons (downcase (substring line (1+ ngit-hash-hex) (+ 1 (* 2 ngit-hash-hex))))
                        (car (ngit-rev--entry-time line)))
                  entries)))
        entries))))

(defun ngit-tr--push-includes-p (repo destination tracking old)
  "Check OLD against the local DESTINATION's reflog, bounded by TRACKING."
  (let ((remote (ngit-rev-lookup-commit repo old t)))
    (when remote
      (let ((boundary (or (cdar (ngit-tr--push-log-entries repo tracking)) 0))
            (entries (ngit-tr--push-log-entries repo destination))
            candidates exact)
        (while (and entries (not exact))
          (let ((entry (pop entries)))
            (if (equal (car entry) remote)
                (setq exact t)
              (let ((commit (ngit-rev-lookup-commit repo (car entry) t)))
                (when commit (push commit candidates)))
              ;; Git includes the first entry older than the tracking log.
              (when (< (cdr entry) boundary) (setq entries nil)))))
        (or exact
            (let ((commit (ngit-commit remote)))
              (seq-some (lambda (candidate)
                          (ngit--in-merge-bases repo commit (ngit-commit candidate)))
                        (delete-dups candidates))))))))

(provide 'ngit-transport-push-includes)
;;; ngit-transport-push-includes.el ends here
