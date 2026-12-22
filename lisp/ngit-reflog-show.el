;;; ngit-reflog-show.el --- Walk reflog entries -*- lexical-binding: t; -*-

(require 'ngit-log)

(defun ngit-reflog-show (repo args)
  "Show the reflog entries selected by ARGS."
  (let ((count most-positive-fixnum) refs paths)
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "--") (setq paths args args nil))
         ((member arg '("-n" "--max-count"))
          (unless args (ngit--die "fatal: %s requires an argument" arg))
          (setq count (string-to-number (pop args))))
         ((string-match "\\`\\(?:-n\\|--max-count=\\|-\\)\\([0-9]+\\)\\'" arg)
          (setq count (string-to-number (match-string 1 arg))))
         ((string-prefix-p "-" arg)
          (ngit--die "fatal: unrecognized argument: %s" arg))
         (t
          (let ((hex (ngit-rev-try repo arg)))
            (if hex
                (progn
                  (unless (ngit-rev-read repo hex) (ngit--die "fatal: bad object %s" hex))
                  (ngit-verify-non-filename repo arg)
                  (push arg refs))
              (setq paths (ngit-verify-paths repo arg args (member "--" args)
                                             (lambda () (ngit--misspelt-revision repo arg)))
                    args nil)))))))
    (dolist (name (if refs (nreverse refs) '("HEAD")))
      (let* ((base (if (equal name "@") "HEAD" name))
             (index (when (string-match "\\`\\(.*\\)@{\\([0-9]+\\)}\\'" base)
                      (prog1 (string-to-number (match-string 2 base))
                        (setq base (match-string 1 base)))))
             (ref (or (car (ngit-dwim-ref repo base)) base))
             (path (ngit-rev--log-file repo ref))
             (lines (and (file-regular-p path)
                         (nreverse (split-string (ngit--read-file path) "\n" t))))
             (i 0))
        (while (and lines (< 0 count))
          (let* ((line (pop lines)) (tab (string-search "\t" line))
                 (oid (and tab (substring line 41 81))))
            (when (and oid (>= i (or index 0)) (ngit-rev-lookup-commit repo oid t)
                       (or (null paths)
                           (ngit--reflog-entry-matches-p repo line oid paths)))
              (ngit--emit (ngit-abbrev repo oid) " " base "@{" (number-to-string i)
                          "}: " (decode-coding-string (substring line (1+ tab)) 'utf-8) "\n")
              (setq count (1- count))))
          (setq i (1+ i)))))
    0))

(defun ngit--reflog-entry-matches-p (repo line oid paths)
  (let* ((old (substring line 0 40))
         (before (unless (equal old (make-string 40 ?0))
                   (ngit-rev-lookup-tree repo old)))
         (after (ngit-rev-lookup-tree repo oid)))
    (seq-some
     (lambda (path)
       (not (equal (and before (ngit-tree-lookup repo before path))
                   (and after (ngit-tree-lookup repo after path)))))
     paths)))

(provide 'ngit-reflog-show)
;;; ngit-reflog-show.el ends here
