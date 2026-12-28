;;; ngit-fast-export.el --- fast-export stream writer -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-describe)
(require 'ngit-changes)

(defconst ngit-fast-export--usage
  "usage: git fast-export [<options>] <revision-range>\n\n"
  "Short usage for fast-export.")

(defun ngit-fast-export--data (data &optional delimiter)
  (ngit--emit (format "data %d\n" (string-bytes data)) data
              (when (or delimiter
                        (not (and (> (length data) 0)
                                  (= (aref data (1- (length data))) ?\n))))
                "\n")))

(defvar ngit-fast-export--next-mark 0)
(defvar ngit-fast-export--no-data nil)
(defvar ngit-fast-export--show-original-ids nil)

(defun ngit-fast-export--blob (repo bin marks)
  (let ((hex (ngit-hex bin)))
    (or (gethash hex marks)
        (let* ((obj (ngit-read-object repo bin))
               (mark (format ":%d" (cl-incf ngit-fast-export--next-mark))))
          (unless (eq (car obj) 'blob)
            (ngit--die "fatal: expected blob object %s" hex))
          (puthash hex mark marks)
          (ngit--emit "blob\nmark " mark "\n")
          (when ngit-fast-export--show-original-ids
            (ngit--emit "original-oid " hex "\n"))
          (ngit-fast-export--data (cdr obj) t)
          mark))))

(defun ngit-fast-export--tree (repo tree marks)
  (let (lines)
    (ngit--flatten-tree
     repo tree ""
     (lambda (path mode bin)
       (let ((mark (ngit-fast-export--blob repo bin marks)))
         (push (format "M %o %s %s\n" mode mark path) lines))))
    (apply #'ngit--emit (nreverse lines))))

(defun ngit-cmd-fast-export (repo args)
  "Export the commit objects selected by ARGS to a basic fast-import stream."
  (let ((no-data (member "--no-data" args))
        (full-tree (member "--full-tree" args))
        (show-original-ids (member "--show-original-ids" args)))
    (dolist (option '("--no-data" "--data" "--full-tree" "--no-full-tree"
                      "--show-original-ids" "--no-show-original-ids"))
      (setq args (delete option args)))
  (when (null args)
    (ngit--usage-error "fast-export"))
  (when (seq-some (lambda (a) (string-prefix-p "-" a)) args)
    (ngit--option-error "fast-export" (car args) "error: unknown option '%s'" (car args)))
  (let* ((ngit-fast-export--no-data no-data)
         (ngit-fast-export--show-original-ids show-original-ids)
         (commits (ngit-inspect--walk repo args t))
         (marks (make-hash-table :test 'equal))
         (commit-mark (make-hash-table :test 'equal)))
    (setq ngit-fast-export--next-mark 0)
    (dolist (c (reverse commits))
      (ngit-parse-commit-object repo c)
      (let* ((hex (ngit--c-hex c))
             (parsed (ngit-parse-commit (aref c 5)))
             (mark nil)
             (tree (ngit-header parsed "tree"))
             (tree-lines nil))
        ;; Emit unique blobs first, as required by fast-import.
        (ngit--flatten-tree
         repo (ngit-unhex tree) ""
         (lambda (path mode bin)
           (push (format "M %o %s %s\n" mode
                         (if ngit-fast-export--no-data
                             (ngit-hex bin)
                           (ngit-fast-export--blob repo bin marks)) path) tree-lines)))
        (setq mark (format ":%d" (cl-incf ngit-fast-export--next-mark)))
        (puthash hex mark commit-mark)
        (ngit--emit "reset refs/heads/master\n"
                    "commit refs/heads/master"
                    "\nmark " mark "\n")
        (when ngit-fast-export--show-original-ids
          (ngit--emit "original-oid " hex "\n"))
        (ngit--emit "author " (ngit-header parsed "author") "\n"
                    "committer " (ngit-header parsed "committer") "\n")
        (ngit-fast-export--data (plist-get parsed :message))
        (when (ngit--c-parents c)
          (ngit--emit "from " (gethash (ngit--c-hex (car (ngit--c-parents c))) commit-mark) "\n"))
        (when full-tree (ngit--emit "deleteall\n"))
        (apply #'ngit--emit (nreverse tree-lines))
        (ngit--emit "\n")))
    0)))

(provide 'ngit-fast-export)
;;; ngit-fast-export.el ends here
