;;; ngit-rev-list-filter.el --- rev-list in partial clones -*- lexical-binding: t; -*-

;; `rev-list --filter', `--missing' and `--exclude-promisor-objects'.  The
;; ordinary walk runs with `ngit-inspect--decide' choosing what is printed.

(require 'ngit-filter-spec)
(require 'ngit-promisor)

(defvar ngit-inspect--decide)
(declare-function ngit-cmd-rev-list "ngit-describe" (repo args))
(declare-function ngit-rev-parse "ngit-rev" (repo rev))

(defun ngit-rev-list-filter--provided (repo args)
  "Return a table of the objects ARGS name."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (arg args)
      (cond ((equal arg "--all")
             (dolist (ref (ngit-list-refs repo))
               (puthash (nth 1 ref) t table)
               ;; A tag names its target too.
               (let ((target (ngit-peel repo (nth 1 ref) nil t)))
                 (when target (puthash target t table))))
             (let ((head (ngit-resolve-ref repo "HEAD"))) (puthash head t table)))
            ((not (string-prefix-p "-" arg))
             (let ((oid (ignore-error error (ngit-rev-parse repo arg))))
               (when oid (puthash oid t table))))))
    table))

(defun ngit-rev-list-filter-run (repo args)
  (let (spec print-omitted filter-provided (missing "error") exclude rest)
    (dolist (arg args)
      (cond ((string-prefix-p "--filter=" arg)
             (setq spec (ngit-filter-spec-add spec (substring arg 9))))
            ((equal arg "--no-filter") (setq spec nil))
            ((equal arg "--filter-print-omitted") (setq print-omitted t))
            ((equal arg "--filter-provided-objects") (setq filter-provided t))
            ((string-prefix-p "--missing=" arg) (setq missing (substring arg 10)))
            ((equal arg "--exclude-promisor-objects") (setq exclude t))
            (t (push arg rest))))
    (setq rest (nreverse rest))
    (when spec (setq spec (ngit-filter-spec-parse spec)))
    (unless (member missing '("error" "allow-any" "allow-promisor" "print"))
      (ngit--die "fatal: invalid value for '--missing'"))
    (when (and spec (not (member "--objects" rest)))
      (ngit--die "fatal: object filtering requires --objects"))
    (let* ((sparse-patterns
            (let ((table (make-hash-table :test 'equal)))
              (dolist (sub (ngit-filter-spec--sparse-specs spec))
                (puthash (cadr sub)
                         (ngit-filter-spec--sparse-patterns repo (cadr sub)) table))
              table))
           (provided (if filter-provided (make-hash-table :test 'equal)
                       (ngit-rev-list-filter--provided repo rest)))
           (promised (and (or exclude (equal missing "allow-promisor"))
                          (ngit-promisor-promised repo)))
           omitted absent
           (ngit-inspect--decide
            (lambda (hex path type)
              (let* ((there (ngit-object-exists-p repo (ngit-unhex hex)))
                     ;; A missing object is judged as a blob, and never read
                     ;; when the filter drops it anyway.
                     (kind (or type (if there (car (ngit-read-object repo (ngit-unhex hex)))
                                      'blob))))
                (cond
                 ((and exclude (gethash hex promised)) (if there 'skip 'missing))
                 ((and spec (not (gethash hex provided))
                       (not (ngit-filter-spec--keep-p
                             spec kind
                             (lambda ()
                               ;; Git fetches a blob to learn its size.
                               (and (or there (equal missing "error"))
                                    (length (cdr (ngit-read-object repo (ngit-unhex hex))))))
                             (cond ((or (null path) (string-empty-p path)) 0)
                                   (t (1+ (seq-count (lambda (c) (= c ?/)) path))))
                             sparse-patterns hex path)))
                  (push hex omitted)
                  (if there 'skip 'missing))
                 ((or there (ngit-object-exists-p repo (ngit-unhex hex))) t)
                 ((equal missing "error") t)
                 ((equal missing "print") (push hex absent) 'missing)
                 ((and (equal missing "allow-promisor") (not (gethash hex promised)))
                  (ngit--die "fatal: missing object '%s' not from a promisor" hex))
                 (t 'missing))))))
      (prog1 (ngit-cmd-rev-list repo rest)
        (when print-omitted
          (dolist (hex (nreverse omitted)) (ngit--emit "~" hex "\n")))
        (dolist (hex (nreverse absent)) (ngit--emit "?" hex "\n"))))))

(provide 'ngit-rev-list-filter)
;;; ngit-rev-list-filter.el ends here
