;;; ngit-describe-blob.el --- Find the first occurrence of a blob -*- lexical-binding: t; -*-

(require 'ngit-describe)

(defun ngit-describe-blob-find (repo hex)
  "Find HEX in the trees from HEAD, in reversed revision-walk order."
  (unless (ngit-resolve-ref repo "HEAD")
    (ngit--bad-revision "HEAD"))
  (catch 'found
    (let ((ngit--commit-table (make-hash-table :test 'equal))
          (seen (make-hash-table :test 'equal))
          (ngit-inspect--default-head t))
      (dolist (commit (ngit-inspect--walk repo '("--reverse" "HEAD")))
        (ngit-inspect--objects
         repo (ngit--c-tree commit) "" seen
         (lambda (oid path)
           (when (equal hex oid)
             (throw 'found (cons (ngit--c-hex commit) path)))))))
    nil))

(provide 'ngit-describe-blob)
