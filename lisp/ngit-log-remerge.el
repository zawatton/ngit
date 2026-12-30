;;; ngit-log-remerge.el --- Reconstruct merge trees for log diffs -*- lexical-binding: t; -*-

(require 'ngit-merge-tree)
(require 'ngit-branch)

(defvar ngit--dry-object-data)
(defvar ngit-diff--remerge-messages)

(defun ngit-log-remerge--label (repo commit)
  (let ((hex (ngit--c-hex commit)))
    (format "%s (%s)" (ngit-abbrev repo hex) (ngit--subject-of repo hex))))

(defun ngit-log-remerge-tree (repo parents)
  "Reconstruct PARENTS' merge without adding objects to REPO."
  (let* ((temporary (file-name-as-directory (make-temp-file "ngit-remerge-" t)))
         (scratch (copy-sequence repo))
         (info (expand-file-name "info/" temporary))
         (left (car parents))
         (right (cadr parents))
         (ngit-merge-in-memory t))
    (unwind-protect
        (progn
          (clrhash ngit--dry-object-data)
          (aset scratch 3 nil)
          (aset scratch 5 temporary)
          (make-directory info)
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region (concat (ngit--objects-dir repo) "\n") nil
                          (expand-file-name "alternates" info) nil 'silent))
          (let* ((ancestor (ngit-merge--base scratch left right 0 t))
                 (ngit-merge-ancestor-label (cdr ancestor))
                 (result
                  (ngit-merge-trees scratch (car ancestor)
                                    (ngit--tree-bin left) (ngit--tree-bin right)
                                    (ngit-log-remerge--label repo left)
                                    (ngit-log-remerge--label repo right))))
            (dolist (directory (directory-files temporary nil "\\`[0-9a-f]\\{2\\}\\'"))
              (dolist (name (directory-files (expand-file-name directory temporary)
                                             nil "\\`[0-9a-f]+\\'"))
                (let ((bin (ngit-unhex (concat directory name))))
                  (puthash bin (ngit-read-object scratch bin) ngit--dry-object-data))))
            (setq ngit-diff--remerge-messages (plist-get result :path-messages))
            (plist-get result :tree)))
      (ngit--forget-alternates scratch)
      (delete-directory temporary t))))

(defun ngit-log-remerge-with-messages (repo tree changes)
  "Include paths with conflict diagnostics even when their entries agree."
  (let ((present (make-hash-table :test 'equal))
        extra)
    (dolist (change changes) (puthash (aref change 0) t present))
    (dolist (item ngit-diff--remerge-messages)
      (let ((path (car item)))
        (when (and (not (gethash path present))
                   (seq-some (lambda (message) (string-prefix-p "CONFLICT " message))
                             (cdr item)))
          (let ((entry (ngit--literal-entry repo tree path)))
            (when entry
              (push (ngit-change path ?M (car entry) (cdr entry) (car entry) (cdr entry))
                    extra))))))
    (if extra
        (sort (append extra changes) (lambda (one two) (string< (aref one 0) (aref two 0))))
      changes)))

(provide 'ngit-log-remerge)
;;; ngit-log-remerge.el ends here
