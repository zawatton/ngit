;;; ngit-add-formats.el --- Optional git add modes -*- lexical-binding: t; -*-

(require 'ngit-add)

(defun ngit-add--try-entry (repo path st filemode mode dry-run flags errors)
  "Read and stage PATH, recording recoverable errors in ERRORS."
  (condition-case err
      (ngit--new-entry repo path st filemode mode dry-run flags)
    (ngit-fatal (signal (car err) (cdr err)))
    (error
     (setcar errors t)
     (ngit-native-write-stderr
      (format "error: %s\nerror: unable to index file '%s'\n"
              (error-message-string err) path))
     nil)))

(defun ngit-add-renormalize (repo index entries items root log dry-run intent errors)
  "Restage matching tracked blobs with the renormalization flag."
  (let ((filemode (ngit-config-bool repo "core.filemode" t)))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dotimes (i (length entries))
      (let* ((entry (aref entries i))
             (mode (aref entry 2))
             (path (aref entry 0)))
        (when (and (= (aref entry 3) 0)
                   (not (memq 'skip-worktree (aref entry 5)))
                   (memq (logand mode #o170000) '(#o100000 #o120000))
                   (ngit--matching-items items path))
          (let ((st (ngit-entry-lstat index entry)))
            (unless st
              (ngit--die "fatal: unable to stat '%s': No such file or directory" path))
            (unless intent
              (let ((new (if errors
                             (ngit-add--try-entry repo path st filemode mode dry-run 'renormalize errors)
                           (ngit--new-entry repo path st filemode mode dry-run 'renormalize))))
                (when new
                  (aset entries i new)
                  (when root (ngit-ct-invalidate root path))
                  (funcall log "add" path))))))))))

(provide 'ngit-add-formats)
