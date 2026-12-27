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
              (ngit--die "fatal: unable to stat '%s': %s" path
                           (pcase (ngit-wt-lstat-result path)
                             (-20 "Not a directory")
                             (-40 "Too many levels of symbolic links")
                             (_ "No such file or directory"))))
            (unless intent
              (let ((new (if errors
                             (ngit-add--try-entry repo path st filemode mode dry-run 'renormalize errors)
                           (ngit--new-entry repo path st filemode mode dry-run 'renormalize))))
                (when new
                  (aset entries i new)
                  (when root (ngit-ct-invalidate root path))
                  (funcall log "add" path))))))))))

(declare-function ngit--reset-refresh "ngit-reset"
                  (repo index entries checked quiet &optional candidates report))

(defun ngit-add-refresh (repo paths verbose)
  "Refresh the stat data of the index entries of PATHS, as add --refresh."
  (require 'ngit-reset)
  (require 'ngit-pathspec)
  (let* ((items (if paths (ngit-pathspec-write-items repo paths nil nil t) '("")))
         (index (ngit-read-index repo))
         (all (member "" items))
         (entries (copy-sequence (aref index 0)))
         (seen nil) (picked nil) (checked (make-hash-table :test 'eql))
         (first t))
    (dotimes (i (length entries))
      (let ((covering (or all (ngit--matching-items items (aref (aref entries i) 0)))))
        (when covering
          (push i picked)
          (unless all
            (dolist (item covering)
              (unless (member item seen) (push item seen)))))))
    (setq picked (nreverse picked))
    (let ((subset (vconcat (mapcar (lambda (i) (aref entries i)) picked))))
      (ngit--reset-refresh
       repo index subset checked nil nil
       (lambda (status name)
         (cond ((not verbose)
                (when (equal status "U") (ngit--emit name ": needs merge\n")))
               (t (when first
                    (ngit--emit "Unstaged changes after refreshing the index:\n")
                    (setq first nil))
                  (ngit--emit status "\t" name "\n")))))
      (let ((j 0))
        (dolist (i picked)
          (aset entries i (aref subset j))
          (setq j (1+ j)))))
    ;; -A and -u do not excuse a path which matches no entry.
    (dolist (item items)
      (unless (or (member item seen) (equal item "")
                  (and all (seq-some (lambda (e) (and e (ngit--matching-items (list item) (aref e 0))))
                                     entries)))
        (ngit--die "fatal: pathspec '%s' did not match any files"
                   (if (vectorp item) (aref item 0) item))))
    (ngit-write-index repo index entries (ngit-ct-root index) checked)
    0))

(provide 'ngit-add-formats)
