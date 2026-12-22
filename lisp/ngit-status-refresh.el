;;; ngit-status-refresh.el --- Refresh clean status entries -*- lexical-binding: t; -*-

(require 'ngit-write)

(defun ngit-status--refresh-stat (index entry st)
  "Return ENTRY with refreshed stat data if ST still matches."
  (when (equal st (ngit-entry-lstat index entry))
    (ngit-make-entry (aref entry 0) (aref entry 1) (aref entry 2)
                     (ngit-wt-stat-block (aref entry 2)))))

(defun ngit-status--write-refresh (repo refresh)
  "Update stat information from REFRESH if the index has not changed."
  (let* ((index (ngit-read-index repo))
         (file (ngit-index-file repo))
         (lock (concat file ".lock")))
    (unless (file-exists-p lock)
      (setq lock (condition-case err
                     (progn (ngit-write-file lock "" t) lock)
                   (file-error
                    (ngit-native-write-stderr (format "warning: %s\n" (error-message-string err)))
                    nil)))
      (when lock
        (unwind-protect
            (when (equal (aref index 1) (ngit--read-file file))
              (let ((entries (copy-sequence (aref index 0))))
                (dolist (replacement refresh)
                  (aset entries (car replacement) (cdr replacement)))
                (ngit-write-index repo index entries (ngit-ct-root index) nil lock)))
          (ngit-unlock lock))))))

(provide 'ngit-status-refresh)
