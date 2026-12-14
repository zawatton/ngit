;;; ngit-apply-reject.el --- Reject output for git apply -*- lexical-binding: t; -*-

;;; Commentary:

;; Cold path for --reject diagnostics and rejected-fragment files.  Kept out
;; of ngit-patch's normal apply path and loaded only when rejects are enabled.

;;; Code:

(defun ngit-patch--reject-hunk-text (hunk)
  "Format HUNK as the unified fragment written by Git's reject_file."
  (let ((raw (aref hunk 8)))
    (if raw
        (if (stringp raw) raw (apply #'concat (append raw nil)))
      (let ((old-start (aref hunk 0)) (old-count (aref hunk 1))
            (new-start (aref hunk 2)) (new-count (aref hunk 3)))
        (concat "@@ -" (number-to-string old-start)
                (if (= old-count 1) "" (concat "," (number-to-string old-count)))
                " +" (number-to-string new-start)
                (if (= new-count 1) "" (concat "," (number-to-string new-count)))
                " @@" (or (aref hunk 7) "") "\n"
                (apply #'concat (aref hunk 4)))))))

(defun ngit-patch--reject-path (one)
  "Return the target path for prepared patch ONE."
  (or (plist-get one :path) (plist-get one :old)))

(defun ngit-patch--reject-path-label (path)
  "Return PATH formatted like git apply diagnostics."
  (if (fboundp 'ngit-quote-path) (ngit-quote-path path) path))

(defun ngit-patch--reject-patch-label (one)
  "Return the displayed file name for prepared patch ONE."
  (let* ((patch (plist-get one :patch))
         (old (plist-get patch :old))
         (new (plist-get patch :new)))
    (if (and old new (not (equal old new)))
        (format "%s => %s" (ngit-patch--reject-path-label old)
                (ngit-patch--reject-path-label new))
      (ngit-patch--reject-path-label (or (plist-get one :path) new old)))))

(defun ngit-patch--reject-error-detail (err)
  "Return the filesystem reason from ERR without its absolute path."
  (cond ((eq (car err) 'file-already-exists) "File exists")
        ((and (eq (car err) 'file-error) (stringp (nth 2 err)))
         (nth 2 err))
        ((stringp (cadr err)) (cadr err))
        (t (error-message-string err))))

(defun ngit-patch--reject-unlink (file display quiet)
  "Remove FILE, reporting Git-style errors using DISPLAY; return success."
  (if (and (not (file-symlink-p file)) (file-directory-p file))
      (progn (unless quiet
        (ngit-native-write-stderr
         (format "error: cannot unlink '%s': Is a directory\n" display)))
        nil)
    (condition-case err
        (progn
          (ngit-delete-file file)
          (if (or (file-exists-p file) (file-symlink-p file))
              (progn (unless quiet
                (ngit-native-write-stderr
                 (format "error: cannot unlink '%s': %s\n" display "Permission denied")))
                nil)
            t))
      (error
       (unless quiet
         (ngit-native-write-stderr
          (format "error: cannot unlink '%s': %s\n" display
                  (ngit-patch--reject-error-detail err))))
       nil))))

(defun ngit-patch--reject-write-file (repo path contents quiet)
  "Exclusively create PATH under REPO with CONTENTS, replacing any old entry."
  (let* ((root (ngit-repo-toplevel repo))
         (display (concat path ".rej"))
         (file (expand-file-name
                (decode-coding-string (concat path ".rej") 'utf-8) root)))
    (when (or (not (or (file-exists-p file) (file-symlink-p file)))
              (ngit-patch--reject-unlink file display quiet))
      (condition-case err
          (progn (ngit-write-file file contents t) t)
        (error
         (unless quiet
           (ngit-native-write-stderr
            (format "error: cannot open %s: %s\n" display
                    (ngit-patch--reject-error-detail err))))
         nil)))))

(defun ngit-patch--write-rejects (repo prepared &optional quiet)
  "Write rejected hunks from PREPARED into adjacent .rej files.
QUIET suppresses all per-patch and per-hunk progress diagnostics."
  (dolist (one prepared)
    (let* ((patch (plist-get one :patch))
           (hunks (plist-get patch :hunks))
           (rejected (plist-get patch :rejected-hunks))
           (path (ngit-patch--reject-path one)))
      (if rejected
          (progn
            (unless quiet
              (ngit-native-write-stderr
               (format "Applying patch %s with %d reject%s...\n"
                       (ngit-patch--reject-patch-label one) (length rejected)
                       (if (= (length rejected) 1) "" "s"))))
            (let* ((text (concat (format "diff a/%s b/%s\t(rejected hunks)\n" path path)
                                 (apply #'concat
                                        (mapcar #'ngit-patch--reject-hunk-text rejected)))))
              (when (ngit-patch--reject-write-file repo path text quiet)
                (unless quiet
                  (let ((number 0))
                    (dolist (hunk hunks)
                      (setq number (1+ number))
                      (ngit-native-write-stderr
                       (if (member hunk rejected)
                           (format "Rejected hunk #%d.\n" number)
                         (format "Hunk #%d applied cleanly.\n" number)))))))))
        (unless quiet
          (ngit-native-write-stderr
           (format "Applied patch %s cleanly.\n"
                   (ngit-patch--reject-patch-label one))))))))

(provide 'ngit-apply-reject)
;;; ngit-apply-reject.el ends here
