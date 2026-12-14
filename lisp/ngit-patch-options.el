;;; ngit-patch-options.el --- Extended apply output helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Cold path helpers for git-apply filters and numeric reports.  Loaded only
;; when one of these extended options is used.

;;; Code:

(defun ngit-patch--apply-filter (patches filters)
  "Filter PATCHES using ordered apply FILTERS (include/exclude pairs)."
  (if (null filters) patches
    (seq-filter
     (lambda (patch)
       (unless (fboundp 'ngit-wildmatch) (require 'ngit-match))
       (let ((path (or (plist-get patch :new) (plist-get patch :old)))
             (selected (not (seq-some #'car filters))))
         (catch 'matched
           (dolist (filter filters)
             (when (and path (ngit-wildmatch (cdr filter) path))
               (setq selected (car filter))
               (throw 'matched selected)))
         selected)))
     patches)))

(defun ngit-patch--apply-numstat (patches reverse nul)
  "Emit apply --numstat records for PATCHES."
  (dolist (patch patches)
    (let ((adds 0) (dels 0))
      (dolist (h (plist-get patch :hunks))
        (dolist (line (aref h 4))
          (let ((kind (aref line 0)))
            (when reverse (setq kind (cond ((= kind ?+) ?-) ((= kind ?-) ?+) (t kind))))
            (cond ((= kind ?+) (setq adds (1+ adds)))
                  ((= kind ?-) (setq dels (1+ dels)))))))
      (let ((path (or (plist-get patch (if reverse :old :new))
                      (plist-get patch (if reverse :new :old)))))
        (if nul
            (ngit--emit (format "%s\t%s\t%s\0"
                                (if (plist-get patch :binary) "-" (number-to-string adds))
                                (if (plist-get patch :binary) "-" (number-to-string dels)) path))
          (ngit--emit (format "%s\t%s\t%s\n"
                             (if (plist-get patch :binary) "-" (number-to-string adds))
                             (if (plist-get patch :binary) "-" (number-to-string dels))
                             (ngit-quote-path path))))))))

(defun ngit-patch--apply-summary (patches reverse)
  "Emit the file summary for PATCHES."
  (dolist (patch patches)
    (let ((old (plist-get patch (if reverse :new :old)))
          (new (plist-get patch (if reverse :old :new))))
      (cond ((null old) (ngit--emit " create mode " (ngit--octal6 (plist-get patch :new-mode)) " " (ngit-quote-path new) "\n"))
            ((null new) (ngit--emit " delete mode " (ngit--octal6 (plist-get patch :old-mode)) " " (ngit-quote-path old) "\n"))
            ((not (equal old new)) (ngit--emit " rename " (ngit-quote-path old) " => " (ngit-quote-path new) "\n"))
            ((plist-get patch :mode-change)
             (ngit--emit " mode change " (ngit--octal6 (plist-get patch :old-mode)) " => "
                         (ngit--octal6 (plist-get patch :new-mode)) " " (ngit-quote-path new) "\n"))))))

(provide 'ngit-patch-options)
;;; ngit-patch-options.el ends here
