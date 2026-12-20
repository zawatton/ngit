;;; ngit-patch-3way.el --- Three-way fallback for git apply -*- lexical-binding: t; -*-

;;; Commentary:

;; The three-way apply path is deliberately separate from ordinary patch
;; application.  apply.c's try_threeway uses the patch preimage blob and
;; merge-ll.c to install either a clean result or unmerged index stages.

;;; Code:

(defun ngit-patch--threeway (repo patch source reverse favor &optional quiet)
  "Return (DATA STAGES MODE) after merging SOURCE with PATCH's postimage.
Return nil when the patch's preimage blob is unavailable."
  (let* ((creation (if reverse (plist-get patch :is-delete) (plist-get patch :is-new)))
         (prefix (plist-get patch (if reverse :new-oid :old-oid)))
         (base-oid (and prefix
                        (progn (require 'ngit-patch-ancestor)
                               (ngit-patch-ancestor--oid repo prefix))))
         (base (if creation "" (and base-oid
                                    (cdr (ngit-read-object repo base-oid)))))
         (theirs-result (and base
                             (if (plist-get patch :binary)
                                 (ngit-binary-patch-apply repo base patch reverse)
                               (ngit-patch--apply-one base patch reverse))))
         (theirs (car-safe theirs-result)))
    (when (and (not base) (not quiet))
      (ngit-native-write-stderr
       "error: repository lacks the necessary blob to perform 3-way merge.\n"))
    (when theirs
      (require 'ngit-merge-file)
      (let ((mode (ngit-patch--target-mode patch reverse)))
        (cond
         ((or (string= source theirs) (string= source base))
          (list (if (string= source base) theirs source) nil mode))
         ((string= base theirs) (list source nil mode))
         (t
          ;; Git v2.47.3 apply.c three_way_merge: ll_merge with the labels
          ;; base/ours/theirs and the merge variant.
          (require 'ngit-merge-driver)
          (let* ((path (or (plist-get patch :new) (plist-get patch :old)))
                 (merged (ngit-ll-merge repo path base source theirs
                                        '("base" "ours" "theirs")
                                        :favor favor))
                 (status (car merged))
                 (stages nil))
            (when (and (eq status 'binary) (not quiet))
              (ngit-native-write-stderr
               (format "warning: Cannot merge binary files: %s (ours vs. theirs)\n" path)))
            (if (or (eq status 'error) (null (cdr merged)))
                (progn
                  (unless quiet
                    (ngit-native-write-stderr "Failed to perform three-way merge...\n"))
                  nil)
              (unless (eq status 'ok)
                (let ((ours-oid (ngit-write-object repo "blob" source))
                      (theirs-oid (ngit-write-object repo "blob" theirs)))
                  (setq stages
                        (append (unless creation (list (list 1 base-oid mode)))
                                (list (list 2 ours-oid mode)
                                      (list 3 theirs-oid mode))))))
              (list (cdr merged) stages mode)))))))))

(provide 'ngit-patch-3way)

;;; ngit-patch-3way.el ends here
