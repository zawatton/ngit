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
          ;; Git v2.47.3 merge-ll.c: ll_merge selects a low-level driver from
          ;; `merge' and obtains marker width from `conflict-marker-size'.
          (let* ((attrs (ngit-attrs repo (or (plist-get patch :new)
                                             (plist-get patch :old))
                                   '("merge" "conflict-marker-size")))
                 (driver (cdr (assoc "merge" attrs)))
                 (marker (cdr (assoc "conflict-marker-size" attrs)))
                 (marker-size (if (stringp marker)
                                  (let ((n (string-to-number marker)))
                                    (if (> n 0) n 7))
                                7))
                 ;; Git v2.47.3 merge-ll.c: ll_union_merge copies the merge
                 ;; options and unconditionally selects XDL_MERGE_FAVOR_UNION.
                 (effective-favor (if (equal driver "union") 'union favor))
                 (binary (or (eq driver 'unset) (equal driver "binary")
                             (seq-some
                              (lambda (data)
                                (ngit--byte-pos
                                 (if (> (length data) 8000) (substring data 0 8000) data)
                                 0 0))
                              (list base source theirs))))
                 (merged
                  (if binary
                      (cons (if (eq effective-favor 'theirs) theirs source)
                            (if (memq effective-favor '(ours theirs)) 0 1))
                    (ngit-merge-file
                     base source theirs
                     :labels '("base" "ours" "theirs")
                     :style (let ((style (ngit-config-get repo "merge.conflictstyle")))
                              (cond ((equal style "diff3") 'diff3)
                                    ((equal style "zdiff3") 'zdiff3)
                                    (t 'merge)))
                     :favor (or effective-favor 'none) :level 2
                     :marker-size marker-size)))
                 (stages nil))
            (when (and binary (not (memq effective-favor '(ours theirs))) (not quiet))
              (ngit-native-write-stderr
               (format "warning: Cannot merge binary files: %s (ours vs. theirs)\n"
                       (or (plist-get patch :new) (plist-get patch :old)))))
            (when (> (cdr merged) 0)
              (let ((ours-oid (ngit-write-object repo "blob" source))
                    (theirs-oid (ngit-write-object repo "blob" theirs)))
                (setq stages
                      (append (unless creation (list (list 1 base-oid mode)))
                              (list (list 2 ours-oid mode)
                                    (list 3 theirs-oid mode))))))
            (list (car merged) stages mode))))))))

(provide 'ngit-patch-3way)

;;; ngit-patch-3way.el ends here
