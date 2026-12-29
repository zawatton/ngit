;;; ngit-rewrite.el --- diffcore break-rewrites -*- lexical-binding: t; -*-

;;; Commentary:

;; Port diffcore-break's rewrite split and diffcore-merge-broken's remerge.

;;; Code:

(require 'ngit-rename)
(require 'seq)

(defun ngit--find-exact-copy-renames (repo changes extra-sources allow-renames
                                           &optional ignored-modified-sources)
  "Resolve exact D/M/unchanged sources against added files in queue order."
  (let ((sources (copy-sequence extra-sources))
        (replacements (make-hash-table :test 'eq))
        (used-deletions (make-hash-table :test 'eq)))
    (dolist (c changes)
      (let ((status (aref c 1)))
        (cond
         ((= status ?D)
          (let ((spec (ngit--spec (aref c 0) (aref c 2) (aref c 3))))
            (push (vector spec c (if allow-renames 0 1)) sources)))
         ((and (memq status '(?M ?T))
               (not (and ignored-modified-sources
                         (gethash (aref c 0) ignored-modified-sources)))
               (< (ngit--estimate-similarity
                   repo (ngit--spec (aref c 0) (aref c 2) (aref c 3))
                   (ngit--spec (aref c 0) (aref c 4) (aref c 5))
                   (/ ngit-max-score 2))
                  (/ ngit-max-score 2)))
          (let* ((path (or (aref c 8) (aref c 0)))
                 (source (copy-sequence c))
                 (spec (ngit--spec path (aref c 2) (aref c 3))))
            (aset source 0 path)
            (push (vector spec source 1) sources))))))
    (setq sources (sort sources
                        (lambda (a b) (string< (aref (aref a 0) 0)
                                               (aref (aref b 0) 0)))))
    (dolist (c changes)
      ;; A copy or rename destination must be a newly added path.  An M
      ;; record may supply a modified source, but Git keeps it an M itself.
      (when (= (aref c 1) ?A)
        (let* ((target (ngit--spec (aref c 0) (aref c 4) (or (aref c 5)
                                                             (and (aref c 7) (ngit-hash-blob (aref c 7))))))
               (best nil) (best-score -1))
          (aset target 3 (aref c 7))
          (dolist (source sources)
            (let* ((spec (aref source 0))
                   (mode-ok (or (and (ngit--regular-p (aref spec 1))
                                     (ngit--regular-p (aref target 1)))
                                (= (aref spec 1) (aref target 1))))
                   (same (and mode-ok (equal (aref spec 2) (aref target 2))))
                   (rank (+ (if (= (aref source 2) 0) 1 0)
                            (ngit--basename-same (aref spec 0) (aref c 0)))))
              (when (and same (> rank best-score))
                (setq best source best-score rank))))
          (when best
            (let* ((spec (aref best 0))
                   (source-change (aref best 1))
                   (was-used (> (aref best 2) 0))
                   (match (vconcat c (vector nil))))
              (aset best 2 (1+ (aref best 2)))
              (aset match 1 (if was-used ?C ?R))
              (aset match 2 (aref spec 1))
              (aset match 3 (aref spec 2))
              (aset match 8 (aref spec 0))
              (aset match 9 ngit-max-score)
              (puthash c match replacements)
              (when (= (aref source-change 1) ?D)
                (puthash source-change t used-deletions)))))))
    (let (out)
      (dolist (c changes)
        (cond ((gethash c replacements) (push (gethash c replacements) out))
              ((gethash c used-deletions) nil)
              (t (push c out))))
      (nreverse out))))

(defun ngit--resolve-copy-reuse-order (changes)
  "Emit copies before the final rename that reuses a deleted source."
  (let ((groups (make-hash-table :test 'equal)))
    (dolist (c changes)
      (when (and (memq (aref c 1) '(?R ?C)) (aref c 8))
        (push c (gethash (aref c 8) groups))))
    (maphash
     (lambda (_path group)
       (when (and (> (length group) 1)
                  (seq-some (lambda (c) (= (aref c 1) ?R)) group))
         (setq group (nreverse group))
         (dolist (c group) (aset c 1 ?C))
         (aset (car (last group)) 1 ?R)))
     groups)
    changes))

(defconst ngit-rewrite--minimum-size 400)

(defun ngit-rewrite--blob-mode-p (mode)
  "Non-nil when MODE is a regular file or symbolic link blob."
  (memq (logand mode #o170000) '(#o100000 #o120000)))

(defun ngit-diffcore-break (repo changes break-score merge-score)
  "Split qualifying modifications in CHANGES.
Return (QUEUE . BROKEN), where BROKEN maps the original path to
`[original-change rewrite-score old-delete-source new-add-destination]'.
BREAK-SCORE is the rewrite source threshold; MERGE-SCORE is the complete
rewrite threshold.  Nil or zero values use Git's defaults."
  (let ((break-score (if (or (null break-score) (= break-score 0) (< break-score 0))
                         ngit--default-rename-score break-score))
        (merge-score (if (or (null merge-score) (= merge-score 0) (< merge-score 0))
                         36000 merge-score))
        (broken (make-hash-table :test 'equal))
        (out nil))
    (dolist (change changes)
      (let* ((path (aref change 0))
             (old-path (or (aref change 8) path))
             (old-mode (aref change 2))
             (new-mode (aref change 4))
             (type-change (and (= (aref change 1) ?T)
                               (ngit-rewrite--blob-mode-p old-mode)
                               (ngit-rewrite--blob-mode-p new-mode)
                               (/= (logand old-mode #o170000)
                                   (logand new-mode #o170000)))))
        (if (not (or type-change
                     (and (= (aref change 1) ?M)
                          (equal path old-path)
                          (ngit--regular-p old-mode) (ngit--regular-p new-mode))))
            (push change out)
          (let* ((new-data-from-change (aref change 7))
                 (new-bin (or (aref change 5)
                              (and new-data-from-change
                                   (ngit-hash-blob new-data-from-change))))
                 (old (ngit--spec old-path old-mode (aref change 3)))
                 (new (ngit--spec path new-mode new-bin))
                 (old-data (ngit--spec-data repo old))
                 (_ (aset new 3 new-data-from-change))
                 (new-data (ngit--spec-data repo new))
                 (old-size (length old-data))
                 (new-size (length new-data))
                 (max-size (max old-size new-size)))
            (when (and new-bin new-data-from-change ngit--spec-data-table)
              (puthash new-bin new-data-from-change ngit--spec-data-table)
              (aset change 5 new-bin))
            (if (or (<= old-size 0)
                    (and (not type-change) (< max-size ngit-rewrite--minimum-size)))
                (push change out)
              (let* ((copied (if type-change 0
                               (ngit--count-copied (ngit--spec-spans repo old)
                                                   (ngit--spec-spans repo new))))
                     (removed (min ngit-max-score
                                    (/ (* (- old-size (min old-size copied))
                                          ngit-max-score)
                                       old-size)))
                     (combined-edit (if type-change ngit-max-score
                                      (min ngit-max-score
                                         (/ (* (+ (- old-size (min old-size copied))
                                                  (- new-size (min new-size copied)))
                                               ngit-max-score)
                                            max-size))))
                     (rewrite-score (if (>= removed merge-score) removed 0)))
                ;; diffcore_break's minimum size and two independent thresholds
                ;; keep short edits intact and distinguish rewrites from sources.
                (if (not (or type-change
                             (> removed break-score)
                             (>= combined-edit break-score)))
                    (push change out)
                  (let* ((deleted (vector old-path ?D old-mode (aref change 3)
                                          0 nil nil nil old-path))
                         (added (vector path ?A 0 nil new-mode (aref change 5)
                                        nil (aref change 7) nil)))
                    (let ((record (vector change rewrite-score deleted added)))
                      (puthash old-path record broken)
                      (puthash path record broken))
                    (push added out)
                    (push deleted out)))))))))
    (cons (nreverse out) broken)))

(defun ngit-diffcore-merge-broken (changes broken)
  "Restore unmatched rewrite pairs in CHANGES using BROKEN metadata."
  (if (or (null broken) (= (hash-table-count broken) 0))
      changes
    (let (out)
      ;; diffcore_merge_broken walks the post-rename queue: broken deletes
      ;; disappear, while unmatched same-path adds become scored M entries.
      (dolist (change changes)
        (let ((record (gethash (aref change 0) broken)))
          (cond
           ((and record (= (aref change 1) ?D)))
           ((and record (= (aref change 1) ?A))
            (push (if (> (aref record 1) 0)
                      (let* ((original (aref record 0))
                             (scored (if (> (length original) 9) (copy-sequence original)
                                       (vconcat original (vector nil)))))
                        (aset scored 9 (aref record 1))
                        scored)
                    (aref record 0))
                  out))
           (t
            (when (and (memq (aref change 1) '(?R ?C))
                       (gethash (aref change 8) broken)
                       (seq-some (lambda (candidate)
                                   (and (= (aref candidate 1) ?A)
                                        (equal (aref candidate 0) (aref change 8))))
                                 changes))
              ;; A broken preimage that survives at its old path makes the
              ;; outgoing match a copy, as diffcore_merge_broken does.
              (aset change 1 ?C))
            (push change out)))))
      (nreverse out))))

(defun ngit-diffcore-apply (repo changes renames minimum copies copy-sources
                                 break-scores &optional limit)
  "Apply diffcore rewrite and rename passes to CHANGES.
BREAK-SCORES is nil or a cons of (source-threshold . rewrite-threshold)."
  (let ((ngit--spec-data-table
         (or ngit--spec-data-table (make-hash-table :test 'equal)))
        (broken nil))
    (when break-scores
      (let ((result (ngit-diffcore-break repo changes (car break-scores)
                                         (cdr break-scores))))
        (setq changes (car result) broken (cdr result))))
    (when (or renames copies)
      (setq changes
            (ngit-diffcore-rename repo changes limit minimum copies copy-sources
                                  (unless renames 'no-renames))))
    (when broken
      (setq changes (ngit-diffcore-merge-broken changes broken)))
    changes))

(provide 'ngit-rewrite)

;;; ngit-rewrite.el ends here
