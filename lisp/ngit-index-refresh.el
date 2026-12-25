;;; ngit-index-refresh.el --- Refresh stat data for index writers -*- lexical-binding: t; -*-

(require 'ngit-write)

(defun ngit-refresh-entries (repo index entries checked)
  "Refresh the stat data of unchanged ENTRIES in place (git's
refresh_cache); mark up-to-date entries in CHECKED.  Return non-nil when
an entry was replaced."
  (let* ((filemode (ngit-config-bool repo "core.filemode" t))
         (raw (aref index 1)) (ts (aref index 4))
         (changed nil) (k 0) (n (length entries)))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (while (< k n)
      (let* ((e (aref entries k)) (pos (aref e 4)) (mode (aref e 2)))
        (when (and pos (not (gethash (aref e 4) checked)) (= (aref e 3) 0)
                   (not (aref e 5)) (/= mode ngit-mode-gitlink))
          (let ((st (ngit-entry-lstat index e)))
            (cond
             ((null st))
             ;; Fast path for the common clean entry, as in
             ;; `ngit-add-tracked': same mode, matching stat data, not
             ;; racy.  The general test below costs about a third more.
             ((and filemode (= (ngit-wt-mode st) mode) (ngit--stat-clean-p index e st))
              (puthash pos t checked))
             (t
              (let ((wmode (ngit-wt-mode st)))
                (when (and (not filemode) (= (logand wmode #o170000) #o100000)
                           (= (logand mode #o170000) #o100000))
                  (setq wmode mode))
                (when (= wmode mode)
                  (let ((match (and (ngit--stat-match-p raw pos st)
                                    (or (/= 0 (aref st 2))
                                        (equal (aref e 1) (ngit-unhex ngit-hash-empty-blob))))))
                    (cond
                     ((and match (not (<= ts (ngit--be32 raw (+ pos 8)))))
                      (puthash (aref e 4) t checked))
                     ((and (not match)
                           (/= (ngit--be32 raw (+ pos 36)) (logand (aref st 2) #xffffffff))
                           (/= (ngit--be32 raw (+ pos 36)) 0)))
                     ((and (equal (ngit-hash-blob (ngit-wt-content repo (aref e 0) st))
                                  (aref e 1))
                           (or match (equal st (ngit-entry-lstat index e))))
                      (if match
                          (puthash (aref e 4) t checked)
                        (let ((new (vector (aref e 0) (aref e 1) mode 0 nil nil
                                           (ngit-wt-stat-block mode))))
                          (aset entries k new)
                          (setq changed t)))))))))))))
      (setq k (1+ k)))
    changed))

(provide 'ngit-index-refresh)
