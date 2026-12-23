;;; ngit-transport-fetch-atomic.el --- atomic fetch refs -*- lexical-binding: t; -*-

(require 'ngit-branch)

(defun ngit-tr--atomic-fetch-lock (repo ref new old)
  "Lock REF, verify OLD, and stage NEW if non-nil."
  (let* ((file (ngit--ref-file repo ref))
         (prefix (concat ref "/"))
         lock prepared)
    (when (or (file-directory-p file)
              (seq-some (lambda (item)
                          (and item (string-prefix-p prefix (car item))))
                        (ngit--packed-refs repo)))
      (ngit--die "fatal: cannot lock ref '%s': conflicting reference directory" ref))
    (ngit-repo-make-directory repo (file-name-directory file))
    (setq lock (ngit-repo-lock repo file))
    (unwind-protect
        (let ((raw (ngit-read-ref repo ref)) current)
          (aset repo 4 nil)
          (setq current (ngit-resolve-ref repo ref))
          (when (and raw (string-prefix-p "ref: " raw))
            (ngit--die "fatal: atomic fetch of symbolic ref '%s' is not supported" ref))
          (unless (equal current old)
            (ngit--die "fatal: cannot lock ref '%s': is at %s but expected %s"
                       ref (or current (make-string 40 ?0)) (or old (make-string 40 ?0))))
          (when new (ngit-write-file lock (concat new "\n")))
          (setq prepared t)
          lock)
      (unless prepared (ngit-unlock lock)))))

(defun ngit-tr--atomic-fetch-refs (repo updates deletes &optional receive)
  "Publish UPDATES (REF NEW OLD MESSAGE) and DELETES (REF OLD) together.
RECEIVE is the ordered receive command list, when supplied by receive-pack."
  (when (or updates deletes)
    (let* ((common (ngit-repo-commondir repo))
           (drop (mapcar #'car deletes))
           (head (ngit-read-ref repo "HEAD"))
           (head-update (and head (string-prefix-p "ref: " head)
                             (assoc (substring head 5) updates)))
           (head-delete (and receive head (string-prefix-p "ref: " head)
                             (assoc (substring head 5) deletes)))
           (seen (make-hash-table :test 'equal))
           locks update-locks packed-lock packed-input input committed)
      (unwind-protect
          (progn
            (aset repo 4 nil)
            (dolist (ref (sort (append drop (mapcar #'car updates)) #'string<))
              (when (gethash ref seen)
                (ngit--die "fatal: multiple updates for ref '%s' not allowed" ref))
              (let ((slash (string-search "/" ref)))
                (while slash
                  (let ((parent (substring ref 0 slash)))
                    (when (or (gethash parent seen) (ngit-read-ref repo parent))
                      (ngit--die "fatal: cannot lock ref '%s': '%s' exists; cannot create '%s'"
                                 ref parent ref)))
                  (setq slash (string-search "/" ref (1+ slash)))))
              (puthash ref t seen))
            (dolist (entry deletes)
              (push (ngit-tr--atomic-fetch-lock repo (car entry) nil (nth 1 entry)) locks))
            (dolist (entry updates)
              (let ((lock (ngit-tr--atomic-fetch-lock repo (car entry) (nth 1 entry) (nth 2 entry))))
                (push lock locks)
                (push (cons entry lock) update-locks)))
            (when (or head-update head-delete)
              (push (ngit-repo-lock repo (ngit--ref-file repo "HEAD")) locks)
              (unless (equal head (ngit-read-ref repo "HEAD"))
                (ngit--die "fatal: HEAD changed during atomic fetch")))
            (when drop
              (setq packed-lock (ngit-repo-lock repo (expand-file-name "packed-refs" common)))
              (aset repo 4 nil))
            (let* ((packed-updates (mapcar (lambda (ref) (list nil nil ref)) drop))
                   (all-locks (if packed-lock (cons packed-lock locks) locks))
                   (has-packed (seq-some (lambda (ref) (ngit--packed-ref repo ref)) drop))
                   (hook-updates
                    (append
                     (or receive
                         (append packed-updates
                                 (mapcar (lambda (entry) (list (nth 2 entry) (nth 1 entry) (car entry)))
                                         updates)))
                     (when head-update
                       (list (list (nth 2 head-update) (nth 1 head-update) "HEAD")))
                     (when head-delete
                       (list (list (nth 1 head-delete) nil "HEAD"))))))
              (condition-case err
                  (progn
                    (when has-packed
                      (setq packed-input (ngit-ref-prepare repo packed-updates nil all-locks)))
                    (setq input (ngit-ref-prepare repo hook-updates (and drop (not has-packed))
                                                  (if has-packed locks all-locks)
                                                  (and packed-input (list packed-input))
                                                  packed-updates
                                                  (and has-packed (list packed-lock)))))
                (ngit-fatal
                 ;; Preparation releases the locks and aborts any nested hook.
                 (when (equal (cadr err) "fatal: ref updates aborted by hook")
                   (setq locks nil packed-lock nil packed-input nil))
                 (signal (car err) (cdr err)))))
            ;; Publish new tips before removing stale refs.
            (dolist (item (nreverse update-locks))
              (let* ((entry (car item)) (lock (cdr item)) (msg (nth 3 entry)))
                (when msg
                  (ngit--append-reflog repo (car entry) (nth 2 entry) (nth 1 entry)
                                       (ngit--branch-ident repo) msg))
                (ngit-rename-file lock (substring lock 0 -5) t)
                (setq locks (delq lock locks))))
            (when (and head-update (nth 3 head-update))
              (ngit--append-reflog repo "HEAD" (nth 2 head-update) (nth 1 head-update)
                                   (ngit--branch-ident repo) (nth 3 head-update)))
            (when head-delete
              (ngit--append-reflog repo "HEAD" (nth 1 head-delete) (make-string 40 ?0)
                                   (ngit--branch-ident repo) (or (getenv "GIT_REFLOG_ACTION") "push")))
            (when packed-lock
              (dolist (ref drop)
                (let ((log (expand-file-name (concat "logs/" ref) common)))
                  (when (file-exists-p log)
                    (ngit-delete-file log)
                    (ngit--remove-empty-dirs (file-name-directory log)
                                             (expand-file-name "logs/refs" common)))))
              (ngit--rewrite-packed-refs repo drop packed-lock)
              (ngit-ref-finish repo packed-input)
              (setq packed-input nil)
              (dolist (ref drop)
                (let ((file (ngit--ref-file repo ref)))
                  (when (file-exists-p file) (ngit-delete-file file)))))
            (setq committed t))
        (dolist (lock locks) (ngit-unlock lock))
        (when packed-lock (ngit-unlock packed-lock))
        (aset repo 4 nil)
        (when packed-input (ngit-ref-finish repo packed-input t))
        (ngit-ref-finish repo input (not committed)))
      (dolist (ref drop)
        (ngit--remove-empty-dirs (file-name-directory (ngit--ref-file repo ref))
                                 (expand-file-name "refs" common))))))

(provide 'ngit-transport-fetch-atomic)
;;; ngit-transport-fetch-atomic.el ends here
