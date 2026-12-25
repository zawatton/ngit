;;; ngit-patch-ancestor.el --- build apply's fake ancestor index -*- lexical-binding: t; -*-

;;; Commentary:

;; Git apply's --build-fake-ancestor writes a separate index containing the
;; preimage entries described by a patch.  Keep this module separate so
;; ordinary apply does not load the object-resolution and index-writing path.

;;; Code:

(require 'ngit-index)
(require 'ngit-write)
(require 'ngit-cli)

(defun ngit-patch-ancestor--oid (repo prefix)
  "Resolve PREFIX to the unique blob object name in REPO, or return nil."
  (when (and (stringp prefix) (ngit-hex-p prefix) (<= 4 (length prefix) ngit-hash-hex))
    (let ((matches nil))
      (dolist (hex (ngit-find-prefix repo prefix))
        (condition-case nil
            (when (eq (car (ngit-read-object repo (ngit-unhex hex))) 'blob)
              (push (ngit-unhex hex) matches))
          (error nil)))
      (and (= (length matches) 1) (car matches)))))

(defun ngit-patch-ancestor--gitlink-oid (patch reverse)
  "Return the preimage commit id described by gitlink PATCH, or nil."
  (let* ((prefix (plist-get patch (if reverse :new-oid :old-oid)))
         (hunks (plist-get patch :hunks))
         (body (and (= (length hunks) 1) (aref (car hunks) 4)))
         (deleted (seq-filter (lambda (line) (string-prefix-p "-Subproject commit " line)) body))
         (line-oid
          (and (= (length deleted) 1)
               (let ((line (car deleted)))
                 (substring line 19
                            (if (string-suffix-p "\n" line)
                                (1- (length line))
                              (length line)))))))
    (cond
     ((and line-oid (ngit-hex-p line-oid ngit-hash-hex)
           (or (null prefix) (string-prefix-p prefix line-oid)))
      (ngit-unhex line-oid))
     ((and prefix (ngit-hex-p prefix ngit-hash-hex)) (ngit-unhex prefix))
     (t nil))))

(defun ngit-patch-ancestor--line-changes (patch)
  "Return (ADDED . DELETED) line counts for PATCH's text hunks."
  (let ((added 0) (deleted 0))
    (dolist (hunk (plist-get patch :hunks))
      (dolist (line (aref hunk 4))
        (when (> (length line) 0)
          (cond ((= (aref line 0) ?+) (setq added (1+ added)))
                ((= (aref line 0) ?-) (setq deleted (1+ deleted)))))))
    (cons added deleted)))

(defun ngit-patch-ancestor--current-oid (repo path)
  "Return the stage-zero index object id for PATH, or nil."
  (let ((entry (and path (ngit-index-lookup (ngit-index-entries repo) path))))
    (and entry (= (aref entry 3) 0) (aref entry 1))))

(defun ngit-patch-ancestor--error-oid (path mode)
  (if (= mode #o160000)
      (ngit--die-with 128 "error: sha1 information is lacking or useless for submodule %s" path)
    (ngit--die-with 128 "error: sha1 information is lacking or useless (%s)." path)))

(defun ngit-patch-build-fake-ancestor (repo patches reverse file)
  "Write FILE as an index of PATCHES' preimages in REPO.
PATCHES are parser plists; REVERSE selects the new side as the preimage.
The worktree and REPO's normal index are left untouched."
  (let ((entries nil)
        (file (expand-file-name file)))
    (dolist (patch patches)
      (let* ((new-side reverse)
             (is-creation (if new-side (plist-get patch :is-delete)
                           (plist-get patch :is-new)))
             (path (plist-get patch (if new-side :new :old)))
             (mode (plist-get patch (if new-side :new-mode :old-mode)))
             (oid-prefix (plist-get patch (if new-side :new-oid :old-oid)))
             (changes (ngit-patch-ancestor--line-changes patch)))
        ;; New-file patches have no ancestor entry.
        (unless (or is-creation (null path) (and mode (= mode 0)))
          (let* ((gitlink (= mode #o160000))
                 (oid (if gitlink
                          (ngit-patch-ancestor--gitlink-oid patch new-side)
                        (ngit-patch-ancestor--oid repo oid-prefix)))
                 (mode-only (= (+ (car changes) (cdr changes)) 0)))
            (when (and oid-prefix (= (length oid-prefix) ngit-hash-hex)
                       (string= oid-prefix ngit-hash-null))
              (ngit--die-with 128
                              "error: cache entry has null sha1: %s\nerror: could not write temporary index to %s"
                              path file))
            (unless oid
              (if mode-only
                  (setq oid (ngit-patch-ancestor--current-oid repo path))
                (ngit-patch-ancestor--error-oid path mode)))
            (unless oid
              (if gitlink
                  (ngit-patch-ancestor--error-oid path mode)
                (ngit--die-with 128 "error: mode change for %s, which is not in current HEAD" path)))
            ;; make_cache_entry requires valid mode and an available preimage
            ;; object. Blob prefixes are type-filtered by --oid above.
            (push (ngit-make-entry path oid mode
                                   (concat (make-string 24 0) (ngit--be32-bytes mode)
                                           (make-string 12 0)))
                  entries)))))
    (setq entries (vconcat (sort entries #'ngit--entry-less)))
    (let* ((index (vector [] "" 2 nil 0 0 nil nil nil nil nil))
           (lock (ngit-repo-lock repo file)))
      (condition-case err
          (ngit-commit-lock lock (ngit-index-bytes repo index entries nil nil))
        (error (ngit-unlock lock) (signal (car err) (cdr err)))))
    0))

(provide 'ngit-patch-ancestor)

;;; ngit-patch-ancestor.el ends here
