;;; ngit-checkout-index.el --- Check out indexed files -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-checkout)
(require 'ngit-hook)

(defun ngit-checkout-index--entry (entries path stage)
  (let ((i (ngit-index-find entries path)) result)
    (while (and (< i (length entries)) (string= path (aref (aref entries i) 0))
                (not result))
      (let ((entry (aref entries i)))
        (when (= stage (aref entry 3)) (setq result entry)))
      (setq i (1+ i)))
    result))

(defun ngit-checkout-index--path (repo arg)
  (let ((top (file-name-as-directory (ngit-repo-toplevel repo)))
        (absolute (expand-file-name arg)))
    (cond ((string= absolute (directory-file-name top)) "")
          ((string-prefix-p top absolute)
           (encode-coding-string (substring absolute (length top)) 'utf-8))
          (t (ngit--die "fatal: '%s' is outside repository at '%s'" arg (directory-file-name top))))))

(defun ngit-cmd-checkout-index (repo args)
  "Write indexed files through the ordinary checkout converter."
  (let ((stage 0) all force quiet no-create update stdin nul ignore-skip paths stop)
    (while args
      (let ((arg (pop args)))
        (cond
         ((or stop (not (string-prefix-p "-" arg))) (push arg paths))
         ((equal arg "--") (setq stop t))
         ((member arg '("-a" "--all" "--no-all")) (setq all (not (equal arg "--no-all"))))
         ((member arg '("-f" "--force" "--no-force")) (setq force (not (equal arg "--no-force"))))
         ((member arg '("-q" "--quiet" "--no-quiet")) (setq quiet (not (equal arg "--no-quiet"))))
         ((member arg '("-n" "--no-create" "--create")) (setq no-create (not (equal arg "--create"))))
         ((member arg '("-u" "--index" "--no-index")) (setq update (not (equal arg "--no-index"))))
         ((member arg '("--stdin" "--no-stdin")) (setq stdin (equal arg "--stdin")))
         ((member arg '("--ignore-skip-worktree-bits" "--no-ignore-skip-worktree-bits"))
          (setq ignore-skip (equal arg "--ignore-skip-worktree-bits")))
         ((equal arg "-z") (setq nul t))
         ((or (equal arg "--stage") (string-prefix-p "--stage=" arg))
          (let ((value (if (equal arg "--stage") (pop args) (substring arg 8))))
            (unless (member value '("1" "2" "3"))
              (ngit--die-with 129 "ngit: checkout-index: unsupported stage %s" value))
            (setq stage (string-to-number value))))
         (t (ngit--die-with 129 "ngit: checkout-index: unsupported option %s" arg)))))
    (when (and (or all stdin) (or paths (and all stdin)))
      (ngit--die "fatal: git checkout-index: don't mix '%s' and %s"
                 (if all "--all" "--stdin") (if (and all stdin) "'--stdin'" "explicit filenames")))
    (ngit-require-worktree repo)
    (when stdin
      (dolist (line (split-string (ngit-native-read-stdin) (if nul "\0" "\n")))
        (unless (equal line "")
          (let ((quoted (and (not nul) (string-prefix-p "\"" line) (ngit--attr-unquote line))))
            (when (and (not nul) (string-prefix-p "\"" line)
                       (not (and quoted (= (cdr quoted) (length line)))))
              (ngit--die "fatal: line is badly quoted"))
            (push (decode-coding-string (if quoted (car quoted) line) 'utf-8) paths)))))
    (let* ((lock (and update (ngit-add--hold-index-lock repo)))
           (ngit--checkout-attr-cache (make-hash-table :test 'equal))
           (ngit--checkout-leading-cache (make-hash-table :test 'equal))
           (status 0) fresh)
      (unwind-protect
          (let* ((index (ngit-read-index repo))
                 (entries (aref index 0))
                 (prefix (and all (encode-coding-string (ngit-hook--prefix repo) 'utf-8)))
                 (selection
                  (if all
                      (seq-filter (lambda (entry)
                                    (and (= stage (aref entry 3))
                                         (string-prefix-p prefix (aref entry 0))))
                                  entries)
                    (mapcar
                     (lambda (arg)
                       (let* ((path (ngit-checkout-index--path repo arg))
                              (entry (ngit-checkout-index--entry entries path stage)))
                         (unless entry
                           (unless quiet
                             (ngit-native-write-stderr
                              (let* ((pos (ngit-index-find entries path))
                                    (exists (and (< pos (length entries))
                                                 (equal (aref (aref entries pos) 0) path))))
                               (cond ((not exists)
                                      (format "git checkout-index: %s is not in the cache\n"
                                              (if (and (not (equal path "")) (equal path (ngit-paths-prefix repo)))
                                                  (file-name-as-directory path) path)))
                                     ((= stage 0) (format "git checkout-index: %s is unmerged\n" path))
                                     (t (format "git checkout-index: %s does not exist at stage %d\n"
                                                path stage))))))
                           (setq status 1))
                         entry))
                     (nreverse paths)))))
            (ngit-wt-setup (ngit-repo-toplevel repo))
            (unless (or all ignore-skip)
              (dolist (entry selection)
                (when (and entry (memq 'skip-worktree (aref entry 5)))
                  (unless quiet
                    (ngit-native-write-stderr
                     (format "git checkout-index: %s has skip-worktree enabled; use '--ignore-skip-worktree-bits' to checkout\n"
                             (aref entry 0))))
                  (setq status 1))))
            (dolist (entry selection)
              (when (and entry (or ignore-skip (not (memq 'skip-worktree (aref entry 5)))))
                (let* ((path (aref entry 0))
                       (exists (and (ngit--checkout-leading-clear-p path) (ngit-wt-lstat path))))
                  (cond
                   ((and (not exists) no-create))
                   ((and exists (ngit--checkout-stat-clean-p repo index entry)))
                   ((and exists (not force))
                    (unless quiet
                      (ngit-native-write-stderr (format "git checkout-index: %s already exists\n" path)))
                    (setq status 1))
                   (t
                    (let ((result (ngit-checkout-entry repo entry)))
                      (when (and update (= stage 0)) (push result fresh))))))))
            (when fresh
              (ngit-commit-lock lock
                                (ngit-index-bytes repo index (ngit-index-overlay entries (nreverse fresh) nil)
                                                  (ngit-ct-root index)))
              (setq lock nil)
              (aset repo 6 nil)))
        (when lock (ngit-unlock lock)))
      status)))

(provide 'ngit-checkout-index)
;;; ngit-checkout-index.el ends here
