;;; ngit-rev-parse-paths.el --- repository path queries -*- lexical-binding: t; -*-

;;; Commentary:

;; Git's setup_explicit_git_dir and setup_discovered_git_dir establish raw
;; storage spellings separately from physical gitdir paths.  print_path then
;; applies invocation-prefix rules to those spellings.

;;; Code:

(declare-function ngit-index-lookup "ngit-index" (entries name))
(require 'ngit-store)

(defun ngit-rev-parse-paths--cwd ()
  "Return the effective invocation directory as an absolute directory."
  (file-name-as-directory (expand-file-name (or ngit--invocation-directory default-directory))))

(defun ngit-rev-parse-paths--prefix (repo)
  "Return the worktree prefix from the invocation directory, or nil."
  (let ((top (ngit-repo-toplevel repo)) (cwd (ngit-rev-parse-paths--cwd)))
    (when top
      (let ((root (file-name-as-directory (file-truename top)))
            (here (file-name-as-directory (file-truename cwd))))
        (when (string-prefix-p root here)
          (substring here (length root)))))))

(defun ngit-rev-parse-paths--up (prefix)
  "Return the relative path that climbs out of PREFIX to the worktree root."
  (apply #'concat (make-list (length (split-string prefix "/" t)) "../")))

(defun ngit-rev-parse-paths--display (repo path)
  "Format PATH using Git's invocation-prefix rules for REPO."
  (let ((prefix (ngit-rev-parse-paths--prefix repo)))
    (if (file-name-absolute-p path) path
      (concat (if (and prefix (not (string= prefix "")))
                  (ngit-rev-parse-paths--up prefix) "") path))))

(defun ngit-rev-parse-paths--ordinary-gitdir-p (repo)
  "Return non-nil when REPO uses the ordinary worktree .git directory."
  (let ((top (ngit-repo-toplevel repo)))
    (and top
         (equal (directory-file-name (file-truename (expand-file-name ".git" top)))
                (directory-file-name (file-truename (ngit-repo-gitdir repo)))))))

(defun ngit-rev-parse-paths--common-storage-dir (repo)
  "Return the storage spelling for REPO's common directory."
  (if (equal (file-truename (ngit-repo-commondir repo))
             (file-truename (ngit-repo-gitdir repo)))
      (ngit-rev-parse-paths--storage-dir repo)
    (directory-file-name (file-truename (ngit-repo-commondir repo)))))

(defun ngit-rev-parse-paths--storage-dir (repo)
  "Return the Git storage spelling used for paths in REPO."
  (let ((env (getenv "GIT_DIR")) (gitdir (ngit-repo-gitdir repo)))
    (cond
     ((and env (not (string= env "")))
      (if (or (file-regular-p env)
              (and (ngit-rev-parse-paths--prefix repo)
                   (not (string= (ngit-rev-parse-paths--prefix repo) ""))))
          (directory-file-name (file-truename gitdir))
        env))
     ((equal (file-truename (directory-file-name (ngit-rev-parse-paths--cwd)))
             (file-truename (directory-file-name gitdir))) ".")
     ((ngit-rev-parse-paths--ordinary-gitdir-p repo) ".git")
     (t (directory-file-name (file-truename gitdir))))))

(defun ngit-rev-parse-paths--git-path (repo path)
  "Resolve PATH using repo_git_path and adjust_git_path routing."
  (let* ((name (replace-regexp-in-string "/+" "/" path))
         (hook-prefix (and (or (string= name "hooks") (string-prefix-p "hooks/" name))
                           (progn (require 'ngit-config)
                                  (ngit-config-get repo "core.hookspath"))))
         (subtree (lambda (root)
                    (or (string= name root) (string-prefix-p (concat root "/") name))))
         (common (or (funcall subtree "branches") (funcall subtree "common")
                     (funcall subtree "hooks")
                     (and (funcall subtree "info") (not (string= name "info/sparse-checkout")))
                     (funcall subtree "lost-found") (funcall subtree "remotes")
                     (funcall subtree "objects")
                     (and (funcall subtree "refs")
                          (not (or (funcall subtree "refs/bisect")
                                   (funcall subtree "refs/rewritten")
                                   (funcall subtree "refs/worktree"))))
                     (and (funcall subtree "logs")
                          (not (or (string= name "logs/HEAD")
                                   (funcall subtree "logs/refs/bisect")
                                   (funcall subtree "logs/refs/rewritten")
                                   (funcall subtree "logs/refs/worktree"))))
                     (funcall subtree "worktrees") (funcall subtree "rr-cache")
                     (funcall subtree "svn")
                     (member name '("config" "gc.pid" "packed-refs" "shallow"))))
         (base (if common (ngit-rev-parse-paths--common-storage-dir repo)
                 (ngit-rev-parse-paths--storage-dir repo))))
    (cond
     (hook-prefix (if (string= name "hooks") hook-prefix
                    (concat (file-name-as-directory hook-prefix) (substring name 6))))
     ((and (string= name "objects") (getenv "GIT_OBJECT_DIRECTORY"))
      (getenv "GIT_OBJECT_DIRECTORY"))
     ((and (funcall subtree "objects") (getenv "GIT_OBJECT_DIRECTORY"))
      (concat (getenv "GIT_OBJECT_DIRECTORY") "/" (substring name 8)))
     ((and (string= name "index") (getenv "GIT_INDEX_FILE"))
      (getenv "GIT_INDEX_FILE"))
     ((and (string= name "info/grafts") (getenv "GIT_GRAFT_FILE"))
      (getenv "GIT_GRAFT_FILE"))
     (t (let ((result (concat base "/"
                              (if (string= name "info/grafts") name path))))
          (if (string-prefix-p "./" result) (substring result 2) result))))))

(defun ngit-rev-parse-paths--emit-prefix (repo cdup)
  "Emit Git's --show-prefix or --show-cdup result for REPO."
  (let ((prefix (ngit-rev-parse-paths--prefix repo))
        (top (ngit-repo-toplevel repo)))
    (cond
     ((not cdup) (ngit--emit (or prefix "") "\n"))
     ((null top) nil)
     ((null prefix) (ngit--emit (directory-file-name (file-truename top)) "\n"))
     (t (ngit--emit (ngit-rev-parse-paths--up prefix) "\n")))))

(defun ngit-rev-parse-paths--shared-index (repo)
  "Return split-index path in REPO, or nil for a normal index.
The extension scan follows repo_read_index's link-entry framing."
  (let* ((file (or (getenv "GIT_INDEX_FILE")
                   (expand-file-name "index" (ngit-repo-gitdir repo))))
         (raw (and (file-exists-p file)
                   (ngit-native-read-file file (file-attribute-size (file-attributes file)))))
         (count (and raw (>= (length raw) 12) (ngit--be32 raw 8)))
         (version (and raw (ngit--be32 raw 4))) (pos 12) (prev "") (k 0) (link nil))
    (when raw
      (while (< k count)
        (let* ((p pos) (high (aref raw (+ p 40 ngit-hash-raw)))
               (nlen (+ (* (% high 16) 256) (aref raw (+ p 41 ngit-hash-raw))))
               (r (if (< (% high 128) 64)
                      (if (and (< nlen #xfff) (/= version 4))
                          (cons (substring raw (+ p 42 ngit-hash-raw) (+ p 42 ngit-hash-raw nlen))
                                (+ p (* 8 (/ (+ 50 ngit-hash-raw nlen) 8))))
                        (ngit--index-name raw p (+ 42 ngit-hash-raw) nlen version prev))
                    (ngit--index-name raw p (+ 44 ngit-hash-raw) nlen version prev))))
          (setq prev (car r) pos (cdr r) k (1+ k))))
      (let ((end (- (length raw) ngit-hash-raw)))
        (while (and (< (+ pos 8) end) (not link))
          (let* ((sig (substring raw pos (+ pos 4))) (len (ngit--be32 raw (+ pos 4))))
            (when (and (string= sig "link") (>= len ngit-hash-raw))
              (setq link (concat "sharedindex." (ngit-hex (substring raw (+ pos 8) (+ pos 8 ngit-hash-raw))))))
            (setq pos (+ pos 8 len)))))
      (and link (file-relative-name
                 (expand-file-name link (ngit-repo-gitdir repo))
                 (ngit-rev-parse-paths--cwd))))))

(defun ngit-rev-parse-paths--superproject (repo)
  "Return the work tree of the repository that records REPO as a submodule.
As Git: only from inside the work tree, and only for a gitlink in the index."
  (when (ngit-repo-invocation-inside-worktree-p repo)
    (let* ((top (directory-file-name (file-truename (ngit-repo-toplevel repo))))
           (super (condition-case err
                      (let ((process-environment (progn (require 'ngit-setup-cold)
                                                        (ngit--other-repo-environment))))
                        (ngit-discover (file-name-directory top)))
                    ;; Git prints nothing when no repository is above.
                    (error (unless (string-prefix-p "fatal: not a git repository"
                                                    (error-message-string err))
                             (signal (car err) (cdr err))))))
           (above (and super (ngit-repo-toplevel super))))
      (when above
        (setq above (file-name-as-directory (file-truename above)))
        (when (string-prefix-p above top)
          (require 'ngit-index)
          (let* ((path (encode-coding-string (substring top (length above)) 'utf-8))
                 (entry (ngit-index-lookup (aref (ngit-read-index super) 0) path)))
            (when (and entry (= (aref entry 2) ngit-mode-gitlink))
              (directory-file-name above))))))))

(defun ngit-rev-parse-paths--option (repo option remaining)
  "Handle a path query OPTION with REMAINING arguments."
  (cond
   ((member option '("--git-dir" "--absolute-git-dir" "--git-common-dir"))
    (let* ((common (string= option "--git-common-dir"))
           (base (if common (ngit-repo-commondir repo) (ngit-repo-gitdir repo)))
           (abs (directory-file-name (file-truename base)))
           (prefix (ngit-rev-parse-paths--prefix repo))
           (value (cond ((string= option "--absolute-git-dir") abs)
                        (common
                         (ngit-rev-parse-paths--display
                          repo (or (getenv "GIT_COMMON_DIR")
                                   (if (and prefix (not (string= prefix ""))
                                            (or (getenv "GIT_WORK_TREE")
                                                (cdr (ngit--discovery-settings repo))))
                                       abs
                                     (ngit-rev-parse-paths--common-storage-dir repo)))))
                        ((and (string= option "--git-dir")
                              (ngit-rev-parse-paths--ordinary-gitdir-p repo)
                              prefix (not (string= prefix "")))
                         abs)
                        ((and (not ngit--bare-option)
                              (not (ngit-repo-toplevel repo))
                              (equal abs (directory-file-name (file-truename (ngit-rev-parse-paths--cwd))))) ".")
                        (t (ngit-rev-parse-paths--display repo (ngit-rev-parse-paths--storage-dir repo))))))
      (ngit--emit value "\n") t))
   ((or (string= option "--git-path") (string-prefix-p "--git-path=" option))
    (let* ((inline (string-prefix-p "--git-path=" option))
           (path (if inline (substring option 11) (car remaining))))
      (unless path (ngit--die "fatal: --git-path requires an argument"))
      (ngit--emit (ngit-rev-parse-paths--display
                   repo (ngit-rev-parse-paths--git-path repo path)) "\n")
      (if inline t :consume)))
   ((string= option "--show-prefix") (ngit-rev-parse-paths--emit-prefix repo nil) t)
   ((string= option "--show-cdup") (ngit-rev-parse-paths--emit-prefix repo t) t)
   ((string= option "--show-superproject-working-tree")
    (let ((super (ngit-rev-parse-paths--superproject repo)))
      (when super (ngit--emit super "\n")))
    t)
   ((string= option "--shared-index-path")
    (let ((path (ngit-rev-parse-paths--shared-index repo)))
      (when path (ngit--emit path "\n"))) t)
   (t nil)))

(provide 'ngit-rev-parse-paths)
;;; ngit-rev-parse-paths.el ends here
