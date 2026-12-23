;;; ngit-worktree-repair.el --- repair worktree administrative links -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-worktree-cmd)
(require 'subr-x)

(defun ngit-worktree-repair--gitfile (file)
  (cond
   ((not (file-exists-p file)) 'broken)
   ((not (file-regular-p file)) 'not-file)
   (t
    (let ((data (ngit--trim-eol (ngit--read-file file))))
      (if (and (string-prefix-p "gitdir: " data) (> (length data) 8))
          (let ((target (expand-file-name (substring data 8) (file-name-directory file))))
            (if (ngit--git-directory-p (file-name-as-directory target))
                (ngit-worktree-cmd--realpath target)
              (cons 'not-repo target)))
        'broken)))))

(defun ngit-worktree-repair--report (error path message)
  (ngit-native-write-stderr (format "%s: %s: %s\n" (if error "error" "repair") message path))
  (if error 1 0))

(defun ngit-worktree-repair--at-path (repo path)
  (let ((top (ngit-worktree-cmd--realpath (expand-file-name path))))
    (cond
     ((and top (equal (string-remove-suffix "/.git" top) (ngit-worktree-cmd--main-path repo))) 0)
     ((not (and top (file-directory-p top)))
      (ngit-worktree-repair--report t path "not a valid path"))
     (t
      (let* ((file (ngit-worktree-cmd--realpath (expand-file-name ".git" top)))
             (target (ngit-worktree-repair--gitfile file))
             (inferred (and (consp target)
                            (expand-file-name (file-name-nondirectory (directory-file-name (cdr target)))
                                              (ngit-worktree-cmd--admin-root repo))))
             (admin (cond ((stringp target) target)
                          ((and inferred (file-directory-p inferred)) inferred))))
        (if (not admin)
            (ngit-worktree-repair--report
             t file (cond ((eq target 'not-file) "unable to locate repository; .git is not a file")
                          ((consp target) "unable to locate repository; .git file does not reference a repository")
                          (t "unable to locate repository; .git file broken")))
          (let* ((gitdir (expand-file-name "gitdir" admin))
                 (old (and (file-regular-p gitdir) (file-readable-p gitdir)
                           (string-trim-right (ngit--read-file gitdir))))
                 (reason (cond ((not old) "gitdir unreadable")
                               ((not (equal old file)) "gitdir incorrect"))))
            (when reason
              (ngit-worktree-repair--report
               nil (if (and inferred (equal admin inferred)
                            (equal (ngit-repo-gitdir repo) (ngit-repo-commondir repo))
                            (equal (directory-file-name default-directory)
                                   (ngit-worktree-cmd--main-path repo)))
                       (file-relative-name gitdir default-directory)
                     gitdir)
               reason)
              (when (file-regular-p (expand-file-name "commondir" admin))
                (ngit-write-file gitdir (concat file "\n"))))
            0)))))))

(defun ngit-worktree-repair--backlink (record)
  (let* ((path (aref record 0))
         (admin (ngit-worktree-cmd--realpath (aref record 1)))
         (file (expand-file-name ".git" path)))
    (cond
     ((not (file-exists-p path)) 0)
     ((not (file-directory-p path)) (ngit-worktree-repair--report t path "not a directory"))
     (t
      (let ((target (ngit-worktree-repair--gitfile file)))
        (if (eq target 'not-file) (ngit-worktree-repair--report t path ".git is not a file")
          (unless (equal target admin)
            (ngit-worktree-repair--report nil path (if (stringp target) ".git file incorrect" ".git file broken"))
            (when (file-regular-p (expand-file-name "commondir" admin))
              (ngit-write-file file (concat "gitdir: " admin "\n"))))
          0))))))

(defun ngit-worktree-repair--discovery-error ()
  ;; An absent gitdir cannot be checked for ownership.
  (let ((directory default-directory) file)
    (unless (getenv "GIT_DIR")
      (while (and directory (not file))
        (let ((candidate (expand-file-name ".git" directory)))
          (cond
           ((file-regular-p candidate) (setq file candidate))
           ((file-directory-p candidate) (setq directory nil))
           (t (let ((parent (file-name-directory (directory-file-name directory))))
                (setq directory (unless (equal parent directory) parent)))))))
      (when file
        (let ((target (ngit-worktree-repair--gitfile file)))
          (when (and (consp target) (not (file-exists-p (cdr target))))
            (format "fatal: not a git repository: %s" (cdr target))))))))

(defun ngit-worktree-repair (repo args)
  (let ((paths (ngit-worktree-cmd--no-options "worktree repair" args)) (status 0))
    (dolist (path (or paths '(".")))
      (setq status (logior status (ngit-worktree-repair--at-path repo path))))
    (dolist (record (ngit-worktree-cmd--linked-records repo t))
      (setq status (logior status (ngit-worktree-repair--backlink record))))
    status))

(provide 'ngit-worktree-repair)
;;; ngit-worktree-repair.el ends here
