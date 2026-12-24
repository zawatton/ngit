;;; ngit-submodule-move.el --- rm and mv of submodules -*- lexical-binding: t; -*-

;;; Commentary:

;; The submodule parts of builtin/rm.c and builtin/mv.c: absorbing (with
;; `ngit-submodule-absorb') and reconnecting git directories and rewriting
;; .gitmodules.

;;; Code:

(require 'ngit-rm)
(require 'ngit-submodule)
(require 'ngit-submodule-common)
(require 'ngit-config-edit)
(require 'ngit-config-cmd)
(require 'ngit-write)

(defun ngit-submodule-move--file (repo path)
  "Return the file name of byte string PATH in the work tree of REPO."
  (expand-file-name (ngit-submodule-file-name path) (ngit-repo-toplevel repo)))

(defun ngit-submodule-move--kind (file)
  "Return the file type of FILE without following a link, or nil."
  (let ((type (car (file-attributes file))))
    (cond ((null (file-attributes file)) nil)
          ((stringp type) 'link)
          (type 'directory)
          (t 'file))))

(defun ngit-submodule-move-check-gitmodules (repo entries message)
  "Die with MESSAGE unless .gitmodules of REPO may be staged over ENTRIES."
  (let ((entry (ngit-index-lookup entries ".gitmodules"))
        (file (ngit-submodule-move--file repo ".gitmodules")))
    (when (file-symlink-p file)
      (ngit--die "fatal: .gitmodules is a symbolic link"))
    (when (and entry (file-exists-p file))
      (let ((st (ngit-wt-lstat ".gitmodules")))
        (unless (ngit-rm--worktree-matches-p repo entry ".gitmodules" st)
          (ngit--die message))))))

(defun ngit-submodule-move--relative (from to)
  (directory-file-name (file-relative-name to (file-name-as-directory from))))

(defun ngit-submodule-move--reconnect (worktree gitdir)
  "Point WORKTREE and GITDIR at each other, then the submodules below.
As connect_work_tree_and_git_dir with recursion: every active gitlink that
.gitmodules names is connected to its directory below \"modules\"."
  (make-directory gitdir t)
  (when (file-directory-p (expand-file-name ".git" worktree))
    (ngit--die "fatal: could not open '%s' for writing: Is a directory"
               (expand-file-name ".git" (file-truename worktree))))
  (make-directory worktree t)
  (ngit-submodule--connect worktree gitdir)
  (ngit-with-other-repo
    (let ((process-environment (cons (concat "GIT_DIR=" gitdir) process-environment)))
      (let* ((sub (ngit-discover worktree))
             (entries (aref (ngit-read-index sub) 0))
             (modules (ngit-submodule-modules sub entries))
             (last nil))
        (dotimes (i (length entries))
          (let* ((entry (aref entries i))
                 (path (aref entry 0))
                 (module (and (= (aref entry 2) ngit-mode-gitlink)
                              (not (equal path last))
                              (ngit-submodule-by-path modules path))))
            (when (and module (ngit-submodule-active-p sub module path))
              (setq last path)
              (ngit-submodule-check-path sub path)
              (ngit-submodule-move--reconnect
               (expand-file-name (ngit-submodule-file-name path) worktree)
               (ngit-submodule-git-dir sub (plist-get module :name))))))))))

(defun ngit-submodule-move-absorb (repo path)
  "Move the embedded git directories of PATH and those below it into REPO.
Return non-nil when PATH itself had an embedded one."
  (let* ((worktree (ngit-submodule-move--file repo path))
         (kind (ngit-submodule-move--kind worktree)))
    (when (memq kind '(link directory))
      (let ((embedded (eq (ngit-submodule-move--kind (expand-file-name ".git" worktree))
                          'directory)))
        (ngit-submodule-absorb repo (ngit-submodule-modules repo) path nil)
        embedded))))

(defun ngit-submodule-move-check-dirty (repo path)
  "Whether the submodule at PATH has something that removing it would lose."
  (let ((worktree (ngit-submodule-move--file repo path)))
    (cond
     ((and (eq (ngit-submodule-move--kind worktree) 'directory)
           (eq (ngit-submodule-move--kind (expand-file-name ".git" worktree)) 'directory))
      ;; Its repository would be lost, so --cached is refused as well.
      t)
     ((and (eq (ngit-submodule-move--kind worktree) 'directory)
           (not (file-exists-p (expand-file-name ".git" worktree))))
      ;; As Git: files left in a directory that is no repository are kept.
      (and (directory-files worktree nil directory-files-no-dot-files-regexp t) t))
     ((and (eq (ngit-submodule-move--kind worktree) 'directory)
           (file-exists-p (expand-file-name ".git" worktree)))
      (let ((result (ngit-submodule-run
                     worktree '("status" "--porcelain=2" "-uall" "--ignore-submodules=none")
                     'capture)))
        (unless (equal (car result) 0)
          (ngit--die "fatal: 'git status --porcelain=2' failed in submodule %s" path))
        (not (equal (cdr result) "")))))))

(defun ngit-submodule-move-remove-tree (repo path)
  "Delete the submodule work tree at PATH without following links.
Return `link' and leave it when it is a symbolic link."
  (let ((file (ngit-submodule-move--file repo path)))
    (pcase (ngit-submodule-move--kind file)
      ('directory (ngit-delete-directory file t))
      ('file (delete-file file))
      ('link 'link))))

(defun ngit-submodule-move--module (repo path)
  "Return the module at PATH in the work tree .gitmodules, warning if none."
  (or (ngit-submodule-by-path (ngit-submodule-modules repo) path)
      (progn
        (ngit-native-write-stderr
         (format "warning: Could not find section in .gitmodules where path=%s\n" path))
        nil)))

(defun ngit-submodule-move-gitmodules (repo changes)
  "Apply CHANGES to .gitmodules of REPO; return non-nil if it was written.
Each change is (PATH . NEW-PATH); a nil NEW-PATH removes the section."
  (let ((file (ngit-submodule-move--file repo ".gitmodules"))
        (written nil))
    (when (file-exists-p file)
      (dolist (change changes)
        (let ((module (ngit-submodule-move--module repo (car change))))
          (when module
            (let ((name (ngit-submodule-file-name (plist-get module :name))))
              (if (cdr change)
                  (ngit-config-cmd--set-file
                   file (concat "submodule." name ".path")
                   (ngit-submodule-file-name (cdr change)))
                (ngit-config-rename-section repo (concat "submodule." name) nil nil file))
              (ngit--config-invalidate)
              (setq written t))))))
    written))

(defun ngit-submodule-move-gitmodules-entry (repo entries)
  "Store .gitmodules of the work tree and return its new index entry."
  (let* ((old (ngit-index-lookup entries ".gitmodules"))
         (st (ngit-wt-lstat ".gitmodules"))
         (mode (if old (aref old 2) (ngit-wt-mode st)))
         (bin (ngit-write-object repo "blob" (ngit-wt-content repo ".gitmodules" st))))
    (ngit-wt-lstat ".gitmodules")
    (ngit-make-entry ".gitmodules" bin mode (ngit-wt-stat-block mode))))

(defun ngit-submodule-move-renamed (repo source dest)
  "Reconnect the submodule that was moved from SOURCE to DEST."
  (let* ((worktree (ngit-submodule-move--file repo dest))
         (old (ngit-submodule-move--file repo source))
         (file (expand-file-name ".git" worktree)))
    (when (eq (ngit-submodule-move--kind file) 'file)
      (let* ((text (string-trim-right (decode-coding-string (ngit--read-file file) 'utf-8)))
             (gitdir (and (string-prefix-p "gitdir: " text)
                          (expand-file-name (substring text 8) old))))
        (when (and gitdir (file-directory-p gitdir))
          (ngit-submodule-move--reconnect worktree gitdir))))))

(provide 'ngit-submodule-move)
;;; ngit-submodule-move.el ends here
