;;; ngit-worktree-shape.el --- Checkout directory replacements -*- lexical-binding: t; -*-

(require 'ngit-checkout)

(declare-function ngit--reset-hard "ngit-reset" (repo tree rev))
(autoload 'ngit--stash-apply "ngit-stash")
(autoload 'ngit-update-index--conflict-p "ngit-update-index")

(defvar ngit-sparse--replaying) ; ngit-sparse

(defun ngit-worktree-delete-directory (directory)
  "Delete DIRECTORY and unlink any symlinks it contains."
  (if (file-symlink-p directory)
      (ngit-delete-file directory)
    (dolist (path (directory-files directory t nil t))
      (unless (member (file-name-nondirectory path) '("." ".."))
        (if (file-directory-p path)
            (ngit-worktree-delete-directory path)
          (ngit-delete-file path))))
    (ngit-delete-directory directory)))

(defun ngit-worktree-replace-directory (repo path)
  "Remove PATH itself and its contents before writing a leaf entry."
  (ngit-worktree-delete-directory
   (expand-file-name (decode-coding-string path 'utf-8)
                     (ngit-repo-toplevel repo))))

(defun ngit-worktree-leading-blocker (path)
  "Return the path and mode of the first non-directory parent of PATH."
  (let ((start 0) slash)
    (catch 'blocked
      (while (setq slash (ngit--byte-pos path ?/ start))
        (let ((st (ngit-wt-lstat (substring path 0 slash))))
          (unless (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
            (throw 'blocked (and st (cons (substring path 0 slash) (ngit-wt-mode st))))))
        (setq start (1+ slash)))
      nil)))

(defun ngit-worktree-leading-symlink-p (path)
  "Check whether PATH's leading components are blocked by a symlink."
  (eq (cdr (ngit-worktree-leading-blocker path)) ngit-mode-symlink))

(defun ngit-worktree-expose-directories (repo tracked changes)
  "Let an untracked-file walk visit directories replacing tracked leaves."
  (ngit-wt-setup (ngit-repo-toplevel repo))
  (dolist (change changes)
    (when (= (aref change 4) 0)
      (let* ((path (aref change 0))
             (st (and (gethash path tracked) (ngit--checkout-leading-clear-p path)
                      (ngit-wt-lstat path))))
        (when (and st (= (ngit-wt-mode st) ngit-mode-tree))
          (remhash path tracked))))))

(defun ngit-worktree-check-stash-path (entries path quiet merge)
  "Reject adding PATH to a temporary stash index with a shape conflict."
  (when (ngit-update-index--conflict-p entries path)
    (ngit--die-with (if merge 128 1)
                    "error: '%s' appears as both a file and as a directory\nerror: %s: cannot add to the index - missing --add option?\nfatal: Unable to process path %s%s"
                    path path path
                    (cond (merge "\nCannot save the current worktree state\nfatal: stash failed")
                          (quiet "") (t "\nCannot save the current worktree state")))))

(defun ngit-worktree-report-stash-collisions (old additions)
  "Report index entries displaced when stash keeps ADDITIONS staged."
  (let ((reported (make-hash-table :test 'equal)))
    (dolist (entry additions)
      (let* ((path (aref entry 0)) (prefix (concat path "/"))
             (i (ngit-index-find old prefix)) (start 0) slash conflict)
        (while (and (not conflict) (setq slash (ngit--byte-pos path ?/ start)))
          (let ((parent (substring path 0 slash)))
            (when (ngit-index-lookup old parent) (setq conflict parent)))
          (setq start (1+ slash)))
        (when (and (not conflict) (< i (length old))
                   (string-prefix-p prefix (aref (aref old i) 0)))
          (setq conflict (aref (aref old i) 0)))
        (when (and conflict (not (gethash conflict reported)))
          (puthash conflict t reported)
          (ngit-native-write-stderr
           (format "error: '%s' appears as both a file and as a directory\n" conflict)))))))

(defun ngit-worktree-replay-merge-stash (repo tree stash)
  "Restore the temporary stash after a rejected merge strategy."
  (when stash
    (ngit--reset-hard repo tree "HEAD")
    (let ((ngit-sparse--replaying t))
      (ngit--stash-apply repo (list stash) t t))))

(provide 'ngit-worktree-shape)
