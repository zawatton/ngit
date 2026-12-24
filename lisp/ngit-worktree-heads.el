;;; ngit-worktree-heads.el --- HEADs of the other worktrees -*- lexical-binding: t; -*-

;;; Commentary:

;; revision.c handle_revision_pseudo_opt adds, for --all, the HEAD of every
;; other worktree (refs.c other_head_refs) unless --single-worktree came
;; first.  Loaded only for --all.

;;; Code:

(declare-function ngit--make-repo "ngit-store" (gitdir toplevel))
(declare-function ngit--read-file "ngit-store" (path))
(declare-function ngit-repo-commondir "ngit-store" (repo))
(declare-function ngit-repo-gitdir "ngit-store" (repo))
(declare-function ngit-resolve-ref "ngit-rev" (repo name &optional depth))
(declare-function ngit-commit "ngit-log" (hex))

(defun ngit-worktree-other-head-names (repo)
  "Return (NAME . HEX) for the HEADs of the other worktrees of REPO.
The main worktree comes first, then the linked ones by id.  Follows
refs.c other_head_refs: a worktree is skipped when it is the current one
or its HEAD does not resolve, and worktree.c get_linked_worktree skips an
administrative directory without a readable, non-empty gitdir file."
  (let* ((common (file-name-as-directory
                  (expand-file-name (ngit-repo-commondir repo))))
         (self (file-name-as-directory (expand-file-name (ngit-repo-gitdir repo))))
         (root (expand-file-name "worktrees" common))
         (dirs (list common))
         (out nil))
    (when (file-directory-p root)
      (dolist (id (directory-files root nil "\\`[^.]"))
        (let* ((dir (file-name-as-directory (expand-file-name id root)))
               (gitdir (expand-file-name "gitdir" dir)))
          (when (and (file-readable-p gitdir)
                     (> (length (ngit--read-file gitdir)) 0))
            (push dir dirs)))))
    (dolist (dir (nreverse dirs))
      (unless (string= dir self)
        (let ((hex (ngit-resolve-ref (ngit--make-repo dir nil) "HEAD")))
          (when hex
            (push (cons (if (string= dir common) "main-worktree/HEAD"
                          (concat "worktrees/"
                                  (file-name-nondirectory (directory-file-name dir))
                                  "/HEAD"))
                        hex)
                  out)))))
    (nreverse out)))

(defun ngit-worktree-other-heads (repo)
  "Return the HEAD object names of the worktrees of REPO other than its own."
  (mapcar #'cdr (ngit-worktree-other-head-names repo)))

(defun ngit-worktree-heads-add (repo flags pending)
  "Push the other worktrees' HEAD commits onto PENDING with FLAGS."
  (dolist (hex (ngit-worktree-other-heads repo))
    (push (cons (ngit-commit hex) flags) pending))
  pending)

(provide 'ngit-worktree-heads)

;;; ngit-worktree-heads.el ends here
