;;; ngit-submodule-walk.el --- recurse into submodules -*- lexical-binding: t; -*-

;;; Commentary:

;; --recurse-submodules of ls-files and grep.  Only active submodules that
;; have a repository are entered.

;;; Code:

(require 'ngit-submodule-common)
(require 'ngit-store)

(declare-function ngit-peel "ngit-rev" (repo hex type))

(defun ngit-submodule-walk-open (repo path)
  "Return the repository of the active submodule at PATH of REPO, or nil."
  (let ((module (and (not (equal (file-name-as-directory (ngit-repo-toplevel repo))
                                 (file-name-as-directory (ngit-repo-gitdir repo))))
                     ;; Nothing is entered below a submodule without work tree.
                     (ngit-submodule-by-path (ngit-submodule-modules repo) path))))
    (when (and module (ngit-submodule-active-p repo module path))
      (let* ((worktree (expand-file-name (ngit-submodule-file-name path)
                                         (ngit-repo-toplevel repo)))
             (gitdir (expand-file-name
                      (ngit-submodule-file-name
                       (concat "modules/" (plist-get module :name)))
                      (ngit-repo-gitdir repo))))
        (cond
         ;; A link in the path of a submodule is never followed.
         ((file-symlink-p worktree) nil)
         ((file-exists-p (expand-file-name ".git" worktree))
          (ngit-with-other-repo (ngit-discover worktree)))
         ((file-directory-p gitdir)
          (ngit-with-other-repo
            (let ((process-environment
                   (append (list (concat "GIT_DIR=" gitdir)
                                 (concat "GIT_WORK_TREE=" gitdir))
                           process-environment)))
              (ngit-discover gitdir)))))))))

(defun ngit-submodule-walk--absent-p (repo path)
  "Whether the submodule at PATH is active and has no repository."
  (let ((module (ngit-submodule-by-path (ngit-submodule-modules repo) path)))
    (and module (ngit-submodule-active-p repo module path)
         (not (file-exists-p
               (expand-file-name ".git" (expand-file-name
                                         (ngit-submodule-file-name path)
                                         (ngit-repo-toplevel repo)))))
         (not (file-directory-p
               (expand-file-name (ngit-submodule-file-name
                                  (concat "modules/" (plist-get module :name)))
                                 (ngit-repo-gitdir repo))))
         (not (equal (file-name-as-directory (ngit-repo-toplevel repo))
                     (file-name-as-directory (ngit-repo-gitdir repo)))))))

(defun ngit-submodule-walk-index (repo path prefix)
  "Return the index entries below the submodule at PATH of REPO.
Each is (NAME ENTRY SUB-REPO); NAME starts with PREFIX, the name of the
submodule.  Return `skip' when the submodule is not entered."
  (let ((sub (ngit-submodule-walk-open repo path)))
    (if (not sub)
        ;; Git lists nothing for an active submodule that was never cloned.
        (and (not (ngit-submodule-walk--absent-p repo path)) 'skip)
      (let ((entries (aref (ngit-read-index sub) 0)) (out nil))
        (dotimes (i (length entries))
          (let* ((entry (aref entries i))
                 (name (concat prefix "/" (aref entry 0)))
                 (inner (if (= (aref entry 2) #o160000)
                            (ngit-submodule-walk-index sub (aref entry 0) name)
                          'skip)))
            (if (eq inner 'skip)
                (push (list name entry sub) out)
              (setq out (nconc (reverse inner) out)))))
        (nreverse out)))))

(defun ngit-submodule-walk-file (sub entry)
  "Return the content of the tracked file of ENTRY in the work tree of SUB."
  (let* ((file (expand-file-name (ngit-submodule-file-name (aref entry 0))
                                 (ngit-repo-toplevel sub)))
         (attributes (file-attributes file)))
    (when (and attributes (null (car attributes)))
      (ngit--read-file file))))

(defun ngit-submodule-walk-tree (repo path name commit tree-files)
  "List the files of COMMIT of the submodule at PATH of REPO.
TREE-FILES is called with the sub repository, the binary tree id and the
NAME prefix; its result is returned with the sub repository."
  (let ((sub (ngit-submodule-walk-open repo path)))
    (when (and sub (ngit-object-exists-p sub commit))
      (funcall tree-files sub
               (ngit-unhex (ngit-peel sub (ngit-hex commit) 'tree))
               (concat name "/")))))

(provide 'ngit-submodule-walk)
;;; ngit-submodule-walk.el ends here
