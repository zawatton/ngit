;;; ngit-autostash.el --- Set local changes aside around merge and rebase -*- lexical-binding: t; -*-

;;; Commentary:

;; `merge --autostash' remembers its stash in the MERGE_AUTOSTASH ref and
;; rebase in rebase-merge/autostash.  The order is what keeps the user's
;; changes safe: the stash commit is written first, then the ref or file
;; that reaches it, and only then is the work tree cleaned.  The ref or
;; file goes away after the changes are back, or are stored in refs/stash.

;;; Code:

(require 'ngit-stash)

(declare-function ngit--reset-hard "ngit-reset" (repo tree rev))

(defconst ngit-autostash--safe
  "Your changes are safe in the stash.\nYou can run \"git stash pop\" or \"git stash drop\" at any time.\n")

(defun ngit-autostash-changes (repo)
  "Return unstaged and staged changes, ignoring submodules as git does here."
  (let ((ordinary (lambda (c) (and (/= (aref c 2) ngit-mode-gitlink)
                                   (/= (aref c 4) ngit-mode-gitlink)))))
    (list (seq-filter ordinary (ngit-wt-changes repo nil t))
          (seq-filter ordinary (ngit-diff-tree-index
                                repo (ngit--switch-tree repo (ngit-resolve-ref repo "HEAD")))))))

(defun ngit-autostash--commit (repo)
  "The `stash create' commit of the local changes, or nil if there are none."
  (let ((ngit--out nil))
    (catch 'ngit-stash-created
      (ngit--stash-push repo '("autostash") "stash create" t))
    (let ((text (string-trim (apply #'concat (nreverse ngit--out)))))
      (and (not (equal text "")) text))))

(defun ngit-autostash--clean (repo staged)
  "Reset to HEAD, given the STAGED changes.
Like git, refuse when that would write over a file only removed from the index."
  (let ((head (ngit-resolve-ref repo "HEAD")) kept)
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dolist (c staged)
      (when (and (= (aref c 4) 0) (ngit-wt-lstat (aref c 0)))
        (push (aref c 0) kept)))
    (when kept
      (ngit--die
       (concat "error: The following untracked working tree files would be overwritten by reset:\n%s"
               "Please move or remove them before you reset.\nAborting\nfatal: could not reset --hard")
       (mapconcat (lambda (p) (concat "\t" (decode-coding-string p 'utf-8) "\n"))
                  (sort kept #'string<) "")))
    (ngit--reset-hard repo (ngit--switch-tree repo head) "HEAD")
    (aset repo 6 nil)))

(defun ngit-autostash-create (repo &optional file)
  "Stash local changes and clean the work tree; return the stash commit or nil.
The commit is recorded in FILE, or in the MERGE_AUTOSTASH ref without one."
  (let ((changes (ngit-autostash-changes repo)) hex)
    (when (or (car changes) (cadr changes))
      (setq hex (ngit-autostash--commit repo)))
    (when hex
      (if file
          (progn (ngit-make-directory (file-name-directory file) t)
                 (ngit-write-file file (concat hex "\n")))
        ;; Never replace a stash that is still waiting.
        (when (ngit-resolve-ref repo "MERGE_AUTOSTASH")
          (ngit--die "fatal: update_ref failed for ref 'MERGE_AUTOSTASH': cannot lock ref 'MERGE_AUTOSTASH': reference already exists"))
        (ngit--write-ref repo "MERGE_AUTOSTASH" hex nil nil))
      (ngit--emit "Created autostash: " (ngit-abbrev repo hex) "\n")
      (ngit-autostash--clean repo (cadr changes)))
    hex))

(defun ngit-autostash--store (repo hex)
  "Add HEX to the stash list."
  (let ((log (ngit--stash-log-file repo)))
    (ngit-repo-make-directory repo (file-name-directory log))
    (unless (file-exists-p log)
      (ngit-write-file log "")
      (ngit-repo-adjust-shared-permissions repo log))
    (ngit--write-ref repo "refs/stash" hex (ngit-resolve-ref repo "refs/stash") "autostash" t)))

(defun ngit-autostash-apply (repo hex)
  "Restore the changes of HEX, keeping them in the stash list if that fails."
  (let ((ngit--out nil) (stderr (symbol-function 'ngit-native-write-stderr)) status)
    (unwind-protect
        (progn
          (fset 'ngit-native-write-stderr (lambda (&rest _) nil))
          ;; Whatever stops the apply, the changes must stay reachable.
          (setq status (condition-case nil (ngit--stash-apply repo (list hex nil hex) nil t)
                         ((error ngit-fatal) 1))))
      (fset 'ngit-native-write-stderr stderr))
    (if (equal status 0)
        (ngit-native-write-stderr "Applied autostash.\n")
      (ngit-autostash--store repo hex)
      (ngit-native-write-stderr
       (concat "Applying autostash resulted in conflicts.\n" ngit-autostash--safe)))))

(defun ngit-autostash-save (repo hex)
  "Move HEX to the stash list because its operation was abandoned."
  (ngit-autostash--store repo hex)
  (ngit-native-write-stderr
   (concat "Autostash exists; creating a new stash entry.\n" ngit-autostash--safe)))

(defun ngit-autostash-finish-merge (repo &optional save)
  "Apply the MERGE_AUTOSTASH stash, or only store it when SAVE is non-nil."
  (let ((hex (ngit-resolve-ref repo "MERGE_AUTOSTASH")))
    (when hex
      (if save (ngit-autostash-save repo hex) (ngit-autostash-apply repo hex))
      (ngit--delete-ref repo "MERGE_AUTOSTASH"))))

(defun ngit-autostash-finish-file (repo file &optional save)
  "Like `ngit-autostash-finish-merge' for the stash recorded in FILE."
  (when (file-exists-p file)
    (let ((hex (string-trim (ngit--read-file file))))
      (if save (ngit-autostash-save repo hex) (ngit-autostash-apply repo hex))
      (ngit-delete-file file))))

(provide 'ngit-autostash)

;;; ngit-autostash.el ends here
