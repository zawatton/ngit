;;; ngit-log-notes.el --- Git log notes ref selection -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded only for notes options or when a history command may display notes.

;;; Code:

(declare-function ngit-config-get "ngit-config" (repo key))
(declare-function ngit-config-get-all "ngit-config" (repo key))
(declare-function ngit-list-refs "ngit-log" (repo prefix))
(declare-function ngit-resolve-ref "ngit-rev" (repo ref))
(declare-function ngit--glob-special-p "ngit-log" (string index))
(declare-function ngit--ref-glob-match "ngit-log" (pattern ref))
(declare-function ngit-native-write-stderr "ngit-native" (string))

(defun ngit-log-notes-default-refs (repo)
  "Return Git's base and additional configured notes display refs."
  (append (list (or (getenv "GIT_NOTES_REF")
                    (ngit-config-get repo "core.notesRef")
                    "refs/notes/commits"))
          (or (and (getenv "GIT_NOTES_DISPLAY_REF")
                   (split-string (getenv "GIT_NOTES_DISPLAY_REF") "[ :]+" t))
              (ngit-config-get-all repo "notes.displayRef"))))

(defun ngit-log-notes-resolve-refs (repo requested)
  "Resolve REQUESTED note refs for REPO as notes.c does.
Expand display-ref globs and warn for invalid refs except the default."
  (let ((refs nil) (base nil) (active nil))
    (dolist (ref (or requested (ngit-log-notes-default-refs repo)))
      (if (ngit--glob-special-p ref 0)
          (dolist (entry (ngit-list-refs repo "refs/notes/"))
            (when (ngit--ref-glob-match ref (car entry))
              (push (car entry) refs)))
        (push ref refs)))
    (dolist (ref (nreverse refs))
      (if (ngit-resolve-ref repo ref)
          (push ref active)
        (unless base
          (setq base (or (getenv "GIT_NOTES_REF")
                         (ngit-config-get repo "core.notesRef")
                         "refs/notes/commits")))
        (unless (string= ref base)
          (ngit-native-write-stderr
           (format "warning: notes ref %s is invalid\n" ref)))))
    (nreverse active)))

(provide 'ngit-log-notes)
;;; ngit-log-notes.el ends here
