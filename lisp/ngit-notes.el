;;; ngit-notes.el --- commit notes lookup and display -*- lexical-binding: t; -*-

;;; Commentary:

;; Git's notes.c stores notes in fanout trees below refs/notes/*.
;; This module is loaded only when log/show actually need notes.

;;; Code:

(require 'ngit-store)
(require 'ngit-rev)

(defun ngit-notes-normalize-ref (ref)
  "Return Git notes.c's full ref name for CLI REF."
  (cond ((string-prefix-p "refs/" ref) ref)
        ((string-prefix-p "notes/" ref) (concat "refs/" ref))
        (t (concat "refs/notes/" ref))))

(defun ngit-notes--refs (repo refs)
  "Return selected note refs for REPO, honoring configured defaults.
Git's notes.c uses GIT_NOTES_DISPLAY_REF and notes.displayRef before
falling back to core.notesRef (or refs/notes/commits)."
  (let* ((single (getenv "GIT_NOTES_REF"))
         (environment (getenv "GIT_NOTES_DISPLAY_REF"))
         (configured (and environment (split-string environment "[ :]+" t)))
         (configured (or configured (ngit-config-get-all repo "notes.displayRef")))
         (core (ngit-config-get repo "core.notesRef"))
         (defaults (append (list (or single core "refs/notes/commits")) configured)))
    (delete-dups (or refs defaults))))

(defun ngit-notes-resolve-refs (repo refs &optional explicit)
  "Resolve REFS once in REPO and return ordered (REF . HEX) pairs.
When EXPLICIT is non-nil, invalid refs produce Git's notes.c warning."
  (let* ((selected (ngit-notes--refs repo refs))
         (base (or (getenv "GIT_NOTES_REF")
                   (ngit-config-get repo "core.notesRef")
                   "refs/notes/commits"))
         (resolved nil))
    (dolist (ref selected)
      (let ((hex (ngit-resolve-ref repo ref)))
        (if hex
            (push (cons ref hex) resolved)
          (when (or explicit (not (string= ref base)))
            (ngit-native-write-stderr
             (format "warning: notes ref %s is invalid\n" ref))))))
    (nreverse resolved)))

(defun ngit-notes--blob (repo tree path)
  "Find note blob for PATH (a commit object hex name) in TREE.
Git's notes-tree lookup descends two-digit fanout subtrees until the remaining name matches."
  (let ((node tree) (offset 0) found)
    (while (and (< offset (length path)) (not found))
      (let* ((entries (ngit-parse-tree (cdr (ngit-read-object repo node))))
             (whole (let ((key (substring path offset)))
                      (seq-find (lambda (e) (equal (cadr e) key)) entries))))
        (if whole
            (setq found whole offset (length path))
          (let* ((width (min 2 (- (length path) offset)))
                 (name (substring path offset (+ offset width)))
                 (entry (seq-find (lambda (e) (equal (cadr e) name)) entries)))
            (if (and entry (string= (car entry) "40000"))
                (setq node (nth 2 entry) offset (+ offset width))
              (setq offset (length path)))))))
    (and found (not (string= (car found) "40000")) (nth 2 found))))

(defun ngit-notes--for-ref (repo tip oid)
  "Return note text for OID under resolved ref TIP, or nil when absent."
  (when tip
    (let* ((commit (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex tip)))))
             (tree (ngit-header commit "tree"))
             (blob (and tree (ngit-notes--blob repo (ngit-unhex tree) oid))))
      (when blob
        (let ((object (ngit-read-object repo blob)))
          (and (eq (car object) 'blob) (cdr object)))))))

(defun ngit-notes-for-object (repo oid refs &optional formatted)
  "Return note text for OID from REFS in REPO.
REFS is nil for configured defaults or a list of explicit refs.  When
FORMATTED is non-nil, return Git's `format_note' indented Notes block,
including its leading newline and ref label."
  (let* ((pairs (if (and refs (consp (car refs))) refs
                  (ngit-notes-resolve-refs repo refs)))
         (answers nil))
    (dolist (pair pairs)
      (let ((note (ngit-notes--for-ref repo (cdr pair) oid)))
        (when note (push (cons (car pair) note) answers))))
    (when answers
      (setq answers (nreverse answers))
      (if (not formatted)
          (mapconcat
           (lambda (entry)
             (let ((text (string-remove-suffix "\n" (cdr entry))))
               (if (string= text "") ""
                 (mapconcat (lambda (line) (concat line "\n"))
                            (split-string text "\n" nil) ""))))
           answers "")
        (mapconcat
         (lambda (entry)
           (let* ((text (string-remove-suffix "\n" (cdr entry)))
                  (lines (and (not (string= text "")) (split-string text "\n" nil)))
                  (ref (car entry))
                  (label (if (string-prefix-p "refs/" ref)
                             (substring ref 5) ref))
                  (label (if (string-prefix-p "notes/" label)
                             (substring label 6) label)))
             (concat "\n" (if (string= ref "refs/notes/commits")
                                "Notes:\n" (format "Notes (%s):\n" label))
                     (mapconcat (lambda (line) (concat "    " line "\n")) lines ""))))
         answers "")))))

(provide 'ngit-notes)

;;; ngit-notes.el ends here
