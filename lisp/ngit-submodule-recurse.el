;;; ngit-submodule-recurse.el --- move submodules with the superproject -*- lexical-binding: t; -*-

;;; Commentary:

;; --recurse-submodules of checkout, switch, reset, restore and read-tree.
;; Every submodule is checked before the superproject is written
;; (`ngit-submodule-recurse-plan'), then removed ones go before the
;; superproject's writes and new or changed ones after them.

;;; Code:

(require 'cl-lib)
(require 'ngit-submodule-common)

(defvar ngit-mode-gitlink)

(declare-function ngit--die "ngit" (fmt &rest args))
(declare-function ngit--die-with "ngit" (status fmt &rest args))

(declare-function ngit-submodule-absorb "ngit-submodule" (repo modules path super))
(declare-function ngit-submodule-open "ngit-submodule" (directory))
(declare-function ngit-submodule-directory "ngit-submodule" (repo path))
(declare-function ngit-submodule--connect "ngit-submodule" (directory gitdir))

(defconst ngit-submodule-recurse--empty-tree "4b825dc642cb6eb9a060e54bf8d69288fbee4904")

(defun ngit-submodule-recurse--dir (repo path)
  (expand-file-name (ngit-submodule-file-name path) (ngit-repo-toplevel repo)))

(defun ngit-submodule-recurse--module (repo modules path)
  "Return the module of MODULES at PATH when it is active in REPO."
  (let ((module (ngit-submodule-by-path modules path)))
    (and module (ngit-submodule-active-p repo module path) module)))

(defun ngit-submodule-recurse--populated-p (repo path)
  (file-exists-p (expand-file-name ".git" (ngit-submodule-recurse--dir repo path))))

(defun ngit-submodule-recurse--gitdir (repo module)
  (expand-file-name (concat "modules/" (ngit-submodule-file-name (plist-get module :name)))
                    (ngit-repo-gitdir repo)))

(defun ngit-submodule-recurse--read-tree (repo path trees &rest flags)
  "Run read-tree with FLAGS and TREES in the submodule at PATH."
  (let ((prefix (concat (getenv "NGIT_SUPER_PREFIX")
                        (ngit-submodule-file-name path) "/"))
        ;; The child must see one value only.
        (process-environment
         (seq-remove (lambda (item) (string-prefix-p "NGIT_SUPER_PREFIX=" item))
                     process-environment)))
    (ngit-submodule-run
     (ngit-submodule-recurse--dir repo path)
     (append '("read-tree" "--recurse-submodules") flags trees) nil
     (list (concat "NGIT_SUPER_PREFIX=" prefix)))))

(defun ngit-submodule-recurse--holds-work-p (directory)
  "Whether DIRECTORY or a submodule in it has untracked or modified files."
  (require 'ngit-submodule)
  (let ((sub (ngit-submodule-open directory)))
    (if (not sub)
        (and (file-directory-p directory)
             (directory-files directory nil directory-files-no-dot-files-regexp)
             t)
      (let ((result (ngit-submodule-run directory
                                        '("status" "--porcelain" "--untracked-files=normal"
                                          "--ignore-submodules=none")
                                        'capture)))
        (or (not (equal (car result) 0))
            (> (length (cdr result)) 0)
            ;; Do not trust the status of nested ones to be complete.
            (seq-some (lambda (entry)
                        (and (= (aref entry 2) ngit-mode-gitlink)
                             (ngit-submodule-recurse--holds-work-p
                              (ngit-submodule-directory sub (aref entry 0)))))
                      (ngit-index-entries sub)))))))

(defun ngit-submodule-recurse--keep-work (repo modules moves style)
  "Refuse to replace with a file a submodule of MOVES that holds work.
Git removes the directory together with its untracked files."
  (dolist (move moves)
    (let ((path (car move)))
      (when (and (nth 3 move)
                 (ngit-submodule-recurse--module repo modules path)
                 (ngit-submodule-recurse--populated-p repo path)
                 (ngit-submodule-recurse--holds-work-p
                  (ngit-submodule-recurse--dir repo path)))
        (ngit-native-write-stderr
         (format "error: submodule '%s%s' has untracked or modified files; not replacing it with a file\n"
                 (or (getenv "NGIT_SUPER_PREFIX") "") (ngit-submodule-file-name path)))
        (ngit--die-with (if (eq style 'checkout) 1 128) "Aborting")))))

(defun ngit-submodule-recurse--check (repo path from new force)
  "Whether the submodule at PATH can move to NEW, saying why not.
Return t, nil or `dirty'."
  (let ((shown (ngit-submodule-file-name path)))
    (cond
     ((and (not force)
           (/= 0 (ngit-submodule-run (ngit-submodule-recurse--dir repo path)
                                     '("diff-index" "--quiet" "--cached" "HEAD"))))
      (ngit-native-write-stderr (format "error: submodule '%s' has dirty index\n" shown))
      'dirty)
     ;; As unpack-trees does: first HEAD to the recorded commit, then from
     ;; that commit to the new one.
     ((let ((target (or new ngit-submodule-recurse--empty-tree)))
        (cond
         (force (/= 0 (ngit-submodule-recurse--read-tree repo path (list target) "-n" "--reset")))
         ((equal from new)
          (/= 0 (ngit-submodule-recurse--read-tree repo path (list "HEAD" target) "-n" "-m")))
         (t (or (/= 0 (ngit-submodule-recurse--read-tree repo path (list "HEAD" from) "-n" "-m"))
                (/= 0 (ngit-submodule-recurse--read-tree repo path (list from target)
                                                         "-n" "-m"))))))
      (ngit-native-write-stderr (format "error: Submodule '%s' could not be updated.\n" shown))
      nil)
     (t t))))

(defun ngit-submodule-recurse-plan (repo old removed writes all force style &optional rev)
  "Check the gitlinks that a tree change touches and return the moves.
OLD is the index entry vector, REMOVED the paths that go away, WRITES the
new index entries.  ALL also moves submodules whose gitlink stays, FORCE
discards their local changes.  STYLE (`checkout', `reset', `read-tree' or
`path') selects the refusal message; `path' checks nothing."
  (let ((modules (ngit-submodule-modules repo old))
        (written (make-hash-table :test 'equal))
        (gone (make-hash-table :test 'equal))
        (moves nil) (bad nil) (dirty nil) (kept nil))
    (dolist (entry writes) (puthash (aref entry 0) entry written))
    ;; A path checkout removes last, so a .gitmodules it has just written
    ;; decides what still is a submodule.
    (let ((entry (and (eq style 'path) (gethash ".gitmodules" written))))
      (when entry
        (setq modules (ngit-submodule--blob-modules repo (aref entry 1) "WORKTREE" t))))
    (dolist (path removed) (puthash path t gone))
    (cl-loop for entry across old do
      (let ((path (aref entry 0)))
        (when (and (= (aref entry 2) ngit-mode-gitlink) (= (aref entry 3) 0))
          (let ((next (gethash path written))
                (from (ngit-hex (aref entry 1))))
            (cond
             ((and next (= (aref next 2) ngit-mode-gitlink))
              (push (list path t (ngit-hex (aref next 1)) nil from) moves))
             ;; Git does not move a submodule that a file takes over; it
             ;; only removes the directory.
             (next (push (list path t nil t from) moves))
             ((gethash path gone) (push (list path t nil nil from) moves))
             (all (push (list path t from nil from) moves)))))))
    (dolist (entry writes)
      (when (and (= (aref entry 2) ngit-mode-gitlink)
                 (let ((prior (ngit-index-lookup old (aref entry 0))))
                   (not (and prior (= (aref prior 2) ngit-mode-gitlink)))))
        (push (list (aref entry 0) nil (ngit-hex (aref entry 1))) moves)))
    (setq moves (sort moves (lambda (a b) (string< (car a) (car b)))))
    ;; A path checkout has no -f, so it is always protected.
    (when (or (not force) (eq style 'path))
      (ngit-submodule-recurse--keep-work repo modules moves style))
    (unless (eq style 'path)
      (dolist (move moves)
        (let ((path (car move)))
          (when (and (nth 1 move)
                     (or (null bad) (eq style 'checkout))
                     (ngit-submodule-recurse--module repo modules path)
                     (ngit-submodule-recurse--populated-p repo path))
            (let ((result (ngit-submodule-recurse--check
                           repo path (nth 4 move) (nth 2 move) force)))
              (cond
               ((eq result t))
               ;; reset --merge only complains about an unchanged gitlink.
               ((and all (eq style 'reset) (equal (nth 2 move) (nth 4 move)))
                (let ((shown (concat (getenv "NGIT_SUPER_PREFIX")
                                     (ngit-submodule-file-name path))))
                  (ngit-native-write-stderr
                   (format (concat "error: Submodule '%s' cannot checkout new HEAD.\n"
                                   "error: Entry '%s' not uptodate. Cannot merge.\n")
                           shown shown)))
                (setq kept (cons move kept)))
               (t
                ;; A dirty one is listed only when it would change, not
                ;; when it goes away.
                (when (and (eq result 'dirty) (nth 2 move))
                  (push path dirty))
                (push path bad))))))))
    (dolist (move kept) (setq moves (delq move moves)))
    (when bad
      (setq bad (nreverse bad))
      (pcase style
        ('checkout
         (when dirty
           (ngit-native-write-stderr
            (format "error: Your local changes to the following files would be overwritten by checkout:\n%sPlease commit your changes or stash them before you switch branches.\n"
                    (mapconcat (lambda (path)
                                 (concat "\t" (ngit-submodule-file-name path) "\n"))
                               (nreverse dirty) ""))))
         (ngit--die-with 1 "error: Cannot update submodule:\n%s\nAborting"
                         (mapconcat (lambda (path)
                                      (concat "\t" (ngit-submodule-file-name path) "\n"))
                                    bad "")))
        (_ (ngit-native-write-stderr
            (format "error: Submodule '%s%s' cannot checkout new HEAD.\n"
                    (or (getenv "NGIT_SUPER_PREFIX") "")
                    (ngit-submodule-file-name (car bad))))
           (when (member (car bad) dirty)
             (ngit-native-write-stderr
              (format "error: Entry '%s%s' not uptodate. Cannot merge.\n"
                      (or (getenv "NGIT_SUPER_PREFIX") "")
                      (ngit-submodule-file-name (car bad)))))
           (if (eq style 'reset)
               (ngit--die "fatal: Could not reset index file to revision '%s'." rev)
             (ngit--die-with 128 "")))))
    (vector repo moves modules force (eq style 'path))))

(defun ngit-submodule-recurse-remove (plan)
  "Remove the work trees of the submodules that PLAN takes away."
  (let ((repo (aref plan 0))
        (leaving nil))
    (dolist (move (aref plan 1))
      (let ((path (car move)))
        (when (and (not (nth 2 move))
                   (ngit-submodule-recurse--module repo (aref plan 2) path)
                   (ngit-submodule-recurse--populated-p repo path))
          (push move leaving))))
    (when leaving
      (require 'ngit-submodule)
      (setq leaving (nreverse leaving))
      ;; All git directories, nested ones too, are safe before any removal.
      (dolist (move leaving)
        (ngit-submodule-absorb repo (aref plan 2) (car move)
                               (getenv "NGIT_SUPER_PREFIX")))
      (dolist (move leaving)
        (let* ((path (car move))
               (module (ngit-submodule-recurse--module repo (aref plan 2) path))
               (directory (ngit-submodule-recurse--dir repo path)))
          (if (nth 3 move)
              (ngit-delete-directory directory t)
            (when (/= 0 (ngit-submodule-recurse--read-tree
                         repo path (list ngit-submodule-recurse--empty-tree) "-u" "--reset"))
              (ngit--die "fatal: Submodule '%s' could not be updated."
                         (ngit-submodule-file-name path)))
            (ngit-delete-file (expand-file-name ".git" directory))
            (when (null (directory-files directory nil directory-files-no-dot-files-regexp))
              (ngit-delete-directory directory))
            (ngit-submodule-spawn
             (ngit-repo-toplevel repo)
             (ngit-submodule-self-command
              (list "config" "--file"
                    (expand-file-name "config" (ngit-submodule-recurse--gitdir repo module))
                    "--unset" "core.worktree")))))))))

(defun ngit-submodule-recurse-update (plan)
  "Check out the new commits of PLAN in their submodules."
  (let* ((repo (aref plan 0)) (force (aref plan 3))
         ;; Read only for a move to a commit: after a removal there may be
         ;; no .gitmodules left, and Git does not fall back to HEAD then.
         (modules (and (seq-some (lambda (move) (nth 2 move)) (aref plan 1))
                       (ngit-submodule-modules repo)))
         (failed nil))
    (dolist (move (aref plan 1))
      (let* ((path (car move)) (new (nth 2 move))
             (module (and new (ngit-submodule-recurse--module repo modules path))))
        (when module
          (let* ((directory (ngit-submodule-recurse--dir repo path))
                 (present (ngit-submodule-recurse--populated-p repo path))
                 (gitdir (ngit-submodule-recurse--gitdir repo module)))
            ;; A submodule that was there but not populated is left alone,
            ;; unless changes are being discarded.
            (when (and (or present force (not (nth 1 move))) (or present (file-directory-p gitdir)))
              (unless present
                (make-directory directory t)
                (require 'ngit-submodule)
                (ngit-submodule--connect directory gitdir))
              ;; A gitlink that is new here starts from an empty index, so
              ;; files that are in the way are not overwritten.
              (unless (nth 1 move)
                (ngit-submodule-recurse--read-tree
                 repo path (list ngit-submodule-recurse--empty-tree) "-u" "--reset"))
              (if (/= 0 (cond
                         ((not (nth 1 move))
                          (if (and force (not (aref plan 4)))
                              (ngit-submodule-recurse--read-tree repo path (list new) "-u" "--reset")
                            (ngit-submodule-recurse--read-tree
                             repo path (list ngit-submodule-recurse--empty-tree new) "-u" "-m")))
                         ((or force (not present))
                          (ngit-submodule-recurse--read-tree repo path (list new) "-u" "--reset"))
                         (t (ngit-submodule-recurse--read-tree repo path (list (nth 4 move) new)
                                                              "-u" "-m"))))
                  (progn
                    (setq failed t)
                    (ngit-native-write-stderr
                     (format "error: Submodule '%s' could not be updated.\n"
                             (ngit-submodule-file-name path))))
                (ngit-submodule-run directory
                                    (list "update-ref" "--no-deref" "HEAD" new))))))))
    failed))

(provide 'ngit-submodule-recurse)
;;; ngit-submodule-recurse.el ends here
