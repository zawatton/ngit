;;; ngit-submodule-format.el --- --submodule=log and =diff -*- lexical-binding: t; -*-

;;; Commentary:

;; The "Submodule PATH abc..def" forms of patch output (submodule.c).

;;; Code:

(require 'ngit-diff)
(require 'ngit-log)
(require 'ngit-diff-format)
(require 'ngit-submodule-common)

(declare-function string-remove-suffix "subr-x" (suffix string))

(defvar ngit--pp-color)
(defvar ngit--out)


(defun ngit-submodule-format--line (line &optional color)
  "Emit LINE with a line feed, in COLOR when colors are on."
  (if (not ngit--pp-color)
      (ngit--emit line "\n")
    ;; "\0S" tells the patch colorer to take the line as it is.
    (ngit--emit "\0S" (if color (concat (ngit-diff-slot color) line "\e[m") line) "\n")))

(defun ngit-submodule-format--directory (repo path)
  "Return (DIRECTORY . GITDIR-ONLY) of the submodule of REPO at PATH, or nil.
GITDIR-ONLY is nil for a work tree; else the empty work tree directory when
there is one, and t when there is none."
  (let ((worktree (expand-file-name (ngit-submodule-file-name path)
                                    (ngit-repo-toplevel repo))))
    (if (file-exists-p (expand-file-name ".git" worktree))
        (cons worktree nil)
      (let* ((module (ngit-submodule-by-path (ngit-submodule-modules repo) path))
             (directory (and module
                             (expand-file-name
                              (ngit-submodule-file-name
                               (concat "modules/" (plist-get module :name)))
                              (ngit-repo-gitdir repo)))))
        (and directory (file-directory-p directory)
             (cons directory (if (file-directory-p worktree) worktree t)))))))

(defun ngit-submodule-format--run (where args)
  "Run ngit with ARGS in the submodule found by `ngit-submodule-format--directory'."
  ;; Spawning flushes the output queue, which the caller may be building.
  (let ((ngit--out nil))
    (if (cdr where)
        (ngit-submodule-spawn (car where) (ngit-submodule-self-command args)
                              'capture '("GIT_DIR=." "GIT_WORK_TREE=."))
      (ngit-submodule-run (car where) args 'capture))))

(defun ngit-submodule-format--commit (sub bin)
  (and bin (ngit-object-exists-p sub bin)
       (equal (format "%s" (car (ngit-read-object sub bin))) "commit")))

(defun ngit-submodule-format-emit (repo format path old new flags reverse)
  "Show in FORMAT how the gitlink at PATH went from OLD to NEW in REPO.
OLD and NEW are binary ids, nil for an absent side.  FLAGS describe the
work tree and are not used when REVERSE is set."
  (let* ((dirty (and (not reverse) (listp flags) flags))
         (modified (memq 'modified dirty))
         (where (ngit-submodule-format--directory repo path))
         (sub (and where (ngit-with-other-repo
                           (if (cdr where)
                               (let ((process-environment
                                      (append (list (concat "GIT_DIR=" (car where))
                                                    (concat "GIT_WORK_TREE=" (car where)))
                                              process-environment)))
                                 (ngit-discover (car where)))
                             (ngit-discover (car where))))))
         (message (cond ((null old) "(new submodule)")
                        ((null new) "(submodule deleted)")))
         (left nil) (right nil) (forward nil) (backward nil))
    (when (memq 'untracked dirty)
      (ngit-submodule-format--line (concat "Submodule " path " contains untracked content")))
    (when modified
      (ngit-submodule-format--line (concat "Submodule " path " contains modified content")))
    (if (not sub)
        (unless message (setq message "(commits not present)"))
      (setq left (and (ngit-submodule-format--commit sub old) old)
            right (and (ngit-submodule-format--commit sub new) new))
      (if (or (and old (not left)) (and new (not right)))
          (setq message "(commits not present)")
        (when (and left right)
          (let* ((one (ngit-hex left))
                 (two (ngit-hex right))
                 (base (car (split-string
                             (cdr (ngit-submodule-format--run
                                   where (list "merge-base" "--all" one two)))
                             "\n" t))))
            (cond ((equal base one) (setq forward t))
                  ((equal base two) (setq backward t)))))))
    (unless (equal old new)
      (let ((from (ngit-submodule-format--abbrev (or sub repo) old))
            (to (ngit-submodule-format--abbrev (or sub repo) new)))
        (ngit-submodule-format--line
         (concat "Submodule " path " " from (if (or forward backward) ".." "...") to
                 (if message (concat " " message)
                   (concat (if backward " (rewind)" "") ":"))))))
    (cond
     ((equal format "log")
      (when (and left right (not (equal old new)))
        (ngit-submodule-format--log where (ngit-hex left) (ngit-hex right))))
     ((and (or left (not old)) (or right (not new)) sub)
      (ngit-submodule-format--diff where path left (and (not modified) (or right 'empty))
                                   reverse)))))

(defun ngit-submodule-format--abbrev (repo bin)
  (ngit--abbrev-bin repo bin))

(defun ngit-submodule-format--log (where one two)
  "List the commits between ONE and TWO of the submodule at WHERE."
  (let ((result (ngit-submodule-format--run
                 where (list "log" "--no-color" "--no-decorate"
                             "--left-right" "--first-parent" "--format=  %m %s"
                             (concat one "..." two) "--"))))
    (if (/= (car result) 0)
        (ngit-submodule-format--line "(revision walker failed)")
      (dolist (line (split-string (cdr result) "\n" t))
        (ngit-submodule-format--line line (if (string-prefix-p "  <" line) 'old 'new))))))

(defun ngit-submodule-format--diff (where path left right reverse)
  "Show the diff of the submodule at PATH from LEFT to RIGHT.
A nil LEFT is the empty tree; a nil RIGHT the work tree, and `empty' the
empty tree."
  (let* ((empty "4b825dc642cb6eb9a060e54bf8d69288fbee4904")
         (src (concat (or ngit-diff-format--src-prefix "a/") path "/"))
         (dst (concat (or ngit-diff-format--dst-prefix "b/") path "/"))
         (args (append
                (list "diff" "--submodule=diff"
                      (if ngit--pp-color "--color=always" "--color=never")
                      (concat "--src-prefix=" (if reverse dst src))
                      (concat "--dst-prefix=" (if reverse src dst))
                      (if left (ngit-hex left) empty))
                (cond ((eq right 'empty) (list empty))
                      (right (list (ngit-hex right))))
                (list "--")))
         ;; Git starts the diff in an existing work tree directory, also one
         ;; that was emptied: it then finds the superproject and fails.
         (result (if (stringp (cdr where))
                     (let ((ngit--out nil))
                       (ngit-submodule-run (cdr where) args 'capture))
                   (ngit-submodule-format--run where args))))
    (unless (equal (cdr result) "")
      (dolist (line (split-string (string-remove-suffix "\n" (cdr result)) "\n"))
        (ngit-submodule-format--line line)))
    (when (/= (car result) 0)
      (ngit-submodule-format--line "(diff failed)"))))

(provide 'ngit-submodule-format)
;;; ngit-submodule-format.el ends here
