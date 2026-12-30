;;; ngit-rebase-apply-state.el --- apply-backend rebase state -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit--cmd-format-patch-impl "ngit-format-patch" (repo args))
(declare-function ngit-rebase-whitespace-fix-tree "ngit-sequencer" (repo old-tree new-tree))
(defvar ngit--commit-table)
(declare-function ngit-rebase-command-hex "ngit-sequencer" (line))
(declare-function ngit-seq-sq-quote "ngit-sequencer" (string))
(declare-function ngit-seq-commit-object "ngit-sequencer" (repo hex))
(declare-function ngit-worktree-delete-directory "ngit-worktree-shape" (directory))

(defun ngit-rebase-apply-state--tree-entries (repo tree prefix)
  (let (entries)
    (dolist (item (ngit-parse-tree (cdr (ngit-read-object repo tree))))
      (let* ((mode (car item))
             (name (if (string= prefix "") (cadr item)
                     (concat prefix "/" (cadr item))))
             (oid (nth 2 item)))
        (if (string= mode "40000")
            (setq entries
                  (nconc entries (ngit-rebase-apply-state--tree-entries repo oid name)))
          (let ((mode-number (string-to-number mode 8)))
            (push (ngit-make-entry
                   name oid mode-number
                   (concat (make-string 24 0) (ngit--be32-bytes mode-number)
                           (make-string 12 0)))
                  entries)))))
    entries))

(defun ngit-rebase-apply-state-commits (repo range)
  "Select non-merge commits in the order used by format-patch."
  (require 'ngit-describe)
  (let ((ngit--commit-table (make-hash-table :test 'equal)))
    (mapcar (lambda (commit) (ngit--c-hex commit))
            (ngit-inspect--walk repo (list "--topo-order" "--reverse" "--no-merges" range "--")))))

(defun ngit-rebase-apply-state--mail (repo hex)
  "Return the format-patch mail for HEX, using ngit's patch formatter."
  (require 'ngit-format-patch)
  (let ((ngit--out nil)
        (ngit--commit-table (make-hash-table :test 'equal)))
    (ngit--cmd-format-patch-impl repo (list "--stdout" "--keep-subject"
                                            "--full-index" "--no-renames" "-1" hex))
    (apply #'concat (reverse ngit--out))))

(defun ngit-rebase-apply-state--patch (mail)
  (let* ((start (string-match "^diff --git " mail))
         (end (and start (string-match "^-- \n" mail start))))
    (if start (substring mail start end) "")))

(defun ngit-rebase-apply-state--options (context whitespace ignore-space)
  (append (when context (list (format "-C%d" context)))
          (when whitespace (list (concat "--whitespace=" whitespace)))
          (when ignore-space '("--ignore-whitespace"))))

(defun ngit-rebase-apply-state-check (repo hex context whitespace ignore-space)
  "Check whether the patch for HEX applies directly to the current index."
  (require 'ngit-patch)
  (let ((ngit--out nil)
        (patch (ngit-rebase-apply-state--patch (ngit-rebase-apply-state--mail repo hex))))
    (condition-case nil
        (memq (ngit-cmd-apply
               repo (append (ngit-rebase-apply-state--options context whitespace ignore-space)
                            '("--check" "--index" "--quiet"))
               patch)
              '(nil 0))
      (ngit-fatal nil))))

(defun ngit-rebase-apply-state--write (directory name data)
  (ngit-write-file (expand-file-name name directory) data))

(defun ngit-rebase-apply-state--read-if-present (path)
  (when (file-exists-p path) (ngit--read-file path)))

(defun ngit-rebase-apply-state-install (repo current old-index context whitespace
                                            signoff number total ignore-space)
  "Replace sequencer state with Git's apply-backend state after CURRENT stops.
OLD-INDEX is the parsed index saved before the patch was applied."
  (let* ((gitdir (ngit-repo-gitdir repo))
         (merge-dir (expand-file-name "rebase-merge" gitdir))
         (apply-dir (expand-file-name "rebase-apply" gitdir))
         (done (or (ngit--read-file (expand-file-name "done" merge-dir)) ""))
         (todo (or (ngit--read-file (expand-file-name "git-rebase-todo" merge-dir)) ""))
         (head-name (or (ngit--read-file (expand-file-name "head-name" merge-dir)) ""))
         (onto (or (ngit--read-file (expand-file-name "onto" merge-dir)) ""))
         (orig-head (or (ngit--read-file (expand-file-name "orig-head" merge-dir)) ""))
         (head (or (ngit-resolve-ref repo "HEAD") ""))
         (lines (append (split-string done "\n" t) (split-string todo "\n" t)))
         (commits nil) (current-mail nil) (patches nil) (opts nil))
    (dolist (line lines)
      (when (string-prefix-p "pick " line)
        (let ((hex (ngit-seq-resolve repo (ngit-rebase-command-hex line))))
          (when hex (push hex commits)))))
    (setq commits (nreverse commits))
    (dolist (hex commits)
      (let ((mail (ngit-rebase-apply-state--mail repo hex)))
        (push mail patches)
        (when (equal hex current) (setq current-mail mail))))
    (setq patches (nreverse patches))
    (unless current-mail
      (setq current-mail (ngit-rebase-apply-state--mail repo current)))
    (setq opts (ngit-rebase-apply-state--options context whitespace ignore-space))
    (when (file-directory-p apply-dir)
      (ngit-worktree-delete-directory apply-dir))
    (ngit-seq-remove repo "MERGE_MSG")
    (ngit-make-directory apply-dir t)
    (let ((i 0))
      (dolist (mail patches)
        (setq i (1+ i))
        (ngit-rebase-apply-state--write
         apply-dir (format "%04d" i)
         (if (< i (length patches)) (concat mail "\n") mail))))
    (let* ((patch-text (ngit-rebase-apply-state--patch current-mail))
           (c (ngit-seq-commit-object repo current))
           (author (ngit--split-ident (ngit--c-author c)))
           (author-id (car author))
           (open (string-search " <" author-id))
           (name (if open (substring author-id 0 open) author-id))
           (email (if open (substring author-id (+ open 2) -1) ""))
           (author-script
            (concat "GIT_AUTHOR_NAME=" (ngit-seq-sq-quote name) "\n"
                    "GIT_AUTHOR_EMAIL=" (ngit-seq-sq-quote email) "\n"
                    "GIT_AUTHOR_DATE="
                    (ngit-seq-sq-quote (ngit-format-date (nth 1 author) (nth 2 author))) "\n"))
           (apply-opt (if opts
                          (concat " " (mapconcat #'ngit-seq-sq-quote opts " ") "\n")
                        "")))
      (let* ((parent-tree (ngit-seq-parent-tree repo current))
             (index-tree
              (cond ((member whitespace '("error" "error-all")) parent-tree)
                    (context (ngit-seq-tree repo current))
                    ((member whitespace '("fix" "strip"))
                     (ngit-rebase-whitespace-fix-tree
                      repo parent-tree (ngit-seq-tree repo current)))
                    (t (ngit-seq-tree repo current))))
             (changed (mapcar (lambda (change) (aref change 0))
                              (ngit-diff-trees repo (ngit-seq-parent-tree repo current)
                                               (ngit-seq-tree repo current))))
             (entries (vconcat
                       (sort (seq-filter (lambda (entry)
                                           (member (aref entry 0) changed))
                                         (ngit-rebase-apply-state--tree-entries
                                          repo index-tree ""))
                             #'ngit--entry-less)))
             (root (ngit-ct-new)))
        (ngit-ct-update repo root entries)
        (let ((index-template (copy-sequence old-index)))
          (aset index-template 8 nil)
          (aset index-template 9 nil)
          (let ((index-bytes
                 (ngit-index-bytes repo index-template entries
                                   (and (not (member whitespace '("error" "error-all")))
                                        root))))
      (dolist (pair
               (list (cons "abort-safety" (concat head "\n"))
                     (cons "allow_rerere_autoupdate"
                           (or (ngit-rebase-apply-state--read-if-present
                                (expand-file-name "allow_rerere_autoupdate" merge-dir))
                               (ngit-rebase-apply-state--read-if-present
                                (expand-file-name "allow_rerere_autoupdate" apply-dir)) ""))
                     (cons "apply-opt" apply-opt)
                     (cons "author-script" author-script)
                     (cons "final-commit"
                           (let ((message (ngit--c-message c)))
                             (if signoff
                                 (ngit-trailer-callers-signoff repo message)
                               message)))
                     (cons "head-name" head-name)
                     (cons "keep" "f\n")
                     (cons "last" (format "%d\n" (length commits)))
                     (cons "messageid" "f\n")
                     (cons "next" (format "%d\n" number))
                     (cons "onto" onto)
                     (cons "orig-head" orig-head)
                     (cons "original-commit" (concat current "\n"))
                     (cons "patch" patch-text)
                     (cons "patch-merge-index" (unless (string-empty-p patch-text) index-bytes))
                     (cons "quiet" "f\n")
                     (cons "quoted-cr" "")
                     (cons "rebasing" "")
                     (cons "rerere-autoupdate"
                           (if (equal (or (ngit-rebase-apply-state--read-if-present
                                           (expand-file-name "allow_rerere_autoupdate" merge-dir))
                                          (ngit-rebase-apply-state--read-if-present
                                           (expand-file-name "allow_rerere_autoupdate" apply-dir)))
                                      "--rerere-autoupdate\n")
                               "t\n" ""))
                     (cons "rewritten"
                           (let* ((completed
                                   (seq-remove (lambda (hex) (equal hex current))
                                               (delq nil
                                                     (mapcar
                                                      (lambda (line)
                                                        (when (string-prefix-p "pick " line)
                                                          (ngit-rebase-command-hex line)))
                                                      (split-string done "\n" t)))))
                                  (rewritten nil) (cursor head))
                             (dolist (_ completed)
                               (when cursor
                                 (push cursor rewritten)
                                 (let ((parents (ngit-commit-parents repo cursor)))
                                   (setq cursor (car parents)))))
                             (mapconcat (lambda (old)
                                          (concat old " " (or (pop rewritten) "") "\n"))
                                        completed "")))
                     (cons "scissors" "")
                     (cons "sign" (if signoff "t\n" "f\n"))
                     (cons "signoff" (if signoff "--signoff\n" ""))
                     (cons "threeway" "t\n")
                     (cons "utf8" "t\n")))
        (when (and (cdr pair)
                   (not (and (string-empty-p (cdr pair))
                             (member (car pair) '("rewritten" "signoff" "allow_rerere_autoupdate"
                                                  "rerere-autoupdate")))))
          (ngit-rebase-apply-state--write apply-dir (car pair) (cdr pair))))))))
    ;; The regular sequencer accessors resolve rebase-merge paths through the
    ;; apply state directory while an apply-backend rebase is stopped.
    (when (file-directory-p merge-dir)
      (ngit-worktree-delete-directory merge-dir))))

(provide 'ngit-rebase-apply-state)
