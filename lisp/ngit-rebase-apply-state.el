;;; ngit-rebase-apply-state.el --- apply-backend rebase state -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit--cmd-format-patch-impl "ngit-format-patch" (repo args))
(declare-function ngit-rebase-whitespace-fix-tree "ngit-sequencer" (repo old-tree new-tree))
(defvar ngit--commit-table)
(declare-function ngit-rebase-command-hex "ngit-sequencer" (line))
(declare-function ngit-seq-sq-quote "ngit-sequencer" (string))
(declare-function ngit-seq-commit-object "ngit-sequencer" (repo hex))
(declare-function ngit-worktree-delete-directory "ngit-worktree-shape" (directory))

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

(defun ngit-rebase-apply-state--write (directory name data)
  (ngit-write-file (expand-file-name name directory) data))

(defun ngit-rebase-apply-state--read-if-present (path)
  (when (file-exists-p path) (ngit--read-file path)))

(defun ngit-rebase-apply-start (repo lines ref onto original opts)
  "Write the apply queue for LINES and hand it to the mail replay engine."
  (require 'ngit-patch-am)
  (let* ((gitdir (ngit-repo-gitdir repo))
         (dir (expand-file-name "rebase-apply" gitdir))
         (merge-dir (expand-file-name "rebase-merge" gitdir))
         (head (ngit-resolve-ref repo "HEAD"))
         (patch-options (ngit-rebase-apply-state--options
                         (plist-get opts :context) (plist-get opts :whitespace)
                         (plist-get opts :ignore-space)))
         (last (length lines))
         (number 0)
         (rerere (plist-get opts :rerere)))
    (ngit-make-directory dir t)
    (dolist (line lines)
      (setq number (1+ number))
      (ngit-rebase-apply-state--write
       dir (format "%04d" number)
       (concat (ngit-rebase-apply-state--mail repo (ngit-rebase-command-hex line))
               (unless (= number last) "\n"))))
    (dolist (entry
             `(("abort-safety" . ,(concat head "\n"))
               ("apply-opt" . ,(if patch-options
                                   (concat " " (mapconcat #'ngit-seq-sq-quote patch-options " ") "\n")
                                 ""))
               ("allow_rerere_autoupdate" . ,(and rerere (concat rerere "\n")))
               ("autostash" . ,(ngit-rebase-apply-state--read-if-present
                                 (expand-file-name "autostash" merge-dir)))
               ("gpg_sign_opt" . ,(ngit-rebase-apply-state--read-if-present
                                   (expand-file-name "gpg_sign_opt" merge-dir)))
               ("head-name" . ,(concat ref "\n"))
               ("keep" . "f\n")
               ("last" . ,(format "%d\n" last))
               ("messageid" . "f\n")
               ("next" . "1\n")
               ("onto" . ,(concat onto "\n"))
               ("orig-head" . ,(concat original "\n"))
               ("quiet" . ,(if (plist-get opts :quiet) "" "f\n"))
               ("quoted-cr" . "")
               ("rebasing" . "")
               ("rerere-autoupdate" . ,(cond ((equal rerere "--rerere-autoupdate") "t\n")
                                             ((equal rerere "--no-rerere-autoupdate") "f\n")))
               ("scissors" . "")
               ("sign" . ,(if (plist-get opts :signoff) "t\n" "f\n"))
               ("signoff" . ,(when (plist-get opts :signoff) "--signoff\n"))
               ("threeway" . "t\n")
               ("utf8" . "t\n")))
      (when (cdr entry)
        (ngit-rebase-apply-state--write dir (car entry) (cdr entry))))
    (ngit-worktree-delete-directory merge-dir)
    (condition-case err
        (ngit-am-rebase-run repo (plist-get opts :author-date) (plist-get opts :ignore-date)
                            (plist-get opts :quiet))
      (ngit-fatal
       (when (and (plist-get opts :verbose) (file-directory-p dir))
         (ngit-rebase-apply-state--write dir "verbose" ""))
       (signal (car err) (cdr err))))
    (ngit-rebase-finish repo ref onto original)))

(defun ngit-rebase-apply-state-author (commit)
  "Return the name, email and RFC date of COMMIT's author."
  (let* ((author (ngit--split-ident (ngit--c-author commit)))
         (identity (car author))
         (open (string-search " <" identity)))
    (vector (if open (substring identity 0 open) identity)
            (if open (substring identity (+ open 2) -1) "")
            (ngit-format-date (nth 1 author) (nth 2 author)))))

(provide 'ngit-rebase-apply-state)
