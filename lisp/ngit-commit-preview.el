;;; ngit-commit-preview.el --- Commit dry-run status -*- lexical-binding: t; -*-

(require 'ngit-commit)

(declare-function ngit-editor-comment "ngit-editor" (repo))
(declare-function ngit-editor-path-commit "ngit-editor" (repo paths include thunk &optional dry-run))

(defun ngit--commit-reprefix-diff (data changes old-a new-a old-b new-b)
  "Rewrite only known file headers in DATA according to CHANGES.
OLD-A and OLD-B are the emitted source and destination prefixes;
NEW-A and NEW-B are their replacements.  Match quoted path labels from
each change so spaces inside filenames cannot be mistaken for separators."
  (let* ((newline (string-suffix-p "\n" data))
         (body (if newline (substring data 0 -1) data))
         (lines (split-string body "\n"))
         (hunk nil) (out nil))
    (dolist (line lines)
      (when (string-prefix-p "diff --git " line) (setq hunk nil))
      (when (string-prefix-p "@@" line) (setq hunk t))
      (unless hunk
        (dolist (change changes)
          (let* ((path (aref change 0))
                 (old-path (or (aref change 8) path))
                 (old-name (ngit-quote-path
                            (concat old-a "/" (ngit-diff--display old-path))))
                 (new-name (ngit-quote-path
                            (concat old-b "/" (ngit-diff--display path))))
                 (old-target (ngit-quote-path
                              (concat new-a "/" (ngit-diff--display old-path))))
                 (new-target (ngit-quote-path
                              (concat new-b "/" (ngit-diff--display path))))
                 (old-label (if (= (aref change 1) ?A) "/dev/null" old-name))
                 (new-label (if (= (aref change 1) ?D) "/dev/null" new-name))
                 (old-target-label (if (= (aref change 1) ?A) "/dev/null" old-target))
                 (new-target-label (if (= (aref change 1) ?D) "/dev/null" new-target)))
            (cond
             ((string-prefix-p (concat "diff --git " old-name " " new-name) line)
              (setq line (concat "diff --git " old-target " " new-target
                                 (substring line (+ 12 (length old-name) (length new-name))))))
             ((string-prefix-p (concat "--- " old-label) line)
              (setq line (concat "--- " old-target-label
                                 (substring line (+ 4 (length old-label))))))
             ((string-prefix-p (concat "+++ " new-label) line)
              (setq line (concat "+++ " new-target-label
                                 (substring line (+ 4 (length new-label))))))))))
      (push line out))
    (concat (mapconcat #'identity (nreverse out) "\n") (if newline "\n" ""))))

(defun ngit--commit-dry-status (repo all paths include only amend dry-untracked dry-verbose status-args)
  "Show the prospective commit status without changing REPO.
ALL stages tracked work-tree changes into an in-memory index.  PATHS and
INCLUDE use the existing partial-index selector in dry-run mode."
  (let* ((ngit--no-untracked-cache t)
         (ngit--dry-object-data (make-hash-table :test 'equal))
         (comment-prefix
          (when (and (equal (car status-args) "--long")
                     (ngit-config-bool repo "status.displaycommentprefix" nil))
            (require 'ngit-editor)
            (ngit-editor-comment repo)))
         (head (and amend (ngit-resolve-ref repo "HEAD")))
         (ngit--status-comparison-head-active amend)
         (ngit--status-comparison-head
          (and head (car (ngit-commit-parents repo head))))
         (ngit--status-initial-commit (or (null (ngit-resolve-ref repo "HEAD"))
                                          (and amend head (null ngit--status-comparison-head))))
         (ngit--status-amend-p amend)
         (rendered nil) (status-state nil) (rc 1)
         (render (lambda ()
                   (let ((ngit--out nil))
                     ;; Match run_status(): the preview is committable when it
                     ;; has staged changes or a fully resolved merge.
                     (setq status-state (ngit-status-collect repo)
                           rc (if (or (plist-get status-state :staged)
                                      (and (plist-get status-state :merging)
                                           (null (plist-get status-state :unmerged)))) 0 1))
                     (ngit-cmd-status repo status-args)
                     (setq rendered (apply #'concat (nreverse ngit--out)))
                     (when comment-prefix
                       (let* ((summary (and (> dry-verbose 1)
                                            (string-match
                                             "\n\\(?:no changes added to commit\\|No changes\\)"
                                             rendered)))
                              (body-end (if summary (1+ summary) (length rendered)))
                              (body (substring rendered 0 body-end))
                              (suffix (substring rendered body-end)))
                         (setq rendered
                               (concat
                                (mapconcat (lambda (line)
                                             (concat (cond ((string= line "") comment-prefix)
                                                           ((string-prefix-p "\t" line) comment-prefix)
                                                           (t (concat comment-prefix " "))) line))
                                           (split-string (substring body 0 -1) "\n") "\n")
                                "\n" suffix))))
                     (when (and (equal (car status-args) "--long")
                                (plist-get status-state :staged)
                                (equal (or dry-untracked (ngit-config-get repo "status.showuntrackedfiles")) "no"))
                       (setq rendered
                             (concat rendered
                                     (if comment-prefix (concat comment-prefix " ") "")
                                     "Untracked files not listed (use -u option to show untracked files)\n")))
                     (when (and (equal (car status-args) "--long")
                                (> dry-verbose 0) (plist-get status-state :staged))
                       ;; builtin/commit.c calls wt_longstatus_print_verbose
                       ;; after its long status rendering.
                       (let ((ngit--out nil))
                         (if amend
                             (let ((tree (and ngit--status-comparison-head
                                              (ngit--commit-tree-of
                                               repo ngit--status-comparison-head))))
                               (require 'ngit-diff)
                               (dolist (change (ngit-diff-tree-index repo tree))
                                 (let ((ngit-diff--textconv t))
                                   (ngit--emit-patch repo change 3))))
                           (ngit-cmd-diff repo '("--no-ext-diff" "--cached")))
                         (let ((patch (apply #'concat (nreverse ngit--out))))
                           (when (> dry-verbose 1)
                             (setq patch
                                   (ngit--commit-reprefix-diff
                                    patch (plist-get status-state :staged) "a" "c" "b" "i")))
                           (setq rendered
                                 (concat rendered
                                         (if (> dry-verbose 1)
                                             (concat (if comment-prefix (concat comment-prefix " ") "")
                                                     "Changes to be committed:\n")
                                           "")
                                         patch)))))
                     (when (and (equal (car status-args) "--long")
                                (> dry-verbose 1) (plist-get status-state :unstaged))
                       (let ((ngit--out nil))
                         (ngit-cmd-diff repo '("--no-ext-diff"))
                         (let ((patch (apply #'concat (nreverse ngit--out))))
                           (setq patch
                                 (ngit--commit-reprefix-diff
                                  patch (plist-get status-state :unstaged) "a" "i" "b" "w"))
                           (if (plist-get status-state :staged)
                               (setq rendered
                                     (concat rendered
                                             (if comment-prefix (concat comment-prefix " ") "")
                                             "--------------------------------------------------\n"
                                             (if comment-prefix (concat comment-prefix " ") "")
                                             "Changes not staged for commit:\n" patch))
                             (let ((summary (string-match
                                             "\n\\(?:# ?\\)?\\(?:no changes added to commit\\|No changes\\)"
                                             rendered)))
                               (if summary
                                   (setq rendered
                                         (concat (substring rendered 0 (1+ summary))
                                                 (if comment-prefix (concat comment-prefix " ") "")
                                                 "--------------------------------------------------\n"
                                                 (if comment-prefix (concat comment-prefix " ") "")
                                                 "Changes not staged for commit:\n" patch
                                                 (substring rendered (1+ summary))))
                                 (setq rendered
                                       (concat rendered
                                               (if comment-prefix (concat comment-prefix " ") "")
                                               "--------------------------------------------------\n"
                                               (if comment-prefix (concat comment-prefix " ") "")
                                               "Changes not staged for commit:\n" patch))))))))))))
    (if (or paths include only)
        (progn
          (require 'ngit-editor)
          ;; The path selector builds the partial preview index, as
          ;; prepare_index() does for dry_run_commit().
          (ngit-editor-path-commit repo paths include render t))
      (let* ((index (ngit-read-index repo))
               (preview (copy-sequence index))
               (entries (copy-sequence (aref index 0))))
          ;; Mirror prepare_index()/dry_run_commit(): install the prospective
          ;; index only for rendering, then restore the repository's index.
          (when all
            (let ((root (or (ngit-ct-root index) (ngit-ct-new))))
              (ngit-add-tracked repo index entries '("") root
                                (make-hash-table :test 'eql) #'ignore nil)
              (setq entries (vconcat (delq nil (append entries nil))))
              (unless (seq-some (lambda (e) (> (aref e 3) 0)) entries)
                (ngit-ct-update repo root entries))))
          (aset preview 0 entries)
          (aset preview 3 nil)
          (aset preview 9 (seq-filter (lambda (e) (> (aref e 3) 0)) (append entries nil)))
          (aset repo 6 preview)
        (unwind-protect (funcall render) (aset repo 6 index))))
    (let ((data rendered))
      (ngit--emit data)
      rc)))

(provide 'ngit-commit-preview)
