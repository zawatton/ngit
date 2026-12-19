;;; ngit-patch-am.el --- Mailbox application driver -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-patch)
;; am resolves, resets and merges through the sequencer; apply no longer
;; loads it for us.
(require 'ngit-sequencer)
(require 'ngit-mailinfo)

(declare-function ngit-diff-palette--fatal "ngit-diff-palette" (entry message))

(defun ngit-patch--am-dir (repo) (expand-file-name "rebase-apply" (ngit-repo-gitdir repo)))

(defun ngit-patch--am-write (repo name data)
  (ngit-write-file (expand-file-name name (ngit-patch--am-dir repo)) data))

(defun ngit-patch--am-state (repo mails)
  (let ((dir (ngit-patch--am-dir repo)) (n 0))
    (ngit-make-directory dir t)
    (dolist (mail mails)
      (setq n (1+ n))
      (ngit-patch--am-write repo (format "%04d" n) mail))
    (ngit-patch--am-write repo "next" "1\n")
    (ngit-patch--am-write repo "last" (format "%d\n" n))
    (ngit-patch--am-write repo "abort-safety" (concat (ngit-resolve-ref repo "HEAD") "\n"))
    (ngit--merge-write repo "ORIG_HEAD" (concat (ngit-resolve-ref repo "HEAD") "\n"))
    (dolist (pair '(("apply-opt" . "") ("applying" . "") ("keep" . "f\n")
                    ("messageid" . "f\n") ("quiet" . "f\n")
                    ("quoted-cr" . "") ("scissors" . "") ("sign" . "f\n")
                    ("threeway" . "f\n") ("utf8" . "t\n")))
      (ngit-patch--am-write repo (car pair) (cdr pair)))))

(defvar ngit-patch--am-no-verify nil)

(defun ngit-patch--am-no-verify-p (_repo)
  ngit-patch--am-no-verify)

(defun ngit-patch--am-mailinfo (repo mail)
  "Parse MAIL under REPO's mailinfo.* settings."
  (let ((cr nil) info)
    (dolist (entry (ngit-config-entries repo))
      (when (string= (car entry) "mailinfo.quotedcr")
        (unless (setq cr (cdr (assoc (cdr entry) '(("strip" . strip) ("nowarn" . nowarn)
                                                   ("warn" . warn)))))
          (require 'ngit-diff-palette)
          (ngit-diff-palette--fatal
           entry (format "error: bad action '%s' for 'mailinfo.quotedcr'" (cdr entry))))))
    (setq info (ngit-mailinfo mail (ngit-config-bool repo "mailinfo.scissors" nil) cr))
    (when (aref info 6)
      (ngit-native-write-stderr
       "warning: Patch sent with format=flowed; space at the end of lines might be lost.\n"))
    info))

(defun ngit-patch--am-message (info)
  "The commit message of mail INFO (parse_mail)."
  (ngit-stripspace (concat (or (aref info 2) "") "\n\n" (aref info 4))))

(defun ngit-patch--am-date-ident (info)
  "The author ident of mail INFO."
  (let* ((name (or (aref info 0) "")) (email (or (aref info 1) "")) (date (or (aref info 3) ""))
         (case-fold-search nil))
    (when (string= name "") (ngit--die "fatal: empty ident name (for <%s>) not allowed" email))
    (concat
     name " <" email "> "
     (cond
      ((string= date "") (ngit--now-date))
      ((string-match
        (concat "\\`\\(?:[A-Z][a-z][a-z], \\)?\\([0-9][0-9]?\\) \\([A-Z][a-z][a-z]\\) \\([0-9]\\{4\\}\\)"
                " \\([0-9][0-9]\\):\\([0-9][0-9]\\):\\([0-9][0-9]\\) \\([-+]\\)\\([0-9][0-9]\\)\\([0-9][0-9]\\)\\(?: [^0-9]*\\)?\\'")
        date)
       (let* ((n (lambda (i) (string-to-number (match-string i date))))
              (month (seq-position (append ngit--months nil) (match-string 2 date) #'string=))
              (tz (concat (match-string 7 date) (match-string 8 date) (match-string 9 date))))
         (if (null month) (ngit--die "fatal: invalid date format: %s" date)
           (concat (number-to-string
                    (- (+ (* 86400 (ngit--days-from-civil (funcall n 3) (1+ month) (funcall n 1)))
                          (* 3600 (funcall n 4)) (* 60 (funcall n 5)) (funcall n 6))
                       (* (if (string-prefix-p "-" tz) -1 1)
                          (+ (* 3600 (funcall n 8)) (* 60 (funcall n 9))))))
                   " " tz))))
      (t (ngit--parse-date date))))))

(defun ngit-patch--am-current (repo)
  (let* ((next (string-to-number (ngit--read-file (expand-file-name "next" (ngit-patch--am-dir repo)))))
         (last (string-to-number (ngit--read-file (expand-file-name "last" (ngit-patch--am-dir repo))))))
    (and (<= next last) (cons next (ngit--read-file (expand-file-name (format "%04d" next)
                                                                      (ngit-patch--am-dir repo)))))))

(defun ngit-patch--am-write-author-state (repo info)
  "Write the metadata of the current mail's INFO before invoking hooks."
  (let ((name (or (aref info 0) "")) (email (or (aref info 1) "")) (date (or (aref info 3) ""))
        (line (lambda (label value) (if value (concat label value "\n") ""))))
    (ngit-patch--am-write
     repo "author-script"
     (concat "GIT_AUTHOR_NAME=" (ngit-seq-sq-quote name)
             "\nGIT_AUTHOR_EMAIL=" (ngit-seq-sq-quote email)
             "\nGIT_AUTHOR_DATE=" (ngit-seq-sq-quote date) "\n"))
    (ngit-patch--am-write
     repo "info" (concat (funcall line "Author: " (aref info 0)) (funcall line "Email: " (aref info 1))
                         (funcall line "Subject: " (aref info 2)) (funcall line "Date: " (aref info 3))
                         "\n"))))

(defun ngit-patch--am-parent (repo)
  "Resolve HEAD freshly after pre-applypatch, as do_commit does."
  (aset repo 4 nil)
  (let* ((name "HEAD") (value (ngit-read-ref repo name)) (depth 0))
    (while (and value (string-prefix-p "ref: " value) (< depth 6))
      (setq name (substring value 5) value (ngit-read-ref repo name)
            depth (1+ depth)))
    (if (and value (ngit-hex-p value 40)) (downcase value)
      (ngit-native-write-stderr "applying to an empty history\n")
      ;; An absent symref target is unborn. A present, invalid ref cannot
      ;; be updated: retain am state and fail before writing any commit.
      (when value
        (ngit--die-with 128
                        "fatal: update_ref failed for ref 'HEAD': cannot lock ref 'HEAD': unable to resolve reference '%s': reference broken"
                        name))
      nil)))

(defun ngit-patch--am-run (repo)
  (let ((status 0) current)
    (while (and (= status 0) (setq current (ngit-patch--am-current repo)))
      (let* ((number (car current)) (info (ngit-patch--am-mailinfo repo (cdr current)))
             (message (ngit-patch--am-message info))
             (message-file (expand-file-name "final-commit" (ngit-patch--am-dir repo)))
             (subject (ngit-patch--subject message))
             (patch-data (aref info 5))
             committing)
        (ngit-patch--am-write repo "final-commit" message)
        (ngit-patch--am-write repo "msg" (aref info 4))
        (ngit-patch--am-write-author-state repo info)
        (ngit-patch--am-write repo "patch" patch-data)
        (when (string= patch-data "")
          (ngit--emit "Patch is empty.\n")
          (ngit--die-with
           128 (concat "hint: When you have resolved this problem, run \"git am --continue\".\n"
                       "hint: If you prefer to skip this patch, run \"git am --skip\" instead.\n"
                       "hint: To record the empty patch as an empty commit, run \"git am --allow-empty\".\n"
                       "hint: To restore the original branch and stop patching, run \"git am --abort\".\n"
                       "hint: Disable this message with \"git config advice.mergeConflict false\"")))
        (unless (ngit-patch--am-no-verify-p repo)
          (when (/= (ngit-hook-run repo "applypatch-msg"
                                   (list (ngit-hook-path-arg repo message-file))) 0)
            (ngit--die-with 1 ""))
          (setq message (ngit--read-file message-file)
                subject (ngit-patch--subject message)))
        (ngit--emit "Applying: " subject "\n")
        (condition-case err
            (let* ((patches (ngit-patch--parse patch-data))
                   (prepared (progn
                               (unless patches
                                 (ngit--die-with 128 "error: No valid patches in input (allow with \"--allow-empty\")"))
                               (ngit-patch--prepare repo patches nil nil t))))
                (ngit-patch--preflight-windows repo prepared t)
                (ngit-patch--write-worktree repo prepared)
              (ngit-patch--write-index repo prepared t)
              ;; When pre-applypatch runs, git-am keeps its in-memory index
              ;; across the hook.  A hook may change the index file, but
              ;; write_index_as_tree writes the already loaded index back.
              (let* ((index (ngit-read-index repo))
                     (root (or (ngit-ct-root index) (ngit-ct-new)))
                     (tree (ngit-ct-update repo root (aref index 0)))
                     (hook-ran (and (not (ngit-patch--am-no-verify-p repo))
                                    (ngit-hook-exists-p repo "pre-applypatch")))
                     (hook-status (if hook-ran
                                      (ngit-hook-run repo "pre-applypatch")
                                    0)))
                (if (/= hook-status 0)
                    (setq status 1)
                  (setq committing t)
                  (when hook-ran
                    (ngit-write-index repo index (aref index 0) root))
                  (let* ((head (ngit-patch--am-parent repo))
                         (author (ngit-patch--am-date-ident info)))
                    (let ((ngit-commit-replay-action "am"))
                      (ngit--finish-commit repo head (and head (list head)) tree message nil t nil
                                           (ngit-index-file repo) (ngit-ident repo "COMMITTER") author
                                           nil t nil t)))
                  (ngit-hook-run repo "post-applypatch")
                  (ngit-ref-delete-state repo "REBASE_HEAD")
                  (ngit-patch--am-write repo "abort-safety"
                                        (concat (ngit-resolve-ref repo "HEAD") "\n"))
                  (ngit-patch--am-write repo "next" (format "%d\n" (1+ number))))))
          (error
           (when (or committing (and (eq (car err) 'ngit-fatal)
                      (or (equal (cadr err) "fatal: ref updates aborted by hook")
                          (string-prefix-p "fatal: size_t overflow: " (cadr err)))))
             (signal (car err) (cdr err)))
           (setq status 128)
           (when (and (cdr err) (stringp (cadr err)) (not (equal (cadr err) "")))
             (ngit-native-write-stderr (concat (cadr err) "\n")))
           (ngit-patch--am-write repo "final-commit" message)
           (ngit--emit (format "Patch failed at %04d %s\n" number subject))
           (ngit-native-write-stderr
            (concat "hint: Use 'git am --show-current-patch=diff' to see the failed patch\n"
                    "hint: When you have resolved this problem, run \"git am --continue\".\n"
                    "hint: If you prefer to skip this patch, run \"git am --skip\" instead.\n"
                    "hint: To restore the original branch and stop patching, run \"git am --abort\".\n"
                    "hint: Disable this message with \"git config advice.mergeConflict false\"\n"))))))
    (when (and (= status 0) (not (ngit-patch--am-current repo)))
      (ngit--switch-delete-directory-tree (ngit-patch--am-dir repo)))
    status))

(defun ngit-patch--am-clear-branch-state (repo)
  "Clear branch state in the order used by git-am's clean_index."
  (ngit-commit-clear-merge-state repo)
  ;; remove_branch_state deletes AUTO_MERGE in both sequencer cleanup and
  ;; merge-state cleanup, even when the reference is already absent.
  (ngit-ref-delete-state repo "AUTO_MERGE"))

(defun ngit-patch--am-refresh-index (repo)
  "Refresh stat data before am's clean_index two-way reset."
  (let* ((index (ngit-read-index repo)) (entries (aref index 0))
         (checked (make-hash-table :test 'eql)))
    (ngit--reset-refresh repo index entries checked t)
    (ngit-write-index repo index entries (ngit-ct-root index) checked)))

(defun ngit-patch--am-reset-index (repo tree head-tree rev)
  "Refresh and reset for am, retaining clean_index's failure diagnostic."
  (ngit-patch--am-refresh-index repo)
  (condition-case err
      (ngit--reset-preserving repo tree head-tree rev nil)
    (ngit-fatal
     (let* ((message (cadr err))
            (tail (string-match
                   "\nfatal: Could not reset index file to revision '.*'\\.\\'" message)))
       (signal (car err)
               (cons (if tail (concat (substring message 0 tail)
                                     "\nfatal: failed to clean index") message)
                     (cddr err)))))))

(defun ngit-patch--am-control (repo control)
  (unless (file-directory-p (ngit-patch--am-dir repo))
    (ngit--die "fatal: Resolve operation not in progress, we are not resuming."))
  (cond
   ((string= control "--abort")
    (let* ((dir (ngit-patch--am-dir repo))
           (dirty (file-exists-p (expand-file-name "dirtyindex" dir)))
           (current (ngit-resolve-ref repo "HEAD"))
           (safety (string-trim-right
                    (ngit--read-file (expand-file-name "abort-safety" dir)))))
      (cond
       (dirty nil)
       ((not (equal current safety))
        (ngit-native-write-stderr
         (concat "warning: You seem to have moved HEAD since the last 'am' failure.\n"
                 "Not rewinding to ORIG_HEAD\n")))
       (t
        (let ((target (string-trim-right
                       (ngit--read-file (expand-file-name "ORIG_HEAD"
                                                         (ngit-repo-gitdir repo))))))
          ;; clean_index uses a two-way merge, preserving unrelated dirty
          ;; worktree paths whose index entries already match the target.
          (ngit-patch--am-reset-index repo (ngit-seq-tree repo target)
                                     (ngit-seq-tree repo current) target)
          (ngit-patch--am-clear-branch-state repo)
          (ngit-update-head repo target current (ngit-ident repo "COMMITTER")
                            "am --abort")))))
    (ngit--switch-delete-directory-tree (ngit-patch--am-dir repo)) 0)
   ((string= control "--skip")
    (let* ((cur (ngit-patch--am-current repo)) (head (ngit-resolve-ref repo "HEAD")))
      (ngit-patch--am-reset-index repo (ngit-seq-tree repo head)
                                 (ngit-seq-tree repo head) head)
      (ngit-patch--am-clear-branch-state repo)
      (ngit-ref-delete-state repo "REBASE_HEAD")
      ;; am_next refreshes abort-safety on skip as well as after a commit.
      (aset repo 4 nil)
      (ngit-patch--am-write repo "abort-safety" (concat (ngit-resolve-ref repo "HEAD") "\n"))
      (ngit-patch--am-write repo "next" (format "%d\n" (1+ (car cur))))
      (ngit-patch--am-run repo)))
   (t
    (ngit--commit-check-unmerged repo (ngit-index-entries repo))
    (let* ((cur (ngit-patch--am-current repo)) (info (ngit-patch--am-mailinfo repo (cdr cur)))
           (message (or (ngit--read-file
                         (expand-file-name "final-commit" (ngit-patch--am-dir repo)))
                        (ngit-patch--am-message info)))
           (index (ngit-read-index repo))
           (root (or (ngit-ct-root index) (ngit-ct-new)))
           (tree (ngit-ct-update repo root (aref index 0)))
           (head (ngit-resolve-ref repo "HEAD")))
      (ngit--emit "Applying: " (ngit-patch--subject message) "\n")
      (if (equal tree (ngit-seq-tree repo head))
          (progn
            (ngit--emit
             (concat "No changes - did you forget to use 'git add'?\n"
                     "If there is nothing left to stage, chances are that something else\n"
                     "already introduced the same changes; you might want to skip this patch.\n"))
            (ngit-native-write-stderr
             (concat "hint: When you have resolved this problem, run \"git am --continue\".\n"
                     "hint: If you prefer to skip this patch, run \"git am --skip\" instead.\n"
                     "hint: To restore the original branch and stop patching, run \"git am --abort\".\n"
                     "hint: Disable this message with \"git config advice.mergeConflict false\"\n"))
            128)
        (let ((ngit-commit-replay-action "am"))
          (unless (ngit-patch--am-no-verify-p repo)
            (when (/= (ngit-hook-run repo "pre-applypatch") 0)
              (ngit--die-with 1 "")))
          ;; do_commit resolves the parent after pre-applypatch, which may
          ;; move HEAD. Retain the index loaded before the hook, as Git does.
          (ngit-write-index repo index (aref index 0) root)
          (setq head (ngit-patch--am-parent repo))
          (ngit--finish-commit repo head (and head (list head)) tree message nil t nil (ngit-index-file repo)
                               (ngit-ident repo "COMMITTER") (ngit-patch--am-date-ident info)
                               nil t nil t))
        (ngit-hook-run repo "post-applypatch")
        (ngit-ref-delete-state repo "REBASE_HEAD")
        (ngit-patch--am-write repo "abort-safety" (concat (ngit-resolve-ref repo "HEAD") "\n"))
        (ngit-patch--am-write repo "next" (format "%d\n" (1+ (car cur))))
        (ngit-patch--am-run repo))))))

;;;###autoload
(defun ngit-cmd-am (repo args)
  (let ((ngit-patch--am-no-verify
         (and (seq-some (lambda (arg) (member arg '("-n" "--no-verify"))) args) t)))
    (setq args (seq-remove (lambda (arg) (member arg '("-n" "--no-verify"))) args))
  (if (and (= (length args) 1) (member (car args) '("--abort" "--continue" "--skip")))
      (ngit-patch--am-control repo (car args))
    (let* ((inputs (if args (mapcar (lambda (f) (ngit-patch--read-inputs (list f))) args)
                     (list (ngit-patch--read-inputs nil))))
           (mails (and (ngit-mailsplit-mail-p (car inputs))
                       (apply #'append (mapcar #'ngit-mailsplit inputs)))))
      (unless mails (ngit--die-with 128 "Patch format detection failed."))
      (when (file-directory-p (ngit-patch--am-dir repo))
        (ngit--die "fatal: previous rebase directory .git/rebase-apply still exists but mbox given."))
      (let* ((head (ngit-resolve-ref repo "HEAD"))
             (dirty (ngit-diff-tree-index repo (ngit-seq-tree repo head))))
        (ngit-ref-delete-state repo "REBASE_HEAD")
        (ngit-patch--am-state repo mails)
        (when dirty
          (ngit-patch--am-write repo "dirtyindex" "t\n")
          (ngit--die-with 128 "fatal: Dirty index: cannot apply patches (dirty: %s)"
                          (aref (car dirty) 0))))
      (ngit-patch--am-run repo)))))

(provide 'ngit-patch-am)

;;; ngit-patch-am.el ends here
