;;; ngit-sequencer.el --- Commit replay and the merge rebase backend -*- lexical-binding: t; -*-

;;; Commentary:

;; State files follow Git 2.47's sequencer.c.  Replay shares the tree merge
;; engine with merge; command state never becomes a second source of refs.

;;; Code:

(defvar ngit-sign--rebase-line nil)
(defvar ngit-sign--hint-emitted nil)

(declare-function ngit-autostash-finish-file "ngit-autostash" (repo file &optional save))
(declare-function ngit--stash-refresh "ngit-stash" (repo &optional module-paths saving))
(declare-function ngit-cmd-am "ngit-patch-am" (repo args))
(defvar ngit-am-allow-rebase)
(autoload 'ngit-editor-comment "ngit-editor")
(autoload 'ngit-notes-copy-rewritten "ngit-notes-command")
(autoload 'ngit--upstream "ngit-status")
(autoload 'ngit-editor-comment "ngit-editor")

(require 'ngit-merge)
(require 'ngit-editor)
(autoload 'ngit--merge-file "ngit-merge")
(unless (fboundp 'ngit--merge-file)
  (defun ngit--merge-file (repo name)
    "Return NAME below REPO's Git directory when merge support is not loaded."
    (expand-file-name name (ngit-repo-gitdir repo))))
(eval-when-compile (require 'cl-lib))

(declare-function ngit-cli--usage-text "ngit-cli-usage" (command))
(declare-function ngit-history-replay-object-error "ngit-history-diagnostics"
                  (repo action object))
(declare-function ngit-rev-try-merge-base "ngit-log" (repo name))
(declare-function ngit-merge-base--fork-point "ngit-merge-base" (repo refname derived))

(defun ngit-rebase-action ()
  (or (getenv "GIT_REFLOG_ACTION") "rebase"))

(defun ngit-rebase-default-upstream (repo)
  "Return the current branch upstream, or `missing' when none is configured."
  (let* ((head (ngit-read-ref repo "HEAD"))
         (ref (and (stringp head) (string-prefix-p "ref: refs/heads/" head)
                   (substring head (length "ref: "))))
         (branch (and ref (substring ref (length "refs/heads/")))))
    (if branch (or (ngit--upstream repo branch) 'missing) 'missing)))

(defun ngit-rebase-no-tracking (branch)
  "Write Git's no-tracking-information message for BRANCH."
  (ngit--emit
   (concat "There is no tracking information for the current branch.\n"
           "Please specify which branch you want to rebase against.\n"
           "See git-rebase(1) for details.\n\n"
           "    git rebase '<branch>'\n\n"
           "If you wish to set tracking information for this branch you can do so with:\n\n"
           "    git branch --set-upstream-to=<remote>/<branch> " branch "\n\n")))

(defconst ngit-rebase-backend-rules
  '((interactive "fatal: interactive rebase requires the merge backend")
    (keep-empty "fatal: --keep-empty requires the merge backend")
    (no-keep-empty "fatal: --no-keep-empty requires the merge backend")
    (empty "fatal: --empty requires the merge backend")
    (no-reapply "fatal: --no-reapply-cherry-picks requires the merge backend")
    (reapply "fatal: --reapply-cherry-picks requires the merge backend")
    (exec "fatal: --exec requires the merge backend")
    (strategy "fatal: --strategy requires the merge backend")
    (strategy-option "fatal: --strategy requires the merge backend")
    (root "fatal: --root without --onto requires the merge backend")
    (rebase-merges-config "fatal: apply options are incompatible with rebase.rebaseMerges.  Consider adding --no-rebase-merges")
    (update-refs-config "fatal: apply options are incompatible with rebase.updateRefs.  Consider adding --no-update-refs")
    (update-refs-option "fatal: --update-refs requires the merge backend")
    (rebase-merges "fatal: --rebase-merges requires the merge backend")
    (autosquash-option "fatal: --autosquash requires the merge backend")
    (reschedule "fatal: --reschedule-failed-exec requires --exec or --interactive")
    (ignore-date "fatal: --ignore-date requires the merge backend")
    (ignore-whitespace "fatal: --ignore-whitespace requires the merge backend"))
  "Merge-backend features, in Git's incompatible-option diagnostic order.")

(defun ngit-rebase-sign-key (value)
  "Return the key named by VALUE, the saved form of -S[KEY]."
  (let ((key (string-remove-prefix "-S" (or value ""))))
    (unless (equal key "") key)))

(defun ngit-seq-sign-args (opts)
  "Return the commit options for the signing choice in OPTS."
  (pcase (plist-get opts :sign-option)
    ('yes (list (concat "-S" (plist-get opts :sign-key))))
    ('no (list "--no-gpg-sign"))))

(defun ngit-rebase-sign-args (repo)
  "Return the commit options for the signing choice saved in REPO's rebase."
  (list (or (ngit-rebase-value repo "gpg_sign_opt") "--no-gpg-sign")))

(defun ngit-rebase-choose-backend (current wanted)
  "Return backend WANTED unless the options read so far chose CURRENT."
  (when (and current (not (eq current wanted)))
    (ngit--die-with 128 "fatal: apply options and merge options cannot be used together"))
  wanted)

(defun ngit-rebase-imply-merge (current option)
  "Return the merge backend for OPTION unless CURRENT is the apply backend."
  (when (eq current 'apply)
    (ngit--die-with 128 "fatal: %s requires the merge backend" option))
  'merge)

(defun ngit-rebase-check-backend (apply-backend apply-explicit apply-requested active)
  "Apply the backend rules in ACTIVE to the selected backend."
  (when apply-backend
    (let ((rule (seq-find (lambda (row) (cdr (assq (car row) active)))
                          ngit-rebase-backend-rules)))
      (when rule
        (if apply-explicit
            (ngit--die-with
             128 "%s"
             (if (or (eq (car rule) 'interactive)
                     (and (not apply-requested)
                          (memq (car rule) '(empty keep-empty no-keep-empty reapply no-reapply
                                               exec strategy strategy-option root))))
                 "fatal: apply options and merge options cannot be used together"
               (cadr rule)))
          'merge)))))

(defun ngit-seq-read (repo name)
  (let ((path (ngit--merge-file repo name)))
    (and (file-exists-p path) (ngit--read-file path))))

(defun ngit-seq-value (repo name)
  (let ((value (ngit-seq-read repo name)))
    (and value (string-trim-right value))))

(autoload 'ngit-worktree-delete-directory "ngit-worktree-shape")

(defun ngit-seq-remove (repo name)
  (if (member name '("AUTO_MERGE" "CHERRY_PICK_HEAD" "REVERT_HEAD" "REBASE_HEAD"))
      (ngit-ref-delete-state repo name)
    (let ((path (ngit--merge-file repo name)))
    (when (file-exists-p path)
      (if (file-directory-p path) (ngit-worktree-delete-directory path)
        (ngit-delete-file path))))))

(defun ngit-seq-clear (repo)
  (ngit-commit-clear-merge-state repo))

(defun ngit-seq-commit-object (repo hex)
  (ngit-parse-commit-object repo (ngit-commit hex)))

(defun ngit-seq-resolve (repo name &optional diagnostic)
  (let ((hex (ngit-rev-try repo name)))
    (or (and hex (ngit-rev-lookup-commit repo hex))
        (ngit--die (or diagnostic "fatal: bad revision '%s'") name))))

(defun ngit-seq-tree (repo hex)
  (and hex (ngit--commit-tree-of repo hex)))

(defun ngit-seq-local-boundary (repo start boundary)
  "Whether every ancestry path from START reaches BOUNDARY within 256 nodes."
  (let ((stack (list start)) (seen (make-hash-table :test 'eq))
        (count 0) (closed t))
    (while (and stack closed)
      (let ((c (pop stack)))
        (unless (or (eq c boundary) (gethash c seen))
          (puthash c t seen)
          (setq count (1+ count))
          (ngit-parse-commit-object repo c)
          (if (or (> count 256) (null (ngit--c-parents c)))
              (setq closed nil)
            (setq stack (append (ngit--c-parents c) stack))))))
    closed))

(defun ngit-seq--range-arg-p (rev)
  "Whether REV is not a single commit: a range, ^X, X^!, X^@ or X^-N."
  (or (string-search ".." rev) (string-prefix-p "^" rev)
      (string-suffix-p "^!" rev) (string-suffix-p "^@" rev)
      (string-search "^-" rev)))

(defun ngit-seq-commits (repo revisions revert &optional action)
  "Resolve REVISIONS, walking ranges once in replay order."
  (let ((pending nil) (range nil) (out nil) (empty-range nil) bad-object
        (ngit--rv-repo repo) (ngit--commit-table (make-hash-table :test 'equal)))
    (dolist (rev revisions)
      (if (ngit-seq--range-arg-p rev)
          (let ((next (ngit--handle-revision repo rev 0 pending)))
            (setq range t)
            (when (eq next 'not-a-rev) (ngit--die "fatal: bad revision '%s'" rev))
            (setq pending next))
        (let ((hex (ngit-rev-try repo rev)))
          (unless hex (ngit--die "fatal: bad revision '%s'" rev))
          (unless (ngit-object-exists-p repo (ngit-unhex hex))
            (ngit--die "fatal: bad object %s" rev))
          (let ((commit (ngit-rev-lookup-commit repo hex t)))
            (if commit
                (push (cons (ngit-commit commit) 0) pending)
              (unless bad-object (setq bad-object (cons rev hex))))))))
    (when bad-object
      (require 'ngit-history-diagnostics)
      (ngit-history-replay-object-error repo action bad-object))
    (when (and range (null (cdr revisions)) (= (length pending) 2)
               (string-search ".." (car revisions)) (not (string-search "..." (car revisions))))
      (let ((a (car (cadr pending))) (b (car (car pending))))
        (cond
         ((ngit-seq-local-boundary repo b a)
          ;; These commit vectors are private to this walk.  No path can
          ;; escape below A, so the excluded boundary need not load older
          ;; ancestors just because their dates are newer than the tips.
          (ngit-parse-commit-object repo a)
          (aset a 2 nil))
         ((ngit-seq-local-boundary repo a b) (setq empty-range t)))))
    (if empty-range nil
     (if (not range)
        ;; A commit named twice is picked once.
        (delete-dups (mapcar (lambda (p) (ngit--c-hex (car p))) (nreverse pending)))
      (let ((ngit--rv-commits nil) (ngit--rv-limited nil) (ngit--rv-first-parent nil)
            (ngit--rv-paths nil) (ngit--rv-topo t) (ngit--rv-max-age nil)
            (ngit--rv-min-age nil) (ngit--rv-max-parents -1) (ngit--rv-min-parents 0)
            (ngit--rv-max-count -1) (ngit--rv-skip 0) (ngit--rv-grep nil)
            (ngit--rv-no-walk nil) (ngit--rv-reverse nil) (ngit--rv-rewrite-parents nil)
            (ngit--rv-simplify-history nil) (ngit--rv-dense t) c)
        (ngit-walk-prepare repo (if (equal action "replay") (nreverse pending) pending))
        (while (setq c (ngit-walk-next)) (push (ngit--c-hex c) out)))
      (if revert (nreverse out) out)))))

(defun ngit-seq-parent-tree (repo hex)
  "The tree of the first parent of HEX; the empty tree when it has none."
  (let ((parent (car (ngit-commit-parents repo hex))))
    (if parent (ngit-seq-tree repo parent) (ngit-unhex ngit-hash-empty-tree))))

(defun ngit-rebase-onto-root-p (repo head)
  "Non-nil when HEAD is the stand-in commit a `rebase --root' starts from."
  (equal head (ngit-rebase-value repo "squash-onto")))

(defun ngit-rebase-in-place-p (repo hex head)
  "Non-nil when picking HEX on HEAD only needs HEAD to move."
  (let ((parent (car (ngit-commit-parents repo hex))))
    (if parent (equal head parent) (ngit-rebase-onto-root-p repo head))))

(defun ngit-seq-todo (repo commits action &optional full)
  (mapconcat (lambda (hex)
               (concat (if (equal action "revert") "revert" "pick") " "
                       (if full hex (ngit-abbrev repo hex)) " "
                       (ngit--subject-of repo hex) "\n")) commits ""))

(defun ngit-seq-parse-todo (repo text)
  (let ((out nil))
    (dolist (line (split-string (or text "") "\n" t))
      (unless (or (string-prefix-p "#" line) (string-prefix-p "exec " line)
                  (equal line "noop"))
        (let ((words (split-string line " " t)))
          (when (cadr words) (push (ngit-seq-resolve repo (cadr words)) out)))))
    (nreverse out)))

(defun ngit-seq-hint (repo message advice)
  (when (ngit-config-bool repo (concat "advice." advice) t)
    (dolist (line (split-string message "\n"))
      (ngit-native-write-stderr (concat "hint: " line "\n")))
    (ngit-native-write-stderr
     (concat "hint: Disable this message with \"git config advice." advice " false\"\n"))))

(defun ngit-seq-conflict-hint (repo action no-commit rebase &optional empty-patch)
  (ngit-seq-hint
   repo
   (cond (rebase
          (concat (when (and ngit-rebase-apply-backend (not empty-patch))
                    "Use 'git am --show-current-patch=diff' to see the failed patch\n")
                  "Resolve all conflicts manually, mark them as resolved with\n"
                  "\"git add/rm <conflicted_files>\", then run \"git rebase --continue\".\n"
                  "You can instead skip this commit: run \"git rebase --skip\".\n"
                  "To abort and get back to the state before \"git rebase\", run \"git rebase --abort\"."))
         (no-commit (concat "after resolving the conflicts, mark the corrected paths\n"
                            "with 'git add <paths>' or 'git rm <paths>'"))
         (t (concat "After resolving the conflicts, mark them with\n"
                    "\"git add/rm <pathspec>\", then run\n"
                    "\"git " action " --continue\".\n"
                    "You can instead skip this commit with \"git " action " --skip\".\n"
                    "To abort and get back to the state before \"git " action "\",\n"
                    "run \"git " action " --abort\"."))) "mergeConflict"))

(autoload 'ngit-write-tree--report-unmerged "ngit-write-tree")

(defun ngit-seq-unmerged (repo action &optional no-commit refresh)
  (let ((unmerged (aref (ngit-read-index repo) 9)))
    (when unmerged
      (when refresh (ngit-seq-refresh repo))
      (if no-commit
          (progn
            (ngit-write-tree--report-unmerged unmerged)
            (ngit-native-write-stderr "error: your index file is unmerged.\n"))
        (ngit-native-write-stderr
         (concat "error: " (if (equal action "revert") "Reverting" "Cherry-picking")
                 " is not possible because you have unmerged files.\n"))
        (when (ngit-config-bool repo "advice.resolveConflict" t)
          (ngit-native-write-stderr
           "hint: Fix them up in the work tree, and then use 'git add/rm <file>'\nhint: as appropriate to mark resolution and make a commit.\n")))
      (ngit--die-with 128 "fatal: %s failed" action))))

(defun ngit-seq-subject (message)
  "Return the first nonblank line, as find_commit_subject does."
  (let ((body (string-trim-left message "\\(?:[ \t\r]*\n\\)+")))
    (substring body 0 (string-search "\n" body))))

(autoload 'ngit-trailer-callers-record-origin "ngit-trailer-callers")
(autoload 'ngit-trailer-callers-signoff "ngit-trailer-callers")

(autoload 'ngit-cmd-commit "ngit-commit")
(defvar ngit-commit-reflog-ident)
(autoload 'ngit-merge-xopts-call "ngit-merge-xopts")
(defvar ngit-commit-forced-action)

(defun ngit-seq-reference (repo hex)
  "Describe commit HEX as `git log --pretty=reference' does."
  (let ((c (ngit-seq-commit-object repo hex)))
    (string-match "> \\([0-9]+\\) \\([-+]\\)\\([0-9][0-9]\\)\\([0-9][0-9]\\)\\'"
                  (ngit--c-author c))
    (let* ((author (ngit--c-author c))
           (offset (* (if (equal (match-string 2 author) "-") -60 60)
                      (+ (* 60 (string-to-number (match-string 3 author)))
                         (string-to-number (match-string 4 author)))))
           (date (format-time-string
                  "%Y-%m-%d" (+ (string-to-number (match-string 1 author)) offset) t)))
      (format "%s (%s, %s)" (ngit-abbrev repo hex)
              (ngit-seq-subject (ngit--c-message c)) date))))

(defun ngit-seq-message (repo c parent action record &optional reference)
  (let* ((hex (ngit--c-hex c)) (subject (ngit-seq-subject (ngit--c-message c)))
         (message (ngit--c-message c)))
    (cond
     ((and (equal action "revert") reference)
      (concat "# *** SAY WHY WE ARE REVERTING ON THE TITLE LINE ***\n\n"
              "This reverts commit " (ngit-seq-reference repo hex)
              (if (cdr (ngit--c-parents c))
                  (concat ", reversing\nchanges made to "
                          (ngit-seq-reference repo parent))
                "")
              ".\n"))
     ((equal action "revert")
        (concat (if (and (string-prefix-p "Revert \"" subject)
                         (not (string-prefix-p "Revert \"Revert \"" subject)))
                    (concat "Reapply \"" (substring subject 8))
                  (concat "Revert \"" subject "\""))
                "\n\nThis reverts commit " hex
                (if (cdr (ngit--c-parents c))
                    (concat ", reversing\nchanges made to " parent) "") ".\n"))
     ((not record) message)
     (t (ngit-trailer-callers-record-origin repo message hex)))))

(defun ngit-seq-cleanup (mode message)
  "Clean MESSAGE under cleanup MODE for a commit made without an editor."
  (cond ((member mode '("default" "strip")) (ngit-seq-clean-message message))
        ((member mode '("whitespace" "scissors")) (ngit-stripspace message))
        (t message)))

(defun ngit-seq-clean-message (message)
  (ngit-stripspace
   (mapconcat #'identity
              (seq-remove (lambda (s) (string-prefix-p "#" s)) (split-string message "\n")) "\n")))

(defun ngit-seq-run-rebase-commit-hook (repo name index-file author &optional args input)
  "Run rebase continuation commit hook NAME with git-commit's child environment."
  (if (not (ngit-hook-exists-p repo name)) 0
    (when (and args (member name '("prepare-commit-msg" "commit-msg")))
      (setq args (cons (ngit-hook-path-arg repo (car args)) (cdr args))))
    (let ((env (ngit-commit-hook-env
                (if (string-suffix-p ".lock" index-file)
                    index-file
                  (ngit-hook-path-arg repo index-file))
                author ngit-commit-replay-action)))
      ;; `git commit -e' inherits GIT_EDITOR instead of forcing the no-editor
      ;; value used by ordinary noninteractive commit hooks.
      (setq env (delete "GIT_EDITOR=:" env))
      (ngit-hook--run repo name args input env))))

(defun ngit-rebase-dates (repo author)
  "Return (AUTHOR . COMMITTER) as the rebase's date options ask, or nil.
COMMITTER is nil unless it takes the author's date."
  (let ((now (ngit-rebase-value repo "ignore_date"))
        (same (ngit-rebase-value repo "cdate_is_adate"))
        (date "[0-9]+ [-+][0-9]+\\'"))
    (when (or now same)
      (when now
        (setq author (replace-regexp-in-string
                      date (concat (format-time-string "%s") " " (format-time-string "%z"))
                      author t t)))
      (cons author
            (and same
                 (string-match date author)
                 (let ((when-text (match-string 0 author)))
                   (replace-regexp-in-string date when-text
                                             (ngit-ident repo "COMMITTER") t t)))))))

(defvar ngit-rebase-todo-autosquash)
(defvar ngit-rebase-todo-kept nil
  "Non-nil once a stop before the first command keeps the rebase.")
(defvar ngit-rebase-step-name nil
  "The todo command being picked, for its reflog message.")

(defun ngit-seq-commit (repo hex action message &optional quiet rebase continued template replay-tree sign-option sign-key sign-kind)
  "Commit the current index, preserving the picked author and date."
  (catch 'ngit-seq-commit-result
   (let* ((head (ngit-resolve-ref repo "HEAD"))
         ;; A clean automatic replay already installed this exact tree.
         (index (unless replay-tree (ngit-read-index repo)))
         (entries (and index (aref index 0)))
         (root (and index (or (ngit-ct-root index) (ngit-ct-new))))
         (checked (make-hash-table :test 'eql))
         (author (if (equal action "revert") (ngit-ident repo "AUTHOR")
                   (ngit--c-author (ngit-seq-commit-object repo hex))))
         (dates (and rebase (ngit-rebase-dates repo author)))
         (author (if dates (car dates) author))
         (index-file (ngit-index-file repo))
         (message-file (ngit--merge-file repo "COMMIT_EDITMSG"))
         (ngit-commit-replay-action
          (cond (rebase (concat (ngit-rebase-action)
                                (if (and continued ngit-rebase-apply-backend) " (pick)"
                                  (if continued " (continue)"
                                    (concat " (" (or ngit-rebase-step-name "pick") ")")))))
                (continued (if (equal action "cherry-pick") "commit (cherry-pick)" "commit"))
                (t action)))
         (ngit-commit-replay-date (if rebase
                                      ;; commit.c shows the date of a replayed author.
                                      (and continued (ngit-resolve-ref repo "CHERRY_PICK_HEAD") t)
                                    (or (not continued) (equal action "cherry-pick"))))
         ;; Automatic replay refreshed the index before its sequence.
         ;; A continuation follows commit.c and refreshes the user's index.
         (refresh (and continued (ngit-refresh-entries repo index entries checked)))
         (valid (or replay-tree (ngit-ct-fully-valid-p root)))
         (auto (ngit-seq-read repo "AUTO_MERGE"))
         (tree (or replay-tree (ngit-ct-update repo root entries)))
         (pre-ran (and continued (not rebase)
                       (ngit-hook-exists-p repo "pre-commit"))))
    (when (and continued (aref (ngit--hook-root-info repo) 0))
      (dolist (entry (ngit-commit-author-env author))
        (let ((eq (string-search "=" entry)))
          (ngit-hook-setenv (substring entry 0 eq) (substring entry (1+ eq))))))
    (when (or refresh (not valid))
      (let ((lock (ngit-repo-lock repo index-file)))
        (ngit-commit-lock lock (ngit-index-bytes repo index entries root checked))))
    (when (and pre-ran
               (/= (ngit-commit-run-hook repo "pre-commit" index-file
                                          (and continued author)) 0))
      (ngit--die-with 1 ""))
    (when pre-ran
      (setq index (ngit-commit-read-hook-index repo index-file)
            entries (aref index 0)
            root (or (ngit-ct-root index) (ngit-ct-new))
            tree (ngit-ct-update repo root entries)))
    (when (or continued (ngit-hook-exists-p repo "prepare-commit-msg"))
      (unless (and rebase ngit-rebase-apply-backend)
        (ngit--merge-write repo "COMMIT_EDITMSG" (if continued (or template message) message)))
      (when (/= (if (and continued rebase)
                    (ngit-seq-run-rebase-commit-hook
                     repo "prepare-commit-msg" index-file author
                     (list message-file "message"))
                  (ngit-commit-run-hook
                   repo "prepare-commit-msg" index-file (and continued author)
                   (if continued
                       (list message-file "merge")
                     (list message-file "message")))) 0)
        (cond
         (continued
          (throw 'ngit-seq-commit-result 1))
         (rebase
          (let ((line (ngit-seq-todo repo (list hex) "cherry-pick" t)))
            (ngit-native-write-stderr
             (concat "error: 'prepare-commit-msg' hook failed\n"
                     "hint: Could not execute the todo command\n"
                     "hint:\n"
                     "hint:     " (string-trim-right line) "\n"
                     "hint:\n"
                     "hint: It has been rescheduled; To edit the command before continuing, please\n"
                     "hint: edit the todo list first:\n"
                     "hint:\n"
                     "hint:     git rebase --edit-todo\n"
                     "hint:     git rebase --continue\n"))
            (ngit--merge-write repo "REBASE_HEAD" (concat hex "\n"))
            (ngit-rebase-write
             repo "git-rebase-todo"
             (concat line (or (ngit-seq-read repo "rebase-merge/git-rebase-todo") "")))
            (throw 'ngit-seq-commit-result 2)))
         (t
          (ngit--die-with 128 "error: 'prepare-commit-msg' hook failed\nfatal: %s failed"
                          action))))
      ;; `rebase --continue' lets the message be edited, as `commit -e' does.
      (when (and continued rebase (not ngit-rebase-apply-backend))
        (require 'ngit-editor)
        (unless (= (ngit-editor-run repo message-file) 0)
          (ngit-native-write-stderr "Please supply the message using either -m or -F option.\n")
          (throw 'ngit-seq-commit-result 1)))
      (when (and continued (not rebase)
                 (/= (ngit-commit-run-hook repo "commit-msg" index-file
                                          (and continued author)
                                          (list message-file)) 0))
        (ngit--die-with 1 ""))
      (unless (and rebase ngit-rebase-apply-backend)
        (setq message (ngit-commit-clean-hook-message
                       repo (ngit--read-file message-file) (and template t))))
      (when (and continued rebase (string-match-p "\\`[ \t\n\r]*\\'" message))
        (ngit-native-write-stderr "Aborting commit due to empty commit message.\n")
        (throw 'ngit-seq-commit-result 1)))
    (if (and continued (equal tree (ngit-seq-tree repo head)))
        (progn
          (ngit-seq-status repo)
          (when (ngit-seq-value repo "CHERRY_PICK_HEAD")
            (ngit-native-write-stderr
             (concat ngit-seq-empty-advice "cherry-pick --skip'\n")))
          1)
      (let ((ngit-commit-reflog-ident
             (and (cdr dates) (not continued) (ngit-ident repo "COMMITTER"))))
       (let ((ngit-sign--rebase-line
              (and rebase
                   (concat "pick " hex " "
                           (ngit--subject (ngit--c-message (ngit-seq-commit-object repo hex)))
                           (if (equal tree (ngit-seq-tree repo head)) " # empty" "")))))
       (ngit--finish-commit repo head
                           ;; git gives a stopped pick the stand-in commit as
                           ;; its parent when it is continued.
                           (unless (and rebase (not continued) (ngit-rebase-onto-root-p repo head))
                             (list head))
                           tree (if continued (ngit-seq-clean-message message) message)
                           nil quiet nil index-file
                           (or (cdr dates) (ngit-ident repo "COMMITTER")) author
                           nil (and continued rebase) (not continued) (not continued)
                           sign-option sign-key sign-kind)))
      (when (and continued rebase)
        (ngit-seq-run-rebase-commit-hook repo "post-commit" index-file author))
      (if continued
          (ngit-commit-clear-merge-state repo t)
        (ngit-ref-delete-state repo "CHERRY_PICK_HEAD")
        (ngit-seq-remove repo "MERGE_MSG"))
      0))))

(defun ngit-seq-reschedule (repo hex)
  "Put the pick of HEX back on the rebase todo list as sequencer.c does
when the command fails before committing; return 2."
  (let ((line (ngit-seq-todo repo (list hex) "cherry-pick" t)))
    (ngit-native-write-stderr
     (concat "hint: Could not execute the todo command\n"
             "hint:\n"
             "hint:     " (string-trim-right line) "\n"
             "hint:\n"
             "hint: It has been rescheduled; To edit the command before continuing, please\n"
             "hint: edit the todo list first:\n"
             "hint:\n"
             "hint:     git rebase --edit-todo\n"
             "hint:     git rebase --continue\n"))
    (ngit--merge-write repo "REBASE_HEAD" (concat hex "\n"))
    (ngit-rebase-write
     repo "git-rebase-todo"
     (concat line (or (ngit-seq-read repo "rebase-merge/git-rebase-todo") "")))
    2))

(defun ngit-seq-report-pick-failure (repo action hex subject)
  "Write the error for a replay which stopped at HEX."
  (ngit--flush)
  (ngit-native-write-stderr
   (concat "error: could not " (if (equal action "revert") "revert " "apply ")
           (ngit-abbrev repo hex) "... "
           (replace-regexp-in-string "[\000-\010\013-\037\177]" "?" subject t t) "\n")))

(autoload 'ngit-seq-strategy-run "ngit-sequencer-strategy")
(autoload 'ngit-read-tree-resolve-options "ngit-read-tree")
(autoload 'ngit-read-tree-resolve-output "ngit-read-tree")
(autoload 'ngit-octopus--one-file "ngit-merge-octopus")

(defun ngit-seq-pick (repo hex action opts &optional rebase)
  "Replay HEX through the tree merger; return nonzero on a conflict."
  (catch 'ngit-seq-pick-result
  (let* ((c (ngit-seq-commit-object repo hex)) (parents (ngit-commit-parents repo hex))
         (mainline (or (plist-get opts :mainline) 0))
         (no-commit (plist-get opts :no-commit)) (record (plist-get opts :record))
         (parent (if (> mainline 0) (nth (1- mainline) parents) (car parents)))
         (head (ngit-resolve-ref repo "HEAD"))
         (ours (if no-commit (ngit-ct-update repo (ngit-ct-new) (ngit-index-entries repo))
                 (ngit-seq-tree repo head)))
         (revert (equal action "revert"))
         (base (if revert (ngit-seq-tree repo hex)
                 (if parent (ngit-seq-tree repo parent) (ngit-unhex ngit-hash-empty-tree))))
         (next (if (not revert) (ngit-seq-tree repo hex)
                 (if parent (ngit-seq-tree repo parent) (ngit-unhex ngit-hash-empty-tree))))
         (subject (ngit-seq-subject (ngit--c-message c)))
         (label (concat (ngit-abbrev repo hex) " (" subject ")"))
         (ngit-merge-ancestor-label
          (cond (revert label)
                (parent (concat "parent of " label))
                (t "(empty tree)")))
         (named-strategy (plist-get opts :strategy))
         ;; Revert passes the strategy options to ort, regardless of -s.
         (strategy (and (not revert) named-strategy))
         (subtree (equal strategy "subtree"))
         (reference (and revert (plist-get opts :reference)))
         (cleanup (plist-get opts :cleanup))
         (edit (and (not rebase) (eq (plist-get opts :edit) 'yes)))
         (xopts (plist-get opts :xopts))
         (legacy (or (member strategy '("recursive" "subtree"))
                     (and revert named-strategy (not (equal named-strategy "ort")))))
         (ngit-merge-recursive-order (or legacy ngit-merge-recursive-order))
         (ngit-merge-skip-conflict-tree (or legacy ngit-merge-skip-conflict-tree))
         (ngit-merge-subtree-shift (and (equal strategy "subtree") ""))
         (message (ngit-seq-message repo c parent action record reference))
         (message (if (plist-get opts :signoff) (ngit-trailer-callers-signoff repo message t)
                    message))
         (message (or (plist-get opts :squash) message))
         (ngit-merge-resolve-strategy (equal strategy "resolve"))
         resolve-options
         result external-tree)
    (when (and (not no-commit) (ngit-diff-tree-index repo ours))
      (ngit-seq-unmerged repo action no-commit)
      (ngit--die-with
       128 "error: your local changes would be overwritten by %s.\n%sfatal: %s failed"
       action
       (if (and (not ngit--no-advice)
                (ngit-config-bool repo "advice.commitbeforemerge" t))
           "hint: commit your changes or stash them to proceed.\n"
         "")
       action))
    (when (and rebase (plist-get opts :squash) (ngit-rebase-onto-root-p repo head))
      (ngit--die-with 128 "error: cannot fixup root commit"))
    (when (and (cdr parents) (= mainline 0))
      (ngit--die-with 128 "error: commit %s is a merge but no -m option was given.\nfatal: %s failed" hex action))
    (when (and (> mainline 0) (not parent))
      (ngit--die-with 128 "error: commit %s does not have parent %d\nfatal: %s failed" hex mainline action))
    (when (and (plist-get opts :ff) (not no-commit) parent (equal parent head))
      (let ((target (ngit-seq-tree repo hex)))
        (condition-case err
            (ngit-merge-apply repo (ngit-merge-trees repo ours ours target "HEAD" label)
                              ours 'rebase)
          (ngit-fatal
           (if (equal (cadr err) "Aborting")
               (ngit--die-with 128 "Aborting\nfatal: %s failed" action)
             (signal (car err) (cdr err)))))
        (ngit-update-head repo hex head (ngit-ident repo "COMMITTER")
                          (concat action ": fast-forward"))
        (ngit-seq-remove repo "AUTO_MERGE")
        (throw 'ngit-seq-pick-result 0)))
    (let* ((external (not (member strategy '(nil "ort" "recursive" "resolve" "ours" "subtree"))))
           (status (cond ((equal strategy "octopus") 2)
                         (external (ngit-seq-strategy-run repo strategy xopts parent head hex))
                         ((and ngit-merge-resolve-strategy xopts)
                          (setq resolve-options (ngit-read-tree-resolve-options xopts))
                          (cond ((eq resolve-options :invalid) 2)
                                ((or (alist-get 'output resolve-options) (alist-get 'debug resolve-options))
                                 (ngit-read-tree-resolve-output repo xopts parent head hex))
                                (t 0)))
                         (t 0))))
      (if (eq status 0)
          (when external
            (setq external-tree (ngit-ct-update repo (ngit-ct-new) (ngit-index-entries repo))))
        (unless status
          (setq status 1)
          (ngit-native-write-stderr
           (format "git: 'merge-%s' is not a git command. See 'git --help'.\n" strategy)))
        (ngit--merge-write repo "MERGE_MSG" message)
        (when (and (= status 1) (not no-commit) (not rebase))
          (ngit--merge-write repo "CHERRY_PICK_HEAD" (concat hex "\n")))
        (ngit-seq-report-pick-failure repo action hex subject)
        (when (or rebase (= status 1))
          (ngit-seq-conflict-hint repo action no-commit rebase))
        (when rebase (ngit-rerere repo (plist-get opts :rerere)))
        (throw 'ngit-seq-pick-result (if rebase 1 status))))
    (when (and (equal base next)
               (or subtree (and (not rebase) (equal strategy "recursive"))
                   (and revert named-strategy (not (equal named-strategy "ort")))))
      (ngit--emit "Already up to date.\n"))
    (setq result
          (if external-tree (list :tree external-tree)
            (condition-case err
              (let ((merge (lambda ()
                             (let ((ngit-merge-subtree-shift
                                    (or ngit-merge-subtree-shift (and subtree "")))
                                   (ngit-merge-ancestor-label
                                    (if subtree "constructed merge base" ngit-merge-ancestor-label)))
                               (ngit-merge-trees
                                repo base ours next (if subtree head "HEAD")
                                (cond (subtree hex)
                                      (revert (if parent (concat "parent of " label) "(empty tree)"))
                                      (t label)))))))
                (cond
                 ((equal strategy "ours")
                  (ngit-merge-trees repo ours ours ours "HEAD" label))
                 ((equal strategy "resolve")
                  (ngit--emit "Trying simple merge.\n")
                  (let ((ngit--out nil) merged messages)
                    (setq merged (if (or (alist-get 'dry resolve-options)
                                         (alist-get 'debug resolve-options)
                                         (alist-get 'output resolve-options))
                                     (ngit-merge-trees repo ours ours ours "HEAD" label)
                                   (funcall merge))
                          messages (nreverse ngit--out))
                    (when (seq-some (lambda (text) (string-prefix-p "Auto-merging " text)) messages)
                      (ngit--emit "Simple merge failed, trying Automatic merge.\n"))
                    (apply #'ngit--emit messages)
                    merged))
                 (xopts (ngit-merge-xopts-call action xopts nil merge))
                 (t (funcall merge))))
            (ngit-merge-driver-failed
             (if rebase
                 (throw 'ngit-seq-pick-result (ngit-seq-reschedule repo hex))
               (ngit--die-with 128 "error: failed to execute internal merge for %s\nfatal: %s failed"
                               (cadr err) action))))))
    (when (or (member strategy '("recursive" "ours" "subtree"))
              (and revert named-strategy (not (equal named-strategy "ort"))))
      (setq result (plist-put result :keep-auto-merge t)))
    (unless external-tree
      (condition-case err
          (ngit-merge-apply repo result ours
                            (and rebase (not subtree) (not ngit-merge-resolve-strategy) 'rebase))
        (ngit-fatal
         (unless rebase (ngit-seq-abort-safety repo))
         (if (and (not rebase) (equal (cadr err) "Aborting"))
             (ngit--die-with 128 "Aborting\nfatal: %s failed" action)
           (signal (car err) (cdr err))))))
    (when (and (not subtree)
               (not (plist-get opts :squash))
               (not (equal strategy "resolve"))
               (or (plist-get result :conflicted) (plist-get result :conflicts)))
      (setq message (ngit-merge-conflict-message
                     repo message (plist-get result :conflicts) cleanup)))
    (ngit--merge-write repo "MERGE_MSG" message)
    (cond ((and (not revert) (not no-commit)
                (not (eql (plist-get result :strategy-failed) 2)))
           (ngit--merge-write repo "CHERRY_PICK_HEAD" (concat hex "\n")))
          ((and revert (or no-commit (plist-get result :conflicted) (plist-get result :conflicts)))
           (ngit--merge-write repo "REVERT_HEAD" (concat hex "\n"))))
    (cond
     ((or (plist-get result :conflicted) (plist-get result :conflicts))
      (when (equal strategy "resolve")
        (dolist (path (plist-get result :conflicts))
          (let ((stages (seq-filter (lambda (entry) (equal path (aref entry 0)))
                                    (plist-get result :entries))))
            (if (and (seq-some (lambda (entry) (= (aref entry 3) 2)) stages)
                     (seq-some (lambda (entry) (= (aref entry 3) 3)) stages))
                (ngit-native-write-stderr (concat "ERROR: content conflict in " path "\n"))
              ;; The resolve helper diagnoses unsupported stage combinations
              ;; without writing a replacement into the working tree.
              (ngit-octopus--one-file repo path stages))))
        (ngit-native-write-stderr "fatal: merge program failed\n"))
      (when rebase (ngit-ref-delete-state repo "CHERRY_PICK_HEAD"))
      (ngit-seq-report-pick-failure repo action hex subject)
      (ngit-seq-conflict-hint repo action no-commit rebase)
      (ngit-rerere repo (plist-get opts :rerere))
      1)
     ;; Without a commit, "unchanged" is measured against HEAD, not the index.
     ((and no-commit (not (and (plist-get opts :drop) (not (equal base next))
                               (equal (plist-get result :tree) (ngit-seq-tree repo head)))))
      0)
     ((and (equal (plist-get result :tree) ours)
           (if rebase (and (not (equal base next)) (not (eq (plist-get opts :empty) 'keep))
                           ;; A fixup may add nothing; only --empty=drop drops it.
                           (or (not (plist-get opts :squash)) (eq (plist-get opts :empty) 'drop)))
             (not (if (equal base next)
                      (plist-get opts :allow-empty)
                    (plist-get opts :keep)))))
      (if (if rebase (eq (plist-get opts :empty) 'drop)
            (and (plist-get opts :drop) (not (equal base next))))
          (progn
            (ngit-native-write-stderr
             (concat "dropping " hex " " (ngit--subject (ngit--c-message c)) " -- patch contents already upstream\n"))
            (ngit-seq-remove repo "MERGE_MSG")
            (ngit-ref-delete-state repo "CHERRY_PICK_HEAD")
            (ngit-seq-remove repo "AUTO_MERGE")
            0)
        (if edit
            (let ((ngit-commit-forced-action action))
              (ngit-cmd-commit repo (append (ngit-seq-sign-args opts)
                                            (list "-n" "-e" "-F" (ngit--merge-file repo "MERGE_MSG")))))
          (ngit--merge-write repo "COMMIT_EDITMSG" message)
          (if rebase
              (ngit-rebase-stop-empty repo)
            (ngit-seq-status repo)
            (when revert (ngit-seq-remove repo "REVERT_HEAD"))
            (unless revert
              (ngit-native-write-stderr (concat ngit-seq-empty-advice "cherry-pick --skip'\n"))))
          1)))
     ((plist-get opts :squash) (ngit-seq-remove repo "MERGE_MSG")
      (ngit-ref-delete-state repo "CHERRY_PICK_HEAD") 0)
     (edit
      (let ((ngit-commit-forced-action action))
        (ngit-cmd-commit repo (append (ngit-seq-sign-args opts)
                                      (list "-n" "-e" "-F" (ngit--merge-file repo "MERGE_MSG"))
                                      (and (equal (plist-get result :tree) ours)
                                           '("--allow-empty"))))
        0))
     (t (ngit-seq-commit repo hex action
                         (if cleanup (ngit-seq-cleanup cleanup message) message)
                         rebase rebase nil nil (plist-get result :tree)
                         (plist-get opts :sign-option) (plist-get opts :sign-key)
                         (if rebase 'rebase (intern action))))))))

(defconst ngit-seq-empty-advice
  "The previous cherry-pick is now empty, possibly due to conflict resolution.\nIf you wish to commit it anyway, use:\n\n    git commit --allow-empty\n\nOtherwise, please use 'git ")

(defun ngit-seq-status (repo)
  "Print the status for a stopped replay from the root of REPO."
  (let* ((default-directory (file-name-as-directory (ngit-repo-toplevel repo)))
         (ngit--invocation-directory default-directory))
    (ngit-cmd-status repo '("--long"))))

(defun ngit-rebase-stop-empty (repo)
  "Report a pick which `rebase --empty=stop' halts on, all on stderr."
  (ngit-native-write-stderr (concat ngit-seq-empty-advice "rebase --skip'\n"))
  (ngit--flush)
  (ngit-native-write-stderr
   (ngit-refname-bytes
    (ngit--collect-output (lambda () (ngit-seq-status repo))
                          (lambda (parts) (apply #'concat parts))))))

(defun ngit-seq-refresh (repo)
  "Refresh carried entries once, as sequencer.c read_and_refresh_cache does."
  (let* ((index (ngit-read-index repo)) (entries (aref index 0))
         (checked (make-hash-table :test 'eql)))
    (when (and (ngit-refresh-entries repo index entries checked)
               ;; A held lock only keeps the refreshed index from being saved.
               (not (file-exists-p (concat (ngit-index-file repo) ".lock"))))
      (ngit-write-index repo index entries (ngit-ct-root index) checked))))

(defun ngit-seq-abort-safety (repo)
  "Record the HEAD a sequence may be aborted from, if one is under way."
  (when (file-directory-p (ngit--merge-file repo "sequencer"))
    (ngit--merge-write repo "sequencer/abort-safety"
                       (concat (ngit-resolve-ref repo "HEAD") "\n"))))

(defun ngit-seq-run (repo commits action opts directory)
  (ngit-seq-refresh repo)
  (let ((status 0))
    (while (and commits (= status 0))
      (when directory (ngit--merge-write repo "sequencer/todo" (ngit-seq-todo repo commits action)))
      (setq status (ngit-seq-pick repo (car commits) action opts))
      (when directory (ngit-seq-abort-safety repo))
      (setq commits (cdr commits)))
    (when (and directory (= status 0)) (ngit-seq-remove repo "sequencer"))
    status))

(defun ngit-seq-options (repo)
  (let ((text (or (ngit-seq-read repo "sequencer/opts") ""))
        (case-fold-search nil))
    (cl-flet ((value (key)
                (and (string-match (concat "^\t" key " = \\(.*\\)$") text)
                     (match-string 1 text)))
              (true (key)
                (and (string-match-p (concat "^\t" key " = true$") text) t)))
      (list :no-commit (true "no-commit")
            :edit (let ((edit (value "edit")))
                    (cond ((equal edit "true") 'yes) (edit 'no)))
            :allow-empty (true "allow-empty")
            :allow-empty-message (true "allow-empty-message")
            :drop (true "drop-redundant-commits")
            :keep (true "keep-redundant-commits")
            :signoff (true "signoff")
            :record (true "record-origin")
            :ff (true "allow-ff")
            :mainline (let ((n (value "mainline"))) (and n (string-to-number n)))
            :strategy (value "strategy")
            :xopts (let ((start 0) (out nil))
                     (while (string-match "^\tstrategy-option = \\(.*\\)$" text start)
                       (push (match-string 1 text) out)
                       (setq start (match-end 0)))
                     (nreverse out))
            :cleanup (value "default-msg-cleanup")
            :sign-option (let ((sign (value "gpg-sign")))
                           (cond ((equal sign "false") 'no) (sign 'yes)))
            :sign-key (let ((sign (value "gpg-sign")))
                        (and sign (not (member sign '("" "false"))) sign))
            :rerere (cond ((true "allow-rerere-auto") t)
                          ((value "allow-rerere-auto") 'no))))))

(defun ngit-seq-options-text (opts)
  "Return the sequencer/opts file for OPTS in git's order, or nil."
  (let ((lines nil))
    (cl-flet ((add (key value) (push (concat "\t" key " = " value "\n") lines)))
      (when (plist-get opts :no-commit) (add "no-commit" "true"))
      (when (plist-get opts :edit)
        (add "edit" (if (eq (plist-get opts :edit) 'yes) "true" "false")))
      (when (plist-get opts :allow-empty) (add "allow-empty" "true"))
      (when (plist-get opts :allow-empty-message) (add "allow-empty-message" "true"))
      (when (plist-get opts :drop) (add "drop-redundant-commits" "true"))
      (when (plist-get opts :keep) (add "keep-redundant-commits" "true"))
      (when (plist-get opts :signoff) (add "signoff" "true"))
      (when (memq (plist-get opts :sign-option) '(yes no))
        (add "gpg-sign" (if (eq (plist-get opts :sign-option) 'no)
                            "false" (or (plist-get opts :sign-key) ""))))
      (when (plist-get opts :record) (add "record-origin" "true"))
      (when (plist-get opts :ff) (add "allow-ff" "true"))
      (when (plist-get opts :mainline)
        (add "mainline" (number-to-string (plist-get opts :mainline))))
      (when (plist-get opts :strategy) (add "strategy" (plist-get opts :strategy)))
      (dolist (option (plist-get opts :xopts)) (add "strategy-option" option))
      (when (plist-get opts :rerere)
        (add "allow-rerere-auto" (if (eq (plist-get opts :rerere) t) "true" "false")))
      (when (plist-get opts :cleanup)
        (add "default-msg-cleanup" (plist-get opts :cleanup))))
    (and lines (concat "[options]\n" (apply #'concat (nreverse lines))))))

(defun ngit-seq-reset (repo target)
  "Reset replay changes, retaining unrelated unstaged work like reset --merge."
  ;; The merge abort installer already implements reset --merge's protection.
  (ngit--merge-abort repo target)
  (ngit-seq-clear repo))

(defun ngit-seq-control (repo action control &optional edit)
  (let* ((directory (file-directory-p (ngit--merge-file repo "sequencer")))
         (pick (or (ngit-seq-value repo "CHERRY_PICK_HEAD") (ngit-seq-value repo "REVERT_HEAD")))
         (todo (and directory (ngit-seq-parse-todo repo (ngit-seq-read repo "sequencer/todo"))))
         (opts (ngit-seq-options repo)))
    ;; The sequence's own setting wins over the command line's.
    (unless (plist-get opts :edit) (setq opts (plist-put opts :edit edit)))
    (cond
     ((equal control "--quit") (ngit-seq-clear repo) (ngit-seq-remove repo "sequencer") 0)
     ((not (or directory pick))
      (ngit--die-with 128 "error: no %s in progress\nfatal: %s failed"
                      (if (equal control "--skip") action "cherry-pick or revert") action))
     ((equal control "--abort")
      (let ((target (or (ngit-seq-value repo "sequencer/head") (ngit-resolve-ref repo "HEAD"))))
        (if (and directory (not (equal (ngit-seq-value repo "sequencer/abort-safety")
                                      (ngit-resolve-ref repo "HEAD"))))
            (ngit-native-write-stderr "warning: You seem to have moved HEAD. Not rewinding, check your HEAD!\n")
          (ngit-seq-reset repo target))
        (ngit-seq-remove repo "sequencer") 0))
     ((equal control "--skip")
      (when (and directory (not pick)
                 (not (equal (ngit-seq-value repo "sequencer/abort-safety") (ngit-resolve-ref repo "HEAD"))))
        (ngit--die-with 128 "error: there is nothing to skip\nhint: have you committed already?\nhint: try \"git %s --continue\"\nfatal: %s failed" action action))
      (ngit-seq-reset repo (ngit-resolve-ref repo "HEAD"))
      (if directory (ngit-seq-run repo (cdr todo) action opts t) 0))
     (t
      (if pick (ngit--commit-check-unmerged repo (ngit-index-entries repo))
        (ngit-seq-unmerged repo action))
      (when (and directory (not pick)
                 (ngit-diff-tree-index repo (ngit-seq-tree repo (ngit-resolve-ref repo "HEAD"))))
        (ngit--die-with 128 "error: your local changes would be overwritten by %s.\nhint: commit your changes or stash them to proceed.\nfatal: %s failed" action action))
      (when (and pick (eq (plist-get opts :edit) 'yes))
        (unless (eql (ngit-cmd-commit repo '("-e")) 0)
          (ngit--die-with 1 ""))
        (setq pick nil))
      (when pick
        (when (/= (ngit-seq-commit repo pick action (ngit-seq-read repo "MERGE_MSG") nil nil t) 0)
          (ngit--die-with 1 "")))
      (if directory (ngit-seq-run repo (cdr todo) action opts t) 0)))))

(defun ngit-seq--check-options (repo action opts control empty cleanup)
  "Refuse option values and combinations as revert.c does."
  (ignore repo)
  (when (and cleanup (not (member cleanup '("default" "strip" "whitespace"
                                            "verbatim" "scissors"))))
    (ngit--die "fatal: Invalid cleanup mode %s" cleanup))
  (let ((given (list (cons "--no-commit" (plist-get opts :no-commit))
                     (cons "--signoff" (plist-get opts :signoff))
                     (cons "--mainline" (plist-get opts :mainline))
                     (cons "--strategy" (plist-get opts :strategy))
                     (cons "--strategy-option" (plist-get opts :xopts))
                     (cons "-x" (plist-get opts :record))
                     (cons "--ff" (plist-get opts :ff))
                     (cons "--rerere-autoupdate" (eq (plist-get opts :rerere) t))
                     (cons "--no-rerere-autoupdate" (eq (plist-get opts :rerere) 'no))
                     (cons "--keep-redundant-commits"
                           (and (plist-get opts :keep) (not (equal empty "keep"))))
                     (cons "--empty" empty))))
    (cond
     (control
      (let ((bad (seq-find #'cdr given)))
        (when bad
          (ngit--die "fatal: %s: %s cannot be used with %s" action (car bad) control))))
     ((plist-get opts :ff)
      (dolist (pair (list (assoc "--signoff" given) (assoc "--no-commit" given)
                          (assoc "-x" given)
                          (cons "--edit" (eq (plist-get opts :edit) 'yes))))
        (when (cdr pair)
          (ngit--die "fatal: %s: %s cannot be used with --ff" action (car pair))))))))

(defun ngit-seq-command (repo args action)
  (when (equal args '("-h")) (ngit--option-help action))
  (unless (ngit-repo-toplevel repo)
    (ngit--die "fatal: this operation must be run in a work tree"))
  (let ((opts nil) (control nil) (revisions nil)
        (pick (equal action "cherry-pick"))
        (empty nil) (reference 'config) (cleanup nil) (sign-option nil) (sign-key nil))
    (while args
      (when (string-prefix-p "-no-" (car args))
        (ngit--die-with 129 "error: did you mean `-%s` (with two dashes)?" (car args)))
      (setq args (ngit--short-options args action
                                      (if pick "nxser" "nxse") "mX"
                                      '((?S . "--gpg-sign"))))
      (let* ((raw (pop args)) (arg raw) value)
        (when (string-match "\\`\\(--\\(?:mainline\\|strategy\\|strategy-option\\|cleanup\\|empty\\)\\)=" arg)
          (setq value (substring arg (match-end 0))
                arg (match-string 1 arg)))
        (when (and (member arg '("-m" "--mainline" "-X" "--strategy-option"
                                 "--strategy" "--cleanup" "--empty"))
                   (not value)
                   (or pick (not (equal arg "--empty"))))
          (setq value (or (pop args) (ngit--option-missing action arg))))
        (cond
         ((member arg '("--continue" "--abort" "--skip" "--quit"))
          (when (and control (not (equal control arg)))
            (ngit--die-with 129 "error: options '%s' and '%s' cannot be used together" arg control))
          (setq control arg))
         ((member arg '("-n" "--no-commit")) (setq opts (plist-put opts :no-commit t)))
         ((equal arg "--commit") (setq opts (plist-put opts :no-commit nil)))
         ((and pick (equal arg "-x")) (setq opts (plist-put opts :record t)))
         ((and pick (equal arg "-r")) nil)
         ((member arg '("-s" "--signoff")) (setq opts (plist-put opts :signoff t)))
         ((equal arg "--no-signoff") (setq opts (plist-put opts :signoff nil)))
         ((member arg '("-e" "--edit")) (setq opts (plist-put opts :edit 'yes)))
         ((equal arg "--no-edit") (setq opts (plist-put opts :edit 'no)))
         ((equal arg "--rerere-autoupdate") (setq opts (plist-put opts :rerere t)))
         ((equal arg "--no-rerere-autoupdate") (setq opts (plist-put opts :rerere 'no)))
         ((equal arg "--no-gpg-sign") (setq sign-option 'no sign-key nil))
         ((and pick (equal arg "--ff")) (setq opts (plist-put opts :ff t)))
         ((and pick (equal arg "--no-ff")) (setq opts (plist-put opts :ff nil)))
         ((and pick (equal arg "--allow-empty")) (setq opts (plist-put opts :allow-empty t)))
         ((and pick (equal arg "--no-allow-empty")) (setq opts (plist-put opts :allow-empty nil)))
         ;; sequencer.c's run_git_commit() adds --allow-empty-message to
         ;; non-editing replay commits; accept the explicit porcelain option too.
         ((and pick (equal arg "--allow-empty-message"))
          (setq opts (plist-put opts :allow-empty-message t)))
         ((and pick (equal arg "--no-allow-empty-message"))
          (setq opts (plist-put opts :allow-empty-message nil)))
         ((and pick (equal arg "--keep-redundant-commits"))
          (setq opts (plist-put opts :keep t)))
         ((and pick (equal arg "--no-keep-redundant-commits"))
          (setq opts (plist-put opts :keep nil)))
         ((and pick (equal arg "--empty"))
          (unless (member value '("stop" "drop" "keep"))
            (ngit--die-with 129 "error: invalid value for '--empty': '%s'" value))
          (setq empty value))
         ((member arg '("-S" "--gpg-sign")) (setq sign-option 'yes sign-key nil))
         ((string-prefix-p "--gpg-sign=" arg)
          (setq sign-option 'yes sign-key (substring arg (length "--gpg-sign="))))
         ((and (not pick) (equal arg "--reference")) (setq reference t))
         ((and (not pick) (equal arg "--no-reference")) (setq reference nil))
         ((member arg '("-m" "--mainline"))
          (let ((number (string-to-number value)))
            (unless (and (string-match-p "\\`[ \t]*[+]?[0-9]+\\'" value)
                         (> number 0) (<= number #x7fffffff))
              (ngit--die-with 129 "error: option `%s' expects a number greater than zero"
                              (if (equal arg "-m") "m" "mainline")))
            (setq opts (plist-put opts :mainline number))))
         ((equal arg "--no-mainline") (setq opts (plist-put opts :mainline nil)))
         ((equal arg "--strategy") (setq opts (plist-put opts :strategy value)))
         ((equal arg "--no-strategy") (setq opts (plist-put opts :strategy nil)))
         ((member arg '("-X" "--strategy-option"))
          (setq opts (plist-put opts :xopts (append (plist-get opts :xopts) (list value)))))
         ((equal arg "--no-strategy-option") (setq opts (plist-put opts :xopts nil)))
         ((equal arg "--cleanup") (setq cleanup value))
         ((equal arg "--no-cleanup") (setq cleanup nil))
         ((ngit--option-stop-p arg) (setq revisions (append (reverse args) revisions) args nil))
         ((equal arg "-") (push arg revisions))
         ((string-prefix-p "-" arg)
          (or (ngit--option-error action raw nil)
              (ngit--die "ngit: %s: unsupported argument %s" action raw)))
         (t (push arg revisions)))))
    (when empty
      (setq opts (plist-put opts :drop (equal empty "drop")))
      (when (equal empty "keep") (setq opts (plist-put opts :keep t))))
    (when (plist-get opts :keep) (setq opts (plist-put opts :allow-empty t)))
    (setq opts (plist-put opts :sign-option sign-option))
    (setq opts (plist-put opts :sign-key sign-key))
    (ngit-seq--check-options repo action opts control empty cleanup)
    (unless control
      (setq opts (plist-put opts :cleanup
                            (or cleanup (ngit-config-get repo "commit.cleanup"))))
      (when (and (not pick)
                 (if (eq reference 'config)
                     (ngit-config-bool repo "revert.reference" nil)
                   reference))
        (setq opts (plist-put opts :reference t))))
    (when (and control revisions)
      (require 'ngit-cli-usage)
      (ngit-native-write-stderr (ngit-cli--usage-text action))
      (ngit--die-with 129 ""))
    (if control (ngit-seq-control repo action control (plist-get opts :edit))
      (unless revisions
        (require 'ngit-cli-usage)
        (ngit-native-write-stderr (ngit-cli--usage-text action))
        (ngit--die-with 129 ""))
      (cond ((equal revisions '("-")) (setq revisions '("@{-1}")))
            ((member "-" revisions)
             (require 'ngit-cli-usage)
             (ngit-native-write-stderr (ngit-cli--usage-text action))
             (ngit--die-with 129 "")))
      (let* ((commits (ngit-seq-commits repo (nreverse revisions) (equal action "revert") action))
             (directory (or (cdr commits) (seq-some #'ngit-seq--range-arg-p revisions))))
        (unless commits (ngit--die-with 128 "error: empty commit set passed\nfatal: %s failed" action))
        (unless directory (ngit-seq-unmerged repo action (plist-get opts :no-commit) t))
        (when directory
          (when (file-exists-p (ngit--merge-file repo "sequencer"))
            (let ((now (if (string-prefix-p "revert" (or (ngit-seq-read repo "sequencer/todo") ""))
                           "revert" "cherry-pick")))
              (ngit-native-write-stderr (concat "error: " now " is already in progress\n"))
              (when (ngit-config-bool repo "advice.sequencerInUse" t)
                (ngit-native-write-stderr
                 (concat "hint: try \"git " now " (--continue | "
                         (if (or (ngit-seq-value repo "CHERRY_PICK_HEAD") (ngit-seq-value repo "REVERT_HEAD"))
                             "--skip | " "")
                         "--abort | --quit)\"\n")))
              (ngit--die-with 128 "fatal: %s failed" action)))
          (ngit-seq-unmerged repo action (plist-get opts :no-commit))
          (ngit-make-directory (ngit--merge-file repo "sequencer") t)
          (ngit--merge-write repo "sequencer/head" (concat (ngit-resolve-ref repo "HEAD") "\n"))
          (let ((text (ngit-seq-options-text opts)))
            (when text (ngit--merge-write repo "sequencer/opts" text))))
        (ngit-seq-run repo commits action opts directory)))))

;;;###autoload
(defun ngit-cmd-cherry-pick (repo args) (ngit-seq-command repo args "cherry-pick"))

;;;###autoload
(defun ngit-cmd-revert (repo args) (ngit-seq-command repo args "revert"))

(defun ngit-seq-without-space (text)
  (dolist (space '(" " "\t" "\r" "\n" "\v" "\f"))
    (setq text (string-replace space "" text)))
  text)

(defun ngit-seq-patch-id (repo hex &optional include-empty)
  "Return diff.c's stable, whitespace-insensitive patch id for HEX."
  (let* ((c (ngit-seq-commit-object repo hex))
         (parent (car (ngit--c-parents c)))
         (sum (make-vector ngit-hash-raw 0))
         (changes (unless (cdr (ngit--c-parents c))
                    (ngit-diff-trees repo (and parent (ngit-seq-tree repo (ngit--c-hex parent)))
                                     (ngit-seq-tree repo hex)))))
    (when (or changes (and include-empty (not (cdr (ngit--c-parents c)))))
      (dolist (change changes)
        (let* ((path (ngit-seq-without-space (aref change 0)))
               (om (aref change 2)) (nm (aref change 4))
               (old (ngit--diff-blob repo om (aref change 3)))
               (new (ngit--diff-blob repo nm (aref change 5)))
               (parts (list (concat "diff--gita/" path "b/" path)))
               (carry 0) (i 0))
          (cond ((= om 0) (push (format "newfilemode%06o" nm) parts))
                ((= nm 0) (push (format "deletedfilemode%06o" om) parts))
                ((/= om nm) (push (format "oldmode%06onewmode%06o" om nm) parts)))
          (if (or (ngit--binary-p repo (aref change 0) old)
                  (ngit--binary-p repo (aref change 0) new))
              (push (concat (if (aref change 3) (ngit-hex (aref change 3)) ngit-hash-null)
                            (if (aref change 5) (ngit-hex (aref change 5)) ngit-hash-null)) parts)
            (push (concat (if (= om 0) "---/dev/null" (concat "---a/" path))
                          (if (= nm 0) "+++/dev/null" (concat "+++b/" path))) parts)
            (let* ((lines nil) (a (ngit-xdiff--split old)) (b (ngit-xdiff--split new))
                   (script (ngit-xdiff--diff-script a b nil)))
              (dolist (line (split-string (if script (ngit-xdiff--emit a b script 3) "") "\n"))
                (unless (or (string-prefix-p "@@" line) (string-prefix-p "\\ " line))
                  (push line lines)))
              (push (ngit-seq-without-space (apply #'concat (nreverse lines))) parts)))
          (let ((digest (ngit-native-hash (apply #'concat (nreverse parts)))))
            ;; Git sums the hash octets with little-endian carry.
            (while (< i ngit-hash-raw)
              (setq carry (+ carry (aref sum i) (aref digest i)))
              (aset sum i (logand carry 255))
              (setq carry (ash carry -8) i (1+ i))))))
      (apply #'unibyte-string (append sum nil)))))

(defconst ngit-rebase-todo-help
  (concat "#\n# Commands:\n"
          "# p, pick <commit> = use commit\n"
          "# r, reword <commit> = use commit, but edit the commit message\n"
          "# e, edit <commit> = use commit, but stop for amending\n"
          "# s, squash <commit> = use commit, but meld into previous commit\n"
          "# f, fixup [-C | -c] <commit> = like \"squash\" but keep only the previous\n"
          "#                    commit's log message, unless -C is used, in which case\n"
          "#                    keep only this commit's message; -c is same as -C but\n"
          "#                    opens the editor\n"
          "# x, exec <command> = run command (the rest of the line) using shell\n"
          "# b, break = stop here (continue rebase later with 'git rebase --continue')\n"
          "# d, drop <commit> = remove commit\n"
          "# l, label <label> = label current HEAD with a name\n"
          "# t, reset <label> = reset HEAD to a label\n"
          "# m, merge [-C <commit> | -c <commit>] <label> [# <oneline>]\n"
          "#         create a merge commit using the original merge commit's\n"
          "#         message (or the oneline, if no original merge commit was\n"
          "#         specified); use -c <commit> to reword the commit message\n"
          "# u, update-ref <ref> = track a placeholder for the <ref> to be updated\n"
          "#                       to this position in the new commits. The <ref> is\n"
          "#                       updated at the end of the rebase\n"
          "#\n# These lines can be re-ordered; they are executed from top to bottom.\n"
          "#\n# If you remove a line here THAT COMMIT WILL BE LOST.\n"
          "#\n# However, if you remove everything, the rebase will be aborted.\n#\n"))

(defun ngit-rebase-write (repo name value)
  (ngit--merge-write repo (concat "rebase-merge/" name)
                     (if (member name '("done" "git-rebase-todo" "git-rebase-todo.backup"))
                         (ngit-refname-bytes value)
                       value)))

(defun ngit-rebase-value (repo name)
  (let* ((apply-state (and ngit-rebase-apply-backend
                           (file-directory-p (expand-file-name "rebase-apply" (ngit-repo-gitdir repo)))))
         (apply-name (and apply-state
                          (cdr (assoc name '(("msgnum" . "next")
                                             ("end" . "last")
                                             ("signoff" . "sign")
                                             ("stopped-sha" . "original-commit")
                                             ("message" . "final-commit"))))))
         (value (ngit-seq-value repo (concat (if apply-state "rebase-apply/" "rebase-merge/")
                                           (or apply-name name)))))
    (if (and apply-state (member name '("quiet" "signoff")))
        (equal value "t")
      value)))

(defun ngit-seq-sq-quote (string)
  "Quote STRING like Git's sq_quote_buf."
  (concat "'" (string-replace "'" "'\\''" string) "'"))

(defun ngit-rebase-author-script (author)
  (let* ((close (string-search "> " author))
         (open (string-search " <" author)))
    (concat "GIT_AUTHOR_NAME=" (ngit-seq-sq-quote (substring author 0 open)) "\n"
            "GIT_AUTHOR_EMAIL=" (ngit-seq-sq-quote (substring author (+ open 2) close)) "\n"
            "GIT_AUTHOR_DATE=" (ngit-seq-sq-quote (concat "@" (substring author (+ close 2)))) "\n")))

(defun ngit-rebase-finish-autostash (repo &optional save)
  "Apply the stash `rebase --autostash' left, or with SAVE only store it."
  (let* ((merge-file (ngit--merge-file repo "rebase-merge/autostash"))
         (file (if (and ngit-rebase-apply-backend (not (file-exists-p merge-file)))
                   (ngit--merge-file repo "rebase-apply/autostash")
                 merge-file)))
    (when (file-exists-p file)
      (ngit--flush)
      (require 'ngit-autostash)
      (ngit-autostash-finish-file repo file save))))

(defun ngit-rebase-delete-labels (repo)
  (when (ngit-seq-read repo "rebase-merge/refs-to-delete")
    (require 'ngit-rebase-merges)
    (ngit-rebase-merges-cleanup repo)))

(defun ngit-rebase-finish (repo &optional apply-ref apply-onto apply-original)
  (let* ((ref (or apply-ref (ngit-rebase-value repo "head-name")))
         (onto (or apply-onto (ngit-rebase-value repo "onto")))
         (original (or apply-original (ngit-rebase-value repo "orig-head")))
         (auto (ngit-seq-read repo "AUTO_MERGE"))
         (head (ngit-resolve-ref repo "HEAD")))
    (unless (equal ref "detached HEAD")
      (let* ((file (ngit--ref-file repo ref)) (lock (ngit-repo-lock repo file)) input)
        (unwind-protect
            (let ((actual (ngit-resolve-ref repo ref)))
              (unless (equal actual original)
                (ngit--die-with 1 "error: update_ref failed for ref '%s': cannot lock ref '%s': is at %s but expected %s\nerror: could not update %s"
                                ref ref actual original ref))
              (setq input (ngit-ref-prepare
                           ;; am's caller does not name the old value.
                           repo (list (list (unless ngit-rebase-apply-backend original) head ref))
                           nil (list lock)))
              (ngit-commit-lock lock (concat head "\n"))
              (setq lock nil)
              (unless (equal original head)
                (ngit--append-reflog repo ref original head (ngit-ident repo "COMMITTER")
                                     (concat (ngit-rebase-action) " (finish): " ref " onto " onto)))
              (aset repo 4 nil)
              (ngit-ref-finish repo input))
          (when lock (ngit-unlock lock))))
      (ngit--switch-write-head repo ref head head (concat (ngit-rebase-action) " (finish): returning to " ref)))
    (let ((rewritten (ngit-seq-read repo (if apply-ref "rebase-apply/rewritten"
                                          "rebase-merge/rewritten-list"))))
      (when (and rewritten (not (string= rewritten "")))
        (when (or (getenv "GIT_NOTES_REWRITE_REF") (ngit-config-get repo "notes.rewriteRef"))
          (ngit-notes-copy-rewritten repo "rebase" rewritten "Notes added by 'git notes copy'\n"))
        (ngit-hook-run repo "post-rewrite" '("rebase") rewritten)))
    (when (and (not ngit-rebase-apply-backend) (ngit-rebase-value repo "verbose"))
      ;; The final diffstat compares the top-level tree entries.
      (ngit--emit-stat
       (ngit--stat-entries
        repo (seq-remove (lambda (change) (string-search "/" (aref change 0)))
                         (ngit-diff-trees repo (ngit-seq-tree repo original)
                                          (ngit-seq-tree repo head))))))
    (ngit-rebase-delete-labels repo)
    (when ngit-rebase-apply-backend
      (ngit-seq-remove repo "REBASE_HEAD")
      (ngit-seq-remove repo "AUTO_MERGE"))
    (ngit-rebase-finish-autostash repo)
    (let ((quiet (ngit-rebase-value repo "quiet"))
          (refs (ngit-seq-read repo "rebase-merge/update-refs")))
      (unless (or quiet ngit-rebase-apply-backend)
        (ngit-native-write-stderr
         (concat "Successfully rebased and updated " (if (equal ref "detached HEAD") "detached HEAD" ref) ".\n")))
      (when refs
        (require 'ngit-rebase-todo)
        (ngit-rebase-todo-finish-refs repo))
      (when (and ngit-rebase-apply-backend apply-ref)
        (ngit-seq-remove repo "rebase-apply"))
      (ngit-seq-remove repo "rebase-merge"))
    0))

(defun ngit-rebase-rerere (repo)
  "The kept --[no-]rerere-autoupdate as `ngit-rerere' takes it."
  (cdr (assoc (ngit-rebase-value repo "allow_rerere_autoupdate")
              '(("--rerere-autoupdate" . t) ("--no-rerere-autoupdate" . no)))))

(defun ngit-rebase-pick-options (repo)
  "Return the `ngit-seq-pick' options kept in the rebase's state."
  (let ((strategy (ngit-rebase-value repo "strategy_opts"))
        (start 0) (xopts nil))
    (while (and strategy (string-match "\"\\([^\"]*\\)\"" strategy start))
      (push (match-string 1 strategy) xopts)
      (setq start (match-end 0)))
    (list :rerere (ngit-rebase-rerere repo)
          :empty (cond ((ngit-rebase-value repo "keep_redundant_commits") 'keep)
                       ((ngit-rebase-value repo "drop_redundant_commits") 'drop))
          :signoff (and (ngit-rebase-value repo "signoff") t)
          ;; Without a saved option git replays with --no-gpg-sign.
          :sign-option (if (ngit-rebase-value repo "gpg_sign_opt") 'yes 'no)
          :sign-key (ngit-rebase-sign-key (ngit-rebase-value repo "gpg_sign_opt"))
          :strategy (ngit-rebase-value repo "strategy")
          :xopts (nreverse xopts))))

(defun ngit-rebase-commands (text &optional typed)
  "Return the command lines of the todo or done file TEXT.
The command names are the long ones unless TYPED is non-nil."
  (mapcar (lambda (line)
            (if typed line
            (if (and (> (length line) 1) (eq (aref line 1) ?\s))
                (let ((word (assq (aref line 0)
                                  '((?p . "pick") (?r . "reword") (?e . "edit") (?s . "squash")
                                    (?f . "fixup") (?d . "drop") (?x . "exec") (?u . "update-ref")))))
                  (if word (concat (cdr word) (substring line 1)) line))
              (if (equal line "b") "break" line))))
          (seq-remove (lambda (line) (string-match-p "\\`[ \t\r]*\\(?:[#;]\\|\\'\\)" line))
                      (split-string (or text "") "\n" t))))

(defun ngit-rebase-todo-rest (text)
  "TEXT, a todo file, after its first command line; the rest is as typed."
  (let ((start 0) found)
    (while (and (not found) (< start (length text)))
      (let* ((end (or (string-search "\n" text start) (length text))))
        (setq found (ngit-rebase-commands (substring text start end))
              start (min (length text) (1+ end)))))
    (substring text start)))

(defun ngit-rebase-lines (lines)
  (mapconcat (lambda (line) (concat line "\n")) lines ""))

(defun ngit-rebase-command-hex (line)
  (cadr (split-string line " " t)))

(defun ngit-rebase-todo-lines (repo commits execs)
  "The todo lines picking COMMITS, each followed by the EXECS."
  (let (out)
    (dolist (hex commits)
      (progn
        (push (concat "pick " hex " " (ngit--subject-of repo hex)
                      (if (equal (ngit-seq-tree repo hex) (ngit-seq-parent-tree repo hex))
                          (progn (require 'ngit-editor)
                                 (concat " " (ngit-editor-comment repo) " empty"))
                        ""))
              out))
      (dolist (command execs) (push (concat "exec " command) out)))
    (nreverse out)))

(defun ngit-rebase-exec (repo command quiet)
  "Run the todo command `exec COMMAND'; return 1 to stop the rebase."
  (require 'ngit-hook)
  (require 'ngit-exec-path)
  (ngit-exec-path-setup)
  (unless quiet (ngit-native-write-stderr (concat "Executing: " command "\n")))
  (ngit--flush)
  (let* ((argv (if (string-match-p "[]|&;<>()$`\\\"' \t*?[#~=%]" command)
                   (list "/bin/sh" "-c" command command)
                 (list "/bin/sh" "-c"
                       "command -v \"$0\" >/dev/null 2>&1 && exec \"$0\"; echo \"error: cannot run $0: No such file or directory\" >&2; exit 127"
                       command)))
         (status (ngit-transport-run-command
                  argv (ngit-hook--env-apply process-environment (ngit-hook--repository-env repo))
                  (ngit--hook-cwd repo) nil nil t))
         (failed (not (eql status 0))))
    (aset repo 4 nil)
    (let* ((unstaged (seq-remove (lambda (c) (= (aref c 2) ngit-mode-gitlink))
                                 (ngit-wt-changes repo nil t)))
           (staged (ngit-diff-tree-index repo (ngit-seq-tree repo (ngit-resolve-ref repo "HEAD"))))
           (dirty (or unstaged staged)))
      (when unstaged
        (ngit-native-write-stderr "error: cannot rebase: You have unstaged changes.\n"))
      (when staged
        (ngit-native-write-stderr
         (concat (if unstaged "error: additionally, your" "error: cannot rebase: Your")
                 " index contains uncommitted changes.\n")))
      (cond
       (failed
        (ngit-native-write-stderr
         (concat "warning: execution failed: " command "\n"
                 (if dirty "and made changes to the index and/or the working tree.\n" "")
                 "You can fix the problem, and then run\n\n  git rebase --continue\n\n\n"))
        1)
       (dirty
        (ngit-native-write-stderr
         (concat "warning: execution succeeded: " command
                 "\nbut left changes to the index and/or the working tree.\n"
                 "Commit or stash your changes, and then run\n\n  git rebase --continue\n\n\n"))
        1)
       (t 0)))))

(defun ngit-rebase-fast-forward (repo hex head)
  "Move HEAD to HEX, its child; refuse to lose anything in the work tree."
  (let ((ours (ngit-seq-tree repo head)))
    (require 'ngit-merge-tree)
    (ngit-merge-apply repo (ngit-merge-trees repo ours ours (ngit-seq-tree repo hex)
                                             "HEAD" (ngit-abbrev repo hex))
                      ours 'rebase)
    (ngit-seq-remove repo "AUTO_MERGE")
    (ngit-update-head repo hex head (ngit-ident repo "COMMITTER")
                      (concat (ngit-rebase-action) ": fast-forward"))))

(defun ngit-rebase-reschedule-hint (line)
  (ngit-native-write-stderr
   (concat "hint: Could not execute the todo command\nhint:\nhint:     " line
           "\nhint:\nhint: It has been rescheduled; To edit the command before continuing, please\n"
           "hint: edit the todo list first:\nhint:\nhint:     git rebase --edit-todo\n"
           "hint:     git rebase --continue\n")))

(defun ngit-rebase-guard-step (repo line todo step)
  "Call STEP for the command LINE; return its status.
A refusal which left HEAD and the index alone puts the command back:
TODO is the list as it was before LINE was taken from it.
A signing failure also puts it back after staging the replayed changes."
  (let* ((head (ngit-resolve-ref repo "HEAD"))
         (staged (ngit-diff-tree-index repo (ngit-seq-tree repo head)))
         (ngit-sign--hint-emitted nil))
    (condition-case err
        (funcall step)
      (ngit-fatal
       (when (and (boundp 'ngit-sign--config-error) ngit-sign--config-error)
         (signal (car err) (cdr err)))
       (unless (and (equal head (ngit-resolve-ref repo "HEAD"))
                    (or ngit-sign--hint-emitted
                        (equal staged (ngit-diff-tree-index repo (ngit-seq-tree repo head)))))
         (signal (car err) (cdr err)))
       (ngit--flush)
       (unless (equal (cadr err) "")
         (ngit-native-write-stderr (concat (cadr err) "\n")))
       (unless ngit-sign--hint-emitted
         (ngit-rebase-reschedule-hint (or (car (ngit-rebase-commands todo t)) line)))
       (when (string-match "\\`[a-z]+ \\(?:-[cC] \\)?\\([0-9a-f]\\{40,\\}\\)" line)
         (ngit--merge-write repo "REBASE_HEAD" (concat (match-string 1 line) "\n")))
       ;; git drops the blank lines before the command it keeps.
       (ngit-rebase-write repo "git-rebase-todo" (replace-regexp-in-string "\\`\n+" "" todo))
       1)
      ;; Any other failure is reported by the caller; keep the command.
      (error
       (when (equal head (ngit-resolve-ref repo "HEAD"))
         ;; git drops the blank lines before the command it keeps.
       (ngit-rebase-write repo "git-rebase-todo" (replace-regexp-in-string "\\`\n+" "" todo)))
       (signal (car err) (cdr err))))))

(defvar ngit-rebase-reflog-prefix nil
  "What the last `pick' or `reset' logged; git commits a merge under it.")

(defun ngit-rebase--patch-worktree-blob (repo path mode blob)
  "Use the worktree copy only if it already contains BLOB's stored bytes."
  (when (and blob (ngit--regular-mode-p mode))
    (let* ((ngit--attr-worktree-overlay-cache ngit-merge--capture-stat-attrs)
           (ngit--attr-skip-index nil)
           (conversion (ngit--conversion-path-attrs #'ngit-attr-stack repo path t)))
      ;; A path with conversion may have different bytes in the worktree.
      (unless conversion
        (let ((entry (ngit-index-lookup (ngit-index-entries repo) path)))
          (when (and entry (= (aref entry 3) 0) (= (aref entry 2) mode)
                     (equal (aref entry 1) blob))
            (condition-case nil
                (let ((stat (ngit-wt-lstat path)))
                  (when (and stat (= (ngit-wt-mode stat) mode))
                    (let ((data (ngit-wt-read path (aref stat 2))))
                      (when (equal (ngit-hash-blob data) blob) data))))
              (error nil))))))))

(defvar ngit-rebase-apply-backend nil
  "Non-nil while replaying a simple non-interactive apply-backend rebase.")

(defvar ngit-rebase-keep-base nil
  "Non-nil while a rebase selected --keep-base.")

(defun ngit-rebase-write-stop-patch (repo hex)
  "Save the nonrecursive patch for a replay stopped at HEX."
  (let ((ngit--out nil)
        (ngit--attr-skip-index t)
        (ngit-diff--worktree-blob-reader
         (and (hash-table-p ngit-merge--capture-stat-attrs)
              #'ngit-rebase--patch-worktree-blob))
        (ngit-diff--side-attribute-caches
         (vector (make-hash-table :test 'equal) (make-hash-table :test 'equal)))
        (parents (ngit-commit-parents repo hex)))
    (when (= (length parents) 1)
      (dolist (change (ngit-diff-trees repo (ngit-seq-tree repo (car parents))
                                     (ngit-seq-tree repo hex)))
        (unless (string-search "/" (aref change 0))
          (ngit--emit-patch repo change 3))))
    (ngit-rebase-write repo "patch" (apply #'concat (nreverse ngit--out)))))

(defun ngit-rebase-run (repo lines &optional force)
  "Run the todo LINES of the rebase in progress."
  (let ((pick (ngit-rebase-pick-options repo))
        (no-ff (or force (ngit-rebase-value repo "signoff")
                   (ngit-rebase-value repo "cdate_is_adate")
                   (ngit-rebase-value repo "ignore_date")))
        (verbose (ngit-rebase-value repo "verbose"))
        (number (string-to-number (or (ngit-rebase-value repo "msgnum") "0")))
        (total (string-to-number (ngit-rebase-value repo "end")))
        (status 0)
        (ngit-rebase-reflog-prefix nil))
    ;; A forced rebase with nothing to pick still runs the todo's noop.
    (when (and force (not lines)
               (not (ngit-rebase-value repo "quiet")))
      (ngit-native-write-stderr (concat "Rebasing (1/1)" (if verbose "\n" "\r"))))
    (while (and lines (eql status 0))
      (let* ((ngit-merge--capture-stat-attrs t)
             (line (pop lines))
             (todo (or (ngit-seq-read repo "rebase-merge/git-rebase-todo") ""))
             (rest (ngit-rebase-todo-rest todo))
             (line (if (string-match-p "\\`[a-z-]+ \\(?:-[cC] \\)?[0-9a-f]\\{4,39\\}\\(?: \\|\\'\\)" line)
                       ;; Typed by hand and left in the list.
                       (progn (require 'ngit-rebase-todo)
                              (caar (ngit-rebase-todo-read repo line t)))
                     line))
             (exec (and (string-prefix-p "exec " line) (substring line 5))))
        (setq number (1+ number))
        (ngit-rebase-write repo "git-rebase-todo"
                           (replace-regexp-in-string "\n\n+\\'" "\n" rest))
        ;; Comments and blank lines go to `done' with the command after them.
        (ngit-write-file (ngit--merge-file repo "rebase-merge/done")
                         (ngit-refname-bytes
                          (let ((taken (substring todo 0 (- (length todo)
                                                            (length rest)))))
                            (cond ((equal taken "") (concat line "\n"))
                                  ((string-suffix-p "\n" taken) taken)
                                  (t (concat taken "\n")))))
                         nil t)
        (ngit-rebase-write repo "msgnum" (format "%d\n" number))
        (unless (ngit-rebase-value repo "quiet")
          (ngit-native-write-stderr
           (format "Rebasing (%d/%d)%s" number total (if verbose "\n" "\r"))))
        (dolist (name '("AUTO_MERGE" "REBASE_HEAD" "rebase-merge/message"
                        "rebase-merge/author-script"
                        "rebase-merge/stopped-sha" "rebase-merge/patch"
                        "rebase-merge/amend"))
          (ngit-seq-remove repo name))
        (when (string-match "\\`\\(pick\\|reword\\|edit\\|squash\\|fixup\\) " line)
          (setq ngit-rebase-reflog-prefix
                (concat (ngit-rebase-action) " (" (match-string 1 line) ")")))
        (cond
         (exec
          (setq status (ngit-rebase-exec repo exec (ngit-rebase-value repo "quiet")))
          (when (and (/= status 0) (ngit-rebase-value repo "reschedule-failed-exec"))
            (ngit-rebase-reschedule-hint (or (car (ngit-rebase-commands todo t)) line))
            (ngit-rebase-write repo "git-rebase-todo" todo))
          ;; An exec may have rewritten the todo list.
          (setq lines (ngit-rebase-commands (ngit-seq-read repo "rebase-merge/git-rebase-todo"))
                total (+ number (length lines))))
         (t
          (setq status
                (ngit-rebase-guard-step
                 repo line todo
                 (lambda ()
                   (if (not (string-prefix-p "pick " line))
                       (progn (require 'ngit-rebase-todo)
                              (setq status (ngit-rebase-todo-step repo line pick no-ff)))
                     (let* ((hex (ngit-rebase-command-hex line)) (c (ngit-seq-commit-object repo hex))
                 (head (ngit-resolve-ref repo "HEAD")))
            (ngit-rebase-write repo "author-script" (ngit-rebase-author-script (ngit--c-author c)))
            (cond
             ((and (not no-ff) (ngit-rebase-in-place-p repo hex head))
              (ngit-rebase-fast-forward repo hex head))
             (t (setq status (ngit-seq-pick repo hex "cherry-pick" pick t))))
            (if (= status 2)
                ;; A commit hook failure reschedules the command without
                ;; converting it into a patch-conflict stop.
                (setq status 1)
              (when (/= status 0)
                (ngit-rebase-write repo "stopped-sha" (concat hex "\n"))
                (ngit--merge-write repo "REBASE_HEAD" (concat hex "\n"))
                (ngit-rebase-write repo "message" (ngit-seq-read repo "MERGE_MSG"))
                (ngit-rebase-write-stop-patch repo hex)
                (ngit-native-write-stderr
                 (concat "Could not apply " (ngit-abbrev repo hex) "... "
                         (substring line (min (length line) (+ 6 (length hex)))) "\n"))))
            (when (= status 0)
              (require 'ngit-rebase-todo)
              (ngit-rebase-todo-rewritten repo hex))))
                   status)))))))
    ;; The legacy strategies leave no AUTO_MERGE.
    (when (member (ngit-seq-read repo "rebase-merge/strategy") '("recursive\n" "subtree\n"))
      (ngit-seq-remove repo "AUTO_MERGE"))
    (cond ((eq status 'stop) 0)
          ((= status 0) (ngit-rebase-finish repo))
          (t status))))

(defun ngit-rebase-template-line (repo line)
  (concat "   "
          (if (string-prefix-p "pick " line)
              (let* ((name (ngit-rebase-command-hex line))
                     (hex (and name (ngit-rev-try repo name))))
                (if hex
                    (concat "pick " (ngit-abbrev repo hex) (substring line (+ 5 (length name))))
                  line))
            (let ((hex (and (string-prefix-p "update-ref " line)
                            (ngit-resolve-ref repo (substring line 11)))))
              (cond (hex (concat "update-ref " (ngit-abbrev repo hex) " "))
                    ((string-match "\\`\\(?:edit\\|reword\\|squash\\|fixup\\|drop\\|[erdsf]\\) \\([0-9a-f]\\{40,\\}\\)" line)
                     (concat (substring line 0 (match-beginning 1))
                             (ngit-abbrev repo (match-string 1 line))
                             (substring line (match-end 1))))
                    ((and (string-match "\\`\\([^ ]+\\) \\([^ ]+\\)\\(?: \\(.*\\)\\)?\\'" line)
                          (not (member (match-string 1 line) '("exec" "x" "label" "l"))))
                     (let* ((command (match-string 1 line)) (name (match-string 2 line))
                            (rest (or (match-string 3 line) ""))
                            (found (ngit-rev-try repo name)))
                       (if found (concat command " " (ngit-abbrev repo found) " " rest) line)))
                    (t line))))
          "\n"))

(defun ngit-rebase-continue-template (repo message author)
  "Build commit.c's unchanged editor template for a resolved rebase."
  (require 'ngit-rebase-todo)
  (let* ((done (ngit-rebase-commands (ngit-seq-read repo "rebase-merge/done") t))
         (todo (ngit-rebase-commands (ngit-seq-read repo "rebase-merge/git-rebase-todo") t))
         (ref (ngit-rebase-value repo "head-name"))
         (onto (ngit-abbrev repo (ngit-rebase-value repo "onto")))
         (count (length done)) (n (length todo)) (lines nil)
         (picked (ngit-resolve-ref repo "CHERRY_PICK_HEAD"))
         (st (ngit-status-collect repo))
         (a (car (ngit--split-ident author)))
         (committer (car (ngit--split-ident (ngit-ident repo "COMMITTER")))))
    (push (concat "interactive rebase in progress; onto " onto "\n"
                  (if (= count 1) "Last command done (1 command done):\n"
                    (format "Last commands done (%d commands done):\n" count))) lines)
    (dolist (line (last done (min count 2)))
      (push (ngit-rebase-template-line repo line) lines))
    (if (= n 0) (push "No commands remaining.\n" lines)
      (push (format "Next command%s to do (%d remaining command%s):\n"
                    (if (= n 1) "" "s") n (if (= n 1) "" "s")) lines)
      (dolist (line (seq-take todo 2))
        (push (ngit-rebase-template-line repo line) lines)))
    (push (concat (if (file-exists-p (ngit--merge-file repo "MERGE_MSG"))
                      "You are currently rebasing branch '"
                    "You are currently editing a commit while rebasing branch '") (if (string-prefix-p "refs/heads/" ref) (substring ref 11) ref)
                  "' on '" onto "'.\n\n") lines)
    (when (plist-get st :staged)
      (push "Changes to be committed:\n" lines)
      (dolist (change (plist-get st :staged))
        (push (ngit--status-line (aref change 1) (aref change 0) (aref change 8) "") lines))
      (push "\n" lines))
    (when (plist-get st :untracked)
      (push "Untracked files:\n" lines)
      (let ((ngit--out nil))
        (ngit--status-other-names repo (plist-get st :untracked))
        (push (apply #'concat (nreverse ngit--out)) lines))
      (push "\n" lines))
    (concat (string-trim-right message "\n+") "\n"
            (ngit-rebase-todo-comment
             repo
           (concat
            (if picked "#\n# It looks like you may be committing a cherry-pick.\n# If this is not correct, please run\n#\tgit update-ref -d CHERRY_PICK_HEAD\n# and try again.\n\n" "")
            (if (equal (ngit-config-get repo "commit.cleanup") "scissors")
                (concat "\n# ------------------------ >8 ------------------------\n"
                        "# Do not modify or remove the line above.\n"
                        "# Everything below it will be ignored.\n#\n")
              (concat "\n# Please enter the commit message for your changes. Lines starting\n"
                      "# with '" (ngit-editor-comment repo)
                      "' will be ignored, and an empty message aborts the commit.\n#\n"))
            (let ((when (and (or picked (ngit-rebase-value repo "amend"))
                             (ngit--split-ident author))))
              (concat (if (equal a committer) "" (concat "# Author:    " a "\n"))
                      (if when (concat "# Date:      " (ngit-format-date (nth 1 when) (nth 2 when)) "\n") "")
                      (if (and (equal a committer) (not when)) "" "#\n")))
            (mapconcat (lambda (line) (concat "#" (if (or (equal line "") (string-prefix-p "\t" line)) "" " ") line "\n"))
                       (butlast (split-string (apply #'concat (nreverse lines)) "\n")) ""))))))

(defun ngit-rebase-resume-apply (repo control)
  (require 'ngit-patch-am)
  (let ((ref (ngit-seq-value repo "rebase-apply/head-name"))
        (onto (ngit-seq-value repo "rebase-apply/onto"))
        (original (ngit-seq-value repo "rebase-apply/orig-head"))
        (ngit-am-allow-rebase t))
    (ngit-cmd-am repo (list control))
    (ngit-rebase-finish repo ref onto original)))

(defun ngit-rebase-control (repo control)
  (unless (file-directory-p (ngit--merge-file repo "rebase-merge"))
    (ngit--die "fatal: no rebase in progress"))
  (let* ((ngit-rebase-apply-backend
         (file-directory-p (expand-file-name "rebase-apply" (ngit-repo-gitdir repo))))
        (head (ngit-resolve-ref repo "HEAD"))
        (original (ngit-rebase-value repo "orig-head"))
        (ref (ngit-rebase-value repo "head-name")))
    (cond
     ((and ngit-rebase-apply-backend (equal control "--continue"))
      (require 'ngit-patch-am)
      (when (or (aref (ngit-read-index repo) 9) (ngit-wt-changes repo t))
        (let ((last nil))
          (dolist (entry (append (ngit-index-entries repo) nil))
            (when (and (> (aref entry 3) 0) (not (equal (aref entry 0) last)))
              (setq last (aref entry 0))
              (ngit--emit last ": needs merge\n"))))
        (ngit--emit "You must edit all merge conflicts and then\nmark them as resolved using git add\n")
        (ngit--die-with 1 ""))
      (ngit-rebase-resume-apply repo control))
     ((and ngit-rebase-apply-backend (equal control "--skip"))
      (ngit-rebase-resume-apply repo control))
     ((equal control "--edit-todo")
      (when ngit-rebase-apply-backend
        (ngit--die "fatal: The --edit-todo action can only be used during interactive rebase."))
      (require 'ngit-rebase-todo)
      (ngit-rebase-todo-edit repo))
     ((equal control "--show-current-patch")
      (unless (ngit-resolve-ref repo "REBASE_HEAD")
        (ngit--die-with 1 "fatal: bad revision 'REBASE_HEAD'"))
      (require 'ngit-show)
      (ngit-cmd-show repo '("REBASE_HEAD"))
      0)
     ((equal control "--quit")
      (ngit-rebase-delete-labels repo)
      (ngit-rebase-finish-autostash repo t)
      (if ngit-rebase-apply-backend
          (progn
            (ngit-rerere-clear repo)
            (ngit-seq-remove repo "rebase-apply"))
        (ngit-seq-remove repo "rebase-merge"))
      0)
     ((equal control "--abort")
      (ngit-rerere-clear repo)
      (require 'ngit-rebase-todo)
      (ngit-rebase-todo-check-reset repo original (concat "move back to " original))
      (ngit--switch-protect-untracked repo nil (ngit-seq-tree repo original) "rebase")
      (ngit--reset-hard repo (ngit-seq-tree repo original) original)
      (unless (or (equal ref "detached HEAD") (equal (ngit-resolve-ref repo ref) original))
        (ngit--write-ref repo ref original (ngit-resolve-ref repo ref) (concat "rebase (abort): returning to " ref)))
      (ngit--switch-write-head repo (unless (equal ref "detached HEAD") ref) original head
                               (concat "rebase (abort): returning to "
                                       (if (equal ref "detached HEAD") original ref)))
      (ngit-seq-clear repo) (ngit-seq-remove repo "REBASE_HEAD")
      (ngit-rebase-delete-labels repo)
      (ngit-rebase-finish-autostash repo)
      (when ngit-rebase-apply-backend
        (ngit-seq-remove repo "rebase-apply"))
      (ngit-seq-remove repo "rebase-merge") 0)
     (t
      (require 'ngit-rebase-todo)
      (if (equal control "--skip")
          (progn
            (ngit-rerere-clear repo)
            (ngit-seq-remove repo "AUTO_MERGE")
            (ngit-rebase-todo-check-reset repo head "discard worktree changes")
            (ngit--switch-protect-untracked repo nil (ngit-seq-tree repo head) "rebase")
            (ngit--reset-hard repo (ngit-seq-tree repo head) head) (ngit-seq-clear repo)
            (unless ngit-rebase-apply-backend
              (ngit-rebase-todo-reload repo))
            (ngit-rebase-todo-skip-chain repo))
        (when (or (aref (ngit-read-index repo) 9) (ngit-wt-changes repo t))
          (let ((last nil))
            (dolist (e (append (ngit-index-entries repo) nil))
              (when (and (> (aref e 3) 0) (not (equal (aref e 0) last)))
                (setq last (aref e 0))
                (ngit--emit last ": needs merge\n"))))
          (ngit--emit "You must edit all merge conflicts and then\nmark them as resolved using git add\n")
          (ngit--die-with 1 ""))
        (unless ngit-rebase-apply-backend
          (ngit-rebase-todo-reload repo))
        (require 'ngit-rebase-todo)
        ;; An octopus merge leaves several parents in MERGE_HEAD.
        (when (and (ngit-seq-read repo "MERGE_HEAD")
                   (ngit-diff-tree-index repo (ngit-seq-tree repo head)))
          (require 'ngit-rebase-merges)
          (ngit-rebase-merges-continue repo)
          (setq head (ngit-resolve-ref repo "HEAD")))
        (when (and (not ngit-rebase-apply-backend)
                   (ngit-rebase-todo-continue repo))
          (setq head (ngit-resolve-ref repo "HEAD")))
        (let* ((hex (ngit-rebase-value repo "stopped-sha"))
               (option (ngit-rebase-value repo "gpg_sign_opt"))
               (sign (if option (ngit-seq-sq-quote option) "")))
          (when (and (not (ngit-rebase-value repo "message"))
                     (ngit-diff-tree-index repo (ngit-seq-tree repo head)))
            (ngit--die-with
             1 (concat "error: you have staged changes in your working tree\n"
                       "If these changes are meant to be squashed into the previous commit, run:\n\n"
                       "  git commit --amend " sign "\n\n"
                       "If they are meant to go into a new commit, run:\n\n"
                       "  git commit " sign "\n\n"
                       "In both cases, once you're done, continue with:\n\n"
                       "  git rebase --continue\n")))
          (when (and hex (ngit-diff-tree-index repo (ngit-seq-tree repo head)))
            (when ngit-rebase-apply-backend
              (ngit--emit (concat "Applying: "
                                  (ngit--subject-of repo hex) "\n")))
            (let* ((message (if ngit-rebase-apply-backend
                                (concat (ngit--subject-of repo hex) "\n")
                              (ngit-rebase-value repo "message")))
                   (author (ngit--c-author (ngit-seq-commit-object repo hex)))
                   (template (unless ngit-rebase-apply-backend
                               (ngit-rebase-continue-template repo message author)))
                   (hook-root (aref (ngit--hook-root-info repo) 0))
                   (saved-author-env
                    (and hook-root
                         (mapcar (lambda (name) (cons name (getenv name)))
                                 '("GIT_AUTHOR_NAME" "GIT_AUTHOR_EMAIL" "GIT_AUTHOR_DATE"))))
                   (status (ngit-seq-commit repo hex "cherry-pick" message
                                            ngit-rebase-apply-backend t t template nil
                                            (if (ngit-rebase-value repo "gpg_sign_opt") 'yes 'no)
                                            (ngit-rebase-sign-key
                                             (ngit-rebase-value repo "gpg_sign_opt"))
                                            'rebase)))
              (dolist (entry saved-author-env)
                (ngit-hook-setenv (car entry) (cdr entry)))
              (unless (= status 0)
                (ngit--die-with 1 "error: could not commit staged changes.")))))
        (let ((hex (ngit-rebase-value repo "stopped-sha")))
          (when (and hex ngit-rebase-apply-backend
                     (not (ngit-diff-tree-index repo (ngit-seq-tree repo head))))
            (ngit--emit (concat "Applying: " (ngit--subject-of repo hex) "\n"
                                "No changes - did you forget to use 'git add'?\n"
                                "If there is nothing left to stage, chances are that something else\n"
                                "already introduced the same changes; you might want to skip this patch.\n"))
            (let ((ngit-rebase-apply-backend nil))
              (ngit-seq-conflict-hint repo "am" nil t))
            (ngit--die-with 1 "")))
        ;; An empty pick halted by --empty=stop is dropped by continuing.
        (when (ngit-seq-value repo "CHERRY_PICK_HEAD")
          (ngit-ref-delete-state repo "CHERRY_PICK_HEAD")
          (ngit-seq-remove repo "MERGE_MSG")))
      ;; Continuing or skipping a stopped pick counts it as rewritten.
      (let ((hex (ngit-rebase-value repo "stopped-sha")))
        (when (and hex (not ngit-rebase-apply-backend))
          (ngit-rebase-todo-rewritten repo hex)))
      (when (equal control "--continue")
        (ngit-seq-remove repo "MERGE_MSG"))
      (let* ((todo (ngit-seq-read repo "rebase-merge/git-rebase-todo"))
             (lines (ngit-rebase-commands todo)))
        ;; Walking comments left by an edited todo clears the previous stop.
        (when (and todo (not (equal todo "")) (null lines))
          (ngit-seq-remove repo "REBASE_HEAD"))
        (let* ((autostash (ngit-rebase-value repo "autostash"))
               (status (ngit-rebase-run repo lines)))
          ;; Applying the autostash records an AUTO_MERGE of its own.
          (when (and (equal control "--skip") (eql status 0) (not autostash)
                     (not (seq-some
                           (lambda (line)
                             (and (string-match-p
                                   "\\`\\(?:pick\\|p\\|reword\\|r\\|edit\\|e\\|squash\\|s\\|fixup\\|f\\|drop\\|d\\) " line)
                                  (not (string-match-p " # empty\\(?:[ \t].*\\)?\\'" line))))
                           lines)))
            (ngit-seq-remove repo "AUTO_MERGE"))
          status))))))

;;;###autoload
(defun ngit-rebase-head-ref (repo)
  "The branch HEAD names, or nil when it is detached."
  (let ((raw (ngit-read-ref repo "HEAD")))
    (and (string-prefix-p "ref: " raw) (substring raw 5))))

(defun ngit-rebase-plain-backup (repo lines todo help update-refs)
  "The backup of the list TODO, of LINES and HELP, of a rebase without -i."
  (if (not (or update-refs
               (seq-some (lambda (name) (ngit-config-get repo name))
                         '("rebase.abbreviatecommands" "rebase.missingcommitscheck"
                           "core.commentchar" "core.commentstring"))))
      (concat todo help)
    (require 'ngit-rebase-todo)
    (concat (if lines (ngit-rebase-todo-display repo lines t) todo)
            (ngit-rebase-todo-comment repo (ngit-rebase-todo-help-text repo help)))))

(defun ngit-rebase-range (repo upstream original)
  "The revisions named in the todo list's help; --root has no UPSTREAM."
  (concat (if upstream (concat (ngit-abbrev repo upstream) "..") "")
          (ngit-abbrev repo original)))

(defun ngit-rebase-squash-onto (repo)
  "Write the empty commit a `rebase --root' without --onto starts from."
  (ngit-hex
   (ngit-write-object
    repo "commit"
    (ngit-i18n-commit-object
     repo (concat "tree " ngit-hash-empty-tree "\nauthor " (ngit-ident repo "AUTHOR")
                  "\ncommitter " (ngit-ident repo "COMMITTER") "\n\n")))))

(defun ngit-rebase-merges-mode (value)
  (cond ((equal value "rebase-cousins") 'rebase-cousins)
        ((equal value "no-rebase-cousins") 'no-rebase-cousins)
        (t (ngit--die "fatal: Unknown rebase-merges mode: %s" value))))

(defun ngit-rebase-config-merges (repo)
  "The mode rebase.rebaseMerges asks for."
  (let ((value (ngit-config-get repo "rebase.rebasemerges")))
    (cond ((null value) (and (ngit-config-bool repo "rebase.rebasemerges" nil) 'no-rebase-cousins))
          ((member (downcase value) '("true" "yes" "on" "1")) 'no-rebase-cousins)
          ((member (downcase value) '("false" "no" "off" "0" "")) nil)
          (t (ngit-rebase-merges-mode value)))))

(defun ngit-rebase-locked (repo apply-backend)
  "Give up a rebase which cannot check out its base because of index.lock."
  (ngit-seq-remove repo "rebase-merge")
  (condition-case err
      (ngit-lock (ngit-index-file repo))
    (ngit-fatal
     (ngit--die-with 1 "error: %s\nerror: %s detach HEAD"
                     (string-remove-prefix "fatal: " (cadr err))
                     (if apply-backend "Could not" "could not")))))

(defun ngit-cmd-rebase (repo args)
  (when (equal args '("-h")) (ngit--option-help "rebase"))
  (unless (ngit-repo-toplevel repo)
    (ngit--die "fatal: this operation must be run in a work tree"))
  (catch 'ngit-rebase-default-stop
   (let ((onto-name nil) (control nil) (names nil) (no-verify nil) (rerere nil)
        (quiet nil) (alone (null (cdr args))) (autostash 'config)
        (force nil) (force-rebase-option nil) (signoff nil) (cdate nil) (idate nil) (keep-base nil)
        (verbose nil) (stat (ngit-config-bool repo "rebase.stat" nil))
        (strategy nil) (xopts nil) (ignore-space nil) (whitespace nil) (invalid-am-option nil)
        (backend-type nil)
        (apply-context nil) (empty-modes nil)
        (execs nil) (empty nil) (allow-empty-message nil) (keep-empty t)
        (reapply 'unset) (reapply-explicit nil) (root nil)
        (sign-option nil) (sign-key nil)
        (interactive nil) (fork-point nil) (fork-point-explicit nil)
        (used-default-upstream nil) (apply-explicit nil) (apply-option nil)
        (apply-requested nil) (merge-requested nil) (empty-explicit nil)
        (keep-empty-explicit nil) (autosquash-explicit nil) (update-refs-explicit nil)
        (apply-backend (equal (ngit-config-get repo "rebase.backend") "apply"))
        (rebase-merges 'config) (rebase-merges-explicit nil) (rebase-merges-seen nil)
        (autosquash 'config) (update-refs 'config) (reschedule 'config) (reschedule-explicit nil))
    (while args
      (setq args (ngit--short-options args "rebase" "qvnfmi" "sXxC" 
                                      '((?r . "--rebase-merges") (?S . "--gpg-sign"))))
      (let ((arg (pop args)))
        (cond ((equal arg "-h") (ngit--option-help "rebase"))
              ((equal arg "--onto") (setq onto-name (or (pop args) (ngit--option-missing "rebase" "--onto"))))
              ((string-prefix-p "--onto=" arg) (setq onto-name (substring arg 7)))
              ((member arg '("--continue" "--skip" "--abort" "--quit" "--edit-todo"
                             "--show-current-patch"))
               (setq control arg))
              ((member arg '("-i" "--interactive"))
               (setq backend-type (ngit-rebase-choose-backend backend-type 'merge) interactive t))
              ((equal arg "--no-interactive") (setq interactive nil))
              ((equal arg "--autosquash") (setq autosquash t autosquash-explicit t))
              ((equal arg "--no-autosquash") (setq autosquash nil autosquash-explicit t))
              ((equal arg "--update-refs") (setq update-refs t update-refs-explicit t))
              ((equal arg "--no-update-refs") (setq update-refs nil update-refs-explicit t))
              ((equal arg "--reschedule-failed-exec") (setq reschedule t))
              ((equal arg "--no-reschedule-failed-exec") (setq reschedule nil))
              ((or (equal arg "--rebase-merges") (string-prefix-p "-r" arg)
                   (string-prefix-p "--rebase-merges=" arg))
               (setq rebase-merges-seen t)
               (let ((value (cond ((string-prefix-p "--" arg) (substring arg (min 16 (length arg))))
                                  (t (substring arg 2)))))
                 (when (equal arg "--rebase-merges=")
                   (ngit-native-write-stderr
                    "warning: --rebase-merges with an empty string argument is deprecated and will stop working in a future version of Git. Use --rebase-merges without an argument instead, which does the same thing.\n"))
                 (setq rebase-merges-explicit t)
                 (setq rebase-merges (if (equal value "") 'no-rebase-cousins
                                       (ngit-rebase-merges-mode value)))))
              ((equal arg "--no-rebase-merges") (setq rebase-merges nil rebase-merges-explicit t))
              ((equal arg "--autostash") (setq autostash t))
              ((equal arg "--no-autostash") (setq autostash nil))
              ((member arg '("-q" "--quiet")) (setq quiet t verbose nil stat nil))
              ((equal arg "--no-quiet") (setq quiet nil))
              ((member arg '("-v" "--verbose")) (setq verbose t stat t quiet nil))
              ((equal arg "--no-verbose") (setq verbose nil))
              ((equal arg "--stat") (setq stat t))
              ((member arg '("-n" "--no-stat")) (setq stat nil))
              ((member arg '("-f" "--force-rebase" "--no-ff"))
               (setq force t force-rebase-option t))
              ((member arg '("--no-force-rebase" "--ff"))
               (setq force nil force-rebase-option nil))
              ((equal arg "--signoff") (setq signoff t))
              ((equal arg "--no-signoff") (setq signoff nil))
              ((member arg '("-S" "--gpg-sign")) (setq sign-option 'yes sign-key nil))
              ((string-prefix-p "--gpg-sign=" arg)
               (setq sign-option 'yes sign-key (substring arg (length "--gpg-sign="))))
              ((equal arg "--no-gpg-sign") (setq sign-option 'no sign-key nil))
              ((equal arg "--committer-date-is-author-date") (setq cdate t))
              ((equal arg "--no-committer-date-is-author-date") (setq cdate nil))
              ((member arg '("--reset-author-date" "--ignore-date")) (setq idate t))
              ((member arg '("--no-reset-author-date" "--no-ignore-date")) (setq idate nil))
              ((equal arg "--root") (setq root t))
              ((equal arg "--no-root") (setq root nil))
              ((equal arg "--fork-point") (setq fork-point t fork-point-explicit t))
              ((equal arg "--no-fork-point") (setq fork-point nil fork-point-explicit t))
              ((equal arg "--keep-base") (setq keep-base t))
              ((equal arg "--no-keep-base") (setq keep-base nil))
              ;; The merge backend is the only one ngit has.
              ((member arg '("-x" "--exec"))
               (push (or (pop args) (ngit--option-missing "rebase" arg)) execs))
              ((string-prefix-p "--exec=" arg) (push (substring arg 7) execs))
              ((equal arg "--no-exec") (setq execs nil))
              ((or (equal arg "--empty") (string-prefix-p "--empty=" arg))
               (push (if (equal arg "--empty")
                         (or (pop args) (ngit--option-missing "rebase" arg))
                       (substring arg 8))
                     empty-modes)
               (setq empty-explicit t))
              ((equal arg "--allow-empty-message") (setq allow-empty-message t))
              ((equal arg "--keep-empty")
               (setq backend-type (ngit-rebase-imply-merge backend-type arg)
                     keep-empty t keep-empty-explicit (or keep-empty-explicit 'keep-empty)))
              ((equal arg "--no-keep-empty")
               (setq backend-type (ngit-rebase-imply-merge backend-type arg)
                     keep-empty nil keep-empty-explicit (or keep-empty-explicit 'no-keep-empty)))
              ((equal arg "--reapply-cherry-picks") (setq reapply t reapply-explicit t))
              ((equal arg "--no-reapply-cherry-picks") (setq reapply nil reapply-explicit t))
              ((equal arg "--ignore-whitespace") (setq ignore-space t))
              ((equal arg "--no-ignore-whitespace") (setq ignore-space nil))
              ((equal arg "--apply")
               (setq backend-type (ngit-rebase-choose-backend backend-type 'apply)
                     apply-backend t apply-explicit t apply-requested t))
              ((member arg '("-m" "--merge"))
               (setq backend-type (ngit-rebase-choose-backend backend-type 'merge)
                     apply-backend nil apply-explicit nil merge-requested t))
              ((or (equal arg "--whitespace")
                   (string-prefix-p "--whitespace=" arg))
               (setq whitespace
                     (if (equal arg "--whitespace")
                         (or (pop args) (ngit--option-missing "rebase" arg))
                       (substring arg 13))
                     apply-backend t apply-explicit t apply-option t)
               (unless (member whitespace '("nowarn" "warn" "fix" "strip" "error" "error-all"))
                 (unless invalid-am-option
                   (setq invalid-am-option
                         (format "fatal: Invalid whitespace option: '%s'" whitespace)))))
              ((string-prefix-p "-C" arg)
               (let ((value (if (equal arg "-C")
                                (or (pop args) (ngit--option-missing "rebase" arg))
                              (substring arg 2))))
                 (unless (or invalid-am-option (string-match-p "\\`[0-9]*\\'" value))
                   (setq invalid-am-option "fatal: switch `C' expects a numerical value"))
                 (setq apply-context (string-to-number value)
                       apply-backend t apply-explicit t apply-option t)))
              ((member arg '("-s" "--strategy"))
               (setq strategy (or (pop args) (ngit--option-missing "rebase" arg))))
              ((string-prefix-p "--strategy=" arg) (setq strategy (substring arg 11)))
              ((equal arg "--no-strategy") (setq strategy nil))
              ((member arg '("-X" "--strategy-option"))
               (push (or (pop args) (ngit--option-missing "rebase" arg)) xopts))
              ((string-prefix-p "--strategy-option=" arg) (push (substring arg 18) xopts))
              ((equal arg "--no-strategy-option") (setq xopts nil))
              ((string= arg "--no-verify") (setq no-verify t))
              ((member arg '("--rerere-autoupdate" "--no-rerere-autoupdate")) (setq rerere arg))
              ((string= arg "--verify") (setq no-verify nil))
              ((ngit--option-stop-p arg) (setq names (append (reverse args) names) args nil))
              ((equal arg "-") (push arg names))
              ((string-prefix-p "-" arg)
               (or (ngit--option-error "rebase" arg "error: unknown option '%s'"
                                       (string-remove-prefix "--" (string-remove-prefix "-" arg)))
                   (ngit--die "ngit: rebase: unsupported argument %s" arg)))
              (t (push arg names)))))
    (when (and control (not alone)) (ngit--option-help "rebase"))
    ;; git reads the configured mode whatever the command line says.
    (let ((configured (ngit-rebase-config-merges repo)))
      (when (eq rebase-merges 'config) (setq rebase-merges (and (not control) configured))))
    (when (and apply-requested (or merge-requested interactive))
      (ngit--die-with 128 "fatal: apply options and merge options cannot be used together"))
    (dolist (value (nreverse empty-modes))
      (setq empty
            (pcase value
              ("drop" 'drop) ("keep" 'keep) ("stop" 'stop)
              ("ask"
               (ngit-native-write-stderr
                "warning: --empty=ask is deprecated; use '--empty=stop' instead.\n")
               'stop)
              (_ (ngit--die "fatal: unrecognized empty type '%s'; valid values are \"drop\", \"keep\", and \"stop\"."
                            value)))))
    (when (and keep-base onto-name)
      (ngit--die "fatal: options '--keep-base' and '--onto' cannot be used together"))
    (when (and keep-base root)
      (ngit--die "fatal: options '--keep-base' and '--root' cannot be used together"))
    (when (and root fork-point)
      (ngit--die "fatal: options '--root' and '--fork-point' cannot be used together"))
    (when invalid-am-option (ngit--die "%s" invalid-am-option))
    (when (eq autosquash 'config)
      (setq autosquash (ngit-config-bool repo "rebase.autosquash" nil)))
    (when (eq update-refs 'config)
      (setq update-refs (ngit-config-bool repo "rebase.updaterefs" nil)))
    (setq reschedule-explicit (not (eq reschedule 'config)))
    (when (eq reschedule 'config)
      (setq reschedule (ngit-config-bool repo "rebase.reschedulefailedexec" nil)))
    (setq execs (nreverse execs))
    (dolist (command execs)
      (when (string-search "\n" command)
        (ngit--die-with 1 "error: exec commands cannot contain newlines"))
      (when (string-match-p "\\`[ \t\r\f\v]*\\'" command)
        (ngit--die-with 1 "error: empty exec command")))
    (unless empty (setq empty (cond (interactive 'stop) (execs 'keep) (t 'drop))))
    (when (eq reapply 'unset) (setq reapply keep-base))
    (setq xopts (nreverse xopts))
    (when (file-exists-p (ngit--merge-file repo "rebase-apply/applying"))
      (ngit--die "fatal: It looks like 'git am' is in progress. Cannot rebase."))
    (when (or signoff cdate idate) (setq force t))
    (when (and apply-option (or merge-requested (and ignore-space (not apply-requested))))
      (ngit--die-with 128 "fatal: apply options and merge options cannot be used together"))
    (when (eq (ngit-rebase-check-backend
             apply-backend apply-explicit apply-requested
             `((no-reapply . ,(and (not keep-base) reapply-explicit (not reapply)))
               (reapply . ,(and (not keep-base) reapply-explicit reapply))
               (rebase-merges-config . ,(and apply-explicit (not rebase-merges-explicit)
                                              rebase-merges))
               (rebase-merges . ,(and rebase-merges-explicit rebase-merges))
               (update-refs-option . ,(and update-refs-explicit update-refs))
               (update-refs-config . ,(and apply-explicit (not update-refs-explicit) update-refs))
               (autosquash-option . ,(and autosquash-explicit autosquash))
               (reschedule . ,(and apply-explicit reschedule-explicit reschedule))
               (empty . ,empty-explicit)
               (keep-empty . ,(eq keep-empty-explicit 'keep-empty))
               (no-keep-empty . ,(eq keep-empty-explicit 'no-keep-empty))
               (exec . ,execs)
               (root . ,(and root (not onto-name)))
               (ignore-date . ,(and interactive idate))
               (strategy . ,strategy)
               (strategy-option . ,xopts)
               (interactive . ,interactive)
               (ignore-whitespace . ,(and ignore-space (not apply-requested)))))
              'merge)
      (setq apply-backend nil))
    (when apply-backend
      (setq rebase-merges nil update-refs nil autosquash nil))
    (when (and (not interactive) (not autosquash-explicit))
      (setq autosquash nil))
    (when ignore-space (setq xopts (append xopts (list "ignore-space-change"))))
    (when (and apply-backend (not empty-explicit)) (setq empty nil))
    (when (and apply-backend force-rebase-option)
      (setq keep-empty t empty 'stop))
    (if control (ngit-rebase-control repo control)
      (when (or (file-directory-p (ngit--merge-file repo "rebase-apply"))
                (file-directory-p (ngit--merge-file repo "rebase-merge")))
        (let ((state-dir (if (file-directory-p (ngit--merge-file repo "rebase-apply"))
                             "rebase-apply" "rebase-merge")))
        (ngit--die
         (concat "fatal: It seems that there is already a %s directory, and\n"
                 "I wonder if you are in the middle of another rebase.  If that is the\n"
                 "case, please try\n\tgit rebase (--continue | --abort | --skip)\n"
                 "If that is not the case, please\n\trm -fr \"%s\"\n"
                 "and run me again.  I am stopping in case you still have something\n"
                 "valuable there.\n")
         state-dir (ngit-hook-path-arg repo (ngit--merge-file repo state-dir)))))
      (setq names (nreverse names))
      (when (if root (cdr names) (cddr names))
        (require 'ngit-cli-options)
        (ngit-cli-options--usage-error "rebase" ""))
      (unless (or root (car names))
        (let* ((head (ngit-read-ref repo "HEAD"))
               (branch (if (and (stringp head) (string-prefix-p "ref: refs/heads/" head))
                           (substring head (length "ref: refs/heads/")) "HEAD"))
               (default (ngit-rebase-default-upstream repo)))
          (if (eq default 'missing)
              (progn (ngit-rebase-no-tracking branch)
                     (throw 'ngit-rebase-default-stop 1))
            (setq names (list default) used-default-upstream t))))
      (when (and used-default-upstream (not fork-point-explicit))
        (setq fork-point (ngit-config-bool repo "rebase.forkpoint" t)))
      (let* ((upstream-name (cond (root nil)
                                  ((equal (car names) "-") "@{-1}")
                                  (t (car names))))
             (branch-name (if root (car names) (cadr names)))
             (upstream (and upstream-name
                            (ngit-seq-resolve repo upstream-name "fatal: invalid upstream '%s'")))
             (old (ngit-resolve-ref repo "HEAD"))
             (target-ref (and branch-name
                              ;; A full ref name is a commit here, not a branch.
                              (concat "refs/heads/" branch-name)))
             (original (if branch-name
                           (ngit-seq-resolve repo branch-name "fatal: no such branch/commit '%s'")
                         old))
             (squash-onto (and root (not onto-name) (ngit-rebase-squash-onto repo)))
             (bases (and upstream
                         (mapcar (lambda (c) (ngit--c-hex c))
                                 (ngit-merge-bases repo (ngit-commit upstream)
                                                   (list (ngit-commit original))))))
             (fork-point-base
              (and fork-point upstream-name
                   (progn (require 'ngit-merge-base)
                          (ngit-merge-base--fork-point repo upstream-name
                                                       (ngit-commit original)))))
             (onto (cond (keep-base
                          (unless (and bases (not (cdr bases)))
                            (ngit--die "fatal: '%s': need exactly one merge base with branch"
                                       upstream-name))
                          (car bases))
                         (onto-name
                          (let ((hex (if (string-search "..." onto-name)
                                         (progn
                                           (require 'ngit-log)
                                           (ngit-rev-try-merge-base repo onto-name))
                                       (ngit-rev-try repo onto-name))))
                            (or (and hex (ngit-rev-lookup-commit repo hex))
                                (ngit-seq-resolve
                                 repo onto-name
                                 "fatal: Does not point to a valid commit '%s'"))))
                         (t (or upstream squash-onto))))
             (raw (if branch-name
                      (if (ngit-resolve-ref repo target-ref) (concat "ref: " target-ref) original)
                    (ngit-read-ref repo "HEAD")))
             (ref (if (string-prefix-p "ref: " raw) (substring raw 5) "detached HEAD"))
             (branch (if (string-prefix-p "refs/heads/" ref) (substring ref 11) "HEAD"))
             (shown-branch (or branch-name branch))
             (onto-name (cond (keep-base (concat upstream-name "..." (or branch-name branch)))
                              (t (or onto-name upstream-name onto))))
             (commits nil) (upstream-commits nil) (ids (make-hash-table :test 'equal))
             (skipped nil) (set-aside nil) (stashed nil) (started nil)
             (base nil) (todo-lines nil) (done nil) (write-options nil)
             (all nil) (merges-todo nil) (unedited nil))
        (when (and apply-backend reschedule-explicit reschedule)
          (ngit--die-with 128 "fatal: --reschedule-failed-exec requires --exec or --interactive"))
        (when apply-backend (setq reschedule nil))
        (ngit-seq-refresh repo)
        (dolist (name (delete-dups (mapcar (lambda (entry) (aref entry 0))
                                          (aref (ngit-read-index repo) 9))))
          (ngit--emit name ": needs merge\n"))
        ;; require_clean_work_tree does not look at submodules here.
        (let ((unstaged (seq-remove (lambda (c) (= (aref c 2) ngit-mode-gitlink))
                                    (ngit-wt-changes repo nil t)))
              (staged (ngit-diff-tree-index repo (ngit-seq-tree repo old))))
          ;; Git ignores staged gitlinks here and lets the checkout of ONTO
          ;; refuse to overwrite them.  Say the same; other staged gitlinks
          ;; are still refused below rather than lost.
          (when (and staged (not unstaged)
                     (seq-every-p
                      (lambda (c)
                        (and (= (aref c 4) ngit-mode-gitlink)
                             (let ((next (ngit-tree-lookup-entry
                                          repo (ngit-hex (ngit-seq-tree repo onto))
                                          (aref c 0))))
                               (not (member (car next)
                                            (list (and (aref c 3) (ngit-hex (aref c 3)))
                                                  (ngit-hex (aref c 5))))))))
                      staged))
            (ngit--die-with
             1 "error: Your local changes to the following files would be overwritten by checkout:\n%sPlease commit your changes or stash them before you switch branches.\nAborting\nerror: could not detach HEAD"
             (mapconcat (lambda (c) (concat "\t" (decode-coding-string (aref c 0) 'utf-8) "\n"))
                        staged "")))
          (when (eq autostash 'config)
            (setq autostash (ngit-config-bool repo "rebase.autostash" nil)))
          (setq set-aside (and autostash (or unstaged staged)
                               (null (aref (ngit-read-index repo) 9))))
          (when (and autostash (aref (ngit-read-index repo) 9))
            (require 'ngit-stash)
            (ngit--stash-refresh repo nil (list 128 "\nfatal: Cannot autostash" t)))
          (when (and (or unstaged staged) (not set-aside))
            (ngit--die-with
             1 "%s%s%s"
             (if unstaged "error: cannot rebase: You have unstaged changes.\n" "")
             (if staged
                 (concat (if unstaged "error: additionally, your" "error: cannot rebase: Your")
                         " index contains uncommitted changes.\n")
               "")
             "error: Please commit or stash them.")))
        (unless (equal ref "detached HEAD")
          (let ((path (ngit--branch-checked-out repo ref)))
            (when (and path (not (equal (file-name-as-directory path)
                                       (file-name-as-directory (ngit-repo-toplevel repo))))
                       ;; A submodule's git directory is not inside its work
                       ;; tree, so the main work tree has another path here.
                       (not (and (file-equal-p (ngit-repo-gitdir repo) (ngit-repo-commondir repo))
                                 (equal (file-name-as-directory path)
                                        (file-name-directory
                                         (directory-file-name (ngit-repo-commondir repo)))))))
              (ngit--die "fatal: '%s' is already used by worktree at '%s'" branch path))))
        (when set-aside
          (require 'ngit-autostash)
          (setq stashed (ngit-autostash-create repo (ngit--merge-file repo "rebase-merge/autostash"))))
        ;; Leaving before the rebase has moved HEAD brings the changes back.
        (unwind-protect
            (condition-case err
            (progn
        (let ((range (concat (or (and fork-point-base (ngit--c-hex fork-point-base))
                                 upstream onto)
                             ".." original)))
          (setq all
                (if apply-backend
                    (progn
                      (require 'ngit-rebase-apply-state)
                      (ngit-rebase-apply-state-commits repo range))
                  (ngit-seq-commits repo (list range) nil))))
        (setq commits (if rebase-merges all
                        (seq-remove (lambda (hex) (cdr (ngit-commit-parents repo hex))) all)))
        (unless keep-empty
          (setq commits
                (seq-remove
                 (lambda (hex)
                   (equal (ngit-seq-tree repo hex) (ngit-seq-parent-tree repo hex)))
                 commits)))
        (if (and (not (and apply-backend (member whitespace '("fix" "strip"))))
                 (not force) (not execs) (not interactive) (not root)
                 (not autosquash)
                 (equal bases (list onto))
                 (ngit--in-merge-bases repo (ngit-commit onto) (ngit-commit original))
                 (not (seq-some (lambda (hex) (cdr (ngit-commit-parents repo hex)))
                                (mapcar (lambda (c) (ngit--c-hex c)) (ngit--merge-incoming repo onto original)))))
            (progn
              (ngit-seq-remove repo "REBASE_HEAD")
              (ngit-ref-delete-state repo "AUTO_MERGE")
              (when branch-name
                (let* ((target (unless (equal ref "detached HEAD") ref))
                       (already-on-branch (and target (equal (ngit-rebase-head-ref repo) target)))
                       (checkout-message (concat "rebase: checkout " branch-name)))
                  (ngit--switch-protect-untracked repo (ngit-seq-tree repo old)
                                                  (ngit-seq-tree repo original) "rebase")
                  (ngit--reset-hard repo (ngit-seq-tree repo original) original)
                  (ngit--switch-write-head repo target original old checkout-message)
                  (when already-on-branch
                    (ngit--switch-write-head repo target original original checkout-message))))
              (unless quiet
                (ngit--emit (if (equal shown-branch "HEAD") "HEAD is up to date.\n"
                              (concat "Current branch " shown-branch " is up to date.\n")))) 0)
          (when (and force (not execs) (not interactive) (not root)
                     (not (and apply-backend (member whitespace '("fix" "strip"))))
                     (not autosquash)
                     (not (seq-some (lambda (c) (cdr (ngit-commit-parents repo (ngit--c-hex c))))
                                    (ngit--merge-incoming repo onto original)))
                     (equal bases (list onto))
                     (ngit--in-merge-bases repo (ngit-commit onto) (ngit-commit original))
                     (not quiet))
            (ngit--emit (if (equal shown-branch "HEAD") "HEAD is up to date, rebase forced.\n"
                          (concat "Current branch " shown-branch " is up to date, rebase forced.\n"))))
          (unless reapply
            (setq upstream-commits (ngit-seq-commits repo (list (concat original ".." (or upstream onto))) nil)))
          (dolist (hex upstream-commits)
            (let ((id (ngit-seq-patch-id repo hex apply-backend))) (when id (puthash id t ids))))
          (setq commits
                (seq-remove
                 (lambda (hex)
                   (let ((id (and (not (cdr (ngit-commit-parents repo hex)))
                                  (ngit-seq-patch-id repo hex apply-backend))))
                     (when (and id (gethash id ids))
                       (setq skipped t)
                       (unless (or quiet apply-backend)
                         (ngit-native-write-stderr
                          (concat "warning: skipped previously applied commit " (ngit-abbrev repo hex) "\n")))
                       t)))
                 commits))
          (when (and skipped (not apply-backend))
            (ngit-seq-hint repo "use --reapply-cherry-picks to include skipped commits" "skippedCherryPicks"))
          (when (and (not no-verify)
                     (/= (ngit-hook-run repo "pre-rebase"
                                        (delq nil (list (if root "--root" upstream-name) branch-name))
                                        nil)
                         0))
            (ngit--die-with 1 "error: The pre-rebase hook refused to rebase."))
          (when stat
            (let ((from (car (ngit-merge-bases repo (ngit-commit onto)
                                               (list (ngit-commit original))))))
              (when verbose
                (ngit--emit (if from (concat "Changes from " (ngit--c-hex from) " to ")
                              "Changes to ")
                            onto ":\n"))
              (require 'ngit-rename)
              (let ((changes (ngit-diffcore-rename
                              repo (ngit-diff-trees repo (and from (ngit-seq-tree repo (ngit--c-hex from)))
                                                   (ngit-seq-tree repo onto)))))
                (ngit--emit-stat (ngit--stat-entries repo changes))
                (ngit--emit-summary changes))))
          (setq write-options
                (lambda ()
                  (when squash-onto
                    (ngit-rebase-write repo "squash-onto" (concat squash-onto "\n")))
                  (when quiet
                    (ngit-rebase-write repo "quiet"
                                       (if (or (not apply-backend) interactive execs rebase-merges rebase-merges-seen
                                               (eq empty 'stop)) "" "t\n")))
                  (when verbose (ngit-rebase-write repo "verbose" ""))
                  (when signoff (ngit-rebase-write repo "signoff" "--signoff\n"))
                  (when (or (eq sign-option 'yes)
                            (and (not sign-option)
                                 (ngit-config-bool repo "commit.gpgSign" nil)))
                    (ngit-rebase-write repo "gpg_sign_opt"
                                       (concat "-S" (or sign-key "") "\n")))
                  (when cdate (ngit-rebase-write repo "cdate_is_adate" ""))
                  (when idate (ngit-rebase-write repo "ignore_date" ""))
                  (when (or strategy xopts)
                    (ngit-rebase-write repo "strategy" (concat (or strategy "ort") "\n")))
                  (when xopts
                    (ngit-rebase-write repo "strategy_opts"
                                       (concat (mapconcat (lambda (x) (concat "\"" x "\"")) xopts " ")
                                               "\n")))
                  (when rerere (ngit-rebase-write repo "allow_rerere_autoupdate" (concat rerere "\n")))))
          (when (eq reschedule 'config)
            (setq reschedule (ngit-config-bool repo "rebase.reschedulefailedexec" nil)))
          (when (eq update-refs 'config)
            (setq update-refs (ngit-config-bool repo "rebase.updaterefs" nil)))
          (when rebase-merges
            (setq merges-todo
                  (lambda (squash)
                    (require 'ngit-rebase-merges)
                    (let ((against (or upstream (and onto (not squash-onto) onto))))
                      (ngit-rebase-merges-todo
                       repo all commits
                       (and against
                            (let ((found (ngit-merge-bases repo (ngit-commit against)
                                                           (list (ngit-commit original)))))
                              (and found (ngit--c-hex (car found)))))
                       (and root (not squash-onto))
                       (eq rebase-merges 'rebase-cousins) execs squash)))))
          (if (not interactive)
              ;; --autosquash, --update-refs and the format shape it too.
              (if (not (or (eq autosquash t) update-refs rebase-merges
                           (ngit-config-get repo "rebase.instructionformat")))
                  (setq todo-lines (ngit-rebase-todo-lines repo commits execs))
                (require 'ngit-rebase-todo)
                (let ((ngit-rebase-todo-autosquash (eq autosquash t)))
                  (setq todo-lines (if merges-todo (funcall merges-todo (eq autosquash t))
                                     (ngit-rebase-todo-generate repo commits execs))))
                (when update-refs
                  (ngit-make-directory (ngit--merge-file repo "rebase-merge") t)
                  (ngit-rebase-write repo "head-name" (concat ref "\n"))
                  (setq todo-lines
                        (let ((added (ngit-rebase-todo-add-refs repo todo-lines
                                                                (ngit-rebase-head-ref repo))))
                          (if merges-todo added (seq-filter #'ngit-rebase-commands added))))))
            (require 'ngit-rebase-todo)
            (ngit-make-directory (ngit--merge-file repo "rebase-merge") t)
            (ngit-rebase-write repo "interactive" "")
            (ngit-rebase-write repo "head-name" (concat ref "\n"))
            (ngit-rebase-write repo "onto" (concat onto "\n"))
            (ngit-rebase-write repo "orig-head" (concat original "\n"))
            (let ((ngit-rebase-todo-autosquash
                   (if (eq autosquash 'config) (ngit-config-bool repo "rebase.autosquash" nil) autosquash)))
              (setq todo-lines (if merges-todo (funcall merges-todo ngit-rebase-todo-autosquash)
                                 (ngit-rebase-todo-generate repo commits execs))))
            (when update-refs
              (setq todo-lines (ngit-rebase-todo-add-refs repo todo-lines
                                                          (ngit-rebase-head-ref repo))))
            (dolist (name (delq nil (list (if reschedule "reschedule-failed-exec" "no-reschedule-failed-exec")
                                          (cdr (assq empty '((drop . "drop_redundant_commits")
                                                             (keep . "keep_redundant_commits")))))))
              (ngit-rebase-write repo name ""))
            (funcall write-options)
            (setq todo-lines (ngit-rebase-todo-start repo todo-lines (if keep-base onto upstream) original onto onto-name)))
          ;; The merge backend can reuse leading picks which are already in place.
          (setq base onto)
          (unless (or force apply-backend)
            (while (and todo-lines
                        (or (string-match-p "\\`\\(drop \\|noop\\)" (car todo-lines))
                            (and (string-prefix-p "pick " (car todo-lines))
                                 (equal (car (ngit-commit-parents
                                              repo (ngit-rebase-command-hex (car todo-lines))))
                                        base))))
              (when (string-prefix-p "pick " (car todo-lines))
                (setq base (ngit-rebase-command-hex (car todo-lines))))
              (push (pop todo-lines) done)))
          (when (and apply-backend (not quiet))
            (ngit--emit "First, rewinding head to replay your work on top of it...\n"))
          (when (file-exists-p (concat (ngit-index-file repo) ".lock"))
            (ngit-rebase-locked repo apply-backend))
          (ngit--switch-protect-untracked repo (ngit-seq-tree repo old) (ngit-seq-tree repo base)
                                          (if apply-backend "rebase-apply-start" "rebase-start"))
          (ngit-make-directory (ngit--merge-file repo "rebase-merge") t)
          (dolist (name (delq nil (list "interactive" (unless reschedule "no-reschedule-failed-exec")
                                        (cdr (assq empty '((drop . "drop_redundant_commits")
                                                           (keep . "keep_redundant_commits")))))))
            (ngit-rebase-write repo name ""))
          (funcall write-options)
          (ngit-rebase-write repo "head-name" (concat ref "\n"))
          (ngit-rebase-write repo "onto" (concat onto "\n"))
          (ngit-rebase-write repo "orig-head" (concat original "\n"))
          (when rerere (ngit-rebase-write repo "allow_rerere_autoupdate" (concat rerere "\n")))
          ;; git runs even the list nobody edits through its editor step,
          ;; which drops the comments.
          (when (and rebase-merges (not interactive))
            (setq unedited todo-lines
                  todo-lines (seq-remove (lambda (line)
                                           (string-prefix-p (ngit-editor-comment repo) line))
                                         todo-lines)))
          (let* ((lines (append (reverse done) todo-lines))
                 (count (length (ngit-rebase-commands (ngit-rebase-lines lines) t)))
                 (todo (cond ((not lines) "noop\n")
                             ;; git leaves a blank line after an update-ref.
                             ((and (not interactive) (eq update-refs t))
                              (ngit-rebase-todo-display repo lines t t))
                             (t (ngit-rebase-lines lines)))))
            (ngit-rebase-write repo "end" (format "%d\n" count))
            (ngit-rebase-write repo "git-rebase-todo" todo)
            (unless interactive
             (ngit-rebase-write
              repo "git-rebase-todo.backup"
              (ngit-rebase-plain-backup
               repo (or unedited lines) (if unedited (ngit-rebase-lines unedited) todo)
               (concat "\n# Rebase " (ngit-rebase-range repo upstream original)
                       " onto " (ngit-abbrev repo onto)
                       (format " (%d command%s)\n" count (if (= count 1) "" "s"))
                       ngit-rebase-todo-help)
               update-refs)))
            (when reschedule
              (ngit-rebase-write repo "reschedule-failed-exec" "")
              (ngit-seq-remove repo "rebase-merge/no-reschedule-failed-exec"))
            (when done
              (ngit-rebase-write repo "done" (ngit-rebase-lines (reverse done)))
              (ngit-rebase-write repo "git-rebase-todo"
                                 (if (and (not interactive) update-refs)
                                     (ngit-rebase-todo-display repo todo-lines t t)
                                   (ngit-rebase-lines todo-lines)))
              (ngit-rebase-write repo "msgnum" (format "%d\n" (length done)))
              ;; The last fast-forwarded pick belongs to the following fixup chain.
              (when (and todo-lines (string-match-p "\\`\\(squash\\|fixup\\) " (car todo-lines)))
                (let ((pick-line (seq-find (lambda (line) (string-prefix-p "pick " line)) done)))
                  (when pick-line
                    (ngit-rebase-write repo "rewritten-pending"
                                       (concat (ngit-rebase-command-hex pick-line) "\n")))))))
          (let ((ngit-convert-filter-revision (cons nil base)))
            (ngit--reset-hard repo (ngit-seq-tree repo base) base))
          ;; Only a replayed pick ends a merge which waited for its commit.
          (when (and todo-lines (not apply-backend))
            (ngit-seq-remove repo "MERGE_HEAD"))
          (ngit--write-ref repo "ORIG_HEAD" original (ngit-resolve-ref repo "ORIG_HEAD") nil)
          ;; A detached HEAD that stays where it is gets no reflog entry.
          (unless (and (equal branch "HEAD") (equal base old)
                       (not (string-prefix-p "ref: " (or (ngit-read-ref repo "HEAD") ""))))
            (ngit--switch-write-head repo nil base old (concat (ngit-rebase-action) " (start): checkout " onto-name) old))
          (when apply-backend (ngit-seq-remove repo "REBASE_HEAD"))
          (setq started t)
          (ngit-hook-run repo "post-checkout" (list old base "1"))
          (let ((ngit-rebase-apply-backend apply-backend)
                (ngit-rebase-keep-base keep-base))
            (if apply-backend
                (let ((forward (ngit--in-merge-bases repo (ngit-commit original) (ngit-commit onto))))
                  (when forward
                    (ngit--emit (format "Fast-forwarded %s to %s.\n" shown-branch onto-name)))
                  (if (and todo-lines (not forward))
                      (progn
                        (require 'ngit-rebase-apply-state)
                        (ngit-rebase-apply-start
                         repo todo-lines ref onto original
                         (list :context apply-context :whitespace whitespace
                               :ignore-space ignore-space :quiet quiet :signoff signoff
                               :verbose verbose :author-date (and apply-requested cdate)
                               :ignore-date (and apply-requested idate)
                               :rerere rerere)))
                    (ngit-rebase-finish repo)))
              (let ((status (ngit-rebase-run
                             repo (ngit-rebase-commands (ngit-rebase-lines todo-lines) t) force)))
                (when (and (equal status 0) interactive (or strategy xopts)
                           (equal old (ngit-resolve-ref repo "HEAD")))
                  (unless quiet (ngit--emit "Already up to date.\n"))
                  (ngit-seq-remove repo "MERGE_MSG"))
                status)))))
              (ngit-fatal
               (unless (and stashed (not started) (not ngit-rebase-todo-kept))
                 (when (and (not started) (not ngit-rebase-todo-kept))
                   (ngit-seq-remove repo "rebase-merge"))
                 (signal (car err) (cdr err)))
               ;; git reports what stopped it before the changes come back.
               (let* ((text (cadr err))
                      (suffix (if apply-backend "error: Could not detach HEAD"
                                "error: could not detach HEAD"))
                      (last (and (string-suffix-p suffix text) suffix)))
                 (when last
                   (setq text (substring text 0 (- (length last))))
                   (when (string-suffix-p "\n" text) (setq text (substring text 0 -1))))
                 (unless (equal text "")
                   (ngit-native-write-stderr (concat text "\n")))
                 (ngit-rebase-finish-autostash repo)
                 (ngit-seq-remove repo "rebase-merge")
                 (ngit--die-with (or (nth 2 err) 128) (or last "")))))
          (when (and stashed (not started) (not ngit-rebase-todo-kept))
            (ngit-rebase-finish-autostash repo)
            (ngit-seq-remove repo "rebase-merge"))))))))

(provide 'ngit-sequencer)
;;; ngit-sequencer.el ends here
