;;; ngit-merge.el --- Merge commits and manage merge state -*- lexical-binding: t; -*-

;;; Commentary:

;; Command policy lives here; the tree merge API in ngit-merge-tree can
;; also be used by sequencer commands without changing HEAD or merge state.

;;; Code:

(require 'ngit-merge-tree)

(declare-function ngit-merge-submodule-hint "ngit-merge-submodule" ())
(declare-function ngit-shorten-ref "ngit-status" (repo ref))
(autoload 'ngit-worktree-leading-symlink-p "ngit-worktree-shape")
(autoload 'ngit-worktree-replay-merge-stash "ngit-worktree-shape")
(autoload 'ngit-worktree-check-stash-path "ngit-worktree-shape")
(autoload 'ngit-diffcore-rename "ngit-rename")
(autoload 'ngit-merge-resolve-porcelain "ngit-merge-resolve")
(autoload 'ngit-merge-resolve-try "ngit-merge-resolve")
(autoload 'ngit-merge-resolve-trivial "ngit-merge-resolve")
(autoload 'ngit-octopus--write-conflict-texts "ngit-merge-octopus")
(autoload 'ngit-octopus-heads "ngit-merge-octopus")
(autoload 'ngit-octopus--report-staged "ngit-merge-octopus")
(autoload 'ngit-merge-xopts-call "ngit-merge-xopts")
(defvar ngit--switch-keep-ignored)
(defvar ngit-merge-octopus-one-head nil
  "Non-nil when `rebase --rebase-merges' may run the octopus strategy on one head.")
(autoload 'ngit-octopus-command "ngit-merge-octopus")
(autoload 'ngit-octopus-message "ngit-merge-octopus")
(autoload 'ngit-autostash-create "ngit-autostash")
(autoload 'ngit-autostash-finish-merge "ngit-autostash")
(autoload 'ngit-octopus-action "ngit-merge-octopus")
(autoload 'ngit--subject-of "ngit-branch")

(defvar ngit-sparse--per-path) ; ngit-sparse

(defvar ngit-merge--strategy "ort" "Strategy named by the reflog and the messages.")

(defun ngit--merge-description ()
  (if ngit-merge--strategy
      (concat "Merge made by the '" ngit-merge--strategy "' strategy.")
    "In-index merge"))
(defvar ngit-merge--drop-head nil "Non-nil when HEAD is left out of a merge's parents.")
(defvar ngit-merge--signoff nil "Non-nil to sign off the automatic merge commit.")
(defvar ngit-merge--autostash nil "Non-nil when this merge is to set local changes aside.")
(defvar ngit-merge--stashed nil "t once this merge stashed, `forwarded' after a fast-forward.")

(defun ngit--merge-autostash (repo)
  "Stash local changes now, at the point where git's merge does."
  (when (and ngit-merge--autostash (ngit-autostash-create repo))
    (setq ngit-merge--stashed t)))

(defun ngit--merge-autostash-waiting-p (repo)
  (file-exists-p (ngit--merge-file repo "MERGE_AUTOSTASH")))

(defun ngit--merge-run (repo squash run)
  "Call RUN, then bring back the autostash unless the merge stays open.
SQUASH says that RUN leaves the result for a later commit.  A stash that
already waited comes back when RUN moves HEAD."
  (let* ((before (and (ngit--merge-autostash-waiting-p repo)
                      (ngit-resolve-ref repo "HEAD")))
         (ngit-merge--stashed nil)
         (status (if (not ngit-merge--autostash)
                     (funcall run)
                   (condition-case err (funcall run)
                     (ngit-fatal
                      ;; A failed stash stays where it is, as git leaves it.
                      (unless ngit-merge--stashed (signal (car err) (cdr err)))
                      (unless (equal (cadr err) "")
                        (ngit-native-write-stderr (concat (cadr err) "\n")))
                      (or (nth 2 err) 128))))))
    ;; While the merge stays open the stash waits for the commit.  A squash
    ;; that could not start (status 2 and more) leaves nothing to commit.
    (when (and (if ngit-merge--stashed
                   (not (and squash (not (eq ngit-merge--stashed 'forwarded))
                             (memq status '(0 1))))
                 (and before (not (equal before (ngit-resolve-ref repo "HEAD")))))
               (not (file-exists-p (ngit--merge-file repo "MERGE_HEAD"))))
      (ngit-autostash-finish-merge repo)
      ;; A finished merge drops its state after the apply.
      (when (equal status 0) (ngit-ref-delete-state repo "AUTO_MERGE")))
    status))

(defun ngit--merge-nothing-to-do (repo)
  "Drop the state git drops when there is nothing to merge."
  (ngit-ref-delete-state repo "AUTO_MERGE")
  (unless (file-exists-p (ngit--merge-file repo "MERGE_HEAD"))
    (ngit-ref-delete-state repo "MERGE_MSG")
    (ngit-ref-delete-state repo "MERGE_RR"))
  (when (ngit--merge-autostash-waiting-p repo)
    (ngit-autostash-finish-merge repo t)))

(defun ngit--merge-file (repo name)
  (let ((gitdir (ngit-repo-gitdir repo)))
    (when (and (or (string= name "rebase-merge")
                   (string-prefix-p "rebase-merge/" name))
               (file-directory-p (expand-file-name "rebase-apply" gitdir)))
      (setq name (concat "rebase-apply" (substring name (length "rebase-merge")))))
    (expand-file-name name gitdir)))

(defun ngit--merge-write (repo name data)
  (if (member name '("AUTO_MERGE" "CHERRY_PICK_HEAD" "REVERT_HEAD" "REBASE_HEAD" "ORIG_HEAD"))
      (ngit-ref-write repo name (ngit--trim-eol data))
    (ngit-write-file (ngit--merge-file repo name) data)))

(defun ngit--merge-orig-head (repo head)
  (ngit-ref-write repo "ORIG_HEAD" head))

(defun ngit--merge-snapshot-commit (repo tree parents message)
  (ngit-hex
   (ngit-write-object
    repo "commit"
    (ngit-i18n-commit-object
     repo (concat "tree " (ngit-hex tree) "\n"
                  (mapconcat (lambda (p) (concat "parent " p "\n")) parents "")
                  "author " (ngit-ident repo "AUTHOR") "\ncommitter " (ngit-ident repo "COMMITTER")
                  "\n\n" message)))))

(defun ngit--merge-save-state (repo head tree staged)
  "Refresh the index and write merge.c's temporary stash objects."
  (let* ((index (ngit-read-index repo))
         (entries (copy-sequence (aref index 0)))
         (checked (make-hash-table :test 'eql)))
    (when (ngit-refresh-entries repo index entries checked)
      (ngit-write-index repo index entries (ngit-ct-root index) checked)))
  (let* ((wt (ngit-wt-changes repo nil t)) (index (ngit-read-index repo))
         (old (aref index 0)))
    (when (or wt staged)
      (let* ((raw (ngit-read-ref repo "HEAD"))
             (branch (if (and raw (string-prefix-p "ref: refs/heads/" raw))
                         (substring raw 16) "(no branch)"))
             (label (concat branch ": " (ngit-abbrev repo head) " " (ngit--subject-of repo head)))
             (itree (ngit-ct-update repo (ngit-ct-new) old))
             (icommit (ngit--merge-snapshot-commit repo itree (list head) (concat "index on " label "\n")))
             (targets nil) (dropped (make-hash-table :test 'equal)))
        (let ((intent (seq-find (lambda (e) (memq 'ita (aref e 5))) old)))
          (when intent
            (ngit--die "error: Entry '%s' not uptodate. Cannot merge.\nCannot save the current worktree state\nfatal: stash failed"
                       (aref intent 0))))
        (ngit-wt-setup (ngit-repo-toplevel repo))
        (dolist (c wt)
          (let* ((path (aref c 0)) (mode (aref c 4))
                 (base (and (= mode 0) (ngit--literal-entry repo tree path)))
                 (base-file (and base (/= (car base) ngit-mode-tree))))
            (when base-file
              (when (ngit-worktree-leading-symlink-p path)
                (ngit--die "error: '%s' is beyond a symbolic link\nfatal: Unable to process path %s\nCannot save the current worktree state\nfatal: stash failed"
                           path path)))
            (unless (and (= mode 0)
                         (or (not base-file)
                             (and (ngit--checkout-leading-clear-p path)
                                  (let ((st (ngit-wt-lstat path)))
                                    (and st (= (ngit-wt-mode st) ngit-mode-tree))))))
              (puthash path t dropped))
            (when (/= mode 0)
              (let ((bin (if (= mode ngit-mode-gitlink) (aref c 5)
                           (condition-case err
                               (ngit-write-object repo "blob"
                                                  (ngit-wt-content repo path (ngit-wt-lstat path) 'write))
                             (ngit-fatal
                              (ngit--die "%s\nCannot save the current worktree state\nfatal: stash failed"
                                         (cadr err)))))))
                (push (ngit--switch-entry path mode bin nil) targets)))))
          ;; A file removed from the index only is still in the work tree.
          (dolist (c staged)
            (let ((st (and (= (aref c 4) 0) (ngit--checkout-leading-clear-p (aref c 0))
                           (ngit-wt-lstat (aref c 0)))))
              (when (and st (/= (ngit-wt-mode st) ngit-mode-tree))
                (ngit-worktree-check-stash-path old (aref c 0) nil t)
                (push (ngit--switch-entry
                       (aref c 0) (ngit-wt-mode st)
                       (ngit-write-object repo "blob" (ngit-wt-content repo (aref c 0) st 'write)) nil)
                      targets))))
          (setq targets (sort targets (lambda (a b) (string< (aref a 0) (aref b 0)))))
        (let ((tree (ngit-ct-update repo (ngit-ct-new) (ngit-index-overlay old targets dropped))))
          (ngit--merge-snapshot-commit repo tree (list head icommit) (concat "WIP on " label)))))))

(defun ngit--merge-incoming (repo head remote)
  "Return REMOTE's commits unreachable from HEAD, in revision order.
REMOTE is a commit or a list of commits."
  (let ((excluded (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal)) (stack (list head))
        (queue nil) (out nil))
    (while stack
      (let ((hex (pop stack)))
        (unless (gethash hex excluded)
          (puthash hex t excluded)
          (setq stack (append (ngit-commit-parents repo hex) stack)))))
    (dolist (r (ensure-list remote))
      (setq queue (ngit--insert-by-date
                   (ngit-parse-commit-object repo (ngit-commit r)) queue)))
    (while queue
      (let* ((c (pop queue)) (hex (ngit--c-hex c)))
        (unless (or (gethash hex seen) (gethash hex excluded))
          (puthash hex t seen)
          (push c out)
          (dolist (p (ngit--c-parents c))
            (ngit-parse-commit-object repo p)
            (setq queue (ngit--insert-by-date p queue))))))
    (nreverse out)))

(defun ngit--merge-fetch-heads (repo)
  "Return the (HEX . DESCRIPTION) items FETCH_HEAD has for merging."
  (let ((file (ngit--merge-file repo "FETCH_HEAD")) found)
    (dolist (line (and (file-exists-p file) (split-string (ngit--read-file file) "\n" t)))
      (when (string-match "\\`[0-9a-f]\\{40,64\\}\t\t" line)
        (push (cons (substring line 0 ngit-hash-hex) (substring line (match-end 0)))
              found)))
    (nreverse found)))

(defun ngit--merge-fetched-title (repo)
  "Return (TITLE . ORIGIN) of what FETCH_HEAD has for merging, or nil.
TITLE is for the subject and ORIGIN for the list of commits (handle_line)."
  (let ((found (cdr (car (ngit--merge-fetch-heads repo)))))
    (when found
      (let* ((of (string-search " of " found)) (what (substring found 0 of))
             (from (if of (substring found (+ of 4)) found))
             (kind (and of (string-match "\\`\\(branch\\|tag\\|remote-tracking branch\\) " what)
                        (match-string 1 what)))
             (origin (cond ((null kind) from) ((string= kind "tag") what)
                           (t (substring what (1+ (length kind)))))))
        (cons (if (null of) found
                (concat (if kind "" "commit ") what (if (string= from ".") "" (concat " of " from))))
              (if (or (string= from ".") (string= from origin))
                  (if (string-match "\\`'\\(.*\\)'\\'" origin) (match-string 1 origin) origin)
                (concat origin " of " from)))))))

(defun ngit--merge-title (repo name &optional into-name)
  "Format fmt-merge-msg's title for a single NAME."
  (let* ((raw (ngit-read-ref repo "HEAD"))
         (branch (or into-name
                     (if (and raw (string-prefix-p "ref: refs/heads/" raw))
                         (substring raw 16) "HEAD")))
         ;; fmt-merge-msg.c's dest_suppressed() uses main/master only when no
         ;; merge.suppressDest config was seen; an empty value resets its globs.
         (suppressed
          (let ((configured (ngit-config-get-all repo "merge.suppressDest"))
                (patterns nil))
            (if configured
                (dolist (pattern configured)
                  (if (equal pattern "")
                      (setq patterns nil)
                    (when (stringp pattern) (push pattern patterns))))
              (setq patterns '("main" "master")))
            (seq-some (lambda (pattern) (ngit-wildmatch pattern branch t))
                      patterns)))
         (ref (or (car (ngit-dwim-ref repo name)) ""))
         (kind (cond ((string-prefix-p "refs/heads/" ref) "branch")
                     ((string-prefix-p "refs/tags/" ref) "tag")
                     ((string-prefix-p "refs/remotes/" ref) "remote-tracking branch")
                     (t "commit"))))
    (concat "Merge " (or (and (equal name "FETCH_HEAD") (car (ngit--merge-fetched-title repo)))
                         (concat kind " '" (ngit-refname-text name) "'"))
            (if suppressed "" (concat " into " (ngit-refname-text branch))) "\n")))

(defvar ngit-merge--credit nil
  "Non-nil when `--edit' was given: the --log lists name the people.")

(defun ngit-merge--people (repo label names me)
  "The `# LABEL ...' line counting NAMES, unless ME is the only one."
  (let (counts)
    (dolist (name (sort (copy-sequence names) #'string<))
      (if (equal name (caar counts)) (setcdr (car counts) (1+ (cdar counts)))
        (push (cons name 1) counts)))
    (setq counts (sort (nreverse counts) (lambda (a b) (> (cdr a) (cdr b)))))
    (let ((one (car counts)) (two (cadr counts)))
      (cond ((or (not one)
                 (and (not two)
                      (equal (car one)
                             (ngit-merge--person (ngit-ident repo me)))))
             "")
            ((not two) (concat "\n# " label " " (car one)))
            ((not (cddr counts))
             (format "\n# %s %s (%d) and %s (%d)" label (car one) (cdr one) (car two) (cdr two)))
            (t (format "\n# %s %s (%d) and others" label (car one) (cdr one)))))))

(defun ngit-merge--person (ident)
  (substring ident 0 (string-search " <" ident)))

(defun ngit-merge--credit-lines (repo incoming)
  "Who wrote and who committed the INCOMING commits, as fmt-merge-msg lists."
  (let (authors committers tip)
    (dolist (c incoming)
      (let* ((hex (ngit--c-hex c))
             (merge (cdr (ngit--c-parents c)))
             (header (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex hex))))))
        (when (or merge (not tip))
          (push (ngit-merge--person (ngit-header header "committer")) committers))
        (unless merge
          (setq tip t)
          (push (ngit-merge--person (ngit-header header "author")) authors))))
    (concat (ngit-merge--people repo "By" authors "AUTHOR")
            (ngit-merge--people repo "Via" committers "COMMITTER"))))

(defun ngit-merge--branch-description (repo branch)
  "Format the optional shortlog description of a local BRANCH."
  (let ((description (and branch (ngit-config-bool repo "merge.branchdesc" nil)
                          (ngit-config-get repo (concat "branch." branch ".description")))))
    (if (and (stringp description) (not (equal description "")))
        (mapconcat (lambda (line) (concat "  : " line "\n"))
                   (split-string (string-remove-suffix "\n" description) "\n" nil) "")
      "")))

(defun ngit--merge-message (repo name head remote messages log-count &optional cleanup edit into-name)
  (let ((msg (if messages
                 (let ((raw ""))
                   ;; builtin/merge.c's option_parse_message() inserts its
                   ;; separator only when the accumulated message has bytes.
                   (dolist (part messages)
                     (setq raw (concat raw (if (> (length raw) 0) "\n\n" "") part)))
                   (if (or edit (equal cleanup "verbatim")) raw (ngit-stripspace raw)))
               ;; builtin/merge.c's prepare_merge_message() passes into_name
               ;; to fmt_merge_msg() as the displayed destination branch.
               (ngit--merge-title repo name into-name))))
    (when (> log-count 0)
      (let* ((ref (or (car (ngit-dwim-ref repo name)) ""))
             (branch (and (string-prefix-p "refs/heads/" ref) name))
             (commits nil)
             (i 0))
        (dolist (c (ngit--merge-incoming repo head remote))
          (unless (cdr (ngit--c-parents c)) (push c commits)))
        (setq commits (nreverse commits))
        (setq msg (concat msg
                          (if ngit-merge--credit
                              (ngit-merge--credit-lines repo (ngit--merge-incoming repo head remote))
                            "")
                          "\n* "
                          (ngit-refname-text (or (and (equal name "FETCH_HEAD") (cdr (ngit--merge-fetched-title repo))) name))
                          ":"
                          (if (> (length commits) log-count)
                              (format " (%d commits)" (length commits)) "") "\n"
                          (ngit-merge--branch-description repo branch)))
        (dolist (c commits)
          (when (< i log-count)
            (setq msg (concat msg "  " (ngit-refname-text
                                       (ngit--subject (ngit-i18n-raw-message repo (ngit--c-hex c)))) "\n")))
          (setq i (1+ i)))
        (when (> i log-count) (setq msg (concat msg "  ...\n")))))
    (when (and (or edit (equal cleanup "verbatim"))
               (or (not messages) (> log-count 0)) (string-suffix-p "\n" msg))
      (setq msg (substring msg 0 -1)))
    (if (multibyte-string-p msg) (encode-coding-string msg 'utf-8) msg)))

(defun ngit--merge-squash-message (repo head remote)
  (let ((msg "Squashed commit of the following:\n")
        (ngit--rv-repo repo))
    (dolist (c (ngit--merge-incoming repo head remote))
      (setq msg (concat msg "\ncommit " (ngit--c-hex c) "\n"
                        (ngit-pretty-builtin c 'medium '(normal)))))
    (ngit--merge-write repo "SQUASH_MSG" msg)
    (ngit--emit "Squash commit -- not updating HEAD\n")))

(defun ngit-merge-conflict-message (repo message paths cleanup)
  "Append the conflict list for PATHS to MESSAGE."
  (require 'ngit-editor)
  (let ((comment (ngit-editor-comment repo)))
    (concat message
            (unless (or (equal message "") (string-suffix-p "\n" message)) "\n")
            "\n"
            (when (equal cleanup "scissors")
              (concat comment " ------------------------ >8 ------------------------\n"
                      comment " Do not modify or remove the line above.\n"
                      comment " Everything below it will be ignored.\n"
                      comment "\n"))
            comment " Conflicts:\n"
            (mapconcat (lambda (path) (concat comment "\t" path "\n")) paths ""))))

(defun ngit--merge-state (repo remote message no-ff conflicts squash &optional conflicted cleanup)
  "Save the state used by commit and append the conflict hint."
  (unless squash
    (ngit--merge-write repo "MERGE_HEAD" (concat remote "\n"))
    (ngit--merge-write repo "MERGE_MODE" (if no-ff "no-ff" "")))
  (cond
   ((or conflicts conflicted)
    (ngit--merge-write
     repo "MERGE_MSG"
     (ngit-merge-conflict-message repo (if squash "" message) conflicts cleanup)))
   ((not squash)
    (ngit--merge-write repo "MERGE_MSG" message))))

(defvar ngit-rename-limit-warning)

(defun ngit--merge-stat (repo old new)
  (let* ((ngit-rename-limit-warning nil)
         (changes (ngit-diffcore-rename repo (ngit-diff-trees repo old new))))
    (ngit--emit-stat (ngit--stat-entries repo changes))
    (ngit--emit-summary changes)
    (when ngit-rename-limit-warning
      (ngit-native-write-stderr
       (format (concat "warning: exhaustive rename detection was skipped due to too many files.\n"
                       "warning: you may want to set your diff.renameLimit variable to at least %d and retry the command.\n")
               ngit-rename-limit-warning)))))

(defun ngit--merge-commit (repo head remote tree message name no-ff no-verify &optional edit cleanup sign-option sign-key tag-objects)
  "Write an automatic merge commit and update HEAD.
REMOTE is a commit or a list of commits."
  (let* ((message (if (or edit (equal cleanup "verbatim")) message (ngit-stripspace message)))
         (original-message (if edit (concat message "\n") message))
         (ngit-commit-editing edit)
         (committer (ngit-ident repo "COMMITTER"))
         (author (ngit-ident repo "AUTHOR"))
         (index-file (ngit-index-file repo))
         (message-file (ngit--merge-file repo "MERGE_MSG"))
         (action (or (getenv "GIT_REFLOG_ACTION") (concat "merge " name)))
         (pre-ran (and (not no-verify)
                       (ngit-hook-exists-p repo "pre-merge-commit")))
         (failed nil)
         (remotes (ensure-list remote))
         (heads (mapconcat #'identity remotes "\n")))
    (when ngit-merge--signoff
      (require 'ngit-trailer-callers)
      (setq message (ngit-trailer-callers-signoff repo message committer)))
    ;; Merge hooks see the in-progress state and may update the real index.
    (ngit--merge-state repo heads message no-ff nil nil)
    (when edit
      (ngit-write-file message-file (ngit-editor-merge-template repo message cleanup)))
    (when (and pre-ran
               (/= (ngit-commit-run-hook repo "pre-merge-commit" index-file nil
                                          nil nil action) 0))
      (setq failed t))
    (when pre-ran
      ;; Git re-reads the hook-updated index, but the result tree for an
      ;; automatic merge was written before prepare_to_commit runs.
      (ngit-commit-read-hook-index repo index-file))
    (unless failed
      (when (/= (ngit-commit-run-hook repo "prepare-commit-msg" index-file nil
                                      (list message-file "merge") nil action) 0)
        (setq failed t)))
    (when (and (not failed) edit (/= (ngit-editor-run repo message-file) 0))
      (setq failed t))
    (unless (or failed no-verify)
      (when (/= (ngit-commit-run-hook repo "commit-msg" index-file nil
                                      (list message-file) nil action) 0)
        (setq failed t)))
    (unless failed
      (setq message (if (or edit (not (equal cleanup "whitespace")))
                        (progn (require 'ngit-editor)
                               (ngit-editor-clean repo (ngit--read-file message-file) cleanup edit))
                      (ngit-commit-clean-hook-message repo (ngit--read-file message-file) nil)))
      (when (equal message "")
        (ngit-native-write-stderr "error: Empty commit message.\n")
        (setq failed t)))
    (if failed
        (progn (ngit-write-file message-file original-message) nil)
      (let* ((parents (if ngit-merge--drop-head remotes (cons head remotes)))
             (mergetags (when tag-objects
                          (require 'ngit-verify-sign)
                          (ngit-sign--mergetag-headers repo tag-objects parents)))
             (data (concat "tree " (ngit-hex tree)
                           (mapconcat (lambda (p) (concat "\nparent " p)) parents "")
                           "\nauthor " author "\ncommitter " committer
                           (or mergetags "") "\n\n" message))
             (body (if (if (eq sign-option 'no) nil
                         (or (eq sign-option 'yes)
                             (ngit-config-bool repo "commit.gpgSign" nil)))
                       (progn (require 'ngit-sign)
                              (ngit-sign--commit-data repo data sign-key 'merge))
                     data))
             (hex (ngit-hex (ngit-write-object
                             repo "commit" (ngit-i18n-commit-object repo body)))))
        (ngit-update-head repo hex head committer
                          (concat action ": " (ngit--merge-description)))
        (ngit-commit-clear-merge-state repo nil t t)
        hex))))

(defun ngit--merge-abort (repo &optional target)
  "Reset the merging index like reset --merge, preserving unrelated edits."
  (unless (or target (file-exists-p (ngit--merge-file repo "MERGE_HEAD")))
    (ngit--die "fatal: There is no merge to abort (MERGE_HEAD missing)."))
  (let* ((head (ngit-resolve-ref repo "HEAD"))
         (tree (ngit--switch-tree repo (or target head)))
         (index (ngit-read-index repo)) (old (aref index 0))
         (targets nil) (deletes nil) (dropped (make-hash-table :test 'equal))
         (i 0) (root (ngit-ct-new)))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (while (< i (length old))
      (let* ((e (aref old i)) (path (aref e 0))
             (group (ngit-index-group old i))
             (target (ngit--literal-entry repo tree path))
             (same (and target (= (aref e 3) 0)
                        (= (aref e 2) (car target)) (equal (aref e 1) (cdr target)))))
        (unless same
          (when (and (= (aref e 3) 0)
                     (not (ngit--switch-worktree-clean-p repo index e)))
            (ngit--die (concat "error: Entry '%s' not uptodate. Cannot merge.\n"
                               "fatal: Could not reset index file to revision 'HEAD'.") path))
          (puthash path t dropped)
          (push e deletes))
        (setq i (car group))))
    (ngit--flatten-tree
     repo tree ""
     (lambda (path mode bin)
       (let ((e (ngit-index-lookup old path)))
         (unless (ngit--switch-same-entry-p e mode bin)
           (puthash path t dropped)
           (push (ngit--switch-entry path mode bin nil) targets)))))
    ;; reset --merge protects files created after a merge deleted their
    ;; indexed counterparts.  Check all targets before removing any path.
    (let ((untracked (car (ngit-add-untracked repo '("") (ngit--tracked-set old)))))
      (dolist (e targets)
        (when (and (not (ngit-index-lookup old (aref e 0)))
                   (ngit--switch-untracked-conflicts untracked (aref e 0)))
          (ngit--die
           (concat "error: Untracked working tree file '%s' would be overwritten by merge.\n"
                   "fatal: Could not reset index file to revision 'HEAD'.") (aref e 0)))))
    (let ((lock (ngit-repo-lock repo (ngit-index-file repo)))
          (checked (make-hash-table :test 'eql)) (fresh nil))
      (unwind-protect
          (progn
            (dolist (e deletes) (ngit--unlink-entry repo e))
            (dolist (e (nreverse targets)) (push (ngit-checkout-entry repo e) fresh))
            (let ((entries (ngit-index-overlay old (nreverse fresh) dropped)))
              (aset index 0 entries)
              ;; reset --merge discards resolve-undo rather than recording
              ;; the aborted stages as newly resolved paths.
              (aset index 8 nil)
              (aset index 9 nil)
              (ngit--reset-refresh repo index entries checked t)
              (ngit-ct-update repo root entries)
              (ngit-commit-lock lock (ngit-index-bytes repo index entries root checked))
              (setq lock nil)))
        (when lock (ngit-unlock lock))))
    (aset repo 6 nil)
    (ngit--merge-orig-head repo head)
    (if (and target (not (equal target head)))
        (ngit-update-head repo target head (ngit-ident repo "COMMITTER")
                          (concat "reset: moving to " target))
      ;; A detached HEAD which does not move gets no reflog entry.
      (when (string-prefix-p "ref: " (ngit-read-ref repo "HEAD"))
        (ngit--append-reflog repo "HEAD" head head (ngit-ident repo "COMMITTER")
                             (concat "reset: moving to " (or target "HEAD")))))
    (ngit-commit-clear-merge-state repo)
    (when (ngit-sparse-if-enabled repo)
      (let ((ngit-sparse--per-path t)) (ngit-sparse-after repo)))
    (when (ngit--merge-autostash-waiting-p repo)
      ;; `reset --merge REV' abandons the merge; `merge --abort' undoes it.
      (ngit-autostash-finish-merge repo (and target t)))
    0))

(defun ngit--merge-log-config (repo)
  "How many commits merge.log asks to list: a number, or 20 for true."
  (let ((value (or (ngit-config-get repo "merge.log") (ngit-config-get repo "merge.summary"))))
    (cond ((null value) 0)
          ((and (stringp value) (string-match-p "\\`[0-9]+\\'" value)) (string-to-number value))
          ((ngit--config-boolean-value value "merge.log") 20)
          (t 0))))

(defun ngit-merge--resolve-parent (repo name &optional parent-and-object)
  (let* ((hex (ngit-rev-try repo name))
         (parent (and hex (ngit-object-exists-p repo (ngit-unhex hex))
                      (ngit-rev--peel-onion repo hex 'commit name))))
    (unless parent
      (ngit--die-with 1 "merge: %s - not something we can merge" name))
    (if parent-and-object (cons parent hex) parent)))

(defun ngit--merge-head-object (repo name commit)
  "What MERGE_HEAD records for NAME: its tag object when it is annotated."
  (let ((hex (and name (ngit-rev-try repo name))))
    (if (and hex (not (equal hex commit))
             (eq (car (ngit-read-object repo (ngit-unhex hex))) 'tag)
             (equal (ngit-peel repo hex 'commit t) commit))
        hex
      commit)))

(defun ngit--merge-upstream (repo)
  "The remote-tracking branch that `merge' without a name merges."
  (let* ((raw (ngit-read-ref repo "HEAD"))
         (branch (and raw (string-prefix-p "ref: refs/heads/" raw) (substring raw 16)))
         (key (concat "branch." (ngit-refname-text (or branch "")) "."))
         (merge (ngit-config-get repo (concat key "merge"))))
    (unless (ngit-config-bool repo "merge.defaultToUpstream" t)
      (ngit--die "fatal: No commit specified and merge.defaultToUpstream not set."))
    (unless branch (ngit--die "fatal: No current branch."))
    (unless (ngit-config-get repo (concat key "remote"))
      (ngit--die "fatal: No remote for the current branch."))
    (unless merge (ngit--die "fatal: No default upstream defined for the current branch."))
    (or (car (ngit-rev-interpret-branch repo "@{upstream}"))
        (ngit--die "fatal: No remote-tracking branch for %s from %s" merge
                   (ngit-config-get repo (concat key "remote"))))))

(defun ngit--merge-early-part (repo name)
  "Return (BRANCH . SUFFIX) when NAME is BRANCH^... or BRANCH~N, or nil.
SUFFIX says for the message that the branch is not merged whole."
  (when (string-match "\\(?:\\^+\\|~[0-9]*\\)\\'" name)
    (let ((branch (substring name 0 (match-beginning 0)))
          (steps (match-string 0 name)))
      (when (ngit-resolve-ref repo (concat "refs/heads/" branch))
        (cons branch (if (string-match-p "\\`~0+\\'" steps) "" " (early part)"))))))

(defun ngit--merge-name-hex (repo name)
  "The object NAME stands for, without the warnings of a first lookup."
  (or (cdr (ngit-dwim-ref repo name)) (ngit-rev-try repo name)))

(defun ngit--merge-tag (repo name)
  "Return (HEX . PLACE) when NAME is a tag or a ref below refs/tags/, or nil.
PLACE is `foreign' for a tag object that the ref of its own name is not."
  (let* ((hex (let ((ngit-rev-no-broken-warning t)) (ngit-rev-try repo name)))
         (object (and hex (ngit-object-exists-p repo (ngit-unhex hex))
                      (eq (ngit--object-type repo hex) 'tag)
                      (ngit-read-object repo (ngit-unhex hex)))))
    (cond (object
           (let ((own (ngit-header (ngit-parse-commit (cdr object)) "tag")))
             (cons hex (if (and own (equal hex (ngit-resolve-ref repo (concat "refs/tags/" own))))
                           'own 'foreign))))
          ((and hex (string-prefix-p "refs/tags/" (or (car (ngit-dwim-ref repo name)) "")))
           (cons hex nil)))))

(defun ngit--merge-tag-comment (repo data &optional comment)
  "Return the signature comment for annotated tag DATA in REPO."
  (require 'ngit-verify-sign)
  (let* ((parts (ngit-sign--tag-parts data))
         (verified (and parts (ngit-sign--verify-gpg repo (car parts) (cadr parts) nil nil t)))
         (diagnostic (and verified (zerop (car verified)) (nth 2 verified))))
    (when diagnostic
      (let ((prefix (concat (or comment "#") " ")))
        (concat "\n\n"
                (mapconcat (lambda (line) (concat prefix line))
                           (split-string
                            (concat (string-trim-right (cadr parts) "\n") "\n"
                                    (string-trim-right diagnostic "\n"))
                            "\n" t)
                           "\n"))))))

(autoload 'ngit-seq-strategy-find "ngit-sequencer-strategy")

(defun ngit-merge--recursive-verbose (repo head name bases)
  "Print recursive strategy diagnostics for HEAD merging NAME over BASES."
  (ngit--emit "Merging:\n" (ngit-abbrev repo head) " " (ngit--subject-of repo head) "\n"
              "virtual " name "\nfound " (number-to-string (length bases))
              " common ancestor" (if (= (length bases) 1) "" "s") ":\n")
  (dolist (base bases)
    (let ((hex (ngit--c-hex base)))
      (ngit--emit (ngit-abbrev repo hex) " " (ngit--subject-of repo hex) "\n"))))

(defun ngit-merge--resolve-option-error (option &optional short)
  "Report the read-tree error for OPTION from the resolve strategy."
  (require 'ngit-cli-usage)
  (ngit-native-write-stderr
   (concat (format (if short "error: unknown switch `%c'\n" "error: unknown option `%s'\n")
                   option)
           (ngit-cli--usage-text "read-tree"))))

(defun ngit-merge--trial-output (result strategy verbosity)
  "Print the queued diagnostics for a strategy being discarded."
  (let* ((recursive (equal strategy "recursive"))
         (messages (plist-get result :messages))
         (groups (and recursive (reverse (plist-get result :path-messages))))
         (ordered
          (if groups
              (apply #'append
                     (mapcar (lambda (group)
                               (let ((lines (cdr group)))
                                 (if (and (car lines) (cadr lines)
                                          (string-prefix-p "CONFLICT (" (car lines))
                                          (string-prefix-p "Auto-merging " (cadr lines)))
                                     (append (list (cadr lines) (car lines)) (cddr lines))
                                   lines)))
                             groups))
            messages)))
    (dolist (line messages)
      (when (string-prefix-p "warning:" line)
        (if recursive (ngit-native-write-stderr (concat line "\n"))
          (ngit--emit line "\n"))))
    (unless (and recursive (<= verbosity 0))
      (dolist (line ordered)
        (unless (or (string-prefix-p "warning:" line)
                    (and recursive (= verbosity 1) (string-prefix-p "Auto-merging " line)))
          (ngit--emit line "\n"))))))

(defun ngit-merge--trial-conflict-count (result)
  (cl-count-if (lambda (entry) (> (aref entry 3) 0))
               (plist-get result :entries)))

(defun ngit-merge--trial-needs-fallback-p (result)
  (or (plist-get result :conflicted) (plist-get result :conflicts)
      (plist-get result :strategy-failed)))

(defun ngit-merge--strategy-argument (name)
  (unless (or (member name '("octopus" "ours" "recursive" "resolve" "subtree" "ort"))
              (ngit-seq-strategy-find name))
    (ngit--die-with 1 "Could not find merge strategy '%s'.\nAvailable strategies are: octopus ours recursive resolve subtree." name))
  name)

(defun ngit-merge--branch-options (repo)
  "Return the configured option arguments for the checked-out branch."
  (let ((head (ngit-read-ref repo "HEAD")))
    (when (and head (string-prefix-p "ref: refs/heads/" head))
      (let* ((key (concat "branch." (substring head 16) ".mergeoptions"))
             (value (ngit-config-get repo key)))
        (when (stringp value)
          (ngit-cli--split-command-line value (format "Bad %s string" key)))))))

;;;###autoload
(defun ngit-cmd-merge (repo args)
  (let ((quiet nil) (messages nil) (ff 'yes) (ff-no-ff-explicit nil)
        (squash nil) (no-commit nil)
        (stat (ngit-config-bool repo "merge.stat" t)) (log-count (ngit--merge-log-config repo)) (alone (null (cdr args)))
        (abort nil) (continue nil) (explicit-commit nil) (snapshot nil) (names nil)
        (no-verify nil) (edit 'default) (cleanup nil) (into-name nil) (rerere nil)
        (strategy nil) (strategies nil) (external nil) (sign-option nil) (sign-key nil) (signoff nil) (quit nil) (heads nil) (titled nil) (autostash 'config)
        (xopts nil) (unrelated nil) (keep-ignored nil)
        (verify-signatures (ngit-config-bool repo "merge.verifySignatures" nil))
        (verbosity (ngit-config-int repo "merge.verbosity" 2))
        staged-renames)
    (when (equal args '("-h")) (ngit--option-help "merge"))
    (unless (ngit-repo-toplevel repo)
      (ngit--die "fatal: this operation must be run in a work tree"))
    ;; Merge always enables diffstat rename detection, but still parses the
    ;; diff configuration.
    (let ((setting (ngit-config-get repo "diff.renames")))
      (setq staged-renames
            (cond ((null setting) t)
                  ((and (stringp setting) (member (downcase setting) '("copy" "copies"))) 'copies)
                  (t (ngit--config-boolean-value setting "diff.renames")))))
    (let* ((config (ngit-config-get repo "merge.ff"))
           (value (and (stringp config) (downcase config))))
      (cond ((equal config "only") (setq ff 'only))
            ((or (member value '("false" "no" "off" ""))
                 (and value (string-match-p "\\`[+-]?0+\\'" value)))
             (setq ff 'no ff-no-ff-explicit t))))
    ;; Config supplies defaults for options, while only the command line
    ;; supplies operands.
    (dolist (args (list (ngit-merge--branch-options repo) args))
      (setq names nil)
      (while args
        (setq args (ngit--short-options args "merge" "qnev" "msFX"
                                       '((?S . "--gpg-sign"))))
        (let ((a (pop args)))
          (cond
           ((member a '("-q" "--quiet")) (setq quiet t))
           ((member a '("-v" "--verbose" "--no-verbose" "--no-quiet")) (setq quiet nil))
           ((member a '("-h" "--help" "--help-all"))
            (require 'ngit-cli-usage)
            (ngit--emit (ngit-cli--usage-text "merge"))
            (ngit--die-with 129 ""))
           ((member a '("-X" "--strategy-option"))
            (push (or (pop args) (ngit--option-missing "merge" a)) xopts))
           ((string-prefix-p "--strategy-option=" a) (push (substring a 18) xopts))
           ((and (> (length a) 2) (string-prefix-p "-X" a)) (push (substring a 2) xopts))
           ((string= a "--no-strategy-option") (setq xopts nil))
           ((string= a "--allow-unrelated-histories") (setq unrelated t))
           ((string= a "--no-allow-unrelated-histories") (setq unrelated nil))
           ;; Progress only shows for a checkout that takes seconds.
           ((member a '("--progress" "--no-progress")) nil)
           ((string= a "--overwrite-ignore") (setq keep-ignored nil))
           ((string= a "--no-overwrite-ignore") (setq keep-ignored t))
           ;; builtin/merge.c's option_parse_message() gives -m and --message
           ;; the same byte concatenation, so keep the two spellings identical.
           ((member a '("-m" "--message"))
            (push (or (pop args) (ngit--option-missing "merge" a)) messages))
           ((string-prefix-p "--message=" a) (push (substring a 10) messages))
           ((string= a "--no-message") (setq messages nil))
           ((string= a "--no-strategy") (setq strategies nil))
           ((or (member a '("-s" "--strategy" "-F" "--file"))
                (string-prefix-p "--strategy=" a) (string-prefix-p "--file=" a)
                (and (> (length a) 2) (or (string-prefix-p "-s" a) (string-prefix-p "-F" a))))
            (let* ((long (string-prefix-p "--" a))
                   (equals (and long (string-search "=" a)))
                   (flag (cond (equals (substring a 0 equals)) (long a) (t (substring a 0 2))))
                   (value (cond (equals (substring a (1+ equals)))
                                ((and (not long) (> (length a) 2)) (substring a 2))
                                (t (or (pop args) (ngit--option-missing "merge" a))))))
              (cond ((member flag '("-F" "--file"))
                     (push (condition-case nil
                               (ngit--read-file (expand-file-name value))
                             (file-error
                              (ngit--die-with 129 "error: could not read file '%s'" value)))
                           messages))
                    (t (push (ngit-merge--strategy-argument value) strategies)))))
           ((string= a "--signoff") (setq signoff t))
           ((string= a "--no-signoff") (setq signoff nil))
           ((string= a "--quit") (setq quit t))
           ((string= a "--autostash") (setq autostash t))
           ((string= a "--no-autostash") (setq autostash nil))
           ((and (string-prefix-p "-m" a) (> (length a) 2)) (push (substring a 2) messages))
           ((string= a "--no-into-name") (setq into-name nil))
           ((or (string= a "--into-name") (string-prefix-p "--into-name=" a))
            (setq into-name (if (string= a "--into-name")
                                (or (pop args) (ngit--option-missing "merge" a))
                              (substring a 12))))
           ((string= a "--ff") (setq ff 'yes ff-no-ff-explicit nil))
           ((string= a "--no-ff") (setq ff 'no ff-no-ff-explicit t))
           ((string= a "--ff-only") (setq ff 'only ff-no-ff-explicit nil))
           ((string= a "--squash") (setq squash t))
           ((string= a "--no-squash") (setq squash nil))
           ((string= a "--no-commit") (setq no-commit t))
           ((string= a "--commit") (setq no-commit nil explicit-commit t))
           ((member a '("--stat" "--summary")) (setq stat t))
           ((member a '("-n" "--no-stat" "--no-summary")) (setq stat nil))
           ((string= a "--log") (setq log-count 20))
           ((string-prefix-p "--log=" a) (setq log-count (string-to-number (substring a 6))))
           ((string= a "--no-log") (setq log-count 0))
           ((string= a "--abort") (setq abort t))
           ((string= a "--continue") (setq continue t))
           ((string= a "--no-verify") (setq no-verify t))
           ((string= a "--verify") (setq no-verify nil))
           ((string= a "--verify-signatures") (setq verify-signatures t))
           ((string= a "--no-verify-signatures") (setq verify-signatures nil))
           ((member a '("-S" "--gpg-sign")) (setq sign-option 'yes sign-key nil))
           ((string-prefix-p "-S" a) (setq sign-option 'yes sign-key (substring a 2)))
           ((string-prefix-p "--gpg-sign=" a)
            (setq sign-option 'yes sign-key (substring a (length "--gpg-sign="))))
           ((string= a "--no-gpg-sign") (setq sign-option 'no sign-key nil))
           ((string= a "--rerere-autoupdate") (setq rerere t))
           ((string= a "--no-rerere-autoupdate") (setq rerere 'no))
           ((string= a "--no-edit") (setq edit nil))
           ((member a '("-e" "--edit")) (setq edit t))
           ((string-prefix-p "--cleanup=" a) (setq cleanup (substring a 10)))
           ((string= a "--cleanup")
            (setq cleanup (or (pop args) (ngit--option-missing "merge" "--cleanup"))))
           ((ngit--option-stop-p a) (setq names (append (reverse args) names) args nil))
           ((string= a "-") (push a names))
           ((string-prefix-p "-" a)
            (when (and (null args) (member a '("--into-name" "--message")))
              (ngit--option-missing "merge" a))
            (or (ngit--option-error "merge" a "error: unknown option '%s'"
                                    (string-remove-prefix "--" (string-remove-prefix "-" a)))
                (ngit--die-with 129 "error: merge option '%s' is not supported" a)))
           (t (push a names))))))
    (setq names (nreverse names) messages (nreverse messages) xopts (nreverse xopts)
          strategies (nreverse strategies) strategy (car strategies))
    (when quiet (setq stat nil))
    (when squash (setq no-commit t))
    (setq ngit-merge--credit (eq edit t))
    (when (eq edit 'default)
      (if (and (not messages) (not (equal (getenv "GIT_MERGE_AUTOEDIT") "no")))
          (progn (require 'ngit-editor) (setq edit (ngit-editor-merge-autoedit messages)))
        (setq edit nil)))
    (when edit (require 'ngit-editor))
    (setq cleanup (if (or edit cleanup (ngit-config-get repo "commit.cleanup"))
                      (progn (require 'ngit-editor)
                             (ngit-editor-cleanup-mode repo cleanup edit)) "whitespace"))
    (when (and strategy (not (member strategy '("octopus" "ours" "recursive" "resolve" "subtree" "ort"))))
      (when (cdr strategies)
        (ngit--die "ngit: an external merge strategy with other strategies is not supported"))
      (setq external (ngit-seq-strategy-find strategy)))
    ;; Suppress fast-forwarding when the strategy list includes ours.
    (when (member "ours" strategies) (setq ff 'no))
    ;; With an explicit octopus strategy followed by a fallback, even a
    ;; fast-forwardable single head must exercise the requested strategy list.
    (when (and (equal strategy "octopus") (cdr strategies)) (setq ff 'no))
    ;; The subtree strategy performs its own non-fast-forward tree merge and
    ;; likewise does not use merge.ff=only as an early refusal.
    (when (member "subtree" strategies) (setq ff 'no))
    (when (and (or quit abort continue) (not alone))
      (require 'ngit-cli-usage)
      (ngit-native-write-stderr
       (concat (format "fatal: --%s expects no arguments\n\n"
                       (cond (abort "abort") (quit "quit") (t "continue")))
               (ngit-cli--usage-text "merge")))
      (ngit--die-with 129 ""))
    (when (and (or abort continue) (not alone))
      (require 'ngit-cli-usage)
      (ngit-native-write-stderr
       (concat "fatal: " (if abort "--abort" "--continue") " expects no arguments\n\n"
               (ngit-cli--usage-text "merge")))
      (ngit--die-with 129 ""))
    (cond
     (quit (ngit-commit-clear-merge-state repo nil t t)
           (when (ngit--merge-autostash-waiting-p repo) (ngit-autostash-finish-merge repo t))
           0)
     (abort (ngit--merge-abort repo))
     (continue
      (unless (file-exists-p (ngit--merge-file repo "MERGE_HEAD"))
        (ngit--die "fatal: There is no merge in progress (MERGE_HEAD missing)."))
      (ngit-cmd-commit repo nil))
     (t
      (ngit-merge--require-resolved-index repo)
      (when (file-exists-p (ngit--merge-file repo "MERGE_HEAD"))
        (ngit--die (concat "fatal: You have not concluded your merge (MERGE_HEAD exists)."
                           (if (ngit-config-bool repo "advice.resolveConflict" t)
                               "\nPlease, commit your changes before you merge." ""))))
      (when (file-exists-p (ngit--merge-file repo "CHERRY_PICK_HEAD"))
        (ngit--die (concat "fatal: You have not concluded your cherry-pick (CHERRY_PICK_HEAD exists)."
                           (if (ngit-config-bool repo "advice.resolveConflict" t)
                               "\nPlease, commit your changes before you merge." ""))))
      (when (and squash ff-no-ff-explicit)
        (ngit--die "fatal: options '--squash' and '--no-ff.' cannot be used together"))
      (when (and squash explicit-commit) (ngit--die "fatal: options '--squash' and '--commit.' cannot be used together"))
      (unless names (setq names (list (ngit--merge-upstream repo))))
      (when (equal names '("-")) (setq names '("@{-1}")))
      (let* ((action (or (getenv "GIT_REFLOG_ACTION")
                         (concat "merge " (mapconcat #'identity names " "))))
             (name (car names)) (head (ngit-resolve-ref repo "HEAD"))
             (several (or (cdr names)
                          (and (equal name "FETCH_HEAD")
                               (cdr (ngit--merge-fetch-heads repo)))))
             (_ (when (or several strategy)
                  (setq heads (ngit-octopus-heads repo head names strategy))))
             (_ (when (and heads (car heads) (not (getenv "GIT_REFLOG_ACTION")))
                  (setq action (ngit-octopus-action heads))))
             (_ (when (and heads (= (length (car heads)) 1)
                           (member strategy '(nil "ort" "recursive" "resolve" "octopus" "subtree")))
                  ;; One head remains, so this is an ordinary merge.
                  (let ((only (car (car heads))))
                    (setq name (aref only 0) titled (nth 2 heads) heads nil))))
             (fetched (and (not heads) (equal name "FETCH_HEAD")
                           (car (ngit--merge-fetch-heads repo))))
             (_ (when (and fetched (not (getenv "GIT_REFLOG_ACTION")))
                  (setq action (concat "merge " (car fetched)))))
             (remote (unless heads (ngit-merge--resolve-parent repo name)))
             (tag (and (not heads) (ngit--merge-tag repo (or (car fetched) name))))
             (already-merged
              (and head remote (or verify-signatures (and tag (not messages)))
                   (progn
                     (require 'ngit-branch)
                     (ngit--in-merge-bases repo (ngit-commit remote) (ngit-commit head)))))
             (tag-comment (and (cdr tag) (not messages) (not already-merged)
                               (ngit--merge-tag-comment
                                repo (cdr (ngit-read-object repo (ngit-unhex (car tag)))))))
             (_ (when (and verify-signatures remote (not already-merged))
                  (require 'ngit-verify-sign)
                  (ngit-sign--verify-merge-head repo remote)))
             (_ (when (and verify-signatures heads)
                  (require 'ngit-verify-sign)
                  (dolist (incoming (car heads))
                    (ngit-sign--verify-merge-head repo (aref incoming 1)))))
             (_ (when tag
                  ;; Git records a tag that is not in its own place under
                  ;; refs/tags/ by a merge commit.
                  (when (and head (eq ff 'yes) (eq (cdr tag) 'foreign)) (setq ff 'no))))
             (_ (when (and (not heads) (not titled)
                           (or tag (ngit--merge-early-part repo name)))
                  (require 'ngit-merge-octopus)
                  (setq titled (list (vector (or (car fetched) name) remote
                                             (or (cdr fetched) (ngit-octopus--describe repo name)))))))
             ;; merge_name: @{-N} and X@{u} are titled by the branch they name.
             (title (let ((it (and (string-search "@{" name)
                                   (ngit-rev-interpret-branch repo name))))
                      (cond ((cdr it) (require 'ngit-status) (ngit-shorten-ref repo (car it)))
                            (it (car it))
                            (t name))))
             (bases (and head remote
                         (ngit-merge-bases repo (ngit-commit head) (list (ngit-commit remote)))))
             (ours (ngit--switch-tree repo head)) (theirs (and remote (ngit--switch-tree repo remote))))
        (ngit-hook-setenv "GIT_REFLOG_ACTION" action)
        (when head (ngit--merge-orig-head repo head))
        (setq ngit-merge--signoff signoff
              ngit-merge--autostash (and head (if (eq autostash 'config)
                                                  (ngit-config-bool repo "merge.autostash" nil)
                                                autostash)))
        (ngit--merge-run
         repo squash
         (lambda ()
        (cond
         (heads
          (ngit-octopus-command
           repo head heads
           (list :strategy strategy :external external :xopts xopts :ff ff :squash squash :no-commit no-commit
                 :messages messages :log-count log-count :cleanup cleanup :edit edit
                 :into-name into-name :stat stat :quiet quiet :no-verify no-verify
                 :rerere rerere :unrelated unrelated :action action :name name
                 :strategies strategies
                 :sign-option sign-option :sign-key sign-key)))
         ((null head)
          (when squash (ngit--die "fatal: Squash commit into empty head not supported yet"))
          (when (eq ff 'no)
            (ngit--die "fatal: Non-fast-forward commit does not make sense into an empty head"))
          (require 'ngit-pull-unborn)
          (ngit-tr--pull-into-void repo (list remote)))
         ((and head (or (equal head remote)
                        (and (= (length bases) 1) (equal remote (ngit--c-hex (car bases))))))
          (unless quiet (ngit--emit (if squash "Already up to date. (nothing to squash)\n" "Already up to date.\n")))
          (ngit--merge-nothing-to-do repo)
          0)
         ((and head (not bases) (not unrelated))
          (ngit--die "fatal: refusing to merge unrelated histories"))
         ((and (not (eq ff 'no))
               (or (null head) (and (= (length bases) 1) (equal head (ngit--c-hex (car bases))))))
          (ngit-ident repo "COMMITTER")
          (when (and head (not quiet))
            (ngit--emit "Updating " (ngit-abbrev repo head) ".." (ngit-abbrev repo remote) "\n"))
          (ngit--merge-autostash repo)
          (let ((ngit--switch-keep-ignored keep-ignored))
            (ngit--merge-fast-forward repo head remote ours theirs action messages squash quiet stat))
          0)
         ((eq ff 'only)
          (ngit--die (concat
                      (if (ngit-config-bool repo "advice.diverging" t)
                          "hint: Diverging branches can't be fast-forwarded, you need to either:\nhint:\nhint: \tgit merge --no-ff\nhint:\nhint: or:\nhint:\nhint: \tgit rebase\nhint:\nhint: Disable this message with \"git config advice.diverging false\"\n" "")
                      "fatal: Not possible to fast-forward, aborting.")))
         (t
          (ngit-ident repo "COMMITTER")
          (unless no-commit (ngit-ident repo "AUTHOR"))
          (ngit--merge-autostash repo)
          (when (and (cdr strategies) (or (null head) (not (equal head remote))))
            (ngit--emit "Trying merge strategy " strategy "...\n"))
          (when (and (member strategy '("recursive" "subtree")) (>= verbosity 5))
            (ngit-merge--recursive-verbose repo head name bases))
          (let* ((staged (ngit-diff-tree-index repo ours))
                 (message
                  (when staged
                    (format "error: Your local changes to the following files would be overwritten by merge:\n  %s\n"
                            (mapconcat (lambda (c) (aref c 0))
                                       (if staged-renames
                                           (ngit-diffcore-rename repo staged nil nil
                                                                 (eq staged-renames 'copies))
                                         staged)
                                       " ")))))
            (when (and staged (equal strategy "resolve") (not (cdr strategies))
                       (not no-commit) (= (length bases) 1))
              (ngit-native-write-stderr message)
              (ngit--die-with 2 ""))
            (setq snapshot (ngit--merge-save-state repo head ours staged))
            (when staged
              (cond
               ((cdr strategies)
                (let ((remaining strategies))
                  (while remaining
                    (pcase (pop remaining)
                      ("resolve" (ngit-octopus--report-staged staged))
                      ((or "ort" "recursive" "subtree") (ngit-native-write-stderr message)))
                    (when remaining
                      (ngit--emit "Rewinding the tree to pristine...\n")
                      ;; No trial could install a result over these staged changes.
                      (ngit-update-head repo head head (ngit-ident repo "COMMITTER")
                                        (concat action ": updating HEAD"))
                      (ngit--emit "Trying merge strategy " (car remaining) "...\n")))))
               ((equal strategy "resolve") (ngit-octopus--report-staged staged))
               (t (ngit-native-write-stderr message)))
              (ngit-worktree-replay-merge-stash repo ours snapshot)
              (if (cdr strategies)
                  (ngit--die-with 2 "No merge strategy handled the merge.")
                (ngit--die-with 2 "Merge with strategy %s failed." (or strategy "ort")))))
          (let* ((message (concat (if titled
                              (ngit-octopus-message
                               repo (mapcar (lambda (h) (aref h 2)) titled) head
                               (mapcar (lambda (h) (aref h 1)) titled)
                                                    messages log-count cleanup edit into-name
                                                    (mapcar (lambda (h) (aref h 0)) titled))
                            (ngit--merge-message repo title head remote messages log-count cleanup edit into-name))
                                    (or tag-comment "")))
                 (base (ngit-merge-base-tree repo head remote))
                 (ngit-merge-ancestor-label
                  (cond ((null bases) "empty tree")
                        ((cdr bases) "merged common ancestors")
                        (t (ngit-abbrev repo (ngit--c-hex (car bases))))))
                 (merge-run (lambda ()
                              (let ((ngit-merge-subtree-shift (and (equal strategy "subtree") ""))
                                    (ngit-merge-in-memory
                                     (or ngit-merge-in-memory (cdr strategies)))
                                    (ngit-merge-recursive-order
                                     (or ngit-merge-recursive-order
                                         (member strategy '("recursive" "subtree"))))
                                    (ngit-merge-renormalize
                                     (ngit-config-bool repo "merge.renormalize" nil))
                                    (ngit-merge-verbosity verbosity)
                                    (ngit-merge-skip-conflict-tree
                                     (member strategy '("recursive" "subtree"))))
                                (let ((merge-body (lambda ()
                                                    (ngit-merge-trees
                                                     repo base ours theirs "HEAD"
                                                     (if (equal name "FETCH_HEAD") remote name)))))
                                  (if xopts
                                      (ngit-merge-xopts-call
                                       "merge" xopts t merge-body)
                                    (funcall merge-body))))))
                 (try-strategy
                  (lambda (trivial)
                    (condition-case err
                        (pcase strategy
                          ("resolve"
                           (ngit-merge-resolve-porcelain repo head remote bases xopts trivial quiet))
                          ("ours" (plist-put (ngit-merge-trees repo ours ours ours "HEAD" "HEAD")
                                             :keep-auto-merge t))
                          ("octopus"
                           (or (and trivial (= (length bases) 1)
                                    (ngit-merge-resolve-trivial
                                     repo head remote (ngit-unhex (ngit--c-tree (car bases))) quiet))
                               (list :strategy-failed t)))
                          (_ (funcall merge-run)))
                      (ngit-merge-driver-failed
                       (ngit--die-with
                        2 "error: failed to execute internal merge for %s\nMerge with strategy %s failed."
                        (cadr err) (or strategy "ort"))))))
                 (result (funcall try-strategy (and (not no-commit) (null (cdr strategies)))))
                 (earlier-auto-merge nil)
                 (_ (when (cdr strategies)
                      (let ((remaining (cdr strategies))
                            best best-count)
                        (while (and remaining (ngit-merge--trial-needs-fallback-p result))
                          (unless (plist-get result :strategy-failed)
                            (let ((count (ngit-merge--trial-conflict-count result)))
                              (when (or (null best-count) (<= count best-count))
                                (setq best strategy best-count count))))
                          (unless (plist-get result :keep-auto-merge)
                            (when (plist-get result :tree)
                              (setq earlier-auto-merge (ngit-merge-result-tree result))))
                          (ngit-merge--trial-output result strategy verbosity)
                          (setq strategy (pop remaining))
                          (ngit--emit "Rewinding the tree to pristine...\n")
                          (when snapshot
                            (ngit-worktree-replay-merge-stash repo ours snapshot)
                            (setq earlier-auto-merge (ngit--switch-tree repo snapshot)))
                          (ngit--emit "Trying merge strategy " strategy "...\n")
                          (setq result (funcall try-strategy nil)))
                        (when (and best (not (equal best strategy))
                                   (ngit-merge--trial-needs-fallback-p result)
                                   (or (plist-get result :strategy-failed)
                                       (< best-count (ngit-merge--trial-conflict-count result))))
                          (unless (plist-get result :keep-auto-merge)
                            (when (plist-get result :tree)
                              (setq earlier-auto-merge (ngit-merge-result-tree result))))
                          (ngit-merge--trial-output result strategy verbosity)
                          (ngit--emit "Rewinding the tree to pristine...\n"
                                      "Using the " best " strategy to prepare resolving by hand.\n")
                          (setq strategy best result (funcall try-strategy nil))))))
                 (_ (when (and (equal strategy "recursive") (< verbosity 2))
                      (setq result
                            (plist-put result :messages
                                       (if (<= verbosity 0) nil
                                         (seq-remove (lambda (line)
                                                       (string-prefix-p "Auto-merging " line))
                                                     (plist-get result :messages)))))))
                 (conflicts (plist-get result :conflicts))
                 (conflicted (or conflicts (plist-get result :conflicted))))
            (when (plist-get result :strategy-failed)
              (if (cdr strategies)
                  (ngit--die-with 2 "No merge strategy handled the merge.")
                (ngit--die-with 2 "Merge with strategy %s failed." (or strategy "ort"))))
            (when (member strategy '("recursive" "subtree"))
              (setq result (plist-put result :keep-auto-merge t)))
            (when (equal strategy "subtree")
              (setq result
                    (plist-put result :messages
                               (if (<= verbosity 0)
                                   (seq-filter (lambda (line)
                                                 (string-prefix-p "warning: " line))
                                               (plist-get result :messages))
                                 (if (= verbosity 1)
                                     (seq-remove (lambda (line)
                                                   (string-prefix-p "Auto-merging " line))
                                                 (plist-get result :messages))
                                   (plist-get result :messages))))))
            (let ((ngit-merge-recursive-order
                   (or ngit-merge-recursive-order
                       (member strategy '("recursive" "subtree")))))
              (condition-case err
                  (ngit-merge-apply
                   repo result ours
                   (if (and (equal strategy "recursive") (< verbosity 2) (not conflicted)
                            (member "ours" xopts))
                       'rebase quiet))
                (ngit-fatal
                 (if (equal (cadr err) "Aborting")
                     (progn
                       (ngit-native-write-stderr "Aborting\n")
                       (when snapshot (ngit-worktree-replay-merge-stash repo ours snapshot))
                       (if (cdr strategies)
                           (ngit--die-with 2 "No merge strategy handled the merge.")
                         (ngit--die-with 2 "Merge with strategy %s failed." (or strategy "ort"))))
                   (signal (car err) (cdr err))))))
            (when (and earlier-auto-merge (plist-get result :keep-auto-merge))
              (ngit-ref-write repo "AUTO_MERGE" (ngit-hex earlier-auto-merge)))
            (when (plist-get result :resolve-texts)
              (ngit-octopus--write-conflict-texts repo (plist-get result :resolve-texts)))
            (ngit--merge-conclude
             repo head remote (plist-get result :tree) conflicts conflicted message ours
             (list :strategy (unless (plist-get result :trivial) (or strategy "ort"))
                   :no-ff (or (eq ff 'no) (equal strategy "subtree"))
                   :squash squash :no-commit no-commit
                   :sign-option sign-option :sign-key sign-key
                   :tag-objects (and (cdr tag) (list (car tag)))
                   :quiet quiet :stat stat :no-verify no-verify :edit edit :cleanup cleanup
                   :rerere rerere :name name :strategies strategies))))))))))))

(defun ngit--merge-conclude (repo head remotes tree conflicts conflicted message ours options)
  "Finish a merge whose result is in the index: commit it or save its state.
REMOTES is a commit or a list of commits, OURS the tree before the merge."
  (let* ((squash (plist-get options :squash))
         (no-ff (plist-get options :no-ff))
         (name (plist-get options :name))
         (ngit-merge--strategy (plist-get options :strategy)))
    (when squash (ngit--merge-squash-message repo head remotes))
    (if (or conflicted (plist-get options :no-commit))
        (prog2
          (ngit--merge-state
           repo (unless squash
                  (mapconcat #'identity
                             (or (plist-get options :merge-objects)
                                 (mapcar (lambda (hex) (ngit--merge-head-object repo name hex))
                                         (ensure-list remotes)))
                             "\n"))
                             (if (and (plist-get options :edit)
                                      (not (string-suffix-p "\n" message)))
                                 (concat message "\n")
                               message)
                             no-ff conflicts squash conflicted (plist-get options :cleanup))
          (if conflicted
              (progn (ngit-rerere repo (plist-get options :rerere))
                     (ngit--emit "Automatic merge failed; fix conflicts and then commit the result.\n")
                     (when (and (bound-and-true-p ngit-merge-submodule-conflicts)
                                (ngit-config-bool repo "advice.submodulemergeconflict" t))
                       (ngit-native-write-stderr (ngit-merge-submodule-hint)))
                     1)
            (ngit-native-write-stderr "Automatic merge went well; stopped before committing as requested\n")
            (when squash (ngit-hook-run repo "post-merge" '("1")))
            0)
          ;; git says this whether or not there was anything to stash.
          (when ngit-merge--autostash
            (ngit--emit "When finished, apply stashed changes with `git stash pop`\n")))
      (if (not (ngit--merge-commit repo head remotes tree message name no-ff
                                   (plist-get options :no-verify) (plist-get options :edit)
                                   (plist-get options :cleanup)
                                   (plist-get options :sign-option)
                                   (plist-get options :sign-key)
                                   (plist-get options :tag-objects)))
          (progn
            (ngit-native-write-stderr "Not committing merge; use 'git commit' to complete the merge.\n")
            1)
        (when (and ngit-merge--strategy (not (plist-get options :quiet)))
          (ngit--emit (ngit--merge-description) "\n"))
        (when (plist-get options :stat) (ngit--merge-stat repo ours tree))
        (ngit-hook-run repo "post-merge" '("0"))
        0))))

(defun ngit--merge-fast-forward (repo head remote ours theirs action messages squash quiet stat)
  "Run unpack-trees' fast-forward without creating a merge commit."
  (when (bound-and-true-p ngit-merge--stashed) (setq ngit-merge--stashed 'forwarded))
  (let ((ngit-convert-filter-revision (cons nil remote)))
    (ngit--switch-twoway repo ours theirs "merge"))
  (let ((label (if messages "Fast-forward (no commit created; -m option ignored)"
                 "Fast-forward")))
    (unless quiet (ngit--emit label "\n"))
    (if squash
        (ngit--merge-squash-message repo head remote)
      (ngit-update-head repo remote head (ngit-ident repo "COMMITTER")
                        (concat action ": " label))))
  (when stat (ngit--merge-stat repo ours theirs))
  (ngit-commit-clear-merge-state repo nil t t)
  (ngit-hook-run repo "post-merge" (list (if squash "1" "0"))))

(provide 'ngit-merge)

;;; ngit-merge.el ends here
