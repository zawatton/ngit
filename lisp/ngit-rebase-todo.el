;;; ngit-rebase-todo.el --- rebase --interactive todo list -*- lexical-binding: t; -*-

;;; Commentary:
;; Cold module: the todo list of `rebase -i', its editor, parser and the
;; commands the plain rebase loop does not have.  label, reset and merge are
;; carried out by ngit-rebase-merges.

;;; Code:

(require 'ngit-sequencer)
(require 'ngit-editor)

(defconst ngit-rebase-todo-commands
  '(("pick" . "p") ("reword" . "r") ("edit" . "e") ("squash" . "s")
    ("fixup" . "f") ("exec" . "x") ("break" . "b") ("drop" . "d")
    ("update-ref" . "u") ("noop" . nil) ("label" . "l") ("reset" . "t")
    ("merge" . "m")))

(defun ngit-rebase-todo-split (line)
  "Split the todo LINE into (COMMAND . REST)."
  (if (string-match "\\`[ \t]*\\([^ \t]+\\)[ \t]*\\(.*\\)\\'" line)
      (let* ((word (match-string 1 line)) (rest (match-string 2 line)))
        (cons (or (car (rassoc word ngit-rebase-todo-commands)) word) rest))
    (cons "" "")))

(defun ngit-rebase-todo-parse-pick (rest)
  "Return (FLAG HEX SUBJECT) of the arguments REST of a commit command."
  (let (flag)
    (when (string-match "\\`\\(-[Cc]\\)[ \t]+" rest)
      (setq flag (match-string 1 rest) rest (substring rest (match-end 0))))
    (string-match "\\`\\([^ \t]*\\)[ \t]*\\(.*\\)\\'" rest)
    (list flag (match-string 1 rest) (match-string 2 rest))))

(defun ngit-rebase-todo-subject (repo hex &optional utf8)
  "Return the subject of HEX as todo bytes.  Linear lists request UTF8."
  (let* ((fmt (ngit-config-get repo "rebase.instructionformat"))
         (format-subject (not (member fmt '(nil ""))))
         (recode (and utf8 (not (ngit-i18n-utf8-p (ngit-i18n-target repo))))))
    (ngit-refname-bytes
     (if (not (or recode format-subject))
         (ngit--subject-of repo hex)
       (require 'ngit-log)
       (let* ((ngit-i18n-target (if recode "UTF-8" ngit-i18n-target))
              (commit (ngit-commit hex)))
         ;; Leave the cached commit in the encoding the replay uses.
         (when recode
           (setq commit (copy-sequence commit))
           (aset commit 10 nil))
         (ngit-parse-commit-object repo commit)
         (if format-subject (ngit-format-user commit fmt nil)
           (ngit--subject (ngit--c-message commit))))))))

(defun ngit-rebase-todo-generate (repo commits execs)
  "The todo lines, with full object names, for COMMITS."
  (let (out)
    (dolist (hex commits)
      (progn
        (push (concat "pick " hex " " (ngit-rebase-todo-subject repo hex t)
                      (if (equal (ngit-seq-tree repo hex) (ngit-seq-parent-tree repo hex))
                          (concat " " (ngit-refname-bytes (ngit-editor-comment repo)) " empty") ""))
              out)))
    (setq out (nreverse out))
    (when ngit-rebase-todo-autosquash
      (setq out (ngit-rebase-todo-squash-order repo out)))
    (if (null execs) out
      ;; An exec follows each pick together with its fixup chain.
      (let (result)
        (while out
          (push (pop out) result)
          (unless (and out (string-match-p "\\`\\(fixup\\|squash\\) " (car out)))
            (dolist (command execs) (push (concat "exec " (ngit-refname-bytes command)) result))))
        (nreverse result)))))

(defvar ngit-rebase-todo-autosquash nil)

(defun ngit-rebase-todo-squash-order (repo lines)
  "Move the fixup!, squash! and amend! picks of LINES after their targets."
  (let (groups)
    ;; GROUPS is a reversed list of (HEX SUBJECT . REVERSED-LINES).
    (dolist (line lines)
      (let* ((hex (cond ((string-match "\\`merge -[Cc] \\([^ ]+\\)" line) (match-string 1 line))
                        ((string-prefix-p "pick " line) (cadr (split-string line " ")))))
             (subject (if hex (ngit--subject-of repo hex) ""))
             (text (if (string-prefix-p "pick " line) subject "")) kind target)
        (while (string-match "\\`\\(fixup\\|squash\\|amend\\)! +" text)
          (unless kind (setq kind (match-string 1 text)))
          (setq text (substring text (match-end 0))))
        (when kind
          (setq target
                (or (seq-find (lambda (g) (and (car g) (equal (cadr g) text))) (reverse groups))
                    (and (string-match-p "\\`[0-9a-f]\\{4,\\}\\'" text)
                         (seq-find (lambda (g) (and (car g) (string-prefix-p text (car g)))) (reverse groups)))
                    (seq-find (lambda (g) (and (car g) (string-prefix-p text (cadr g)))) (reverse groups)))))
        (if target
            (progn
              ;; Autosquash uses the configured encoding for the target's
              ;; subject, even when the original pick was written as UTF-8.
              (unless (ngit-i18n-utf8-p (ngit-i18n-target repo))
                (let* ((pick (last (cddr target)))
                       (prefix (concat "pick " (car target) " "))
                       (utf8 (concat prefix (ngit-rebase-todo-subject repo (car target) t))))
                  (when (string-prefix-p utf8 (car pick))
                    (setcar pick (concat prefix
                                         (ngit-rebase-todo-subject repo (car target))
                                         (substring (car pick) (length utf8)))))))
              (push (concat (cond ((equal kind "fixup") "fixup")
                                  ((equal kind "amend") "fixup -C")
                                  (t "squash"))
                            (substring line 4))
                    (cddr target)))
          (push (list hex subject line) groups))))
    (apply #'append (mapcar (lambda (g) (reverse (cddr g))) (reverse groups)))))

(defun ngit-rebase-todo-display (repo lines &optional full long)
  "The todo file text of LINES as the editor sees it, or with FULL names."
  (let ((short (and (not long) (ngit-config-bool repo "rebase.abbreviatecommands" nil))))
    (mapconcat
     (lambda (line)
       (let* ((split (ngit-rebase-todo-split line))
              (command (car split)) (rest (cdr split))
              (word (or (and short (cdr (assoc command ngit-rebase-todo-commands))) command)))
         (concat
          (cond ((member command '("pick" "reword" "edit" "squash" "fixup" "drop"))
                 (let ((args (ngit-rebase-todo-parse-pick rest)))
                   (concat word " " (if (car args) (concat (car args) " ") "")
                           (if full (nth 1 args) (ngit-abbrev repo (nth 1 args)))
                           (if (equal (nth 2 args) "") "" (concat " " (nth 2 args))))))
                ((and (equal command "merge")
                      (string-match "\\`\\(-[Cc]\\) \\([0-9a-f]\\{40,\\}\\)" rest))
                 (concat word " " (match-string 1 rest) " "
                         (if full (match-string 2 rest) (ngit-abbrev repo (match-string 2 rest)))
                         (substring rest (match-end 0))))
                ((equal rest "") word)
                (t (concat word " " rest)))
          ;; A note on a busy branch stands where its update-ref would.
          "\n" (if (or (equal command "update-ref") (string-prefix-p "Ref refs/" rest)) "\n" ""))))
     lines "")))

(defun ngit-rebase-todo-comment (repo text)
  (let ((comment (ngit-refname-bytes (ngit-editor-comment repo))))
    (if (equal comment "#") text
      (mapconcat (lambda (line)
                   (if (string-prefix-p "#" line) (concat comment (substring line 1)) line))
                 (split-string text "\n") "\n"))))

(defun ngit-rebase-todo-editor (repo file)
  "Run the sequence editor on FILE; return its exit code."
  (let ((editor (or (getenv "GIT_SEQUENCE_EDITOR")
                    (ngit-config-get repo "sequence.editor"))))
    (if (not editor)
        (ngit-editor-run repo file)
      (let ((saved (getenv "GIT_EDITOR")))
        (setenv "GIT_EDITOR" editor)
        (unwind-protect (ngit-editor-run repo file)
          (setenv "GIT_EDITOR" saved))))))

(defun ngit-rebase-todo-strip (comment text)
  "Lines of TEXT as git numbers them: no comments, single blank lines."
  (let (out blank)
    (dolist (line (split-string text "\n"))
      (cond ((string-prefix-p comment line))
            ((string-match-p "\\`[ \t\r]*\\'" line) (setq blank (and out t)))
            (t (when blank (push "" out))
               (setq blank nil)
               (push line out))))
    (nreverse out)))

(defun ngit-rebase-todo--buffer-rest (text lines number rest)
  "Return TEXT from where REST starts in line NUMBER of LINES.
LINES are the lines of TEXT without comments; the result keeps them, as git
quotes the buffer it read."
  (let ((case-fold-search nil)
        (line (nth (1- number) lines))
        (count 0) (from 0) (at nil))
    (dolist (other (seq-take lines number))
      (when (equal other line) (setq count (1+ count))))
    (let ((re (concat "^" (regexp-quote line) "$")))
      (while (and (> count 0) (setq at (string-match re text from)))
        (setq count (1- count) from (match-end 0))))
    (if at
        (substring text (+ at (- (length line) (length rest))))
      (concat rest "\n"))))

(defvar ngit-rebase-todo-mute nil)

(defun ngit-rebase-todo-complain (text)
  (unless ngit-rebase-todo-mute (ngit-native-write-stderr text)))

(defun ngit-rebase-todo-read (repo text done &optional reload)
  "Parse the edited todo TEXT; DONE says whether a pick already happened.
Return (LINES . BAD), BAD non-nil after the errors have been reported."
  (let* ((comment (ngit-refname-bytes (ngit-editor-comment repo)))
        (number 0) (lines nil) (bad nil)
        (all (ngit-rebase-todo-strip comment text))
        ;; Merge and update-ref groups carry their blank separators.
        (merges (string-match-p "^[ \t]*\\(label\\|l\\|reset\\|t\\|merge\\|m\\|update-ref\\|u\\)[ \t]" text)))
    (dolist (raw all)
      (setq number (1+ number))
      (let ((line (string-trim-left (string-remove-suffix "\r" raw))))
        (when (and merges (equal line "")) (push "" lines))
        (unless (or (equal line "") (string-prefix-p comment line))
          (let* ((split (ngit-rebase-todo-split line))
                 (command (car split)) (rest (cdr split))
                 (error nil))
            (cond
             ((not (assoc command ngit-rebase-todo-commands))
              (setq error (format "error: invalid command '%s'\n" command)))
             ((member command '("noop" "break"))
              (if (equal rest "") (push command lines)
                (setq error (format "error: %s does not accept arguments: '%s'\n" command
                                    ;; git prints the rest of its buffer.
                                    (if reload
                                        (ngit-rebase-todo--buffer-rest
                                         text all number rest)
                                      ;; A just edited list has no comments.
                                      (mapconcat (lambda (l) (concat l "\n"))
                                                 (cons rest (nthcdr number all)) ""))))))
             ((equal rest "")
              (setq error (if (and reload
                                   (string-match-p "\\`\\(?:label\\|l\\)[ \t]+\\'" raw))
                              "error: '' is not a valid label\n"
                            (format "error: missing arguments for %s\n" command))))
             ((member command '("exec" "update-ref" "reset"))
              (push (concat command " " rest) lines))
             ((equal command "label")
              (require 'ngit-rebase-merges)
              (cond ((ngit-rebase-merges-label-valid-p rest) (push (concat command " " rest) lines))
                    (t (setq error (format "error: '%s' is not a valid label\n" rest)))))
             ((equal command "merge")
              (if (not (string-match "\\`\\(-[Cc]\\)[ \t]+\\([^ \t]+\\)" rest))
                  (push (concat command " " rest) lines)
                (let* ((flag (match-string 1 rest)) (name (match-string 2 rest))
                       (tail (substring rest (match-end 0)))
                       (hex (condition-case nil (ngit-seq-resolve repo name "%s")
                              (ngit-fatal nil))))
                  (if hex
                      (push (concat command " " flag " " hex tail) lines)
                    (setq error (format "error: could not parse '%s'\n" name))))))
             (t
              (let* ((args (ngit-rebase-todo-parse-pick rest))
                     (name (nth 1 args))
                     (hex (condition-case nil
                              (ngit-seq-resolve repo name "%s")
                            (ngit-fatal nil))))
                (cond
                 ((not hex)
                  (setq error (format "error: could not parse '%s'\n" name)))
                 ((and (cdr (ngit-commit-parents repo hex)) (not (equal command "drop")))
                  (setq error (format "error: '%s' does not accept merge commits\n" command)))
                 (t
                  (when (and (member command '("squash" "fixup")) (not done))
                    ;; git gives up reading here.
                    (ngit-rebase-todo-complain
                     (format "error: cannot '%s' without a previous commit\n" command))
                    (setq bad t error 'fixup))
                  (push (concat command " " (if (car args) (concat (car args) " ") "") hex
                                (if (equal (nth 2 args) "") "" (concat " " (nth 2 args))))
                        lines))))))
            (when (and (not error) (not (member command '("drop" "noop" "squash" "fixup"))))
              (setq done t))
            (when (stringp error)
              (setq bad t)
              (ngit-rebase-todo-complain
               (concat error (format "error: invalid line %d: %s\n" number
                                     (if reload raw
                                       (replace-regexp-in-string "[ \t]+$" "" raw))))))))))
    (cons (nreverse lines) bad)))

(defconst ngit-rebase-todo-fix
  "You can fix this with 'git rebase --edit-todo' and then run 'git rebase --continue'.\nOr you can abort the rebase with 'git rebase --abort'.\n")

(defun ngit-rebase-todo-hexes (lines)
  (let (out)
    (dolist (line lines)
      (let ((split (ngit-rebase-todo-split line)))
        (cond ((member (car split) '("pick" "reword" "edit" "squash" "fixup" "drop"))
               (push (nth 1 (ngit-rebase-todo-parse-pick (cdr split))) out))
              ((and (equal (car split) "merge")
                    (string-match "\\`-[Cc] \\([^ \t]+\\)" (cdr split)))
               (push (match-string 1 (cdr split)) out)))))
    (nreverse out)))

(defun ngit-rebase-todo-line-subject (repo hex lines)
  "The subject shown by the todo line of LINES naming HEX in REPO."
  (let ((line (seq-find (lambda (l) (string-search (concat " " hex) l)) lines)))
    (if line
        (substring line (min (length line) (+ (string-search hex line) (length hex) 1)))
      (ngit--subject-of repo hex))))

(defun ngit-rebase-todo-missing (repo old new)
  "Check for commits of OLD lines absent from NEW; non-nil stops the rebase."
  (let* ((level (downcase (or (ngit-config-get repo "rebase.missingcommitscheck") "ignore")))
         (kept (ngit-rebase-todo-hexes new))
         (lost (seq-remove (lambda (hex) (member hex kept)) (ngit-rebase-todo-hexes old))))
    (cond
     ((not (member level '("ignore" "warn" "error")))
      (ngit-native-write-stderr
       (format "warning: unrecognized setting %s for option rebase.missingCommitsCheck. Ignoring.\n" level))
      nil)
     ((or (equal level "ignore") (not lost)) nil)
     (t
      (ngit-native-write-stderr
       (concat "Warning: some commits may have been dropped accidentally.\n"
               "Dropped commits (newer to older):\n"
               (mapconcat (lambda (hex)
                            (concat " - " (ngit-abbrev repo hex) " " (ngit-rebase-todo-line-subject repo hex old) "\n"))
                          (reverse (delete-dups lost)) "")
               "To avoid this message, use \"drop\" to explicitly remove a commit.\n\n"
               "Use 'git config rebase.missingCommitsCheck' to change the level of warnings.\n"
               "The possible behaviours are: ignore, warn, error.\n\n"
               ngit-rebase-todo-fix))
      (equal level "error")))))

(defun ngit-rebase-todo-help-text (repo help)
  "HELP, warning against removal when missing commits are an error."
  (if (equal (downcase (or (ngit-config-get repo "rebase.missingcommitscheck") "")) "error")
      (string-replace "# If you remove a line here THAT COMMIT WILL BE LOST."
                      "# Do not remove any line. Use 'drop' explicitly to remove a commit."
                      help)
    help))

(defun ngit-rebase-todo-count (lines)
  (let ((n (seq-count (lambda (line) (string-match-p "\\`[a-z]" line)) lines)))
    (format " (%d command%s)\n" n (if (= n 1) "" "s"))))

(defvar ngit-rebase-todo-kept)

(defun ngit-rebase-todo-start (repo lines upstream original onto onto-name)
  "Let the user edit LINES, the new todo list of a rebase onto ONTO.
The state directory holds head-name, onto and orig-head already.  Return
the resulting lines; on failure remove the state or leave it, as git does,
and signal the exit."
  (let* ((lines (or lines (list "noop")))
         (help (ngit-rebase-todo-help-text repo ngit-rebase-todo-help))
         (header (concat "\n# Rebase " (ngit-rebase-range repo upstream original)
                         " onto " (ngit-abbrev repo onto) (ngit-rebase-todo-count lines)
                         help))
         (text (concat (ngit-rebase-todo-display repo lines)
                       (ngit-rebase-todo-comment repo header)))
         (file (ngit--merge-file repo "rebase-merge/git-rebase-todo"))
         edited)
    (ngit-rebase-write repo "git-rebase-todo.backup"
                       (concat (ngit-rebase-todo-display repo lines t)
                               (ngit-rebase-todo-comment repo header)))
    (ngit-rebase-write repo "git-rebase-todo" text)
    (when (ngit-rebase-value repo "quiet") (ngit-rebase-write repo "quiet" ""))
    (ngit--flush)
    (unless (= (ngit-rebase-todo-editor repo file) 0)
      (ngit-rebase-todo-leave repo)
      (ngit--die-with 1 ""))
    ;; git strips the trailing blanks of an edited list.
    (setq edited (replace-regexp-in-string
                  "[ \t]+$" "" (or (ngit-seq-read repo "rebase-merge/git-rebase-todo") "")))
    (let* ((read (ngit-rebase-todo-read repo edited nil))
           (new (car read)))
      (when (and (not new) (not (cdr read)))
        (ngit-rebase-todo-leave repo)
        (ngit--die-with 1 "error: nothing to do"))
      (when (cdr read)
        (ngit-native-write-stderr ngit-rebase-todo-fix))
      (when (or (cdr read) (ngit-rebase-todo-missing repo lines new))
        (ngit-rebase-todo-stop-before-start repo onto onto-name (and (not (cdr read)) new))
        (ngit--die-with 1 ""))
      (ngit-rebase-write repo "git-rebase-todo" (ngit-rebase-lines new))
      (ngit-rebase-todo-filter-refs repo new)
      new)))

(defun ngit-rebase-todo-leave (repo)
  (ngit-rebase-finish-autostash repo)
  (ngit-seq-remove repo "rebase-merge"))

(defun ngit-rebase-todo-stop-before-start (repo onto onto-name lines)
  "Keep a rebase whose todo list needs editing, checked out at ONTO."
  (when lines (ngit-rebase-write repo "dropped" ""))
  (let ((old (ngit-resolve-ref repo "HEAD")))
    (ngit--switch-protect-untracked repo (ngit-seq-tree repo old) (ngit-seq-tree repo onto) "rebase-start")
    (ngit--reset-hard repo (ngit-seq-tree repo onto) onto)
    (setq ngit-rebase-todo-kept t)
    (ngit--write-ref repo "ORIG_HEAD" (ngit-rebase-value repo "orig-head")
                     (ngit-resolve-ref repo "ORIG_HEAD") nil)
    (ngit--switch-write-head repo nil onto old
                             (concat (ngit-rebase-action) " (start): checkout " onto-name) old)))

(defun ngit-rebase-todo-reload (repo)
  "Parse the todo list again before the rebase goes on."
  (let* ((done (ngit-rebase-commands (ngit-seq-read repo "rebase-merge/done")))
         (read (ngit-rebase-todo-read
                repo (or (ngit-seq-read repo "rebase-merge/git-rebase-todo") "")
                ;; As git: the done file existing allows a fixup.
                (ngit-seq-read repo "rebase-merge/done") t)))
    (when (cdr read)
      (ngit--die-with 1 "error: please fix this using 'git rebase --edit-todo'."))
    ;; git counts comment lines, so only an empty file has nothing to parse.
    (when (and (member (ngit-seq-read repo "rebase-merge/git-rebase-todo") '(nil ""))
               (not (ngit-seq-read repo "rebase-merge/done")))
      (ngit--die-with 1 "error: no commits parsed."))
    (ngit-rebase-write repo "end" (format "%d\n" (+ (length done) (length (remove "" (car read))))))
    (when (ngit-seq-read repo "rebase-merge/dropped")
      (let ((old (car (ngit-rebase-todo-read
                       repo (or (ngit-seq-read repo "rebase-merge/git-rebase-todo.backup") "") t))))
        (when (ngit-rebase-todo-missing repo old (car read))
          (ngit--die-with 1 ""))
        (ngit-seq-remove repo "rebase-merge/dropped")))))

(defun ngit-rebase-todo-reformat (repo typed &optional full)
  "The list TYPED with its good lines written as git does, bad ones kept."
  (mapconcat (lambda (raw)
               (let ((read (let ((ngit-rebase-todo-mute t))
                             (ngit-rebase-todo-read repo raw t))))
                 ;; The blank lines are those of TYPED, none is added.
                 (if (and (car read) (not (cdr read)))
                     (concat (string-trim-right (ngit-rebase-todo-display repo (car read) full) "\n+") "\n")
                   (concat raw "\n"))))
             (ngit-rebase-todo-strip (ngit-refname-bytes (ngit-editor-comment repo)) typed)
             ""))

(defun ngit-rebase-todo-edit (repo)
  "Carry out `rebase --edit-todo'."
  (let* ((done (ngit-rebase-commands (ngit-seq-read repo "rebase-merge/done")))
         (raw (or (ngit-seq-read repo "rebase-merge/git-rebase-todo") ""))
         (typed (if (ngit-seq-read repo "rebase-merge/done") raw
                  (replace-regexp-in-string "[ \t]+$" "" raw)))
         ;; git reports the bad lines before it opens the editor.
         (typed (replace-regexp-in-string "[ \t]+$" "" typed))
         (checked (ngit-rebase-todo-read repo typed (ngit-seq-read repo "rebase-merge/done")))
         ;; A leading fixup is no reason to show the list as typed.
         (current (if (not (cdr checked)) checked
                    (let ((ngit-rebase-todo-mute t)) (ngit-rebase-todo-read repo typed t))))
         (old (car current))
         (help (replace-regexp-in-string
                "# However, if you remove everything, the rebase will be aborted\\.\n"
                "# You are editing the todo file of an ongoing interactive rebase.\n# To continue rebase after editing, run:\n#     git rebase --continue\n"
                (ngit-rebase-todo-help-text repo ngit-rebase-todo-help) t t))
         (file (ngit--merge-file repo "rebase-merge/git-rebase-todo"))
         ;; A list with bad lines is shown as it is, losing nothing.
         (text (concat (ngit-rebase-todo-reformat repo typed)
                       (ngit-rebase-todo-comment repo help))))
    (ngit-rebase-write repo "git-rebase-todo" text)
    (unless (or (ngit-seq-read repo "rebase-merge/dropped") (cdr checked))
      (ngit-rebase-write repo "git-rebase-todo.backup"
                         (concat (ngit-rebase-todo-reformat repo typed t)
                                 (ngit-rebase-todo-comment repo help))))
    (ngit--flush)
    (unless (= (ngit-rebase-todo-editor repo file) 0)
      (ngit--die-with 1 ""))
    (let* ((edited (or (ngit-seq-read repo "rebase-merge/git-rebase-todo") ""))
           (read (ngit-rebase-todo-read repo (replace-regexp-in-string "[ \t]+$" "" edited)
                                      (ngit-seq-read repo "rebase-merge/done"))))
      (when (cdr read)
        ;; The first interactive edit trims trailing blanks, while an edit
        ;; after a completed command keeps the bytes for another attempt.
        (unless (ngit-seq-read repo "rebase-merge/done")
          (ngit-rebase-write
           repo "git-rebase-todo"
           (replace-regexp-in-string
            "[ \t]+$" "" (or (ngit-seq-read repo "rebase-merge/git-rebase-todo") ""))))
        (ngit--die-with 1 "%s" (string-remove-suffix "\n" ngit-rebase-todo-fix)))
      (when (ngit-rebase-todo-missing
             repo (if (or (cdr checked) (ngit-seq-read repo "rebase-merge/dropped"))
                      (car (ngit-rebase-todo-read
                            repo (or (ngit-seq-read repo "rebase-merge/git-rebase-todo.backup") "") t))
                    old)
             (car read))
        (ngit-rebase-write repo "dropped" "")
        (when (cdr checked)
          (ngit-rebase-write repo "git-rebase-todo" (ngit-rebase-todo-reformat repo edited)))
        (ngit--die-with 1 ""))
      (ngit-seq-remove repo "rebase-merge/dropped")
      (ngit-rebase-todo-filter-refs repo (car read))
      ;; Blank lines stay; the commands take the configured names.
      (ngit-rebase-write
       repo "git-rebase-todo"
       (ngit-rebase-todo-reformat
        repo (or (ngit-seq-read repo "rebase-merge/git-rebase-todo") "") t))
      0)))

;;; Running the commands.

(defun ngit-rebase-todo-next-fixup-p (repo)
  "Non-nil when the next command continues a fixup chain."
  ;; As git: noop and drop do not end a chain.
  (let ((next (seq-find (lambda (line) (not (string-match-p "\\`\\(noop\\'\\|drop \\)" line)))
                        (ngit-rebase-commands (ngit-seq-read repo "rebase-merge/git-rebase-todo")))))
    (and next (string-match-p "\\`\\(fixup\\|squash\\) " next))))

(defun ngit-rebase-todo-rewritten (repo hex)
  "Record that HEX was rewritten, at the end of its fixup chain."
  (ngit-write-file (ngit--merge-file repo "rebase-merge/rewritten-pending")
                   (concat hex "\n") nil t)
  (unless (ngit-rebase-todo-next-fixup-p repo)
    (let ((head (ngit-resolve-ref repo "HEAD")))
      (dolist (old (split-string (ngit-seq-read repo "rebase-merge/rewritten-pending") "\n" t))
        (ngit-write-file (ngit--merge-file repo "rebase-merge/rewritten-list")
                         (concat old " " head "\n") nil t)))
    (ngit-seq-remove repo "rebase-merge/rewritten-pending")))

(defvar ngit-commit-refusal-to-stderr)
(defvar ngit-rebase-todo-fast-forwarded nil)

(declare-function ngit-rebase-sign-args "ngit-sequencer" (repo))

(defun ngit-rebase-todo-commit (repo action args)
  "Run `commit ARGS' for the todo command ACTION; return its status."
  (require 'ngit-commit)
  (ngit--flush)
  (aset repo 4 nil)
  (let ((ngit-commit-forced-action (concat (ngit-rebase-action) " (" action ")"))
        (ngit-commit-refusal-to-stderr (member "-q" args)))
    (condition-case err
        (let ((code (ngit-cmd-commit repo (append (ngit-rebase-sign-args repo) args))))
          (ngit--flush)
          (if (integerp code) code 0))
      (ngit-fatal
       (unless (equal (cadr err) "")
         (ngit-native-write-stderr (concat (cadr err) "\n")))
       1))))

(defun ngit-rebase-todo-commented (repo text)
  (let ((comment (ngit-refname-bytes (ngit-editor-comment repo))))
    (mapconcat (lambda (line) (if (equal line "") comment (concat comment " " line)))
               (split-string (string-trim-right text "\n+") "\n") "\n")))

(defun ngit-rebase-todo-blank-lines (comment lines)
  "LINES, the blank lines inside a message not yet skipped commented."
  (let (out before)
    (while lines
      (let ((line (pop lines)))
        (if (not (equal line ""))
            (setq before (not (string-prefix-p comment line)))
          (let ((next (seq-find (lambda (l) (not (equal l ""))) lines)))
            (when (and before next (not (string-prefix-p comment next)))
              (setq line comment))))
        (push line out)))
    (nreverse out)))

(defun ngit-rebase-todo-squash-message (repo command flag hex)
  "Add HEX to the message of the current fixup chain; return the text."
  (let* ((comment (ngit-refname-bytes (ngit-editor-comment repo)))
         ;; The messages a given up chain left behind are not continued.
         (previous (if (member (ngit-seq-read repo "rebase-merge/current-fixups") '(nil ""))
                       (progn (ngit-seq-remove repo "rebase-merge/message-fixup") nil)
                     (ngit-seq-read repo "rebase-merge/message-squash")))
         (head (ngit-resolve-ref repo "HEAD"))
         (first (ngit--c-message (ngit-seq-commit-object repo head)))
         (message (ngit--c-message (ngit-seq-commit-object repo hex)))
         (chain (split-string (or (ngit-seq-read repo "rebase-merge/current-fixups") "") "\n" t))
         (n (+ 2 (length chain)))
         (replace (equal command "fixup"))
         (keep (or (equal command "squash") flag))
         body)
    ;; After a squash in the chain git adds no sign-off for `fixup -C'.
    (when (and flag (ngit-rebase-value repo "signoff")
               (not (seq-some (lambda (l) (string-prefix-p "squash " l)) chain)))
      (require 'ngit-format-patch-mail)
      (setq message (ngit-patch-mail-signoff repo message)))
    (unless previous
      (when (and (equal command "fixup") (not flag))
        (ngit-rebase-write repo "message-fixup" first))
      (setq previous (concat comment " This is a combination of 1 commits.\n"
                             comment " This is the 1st commit message:\n\n" first)))
    (setq body (substring previous (1+ (string-search "\n" previous))))
    ;; fixup -C keeps only this message.  After a squash or fixup -c the
    ;; editor stays.
    (when (and replace flag (not (seq-some (lambda (l) (string-prefix-p "squash " l)) chain))
               (or (null chain) (ngit-seq-read repo "rebase-merge/message-fixup")))
      (ngit-rebase-write repo "message-fixup"
                         (replace-regexp-in-string "\\`amend![^\n]*\n\n*" "" message)))
    (when (and replace flag (not (seq-some (lambda (l) (string-prefix-p "squash " l)) chain))
               ;; git 2.47 looks for "#" past the first message.
               (or (equal comment "#") (null chain)))
      ;; Comment out what is there.
      (let ((number 0))
        (setq body (mapconcat
                    (lambda (line)
                      (cond
                       ((string-prefix-p (concat comment " This is the 1st commit message:") line)
                        (setq number 1)
                        (concat comment " The 1st commit message will be skipped:"))
                       ((string-prefix-p (concat comment " This is the commit message #") line)
                        (concat comment " The commit message "
                                (substring line (string-search "#" line (+ (length comment) 1))
                                           (1- (length line)))
                                " will be skipped:"))
                       ((or (equal line "") (string-prefix-p comment line)) line)
                       (t (concat comment " " line))))
                    (ngit-rebase-todo-blank-lines comment (split-string body "\n")) "\n"))
        (setq previous (concat (substring previous 0 (1+ (string-search "\n" previous))) body))))
    (let (text)
     (let* ((subject-comment
             (or (and (or (equal command "squash")
                          (and flag (seq-some (lambda (l) (string-prefix-p "squash " l)) chain)))
                      (string-match-p "\\`\\(squash\\|fixup\\)! " message))
                 (and (or flag (equal command "squash")) (string-match-p "\\`amend! " message))))
           (body-text (cond ((not keep) (ngit-rebase-todo-commented repo message))
                            (subject-comment (concat comment " " message))
                            (t message))))
      (setq text (concat (string-trim-right previous "\n+") "\n\n"
                         comment (if keep (format " This is the commit message #%d:\n\n" n)
                                   (format " The commit message #%d will be skipped:\n\n" n))
                         (string-trim-right body-text "\n+") "\n"))
      (setq text (concat comment (format " This is a combination of %d commits.\n" n)
                         (substring text (1+ (string-search "\n" text))))))
     (ngit-rebase-write repo "message-squash" text)
     (when ngit-rebase-keep-base
       (ngit--merge-write repo "SQUASH_MSG" text))
     (when (or (equal command "squash") (equal flag "-c")
               (seq-some (lambda (l) (string-prefix-p "squash " l)) chain))
       (ngit-seq-remove repo "rebase-merge/message-fixup"))
    (ngit-write-file (ngit--merge-file repo "rebase-merge/current-fixups")
                     (concat (if chain "\n" "") command " " hex)
                     nil t)
     text)))

(defun ngit-rebase-todo-fixup-commit (repo &optional continued)
  "Amend HEAD with the index as the current fixup chain asks."
  (let* ((case-fold-search nil)
         (chain (or (ngit-seq-read repo "rebase-merge/current-fixups") ""))
         (command (if (ngit-seq-read repo "rebase-merge/message-fixup") "fixup" "squash"))
         (last (car (last (split-string chain "[ \n]" t))))
         ;; git allows an empty result only for a commit that was empty.
         (empty (and last (equal (ngit-seq-tree repo last)
                                 (ngit-seq-parent-tree repo last))))
         (action (cond (continued "continue")
                       ((string-match-p "\\(\\`\\|\n\\)squash [^\n]*\\'" chain) "squash")
                       (t "fixup")))
         (final (not (ngit-rebase-todo-next-fixup-p repo)))
         (name (cond ((not final) "message-squash")
                     ((equal command "squash") "message-squash")
                     (t "message-fixup")))
         ;; git always opens the editor at --continue.
         (file (ngit--merge-file repo (concat "rebase-merge/" (if continued "message" name))))
         ;; git has MERGE_MSG while the editor of a chain runs.
         (_ (ngit--merge-write repo "MERGE_MSG" (ngit-seq-read repo "rebase-merge/message-squash")))
         ;; Without an editor git commits in-process, which keeps these.
         (keep (and (not continued) (not (and final (equal command "squash")))
                    (mapcar (lambda (n) (cons n (ngit-seq-read repo n)))
                            '("AUTO_MERGE" "COMMIT_EDITMSG"))))
         (status
          (ngit-rebase-todo-commit
           repo action
           (append (list "--amend" "-F" file)
                   (and empty '("--allow-empty"))
                   (cond (continued '("-e"))
                         ((not final) '("-q" "--no-verify" "--cleanup=verbatim"))
                         ((equal command "squash") '("-e"))
                         ;; git keeps the message of a fixup chain as it is.
                         (t '("-q" "--no-verify" "--cleanup=verbatim" "--allow-empty-message")))))))
    (when (= status 0) (ngit-seq-remove repo "MERGE_MSG"))
    ;; A refused commit is retried by `git commit', which leaves its template.
    (dolist (file (and (= status 0) keep))
      (if (cdr file)
          (ngit--merge-write repo (car file) (cdr file))
        (ngit-seq-remove repo (car file))))
    ;; A commit made at --continue ends the chain so far.
    (when (and (= status 0) (or final continued))
      (dolist (name (if (and final (not continued))
                        '("message-squash" "message-fixup" "current-fixups")
                      '("current-fixups")))
        (ngit-seq-remove repo (concat "rebase-merge/" name)))
      (ngit-seq-remove repo "SQUASH_MSG"))
    status))

(defun ngit-rebase-todo-save-stop (repo hex)
  "Write the files describing a stop at the commit HEX."
  (ngit-rebase-write repo "stopped-sha" (concat hex "\n"))
  (ngit--merge-write repo "REBASE_HEAD" (concat hex "\n"))
  (ngit-rebase-write repo "author-script"
                     (ngit-rebase-author-script (ngit--c-author (ngit-seq-commit-object repo hex))))
  (ngit-rebase-write repo "message"
                     (concat (string-trim-right (ngit--c-message (ngit-seq-commit-object repo hex)) "\n+")
                             ;; git adds a line when it made no commit of its own.
                             (if ngit-rebase-todo-fast-forwarded
                                 "\n\n" "\n")))
  (when (ngit-rebase-value repo "signoff")
    (require 'ngit-patch-am)
    (require 'ngit-format-patch-mail)
    (ngit-rebase-write repo "message"
                       (ngit-patch-mail-signoff repo (ngit-seq-read repo "rebase-merge/message"))))
  (ngit-rebase-write-stop-patch repo hex))

(defun ngit-rebase-todo-step (repo line pick no-ff)
  "Run the todo LINE; return 0 to go on, `stop' to stop, else the status."
  (let* ((split (ngit-rebase-todo-split line))
         (command (car split)))
    (cond
     ((equal command "break")
      (let ((head (ngit-resolve-ref repo "HEAD")))
        (ngit-native-write-stderr
         (concat "Stopped at " (ngit-abbrev repo head) " ("
                 (car (split-string (ngit--c-message (ngit-seq-commit-object repo head)) "\n")) ")\n")))
      'stop)
     ((member command '("drop" "noop")) 0)
     ((member command '("label" "reset" "merge"))
      (require 'ngit-rebase-merges)
      (ngit-rebase-merges-step repo command (cdr split) pick no-ff))
     ((equal command "update-ref")
      (ngit-rebase-todo-note-ref repo (cdr split))
      0)
     (t
      (let* ((args (ngit-rebase-todo-parse-pick (cdr split)))
             (flag (car args)) (hex (nth 1 args))
             (c (ngit-seq-commit-object repo hex))
             (head (ngit-resolve-ref repo "HEAD"))
             (fixup (member command '("squash" "fixup")))
             (status 0)
             (ngit-rebase-todo-fast-forwarded nil)
             (commit-failed nil))
        (when (and fixup (ngit-rebase-onto-root-p repo head))
          (ngit--die-with 128 "error: cannot fixup root commit"))
        (ngit-rebase-write repo "author-script" (ngit-rebase-author-script (ngit--c-author c)))
        (cond
         (fixup
          (let ((text (ngit-rebase-todo-squash-message repo command flag hex))
                (edited (not (ngit-seq-read repo "rebase-merge/message-fixup")))
                (final (not (ngit-rebase-todo-next-fixup-p repo))))
            (when (and edited final)
              (ngit--merge-write repo "SQUASH_MSG" text))
            (setq status (ngit-seq-pick repo hex "cherry-pick"
                                        (append (list :squash text) pick) t))
            (when (= status 0)
              (setq status (ngit-rebase-todo-fixup-commit repo)
                    commit-failed (/= status 0))
              (when (and (= status 0) edited final)
                (ngit--merge-write repo "REBASE_HEAD" (concat hex "\n"))))))
         ((and (not no-ff) (ngit-rebase-in-place-p repo hex head))
          (ngit-rebase-fast-forward repo hex head)
          (setq ngit-rebase-todo-fast-forwarded t))
         (t (let ((ngit-rebase-step-name command))
              (setq status (ngit-seq-pick repo hex "cherry-pick" pick t)))))
        (cond
         ((= status 2) 1)
         ((and (equal command "reword") (= status 1) (not (aref (ngit-read-index repo) 9))
               (equal (ngit-resolve-ref repo "HEAD") hex))
          (ngit-rebase-todo-save-stop repo hex)
          (ngit-rebase-write repo "amend" (concat (ngit-resolve-ref repo "HEAD") "\n"))
          (ngit-native-write-stderr
           (concat "You can amend the commit now, with\n\n  git commit --amend \n\n"
                   "Once you are satisfied with your changes, run\n\n  git rebase --continue\n"))
          status)
         ((/= status 0)
          (ngit-rebase-todo-save-stop repo hex)
          (ngit-rebase-write repo "message" (or (ngit-seq-read repo "MERGE_MSG") ""))
          (when (and fixup (or commit-failed (aref (ngit-read-index repo) 9)
                               (not (ngit-seq-read repo "rebase-merge/message-fixup"))))
            (ngit-rebase-write repo "amend" (concat (ngit-resolve-ref repo "HEAD") "\n")))
          (if (not (and (equal command "reword")
                        (ngit-rebase-onto-root-p repo (ngit-resolve-ref repo "HEAD"))))
              (ngit-native-write-stderr
               (concat "Could not apply " (ngit-abbrev repo hex) "... " (nth 2 args) "\n"))
            (ngit-rebase-write repo "amend" (concat (ngit-resolve-ref repo "HEAD") "\n"))
            (ngit-native-write-stderr
             (concat "You can amend the commit now, with\n\n  git commit --amend \n\n"
                     "Once you are satisfied with your changes, run\n\n  git rebase --continue\n")))
          status)
         ((equal command "edit")
          (ngit-rebase-todo-save-stop repo hex)
          (ngit-rebase-write repo "amend" (concat (ngit-resolve-ref repo "HEAD") "\n"))
          (ngit-native-write-stderr
           (concat "Stopped at " (ngit-abbrev repo hex) "...  " (nth 2 args) "\n"
                   "You can amend the commit now, with\n\n  git commit --amend \n\n"
                   "Once you are satisfied with your changes, run\n\n  git rebase --continue\n"))
          'stop)
         (t
          (when (equal command "reword")
            ;; Only a fast-forwarded empty commit cannot be amended here.
            (setq status (ngit-rebase-todo-commit
                          repo "reword"
                          (if ngit-rebase-todo-fast-forwarded '("--amend" "-e")
                            '("--amend" "--allow-empty" "-e")))))
          (if (= status 0) (ngit-rebase-todo-rewritten repo hex)
            (ngit-rebase-todo-save-stop repo hex)
            ;; git's words differ with and without a fast-forward.
            (if (not (equal (ngit-resolve-ref repo "HEAD") hex))
                (ngit-native-write-stderr
                 (concat "Could not apply " (ngit-abbrev repo hex) "... " (nth 2 args) "\n"))
              (ngit-rebase-write repo "amend" (concat hex "\n"))
              (ngit-native-write-stderr
               (concat "You can amend the commit now, with\n\n  git commit --amend \n\n"
                       "Once you are satisfied with your changes, run\n\n  git rebase --continue\n"))))
          status)))))))

;;; --update-refs

(defun ngit-rebase-todo-note-ref (repo ref)
  "Remember the commit REF is to point to when the rebase ends."
  (let ((items (split-string (or (ngit-seq-read repo "rebase-merge/update-refs") "") "\n" t))
        (out ""))
    (while items
      (let ((name (pop items)) (old (pop items)) (new (pop items)))
        (setq out (concat out name "\n" old "\n"
                          (if (equal name ref) (ngit-resolve-ref repo "HEAD") new) "\n"))))
    (ngit-rebase-write repo "update-refs" out)))

(defun ngit-rebase-todo-filter-refs (repo lines)
  "Make the --update-refs state name what the list LINES names."
  (let ((items (split-string (or (ngit-seq-read repo "rebase-merge/update-refs") "") "\n" t))
        (wanted nil) (out ""))
    (dolist (line lines)
      (when (string-prefix-p "update-ref " line)
        (push (substring line 11) wanted)))
    (when (or items wanted)
      (while items
        (let ((name (pop items)) (old (pop items)) (new (pop items)))
          ;; A ref already moved by the list stays.
          (when (or (member name wanted) (not (string-match-p "\\`0+\\'" new)))
            (setq wanted (delete name wanted)
                  out (concat out name "\n" old "\n" new "\n")))))
      (dolist (name (nreverse wanted))
        (let ((hex (ngit-resolve-ref repo name)))
          (when hex
            (setq out (concat out name "\n" hex "\n" (make-string (length hex) ?0) "\n")))))
      (if (equal out "") (ngit-seq-remove repo "rebase-merge/update-refs")
        (ngit-rebase-write repo "update-refs" (ngit-rebase-todo-sort-refs out))))))

(defun ngit-rebase-todo-sort-refs (state)
  "STATE, three lines per ref, in the order git stores it."
  (let ((items (split-string state "\n" t)) entries)
    (while items
      (push (list (pop items) (pop items) (pop items)) entries))
    (mapconcat (lambda (e) (concat (nth 0 e) "\n" (nth 1 e) "\n" (nth 2 e) "\n"))
               (sort entries (lambda (a b) (string< (car a) (car b))))
               "")))

(defun ngit-rebase-todo-busy-refs (repo)
  "Alist of the branches worktrees are using, with the path of each."
  (let* ((common (file-name-as-directory (ngit-repo-commondir repo)))
         (main (directory-file-name (file-name-directory (directory-file-name common))))
         (trees (list (cons main common)))
         (admin (expand-file-name "worktrees" common))
         (busy nil))
    (when (file-directory-p admin)
      (dolist (name (sort (directory-files admin nil "\\`[^.]") #'string<))
        (let* ((dir (file-name-as-directory (expand-file-name name admin)))
               (link (expand-file-name "gitdir" dir)))
          (when (file-exists-p link)
            (push (cons (directory-file-name
                         (file-name-directory (ngit--trim-eol (ngit--read-file link))))
                        dir)
                  trees)))))
    (dolist (tree (nreverse trees))
      (let ((read (lambda (name)
                    (let ((file (expand-file-name name (cdr tree))))
                      (and (file-exists-p file) (ngit--trim-eol (ngit--read-file file)))))))
        (let ((head (funcall read "HEAD"))
              (bisected (funcall read "BISECT_START"))
              (refs nil))
          (when (and head (string-prefix-p "ref: " head))
            (push (substring head 5) refs))
          (when bisected (push (concat "refs/heads/" bisected) refs))
          (dolist (name '("rebase-merge/head-name" "rebase-apply/head-name"))
            (let ((ref (funcall read name)))
              (when ref (push ref refs))))
          (let ((items (split-string (or (funcall read "rebase-merge/update-refs") "") "\n" t)))
            (while items
              (push (car items) refs)
              (setq items (nthcdr 3 items))))
          (dolist (ref refs)
            (unless (assoc ref busy)
              (push (cons ref (car tree)) busy))))))
    busy))

(defun ngit-rebase-todo-add-refs (repo lines head-ref)
  "Insert update-ref commands for branches pointing into LINES."
  ;; git lists the branches of one commit in falling order.
  (let ((refs (reverse (seq-remove (lambda (entry) (equal (car entry) head-ref))
                                   (ngit-list-refs repo "refs/heads/"))))
        (state "") (result nil)
        (busy (ngit-rebase-todo-busy-refs repo))
        (comment (ngit-refname-bytes (ngit-editor-comment repo))))
    (while lines
      (let* ((line (pop lines))
             (hex (car (ngit-rebase-todo-hexes (list line)))))
        (push line result)
        (dolist (entry refs)
          (when (equal (nth 1 entry) hex)
            (while (and lines (string-match-p "\\`\\(fixup\\|squash\\|exec\\) " (car lines)))
              (push (pop lines) result))
            (let ((where (cdr (assoc (car entry) busy))))
              (if where
                  ;; A branch in use elsewhere is named, never moved.
                  (push (concat comment " Ref " (car entry) " checked out at '" where "'") result)
                (push (concat "update-ref " (car entry)) result)
                (setq state (concat state (car entry) "\n" hex "\n"
                                    (make-string (length hex) ?0) "\n"))))))))
    (unless (equal state "")
      (ngit-rebase-write repo "update-refs" (ngit-rebase-todo-sort-refs state)))
    (nreverse result)))

(defun ngit-rebase-todo-finish-refs (repo)
  "Move the branches of the update-ref commands."
  (let ((items (split-string (or (ngit-seq-read repo "rebase-merge/update-refs") "") "\n" t))
        (updated nil))
    (while items
      (let ((name (pop items)) (old (pop items)) (new (pop items)))
        (unless (string-match-p "\\`0+\\'" new)
          (unless (equal new old)
            (ngit--write-ref repo name new old "rewritten during rebase"))
          (push name updated))))
    (setq updated (mapconcat (lambda (name) (concat "\t" name "\n")) (sort updated #'string<) ""))
    (unless (or (equal updated "") (ngit-rebase-value repo "quiet"))
      (ngit-native-write-stderr (concat "Updated the following refs with --update-refs:\n" updated)))))

;;; --continue

(defun ngit-rebase-todo-continue (repo)
  "Finish the stop at a fixup, squash or edit command.
Return nil to leave the stop to the plain continuation."
  (when (ngit-rebase-todo-finish-stop repo)
    (dolist (name '("rebase-merge/stopped-sha" "rebase-merge/message" "rebase-merge/amend"))
      (ngit-seq-remove repo name))
    t))

(defun ngit-rebase-todo-close-chain (repo untouched)
  "Give up the last command of a chain that left nothing staged.
UNTOUCHED is non-nil unless HEAD was amended by hand.  The earlier
commands of the chain left their combined message on HEAD."
  (let ((chain (split-string (or (ngit-seq-read repo "rebase-merge/current-fixups") "")
                             "\n" t))
        (final (not (ngit-rebase-todo-next-fixup-p repo)))
        (done (not untouched)))
    (when untouched
      (ngit-rebase-write repo "current-fixups" (mapconcat #'identity (butlast chain) "\n")))
    (when (and untouched final (cdr chain))
      (setq done t)
      (when (/= (ngit-rebase-todo-commit
                    repo "continue"
                    (if (seq-some (lambda (entry) (string-match-p "\\`\\(squash\\|fixup -c\\) " entry))
                                  (butlast chain))
                        '("--amend" "-e" "--allow-empty")
                      '("--amend" "--no-edit" "--cleanup=strip" "-q" "--no-verify"
                        "--allow-empty" "--allow-empty-message")))
                0)
        (ngit--die-with 1 "error: could not commit staged changes.")))
    (when final
      (ngit-seq-remove repo "MERGE_MSG")
      ;; git keeps the messages of a chain it did not commit.
      (when done
        (dolist (name '("message-squash" "message-fixup" "current-fixups"))
          (ngit-seq-remove repo (concat "rebase-merge/" name)))))))

(defun ngit-rebase-todo-check-reset (repo target failure)
  "Refuse the reset to TARGET if it would overwrite an untracked file.
FAILURE ends git's message."
  (let ((top (file-name-as-directory (ngit-repo-toplevel repo)))
        (lost nil))
    (dolist (change (ngit-diff-tree-index repo (ngit-seq-tree repo target)))
      ;; In the tree, not in the index, yet present: an untracked file.
      (when (and (memq (aref change 1) '(?D "D"))
                 (let ((path (concat top (aref change 0))))
                   (and (file-exists-p path) (not (file-directory-p path)))))
        (push (aref change 0) lost)))
    (when lost
      (ngit--die-with
       128 "error: The following untracked working tree files would be overwritten by reset:\n%sPlease move or remove them before you reset.\nAborting\nfatal: could not %s"
       (mapconcat (lambda (path) (concat "\t" path "\n")) (sort lost #'string<) "")
       failure))))

(defun ngit-rebase-todo-uncommitted ()
  "Refuse to fold changes into a HEAD that moved since the stop."
  (ngit--die-with
   1 "error: \nYou have uncommitted changes in your working tree. Please, commit them\nfirst and then run 'git rebase --continue' again."))

(defun ngit-rebase-todo-skip-chain (repo)
  "Drop the command `--skip' gives up from its fixup chain."
  (let ((amend (ngit-rebase-value repo "amend"))
        (last (car (last (ngit-rebase-commands (ngit-seq-read repo "rebase-merge/done"))))))
    (when (and amend (ngit-rebase-value repo "stopped-sha")
               (member (car (ngit-rebase-todo-split (or last ""))) '("squash" "fixup")))
      (ngit-rebase-todo-close-chain
       repo (equal amend (ngit-resolve-ref repo "HEAD"))))))

(defun ngit-rebase-todo-finish-stop (repo)
  (let* ((done (ngit-rebase-commands (ngit-seq-read repo "rebase-merge/done")))
         (split (ngit-rebase-todo-split (or (car (last done)) "")))
         (command (car split))
         (amend (ngit-rebase-value repo "amend"))
         (head (ngit-resolve-ref repo "HEAD"))
         (staged (ngit-diff-tree-index repo (ngit-seq-tree repo head)))
         (stopped (ngit-rebase-value repo "stopped-sha")))
    (cond
     ((not (member command '("edit" "reword" "squash" "fixup"))) nil)
     ((and (member command '("squash" "fixup")) stopped)
      ;; With nothing to commit git only closes the chain.
      (if (or staged (ngit-resolve-ref repo "CHERRY_PICK_HEAD"))
          (progn
            (when (and staged amend (not (equal amend head)))
              (ngit-rebase-todo-uncommitted))
            (unless (= (ngit-rebase-todo-fixup-commit repo t) 0)
              (ngit--die-with 1 "error: could not commit staged changes.")))
        (when amend
          (ngit-rebase-todo-close-chain repo (equal amend head))))
      (ngit-rebase-todo-rewritten repo stopped)
      t)
     ((and amend (member command '("edit" "reword")))
      (when staged
        (unless (equal amend head)
          (ngit-rebase-todo-uncommitted))
        (unless (= (ngit-rebase-todo-commit
                    repo "continue"
                    (list "--amend" "-e" "-F" (ngit--merge-file repo "rebase-merge/message")))
                   0)
          (ngit--die-with 1 "error: could not commit staged changes.")))
      (ngit-rebase-todo-rewritten repo stopped)
      t)
     (t nil))))

(provide 'ngit-rebase-todo)
;;; ngit-rebase-todo.el ends here
