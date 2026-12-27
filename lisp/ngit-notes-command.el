;;; ngit-notes-command.el --- Read and update Git notes -*- lexical-binding: t; -*-

(require 'subr-x)
(require 'ngit-notes)
(require 'ngit-commit)
(require 'ngit-editor)
(require 'ngit-match)

(declare-function ngit-cmd-show "ngit-show" (repo args))
(declare-function ngit-cli--usage-text "ngit-cli-usage" (command))
(declare-function ngit-abbrev "ngit-cli" (repo hex &optional len))
(declare-function ngit--write-ref "ngit-branch" (repo ref new old msg &optional unchecked))
(declare-function ngit-commit "ngit-log" (hex))
(declare-function ngit-check-ref-format--valid-p "ngit-check-ref-format" (name onelevel pattern))
(declare-function ngit-merge-bases "ngit-log" (repo one twos))
(declare-function ngit-merge-file "ngit-merge-file" (base ours theirs &rest options))

(defun ngit-notes-command--ref (name)
  (if (string-prefix-p "refs/notes/" name) name
    (concat "refs/" (if (string-prefix-p "notes/" name) name
                      (concat "notes/" name)))))

(defun ngit-notes-command--oid (repo name)
  (or (ngit-rev-try repo name)
      (ngit--die "fatal: failed to resolve '%s' as a valid ref." name)))

(defun ngit-notes-command--entries (repo tree prefix notes)
  "Read notes below TREE into NOTES and return the other tree entries."
  (let (other)
    (dolist (entry (ngit-parse-tree (cdr (ngit-read-object repo tree))))
      (pcase-let* ((`(,mode ,name ,oid) entry)
                   (path (concat prefix name))
                   (key (string-replace "/" "" path)))
        (cond
         ((and (equal mode "40000") (= (length name) 2)
               (string-match-p "\\`[0-9a-f]+\\'" name) (< (length key) ngit-hash-hex))
          (setq other (nconc other (ngit-notes-command--entries repo oid (concat path "/") notes))))
         ((and (equal mode "100644") (= (length key) ngit-hash-hex)
               (string-match-p "\\`[0-9a-f]+\\'" key))
          (puthash key oid notes))
         (t (push (ngit-make-entry path oid (string-to-number mode 8) nil) other)))))
    other))

(defun ngit-notes-command--read (repo tip)
  (let ((notes (make-hash-table :test 'equal)))
    (cons notes
          (when tip
            (ngit-notes-command--entries
             repo (ngit--commit-tree-of repo tip) "" notes)))))

(defun ngit-notes-command--keys (notes)
  (let (keys)
    (maphash (lambda (key _) (push key keys)) notes)
    (sort keys #'string<)))

(defun ngit-notes-command--tree-entries (notes keys offset prefix)
  ;; A full node of internal children at the start of a byte adds a level
  ;; of fanout. Two notes in a nibble imply an internal child.
  (let ((counts (make-vector 16 0)))
    (dolist (key keys)
      (let ((digit (string-to-number (substring key offset (1+ offset)) 16)))
        (aset counts digit (1+ (aref counts digit)))))
    (if (and (< offset (- ngit-hash-hex 2)) (seq-every-p (lambda (count) (> count 1)) counts))
        (let ((groups (make-hash-table :test 'equal)) entries)
          (dolist (key keys)
            (let ((dir (substring key offset (+ offset 2))))
              (puthash dir (cons key (gethash dir groups)) groups)))
          (maphash (lambda (dir group)
                     (setq entries
                           (nconc (ngit-notes-command--tree-entries
                                   notes group (+ offset 2) (concat prefix dir "/"))
                                  entries)))
                   groups)
          entries)
      (mapcar (lambda (key)
                (ngit-make-entry (concat prefix (substring key offset))
                                 (gethash key notes) #o100644 nil))
              keys))))

(defun ngit-notes-command--commit (repo data parents message)
  (let* ((notes (car data))
         (entries (nconc (ngit-notes-command--tree-entries
                          notes (ngit-notes-command--keys notes) 0 "")
                         (copy-sequence (cdr data))))
         (tree (ngit-ct-update repo (ngit-ct-new)
                              (vconcat (sort entries #'ngit--entry-less)))))
    (ngit-hex
     (ngit-write-object
      repo "commit"
      (ngit-i18n-commit-object
       repo (concat "tree " (ngit-hex tree) "\n"
                    (mapconcat (lambda (parent) (concat "parent " parent "\n")) parents "")
                    "author " (ngit-ident repo "AUTHOR") "\n"
                    "committer " (ngit-ident repo "COMMITTER") "\n\n" message))))))

(defun ngit-notes-command--publish (repo ref old new message)
  (require 'ngit-check-ref-format)
  (unless (ngit-check-ref-format--valid-p ref nil nil)
    (ngit--die "fatal: update_ref failed for ref '%s': refusing to update ref with bad name '%s'" ref ref))
  (ngit--write-ref repo ref new old (concat "notes: " message)))

(defun ngit-notes-command--save (repo ref old data message)
  (ngit-notes-command--publish
   repo ref old (ngit-notes-command--commit repo data (and old (list old)) message)
   message))

(defun ngit-notes-command--blob (repo oid)
  (if oid (cdr (ngit-read-object repo oid)) ""))

(defun ngit-notes-command--join (first second separator)
  (cond ((equal first "") second)
        ((equal second "") first)
        (t (concat first separator second))))

(defun ngit-notes-command--combine (repo ours theirs mode)
  (cond ((equal ours theirs) ours)
        ((equal mode "ours") ours)
        ((equal mode "theirs") theirs)
        (t
         (let ((a (ngit-notes-command--blob repo ours))
               (b (ngit-notes-command--blob repo theirs)))
           (ngit-write-object
            repo "blob"
            (if (equal mode "cat_sort_uniq")
                (mapconcat (lambda (line) (concat line "\n"))
                           (sort (delete-dups (split-string (concat a "\n" b) "\n" t))
                                 #'string<)
                           "")
              (ngit-notes-command--join a b "\n")))))))

(defun ngit-notes-command--edit (repo object initial)
  (require 'ngit-show)
  (let* ((file (expand-file-name "NOTES_EDITMSG" (ngit-repo-gitdir repo)))
         (comment (ngit-editor-comment repo))
         (description (ngit--collect-output
                       (lambda () (ngit-cmd-show repo (list "--stat" "--no-notes" object)))
                       (lambda (parts) (apply #'concat parts)))))
    (ngit-write-file
     file (concat initial (if (or (equal initial "") (string-suffix-p "\n" initial)) "" "\n")
                  "\n" comment "\n" comment " Write/edit the notes for the following object:\n"
                  comment "\n"
                  (mapconcat (lambda (line)
                               (concat comment (if (equal line "") "" (concat " " line)) "\n"))
                             (split-string (string-remove-suffix "\n" description) "\n") "")))
    (unless (= (ngit-editor-run repo file) 0)
      (ngit--die "fatal: please supply the note contents using either -m or -F option"))
    (prog1 (ngit-editor-clean repo (ngit--read-file file) "strip" t)
      (delete-file file))))

(defun ngit-notes-command--stdin ()
  (split-string (ngit-native-read-stdin) "\n" t))

(defun ngit-notes-command--copy (repo notes names force stdin)
  "Copy notes for NAMES, returning (CHANGED . STATUS)."
  (let ((rows (if stdin (mapcar (lambda (line) (split-string line "[ \t]+" t))
                                (ngit-notes-command--stdin))
                (list names)))
        changed (status 0))
    (dolist (row rows)
      (unless (and (car row) (cadr row))
        (ngit--die "fatal: malformed notes copy input"))
      (let* ((source (ngit-notes-command--oid repo (car row)))
             (target (ngit-notes-command--oid repo (cadr row)))
             (from (gethash source notes))
             (to (gethash target notes)))
        (cond
         ((and to (not force))
          (ngit-native-write-stderr
           (if stdin
               (format "error: failed to copy notes from '%s' to '%s'\n" (car row) (cadr row))
             (format "error: Cannot copy notes. Found existing notes for object %s. Use '-f' to overwrite existing notes\n" target)))
          (setq status 1))
         (t
          (when (and to (not stdin))
            (ngit-native-write-stderr (format "Overwriting existing notes for object %s\n" target)))
          (cond
           (from
            (puthash target from notes)
            (setq changed t))
           ((not stdin)
            (ngit-native-write-stderr
             (format "error: missing notes on source object %s. Cannot copy.\n" source))
            (setq status 1))
           (to
            (remhash target notes)
            (setq changed t)))))))
    (cons changed status)))

(defun ngit-notes-command--remove (repo notes names ignore-missing)
  (let (changed (status 0))
    (dolist (name names)
      (let ((oid (ngit-rev-try repo name)))
        (cond
         ((not oid)
          (ngit-native-write-stderr (format "error: Failed to resolve '%s' as a valid ref.\n" name))
          (setq status 1))
         ((gethash oid notes)
          (ngit-native-write-stderr (format "Removing note for object %s\n" name))
          (remhash oid notes)
          (setq changed t))
         (t
          (ngit-native-write-stderr (format "Object %s has no note\n" name))
          (unless ignore-missing (setq status 1))))))
    (cons (and (zerop status) changed) status)))

(defun ngit-notes-command--prune (repo notes dry verbose)
  (let (changed)
    (dolist (oid (reverse (ngit-notes-command--keys notes)))
      (unless (ngit-object-exists-p repo (ngit-unhex oid))
        (when (or dry verbose) (ngit--emit oid "\n"))
        (unless dry
          (remhash oid notes)
          (setq changed t))))
    changed))

(defun ngit-notes-command--state (repo name)
  (expand-file-name (concat "NOTES_MERGE_" name) (ngit-repo-gitdir repo)))

(defun ngit-notes-command--merge-clear (repo)
  (dolist (name '("NOTES_MERGE_PARTIAL" "NOTES_MERGE_REF"))
    (when (ngit-read-ref repo name)
      (ngit-ref-delete-state repo name)))
  (let ((worktree (ngit-notes-command--state repo "WORKTREE")))
    (when (file-directory-p worktree)
      (delete-directory worktree t)
      t)))

(defun ngit-notes-command--merge-commit (repo)
  (let* ((partial (or (ngit-resolve-ref repo "NOTES_MERGE_PARTIAL")
                      (ngit--die "fatal: failed to read ref NOTES_MERGE_PARTIAL")))
         (target (ngit-read-ref repo "NOTES_MERGE_REF"))
         (ref (and target (string-prefix-p "ref: " target) (substring target 5)))
         (commit (cdr (ngit-read-object repo (ngit-unhex partial))))
         (parents (ngit-header-all (ngit-parse-commit commit) "parent"))
         (message (ngit--message-body commit))
         (worktree (ngit-notes-command--state repo "WORKTREE"))
         (data (ngit-notes-command--read repo partial)))
    (unless ref (ngit--die "fatal: failed to resolve NOTES_MERGE_REF"))
    (dolist (name (directory-files worktree nil "\\`[0-9a-f]\\{40,64\\}\\'"))
      (puthash name (ngit-write-object repo "blob" (ngit--read-file (expand-file-name name worktree)))
               (car data)))
    (ngit-notes-command--publish
     repo ref (car parents) (ngit-notes-command--commit repo data parents message)
     (ngit--subject message))
    (ngit-notes-command--merge-clear repo)))

(defun ngit-notes-command--merge-conflict (repo oid base ours theirs ref remote verbosity worktree)
  "Return the manual merge text for OID and report the conflict."
  (require 'ngit-merge-file)
  (when (>= verbosity 0)
    (ngit--emit "Auto-merging notes for " oid "\n"))
  (when worktree
    (when (or (file-symlink-p worktree)
              (and (file-exists-p worktree)
                   (or (not (file-directory-p worktree))
                       (directory-files worktree nil directory-files-no-dot-files-regexp t))))
      (ngit--die
       (concat "fatal: You have not concluded your previous notes merge (.git/NOTES_MERGE_* exists).\n"
               "Please, use 'git notes merge --commit' or 'git notes merge --abort' to commit/abort the previous merge before you start a new notes merge.")))
    (ngit-repo-make-directory repo worktree))
  (when (>= verbosity -1)
    (if (and ours theirs)
        (ngit--emit (if base "CONFLICT (content)" "CONFLICT (add/add)")
                    ": Merge conflict in notes for object " oid "\n")
      (let ((deleted (if ours remote ref))
            (modified (if ours ref remote)))
        (ngit--emit "CONFLICT (delete/modify): Notes for object " oid
                    " deleted in " deleted " and modified in " modified
                    ". Version from " modified " left in tree.\n"))))
  (if (and ours theirs)
      (car (ngit-merge-file (ngit-notes-command--blob repo base)
                            (ngit-notes-command--blob repo ours)
                            (ngit-notes-command--blob repo theirs)
                            :labels (list nil ref remote)))
    (ngit-notes-command--blob repo (or ours theirs))))

(defun ngit-notes-command--merge (repo ref local data remote mode verbosity)
  (let* ((incoming (and (ngit-check-ref-format--valid-p remote nil nil)
                        (ngit-resolve-ref repo remote)))
         (message (format "Merged notes from %s into %s" remote ref)))
    (unless (member mode '("manual" "ours" "theirs" "union" "cat_sort_uniq"))
      (ngit--die "fatal: unknown -s/--strategy: %s" mode))
    (when (and local incoming)
      (require 'ngit-log))
    (let* ((bases (and local incoming
                       (ngit-merge-bases repo (ngit-commit local)
                                         (list (ngit-commit incoming)))))
           (base (and bases (aref (car bases) 0))))
      (when (and local incoming (>= verbosity 2))
        (let ((short-base (if base (ngit-abbrev repo base 7) "0000000")))
          (if base
              (if (cdr bases)
                  (ngit--emit "Multiple merge bases found. Using the first ("
                              short-base ")\n")
                (ngit--emit "One merge base found (" short-base ")\n"))
            (ngit--emit "No merge base found; doing history-less merge\n"))
          (ngit--emit "Merging remote commit " (ngit-abbrev repo incoming 7)
                      " into local commit " (ngit-abbrev repo local 7)
                      " with merge-base " short-base "\n")))
      (cond
       ((not (or local incoming))
        (ngit--die "fatal: Cannot merge empty notes ref (%s) into empty notes ref (%s)" remote ref))
       ((or (not incoming) (equal base incoming))
        (when (and base (>= verbosity 0)) (ngit--emit "Already up to date.\n")) 0)
       ((or (not local) (equal base local))
        (when (and local (>= verbosity 0)) (ngit--emit "Fast-forward\n"))
        (ngit-notes-command--publish repo ref local incoming message) 0)
       (t
        (let* ((notes (car data))
               (other (car (ngit-notes-command--read repo incoming)))
               (ancestor (car (ngit-notes-command--read repo base)))
               (keys (sort (delete-dups (append (ngit-notes-command--keys notes)
                                               (ngit-notes-command--keys other)
                                               (ngit-notes-command--keys ancestor)))
                           #'string<))
               (worktree (ngit-notes-command--state repo "WORKTREE"))
               conflicts dirty)
          (dolist (oid keys)
            (let* ((old (gethash oid ancestor))
                   (ours (gethash oid notes))
                   (theirs (gethash oid other))
                   (selected
                    (cond ((or (equal ours theirs) (equal old theirs)) ours)
                          ((equal old ours) theirs)
                          ((equal mode "manual")
                           (push (cons oid (ngit-notes-command--merge-conflict
                                            repo oid old ours theirs ref remote verbosity
                                            (and (null conflicts) worktree)))
                                 conflicts)
                           nil)
                          (t
                           (unless (equal mode "ours") (setq dirty t))
                           (when (>= verbosity 0)
                             (ngit--emit (pcase mode
                                           ("ours" "Using local notes for ")
                                           ("theirs" "Using remote notes for ")
                                           ("union" "Concatenating local and remote notes for ")
                                           (_ "Concatenating unique lines in local and remote notes for "))
                                         oid "\n"))
                           (if (and (member mode '("union" "cat_sort_uniq"))
                                    (not (and ours theirs)))
                               (or ours theirs)
                             (ngit-notes-command--combine repo ours theirs mode))))))
              (unless (equal selected ours) (setq dirty t))
              (if selected (puthash oid selected notes) (remhash oid notes))))
          (when (>= verbosity 2)
            (ngit--emit (format "Merge result: %d unmerged notes and a %s notes tree\n"
                                (length conflicts) (if (or conflicts dirty) "dirty" "clean"))))
          (if (not conflicts)
              (progn
                (ngit-notes-command--publish
                 repo ref local (ngit-notes-command--commit repo data (list local incoming) message)
                 message)
                0)
            (progn
              (setq conflicts (nreverse conflicts))
              (dolist (entry conflicts)
                (ngit-write-file (expand-file-name (car entry) worktree) (cdr entry)))
              (ngit-ref-write
               repo "NOTES_MERGE_PARTIAL"
               (ngit-notes-command--commit
                repo data (list local incoming)
                (concat message "\n\nConflicts:\n"
                        (mapconcat (lambda (entry) (concat "\t" (car entry) "\n"))
                                   conflicts ""))))
              (ngit-ref-write repo "NOTES_MERGE_REF" (concat "ref: " ref))
              (ngit-native-write-stderr
               "Automatic notes merge failed. Fix conflicts in .git/NOTES_MERGE_WORKTREE and commit the result with 'git notes merge --commit', or abort the merge with 'git notes merge --abort'.\n")
              1))))))))

(defun ngit-notes-command--edit-note (repo ref tip data verb names options chunks)
  (let* ((oid (ngit-notes-command--oid repo (or (car names) "HEAD")))
         (notes (car data))
         (old (gethash oid notes))
         (append-note (equal verb "append"))
         (force (plist-get options :force))
         (verb (if (and old (equal verb "add") (not chunks)) "edit" verb))
         (edit (or (not chunks) (assoc "-c" chunks)))
         (separator (or (plist-get options :separator) "\n"))
         (strip (plist-get options :strip))
         (message ""))
    (when (and old (equal verb "add") chunks)
      (unless force
        (ngit--die-with 1 "error: Cannot add notes. Found existing notes for object %s. Use '-f' to overwrite existing notes" oid))
      (ngit-native-write-stderr (format "Overwriting existing notes for object %s\n" oid)))
    (when (and chunks (equal verb "edit"))
      (ngit-native-write-stderr
       "The -m/-F/-c/-C options have been deprecated for the 'edit' subcommand.\nPlease use 'git notes add -f -m/-F/-c/-C' instead.\n"))
    (dolist (chunk chunks)
      (let* ((kind (car chunk))
             (arg (cdr chunk))
             (raw (pcase kind
                    ("-m" (if (or (equal arg "") (string-suffix-p "\n" arg))
                              arg (concat arg "\n")))
                    ("-F" (if (equal arg "-") (ngit-native-read-stdin)
                            (or (ngit--read-file arg)
                                (ngit--die "fatal: could not open or read '%s'" arg))))
                    (_ (let* ((hex (ngit-rev-try repo arg))
                              (obj (and hex (ngit-read-object repo (ngit-unhex hex)))))
                         (unless (eq (car obj) 'blob)
                           (ngit--die "fatal: failed to read '%s' as a blob" arg))
                         (cdr obj))))))
        (setq message
              (ngit-notes-command--join
               message (if (or (eq strip t) (and (not (eq strip 'off)) (member kind '("-m" "-F"))))
                           (ngit-stripspace raw)
                         raw)
               separator))))
    (when edit
      (setq message (ngit-notes-command--edit
                     repo oid (if (or chunks append-note) message
                                (ngit-notes-command--blob repo old)))))
    (when (and append-note old)
      (setq message (ngit-notes-command--join
                     (ngit-notes-command--blob repo old) message separator)))
    (let ((new (if (or (plist-get options :empty) (not (equal message "")))
                   (ngit-write-object repo "blob" (if (multibyte-string-p message)
                                                      (encode-coding-string message 'utf-8)
                                                    message))
                 (ngit-native-write-stderr (format "Removing note for object %s\n" oid))
                 nil)))
      (when (or old new)
        (if new (puthash oid new notes) (remhash oid notes))
        (ngit-notes-command--save repo ref tip data (format "Notes added by 'git notes %s'\n" verb))))
    0))

(defconst ngit-notes-command--usage-text
  '(
    ("list"
     "usage: git notes [list [<object>]]\n"
     "\n")
    ("show"
     "usage: git notes show [<object>]\n"
     "\n")
    ("add"
     "usage: git notes add [<options>] [<object>]\n"
     "\n"
     "    -m, --message <message>\n"
     "                          note contents as a string\n"
     "    -F, --file <file>     note contents in a file\n"
     "    -c, --reedit-message <object>\n"
     "                          reuse and edit specified note object\n"
     "    -C, --reuse-message <object>\n"
     "                          reuse specified note object\n"
     "    --[no-]allow-empty    allow storing empty note\n"
     "    -f, --[no-]force      replace existing notes\n"
     "    --[no-]separator[=<paragraph-break>]\n"
     "                          insert <paragraph-break> between paragraphs\n"
     "    --[no-]stripspace     remove unnecessary whitespace\n"
     "\n")
    ("append"
     "usage: git notes append [<options>] [<object>]\n"
     "\n"
     "    -m, --message <message>\n"
     "                          note contents as a string\n"
     "    -F, --file <file>     note contents in a file\n"
     "    -c, --reedit-message <object>\n"
     "                          reuse and edit specified note object\n"
     "    -C, --reuse-message <object>\n"
     "                          reuse specified note object\n"
     "    --[no-]allow-empty    allow storing empty note\n"
     "    --[no-]separator[=<paragraph-break>]\n"
     "                          insert <paragraph-break> between paragraphs\n"
     "    --[no-]stripspace     remove unnecessary whitespace\n"
     "\n")
    ("edit"
     "usage: git notes edit [<object>]\n"
     "\n"
     "    -m, --message <message>\n"
     "                          note contents as a string\n"
     "    -F, --file <file>     note contents in a file\n"
     "    -c, --reedit-message <object>\n"
     "                          reuse and edit specified note object\n"
     "    -C, --reuse-message <object>\n"
     "                          reuse specified note object\n"
     "    --[no-]allow-empty    allow storing empty note\n"
     "    --[no-]separator[=<paragraph-break>]\n"
     "                          insert <paragraph-break> between paragraphs\n"
     "    --[no-]stripspace     remove unnecessary whitespace\n"
     "\n")
    ("copy"
     "usage: git notes copy [<options>] <from-object> <to-object>\n"
     "   or: git notes copy --stdin [<from-object> <to-object>]...\n"
     "\n"
     "    -f, --[no-]force      replace existing notes\n"
     "    --[no-]stdin          read objects from stdin\n"
     "    --[no-]for-rewrite <command>\n"
     "                          load rewriting config for <command> (implies --stdin)\n"
     "\n")
    ("remove"
     "usage: git notes remove [<object>]\n"
     "\n"
     "    --[no-]ignore-missing attempt to remove non-existent note is not an error\n"
     "    --[no-]stdin          read object names from the standard input\n"
     "\n")
    ("prune"
     "usage: git notes prune [<options>]\n"
     "\n"
     "    -n, --[no-]dry-run    do not remove, show only\n"
     "    -v, --[no-]verbose    report pruned notes\n"
     "\n")
    ("merge"
     "usage: git notes merge [<options>] <notes-ref>\n"
     "   or: git notes merge --commit [<options>]\n"
     "   or: git notes merge --abort [<options>]\n"
     "\n"
     "General options\n"
     "    -v, --[no-]verbose    be more verbose\n"
     "    -q, --[no-]quiet      be more quiet\n"
     "\n"
     "Merge options\n"
     "    -s, --[no-]strategy <strategy>\n"
     "                          resolve notes conflicts using the given strategy (manual/ours/theirs/union/cat_sort_uniq)\n"
     "\n"
     "Committing unmerged notes\n"
     "    --commit              finalize notes merge by committing unmerged notes\n"
     "\n"
     "Aborting notes merge resolution\n"
     "    --abort               abort notes merge\n"
     "\n")
    ("get-ref"
     "usage: git notes get-ref\n"
     "\n"))
  "Static Git 2.47.3 usage for the notes commands.")

(defun ngit-notes-command--usage (verb &optional error-text)
  (when error-text
    (ngit-native-write-stderr (concat "error: " error-text "\n")))
  (let ((text (if verb (apply #'concat (cdr (assoc verb ngit-notes-command--usage-text)))
                (require 'ngit-cli-usage)
                (ngit-cli--usage-text "notes"))))
    (if error-text (ngit-native-write-stderr text) (ngit--emit text)))
  (ngit--die-with 129 ""))

(defconst ngit-notes-command--options-by-verb
  '(("add" message force empty separator strip)
    ("edit" message empty separator strip)
    ("append" message empty separator strip)
    ("copy" force stdin rewrite)
    ("remove" stdin ignore-missing)
    ("prune" dry verbose)
    ("merge" strategy verbose quiet commit abort))
  "Options accepted by each notes subcommand.")

(defun ngit-notes-command--unknown-option (verb arg)
  (ngit-notes-command--usage
   verb (if (string-prefix-p "--" arg)
            (format "unknown option `%s'" (substring arg 2))
          (format "unknown switch `%c'" (aref arg 1)))))

(defun ngit-notes-command--options (verb args)
  (let (names chunks options)
    (while args
      (let* ((arg (pop args))
             (eq (string-search "=" arg))
             (value (and eq (substring arg (1+ eq))))
             (key (if eq (substring arg 0 eq) arg))
             (payload
              (cdr (assoc key '(("-m" . "-m") ("--message" . "-m")
                                 ("-F" . "-F") ("--file" . "-F")
                                 ("-c" . "-c") ("--reedit-message" . "-c")
                                 ("-C" . "-C") ("--reuse-message" . "-C")
                                 ("-s" . strategy) ("--strategy" . strategy)
                                 ("--for-rewrite" . rewrite))))))
        (when (and (not payload) (> (length key) 2)
                   (string-prefix-p "-" key) (not (string-prefix-p "--" key)))
          (let ((short (substring key 0 2)))
            (cond ((member short '("-m" "-F" "-c" "-C"))
                   (setq payload short value (substring arg 2)))
                  ((equal short "-s") (setq payload 'strategy value (substring arg 2))))))
        (let ((option
               (cond
                ((memq payload '(strategy rewrite)) payload)
                (payload 'message)
                ((member key '("-f" "--force" "--no-force")) 'force)
                ((member key '("--allow-empty" "--no-allow-empty")) 'empty)
                ((member key '("--separator" "--no-separator")) 'separator)
                ((member key '("--stripspace" "--no-stripspace")) 'strip)
                ((member key '("--stdin" "--no-stdin" "--ignore-missing" "--no-ignore-missing"
                               "--commit" "--abort"))
                 (intern (substring key (if (string-prefix-p "--no-" key) 5 2))))
                ((equal key "--no-for-rewrite") 'rewrite)
                ((member key '("-n" "--dry-run" "-nv" "-vn")) 'dry)
                ((member key '("-q" "--quiet")) 'quiet)
                ((member key '("-v" "--verbose")) 'verbose))))
          (when (and option (not (memq option (cdr (assoc verb ngit-notes-command--options-by-verb)))))
            (ngit-notes-command--unknown-option verb arg)))
        (cond
         (payload
          (setq value (or value (pop args)))
          (unless value (ngit-notes-command--usage verb (format "option '%s' requires a value" key)))
          (pcase payload
            ('strategy (setq options (plist-put options :strategy value)))
            ('rewrite (setq options (plist-put options :rewrite value)))
            (_ (push (cons payload value) chunks))))
         ((equal arg "--") (setq names (append (reverse args) names) args nil))
         ((member arg '("-h" "--help")) (ngit-notes-command--usage verb))
         ((member arg '("-f" "--force" "--no-force"))
          (setq options (plist-put options :force (not (equal arg "--no-force")))))
         ((member arg '("--allow-empty" "--no-allow-empty"))
          (setq options (plist-put options :empty (equal arg "--allow-empty"))))
         ((equal key "--separator")
          (setq options (plist-put options :separator
                                   (if (and value (not (string-suffix-p "\n" value)))
                                       (concat value "\n") (or value "\n")))))
         ((equal arg "--no-separator")
          (setq options (plist-put options :separator "")))
         ((member arg '("--stripspace" "--no-stripspace"))
          (setq options (plist-put options :strip (if (equal arg "--stripspace") t 'off))))
         ((member arg '("--stdin" "--no-stdin" "--ignore-missing" "--no-ignore-missing"
                        "--commit" "--abort" "--no-for-rewrite"))
          (let* ((negative (string-prefix-p "--no-" arg))
                 (option (if (equal arg "--no-for-rewrite") ":rewrite"
                           (concat ":" (substring arg (if negative 5 2))))))
            (setq options (plist-put options (intern option) (not negative)))))
         ((member arg '("-n" "--dry-run" "-nv" "-vn"))
          (setq options (plist-put options :dry t))
          (when (> (length arg) 2)
            (unless (equal arg "--dry-run") (setq options (plist-put options :verbose t)))))
         ((and (equal verb "merge")
               (or (member arg '("--verbose" "--quiet" "--no-verbose" "--no-quiet"))
                   (string-match-p "\\`-[vq]+\\'" arg)))
          (let ((verbosity (or (plist-get options :verbosity) 0)))
            (setq verbosity
                  (pcase arg
                    ((or "--no-verbose" "--no-quiet") 0)
                    ("--verbose" (1+ (max verbosity 0)))
                    ("--quiet" (1- (min verbosity 0)))
                    (_ (dolist (flag (string-to-list (substring arg 1)) verbosity)
                         (setq verbosity (if (eq flag ?v)
                                             (1+ (max verbosity 0))
                                           (1- (min verbosity 0))))))))
            (setq options (plist-put options :verbosity verbosity))))
         ((member arg '("-v" "--verbose"))
          (setq options (plist-put options :verbose t)))
         ((and (string-prefix-p "-" arg) (not (equal arg "-")))
          (ngit-notes-command--unknown-option verb arg))
         (t (push arg names)))))
    (list (nreverse names) options (nreverse chunks))))

;;;###autoload
(defun ngit-cmd-notes (repo args)
  "Run a Git notes command with ARGS in REPO."
  (let (override)
    (while (and args (or (member (car args) '("--ref" "--no-ref"))
                         (string-prefix-p "--ref=" (car args))))
      (let ((arg (pop args)))
        (setq override
              (cond ((equal arg "--no-ref") nil)
                    ((equal arg "--ref")
                     (or (pop args) (ngit-notes-command--usage nil "option `ref' requires a value")))
                    (t (substring arg 6))))))
    (when (equal (car args) "--") (pop args))
    (let* ((verb (or (pop args) "list"))
           (ref (or (and override (ngit-notes-command--ref override))
                    (getenv "GIT_NOTES_REF") (ngit-config-get repo "core.notesRef")
                    "refs/notes/commits")))
      (when (member verb '("-h" "--help")) (ngit-notes-command--usage nil))
      (unless (member verb '("list" "show" "get-ref" "add" "append" "edit" "copy" "remove" "prune" "merge"))
        (ngit-notes-command--usage nil (format "unknown subcommand: `%s'" verb)))
      (pcase-let* ((`(,names ,options ,chunks) (ngit-notes-command--options verb args))
                   (rewrite (plist-get options :rewrite))
                   (stdin (or rewrite (plist-get options :stdin))))
        (unless (or (equal verb "get-ref") (string-prefix-p "refs/notes/" ref))
          (ngit--die "fatal: refusing to %s notes in %s (outside of refs/notes/)" verb ref))
        (when (or (and (member verb '("list" "show" "add" "edit" "append" "merge")) (cdr names))
                  (and (member verb '("prune" "get-ref")) names))
          (ngit-notes-command--usage verb "too many arguments"))
        (cond
         ((and stdin (equal verb "copy") names)
          (ngit-notes-command--usage verb "too many arguments"))
         (rewrite
          (ngit-notes-copy-rewritten repo rewrite (ngit-native-read-stdin)
                                     "Notes added by 'git notes copy'\n")
          0)
         ((equal verb "get-ref") (ngit--emit ref "\n") 0)
         ((and (equal verb "merge") (plist-get options :abort))
          (if (ngit-notes-command--merge-clear repo) 0
            (ngit--die-with 1 "error: failed to remove 'git notes merge' worktree")))
         ((and (equal verb "merge") (plist-get options :commit))
          (ngit-notes-command--merge-commit repo) 0)
         (t
          (require 'ngit-check-ref-format)
          (let* ((tip (and (ngit-check-ref-format--valid-p ref nil nil)
                           (ngit-resolve-ref repo ref)))
                 (data (ngit-notes-command--read repo tip))
                 (notes (car data)))
            (pcase verb
              ((or "list" "show")
               (if (and (equal verb "list") (not names))
                   (dolist (oid (ngit-notes-command--keys notes))
                     (ngit--emit (ngit-hex (gethash oid notes)) " " oid "\n"))
                 (let* ((oid (ngit-notes-command--oid repo (or (car names) "HEAD")))
                        (blob (gethash oid notes)))
                   (unless blob (ngit--die-with 1 "error: no note found for object %s." oid))
                   (ngit--emit (if (equal verb "show") (ngit-notes-command--blob repo blob)
                                 (concat (ngit-hex blob) "\n")))))
               0)
              ((or "add" "edit" "append")
               (ngit-notes-command--edit-note repo ref tip data verb names options chunks))
              ((or "copy" "remove" "prune")
               (let ((result
                      (pcase verb
                        ("copy"
                         (unless (or stdin (= (length names) 2))
                           (ngit-notes-command--usage verb "too few arguments"))
                         (ngit-notes-command--copy repo notes names (plist-get options :force) stdin))
                        ("remove"
                         (ngit-notes-command--remove
                          repo notes (or (append names (and stdin (ngit-notes-command--stdin)))
                                         (and (not stdin) '("HEAD")))
                          (plist-get options :ignore-missing)))
                        (_ (cons (ngit-notes-command--prune repo notes (plist-get options :dry)
                                                            (plist-get options :verbose)) 0)))))
                 (when (car result)
                   (ngit-notes-command--save
                    repo ref tip data
                    (format "Notes %s by 'git notes %s'\n"
                            (if (equal verb "copy") "added" "removed")
                            verb)))
                 (cdr result)))
              ("merge"
               (unless names (ngit-notes-command--usage verb "must specify a notes ref to merge"))
               (ngit-notes-command--merge
                repo ref tip data (ngit-notes-command--ref (car names))
                (or (plist-get options :strategy)
                    (ngit-config-get repo (concat "notes." (substring ref 11) ".mergeStrategy"))
                    (ngit-config-get repo "notes.mergeStrategy") "manual")
                (or (plist-get options :verbosity) 0)))))))))))

;;;###autoload
(defun ngit-notes-copy-rewritten (repo command changes message)
  "Copy configured notes in REPO for COMMAND and old/new OID pairs CHANGES."
  (when (ngit-config-bool repo (concat "notes.rewrite." command) t)
    (let* ((env (getenv "GIT_NOTES_REWRITE_REF"))
           (specs (if env (split-string env ":" t) (ngit-config-get-all repo "notes.rewriteRef")))
           (mode (or (getenv "GIT_NOTES_REWRITE_MODE")
                     (ngit-config-get repo "notes.rewriteMode") "concatenate"))
           refs)
      (dolist (spec specs)
        (if (not (string-prefix-p "refs/notes/" spec))
            (ngit-native-write-stderr
             (format "warning: Refusing to rewrite notes in %s (outside of refs/notes/)\n" spec))
          (if (string-match-p "[?*\\[]" spec)
              (dolist (entry (ngit-list-refs repo "refs/notes/"))
                (when (ngit-wildmatch spec (car entry)) (push (car entry) refs)))
            (push spec refs))))
      (dolist (ref (delete-dups (nreverse refs)))
        (require 'ngit-check-ref-format)
        (let* ((tip (and (ngit-check-ref-format--valid-p ref nil nil) (ngit-resolve-ref repo ref)))
               (data (ngit-notes-command--read repo tip))
               (notes (car data))
               changed)
          (dolist (line (split-string changes "\n" t))
            (let* ((pair (split-string line " " t))
                   (old (gethash (car pair) notes))
                   (target (cadr pair))
                   (existing (gethash target notes))
                   (new (and old (if existing
                                     (ngit-notes-command--combine
                                      repo existing old
                                      (pcase mode ("overwrite" "theirs") ("ignore" "ours") (_ mode)))
                                   old))))
              (when (and new (not (equal new existing)))
                (puthash target new notes)
                (setq changed t))))
          (when changed (ngit-notes-command--save repo ref tip data message)))))))

(provide 'ngit-notes-command)
;;; ngit-notes-command.el ends here
