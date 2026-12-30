;;; ngit-rebase-merges.el --- rebase --rebase-merges -*- lexical-binding: t; -*-

;;; Commentary:
;; Cold module: the todo list which keeps merges, and its label, reset and
;; merge commands.

;;; Code:

(defvar ngit-merge-octopus-one-head)
(defvar ngit-commit--silent-utf8-repair)

(require 'ngit-sequencer)
(require 'ngit-rebase-todo)
(require 'ngit-check-ref-format)

;;; The todo list.

(defun ngit-rebase-merges--trim-label (repo subject max)
  "SUBJECT as git makes a label of it, below MAX bytes."
  (ignore repo)
  (let* ((bytes (ngit-refname-bytes subject))
         (size (length bytes)) (i 0) (out "") (full nil))
    (while (and (< i size) (not full))
      (let* ((byte (aref bytes i))
             (end (1+ i)))
        (cond
         ((>= byte #x80)
          (while (and (< end size) (= (logand (aref bytes end) #xc0) #x80))
            (setq end (1+ end)))
          (if (< (+ (length out) (- end i)) max)
              (setq out (concat out (substring bytes i end)))
            (setq full t)))
         ((>= (1+ (length out)) max) (setq full t))
         ((or (and (>= byte ?a) (<= byte ?z)) (and (>= byte ?A) (<= byte ?Z))
              (and (>= byte ?0) (<= byte ?9)))
          (setq out (concat out (substring bytes i end))))
         ((and (> (length out) 0) (/= (aref out (1- (length out))) ?-))
          (setq out (concat out (unibyte-string ?-)))))
        (setq i end)))
    out))

(defun ngit-rebase-merges--label (repo hex name labels used max)
  "Label the commit HEX with NAME, or with its short name when NAME is nil.
LABELS maps commits to labels and USED holds the labels given."
  (or (gethash hex labels)
      (let (label)
        (if (not name)
            (let ((len (length (ngit-abbrev repo hex))))
              (setq label (if (= len (length hex)) hex (substring hex 0 len)))
              (while (and (gethash label used) (< len (length hex)))
                (setq len (1+ len)
                      label (if (= len (length hex)) hex (substring hex 0 len)))))
          (let ((base (ngit-rebase-merges--trim-label repo name max)))
            (when (equal base "")
              (setq base (concat "rev-" (ngit-abbrev repo hex))))
            (setq label base)
            (let ((n 2))
              (while (or (gethash label used)
                         (and (= (length label) (length hex))
                              (string-match-p "\\`[0-9a-fA-F]+\\'" label)))
                (setq label (format "%s-%d" base n) n (1+ n))))))
        (puthash label t used)
        (puthash hex label labels))))

(defun ngit-rebase-merges--branch-name (subject)
  "The part of the merge SUBJECT its label is made of."
  (cond
   ((and (string-prefix-p "Merge " subject) (string-match "'\\([^']*\\)'" subject 6))
    (match-string 1 subject))
   ((and (string-prefix-p "Merge pull request " subject) (string-search " from " subject 19))
    (substring subject (+ (string-search " from " subject 19) 6)))
   (t subject)))

(defun ngit-rebase-merges-todo (repo all kept base root-onto cousins execs autosquash)
  "The todo lines which rebase the commits ALL, oldest first, keeping merges.
Only those of KEPT are picked or merged.  BASE is the merge base the list
calls `onto', ROOT-ONTO is non-nil for `--root' with `--onto', COUSINS for
rebase-cousins."
  (let* ((comment (ngit-refname-bytes (ngit-editor-comment repo)))
         (max (let ((v (ngit-config-get repo "rebase.maxlabellength")))
                (if v (string-to-number v) 234)))
         (labels (make-hash-table :test 'equal))
         (used (make-hash-table :test 'equal))
         (interesting (make-hash-table :test 'equal))
         (wanted (make-hash-table :test 'equal))
         (entries (make-hash-table :test 'equal))
         (seen (make-hash-table :test 'equal))
         (shown (make-hash-table :test 'equal))
         (tips nil) (out nil))
    (when base (puthash base "onto" labels))
    (when (or base root-onto) (puthash "onto" t used))
    (dolist (hex kept) (puthash hex t wanted))
    (dolist (hex all)
      (puthash hex t interesting))
    (dolist (hex all)
      (when (gethash hex wanted)
        (let ((parents (ngit-commit-parents repo hex))
              (subject (ngit-rebase-todo-subject repo hex)))
          (if (not (cdr parents))
              (puthash hex (concat "pick " hex " " subject
                                   (if (equal (ngit-seq-tree repo hex) (ngit-seq-parent-tree repo hex))
                                       (concat " " comment " empty") ""))
                       entries)
            (let ((name (ngit-rebase-merges--branch-name subject))
                  (line (concat "merge -C " hex)))
              (dolist (parent (cdr parents))
                (if (not (gethash parent interesting))
                    (setq line (concat line " " (ngit-rebase-merges--label
                                                 repo parent nil labels used max)))
                  (push parent tips)
                  (setq line (concat line " " (ngit-rebase-merges--label
                                               repo parent name labels used max)))))
              (puthash hex (concat line " # " subject) entries))))))
    (dolist (hex all)
      (dolist (parent (ngit-commit-parents repo hex))
        (when (gethash parent interesting)
          (if (gethash parent seen)
              (ngit-rebase-merges--label repo parent "branch-point" labels used max)
            (puthash parent t seen)))))
    (setq tips (nreverse tips))
    (when all (setq tips (append tips (last all))))
    (push "label onto" out)
    (dolist (tip tips)
      (unless (gethash tip shown)
        (let ((cur tip) (chain nil))
          (push "" out)
          (when (gethash tip labels)
            (push (concat comment " Branch " (gethash tip labels)) out))
          (while (and cur (gethash cur interesting) (not (gethash cur shown)))
            (push cur chain)
            (setq cur (car (ngit-commit-parents repo cur))))
          (if (not cur)
              (push (if (or cousins root-onto) "reset onto" "reset [new root]") out)
            (let ((to (or (gethash cur labels)
                          (and (not (gethash cur interesting)) (not cousins)
                               (ngit-rebase-merges--label repo cur nil labels used max)))))
              (push (if (member to '(nil "onto")) "reset onto"
                      (concat "reset " to " # " (ngit-rebase-todo-subject repo cur)))
                    out)))
          (dolist (hex chain)
            (when (gethash hex entries) (push (gethash hex entries) out))
            (when (gethash hex labels) (push (concat "label " (gethash hex labels)) out))
            (puthash hex t shown)))))
    (setq out (nreverse out))
    (when autosquash
      (setq out (ngit-rebase-todo-squash-order repo out)))
    (if (null execs) out
      ;; An exec follows each pick or merge with its fixup chain.
      (let (result pending)
        (dolist (line out)
          (when (and pending (not (string-match-p "\\`\\(fixup\\|squash\\) " line)))
            (dolist (command execs) (push (concat "exec " (ngit-refname-bytes command)) result))
            (setq pending nil))
          (push line result)
          (when (string-match-p "\\`\\(pick\\|merge\\) " line) (setq pending t)))
        (when pending
          (dolist (command execs) (push (concat "exec " (ngit-refname-bytes command)) result)))
        (nreverse result)))))

;;; The commands.

(defun ngit-rebase-merges-label-valid-p (name)
  (and (not (equal name "#"))
       (ngit-check-ref-format--valid-p (concat "refs/rewritten/" name) nil nil)))

(defun ngit-rebase-merges--label-command (repo name)
  (unless (ngit-rebase-merges-label-valid-p name)
    (ngit--die-with 1 "error: '%s' is not a valid label" name))
  (let* ((ref (concat "refs/rewritten/" name))
         (head (ngit-resolve-ref repo "HEAD"))
         (old (ngit-resolve-ref repo ref)))
    (require 'ngit-branch)
    (ngit--write-ref repo ref head old (concat "rebase (label) '" name "'") (not old))
    (ngit-write-file (ngit--merge-file repo "rebase-merge/refs-to-delete")
                     (concat ref "\n") nil t))
  0)

(defun ngit-rebase-merges--resolve (repo name &optional merging)
  "The commit NAME, a label or a revision, stands for."
  (let* ((rewritten (and (ngit-rebase-merges-label-valid-p name)
                         (ngit-resolve-ref repo (concat "refs/rewritten/" name))))
         (hex (or rewritten
                  (condition-case nil (ngit-seq-resolve repo name "%s")
                    (ngit-fatal nil)))))
    (unless hex
      ;; git says more for a `merge' than for a `reset'.
      (ngit--die-with 1 "error: could not resolve '%s'%s" name
                      (if merging (format "\nerror: unable to parse '%s'" name) "")))
    (cons hex (if rewritten (concat "refs/rewritten/" name) name))))

(defun ngit-rebase-merges--move (repo target head message)
  "Check out TARGET over HEAD, losing nothing, and log MESSAGE."
  (require 'ngit-merge-tree)
  (let ((ours (ngit-seq-tree repo head)))
    (ngit-merge-apply repo (ngit-merge-trees repo ours ours (ngit-seq-tree repo target)
                                             "HEAD" (ngit-abbrev repo target))
                      ours 'rebase))
  (ngit-seq-remove repo "AUTO_MERGE")
  (ngit-update-head repo target head (ngit-ident repo "COMMITTER") message))

(defun ngit-rebase-merges--reset (repo rest)
  (let ((head (ngit-resolve-ref repo "HEAD"))
        name target)
    (if (string-prefix-p "[new root]" rest)
        (progn
          (setq name "[new root]" target (ngit-rebase-value repo "squash-onto"))
          (unless target
            (setq target (ngit-rebase-squash-onto repo))
            (ngit-rebase-write repo "squash-onto" target)))
      (setq name (car (split-string rest "[ \t]+" t))
            target (car (ngit-rebase-merges--resolve repo (or name "")))))
    (let ((message (concat (ngit-rebase-action) " (reset): '" name "'")))
      ;; git's merge commits log under what the last pick or reset said, but
      ;; only once a pick has said something.
      (when ngit-rebase-reflog-prefix (setq ngit-rebase-reflog-prefix message))
      (ngit-rebase-merges--move repo target head message))
    0))

(defun ngit-rebase-merges--with-author (repo operation)
  "Use the original merge author and the rebase date options in OPERATION."
  (require 'ngit-hook)
  (let* ((script (ngit-seq-read repo "rebase-merge/author-script"))
         (names '("GIT_AUTHOR_NAME" "GIT_AUTHOR_EMAIL" "GIT_AUTHOR_DATE"))
         (saved (mapcar (lambda (name) (cons name (getenv name)))
                        (cons "GIT_COMMITTER_DATE" names))))
    (unwind-protect
        (progn
          (when script
            (dolist (name names)
              (when (string-match (concat name "='\\(\\(?:[^']\\|'\\\\''\\)*\\)'") script)
                (ngit-hook-setenv name (string-replace "'\\''" "'" (match-string 1 script))))))
          (when (ngit-rebase-value repo "ignore_date")
            (ngit-hook-setenv "GIT_AUTHOR_DATE"
                              (concat "@" (format-time-string "%s %z"))))
          (when (ngit-rebase-value repo "cdate_is_adate")
            (let ((author-date (getenv "GIT_AUTHOR_DATE")))
              (when author-date (ngit-hook-setenv "GIT_COMMITTER_DATE" author-date))))
          (funcall operation))
      (dolist (entry saved)
        (ngit-hook-setenv (car entry) (cdr entry))))))

(declare-function ngit-rebase-sign-args "ngit-sequencer" (repo))

(defun ngit-rebase-merges--commit (repo action args)
  "Commit the merge with the author of the commit it redoes."
  (require 'ngit-commit)
  (ngit--flush)
  (aset repo 4 nil)
  (ngit-rebase-merges--with-author
   repo
   (lambda ()
     (let ((ngit-commit-forced-action action)
           (ngit-commit--silent-utf8-repair (and (member "-q" args) (member "-F" args))))
       (condition-case err
           (let ((code (ngit-cmd-commit repo (append (ngit-rebase-sign-args repo) args))))
             (ngit--flush)
             (when (member code '(nil 0)) (ngit-seq-remove repo "MERGE_MSG"))
             (if (integerp code) code 0))
         (ngit-fatal
          (unless (equal (cadr err) "")
            (ngit-native-write-stderr (concat (cadr err) "\n")))
          1))))))

(defun ngit-rebase-merges--parse (rest)
  "Return (FLAG HEX NAMES ONELINE) of the arguments REST of `merge'."
  (let (flag hex)
    (when (string-match "\\`\\(-[Cc]\\)[ \t]+\\([^ \t]+\\)[ \t]*" rest)
      (setq flag (match-string 1 rest) hex (match-string 2 rest)
            rest (substring rest (match-end 0))))
    (let ((oneline nil))
      (when (string-match "\\(?:\\`\\|[ \t]\\)#\\(?:[ \t]+\\|\\'\\)" rest)
        (setq oneline (substring rest (match-end 0)) rest (substring rest 0 (match-beginning 0))))
      (list flag hex (split-string rest "[ \t]+" t) oneline))))

(defun ngit-rebase-merges--fail (repo hex rest &optional message)
  "Keep the stop at the merge of HEX whose arguments are REST."
  (when hex
    (ngit-rebase-write repo "stopped-sha" (concat hex "\n"))
    (ngit--merge-write repo "REBASE_HEAD" (concat hex "\n"))
    (ngit-rebase-write-stop-patch repo hex))
  (ngit-rebase-write repo "message" (or message (ngit-seq-read repo "MERGE_MSG") ""))
  (ngit--flush)
  (ngit-native-write-stderr
   (concat "Could not " (if hex (concat "apply " (ngit-abbrev repo hex) "... ") "merge ") rest "\n"))
  1)

(defun ngit-rebase-merges--merge (repo rest opts no-ff)
  (let* ((parsed (ngit-rebase-merges--parse rest))
         (flag (nth 0 parsed)) (hex (nth 1 parsed)) (names (nth 2 parsed))
         (oneline (nth 3 parsed))
         (head (ngit-resolve-ref repo "HEAD"))
         (heads (mapcar (lambda (name) (ngit-rebase-merges--resolve repo name t)) names))
         (ids (mapcar #'car heads))
         (commit (and hex (ngit-seq-commit-object repo hex)))
         (xopts (plist-get opts :xopts))
         (strategy (plist-get opts :strategy))
         (text (concat (if hex (substring rest (1+ (string-search " " rest (1+ (string-search " " rest))))) rest))))
    (unless heads (ngit--die-with 1 "error: nothing to merge: '%s'" rest))
    (if (ngit-rebase-onto-root-p repo head)
        (progn
          (when (cdr heads)
            (ngit--die-with 1 "error: octopus merge cannot be executed on top of a [new root]"))
          (ngit-rebase-merges--move repo (car ids) head (concat (ngit-rebase-action) ": fast-forward"))
          (when hex (ngit-rebase-todo-rewritten repo hex))
          0)
      (ngit-rebase-write repo "author-script"
                         (ngit-rebase-author-script
                          (if commit (ngit--c-author commit) (ngit-ident repo "AUTHOR"))))
      (let ((message
             (cond (commit (ngit--c-message commit))
                   ((and oneline (not (equal oneline ""))) oneline)
                   (t (concat "Merge " (if (cdr names) "branches" "branch") " '"
                              (string-join names " ") "'"))))
            (external (or xopts (cdr ids)
                          (and strategy
                               (not (member strategy '("ort" "recursive")))))))
        (ngit--merge-write repo "MERGE_MSG" message)
        (cond
         ((and commit (not no-ff)
               (equal (ngit-commit-parents repo hex) (cons head ids)))
          (ngit-rebase-fast-forward repo hex head)
          (ngit-seq-remove repo "MERGE_MSG")
          (let ((status (if (equal flag "-c")
                            (ngit-rebase-merges--commit
                             repo (or ngit-rebase-reflog-prefix (ngit-rebase-action))
                             '("--amend" "--allow-empty" "-e"))
                          0)))
            (when (= status 0) (ngit-rebase-todo-rewritten repo hex))
            status))
         ((and (not external) (not (cdr ids))
               (ngit--in-merge-bases repo (ngit-commit (car ids)) (ngit-commit head)))
          (when hex
            (ngit-rebase-todo-rewritten repo hex))
          0)
         (t
          (let ((status
                 (if external
                     (ngit-rebase-merges--external repo (if commit flag "-c") ids strategy xopts)
                   (ngit-rebase-merges--ort repo (if commit flag "-c") (car heads) head opts))))
            ;; git counts the commit as rewritten even when the merge stops.
            (when hex (ngit-rebase-todo-rewritten repo hex))
            (cond ((= status 0) 0)
                  (t (ngit-rebase-merges--fail repo hex text (and external message)))))))))))

(defun ngit-rebase-merges--ort (repo flag other head opts)
  "Merge the commit of OTHER, (HEX . NAME), into HEAD."
  (require 'ngit-merge-tree)
  (let* ((hex (car other))
         (ours (ngit-seq-tree repo head))
         (xopts (plist-get opts :xopts))
         (recursive (equal (plist-get opts :strategy) "recursive"))
         (merge (lambda ()
                  (ngit-merge-trees repo (ngit-merge-base-tree repo head hex) ours
                                    (ngit-seq-tree repo hex) "HEAD" (cdr other))))
         (result (if xopts
                     (progn (require 'ngit-merge)
                            (ngit-merge-xopts-call "merge" xopts nil merge))
                   (funcall merge))))
    ;; git records the merge before it looks at the files in the way.
    (ngit--merge-write repo "MERGE_HEAD" hex)
    (ngit--merge-write repo "MERGE_MODE" "no-ff")
    (condition-case err
        (ngit-merge-apply repo result ours
                          (and (or recursive (ngit-rebase-value repo "quiet")) 'rebase))
      (ngit-fatal (ngit-seq-remove repo "MERGE_MSG")
                  (signal (car err)
                          (cons (concat (cadr err) "\nerror: could not even attempt to merge '"
                                        (string-remove-prefix "refs/rewritten/" (cdr other)) "'")
                                (cddr err)))))
    ;; git's recursive strategy leaves no AUTO_MERGE.
    (when recursive
      (ngit-seq-remove repo "AUTO_MERGE"))
    (if (or (plist-get result :conflicted) (plist-get result :conflicts))
        (progn
          (ngit--flush)
          (ngit-rerere repo (plist-get opts :rerere))
          1)
      ;; As git: commit the merge first, then amend it in the editor.
      (let ((status (ngit-rebase-merges--commit
                     repo (or ngit-rebase-reflog-prefix (ngit-rebase-action))
                     (list "-q" "-n" "--no-edit"
                           ;; git ends the line of a signed-off message, and
                           ;; otherwise commits the todo line without a newline.
                           (if (ngit-rebase-value repo "signoff")
                               "--cleanup=whitespace" "--cleanup=verbatim")
                           "--allow-empty-message"
                           "-F" (ngit--merge-file repo "MERGE_MSG")))))
        (if (and (= status 0) (equal flag "-c"))
            (let* ((made (ngit-resolve-ref repo "HEAD"))
                   (action (or ngit-rebase-reflog-prefix (ngit-rebase-action)))
                   (amended (ngit-rebase-merges--commit
                             repo action '("--amend" "--allow-empty" "-e"))))
              ;; git logs an amend which left the commit as it was.
              (when (and (= amended 0) (equal made (ngit-resolve-ref repo "HEAD")))
                (let ((ident (ngit-ident repo "COMMITTER"))
                      (text (concat action ": " (ngit--subject
                                                 (ngit--c-message
                                                  (ngit-seq-commit-object repo made))))))
                  (dolist (ref (ngit-ref-chain repo "HEAD"))
                    (ngit--append-reflog repo ref made made ident text))))
              amended)
          status)))))

(defun ngit-rebase-merges--external (repo flag ids strategy xopts)
  "Merge IDS as `git merge' does, for an octopus or a named STRATEGY."
  (require 'ngit-merge)
  (let ((args (append (list "-s" (or strategy "octopus"))
                      (mapcan (lambda (option) (list "-X" option)) xopts)
                      (list (if (equal flag "-c") "--edit" "--no-edit")
                            "--no-ff" "--no-log" "--no-stat"
                            "-F" (ngit--merge-file repo "MERGE_MSG"))
                      ids)))
    (ngit--flush)
    (aset repo 4 nil)
    ;; git runs a new process: what it sets does not outlast it.
    (let ((saved (getenv "GIT_REFLOG_ACTION")))
      (unwind-protect
          (condition-case err
              (let ((code (progn (require 'ngit-merge-octopus)
                                 (let ((ngit-merge-octopus-one-head t))
                                   (ngit-rebase-merges--with-author
                                    repo (lambda () (ngit-cmd-merge repo args)))))))
                (ngit--flush)
                ;; git's merge leaves no message when nothing was to be done.
                (when (member code '(nil 0))
                  (ngit-seq-remove repo "MERGE_MSG"))
                (if (integerp code) code 0))
            (ngit-fatal
             (unless (equal (cadr err) "")
               (ngit-native-write-stderr (concat (cadr err) "\n")))
             1))
        (require 'ngit-hook)
        (ngit-hook-setenv "GIT_REFLOG_ACTION" saved)))))

(defun ngit-rebase-merges-step (repo command rest opts no-ff)
  "Run the todo command `label', `reset' or `merge'; return its status."
  (cond ((equal command "label") (ngit-rebase-merges--label-command repo rest))
        ((equal command "reset") (ngit-rebase-merges--reset repo rest))
        (t (ngit-rebase-merges--merge repo rest opts no-ff))))

(defun ngit-rebase-merges-continue (repo)
  "Commit the merge a stop left unfinished."
  (let ((message (ngit--merge-file repo "rebase-merge/message")))
    (when (/= (ngit-rebase-merges--commit
               repo (concat (ngit-rebase-action) " (continue)")
               (append '("-e" "--allow-empty")
                       (when (file-exists-p message) (list "-F" message))))
              0)
      (ngit--die-with 1 "error: could not commit staged changes."))))

(defun ngit-rebase-merges-cleanup (repo)
  "Delete the labels of the rebase."
  (require 'ngit-branch)
  (dolist (ref (split-string (or (ngit-seq-read repo "rebase-merge/refs-to-delete") "") "\n" t))
    (when (ngit-resolve-ref repo ref)
      (ngit--delete-ref repo ref))))

(provide 'ngit-rebase-merges)
;;; ngit-rebase-merges.el ends here
