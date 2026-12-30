;;; ngit-merge-octopus.el --- Merges with several heads -*- lexical-binding: t; -*-

;;; Commentary:

;; What `git merge' does with more than one head: head reduction, the merge
;; message for several names and the `octopus' strategy.  git's strategy
;; works on the index one head at a time and merge.c puts everything back
;; when it gives up, so this computes the whole result in memory and touches
;; the index and the work tree once, after every check has passed.

;;; Code:

(require 'ngit-merge)
(require 'ngit-read-tree)
(require 'seq)

(declare-function ngit-sparse-leave "ngit-sparse" (paths))

(defvar ngit-octopus--written nil
  "Paths whose content the script merged and wrote to the work tree.
In a sparse checkout git leaves them there whatever the patterns say.")

(defvar ngit-octopus-standalone nil
  "Whether the octopus helper was invoked directly.")

(defvar ngit--invocation-directory)

(defun ngit-octopus--require-toplevel (repo)
  (let ((top (ngit-repo-toplevel repo))
        (invocation (or ngit--invocation-directory default-directory)))
    (when (and top
               (not (equal (file-name-as-directory (file-truename top))
                           (file-name-as-directory (file-truename invocation)))))
      (ngit-native-write-stderr
       "You need to run this command from the toplevel of the working tree.\n")
      (ngit--die-with 1 ""))))

(defvar ngit-octopus-resolve-helper nil
  "Non-nil when running the standalone merge-resolve strategy helper.")
(defvar ngit-octopus-conflict-texts nil
  "Conflict marker data deferred until its work-tree path is written.")
(defvar ngit-octopus-raw-checkout nil
  "Per-path stored object ID and raw bytes from one-file content merges.")

(declare-function ngit--in-merge-bases "ngit-branch" (repo commit reference))
(declare-function ngit-merge-base--octopus "ngit-merge-base" (repo commits))

(defun ngit-octopus-reduce (repo head heads)
  "Drop duplicate and contained members of HEADS, a list of [NAME HEX].
Return (KEPT . SUBSUMED); SUBSUMED says that HEAD itself is contained."
  (require 'ngit-branch)
  (let ((seen (make-hash-table :test 'equal)) unique kept)
    (dolist (h heads)
      (unless (gethash (aref h 1) seen)
        (puthash (aref h 1) t seen)
        (push h unique)))
    (setq unique (nreverse unique))
    (let* ((contains (lambda (tip hex)
                       (and (not (equal tip hex))
                            (ngit--in-merge-bases repo (ngit-commit hex) (ngit-commit tip)))))
           (all (append (and head (list head)) (mapcar (lambda (h) (aref h 1)) unique))))
      (dolist (h unique)
        (let ((hex (aref h 1)))
          (unless (or (equal hex head)
                      (seq-some (lambda (tip) (funcall contains tip hex)) all))
            (push h kept))))
      (cons (nreverse kept)
            (and head (seq-some (lambda (h) (funcall contains (aref h 1) head)) unique) t)))))

;;;; The message (fmt-merge-msg.c)

(defun ngit-octopus--describe (repo name)
  "The FETCH_HEAD-like description of the merge argument NAME."
  (let ((shown (ngit-refname-text name)) (ref (or (car (ngit-dwim-ref repo name)) ""))
        (early (ngit--merge-early-part repo name)))
    (cond ((string-prefix-p "refs/heads/" ref) (concat "branch '" shown "' of ."))
          ((string-prefix-p "refs/tags/" ref) (concat "tag '" shown "' of ."))
          ((string-prefix-p "refs/remotes/" ref)
           (concat "remote-tracking branch '" shown "' of ."))
          (early (concat "branch '" (ngit-refname-text (car early)) "'" (cdr early) " of ."))
          ((eq (ngit--object-type repo (ngit--merge-name-hex repo name)) 'tag)
           (concat "tag '" shown "'"))
          (t (concat "commit '" shown "'")))))

(defun ngit-octopus--parse (description)
  "Return [SOURCE KIND WHAT ORIGIN] for a FETCH_HEAD DESCRIPTION."
  (let* ((of (string-search " of " description))
         (what (substring description 0 of))
         (source (if of (substring description (+ of 4)) description))
         (kind (and of (cond ((string-prefix-p "branch " what) 'branch)
                             ((string-prefix-p "remote-tracking branch " what) 'remote)
                             ((string-prefix-p "tag " what) 'tag)
                             (t 'commit))))
         (quoted (pcase kind
                   ('branch (substring what 7))
                   ('remote (substring what 23))
                   (_ what)))
         (origin (cond ((not of) description)
                       ((and (not (equal source ".")) (not (equal source quoted)))
                        (concat quoted " of " source))
                       (t quoted))))
    (when (string-match "\\`'\\(.*\\)'\\'" origin) (setq origin (match-string 1 origin)))
    (vector source kind
            (pcase kind
              ('branch (substring what 7))
              ('remote (substring what 23))
              ('tag (substring what 4))
              (_ what))
            origin)))

(defun ngit-octopus--list (singular plural names)
  "Format NAMES the way fmt-merge-msg joins them."
  (if (cdr names)
      (concat plural " " (mapconcat #'identity (butlast names) ", ") " and " (car (last names)))
    (concat singular " " (car names))))

(defun ngit-octopus--title (repo parsed into-name)
  "The subject line for PARSED descriptions, merged into the current branch."
  (let (sources parts)
    (dolist (p parsed)
      (unless (member (aref p 0) sources) (push (aref p 0) sources)))
    (dolist (source (nreverse sources))
      (let ((here (seq-filter (lambda (p) (equal (aref p 0) source)) parsed))
            items)
        (if (seq-some (lambda (p) (null (aref p 1))) here)
            (push source items)
          (dolist (kind '((branch "branch" "branches")
                          (remote "remote-tracking branch" "remote-tracking branches")
                          (tag "tag" "tags")
                          (commit nil nil)))
            (let ((names (mapcar (lambda (p) (aref p 2))
                                 (seq-filter (lambda (p) (eq (aref p 1) (car kind))) here))))
              (when names
                (push (if (cadr kind)
                          (ngit-octopus--list (cadr kind) (nth 2 kind) names)
                        (mapconcat #'identity names ", "))
                      items))))
          (setq items (list (concat (mapconcat #'identity (nreverse items) ", ")
                                    (if (equal source ".") "" (concat " of " source))))))
        (push (car items) parts)))
    ;; ngit--merge-title already knows which branch names are not mentioned.
    (let* ((probe (ngit--merge-title repo "HEAD" into-name))
           (into (or into-name
                     (and (string-match " into \\([^ \n]+\\)\n\\'" probe)
                          (match-string 1 probe)))))
      (concat "Merge " (mapconcat #'identity (nreverse parts) "; ")
              (if into (concat " into " into) "") "\n"))))

(defun ngit-octopus--tag-bodies (repo names parsed tag-comments)
  "The messages of the tag objects among NAMES, for the message of the merge.
PARSED are their descriptions.  From the second tag on, each message has
the name of its tag above it in a comment."
  (let ((comment (or (ngit-config-get repo "core.commentString")
                     (ngit-config-get repo "core.commentChar")))
        (bodies nil))
    (when (member comment '(nil "auto")) (setq comment "#"))
    (cl-loop
     for name in names for p in parsed do
     (let* ((hex (ngit--merge-name-hex repo name))
            (object (and hex (ngit-read-object repo (ngit-unhex hex)))))
       (when (eq (car object) 'tag)
         (let* ((data (cdr object)) (start (string-search "\n\n" data))
                (body (if start (substring data (+ start 2)) ""))
                (signed (string-match "^-----BEGIN \\(PGP\\|SSH\\|SIGNED\\) " body)))
           (when signed
             (setq body (substring body 0 signed))
             (when tag-comments
               (let ((signature-comment (ngit--merge-tag-comment repo data comment)))
                 (when signature-comment
                   (setq body (concat (string-remove-suffix "\n" body) signature-comment))))))
           (unless (or (equal body "") (string-suffix-p "\n" body)) (setq body (concat body "\n")))
           (push (cons (concat comment " " (ngit-refname-bytes (aref p 3)) "\n") body) bodies)))))
    (setq bodies (nreverse bodies))
    (cond ((null bodies) "")
          ((null (cdr bodies)) (if (equal (cdar bodies) "") "" (concat "\n" (cdar bodies))))
          (t (concat "\n" (mapconcat (lambda (b) (concat "\n" (car b) (cdr b))) bodies ""))))))

(defvar ngit-merge--credit)
(declare-function ngit-merge--credit-lines "ngit-merge" (repo incoming))
(declare-function ngit-merge--branch-description "ngit-merge" (repo branch))

(defun ngit-octopus-message (repo descriptions head remotes messages log-count cleanup edit into-name names &optional tag-comments)
  "Like `ngit--merge-message' for the REMOTES named by DESCRIPTIONS.
NAMES are what they were called, for the messages of tags."
  (let* ((parsed (mapcar #'ngit-octopus--parse descriptions))
         (msg (if messages
                  (let ((raw (mapconcat #'identity messages "\n\n")))
                    (if (or edit (equal cleanup "verbatim")) raw (ngit-stripspace raw)))
                (ngit-octopus--title repo parsed into-name))))
    (when (or (not messages) (> log-count 0))
      (let ((bodies (ngit-octopus--tag-bodies repo names parsed tag-comments)))
        (unless (equal bodies "")
          ;; A message given with -m has no line end of its own yet.
          (when messages (setq msg (string-remove-suffix "\n" msg)))
          (setq msg (concat (ngit-refname-text msg) (ngit-refname-text bodies))))))
    (when (> log-count 0)
      (cl-loop
       for p in parsed for remote in remotes do
       (let ((commits (seq-remove (lambda (c) (cdr (ngit--c-parents c)))
                                  (ngit--merge-incoming repo head remote)))
             (i 0))
         (setq msg (concat msg
                           (if ngit-merge--credit
                               (ngit-merge--credit-lines repo (ngit--merge-incoming repo head remote))
                             "")
                           "\n* " (ngit-refname-text (aref p 3)) ":"
                           (if (> (length commits) log-count)
                               (format " (%d commits)" (length commits)) "") "\n"
                           (ngit-merge--branch-description
                            repo (and (eq (aref p 1) 'branch)
                                      (equal (aref p 0) ".")
                                      (aref p 3)))))
         (dolist (c commits)
           (when (< i log-count)
             (setq msg (concat msg "  " (ngit-refname-text
                                (ngit--subject (ngit-i18n-raw-message repo (ngit--c-hex c)))) "\n")))
           (setq i (1+ i)))
         (when (> i log-count) (setq msg (concat msg "  ...\n"))))))
    (when (and (or edit (equal cleanup "verbatim"))
               (or (not messages) (> log-count 0)) (string-suffix-p "\n" msg))
      (setq msg (substring msg 0 -1)))
    (if (multibyte-string-p msg) (encode-coding-string msg 'utf-8) msg)))

;;;; The command

(defun ngit-octopus-heads (repo head names strategy)
  "Resolve and reduce NAMES into (HEADS SUBSUMED TITLED).
HEADS are [NAME COMMIT DESC OBJECT] and TITLED those the message names.
STRATEGY is the one asked for, or nil."
  (let (heads)
    (if (and (equal names '("FETCH_HEAD")) (ngit--merge-fetch-heads repo))
        (dolist (item (ngit--merge-fetch-heads repo))
          (let ((resolved (ngit-merge--resolve-parent repo (car item) t)))
            (push (vector (car item) (car resolved) (cdr item) (cdr resolved)) heads)))
      (dolist (name names)
        (let ((resolved (ngit-merge--resolve-parent repo name t)))
          (push (vector name (car resolved) (ngit-octopus--describe repo name) (cdr resolved))
                heads))))
    (setq heads (nreverse heads))
    (unless head
      (if (cdr heads)
          (ngit--die "fatal: Can merge only exactly one commit into empty head")
        (ngit--die "ngit: merge -s into an unborn branch is not supported")))
    (let ((reduced (ngit-octopus-reduce repo head heads)))
      (list (car reduced) (cdr reduced)
            (if (equal names '("FETCH_HEAD"))
                (ngit-octopus--mentioned repo head heads)
              (car reduced))))))

(defun ngit-octopus--mentioned (repo head heads)
  "The FETCH_HEAD entries of HEADS that the message of the merge names.
fmt-merge-msg leaves out those another one or HEAD contains, but not HEAD."
  (let ((parents (ngit-octopus-commit-parents
                  repo (cons head (mapcar (lambda (h) (aref h 1)) heads)))))
    (seq-filter (lambda (h) (member (aref h 1) parents)) heads)))

(defun ngit-octopus-action (reduced)
  "The reflog action for the heads of REDUCED: git names only those kept."
  (concat "merge " (mapconcat (lambda (h) (aref h 0)) (car reduced) " ")))

(defun ngit-octopus-commit-parents (repo parents)
  "Drop from PARENTS those another one contains, as `commit' does for a merge."
  (mapcar (lambda (h) (aref h 1))
          (car (ngit-octopus-reduce
                repo nil (mapcar (lambda (p) (vector nil p)) parents)))))

(defvar ngit-merge-octopus-one-head)
(declare-function ngit-seq-strategy-exec "ngit-sequencer-strategy"
                  (repo program options bases head others))
(defvar ngit-octopus--rewind-paths nil)

(defun ngit-octopus--rewind (repo tree snapshot)
  "Return the worktree to TREE before trying the next strategy."
  (if snapshot
      (ngit-worktree-replay-merge-stash repo tree snapshot)
    (require 'ngit-reset)
    (ngit--reset-hard repo tree "HEAD" ngit-octopus--rewind-paths)))

(defun ngit-octopus--strategies (repo head remotes names ours strategies staged snapshot
                                     &optional first-announced)
  "Try STRATEGIES, restoring SNAPSHOT between failed attempts.
Return the chosen strategy and its result, or nil when none can merge."
  (let ((multiple (cdr strategies)) winner)
    (while (and strategies (not winner))
      (let* ((strategy (pop strategies))
             (ngit-octopus--rewind-paths (and strategies (not snapshot) (make-hash-table :test 'equal)))
             (result
              (progn
                (when (and multiple (not first-announced))
                  (ngit--emit "Trying merge strategy " strategy "...\n"))
                (setq first-announced nil)
                (pcase strategy
                  ("ours" (unless staged (cons 0 (list :tree ours))))
                  ("octopus"
                   (when (cdr remotes)
                     (let ((ngit-octopus--written nil))
                       (ngit-octopus-merge repo head remotes names nil
                                           (and (not staged) (member "ours" strategies))))))
                  ("resolve" nil)
                  (_
                   (ngit-native-write-stderr
                    "error: Not handling anything other than two heads merge.\n")
                   nil)))))
        (when (and result (or (= (car result) 0)
                              (and (= (car result) 1) (cdr result))))
          (setq winner (cons strategy result)))
        (when (and (not winner) strategies)
          (ngit--emit "Rewinding the tree to pristine...\n")
          (when (and staged (not snapshot))
            (ngit-update-head repo head head (ngit-ident repo "COMMITTER")
                              (concat (getenv "GIT_REFLOG_ACTION") ": updating HEAD")))
          (ngit-octopus--rewind repo ours snapshot))))
    winner))

(defun ngit-octopus-command (repo head reduced options)
  "Merge the heads of REDUCED, from `ngit-octopus-heads', into HEAD.
OPTIONS is the plist of the choices `ngit-cmd-merge' parsed."
  (require 'ngit-merge-base)
  (let* ((heads (car reduced))
         (remotes (mapcar (lambda (h) (aref h 1)) heads))
         (ff (plist-get options :ff))
         (quiet (plist-get options :quiet))
         (squash (plist-get options :squash))
         (strategy (or (plist-get options :strategy) "octopus"))
         (external (plist-get options :external))
         (action (plist-get options :action))
         (ours (ngit--switch-tree repo head)))
    (ngit-hook-setenv "GIT_REFLOG_ACTION" action)
    (ngit--merge-orig-head repo head)
    (cond
     ((not heads)
      (unless quiet
        (ngit--emit (if squash "Already up to date. (nothing to squash)\n" "Already up to date.\n")))
      (ngit--merge-nothing-to-do repo)
      0)
     ((and (not (plist-get options :unrelated))
           (not (ngit-merge-base--octopus repo (mapcar #'ngit-commit (cons head remotes)))))
      (ngit--die "fatal: refusing to merge unrelated histories"))
     ((and (not (cdr heads)) (not (eq ff 'no)) (nth 1 reduced)
           ;; ours never fast-forwards on its own.
           (not (equal strategy "ours")))
      (unless quiet
        (ngit--emit "Updating " (ngit-abbrev repo head) ".." (ngit-abbrev repo (car remotes)) "\n"))
      (ngit--merge-autostash repo)
      (ngit--merge-fast-forward repo head (car remotes) ours (ngit--switch-tree repo (car remotes))
                                action (plist-get options :messages) squash quiet
                                (plist-get options :stat))
      0)
     ((eq ff 'only)
      (ngit--die (concat
                  (if (ngit-config-bool repo "advice.diverging" t)
                      "hint: Diverging branches can't be fast-forwarded, you need to either:\nhint:\nhint: \tgit merge --no-ff\nhint:\nhint: or:\nhint:\nhint: \tgit rebase\nhint:\nhint: Disable this message with \"git config advice.diverging false\"\n" "")
                  "fatal: Not possible to fast-forward, aborting.")))
     (t
      (when (and (not (cdr heads)) (cdr (plist-get options :strategies)))
        (ngit--emit "Trying merge strategy " strategy "...\n"))
      (ngit-ident repo "COMMITTER")
      (unless (plist-get options :no-commit) (ngit-ident repo "AUTHOR"))
      (when (and (not external) (not (cdr heads)) (not (member strategy '("octopus" "ours"))))
        (unless (equal strategy "resolve")
          (ngit-native-write-stderr "error: Not handling anything other than two heads merge.\n"))
        (ngit--die-with 2 "Merge with strategy %s failed." strategy))
      (ngit--merge-autostash repo)
      (let* ((message (ngit-octopus-message
                      repo (mapcar (lambda (h) (aref h 2)) (nth 2 reduced)) head
                      (mapcar (lambda (h) (aref h 1)) (nth 2 reduced))
                      (plist-get options :messages) (plist-get options :log-count)
                      (plist-get options :cleanup) (plist-get options :edit)
                      (plist-get options :into-name)
                      (mapcar (lambda (h) (aref h 0)) (nth 2 reduced)) t))
            tree conflicts failed
            ;; git saves the local changes before any strategy and puts
            ;; them back through reset and stash apply when it gives up.
            (staged (ngit-diff-tree-index repo ours))
            (snapshot (ngit--merge-save-state repo head ours staged)))
        (cond
         (external
          (let* ((bases (mapcar (lambda (commit) (ngit--c-hex commit))
                                (ngit-merge-bases repo (ngit-commit head)
                                                  (mapcar #'ngit-commit remotes))))
                 (status (ngit-seq-strategy-exec repo external (plist-get options :xopts)
                                                bases "HEAD" remotes)))
            (cond
             ((= status 0)
              (setq tree (ngit-ct-update repo (ngit-ct-new) (ngit-index-entries repo))))
             ((= status 1)
              (setq failed t
                    conflicts (delete-dups
                               (mapcar (lambda (entry) (aref entry 0))
                                       (seq-filter (lambda (entry) (> (aref entry 3) 0))
                                                   (ngit-index-entries repo))))))
             (t
              (when snapshot (ngit-worktree-replay-merge-stash repo ours snapshot))
              (unless snapshot (ngit-octopus--leave-written repo ours))
              (ngit--die-with 2 "Merge with strategy %s failed." strategy)))))
         ((or (cdr heads)
              (and staged (equal strategy "ours") (cdr (plist-get options :strategies))))
          (let* ((strategies (or (plist-get options :strategies) (list strategy)))
                 (attempt (ngit-octopus--strategies
                           repo head remotes
                           (mapcar (lambda (h) (ngit-refname-text (aref h 0))) heads)
                           ours strategies staged snapshot (not (cdr heads)))))
            (unless attempt
              (when snapshot (ngit-worktree-replay-merge-stash repo ours snapshot))
              (if (cdr strategies)
                  (ngit--die-with 2 "No merge strategy handled the merge.")
                (ngit--die-with 2 "Merge with strategy %s failed." strategy)))
            (setq strategy (car attempt)
                  failed (= (cadr attempt) 1)
                  tree (plist-get (cddr attempt) :tree)
                  conflicts (plist-get (cddr attempt) :conflicts))
            (when (and snapshot (equal strategy "ours") (not (equal (car strategies) "ours")))
              (ngit-ref-write repo "AUTO_MERGE" (ngit-hex (ngit--switch-tree repo snapshot))))))
         ((equal strategy "ours")
          (when staged
            (when snapshot (ngit-worktree-replay-merge-stash repo ours snapshot))
            (ngit--die-with 2 "Merge with strategy ours failed."))
          (setq tree ours))
         (t
          (let ((result nil) (captured-output nil) (captured-error nil)
                (fallback-used nil)
                (write-error (symbol-function 'ngit-native-write-stderr)))
            ;; A failed strategy is silent when Git proceeds to the next one.
            (let ((ngit--out nil))
              (unwind-protect
                  (progn
                    (fset 'ngit-native-write-stderr
                          (lambda (&rest strings)
                            (push (apply #'concat strings) captured-error)))
                    (setq result
                          (ngit-octopus-merge
                           repo head remotes
                           (mapcar (lambda (h) (ngit-refname-text (aref h 0))) heads))
                          captured-output ngit--out))
                (fset 'ngit-native-write-stderr write-error)))
            (when (= (car result) 2)
              (when snapshot (ngit-worktree-replay-merge-stash repo ours snapshot))
              ;; Putting saved changes back takes them out again.
              (unless snapshot (ngit-octopus--leave-written repo ours))
              (ngit--die-with 2 "Merge with strategy %s failed." strategy))
            (setq tree (plist-get (cdr result) :tree)
                  conflicts (plist-get (cdr result) :conflicts)
                  failed (or (= (car result) 1)
                             (and (equal strategy "octopus")
                                  (not (cdr heads))
                                  (cdr (plist-get options :strategies)))))
            ;; Git tries the next strategy when the octopus strategy cannot
            ;; merge its heads.  The ours strategy's result is the current
            ;; tree, but it still records all selected heads as parents.
            (when (and failed (equal strategy "octopus")
                       (equal (cadr (plist-get options :strategies)) "ours"))
              (setq fallback-used t)
              (ngit--emit "Rewinding the tree to pristine...\n")
              (ngit--emit "Trying merge strategy ours...\n")
              (ngit-octopus--rewind repo ours snapshot)
              (when snapshot
                (ngit-ref-write repo "AUTO_MERGE" (ngit-hex (ngit--switch-tree repo snapshot))))
              (setq strategy "ours" tree (ngit-unhex (ngit-hex ours))
                    conflicts nil failed nil))
            (unless fallback-used
              (setq ngit--out (append captured-output ngit--out))
              (dolist (line (nreverse captured-error))
                (funcall write-error line))))))
        (let* ((ngit-merge--drop-head (and (nth 1 reduced) (not (eq ff 'no))))
               (objects (mapcar (lambda (h) (aref h 3)) heads))
               (tags (seq-remove (lambda (oid) (member oid remotes)) objects)))
          (ngit--merge-conclude
           repo head remotes tree conflicts failed
           (if (and failed ngit-merge-octopus-one-head) (concat message "\n") message)
           ours
           (append (list :strategy strategy :no-ff (eq ff 'no)
                         :merge-objects objects :tag-objects tags)
                   options))))))))

;;;; The strategy (git-merge-octopus and git-merge-one-file)

(defun ngit-octopus--table (entries)
  "Index ENTRIES by path, marking their leading directories."
  (let ((table (make-hash-table :test 'equal)))
    (mapc (lambda (e)
            (puthash (aref e 0) e table)
            (ngit-read-tree--ancestors
             (aref e 0) (lambda (dir) (unless (gethash dir table) (puthash dir 'directory table)))))
          entries)
    table))

(defun ngit-octopus--paths (tables)
  "All file paths of TABLES in index order."
  (let ((seen (make-hash-table :test 'equal)) paths)
    (dolist (table tables)
      (maphash (lambda (path e)
                 (when (and (vectorp e) (not (gethash path seen)))
                   (puthash path t seen)
                   (push path paths)))
               table))
    (sort paths #'string<)))

(defun ngit-octopus--read-three (current bases theirs trivial)
  "Run `read-tree -m --aggressive BASES CURRENT THEIRS' on tables.
Return (MERGED . UNMERGED): the stage-zero table and (PATH . STAGES) items."
  (let ((merged (make-hash-table :test 'equal)) unmerged kept)
    (dolist (path (ngit-octopus--paths (append (list current theirs) bases)))
      (let* ((h (ngit-read-tree--side current path))
             (r (ngit-read-tree--side theirs path))
             (result (ngit-read-tree--three
                      path nil (mapcar (lambda (base) (ngit-read-tree--side base path)) bases)
                      h r (not trivial))))
        (cond ((vectorp result) (push result kept))
              (result
               (when (and (not trivial) (or (eq h 'directory) (eq r 'directory)))
                 (ngit--die "ngit: octopus merge with a file/directory conflict at '%s' is not supported" path))
               (push (cons path result) unmerged)))))
    (dolist (e kept) (puthash (aref e 0) e merged))
    (cons merged (nreverse unmerged))))

(defun ngit-octopus--temp-name ()
  "A name like the one `git unpack-file' gives conflict labels."
  (let ((chars "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789"))
    (concat ".merge_file_"
            (apply #'string (mapcar (lambda (_) (aref chars (random 62))) '(1 2 3 4 5 6))))))

(defun ngit-octopus--error (format &rest args)
  (ngit-native-write-stderr (concat "ERROR: " (apply #'format format args) "\n")))

(defun ngit-octopus--blob-entry (path mode bin)
  (ngit--switch-entry path mode bin nil))

(defun ngit-octopus--one-file (repo path stages)
  "Resolve the unmerged PATH like git-merge-one-file.
Return (OK ENTRY UNTOUCHED): ENTRY is the stage-zero result if OK, else
what the work tree has, or nil to leave it without the path.  UNTOUCHED
says that the script fails without writing the file."
  (let* ((side (lambda (n) (seq-find (lambda (e) (= (aref e 3) n)) stages)))
         (base (funcall side 1)) (ours (funcall side 2)) (theirs (funcall side 3))
         (hex (lambda (e) (if e (ngit-hex (aref e 1)) "")))
         (keep (and ours (ngit-octopus--blob-entry path (aref ours 2) (aref ours 1)))))
    (cond
     ((and base (or (and ours (not theirs) (equal (aref ours 1) (aref base 1)))
                    (and theirs (not ours) (equal (aref theirs 1) (aref base 1)))))
      (ngit-octopus--error "File %s deleted on one branch but had its" path)
      (ngit-octopus--error "permissions changed on the other.")
      (list nil keep t))
     ((and ours theirs (not base) (equal (aref ours 1) (aref theirs 1)))
      (ngit-octopus--error "File %s added identically in both branches," path)
      (ngit-octopus--error "but permissions conflict %o->%o." (aref ours 2) (aref theirs 2))
      (list nil keep t))
     ((and ours theirs)
      (ngit-octopus--content repo path base ours theirs))
     (t
      (ngit-octopus--error "%s: Not handling case %s -> %s -> %s" path
                           (funcall hex base) (funcall hex ours) (funcall hex theirs))
      (list nil keep t)))))

(defun ngit-octopus--content (repo path base ours theirs)
  "The modified-on-both-sides case of `ngit-octopus--one-file'."
  (let* ((om (aref ours 2)) (tm (aref theirs 2))
         (keep (ngit-octopus--blob-entry path om (aref ours 1))))
    (cond
     ((or (= om #o120000) (= tm #o120000))
      (ngit-octopus--error "%s: Not merging symbolic link changes." path)
      (list nil keep t))
     ((or (= om #o160000) (= tm #o160000))
      (ngit-octopus--error "%s: Not merging conflicting submodule changes." path)
      (list nil keep t))
     (t
      (if base
          (ngit--emit "Auto-merging " path "\n")
        (ngit--emit "Added " path " in both, but differently.\n"))
      (let* ((empty ngit-hash-empty-blob)
             (missing-empty (and (not base) (not (ngit-object-exists-p repo (ngit-unhex empty)))))
             (content (lambda (e) (cdr (ngit-read-object repo (aref e 1)))))
             (ret 1) text (message nil))
        (if missing-empty
            ;; git asks for the empty blob without writing it first.
            (ngit-native-write-stderr
             (concat "fatal: unable to read blob object " empty
                     "\nerror: Could not stat : No such file or directory\n"))
          (require 'ngit-merge-file)
          (let ((ours-data (funcall content ours))
                (theirs-data (funcall content theirs))
                (base-data (if base (funcall content base) ""))
                (our-name (ngit-octopus--temp-name))
                (their-name (ngit-octopus--temp-name)))
            (if (seq-some #'ngit-merge--binary (list ours-data base-data theirs-data))
                (ngit-native-write-stderr
                 (format "error: Cannot merge binary files: %s\n" our-name))
              (let ((merged (ngit-merge-file
                             base-data ours-data theirs-data
                             :labels (list (ngit-octopus--temp-name) our-name their-name)
                             ;; merge-file takes the labels as base, ours, theirs.
                             :style (let ((style (ngit-config-get repo "merge.conflictstyle")))
                                      (and style (intern style))))))
                (setq text (car merged) ret (cdr merged))))))
        (when (or (/= ret 0) (not base)) (setq message "content conflict" ret 1))
        (unless (= om tm)
          (setq message (concat (if message (concat message ", ") "")
                                (format "permissions conflict: %o->%o,%o"
                                        (if base (aref base 2) 0) om tm))
                ret 1))
        (let ((entry (if text
                         (if (/= ret 0)
                             (progn
                               (push (list path om text) ngit-octopus-conflict-texts)
                               nil)
                           (let ((oid (ngit-write-object
                                       repo "blob" (ngit-convert-to-git repo path text 'write))))
                             (when ngit-octopus-raw-checkout
                               (puthash path (cons oid text) ngit-octopus-raw-checkout))
                             (ngit-octopus--blob-entry path om oid)))
                       keep)))
          (if (= ret 0)
              (list t entry nil text)
            (ngit-octopus--error "%s in %s" message path)
            (list nil entry (not missing-empty) text))))))))

(defun ngit-octopus--check (repo index original table unmerged &optional failure-status)
  "Refuse like `read-tree -u' when TABLE or UNMERGED would lose a local file."
  (let (changed added)
    (maphash (lambda (path e)
               (when (vectorp e)
                 (let ((now (gethash path table)))
                   (unless (ngit-read-tree--same e (and (vectorp now) now))
                     (push e changed)))))
             original)
    (dolist (path (ngit-octopus--paths (list table)))
      (unless (vectorp (gethash path original))
        (push (gethash path table) added)))
    (dolist (u unmerged)
      (unless (vectorp (gethash (car u) original)) (push (car (cdr u)) added)))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dolist (e (sort changed (lambda (a b) (string< (aref a 0) (aref b 0)))))
      (let ((old (ngit-index-lookup (aref index 0) (aref e 0))))
        (when (and old
                   (not (if ngit-octopus-standalone
                            (ngit--reset-uptodate-p repo index old)
                          (ngit--switch-worktree-clean-p repo index old))))
          (ngit-native-write-stderr
           (format "error: Entry '%s' not uptodate. Cannot merge.\n" (aref e 0)))
          (throw 'ngit-octopus (or failure-status 2)))))
    (when added
      (let ((loose (ngit-merge--untracked-targets repo added (aref index 0))))
        (when loose
          (ngit-native-write-stderr
           (format "error: Untracked working tree file '%s' would be overwritten by merge.\n"
                   (car (sort loose #'string<))))
          (throw 'ngit-octopus (or failure-status 2)))))))

(defun ngit-octopus--index (table unmerged)
  "Return (ENTRIES . CLEAN): sorted index entries for TABLE and UNMERGED."
  (let (entries)
    (maphash (lambda (_ e) (when (vectorp e) (push e entries))) table)
    (dolist (u unmerged) (setq entries (append (cdr u) entries)))
    (vconcat (sort entries #'ngit--entry-less))))

(defvar ngit-octopus--last-step nil
  "Standalone octopus checkout state after its last completed read-tree.")

(defun ngit-octopus--run (repo head remotes names base-trees &optional resolve-trees trivial)
  "Merge REMOTES, called NAMES, into HEAD.
Return (STATUS TABLE UNMERGED IMAGE CONFLICTS); STATUS is 0, 1 for conflicts
in the last head or 2 when the strategy gives up.
BASE-TREES are the supplied ancestor trees for merge-resolve.
RESOLVE-TREES can supply the current and incoming tree for a sequencer pick.
TRIVIAL stops at the first file-level merge."
  (let* ((index (ngit-read-index repo))
         (tables (lambda (hex) (ngit-octopus--table
                                (ngit-merge-tree-entries repo (ngit--switch-tree repo hex)))))
         (original (if resolve-trees
                       (ngit-octopus--table (ngit-merge-tree-entries repo (car resolve-trees)))
                     (funcall tables head)))
         (table original) (tips (list head)) (ff t)
         (failed nil) (unmerged nil) (image nil) (conflicts nil)
         (sparse (ngit-sparse-if-enabled repo)))
    (cl-loop
     for remaining on remotes for remote = (car remaining) for name in names do
     (when failed
       (ngit--emit "Automated merge did not work.\nShould not be doing an octopus.\n")
       (throw 'ngit-octopus 2))
     (let ((common (when (and remote (not ngit-octopus-resolve-helper))
                     (mapcar (lambda (c) (ngit--c-hex c))
                             (ngit-merge-bases repo (ngit-commit remote)
                                               (mapcar #'ngit-commit tips))))))
       (cond
        ((and (not common) (not ngit-octopus-resolve-helper))
         (unless remote
           (ngit-native-write-stderr (format "fatal: Not a valid object name %s\n" name)))
         (ngit-native-write-stderr (format "Unable to find common commit with %s\n" name))
         (throw 'ngit-octopus (if ngit-octopus-standalone 'no-common-base 2)))
        ((and ff (equal common tips))
         (ngit--emit "Fast-forwarding to: " name "\n")
         (setq table (funcall tables remote) tips (list remote))
         (ngit-octopus--check repo index original table nil
                              (and ngit-octopus-standalone 128))
         (setq ngit-octopus--written nil))
        ((member (if ngit-octopus-standalone name remote) common)
         (ngit--emit "Already up to date with " name "\n"))
        (t
         (setq ff nil)
         (unless (or trivial ngit-octopus-resolve-helper)
           (ngit--emit "Trying simple merge with " name "\n"))
         (let* ((step (ngit-octopus--read-three
                       table
                       (if ngit-octopus-resolve-helper
                           (mapcar (lambda (tree)
                                     (ngit-octopus--table (ngit-merge-tree-entries repo tree)))
                                   base-trees)
                         (mapcar tables common))
                       (if resolve-trees
                           (ngit-octopus--table
                            (ngit-merge-tree-entries repo (cdr resolve-trees)))
                         (funcall tables remote))
                       trivial)))
           (setq table (car step) unmerged (cdr step))
           (when ngit-octopus-raw-checkout
             (maphash (lambda (path raw)
                        (let ((entry (gethash path table)))
                          (unless (and (vectorp entry) (equal (aref entry 1) (car raw)))
                            (remhash path ngit-octopus-raw-checkout))))
                      ngit-octopus-raw-checkout))
           (when (and trivial unmerged)
             (ngit-native-write-stderr "error: Merge requires file-level merging\n")
             (throw 'ngit-octopus 2))
           (ngit-octopus--check repo index original table unmerged)
           (when (and ngit-octopus-resolve-helper (not trivial))
             (ngit--emit "Trying simple merge.\n"))
           ;; This round's read-tree takes the files of earlier rounds out
           ;; of a sparse checkout again.
           (setq ngit-octopus--written nil)
           (when unmerged
             (ngit--emit
              (if ngit-octopus-resolve-helper
                  "Simple merge failed, trying Automatic merge.\n"
                "Simple merge did not work, trying automatic merge.\n"))
             (let (left)
               (setq image nil)
               (dolist (u unmerged)
                 (pcase-let ((`(,ok ,entry ,untouched)
                              (ngit-octopus--one-file repo (car u) (cdr u))))
                   (unless untouched (push (car u) ngit-octopus--written))
                   (if ok
                       (puthash (car u) entry table)
                     (push u left)
                     (push (car u) conflicts)
                     ;; A file the script leaves alone stays out of a
                     ;; sparse checkout.
                     (when (and entry (not (and untouched sparse
                                                (not (ngit-sparse-in-p sparse (car u))))))
                       (push entry image)))))
               (setq unmerged (nreverse left))
               (when unmerged
                 (ngit-native-write-stderr "fatal: merge program failed\n")
                 (setq failed t)))))
         ;; Later heads are merged against an accepted tree. Preserve that
         ;; object even if a later round leaves an unmerged index.
         (when (and (cdr remaining) (not failed))
           (ngit-ct-update repo (ngit-ct-new) (ngit-octopus--index table nil)))
         (setq tips (append tips (list remote))))))
     (when (and ngit-octopus-standalone (cdr remaining))
       (setq ngit-octopus--last-step
             (list (copy-hash-table ngit-octopus-raw-checkout)
                   table unmerged image (reverse conflicts)))))
    (list (if failed 1 0) table unmerged image (nreverse conflicts))))

(defun ngit-octopus--leave-written (repo tree)
  "After giving up, restore from TREE the sparse files the script had written."
  (when (and ngit-octopus--written (ngit-sparse-if-enabled repo))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dolist (path ngit-octopus--written)
      (let ((old (ngit--literal-entry repo tree path)))
        (unless (or (not old) (ngit-wt-lstat path))
          (ngit-checkout-entry repo (ngit--switch-entry path (car old) (cdr old) nil) t))))))

(defun ngit-octopus--write-conflict-texts (repo conflicts)
  (when conflicts
    (let ((top (ngit-repo-toplevel repo)))
      (ngit-wt-setup top)
      (pcase-dolist (`(,path ,mode ,text) conflicts)
        (ngit--checkout-leading-dirs repo path)
        (ngit-write-file (expand-file-name (decode-coding-string path 'utf-8) top)
                         text nil nil (ngit-native-creation-mode
                               (if (= mode #o100755) #o777 #o666)))))))

(defun ngit-octopus--report-staged (staged)
  (ngit--emit "Error: Your local changes to the following files would be overwritten by merge\n"
              (mapconcat (lambda (change) (concat "    " (ngit-quote-path (aref change 0)) "\n"))
                         staged "")))

(defun ngit-octopus-merge (repo head remotes names &optional base-trees clean-only checked-head)
  "Run the octopus strategy and install its result.
Return (STATUS . PLIST).  In porcelain, status 2 leaves the index and
worktree unchanged; the standalone helper installs its last completed step.
When CLEAN-ONLY is non-nil, leave conflicts uninstalled.
CHECKED-HEAD is the commit whose index was already checked by the caller."
  (let* ((head-tree (ngit--switch-tree repo head))
         (staged (unless (equal checked-head head) (ngit-diff-tree-index repo head-tree)))
         (ngit-octopus-raw-checkout (make-hash-table :test 'equal))
         ngit-octopus-conflict-texts ngit-octopus--last-step result)
    (cond
     (staged
      (ngit-octopus--report-staged staged)
      (cons 2 nil))
     (t
      (setq result (catch 'ngit-octopus (ngit-octopus--run repo head remotes names base-trees)))
      (when ngit-octopus--rewind-paths
        (maphash (lambda (path _) (puthash path t ngit-octopus--rewind-paths))
                 ngit-octopus-raw-checkout)
        (dolist (conflict ngit-octopus-conflict-texts)
          (puthash (car conflict) t ngit-octopus--rewind-paths)))
      (when (and ngit-octopus--last-step (memq result '(2 128 no-common-base)))
        (setq ngit-octopus-raw-checkout (car ngit-octopus--last-step)
              result (cons (if (integerp result) result 1) (cdr ngit-octopus--last-step))))
      (cond
       ((memq result '(2 128)) (cons result nil))
       ((eq result 'no-common-base) (cons 1 nil))
       ((and clean-only (= (car result) 1)) (cons 1 nil))
       (t
        (pcase-let* ((`(,status ,table ,unmerged ,image ,conflicts) result)
                     (entries (ngit-octopus--index table unmerged))
                     (merged (ngit-octopus--index table nil))
                     (worktree (vconcat (sort (append merged image nil) #'ngit--entry-less)))
                     (cache-tree (ngit-ct-new))
                     (tree (when (= status 0)
                             (ngit-ct-update repo cache-tree merged))))
          ;; git's octopus script leaves AUTO_MERGE alone.
          (when (and ngit-octopus--written (ngit-sparse-if-enabled repo))
            (ngit-sparse-leave ngit-octopus--written))
          (ngit-merge-apply repo (list :entries entries :worktree worktree :tree tree
                                       :cache-tree cache-tree
                                       :keep-auto-merge t
                                       :raw-checkout ngit-octopus-raw-checkout
                                       :conflicts (mapcar #'car unmerged))
                            head-tree)
          (ngit-octopus--write-conflict-texts repo ngit-octopus-conflict-texts)
          (cons status (list :tree tree :conflicts (mapcar #'car unmerged)
                             :failed conflicts)))))))))

(provide 'ngit-merge-octopus)

;;; ngit-merge-octopus.el ends here
