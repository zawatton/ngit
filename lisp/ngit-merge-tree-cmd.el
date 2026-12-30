;;; ngit-merge-tree-cmd.el --- Merge trees without checking out files -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-cli)
(require 'ngit-merge-tree)
(require 'ngit-rev)
(require 'ngit-xdiff)
(declare-function ngit-cli--usage-text "ngit-cli-usage")
(autoload 'ngit--parse-rename-score "ngit-diff")

(defun ngit-merge-tree-cmd--usage ()
  (require 'ngit-cli-usage)
  (ngit-native-write-stderr (ngit-cli--usage-text "merge-tree"))
  (ngit--die-with 129 ""))

(defun ngit-merge-tree-cmd--tree (repo name)
  "Resolve NAME to a binary tree for a real merge with an explicit base."
  (let* ((hex (ngit-rev-try repo name))
         (tree (and hex (ngit-rev-lookup-tree repo hex))))
    (unless tree
      (if hex (ngit--die "fatal: unable to read tree (%s)" hex)
        (ngit--die "fatal: could not parse as tree '%s'" name)))
    (ngit-unhex tree)))

(defun ngit-merge-tree-cmd--commit (repo name)
  (let* ((hex (ngit-rev-try repo name))
         (object (and hex (ngit-rev-read repo hex))))
    (while (eq (car object) 'tag)
      (setq hex (ngit-header (ngit-parse-commit (cdr object)) "object")
            object (and hex (ngit-rev-read repo hex))))
    (unless (eq (car object) 'commit)
      (when object
        (ngit-native-write-stderr
         (format "error: %s: expected commit type, but the object dereferences to %s type\n"
                 name (car object))))
      (ngit--die-with 1 "merge-tree: %s - not something we can merge" name))
    (let ((commit (ngit-commit hex)))
      (ngit-parse-commit-object repo commit)
      commit)))

(defun ngit-merge-tree-cmd--prefix-tree (repo tree prefix base-tree)
  "Return TREE prefixed below PREFIX, preserving entries shared with BASE-TREE."
  (require 'ngit-write)
  (let* ((entries (ngit-merge-tree-entries repo tree))
         (base (ngit-merge-tree-entries repo base-tree))
         (base-table (make-hash-table :test 'equal))
         (mapped-table (make-hash-table :test 'equal)) mapped (i 0))
    (while (< i (length base))
      (let* ((entry (aref base i)) (path (aref entry 0)))
        (puthash path entry base-table)
        (unless (string-prefix-p (concat prefix "/") path)
          (puthash path (ngit--switch-entry path (aref entry 2) (aref entry 1) nil)
                   mapped-table)))
      (setq i (1+ i)))
    (setq i 0)
    (while (< i (length entries))
      (let* ((entry (aref entries i))
             (path (aref entry 0))
             (base-entry (gethash path base-table)))
        (puthash (concat prefix "/" path)
                 (ngit--switch-entry (concat prefix "/" path)
                                     (aref entry 2) (aref entry 1) nil)
                 mapped-table)
        (when (and base-entry (= (aref entry 2) (aref base-entry 2))
                   (equal (aref entry 1) (aref base-entry 1)))
          (puthash path (ngit--switch-entry path (aref entry 2) (aref entry 1) nil)
                   mapped-table)))
      (setq i (1+ i)))
    (maphash (lambda (_path entry) (push entry mapped)) mapped-table)
    (setq mapped (vconcat (sort mapped #'ngit--entry-less)))
    (ngit-ct-update repo (ngit-ct-new) mapped)))

(defun ngit-merge-tree-cmd--has-subtree-p (repo tree prefix)
  (let ((entries (ngit-merge-tree-entries repo tree)) (i 0) found)
    (while (and (< i (length entries)) (not found))
      (when (string-prefix-p (concat prefix "/") (aref (aref entries i) 0))
        (setq found t))
      (setq i (1+ i)))
    found))

(defun ngit-merge-tree-cmd--auto-subtree-prefix (repo base theirs)
  "Choose the base directory whose blobs best match THEIRS at any paths."
  (let* ((base-entries (ngit-merge-tree-entries repo base))
         (their-entries (ngit-merge-tree-entries repo theirs))
         (candidates (make-hash-table :test 'equal)) best best-score)
    (dotimes (i (length base-entries))
      (let ((path (aref (aref base-entries i) 0)) (start 0))
        (while (string-match "/" path start)
          (puthash (substring path 0 (match-beginning 0)) t candidates)
          (setq start (match-end 0)))))
    (maphash
     (lambda (prefix _)
       (let ((score 0))
         (dotimes (i (length base-entries))
           (let* ((entry (aref base-entries i))
                  (path (aref entry 0)))
             (when (string-prefix-p (concat prefix "/") path)
               (dotimes (j (length their-entries))
                 (let ((other (aref their-entries j)))
                   (when (and (= (aref entry 2) (aref other 2))
                              (equal (aref entry 1) (aref other 1)))
                     (setq score (1+ score))))))))
         (when (and (> score 0)
                    (or (null best-score) (> score best-score)
                        (and (= score best-score) (< (length prefix) (length best)))) )
           (setq best prefix best-score score))))
     candidates)
    best))

(defun ngit-merge-tree-cmd--merge (repo base-name ours-name theirs-name unrelated
                                       &optional subtree-prefix)
  "Return the real merge result for the named sides."
  (let* ((ngit-merge-in-memory t)
         (ngit--attr-skip-index t)
         (ancestor (and base-name (cons (ngit-merge-tree-cmd--tree repo base-name)
                                       base-name)))
         (ours (if base-name (ngit-merge-tree-cmd--tree repo ours-name)
                 (ngit-merge-tree-cmd--commit repo ours-name)))
         (theirs (if base-name (ngit-merge-tree-cmd--tree repo theirs-name)
                   (ngit-merge-tree-cmd--commit repo theirs-name))))
    (unless base-name
      (setq ancestor (ngit-merge--base repo ours theirs 0 t)
            ours (ngit-unhex (ngit--c-tree ours))
            theirs (ngit-unhex (ngit--c-tree theirs)))
      (unless (or (car ancestor) unrelated)
        (ngit--die "fatal: refusing to merge unrelated histories")))
    (if (equal ours theirs)
        (list :tree ours)
      (let ((ngit-merge-ancestor-label (cdr ancestor)))
        (when (equal subtree-prefix "")
          (setq subtree-prefix
                (ngit-merge-tree-cmd--auto-subtree-prefix repo (car ancestor) theirs)))
        (when (and subtree-prefix
                   (ngit-merge-tree-cmd--has-subtree-p repo (car ancestor) subtree-prefix)
                   (not (ngit-merge-tree-cmd--has-subtree-p repo theirs subtree-prefix)))
          (setq theirs (ngit-merge-tree-cmd--prefix-tree
                        repo theirs subtree-prefix (car ancestor))))
        (condition-case nil
            (ngit-merge-trees repo (car ancestor) ours theirs ours-name theirs-name)
          (ngit-merge-driver-failed (ngit--die "fatal: failure to merge")))))))

(defun ngit-merge-tree-cmd--message (path message zero)
  "Emit one merge diagnostic for PATH."
  (if (not zero) (ngit--emit message "\n")
    (let* ((type (cond
                  ((string-prefix-p "Auto-merging " message) "Auto-merging")
                  ((string-prefix-p "warning: Cannot merge binary files:" message)
                   "CONFLICT (binary)")
                  ((string-match "\\`CONFLICT ([^)]+)" message)
                   (let ((text (match-string 0 message)))
                     (if (member text '("CONFLICT (content)" "CONFLICT (add/add)"))
                         "CONFLICT (contents)"
                       text)))
                  (t "Path updated"))))
      (cond
       ((and (equal type "CONFLICT (file/directory)")
             (string-match (concat "\\`CONFLICT (file/directory): directory in the way of \\(.*\\) from .*; moving it to "
                                   (regexp-quote path) " instead.\\'") message))
        (ngit--emit "2\0" path "\0" (match-string 1 message) "\0"))
       ((and (equal type "CONFLICT (rename/delete)")
             (string-match (concat "\\`CONFLICT (rename/delete): \\(.*\\) renamed to "
                                   (regexp-quote path) " in ") message))
        (ngit--emit "2\0" path "\0" (match-string 1 message) "\0"))
       ((and (equal type "CONFLICT (rename/rename)")
             (string-match (concat "\\`CONFLICT (rename/rename): " (regexp-quote path)
                                   " renamed to \\(.*\\) in .* and to \\(.*\\) in ") message))
        (ngit--emit "3\0" path "\0" (match-string 1 message) "\0" (match-string 2 message) "\0"))
       (t (ngit--emit "1\0" path "\0")))
      (ngit--emit type "\0" message "\n\0"))))

(defun ngit-merge-tree-cmd--cwd-path (repo path)
  "Spell repository-relative PATH from the current work tree directory."
  (let ((top (ngit-repo-toplevel repo)))
    (if (and top default-directory
             (not (equal (file-name-as-directory (expand-file-name top))
                         (file-name-as-directory (expand-file-name default-directory)))))
        (file-relative-name (expand-file-name path top) default-directory)
      path)))

(defun ngit-merge-tree-cmd--output (repo result zero stdin names messages)
  (let* ((conflicted (plist-get result :conflicted))
         (separator (if zero "\0" "\n")))
    (when stdin (ngit--emit (if conflicted "0\0" "1\0")))
    (ngit--emit (ngit-hex (plist-get result :tree)) separator)
    (when conflicted
      (let ((last nil))
        (cl-loop for entry across (plist-get result :entries) do
          (unless (= (aref entry 3) 0)
            (let* ((path (aref entry 0))
                   (display-path (ngit-merge-tree-cmd--cwd-path repo path))
                   (display (if zero display-path (ngit-quote-path display-path))))
              (if names
                  (unless (equal path last) (ngit--emit display separator))
                (ngit--emit (format "%06o %s %d\t" (aref entry 2)
                                    (ngit-hex (aref entry 1)) (aref entry 3))
                            display separator))
              (setq last path))))))
    (let ((show (or (eq messages 'yes) (and (not messages) conflicted))))
      (when (or stdin show) (ngit--emit separator))
      (when show
        (dolist (record (plist-get result :path-messages))
          (dolist (message (cdr record))
            (ngit-merge-tree-cmd--message (car record) message zero)))
        (when stdin (ngit--emit separator))))
    (if conflicted 1 0)))

(defun ngit-merge-tree-cmd--batch (repo names messages unrelated subtree-prefix)
  (ngit-native-map-stdin-records
   "\n"
   (lambda (line)
     (let ((case-fold-search nil))
       (unless (string-match "\\`\\(?:\\([^ ]+\\) -- \\)?\\([^ ]+\\) \\([^ ]+\\) *\\'" line)
         (ngit--die "fatal: malformed input line: '%s'." line))
       (ngit-merge-tree-cmd--output
        repo
        (ngit-merge-tree-cmd--merge repo (match-string 1 line)
                                    (match-string 2 line) (match-string 3 line) unrelated
                                    subtree-prefix)
        t t names messages))))
  0)

(defun ngit-merge-tree-cmd--legacy-tree (repo name)
  (let* ((hex (ngit-rev-try repo name))
         (tree (and hex (ngit-rev-lookup-tree repo hex))))
    (unless hex (ngit--die "fatal: unknown rev %s" name))
    (unless tree (ngit--die "fatal: unable to read tree (%s)" hex))
    (ngit-unhex tree)))

(defun ngit-merge-tree-cmd--legacy-entry (label entry)
  (when entry
    (ngit--emit (format "  %-6s %06o %s %s\n" label (aref entry 2)
                        (ngit-hex (aref entry 1)) (aref entry 0)))))

(defun ngit-merge-tree-cmd--legacy-local-file-p (record directory)
  (and directory (not (aref record 0)) (aref record 1) (not (aref record 2))))

(defun ngit-merge-tree-cmd--legacy-binary-p (repo path data)
  "Whether the legacy merge-tree display treats PATH and DATA as binary."
  (let* ((attrs (ngit-attrs repo path '("merge")))
         (attr (cdr (assoc "merge" attrs)))
         (driver (ngit-ll-merge--find (ngit-ll-merge--user-drivers repo) attr)))
    (or (eq driver 'binary) (ngit-merge--binary data))))

(defun ngit-merge-tree-cmd--legacy-path (repo base ours theirs)
  (unless (or (ngit-merge--same ours theirs)
              (ngit-merge--same base theirs))
    (let* ((path (aref (or ours theirs) 0))
           (old (ngit-merge--blob repo path ours))
           (new (ngit-merge--blob repo path theirs)))
      (cond
       ((not theirs)
        (when ours
          (ngit--emit "removed in remote\n")
          (ngit-merge-tree-cmd--legacy-entry "base" base)
          (ngit-merge-tree-cmd--legacy-entry "our" ours)))
       ((not ours)
        (ngit--emit (if base "removed in local\n" "added in remote\n"))
        (ngit-merge-tree-cmd--legacy-entry "base" base)
        (ngit-merge-tree-cmd--legacy-entry "their" theirs)
        (when base (setq new "")))
       ((ngit-merge--same base ours)
        (ngit--emit "merged\n")
        (ngit-merge-tree-cmd--legacy-entry "result" theirs)
        (ngit-merge-tree-cmd--legacy-entry "our" ours))
       (t
        (ngit--emit (if base "changed in both\n" "added in both\n"))
        (ngit-merge-tree-cmd--legacy-entry "base" base)
        (ngit-merge-tree-cmd--legacy-entry "our" ours)
        (ngit-merge-tree-cmd--legacy-entry "their" theirs)
        (let* ((path (aref ours 0))
               (base-data (ngit-merge--blob repo path base))
               (attr (cdr (assoc "merge" (ngit-attrs repo path '("merge")))))
               (driver (ngit-ll-merge--find (ngit-ll-merge--user-drivers repo) attr))
               (style (or (ngit-config-get repo "merge.conflictStyle") "merge")))
          (cond
           ((or (eq driver 'binary) (ngit-merge--binary base-data)
                (ngit-merge--binary old) (ngit-merge--binary new))
            (ngit-native-write-stderr
             (format "warning: Cannot merge binary files: %s (.our vs. .their)\n" path))
            (setq new old))
           ((or (consp driver) (eq driver 'union))
            (setq new
                  (cdr (ngit-ll-merge repo path base-data old new
                                      '(".base" ".our" ".their")
                                      :style (intern style) :level 2))))
           ((eq driver 'text)
            (setq new
                  (car (ngit-merge-file base-data old new
                                        :labels '(nil ".our" ".their")
                                        :style (intern style) :level 2))))))))
      (unless (equal old new)
        (let ((patch (ngit-xdiff-unified old new 3)))
          ;; The legacy display prints each xdiff line as a C string.
          (setq patch (replace-regexp-in-string "\0[^\n]*\n?" "" patch))
          (setq patch
                (replace-regexp-in-string
                 "^\\(@@ [-0-9,]+ [-+0-9,]+ @@\\).*\\(\n\\)"
                 "\\1\\2" patch t))
          (ngit--emit patch))))))

(defun ngit-merge-tree-cmd--legacy (repo operands)
  (let ((table (make-hash-table :test 'equal))
        (their-dirs (make-hash-table :test 'equal))
        (paths nil) (side 0))
    (dolist (name operands)
      (cl-loop for entry across (ngit-merge-tree-entries
                                 repo (ngit-merge-tree-cmd--legacy-tree repo name)) do
        (let* ((path (aref entry 0)) (record (gethash path table)))
          (unless record
            (setq record (make-vector 3 nil))
            (push path paths)
            (puthash path record table))
          (aset record side entry)
          (when (= side 2)
            (let ((start 0) slash)
              (while (setq slash (string-search "/" path start))
                (puthash (substring path 0 slash) t their-dirs)
                (setq start (1+ slash)))))))
      (setq side (1+ side)))
    ;; The legacy traversal reports a remote directory before the local
    ;; file that occupies its name.
    (dolist (path (sort paths
                        (lambda (a b)
                          (let ((ap (if (ngit-merge-tree-cmd--legacy-local-file-p
                                         (gethash a table) (gethash a their-dirs))
                                        (concat a "/") a))
                                (bp (if (ngit-merge-tree-cmd--legacy-local-file-p
                                         (gethash b table) (gethash b their-dirs))
                                        (concat b "/") b)))
                            (cond ((and (not (equal ap a)) (string-prefix-p ap bp)) nil)
                                  ((and (not (equal bp b)) (string-prefix-p bp ap)) t)
                                  (t (string< ap bp)))))))
      (let ((record (gethash path table)))
        (if (ngit-merge-tree-cmd--legacy-local-file-p record (gethash path their-dirs))
            (progn
              (ngit--emit "added in local\n")
              (ngit-merge-tree-cmd--legacy-entry "our" (aref record 1)))
          (ngit-merge-tree-cmd--legacy-path repo (aref record 0)
                                            (aref record 1) (aref record 2))))))
  0)

(defun ngit-cmd-merge-tree (repo args)
  (let ((mode nil) (zero nil) (stdin nil) (names nil) (messages nil)
        (base nil) (unrelated nil) (strategy nil) (subtree-prefix nil) (other-option nil)
        (ngit-merge-favor nil)
        (ngit-merge-renormalize nil)
        (ngit-merge-rename-minimum nil)
        (ngit-xdiff-algorithm ngit-xdiff-algorithm)
        (ngit-xdiff--whitespace-options nil))
    (while (and (car args) (string-prefix-p "-" (car args)) (not (equal (car args) "-")))
      (let ((arg (pop args)))
        (cond
         ((equal arg "--") nil)
         ((equal arg "-h") (ngit--option-help "merge-tree"))
         ((member arg '("--write-tree" "--trivial-merge"))
          (when (and mode (not (equal mode arg)))
            (ngit--die-with 129 "error: options '%s' and '%s' cannot be used together" arg mode))
          (setq mode arg))
         (t
          (setq other-option t)
          (cond
           ((equal arg "-z") (setq zero t))
           ((equal arg "--stdin") (setq stdin t))
           ((equal arg "--name-only") (setq names t))
           ((equal arg "--messages") (setq messages 'yes))
           ((equal arg "--no-messages") (setq messages 'no))
           ((equal arg "--allow-unrelated-histories") (setq unrelated t))
           ((equal arg "--no-merge-base") (setq base nil))
           ((equal arg "--no-strategy-option") (setq strategy nil))
           ((member arg '("--merge-base" "--strategy-option" "-X"))
            (unless args (ngit--option-missing "merge-tree" arg))
            (if (equal arg "--merge-base") (setq base (pop args))
              (push (pop args) strategy)))
           ((string-prefix-p "--merge-base=" arg) (setq base (substring arg 13)))
           ((string-prefix-p "--strategy-option=" arg) (push (substring arg 18) strategy))
           ((string-prefix-p "-X" arg) (push (substring arg 2) strategy))
           (t (ngit--option-error "merge-tree" arg "error: unknown option `%s'"
                                  (if (string-prefix-p "--" arg) (substring arg 2) arg))))))
        (when (equal arg "--") (setq args (cons nil args)))))
    (when (and args (not (car args))) (pop args))
    (when (and (not mode) (not stdin) (= (length args) 3))
      (setq mode "--trivial-merge"))
    (cond
     ((equal mode "--trivial-merge")
      (when other-option
        (ngit--die "fatal: --trivial-merge is incompatible with all other options"))
      (unless (= (length args) 3) (ngit-merge-tree-cmd--usage))
      (ngit-merge-tree-cmd--legacy repo args))
     (t
      (unless (or stdin (= (length args) 2)) (ngit-merge-tree-cmd--usage))
      (when (and stdin base)
        (ngit--die "fatal: options '--merge-base' and '--stdin' cannot be used together"))
      (dolist (option (nreverse strategy))
        (when (string-match "\\`\\(?:find-renames\\|rename-threshold\\)=\\(.+\\)\\'" option)
          (setq ngit-merge-rename-minimum
                (ngit--parse-rename-score (match-string 1 option))))
        (pcase option
          ("ours" (setq ngit-merge-favor 'ours))
          ("theirs" (setq ngit-merge-favor 'theirs))
          ((or "patience" "histogram")
           (setq ngit-xdiff-algorithm (intern option)))
          ((or "diff-algorithm=myers" "diff-algorithm=minimal"
               "diff-algorithm=patience" "diff-algorithm=histogram")
           (setq ngit-xdiff-algorithm (intern (substring option 15))))
          ((or "ignore-space-change" "ignore-all-space"
               "ignore-space-at-eol" "ignore-cr-at-eol")
           (push (intern option) ngit-xdiff--whitespace-options))
          ("renormalize" (setq ngit-merge-renormalize t))
          ("no-renormalize" (setq ngit-merge-renormalize nil))
          ((or "no-renames" "find-renames" "rename-threshold") nil)
          ((pred (lambda (value)
                   (string-match-p "\\`\\(?:find-renames\\|rename-threshold\\)=.+\\'" value))) nil)
          ((pred (lambda (value)
                   (string-match-p "\\`subtree=.+\\'" value)))
           (setq subtree-prefix (substring option 8)))
          ("subtree" (setq subtree-prefix ""))
          (_ (ngit--die "fatal: unknown strategy option: -X%s" option))))
      (if stdin (ngit-merge-tree-cmd--batch repo names messages unrelated subtree-prefix)
       (ngit-merge-tree-cmd--output
         repo
         (ngit-merge-tree-cmd--merge repo base (car args) (cadr args) unrelated
                                    subtree-prefix)
         zero nil names messages))))))

(provide 'ngit-merge-tree-cmd)
;;; ngit-merge-tree-cmd.el ends here
