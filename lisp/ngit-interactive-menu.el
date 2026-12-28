;;; ngit-interactive-menu.el --- menu of add -i and commit --interactive -*- lexical-binding: t; -*-

;;; Commentary:

;; The "What now>" menu of `git add -i'.  Input is read with the line
;; reader of `ngit-patch-mode', whose buffer the patch command shares, so
;; that answers typed ahead reach the hunk prompts.

;;; Code:

(require 'ngit-patch-mode)

(autoload 'ngit-cmd-diff-plumbing "ngit-diff-plumbing")
(autoload 'ngit-cmd-ls-files "ngit-status")
(autoload 'ngit-cmd-add "ngit-add")
(autoload 'ngit-cmd-reset "ngit-reset")
(autoload 'ngit-cmd-diff "ngit-diff")

(defconst ngit-interactive-menu--commands
  '("status" "update" "revert" "add untracked" "patch" "diff" "quit" "help"))

;; A file is [NAME STAGED UNSTAGED BINARY]; STAGED and UNSTAGED are
;; (ADDED . DELETED), `binary' or nil.

(defun ngit-interactive-menu--output (function args)
  "Return what the command FUNCTION prints when given ARGS."
  (let ((repo ngit-patch-mode--repo))
    (aset repo 6 nil)
    (ngit--collect-output (lambda () (funcall function repo args))
                          (lambda (parts) (apply #'concat parts)))))

(defun ngit-interactive-menu--names (function args)
  (split-string (ngit-interactive-menu--output function args) "\0" t))

(defun ngit-interactive-menu--base ()
  (if (ngit-resolve-ref ngit-patch-mode--repo "HEAD") "HEAD" ngit-hash-empty-tree))

(defun ngit-interactive-menu--change (added deleted)
  "The counts of a numstat record with the fields ADDED and DELETED."
  (if (equal added "-") 'binary
    (cons (string-to-number added) (string-to-number deleted))))

(defvar ngit-interactive-menu--renames nil
  "Non-nil in `commit', where git's tables pair renames; `add' does not.")

(defun ngit-interactive-menu--numstat (command args paths)
  "Return (NAME . CHANGE) for the plumbing diff COMMAND with ARGS on PATHS."
  (let ((records (let ((ngit-cli--option-dispatch-command command))
                   (ngit-interactive-menu--names
                    #'ngit-cmd-diff-plumbing
                    (append (and ngit-interactive-menu--renames
                                 (equal command "diff-index") '("-M"))
                            args (list "--numstat" "-z" "--") paths))))
        result)
    (while records
      (let ((record (pop records)))
        (string-match "\\`\\([^\t]*\\)\t\\([^\t]*\\)\t" record)
        (let ((added (match-string 1 record))
              (deleted (match-string 2 record))
              (name (substring record (match-end 0))))
          ;; A rename has no name here: the old and the new one follow.
          (when (equal name "")
            (pop records)
            (setq name (pop records)))
          (push (cons name (if (equal added "-") 'binary
                             (cons (string-to-number added)
                                   (string-to-number deleted))))
                result))))
    (nreverse result)))

(defun ngit-interactive-menu--sum (old new)
  "Add the counts NEW to OLD, which may be nil."
  (cond ((not old) new)
        ((or (eq old 'binary) (eq new 'binary)) 'binary)
        (t (cons (+ (car old) (car new)) (+ (cdr old) (cdr new))))))

(defun ngit-interactive-menu--unmerged ()
  "The unmerged paths."
  (delete-dups
   (mapcar (lambda (record)
             (substring record (1+ (string-search "\t" record))))
           (ngit-interactive-menu--names
            #'ngit-cmd-ls-files '("-u" "-z" "--full-name" "--" ":(top)")))))

(defun ngit-interactive-menu--modified (paths filter)
  "Return the changed files of PATHS; FILTER is nil, `staged' or `unstaged'."
  (ngit-patch-mode--refresh t)
  (let ((files (make-hash-table :test 'equal))
        (added (make-hash-table :test 'equal))
        result)
    ;; An intent-to-add file which is still empty has no change in the work
    ;; tree to git.
    (dolist (name (let ((ngit-cli--option-dispatch-command "diff-files"))
                    (ngit-interactive-menu--names
                     #'ngit-cmd-diff-plumbing
                     (append '("--diff-filter=A" "--name-only" "-z" "--") paths))))
      (puthash name t added))
    (let ((staged (ngit-interactive-menu--numstat
                   "diff-index" (list "--cached" (ngit-interactive-menu--base)) paths))
          (unstaged (ngit-interactive-menu--numstat "diff-files" nil paths)))
      (dolist (item staged)
        (unless (eq filter 'unstaged)
          (puthash (car item) (vector (car item) (cdr item) nil) files)))
      (dolist (item (seq-remove (lambda (item)
                                  (and (gethash (car item) added)
                                       (equal (cdr item) '(0 . 0))))
                                unstaged))
        (let ((file (gethash (car item) files)))
          (cond (file (aset file 2 (ngit-interactive-menu--sum (aref file 2) (cdr item))))
                ((not (eq filter 'staged))
                 (puthash (car item) (vector (car item) nil (cdr item)) files)))))
      ;; A list of one side still shows the other side's counts.
      (when filter
        (dolist (item (if (eq filter 'staged) nil staged))
          (let ((file (gethash (car item) files)))
            (when file (aset file 1 (cdr item)))))))
    (maphash (lambda (_name file) (push file result)) files)
    (sort result (lambda (a b) (string< (aref a 0) (aref b 0))))))

(defun ngit-interactive-menu--prefix (name names)
  "Length of the shortest prefix of NAME unique in NAMES, or 0."
  (let ((length 1) (found 0))
    (while (and (= found 0) (<= length (min 4 (length name)))
                (< (aref name (1- length)) 128))
      (let* ((prefix (substring name 0 length))
             (count 0))
        (dolist (other names)
          (when (string-prefix-p prefix other) (setq count (1+ count))))
        (when (= count 1) (setq found length))
        (setq length (1+ length))))
    (if (and (> found 0)
             (let ((prefix (substring name 0 found)))
               (not (or (string-match-p "[ \t\r\n,]" prefix)
                        (string-match-p "\\`[-0-9]" prefix)
                        (member prefix '("*" "?"))))))
        found
      0)))

(defun ngit-interactive-menu--highlight (name names)
  (let ((length (ngit-interactive-menu--prefix name names)))
    (cond ((= length 0) name)
          (ngit-patch-mode--colors
           (concat (ngit-patch-mode--colored :prompt (substring name 0 length))
                   (substring name length)))
          (t (concat "[" (substring name 0 length) "]" (substring name length))))))

(defun ngit-interactive-menu--counts (change none)
  (cond ((not change) none)
        ((eq change 'binary) "binary")
        (t (format "+%d/-%d" (car change) (cdr change)))))

(defun ngit-interactive-menu--list (items selected highlight)
  "Print the file ITEMS, marking those set in SELECTED.
ITEMS are files or, for untracked paths, names."
  (let ((names (mapcar (lambda (item) (if (stringp item) item (aref item 0))) items))
        (i 0))
    (when items
      (ngit-patch-mode--say :header "     %12s %12s %s" "staged" "unstaged" "path"))
    (dolist (item items)
      (let* ((name (nth i names))
             (shown (if highlight (ngit-interactive-menu--highlight name names) name)))
        (ngit--emit (format "%c%2d: " (if (and selected (aref selected i)) ?* ?\s) (1+ i))
                    (if (stringp item) ""
                      (format "%12s %12s "
                              (ngit-interactive-menu--counts (aref item 1) "unchanged")
                              (ngit-interactive-menu--counts (aref item 2) "nothing")))
                    shown "\n"))
      (setq i (1+ i)))))

(defun ngit-interactive-menu--find (token names)
  "Index of TOKEN in NAMES, exactly or as a unique prefix; nil otherwise."
  (or (seq-position names token #'equal)
      (let (found (count 0) (i 0))
        (dolist (name names)
          (when (string-prefix-p token name)
            (setq found i count (1+ count)))
          (setq i (1+ i)))
        (and (= count 1) found))))

(defun ngit-interactive-menu--parse (token names)
  "Return (CHOOSE FROM TO) for TOKEN, or the text to complain about."
  (let ((choose t) from to (count (length names)))
    (when (string-prefix-p "-" token)
      (setq choose nil token (substring token 1)))
    (cond ((equal token "*") (setq from 0 to count))
          ((string-match "\\`\\([0-9]+\\)\\(-\\([0-9]*\\)\\)?\\'" token)
           (setq from (1- (string-to-number (match-string 1 token))))
           (setq to (cond ((not (match-string 2 token)) (1+ from))
                          ((equal (match-string 3 token) "") count)
                          (t (string-to-number (match-string 3 token)))))))
    (when (or (not from) (< from 0))
      (setq from (ngit-interactive-menu--find token names)
            to (and from (1+ from))))
    (if (or (not from) (>= from count)) token
      (list choose from (min to count)))))

(defun ngit-interactive-menu--tokens (line)
  (split-string line "[ \t\r\n,]+" t))

(defun ngit-interactive-menu--complain (token)
  (ngit--flush)
  (ngit-native-write-stderr
   (concat (ngit-patch-mode--colored :error (format "Huh (%s)?" token)) "\n")))

(defun ngit-interactive-menu--help (&rest lines)
  (dolist (line lines)
    (ngit-patch-mode--say :help "%s" line)))

(defun ngit-interactive-menu--choose (prompt items &optional immediate)
  "Let the user choose some of ITEMS; return them in list order.
With IMMEDIATE, the first line of choices ends the selection."
  (let ((names (mapcar (lambda (item) (if (stringp item) item (aref item 0))) items))
        (selected (make-vector (length items) nil))
        (done nil))
    (while (not done)
      (ngit-interactive-menu--list items selected t)
      (ngit--emit (ngit-patch-mode--colored :prompt prompt) ">> ")
      (let ((line (ngit-patch-mode--read-line)))
        (cond
         ((not line) (ngit--emit "\n") (setq done t))
         ((equal line "") (setq done t))
         ((equal line "?")
          (ngit-interactive-menu--help
           "Prompt help:"
           "1          - select a single item"
           "3-5        - select a range of items"
           "2-3,6-9    - select multiple ranges"
           "foo        - select item based on unique prefix"
           "-...       - unselect specified items"
           "*          - choose all items"
           "           - (empty) finish selecting"))
         (t
          (catch 'huh
            (dolist (token (ngit-interactive-menu--tokens line))
              (let ((range (ngit-interactive-menu--parse token names)))
                (when (stringp range)
                  (ngit-interactive-menu--complain range)
                  (throw 'huh nil))
                (let ((i (nth 1 range)))
                  (while (< i (nth 2 range))
                    (aset selected i (car range))
                    (setq i (1+ i)))))))
          (when (or immediate
                    ;; git looks at the first token of the line only.
                    (string-match-p "\\`\\*\\([ \t\r\n,]\\|\\'\\)" line))
            (setq done t))))))
    (let ((i -1))
      (seq-filter (lambda (_item) (setq i (1+ i)) (aref selected i)) items))))

(defun ngit-interactive-menu--command ()
  "Show the main menu until a command is chosen; return its name."
  (let (command)
    (while (not command)
      (ngit-patch-mode--say :header "*** Commands ***")
      (let ((i 0))
        (dolist (name ngit-interactive-menu--commands)
          (ngit--emit (format " %2d: " (1+ i))
                      (ngit-interactive-menu--highlight name ngit-interactive-menu--commands)
                      (if (or (= (% i 4) 3) (= i 7)) "\n" "\t"))
          (setq i (1+ i))))
      (ngit--emit (ngit-patch-mode--colored :prompt "What now") "> ")
      (let ((line (ngit-patch-mode--read-line)))
        (cond
         ((not line) (ngit--emit "\n") (setq command "quit"))
         ((equal line "?")
          (ngit-interactive-menu--help
           "Prompt help:"
           "1          - select a numbered item"
           "foo        - select item based on unique prefix"
           "           - (empty) select nothing"))
         (t
          (let ((token (car (ngit-interactive-menu--tokens line))))
            (when token
              (let ((range (ngit-interactive-menu--parse token ngit-interactive-menu--commands)))
                (cond ((stringp range) (ngit-interactive-menu--complain range))
                      ((/= (1+ (nth 1 range)) (nth 2 range))
                       (ngit-interactive-menu--complain (string-remove-prefix "-" token)))
                      ;; git runs the command even after a leading dash.
                      (t (setq command (nth (nth 1 range)
                                            ngit-interactive-menu--commands))))))))))) 
    command))

(defun ngit-interactive-menu--specs (names)
  (mapcar (lambda (name) (concat ":(top,literal)" name)) names))

(defun ngit-interactive-menu--count (verb names)
  (ngit--emit (format "%s %d path%s\n" verb (length names)
                      (if (= (length names) 1) "" "s"))))

(defun ngit-interactive-menu--run-command (function args)
  (let ((repo ngit-patch-mode--repo))
    (aset repo 6 nil)
    (funcall function repo args)
    (aset repo 6 nil)))

(defun ngit-interactive-menu--stage (args names)
  "Run `add' with ARGS; on failure report it, keep the menu and return nil."
  (let* ((lock (concat (ngit-index-file ngit-patch-mode--repo) ".lock"))
         (held (file-exists-p lock)))
    (condition-case err
        (progn (ngit-interactive-menu--run-command #'ngit-cmd-add args) t)
      (ngit-fatal
       (ngit--flush)
       ;; Say why, then name the path: the one the message quotes if it
       ;; is one of ours (a file may vanish while the prompt waits).
       (let ((text (if (stringp (cadr err)) (cadr err) "")))
         (when (and (string-match-p "\\`\\(error\\|fatal\\): " text)
                    ;; `add' has named the reason already in this case.
                    (not (equal text "fatal: adding files failed")))
           (ngit-native-write-stderr
            (concat (string-replace ":(top,literal)" ""
                                    (car (split-string text "\n")))
                    "\n")))
         (ngit-native-write-stderr
          (format "error: could not stage '%s'\n"
                  (or (seq-find (lambda (name)
                                  (string-search (concat name "'") text))
                                names)
                      (seq-find (lambda (name) (string-suffix-p "/" name)) names)
                      (car names)))))
       (unless held (ngit-unlock lock))
       (aset ngit-patch-mode--repo 6 nil)
       nil))))

(defun ngit-interactive-menu--dispatch (command paths)
  (pcase command
    ("status"
     (ngit-interactive-menu--list (ngit-interactive-menu--modified paths nil) nil nil)
     (ngit--emit "\n"))
    ("update"
     (let ((files (ngit-interactive-menu--modified paths 'unstaged)))
       (when files
         (let ((names (mapcar (lambda (f) (aref f 0))
                              (ngit-interactive-menu--choose "Update" files))))
           (when (and names
                      (ngit-interactive-menu--stage
                       (append '("--no-warn-embedded-repo" "-f" "--")
                               (ngit-interactive-menu--specs names))
                       names))
             (ngit-interactive-menu--count "updated" names))))
       (ngit--emit "\n")))
    ("revert"
     (let ((files (ngit-interactive-menu--modified paths 'staged)))
       (when files
         (let ((names (mapcar (lambda (f) (aref f 0))
                              (ngit-interactive-menu--choose "Revert" files))))
           (when names
             (let ((base (and (ngit-resolve-ref ngit-patch-mode--repo "HEAD") "HEAD")))
               (dolist (name names)
                 (unless (and base (ngit-rev-try ngit-patch-mode--repo
                                                 (concat "HEAD:" name)))
                   (ngit--emit "note: " name " is untracked now.\n")))
               (ngit-interactive-menu--run-command
                #'ngit-cmd-reset (append (list "-q") (and base (list base)) '("--")
                                         (ngit-interactive-menu--specs names))))
             (ngit-interactive-menu--count "reverted" names))))
       (ngit--emit "\n")))
    ("add untracked"
     (let ((untracked (ngit-interactive-menu--names
                       #'ngit-cmd-ls-files
                       (append '("--others" "--exclude-standard" "-z" "--full-name" "--")
                               ;; Exclusions alone cover the whole tree here,
                               ;; not only the folder `ls-files' stands in.
                               (if (seq-every-p
                                    (lambda (path)
                                      (let ((item (ngit-pathspec-compile
                                                   ngit-patch-mode--repo path)))
                                        (and item (aref item 4))))
                                    paths)
                                   (cons ":(top)" paths)
                                 paths)))))
       (if (not untracked)
           (ngit--emit "No untracked files.\n")
         (let ((names (ngit-interactive-menu--choose "Add untracked" untracked)))
           (when (and names
                      (ngit-interactive-menu--stage
                       (append '("--no-warn-embedded-repo" "--")
                               (ngit-interactive-menu--specs names))
                       names))
             (ngit-interactive-menu--count "added" names))))
       (ngit--emit "\n")))
    ("patch"
     (let* ((all (ngit-interactive-menu--modified paths 'unstaged))
            (unmerged (ngit-interactive-menu--unmerged))
            ;; git calls a file binary when either of its two diffs is.
            (binary-p (lambda (f) (or (eq (aref f 1) 'binary) (eq (aref f 2) 'binary))))
            (files (seq-remove (lambda (f)
                                 (or (funcall binary-p f)
                                     (member (aref f 0) unmerged)))
                               all)))
       (dolist (file all)
         (when (member (aref file 0) unmerged)
           (ngit--flush)
           (ngit-native-write-stderr
            (concat (ngit-patch-mode--colored
                     :error (format "ignoring unmerged: %s" (aref file 0)))
                    "\n"))))
       (if (not files)
           (progn
             (ngit--flush)
             (ngit-native-write-stderr
              (if (seq-some binary-p all)
                  "Only binary files changed.\n"
                "No changes.\n")))
         (let ((names (mapcar (lambda (f) (aref f 0))
                              (ngit-interactive-menu--choose "Patch update" files))))
           (when names
             (let ((ngit-patch-mode--shared
                    (cons ngit-patch-mode--input ngit-patch-mode--eof))
                   (repo ngit-patch-mode--repo))
               (aset repo 6 nil)
               (condition-case err
                   (ngit-patch-mode-run repo 'add nil
                                        (ngit-interactive-menu--specs names))
                 (ngit-fatal
                  (unless (eql (nth 2 err) 1)
                    (signal (car err) (cdr err)))
                  (ngit--flush)
                  (ngit-native-write-stderr (concat (nth 1 err) "\n"))))
               (aset repo 6 nil)
               (setq ngit-patch-mode--input (car ngit-patch-mode--shared)
                     ngit-patch-mode--eof (cdr ngit-patch-mode--shared))))))))
    ("diff"
     (let ((files (ngit-interactive-menu--modified paths 'staged)))
       (when files
         (let ((names (mapcar (lambda (f) (aref f 0))
                              (ngit-interactive-menu--choose "Review diff" files t))))
           (when names
             (ngit-interactive-menu--run-command
              #'ngit-cmd-diff (append (list "-p" "--cached" (ngit-interactive-menu--base) "--")
                                      (ngit-interactive-menu--specs names))))))
       (ngit--emit "\n")))
    ("help"
     (ngit-interactive-menu--help
      "status        - show paths with changes"
      "update        - add working tree state to the staged set of changes"
      "revert        - revert staged set of changes back to the HEAD version"
      "patch         - pick hunks and update selectively"
      "diff          - view diff between HEAD and index"
      "add untracked - add contents of untracked files to the staged set of changes"))))

(defun ngit-interactive-menu--loop (repo paths)
  (let* ((ngit-patch-mode--repo repo)
         (ngit-patch-mode--mode (assq 'add ngit-patch-mode--modes))
         (ngit-patch-mode--input "")
         (ngit-patch-mode--eof nil)
         (ngit-patch-mode--colors (ngit-patch-mode--configured-colors repo))
         command)
    ;; git names the unmerged paths once, before the first list.
    (ngit-patch-mode--refresh)
    (ngit-interactive-menu--dispatch "status" paths)
    (while (not (equal (setq command (ngit-interactive-menu--command)) "quit"))
      (ngit-interactive-menu--dispatch command paths))
    (ngit--emit "Bye.\n")
    0))

;;;; clean -i

;; An item of the list is (NAME . PATH): NAME relative to the current
;; folder, PATH relative to the top of the work tree.

(autoload 'ngit--column-options "ngit-branch")
(autoload 'ngit--print-columns "ngit-branch")

(defconst ngit-interactive-menu--clean-commands
  '("clean" "filter by pattern" "select by numbers" "ask each" "quit" "help"))

(defun ngit-interactive-menu--clean-say (slot &rest lines)
  "Print LINES in the color of SLOT, which ends after the last end of line."
  (when ngit-patch-mode--colors
    (ngit--emit (plist-get ngit-patch-mode--colors slot)))
  (dolist (line lines)
    (ngit--emit line "\n"))
  (when ngit-patch-mode--colors
    (ngit--emit "\e[m")))

(defun ngit-interactive-menu--clean-items (items)
  "Print the list of paths ITEMS in columns."
  ;; git shows this list in columns whether or not column.ui enables them.
  (ngit--print-columns
   (mapcar (lambda (item) (ngit-quote-path (car item))) items)
   (or (ngit--column-options ngit-patch-mode--repo "clean" nil) '(nil nil))
   2 "  "))

(defun ngit-interactive-menu--clean-find (token names)
  "Index of the only name in NAMES that TOKEN starts, ignoring case."
  (let (found (count 0) (i 0))
    (dolist (name names)
      (when (string-prefix-p (downcase token) (downcase name))
        (setq found i count (1+ count)))
      (setq i (1+ i)))
    (and (= count 1) found)))

(defun ngit-interactive-menu--clean-parse (token names)
  "Return (CHOOSE FROM TO) for TOKEN, or the text to complain about."
  (let ((choose t) (count (length names)) from to)
    (when (string-prefix-p "-" token)
      (setq choose nil token (substring token 1)))
    (cond ((equal token "*") (setq from 1 to count))
          ((string-match "\\`\\([0-9]+\\)\\(-\\([0-9]*\\)\\)?\\'" token)
           (setq from (string-to-number (match-string 1 token)))
           (setq to (cond ((not (match-string 2 token)) from)
                          ((equal (match-string 3 token) "") count)
                          (t (string-to-number (match-string 3 token))))))
          (t (let ((i (ngit-interactive-menu--clean-find token names)))
               (when i (setq from (1+ i) to from)))))
    (if (or (not from) (<= from 0) (<= to 0) (> to count) (> from to)) token
      (list choose (1- from) to))))

(defun ngit-interactive-menu--clean-command (items)
  "Show ITEMS and the menu until a command is chosen; return it."
  (let (command)
    (ngit-interactive-menu--clean-say
     :header (format "Would remove the following item%s:" (if (cdr items) "s" "")))
    (ngit-interactive-menu--clean-items items)
    (while (not command)
      (ngit-patch-mode--say :header "*** Commands ***")
      (let ((i 0))
        (ngit--print-columns
         (mapcar (lambda (name)
                   (format " %2d: %s" (setq i (1+ i))
                           (if ngit-patch-mode--colors
                               (concat (ngit-patch-mode--colored :prompt (substring name 0 1))
                                       (substring name 1))
                             name)))
                 ngit-interactive-menu--clean-commands)
         '(t nil) 2 "  "))
      (ngit--emit (ngit-patch-mode--colored :prompt "What now> "))
      (let ((line (ngit-patch-mode--read-line)))
        (cond
         ((not line) (setq command "quit"))
         ((equal line "?")
          (ngit-interactive-menu--clean-say
           :help
           "Prompt help:"
           "1          - select a numbered item"
           "foo        - select item based on unique prefix"
           "           - (empty) select nothing"))
         (t
          ;; git takes the whole line as the one choice here.
          (let ((token (string-trim line)))
            (unless (equal token "")
              (let ((range (ngit-interactive-menu--clean-parse
                            token ngit-interactive-menu--clean-commands)))
                (cond ((or (stringp range) (/= (1+ (nth 1 range)) (nth 2 range)))
                       (ngit-interactive-menu--clean-say
                        :error (format "Huh (%s)?" (string-remove-prefix "-" token))))
                      ;; A leading dash chooses nothing.
                      ((car range)
                       (setq command (nth (nth 1 range)
                                          ngit-interactive-menu--clean-commands)))))))))))
    command))

(defun ngit-interactive-menu--excluded-p (patterns name)
  "Non-nil when PATTERNS, compiled, match NAME; a final slash is a folder.
As in git, a matched leading folder covers everything below it."
  (let* ((dir (string-suffix-p "/" name))
         (path (if dir (substring name 0 -1) name))
         (start 0) (found nil))
    (while (not found)
      (let* ((end (string-search "/" path start))
             (part (if end (substring path 0 end) path)))
        (when (ngit-excluded-p (list patterns) part start (or (and end t) dir))
          (setq found t))
        (if end
            (setq start (1+ end))
          (setq found (or found 'no)))))
    (eq found t)))

(defun ngit-interactive-menu--clean-filter (items)
  "Drop from ITEMS what the ignore patterns typed by the user match."
  (let (done (changed t))
    (while (and items (not done))
      ;; git shows the list again only after it has become shorter.
      (when changed
        (ngit-interactive-menu--clean-items items)
        (setq changed nil))
      (ngit--emit (ngit-patch-mode--colored :prompt "Input ignore patterns>> "))
      (let ((line (ngit-patch-mode--read-line)))
        (cond
         ((not line) (ngit--emit "\n") (setq done t))
         ((equal line "") (setq done t))
         (t
          (let ((patterns nil) (kept nil))
            ;; git trims each pattern, so a stray tab or CR still excludes.
            (dolist (pattern (split-string line " " t))
              (setq pattern (string-trim pattern))
              (unless (equal pattern "")
                (push (ngit-parse-pattern pattern "") patterns)))
            (let ((compiled (ngit-compile-ignore patterns)))
              (dolist (item items)
                (unless (ngit-interactive-menu--excluded-p compiled (car item))
                  (push item kept))))
            (if (< (length kept) (length items))
                (setq items (nreverse kept) changed t)
              (ngit-interactive-menu--clean-say
               :error (format "WARNING: Cannot find items matched by: %s" line))))))))
    items))

(defun ngit-interactive-menu--clean-select (items)
  "Return the part of ITEMS chosen by number; nothing at end of input."
  (let ((names (mapcar #'car items))
        (selected (make-vector (length items) nil))
        (done nil) (eof nil))
    (while (not done)
      (let ((i 0))
        (ngit--print-columns
         (mapcar (lambda (name)
                   (prog1 (format "%c%2d: %s" (if (aref selected i) ?* ?\s) (1+ i) name)
                     (setq i (1+ i))))
                 names)
         '(t nil) 2 "  "))
      (ngit--emit (ngit-patch-mode--colored :prompt "Select items to delete>> "))
      (let ((line (ngit-patch-mode--read-line)))
        (cond
         ((not line) (setq done t eof t))
         ((equal line "") (setq done t))
         ((equal line "?")
          (ngit-interactive-menu--clean-say
           :help
           "Prompt help:"
           "1          - select a single item"
           "3-5        - select a range of items"
           "2-3,6-9    - select multiple ranges"
           "foo        - select item based on unique prefix"
           "-...       - unselect specified items"
           "*          - choose all items"
           "           - (empty) finish selecting"))
         (t
          (dolist (token (ngit-interactive-menu--tokens line))
            (let ((range (ngit-interactive-menu--clean-parse token names)))
              (if (stringp range)
                  (ngit-interactive-menu--clean-say :error (format "Huh (%s)?" range))
                (let ((i (nth 1 range)))
                  (while (< i (nth 2 range))
                    (aset selected i (car range))
                    (setq i (1+ i)))))))))))
    (let ((i -1))
      (and (not eof)
           (seq-filter (lambda (_item) (setq i (1+ i)) (aref selected i)) items)))))

(defun ngit-interactive-menu--clean-ask (items)
  "Return the ITEMS the user confirms one by one."
  (let (chosen done)
    (while (and items (not done))
      (let ((item (pop items)))
        (ngit--emit (format "Remove %s [y/N]? " (ngit-quote-path (car item))))
        (let ((line (ngit-patch-mode--read-line)))
          (if (not line)
              (progn (ngit--emit "\n") (setq done t))
            (setq line (downcase line))
            (when (and (> (length line) 0) (string-prefix-p line "yes"))
              (push item chosen))))))
    (nreverse chosen)))

(defun ngit-interactive-menu--clean-loop (repo items)
  (let* ((ngit-patch-mode--repo repo)
         (ngit-patch-mode--mode (assq 'add ngit-patch-mode--modes))
         (ngit-patch-mode--input "")
         (ngit-patch-mode--eof nil)
         (ngit-patch-mode--colors (ngit-patch-mode--configured-colors repo))
         (result nil) (done nil))
    (while (and items (not done))
      (pcase (ngit-interactive-menu--clean-command items)
        ("clean" (setq result items done t))
        ("filter by pattern" (setq items (ngit-interactive-menu--clean-filter items)))
        ("select by numbers" (setq items (ngit-interactive-menu--clean-select items)))
        ("ask each" (setq result (ngit-interactive-menu--clean-ask items) done t))
        ("quit" (setq done t) (ngit--emit "Bye.\n"))
        ("help"
         (ngit-interactive-menu--clean-say
           :help
          "clean               - start cleaning"
          "filter by pattern   - exclude items from deletion"
          "select by numbers   - select items to be deleted by numbers"
          "ask each            - confirm each deletion (like \"rm -i\")"
          "quit                - stop cleaning"
          "help                - this screen"
          "?                   - help for prompt selection"))))
    (unless (or items done)
      (ngit-interactive-menu--clean-say :error "No more files to clean, exiting."))
    (mapcar #'cdr result)))

;;;###autoload
(defun ngit-interactive-menu-clean (repo items)
  "Ask which of ITEMS, each (NAME . PATH), `clean -i' removes; return paths."
  (ngit-patch-mode-interruptible
   (lambda () (ngit-interactive-menu--clean-loop repo items))))

;;;###autoload
(defun ngit-interactive-menu-run (repo paths &optional renames)
  "Run the menu of `add -i' in REPO limited to PATHS.
With RENAMES, pair renamed files as the menu of `commit' does."
  (ngit-patch-mode-interruptible
   (lambda ()
     (let ((ngit-interactive-menu--renames renames))
       (ngit-interactive-menu--loop repo paths)))))

(provide 'ngit-interactive-menu)
;;; ngit-interactive-menu.el ends here
