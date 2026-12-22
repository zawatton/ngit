;;; ngit-describe.el --- names and revision inspection -*- lexical-binding: t; -*-

;;; Commentary:
;; Revision inspection using the same commit parser and walker as log.

;;; Code:

(require 'ngit-log)

(declare-function ngit--parse-approxidate "ngit-date" (s &optional careful))
(declare-function ngit-worktree-heads-add "ngit-worktree-heads" (repo flags pending))

(defvar ngit-inspect--pending nil)
(defvar ngit-inspect--object-directories nil)

(defvar ngit-inspect--implicit-separator nil
  "Whether the caller added the \"--\" of `ngit-inspect--walk' itself.")

(defvar ngit-inspect--default-head t
  "Whether `ngit-inspect--walk' starts at HEAD when no revision is given.")

(defun ngit-inspect--walk (repo args &optional require-revision)
  "Return commits selected by revision ARGS, preserving revision.c order."
  (setq ngit--rv-repo repo ngit--rv-commits nil ngit--rv-limited nil
        ngit--rv-first-parent nil ngit--rv-paths nil ngit--rv-dense t
        ngit--rv-simplify-history t ngit--rv-rewrite-parents nil ngit--rv-topo nil
        ngit--rv-max-age nil ngit--rv-min-age nil ngit--rv-min-parents 0
        ngit--rv-max-parents -1 ngit--rv-grep nil ngit--rv-max-count -1
        ngit--rv-skip 0 ngit--rv-reverse nil ngit--rv-no-walk nil
        ngit--rv-left-right nil ngit--rv-side nil ngit--rv-cherry nil
        ngit--rv-author-date-order nil ngit--rv-boundary nil)
  (let ((pending nil) (seen nil) (flags 0) (commits nil) (c nil) (graph nil)
        (cherry-pick-option nil) (cherry-mark-option nil) (single-worktree nil)
        (no-walk nil))
    (while args
      (let* ((a (pop args)) (v nil))
        (cond
         ((string= a "--all")
          (setq seen t pending (ngit--add-refs repo "refs/" nil flags pending))
          (let ((h (ngit-resolve-ref repo "HEAD")))
            (when h (push (cons (ngit-commit h) flags) pending)))
          ;; revision.c: --all also takes the other worktrees' HEADs
          ;; (other_head_refs) unless --single-worktree came before it.
          (unless single-worktree
            (require 'ngit-worktree-heads)
            (setq pending (ngit-worktree-heads-add repo flags pending))))
         ((string= a "--single-worktree") (setq single-worktree t))
         ((string= a "--not") (setq flags (logxor flags (logior ngit-uninteresting ngit-bottom))))
         ((string= a "--reverse")
          (when graph (ngit--die "fatal: options '--graph' and '--reverse' cannot be used together"))
          (setq ngit--rv-reverse t))
         ((and require-revision (string= a "--graph"))
          (when ngit--rv-reverse
            (ngit--die "fatal: options '--graph' and '--reverse' cannot be used together"))
          (setq graph t ngit--rv-topo 'graph ngit--rv-rewrite-parents t))
         ((and require-revision (string= a "--left-right")) (setq ngit--rv-left-right t))
         ((and require-revision (string= a "--boundary")) (setq ngit--rv-boundary t))
         ((and require-revision
               (or (member a '("--oneline" "--pretty" "--format" "--no-commit-header" "--abbrev-commit"))
                   (string-prefix-p "--pretty=" a) (string-prefix-p "--format=" a))) nil)
         ((and require-revision (string= a "--left-only"))
          (when (eq ngit--rv-side 'right)
            (ngit--die "fatal: options '--left-only' and '--right-only/--cherry' cannot be used together"))
          (setq ngit--rv-side 'left))
         ((and require-revision (string= a "--right-only"))
          (when (eq ngit--rv-side 'left)
            (ngit--die "fatal: options '--right-only' and '--left-only' cannot be used together"))
          (setq ngit--rv-side 'right))
         ((and require-revision (string= a "--cherry"))
          (when (eq ngit--rv-side 'left)
            (ngit--die "fatal: options '--cherry' and '--left-only' cannot be used together"))
          (setq ngit--rv-side 'right ngit--rv-cherry 'mark
                ngit--rv-max-parents 1 cherry-mark-option t))
         ((and require-revision (string= a "--cherry-pick"))
          (when cherry-mark-option
            (ngit--die "fatal: options '--cherry-pick' and '--cherry-mark' cannot be used together"))
          (setq ngit--rv-cherry 'pick cherry-pick-option t))
         ((and require-revision (string= a "--cherry-mark"))
          (when cherry-pick-option
            (ngit--die "fatal: options '--cherry-mark' and '--cherry-pick' cannot be used together"))
          (setq ngit--rv-cherry 'mark cherry-mark-option t))
         ((and require-revision
               (or (string= a "--no-walk") (string-prefix-p "--no-walk=" a)))
          (setq no-walk (ngit--no-walk-option a pending))
          (unless no-walk
            (require 'ngit-cli-options)
            (ngit-cli-options--usage-error "rev-list" "error: invalid argument to --no-walk")))
         ((and require-revision (string= a "--do-walk")) (setq no-walk nil))
         ((string= a "--parents") (setq ngit--rv-rewrite-parents t))
         ((string= a "--first-parent") (setq ngit--rv-first-parent t))
         ((string= a "--topo-order")
          (setq ngit--rv-author-date-order nil ngit--rv-topo 'graph))
         ((string= a "--date-order")
          (setq ngit--rv-author-date-order nil ngit--rv-topo 'date))
         ((and require-revision (string= a "--author-date-order"))
          (setq ngit--rv-author-date-order t ngit--rv-topo 'date))
         ((string= a "--no-merges") (setq ngit--rv-max-parents 1))
         ((string= a "--merges") (setq ngit--rv-min-parents 2))
         ((and (string= a "-n") (null args))
          (ngit--die "error: -n requires an argument"))
         ((setq v (or (ngit--log-opt-value a "--max-count" args)
                      (ngit--log-opt-value a "-n" args)))
          (setq ngit--rv-max-count (string-to-number (car v)) args (cdr v)))
         ((setq v (or (ngit--log-opt-value a "--since" args)
                      (ngit--log-opt-value a "--after" args)))
          (require 'ngit-date)
          (setq ngit--rv-max-age (ngit--parse-approxidate (car v)) args (cdr v)))
         ((setq v (or (ngit--log-opt-value a "--until" args)
                      (ngit--log-opt-value a "--before" args)))
          (require 'ngit-date)
          (setq ngit--rv-min-age (ngit--parse-approxidate (car v)) args (cdr v)))
         ((setq v (ngit--log-opt-value a "--max-age" args))
          (require 'ngit-date)
          (setq ngit--rv-max-age (ngit--log-age-value (car v) "--max-age") args (cdr v)))
         ((setq v (ngit--log-opt-value a "--min-age" args))
          (require 'ngit-date)
          (setq ngit--rv-min-age (ngit--log-age-value (car v) "--min-age") args (cdr v)))
         ((and (string-match "\\`-n?\\([0-9]+\\)\\'" a)
               (or require-revision (not (string-prefix-p "-n" a))))
          (setq ngit--rv-max-count (string-to-number (match-string 1 a))))
         ((string= a "--")
          (setq ngit--rv-paths (ngit--log-pathspec repo args) args nil))
         (t
          (when (and require-revision (string-prefix-p "-" a))
            (require 'ngit-cli-options)
            (ngit-cli-options--option-error "rev-list" a nil))
          (let ((r (ngit--handle-revision repo a flags pending)))
            (cond ((not (eq r 'not-a-rev))
                   (unless (member "--" args) (ngit--verify-revision-name repo a))
                   (setq seen t pending r))
                  ((or (string-prefix-p "^" a)
                       (and (member "--" args) (not ngit-inspect--implicit-separator)))
                   (ngit--die "fatal: bad revision '%s'" a))
                  (ngit-inspect--implicit-separator (ngit--bad-revision a repo))
                  (t
                   ;; The first argument that is no revision starts the paths.
                   (setq ngit--rv-paths
                         (ngit--log-pathspec
                          repo (ngit-verify-paths repo a args nil
                                                  (lambda () (ngit--misspelt-revision repo a))))
                         args nil))))))))
    (unless (or seen (not ngit-inspect--default-head))
      (when require-revision
        (require 'ngit-cli-usage)
        (ngit-native-write-stderr (ngit-cli--option-error-usage "rev-list"))
        (ngit--die-with 129 ""))
      (let ((h (ngit-resolve-ref repo "HEAD")))
        (unless h (ngit--bad-revision "HEAD"))
        (push (cons (ngit-commit h) 0) pending)))
    (setq ngit--rv-no-walk (and no-walk (ngit--no-walk-mode no-walk pending)))
    (when (and graph ngit--rv-no-walk)
      (ngit--die "fatal: options '--no-walk' and '--graph' cannot be used together"))
    (setq ngit-inspect--pending (nreverse pending))
    (ngit-walk-prepare repo ngit-inspect--pending)
    (while (setq c (ngit-walk-next)) (push c commits))
    (if ngit--rv-reverse commits (nreverse commits))))

(defun ngit-inspect--directory-selected (path)
  "Match PATH as a nonrecursive tree-walk entry, as in tree-walk.c.
History simplification descends conservatively for wildcard matches;
list-objects instead requires a matching tree name or a literal prefix."
  (let ((selected nil) (excluded nil)
        (items (if (eq (cdar ngit--rv-paths) 'magic)
                   ngit-inspect--object-directories ngit--rv-paths)))
    (dolist (item items)
      (let* ((magic (vectorp item))
             (pattern (cond (magic (aref item 0)) ((consp item) (car item)) (t item)))
             (name path)
             (fixed (and magic (substring pattern 0 (aref item 7))))
             (prefix-ok (or (not fixed) (string-prefix-p fixed (concat path "/"))
                            (string-prefix-p (concat path "/") fixed)))
             (negative (and magic (aref item 4)))
             (matched (if magic
                          (ngit-pathspec-item-match-p
                           item (if (aref item 5) (concat path "/") path))
                        (or (ngit-paths-covers-p pattern path)
                            (and (consp item) (eq (cdr item) t) (ngit-wildmatch pattern path))))))
        (when (and magic (aref item 3))
          (setq pattern (downcase pattern) name (downcase name)))
        (if negative
            ;; An exclusion matching this tree's name is entry_interesting:
            ;; emit the tree and test its children individually. Only a
            ;; literal ancestor is all_entries_interesting and prunes it.
            (when (and prefix-ok
                       (or (equal pattern "")
                           (string-prefix-p (concat pattern "/") name)))
              (setq excluded t))
          (when (or matched (and prefix-ok (string-prefix-p (concat name "/") pattern)))
            (setq selected t)))))
    (and selected (not excluded))))

(defun ngit-inspect--objects (repo hex path seen emit)
  "Visit a tree and its blobs in list-objects.c order, once per object."
  (unless (gethash hex seen)
    (puthash hex t seen)
    (when emit
      (let ((nl (string-search "\n" path)))
        (ngit--emit hex " " (if nl (substring path 0 nl) path) "\n")))
    (let ((obj (ngit-read-object repo (ngit-unhex hex))))
      (when (eq (car obj) 'tree)
        (dolist (e (ngit-parse-tree (cdr obj)))
          (let ((name (concat path (if (string= path "") "" "/") (nth 1 e))))
            (when (and (not (string= (car e) "160000"))
                       (or (not emit) (not ngit--rv-paths)
                           (if (string= (car e) "40000")
                               (ngit-inspect--directory-selected name)
                             (ngit--log-path-class name nil nil))))
              (ngit-inspect--objects repo (ngit-hex (nth 2 e)) name seen emit))))))))

(defun ngit--rev-list-count-columns (commits)
  "Count COMMIT classes as builtin/rev-list.c does for --count."
  (if (not (or ngit--rv-left-right (eq ngit--rv-cherry 'mark)))
      (list (length commits))
    (let ((left 0) (right 0) (same 0))
      (dolist (c commits)
        (cond ((ngit--has c ngit-patchsame) (setq same (1+ same)))
              ((ngit--has c ngit-symmetric-left) (setq left (1+ left)))
              (t (setq right (1+ right)))))
      (cond ((and ngit--rv-left-right (eq ngit--rv-cherry 'mark)) (list left right same))
            (ngit--rv-left-right (list left right))
            (t (list (+ left right) same))))))

(defun ngit-inspect--option-args (args)
  "Return command options before the path separator in ARGS."
  (let (options)
    (while (and args (not (string= (car args) "--")))
      (push (pop args) options))
    (nreverse options)))

(defun ngit-inspect--pretty-option (args)
  "Return (KIND . USER-FORMAT) selected by rev-list pretty options.
KIND is a built-in pretty symbol or `user'; nil means raw object names."
  (let ((spec nil) (selected nil))
    (dolist (arg args)
      (cond ((string= arg "--oneline") (setq spec "oneline" selected t))
            ((string= arg "--pretty") (setq spec "medium" selected t))
            ((string= arg "--format")
             (ngit--die-with 129 "usage: git rev-list [options] <commit>..."))
            ((or (string-prefix-p "--pretty=" arg) (string-prefix-p "--format=" arg))
             (setq spec (substring arg (1+ (string-search "=" arg))) selected t))))
    (when selected
      (cond
       ((string= spec "") (cons 'user ""))
       ((string-prefix-p "format:" spec) (cons 'user (substring spec 7)))
       ((string-prefix-p "tformat:" spec) (cons 'user (substring spec 8)))
       ((string-search "%" spec) (cons 'user spec))
       (t
        (let ((found nil))
          (dolist (name '("raw" "medium" "short" "email" "mboxrd" "fuller" "full" "oneline" "reference"))
            (when (and (string-prefix-p (downcase spec) name)
                       (or (null found) (< (length name) (length found))))
              (setq found name)))
          (pcase found
            ((or "raw" "medium" "short" "email" "mboxrd" "fuller" "full") (cons (intern found) nil))
            ("oneline" (cons 'oneline nil))
            ("reference" (cons 'reference nil))
            (_ (ngit--die "fatal: invalid --pretty format: %s" spec)))))))))

(defun ngit-cmd-rev-list (repo args)
  (let* ((option-args (ngit-inspect--option-args args))
         (count (member "--count" option-args)) (objects (member "--objects" option-args))
         (abbrev-commit (or (member "--abbrev-commit" option-args) (member "--oneline" option-args)))
         (no-commit-header (member "--no-commit-header" option-args))
         (pretty-option (ngit-inspect--pretty-option option-args))
         (pretty (car-safe pretty-option))
         (user-format (or (cdr-safe pretty-option)
                          (and (eq (car-safe pretty-option) 'reference)
                               "%C(auto)%h (%s, %ad)")))
         (date-mode (if (eq (car-safe pretty-option) 'reference) '(short) '(normal)))
         (ngit--decorations nil) (ngit--decorate-full nil)
         (graph (member "--graph" option-args))
         (ngit--graph graph)
         (parents (member "--parents" option-args))
         (walk-args (delete "--objects" (delete "--count" (copy-sequence args))))
         (commits (ngit-inspect--walk repo walk-args t))
         (ngit-inspect--object-directories
          (when (and objects (eq (cdar ngit--rv-paths) 'magic))
            ;; Tree entries use the name pattern, but cannot be rejected by
            ;; attributes of the directory: descendants may match instead.
            ;; Attribute exclusions likewise cannot exclude an entire tree.
            (delq nil
                  (mapcar (lambda (item)
                            (cond ((not (and (vectorp item) (aref item 8))) item)
                                  ((aref item 4) nil)
                                  (t (let ((copy (copy-sequence item)))
                                       (aset copy 8 nil) copy))))
                          (caar ngit--rv-paths))))))
    (when graph
      (dolist (c commits) (ngit--clear c ngit-shown))
      (ngit-graph-init))
    (if count
        (progn
          (when graph
            ;; builtin/rev-list.c show_commit runs graph_show_commit before
            ;; the --count fast path, preserving columns and merge marks.
            (dolist (c commits)
              (ngit--set c ngit-shown)
              (ngit-graph-update c)
              (ngit-graph-show-commit)))
          (ngit--emit (mapconcat #'number-to-string
                                 (ngit--rev-list-count-columns commits) "\t") "\n"))
      (dolist (c commits)
        (when graph
          ;; list commits are pre-marked SHOWN by get_revision; restore each
          ;; selected commit as it enters show_commit's graph transition.
          (ngit--set c ngit-shown)
          (ngit-graph-update c)
          (ngit-graph-show-commit))
        (unless (or graph pretty-option) (ngit--emit (ngit--revision-mark c)))
        (if pretty-option
            (progn
              (ngit-parse-commit-object repo c)
              (let* ((hex (ngit--c-hex c))
                     (abbr (or ngit--pp-abbrev (ngit-default-abbrev repo)))
                     (body nil))
                (when (and user-format
                           (or (string-search "%d" user-format) (string-search "%D" user-format)
                               (string-search "%+d" user-format) (string-search "%-d" user-format)
                               (string-search "% d" user-format) (string-search "%+D" user-format)
                               (string-search "%-D" user-format) (string-search "% D" user-format)))
                  ;; builtin/rev-list.c show_commit prepares ref decorations
                  ;; before pretty_print_commit consumes the USERFORMAT.
                  (unless ngit--decorations (ngit--load-decorations repo)))
                (setq body (if user-format
                               (ngit-format-user c user-format date-mode)
                             (ngit-pretty-builtin c pretty date-mode t)))
              (cond
               ((eq pretty 'oneline)
                (unless graph (ngit--emit (ngit--revision-mark c)))
                (ngit--emit (if (or (member "--oneline" option-args) (member "--abbrev-commit" option-args))
                                (ngit-abbrev repo hex abbr) hex)
                            (if parents
                                (mapconcat (lambda (p) (concat " " (ngit--c-hex p)))
                                           (ngit--c-parents c) "")
                              "")
                            " " (ngit--subject (ngit--c-message c)) "\n"))
               (t
                ;; builtin/rev-list.c's show_commit prints the commit header
                ;; before pretty_print_commit; log-tree.c's show_log follows
                ;; the same lower-level pretty functions but owns its header.
                (let ((header (or (not user-format) (not no-commit-header))))
                  (when header
                    (ngit--emit "commit ")
                    (unless graph
                      (let ((mark (ngit--revision-mark c)))
                        (unless (string= mark "") (ngit--emit mark))))
                    (ngit--emit (if abbrev-commit (ngit-abbrev repo hex abbr) hex)))
                  (when parents
                    (dolist (p (ngit--c-parents c)) (ngit--emit " " (ngit--c-hex p))))
                  (when header (ngit--emit "\n")))
                (unless (string= body "")
                  (when (and graph (not (eq pretty 'oneline))) (ngit-graph-show-oneline))
                  (if graph
                      (progn
                        (ngit-graph-show-commit-msg body)
                        (when (string-suffix-p "\n" body) (ngit-graph-show-padding)))
                    (ngit--emit body))
                  (ngit--emit "\n"))))))
          (progn
            (ngit--emit (if abbrev-commit
                            (ngit-abbrev repo (ngit--c-hex c) (ngit-default-abbrev repo))
                          (ngit--c-hex c)))
            (when parents
              (dolist (p (ngit--c-parents c)) (ngit--emit " " (ngit--c-hex p))))
            (ngit--emit "\n")))
        (when (and graph (ngit-graph-show-remainder)) (ngit--emit "\n")))
      (when objects
        (let ((seen (make-hash-table :test 'equal)) (excluded nil)
              (cs (make-hash-table :test 'equal)))
          ;; Uninteresting commits exclude their entire object closure.
          (dolist (s ngit-inspect--pending)
            (when (/= 0 (logand (cdr s) ngit-uninteresting)) (push (car s) excluded)))
          (while excluded
            (let ((c (pop excluded)))
              (unless (gethash (ngit--c-hex c) cs)
                (puthash (ngit--c-hex c) t cs)
                (ngit--parse c)
                (ngit-inspect--objects repo (ngit--c-tree c) "" seen nil)
                (setq excluded (append (ngit--c-parents c) excluded)))))
          ;; Pending annotated tags precede the trees queued by commits.
          (dolist (r (if (member "--all" args) (ngit-list-refs repo)
                       (let ((rs nil))
                         (dolist (a args)
                           (unless (string-prefix-p "-" a)
                             (let ((d (ngit-dwim-ref repo a)))
                               (when d (push (list a (cdr d)) rs)))))
                         (nreverse rs))))
            (let ((hex (nth 1 r))
                  (name (if (string-prefix-p "refs/tags/" (car r)) (substring (car r) 10) (car r)))
                  (obj nil))
              (setq obj (ngit-read-object repo (ngit-unhex hex)))
              (while (eq (car obj) 'tag)
                (unless (gethash hex seen)
                  (puthash hex t seen) (ngit--emit hex " " name "\n"))
                (setq hex (ngit-header (ngit-parse-commit (cdr obj)) "object")
                      obj (ngit-read-object repo (ngit-unhex hex))))
              (when (memq (car obj) '(tree blob))
                (ngit-inspect--objects repo hex "" seen t))))
          (dolist (c commits) (ngit-inspect--objects repo (ngit--c-tree c) "" seen t)))))
    0))

(defun ngit-inspect--ident (ident)
  "Return (NAME MAIL STAMP ZONE) from a commit identity."
  (let* ((parts (ngit--split-ident ident)) (who (car parts))
         (lt (string-search "<" who)) (gt (string-search ">" who)))
    (list (if lt (string-trim-right (substring who 0 lt)) who)
          (if (and lt gt) (substring who lt (1+ gt)) "<>")
          (nth 1 parts) (nth 2 parts))))

(defun ngit-inspect--wrap (text)
  "Wrap a shortlog subject at column 76, with six/nine column indents."
  (let ((words (split-string text "[ \t\r\n]+" t)) (line "      ") (width 6) (have nil))
    (dolist (word words)
      (let ((w (ngit--display-width word)))
        (if (and have (> (+ width 1 w) 76))
            (progn (ngit--emit line "\n") (setq line (concat "         " word) width (+ 9 w)))
          (let ((space (if have " " "")))
            (setq line (concat line space word) width (+ width (length space) w))))
        (setq have t)))
    (ngit--emit line "\n")))

(defun ngit-inspect--stdin-tty-p ()
  "Test stdin with Linux TCGETS, without consuming any input."
  (if (ngit-windows-p)
      (/= 0 (ngit-win-call "ucrtbase.dll" "_isatty" 0))
    (ngit-native--with-memory (memory 64)
      (= (syscall-direct 16 0 #x5401 (nl-ffi-memory-address memory) 0 0 0) 0))))

(defun ngit-cmd-shortlog (repo args)
  (let ((summary nil) (number nil) (email nil) (wrap nil) (revs nil)
        (groups (make-hash-table :test 'equal)) (names nil))
    (while args
      (setq args (ngit--short-options args "shortlog" "sne" "" nil))
      (let ((a (pop args)))
      (if (string= a "-w") (setq wrap t)
        (if (and (string-prefix-p "-" a) (not (string-prefix-p "--" a))
               (string-match-p "\\`-[sne]+\\'" a))
          (progn (when (string-search "s" a) (setq summary t))
                 (when (string-search "n" a) (setq number t))
                 (when (string-search "e" a) (setq email t)))
        (push a revs)))))
    ;; Without a revision shortlog reads standard input unless that is a
    ;; terminal; ngit does not read a log there.
    (when (member "-" revs)
      (ngit--option-error "shortlog" "-" "error: unrecognized argument: -"))
    (dolist (c (let ((ngit-inspect--default-head (ngit-inspect--stdin-tty-p)))
                 (and (or revs ngit-inspect--default-head)
                      (ngit-inspect--walk repo (nreverse revs)))))
      (let* ((ident (ngit-inspect--ident (ngit--c-author c)))
             (name (concat (car ident) (if email (concat " " (nth 1 ident)) "")))
             (g (gethash name groups)))
        (unless g (push name names) (setq g (cons 0 nil)) (puthash name g groups))
        (setcar g (1+ (car g)))
        (unless summary (setcdr g (cons (ngit--subject (ngit--c-message c)) (cdr g))))))
    (setq names (sort names (lambda (a b)
                             (let ((ac (car (gethash a groups))) (bc (car (gethash b groups))))
                               (if (and number (/= ac bc)) (> ac bc) (string< a b))))))
    (dolist (name names)
      (let ((g (gethash name groups)))
        (if summary (ngit--emit (format "%6d\t%s\n" (car g) name))
          (ngit--emit name " (" (number-to-string (car g)) "):\n")
          (dolist (subject (cdr g))
            (let ((s (if (string= subject "") "<none>" subject)))
              (when (string-match "\\`\\[PATCH[^]]*\\] *" s) (setq s (substring s (match-end 0))))
              (if wrap (ngit-inspect--wrap s) (ngit--emit "      " s "\n"))))
          (ngit--emit "\n"))))
    0))

(defun ngit-inspect--tag (repo ref)
  "Return [COMMIT NAME ANNOTATED TAGGER-DATE OBJECT] for tag REF."
  (let* ((hex (nth 1 ref)) (obj (ngit-read-object repo (ngit-unhex hex))))
    (if (eq (car obj) 'tag)
        (let ((parsed (ngit-parse-commit (cdr obj))))
          (vector (condition-case nil (ngit-peel repo hex 'commit) (error nil))
                  (or (ngit-header parsed "tag") (substring (car ref) 10)) t
                  (nth 1 (ngit--split-ident (or (ngit-header parsed "tagger") ""))) hex))
      (vector (and (eq (car obj) 'commit) hex) (substring (car ref) 10) nil 0 hex))))

(defun ngit-inspect--reachable (repo start)
  "Return the set of commits reachable from START without changing walk flags."
  (let ((seen (make-hash-table :test 'equal)) (todo (list start)))
    (while todo
      (let ((c (pop todo)))
        (unless (gethash (ngit--c-hex c) seen)
          (puthash (ngit--c-hex c) t seen)
          (ngit-parse-commit-object repo c)
          (setq todo (append (ngit--c-orig-parents c) todo)))))
    seen))

(defun ngit-cmd-describe (repo args)
  ;; `cmd_describe' in builtin/describe.c (Git v2.47.3) delegates --contains
  ;; to name-rev, translating match/exclude patterns into ref filters.
  (catch 'ngit-describe-done
  (let ((tags nil) (all nil) (contains nil) (always nil) (long nil) (dirty nil)
        (abbrev nil) (revs nil) (matches nil) (excludes nil)
        (known (make-hash-table :test 'equal)))
    (while args
      (let* ((a (pop args)) (v nil))
        (cond ((string= a "--tags") (setq tags t))
              ((string= a "--all") (setq all t))
              ((string= a "--contains") (setq contains t))
              ((string= a "--always") (setq always t))
              ((string= a "--long") (setq long t))
              ((string= a "--dirty") (setq dirty "-dirty"))
              ((string-prefix-p "--dirty=" a) (setq dirty (substring a 8)))
              ((and (member a '("--match" "--exclude")) (null args))
               (require 'ngit-cli-options)
               (ngit-cli-options--missing-option-value "describe" a))
              ((setq v (ngit--log-opt-value a "--match" args))
               (push (car v) matches) (setq args (cdr v)))
              ((setq v (ngit--log-opt-value a "--exclude" args))
               (push (car v) excludes) (setq args (cdr v)))
              ((setq v (ngit--log-opt-value a "--abbrev" args))
               (setq abbrev (max 0 (min 40 (string-to-number (car v)))) args (cdr v)))
              ((and (not (equal a "-")) (string-prefix-p "-" a))
               (require 'ngit-cli-options)
               (or (ngit-cli-options--option-error
                    "describe" a "unsupported describe option %s" a)
                   (ngit--die "unsupported describe option %s" a)))
              (t (push a revs)))))
    (when contains
      (let ((name-args (list "--name-only" "--no-undefined" "--peel-tag")))
        (when always (push "--always" name-args))
        (unless all (push "--tags" name-args))
        (unless all
          (dolist (pattern (nreverse matches))
            (setq name-args (append name-args (list (concat "--refs=refs/tags/" pattern)))))
          (dolist (pattern (nreverse excludes))
            (setq name-args (append name-args (list (concat "--exclude=refs/tags/" pattern))))))
        (setq name-args (append name-args (if revs (nreverse revs) '("HEAD"))))
        (throw 'ngit-describe-done (ngit-cmd-name-rev repo name-args t))))
    (when all (ngit--die "unsupported describe option --all"))
    (when (and long (eq abbrev 0)) (ngit--die "fatal: --long is incompatible with --abbrev=0"))
    (when (and dirty revs) (ngit--die "fatal: option '--dirty' and commit-ishes cannot be used together"))
    (dolist (r (ngit-list-refs repo "refs/tags/"))
      (let* ((tag (ngit-inspect--tag repo r)) (hex (aref tag 0))
             (tag-name (aref tag 1)) (old (and hex (gethash hex known))))
        (when (and hex (or (null matches)
                           (seq-some (lambda (p) (ngit-wildmatch p tag-name)) matches))
                   (not (seq-some (lambda (p) (ngit-wildmatch p tag-name)) excludes))
                   (or (null old) (and (aref tag 2) (not (aref old 2)))
                       (and (aref tag 2) (aref old 2) (> (aref tag 3) (aref old 3)))))
          (puthash hex tag known))))
    (when (and (zerop (hash-table-count known)) (not always))
      (ngit--die "fatal: No names found, cannot describe anything."))
    (let ((suffix (if (and dirty (or (ngit-wt-changes repo)
                                      (ngit-diff-tree-index repo (ngit--tree-of repo "HEAD")))) dirty "")))
      (dolist (rev (if revs (nreverse revs) '("HEAD")))
        (let* ((raw (or (ngit-rev-try repo rev)
                        (ngit--die "fatal: Not a valid object name %s" rev)))
               (hex (or (ngit-rev-lookup-commit repo raw t)
                        (let ((object (ngit-rev-read repo raw)))
                          (while (eq (car object) 'tag)
                            (let ((target (ngit-header (ngit-parse-commit (cdr object)) "object")))
                              (setq object (and target (ngit-rev-read repo target)))))
                          (if (eq (car object) 'blob)
                              (ngit--die "fatal: describing blobs is not supported")
                            (ngit--die "fatal: %s is neither a commit nor blob" rev)))))
               (start (ngit-commit hex)) (exact (gethash hex known))
               (q nil) (seen (make-hash-table :test 'equal)) (ordered nil)
               (candidates nil) (unannotated nil))
          (if (and exact (or tags (aref exact 2)))
              (ngit--emit (aref exact 1)
                          (if long (concat "-0-g" (ngit-abbrev repo hex abbrev)) "") suffix "\n")
            ;; describe considers the first ten names in date-priority traversal.
            (ngit-parse-commit-object repo start)
            (setq q (and (> (hash-table-count known) 0) (list start))) (puthash hex t seen)
            (while q
              (let* ((c (pop q)) (tag (gethash (ngit--c-hex c) known)))
                (push c ordered)
                (when tag
                  (if (or (aref tag 2) tags)
                      (when (< (length candidates) 10) (push tag candidates))
                    (setq unannotated t)))
                (dolist (p (ngit--c-orig-parents c))
                  (unless (gethash (ngit--c-hex p) seen)
                    (puthash (ngit--c-hex p) t seen)
                    (ngit-parse-commit-object repo p)
                    (setq q (ngit--insert-by-date p q))))))
            (let ((best nil) (depth most-positive-fixnum))
              (dolist (tag (nreverse candidates))
                (let ((reachable (ngit-inspect--reachable repo (ngit-commit (aref tag 0)))) (n 0))
                  (dolist (c ordered) (unless (gethash (ngit--c-hex c) reachable) (setq n (1+ n))))
                  (when (< n depth) (setq best tag depth n))))
              (cond (best (ngit--emit (aref best 1)
                                     (if (eq abbrev 0) ""
                                       (concat "-" (number-to-string depth) "-g" (ngit-abbrev repo hex abbrev)))
                                     suffix "\n"))
                    (always (ngit--emit (ngit-abbrev repo hex (and abbrev (max 4 abbrev))) suffix "\n"))
                    (unannotated
                     (ngit--die "fatal: No annotated tags can describe '%s'.\nHowever, there were unannotated tags: try --tags." hex))
                    (t (ngit--die "fatal: No tags can describe '%s'.\nTry --always, or create some tags." hex))))))))
    0)))

(defun ngit-inspect--name-better (new old)
  (or (null old)
      (if (and (aref new 4) (aref old 4))
          (< (+ (aref new 2) (if (> (aref new 1) 0) 65535 0))
             (+ (aref old 2) (if (> (aref old 1) 0) 65535 0)))
        (if (not (eq (aref new 4) (aref old 4))) (aref new 4)
          (let ((nd (+ (aref new 2) (if (> (aref new 1) 0) 65535 0)))
                (od (+ (aref old 2) (if (> (aref old 1) 0) 65535 0))))
            (or (< nd od) (and (= nd od) (< (aref new 3) (aref old 3)))))))))

(defun ngit-inspect--name-string (name)
  (let ((tip (aref name 0)) (gen (aref name 1)))
    (if (= gen 0) tip
      (concat (if (string-suffix-p "^0" tip) (substring tip 0 -2) tip)
              "~" (number-to-string gen)))))

(defun ngit-inspect--name-refs (repo)
  "Sort refs by tag preference and age before propagating their names."
  (let ((refs nil))
    (dolist (r (ngit-list-refs repo))
      (let* ((hex (nth 1 r)) (obj (ngit-read-object repo (ngit-unhex hex)))
             (date (if (eq (car obj) 'tag)
                       (nth 1 (ngit--split-ident
                               (or (ngit-header (ngit-parse-commit (cdr obj)) "tagger") "")))
                     (if (eq (car obj) 'commit)
                         (ngit--commit-date (ngit-parse-commit (cdr obj))) most-positive-fixnum))))
        (push (list r (and (string-prefix-p "refs/tags/" (car r)) t) date) refs)))
    (mapcar #'car
            (sort (nreverse refs)
                  (lambda (a b) (if (not (eq (nth 1 a) (nth 1 b))) (nth 1 a)
                                  (< (nth 2 a) (nth 2 b))))))))

(defun ngit-cmd-name-rev (repo args &optional describe-contains)
  "Implement name-rev for REPO using ARGS.
DESCRIBE-CONTAINS enables the internal filters used by describe --contains."
  (let ((name-only nil) (tags-only nil) (no-undefined nil) (always nil)
        (peel-tag nil) (revs nil) (resolved nil)
        (include-refs nil) (exclude-refs nil) (cutoff most-positive-fixnum)
        (names (make-hash-table :test 'equal)) (exact (make-hash-table :test 'equal)))
    (dolist (a args)
      (cond ((string= a "--name-only") (setq name-only t))
            ((string= a "--tags") (setq tags-only t))
            ((and describe-contains (string= a "--no-undefined")) (setq no-undefined t))
            ((and describe-contains (string= a "--always")) (setq always t))
            ((and describe-contains (string= a "--peel-tag")) (setq peel-tag t))
            ((and describe-contains (string-prefix-p "--refs=" a))
             (push (substring a 7) include-refs))
            ((and describe-contains (string-prefix-p "--exclude=" a))
             (push (substring a 10) exclude-refs))
            ((and (not (equal a "-")) (string-prefix-p "-" a)) (ngit--die "unsupported name-rev option %s" a))
            (t (push a revs))))
    (dolist (rev (nreverse revs))
      (let ((raw (ngit-rev-try repo rev)))
        (cond
         ((not raw)
          (ngit-native-write-stderr (format "Could not get sha1 for %s. Skipping.\n" rev)))
         ((not (ngit-rev-read repo raw))
          (ngit-native-write-stderr (format "Could not get object for %s. Skipping.\n" rev)))
         (t
          (push (cons rev raw) resolved)
          (let ((hex (ngit-rev-lookup-commit repo raw t)))
            (when hex
              (let ((c (ngit-commit hex)))
                (ngit-parse-commit-object repo c)
                (setq cutoff (min cutoff (ngit--c-date c))))))))))
    (setq cutoff (if no-undefined 0 (max 0 (- cutoff 86400))))
    (dolist (r (ngit-inspect--name-refs repo))
      (let* ((tagp (string-prefix-p "refs/tags/" (car r)))
             (hex (nth 1 r)) (obj (ngit-read-object repo (ngit-unhex hex)))
             (deref (eq (car obj) 'tag))
             (date (if deref (nth 1 (ngit--split-ident
                                     (or (ngit-header (ngit-parse-commit (cdr obj)) "tagger") "")))
                     (if (eq (car obj) 'commit)
                         (ngit--commit-date (ngit-parse-commit (cdr obj))) most-positive-fixnum)))
             (tip (cond ((and tagp tags-only name-only) (substring (car r) 10))
                        (tagp (substring (car r) 5))
                        ((string-prefix-p "refs/heads/" (car r)) (substring (car r) 11))
                        (t (substring (car r) 5)))))
        (when (and (or tagp (not tags-only))
                   (or (null include-refs)
                       (seq-some (lambda (p) (ngit-wildmatch p (car r))) include-refs))
                   (not (seq-some (lambda (p) (ngit-wildmatch p (car r))) exclude-refs)))
          (puthash hex tip exact)
          (let ((commit (condition-case nil (ngit-peel repo hex 'commit) (error nil))))
            (when commit
              (let ((todo (list (cons (ngit-commit commit)
                                      (vector (concat tip (if deref "^0" "")) 0 0 date tagp)))))
                (while todo
                  (let* ((entry (pop todo)) (c (car entry)) (name (cdr entry))
                         (old (gethash (ngit--c-hex c) names)))
                    (ngit-parse-commit-object repo c)
                    (when (and (>= (ngit--c-date c) cutoff) (ngit-inspect--name-better name old))
                      (puthash (ngit--c-hex c) name names)
                      (ngit-parse-commit-object repo c)
                      (let ((i 0) (next nil))
                        (dolist (p (ngit--c-orig-parents c))
                          (setq i (1+ i))
                          (push (cons p
                                      (if (= i 1)
                                          (vector (aref name 0) (1+ (aref name 1))
                                                  (1+ (aref name 2)) date tagp)
                                        (vector (concat (let ((s (ngit-inspect--name-string name)))
                                                          (if (string-suffix-p "^0" s) (substring s 0 -2) s))
                                                        "^" (number-to-string i))
                                                0 (+ (aref name 2) 65535) date tagp))) next))
                        (setq todo (append (nreverse next) todo))))))))))))
    (dolist (entry (nreverse resolved))
      (let* ((rev (car entry))
             (raw (cdr entry))
             (raw-object (ngit-read-object repo (ngit-unhex raw)))
             (hex (if (and peel-tag (eq (car raw-object) 'tag))
                      (ngit-peel repo raw 'commit) raw))
             (n (gethash hex names)))
        (unless name-only (ngit--emit rev " "))
        (let ((name (or (and n (ngit-inspect--name-string n)) (gethash hex exact))))
          (when (and no-undefined (null name) (not always))
            (ngit--die "fatal: cannot describe '%s'" hex))
          (unless name (setq name (if always (ngit-abbrev repo hex nil) "undefined")))
          (ngit--emit name "\n"))))
    0))

(provide 'ngit-describe)
;;; ngit-describe.el ends here
