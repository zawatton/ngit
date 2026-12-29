;;; ngit-describe.el --- names and revision inspection -*- lexical-binding: t; -*-

;;; Commentary:
;; Revision inspection using the same commit parser and walker as log.

;;; Code:

(require 'ngit-log)

(declare-function ngit--parse-approxidate "ngit-date" (s &optional careful))
(declare-function ngit-worktree-heads-add "ngit-worktree-heads" (repo flags pending))

(defvar ngit-inspect--pending nil)
(defvar ngit-inspect--grep nil)
(defvar ngit-inspect--unrecognized-command nil)
(defvar ngit-inspect--object-directories nil)

(defvar ngit-inspect--implicit-separator nil
  "Whether the caller added the \"--\" of `ngit-inspect--walk' itself.")

(defvar ngit-inspect--default-head t
  "Whether `ngit-inspect--walk' starts at HEAD when no revision is given.")

(defvar ngit-inspect--boundary nil
  "Non-nil to have `ngit-inspect--walk' return boundary commits too.")

(defun ngit-inspect--walk (repo args &optional require-revision)
  "Return commits selected by revision ARGS, preserving revision.c order."
  (setq ngit--rv-repo repo ngit--rv-commits nil ngit--rv-limited nil
        ngit--rv-first-parent nil ngit--rv-paths nil ngit--rv-dense t
        ngit--rv-simplify-history t ngit--rv-rewrite-parents nil ngit--rv-topo nil
        ngit--rv-max-age nil ngit--rv-min-age nil ngit--rv-min-parents 0
        ngit--rv-max-parents -1 ngit--rv-grep ngit-inspect--grep ngit--rv-max-count -1
        ngit--rv-skip 0 ngit--rv-reverse nil ngit--rv-no-walk nil
        ngit--rv-left-right nil ngit--rv-side nil ngit--rv-cherry nil
        ngit--rv-author-date-order nil
        ngit--rv-boundary ngit-inspect--boundary)
  (let ((pending nil) (seen nil) (flags 0) (commits nil) (c nil) (graph nil)
        (cherry-pick-option nil) (cherry-mark-option nil) (single-worktree nil)
        (no-walk nil) (literal nil))
    (while args
      (let* ((a (pop args)) (v nil))
        (ngit--revision-option-case a literal
            (setq ngit--rv-paths (ngit--log-pathspec repo args) args nil)
         ((string= a "--all")
          (setq seen t pending (ngit--add-refs repo "refs/" nil flags pending))
          (let ((h (ngit-resolve-ref repo "HEAD")))
            (when h (push (cons (ngit-commit h) flags) pending)))
          ;; revision.c: --all also takes the other worktrees' HEADs
          ;; (other_head_refs) unless --single-worktree came before it.
          (unless single-worktree
            (require 'ngit-worktree-heads)
            (setq pending (ngit-worktree-heads-add repo flags pending))))
         ((string-match "\\`--\\(branches\\|tags\\|remotes\\)\\(?:=\\(.*\\)\\)?\\'" a)
          (setq seen t pending
                (ngit--add-refs repo (concat "refs/" (if (equal (match-string 1 a) "branches")
                                                        "heads" (match-string 1 a)) "/")
                                (match-string 2 a) flags pending t)))
         ((setq v (ngit--log-opt-value a "--skip" args))
          (setq ngit--rv-skip (string-to-number (car v)) args (cdr v)))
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
         ((or (string= a "--no-walk") (string-prefix-p "--no-walk=" a))
          (setq no-walk (ngit--no-walk-option a pending))
          (unless no-walk
            (require 'ngit-cli-options)
            (ngit-cli-options--usage-error "rev-list" "error: invalid argument to --no-walk")))
         ((string= a "--do-walk") (setq no-walk nil))
         ((string= a "--parents") (setq ngit--rv-rewrite-parents t))
         ((string= a "--first-parent") (setq ngit--rv-first-parent t))
         ((string= a "--topo-order")
          (setq ngit--rv-author-date-order nil ngit--rv-topo 'graph))
         ((string= a "--date-order")
          (setq ngit--rv-author-date-order nil ngit--rv-topo 'date))
         ((string= a "--author-date-order")
          (setq ngit--rv-author-date-order t ngit--rv-topo 'date))
         ((string= a "--no-merges") (setq ngit--rv-max-parents 1))
         ((string= a "--merges") (setq ngit--rv-min-parents 2))
         ((string= a "--full-history") (setq ngit--rv-simplify-history nil))
         ((string= a "--dense") (setq ngit--rv-dense t))
         ((string= a "--sparse") (setq ngit--rv-dense nil))
         ((string= a "--no-min-parents") (setq ngit--rv-min-parents 0))
         ((string= a "--no-max-parents") (setq ngit--rv-max-parents -1))
         ((string-prefix-p "--min-parents=" a)
          (setq ngit--rv-min-parents (ngit--log-count-value (substring a 14))))
         ((string-prefix-p "--max-parents=" a)
          (setq ngit--rv-max-parents (ngit--log-count-value (substring a 14))))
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
         ((string-match "\\`-n?\\([0-9]+\\)\\'" a)
          (setq ngit--rv-max-count (string-to-number (match-string 1 a))))
         (t
          (when (and (not literal) (string-prefix-p "-" a)
                     (or require-revision ngit-inspect--unrecognized-command))
            (require 'ngit-cli-options)
            (if ngit-inspect--unrecognized-command
                (ngit-cli-options--usage-error ngit-inspect--unrecognized-command
                                               "error: unrecognized argument: %s" a)
              (ngit-cli-options--option-error "rev-list" a nil)))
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

(defvar ngit-inspect--decide nil
  "When set, a function of (HEX PATH TYPE) choosing what rev-list prints.
It returns t to print, `skip' to stay silent, or `missing' for an object
that must not be read.  See ngit-rev-list-filter.el.")

(autoload 'ngit-rev-list-filter-run "ngit-rev-list-filter")

(defun ngit-inspect--objects (repo hex path seen emit)
  "Visit a tree and its blobs in list-objects.c order, once per object."
  (unless (gethash hex seen)
    (puthash hex t seen)
    (let ((choice (or (not ngit-inspect--decide)
                      (funcall ngit-inspect--decide hex path nil))))
      (cond ((not (eq choice t)))
            ((functionp emit) (funcall emit hex path))
            (emit
             (let ((nl (string-search "\n" path)))
               (ngit--emit hex " " (if nl (substring path 0 nl) path) "\n"))))
    (let ((obj (if (eq choice 'missing) '(blob . "")
                 (ngit-read-object repo (ngit-unhex hex)))))
      (when (eq (car obj) 'tree)
        (dolist (e (ngit-parse-tree (cdr obj)))
          (let ((name (concat path (if (string= path "") "" "/") (nth 1 e))))
            (when (and (not (string= (car e) "160000"))
                       (or (not emit) (not ngit--rv-paths)
                           (if (string= (car e) "40000")
                               (ngit-inspect--directory-selected name)
                             (ngit--log-path-class name nil nil))))
              (ngit-inspect--objects repo (ngit-hex (nth 2 e)) name seen emit)))))))))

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
    (while (and args (not (ngit--option-stop-p (car args))))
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
  (if (and (not ngit-inspect--decide)
           (seq-some (lambda (a) (and (> (length a) 8)
                                      (or (string-prefix-p "--filter" a)
                                          (string-prefix-p "--missing=" a)
                                          (equal a "--exclude-promisor-objects"))))
                     args))
      (ngit-rev-list-filter-run repo args)
    (ngit-inspect--rev-list repo args)))

(defun ngit-inspect--rev-list (repo args)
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
         (walk-args (append (remove "--objects" (remove "--count" option-args))
                            (nthcdr (length option-args) args)))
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
          (when (or (not ngit-inspect--decide)
                    (eq (funcall ngit-inspect--decide (ngit--c-hex c) nil 'commit) t))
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
                  (puthash hex t seen)
                  (when (or (not ngit-inspect--decide)
                            (eq (funcall ngit-inspect--decide hex nil 'tag) t))
                    (ngit--emit hex " " name "\n")))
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

(defun ngit-inspect--stdin-tty-p ()
  "Test stdin with Linux TCGETS, without consuming any input."
  (if (ngit-windows-p)
      (/= 0 (ngit-win-call "ucrtbase.dll" "_isatty" 0))
    (ngit-native--with-memory (memory 64)
      (= (syscall-direct 16 0 #x5401 (nl-ffi-memory-address memory) 0 0 0) 0))))

(declare-function ngit-shortlog-run "ngit-shortlog" (repo args))

(defun ngit-cmd-shortlog (repo args)
  (require 'ngit-shortlog)
  (ngit-shortlog-run repo args))

(declare-function ngit-describe-run "ngit-describe-search" (repo args))

(defun ngit-cmd-describe (repo args)
  (require 'ngit-describe-search)
  (ngit-describe-run repo args))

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
    (dolist (r (seq-filter (lambda (r) (ngit-object-exists-p repo (ngit-unhex (nth 1 r))))
                           (ngit-list-refs repo)))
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

(defun ngit-inspect--subpath-match (ref pattern)
  "Git's subpath_matches: `full' when PATTERN matches all of REF, `suffix'
when it matches only what follows one of REF's slashes, else nil."
  (if (ngit-wildmatch pattern ref) 'full
    (let ((start 0) slash found)
      (while (and (not found) (setq slash (string-search "/" ref start)))
        (setq start (1+ slash)
              found (ngit-wildmatch pattern (substring ref start))))
      (and found 'suffix))))

(defun ngit-inspect--name-annotate (text name-only naming)
  "Emit TEXT with the names of the objects in it.
NAMING returns the name of a hexadecimal object name, or nil.  A name follows
the object name in parentheses or, with NAME-ONLY, takes its place."
  (let ((at 0) (i 0) (run 0) (size (length text)))
    (while (< i size)
      (setq run (if (string-match-p "[0-9a-f]" (substring text i (1+ i))) (1+ run) 0)
            i (1+ i))
      (when (and (= run ngit-hash-hex)
                 (or (= i size) (not (string-match-p "[0-9a-f]" (substring text i (1+ i))))))
        (setq run 0)
        (let ((name (funcall naming (substring text (- i ngit-hash-hex) i))))
          (when name
            (ngit--emit (substring text at (if name-only (- i ngit-hash-hex) i))
                        (if name-only name (concat " (" name ")")))
            (setq at i)))))
    (ngit--emit (substring text at) "\n")))

(defun ngit-cmd-name-rev (repo args &optional describe-contains)
  "Implement name-rev for REPO using ARGS.
DESCRIBE-CONTAINS makes --no-undefined, which `describe --contains' passes,
ignore the date cutoff."
  (let ((name-only nil) (tags-only nil) (all-refs nil) (stdin nil) (no-undefined nil) (always nil)
        (peel-tag nil) (revs nil) (resolved nil)
        (include-refs nil) (exclude-refs nil) (literal nil) (cutoff most-positive-fixnum)
        (names (make-hash-table :test 'equal)) (exact (make-hash-table :test 'equal)))
    (while args
      (let ((a (pop args)))
        (cond (literal (push a revs))
              ((ngit--option-stop-p a) (setq literal t))
              ((string= a "-h") (ngit--option-help "name-rev"))
              ((string= a "--name-only") (setq name-only t))
              ((string= a "--no-name-only") (setq name-only nil))
              ((string= a "--tags") (setq tags-only t))
              ((string= a "--no-tags") (setq tags-only nil))
              ((string= a "--all") (setq all-refs t))
              ((string= a "--no-all") (setq all-refs nil))
              ((string= a "--annotate-stdin") (setq stdin t))
              ((string= a "--no-annotate-stdin") (setq stdin nil))
              ((string= a "--stdin")
               (setq stdin t)
               (ngit-native-write-stderr
                (concat "warning: --stdin is deprecated. Please use --annotate-stdin instead, which is functionally equivalent.\n"
                        "This option will be removed in a future release.\n")))
              ((string= a "--undefined") (setq no-undefined nil))
              ((string= a "--no-undefined") (setq no-undefined t))
              ((string= a "--always") (setq always t))
              ((string= a "--no-always") (setq always nil))
              ((string= a "--peel-tag") (setq peel-tag t))
              ((string= a "--no-peel-tag") (setq peel-tag nil))
              ((string= a "--no-refs") (setq include-refs nil))
              ((string= a "--no-exclude") (setq exclude-refs nil))
              ((string-match "\\`--\\(refs\\|exclude\\)\\(=\\|\\'\\)" a)
               (let* ((option (match-string 1 a))
                      (value (cond ((equal (match-string 2 a) "=") (substring a (match-end 0)))
                                   (args (pop args))
                                   (t (ngit--die-with 129 "error: option `%s' requires a value" option)))))
                 (if (equal option "refs")
                     (push (ngit-refname-bytes value) include-refs)
                   (push (ngit-refname-bytes value) exclude-refs))))
              ((and (not (equal a "-")) (string-prefix-p "-" a))
               (ngit--option-error "name-rev" a "error: unknown option `%s'"
                                   (if (string-prefix-p "--" a)
                                       (substring a 2) (substring a 1)))
               (ngit--die-with 129 ""))
              (t (push a revs)))))
    (when (> (+ (if all-refs 1 0) (if stdin 1 0) (if revs 1 0)) 1)
      (require 'ngit-cli-usage)
      (ngit-native-write-stderr (concat "error: Specify either a list, or --all, not both!\n"
                                        (ngit-cli--usage-text "name-rev")))
      (ngit--die-with 129 ""))
    (dolist (rev (nreverse revs))
      (let ((raw (ngit-rev-try repo rev)))
        (cond
         ((not raw)
          (ngit-native-write-stderr (format "Could not get sha1 for %s. Skipping.\n" rev)))
         ((not (ngit-rev-read repo raw))
          (ngit-native-write-stderr (format "Could not get object for %s. Skipping.\n" rev)))
         (t
          (let ((hex (ngit-rev-lookup-commit repo raw t)))
            (if (and peel-tag (not hex))
                (ngit-native-write-stderr (format "Could not get commit for %s. Skipping.\n" rev))
              (push (cons rev (if peel-tag hex raw)) resolved))
            (when hex
              (let ((c (ngit-commit hex)))
                (ngit-parse-commit-object repo c)
                (setq cutoff (min cutoff (ngit--c-date c))))))))))
    (setq cutoff (if (or all-refs stdin (and no-undefined describe-contains)) 0 (max 0 (- cutoff 86400))))
    (dolist (r (ngit-inspect--name-refs repo))
      (let* ((tagp (string-prefix-p "refs/tags/" (car r)))
             (hex (nth 1 r)) (obj (ngit-read-object repo (ngit-unhex hex)))
             (deref (eq (car obj) 'tag))
             (date (if deref (nth 1 (ngit--split-ident
                                     (or (ngit-header (ngit-parse-commit (cdr obj)) "tagger") "")))
                     (if (eq (car obj) 'commit)
                         (ngit--commit-date (ngit-parse-commit (cdr obj))) most-positive-fixnum)))
             (matches (mapcar (lambda (p) (ngit-inspect--subpath-match (car r) p))
                              include-refs))
             (tip (cond ((memq 'suffix matches) (ngit-shorten-ref repo (car r)))
                        ((and tagp tags-only name-only) (substring (car r) 10))
                        (tagp (substring (car r) 5))
                        ((string-prefix-p "refs/heads/" (car r)) (substring (car r) 11))
                        (t (substring (car r) 5)))))
        (when (and (or tagp (not tags-only))
                   (or (null include-refs) (delq nil (copy-sequence matches)))
                   (not (seq-some (lambda (p) (ngit-inspect--subpath-match (car r) p))
                                  exclude-refs)))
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
    (let ((naming (lambda (hex)
                    (let ((n (gethash hex names)))
                      (or (and n (ngit-inspect--name-string n)) (gethash hex exact)))))
          (seen (make-hash-table :test 'equal)))
      (when all-refs
        ;; Every commit read on the way has a line: the named ones, and the
        ;; tips and their parents.
        (let ((add (lambda (hex)
                     (unless (gethash hex seen) (puthash hex t seen) (push (cons hex hex) resolved)))))
          (dolist (r (ngit-inspect--name-refs repo))
            (let ((hex (nth 1 r)) (type nil) (tagged nil))
              (while (eq (setq type (car (ngit-read-object repo (ngit-unhex hex)))) 'tag)
                (setq hex (ngit-header (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex hex)))) "object")
                      tagged t))
              (when (eq type 'commit)
                (funcall add hex)
                (unless (and tagged (not (gethash hex names)))
                  (let ((c (ngit-commit hex)))
                    (ngit-parse-commit-object repo c)
                    (dolist (p (ngit--c-orig-parents c)) (funcall add (ngit--c-hex p))))))))
          (maphash (lambda (hex _) (funcall add hex)) names)))
      (when stdin
        (dolist (line (let ((lines (split-string (ngit-native-read-stdin) "\n")))
                        (if (equal (car (last lines)) "") (butlast lines) lines)))
          (ngit-inspect--name-annotate
           line name-only (lambda (hex) (let ((name (funcall naming hex))) (and name (ngit-refname-text name)))))))
      (dolist (entry (nreverse resolved))
        (let* ((raw (cdr entry))
               (hex (if (and peel-tag (eq (car (ngit-read-object repo (ngit-unhex raw))) 'tag))
                        (ngit-peel repo raw 'commit) raw))
               (name (funcall naming hex)))
          (unless name-only (ngit--emit (car entry) " "))
          (unless name
            (setq name (cond ((not no-undefined) "undefined")
                             (always (ngit-abbrev repo hex nil))
                             (t (ngit--die "fatal: cannot describe '%s'" hex)))))
          (ngit--emit (ngit-refname-text name) "\n"))))
    0))

(provide 'ngit-describe)
;;; ngit-describe.el ends here
