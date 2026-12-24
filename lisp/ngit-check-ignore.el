;;; ngit-check-ignore.el --- Inspect ignore rules -*- lexical-binding: t; -*-

(require 'ngit-cli)
(require 'ngit-add)
(require 'ngit-attr-parse)
(require 'ngit-match)
(require 'ngit-plumbing-config)

(defconst ngit-check-ignore--usage
  "usage: git check-ignore [<options>] <pathname>...
   or: git check-ignore [<options>] --stdin

    -q, --[no-]quiet      suppress progress reporting
    -v, --[no-]verbose    be verbose

    --[no-]stdin          read file names from stdin
    -z                    terminate input and output records by a NUL character
    -n, --[no-]non-matching
                          show non-matching input paths
    --no-index            ignore index when checking
    --index               opposite of --no-index

")

(defun ngit-check-ignore--usage-error (message)
  (ngit-native-write-stderr (concat message "\n" ngit-check-ignore--usage))
  (ngit--die-with 129 ""))

(defun ngit-check-ignore--options (args)
  (let ((options '(("quiet" . quiet) ("verbose" . verbose) ("stdin" . stdin)
                   ("non-matching" . nonmatching) ("no-index" . noindex)
                   ("index" . index)))
        (short '((?q . quiet) (?v . verbose) (?z . nul) (?n . nonmatching)))
        flags paths literal)
    (while args
      (let ((arg (pop args)) key (enable t))
        (cond
         (literal (push arg paths))
         ((equal arg "--") (setq literal t))
         ((equal arg "--end-of-options") (setq literal t))
         ((equal arg "-h")
          (ngit--emit ngit-check-ignore--usage)
          (ngit--die-with 129 ""))
         ((string-prefix-p "--" arg)
          (let* ((equal-sign (string-search "=" arg))
                 (name (substring arg 2 equal-sign))
                 (negative (and (string-prefix-p "no-" name)
                                (not (assoc name options))))
                 (prefix (if negative (substring name 3) name))
                 (candidates
                  (or (let ((exact (assoc prefix options))) (and exact (list exact)))
                      (seq-filter (lambda (known)
                                    (and (or (not negative) (not (eq (cdr known) 'noindex)))
                                         (string-prefix-p prefix (car known))))
                                  options))))
            (cond
             ((null candidates)
              (ngit-check-ignore--usage-error (format "error: unknown option `%s'" name)))
             ((cdr candidates)
              (ngit-check-ignore--usage-error
               (format "error: ambiguous option: %s (could be --%s or --%s)"
                       arg (car (cadr candidates)) (caar candidates))))
             (equal-sign
              (ngit--die-with 129 "error: option `%s' takes no value" name)))
            (setq key (cdar candidates) enable (not negative))
            (when (eq key 'index) (setq key 'noindex enable (not enable)))))
         ((and (> (length arg) 1) (string-prefix-p "-" arg))
          (setq key (cdr (assq (aref arg 1) short)))
          (unless key
            (ngit-check-ignore--usage-error
             (format "error: unknown switch `%c'" (aref arg 1))))
          (when (> (length arg) 2) (push (concat "-" (substring arg 2)) args)))
         (t (push arg paths)))
        (when key (setq flags (if enable (cons key flags) (delq key flags))))))
    (cons flags (nreverse paths))))

(defun ngit-check-ignore--compile (data source base fold)
  "Compile DATA and retain its source, line numbers and displayed patterns."
  (when data
    (let ((number 0) patterns)
      (when (string-prefix-p (unibyte-string 239 187 191) data)
        (setq data (substring data 3)))
      (dolist (line (split-string data "\n"))
        (setq number (1+ number))
        (when (string-suffix-p "\r" line) (setq line (substring line 0 -1)))
        (setq line (ngit--trim-trailing-spaces line))
        (unless (or (equal line "") (string-prefix-p "#" line))
          (let ((pattern (ngit-parse-pattern
                          (if fold (ngit--wm-ascii-fold line) line) base)))
            (aset pattern 3 (vector source (number-to-string number) line))
            (push pattern patterns))))
      (and patterns (ngit-compile-ignore patterns)))))

(defun ngit-check-ignore--read-worktree (repo entries top source base fold)
  (let* ((file (concat top (decode-coding-string source 'utf-8)))
         (data (and (ngit--worktree-nofollow-p file source)
                    (file-regular-p file)
                    (ngit--read-worktree-file file source))))
    (unless data
      (let ((entry (and entries (ngit-index-lookup entries source))))
        (when (and entry (memq 'skip-worktree (aref entry 5)))
          (let ((object (ngit-read-object repo (aref entry 1))))
            (when (eq (car object) 'blob) (setq data (cdr object)))))))
    (ngit-check-ignore--compile data source base fold)))

(defun ngit-check-ignore--global (repo top fold)
  (let* ((configured (ngit-config-get repo "core.excludesfile"))
         (xdg (getenv "XDG_CONFIG_HOME"))
         (global (or configured
                     (expand-file-name "git/ignore"
                                       (if (and xdg (not (equal xdg ""))) xdg
                                         (expand-file-name ".config" (getenv "HOME"))))))
         (local (expand-file-name "info/exclude" (ngit-repo-commondir repo))))
    (delq nil
          (list (ngit-check-ignore--compile
                 (and (file-regular-p local) (ngit--read-file local))
                 (if (string-prefix-p top local) (substring local (length top)) local) "" fold)
                (ngit-check-ignore--compile
                 (let ((file (expand-file-name global top)))
                   (and (file-regular-p file) (ngit--read-file file)))
                 (if (string-prefix-p "~" global) (expand-file-name global) global) "" fold)))))

(defun ngit-check-ignore--path (repo entries raw)
  (let ((arg (decode-coding-string raw 'utf-8)))
    (when (equal arg "")
      (ngit--die "fatal: empty string is not a valid pathspec. please use . instead if you meant to match all paths"))
    (let* ((item (ngit-pathspec-compile repo arg))
           (path (cond (item (aref item 0))
                       ((equal arg ":") "")
                       (t (ngit--pathspec-item repo arg))))
           (trailing (if item (aref item 5) (string-suffix-p "/" arg)))
           (start 0) slash unsupported)
      (when item
        (dolist (field '((1 . "'literal'") (2 . "'glob'") (3 . "'icase'")
                         (4 . "'exclude' (mnemonic: '!')") (8 . "'attr'")))
          (when (and (aref item (car field))
                     (not (and (= (car field) 1) (equal (getenv "GIT_LITERAL_PATHSPECS") "1"))))
            (push (cdr field) unsupported)))
        (when unsupported
          (ngit--die "fatal: %s: pathspec magic not supported by this command: %s"
                     arg (mapconcat #'identity (nreverse unsupported) ", "))))
      (while (and (<= start (length path))
                  (setq slash (or (string-search "/" path start)
                                  (and trailing (length path)))))
        (let* ((parent (substring path 0 slash))
               (entry (and entries (< slash (length path)) (ngit-index-lookup entries parent)))
               (stat (ngit-wt-lstat parent)))
          (when (and entry (= (aref entry 2) ngit-mode-gitlink))
            (ngit--die "fatal: Pathspec '%s' is in submodule '%s'" arg
                       (decode-coding-string parent 'utf-8)))
          (when (and stat (= (logand (aref stat 0) ngit-s-ifmt) ngit-s-iflnk))
            (ngit--die "fatal: pathspec '%s' is beyond a symbolic link" arg)))
        (setq start (1+ slash)))
      (cons path trailing))))

(defun ngit-check-ignore--match (stack path start dir)
  (let (match)
    (while (and stack (not match))
      (setq match (ngit--compiled-match (pop stack) path start dir)))
    match))

(defun ngit-check-ignore--find (path trailing context)
  (let* ((top (aref context 0))
         (entries (aref context 1))
         (fold (aref context 2))
         (stack (aref context 3))
         (cache (aref context 4))
         (repo (aref context 5))
         (lookup (if fold (ngit--wm-ascii-fold path) path))
         (entry (and entries (ngit-index-lookup entries path)))
         (start 0) match slash)
    (unless (or (equal path "")
                (and entries
                     (or (and entry (or (not trailing) (= (aref entry 2) ngit-mode-gitlink)))
                         (ngit-index-dir-p entries (concat path "/")))))
      (while (and (not match) (setq slash (string-search "/" path start)))
        (let* ((prefix (substring lookup 0 slash))
               (base (substring path 0 (1+ slash)))
               (parent (ngit-check-ignore--match stack prefix start t)))
          (if (and parent (not (memq 'negative (aref parent 1))))
              (setq match parent)
            (let* ((rules (gethash base cache 'unread))
                   (source (concat base ".gitignore")))
              (when (eq rules 'unread)
                (setq rules (ngit-check-ignore--read-worktree
                             repo entries top source (substring lookup 0 (1+ slash)) fold))
                (puthash base rules cache))
              (when rules (push rules stack))))
          (setq start (1+ slash))))
      (or match
          (let ((stat (and (not trailing) (ngit-wt-lstat path))))
            (ngit-check-ignore--match stack lookup start
                                      (or trailing (and stat (= (logand (aref stat 0) ngit-s-ifmt)
                                                                 ngit-s-ifdir)))))))))

(defun ngit-check-ignore--emit (raw match flags)
  (let ((verbose (memq 'verbose flags)))
    (unless (memq 'quiet flags)
      (if verbose
          (let* ((fields (and match (aref match 3)))
                 (source (if fields (aref fields 0) ""))
                 (line (if fields (aref fields 1) ""))
                 (pattern (if fields (aref fields 2) "")))
            (if (memq 'nul flags)
                (ngit--emit source "\0" line "\0" pattern "\0" raw "\0")
              (ngit--emit (ngit-quote-path source) ":" line ":" pattern "\t"
                          (ngit-quote-path raw) "\n")))
        (ngit--emit (if (memq 'nul flags) raw (ngit-quote-path raw))
                    (if (memq 'nul flags) "\0" "\n"))))))

(defun ngit-cmd-check-ignore (repo args)
  (let* ((parsed (ngit-check-ignore--options args))
         (flags (car parsed)) (paths (cdr parsed))
         (stdin (memq 'stdin flags)) (nul (memq 'nul flags))
         (verbose (memq 'verbose flags)) (quiet (memq 'quiet flags))
         (nonmatching (memq 'nonmatching flags))
         (top (ngit-repo-toplevel repo)) found)
    (unless top (ngit--die "fatal: this operation must be run in a work tree"))
    (cond
     ((and nul (not stdin)) (ngit--die "fatal: -z only makes sense with --stdin"))
     ((and stdin paths) (ngit--die "fatal: cannot specify pathnames with --stdin"))
     ((and (not stdin) (not paths)) (ngit--die "fatal: no path specified"))
     ((and quiet (cdr paths)) (ngit--die "fatal: --quiet is only valid with a single pathname"))
     ((and quiet verbose) (ngit--die "fatal: cannot have both --quiet and --verbose"))
     ((and nonmatching (not verbose))
      (ngit--die "fatal: --non-matching is only valid with --verbose")))
    (setq top (file-name-as-directory top))
    (dolist (entry (ngit-config-entries repo))
      (ngit-plumbing-config--entry entry "check-ignore"))
    (ngit-wt-setup top)
    (let* ((entries (unless (memq 'noindex flags) (ngit-index-entries repo)))
           (fold (ngit-config-bool repo "core.ignorecase" nil))
           (root (ngit-check-ignore--read-worktree repo entries top ".gitignore" "" fold))
           (stack (ngit-check-ignore--global repo top fold))
           (context (vector top entries fold (if root (cons root stack) stack)
                            (make-hash-table :test 'equal) repo)))
      (let ((report (lambda (raw path)
                    (let* ((match (ngit-check-ignore--find (car path) (cdr path) context))
                           (selected (and match (or verbose (not (memq 'negative (aref match 1)))))))
                      (when selected (setq found t))
                      (when (or selected nonmatching)
                        (ngit-check-ignore--emit raw (and selected match) flags))))))
        (if stdin
            (ngit-native-map-stdin-records
             (if nul "\0" "\n")
             (lambda (raw)
               (when (and (not nul) (string-prefix-p "\"" raw))
                 (let ((parsed (ngit--attr-unquote raw)))
                   (unless parsed (ngit--die "fatal: line is badly quoted"))
                   (setq raw (car parsed))))
               (funcall report raw (ngit-check-ignore--path repo entries raw))
               (ngit--flush)))
          (let* ((raws (mapcar #'ngit-refname-bytes paths))
                 (normalized (mapcar (lambda (raw) (ngit-check-ignore--path repo entries raw)) raws)))
            (while raws (funcall report (pop raws) (pop normalized)))))))
    (if found 0 1)))

(provide 'ngit-check-ignore)
;;; ngit-check-ignore.el ends here
