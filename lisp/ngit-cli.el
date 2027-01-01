;;; ngit-cli.el --- git-compatible read-only commands -*- lexical-binding: t; -*-

;;; Commentary:

;; Command implementations whose stdout is meant to be byte-identical to
;; git's for the supported options: rev-parse, symbolic-ref, cat-file,
;; ls-tree; log lives in ngit-log.el.  `ngit-main' dispatches a
;; git-style argument list and returns the process exit status.

;;; Code:

(require 'ngit-rev)
(require 'ngit-paths
         (expand-file-name "ngit-paths.el"
                           (file-name-directory
                            (or (and (boundp 'byte-compile-current-file)
                                     byte-compile-current-file)
                                load-file-name buffer-file-name))))

(defvar ngit--out nil "Reversed list of pending output strings.")

(defun ngit--emit (&rest strings)
  (dolist (s strings) (push s ngit--out)))

(defvar ngit--out-externals nil
  "Output captured from external diffs, which marker lines stand for.")
(declare-function ngit-diff-helper-expand "ngit-diff-helper" (text &optional divert))

(defun ngit--flush ()
  (when ngit--out
    (let ((text (apply #'concat (nreverse ngit--out))))
      ;; NeLisp's `princ' writes a raw byte inside a multibyte string in its
      ;; internal two-byte form, so hand it bytes.
      (princ (ngit-refname-bytes
              (if ngit--out-externals (ngit-diff-helper-expand text) text))))
    (setq ngit--out nil)))

(defun ngit--collect-output (fn render)
  "Call FN and return RENDER of the list of strings it emitted.
After an error, emit that much before signalling it again: git has
already written what precedes the failure."
  (let ((failure nil) (parts nil))
    (let ((ngit--out nil))
      (condition-case err (funcall fn)
        (error (setq failure err)))
      (setq parts (nreverse ngit--out)))
    (let ((text (funcall render parts)))
      (when failure
        (ngit--emit text)
        (signal (car failure) (cdr failure)))
      text)))

(defvar ngit-i18n-option)
(defvar ngit-i18n--cache)
(defvar ngit-i18n-writing)

(defun ngit-cli--encoding-option (command args)
  "Record the --encoding of COMMAND and return ARGS without it."
  (if (not (and (member command '("log" "show" "rev-list" "diff-tree" "format-patch"
                                  "shortlog" "blame" "annotate" "reflog" "stash"
                                  "whatchanged"))
                (seq-some (lambda (arg) (string-prefix-p "--encoding" arg)) args)))
      args
    (let (kept)
      (while args
        (let ((arg (pop args)))
          (cond ((equal arg "--") (setq kept (nconc (reverse args) (cons arg kept)) args nil))
                ((and (equal arg "--encoding") args) (setq ngit-i18n-option (pop args)))
                ((string-prefix-p "--encoding=" arg) (setq ngit-i18n-option (substring arg 11)))
                (t (push arg kept)))))
      (when (equal ngit-i18n-option "none") (setq ngit-i18n-option ""))
      (nreverse kept))))

(defun ngit--die (fmt &rest args)
  (signal 'ngit-fatal (list (apply #'format fmt args))))

(defun ngit--die-with (status fmt &rest args)
  "Like `ngit--die' but exit with STATUS (e.g. 129 for usage errors)."
  (signal 'ngit-fatal (list (apply #'format fmt args) status)))

(defun ngit--subcommand-error (subcommand usage)
  "Report a missing or unknown SUBCOMMAND followed by USAGE on stderr."
  (ngit-native-write-stderr
   (concat (if subcommand (format "error: unknown subcommand: `%s'\n" subcommand)
             "error: need a subcommand\n")
           usage))
  (ngit--die-with 129 ""))

(declare-function ngit-cli-options--option-error "ngit-cli-options"
                  (command arg fmt &rest args))
(declare-function ngit-cli-options--missing-option-value "ngit-cli-options"
                  (command arg))
(declare-function ngit-cli-options--known-option-p "ngit-cli-options"
                  (command arg))
(declare-function ngit-cli--usage-text "ngit-cli-usage" (command))
(declare-function ngit-cli--usage-stream "ngit-cli-usage" (command))
(declare-function ngit-cli--completion-option-names "ngit-cli-usage" (command))

(defun ngit--option-error (command arg fmt &rest args)
  "Report ARG as an invalid option for COMMAND using Git's usage text."
  (require 'ngit-cli-options)
  (apply #'ngit-cli-options--option-error command arg fmt args))

(defvar ngit-cli--option-retry-args nil
  "Argv of the command being re-run with expanded long-option prefixes.")
(defvar ngit-cli--unexpanded-option-args nil
  "Original argv during a retry with expanded option prefixes.")
(defvar ngit-cli--option-dispatch-command nil
  "Name of the command whose parser may request a prefix retry.")


(defun ngit-cli--option-retry-label (command args)
  "Return the option parser label for COMMAND and ARGS."
  (unless (member command '("add" "commit" "rm" "mv" "status" "reset"
                            "restore" "switch" "checkout" "branch" "tag"
                            "clean" "column" "check-mailmap" "for-each-repo" "request-pull" "name-rev" "help" "diagnose" "bugreport" "replace" "grep" "blame" "describe" "for-each-ref" "cat-file"
                            "ls-files" "ls-tree" "config" "init" "worktree"
                            "remote" "merge" "merge-tree" "rebase" "fetch" "push" "clone"
                            "stash" "diff" "symbolic-ref" "refs" "fast-export" "maintenance"))
    (setq command nil))
  (when (and (equal command "diff") (equal (car args) "--no-index"))
    (setq command "diff --no-index"))
  (let* ((sub (and (member command '("stash" "config" "remote" "worktree" "refs" "maintenance"))
                   (car args)))
         (label (and sub (concat command " " sub))))
    (cond
     ((and label
           (member label '("stash push" "stash apply"
                             "stash pop" "stash drop" "config get" "config list"
                             "config set" "config unset" "config rename-section"
                             "config remove-section" "config edit" "remote add"
                             "remote remove" "remote rename" "remote get-url"
                             "remote set-url" "worktree add" "worktree list"
                             "worktree remove" "worktree prune" "refs verify" "refs migrate"
                             "maintenance run" "maintenance register" "maintenance unregister"
                             "diff --no-index")))
      label)
     ((and (equal command "stash") (member sub '("show" "list"))) nil)
     ((equal command "stash") "stash push")
     (t command))))

(defun ngit--option-missing (command arg)
  "Report the required value for ARG missing from COMMAND."
  (require 'ngit-cli-options)
  (ngit-cli-options--missing-option-value command arg))

(defun ngit--option-help (command)
  "Emit COMMAND's Git usage stream and stop with status 129."
  (require 'ngit-cli-usage)
  (let ((usage (ngit-cli--usage-text command)))
    (when usage
      (if (eq (ngit-cli--usage-stream command) 'stdout)
          (princ usage)
        (ngit-native-write-stderr usage)))
    (ngit--die-with 129 "")))

(declare-function ngit-cli-options--short-options "ngit-cli-options"
                  (args command flags required optional keep-unknown))

(defsubst ngit--end-of-options-p (arg)
  (equal arg "--end-of-options"))

(defsubst ngit--option-stop-p (arg)
  (or (equal arg "--") (ngit--end-of-options-p arg)))

(defmacro ngit--revision-option-case (arg literal separator &rest clauses)
  "Parse revision options until the marker, leaving the final clause for operands."
  (declare (indent 3))
  `(cond
    ((equal ,arg "--") ,separator)
    ((and (not ,literal) (ngit--end-of-options-p ,arg)) (setq ,literal t))
    ((and (not ,literal)
          (cond ,@(mapcar (lambda (clause) (append clause '(t))) (butlast clauses)))))
    ,(car (last clauses))))

(defun ngit--short-options (args command flags required optional &optional keep-unknown)
  "Expand the leading short-option cluster in ARGS when needed.
COMMAND, FLAGS, REQUIRED, OPTIONAL, and KEEP-UNKNOWN follow the shared
ngit short-option contract."
  (let ((arg (car args)))
    (if (and (stringp arg) (> (length arg) 2)
             (= (aref arg 0) ?-) (/= (aref arg 1) ?-))
        (progn
          (require 'ngit-cli-options)
          (ngit-cli-options--short-options
           args command flags required optional keep-unknown))
      args)))

(define-error 'ngit-fatal "ngit fatal error")

(declare-function ngit-config-get "ngit-config")
(declare-function ngit-config-entries "ngit-config")
(declare-function ngit-config-abbrev "ngit-config")
(defvar ngit--config-cache nil)

(defun ngit--color-option-p (a)
  "Non-nil when A is --color, --color=WHEN or --no-color."
  (or (string= a "--color") (string-prefix-p "--color=" a) (string= a "--no-color")))

(defvar ngit-diff--palette nil
  "Configured colors as (SLOT . ESCAPE); see `ngit-diff-slot'.")
(defvar ngit-diff--ws-error-default nil
  "A list holding the kinds diff.wsErrorHighlight selects, or nil when unset.")
(declare-function ngit-diff-palette-load "ngit-diff-palette" (entries history))

(defconst ngit-diff--default-palette
  '((context . "") (meta . "\e[1m") (frag . "\e[36m") (func . "")
    (old . "\e[31m") (new . "\e[32m") (commit . "\e[33m") (whitespace . "\e[41m")
    (decorate-branch . "\e[1;32m") (decorate-remotebranch . "\e[1;31m")
    (decorate-tag . "\e[1;33m") (decorate-stash . "\e[1;35m")
    (decorate-head . "\e[1;36m") (decorate-grafted . "\e[1;34m")))

(defun ngit-diff-slot (slot)
  "The escape sequence for color SLOT, possibly empty."
  (cdr (or (assq slot ngit-diff--palette) (assq slot ngit-diff--default-palette))))

(defun ngit-diff-load-colors (repo &optional history)
  "Read REPO's color.diff, diff.wsErrorHighlight and, for HISTORY, color.decorate.
A bad value is fatal even when nothing is colored, as in Git."
  (let ((entries (ngit-config-entries repo)) (found nil))
    (dolist (entry entries)
      (let ((key (car entry)))
        (when (or (string-prefix-p "color.d" key) (string-prefix-p "diff.color." key)
                  (string= key "diff.wserrorhighlight"))
          (setq found t))))
    (let ((loaded (and found (progn (require 'ngit-diff-palette)
                                    (ngit-diff-palette-load entries history)))))
      (setq ngit-diff--palette (car loaded)
            ngit-diff--ws-error-default (cdr loaded)))))

(defun ngit--diff-color (repo args)
  "Whether diff output colors: the last color option in ARGS, else
color.diff, else color.ui.  Output is never a terminal here, so only
\"always\" colors, as with git writing to a pipe."
  (let ((value (or (ngit-config-get repo "color.diff") (ngit-config-get repo "color.ui")))
        (end nil))
    (dolist (a args)
      (cond (end)
            ((ngit--option-stop-p a) (setq end t))
            ((ngit--color-option-p a)
             (setq value (cond ((string= a "--color") "always")
                               ((string= a "--no-color") "never")
                               (t (substring a 8))))
             (unless (member value '("always" "never" "auto"))
               (ngit--die-with 129 "error: option `color' expects \"always\", \"auto\", or \"never\"")))))
    (equal value "always")))

;;;; Abbreviation

(defvar ngit--default-abbrev nil)
(defvar ngit--default-abbrev-context nil
  "Config-cache identity used by `ngit--default-abbrev'.")

(defun ngit-default-abbrev (repo)
  "Git's configured or automatic abbreviation length for REPO."
  (unless (and ngit--config-cache (eq (car ngit--config-cache) repo))
    (ngit-config-entries repo))
  (if (eq ngit--default-abbrev-context ngit--config-cache)
      ngit--default-abbrev
    (let ((configured (ngit-config-abbrev repo)))
      (setq ngit--default-abbrev-context ngit--config-cache
            ngit--default-abbrev
            (if (integerp configured) configured
              (let ((count 0) (msb -1))
                (dolist (p (and repo (ngit-repo-packs repo)))
                  (setq count (+ count (aref p 2))))
                (while (> count 0) (setq count (ash count -1) msb (1+ msb)))
                ;; repo_find_unique_abbrev_r's auto width: ceil(log2(objects)/2), min 7.
                (max 7 (/ (+ msb 2) 2))))))))

(defvar ngit--abbrev-cache (make-hash-table :test 'equal)
  "Unique abbreviations at the default length, by hex name.")
(defvar ngit--abbrev-cache-context nil
  "Repository identity and minimum width represented by `ngit--abbrev-cache'.")

(defun ngit-abbrev-forget ()
  "Drop cached abbreviations after objects were written."
  (setq ngit--default-abbrev nil ngit--default-abbrev-context nil)
  (clrhash ngit--abbrev-cache)
  (ngit-forget-loose-names))

(defun ngit--common-hex-digits (a b &optional start)
  "Number of leading hex digits shared by the binary names A and B.
B's name starts at byte START (default 0), so a pack's name table needs
no substring."
  (let ((i 0) (s (or start 0)) (width ngit-hash-raw))
    (while (and (< i width) (= (aref a i) (aref b (+ s i)))) (setq i (1+ i)))
    (if (= i width)
        (* 2 width)
      (+ (* 2 i) (if (= (/ (aref a i) 16) (/ (aref b (+ s i)) 16)) 1 0)))))

(defun ngit--abbrev-len (repo bin len)
  "git's find_unique_abbrev: LEN extended past the names next to BIN in
each pack and past the loose names sharing its first two bytes.
This runs once per pack for every name `log --format=%h' prints, so
the loop is open-coded: a neighbour whose second byte differs from
BIN's shares at most three digits and is skipped without counting."
  (let ((cur len) (b0 (aref bin 0)) (b1 (aref bin 1))
        (packs (ngit-repo-packs repo))
        (width ngit-hash-raw)
        ;; A neighbour sharing this many digits or more is not counted.
        (top (- ngit-hash-hex 8)))
    (while packs
      (let ((map (ngit--pack-map (car packs))))
        (if map
            (let* ((r (ngit--pack-range (car packs) b0))
                   (names (+ map 1032))
                   ;; A corrupt fanout must not lead past the mapping.
                   (hi (min (cdr r) (aref (car packs) 2))) (lo (min (car r) hi))
                   (pos (ngit--map-lower-bound names lo hi bin width))
                   (next (if (and (< pos hi)
                                  (= 0 (ngit--map-compare (+ names (* width pos)) bin width)))
                             (1+ pos)
                           pos))
                   (prev (1- pos)))
              (when (and (< next hi)
                         (or (< cur 4) (= (ptr-read-u8 (+ names (* width next)) 1) b1)))
                (let ((c (ngit--map-common-hex-digits bin (+ names (* width next)))))
                  (when (and (< c top) (>= c cur)) (setq cur (1+ c)))))
              (when (and (>= prev lo)
                         (or (< cur 4) (= (ptr-read-u8 (+ names (* width prev)) 1) b1)))
                (let ((c (ngit--map-common-hex-digits bin (+ names (* width prev)))))
                  (when (and (< c top) (>= c cur)) (setq cur (1+ c))))))
      (let* ((slice (ngit--pack-slice (car packs) b0))
             (count (/ (length slice) width)))
        (when (> count 0)
          (let* ((pos (ngit--slice-lower-bound slice bin))
                 (next (if (and (< pos count)
                                (eq t (compare-strings slice (* width pos) (+ width (* width pos))
                                                       bin 0 width)))
                           (1+ pos)
                         pos))
                 (prev (1- pos)))
            (when (and (< next count)
                       (or (< cur 4) (= (aref slice (+ (* width next) 1)) b1)))
              (let ((c (ngit--common-hex-digits bin slice (* width next))))
                (when (and (< c top) (>= c cur)) (setq cur (1+ c)))))
            (when (and (>= prev 0)
                       (or (< cur 4) (= (aref slice (+ (* width prev) 1)) b1)))
              (let ((c (ngit--common-hex-digits bin slice (* width prev))))
                (when (and (< c top) (>= c cur)) (setq cur (1+ c))))))))))
      (setq packs (cdr packs)))
    (let* ((hex (ngit-hex bin))
           (rest (substring hex 2))
           (prefix (substring hex 2 4)))
      (dolist (f (gethash prefix (ngit-loose-names repo (substring hex 0 2))))
        (unless (string= f rest)
          (let ((i 2))
            (while (and (< i (- ngit-hash-hex 2)) (= (aref f i) (aref rest i))) (setq i (1+ i)))
            (let ((c (+ 2 i)))
              (when (and (< c top) (>= c cur)) (setq cur (1+ c))))))))
    cur))

(defun ngit-abbrev (repo hex &optional len)
  "Return the shortest unique abbreviation of HEX with at least LEN digits
(default: git's automatic length)."
  (let* ((default (null len))
         (configured (ngit-default-abbrev repo))
         (len (or len configured)))
    (when (and default
               (not (and ngit--abbrev-cache-context
                         (eq (car ngit--abbrev-cache-context) repo)
                         (= (cdr ngit--abbrev-cache-context) len))))
      (clrhash ngit--abbrev-cache)
      (setq ngit--abbrev-cache-context (cons repo len)))
    (or (and default (gethash hex ngit--abbrev-cache))
        (let* ((abbrev (if (or (>= len ngit-hash-hex) (null repo)
                              (>= len (length hex)))
                           hex
                         (substring hex 0 (min ngit-hash-hex (ngit--abbrev-len repo (ngit-unhex hex) len))))))
          (when default (puthash hex abbrev ngit--abbrev-cache))
          abbrev))))

;;;; Path quoting (core.quotePath=true)

(defconst ngit--octal-escapes
  (let ((v (make-vector 256 nil)) (i 0))
    (while (< i 256)
      (aset v i (string ?\\ (+ ?0 (ash i -6)) (+ ?0 (logand (ash i -3) 7))
                        (+ ?0 (logand i 7))))
      (setq i (1+ i)))
    v)
  "Precomputed \\NNN escapes; `format' is slow in NeLisp.")

(defvar ngit--quote-high-bytes t
  "Quote high bytes, or use `config' to resolve core.quotePath lazily.
When the active repo is nil, `config' reads the global configuration scope.")
(defvar ngit--quote-policy-repo nil
  "Repository whose quotePath policy applies to this command.")

(defun ngit--quote-high-bytes-p ()
  "Return whether high bytes should be escaped.
Resolve core.quotePath only when a path actually contains a high byte."
  (if (not (eq ngit--quote-high-bytes 'config))
      ngit--quote-high-bytes
    (setq ngit--quote-high-bytes
          (ngit-config-bool ngit--quote-policy-repo "core.quotepath" t))))

(defun ngit--needs-quote-p (path)
  ;; An aref scan; a regexp match costs milliseconds per call in NeLisp.
  (let ((n (length path)) (i 0) (found nil))
    (while (and (< i n) (not found))
      (let ((c (aref path i)))
        (setq found (or (< c 32) (= c 127)
                        (and (> c 127) (ngit--quote-high-bytes-p))
                        (= c ?\") (= c ?\\))
              i (1+ i))))
    found))

(defun ngit-quote-path (path)
  "Quote PATH the way git's quote_c_style does, when needed."
  (if (not (ngit--needs-quote-p path))
      path
    ;; HI caches the policy for this call: a function call per high byte
    ;; costs ~10% on long non-ASCII names in NeLisp.
    (let ((parts (list "\"")) (hi 'unknown))
      (dotimes (i (length path))
        (let ((c (aref path i)))
          (push (cond ((= c ?\") "\\\"")
                      ((= c ?\\) "\\\\")
                      ((= c 7) "\\a") ((= c 8) "\\b") ((= c 9) "\\t")
                      ((= c 10) "\\n") ((= c 11) "\\v") ((= c 12) "\\f")
                      ((= c 13) "\\r")
                      ((or (< c 32) (= c 127)
                           (and (> c 127)
                                (if (eq hi 'unknown)
                                    (setq hi (ngit--quote-high-bytes-p))
                                  hi)))
                       (aref ngit--octal-escapes c))
                      (t (unibyte-string c)))
                parts)))
      (push "\"" parts)
      (apply #'concat (nreverse parts)))))

;;;; Dates

(defconst ngit--days ["Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"])
(defconst ngit--months ["Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep"
                        "Oct" "Nov" "Dec"])

(defun ngit--civil (days)
  "Return (YEAR MONTH DAY) for DAYS since 1970-01-01 (proleptic Gregorian)."
  (let* ((z (+ days 719468))
         (era (/ (if (>= z 0) z (- z 146096)) 146097))
         (doe (- z (* era 146097)))
         (yoe (/ (- doe (/ doe 1460) (- (/ doe 36524)) (/ doe 146096)) 365))
         (y (+ yoe (* era 400)))
         (doy (- doe (- (+ (* 365 yoe) (/ yoe 4)) (/ yoe 100))))
         (mp (/ (+ (* 5 doy) 2) 153))
         (d (1+ (- doy (/ (+ (* 153 mp) 2) 5))))
         (m (if (< mp 10) (+ mp 3) (- mp 9))))
    (list (if (<= m 2) (1+ y) y) m d)))

(defun ngit-format-date (stamp tz)
  "Format epoch STAMP in zone TZ (\"+0900\") like git's default date."
  (let* ((sign (if (string-prefix-p "-" tz) -1 1))
         (hh (string-to-number (substring tz 1 3)))
         (mm (string-to-number (substring tz 3 5)))
         (local (+ stamp (* sign (+ (* hh 3600) (* mm 60)))))
         (days (floor local 86400))
         (secs (- local (* days 86400)))
         (ymd (ngit--civil days)))
    (format "%s %s %d %02d:%02d:%02d %d %s"
            (aref ngit--days (mod (+ days 4) 7))
            (aref ngit--months (1- (nth 1 ymd)))
            (nth 2 ymd)
            (/ secs 3600) (/ (% secs 3600) 60) (% secs 60)
            (nth 0 ymd) tz)))

(defun ngit--split-ident (ident)
  "Split \"Name <email> STAMP TZ\" into (NAME-EMAIL STAMP TZ).
Parsed from the end with `aref'; a regexp costs milliseconds here."
  (let* ((n (length ident))
         (sp2 (let ((i (1- n))) (while (and (>= i 0) (/= (aref ident i) ?\s)) (setq i (1- i))) i))
         (sp1 (let ((i (1- sp2))) (while (and (>= i 0) (/= (aref ident i) ?\s)) (setq i (1- i))) i)))
    (if (and (> sp1 0) (= (aref ident (1- sp1)) ?>))
        (list (substring ident 0 sp1)
              (string-to-number (substring ident (1+ sp1) sp2))
              (substring ident (1+ sp2)))
      (list ident 0 "+0000"))))

;;;; rev-parse / symbolic-ref

(defun ngit--rev-parse-pathspec-p (arg)
  "Non-nil if ARG looks like a pathspec (setup.c's looks_like_pathspec).
An unescaped wildcard, or long-form magic \":(\"; a backslash escapes
the next character."
  (let ((i 0) (n (length arg)) (escaped nil) (found nil))
    (while (and (< i n) (not found))
      (let ((c (aref arg i)))
        (cond (escaped (setq escaped nil))
              ((= c ?\\) (setq escaped t))
              ((memq c '(?* ?? ?\[)) (setq found t))))
      (setq i (1+ i)))
    (or found (string-prefix-p ":(" arg))))

(defun ngit--rev-parse-file-p (repo arg)
  "Non-nil if path ARG exists, as setup.c's check_filename.
ARG is relative to the invocation directory; \":/\" makes it relative
to the top level and \":!\" or \":^\" are dropped (either alone always
exists).  Like lstat, each leading component must be a directory: a
missing or file component before \"..\" or a final \"/\" fails.
An empty ARG names the invocation directory, except at the top level."
  (let* ((dir (or ngit--invocation-directory default-directory))
         ;; Outside the work tree git has no prefix: names start here.
         (top (if (ngit-repo-invocation-inside-worktree-p repo) (ngit-repo-toplevel repo) dir)))
    (cond ((member arg '(":/" ":!" ":^")) t)
          (t
           (cond ((string-prefix-p ":/" arg)
                  (setq dir top arg (substring arg 2)))
                 ((or (string-prefix-p ":!" arg) (string-prefix-p ":^" arg))
                  (setq arg (substring arg 2))))
           (let* ((parts (split-string arg "/"))
                  (cur (if (string-prefix-p "/" arg) "/" (directory-file-name dir)))
                  ;; prefix_filename leaves "" empty only at the top.
                  (ok (or (not (string= arg ""))
                          (not (equal (file-truename (file-name-as-directory dir))
                                      (file-truename (file-name-as-directory top)))))))
             (when (string-prefix-p "/" arg) (setq parts (cdr parts)))
             (while (and ok (cdr parts))
               (setq cur (concat (file-name-as-directory cur) (car parts))
                     ok (file-directory-p cur)
                     parts (cdr parts)))
             (and ok
                  (or (string= (car parts) "")
                      (let ((f (concat (file-name-as-directory cur) (car parts))))
                        (or (file-exists-p f) (file-symlink-p f))))))))))

(defun ngit-verify-filename (repo arg diagnose failure)
  "Die unless ARG names a path, as setup.c's verify_filename.
ARG may not look like an option; it passes when it looks like a
pathspec or exists.  Otherwise DIAGNOSE (the first non-revision) dies
with FAILURE, the misspelt-name diagnostic (or a function returning it),
or the general unknown-name message; a later argument is no such path."
  (cond ((string-prefix-p "-" arg)
         (ngit--die "fatal: option '%s' must come before non-option arguments" arg))
        ((or (ngit--rev-parse-pathspec-p arg) (ngit--rev-parse-file-p repo arg)))
        ((not diagnose)
         (ngit--die "fatal: %s: no such path in the working tree.
Use 'git <command> -- <path>...' to specify paths that do not exist locally." arg))
        ;; Leave short pathspec magic to the general path diagnostic.
        ((and (or (not (string-prefix-p ":" arg))
                  (and (> (length arg) 1)
                       (let ((case-fold-search nil))
                         (string-match-p "[A-Za-z0-9]" (substring arg 1 2)))))
              (setq failure (if (functionp failure) (funcall failure) failure)))
         (ngit--die "%s" failure))
        (t (ngit--die "fatal: ambiguous argument '%s': unknown revision or path not in the working tree.
Use '--' to separate paths from revisions, like this:
'git <command> [<revision>...] -- [<file>...]'" arg))))

(defun ngit-verify-paths (repo arg rest dashdash failure)
  "ARG names no revision: return it and REST as paths, as setup_revisions.
With \"--\" among the arguments (DASHDASH) or a leading \"^\" it is a bad
revision.  Otherwise ARG and every later argument must name a path
\(`ngit-verify-filename'; FAILURE diagnoses a misspelt ARG)."
  (when (or dashdash (string-prefix-p "^" arg))
    (ngit--die "fatal: bad revision '%s'" arg))
  (ngit-verify-filename repo arg t failure)
  (dolist (r rest) (ngit-verify-filename repo r nil nil))
  (cons arg rest))

(defun ngit-verify-non-filename (repo arg)
  "Die if revision ARG also names a path, as setup.c's verify_non_filename.
Nothing is checked outside the work tree: without one, or in the git
directory."
  (when (and (not (string-prefix-p "-" arg))
             (ngit-repo-toplevel repo)
             (ngit--rev-parse-file-p repo arg)
             (ngit-repo-invocation-inside-worktree-p repo)
             (not (string-prefix-p
                   (file-truename (file-name-as-directory (ngit-repo-gitdir repo)))
                   (file-truename (file-name-as-directory
                                   (or ngit--invocation-directory default-directory))))))
    (ngit--die "fatal: ambiguous argument '%s': both revision and filename
Use '--' to separate paths from revisions, like this:
'git <command> [<revision>...] -- [<file>...]'" arg)))

(declare-function ngit-rev-parse-paths--option "ngit-rev-parse-paths" (repo option remaining))
(defun ngit-cmd-rev-parse (repo args)
  "builtin/rev-parse.c's argument loop, for the options ngit supports.
Options act where they appear.  A non-option is A..B or A...B
(try_difference), then X^!, X^@ or X^-N (try_parent_shorthands), all
printed at once, else a revision (\"^X\" excluded).  Under --verify
(implied by --short) a revision is only counted and the one revision
is printed at the end; anything else is \"Needed a single revision\",
silent with -q.  The first argument that is no revision is a path: it
and all later arguments are printed and must exist (verify_filename).
After \"--\" arguments are printed as they are, and an unknown name
before it is a bad revision."
  (if (and (or (cdr args)
               (and args (string-prefix-p "--" (car args))))
           (let ((rest args) (extended nil))
             (while (and rest (not extended))
               (let ((arg (car rest)))
                 (when (and (string-prefix-p "--" arg)
                            (or (member arg '("--sq" "--sq-quote" "--local-env-vars"
                                              "--symbolic" "--symbolic-full-name" "--not"
                                              "--all" "--branches" "--tags" "--remotes"))
                                (string-prefix-p "--abbrev-ref=" arg)
                                (string-match-p "\\`--\\(?:branches\\|tags\\|remotes\\)=" arg)))
                   (setq extended t)))
               (setq rest (cdr rest)))
             (or extended (member "--abbrev-ref" args))))
      (progn
        (require 'ngit-rev-parse)
        (ngit-cmd-rev-parse-extended repo args))
  (let ((short nil) (abbrev-ref nil) (verify nil) (quiet nil)
        (path-argument-next nil) (path-scan args)
        (as-is nil) (end-of-options nil) (has-dashdash (member "--" args))
        (count 0) (last nil))
    (let* ((show (lambda (hex excluded)
                   (ngit--emit (if excluded "^" "")
                                   (cond ((integerp short)
                                      (ngit-abbrev repo hex (max 4 short)))
                                     (short (ngit-abbrev repo hex))
                                     (t hex))
                               "\n")))
           ;; show_rev's --abbrev-ref: the ref NAME resolves to, shortened;
           ;; nil (print nothing) when NAME is a valid non-ref.
           (abbrev-name
            (lambda (name)
              (let ((d (ngit-dwim-ref repo (if (string= name "@") "HEAD" name))))
                (when d
                  (let ((full (car d)) (val nil) (n 0))
                    (while (and (< n 10) (setq val (ngit-read-ref repo full))
                                (string-prefix-p "ref: " val))
                      (setq full (substring val 5) n (1+ n)))
                    (require 'ngit-status)
                    (ngit-shorten-ref repo full))))))
           ;; show_rev: under --abbrev-ref a named revision is its ref,
           ;; or nothing at all.
           (show-rev (lambda (hex excluded name)
                       (if (not (and abbrev-ref name)) (funcall show hex excluded)
                         (let ((ref (funcall abbrev-name name)))
                           (when ref (ngit--emit (if excluded "^" "") ref "\n"))))))
           (no-single (lambda ()
                        (if quiet (ngit--die-with 1 "")
                          (ngit--die "fatal: Needed a single revision"))))
           (verify-filename (lambda (arg diagnose failure)
                              (ngit-verify-filename repo arg diagnose failure))))
      (dolist (a args)
        (setq path-scan (cdr path-scan))
        (cond
         (path-argument-next
          (setq path-argument-next nil))
         ;; --verify (and --short) stop show_file printing paths and "--".
         (as-is
          (unless verify
            (ngit--emit a "\n")
            (when (eq as-is 1) (funcall verify-filename a nil nil))))
         ((string= a "--") (setq as-is 2) (unless verify (ngit--emit a "\n")))
         ((and (not end-of-options) (string-prefix-p "-" a))
          (cond ((ngit--end-of-options-p a)
                 (setq end-of-options t) (unless verify (ngit--emit a "\n")))
                ((string= a "--verify") (setq verify t))
                ((member a '("--quiet" "-q")) (setq quiet t))
                ((string= a "--abbrev-ref") (setq abbrev-ref t))
                ((string= a "--short") (setq short t verify t))
                ((string-prefix-p "--short=" a)
                 (setq short (string-to-number (substring a 8)) verify t))
                ((string= a "--show-toplevel")
                 (let ((top (ngit-repo-toplevel repo)))
                   (unless top (ngit--die "fatal: this operation must be run in a work tree"))
                   (ngit--emit (directory-file-name (file-truename top)) "\n")))
                ((let ((handled
                        (when (member a '("--git-dir" "--absolute-git-dir"
                                          "--git-common-dir" "--git-path"
                                          "--show-prefix" "--show-cdup"
                                          "--show-superproject-working-tree"
                                          "--shared-index-path"))
                          (require 'ngit-rev-parse-paths)
                          (ngit-rev-parse-paths--option repo a path-scan))))
                   (when (eq handled :consume) (setq path-argument-next t))
                   handled)
                 nil)
                ;; ngit reads only SHA-1 object stores and the files ref
                ;; backend, so these report git's defaults.
                ((member a '("--show-object-format" "--show-object-format=storage"
                             "--show-object-format=input" "--show-object-format=output"))
                 (ngit--emit (concat ngit-hash-name "\n")))
                ((string= a "--show-ref-format") (ngit--emit "files\n"))
                ;; rev-parse.c:show_datestring prints the parsed limit, not
                ;; the original date option spelling.
                ((or (string-prefix-p "--since=" a) (string-prefix-p "--after=" a)
                     (string-prefix-p "--until=" a) (string-prefix-p "--before=" a))
                 (require 'ngit-date)
                 (require 'ngit-log)
                 (let* ((since (or (string-prefix-p "--since=" a)
                                   (string-prefix-p "--after=" a)))
                        (eqpos (string-match "=" a))
                        (stamp (ngit--parse-approxidate (substring a (1+ eqpos)))))
                   (ngit--emit (if since "--max-age=" "--min-age=")
                               (number-to-string stamp) "\n")))
                ((string= a "--is-inside-work-tree")
                 (ngit--emit (if (ngit-repo-invocation-inside-worktree-p repo) "true" "false") "\n"))
                ((string= a "--is-bare-repository")
                 (let ((bare
                        (and (not (ngit-repo-toplevel repo))
                             (ngit--discovery-bool
                              repo "core.bare"
                              (or (and (boundp 'ngit--bare-option)
                                       ngit--bare-option)
                                  (not (getenv "GIT_DIR")))))))
                   (ngit--emit (if bare "true" "false") "\n")))
                ((string= a "--is-inside-git-dir")
                 (let* ((gitdir (file-name-as-directory
                                 (file-truename (ngit-repo-gitdir repo))))
                        (cwd (file-name-as-directory
                              (file-truename
                               (or (and (boundp 'ngit--invocation-directory)
                                        ngit--invocation-directory)
                                   default-directory)))))
                   (ngit--emit (if (string-prefix-p gitdir cwd) "true" "false") "\n")))
                ((and (string= a "--prefix")
                      (equal (last args) '("--prefix")))
                 (ngit--die "fatal: --prefix requires an argument"))
                ;; Git 2.47.3 has no --git-path=PATH spelling: show_flag
                ;; treats it like any other unknown flag.
                ((and (string-prefix-p "--git-path=" a) (not verify))
                 (ngit--emit a "\n"))
                ((string-prefix-p "--git-path=" a) (funcall no-single))
                ((progn
                   (require 'ngit-cli-options)
                   (ngit-cli-options--known-option-p "rev-parse" a))
                 (ngit--die "unsupported rev-parse option %s" a))
                (verify (funcall no-single))
                ;; builtin/rev-parse.c's cmd_rev_parse passes unknown flags
                ;; to show_flag, which prints them when --verify is absent.
                ;; Keep Git-known-but-unimplemented flags on the existing
                ;; unsupported-option path above.
                (t (ngit--emit a "\n"))))
         (t
          (let* ((range (ngit-rev-range repo a))
                 (shorthand (and (not range) (ngit-rev-parent-shorthand repo a))))
            (dolist (e (car range))
              (funcall show-rev (nth 0 e) (nth 1 e) (nth 2 e)))
            (dolist (msg (cdr range))
              (when (stringp msg) (ngit-native-write-stderr (concat msg "\n"))))
            (cond
             ((and range (null (cdr range))))
             (shorthand
              ;; X itself (first, unless X^@) carries its name for
              ;; --abbrev-ref; parents are shown by object name.
              (let ((named (and abbrev-ref (not (string-suffix-p "^@" a)))))
                (dolist (e (cdr shorthand))
                  (if (not named) (funcall show (car e) (cdr e))
                    (let ((name (funcall abbrev-name
                                         (substring a 0 (string-match "\\^[!@-][0-9]*\\'" a)))))
                      (when name (ngit--emit name "\n")))
                    (setq named nil)))))
             (t
              ;; Like get_oid, a full object name need not exist.
              (let* ((excluded (string-prefix-p "^" a))
                     (name (if excluded (substring a 1) a))
                     (failure nil)
                     (hex (condition-case err
                              ;; Only an ordinary name exits quietly: ranges
                              ;; and X^! report a short reflog.
                              (let ((ngit-rev-quietly quiet)) (ngit-rev-parse repo name))
                            ;; X@{u} errors die; -q makes them an unknown name.
                            ;; A short reflog under -q exits 128 silently.
                            (ngit-fatal
                             (unless (and quiet (not (string-prefix-p ":" name))
                                          (string-search "@{" (substring name 0 (ngit-rev--colon name)))
                                          (not (equal (cadr err) "")))
                               (signal (car err) (cdr err))))
                            (error (setq failure (lambda ()
                                                   (ngit-rev-misspelt-error repo a err)))
                                   nil))))
                (cond
                 ;; Under --verify the one revision is printed last.
                 ((and hex verify) (setq count (1+ count) last (list hex excluded name)))
                 (hex (funcall show-rev hex excluded name))
                 (verify (funcall no-single))
                 (has-dashdash (ngit--die "fatal: bad revision '%s'" a))
                 (t
                  ;; The first non-revision starts the paths.
                  (setq as-is 1)
                  (ngit--emit a "\n")
                  (funcall verify-filename a t failure))))))))))
      (when verify
        (if (= count 1) (apply show-rev last) (funcall no-single))))
    0)))

(autoload 'ngit-cmd-symbolic-ref "ngit-symbolic-ref")

;;;; cat-file / ls-tree

(defun ngit--tree-line (mode type hex path)
  (concat (make-string (max 0 (- 6 (length mode))) ?0) mode " " type " " hex
          "\t" (ngit-quote-path path) "\n"))

(defun ngit--tree-line-zero (mode type hex path)
  "Emit one -z record like builtin/ls-tree.c's show_tree_common_default_long."
  (concat (make-string (max 0 (- 6 (length mode))) ?0) mode " " type " " hex
          "\t" path "\0"))

(defun ngit--emit-tree (repo hex prefix recursive show-trees name-only)
  (dolist (e (ngit-parse-tree (cdr (ngit-read-object repo (ngit-unhex hex)))))
    (let* ((mode (nth 0 e))
           (type (ngit-mode-type mode))
           (path (concat prefix (nth 1 e)))
           (ehex (ngit-hex (nth 2 e)))
           (descend (and recursive (string= type "tree"))))
      (when (or (not descend) show-trees)
        (ngit--emit (if name-only
                        (concat (ngit-quote-path path) "\n")
                      (ngit--tree-line mode type ehex path))))
      (when descend
        (ngit--emit-tree repo ehex (concat path "/") t show-trees name-only)))))

(declare-function ngit-cat-file-options "ngit-cat-file" (repo args))
(declare-function ngit-cat-file--mapped-data "ngit-cat-file" (repo object))

(defun ngit-cmd-cat-file (repo args)
  (let ((mode (car args)) (name (cadr args)))
    (if (and name (null (cddr args)) (not (string-prefix-p "-" name))
             (member mode '("-p" "-t" "-s" "-e" "blob" "tree" "commit" "tag")))
        (ngit-cat-file--single repo mode name)
      (require 'ngit-cat-file)
      (ngit-cat-file-options repo args))))

(defun ngit-cat-file--single (repo mode name &optional mailmap allow-unknown)
  ;; GET_OID_ONLY_TO_DIE: no :/TEXT here (--batch takes it).
  (let* ((ngit-rev-only-to-die t)
         (hex (condition-case nil (ngit-rev-parse repo name)
                (ngit-rev-unknown-name
                 (ngit--die "fatal: Not a valid object name %s" name))))
         (oid (ngit-unhex hex)))
    (if (string= mode "-e")
        (if (or (ngit-object-exists-p repo oid) (ngit--lazy-fetch repo hex)) 0 1)
      (unless (or (ngit-object-exists-p repo oid) (ngit--lazy-fetch repo hex))
        (cond ((member mode '("blob" "tree" "commit" "tag"))
               (ngit--die "fatal: git cat-file %s: bad file" name))
              ((member mode '("-s" "-t"))
               (ngit--die "fatal: git cat-file: could not get object info"))
              (t (ngit--die "fatal: Not a valid object name %s" name))))
      (let* ((raw (ngit-read-object repo oid))
             (obj (if (and mailmap (member mode '("-s" "-p")))
                      (cons (car raw) (ngit-cat-file--mapped-data repo raw))
                    raw)))
        (when (and (not allow-unknown) (member mode '("-s" "-t"))
                   (not (memq (car raw) '(commit tree blob tag))))
          (ngit--die "fatal: invalid object type"))
        (cond
         ((string= mode "-t") (ngit--emit (symbol-name (car obj)) "\n"))
         ((string= mode "-s") (ngit--emit (number-to-string (length (cdr obj))) "\n"))
         ((string= mode "-p")
          (if (eq (car obj) 'tree)
              (ngit--emit-tree repo hex "" nil nil nil)
            (ngit--emit (cdr obj))))
         ((member mode '("blob" "tree" "commit" "tag"))
          (let ((want (intern mode)))
            (when (and (eq (car obj) 'tag) (not (eq want 'tag)))
              (setq hex (ngit-peel repo hex nil)
                    obj (ngit-read-object repo (ngit-unhex hex))))
            (when (and (eq want 'tree) (eq (car obj) 'commit))
              (setq obj (ngit-read-object repo (ngit-unhex (ngit-peel repo hex 'tree)))))
            (unless (eq (car obj) want)
              (ngit--die "fatal: git cat-file %s: bad file" name))
            (ngit--emit (if mailmap
                            (ngit-cat-file--mapped-data repo obj)
                          (cdr obj)))))
         (t (ngit--die "fatal: invalid object type \"%s\"" mode))))
      0)))

(declare-function ngit-ls-tree-run "ngit-ls-files" (repo args))

(defun ngit-cmd-ls-tree (repo args)
  (require 'ngit-ls-files)
  (ngit-ls-tree-run repo args))

;;;; log

(defun ngit--commit-date (parsed)
  (nth 1 (ngit--split-ident (or (ngit-header parsed "committer") ""))))

(defun ngit-cmd-test-cat-all (repo _args)
  "Test hook: `cat-file -t' and `-p' for every name in $NGIT_BATCH_LIST.
Each object is also verified against its SHA-1 before it is printed."
  (dolist (hex (split-string (ngit--read-file (getenv "NGIT_BATCH_LIST")) "\n" t))
    (let* ((obj (ngit-read-object repo (ngit-unhex hex)))
           (type (symbol-name (car obj))))
      (unless (string= hex (ngit-hex (ngit-native-object-id type (cdr obj))))
        (ngit--die "SHA-1 mismatch for %s" hex))
      (ngit--emit type "\n")
      ;; Keep text headers separate from raw, unibyte object bodies.
      (ngit--flush)
      (if (eq (car obj) 'tree)
          (ngit--emit-tree repo hex "" nil nil nil)
        (ngit--emit (cdr obj)))
      (ngit--flush)))
  0)

;;;; Dispatch

(autoload 'ngit-cmd-rerere "ngit-rerere")
(autoload 'ngit-cmd-merge-base "ngit-merge-base")
(autoload 'ngit-cmd-cherry "ngit-cherry")
(autoload 'ngit-cmd-show-branch "ngit-show-branch")

(autoload 'ngit-cmd-check-attr "ngit-check-attr")
(autoload 'ngit-cmd-check-ignore "ngit-check-ignore")
(autoload 'ngit-cmd-sparse-checkout "ngit-sparse-cmd")
(autoload 'ngit-cmd-check-ref-format "ngit-check-ref-format")
(autoload 'ngit-cmd-var "ngit-var")
(autoload 'ngit-cmd-stripspace "ngit-stripspace")
(autoload 'ngit-cmd-mailsplit "ngit-mail-cmd")
(autoload 'ngit-cmd-mailinfo "ngit-mailinfo-cmd")
(autoload 'ngit-cmd-patch-id "ngit-patch-id-cmd")
(autoload 'ngit-cmd-get-tar-commit-id "ngit-get-tar-commit-id")
(autoload 'ngit-cmd-quiltimport "ngit-quiltimport")
(autoload 'ngit-cmd-interpret-trailers "ngit-trailers")
(autoload 'ngit-cmd-notes "ngit-notes-command")
(autoload 'ngit-cmd-archive "ngit-archive")
(autoload 'ngit-cmd-checkout-index "ngit-checkout-index")
(autoload 'ngit-cmd-update-ref "ngit-update-ref")
(autoload 'ngit-cmd-commit-tree "ngit-commit-tree")
(autoload 'ngit-cmd-verify-commit "ngit-verify-sign")
(autoload 'ngit-cmd-verify-tag "ngit-verify-sign")
(autoload 'ngit-cmd-read-tree "ngit-read-tree")
(autoload 'ngit-cmd-mktree "ngit-mktree")
(autoload 'ngit-cmd-mktag "ngit-mktag")
(autoload 'ngit-cmd-unpack-file "ngit-unpack-file")
(autoload 'ngit-cmd-merge-tree "ngit-merge-tree-cmd")
(autoload 'ngit-cmd-merge-ours "ngit-merge-ours")
(autoload 'ngit-cmd-merge-index "ngit-merge-index")
(autoload 'ngit-cmd-merge-one-file "ngit-merge-one-file")
(autoload 'ngit-cmd-merge-recursive "ngit-merge-recursive")
(autoload 'ngit-cmd-merge-recursive-ours "ngit-merge-recursive-ours")
(autoload 'ngit-cmd-merge-recursive-theirs "ngit-merge-recursive-theirs")
(autoload 'ngit-cmd-merge-resolve "ngit-merge-resolve")
(autoload 'ngit-cmd-merge-octopus "ngit-merge-octopus-command")
(autoload 'ngit-cmd-merge-subtree "ngit-merge-subtree")
(autoload 'ngit-cmd-fmt-merge-msg "ngit-fmt-merge-msg")
(autoload 'ngit-cmd-replay "ngit-replay")
(autoload 'ngit-cmd-submodule "ngit-submodule")
(autoload 'ngit-cmd-bundle "ngit-bundle")
(autoload 'ngit-cmd-remote-ext "ngit-remote-ext")
(autoload 'ngit-cmd-remote-fd "ngit-remote-fd")
(autoload 'ngit-cmd-daemon "ngit-daemon")
(autoload 'ngit-cmd-send-pack "ngit-send-pack")
(autoload 'ngit-cmd-fetch-pack "ngit-fetch-pack")

(declare-function ngit-update-index-command "ngit-update-index" (repo args))

(defun ngit-cli-update-index (repo args)
  "Load index mutation support for update-index."
  (require 'ngit-update-index)
  (ngit-update-index-command repo args))

(declare-function ngit-show-ref-run "ngit-for-each-ref" (repo args))

(defun ngit-cli-show-ref (repo args)
  (require 'ngit-for-each-ref)
  (ngit-show-ref-run repo args))

(declare-function ngit-upload-pack "ngit-upload-pack" (args))
(declare-function ngit-cmd-upload-archive "ngit-upload-archive" (_repo args))
(declare-function ngit-receive-pack "ngit-receive-pack" (args))
(defvar ngit-ref-namespace)

(defun ngit-cli-upload-pack (_repo args)
  (require 'ngit-upload-pack)
  (let ((ngit-ref-namespace (getenv "GIT_NAMESPACE")))
    (ngit-upload-pack args)))

(defun ngit-cli-upload-archive (repo args)
  (require 'ngit-upload-archive)
  (ngit-cmd-upload-archive repo args))

(defun ngit-cli-receive-pack (_repo args)
  (require 'ngit-receive-pack)
  (let ((ngit-ref-namespace (getenv "GIT_NAMESPACE")))
    (ngit-receive-pack args)))

(defun ngit-cli-column (_repo args)
  (require 'ngit-column)
  (let ((repo (condition-case nil (ngit-discover) (error nil))))
    (ngit-cmd-column repo args)))

(defun ngit-cli-check-mailmap (repo args)
  (require 'ngit-check-mailmap)
  (ngit-cmd-check-mailmap repo args))

(defun ngit-cli-for-each-repo (repo args)
  (require 'ngit-for-each-repo)
  (ngit-cmd-for-each-repo repo args))

(defun ngit-cli-hook (repo args)
  (require 'ngit-hook-command)
  (ngit-cmd-hook repo args))

(defun ngit-cli-request-pull (repo args)
  (require 'ngit-request-pull)
  (ngit-cmd-request-pull repo args))

(defun ngit-cli-help (repo args)
  (require 'ngit-help)
  (ngit-cmd-help repo args))

(defun ngit-cli-refs (repo args)
  (require 'ngit-refs-command)
  (ngit-cmd-refs repo args))

(defun ngit-cli-diagnose (repo args)
  (require 'ngit-diagnostics)
  (ngit-cmd-diagnose repo args))

(defun ngit-cli-bugreport (repo args)
  (require 'ngit-diagnostics)
  (ngit-cmd-bugreport repo args))

(defun ngit-cli-replace (repo args)
  (require 'ngit-replace)
  (ngit-cmd-replace repo args))

(defun ngit-cli-show-index (repo args)
  "Load the pack-index listing command on demand."
  (require 'ngit-show-index)
  (ngit-cmd-show-index repo args))

(defun ngit-cli-unpack-objects (repo args)
  "Load the pack unpacking command on demand."
  (require 'ngit-unpack-objects)
  (ngit-cmd-unpack-objects repo args))

(defun ngit-cli-prune-packed (repo args)
  "Load the packed-object pruning command on demand."
  (require 'ngit-prune-packed)
  (ngit-cmd-prune-packed repo args))

(defun ngit-cli-pack-redundant (repo args)
  "Load the pack redundancy command on demand."
  (require 'ngit-pack-redundant)
  (ngit-cmd-pack-redundant repo args))

(defun ngit-cli-update-server-info (repo args)
  "Load the server metadata command on demand."
  (require 'ngit-update-server-info)
  (ngit-cmd-update-server-info repo args))

(defun ngit-cli-commit-graph (repo args)
  "Load commit graph support on demand."
  (require 'ngit-commit-graph)
  (ngit-cmd-commit-graph repo args))

(defun ngit-cli-multi-pack-index (repo args)
  "Load multi-pack-index support on demand."
  (require 'ngit-multi-pack-index)
  (ngit-cmd-multi-pack-index repo args))

(defconst ngit--commands
  '(("version" . ngit-cli-version)
    ("column" . ngit-cli-column)
    ("check-mailmap" . ngit-cli-check-mailmap)
    ("for-each-repo" . ngit-cli-for-each-repo)
    ("hook" . ngit-cli-hook)
    ("request-pull" . ngit-cli-request-pull)
    ("help" . ngit-cli-help)
    ("refs" . ngit-cli-refs)
    ("diagnose" . ngit-cli-diagnose)
    ("bugreport" . ngit-cli-bugreport)
    ("replace" . ngit-cli-replace)
    ("init-db" . ngit-cmd-init)
    ("credential" . ngit-cmd-credential)
    ("credential-cache" . ngit-cmd-credential-cache)
    ("credential-cache--daemon" . ngit-cmd-credential-cache-daemon)
    ("credential-store" . ngit-cmd-credential-store)
    ("http-backend" . ngit-cmd-http-backend)
    ("http-fetch" . ngit-cmd-http-fetch)
    ("stage" . ngit-cmd-add)
    ("fsck-objects" . ngit-cmd-fsck)
    ("init" . ngit-cmd-init)
    ("clone" . ngit-cmd-clone)
    ("fetch" . ngit-cmd-fetch)
    ("pull" . ngit-cmd-pull)
    ("push" . ngit-cmd-push)
    ("send-pack" . ngit-cmd-send-pack)
    ("fetch-pack" . ngit-cmd-fetch-pack)
    ("remote" . ngit-cmd-remote)
    ("ls-remote" . ngit-cmd-ls-remote)
    ("daemon" . ngit-cmd-daemon)
    ("remote-ext" . ngit-cmd-remote-ext)
    ("remote-fd" . ngit-cmd-remote-fd)
    ("upload-pack" . ngit-cli-upload-pack)
    ("upload-archive" . ngit-cli-upload-archive)
    ("receive-pack" . ngit-cli-receive-pack)
    ("test-cat-all" . ngit-cmd-test-cat-all)
    ("rev-parse" . ngit-cmd-rev-parse)
    ("symbolic-ref" . ngit-cmd-symbolic-ref)
    ("show-ref" . ngit-cli-show-ref)
    ("show-index" . ngit-cli-show-index)
    ("unpack-objects" . ngit-cli-unpack-objects)
    ("prune-packed" . ngit-cli-prune-packed)
    ("pack-redundant" . ngit-cli-pack-redundant)
    ("update-server-info" . ngit-cli-update-server-info)
    ("commit-graph" . ngit-cli-commit-graph)
    ("multi-pack-index" . ngit-cli-multi-pack-index)
    ("cat-file" . ngit-cmd-cat-file)
    ("ls-tree" . ngit-cmd-ls-tree)
    ("log" . ngit-cmd-log)
    ("whatchanged" . ngit-cmd-whatchanged)
    ("cherry" . ngit-cmd-cherry)
    ("show-branch" . ngit-cmd-show-branch)
    ("range-diff" . ngit-cmd-range-diff)
    ("blame" . ngit-cmd-blame)
    ("annotate" . ngit-cmd-annotate)
    ("grep" . ngit-cmd-grep)
    ("describe" . ngit-cmd-describe)
    ("name-rev" . ngit-cmd-name-rev)
    ("shortlog" . ngit-cmd-shortlog)
    ("rev-list" . ngit-cmd-rev-list)
    ("show" . ngit-cmd-show)
    ("mailsplit" . ngit-cmd-mailsplit)
    ("mailinfo" . ngit-cmd-mailinfo)
    ("patch-id" . ngit-cmd-patch-id)
    ("get-tar-commit-id" . ngit-cmd-get-tar-commit-id)
    ("quiltimport" . ngit-cmd-quiltimport)
    ("format-patch" . ngit-cmd-format-patch)
    ("apply" . ngit-cmd-apply)
    ("am" . ngit-cmd-am)
    ("clean" . ngit-cmd-clean)
    ("worktree" . ngit-cmd-worktree)
    ("bisect" . ngit-cmd-bisect)
    ("ls-files" . ngit-cli-list-files)
    ("config" . ngit-cmd-config-write)
    ("check-attr" . ngit-cmd-check-attr)
    ("check-ignore" . ngit-cmd-check-ignore)
    ("sparse-checkout" . ngit-cmd-sparse-checkout)
    ("check-ref-format" . ngit-cmd-check-ref-format)
    ("var" . ngit-cmd-var)
    ("stripspace" . ngit-cmd-stripspace)
    ("interpret-trailers" . ngit-cmd-interpret-trailers)
    ("notes" . ngit-cmd-notes)
    ("submodule" . ngit-cmd-submodule)
    ("bundle" . ngit-cmd-bundle)
    ("archive" . ngit-cmd-archive)
    ("checkout-index" . ngit-cmd-checkout-index)
    ("status" . ngit-cli-status)
    ("status-server" . ngit-cmd-status-server)
    ("diff-tree" . ngit-cmd-diff-plumbing)
    ("diff-index" . ngit-cmd-diff-plumbing)
    ("diff-files" . ngit-cmd-diff-plumbing)
    ("diff" . ngit-cmd-diff)
    ("difftool" . ngit-cmd-difftool)
    ("filter-branch" . ngit-cmd-filter-branch)
    ("subtree" . ngit-cmd-subtree)
    ("instaweb" . ngit-cmd-instaweb)
    ("mergetool" . ngit-cmd-mergetool)
    ("merge-file" . ngit-cmd-merge-file)
    ("rerere" . ngit-cmd-rerere)
    ("merge-base" . ngit-cmd-merge-base)
    ("merge-tree" . ngit-cmd-merge-tree)
    ("merge-ours" . ngit-cmd-merge-ours)
    ("merge-index" . ngit-cmd-merge-index)
    ("merge-one-file" . ngit-cmd-merge-one-file)
    ("merge-recursive" . ngit-cmd-merge-recursive)
    ("merge-recursive-ours" . ngit-cmd-merge-recursive-ours)
    ("merge-recursive-theirs" . ngit-cmd-merge-recursive-theirs)
    ("merge-resolve" . ngit-cmd-merge-resolve)
    ("merge-octopus" . ngit-cmd-merge-octopus)
    ("merge-subtree" . ngit-cmd-merge-subtree)
    ("fmt-merge-msg" . ngit-cmd-fmt-merge-msg)
    ("replay" . ngit-cmd-replay)
    ("merge" . ngit-cmd-merge)
    ("cherry-pick" . ngit-cmd-cherry-pick)
    ("revert" . ngit-cmd-revert)
    ("rebase" . ngit-cmd-rebase)
    ("pack-objects" . ngit-cmd-pack-objects)
    ("index-pack" . ngit-cmd-index-pack)
    ("verify-pack" . ngit-cmd-verify-pack)
    ("verify-commit" . ngit-cmd-verify-commit)
    ("verify-tag" . ngit-cmd-verify-tag)
    ("repack" . ngit-cmd-repack)
    ("gc" . ngit-cmd-gc)
    ("maintenance" . ngit-cmd-maintenance)
    ("prune" . ngit-cmd-prune)
    ("pack-refs" . ngit-cmd-pack-refs)
    ("count-objects" . ngit-cmd-count-objects)
    ("reflog" . ngit-cmd-reflog)
    ("fsck" . ngit-cmd-fsck)
    ("hash-object" . ngit-cmd-hash-object)
    ("write-tree" . ngit-cmd-write-tree)
    ("read-tree" . ngit-cmd-read-tree)
    ("mktree" . ngit-cmd-mktree)
    ("mktag" . ngit-cmd-mktag)
    ("unpack-file" . ngit-cmd-unpack-file)
    ("update-ref" . ngit-cmd-update-ref)
    ("update-index" . ngit-cli-update-index)
    ("add" . ngit-cmd-add)
    ("commit" . ngit-cmd-commit)
    ("commit-tree" . ngit-cmd-commit-tree)
    ("reset" . ngit-cmd-reset)
    ("switch" . ngit-cmd-switch)
    ("checkout" . ngit-cmd-checkout)
    ("rm" . ngit-cmd-rm)
    ("mv" . ngit-cmd-mv)
    ("restore" . ngit-cmd-restore)
    ("stash" . ngit-cmd-stash)
    ("branch" . ngit-cmd-branch)
    ("tag" . ngit-cmd-tag)
    ("for-each-ref" . ngit-cmd-for-each-ref)
    ("fast-export" . ngit-cmd-fast-export)
    ("fast-import" . ngit-cmd-fast-import)))

(defun ngit-cli-list-files (repo args)
  "Load the index listing implementation only for ls-files."
  (require 'ngit-ls-files)
  (ngit-cmd-list-files repo args))

(defun ngit-cli-status (repo args)
  "Render status using the repository's byte-quoting policy.
Read core.quotePath eagerly: git_default_core_config() rejects a bad value
before status prints anything."
  (let ((ngit--quote-high-bytes (ngit-config-bool repo "core.quotepath" t)))
    (ngit-cmd-status repo args)))

(defun ngit-cli-version (_repo args)
  "Handle the version command and its optional build report ARGS."
  (require 'ngit-version)
  (ngit-version-main args))

(defun ngit-cli--exec-path ()
  "Print ngit's own executable prefix, matching git --exec-path's query."
  (require 'ngit-exec-path)
  (princ (ngit-exec-path-value))
  (princ "\n")
  0)

(defun ngit-cli--doc-path (kind)
  "Print the ngit installation documentation path of KIND."
  (let* ((prefix (expand-file-name ".." ngit-native--dir))
         (relative (cdr (assq kind '((html . "share/doc/git/html")
                                     (man . "share/man")
                                     (info . "share/info"))))))
    (princ (expand-file-name relative prefix))
    (princ "\n")
    0))


(defun ngit-cli--split-command-line (value description)
  "Split VALUE using Git's split_cmdline rules, labeling errors with DESCRIPTION."
  (let ((i 0) (n (length value)) quote word words)
    (while (< i n)
      (let ((c (aref value i)))
        (cond
         ((and (null quote) (memq c '(32 9 10 13)))
          (push (apply #'string (nreverse word)) words)
          (setq word nil)
          (while (and (< (1+ i) n) (memq (aref value (1+ i)) '(32 9 10 13)))
            (setq i (1+ i))))
         ((and (null quote) (memq c '(?\' ?\"))) (setq quote c))
         ((eq c quote) (setq quote nil))
         (t
          (when (and (= c ?\\) (not (eq quote ?\')))
            (setq i (1+ i))
            (when (= i n)
              (ngit--die "fatal: %s: cmdline ends with \\" description))
            (setq c (aref value i)))
          (push c word))))
      (setq i (1+ i)))
    (when quote (ngit--die "fatal: %s: unclosed quote" description))
    (nreverse (cons (apply #'string (nreverse word)) words))))

(defun ngit-cli--split-alias (name value)
  "Split VALUE using Git's split_cmdline rules for alias NAME."
  (ngit-cli--split-command-line value (format "bad alias.%s string" name)))

(defvar ngit-cli--alias-paginate nil "Pager choice accumulated during alias expansion.")
(defvar ngit--config-pager-command-child)

(declare-function ngit-cli--external-command-path "ngit-exec-path" (name))
(declare-function ngit-cli--run-external-command "ngit-external-command" (args))

(defun ngit-cli--alias-options (name args)
  "Consume safe global options in alias NAME's ARGS."
  (while (and args (string-prefix-p "-" (car args)))
    (let ((option (pop args)))
      (cond
       ((member option '("-p" "--paginate")) (setq ngit-cli--alias-paginate t))
       ((or (member option '("-c" "--config-env"))
            (string-prefix-p "--config-env=" option))
        (require 'ngit-config-parameters)
        (let ((value (if (string-prefix-p "--config-env=" option)
                         (substring option 13) (pop args))))
          (unless value
            (ngit-config-parameters--usage
             (if (equal option "-c") "-c expects a configuration string"
               "no config key given for --config-env")))
          (if (equal option "-c") (ngit-config-parameters--push value)
            (ngit-config-parameters--push-env value))
          (setq ngit--config-cache nil)))
       ((or (member option '("-C" "--bare" "--git-dir" "--work-tree"
                             "-P" "--no-pager"))
            (string-prefix-p "--git-dir=" option)
            (string-prefix-p "--work-tree=" option))
        (ngit--die "fatal: alias '%s' changes environment variables.\nYou can use '!git' in the alias to do this" name))
       (t
        (require 'ngit-config-parameters)
        (ngit-config-parameters--usage (concat "unknown option: " option))))))
  (unless args (ngit--die "fatal: empty alias for %s" name))
  args)

(defun ngit-cli--shell-alias (repo value args)
  "Run shell alias VALUE with appended ARGS in REPO's worktree."
  (require 'ngit-hook)
  (require 'ngit-exec-path)
  (ngit-exec-path-setup)
  (if (and (fboundp 'ngit-windows-p) (ngit-windows-p))
      (progn
        (when (and args (member (getenv "NGIT_WINDOWS_SHELL") '(nil "")))
          (ngit--die "fatal: Windows shell aliases with arguments require NGIT_WINDOWS_SHELL"))
      (let* ((shell (substring value 1))
             (command (concat shell
                              (mapconcat
                               (lambda (arg)
                                 (concat " " (ngit-transport--shell-quote arg)))
                               args "")))
             (environment (ngit-hook--env-apply
                           process-environment
                           (if repo (ngit-hook--repository-env repo) '("GIT_PREFIX="))))
             (conn (ngit-win-process-spawn
                    (ngit-win-process-shell command) environment
                    (if repo (ngit--hook-cwd repo) default-directory)
                    'inherit 'inherit nil)))
        (ngit-win-process-close conn)))
  (let* ((shell (substring value 1))
         (environment (ngit-hook--env-apply
                       process-environment
                       (if repo (ngit-hook--repository-env repo) '("GIT_PREFIX="))))
         (cwd (if repo (ngit--hook-cwd repo) default-directory))
         (av (ngit-transport--cstring-vector
              (append (list "/bin/sh" "-c"
                            (if args (concat shell " \"$@\"") shell) shell) args)))
         (ev (ngit-transport--cstring-vector environment))
         (cv (ngit-transport--cstring-vector (list cwd)))
         (pid (if (and (boundp 'ngit--config-pager-command-child)
                       ngit--config-pager-command-child)
                  0
                (syscall-direct ngit-transport--sys-fork 0 0 0 0 0 0))))
    ;; Shell aliases inherit all three standard descriptors, including stdin.
    ;; The hook runner intentionally replaces stdin, so use its byte-safe
    ;; argv/environment and wait substrate without its descriptor redirection.
    ;; A disposable pager writer becomes the shell itself: its supervisor can
    ;; then cancel and reap that exact PID, matching Git's clean_on_exit policy.
    (when (= pid 0)
      (when (< (syscall-direct ngit-transport--sys-chdir
                              (ptr-read-u64 (cdr cv) 0) 0 0 0 0 0) 0)
        (syscall-direct ngit-transport--sys-exit 128 0 0 0 0 0))
      (syscall-direct ngit-transport--sys-execve
                      (ptr-read-u64 (cdr av) 0) (cdr av) (cdr ev) 0 0 0)
      (syscall-direct ngit-transport--sys-exit 127 0 0 0 0 0))
    (nl-ffi-memory-release (car av))
    (nl-ffi-memory-release (car ev))
    (nl-ffi-memory-release (car cv))
    (when (< pid 0) (ngit--die "fatal: fork failed (errno %d)" (- pid)))
    (ngit-transport-close (vector ngit-transport--tag pid -1 -1 nil nil)))))

(defun ngit-cli--expand-alias (args)
  "Return expanded ARGS, or a numeric shell-alias exit status."
  (let ((original (car args)) seen alias repo result)
    (while (and (listp args) (not (assoc (car args) ngit--commands))
                (progn
                  (setq alias nil)
                  (require 'ngit-exec-path)
                  (unless (ngit-cli--external-command-path (car args))
                    (setq repo (condition-case nil (ngit-discover) (error nil))
                          alias (ngit-config-get repo (concat "alias." (car args)))))
                  alias))
      (let ((name (car args)))
        (when (member name seen)
          (ngit--die "fatal: alias loop detected: expansion of '%s' does not terminate:%s"
                     original
                     (mapconcat (lambda (item)
                                  (concat "\n  " item
                                          (cond ((equal item name) " <==")
                                                ((equal item (car seen)) " ==>")
                                                (t ""))))
                                (nreverse seen) "")))
        (push name seen)
        (unless (stringp alias) (setq alias ""))
        (when (equal (cadr args) "-h")
          (ngit-native-write-stderr (format "'%s' is aliased to '%s'\n" name alias)))
        (if (string-prefix-p "!" alias)
            (setq result
                  (if (and ngit-cli--alias-paginate
                           (fboundp 'ngit--config-with-pager)
                           (ngit--config-pager-tty-p 1))
                      (ngit--config-with-pager
                       (lambda (arguments) (ngit-cli--shell-alias repo alias arguments))
                       (cdr args))
                    (ngit-cli--shell-alias repo alias (cdr args)))
                  args nil)
          (let ((expanded (ngit-cli--alias-options name (ngit-cli--split-command-line
                                                   alias (format "bad alias.%s string" name)))))
            (when (equal name (car expanded)) (ngit--die "fatal: recursive alias: %s" name))
            (setq args (append expanded (cdr args)))))))
    (cond
     (result result)
     ((and seen (not (assoc (car args) ngit--commands))
           (not (ngit-cli--external-command-path (car args))))
      (ngit-native-write-stderr
       (format "expansion of alias '%s' failed; '%s' is not a git command\n" original (car args)))
      1)
     (t
      (when (and seen (boundp 'ngit-main--lazy-modules))
        (dolist (module (cdr (assoc (car args) ngit-main--lazy-modules)))
          (require (intern module))))
      args))))

(declare-function ngit-worktree-repair--discovery-error "ngit-worktree-repair" ())

(autoload 'ngit-cmd-diff-plumbing "ngit-diff-plumbing")
(autoload 'ngit-cmd-difftool "ngit-difftool")
(autoload 'ngit-cmd-filter-branch "ngit-filter-branch")
(autoload 'ngit-cmd-subtree "ngit-subtree")
(autoload 'ngit-cmd-instaweb "ngit-instaweb")
(autoload 'ngit-cmd-mergetool "ngit-mergetool")

(defun ngit-cli--dispatch-command (args)
  "Dispatch command line ARGS after global configuration processing."
  (let ((default-directory default-directory)
        (ngit--invocation-directory nil)
        (ngit-cli--alias-paginate nil)
        (ngit--out nil))
    (while (and args (string= (car args) "-C"))
      (setq default-directory (file-name-as-directory
                               (expand-file-name (cadr args)))
            args (cddr args)))
    (setq ngit--invocation-directory default-directory)
    (condition-case err
        (progn
          (unless (assoc (car args) ngit--commands)
            (setq args (ngit-cli--expand-alias args))
            ;; Re-enter the command boundary after expansion so config and
            ;; pager handling sees the actual command.  -c values have already
            ;; been exported by the config parser and survive this boundary.
            (when (and (listp args) (assoc (car args) ngit--commands))
              (setq args (ngit-main (if ngit-cli--alias-paginate
                                        (cons "-p" args) args)))))
          (if (numberp args) args
            (let ((cmd (assoc (car args) ngit--commands)))
              (if (null cmd)
                  (if (null args) (progn (require 'ngit-help) (ngit-help-overview) 1)
                  (if (progn
                        (require 'ngit-exec-path)
                        (ngit-cli--external-command-path (car args)))
                      (progn
                        (require 'ngit-external-command)
                        (ngit-cli--run-external-command args))
                    (progn
                      (require 'ngit-command-list)
                      (ngit-native-write-stderr
                       (format "git: '%s' is not a git command. See 'git --help'.\n"
                               (car args)))
                      (let ((similar (ngit-command-list--similar (car args))))
                        (when similar
                          (ngit-native-write-stderr
                           (concat "\nThe most similar command"
                                   (if (cdr similar) "s are\n" " is\n")
                                   (mapconcat (lambda (name) (concat "\t" name))
                                              similar "\n") "\n"))))
                      1)))
                (if (and (member (cdr args) '(("-h") ("--git-completion-helper")))
                         (member (car cmd)
                                 (if (equal (cadr args) "--git-completion-helper")
                                     '("archive" "check-ignore" "interpret-trailers"
                                       "notes" "stripspace" "symbolic-ref")
                                   '("log" "show" "whatchanged" "cherry" "show-branch"
                                   "rev-list" "describe" "ls-files"
                                   "blame" "annotate" "grep" "rev-parse" "cat-file" "ls-tree"
                                   "diff-tree" "diff-index" "diff-files"
                                   "status" "commit" "add" "rm" "mv" "restore"
                            "reset" "switch" "checkout" "branch" "tag" "clean" "column"
                                   "stash" "merge" "rebase" "cherry-pick" "revert" "fetch" "pull"
                                   "push" "clone" "remote" "config" "init" "worktree"
                                   "for-each-ref" "fast-export" "commit-tree" "write-tree" "mktree"
                                   "verify-commit" "verify-tag"
                                   "mktag" "unpack-file" "read-tree" "update-ref"
                                   "merge-tree" "archive" "check-ignore" "check-ref-format"
                                   "interpret-trailers" "notes" "stripspace" "symbolic-ref" "var"))))
                    (if (equal (cadr args) "-h")
                        (ngit--option-help (car cmd))
                      (require 'ngit-cli-usage)
                      (princ (concat (mapconcat #'identity
                                               (ngit-cli--completion-option-names (car cmd)) " ")
                                     "\n"))
                      0)
                  (let* ((ngit-command-name (car cmd))
                         (ngit--quote-policy-repo
                          (if (or (member (car cmd) '("init" "init-db" "clone" "upload-pack" "upload-archive" "receive-pack" "http-backend" "http-fetch" "credential-cache--daemon" "column"
                                                      "remote-ext" "remote-fd"))
                                  (and (equal (car cmd) "submodule") (equal (cadr args) "-h"))
                                  (and (equal (car cmd) "rev-parse")
                                       (member (cadr args)
                                               '("--sq-quote" "--local-env-vars"))))
                              nil
                            (if (member (car cmd)
                                        '("credential" "credential-cache" "credential-store" "ls-remote" "merge-file" "grep" "shortlog"
                                          "index-pack" "verify-pack" "config" "diff" "difftool" "mergetool" "help"
                                          "archive" "check-ref-format" "var"
                                          "stripspace" "symbolic-ref" "interpret-trailers" "bundle" "daemon" "mailsplit" "mailinfo" "patch-id" "get-tar-commit-id"
                                          "diagnose" "bugreport"))
                                ;; Only "not a repository" is optional.
                                (condition-case err (ngit-discover)
                                  (error
                                   (unless (or (and (equal (car cmd) "config")
                                                    (eq (car err) 'ngit-dubious-ownership))
                                               (and (stringp (cadr err))
                                                    (string-prefix-p
                                                     "fatal: not a git repository" (cadr err))))
                                     (signal (car err) (cdr err)))))
                              (ngit-discover))))
                       (ngit--quote-high-bytes 'config)
                       (ngit-i18n-option nil)
                       (ngit-i18n--cache nil)
                       (ngit-i18n-writing (and (member (car cmd) '("cherry-pick" "revert" "rebase" "am"))
                                               t))
                       (cmd-args (ngit-cli--encoding-option (car cmd) (cdr args)))
                       (cmd-args (if (seq-some (lambda (a)
                                                 (or (string-prefix-p "--no-" a)
                                                     (string-prefix-p "--with" a)))
                                               cmd-args)
                                     (progn (require 'ngit-cli-options)
                                            (ngit-cli-options--negate (car cmd) cmd-args))
                                   cmd-args))
                       (ngit-cli--option-retry-args cmd-args)
                       (ngit-cli--option-dispatch-command (car cmd)))
                  (prog1
                    (condition-case retry
                        (funcall (cdr cmd) ngit--quote-policy-repo cmd-args)
                      (ngit-option-prefix-retry
                       (let ((ngit-cli--unexpanded-option-args cmd-args)
                             (ngit-cli--option-retry-args nil))
                         (funcall (cdr cmd) ngit--quote-policy-repo (cadr retry)))))
                  (ngit--flush))))))))
      (error
       (when (and (eq (car err) 'ngit-dubious-ownership)
                  (equal (car args) "worktree") (equal (cadr args) "repair"))
         (require 'ngit-worktree-repair)
         (let ((diagnostic (ngit-worktree-repair--discovery-error)))
           (when diagnostic (setq err (list 'ngit-fatal diagnostic 128)))))
       (ngit--flush)
       (unless (and (eq (car err) 'ngit-fatal) (equal (cadr err) ""))
         (ngit-native-write-stderr
          (concat (if (memq (car err) '(ngit-fatal ngit-rev-unknown-name ngit-dubious-ownership))
                      (cadr err)
                    (error-message-string err))
                  "\n")))
       (or (and (eq (car err) 'ngit-fatal) (nth 2 err)) 128)))))

(defun ngit-cli--main (args)
  "Handle early global queries, then dispatch command ARGS."
  (cond
   ((eq (car args) 'ngit--global-exec-path)
    (ngit-cli--exec-path))
   ((memq (car args) '(ngit--global-html-path ngit--global-man-path
                       ngit--global-info-path))
    (ngit-cli--doc-path
     (cdr (assq (car args) '((ngit--global-html-path . html)
                             (ngit--global-man-path . man)
                             (ngit--global-info-path . info))))))
   ((and (consp (car args))
         (eq (caar args) 'ngit--global-list-cmds))
    (require 'ngit-command-list)
    (ngit-cli--list-cmds (cadar args)))
   ((equal (car args) "version")
    (ngit-cli-version nil (cdr args)))
   (t (ngit-cli--dispatch-command args))))

(defvar ngit-cli--supervised nil)
(declare-function ngit-transport-guard "ngit-transport-guard" (budget command))
(declare-function ngit-transport-memory-budget "ngit-transport-memory" ())

(declare-function ngit-filter--stop-all "ngit-filter" ())

(defvar ngit-at-exit nil
  "Functions to call once the command has finished.")

(defun ngit-cli--run (args)
  (unwind-protect
      (if (fboundp 'ngit--config-main)
          (ngit--config-main #'ngit-cli--main args)
        (ngit-cli--main args))
    (when (fboundp 'ngit-filter--stop-all) (ngit-filter--stop-all))
    (while ngit-at-exit (funcall (pop ngit-at-exit)))))

(defun ngit-main (args)
  "Run the git-style command line ARGS; return the exit status."
  ;; Config may load before or after the CLI.  Resolve the boundary on each
  ;; call, keeping standalone CLI loading usable without generic advice.
  (let ((scan args) (kept nil) (server nil))
    ;; A pipe protocol owns stdout even when an invocation asks for a pager.
    ;; Inspect only global options, preserving option values and command args.
    (while (and scan (string-prefix-p "-" (car scan)))
      (let ((option (pop scan)))
        (unless (member option '("-p" "--paginate" "-P" "--no-pager"))
          (push option kept)
          (when (member option '("-C" "-c" "--config-env" "--git-dir"
                                 "--work-tree" "--namespace" "--super-prefix"
                                 "--shallow-file" "--attr-source"))
            (when scan (push (pop scan) kept))))))
    (setq server (equal (car scan) "status-server"))
    (when server (setq args (append (nreverse kept) scan)))
    (if (or ngit-cli--supervised (ngit-windows-p)
            (not (or (getenv "NGIT_MEMORY_BUDGET_MIB")
                     (member (car scan) '("clone" "fetch" "pull")))))
        (ngit-cli--run args)
      (require 'ngit-transport-memory)
      (let ((budget (condition-case err
                        (ngit-transport-memory-budget)
                      (error
                       (ngit-native-write-stderr (concat (error-message-string err) "\n"))
                       nil))))
        (if (not budget) 2
          (require 'ngit-transport-guard)
          (let ((ngit-cli--supervised t))
            (ngit-transport-guard budget (lambda () (ngit-cli--run args)))))))))

(provide 'ngit-cli)

;;; ngit-cli.el ends here
