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
      (princ (if ngit--out-externals (ngit-diff-helper-expand text) text)))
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

(defun ngit--die (fmt &rest args)
  (signal 'ngit-fatal (list (apply #'format fmt args))))

(defun ngit--die-with (status fmt &rest args)
  "Like `ngit--die' but exit with STATUS (e.g. 129 for usage errors)."
  (signal 'ngit-fatal (list (apply #'format fmt args) status)))

(declare-function ngit-cli-options--option-error "ngit-cli-options"
                  (command arg fmt &rest args))
(declare-function ngit-cli-options--missing-option-value "ngit-cli-options"
                  (command arg))
(declare-function ngit-cli-options--known-option-p "ngit-cli-options"
                  (command arg))
(declare-function ngit-cli--usage-text "ngit-cli-usage" (command))
(declare-function ngit-cli--usage-stream "ngit-cli-usage" (command))

(defun ngit--option-error (command arg fmt &rest args)
  "Report ARG as an invalid option for COMMAND using Git's usage text."
  (require 'ngit-cli-options)
  (apply #'ngit-cli-options--option-error command arg fmt args))

(defvar ngit-cli--option-retry-args nil
  "Argv of the command being re-run with expanded long-option prefixes.")
(defvar ngit-cli--option-dispatch-command nil
  "Name of the command whose parser may request a prefix retry.")

(defun ngit-cli--option-retry-label (command args)
  "Return the option parser label for COMMAND and ARGS."
  (unless (member command '("add" "commit" "rm" "mv" "status" "reset"
                            "restore" "switch" "checkout" "branch" "tag"
                            "clean" "grep" "blame" "describe" "for-each-ref" "cat-file"
                            "ls-files" "ls-tree" "config" "init" "worktree"
                            "remote" "merge" "rebase" "fetch" "push" "clone"
                            "stash" "diff"))
    (setq command nil))
  (when (and (equal command "diff") (equal (car args) "--no-index"))
    (setq command "diff --no-index"))
  (let* ((sub (and (member command '("stash" "config" "remote" "worktree"))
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
                             "worktree remove" "worktree prune" "diff --no-index")))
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
            ((string= a "--") (setq end t))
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
  "Number of leading hex digits shared by the 20-byte names A and B.
B's name starts at byte START (default 0), so a pack's name table needs
no substring."
  (let ((i 0) (s (or start 0)))
    (while (and (< i 20) (= (aref a i) (aref b (+ s i)))) (setq i (1+ i)))
    (if (= i 20)
        40
      (+ (* 2 i) (if (= (/ (aref a i) 16) (/ (aref b (+ s i)) 16)) 1 0)))))

(defun ngit--abbrev-len (repo bin len)
  "git's find_unique_abbrev: LEN extended past the names next to BIN in
each pack and past the loose names sharing its first two bytes.
This runs once per pack for every name `log --format=%h' prints, so
the loop is open-coded: a neighbour whose second byte differs from
BIN's shares at most three digits and is skipped without counting."
  (let ((cur len) (b0 (aref bin 0)) (b1 (aref bin 1))
        (packs (ngit-repo-packs repo)))
    (while packs
      (let ((map (ngit--pack-map (car packs))))
        (if map
            (let* ((r (ngit--pack-range (car packs) b0))
                   (names (+ map 1032))
                   ;; A corrupt fanout must not lead past the mapping.
                   (hi (min (cdr r) (aref (car packs) 2))) (lo (min (car r) hi))
                   (pos (ngit--map-lower-bound names lo hi bin 20))
                   (next (if (and (< pos hi)
                                  (= 0 (ngit--map-compare (+ names (* 20 pos)) bin 20)))
                             (1+ pos)
                           pos))
                   (prev (1- pos)))
              (when (and (< next hi)
                         (or (< cur 4) (= (ptr-read-u8 (+ names (* 20 next)) 1) b1)))
                (let ((c (ngit--map-common-hex-digits bin (+ names (* 20 next)))))
                  (when (and (< c 32) (>= c cur)) (setq cur (1+ c)))))
              (when (and (>= prev lo)
                         (or (< cur 4) (= (ptr-read-u8 (+ names (* 20 prev)) 1) b1)))
                (let ((c (ngit--map-common-hex-digits bin (+ names (* 20 prev)))))
                  (when (and (< c 32) (>= c cur)) (setq cur (1+ c))))))
      (let* ((slice (ngit--pack-slice (car packs) b0))
             (count (/ (length slice) 20)))
        (when (> count 0)
          (let* ((pos (ngit--slice-lower-bound slice bin))
                 (next (if (and (< pos count)
                                (eq t (compare-strings slice (* 20 pos) (+ 20 (* 20 pos))
                                                       bin 0 20)))
                           (1+ pos)
                         pos))
                 (prev (1- pos)))
            (when (and (< next count)
                       (or (< cur 4) (= (aref slice (+ (* 20 next) 1)) b1)))
              (let ((c (ngit--common-hex-digits bin slice (* 20 next))))
                (when (and (< c 32) (>= c cur)) (setq cur (1+ c)))))
            (when (and (>= prev 0)
                       (or (< cur 4) (= (aref slice (+ (* 20 prev) 1)) b1)))
              (let ((c (ngit--common-hex-digits bin slice (* 20 prev))))
                (when (and (< c 32) (>= c cur)) (setq cur (1+ c))))))))))
      (setq packs (cdr packs)))
    (let* ((hex (ngit-hex bin))
           (rest (substring hex 2))
           (prefix (substring hex 2 4)))
      (dolist (f (gethash prefix (ngit-loose-names repo (substring hex 0 2))))
        (unless (string= f rest)
          (let ((i 2))
            (while (and (< i 38) (= (aref f i) (aref rest i))) (setq i (1+ i)))
            (let ((c (+ 2 i)))
              (when (and (< c 32) (>= c cur)) (setq cur (1+ c))))))))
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
        (let* ((abbrev (if (or (>= len 40) (null repo))
                           (substring hex 0 (min 40 len))
                         (substring hex 0 (min 40 (ngit--abbrev-len repo (ngit-unhex hex) len))))))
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
             ;; Plain --abbrev-ref stays here for HEAD and @ (the common
             ;; prompt query); other names need the ambiguity rules there.
             (or extended
                 (and (member "--abbrev-ref" args)
                      (seq-find (lambda (arg)
                                  (not (or (string-prefix-p "-" arg)
                                           (member arg '("HEAD" "@")))))
                                args)
                      t))))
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
          (cond ((string= a "--end-of-options")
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
                 (ngit--emit "sha1\n"))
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

(defun ngit-cmd-symbolic-ref (repo args)
  (let* ((short (member "--short" args))
         (name (or (let ((r nil)) (dolist (a args) (unless (or r (string-prefix-p "-" a)) (setq r a))) r) "HEAD"))
         (val (ngit-read-ref repo name)))
    (unless (and val (string-prefix-p "ref: " val))
      (ngit--die "fatal: ref %s is not a symbolic ref" name))
    (let ((target (substring val 5)))
      (ngit--emit (if (and short (string-prefix-p "refs/heads/" target))
                      (substring target 11)
                    target)
                  "\n"))
    0))

;;;; cat-file / ls-tree

(defvar ngit--cat-file-pack-info (make-hash-table :test 'equal))

(defun ngit--cat-file-pack-info (pack)
  "Index packed object disk sizes and pack offsets to IDs for PACK."
  (let ((path (aref pack 0)))
    (or (gethash path ngit--cat-file-pack-info)
        (let* ((n (aref pack 2))
               (names (ngit-native-read-bytes (aref pack 1) 1032 (* 20 n)))
               (entries nil) (offsets nil)
               (sizes (make-hash-table :test 'eql))
               (oids (make-hash-table :test 'eql)))
          (dotimes (i n)
            (let ((offset (ngit--pack-offset pack i)))
              (push offset offsets)
              (puthash offset (ngit-hex (substring names (* i 20) (* (1+ i) 20))) oids)))
          (setq offsets (sort offsets #'<))
          (setq entries offsets)
          (while (cdr entries)
            (puthash (car entries) (- (cadr entries) (car entries)) sizes)
            (setq entries (cdr entries)))
          (when entries
            (puthash (car entries)
                     (- (ngit-native-file-size path) 20 (car entries)) sizes))
          (puthash path (vector sizes oids) ngit--cat-file-pack-info)))))

(defun ngit--cat-file-delta-base (repo hex)
  "Return HEX's pack delta base, or an all-zero ID for a non-delta object."
  (let* ((hit (ngit--find-packed repo (ngit-unhex hex)))
         (zero (make-string 40 ?0)))
    (if (not hit) zero
      (let* ((pack (car hit)) (offset (ngit--pack-offset pack (cdr hit)))
             (path (aref pack 0)) (got (ngit-native-read-head path offset 32))
             (header (ngit-native-head-bytes (min got 32)))
             (c (aref header 0)) (type (logand (ash c -4) 7)) (p 1))
        (while (/= 0 (logand c 128)) (setq c (aref header p) p (1+ p)))
        (cond
         ((= type 6)
          (setq c (aref header p) p (1+ p))
          (let ((rel (logand c 127)))
            (while (/= 0 (logand c 128))
              (setq c (aref header p) p (1+ p)
                    rel (+ (ash (1+ rel) 7) (logand c 127))))
            (or (gethash (- offset rel)
                         (aref (ngit--cat-file-pack-info pack) 1)) zero)))
         ((= type 7) (ngit-hex (substring header p (+ p 20))))
         (t zero))))))

(defun ngit--cat-file-disk-size (repo hex)
  "Return the stored size for HEX, using loose files or pack index offsets."
  (let ((hit (ngit--find-packed repo (ngit-unhex hex))))
    (if hit
        (let* ((pack (car hit)) (offset (ngit--pack-offset pack (cdr hit))))
          (gethash offset (aref (ngit--cat-file-pack-info pack) 0)))
      (let ((loose (ngit--loose-path repo hex)))
        (if (file-exists-p loose) (file-attribute-size (file-attributes loose)) 0)))))

(defun ngit--cat-file-batch-format-validate (format)
  "Validate custom batch FORMAT before object enumeration, like expand_atom."
  (let ((i 0) (n (length format)))
    (while (< i n)
      (let ((p (string-match "%" format i)))
        (if (null p) (setq i n)
          (setq i (1+ p))
          (when (< i n)
            (if (= (aref format i) ?%)
                (setq i (1+ i))
              (when (= (aref format i) ?\()
                (let ((end (string-match ")" format i)))
                  (unless end (ngit--die "fatal: bad cat-file format: %s" (substring format (1- i))))
                  (unless (member (substring format (1+ i) end)
                                  '("objectname" "objecttype" "objectsize"
                                    "objectsize:disk" "deltabase" "rest"))
                    (ngit--die "fatal: bad cat-file format: %%(%s)"
                               (substring format (1+ i) end)))
                  (setq i (1+ end)))))))))))

(defun ngit--cat-file-batch-format (repo format hex type size &optional rest)
  "Expand FORMAT for a batch cat-file record, per builtin/cat-file.c.
The Git v2.47.3 `expand_format' recognizes metadata atoms and C-style escapes."
  (let ((i 0) (n (length format)) (out nil))
    (while (< i n)
      (let ((p (string-match "%" format i)))
        (if (null p)
            (progn (push (substring format i) out) (setq i n))
          (when (> p i) (push (substring format i p) out))
          (setq i (1+ p))
          (if (>= i n)
              (push "%" out)
            (let ((c (aref format i)))
              (cond ((= c ?%) (push "%" out) (setq i (1+ i)))
                    ((= c ?\()
                     (let ((end (string-match ")" format i)))
                       (unless end (ngit--die "fatal: bad cat-file format: %s" (substring format (1- i))))
                       (let ((atom (substring format (1+ i) end)))
                         (push (cond ((string= atom "objectname") hex)
                                     ((string= atom "objecttype") type)
                                     ((string= atom "objectsize") (number-to-string size))
                                   ((string= atom "objectsize:disk")
                                    (number-to-string (ngit--cat-file-disk-size repo hex)))
                                   ((string= atom "deltabase") (ngit--cat-file-delta-base repo hex))
                                     ((string= atom "rest") (or rest ""))
                                     (t (ngit--die "fatal: bad cat-file format: %%(%s)" atom))) out))
                       (setq i (1+ end))))
                    (t (push (substring format (1- i) (1+ i)) out)
                       (setq i (1+ i)))))))))
    (apply #'concat (nreverse out))))

(defun ngit--tree-line (mode type hex path)
  (concat (make-string (max 0 (- 6 (length mode))) ?0) mode " " type " " hex
          "\t" (ngit-quote-path path) "\n"))

(defun ngit--tree-line-zero (mode type hex path)
  "Emit one -z record like builtin/ls-tree.c's show_tree_common_default_long."
  (concat (make-string (max 0 (- 6 (length mode))) ?0) mode " " type " " hex
          "\t" path "\0"))

(defun ngit--ls-tree-object-size (repo mode hex)
  ;; `expand_objectsize' in builtin/ls-tree.c resolves the stored object size.
  "Return the object payload size for MODE and HEX, or nil for a gitlink."
  (unless (string= mode "160000")
    (length (cdr (ngit-read-object repo (ngit-unhex hex))))))

(defun ngit--ls-tree-format-size (repo type hex padded)
  ;; `expand_objectsize' uses '-' for non-blobs; `show_tree_long' uses BAD
  ;; when a blob's object data cannot be read.
  "Return generic ls-tree size text for TYPE and HEX, padded when PADDED."
  (if (not (string= type "blob"))
      (if padded (format "%7s" "-") "-")
    (let ((size (condition-case nil
                    (ngit--ls-tree-object-size repo "100644" hex)
                  (error (ngit--die "fatal: could not get object info about '%s'" hex)))))
      (if padded (format "%7d" size) (number-to-string size)))))

(defun ngit--ls-tree-format-value (repo format atom mode type hex full-hex path zero)
  "Return the formatted value of ls-tree ATOM for one entry."
  (cond
   ((string= atom "objectmode") (concat (make-string (max 0 (- 6 (length mode))) ?0) mode))
   ((string= atom "objecttype") type)
   ((string= atom "objectname") hex)
   ((string= atom "objectsize") (ngit--ls-tree-format-size repo type full-hex nil))
   ((string= atom "objectsize:padded")
    (if (and (string= format "%(objectmode) %(objecttype) %(objectname) %(objectsize:padded)%x09%(path)")
             (not (string= type "blob")))
        (format "%7s" "-")
      (condition-case nil
          (ngit--ls-tree-format-size repo type full-hex t)
        (ngit-fatal
         (if (string= format "%(objectmode) %(objecttype) %(objectname) %(objectsize:padded)%x09%(path)")
             (format "%7s" "BAD")
           (signal 'ngit-fatal (list (format "fatal: could not get object info about '%s'" full-hex))))))))
   ((string= atom "path")
    (if (and zero (member format '("%(path)"
                                   "%(objectmode) %(objecttype) %(objectname)%x09%(path)"
                                   "%(objectmode) %(objecttype) %(objectname) %(objectsize:padded)%x09%(path)")))
        path
      (ngit-quote-path path)))
   (t (ngit--die "fatal: bad ls-tree format: %%(%s)" atom))))

(defun ngit--ls-tree-format (repo format mode type hex full-hex path zero)
  ;; `strbuf_expand_literal' and `strbuf_expand_bad_format' define these escapes
  ;; and diagnostics; `cmd_ls_tree' dispatches canonical formats specially.
  "Expand ls-tree FORMAT for one entry, following builtin/ls-tree.c.
PATH is raw; generic format paths use Git quoting, except recognized -z
fast paths, which use raw bytes."
  (let ((i 0) (n (length format)) (pieces nil))
    (while (< i n)
      (let ((percent (string-match "%" format i)))
        (if (null percent)
            (progn (push (substring format i) pieces) (setq i n))
          (when (> percent i) (push (substring format i percent) pieces))
          (setq i (1+ percent))
          (when (>= i n) (ngit--die "fatal: bad ls-tree format: element '%s' does not start with '('" ""))
          (let ((c (aref format i)))
            (cond
             ((= c ?%) (push "%" pieces) (setq i (1+ i)))
             ((= c ?n) (push "\n" pieces) (setq i (1+ i)))
             ((= c ?x)
              (if (and (<= (+ i 2) (1- n))
                       (string-match-p "\\`[[:xdigit:]][[:xdigit:]]\\'" (substring format (1+ i) (+ i 3))))
                  (progn
                    (push (unibyte-string (string-to-number (substring format (1+ i) (+ i 3)) 16)) pieces)
                    (setq i (+ i 3)))
                (ngit--die "fatal: bad ls-tree format: element '%s' does not start with '('" (substring format i))))
             ((= c ?\()
              (let ((end (string-match ")" format i)))
                (unless end
                  (ngit--die "fatal: bad ls-tree format: element '%s' does not end in ')'" (substring format i)))
                (push (ngit--ls-tree-format-value repo format (substring format (1+ i) end)
                                                 mode type hex full-hex path zero)
                      pieces)
                (setq i (1+ end))))
             (t (ngit--die "fatal: bad ls-tree format: element '%s' does not start with '('" (substring format i))))))))
    (apply #'concat (nreverse pieces))))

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

(defun ngit--cat-file-batch-all (repo args)
  "Emit REPO's objects in cat-file batch mode according to ARGS."
  ;; `batch_one_object' and `expand_atom' in builtin/cat-file.c (Git v2.47.3)
  ;; define the batch record formats and the object metadata atoms.
  (require 'ngit-objects)
  (require 'ngit-cli-usage)
  (let ((check nil) (format nil) (batch-mode nil) (unordered nil))
      (dolist (a args)
        (cond ((or (equal a "--batch") (string-prefix-p "--batch=" a))
               (when batch-mode
                 (ngit--die-with 129 "error: only one batch option may be specified"))
               (setq batch-mode "--batch"
                     format (and (string-match "=" a) (substring a (1+ (string-match "=" a))))))
              ((or (equal a "--batch-check") (string-prefix-p "--batch-check=" a))
               (when batch-mode
                 (ngit--die-with 129 "error: only one batch option may be specified"))
               (setq batch-mode "--batch-check" check t
                     format (and (string-match "=" a) (substring a (1+ (string-match "=" a))))))
              ((equal a "--batch-all-objects"))
              ((equal a "--unordered") (setq unordered t))
              ((string-prefix-p "-" a)
               (ngit--option-error "cat-file" a "unsupported cat-file option %s" a))
              (t
               (require 'ngit-cli-usage)
               (ngit-native-write-stderr
                (concat "fatal: batch modes take no arguments\n\n"
                        (apply #'concat (cdr (assoc "cat-file" ngit-cli--usage-texts)))))
               (ngit--die-with 129 ""))))
      (unless batch-mode
        (require 'ngit-cli-usage)
        (ngit-native-write-stderr
         (concat "fatal: '--batch-all-objects' requires a batch mode\n\n"
                 (apply #'concat (cdr (assoc "cat-file" ngit-cli--usage-texts)))))
        (ngit--die-with 129 ""))
      (when format (ngit--cat-file-batch-format-validate format))
      (let ((objects (ngit-pack-all-oids repo unordered)))
        ;; Git's batch-all-objects path enumerates object IDs directly; it does
        ;; not resolve them as revision names (builtin/cat-file.c).
        (dolist (hex objects)
          (let* ((obj (ngit-read-object repo (ngit-unhex hex)))
                 (type (symbol-name (car obj))) (data (cdr obj))
                 (metadata (if format
                               (ngit--cat-file-batch-format repo format hex type (length data))
                             (concat hex " " type " " (number-to-string (length data))))))
            (ngit--emit metadata "\n")
            (ngit--flush)
            (unless check
              (require 'ngit-pack)
              (ngit-pack--write-bytes 1 data)
              (ngit-pack--write-bytes 1 "\n")))))
    0))

(defun ngit--cat-file-batch-option-p (arg)
  "Return non-nil if ARG selects stdin batch contents or metadata."
  (string-match-p "\\`--batch\\(?:-check\\)?\\(?:=\\|\\'\\)" arg))

(declare-function ngit-native-map-stdin-records "ngit-native" (separator function))
(declare-function ngit--checkout-smudge "ngit-checkout" (repo path data))

(defun ngit--cat-file-batch-input (repo args)
  "Read revision names from stdin and emit cat-file batch records."
  (require 'ngit-pack)
  (let ((input-sep "\n") (output-sep "\n") mode check format)
    (dolist (arg args)
      (cond
       ((ngit--cat-file-batch-option-p arg)
        (when mode
          (ngit--die-with 129 "error: only one batch option may be specified"))
        (setq mode arg check (string-prefix-p "--batch-check" arg)
              format (and (string-match "=" arg) (substring arg (match-end 0)))))
       ((equal arg "-Z") (setq input-sep "\0" output-sep "\0"))
       ((equal arg "-z") (setq input-sep "\0"))
       ((string-prefix-p "-" arg)
        (ngit--option-error "cat-file" arg "unsupported cat-file option %s" arg))
       (t
        (require 'ngit-cli-usage)
        (ngit-native-write-stderr
         (concat "fatal: batch modes take no arguments\n\n"
                 (ngit-cli--option-error-usage "cat-file")))
        (ngit--die-with 129 ""))))
    (when format (ngit--cat-file-batch-format-validate format))
    (let ((split-rest (and format (string-search "%(rest)" format))))
      (ngit-native-map-stdin-records
       input-sep
       (lambda (line)
         (let* ((split (and split-rest (string-match "[ \t]+" line)))
                (rest (and split (substring line (match-end 0))))
                (name (if split (substring line 0 split) line))
                (hex (condition-case nil
                         (ngit-rev-parse repo (decode-coding-string name 'utf-8))
                       (ngit-rev-unknown-name nil)))
                (oid (and hex (ngit-unhex hex))))
           (if (and oid (ngit-object-exists-p repo oid))
               (let* ((object (ngit-read-object repo oid))
                      (type (symbol-name (car object)))
                      (data (cdr object))
                      (metadata
                       (if format
                           (ngit--cat-file-batch-format repo format hex type (length data)
                                                        (and rest (decode-coding-string rest 'utf-8)))
                         (format "%s %s %d" hex type (length data)))))
                 (ngit-pack--write-bytes 1 (encode-coding-string metadata 'utf-8))
                 (ngit-pack--write-bytes 1 output-sep)
                 (unless check
                   (ngit-pack--write-bytes 1 data)
                   (ngit-pack--write-bytes 1 output-sep)))
             (ngit-pack--write-bytes 1 (concat name " missing" output-sep)))))))
    0))

(defun ngit--cat-file-convert (repo mode name)
  "Print object NAME with MODE's path-dependent conversion."
  (let* ((ngit-rev-record-path t)
         (ngit-rev-path-context nil)
         (ngit-rev-only-to-die t)
         (hex (condition-case nil (ngit-rev-parse repo name)
                (ngit-rev-unknown-name
                 (ngit--die "fatal: Not a valid object name %s" name))))
         (object (ngit-read-object repo (ngit-unhex hex)))
         (path (car ngit-rev-path-context))
         (file-mode (cdr ngit-rev-path-context)))
    (unless path
      (ngit--die "fatal: <object>:<path> required, only <object> '%s' given" name))
    (cond
     ((equal mode "--filters")
      (require 'ngit-checkout)
      (ngit--emit (if (and (eq (car object) 'blob)
                           (= (logand file-mode #o170000) #o100000))
                      (ngit--checkout-smudge repo path (cdr object))
                    (cdr object))))
     ((eq (car object) 'blob)
      (require 'ngit-show-options)
      (ngit--emit (ngit-show-options-blob-text repo
                                              (concat ":" (decode-coding-string path 'utf-8))
                                              (cdr object))))
     ((eq (car object) 'tree) (ngit--emit-tree repo hex "" nil nil nil))
     (t (ngit--emit (cdr object))))
    0))

(defun ngit-cmd-cat-file (repo args)
  (cond
   ((member "--batch-all-objects" args) (ngit--cat-file-batch-all repo args))
   ((seq-some #'ngit--cat-file-batch-option-p args) (ngit--cat-file-batch-input repo args))
   ((and (member (car args) '("--textconv" "--filters")) (cdr args) (null (cddr args))
         (not (string-prefix-p "-" (cadr args))))
    (ngit--cat-file-convert repo (car args) (cadr args)))
   (t
  (let ((parsed-mode nil) (options '("-t" "-s" "-e" "-p")) (scanning t)
        (cluster-budget (let ((arg (car args)))
                          (if (and (stringp arg) (> (length arg) 2)
                                   (= (aref arg 0) ?-) (/= (aref arg 1) ?-))
                              (1- (length arg)) 0))))
    (while (and args scanning (or (null parsed-mode) (> cluster-budget 0)))
      (setq args (ngit--short-options args "cat-file" "tsep" "" nil))
      (if (member (car args) options)
          (let ((next (pop args)))
            (when (> cluster-budget 0) (setq cluster-budget (1- cluster-budget)))
            (if (and parsed-mode (not (equal parsed-mode next)))
                (ngit--die-with 129 "error: options '%s' and '%s' cannot be used together"
                                next parsed-mode)
              (setq parsed-mode (or parsed-mode next))))
        (setq scanning nil)))
    (let* ((mode (or parsed-mode (car args)))
           (name (if parsed-mode (car args) (cadr args))))
      (when (and (not parsed-mode) (stringp mode) (string-prefix-p "-" mode))
        (require 'ngit-cli-options)
        (let* ((description (ngit-cli-options--option-description "cat-file" mode))
               (takes-value (and description
                                 (string-match-p
                                  (concat (regexp-quote (if (string-match "=" mode)
                                                            (substring mode 0 (match-beginning 0)) mode))
                                          "\\(?:[ =]\\|\\[=\\)")
                                  description))))
          (cond
           ((not (ngit-cli-options--known-option-p "cat-file" mode))
            (ngit--option-error "cat-file" mode
                                (if (and (= (length mode) 2) (= (aref mode 0) ?-))
                                    "error: unknown switch `%c'"
                                  "error: unknown option `%s'")
                                (if (and (= (length mode) 2) (= (aref mode 0) ?-))
                                    (aref mode 1) (substring mode 2))))
           ((and (string-match-p "=" mode) (not takes-value))
            (ngit--option-error "cat-file" mode "")))))
      (unless (and mode name)
        (cond
         ((and mode
               parsed-mode)
          (require 'ngit-cli-usage)
          (ngit-native-write-stderr
           (concat (format "fatal: <object> required with '%s'\n\n" mode)
                   (ngit-cli--option-error-usage "cat-file")))
          (ngit--die-with 129 ""))
         ((and mode (member mode '("blob" "tree" "commit" "tag")))
          (require 'ngit-cli-usage)
          (ngit-native-write-stderr
           (concat "fatal: only two arguments allowed in <type> <object> mode, not 1\n\n"
                   (ngit-cli--option-error-usage "cat-file")))
          (ngit--die-with 129 ""))
         ((null args)
          (require 'ngit-cli-usage)
          (ngit-native-write-stderr (ngit-cli--option-error-usage "cat-file"))
          (ngit--die-with 129 ""))
         (t (ngit--die "usage: git cat-file (-t | -s | -e | -p | <type>) <object>"))))
      ;; GET_OID_ONLY_TO_DIE: no :/TEXT here (--batch takes it).
      (let* ((ngit-rev-only-to-die t)
             (hex (condition-case nil (ngit-rev-parse repo name)
                    (ngit-rev-unknown-name
                     (ngit--die "fatal: Not a valid object name %s" name))))
             (oid (ngit-unhex hex)))
        (if (string= mode "-e")
            (if (ngit-object-exists-p repo oid) 0 1)
          (unless (ngit-object-exists-p repo oid)
            (cond ((member mode '("blob" "tree" "commit" "tag"))
                   (ngit--die "fatal: git cat-file %s: bad file" name))
                  ((member mode '("-s" "-t"))
                   (ngit--die "fatal: git cat-file: could not get object info"))
                  (t (ngit--die "fatal: Not a valid object name %s" name))))
          (let ((obj (ngit-read-object repo oid)))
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
                (ngit--emit (cdr obj))))
             (t (ngit--die "fatal: unsupported cat-file mode %s" mode))))
          0)))))))

(defun ngit--ls-tree-emit (repo hex prefix items display-prefix recursive show-trees name-only zero
                                directories long abbrev object-only format)
  ;; `show_tree_common' filters blobs for -d; `cmd_ls_tree' implies -t for -dr.
  "Emit literal ITEMS from HEX, following builtin/ls-tree.c's tree printers.
The -z name-only path follows show_tree_name_only; paths stay raw bytes."
  (dolist (entry (ngit-parse-tree (cdr (ngit-read-object repo (ngit-unhex hex)))))
    (let* ((mode (nth 0 entry))
           (type (ngit-mode-type mode))
           (path (concat prefix (nth 1 entry)))
           (ehex (ngit-hex (nth 2 entry)))
           (display-hex (if (< abbrev 40) (ngit-abbrev repo ehex abbrev) ehex))
           (selected (ngit-paths-match-p items (if (string= mode "160000") (concat path "/") path)))
           (ancestor (seq-some (lambda (item) (string-prefix-p (concat path "/") item)) items))
           (tree (string= type "tree"))
           (descend (and tree (or ancestor (and recursive selected)))))
      (when (and (or (and selected (not descend))
                     (and tree show-trees (or selected ancestor)))
                 (or (not directories) (not (string= type "blob"))))
        (let ((display (ngit-paths-relative display-prefix path)))
          (cond
           (object-only
            (ngit--emit display-hex (if zero "\0" "\n")))
           (format
            (ngit--emit (ngit--ls-tree-format repo format mode type display-hex ehex display zero)
                        (if zero "\0" "\n")))
           (long
            (let ((size (and (string= type "blob")
                             (condition-case nil
                                 (ngit--ls-tree-object-size repo mode ehex)
                               (error 'bad))))
                  (size-text nil))
              (setq size-text (if (eq size 'bad) "    BAD"
                                (if size (format "%7d" size) "      -")))
              (ngit--emit (concat (make-string (max 0 (- 6 (length mode))) ?0) mode " " type " "
                                  display-hex " "
                                  size-text "\t"
                                  (if zero display (ngit-quote-path display)) (if zero "\0" "\n")))))
           (zero
            (ngit--emit (if name-only (concat display "\0")
                          (ngit--tree-line-zero mode type
                                                display-hex display))))
           (t
            (ngit--emit (if name-only (concat (ngit-quote-path display) "\n")
                          (ngit--tree-line mode type
                                          display-hex display)))))))
      (when descend
        (ngit--ls-tree-emit repo ehex (concat path "/") items display-prefix
                            recursive show-trees name-only zero directories long abbrev object-only format)))))

(defconst ngit--ls-tree-format-usage
  (concat "usage: git ls-tree [<options>] <tree-ish> [<path>...]\n\n"
          "    -d                    only show trees\n"
          "    -r                    recurse into subtrees\n"
          "    -t                    show trees when recursing\n"
          "    -z                    terminate entries with NUL byte\n"
          "    -l, --long            include object size\n"
          "    --name-only           list only filenames\n"
          "    --name-status         list only filenames\n"
          "    --object-only         list only objects\n"
          "    --[no-]full-name      use full path names\n"
          "    --[no-]full-tree      list entire tree; not just current directory (implies --full-name)\n"
          "    --format <format>     format to use for the output\n"
          "    --[no-]abbrev[=<n>]   use <n> digits to display object names\n"))

(defun ngit--ls-tree-record-output-mode (seen mode spelling)
  "Record MODE with SPELLING in output-mode order, rejecting conflicts.
Git's `cmd_ls_tree' checks conflicts as options are parsed; retain the spelling
that caused each mode so diagnostics match the user's option order."
  (let ((prior
         (seq-find (lambda (entry)
                     (not (eq mode (car entry))))
                   seen)))
    (when (and prior (not (eq mode 'format)) (not (eq (car prior) 'format)))
      (ngit--die-with 129 "error: options '%s' and '%s' cannot be used together"
                      spelling (cdr prior)))
    (if (seq-find (lambda (entry) (and (eq mode (car entry))
                                        (string= spelling (cdr entry)))) seen)
        seen
      (append seen (list (cons mode spelling))))))

;; `parse_opt_abbrev_cb' in parse-options-cb.c clamps explicit lengths to
;; Git's full hash width and minimum abbreviation size.
(defun ngit--ls-tree-parse-abbrev (value)
  "Parse an explicit --abbrev VALUE as parse-options-cb.c does."
  (unless (string-match-p "\\`[ \t\n\r\f\v]*[+-]?[0-9]+\\'" value)
    (ngit--die-with 129 "error: option `abbrev' expects a numerical value"))
  (let ((number (string-to-number value)))
    (cond ((= number 0) 40) ((> number 40) 40) ((< number 4) 4) (t number))))

(defun ngit--ls-tree-object-candidate (repo oid)
  "Format Git's ambiguous-name hint for OID in REPO, as show_ambiguous_object."
  (let* ((object (ngit-read-object repo (ngit-unhex oid)))
         (type (car object))
         (parsed (and (memq type '(commit tag)) (ngit-parse-commit (cdr object))))
         (detail
          (pcase type
            ('commit
             (require 'ngit-log)
             (let ((author (ngit--split-ident (ngit-header parsed "author"))))
               (format "%s - %s"
                       (ngit-show-date (nth 1 author) (nth 2 author) '(short))
                       (ngit--subject (or (plist-get parsed :message) "")))))
            ('tag
             (require 'ngit-log)
             (let ((tagger (ngit--split-ident (ngit-header parsed "tagger"))))
               (format "%s - %s"
                       (ngit-show-date (nth 1 tagger) "+0000" '(short))
                       (or (ngit-header parsed "tag") ""))))
            (_ nil))))
    (format "hint:   %s %s%s"
            (ngit-abbrev repo oid) type
            (if detail (concat " " detail) ""))))

(defun ngit-cmd-ls-tree (repo args)
  "Parse Git-compatible `ls-tree' options and emit the selected tree entries."
  (let ((recursive nil) (show-trees nil) (name-only nil) (zero nil) (rev nil)
        (full-name nil) (full-tree nil) (paths nil) (literal nil)
        (directories nil) (long nil) (abbrev nil) (object-only nil) (format nil)
        (output-modes nil))
    (while args
      (unless literal
        (setq args (ngit--short-options args "ls-tree" "rtzdl" "" nil)))
      (let ((a (pop args)))
        (cond (literal (if rev (push a paths) (setq rev a)))
              ((string= a "--") (setq literal t))
              ((string= a "-z") (setq zero t))
              ((string= a "-r") (setq recursive t))
              ((string= a "-t") (setq show-trees t))
              ((string= a "-d") (setq directories t))
              ((string= a "-l")
               (setq output-modes (ngit--ls-tree-record-output-mode output-modes 'long "-l")
                     long t))
              ((string= a "--long")
               (setq output-modes (ngit--ls-tree-record-output-mode output-modes 'long "--long")
                     long t))
              ((string= a "--object-only")
               (setq output-modes (ngit--ls-tree-record-output-mode output-modes 'object-only "--object-only")
                     object-only t))
              ((string= a "--abbrev") (setq abbrev (ngit-default-abbrev repo)))
              ((string-prefix-p "--abbrev=" a)
               (setq abbrev (ngit--ls-tree-parse-abbrev (substring a 9))))
              ((string-prefix-p "--format=" a)
               (setq format (substring a 9)))
              ((string= a "--format")
               (setq format (or (pop args) (ngit--die-with 129 "error: option `format' requires a value"))))
              ((member a '("--name-only" "--name-status"))
               (setq output-modes (ngit--ls-tree-record-output-mode
                                   output-modes (if (string= a "--name-only") 'name-only 'name-status) a)
                     name-only t))
              ((string= a "--full-name") (setq full-name t))
              ((string= a "--full-tree") (setq full-tree t full-name t))
              ((and (not (string= a "-")) (string-prefix-p "-" a))
               (require 'ngit-cli-options)
               (cond
                ((and (string-match-p "=" a)
                      (ngit-cli-options--known-option-p "ls-tree" a))
                 (ngit--option-error "ls-tree" a "unsupported ls-tree option %s" a))
                ((ngit-cli-options--known-option-p "ls-tree" a)
                 (ngit--die "unsupported ls-tree option %s" a))
                ((and (= (length a) 2) (= (aref a 0) ?-))
                 (ngit--option-error "ls-tree" a "error: unknown switch `%c'" (aref a 1)))
                (t
                 (ngit--option-error "ls-tree" a "error: unknown option `%s'"
                                     (if (string-prefix-p "--" a) (substring a 2) a)))))
              ((null rev) (setq rev a))
              (t (push a paths)))))
    (when (and format (or long object-only name-only))
      (ngit--die-with 129 "fatal: --format can't be combined with other format-altering options\n\n%s"
                      ngit--ls-tree-format-usage))
    (unless rev (ngit--die "usage: git ls-tree [<options>] <tree-ish>"))
    (unless abbrev (setq abbrev 40))
    (when (and directories recursive) (setq show-trees t))
    (let* ((invocation-prefix (ngit-paths-prefix repo))
           ;; `cmd_ls_tree' resolves the argument before pathspecs, then
           ;; `parse_tree_indirect' rejects non-tree objects after parsing.
           (hex (condition-case err
                    (ngit-rev-parse repo rev)
                  (ngit-rev-unknown-name
                   (ngit--die-with 128 "fatal: Not a valid object name %s" rev))
                  (error
                   (let ((message (error-message-string err)))
                     (cond
                      ((string-match "\\`error: short object ID \\(.*\\) is ambiguous\\'" message)
                       (let* ((prefix (match-string 1 message))
                              ;; sort_ambiguous in object-name.c groups tag, commit, tree, blob.
                              (type-order '((tag . 0) (commit . 1) (tree . 2) (blob . 3)))
                              (hits (sort
                                     (ngit-find-prefix repo prefix)
                                     (lambda (left right)
                                       (let* ((left-type (ngit--object-type repo left))
                                              (right-type (ngit--object-type repo right))
                                              (left-order (or (cdr (assq left-type type-order)) 9))
                                              (right-order (or (cdr (assq right-type type-order)) 9)))
                                         (if (= left-order right-order)
                                             (string< left right)
                                           (< left-order right-order))))))
                              (candidates
                               (mapconcat (lambda (oid)
                                            (ngit--ls-tree-object-candidate repo oid))
                                          hits "\n")))
                         (ngit--die-with
                          128 "error: short object ID %s is ambiguous\nhint: The candidates are:\n%s\nfatal: Not a valid object name %s"
                          prefix candidates rev)))
                      ((or (string-match-p "\\`fatal: ambiguous argument .*unknown revision or path" message)
                           (string-prefix-p "fatal: path " message))
                       (ngit--die-with 128 "fatal: Not a valid object name %s" rev))
                      (t (signal (car err) (cdr err))))))))
           (ngit--invocation-directory
            (if full-tree (file-name-as-directory (ngit-repo-toplevel repo))
              ngit--invocation-directory))
           (items (if paths
                      (mapcar (lambda (path)
                                (let ((item (ngit-pathspec-ls-tree-item
                                             (or (ngit-pathspec-compile repo path)
                                                 (car (ngit-paths-items repo (list path)))))))
                                  ;; Dot components request directory contents, like a trailing slash.
                                  (if (and (not (string= item ""))
                                           (not (string-suffix-p "/" item))
                                           (member (car (last (split-string path "/" t))) '("." "..")))
                                      (concat item "/") item)))
                              (nreverse paths))
                    (list (if (or full-tree (string= invocation-prefix "")) ""
                            (concat invocation-prefix "/"))))))
      (let ((tree (condition-case err
                       (ngit-peel repo hex 'tree)
                     (error (ngit--die-with 128 "fatal: not a tree object")))))
        (ngit--ls-tree-emit repo tree "" items
                          (if full-name "" invocation-prefix) recursive show-trees name-only zero
                          directories long abbrev object-only format)))
    0))

;;;; log

(defun ngit--commit-date (parsed)
  (nth 1 (ngit--split-ident (or (ngit-header parsed "committer") ""))))

(defun ngit-cmd-test-cat-all (repo _args)
  "Test hook: `cat-file -t' and `-p' for every name in $NGIT_BATCH_LIST.
Each object is also verified against its SHA-1 before it is printed."
  (dolist (hex (split-string (ngit--read-file (getenv "NGIT_BATCH_LIST")) "\n" t))
    (let* ((obj (ngit-read-object repo (ngit-unhex hex)))
           (type (symbol-name (car obj))))
      (unless (string= hex (secure-hash 'sha1 (concat type " "
                                                      (number-to-string (length (cdr obj)))
                                                      "\0" (cdr obj))))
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

(defconst ngit--commands
  '(("version" . ngit-cli-version)
    ("init" . ngit-cmd-init)
    ("clone" . ngit-cmd-clone)
    ("fetch" . ngit-cmd-fetch)
    ("pull" . ngit-cmd-pull)
    ("push" . ngit-cmd-push)
    ("remote" . ngit-cmd-remote)
    ("ls-remote" . ngit-cmd-ls-remote)
    ("test-cat-all" . ngit-cmd-test-cat-all)
    ("rev-parse" . ngit-cmd-rev-parse)
    ("symbolic-ref" . ngit-cmd-symbolic-ref)
    ("cat-file" . ngit-cmd-cat-file)
    ("ls-tree" . ngit-cmd-ls-tree)
    ("log" . ngit-cmd-log)
    ("blame" . ngit-cmd-blame)
    ("grep" . ngit-cmd-grep)
    ("describe" . ngit-cmd-describe)
    ("name-rev" . ngit-cmd-name-rev)
    ("shortlog" . ngit-cmd-shortlog)
    ("rev-list" . ngit-cmd-rev-list)
    ("show" . ngit-cmd-show)
    ("format-patch" . ngit-cmd-format-patch)
    ("apply" . ngit-cmd-apply)
    ("am" . ngit-cmd-am)
    ("clean" . ngit-cmd-clean)
    ("worktree" . ngit-cmd-worktree)
    ("bisect" . ngit-cmd-bisect)
    ("ls-files" . ngit-cli-list-files)
    ("config" . ngit-cmd-config-write)
    ("check-attr" . ngit-cmd-check-attr)
    ("status" . ngit-cli-status)
    ("status-server" . ngit-cmd-status-server)
    ("diff" . ngit-cmd-diff)
    ("merge-file" . ngit-cmd-merge-file)
    ("rerere" . ngit-cmd-rerere)
    ("merge-base" . ngit-cmd-merge-base)
    ("merge" . ngit-cmd-merge)
    ("cherry-pick" . ngit-cmd-cherry-pick)
    ("revert" . ngit-cmd-revert)
    ("rebase" . ngit-cmd-rebase)
    ("pack-objects" . ngit-cmd-pack-objects)
    ("index-pack" . ngit-cmd-index-pack)
    ("verify-pack" . ngit-cmd-verify-pack)
    ("repack" . ngit-cmd-repack)
    ("gc" . ngit-cmd-gc)
    ("prune" . ngit-cmd-prune)
    ("pack-refs" . ngit-cmd-pack-refs)
    ("count-objects" . ngit-cmd-count-objects)
    ("reflog" . ngit-cmd-reflog)
    ("fsck" . ngit-cmd-fsck)
    ("hash-object" . ngit-cmd-hash-object)
    ("write-tree" . ngit-cmd-write-tree)
    ("update-index" . ngit-cmd-update-index)
    ("add" . ngit-cmd-add)
    ("commit" . ngit-cmd-commit)
    ("reset" . ngit-cmd-reset)
    ("switch" . ngit-cmd-switch)
    ("checkout" . ngit-cmd-checkout)
    ("rm" . ngit-cmd-rm)
    ("mv" . ngit-cmd-mv)
    ("restore" . ngit-cmd-restore)
    ("stash" . ngit-cmd-stash)
    ("branch" . ngit-cmd-branch)
    ("tag" . ngit-cmd-tag)
    ("for-each-ref" . ngit-cmd-for-each-ref)))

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


(defun ngit-cli--split-alias (name value)
  "Split VALUE using Git's split_cmdline rules for alias NAME."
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
              (ngit--die "fatal: bad alias.%s string: cmdline ends with \\" name))
            (setq c (aref value i)))
          (push c word))))
      (setq i (1+ i)))
    (when quote (ngit--die "fatal: bad alias.%s string: unclosed quote" name))
    (nreverse (cons (apply #'string (nreverse word)) words))))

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
          (let ((expanded (ngit-cli--alias-options name (ngit-cli--split-alias name alias))))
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
                  (if (progn
                        (require 'ngit-exec-path)
                        (ngit-cli--external-command-path (car args)))
                      (progn
                        (require 'ngit-external-command)
                        (ngit-cli--run-external-command args))
                    (progn
                      (ngit-native-write-stderr
                       (format "ngit: unsupported command: %s\n" (car args)))
                      1))
                (if (and (equal (cdr args) '("-h"))
                         (member (car cmd)
                                 '("log" "show" "rev-list" "describe" "ls-files"
                                   "blame" "grep" "rev-parse" "cat-file" "ls-tree"
                                   "status" "commit" "add" "rm" "mv" "restore"
                                   "reset" "switch" "checkout" "branch" "tag" "clean"
                                   "stash" "merge" "rebase" "cherry-pick" "fetch"
                                   "push" "clone" "remote" "config" "init" "worktree"
                                   "for-each-ref")))
                    (ngit--option-help (car cmd))
                  (let* ((ngit--quote-policy-repo
                          (if (or (member (car cmd) '("init" "clone"))
                                  (and (equal (car cmd) "rev-parse")
                                       (member (cadr args)
                                               '("--sq-quote" "--local-env-vars"))))
                              nil
                            (if (member (car cmd)
                                        '("ls-remote" "merge-file"
                                          "index-pack" "verify-pack" "config" "diff"))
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
                       (cmd-args (cdr args))
                       (ngit-cli--option-retry-args cmd-args)
                       (ngit-cli--option-dispatch-command (car cmd)))
                  (prog1
                    (condition-case retry
                        (funcall (cdr cmd) ngit--quote-policy-repo cmd-args)
                      (ngit-option-prefix-retry
                       (setq cmd-args (car (cdr retry))
                             ngit-cli--option-retry-args nil)
                       (funcall (cdr cmd) ngit--quote-policy-repo cmd-args)))
                  (ngit--flush))))))))
      (error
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
                                 "--work-tree" "--namespace" "--attr-source"))
            (when scan (push (pop scan) kept))))))
    (setq server (equal (car scan) "status-server"))
    (when server (setq args (append (nreverse kept) scan)))
    (if (fboundp 'ngit--config-main)
        (ngit--config-main #'ngit-cli--main args)
      (ngit-cli--main args))))

(provide 'ngit-cli)

;;; ngit-cli.el ends here
