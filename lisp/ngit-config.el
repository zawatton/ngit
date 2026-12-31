;;; ngit-config.el --- git config files -*- lexical-binding: t; -*-

;;; Commentary:

;; Reads the system, global and repository config files in git's order and
;; answers last-one-wins lookups.  Keys are normalized like git: section and
;; variable names lowercased, subsection kept verbatim. Includes expand at
;; their position in each file, before higher-precedence sources.

;;; Code:

(require 'ngit-store)

(defvar ngit--config-source nil)
(defvar ngit--config-line 0)
(defvar ngit--config-locations nil)
(defvar ngit--config-origins nil "Optional entry-identity to origin table.")
(defvar ngit--config-abbrev-origin-lines nil
  "Non-nil when cached core.abbrev origins should retain source line numbers.")
(defvar ngit--config-all-origin-lines nil
  "Non-nil when config origin entries should retain source line numbers.")
(defvar ngit--config-sources nil "Files selected for the current complete read.")
(defvar ngit--config-parameters nil "Command-scope entries for the current read.")
(defvar ngit--config-remote-urls 'unread)
(defvar ngit--config-collecting nil)
(defvar ngit--config-forbid-remote nil)
(defvar ngit--config-entry-callback nil)
(defvar ngit--config-cli-parameters nil)
(defvar ngit--config-parameters-quiet nil)
(defvar ngit--config-early nil "Non-nil for Git's pager config read without refs/worktree.")
(defvar ngit--config-input-lines nil)
(defvar ngit--config-source-kind 'file)
(defvar ngit--config-refs-repo nil)
(defvar ngit--no-advice nil
  "Non-nil when the current command was invoked with --no-advice.")

(defun ngit--config-bad-line ()
  (cond ((eq ngit--config-source-kind 'stdin)
         (ngit--die "fatal: bad config line %d in standard input" ngit--config-line))
        ((eq ngit--config-source-kind 'blob)
         (ngit--die "fatal: bad config line %d in blob %s" ngit--config-line ngit--config-source))
        (t (ngit--die "fatal: bad config line %d in file %s"
                      ngit--config-line ngit--config-source))))

(defun ngit--config-parse-integer (value)
  "Parse Git's base-zero signed int VALUE with an optional K/M/G suffix.
Return (NUMBER . nil) or (nil . invalid/range).  Git uses symmetric bounds."
  (if (not (and (stringp value)
                (string-match "\\`[ \t\n\r\f\013]*\\([-+]?\\)\\(0[xX][0-9a-fA-F]+\\|0[0-7]*\\|[1-9][0-9]*\\)\\(\\(?:.\\|\n\\)*\\)\\'" value)))
      (cons nil 'invalid)
    (let* ((sign (if (string= (match-string 1 value) "-") -1 1))
           (literal (downcase (match-string 2 value)))
           (scale (cdr (assoc (downcase (match-string 3 value))
                              '(("" . 1) ("k" . 1024) ("m" . 1048576) ("g" . 1073741824)))))
           (hex (string-prefix-p "0x" literal))
           (base (cond (hex 16) ((string-prefix-p "0" literal) 8) (t 10)))
           (digits (string-trim-left (if hex (substring literal 2) literal) "0+"))
           (bound (cond ((= base 16) "7fffffff") ((= base 8) "17777777777") (t "2147483647")))
           (wide-bound (cond ((= base 16) (if (< sign 0) "8000000000000000" "7fffffffffffffff"))
                             ((= base 8) (if (< sign 0) "1000000000000000000000" "777777777777777777777"))
                             (t (if (< sign 0) "9223372036854775808" "9223372036854775807")))))
      ;; strtoimax reports overflow before checking an unrecognized suffix.
      ;; Bound the text before conversion, including arbitrarily long inputs.
      (cond ((or (> (length digits) (length wide-bound))
                 (and (= (length digits) (length wide-bound)) (string< wide-bound digits)))
             (cons nil 'range))
            ((null scale) (cons nil 'invalid))
            ((or (> (length digits) (length bound))
                 (and (= (length digits) (length bound)) (string< bound digits)))
             (cons nil 'range))
            (t (let ((number (if (string= digits "") 0 (string-to-number digits base))))
                 (if (> number (/ 2147483647 scale)) (cons nil 'range)
                   (cons (* sign number scale) nil))))))))

(defun ngit--config-boolean-value (value key &optional environment)
  "Parse boolean VALUE for KEY, diagnosing ENVIRONMENT values as Git does."
  (cond ((eq value t) t)
        ((null value) nil)
        ((member (downcase value) '("true" "yes" "on")) t)
        ((member (downcase value) '("false" "no" "off" "")) nil)
        (t (let ((parsed (ngit--config-parse-integer value)))
             (if (null (cdr parsed)) (/= (car parsed) 0)
               (ngit--die "fatal: bad boolean %s value '%s' for '%s'"
                          (if environment "environment" "config") value key))))))

(defun ngit--config-system-file ()
  "The system config file: the one git installed in /usr reads."
  (let ((override (getenv "GIT_CONFIG_SYSTEM")))
    (if (and override (not (string= override "")))
        (expand-file-name override)
      "/etc/gitconfig")))

(defun ngit-config-default-pager ()
  "The pager when none is configured: Debian's `pager' if there is one."
  (if (executable-find "pager") "pager" "less"))

(defun ngit--config-files (repo)
  "Return the config files of REPO, lowest precedence first."
  (let ((home (getenv "HOME"))
        (xdg (getenv "XDG_CONFIG_HOME"))
        (global (getenv "GIT_CONFIG_GLOBAL"))
        (files nil))
    (unless (ngit--config-boolean-value (getenv "GIT_CONFIG_NOSYSTEM") "GIT_CONFIG_NOSYSTEM" t)
      (push (ngit--config-system-file) files))
    (if global
        (push global files)
      (push (expand-file-name "git/config"
                              (if (and xdg (not (string= xdg "")))
                                  xdg
                                (expand-file-name ".config" home)))
            files)
      (when home (push (expand-file-name ".gitconfig" home) files)))
    (when repo
      (let* ((local (expand-file-name "config" (ngit-repo-commondir repo)))
             (entries (progn (ngit--config-startup repo)
                             ngit--config-startup-entries))
             (enabled nil))
        (push local files)
        (dolist (entry entries)
          (when (string= (car entry) "extensions.worktreeconfig")
            (setq enabled (ngit--config-boolean-value (cdr entry) "extensions.worktreeconfig"))))
        (when (and enabled (not ngit--config-early))
          (push (expand-file-name "config.worktree" (ngit-repo-gitdir repo)) files))))
    (nreverse files)))

(defun ngit--config-value (line pos)
  "Parse a config value in LINE from POS: quotes, escapes, comments."
  (let ((n (length line)) (out nil) (quoted nil) (done nil) (pending-space nil))
    (while (and (< pos n) (not done))
      (let ((c (aref line pos)))
        (cond
         ((and (not quoted) (memq c '(?\; ?#))) (setq done t))
         ((= c ?\") (setq quoted (not quoted)))
         ((= c ?\\)
          (setq pos (1+ pos))
          (when (and (< pos n) (= (aref line pos) ?\n))
            (setq ngit--config-line (1+ ngit--config-line)))
          (when (or (>= pos n) (not (memq (aref line pos) '(?n ?t ?b ?\\ ?\" ?\n))))
            (when ngit--config-source (ngit--config-bad-line)))
          (when (< pos n)
            (when pending-space (push pending-space out) (setq pending-space nil))
            (push (pcase (aref line pos) (?n "\n") (?t "\t") (?b "\b") (?\n "")
                         (c2 (string c2)))
                  out)))
         ((and (not quoted) (memq c '(?\s ?\t)))
          (when out (setq pending-space (concat pending-space (string c)))))
         (t
          (when pending-space (push pending-space out) (setq pending-space nil))
          (push (string c) out)))
        (setq pos (1+ pos))))
    (when (and quoted ngit--config-source) (ngit--config-bad-line))
    (apply #'concat (nreverse out))))

(defun ngit--config-logical-lines (text)
  "Return logical config lines paired with their first physical line number.
Retain escaped newlines so value parsing diagnoses the exact physical line.
Only a line with a backslash can continue, so others are taken whole."
  (let ((physical (split-string text "\n")) (number 0) (first 1) (pending "") (lines nil))
    (while physical
      (setq number (1+ number))
      (let* ((line (pop physical)) (n (length line)))
        (when (and (> n 0) (eq (aref line (1- n)) ?\r))
          (setq line (substring line 0 -1)))
        (if (and (string= pending "") (not (string-search "\\" line)))
            (progn (push (cons number line) lines) (setq first (1+ number)))
          (setq pending (concat pending line))
          (let ((position 0) (quoted nil) (comment nil) (continued nil))
            (while (and (< position (length pending)) (not comment))
              (let ((char (aref pending position)))
                (cond ((= char ?\\)
                       (setq position (1+ position))
                       (when (= position (length pending)) (setq continued t)))
                      ((= char ?\") (setq quoted (not quoted)))
                      ((and (not quoted) (memq char '(?# ?\;))) (setq comment t))))
              (setq position (1+ position)))
            (if (and continued physical)
                (setq pending (concat pending "\n"))
              (push (cons first pending) lines)
              (setq pending "" first (1+ number)))))))
    (nreverse lines)))

(defun ngit--config-name-char-p (c dot)
  "Non-nil for C in [-A-Za-z0-9], or also `.' when DOT."
  (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))
      (and (>= c ?0) (<= c ?9)) (= c ?-) (and dot (= c ?.))))

(defun ngit--config-key-match (line pos)
  "Match \\=`[A-Za-z][-A-Za-z0-9]*[ \t]*=? in LINE at POS by hand.
Return (NAME . VALUE-START), VALUE-START nil without `=', or nil when
LINE has no key there or something other than `=' follows the name.  A regexp costs far more per line in NeLisp."
  (let ((n (length line)))
    (when (and (< pos n)
               (let ((c (aref line pos))) (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z)))))
      (let ((e (1+ pos)))
        (while (and (< e n) (ngit--config-name-char-p (aref line e) nil)) (setq e (1+ e)))
        (let ((v e))
          (while (and (< v n) (memq (aref line v) '(?\s ?\t))) (setq v (1+ v)))
          (cond ((= v n) (cons (substring line pos e) nil))
                ((= (aref line v) ?=) (cons (substring line pos e) (1+ v)))))))))

(defun ngit--config-header-match (line)
  "Match a section header line by hand: return (NAME SUB REST) or nil.
Same language as \\=`\\[\\([-A-Za-z0-9.]+\\)\\(?:[ \t]+\"\\(\\(?:[^\"\\\\]\\|\\\\.\\)*\\)\"\\)?\\][ \t]*\\(.*\\)\\='."
  (let ((n (length line)) (i 1) (sub nil) (ok t))
    (while (and (< i n) (ngit--config-name-char-p (aref line i) t)) (setq i (1+ i)))
    (when (> i 1)
      (let ((name (substring line 1 i)))
        (when (and (< i n) (memq (aref line i) '(?\s ?\t)))
          (let ((j i))
            (while (and (< j n) (memq (aref line j) '(?\s ?\t))) (setq j (1+ j)))
            (if (not (and (< j n) (= (aref line j) ?\")))
                (setq ok nil)
              (let ((k (1+ j)) (done nil))
                (while (and ok (not done))
                  (cond ((>= k n) (setq ok nil))
                        ((= (aref line k) ?\") (setq done t))
                        ((= (aref line k) ?\\)
                         (if (< (1+ k) n) (setq k (+ k 2)) (setq ok nil)))
                        (t (setq k (1+ k)))))
                (when ok (setq sub (substring line (1+ j) k) i (1+ k)))))))
        (when (and ok (< i n) (= (aref line i) ?\]))
          (setq i (1+ i))
          (while (and (< i n) (memq (aref line i) '(?\s ?\t))) (setq i (1+ i)))
          (list name sub (substring line i)))))))

(defvar ngit--config-section-names (make-hash-table :test 'equal)
  "Section names (before any quoted subsection) already validated.")

(defvar ngit--config-variable-names (make-hash-table :test 'equal)
  "Text before `=' in a variable line, mapped to the lowercased name.")

(defun ngit--config-header (line)
  "Return `ngit--config-header-match' of LINE, cheaply for plain headers.
A plain header is `[name]' or `[name \"sub\"]' with a known name and a
subsection without quotes or backslashes."
  (let ((n (length line)) (q nil) (name nil) (sub nil))
    (when (and (> n 2) (eq (aref line (1- n)) ?\]))
      (if (and (eq (aref line (- n 2)) ?\")
               (setq q (string-search " \"" line))
               (< q (- n 3)))
          (progn
            (setq name (substring line 1 q) sub (substring line (+ q 2) (- n 2)))
            (when (or (string-search "\"" sub) (string-search "\\" sub))
              (setq name nil)))
        (setq name (substring line 1 (1- n)))))
    (if (and name (gethash name ngit--config-section-names))
        (list name sub "")
      (let ((header (ngit--config-header-match line)))
        (when header (puthash (car header) t ngit--config-section-names))
        header))))

(defun ngit--config-variable (line)
  "Return (NAME . VALUE) for the variable in LINE, or nil when it has none.
NAME is lowercased and VALUE is t without `='.  Values without quotes,
escapes or comments are only trimmed."
  (let* ((at (string-search "=" line))
         (name (and at (gethash (substring line 0 at) ngit--config-variable-names))))
    (unless name
      (let ((key (ngit--config-key-match line 0)))
        (when key
          (setq name (downcase (car key)) at (and (cdr key) (1- (cdr key))))
          (when at (puthash (substring line 0 at) name ngit--config-variable-names)))))
    (when name
      (cons name
            (if (not at) t
              (let ((value (substring line (1+ at))))
                (if (or (string-search "\"" value) (string-search "\\" value)
                        (string-search "#" value) (string-search ";" value))
                    (ngit--config-value line (1+ at))
                  (let ((start 0) (end (length value)))
                    (while (and (< start end) (memq (aref value start) '(?\s ?\t)))
                      (setq start (1+ start)))
                    (while (and (< start end) (memq (aref value (1- end)) '(?\s ?\t)))
                      (setq end (1- end)))
                    (unless (and (= start 0) (= end (length value)))
                      (setq value (substring value start end)))
                    ;; As `ngit--config-value' builds it: ASCII is unibyte,
                    ;; so joining it to ref name bytes leaves them alone.
                    (if (= (string-bytes value) (length value))
                        (string-to-unibyte value)
                      value)))))))))

(defun ngit--config-parse (text &optional callback)
  "Parse config TEXT into a list of (KEY . VALUE), in file order."
  (let ((section nil) (prefix "") (entries nil)
        (lines (if (stringp text) (ngit--config-logical-lines text) text)))
    (while lines
     (let ((raw (pop lines)))
      (when (eq ngit--config-source-kind 'stdin) (setq ngit--config-input-lines lines))
      (setq ngit--config-line (car raw))
      (let* ((full (cdr raw)) (start 0) (len (length full)))
        ;; string-trim-left's default [ \t\n\r]+, without a regexp.
        (while (and (< start len) (memq (aref full start) '(?\s ?\t ?\n ?\r)))
          (setq start (1+ start)))
       (let ((line (if (= start 0) full (substring full start))) (before entries) (header nil) (var nil))
        (cond
         ((or (string= line "") (memq (aref line 0) '(?# ?\;))))
         ((and (= (aref line 0) ?\[) (setq header (ngit--config-header line)))
          (let ((name (downcase (nth 0 header)))
                (sub (nth 1 header)))
            (setq section
                  (cond (sub (concat name "."
                                     (if (string-search "\\" sub)
                                         (replace-regexp-in-string "\\\\\\(.\\)" "\\1" sub)
                                       sub)))
                        (t name))
                  prefix (concat section "."))
            (setq line (nth 2 header)))
          (cond
           ((or (string= line "") (memq (aref line 0) '(?# ?\;))))
           ((setq var (ngit--config-variable line))
            (push (cons (concat prefix (car var)) (cdr var)) entries))
           (ngit--config-source (ngit--config-bad-line))))
         ((setq var (ngit--config-variable line))
          (push (cons (concat prefix (car var)) (cdr var)) entries))
         (ngit--config-source (ngit--config-bad-line)))
        (unless (eq before entries)
          (push (cons (car entries) ngit--config-line) ngit--config-locations)
          (when callback (funcall callback (car entries))))))
      ;; A hasconfig scan of stdin consumes the remainder of the same
      ;; stream, just as config_with_options reading stdin a second time.
      (when (eq ngit--config-source-kind 'stdin) (setq lines ngit--config-input-lines))))
    (nreverse entries)))

(defun ngit--config-condition (condition file repo)
  "Test an include CONDITION using FILE and the discovered REPO context."
  (unless (fboundp 'ngit-wildmatch) (require 'ngit-match))
  (cond
   ((string-prefix-p "hasconfig:remote.*.url:" condition)
    (if ngit--config-collecting t
      (when (eq ngit--config-remote-urls 'unread)
        (let ((ngit--config-collecting t)
              (ngit--config-forbid-remote nil)
              (ngit--config-origins nil)
              (ngit--config-entry-callback nil)
              (urls nil))
          ;; The second pass follows every recognized hasconfig include,
          ;; even those whose URL pattern will not match in the real pass.
          (dolist (entry (ngit--config-sequence repo t))
            (when (ngit--config-remote-url-p (car entry))
              (push (if (eq (cdr entry) t) "" (cdr entry)) urls)))
          (setq ngit--config-remote-urls (nreverse urls))))
      (let ((pattern (substring condition 23)) (matched nil))
        (dolist (url ngit--config-remote-urls)
          (when (and (not matched) (ngit-wildmatch pattern url t))
            (setq matched t)))
        matched)))
   ((and repo (not ngit--config-early) (string-prefix-p "onbranch:" condition))
    (unless (eq repo ngit--config-refs-repo)
      ;; Git initializes the ref backend here, which reads the repository's
      ;; config before the branch include is entered or its values emitted.
      (setq ngit--config-refs-repo repo)
      (let ((ngit--config-entry-callback nil) (ngit--config-origins nil))
        (ngit-config-entries repo)))
    (let* ((path (expand-file-name "HEAD" (ngit-repo-gitdir repo)))
           (head (and (file-readable-p path)
                      (string-trim (decode-coding-string (ngit--read-file path) 'utf-8))))
           (pattern (substring condition 9)))
      (when (string-suffix-p "/" pattern) (setq pattern (concat pattern "**")))
      (and head (string-prefix-p "ref: refs/heads/" head)
           (ngit-wildmatch pattern (substring head 16) t))))
   ((and repo (or (string-prefix-p "gitdir:" condition)
                  (string-prefix-p "gitdir/i:" condition)))
    (let* ((fold (string-prefix-p "gitdir/i:" condition))
           (pattern (substring condition (if fold 9 7))) (prefix 0)
           (gitdir (directory-file-name (expand-file-name (ngit-repo-gitdir repo))))
           (physical (directory-file-name (file-truename gitdir))))
      (cond ((string-prefix-p "~/" pattern) (setq pattern (expand-file-name pattern)))
            ((and (string-prefix-p "./" pattern) (not file))
             (ngit-native-write-stderr "error: relative config include conditionals must come from files\n")
             (setq prefix -1))
            ((string-prefix-p "./" pattern)
             (let ((directory (file-name-directory (file-truename file))))
               (setq prefix (length directory)
                     pattern (concat directory (substring pattern 2)))))
            ((not (file-name-absolute-p pattern)) (setq pattern (concat "**/" pattern))))
      (when (string-suffix-p "/" pattern) (setq pattern (concat pattern "**")))
      (when fold (setq pattern (downcase pattern) gitdir (downcase gitdir)
                       physical (downcase physical)))
      (when (>= prefix 0)
       (let ((literal (substring pattern 0 prefix)) (glob (substring pattern prefix)))
        (or (and (string-prefix-p literal gitdir)
                 (ngit-wildmatch glob (substring gitdir prefix) t))
            (and (string-prefix-p literal physical)
                 (ngit-wildmatch glob (substring physical prefix) t)))))))))

(defun ngit--config-display-file (file repo)
  "Use Git's discovered local config spelling for diagnostics."
  (let ((gitdir (getenv "GIT_DIR")))
    (cond
     ((and repo (ngit-repo-toplevel repo) (not gitdir)
           (member (expand-file-name file)
                   (list (expand-file-name ".git/config" (ngit-repo-toplevel repo))
                         (expand-file-name ".git/config.worktree" (ngit-repo-toplevel repo)))))
      (concat ".git/" (file-name-nondirectory file)))
     ((and repo (not (ngit-repo-toplevel repo)) (not gitdir)
           (equal (directory-file-name (ngit-repo-gitdir repo))
                  (directory-file-name default-directory))
           (member file (list (expand-file-name "config" (ngit-repo-commondir repo))
                              (expand-file-name "config.worktree" (ngit-repo-gitdir repo)))))
      (file-name-nondirectory file))
     ((and repo gitdir (not (file-name-absolute-p gitdir))
           (member file (list (expand-file-name "config" (ngit-repo-gitdir repo))
                              (expand-file-name "config.worktree" (ngit-repo-gitdir repo)))))
      (concat (file-name-as-directory
               (let ((relative (ngit--hook-relative-path (expand-file-name gitdir) default-directory)))
                 (if (string= relative "") "." relative)))
              (file-name-nondirectory file)))
     (t file))))

(defun ngit--config-access-error (file)
  "Return zero or the actual open errno for FILE, closing any owned descriptor."
  (let* ((bytes (encode-coding-string file 'utf-8))
         (address (nl-ffi-memory-address (ngit-native--buffer 3 (1+ (length bytes))))))
    (ngit-native--write-bytes address bytes)
    (ptr-write-u8 address (length bytes) 0)
    (let ((descriptor (ngit-native-fd-open file ngit-native--o-rdonly-cloexec)))
      (if (< descriptor 0) (- descriptor)
        (ngit-native-fd-close descriptor)
        0))))

(defun ngit--config-access-message (number)
  "Return the conventional Linux diagnostic for config access errno NUMBER."
  (or (cdr (assq number '((1 . "Operation not permitted") (2 . "No such file or directory")
                          (5 . "Input/output error") (13 . "Permission denied")
                          (20 . "Not a directory") (21 . "Is a directory")
                          (23 . "Too many open files in system") (24 . "Too many open files")
                          (36 . "File name too long") (40 . "Too many levels of symbolic links"))))
      (format "error %d" number)))

(defun ngit--config-readable (file display &optional required primary)
  "Check FILE, ignoring only optional ENOENT/ENOTDIR failures.
REQUIRED requests the diagnostic used for an explicitly selected list source."
  (let ((number (ngit--config-access-error file)))
    (when (and primary (/= number 0) (not (memq number '(2 20))))
      (ngit-native-write-stderr
       (format "warning: unable to access '%s': %s\n" display (ngit--config-access-message number))))
    (cond ((= number 0) t)
          (required (ngit--die "fatal: unable to read config file '%s': %s"
                               display (ngit--config-access-message number)))
          ((memq number '(2 20)) nil)
          (primary nil)
          (t (ngit--die "fatal: unable to access '%s': %s"
                       display (ngit--config-access-message number))))))

(defvar ngit--config-startup-repo nil)
(defvar ngit--config-startup-entries nil
  "Primary entries already parsed for repository setup, without includes.")
(defvar ngit--config-text-cache nil
  "Raw config text cached for one command; parsing retains per-read context.")

(defun ngit--config-file-text (file)
  "Read FILE once per command, sharing startup and include-scan bytes."
  (let ((cached (and ngit--config-text-cache (gethash file ngit--config-text-cache))))
    (or cached
        (let ((text (decode-coding-string (ngit--read-file file) 'utf-8)))
          (when ngit--config-text-cache (puthash file text ngit--config-text-cache))
          text))))

(defun ngit--config-startup (repo)
  "Validate REPO's primary syntax before command-specific include expansion.
Git's repository setup reads the local primary config without following includes."
  (when (and repo (not (eq repo ngit--config-startup-repo)))
    (let ((file (expand-file-name "config" (ngit-repo-commondir repo)))
          (ngit--config-entry-callback nil)
          (ngit--config-origins nil)
          (ngit--config-forbid-remote nil))
      (setq ngit--config-startup-entries (ngit--config-read file repo nil)))
    (setq ngit--config-startup-repo repo)))

(defun ngit--config-read (file repo includes &optional depth display)
  "Read FILE, expanding INCLUDES in place, to Git's maximum DEPTH of ten."
  (unless (memq file '(stdin blob))
    (setq display (or display (ngit--config-display-file file repo))
          file (expand-file-name file)))
  (when (or (memq file '(stdin blob))
            (ngit--config-readable file (or display (ngit--config-display-file file repo)) nil (null depth)))
    (let* ((stdin (eq file 'stdin)) (blob (eq file 'blob))
           (display (if stdin "standard input" (or display (ngit--config-display-file file repo))))
           (ngit--config-source-kind (if stdin 'stdin (if blob 'blob 'file)))
           (ngit--config-source display) (ngit--config-line 0)
           (ngit--config-locations nil)
           (depth (or depth 0)) (out nil))
      (ngit--config-parse
       (if (or stdin blob) (ngit-config-input--lines ngit--config-input-lines)
         (ngit--config-file-text file))
       (lambda (entry)
        (when (and ngit--config-forbid-remote
                   (ngit--config-remote-url-p (car entry)))
          (ngit--die (concat "fatal: remote URLs cannot be configured in file directly or indirectly "
                             "included by includeIf.hasconfig:remote.*.url")))
        (when ngit--config-origins
          (puthash entry
                   (if (or ngit--config-all-origin-lines
                           (and ngit--config-abbrev-origin-lines
                            (or (member (car entry) '("core.abbrev" "diff.algorithm" "diff.colormoved"
                                                      "diff.colormovedws" "diff.context"
                                                      "diff.interhunkcontext" "push.default"
                                                      "user.signingkey"))
                                (string-prefix-p "gpg." (car entry))
                                (string= (car entry) "diff.wserrorhighlight")
                                (string-prefix-p "color.d" (car entry))
                                (string-prefix-p "diff.color." (car entry))
                                ;; A userdiff string without a value is fatal.
                                (and (eq (cdr entry) t) (string-prefix-p "diff." (car entry))))))
                       (cons (if stdin "standard input:" (concat "file:" display))
                             ngit--config-line)
                     (cond (stdin "standard input:") (blob (concat "blob:" display))
                           (t (concat "file:" display))))
                   ngit--config-origins))
        (push entry out)
        (when ngit--config-entry-callback (funcall ngit--config-entry-callback entry))
        (let* ((key (car entry))
               (condition (and (string-prefix-p "includeif." key)
                               (string-match "\\.[^.]*\\'" key)
                               (substring key 10 (match-beginning 0))))
               (matches (and includes condition (ngit--config-condition condition (unless stdin file) repo))))
          (when (and includes (not blob)
                     (or (string= key "include.path")
                         (and matches (string-suffix-p ".path" key))))
            (unless (stringp (cdr entry))
              (ngit-native-write-stderr "error: missing value for 'include.path'\n")
              (ngit--config-bad-line))
            (when (and stdin (not (or (file-name-absolute-p (cdr entry))
                                     (string-prefix-p "~" (cdr entry)))))
              (ngit-native-write-stderr "error: relative config includes must come from files\n")
              (ngit--config-bad-line))
            (let* ((value (cdr entry))
                   (shown (cond ((string-prefix-p "~" value) (expand-file-name value))
                                ((file-name-absolute-p value) value)
                                (t (concat (file-name-directory display) value))))
                   (path (expand-file-name value (unless stdin (file-name-directory (expand-file-name file))))))
              (when (and (ngit--config-readable path shown) (>= depth 10))
                (ngit--die (concat "fatal: exceeded maximum include depth (10) while including\n\t%s\nfrom\n\t%s\n"
                                   "This might be due to circular includes.") shown display))
              (let ((ngit--config-forbid-remote
                     (or ngit--config-forbid-remote
                         (and ngit--config-collecting condition))))
                (dolist (included (ngit--config-read path repo t (1+ depth) shown))
                  (push included out))))))))
      (nreverse out))))

(defun ngit--config-remote-url-p (key)
  "Whether KEY has section remote, a subsection, and variable url."
  (and (> (length key) 10) (string-prefix-p "remote." key)
       (string-suffix-p ".url" key)))

(defun ngit--config-sequence (repo includes)
  "Read the selected files and command parameters in precedence order."
  (let (entries)
    (dolist (file ngit--config-sources)
      (setq entries (append entries (ngit--config-read file repo includes))))
    (dolist (entry ngit--config-parameters)
      (when ngit--config-origins (puthash entry "command line:" ngit--config-origins))
      (setq entries (append entries (list entry)))
      (when ngit--config-entry-callback (funcall ngit--config-entry-callback entry))
      (when (and includes
                 (let* ((key (car entry))
                        (condition (and (string-prefix-p "includeif." key)
                                        (string-match "\\.[^.]*\\'" key)
                                        (substring key 10 (match-beginning 0))))
                        (matches (and condition (ngit--config-condition condition nil repo))))
                   (or (string= key "include.path")
                       (and matches (string-suffix-p ".path" key)))))
        (unless (stringp (cdr entry))
          (ngit-config-parameters--error "missing value for 'include.path'"))
        (unless (or (file-name-absolute-p (cdr entry)) (string-prefix-p "~" (cdr entry)))
          (ngit-native-write-stderr "error: relative config includes must come from files\n")
          (ngit--die "fatal: unable to parse command-line config"))
        (let ((ngit--config-forbid-remote
               (or ngit--config-forbid-remote
                   (and ngit--config-collecting (string-prefix-p "includeif." (car entry))))))
          (setq entries (append entries (ngit--config-read
                                         (expand-file-name (cdr entry)) repo t 1
                                         (if (string-prefix-p "~" (cdr entry))
                                             (expand-file-name (cdr entry)) (cdr entry))))))))
    entries))

(defun ngit--config-load (repo includes &optional file display required)
  "Read one selected FILE or the complete config, including a lazy URL scan."
  (when (and (consp file) (eq (car file) 'blob))
    (let* ((spec (cdr file))
           (hex (let ((ngit-rev-quietly t))
                  (condition-case nil (ngit-rev-parse repo spec) (error nil))))
           (obj (and hex (ngit-read-object repo (ngit-unhex hex)))))
      (unless obj (ngit--die "fatal: unable to read config blob '%s'" spec))
      (unless (eq (car obj) 'blob)
        (ngit--die "error: object %s is not a blob" spec))
      (setq ngit--config-input-lines
            (progn (require 'ngit-config-input)
                   (ngit--config-logical-lines (cdr obj))))
      (setq file 'blob display hex)))
  (when (equal file "-") (setq file 'stdin))
  (let ((top (and repo (ngit-repo-toplevel repo))))
    (when (and display (stringp file) (not (file-name-absolute-p file)))
      (when (and top (string-prefix-p top default-directory))
        (setq display (concat (substring default-directory (length top)) display)))
      (setq file (expand-file-name file)))
   (let* ((default-directory (or top default-directory))
        (ngit--config-remote-urls 'unread)
        (ngit--config-collecting nil)
        (ngit--config-forbid-remote nil)
        (ngit--config-sources (if file (list file) (ngit--config-files repo)))
        (ngit--config-parameters (unless file (ngit--config-env-parameters)))
        (ngit--config-input-lines
         (if (eq file 'stdin)
             (progn (require 'ngit-config-input)
                    (ngit--config-logical-lines (ngit-config-input--read)))
           ngit--config-input-lines)))
    (when (and required file (not (memq file '(stdin blob))))
      (ngit--config-readable (expand-file-name file) (or display file) t t))
    (if file (ngit--config-read file repo includes nil display)
      (ngit--config-sequence repo includes)))))

(defun ngit--config-env-parameters ()
  "Return command-scope config, loading its parser only when needed."
  (if (or (getenv "GIT_CONFIG_COUNT") (getenv "GIT_CONFIG_PARAMETERS"))
      (progn
        (require 'ngit-config-parameters)
        (append (ngit-config-parameters--environment) ngit--config-cli-parameters))
    ngit--config-cli-parameters))

(defconst ngit--config-default-commands
  '("add" "am" "apply" "blame" "branch" "cat-file" "check-attr" "checkout" "cherry-pick"
    "cherry" "clean" "clone" "commit" "count-objects" "describe" "diff" "diff-files" "diff-index" "fetch" "for-each-ref" "format-patch" "fsck"
    "gc" "grep" "hash-object" "index-pack" "init" "log" "ls-files" "ls-tree" "merge"
    "merge-file" "mv" "name-rev" "pack-objects" "pack-refs" "pull" "push" "rebase" "reflog" "repack"
    "reset" "restore" "rev-list" "rev-parse" "revert" "rm" "shortlog" "show" "show-branch" "show-ref" "stash" "status"
    "switch" "symbolic-ref" "tag" "update-index" "verify-pack" "whatchanged" "worktree" "write-tree")
  "Commands proven to consume Git's default configuration callback.")

(defconst ngit--config-diff-commands
  '("cherry-pick" "commit" "diff" "format-patch" "log" "merge" "reflog" "revert" "show"
    "stash" "status" "whatchanged")
  "Commands proven to consume diff.renameLimit through a config callback.")

(defvar ngit--config-validation-command nil)
(defvar ngit--config-validated-cache 'unvalidated)

(defun ngit--config-command-parameters (repo)
  "Read parameters quietly first; retry in source order on a parse error."
  (let (parameters failure)
    (let ((ngit--config-parameters-quiet t))
      (condition-case parameter-error
          (setq parameters (ngit--config-env-parameters))
        (ngit-fatal (setq failure parameter-error))))
    (when failure
      ;; Repository setup syntax precedes environment-parser diagnostics.
      ;; The retry emits the environment error once if no earlier source fails.
      (ngit-config-entries repo)
      (signal (car failure) (cdr failure)))
    parameters))

(defun ngit--config-pager-tty-p (fd)
  "Test FD with Linux TCGETS, without relying on Emacs terminal objects."
  ;; The pager writer uses Linux process and signal semantics.  Windows
  ;; currently emits directly, including when called from editor pipes.
  (and (not (ngit-windows-p))
       (ngit-native--with-memory (memory 64)
         (= 0 (syscall-direct 16 fd #x5401 (nl-ffi-memory-address memory) 0 0 0)))))

(defvar ngit--config-pager-command-child nil
  "Non-nil only while dispatching in the disposable pager writer process.")

(defun ngit--config-with-pager (original args)
  "Run ORIGINAL with ARGS through the explicitly requested terminal pager."
  (let ((pager (getenv "GIT_PAGER")))
    (unless pager
      (let ((ngit--config-early t)
            (repo (condition-case nil (ngit-discover) (ngit-fatal nil))))
        (dolist (entry (ngit--config-load repo t))
          (when (string= (car entry) "core.pager")
            (unless (stringp (cdr entry))
              (ngit--die "fatal: missing value for 'core.pager'"))
            (setq pager (cdr entry)))))
      (setq pager (or pager (getenv "PAGER") (ngit-config-default-pager))))
    (if (member pager '("" "cat")) (funcall original args)
      (require 'ngit-transport-process)
      (require 'ngit-exec-path)
      (ngit-exec-path-setup)
      (let ((environment nil)
            (saved-environment process-environment)
            (saved-in-use (getenv "GIT_PAGER_IN_USE"))
            connection command-pid command-status command-reaped pager-reaped
            signal-memory signal-address signal-fd mask-blocked saved-signals requested-signal
            (position 0) shell-command executable
            (columns (getenv "COLUMNS")))
        ;; Match run-command.c: only shell metacharacters select /bin/sh.
        ;; A missing simple executable is a startup error, not a shell exit.
        (while (and (< position (length pager)) (not shell-command))
          (when (string-search (substring pager position (1+ position))
                               "|&;<>()$`\\\"' \t\n*?[#~=%")
            (setq shell-command t))
          (setq position (1+ position)))
        (unless shell-command
          (if (string-search "/" pager) (setq executable pager)
            ;; Git's PATH lookup skips non-executable candidates. The runtime's
            ;; executable-find currently returns the first existing file.
            (let ((directories (split-string (or (getenv "PATH") "") ":" nil)))
              (while (and directories (not executable))
                (let ((candidate (expand-file-name pager (pop directories))))
                  (when (and (file-executable-p candidate) (not (file-directory-p candidate)))
                    (setq executable candidate))))))
          (unless executable
            (ngit-native-write-stderr
             (format "error: cannot run %s: No such file or directory\n" pager))
            (ngit--die "fatal: unable to execute pager '%s'" pager)))
        ;; Preserve Git's terminal width before replacing stdout with a pipe.
        (unless columns
          (ngit-native--with-memory (memory 8)
            (let ((address (nl-ffi-memory-address memory)))
              (when (= 0 (syscall-direct 16 1 #x5413 address 0 0 0))
                (let ((width (ash (ptr-read-u32 address 0) -16)))
                  (when (> width 0) (setq columns (number-to-string width))))))))
        ;; Git supplies these defaults only to the pager and removes its
        ;; own marker from that child's environment (pager.c).
        (dolist (entry process-environment)
          (unless (or (equal entry "GIT_PAGER_IN_USE")
                      (string-prefix-p "GIT_PAGER_IN_USE=" entry))
            (push entry environment)))
        (unless (getenv "LESS") (push "LESS=FRX" environment))
        (unless (getenv "LV") (push "LV=-c" environment))
        (when (and columns (not (getenv "COLUMNS")))
          (push (concat "COLUMNS=" columns) environment))
        (unwind-protect
            (progn
              (setq connection (ngit-transport--spawn
                                (if shell-command (list "/bin/sh" "-c" pager)
                                  (list executable))
                                environment default-directory 'inherit nil
                                (unless shell-command (list "/bin/sh" executable)) t))
              (let ((exec-error (ngit-transport--exec-error connection)))
                (when exec-error
                  (ngit-native-write-stderr
                   (if (= exec-error 2)
                       (format "error: cannot run %s: %s\n" pager
                               (ngit-transport--errno-string exec-error))
                     (format "fatal: cannot exec '%s': %s\n" pager
                             (ngit-transport--errno-string exec-error))))
                  (ngit--die "fatal: unable to execute pager '%s'" pager)))
              ;; Keep a supervisor alive even when the writer gets SIGPIPE.
              ;; It owns the pager and reaps both children before propagating
              ;; the command's status; no Elisp runs in a signal handler.
              ;; Block Git's common signals and SIGCHLD after pager startup.
              ;; A private signalfd makes parent-directed cancellation part of
              ;; the synchronous wait, including cancellation of a live writer.
              (setq signal-memory (nl-ffi-memory-allocate 160)
                    signal-address (nl-ffi-memory-address signal-memory))
              (ptr-write-u64 signal-address 0 #x15007)
              (when (< (syscall-direct 14 0 signal-address (+ signal-address 8) 8 0 0) 0)
                (ngit--die "fatal: unable to block pager signals"))
              (setq mask-blocked t)
              (dolist (signal '(1 2 3 13 15))
                (push (cons signal (ptr-call (nl-ffi--resolve-via-dlsym "signal")
                                            signal 0 0 0 0 0)) saved-signals))
              (setq signal-fd (syscall-direct 289 -1 signal-address 8 #x80800 0 0))
              (when (< signal-fd 0) (ngit--die "fatal: unable to open pager signal descriptor"))
              (ptr-write-u32 signal-address 144 signal-fd)
              (ptr-write-u32 signal-address 148 1)
              (setq command-pid (syscall-direct 57 0 0 0 0 0 0))
              (when (< command-pid 0) (ngit--die "fatal: unable to fork paginated command"))
              (when (= command-pid 0)
                (let ((status
                       (condition-case err
                           (progn
                             (syscall-direct 3 signal-fd 0 0 0 0 0)
                             (syscall-direct 14 2 (+ signal-address 8) 0 8 0 0)
                             (when (ngit--config-pager-tty-p 2)
                               (when (< (syscall-direct 33 (aref connection 2) 2 0 0 0 0) 0)
                                 (ngit--die "fatal: unable to redirect pager errors")))
                             (when (< (syscall-direct 33 (aref connection 2) 1 0 0 0 0) 0)
                               (ngit--die "fatal: unable to redirect pager output"))
                             (syscall-direct 3 (aref connection 2) 0 0 0 0 0)
                             (ngit-hook-setenv "GIT_PAGER_IN_USE" "true")
                             (when (and columns (not (getenv "COLUMNS")))
                               (ngit-hook-setenv "COLUMNS" columns))
                             (let ((ngit--config-pager-command-child t))
                               (funcall original args)))
                         (error
                          (ngit-native-write-stderr
                           (concat (if (eq (car err) 'ngit-fatal) (cadr err)
                                     (error-message-string err)) "\n"))
                          (or (and (eq (car err) 'ngit-fatal) (nth 2 err)) 128)))))
                  ;; Original dispatch flushes its command bytes before return.
                  ;; Do not unwind the copied supervisor frame in this child.
                  (syscall-direct 60 status 0 0 0 0 0)))
              (ngit-transport-finish-write connection)
              (while (not (and command-reaped pager-reaped))
                (let ((received 128))
                  (while (= received 128)
                    (setq received (syscall-direct 0 signal-fd (+ signal-address 16) 128 0 0 0))
                    (when (= received 128)
                      (let ((signal (ptr-read-u32 signal-address 16)))
                        (when (and (memq signal '(1 2 3 13 15)) (not requested-signal))
                          (setq requested-signal signal)
                          (unless command-reaped
                            (syscall-direct 62 command-pid signal 0 0 0 0))))))
                  (unless (memq received '(-4 -11))
                    (ngit--die "fatal: unable to read pager signals")))
                (unless command-reaped
                  (let ((pid (syscall-direct 61 command-pid (+ signal-address 16) 1 0 0 0)))
                    (cond ((= pid command-pid)
                           (setq command-status (ptr-read-u32 signal-address 16) command-reaped t))
                          ((not (memq pid '(0 -4))) (ngit--die "fatal: unable to wait for paginated command")))))
                (unless pager-reaped
                  (let ((pid (syscall-direct 61 (aref connection 1) (+ signal-address 16) 1 0 0 0)))
                    (cond ((= pid (aref connection 1))
                           (setq pager-reaped t)
                           (aset connection 4 (ngit-transport--status (ptr-read-u32 signal-address 16))))
                          ((not (memq pid '(0 -4))) (ngit--die "fatal: unable to wait for pager")))))
                (unless (and command-reaped pager-reaped)
                  (syscall-direct 7 (+ signal-address 144) 1 100 0 0 0))))
          (when (and command-pid (> command-pid 0) (not command-reaped))
            (syscall-direct 62 command-pid 9 0 0 0 0)
            (ngit-transport--wait (vector 'ngit-transport command-pid -1 -1 nil nil) 0))
          (when connection (ngit-transport-close connection))
          (when (and signal-fd (>= signal-fd 0))
            (syscall-direct 3 signal-fd 0 0 0 0 0))
          (dolist (entry saved-signals)
            (ptr-call (nl-ffi--resolve-via-dlsym "signal") (car entry) (cdr entry) 0 0 0 0))
          (when mask-blocked
            (syscall-direct 14 2 (+ signal-address 8) 0 8 0 0))
          (when signal-memory (nl-ffi-memory-release signal-memory))
          (ngit-hook-setenv "GIT_PAGER_IN_USE" saved-in-use)
          (setq process-environment saved-environment))
        (let ((signal (or requested-signal (logand command-status #x7f))))
          (if (= signal 0) (logand (ash command-status -8) #xff)
            ;; Reproduce the signal only after the pager has been waited for.
            (ptr-call (nl-ffi--resolve-via-dlsym "signal") signal 0 0 0 0 0)
            (syscall-direct 62 (syscall-direct 39 0 0 0 0 0 0) signal 0 0 0 0)
            (+ 128 signal)))))))

(defvar ngit--config-cache nil "(REPO . ENTRIES) of the last config read.")
(defvar ngit--config-entry-origins nil "Origins of entries in the config cache.")
(defvar ngit-exec-path--prepared nil
  "Non-nil after this invocation's subprocess search path was prepared.")

(defun ngit--config-main (original args)
  "Handle global options backed by ngit's existing command paths."
  (condition-case err
   (let ((ngit--config-cli-parameters nil)
         (pager-choice nil)
         (ngit--no-advice ngit--no-advice)
         (default-directory default-directory)
         (ngit--bare-option nil)
         (ngit--exec-path-option nil)
         (ngit-exec-path--prepared ngit-exec-path--prepared)
         (ngit--config-text-cache (make-hash-table :test 'equal))
         (ngit--config-cache nil)
         (ngit--config-entry-origins nil)
         (ngit--config-validated-cache 'unvalidated))
    (while (and args (stringp (car args))
                (not (member (car args) '("--version" "-v")))
                (string-prefix-p "-" (car args)))
      (let* ((option (pop args))
             (equal (string-search "=" option))
             (name (if equal (substring option 0 equal) option))
             (value (and equal (substring option (1+ equal))))
             (environment
              (cdr (assoc name '(("--git-dir" . "GIT_DIR")
                                 ("--work-tree" . "GIT_WORK_TREE")
                                 ("--namespace" . "GIT_NAMESPACE")
                                 ("--attr-source" . "GIT_ATTR_SOURCE")
                                 ("--exec-path" . "GIT_EXEC_PATH"))))))
        (cond
         ((member option '("-p" "--paginate")) (setq pager-choice t))
         ((member option '("-P" "--no-pager"))
          (setq pager-choice 'disabled))
         ((string= option "--shallow-file")
          (require 'ngit-config-parameters)
          (ngit-config-parameters--usage (concat "unknown option: " option)))
         ((and (string-prefix-p "--exec-path" option)
               (not (string-prefix-p "--exec-path=" option)))
          (setq args (cons 'ngit--global-exec-path args)))
         ((member option '("--html-path" "--man-path" "--info-path"))
          (setq args
                (cons (cdr (assoc option '(("--html-path" . ngit--global-html-path)
                                           ("--man-path" . ngit--global-man-path)
                                           ("--info-path" . ngit--global-info-path))))
                      args)))
         ((and equal (string= name "--list-cmds"))
          (setq args (list (list 'ngit--global-list-cmds value))))
         ((or environment (member option '("-c" "-C" "--config-env"))
              (string= name "--config-env"))
          (unless equal (setq value (pop args)))
          (unless value
            (require 'ngit-config-parameters)
            (ngit-config-parameters--usage
             (cond ((string= name "-c") "-c expects a configuration string")
                   ((string= name "--config-env") "no config key given for --config-env")
                   ((string= name "--namespace") "no namespace given for --namespace")
                   ((string= name "--attr-source") "no attribute source given for --attr-source")
                   (t (format "no directory given for '%s' option" name)))))
          (cond
           ((string= name "--exec-path")
            (setq ngit--exec-path-option value)
            (ngit-hook-setenv "GIT_EXEC_PATH" value))
           (environment (ngit-hook-setenv environment value))
           ((string= name "-C")
            (unless (string= value "")
              (require 'ngit-discovery-kernel)
              (let ((result (ngit--discovery-chdir value default-directory)))
                (unless (aref result 0)
                  (ngit--die "fatal: cannot change to '%s': %s" value
                             (ngit--discovery-errno-string (aref result 1))))
                (setq default-directory (file-name-as-directory (aref result 1))))))
           (t (require 'ngit-config-parameters)
              (if (string= name "-c") (ngit-config-parameters--push value)
                (ngit-config-parameters--push-env value)))))
         ((string= option "--bare")
          (setq ngit--bare-option t)
          (unless (member "help" args)
            (unless (getenv "GIT_DIR")
              (ngit-hook-setenv "GIT_DIR" (directory-file-name default-directory)))
            (ngit-hook-setenv "GIT_IMPLICIT_WORK_TREE" "0")))
         ;; These setup.c flags affect behavior through environment consumed
         ;; by repository and pathspec code.  Keep their order with other
         ;; globals, as Git's handle_options does.
         ((member option '("--no-replace-objects" "--no-lazy-fetch"
                           "--no-optional-locks" "--no-advice"
                           "--literal-pathspecs" "--no-literal-pathspecs"
                           "--glob-pathspecs" "--noglob-pathspecs"
                           "--icase-pathspecs"))
          (when (string= option "--no-advice") (setq ngit--no-advice t))
          (let ((setting
                 (cdr (assoc option
                             '(("--no-replace-objects" . "GIT_NO_REPLACE_OBJECTS")
                               ("--no-lazy-fetch" . "GIT_NO_LAZY_FETCH")
                               ("--no-optional-locks" . "GIT_OPTIONAL_LOCKS")
                               ("--no-advice" . "GIT_ADVICE")
                               ("--literal-pathspecs" . "GIT_LITERAL_PATHSPECS")
                               ("--no-literal-pathspecs" . "GIT_LITERAL_PATHSPECS")
                               ("--glob-pathspecs" . "GIT_GLOB_PATHSPECS")
                               ("--noglob-pathspecs" . "GIT_NOGLOB_PATHSPECS")
                               ("--icase-pathspecs" . "GIT_ICASE_PATHSPECS"))))))
            (ngit-hook-setenv setting
                              (if (member option '("--no-optional-locks"
                                                  "--no-advice"
                                                  "--no-literal-pathspecs"))
                                  "0" "1"))))
         (t (require 'ngit-config-parameters)
            (ngit-config-parameters--usage (concat "unknown option: " option))))))
    (when (member (car args) '("--version" "-v"))
      (setq args (cons "version" (cdr args))))
    (let* ((command (car args))
           (handler (cdr (assoc command ngit--commands)))
           (ngit--commands
            (if (and handler (member command ngit--config-default-commands))
                (cons (cons command
                            (lambda (repo arguments)
                              (let ((ngit--config-validation-command command)
                                    (ngit--config-validated-cache 'unvalidated))
                                ;; Command parameters are already in memory.  Validate
                                ;; them before revision/argument processing, without
                                ;; adding config reads to historical zero-read paths.
                                (let ((parameters (ngit--config-command-parameters repo)))
                                  (condition-case parameter-error
                                      (dolist (entry parameters)
                                        (ngit--config-validate-entry entry nil command))
                                    (ngit-fatal
                                     ;; Only an invalid parameter needs an ordered
                                     ;; file read to select Git's first diagnostic.
                                     (ngit-config-entries repo)
                                     (signal (car parameter-error) (cdr parameter-error)))))
                                ;; git dies of a broken included file in every one
                                ;; of these commands: read a config that has one.
                                (ngit--config-startup repo)
                                (when (seq-some (lambda (entry)
                                                  (or (equal (car entry) "include.path")
                                                      (string-prefix-p "includeif." (car entry))))
                                                ngit--config-startup-entries)
                                  (ngit-config-entries repo))
                                ;; Revision parsing otherwise uses the setup config only.
                                (when (and (equal command "rev-parse")
                                           (not (member (car arguments) '("--sq-quote" "--parseopt")))
                                           (or (assoc "core.safecrlf" ngit--config-startup-entries)
                                               (assoc "core.autocrlf" ngit--config-startup-entries)))
                                  (ngit-config-entries repo))
                                (funcall handler repo arguments))))
                      ngit--commands)
              ngit--commands)))
      (when (eq pager-choice 'disabled)
        (ngit-hook-setenv "GIT_PAGER" "cat"))
      (if (and (eq pager-choice t) (ngit--config-pager-tty-p 1))
          (ngit--config-with-pager original args)
        (funcall original args))))
   (ngit-fatal
    (ngit-native-write-stderr (concat (cadr err) "\n"))
    (or (nth 2 err) 128))))

(defun ngit-config-entries (repo)
  "Return all config entries of REPO, lowest precedence first."
  (ngit--config-startup repo)
  (let ((entries
         (if (and ngit--config-cache (eq (car ngit--config-cache) repo))
             (cdr ngit--config-cache)
           (let* ((ngit--config-abbrev-origin-lines t)
                  (ngit--config-origins (make-hash-table :test 'eq))
                  (loaded (ngit--config-load repo t)))
             (setq ngit--config-entry-origins ngit--config-origins
                   ngit--config-cache (cons repo loaded))
             loaded))))
    ;; Preserve the existing first-read point.  In particular, a command
    ;; which historically needed no config files keeps its zero-read path.
    (when (and ngit--config-validation-command
               (not (eq entries ngit--config-validated-cache)))
      (setq ngit--config-validated-cache entries)
      (dolist (entry entries)
        (ngit--config-validate-entry
         entry (and ngit--config-entry-origins (gethash entry ngit--config-entry-origins))
         ngit--config-validation-command)))
    entries))

(defvar ngit--config-normalized (make-hash-table :test 'equal)
  "Memo of `ngit--config-normalize': `downcase' makes a call cost ~15 us
in NeLisp, and commands look up the same few keys many times.")

(defun ngit--config-normalize (key)
  "Lowercase the section and variable parts of KEY, keep the subsection."
  (or (gethash key ngit--config-normalized)
      (progn
        (when (> (hash-table-count ngit--config-normalized) 1000)
          (clrhash ngit--config-normalized))
        (puthash (copy-sequence key) (ngit--config-normalize-1 key)
                 ngit--config-normalized))))

(defun ngit--config-normalize-1 (key)
  (let ((first (string-search "." key))
        (last (let ((i (1- (length key)))) (while (and (>= i 0) (/= (aref key i) ?.)) (setq i (1- i))) i)))
    (if (or (null first) (= first last))
        (downcase key)
      (concat (downcase (substring key 0 first)) (substring key first last)
              (downcase (substring key last))))))

(defun ngit-config-get (repo key)
  "Return the last value of KEY in REPO's config: a string, t, or nil."
  (let ((key (ngit--config-normalize key)) (val nil))
    (dolist (e (ngit-config-entries repo))
      (when (string= (car e) key) (setq val (cdr e))))
    val))

(defun ngit-config-get-all (repo key)
  (let ((key (ngit--config-normalize key)) (vals nil))
    (dolist (e (ngit-config-entries repo))
      (when (string= (car e) key) (push (cdr e) vals)))
    (nreverse vals)))

(defvar ngit--shared-mode-cache)

(defun ngit--config-invalidate ()
  "Forget parsed entries and bytes after an in-process config write."
  (setq ngit--config-cache nil ngit--config-entry-origins nil
        ngit--config-startup-repo nil ngit--config-startup-entries nil
        ngit--config-validated-cache 'unvalidated)
  (when (boundp 'ngit--shared-mode-cache)
    (clrhash ngit--shared-mode-cache))
  (when ngit--config-text-cache
    (setq ngit--config-text-cache (make-hash-table :test 'equal))))

(defun ngit--config-entry-int (entry origin)
  "Parse integer ENTRY, retaining its diagnostic ORIGIN without reading files."
  (let* ((key (car entry)) (value (cdr entry))
         (parsed (ngit--config-parse-integer value)))
    (if (null (cdr parsed)) (car parsed)
      (ngit--die "fatal: bad numeric config value '%s' for '%s'%s: %s"
                 (if (stringp value) value "") key
                 (cond ((and origin (string-prefix-p "file:" (if (consp origin) (car origin) origin)))
                        (concat " in file " (substring (if (consp origin) (car origin) origin) 5)))
                       ((equal (if (consp origin) (car origin) origin) "standard input:") " in standard input")
                       (t ""))
                 (if (eq (cdr parsed) 'range) "out of range" "invalid unit")))))

(defun ngit--config-compression-level (level key)
  "Validate compression LEVEL for KEY with Git's range diagnostic."
  (when (or (< level -1) (> level 9))
    (ngit--die "fatal: bad %s compression level %d"
               (if (string= key "pack.compression") "pack" "zlib") level))
  level)

(defun ngit--config-validate-entry (entry origin command)
  "Validate one callback ENTRY in source order, retaining ORIGIN."
  (let ((key (car entry)))
    (cond ((and (not (equal command "config"))
                (member key '("core.compression" "core.loosecompression" "pack.compression")))
           (ngit--config-compression-level (ngit--config-entry-int entry origin) key))
          ((string= key "core.abbrev") (ngit--config-abbrev-value entry origin))
          ((string= key "core.safecrlf")
           (let ((value (cdr entry)))
             (unless (and (stringp value) (string-equal (downcase value) "warn"))
               (ngit--config-boolean-value value key))))
          ((string= key "core.autocrlf")
           (let ((value (cdr entry)))
             (unless (and (stringp value) (string-equal (downcase value) "input"))
               (ngit--config-boolean-value value key))))
          ((and (member command ngit--config-diff-commands)
                (or (string= key "diff.renamelimit")
                    (and (string= command "status") (string= key "status.renamelimit"))))
           (ngit--config-entry-int entry origin)))))

(defun ngit--config-abbrev-value (entry origin)
  "Parse core.abbrev ENTRY, using Git's minimum and source diagnostics."
  ;; git_default_core_config accepts auto/false or a signed integer >= 4.
  (let* ((value (cdr entry))
         (where (if (consp origin) (car origin) origin))
         (line (and (consp origin) (cdr origin)))
         (number
          (cond
           ((eq value t)
            (if (equal where "command line:")
                (ngit--die "error: missing value for 'core.abbrev'\nfatal: unable to parse 'core.abbrev' from command-line config")
              (ngit--die "error: missing value for 'core.abbrev'\nfatal: bad config variable 'core.abbrev' in file '%s' at line %s"
                         (if (and where (string-prefix-p "file:" where)) (substring where 5) where)
                         (or line "?"))))
           ((and (stringp value) (string-equal-ignore-case value "auto")) 'auto)
           ((and (stringp value) (member (downcase value) '("false" "no" "off" ""))) ngit-hash-hex)
           (t (ngit--config-entry-int entry origin)))))
    (when (and (integerp number) (< number 4))
      (if (equal where "command line:")
          (ngit--die "error: abbrev length out of range: %d\nfatal: unable to parse 'core.abbrev' from command-line config" number)
        (ngit--die "error: abbrev length out of range: %d\nfatal: bad config variable 'core.abbrev' in file '%s' at line %s"
                   number
                   (if (and where (string-prefix-p "file:" where)) (substring where 5) where)
                   (or line "?"))))
    (if (and (integerp number) (> number ngit-hash-hex)) ngit-hash-hex number)))

(defun ngit-config-abbrev (repo)
  "Return REPO's configured core.abbrev value, or nil when unset.
Validate every occurrence in source order, like Git's config callback."
  (let ((value nil) found)
    (dolist (entry (ngit-config-entries repo))
      (when (string= (car entry) "core.abbrev")
        (setq value (ngit--config-abbrev-value
                     entry (and ngit--config-entry-origins
                                (gethash entry ngit--config-entry-origins)))
              found t)))
    (if found value nil)))

(defun ngit-config-int (repo key default)
  "Return the final KEY parsed by Git's signed-int rules, or DEFAULT."
  (let ((normalized (ngit--config-normalize key)) found)
    (dolist (entry (ngit-config-entries repo))
      (when (string= (car entry) normalized) (setq found entry)))
    (if (null found) default
      (ngit--config-entry-int
       found (and ngit--config-entry-origins (gethash found ngit--config-entry-origins))))))

(defun ngit-config-compression-level (repo key default)
  "Read compression KEY with Git's integer and zlib range diagnostics."
  (ngit--config-compression-level (ngit-config-int repo key default) key))

(defun ngit-config-bool (repo key default)
  "Return KEY as a Git boolean, DEFAULT when unset."
  (let* ((key (ngit--config-normalize key))
         (value (ngit-config-get repo key)))
    (cond
     ((and ngit--no-advice (string-prefix-p "advice." key)) nil)
     ((null value) default)
     (t (ngit--config-boolean-value value key)))))

(defun ngit-config-renames-p (repo key default)
  "Read rename KEY, accepting Git's case-insensitive copy synonyms."
  (let ((value (ngit-config-get repo key)))
    (or (and (stringp value) (member (downcase value) '("copy" "copies")))
        (if (null value) default (ngit--config-boolean-value value key)))))

;;;; Lazy hook gate

(defun ngit-hook-setenv (name value)
  "Export NAME as VALUE to both NeLisp and spawned hook environments.
NeLisp's setenv updates getenv without updating process-environment."
  (let ((prefix (concat name "=")) kept)
    (dolist (entry process-environment)
      (unless (or (equal entry name) (string-prefix-p prefix entry))
        (push entry kept)))
    (setq process-environment (nreverse kept))
    (when value (push (concat prefix value) process-environment))
    (setenv name value)))

(defvar ngit--hook-root-cache (make-hash-table :test 'eq)
  "Repository hook roots checked during this process.")

(defvar ngit--ignored-hook-advice nil
  "Alist of hook names already advised, keyed by repository identity.")

(defvar ngit-hook-working-directory nil
  "Working directory explicitly selected by the current hook caller.")

(defun ngit--hook-relative-path (path base)
  "Return absolute PATH relative to absolute directory BASE."
  (let ((path-parts (split-string (expand-file-name path) "/" t))
        (base-parts (split-string (expand-file-name base) "/" t)))
    (while (and path-parts base-parts
                (equal (car path-parts) (car base-parts)))
      (setq path-parts (cdr path-parts)
            base-parts (cdr base-parts)))
    (mapconcat #'identity
               (append (mapcar (lambda (_part) "..") base-parts) path-parts)
               "/")))

(defun ngit--hook-worktree (repo)
  "Return the work tree Git uses as the hook directory for REPO, or nil."
  (or (ngit-repo-toplevel repo)
      (let ((environment (getenv "GIT_WORK_TREE")))
        (and environment (not (string= environment ""))
             (expand-file-name environment default-directory)))
      (and (not (ngit-config-bool repo "core.bare" t))
           (let ((configured (ngit-config-get repo "core.worktree")))
             (cond
              ((and (stringp configured) (file-name-absolute-p configured))
               configured)
              ((stringp configured)
               (expand-file-name configured (ngit-repo-gitdir repo)))
              (t default-directory))))))

(defun ngit--hook-cwd (repo)
  "Return Git's hook working directory for REPO."
  (file-name-as-directory
   (expand-file-name
    (or ngit-hook-working-directory
        (ngit--hook-worktree repo)
        (ngit-repo-gitdir repo)))))

(defun ngit--hook-root-info (repo)
  "Return cached [ROOT CWD ABSOLUTE-CONFIG CONFIGURED] for REPO.
ROOT is nil when the configured hooks directory did not exist at the first
check.  This keeps hook-free commands to one directory test and avoids loading
the process runner merely because git-init installed *.sample files."
  (or (gethash repo ngit--hook-root-cache)
      (let* ((cwd (ngit--hook-cwd repo))
             (configured (ngit-config-get repo "core.hooksPath"))
             (configured (and (stringp configured) configured))
             (absolute (and configured
                            (or (file-name-absolute-p configured)
                                (string-prefix-p "~" configured))))
             (root (if configured
                       (expand-file-name configured cwd)
                     (expand-file-name "hooks" (ngit-repo-commondir repo))))
             (info (vector (and (file-directory-p root)
                                (file-name-as-directory root))
                           cwd absolute configured)))
        (puthash repo info ngit--hook-root-cache)
        info)))

(defun ngit--hook-advised-p (repo name)
  (member name (cdr (assq repo ngit--ignored-hook-advice))))

(defun ngit--hook-mark-advised (repo name)
  (let ((entry (assq repo ngit--ignored-hook-advice)))
    (if entry (setcdr entry (cons name (cdr entry)))
      (push (list repo name) ngit--ignored-hook-advice))))

(defun ngit--hook-path (repo name)
  "Return executable hook path for NAME, or nil, without loading hook code."
  (let* ((info (ngit--hook-root-info repo))
         (root (aref info 0))
         (path (and root (expand-file-name name root))))
    (cond
     ((and path (file-executable-p path)) path)
     ((and path (file-exists-p path)
           (not (ngit--hook-advised-p repo name)))
      (ngit--hook-mark-advised repo name)
      (when (ngit-config-bool repo "advice.ignoredHook" t)
        (let ((shown (ngit--hook-command-path repo name path)))
          (ngit-native-write-stderr
           (concat "hint: The '" shown "' hook was ignored because it's not set as executable.\n"
                   "hint: You can disable this warning with `git config advice.ignoredHook false`.\n"))))
      nil)
     (t nil))))

(defun ngit--hook-command-path (repo name &optional absolute-path absolute-gitdir)
  "Return the hook pathname Git passes as argv[0] for NAME in REPO."
  (let* ((info (ngit--hook-root-info repo))
         (path (or absolute-path
                   (and (aref info 0) (expand-file-name name (aref info 0)))))
         (top (ngit-repo-toplevel repo))
         (linked (and top
                      (not (equal (directory-file-name
                                   (expand-file-name (ngit-repo-gitdir repo)))
                                  (directory-file-name
                                   (expand-file-name ".git" top)))))))
    (and path
         (if (or (aref info 2)
                 (and (null (aref info 3))
                      (or absolute-gitdir
                          (let ((gitdir (getenv "GIT_DIR")))
                            (and gitdir (file-name-absolute-p gitdir)))
                          linked)))
             path
           (ngit--hook-relative-path path (aref info 1))))))

(defun ngit-hook-exists-p (repo name)
  "Return non-nil when REPO has an executable hook named NAME.
The implementation module is loaded only after the named executable exists."
  (when (ngit--hook-path repo name)
    (unless (featurep 'ngit-hook)
      (load (expand-file-name "ngit-hook.el" ngit-native--dir) nil t))
    t))

(defun ngit-hook-run (repo name &optional args input env)
  "Run REPO hook NAME and return its numeric exit status.
ARGS is a list of strings.  INPUT is a string, or nil for /dev/null.  ENV is
a list of `KEY=value' entries and bare `KEY' entries which unset variables."
  (if (ngit-hook-exists-p repo name)
      (ngit-hook--run repo name args input env)
    0))

(provide 'ngit-config)

;;; ngit-config.el ends here
