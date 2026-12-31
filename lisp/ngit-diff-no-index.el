;;; ngit-diff-no-index.el --- diff --no-index -*- lexical-binding: t; -*-

;;; Commentary:

;; diff-no-index.c: git diff compares two paths of the file system,
;; explicitly with --no-index, or implicitly outside a repository or
;; when one of exactly two paths lies outside the work tree.  Files are
;; read with lstat semantics (a symbolic link diffs as its target text);
;; directories are walked in byte order of their entry names.

;;; Code:

(require 'ngit-diff)
(require 'ngit-diff-stat)

(defvar ngit-diff--zero nil)
(defvar ngit-diff-stat--no-oid)
(declare-function ngit-difftool--no-index "ngit-difftool"
                  (repo changes prefix blobs trust prompt tool extcmd))
(defvar ngit-diff-no-index--eol-warnings nil)
(require 'ngit-rename)
(declare-function ngit-diff-options--validate-algorithm-config "ngit-diff-options" (repo))
(declare-function ngit--color-log-diff "ngit-log" (text))
(declare-function ngit-diff-options--moved-settings "ngit-diff-options" (repo args))
(declare-function ngit-diff-options--moved-palette "ngit-diff-options" (repo))
(defvar ngit-diff-format--moved)
(declare-function ngit-diff--blank-eof-mark "ngit-diff-options" (old new repo path))

(defconst ngit-diff-no-index--usage "usage: git diff --no-index [<options>] <path> <path>

Diff output format options
    -p, --patch           generate patch
    -s, --no-patch        suppress diff output
    -u                    generate patch
    -U, --unified[=<n>]   generate diffs with <n> lines context
    -W, --[no-]function-context
                          generate diffs with <n> lines context
    --raw                 generate the diff in raw format
    --patch-with-raw      synonym for '-p --raw'
    --patch-with-stat     synonym for '-p --stat'
    --numstat             machine friendly --stat
    --shortstat           output only the last line of --stat
    -X, --dirstat[=<param1>,<param2>...]
                          output the distribution of relative amount of changes for each sub-directory
    --cumulative          synonym for --dirstat=cumulative
    --dirstat-by-file[=<param1>,<param2>...]
                          synonym for --dirstat=files,<param1>,<param2>...
    --check               warn if changes introduce conflict markers or whitespace errors
    --summary             condensed summary such as creations, renames and mode changes
    --name-only           show only names of changed files
    --name-status         show only names and status of changed files
    --stat[=<width>[,<name-width>[,<count>]]]
                          generate diffstat
    --stat-width <width>  generate diffstat with a given width
    --stat-name-width <width>
                          generate diffstat with a given name width
    --stat-graph-width <width>
                          generate diffstat with a given graph width
    --stat-count <count>  generate diffstat with limited lines
    --[no-]compact-summary
                          generate compact summary in diffstat
    --binary              output a binary diff that can be applied
    --[no-]full-index     show full pre- and post-image object names on the \"index\" lines
    --[no-]color[=<when>] show colored diff
    --ws-error-highlight <kind>
                          highlight whitespace errors in the 'context', 'old' or 'new' lines in the diff
    -z                    do not munge pathnames and use NULs as output field terminators in --raw or --numstat
    --[no-]abbrev[=<n>]   use <n> digits to display object names
    --src-prefix <prefix> show the given source prefix instead of \"a/\"
    --dst-prefix <prefix> show the given destination prefix instead of \"b/\"
    --line-prefix <prefix>
                          prepend an additional prefix to every line of output
    --no-prefix           do not show any source or destination prefix
    --default-prefix      use default prefixes a/ and b/
    --inter-hunk-context <n>
                          show context between diff hunks up to the specified number of lines
    --output-indicator-new <char>
                          specify the character to indicate a new line instead of '+'
    --output-indicator-old <char>
                          specify the character to indicate an old line instead of '-'
    --output-indicator-context <char>
                          specify the character to indicate a context instead of ' '

Diff rename options
    -B, --break-rewrites[=<n>[/<m>]]
                          break complete rewrite changes into pairs of delete and create
    -M, --find-renames[=<n>]
                          detect renames
    -D, --irreversible-delete
                          omit the preimage for deletes
    -C, --find-copies[=<n>]
                          detect copies
    --[no-]find-copies-harder
                          use unmodified files as source to find copies
    --no-renames          disable rename detection
    --[no-]rename-empty   use empty blobs as rename source
    --[no-]follow         continue listing the history of a file beyond renames
    -l <n>                prevent rename/copy detection if the number of rename/copy targets exceeds given limit

Diff algorithm options
    --minimal             produce the smallest possible diff
    -w, --ignore-all-space
                          ignore whitespace when comparing lines
    -b, --ignore-space-change
                          ignore changes in amount of whitespace
    --ignore-space-at-eol ignore changes in whitespace at EOL
    --ignore-cr-at-eol    ignore carrier-return at the end of line
    --ignore-blank-lines  ignore changes whose lines are all blank
    -I, --[no-]ignore-matching-lines <regex>
                          ignore changes whose all lines match <regex>
    --[no-]indent-heuristic
                          heuristic to shift diff hunk boundaries for easy reading
    --patience            generate diff using the \"patience diff\" algorithm
    --histogram           generate diff using the \"histogram diff\" algorithm
    --diff-algorithm <algorithm>
                          choose a diff algorithm
    --anchored <text>     generate diff using the \"anchored diff\" algorithm
    --word-diff[=<mode>]  show word diff, using <mode> to delimit changed words
    --word-diff-regex <regex>
                          use <regex> to decide what a word is
    --color-words[=<regex>]
                          equivalent to --word-diff=color --word-diff-regex=<regex>
    --[no-]color-moved[=<mode>]
                          moved lines of code are colored differently
    --[no-]color-moved-ws <mode>
                          how white spaces are ignored in --color-moved

Other diff options
    --[no-]relative[=<prefix>]
                          when run from subdir, exclude changes outside and show relative paths
    -a, --[no-]text       treat all files as text
    -R                    swap two inputs, reverse the diff
    --[no-]exit-code      exit with 1 if there were differences, 0 otherwise
    --[no-]quiet          disable all output of the program
    --[no-]ext-diff       allow an external diff helper to be executed
    --[no-]textconv       run external text conversion filters when comparing binary files
    --ignore-submodules[=<when>]
                          ignore changes to submodules in the diff generation
    --submodule[=<format>]
                          specify how differences in submodules are shown
    --ita-invisible-in-index
                          hide 'git add -N' entries from the index
    --ita-visible-in-index
                          treat 'git add -N' entries as real in the index
    -S <string>           look for differences that change the number of occurrences of the specified string
    -G <regex>            look for differences that change the number of occurrences of the specified regex
    --pickaxe-all         show all changes in the changeset with -S or -G
    --pickaxe-regex       treat <string> in -S as extended POSIX regular expression
    -O <file>             control the order in which files appear in the output
    --rotate-to <path>    show the change in the specified path first
    --skip-to <path>      skip the output to the specified path
    --find-object <object-id>
                          look for differences that change the number of occurrences of the specified object
    --diff-filter [(A|C|D|M|R|T|U|X|B)...[*]]
                          select files by diff type
    --output <file>       output to a specific file

"
  "diff-no-index.c's usage text (git 2.47), printed for misused arguments.")

(defvar ngit-diff-no-index--shown nil
  "Set when a patch, or an external diff, showed a difference.")

(defun ngit-diff-no-index--path (prefix name)
  "NAME, as given in directory PREFIX, from the top of the work tree."
  (if (file-name-absolute-p name) name (concat prefix name)))

(defun ngit-diff-no-index--usage-die (implicit)
  (when implicit
    (ngit-native-write-stderr
     "warning: Not a git repository. Use --no-index to compare two paths outside a working tree\n"))
  (ngit-native-write-stderr ngit-diff-no-index--usage)
  (ngit--die-with 129 ""))

(defvar ngit-diff-no-index--special nil
  "While a diff --no-index runs, a table of the display names that are
read as a stream (`stdin' or `pipe'): mode 100644, no object name.")

(defvar ngit-diff-no-index--stdin-data nil
  "Standard input's bytes once read.")

(defun ngit-diff-no-index--special-p (name)
  (and name ngit-diff-no-index--special (gethash name ngit-diff-no-index--special)))

(defun ngit-diff-no-index--side-mode (name file)
  "The mode of display NAME read from FILE, as get_mode: nil when it is
missing.  Standard input and a named pipe are regular files read as
streams."
  (if (eq (ngit-diff-no-index--special-p name) 'stdin) #o100644
    (let ((attrs (file-attributes file)))
      (when attrs
        (let ((type (aref (file-attribute-modes attrs) 0)))
          (cond ((stringp (file-attribute-type attrs)) ngit-mode-symlink)
                ((eq (file-attribute-type attrs) t) ngit-mode-tree)
                ((= type ?p) (puthash name 'pipe ngit-diff-no-index--special) #o100644)
                ((= (aref (file-attribute-modes attrs) 3) ?x) #o100755)
                (t #o100644)))))))

(defun ngit-diff-no-index--data (name file mode)
  (cond
   ((eq (ngit-diff-no-index--special-p name) 'stdin)
    (or ngit-diff-no-index--stdin-data
        (setq ngit-diff-no-index--stdin-data (ngit-native-read-stdin))))
   ((= mode ngit-mode-symlink)
      (encode-coding-string (file-symlink-p file) 'utf-8-unix))
   (t
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((coding-system-for-read 'no-conversion))
        (insert-file-contents-literally file))
      (buffer-string)))))

(defun ngit-diff-no-index--join (dir name)
  (cond ((string= dir "") name)
        ((string-suffix-p "/" dir) (concat dir name))
        (t (concat dir "/" name))))

(defun ngit-diff-no-index--entries (file)
  (sort (seq-remove (lambda (n) (member n '("." "..")))
                    (directory-files file nil nil t))
        #'string<))

(defun ngit-diff-no-index--walk (n1 n2 locate fail &optional reverse)
  "queue_diff for display names N1 and N2 (nil when absent).
LOCATE maps a name to the file to read; FAIL reports a missing one.
Return the file pairs as (ONE . TWO) sides, in output order."
  (let* ((mode1 (if n1 (or (ngit-diff-no-index--side-mode n1 (funcall locate n1)) (funcall fail n1)) 0))
         (mode2 (if n2 (or (ngit-diff-no-index--side-mode n2 (funcall locate n2)) (funcall fail n2)) 0))
         (dir1 (= mode1 ngit-mode-tree)) (dir2 (= mode2 ngit-mode-tree))
         (pairs nil))
    (when (and (/= mode1 0) (/= mode2 0) (not (eq dir1 dir2)))
      ;; A file against a directory: the file goes, the tree comes.
      (if dir1
          (progn (push (cons nil (cons n2 mode2)) pairs) (setq n2 nil mode2 0 dir2 nil))
        (push (cons (cons n1 mode1) nil) pairs)
        (setq n1 nil mode1 0 dir1 nil)))
    (if (or dir1 dir2)
        (let ((e1 (and dir1 (ngit-diff-no-index--entries (funcall locate n1))))
              (e2 (and dir2 (ngit-diff-no-index--entries (funcall locate n2)))))
          (while (or e1 e2)
            (let ((comp (cond ((null e1) 1) ((null e2) -1)
                              ((string= (car e1) (car e2)) 0)
                              ((string< (car e1) (car e2)) -1)
                              (t 1))))
              (setq pairs
                    (append (reverse
                             (ngit-diff-no-index--walk
                              (and (<= comp 0) (ngit-diff-no-index--join n1 (car e1)))
                              (and (>= comp 0) (ngit-diff-no-index--join n2 (car e2)))
                              locate fail reverse))
                            pairs))
              (when (<= comp 0) (setq e1 (cdr e1)))
              (when (>= comp 0) (setq e2 (cdr e2))))))
      (push (if reverse
                (cons (and n2 (cons n2 mode2)) (and n1 (cons n1 mode1)))
              (cons (and n1 (cons n1 mode1)) (and n2 (cons n2 mode2))))
            pairs))
    (nreverse pairs)))

(defun ngit-diff-no-index--strip-slash (name)
  (if (string-prefix-p "/" name) (substring name 1) name))

(defun ngit-diff-no-index--path-bytes (path)
  "Convert multibyte display PATH to UTF-8 bytes; leave byte paths alone."
  (if (multibyte-string-p path) (encode-coding-string path 'utf-8) path))

(defun ngit-diff-no-index--quote-path (path)
  "Quote display PATH after converting multibyte argv to UTF-8 bytes."
  (ngit-quote-path (ngit-diff-no-index--path-bytes path)))

(defun ngit-diff-no-index--summary-path (prefix path)
  "Return no-index summary PATH rooted at PREFIX, preserving absolute names."
  (ngit-diff-no-index--path-bytes
   (if (or (string= prefix "") (file-name-absolute-p path)) path
     (concat prefix path))))

(defun ngit-diff-no-index--abbrev-width (value)
  "Parse no-index VALUE like Git's parse_opt_abbrev_cb.
Return nil for zero, or its clamped diff abbreviation width."
  (unless (string-match "\\`[ \t\n\r\f\v]*\\([+-]?\\)\\([0-9]+\\)\\'" value)
    (ngit--die-with 129 "error: option `abbrev' expects a numerical value"))
  (let* ((negative (string= (match-string 1 value) "-"))
         (digits (match-string 2 value))
         (limit (if negative (ash 1 63) (1- (ash 1 63))))
         (number (car (ngit-diff--parse-c-magnitude digits limit))))
    ;; diff_setup_done caps the parsed int; narrowing follows strtol in C.
    (when negative (setq number (- number)))
    (let* ((low (logand number #xffffffff))
           (width (if (>= low #x80000000) (- low #x100000000) low)))
      (and (/= width 0) (max 4 (min ngit-hash-hex width))))))

(defun ngit-diff-no-index--run (repo args kind)
  "Run diff --no-index ARGS, colored as `ngit-cmd-diff--repo' colors.
--color[=WHEN], color.diff and color.ui decide; output is never a
terminal here, so only \"always\" colors."
  (let ((color (progn (ngit-diff-load-colors repo) (ngit--diff-color repo args)))
        (rest nil) (end nil))
    ;; --color-words and --word-diff=color color the output by themselves.
    (when (seq-some (lambda (a) (or (string= a "--color-words")
                                    (string-prefix-p "--color-words=" a)
                                    (string= a "--word-diff=color")))
                    args)
      (require 'ngit-diff-options)
      (setq color (cdr (ngit-diff-options--word-color-state repo args))))
    (dolist (a args)
      (cond (end (push a rest))
            ((ngit--option-stop-p a) (setq end t) (push a rest))
            ((ngit--color-option-p a))
            (t (push a rest))))
    (setq rest (nreverse rest))
    (if (not color)
        (ngit-cmd-diff-no-index repo rest kind)
      (require 'ngit-log)
      (require 'ngit-diff-options)
      (let* ((ngit--pp-color t) (ngit-diff--mark-blank-eof t)
             (moved (ngit-diff-options--moved-settings repo args))
             (ngit-diff-format--moved
              (and (car moved) (list (car moved) (cdr moved)
                                     (ngit-diff-options--moved-palette) repo)))
             (status nil)
             (text (let ((ngit--out nil))
                     (setq status (ngit-cmd-diff-no-index repo rest kind))
                     (ngit--color-log-diff (apply #'concat (nreverse ngit--out))))))
        (ngit--emit text)
        status))))

(defun ngit-cmd-diff-no-index (repo args kind)
  "git diff --no-index with ARGS; KIND is `explicit' or `implicit'."
  ;; diff.c validates core.abbrev before it starts writing a no-index patch.
  (ngit-default-abbrev repo)
  (let* ((context-defaults (ngit-diff-context-defaults repo))
         (ctx (car context-defaults)) (formats nil) (quiet nil) (exit-code-requested nil)
        (ngit-diff--irreversible-delete nil)
        (ngit-diff--force-text nil)
        (ngit-diff--ext-diff t) (ngit-diff--textconv t)
        (ngit-diff-no-index--shown nil)
        (ngit-diff--function-context nil)
        (ngit-diff--inter-hunk-context (cdr context-defaults))
        (ngit-diff--filter nil) (ngit-diff--rotate-to nil) (ngit-diff--skip-to nil)
        (ngit-diff--pickaxe nil) (ngit-diff--pickaxe-regex nil)
        (ngit-diff--pickaxe-all nil)
        (ngit-diff--ws-error-highlight nil)
        (ngit-diff--check nil) (ngit-diff--check-lines nil)
        (ngit-diff--ita-visible nil)
        (ngit-diff--rename-empty t)
        (ngit-diff--ignore-submodules nil)
        (paths nil) (end nil) (reverse-diff nil) (ngit-diff--zero nil)
        (ngit-diff-format--src-prefix
         (let ((no-prefix (ngit-config-bool repo "diff.noprefix" nil))
               (mnemonic (ngit-config-bool repo "diff.mnemonicPrefix" nil))
               (configured (ngit-config-get repo "diff.srcPrefix")))
           (cond (no-prefix "") (mnemonic "1/")
                 ((and configured (not (equal configured "a/"))) configured))))
        (ngit-diff-format--dst-prefix
         (let ((no-prefix (ngit-config-bool repo "diff.noprefix" nil))
               (mnemonic (ngit-config-bool repo "diff.mnemonicPrefix" nil))
               (configured (ngit-config-get repo "diff.dstPrefix")))
           (cond (no-prefix "") (mnemonic "2/")
                 ((and configured (not (equal configured "b/"))) configured))))
        (ngit-diff-format--indicator-new nil)
        (ngit-diff-format--indicator-old nil)
        (ngit-diff-format--indicator-context nil)
        (ngit-diff-stat--width nil)
        (ngit-diff-stat--name-width
         (let ((v (ngit-config-get repo "diff.statNameWidth")))
           (and v (string-to-number v))))
        (ngit-diff-stat--graph-width
         (let ((v (ngit-config-get repo "diff.statGraphWidth")))
           (and v (string-to-number v))))
        (ngit-diff-stat--count nil)
        (ngit-rename-limit-warning nil)
        (ngit-diff-stat--compact-summary nil)
        (ngit-diff-stat--dirstat
         (let ((value (ngit-config-get repo "diff.dirstat")))
           (when value (ngit-diff-stat--parse-dirstat-option value t))))
        (ngit-diff-stat--dirstat-cumulative nil)
        (summary-requested nil) (relative-requested nil)
        (renames (ngit-config-renames-p repo "diff.renames" t))
        (copies (let ((value (ngit-config-get repo "diff.renames")))
                  (and (stringp value)
                       (member (downcase value) '("copy" "copies")) 1)))
        (copies-harder nil) (break-scores nil) (rename-feature nil)
        (ngit-diff--abbrev-length nil)
        (ngit-diff--full-index nil)
        (ngit-diff--raw-no-abbrev nil)
        ;; Eager, as git_default_core_config() rejects a bad value up front.
        (ngit--quote-high-bytes (ngit-config-bool repo "core.quotepath" t))
        (ngit-diff--binary-patch-function nil)
        (ngit-xdiff--whitespace-options nil)
        (ngit-xdiff-ignore-regexes nil)
        (ngit-diff--word-diff-mode nil) (ngit-diff--word-diff-regex nil)
        (ngit-diff--word-diff-regex-cfg nil)
        (ngit-diff--color-moved-mode nil) (ngit-diff--color-moved-ws nil)
        (ngit-xdiff-algorithm nil) (ngit-xdiff-anchors nil)
        (ngit-xdiff-indent-heuristic (ngit-config-bool repo "diff.indentheuristic" t))
        (minimum nil)
        (prefix (if (and repo (ngit-repo-toplevel repo)) (ngit-paths-prefix repo) "")))
    (let ((algorithm (ngit-config-get repo "diff.algorithm")))
      (when (or algorithm (ngit-config-get repo "diff.colormoved")
                (ngit-config-get repo "diff.colormovedws"))
        ;; git_diff_ui_config: every occurrence, with the source's fatal line.
        (require 'ngit-diff-options)
        (ngit-diff-options--validate-algorithm-config repo))
      (when algorithm
        (unless (member (downcase algorithm) '("myers" "default"))
          (setq ngit-xdiff-algorithm (intern (downcase algorithm)))))
      (setq ngit-diff--color-moved-mode (ngit-config-get repo "diff.colormoved")
            ngit-diff--color-moved-ws (ngit-config-get repo "diff.colormovedws")))
    ;; Configured prefixes use patch-path formatting even when no CLI option
    ;; has loaded the optional diff-format module yet.
    (when (or ngit-diff-format--src-prefix ngit-diff-format--dst-prefix)
      (require 'ngit-diff-format))
    (unless (or (string= prefix "") (string-suffix-p "/" prefix))
      (setq prefix (concat prefix "/")))
    (while args
      (unless end
        (setq args (ngit-diff--short-options args t)))
      (let* ((a (pop args)) (option-result (and (not end)
                                                (ngit-diff--advanced-option-p a)
                                                (require 'ngit-diff-options)
                                                (ngit-diff-options--parse a args "diff"))))
      (cond (end (push a paths))
            (option-result
             (setq args (cdr option-result)))
            ((ngit--option-stop-p a) (setq end t))
            ((or (string= a "-") (not (string-prefix-p "-" a))) (push a paths))
            ((string= a "--no-index"))
            ((string= a "-R") (setq reverse-diff t))
            ((ngit-xdiff--whitespace-option a)
             (push (ngit-xdiff--whitespace-option a) ngit-xdiff--whitespace-options))
            ((string= a "-z") (setq ngit-diff--zero t))
            ((string-prefix-p "-z=" a)
             (ngit-native-write-stderr "error: unknown switch `='\n")
             (ngit-diff-no-index--usage-die nil))
            ((or (string= a "--null") (string-prefix-p "--null=" a))
             (ngit-native-write-stderr (format "error: unknown option `%s'\n" (substring a 2)))
             (ngit-diff-no-index--usage-die nil))
            ((string= a "--binary")
             (setq ngit-diff--binary-patch-function
                   (lambda (old new) (ngit-diff--emit-binary-patch repo old new))
                   formats (cons 'patch (delq 'none formats))))
            ((string-prefix-p "--binary=" a)
             (ngit--die-with 129 "error: option `binary' takes no value"))
            ((or (string= a "--no-binary") (string-prefix-p "--no-binary=" a))
             (ngit-native-write-stderr (format "error: unknown option `%s'\n" (substring a 2)))
             (ngit-diff-no-index--usage-die nil))
            ((string= a "--raw") (setq formats (cons 'raw (delq 'none formats))))
            ((string= a "--patch-with-raw")
             (setq formats (append '(patch raw) (delq 'none formats))))
            ((string-prefix-p "--patch-with-raw=" a)
             (ngit--die-with 129 "error: option `patch-with-raw' takes no value"))
            ((string-prefix-p "--raw=" a)
             (ngit--die-with 129 "error: option `raw' takes no value"))
            ((or (string= a "--no-raw") (string-prefix-p "--no-raw=" a))
             (ngit-native-write-stderr (format "error: unknown option `%s'\n" (substring a 2)))
             (ngit-diff-no-index--usage-die nil))
            ((string= a "--full-index") (setq ngit-diff--full-index t))
            ((string= a "--no-full-index") (setq ngit-diff--full-index nil))
            ;; parse-options.c's do_get_value rejects values on OPT_BOOL.
            ((string-prefix-p "--full-index=" a)
             (ngit--die-with 129 "error: option `full-index' takes no value"))
            ((string-prefix-p "--no-full-index=" a)
             (ngit--die-with 129 "error: option `no-full-index' takes no value"))
            ((string= a "--abbrev")
             (setq ngit-diff--abbrev-length nil ngit-diff--raw-no-abbrev nil))
            ((string= a "--no-abbrev")
             (setq ngit-diff--abbrev-length nil ngit-diff--raw-no-abbrev t))
            ((string-prefix-p "--no-abbrev=" a)
             (ngit--die-with 129 "error: option `no-abbrev' takes no value"))
            ((string-prefix-p "--abbrev=" a)
             (let ((width (ngit-diff-no-index--abbrev-width (substring a 9))))
               (setq ngit-diff--abbrev-length width
                     ngit-diff--raw-no-abbrev (null width))))
            ((string= a "--exit-code") (setq exit-code-requested t))
            ((string= a "--quiet") (setq quiet t))
            ((member a '("-p" "--patch" "-u")) (setq formats (cons 'patch (delq 'none formats))))
            ((member a '("-s" "--no-patch")) (setq formats '(none)))
            ;; diff_opt_unified: without a value only the patch is enabled.
            ((member a '("-U" "--unified"))
             (setq formats (cons 'patch (delq 'none formats))))
            ((string-match "\\`\\(?:-U\\|--unified=\\)\\([0-9]+\\)\\'" a)
             (setq ctx (string-to-number (match-string 1 a))
                   formats (cons 'patch (delq 'none formats))))
            ((string= a "--patch-with-stat")
             (setq formats (append '(patch stat) (delq 'none formats))))
            ((string= a "--summary") (setq summary-requested t))
            ((or (member a '("--stat" "--shortstat" "--numstat"
                             "--dirstat" "--dirstat-by-file" "--cumulative"
                             "--compact-summary" "--no-compact-summary"
                             "--stat-width" "--stat-name-width" "--stat-graph-width"
                             "--stat-count"))
                 (string-prefix-p "--stat=" a)
                 (string-prefix-p "--stat-width=" a)
                 (string-prefix-p "--stat-name-width=" a)
                 (string-prefix-p "--stat-graph-width=" a)
                 (string-prefix-p "--stat-count=" a)
                 (string-prefix-p "--dirstat=" a))
             (require 'ngit-diff-format)
             (let ((result (ngit-diff-format--parse-stat-option
                            a args formats "diff --no-index")))
               (setq args (car result) formats (cdr result))))
            ((string= a "--name-only") (push 'name-only formats))
            ((string= a "--name-status") (push 'name-status formats))
            ((string= a "--no-renames") (setq renames nil copies nil))
            ;; diff.c increments copies one level for each -C.  The second
            ;; level admits modified preimages; --find-copies-harder admits
            ;; files that were not otherwise part of the diff.
            ((member a '("-C" "--find-copies" "--find-copies="))
             (setq copies (1+ (or copies 0)) renames t minimum nil rename-feature t))
            ((string-match "\\`\\(?:-C\\|--find-copies=\\)\\(.+\\)\\'" a)
             (setq copies (1+ (or copies 0)) renames t
                   rename-feature t
                   minimum (ngit--parse-rename-score
                            (match-string 1 a) "error: invalid argument to find-copies")))
            ((string= a "--find-copies-harder")
             (setq copies-harder t rename-feature t))
            ((string= a "--no-find-copies-harder") (setq copies-harder nil))
            ((string-match-p "\\`--find-copies-harder=" a)
             (ngit--die-with 129 "error: option `find-copies-harder' takes no value"))
            ((string-match-p "\\`--no-find-copies-harder=" a)
             (ngit--die-with 129 "error: option `no-find-copies-harder' takes no value"))
            ((member a '("-B" "--break-rewrites" "--break-rewrites="))
             (setq break-scores '(30000 . 36000)))
            ((string-match "\\`\\(?:-B\\|--break-rewrites=\\)\\(.*\\)\\'" a)
             (setq break-scores (ngit--parse-break-scores (match-string 1 a))))
            ((member a '("-M" "--find-renames"))
             (setq renames t copies nil minimum nil rename-feature t))
            ((string-match "\\`\\(?:-M\\|--find-renames=\\)\\(.+\\)\\'" a)
             (setq renames t copies nil
                   minimum (ngit--parse-rename-score (match-string 1 a))
                   rename-feature t))
            ((member a '("--color=never" "--no-color"))
             (setq ngit-diff--word-color-no-ansi
                   (equal ngit-diff--word-diff-mode "color")))
            ((member a '("--cached" "--staged" "--merge-base"))
             (ngit-native-write-stderr (format "error: unknown option `%s'\n" (substring a 2)))
             (ngit-diff-no-index--usage-die nil))
            ((or (string= a "--relative") (string-prefix-p "--relative=" a))
             (setq relative-requested t))
            ((string= a "--output")
             (if args
                 (ngit--die "unsupported diff option %s" a)
               (ngit--option-missing "diff --no-index" a)))
            ((or (member a '("--src-prefix" "--dst-prefix" "--line-prefix"
                             "--no-prefix" "--default-prefix"
                             "--output-indicator-new" "--output-indicator-old"
                             "--output-indicator-context"))
                 (string-prefix-p "--src-prefix=" a)
                 (string-prefix-p "--dst-prefix=" a)
                 (string-prefix-p "--line-prefix=" a)
                 (string-prefix-p "--output-indicator-new=" a)
                 (string-prefix-p "--output-indicator-old=" a)
                 (string-prefix-p "--output-indicator-context=" a))
             (require 'ngit-diff-format)
             (setq args (ngit-diff-format--parse-option "diff --no-index" a args)))
            ((and (string-prefix-p "-" a)
                  (progn (require 'ngit-diff-format)
                         (ngit-diff-format--shared-option-p a)))
             (let ((result (ngit-diff-format--parse-shared-option
                            "diff --no-index" a args formats)))
               (setq args (car result) formats (cdr result))))
            (t
             (require 'ngit-cli-options)
             (ngit-diff--reject-boolean-value "diff --no-index" a)
             (let ((unknown-short
                    (ngit-cli-options--unknown-cluster-letter "diff --no-index" a)))
               (cond
                (unknown-short
                 (ngit-native-write-stderr
                  (format "error: unknown switch `%c'\n" unknown-short))
                 (ngit-diff-no-index--usage-die nil))
                ((or (ngit-cli-options--known-option-p "diff --no-index" a)
                     (and (not (string= a "--cc"))
                          (ngit-cli-options--known-option-p "diff" a)))
                 (ngit--die "unsupported diff option %s" a))
                ((and (= (length a) 2) (string-prefix-p "-" a)
                      (not (string-prefix-p "--" a)))
                 (ngit-native-write-stderr
                  (format "error: unknown switch `%c'\n" (aref a 1)))
                 (ngit-diff-no-index--usage-die nil))
                (t (ngit--option-error "diff --no-index" a "error: unknown option `%s'"
                                       (substring a 2)))))))))
    (setq paths (nreverse paths))
    (when (and relative-requested (not ngit-diff--zero) (not (memq 'raw formats)))
      (ngit--die "unsupported diff option --relative"))
    (when summary-requested
      (if (or (memq 'raw formats) ngit-diff--zero rename-feature
              copies copies-harder break-scores)
          (setq formats (cons 'summary formats))
        (ngit--die "unsupported diff option --summary")))
    (unless (= (length paths) 2) (ngit-diff-no-index--usage-die (eq kind 'implicit)))
    (setq formats (delete-dups (or formats '(patch))))
    (when (> (+ (if (memq 'name-only formats) 1 0) (if (memq 'name-status formats) 1 0)
                (if (memq 'none formats) 1 0))
             1)
      (ngit--die "fatal: options '--name-only', '--name-status', '--check', and '-s' cannot be used together"))
    (when (and ngit-diff--check
               (or (memq 'name-only formats) (memq 'name-status formats) (memq 'none formats)))
      (ngit--die "fatal: options '--check' and output format cannot be used together"))
    (let* ((cwd (or ngit--invocation-directory default-directory))
           ;; Standard input is named "-", or nothing below the top level
           ;; (relative_name strips the prefix it never had).
           (stdin (if (string= prefix "") "-" ""))
           (ngit-diff-no-index--special (make-hash-table :test 'equal))
           (ngit-diff-no-index--stdin-data nil)
           (locate (lambda (name) (expand-file-name name cwd)))
           (fail (lambda (name)
                   (ngit-native-write-stderr
                    (format "error: Could not access '%s'\n"
                            (if (file-name-absolute-p name) name (concat prefix name))))
                   (throw 'ngit-diff-no-index--failed 1)))
           (p1 (car paths)) (p2 (cadr paths))
           (in1 (string= p1 "-")) (in2 (string= p2 "-")))
      ;; fixup_paths on the names as given: a file against a directory
      ;; names the file there; standard input cannot stand against one.
      (let ((d1 (and (not in1) (file-directory-p (funcall locate p1))))
            (d2 (and (not in2) (file-directory-p (funcall locate p2)))))
        (when (or (and in1 d2) (and in2 d1))
          (ngit--die "fatal: cannot compare stdin to a directory"))
        (cond ((and d1 (not d2))
               (setq p1 (ngit-diff-no-index--join p1 (file-name-nondirectory (directory-file-name p2)))))
              ((and d2 (not d1))
               (setq p2 (ngit-diff-no-index--join p2 (file-name-nondirectory (directory-file-name p1)))))))
      ;; get_mode: /dev/null is an absent side.
      (when in1 (puthash stdin 'stdin ngit-diff-no-index--special) (setq p1 stdin))
      (when in2 (puthash stdin 'stdin ngit-diff-no-index--special) (setq p2 stdin))
      (when (equal p1 "/dev/null") (setq p1 nil))
      (when (equal p2 "/dev/null") (setq p2 nil))
      (catch 'ngit-diff-no-index--failed
        (let* ((blobs (make-hash-table :test 'equal))
               (ngit-diff-no-index--eol-warnings nil)
               (stats (seq-some (lambda (f) (memq f '(stat shortstat numstat dirstat))) formats))
               (pickaxe-reloads (and (memq (car ngit-diff--pickaxe) '(?S ?G))
                                     (not ngit-diff--pickaxe-all)
                                     (or stats (memq 'patch formats))))
               (ngit-convert-warning-observer
                (and (not quiet) (or pickaxe-reloads (and stats (memq 'patch formats)))
                     (lambda (path message)
                       (push (cons path message) ngit-diff-no-index--eol-warnings))))
               (pairs (and (or p1 p2) (ngit-diff-no-index--walk p1 p2 locate fail reverse-diff)))
               (converted nil)
               (changes (let ((ngit-convert-extra-observer (lambda (path) (push path converted))))
                          (ngit-diff-no-index--changes repo prefix pairs locate blobs))))
          (let ((ngit--spec-data-table blobs))
            (if break-scores
                (progn
                  (require 'ngit-rewrite)
                  (setq changes
                        (ngit-diffcore-apply
                         repo changes (or renames copies-harder) minimum
                         (and (or renames copies-harder)
                              (if copies-harder (max 2 (or copies 0)) copies))
                         nil break-scores)))
              (when (or renames copies-harder)
                (setq changes
                      (ngit-diffcore-rename
                       repo changes nil minimum
                       (and (or renames copies-harder)
                            (if copies-harder (max 2 (or copies 0)) copies))
                       (unless (or renames copies-harder) 'no-renames)))))
          (when ngit-diff--check
            (require 'ngit-diff-check)
            (dolist (c changes)
              (let ((old (or (and (aref c 3) (gethash (aref c 3) blobs)) ""))
                    (new (or (and (aref c 5) (gethash (aref c 5) blobs)) "")))
                (setq ngit-diff--check-lines
                      (nconc ngit-diff--check-lines
                             (unless (ngit-diff-no-index--binary-p repo prefix (aref c 0) new)
                               (ngit-diff-check--scan repo (aref c 0) old new
                                                     (aref c 0))))))))
          (when ngit-diff--filter
            (require 'ngit-diff-format)
            (setq changes (ngit-diff--filter-changes changes ngit-diff--filter)))
          (when ngit-diff--pickaxe
            (require 'ngit-diff-format)
            (setq changes (ngit-diff--pickaxe-filter
                           repo changes ngit-diff--pickaxe ngit-diff--pickaxe-regex
                           ngit-diff--pickaxe-all blobs)))
          (when (or ngit-diff--rotate-to ngit-diff--skip-to)
            (require 'ngit-diff-format)
            (setq changes (ngit-diff--rotate-changes
                           changes (or ngit-diff--rotate-to ngit-diff--skip-to)
                           (and ngit-diff--skip-to t))))
          (when (and ngit-diff--check ngit-diff--check-lines (not quiet))
            (dolist (line ngit-diff--check-lines)
              (if (string-suffix-p "\n" line) (ngit--emit line)
                (ngit--emit line "\n"))))
          (when ngit-rename-limit-warning
            (ngit-native-write-stderr
             (format "warning: exhaustive rename detection was skipped due to too many files.\nwarning: you may want to set your diff.renameLimit variable to at least %d and retry the command.\n"
                     ngit-rename-limit-warning)))
          (when (and converted (not ngit-diff--check) (or quiet stats (memq 'patch formats)))
            (let ((ngit-convert-warning-observer nil))
              (ngit-diff-no-index--reload-converted repo prefix changes locate blobs converted)))
          (when (and ngit-diff--difftool (not quiet) ngit-diff--ext-diff
                     (memq 'patch formats) (not ngit-diff--check)
                     (not (or (memq 'name-only formats) (memq 'name-status formats))))
            (let ((tool ngit-diff--difftool))
              (throw 'ngit-difftool-stop
                     (ngit-difftool--no-index repo changes prefix blobs
                                             (nth 0 tool) (nth 1 tool)
                                             (nth 2 tool) (nth 5 tool)))))
          (unless (or quiet ngit-diff--check)
            (when (and pickaxe-reloads ngit-diff-no-index--eol-warnings)
              (ngit-diff-no-index--repeat-eol-warnings prefix changes))
            (ngit-diff-no-index--emit
             repo changes formats ctx blobs prefix
             (and (memq 'raw formats) (or renames copies-harder)
                  (or (seq-some (lambda (c) (memq (aref c 1) '(?R ?C))) changes)
                      (and (seq-some (lambda (c) (= (aref c 1) ?A)) changes)
                           (or (seq-some (lambda (c) (= (aref c 1) ?D)) changes)
                               (and (or copies copies-harder)
                                    (seq-some (lambda (c) (= (aref c 1) ?M)) changes))))))
             reverse-diff (or copies copies-harder)))
          (if (or (not changes)
                  ;; diff_from_contents: helpers can find no difference.
                  (and (ngit-diff--helpers-p repo) (not ngit-diff--check)
                       (or quiet (memq 'patch formats))
                       (progn
                         (when quiet
                           (let ((ngit--out nil))
                             (ngit-diff-no-index--emit repo changes '(patch) ctx blobs prefix)))
                         (not ngit-diff-no-index--shown))))
              0
            (if (and ngit-diff--check ngit-diff--check-lines (not quiet)) 3
            (if (not ngit-xdiff--whitespace-options) 1
              (if (and (memq 'ignore-blank-lines ngit-xdiff--whitespace-options)
                       (null (delq 'ignore-blank-lines
                                   (copy-sequence ngit-xdiff--whitespace-options)))
                       (not exit-code-requested) (not quiet))
                  1
              (cond (quiet
                     (if (ngit-diff-no-index--whitespace-visible-changes-p
                          repo changes blobs prefix ctx)
                         1 0))
                    ((or (memq 'name-only formats) (memq 'name-status formats)) 1)
                    ((or (memq 'stat formats) (memq 'shortstat formats)
                         (memq 'numstat formats) (memq 'dirstat formats))
                     (if (ngit-diff-no-index--whitespace-visible-changes-p
                          repo changes blobs prefix ctx)
                         1 0))
                    ((memq 'raw formats) 1)
                    ((or (memq 'patch formats) (memq 'none formats))
                     (if (ngit-diff-no-index--whitespace-visible-changes-p
                          repo changes blobs prefix ctx)
                         1 0))
                    (t 0))))))))))))

(defun ngit-diff-no-index--clean-data (repo prefix side locate)
  (let* ((name (car side))
         (mode (cdr side))
         (data (ngit-diff-no-index--data name (funcall locate name) mode)))
    (if (and repo (= (logand mode #o170000) #o100000)
             (not (ngit-diff-no-index--special-p name)))
        (ngit-convert-to-git repo (ngit-diff-no-index--path-bytes
                                   (ngit-diff-no-index--path prefix name))
                             data 'diff)
      data)))

(defun ngit-diff-no-index--changes (repo prefix pairs locate blobs)
  "Change vectors for PAIRS, identical pairs dropped; BLOBS maps each
side's object name to its content.
[PATH STATUS OLD-MODE OLD-BIN NEW-MODE NEW-BIN nil NEW-DATA OLD-PATH]:
PATH is the second name, or the first when it is absent, and OLD-PATH
the first name, or nil when it is absent."
  (let (out)
    (dolist (p pairs)
      (let* ((one (car p)) (two (cdr p))
             (m1 (if one (cdr one) 0)) (m2 (if two (cdr two) 0))
             (d1 (and one (ngit-diff-no-index--clean-data repo prefix one locate)))
             (d2 (and two (ngit-diff-no-index--clean-data repo prefix two locate)))
             (b1 (and one (ngit-hash-blob d1)))
             (b2 (and two (ngit-hash-blob d2))))
        (when b1 (puthash b1 d1 blobs))
        (when b2 (puthash b2 d2 blobs))
        (unless (and one two (equal b1 b2) (= m1 m2))
          (push (vector (car (or two one))
                        (cond ((null one) ?A) ((null two) ?D)
                              ((/= (logand m1 #o170000) (logand m2 #o170000)) ?T)
                              (t ?M))
                        m1 b1 m2 b2 nil d2 (and one (car one)))
                out))))
    (nreverse out)))

(defun ngit-diff-no-index--reload-converted (repo prefix changes locate blobs converted)
  "Populate converted file sides again for content output."
  (dolist (change changes)
    (let ((sides (ngit-diff-no-index--sides change)))
      (dotimes (side 2)
        (let* ((name (nth side sides))
               (mode-slot (+ 2 (* side 2))))
          (when (and name (member (ngit-diff-no-index--path-bytes
                                   (ngit-diff-no-index--path prefix name)) converted))
            (let* ((data (ngit-diff-no-index--clean-data
                          repo prefix (cons name (aref change mode-slot)) locate))
                   (bin (ngit-hash-blob data)))
              (aset change (1+ mode-slot) bin)
              (when (= side 1) (aset change 7 data))
              (puthash bin data blobs))))))))

(defun ngit-diff-no-index--sides (c)
  "(ONE TWO) display names of change C, nil for an absent side."
  (list (aref c 8) (and (/= (aref c 1) ?D) (aref c 0))))

(defun ngit-diff-no-index--binary-p (repo prefix name data)
  "Whether DATA of NAME diffs as binary; attributes apply in REPO."
  (if repo
      (ngit--binary-p repo (ngit-diff-no-index--path prefix name) data)
    (let ((nul (string-search "\0" data))) (and nul (< nul 8000) t))))

(defun ngit-diff-no-index--attr (repo prefix name mode)
  "The diff attribute of NAME, a regular file of MODE; attributes apply
inside a repository, as in `ngit-diff-no-index--binary-p'."
  (if (and repo name (ngit--regular-mode-p mode))
      (ngit--diff-attr repo (ngit-diff-no-index--path prefix name))
    'unspecified))

(defun ngit-diff-no-index--file (prefix name)
  "The file a helper reads for NAME, or nil for standard input."
  (and (not (ngit-diff-no-index--special-p name))
       (ngit-diff-no-index--path prefix name)))

(defun ngit-diff-no-index--conversion (repo prefix name mode)
  "The text conversion of NAME with MODE, or nil."
  (and repo (ngit-diff--conversion repo (ngit-diff-no-index--path prefix name) mode)))

(defun ngit-diff-no-index--external (repo prefix c)
  "The external diff that shows change C, or nil.
The driver is the old file's, so a lone new file has none."
  (ngit-diff--external
   repo (and repo (aref c 8) (ngit-diff-no-index--path prefix (aref c 8)))))

(defun ngit-diff-no-index--run-external (repo prefix external c d1 d2)
  "Show change C, with contents D1 and D2, through EXTERNAL."
  (let* ((one (aref c 8)) (two (and (/= (aref c 1) ?D) (aref c 0)))
         (side (lambda (name mode bin data)
                 (and name (list (ngit-diff-no-index--path prefix name) mode bin data
                                 (ngit-diff-no-index--file prefix name))))))
    (when (ngit-diff-helper-run-external
           repo external (or one "/dev/null")
           (and (not (equal one two)) (or two "/dev/null"))
           (list (or (funcall side one (aref c 2) (aref c 3) d1) (list "" 0 nil nil nil))
                 (or (funcall side two (aref c 4) (aref c 5) d2) (list "" 0 nil nil nil)))
           (concat
            (if (memq (aref c 1) '(?R ?C))
                (let ((verb (if (= (aref c 1) ?C) "copy" "rename")))
                  (format "similarity index %d%%\n%s from %s\n%s to %s\n"
                          (ngit-similarity-percent c) verb (ngit-diff-no-index--quote-path one)
                          verb (ngit-diff-no-index--quote-path two)))
              "")
            (if (equal (aref c 3) (aref c 5)) ""
              (concat "index " (ngit--abbrev-bin repo (aref c 3) ngit-diff--full-index) ".."
                      (ngit--abbrev-bin repo (aref c 5) ngit-diff--full-index)
                      (if (= (aref c 2) (aref c 4)) (concat " " (ngit--octal6 (aref c 2))) "")
                      "\n"))))
      (setq ngit-diff-no-index--shown t))))

(defun ngit-diff-no-index--part (repo prefix one two m1 m2 b1 b2 d1 d2 score ctx &optional reverse)
  "Emit the patch of one file pair; ONE or TWO is nil when absent."
  (let* ((attr-a (ngit-diff-no-index--attr repo prefix one m1))
         (attr-b (ngit-diff-no-index--attr repo prefix two m2))
         (ngit-diff--attr-memo
          (append (and one (list (cons (ngit-diff-no-index--path prefix one) attr-a)))
                  (and two (list (cons (ngit-diff-no-index--path prefix two) attr-b)))))
         (ngit-diff--driver-attrs (list attr-a attr-b))
         (a-path (ngit-diff-no-index--strip-slash (or one two)))
         (b-path (ngit-diff-no-index--strip-slash (or two one)))
         (a-name (ngit-diff-no-index--quote-path
                  (if (or ngit-diff-format--src-prefix ngit-diff-format--dst-prefix)
                      (ngit-diff-format--patch-path (if reverse 'dst 'src) a-path)
                    (concat (if reverse "b/" "a/") a-path))))
         (b-name (ngit-diff-no-index--quote-path
                  (if (or ngit-diff-format--src-prefix ngit-diff-format--dst-prefix)
                      (ngit-diff-format--patch-path (if reverse 'src 'dst) b-path)
                    (concat (if reverse "a/" "b/") b-path))))
         (lbl-a (if one a-name "/dev/null"))
         (lbl-b (if two b-name "/dev/null"))
         (raw-old (or d1 "")) (raw-new (or d2 ""))
         (conversion-a (and one (ngit-diff-no-index--conversion repo prefix one m1)))
         (conversion-b (and two (ngit-diff-no-index--conversion repo prefix two m2)))
         (old (if conversion-a
                  (ngit-diff-helper-convert repo conversion-a (ngit-diff-no-index--path prefix one) m1 raw-old b1
                                            (ngit-diff-no-index--file prefix one))
                raw-old))
         (new (if conversion-b
                  (ngit-diff-helper-convert repo conversion-b (ngit-diff-no-index--path prefix two) m2 raw-new b2
                                            (ngit-diff-no-index--file prefix two))
                raw-new))
         (binary (and (not ngit-diff--force-text)
                      (or (and one (not conversion-a)
                               (ngit-diff-no-index--binary-p repo prefix one old))
                          (and two (not conversion-b)
                               (ngit-diff-no-index--binary-p repo prefix two new)))))
         (ngit-xdiff-find-func
          (and repo (not binary)
               (not (and ngit-diff--irreversible-delete one (null two)))
               (ngit--pair-find-func repo)))
         (hunks (and (not binary)
                     (not (and ngit-diff--irreversible-delete one (null two)))
                     (if (or ngit-diff--function-context (> ngit-diff--inter-hunk-context 0))
                         (progn
                           (require 'ngit-diff-context)
                           (ngit-xdiff--emit-with-context
                            old new ctx ngit-diff--inter-hunk-context ngit-diff--function-context))
                       (ngit-xdiff-unified old new ctx))))
         (ngit-diff--pair-word-regex
          (and ngit-diff--word-diff-mode repo (not binary) (not ngit-diff--word-diff-regex)
               (ngit--pair-word-regex repo)))
         (hunks (if (and hunks ngit-diff--word-diff-mode)
                    (progn (require 'ngit-diff-options) (ngit-diff--render-hunks hunks))
                  hunks))
         (whitespace-empty
          (and (or ngit-xdiff--whitespace-options ngit-xdiff-ignore-regexes
                   conversion-a conversion-b)
               one two (= m1 m2)
               (not score) (not binary) (string= hunks "")))
         (full-index (or ngit-diff--full-index
                         (and binary ngit-diff--binary-patch-function))))
    (unless whitespace-empty
      (setq ngit-diff-no-index--shown t)
      (ngit--emit "diff --git " a-name " " b-name "\n")
      (cond ((null one) (ngit--emit "new file mode " (ngit--octal6 m2) "\n"))
            ((null two) (ngit--emit "deleted file mode " (ngit--octal6 m1) "\n"))
            ((/= m1 m2) (ngit--emit "old mode " (ngit--octal6 m1) "\nnew mode " (ngit--octal6 m2) "\n")))
      (when score
        (cond
         ((and (consp score) (eq (car score) 'rewrite))
          (ngit--emit "dissimilarity index "
                      (number-to-string (/ (* (cdr score) 100) ngit-max-score)) "%\n"))
         ((and (consp score) (eq (car score) 'copy))
          (ngit--emit "similarity index " (number-to-string (cdr score))
                      "%\ncopy from " (ngit-diff-no-index--quote-path one)
                      "\ncopy to " (ngit-diff-no-index--quote-path two) "\n"))
         (t
          (ngit--emit "similarity index " (number-to-string score)
                      "%\nrename from " (ngit-diff-no-index--quote-path one)
                      "\nrename to " (ngit-diff-no-index--quote-path two) "\n"))))
      (unless (equal b1 b2)
        ;; Standard input has no object name.
        (ngit--emit "index " (ngit--abbrev-bin
                              repo (unless (ngit-diff-no-index--special-p one) b1) full-index)
                    ".." (ngit--abbrev-bin
                          repo (unless (ngit-diff-no-index--special-p two) b2) full-index)
                    (if (= m1 m2) (concat " " (ngit--octal6 m1)) "") "\n"))
      (cond (binary
             (unless (or (equal b1 b2)
                         (and ngit-diff--irreversible-delete one (null two)))
               (if ngit-diff--binary-patch-function
                   (funcall ngit-diff--binary-patch-function old new)
                 (ngit--emit "Binary files " lbl-a " and " lbl-b " differ\n"))))
            (t
             (when (and hunks (not (string= hunks "")))
               (ngit--emit "--- " lbl-a (if (and one (string-search " " a-name)) "\t" "")
                           "\n+++ " lbl-b (if (and two (string-search " " b-name)) "\t" "")
                           "\n"
                           (if ngit-diff--mark-blank-eof
                               (ngit-diff--blank-eof-mark
                                old new repo (ngit-diff-no-index--path prefix (or two one)))
                             "")
                           (if (or ngit-diff-format--indicator-new
                                       ngit-diff-format--indicator-old
                                       ngit-diff-format--indicator-context)
                                   (ngit-diff-format--indicators hunks) hunks))))))))

(defun ngit-diff-no-index--whitespace-visible-change-p (repo c blobs prefix context)
  "Whether no-index change C has patch-visible content under whitespace flags."
  (let* ((status (aref c 1))
         (old-name (aref c 8)) (new-name (aref c 0))
         (old (or (and (aref c 3) (gethash (aref c 3) blobs)) ""))
         (new (or (aref c 7) "")))
    (or (not (and (= status ?M) (= (aref c 2) (aref c 4))))
        (and old-name (ngit-diff-no-index--binary-p repo prefix old-name old))
        (and (/= status ?D) (ngit-diff-no-index--binary-p repo prefix new-name new))
        (not (string= (ngit-xdiff-unified old new context) "")))))

(defun ngit-diff-no-index--whitespace-visible-changes-p (repo changes blobs prefix context)
  "Whether no-index CHANGES contain patch-visible changes under whitespace flags."
  (seq-some (lambda (c)
              (ngit-diff-no-index--whitespace-visible-change-p repo c blobs prefix context))
            changes))

(defun ngit-diff-no-index--repeat-eol-warnings (prefix changes)
  (dolist (change changes)
    (dolist (name (ngit-diff-no-index--sides change))
      (when name
        (let ((warning (assoc (ngit-diff-no-index--path-bytes
                               (ngit-diff-no-index--path prefix name))
                              ngit-diff-no-index--eol-warnings)))
          (when warning (ngit-native-write-stderr (cdr warning))))))))

(defun ngit-diff-no-index--emit (repo changes formats ctx blobs prefix &optional hash-candidates reverse copy-candidates)
  "Emit CHANGES in FORMATS as diff_flush does."
  (let* ((out (cond ((memq 'name-status formats) 'name-status)
                    ((memq 'name-only formats) 'name-only)
                    ((memq 'patch formats) 'patch)
                    ((memq 'raw formats) 'raw)))
         (formats (if (memq out '(name-only name-status)) (list out) formats))
         (summary-output nil)
         (visible-changes
          (if ngit-xdiff--whitespace-options
              (seq-filter
               (lambda (c)
                 (ngit-diff-no-index--whitespace-visible-change-p repo c blobs prefix ctx))
               changes)
            changes))
         (data (lambda (bin) (if bin (gethash bin blobs) ""))))
    ;; noindex_filespec has no repository object names, so diff_flush_raw
    ;; prints zero IDs while retaining the file modes and selected names.
    (when (memq 'raw formats)
      (dolist (c changes)
        (let* ((status (aref c 1))
               (one (aref c 8)) (two (aref c 0))
               (path (cond ((= status ?A) two) (one one) (t two)))
               (old-bin (and hash-candidates
                             (or (memq status '(?D ?R ?C))
                                 (and copy-candidates (= status ?M)))
                             (aref c 3)))
               (new-bin (and hash-candidates (memq status '(?A ?R ?C)) (aref c 5)))
               (old-id (ngit--abbrev-bin repo old-bin ngit-diff--raw-no-abbrev))
               (new-id (ngit--abbrev-bin repo new-bin ngit-diff--raw-no-abbrev)))
          (ngit--emit
           (format ":%06o %06o %s %s %s"
                   (aref c 2) (aref c 4) old-id new-id
                   (if (memq status '(?R ?C))
                       (format "%c%03d" status (ngit-similarity-percent c))
                     (string status)))
           (if ngit-diff--zero "\0" "\t")
           (if (and (memq status '(?R ?C)) one)
               (concat (if ngit-diff--zero (ngit-diff-no-index--path-bytes one) (ngit-diff-no-index--quote-path one))
                       (if ngit-diff--zero "\0" "\t")
                       (if ngit-diff--zero (ngit-diff-no-index--path-bytes two) (ngit-diff-no-index--quote-path two)))
             (if ngit-diff--zero (ngit-diff-no-index--path-bytes path) (ngit-diff-no-index--quote-path path)))
           (if ngit-diff--zero "\0" "\n")))))
    (when (seq-some (lambda (f) (memq f '(stat shortstat numstat dirstat))) formats)
      (let (entries)
        (dolist (c visible-changes)
          (let* ((sides (ngit-diff-no-index--sides c))
                 (one (or (car sides) "/dev/null")) (two (or (cadr sides) "/dev/null"))
                 (status (aref c 1))
                 (old (funcall data (aref c 3))) (new (funcall data (aref c 5)))
                 (binary (or (and (car sides) (ngit-diff-no-index--binary-p repo prefix one old))
                             (and (cadr sides) (ngit-diff-no-index--binary-p repo prefix two new))))
                 (display (vector (ngit-diff-no-index--path-bytes two)
                                  (cond ((= status ?C) ?C)
                                        ((string= one two) ?M) (t ?R))
                                  0 nil 0 nil nil nil
                                  (ngit-diff-no-index--path-bytes one))))
            (push (if binary
                      (vector display (length new) (length old) t)
                    (let ((n (ngit--count-changed-lines old new ctx)))
                      (vector display (car n) (cdr n) nil)))
                  entries)))
        (setq entries (nreverse entries))
        (when (memq 'numstat formats)
          (dolist (e entries)
            (ngit--emit (if (aref e 3) "-\t-\t" (format "%d\t%d\t" (aref e 1) (aref e 2)))
                        (if ngit-diff--zero
                            (let ((old-name (aref (aref e 0) 8))
                                  (new-name (aref (aref e 0) 0)))
                              (if (equal old-name new-name)
                                  (ngit-diff-no-index--path-bytes new-name)
                                (concat "\0" (ngit-diff-no-index--path-bytes old-name) "\0"
                                        (ngit-diff-no-index--path-bytes new-name))))
                          (ngit--stat-print-name (aref e 0)))
                        (if ngit-diff--zero "\0" "\n"))))
        (when (memq 'stat formats) (ngit-diff--emit-stat entries))
        (when (and (memq 'shortstat formats) entries)
          (let ((adds 0) (dels 0))
            (dolist (e entries)
              (unless (aref e 3) (setq adds (+ adds (aref e 1)) dels (+ dels (aref e 2)))))
            (ngit--emit (ngit-diff--stat-summary entries adds dels))))
        (when (memq 'dirstat formats)
          ;; diff.c:show_dirstat names a pair by its second path, which
          ;; no-index sets to /dev/null for a deleted file.
          (let ((ngit-diff-stat--no-oid t))
           (ngit-diff--emit-dirstat
           repo (mapcar (lambda (c)
                          (if (/= (aref c 1) ?D) c
                            (let ((copy (copy-sequence c)))
                              (aset copy 0 "/dev/null")
                              copy)))
                        visible-changes))))))
    (when (memq 'summary formats)
      (require 'ngit-log)
      (let ((summary (seq-filter (lambda (c)
                                   (or (memq (aref c 1) '(?A ?D ?R ?C))
                                       (/= (aref c 2) (aref c 4))))
                                   visible-changes)))
        (when summary
          (setq summary-output t)
          (ngit--emit-summary
           (mapcar (lambda (c)
                     (let ((display (copy-sequence c)))
                       (aset display 0 (ngit-diff-no-index--summary-path prefix (aref c 0)))
                       (when (aref c 8)
                         (aset display 8 (ngit-diff-no-index--summary-path prefix (aref c 8))))
                       display))
                   summary)))))
    (setq ngit-diff--queue-total (length changes))
    ;; diff_flush: raw, stat, shortstat, numstat, dirstat by lines and
    ;; a non-empty summary count toward the separator; plain dirstat does not.
    (when (and changes (eq out 'patch)
               (or (memq 'raw formats)
                   (and (seq-some (lambda (f) (memq f '(stat shortstat numstat dirstat))) formats)
                        (ngit-diff-stat--counts-separator-p repo formats))
                   summary-output))
      (ngit--emit (if ngit-diff--zero "\0" "\n")))
    (when (and ngit-diff-no-index--eol-warnings (eq out 'patch)
               (seq-some (lambda (f) (memq f '(stat shortstat numstat dirstat))) formats))
      (ngit-diff-no-index--repeat-eol-warnings prefix changes))
    (dolist (c (if (memq out '(name-only name-status)) changes visible-changes))
      (let* ((sides (ngit-diff-no-index--sides c))
             (one (car sides)) (two (cadr sides)) (status (aref c 1)))
        (pcase out
          ('name-only (ngit--emit (if two (if ngit-diff--zero (ngit-diff-no-index--path-bytes two) (ngit-diff-no-index--quote-path two)) "/dev/null") (if ngit-diff--zero "\0" "\n")))
          ('name-status
           (ngit--emit (if (memq status '(?R ?C))
                           (format "%c%03d" status (ngit-similarity-percent c))
                         (string status))
                       (if ngit-diff--zero "\0" "\t")
                       (if ngit-diff--zero (ngit-diff-no-index--path-bytes (if (= status ?A) two one)) (ngit-diff-no-index--quote-path (if (= status ?A) two one)))
                       (if (memq status '(?R ?C)) (concat (if ngit-diff--zero "\0" "\t") (if ngit-diff--zero (ngit-diff-no-index--path-bytes two) (ngit-diff-no-index--quote-path two))) "")
                       (if ngit-diff--zero "\0" "\n")))
          ('raw nil)
          ('patch
           (let ((d1 (funcall data (aref c 3))) (d2 (funcall data (aref c 5)))
                 (external (ngit-diff-no-index--external repo prefix c)))
             (cond
              (external
               (ngit-diff-no-index--run-external repo prefix external c d1 d2))
              ((= status ?T)
                   (ngit-diff-no-index--part repo prefix one nil (aref c 2) 0 (aref c 3) nil d1 nil nil ctx reverse)
                   (ngit-diff-no-index--part repo prefix nil two 0 (aref c 4) nil (aref c 5) nil d2 nil ctx reverse))
              (t
               (ngit-diff-no-index--part
                repo prefix one two (aref c 2) (aref c 4) (aref c 3) (aref c 5)
                (and one d1) (and two d2)
                (cond ((= status ?R) (ngit-similarity-percent c))
                      ((= status ?C) (cons 'copy (ngit-similarity-percent c)))
                      ((and (= status ?M) (> (length c) 9) (aref c 9))
                       (cons 'rewrite (aref c 9))))
                ctx reverse))))))))))

(provide 'ngit-diff-no-index)

;;; ngit-diff-no-index.el ends here
