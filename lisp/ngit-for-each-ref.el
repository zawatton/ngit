;;; ngit-for-each-ref.el --- native for-each-ref command -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-branch)
(defvar ngit--ahead-behind-cache)

(defconst ngit-for-each-ref--default-format
  "%(objectname) %(objecttype)\t%(refname)"
  "Git's default format for `cmd_for_each_ref'.")

(defun ngit-for-each-ref--add-selector (repo name value selectors)
  "Resolve VALUE and append it under NAME in SELECTORS."
  (let ((hex (ngit--ref-filter-selector repo (if (eq name :points) :points-at name) value)))
    (plist-put selectors name (append (plist-get selectors name) (list hex)))))


(defun ngit-for-each-ref--sort-spec (spec)
  "Parse sort SPEC into [REVERSE VERSION KEY]."
  (let* ((reverse (string-prefix-p "-" spec))
         (raw-key (if reverse (substring spec 1) spec))
         (version (or (string-prefix-p "version:" raw-key)
                      (string-prefix-p "v:" raw-key))))
    (vector reverse version
            (if version
                (substring raw-key (if (string-prefix-p "version:" raw-key) 8 2))
              raw-key))))

(defun ngit-for-each-ref--sort-value (repo row spec ignore-case)
  "The comparison value of ROW for parsed sort SPEC."
  (let* ((version (aref spec 1)) (key (aref spec 2))
         (value (cond
                 (version (ngit--ref-atom repo (car row) (cadr row) key))
                 ((ngit--ref-date-value repo (cadr row) key))
                 ((string-suffix-p "date" key)
                  (string-to-number
                   (ngit--ref-atom repo (car row) (cadr row) (concat key ":unix"))))
                 ((member key '("objectsize" "numparent"))
                  (string-to-number (ngit--ref-atom repo (car row) (cadr row) key)))
                 (t (ngit--ref-atom repo (car row) (cadr row) key)))))
    (cond ((numberp value) value)
          (version (require 'ngit-tag)
                   (cons value (ngit--tag-version-key value)))
          (ignore-case (cons value (ngit--wm-ascii-fold value)))
          (t value))))

(defun ngit-for-each-ref--sort (repo rows keys &optional ignore-case)
  "Sort ROWS by Git's `ref_sorting_compare' key order.
When IGNORE-CASE is non-nil, compare string values without case.
Each row's value for a key is computed once, when first compared."
  (let* ((specs (mapcar #'ngit-for-each-ref--sort-spec (reverse keys)))
         (count (length specs))
         ;; [ROW FOLDED-NAME VALUE...]
         (decorated
          (mapcar (lambda (row)
                    (let ((v (make-vector (+ 2 count) nil)))
                      (aset v 0 row)
                      (when ignore-case (aset v 1 (ngit--wm-ascii-fold (car row))))
                      v))
                  rows)))
    (setq decorated
          (sort decorated
                (lambda (a b)
                  (let ((rest specs) (slot 2) (decided nil) (result nil))
                    (while (and rest (not decided))
                      (let* ((spec (car rest))
                             (av (or (aref a slot)
                                     (aset a slot (ngit-for-each-ref--sort-value
                                                   repo (aref a 0) spec ignore-case))))
                             (bv (or (aref b slot)
                                     (aset b slot (ngit-for-each-ref--sort-value
                                                   repo (aref b 0) spec ignore-case))))
                             (cmp
                              (cond
                               ((numberp av) (cond ((= av bv) 0) ((< av bv) -1) (t 1)))
                               ((aref spec 1)
                                (if (equal (car av) (car bv)) 0
                                  (ngit--tag-version-cmp-repo repo (cdr av) (cdr bv))))
                               (ignore-case
                                (if (equal (car av) (car bv)) 0
                                  (cond ((string< (cdr av) (cdr bv)) -1)
                                        ((string> (cdr av) (cdr bv)) 1)
                                        (t 0))))
                               (t (cond ((equal av bv) 0) ((string< av bv) -1)
                                        ((string> av bv) 1) (t 0))))))
                        (unless (= cmp 0)
                          (setq decided t
                                result (if (aref spec 0) (> cmp 0) (< cmp 0)))))
                      (setq rest (cdr rest) slot (1+ slot)))
                    (if decided result
                      (if ignore-case (string< (aref a 1) (aref b 1))
                        (string< (car (aref a 0)) (car (aref b 0)))))))))
    (mapcar (lambda (v) (aref v 0)) decorated)))

(defun ngit-for-each-ref--match-p (ref patterns &optional ignore-case)
  "Return non-nil if REF matches a `wildmatch' pattern in PATTERNS.
When IGNORE-CASE is non-nil, match names without case."
  (or (null patterns)
      (seq-some (lambda (pattern)
                  (let* ((pattern (encode-coding-string pattern 'utf-8-unix t))
                         (ref (encode-coding-string ref 'utf-8-unix t))
                         (folded-pattern (if ignore-case (ngit--wm-ascii-fold pattern) pattern))
                         (folded-ref (if ignore-case (ngit--wm-ascii-fold ref) ref)))
                    (or (ngit-wildmatch pattern ref t ignore-case)
                        (string-prefix-p (concat (string-remove-suffix "/" folded-pattern) "/") folded-ref))))
                patterns)))

(defun ngit-for-each-ref--validate-sort (spec)
  "Validate sort key SPEC as Git's `parse_ref_filter_atom' does."
  (let* ((key (string-remove-prefix "-" spec))
         (key (if (string-prefix-p "version:" key) (substring key 8)
                (if (string-prefix-p "v:" key) (substring key 2) key))))
    (ngit--ref-format-validate (format "%%(%s)" key) t)))

(defun ngit-for-each-ref--format-color (spec)
  "Parse Git color atom SPEC and return its ANSI SGR prefix.
This follows `color_parse_mem' for named colors, attributes, and RGB values."
  (unless (and (stringp spec) (not (string-empty-p spec)))
    (ngit--die "fatal: expected format: %%(color:<color>)"))
  (let ((words (split-string spec "[ \t]+" t)) (attributes nil)
        (colors nil) (background nil))
    (dolist (word words)
      (let* ((lower (downcase word))
             (attribute-name (if (string-prefix-p "no-" lower)
                                 (concat "no" (substring lower 3)) lower))
             (attribute (assoc attribute-name
                               '(("bold" . "1") ("nobold" . "22")
                                 ("dim" . "2") ("italic" . "3") ("ul" . "4")
                                 ("blink" . "5") ("reverse" . "7") ("strike" . "9")
                                 ("nodim" . "22")
                                 ("noitalic" . "23") ("noul" . "24")
                                 ("noblink" . "25") ("noreverse" . "27")
                                 ("nostrike" . "29"))))
             (basic (assoc lower
                           '(("black" . 0) ("red" . 1) ("green" . 2) ("yellow" . 3)
                             ("blue" . 4) ("magenta" . 5) ("cyan" . 6) ("white" . 7))))
             (bright (and (string-prefix-p "bright" lower)
                          (assoc (substring lower 6)
                                 '(("black" . 0) ("red" . 1) ("green" . 2) ("yellow" . 3)
                                   ("blue" . 4) ("magenta" . 5) ("cyan" . 6) ("white" . 7)))))
             (palette (and (string-match-p "\\`[0-9]+\\'" word)
                           (string-to-number word)))
             (hex (and (string-match "\\`#\\([[:xdigit:]]\\{3\\}\\|[[:xdigit:]]\\{6\\}\\)\\'" word)
                       (match-string 1 word))))
        (cond
         (attribute (push (cdr attribute) attributes))
         ((member lower '("normal" "-1"))
          (when (>= (length colors) 2)
            (ngit--die "error: invalid color value: %s\nfatal: unrecognized color: %%(color:%s)" spec spec))
          (push nil colors)
          (setq background t))
         ((equal lower "reset") (push "" attributes))
         ((member lower '("default"))
          (when (>= (length colors) 2)
            (ngit--die "error: invalid color value: %s\nfatal: unrecognized color: %%(color:%s)" spec spec))
          (push (if background "49" "39") colors)
          (setq background t))
         ((or basic bright)
          (when (>= (length colors) 2)
            (ngit--die "error: invalid color value: %s\nfatal: unrecognized color: %%(color:%s)" spec spec))
          (push (number-to-string (+ (if background (if bright 100 40) (if bright 90 30))
                                     (cdr (or bright basic)))) colors)
          (setq background t))
         ((and palette (<= palette 255))
          (when (>= (length colors) 2)
            (ngit--die "error: invalid color value: %s\nfatal: unrecognized color: %%(color:%s)" spec spec))
          (push (cond ((< palette 8)
                       (number-to-string (+ (if background 40 30) palette)))
                      ((< palette 16)
                       (number-to-string (+ (if background 100 90) (- palette 8))))
                      (t (concat (if background "48;5;" "38;5;") (number-to-string palette))))
                colors)
          (setq background t))
         (hex
          (when (>= (length colors) 2)
            (ngit--die "error: invalid color value: %s\nfatal: unrecognized color: %%(color:%s)" spec spec))
          (let* ((hex (if (= (length hex) 3)
                          (mapconcat (lambda (ch) (make-string 2 ch)) (string-to-list hex) "") hex))
                 (code (mapconcat (lambda (pair) (number-to-string (string-to-number pair 16)))
                                  (list (substring hex 0 2) (substring hex 2 4) (substring hex 4 6)) ";")))
            (push (concat (if background "48;2;" "38;2;") code) colors))
          (setq background t))
         (t
          (ngit--die "error: invalid color value: %s\nfatal: unrecognized color: %%(color:%s)" spec spec)))))
    (let* ((attributes (sort (delete-dups attributes)
                             (lambda (a b) (< (string-to-number a) (string-to-number b)))))
           (codes (append attributes (delq nil (nreverse colors)))))
      (cond ((equal (downcase spec) "reset") "\e[m")
            ((null codes) "")
            (t (concat "\e[" (mapconcat #'identity codes ";") "m"))))))

(defun ngit-for-each-ref--root-refs (repo)
  "Return valid root refs named by Git's `refs_for_each_include_root_refs'."
  (let* ((gitdir (ngit-repo-gitdir repo))
         (names (let ((case-fold-search nil))
                  (append '("HEAD" "AUTO_MERGE" "BISECT_EXPECTED_REV"
                            "NOTES_MERGE_PARTIAL" "NOTES_MERGE_REF" "MERGE_AUTOSTASH")
                          (directory-files gitdir nil "\\`[-A-Z_]*_HEAD\\'"))))
         (names (seq-filter
                 (lambda (name) (file-regular-p (expand-file-name name gitdir)))
                 names)) rows)
    (setq names (seq-remove (lambda (name) (member name '("FETCH_HEAD" "MERGE_HEAD"))) names))
    (dolist (name names)
      (let* ((raw (ngit-read-ref repo name))
             (target (and raw (string-prefix-p "ref: " raw) (substring raw 5)))
             (hex (and raw (condition-case nil (ngit-resolve-ref repo name) (error nil)))))
        (when hex (push (list name hex target) rows))))
    (nreverse rows)))

(defun ngit-for-each-ref--filter-p (repo row selectors)
  "Return non-nil if ROW meets SELECTORS."
  (if (null selectors)
      t
    (let* ((hex (cadr row))
           (commit (and (or (plist-get selectors :contains) (plist-get selectors :no-contains)
                            (plist-get selectors :merged) (plist-get selectors :no-merged))
                        (ngit--commit-of repo hex)))
           (points (plist-get selectors :points))
           (with-hex (plist-get selectors :contains))
           (without-hex (plist-get selectors :no-contains))
           (merged-hex (plist-get selectors :merged))
           (not-merged-hex (plist-get selectors :no-merged))
           (with (mapcar (lambda (h) (ngit--commit-of repo h)) with-hex))
           (without (mapcar (lambda (h) (ngit--commit-of repo h)) without-hex))
           (merged (mapcar (lambda (h) (ngit--commit-of repo h)) merged-hex))
           (not-merged (mapcar (lambda (h) (ngit--commit-of repo h)) not-merged-hex)))
      (setq ngit--rv-repo repo)
      (and (or (null points)
               (progn (require 'ngit-tag)
                      (ngit--tag-points-at repo hex points)))
           (or (null with-hex) (and commit (seq-some (lambda (w) (and w (ngit--in-merge-bases repo w commit))) with)))
           (or (null without-hex) (and commit (not (seq-some (lambda (w) (and w (ngit--in-merge-bases repo w commit))) without))))
           (or (null merged-hex) (and commit (seq-some (lambda (m) (and m (ngit--in-merge-bases repo commit m))) merged)))
           (or (null not-merged-hex) (and commit (not (seq-some (lambda (m) (and m (ngit--in-merge-bases repo commit m))) not-merged))))))))

(defun ngit-for-each-ref--format-usage-error (message)
  "Write MESSAGE and for-each-ref usage to stderr, then exit 129."
  (require 'ngit-cli-usage)
  (ngit-native-write-stderr
   (concat message "\n" (ngit-cli--usage-text "for-each-ref")))
  (ngit--die-with 129 ""))

(defun ngit-for-each-ref--parse-count (value)
  "Parse VALUE as `parse_opt_int' in Git 2.47.3's parse-options.c does.
Invalid text uses the parser's numeric diagnostic without a usage block."
  (unless (string-match-p "\\`[ \t\n\r\f\v]*[+-]?[0-9]+\\'" value)
    (ngit--die-with 129 "error: option `count' expects a numerical value"))
  (let* ((parsed (string-to-number value))
         ;; parse_opt_int uses strtol before assigning to an int.
         (long-value (max -9223372036854775808
                          (min 9223372036854775807 parsed)))
         (unsigned (logand long-value #xffffffff)))
    (if (>= unsigned #x80000000) (- unsigned #x100000000) unsigned)))

(defun ngit-for-each-ref--stdin-patterns (input)
  "Split INPUT into stdin patterns like Git 2.47.3's ref-filter reader.
LF terminates a line, and CR is removed only immediately before LF."
  (let ((start 0) (length (length input)) patterns)
    (while (string-match "\n" input start)
      (let* ((end (match-beginning 0))
             (line (substring input start end)))
        (when (string-suffix-p "\r" line)
          (setq line (substring line 0 -1)))
        ;; Git's ref-filter reader ultimately passes each pattern as a C string.
        (when (string-match "\0" line)
          (setq line (substring line 0 (match-beginning 0))))
        (push line patterns)
        (setq start (1+ end))))
    (when (< start length)
      (let ((line (substring input start length)))
        (when (string-match "\0" line)
          (setq line (substring line 0 (match-beginning 0))))
        (push line patterns)))
    (nreverse patterns)))

(defun ngit-cmd-for-each-ref (repo args)
  "List refs with ref-filter formatting, sorting, and reachability filters."
  (let ((format ngit-for-each-ref--default-format)
        (sorts nil) (omit-empty nil) (patterns nil) (excludes nil)
        (count nil) (stdin nil) (positional nil) (quote-styles nil)
        (selectors nil) (ignore-case nil) (include-root-refs nil) (ref-color nil)
        (ngit--ref-color-parser #'ngit-for-each-ref--format-color)
        (args (copy-sequence args)))
    (setq sorts nil)
    (while args
      (let ((arg (pop args)))
        (cond
         ((ngit--option-stop-p arg)
          (when args (setq positional t patterns (append patterns args)))
          (setq args nil))
         ((equal arg "--stdin") (setq stdin t))
         ((string-match "\\`--\\(no-\\)?\\(shell\\|perl\\|python\\|tcl\\|stdin\\)=.*\\'" arg)
          (ngit--die-with
           129 "error: option `%s' takes no value"
           (concat (if (match-beginning 1) "no-" "") (match-string 2 arg))))
         ((member arg '("--shell" "--perl" "--python" "--tcl" "-s" "-p"))
          (let ((style (pcase arg
                         ((or "--shell" "-s") 'shell)
                         ((or "--perl" "-p") 'perl)
                         ("--python" 'python)
                         (_ 'tcl))))
            (unless (memq style quote-styles)
              (push style quote-styles))))
         ((and (> (length arg) 2)
               (string-match-p "\\`-[sp]+\\'" arg))
          (dolist (short (string-to-list (substring arg 1)))
            (let ((style (if (= short ?s) 'shell 'perl)))
              (unless (memq style quote-styles)
                (push style quote-styles)))))
         ((member arg '("--no-shell" "--no-perl" "--no-python" "--no-tcl"))
          (setq quote-styles
                (delq (intern (substring arg 5)) quote-styles)))
         ((or (equal arg "--count") (string-prefix-p "--count=" arg))
          (let ((value (if (equal arg "--count")
                           (if args (pop args) (ngit--option-missing "for-each-ref" arg))
                         (substring arg 8))))
            (setq count (ngit-for-each-ref--parse-count value))))
         ((equal arg "--no-count") (setq count nil))
         ((equal arg "--no-stdin") (setq stdin nil))
         ((or (equal arg "--format") (string-prefix-p "--format=" arg))
          (setq format (if (equal arg "--format")
                           (if args (pop args) (ngit--option-missing "for-each-ref" arg))
                         (substring arg 9))))
         ((or (equal arg "--sort") (string-prefix-p "--sort=" arg))
          (let ((key (if (equal arg "--sort")
                         (if args (pop args) (ngit--option-missing "for-each-ref" arg))
                       (substring arg 7))))
            (setq sorts (append sorts (list key)))))
         ((equal arg "--no-sort") (setq sorts nil))
         ((or (equal arg "--exclude") (string-prefix-p "--exclude=" arg))
          (push (if (equal arg "--exclude")
                    (if args (pop args) (ngit--option-missing "for-each-ref" arg))
                  (substring arg 10)) excludes))
         ((equal arg "--no-exclude") (setq excludes nil))
         ((equal arg "--ignore-case") (setq ignore-case t))
         ((equal arg "--no-ignore-case") (setq ignore-case nil))
         ((member arg '("--color" "--no-color"))
          (setq ref-color (equal arg "--color")))
         ((string-prefix-p "--color=" arg)
          (let* ((raw-value (substring arg 8))
                 (value (downcase raw-value)))
            (unless (member value '("always" "auto" "never"))
              (ngit--die-with 129 "error: option `color' expects \"always\", \"auto\", or \"never\""))
            (setq ref-color (or (equal value "always")
                                (and (equal value "auto")
                                     (ngit--config-pager-tty-p 1)
                                     (not (equal (getenv "TERM") "dumb")))))))
         ((equal arg "--include-root-refs") (setq include-root-refs t))
         ((equal arg "--no-include-root-refs") (setq include-root-refs nil))
         ((equal arg "--no-points-at") (setq selectors (plist-put selectors :points nil)))
         ((equal arg "-h")
          (ngit--option-help "for-each-ref"))
         ((equal arg "--help")
          ;; Git's legacy --help path used the command's parser diagnostics
          ;; stream, while standalone -h prints the usage stream to stdout.
          (require 'ngit-cli-usage)
          (ngit-native-write-stderr (ngit-cli--usage-text "for-each-ref"))
          (ngit--die-with 129 ""))
         ((equal arg "--omit-empty") (setq omit-empty t))
         ((equal arg "--no-omit-empty") (setq omit-empty nil))
         ((member arg '("--points-at" "--contains" "--no-contains" "--merged" "--no-merged"))
          (let* ((points-p (equal arg "--points-at"))
                 (value (if args (pop args)
                          (if points-p (ngit--option-missing "for-each-ref" arg) "HEAD"))))
            (setq selectors
                  (ngit-for-each-ref--add-selector
                   repo
                   (pcase arg ("--points-at" :points) ("--contains" :contains)
                     ("--no-contains" :no-contains) ("--merged" :merged) (_ :no-merged))
                   value selectors))))
         ((string-match "\\`--\\(points-at\\|contains\\|no-contains\\|merged\\|no-merged\\)=\\(.*\\)\\'" arg)
          (let ((name (match-string 1 arg)) (value (match-string 2 arg)))
            (setq selectors
                  (ngit-for-each-ref--add-selector
                   repo
                   (pcase name ("points-at" :points) ("contains" :contains)
                     ("no-contains" :no-contains) ("merged" :merged) (_ :no-merged))
                   value selectors))))
         ((string-prefix-p "-" arg)
          (ngit--option-error "for-each-ref" arg "error: unknown option `%s'"
                              (string-remove-prefix "--" arg))
          (ngit--die "unsupported for-each-ref option %s" arg))
         (t (setq positional t patterns (append patterns (list arg)))))))
    (when (and count (< count 0))
      (ngit-for-each-ref--format-usage-error
       (format "error: invalid --count argument: `%s'" count)))
    (when (> (length quote-styles) 1)
      (ngit-for-each-ref--format-usage-error
       "error: more than one quoting style?"))
    (dolist (spec sorts) (ngit-for-each-ref--validate-sort spec))
    ;; Syntax/atom validation happens before patterns or selectors are applied.
    (let ((unclosed (ngit--ref-format-validate format 'for-each-ref)))
      (when unclosed
        (ngit-for-each-ref--format-usage-error
         (format "error: malformed format string %s" unclosed))))
    (when stdin
      (when positional (ngit--die "fatal: unknown arguments supplied with --stdin"))
      (setq patterns
            (ngit-for-each-ref--stdin-patterns
             (decode-coding-string (ngit-native-read-stdin) 'utf-8-unix))))
    (let* ((broken (lambda (name reason)
                     (unless (or (eq reason 'dangling)
                                 (and patterns
                                      (not (ngit-for-each-ref--match-p name patterns ignore-case)))
                                 (and excludes
                                      (ngit-for-each-ref--match-p name excludes ignore-case)))
                       (ngit-ref-warn-ignored name reason))
                     nil))
           (rows (ngit-list-refs repo nil broken))
           (rows (if include-root-refs
                     (append rows (ngit-for-each-ref--root-refs repo))
                   rows))
           (rows (if (or patterns excludes)
                     (seq-filter (lambda (row)
                                   (and (ngit-for-each-ref--match-p (car row) patterns ignore-case)
                                        (or (null excludes)
                                            (not (ngit-for-each-ref--match-p (car row) excludes ignore-case))))) rows)
                   rows))
           (rows (if selectors
                     (seq-filter (lambda (row) (ngit-for-each-ref--filter-p repo row selectors)) rows)
                   rows))
           (rows (if (or sorts ignore-case include-root-refs)
                     (ngit-for-each-ref--sort repo rows (append '("refname") sorts) ignore-case)
                   rows))
           (rows (if (and count (> count 0)) (seq-take rows count) rows)))
      (let ((plain-default (and (null (car quote-styles))
                                (equal format ngit-for-each-ref--default-format)))
            (ngit--ref-color ref-color)
            (ngit--ref-quote-color-reset t)
            (ngit--ref-quote-style (car quote-styles))
            (types (make-hash-table :test 'equal))
            (ngit--ahead-behind-cache (make-hash-table :test 'equal)))
        (dolist (row rows)
          (let ((ref (car row)) (hex (cadr row)))
            (condition-case err
              (if plain-default
                ;; Emit the default fields without parsing atoms for each ref.
                ;; Refs often share objects, so each type is looked up once.
                (ngit--emit (concat hex " "
                                    (or (gethash hex types)
                                        (puthash hex (symbol-name (ngit--object-type repo hex)) types))
                                    "\t" (ngit-refname-text ref) "\n"))
              (let ((value (ngit--ref-format repo ref hex format)))
                (unless (and omit-empty (string-empty-p value))
                  (ngit--emit value "\n"))))
              (error
               (when (ngit-object-exists-p repo (ngit-unhex hex))
                 (signal (car err) (cdr err)))
               (ngit--die "fatal: missing object %s for %s" hex (ngit-refname-text ref)))))))
      (ngit--flush)
      0)))

(defun ngit-show-ref--full-name-p (name)
  (or (equal name "HEAD")
      (and (string-prefix-p "refs/" name)
           (not (member ".." (split-string name "/"))))))

(declare-function ngit-cli-options--option-error "ngit-cli-options" (command arg fmt &rest args))

(defun ngit-show-ref-run (repo args)
  (let (patterns heads tags head dereference hash abbrev verify quiet exists count)
    (while args
      (setq args (ngit--short-options args "show-ref" "dq" "" '((?s . "--hash"))))
      (let ((a (pop args)))
        (cond
         ((ngit--option-stop-p a) (setq patterns (append (reverse args) patterns) args nil))
         ((member a '("--branches" "--heads" "--no-branches" "--no-heads"))
          (setq heads (not (string-prefix-p "--no-" a))))
         ((member a '("--tags" "--no-tags")) (setq tags (equal a "--tags")))
         ((member a '("--head" "--no-head")) (setq head (equal a "--head")))
         ((member a '("--verify" "--no-verify")) (setq verify (equal a "--verify")))
         ((member a '("--exists" "--no-exists")) (setq exists (equal a "--exists")))
         ((member a '("-q" "--quiet" "--no-quiet")) (setq quiet (not (equal a "--no-quiet"))))
         ((member a '("-d" "--dereference" "--no-dereference"))
          (setq dereference (not (equal a "--no-dereference"))))
         ((member a '("-s" "--hash" "--no-hash")) (setq hash (not (equal a "--no-hash"))))
         ((equal a "--abbrev") (setq abbrev (ngit-default-abbrev repo)))
         ((equal a "--no-abbrev") (setq abbrev nil))
         ((string-match "\\`--\\(hash\\|abbrev\\)=\\([0-9]+\\)\\'" a)
          (when (equal (match-string 1 a) "hash") (setq hash t))
          (let ((width (string-to-number (match-string 2 a))))
            (setq abbrev (and (> width 0) (min ngit-hash-hex (max 4 width))))))
         ((string-prefix-p "-" a)
          (require 'ngit-cli-options)
          (ngit-cli-options--option-error "show-ref" a "error: unknown option %s" a))
         (t (push a patterns)))))
    (setq patterns (mapcar #'ngit-refname-bytes (nreverse patterns)))
    (let ((show
           (lambda (name oid)
             (setq count t)
             (unless (ngit-object-exists-p repo (ngit-unhex oid))
               (ngit--die "fatal: git show-ref: bad ref %s (%s)" name oid))
             (unless quiet
               (ngit--emit (if abbrev (ngit-abbrev repo oid abbrev) oid)
                           (unless hash (concat " " name)) "\n")
               (when (and dereference (eq (ngit--object-type repo oid) 'tag))
                 (let ((peeled (ngit-peel repo oid nil)))
                   (ngit--emit (if abbrev (ngit-abbrev repo peeled abbrev) peeled)
                               (unless hash (concat " " name "^{}")) "\n")))))))
      (cond
       (exists
        (unless (= (length patterns) 1)
          (ngit--die-with 129 "error: --exists requires exactly one reference"))
        (unless (and (ngit-show-ref--full-name-p (car patterns))
                     (ngit-read-ref repo (car patterns)))
          (ngit--die-with 2 "error: reference does not exist"))
        (setq count t))
       (verify
        (unless patterns (ngit--die "fatal: --verify requires a reference"))
        (dolist (name patterns)
          (let ((oid (and (ngit-show-ref--full-name-p name)
                          (ngit-resolve-ref repo name))))
            (if oid (funcall show name oid)
              (ngit--die-with (if quiet 1 128) (if quiet "" "fatal: '%s' - not a valid ref") name)))))
       (t
        (when head
          (let ((oid (ngit-resolve-ref repo "HEAD")))
            (when oid (funcall show "HEAD" oid))))
        (dolist (ref (ngit-list-refs repo "refs/"
                                     (lambda (name reason)
                                       (unless (eq reason 'dangling)
                                         (list name ngit-hash-null nil)))))
          (let ((name (car ref)))
            (when (and (or (not (or heads tags))
                           (and heads (string-prefix-p "refs/heads/" name))
                           (and tags (string-prefix-p "refs/tags/" name)))
                       (or (null patterns)
                           (seq-some (lambda (pattern)
                                       (or (equal name pattern)
                                           (string-suffix-p (concat "/" pattern) name)))
                                     patterns)))
              (funcall show name (nth 1 ref))))))))
    (if count 0 1)))

(provide 'ngit-for-each-ref)
;;; ngit-for-each-ref.el ends here
