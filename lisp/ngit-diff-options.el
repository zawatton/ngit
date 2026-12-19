;;; ngit-diff-options.el --- lazy diff option helpers -*- lexical-binding: t; -*-

;;; Code:

(defvar ngit-diff--word-diff-mode)
(defvar ngit-diff--word-diff-regex)
(defvar ngit-diff--word-diff-regex-cfg)
(defvar ngit-diff--pair-word-regex)
(defvar ngit-diff--color-moved-mode)
(defvar ngit-diff--color-moved-ws)
(defvar ngit-diff--color-moved-config-mode nil)
(defvar ngit-diff--aggregate-moved-output nil)
(defvar ngit-xdiff-algorithm)
(defvar ngit-xdiff-anchors)
(defvar ngit-xdiff-ignore-regexes)
(defvar ngit-xdiff-indent-heuristic)
(defvar ngit--pp-color)
(defvar ngit-patch--color)
(defvar ngit-diff--color-opaque-used)
(defvar ngit-diff--color-opaque-start)
(defvar ngit-diff--color-opaque-end)
(defvar ngit-diff--mark-blank-eof)
(defvar ngit--out)
(defvar ngit--config-entry-origins)
(declare-function ngit--option-missing "ngit-cli-options" (command option))
(declare-function ngit--die-with "ngit-cli" (status format-string &rest args))
(declare-function ngit-native-write-stderr "ngit-native" (string))
(declare-function ngit--cmd-diff-1 "ngit-diff" (repo args))
(declare-function ngit--color-log-diff "ngit-log" (text))
(declare-function ngit--emit "ngit-cli" (&rest parts))

(defun ngit-diff--color-output (parts)
  "Color text segments in queued PARTS, preserving marked -z byte records."
  (let ((opaque nil) (chunk nil) out)
    (dolist (part parts)
      (if (or (eq part ngit-diff--color-opaque-start)
              (eq part ngit-diff--color-opaque-end))
          (progn
            (when chunk
              (push (let ((text (apply #'concat (nreverse chunk))))
                      (if opaque text (ngit--color-log-diff text))) out)
              (setq chunk nil))
            (setq opaque (eq part ngit-diff--color-opaque-start)))
        (push part chunk)))
    (when chunk
      (let ((text (apply #'concat (nreverse chunk))))
        (push (if opaque text (ngit--color-log-diff text)) out)))
    (apply #'concat (nreverse out))))

(defun ngit-diff--count-trailing-blank (s)
  "Port of count_trailing_blank: blank lines at the end of S."
  (let ((size (length s)) (cnt 0))
    (if (= size 0) 0
      (let ((ptr (1- size)))
        (when (= (aref s ptr) ?\n) (setq ptr (1- ptr)))
        (catch 'done
          (while (< 0 ptr)
            (let ((prev ptr))
              (while (and (<= 0 prev) (/= (aref s prev) ?\n)) (setq prev (1- prev)))
              (unless (string-match-p "\\`[ \t\n\r]*\\'" (substring s (1+ prev) (1+ ptr)))
                (throw 'done nil))
              (setq cnt (1+ cnt) ptr (1- prev)))))
        cnt))))

(defun ngit-diff--blank-eof-mark (old new)
  "The \\0E marker line of `ngit-diff--mark-blank-eof' for OLD and NEW."
  (let ((l1 (ngit-diff--count-trailing-blank old))
        (l2 (ngit-diff--count-trailing-blank new)))
    (if (<= l2 l1) "\0E 0 0\n"
      (format "\0E %d %d\n" (1+ (- (ngit--count-lines old) l1))
              (1+ (- (ngit--count-lines new) l2))))))

(defun ngit-diff--ere-to-emacs (regexp)
  "Translate the basic ERE operators in REGEXP to Emacs regexp syntax."
  (let ((i 0) (n (length regexp)) (in-class nil) (out nil) ch)
    (while (< i n)
      (setq ch (aref regexp i))
      (cond
       ((= ch ?\\)
        (setq i (1+ i))
        (when (< i n)
          (setq ch (aref regexp i))
          (push (cond ((memq ch '(?+ ??)) (concat "[" (char-to-string ch) "]"))
                      ((memq ch '(?| ?\( ?\) ?\{ ?\})) (char-to-string ch))
                      (t (concat "\\" (char-to-string ch)))) out)))
       ((= ch ?\[) (setq in-class t) (push "[" out))
       ((and in-class (= ch ?\])) (setq in-class nil) (push "]" out))
       ((and (not in-class) (memq ch '(?| ?\( ?\) ?\{ ?\})))
        (push (concat "\\" (char-to-string ch)) out))
       (t (push (char-to-string ch) out)))
      (setq i (1+ i)))
    (apply #'concat (nreverse out))))

(defun ngit-diff--validate-ere (regexp option)
  "Validate ERE REGEXP and return its Emacs translation for OPTION."
  (let ((translated (ngit-diff--ere-to-emacs regexp)))
    (condition-case nil
        (progn (string-match translated "") translated)
      (invalid-regexp
       (ngit--die-with 129 "error: invalid regex given to %s: '%s'" option regexp)))))

(defun ngit-diff--algorithm-option (arg)
  "Parse ARG as a diff algorithm option, returning non-nil when recognized."
  (let ((value (cond ((member arg '("--minimal" "--patience" "--histogram"))
                     (substring arg 2))
                    ((string-prefix-p "--diff-algorithm=" arg)
                     (substring arg 17)))))
    (when value
      (setq value (downcase value))
      (unless (member value '("myers" "minimal" "patience" "histogram" "default"))
        (ngit--die-with 129 "error: option diff-algorithm accepts \"myers\", \"minimal\", \"patience\" and \"histogram\""))
      (setq ngit-xdiff-algorithm (unless (string= value "default") (intern value)))
      (when (and (member arg '("--minimal" "--patience" "--histogram"))
                 (string= value "patience"))
        (setq ngit-xdiff-anchors nil))
      t)))

(defun ngit-diff-options--apply-config (values)
  "Apply the new diff settings from the config hash table VALUES."
  (let ((algorithm (gethash "diff.algorithm" values))
        (regexp (gethash "diff.wordregex" values))
        (indent (gethash "diff.indentheuristic" values)))
    (when algorithm
      (unless (member (downcase algorithm) '("myers" "minimal" "patience" "histogram" "default"))
        (ngit--die "error: unknown value for config 'diff.algorithm': %s" algorithm))
      (unless (member (downcase algorithm) '("myers" "default"))
        (setq ngit-xdiff-algorithm (intern (downcase algorithm)))))
    (when regexp
      (setq ngit-diff--word-diff-regex-cfg
            regexp))
    (setq ngit-diff--color-moved-mode
          (ngit-diff-options--color-moved-config (gethash "diff.colormoved" values))
          ngit-diff--color-moved-ws (let ((ws (gethash "diff.colormovedws" values)))
                                      (and (stringp ws) (cdr (ngit-diff-options--parse-moved-ws ws t))))
          ngit-xdiff-indent-heuristic
          (if indent (ngit--config-boolean-value indent "diff.indentheuristic") t))))

(defun ngit-diff-options--validate-moved-ws-entry (entry)
  "Die as git_diff_ui_config does when diff.colorMovedWS ENTRY is invalid."
  (let* ((value (cdr entry))
         (origin (and ngit--config-entry-origins
                      (gethash entry ngit--config-entry-origins)))
         (where (if (consp origin) (car origin) origin))
         (line (and (consp origin) (cdr origin)))
         (bad (if (eq value t)
                  (progn (ngit-native-write-stderr
                          "error: missing value for 'diff.colormovedws'\n")
                         t)
                (car (ngit-diff-options--parse-moved-ws value)))))
    (when bad (ngit-diff-options--config-fatal "diff.colormovedws" where line))))

(defun ngit-diff-options--config-fatal (key where line)
  "Die with config.c's fatal line for KEY from origin WHERE at LINE."
  (if (equal where "command line:")
      (ngit--die "fatal: unable to parse '%s' from command-line config" key)
    (ngit--die "fatal: bad config variable '%s' in file '%s' at line %s"
               key (if (and where (string-prefix-p "file:" where)) (substring where 5) where)
               (or line "?"))))

(defun ngit-diff-options--validate-moved-entry (entry)
  "Die as git_diff_ui_config does when diff.colorMoved ENTRY is invalid."
  (let ((value (cdr entry)))
    (unless (or (eq value t)
                (member (downcase value)
                        '("true" "yes" "on" "1" "false" "no" "off" "0" ""
                          "default" "zebra" "blocks" "plain" "dimmed-zebra" "dimmed_zebra")))
      (let* ((origin (and ngit--config-entry-origins
                          (gethash entry ngit--config-entry-origins))))
        (ngit-native-write-stderr
         "error: color moved setting must be one of 'no', 'default', 'blocks', 'zebra', 'dimmed-zebra', 'plain'\n")
        (ngit-diff-options--config-fatal "diff.colormoved"
                                         (if (consp origin) (car origin) origin)
                                         (and (consp origin) (cdr origin)))))))

(defun ngit-diff-options--validate-algorithm-config (repo)
  "Validate every diff.algorithm entry in REPO in source order."
  ;; Match config_error_nonbool and git_default_config in config.c.
  (dolist (entry (ngit-config-entries repo))
    (when (string= (car entry) "diff.colormovedws")
      (ngit-diff-options--validate-moved-ws-entry entry))
    (when (string= (car entry) "diff.colormoved")
      (ngit-diff-options--validate-moved-entry entry))
    (when (string= (car entry) "diff.algorithm")
      (let* ((value (cdr entry))
             (origin (and ngit--config-entry-origins
                          (gethash entry ngit--config-entry-origins)))
             (where (if (consp origin) (car origin) origin))
             (line (and (consp origin) (cdr origin)))
             (message (if (eq value t) "error: missing value for 'diff.algorithm'"
                        (format "error: unknown value for config 'diff.algorithm': %s" value))))
        (unless (and (stringp value)
                     (member (downcase value)
                             '("myers" "minimal" "patience" "histogram" "default")))
          (if (equal where "command line:")
              (ngit--die "%s\nfatal: unable to parse 'diff.algorithm' from command-line config"
                         message)
            (ngit--die "%s\nfatal: bad config variable 'diff.algorithm' in file '%s' at line %s"
                       message
                       (if (and where (string-prefix-p "file:" where))
                           (substring where 5) where)
                       (or line "?"))))))))

(defun ngit-diff-options--config-table (entries)
  "Build a config table from relevant ENTRIES after the lazy config gate."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry entries table)
      (when (member (car entry) '("diff.wordregex" "diff.colormoved"
                                  "diff.colormovedws" "diff.algorithm"
                                  "diff.indentheuristic"))
        (puthash (car entry) (cdr entry) table)))))

(defun ngit-diff-options--color-moved-config (value)
  "Normalize diff.colormoved VALUE as Git 2.47.3 does."
  (cond ((null value) nil)
        ((eq value t) "default")
        ((member (downcase value) '("true" "yes" "on" "1")) "default")
        ((member (downcase value) '("false" "no" "off" "0")) nil)
        ((member (downcase value)
                 '("default" "zebra" "blocks" "plain" "dimmed-zebra" "dimmed_zebra"))
         (if (string= (downcase value) "dimmed_zebra") "dimmed-zebra"
           (downcase value)))
        (t
         ;; Report through the entry's origin, as git_diff_ui_config does.
         (when ngit--config-entry-origins
           (maphash (lambda (entry _origin)
                      (when (and (equal (car entry) "diff.colormoved")
                                 (equal (cdr entry) value))
                        (ngit-diff-options--validate-moved-entry entry)))
                    ngit--config-entry-origins))
         (ngit--die "error: color moved setting must be one of 'no', 'default', 'blocks', 'zebra', 'dimmed-zebra', 'plain'"))))

(defun ngit-diff-options--color-moved-option (value)
  "Normalize a --color-moved VALUE or signal Git's option error."
  (let ((original value))
    (setq value (downcase value))
    (cond ((member value '("true" "yes" "on" "1")) "default")
          ((member value '("false" "no" "off" "0")) nil)
          ((equal value "dimmed_zebra") "dimmed-zebra")
          ((member value '("default" "zebra" "blocks" "plain" "dimmed-zebra")) value)
          ;; diff.c:diff_opt_color_moved reports parse_color_moved's error first.
          (t (ngit--die-with 129 "error: color moved setting must be one of 'no', 'default', 'blocks', 'zebra', 'dimmed-zebra', 'plain'\nerror: bad --color-moved argument: %s" original)))))

(defun ngit-diff-options--parse-moved-ws (value &optional quiet)
  "Parse comma-separated --color-moved-ws VALUE like diff.c's parse_color_moved_ws.
Return (ERROR . MODES), MODES a comma-joined string or nil.  Unknown
tokens and an allow-indentation-change conflict are reported on stderr
unless QUIET; `no' resets everything parsed so far, the error included."
  (let ((modes nil) (error nil) (messages nil))
    (dolist (token (split-string value ","))
      (setq token (string-trim token))
      (cond ((string= token "no") (setq modes nil error nil))
            ((member token '("ignore-space-change" "ignore-space-at-eol"
                             "ignore-all-space" "allow-indentation-change"))
             (unless (member token modes) (setq modes (append modes (list token)))))
            (t (setq error t)
               (push (format "error: unknown color-moved-ws mode '%s', possible values are 'ignore-space-change', 'ignore-space-at-eol', 'ignore-all-space', 'allow-indentation-change'\n" token)
                     messages))))
    (when (and (member "allow-indentation-change" modes) (> (length modes) 1))
      (setq error t)
      (push "error: color-moved-ws: allow-indentation-change cannot be combined with other whitespace modes\n"
            messages))
    (unless quiet
      (dolist (m (nreverse messages)) (ngit-native-write-stderr m)))
    (cons error (and modes (mapconcat #'identity modes ",")))))

(defun ngit-diff-options--color-moved-ws (value &optional quiet)
  "Normalize a --color-moved-ws option VALUE or exit as parse-options does."
  (let ((parsed (ngit-diff-options--parse-moved-ws value quiet)))
    (when (car parsed)
      (ngit--die-with 129 "error: invalid mode '%s' in --color-moved-ws" value))
    (cdr parsed)))

(defun ngit-diff--ignore-option (arg args command)
  "Parse --ignore-matching-lines ARG, consuming ARGS when it lacks `=' ."
  (let ((value (if (string-match "\\`--ignore-matching-lines=\\(.*\\)\\'" arg)
                   (match-string 1 arg)
                 (when (string= arg "--ignore-matching-lines")
                   (unless args (ngit--option-missing command arg))
                   (pop args)))))
    (when (or value (string= arg "--ignore-matching-lines"))
      (push (ngit-diff--validate-ere value "-I") ngit-xdiff-ignore-regexes)
      (cons 'parsed args))))

(defun ngit-diff-options--parse (arg args command)
  "Parse shared diff presentation and algorithm ARG for COMMAND.
Return a cons whose cdr is the remaining ARGS, or nil when unhandled."
  (let ((rest args) handled value)
    (cond
     ((ngit-diff--algorithm-option arg) (setq handled t))
     ((string= arg "--diff-algorithm")
      (unless rest (ngit--option-missing command arg))
      (ngit-diff--algorithm-option (concat "--diff-algorithm=" (pop rest)))
      (setq handled t))
     ((member arg '("--indent-heuristic" "--no-indent-heuristic"))
      (setq ngit-xdiff-indent-heuristic (string= arg "--indent-heuristic") handled t))
     ((string-prefix-p "--anchored=" arg)
      (push (substring arg 11) ngit-xdiff-anchors)
      (setq ngit-xdiff-algorithm 'patience handled t))
     ((string= arg "--anchored")
      (unless rest (ngit--option-missing command arg))
      (push (pop rest) ngit-xdiff-anchors)
      (setq ngit-xdiff-algorithm 'patience handled t))
     ((string-prefix-p "--ignore-matching-lines" arg)
      (let ((parsed (ngit-diff--ignore-option arg rest command)))
        (when parsed
          (setq rest (cdr parsed)
                handled t))))
     ((or (string= arg "--word-diff") (string-prefix-p "--word-diff=" arg)
          (string= arg "--color-words") (string-prefix-p "--color-words=" arg))
      (setq value (cond ((string= arg "--word-diff")
                         (or ngit-diff--word-diff-mode "plain"))
                        ((string= arg "--color-words") "color")
                        ((string-prefix-p "--color-words=" arg) "color")
                        (t (substring arg 12))))
      (unless (member value '("color" "plain" "porcelain" "none"))
        (ngit--die-with 129 "error: bad --word-diff argument: %s" value))
      ;; diff_opt_color_words stores its argument even when it is NULL, so a
      ;; bare --color-words drops an earlier --word-diff-regex.
      (when (string-prefix-p "--color-words" arg)
        (setq ngit-diff--word-diff-regex
              (and (string-prefix-p "--color-words=" arg) (substring arg 14))))
      (setq ngit-diff--word-diff-mode (unless (string= value "none") value)
            handled t)
      (when (and (equal command "format-patch") (equal value "color"))
        (setq ngit-patch--color t))
      )
     ((or (string-prefix-p "--word-diff-regex=" arg) (string= arg "--word-diff-regex"))
      (setq value (if (string= arg "--word-diff-regex")
                      (progn (unless rest (ngit--option-missing command arg)) (pop rest))
                    (substring arg 18))
            ngit-diff--word-diff-regex
            value
            ngit-diff--word-diff-mode (or ngit-diff--word-diff-mode "plain")
            handled t))
     ((or (string= arg "--color-moved") (string-prefix-p "--color-moved=" arg))
      (setq value (if (string= arg "--color-moved")
                      (or ngit-diff--color-moved-config-mode
                          (and ngit-diff--color-moved-mode
                               ngit-diff--color-moved-mode)
                          "zebra")
                    (substring arg 14)))
      (when (not (string= arg "--color-moved"))
        (setq value (ngit-diff-options--color-moved-option value)))
      (setq ngit-diff--color-moved-mode value handled t))
     ((string= arg "--no-color-moved")
      (setq ngit-diff--color-moved-mode nil handled t))
     ((or (string-prefix-p "--color-moved-ws=" arg)
          (string= arg "--color-moved-ws"))
      (setq value (if (string= arg "--color-moved-ws")
                      (progn (unless rest (ngit--option-missing command arg)) (pop rest))
                    (substring arg 17)))
      (setq ngit-diff--color-moved-ws
            (ngit-diff-options--color-moved-ws value))
      (setq handled t))
     ((string= arg "--no-color-moved-ws")
      (setq ngit-diff--color-moved-ws nil handled t)))
    (and handled (cons t rest))))

(defun ngit-diff--render-hunks (hunks)
  "Apply requested word and moved-line presentation to HUNKS."
  (when (and (not (string= hunks ""))
             (or ngit-diff--word-diff-mode ngit-diff--color-moved-mode))
    (when ngit-diff--word-diff-mode
      (require 'ngit-word-diff)
      (setq hunks
            (ngit-word-diff-apply
             hunks
             (cond ((and (equal ngit-diff--word-diff-mode "plain") ngit--pp-color)
                    "plain-color")
                   ((and (equal ngit-diff--word-diff-mode "porcelain") ngit--pp-color)
                    "porcelain-color")
                   ((and (equal ngit-diff--word-diff-mode "color")
                         (not ngit--pp-color)) "color-no-ansi")
                   (t ngit-diff--word-diff-mode))
             (or ngit-diff--word-diff-regex ngit-diff--pair-word-regex
                 ngit-diff--word-diff-regex-cfg))))
    (when (and ngit-diff--color-moved-mode (not ngit-diff--word-diff-mode)
               (not ngit-diff--aggregate-moved-output)
               (boundp 'ngit--pp-color) ngit--pp-color)
      (require 'ngit-color-moved)
      (setq hunks (ngit-color-moved-apply hunks ngit-diff--color-moved-mode
                                          ngit-diff--color-moved-ws)))
    )
  hunks)

(defun ngit-diff-options--word-diff-requested-p (repo args)
  "Return whether effective diff options in ARGS enable word-diff."
  (let ((enabled nil) (end nil))
    (dolist (arg args)
      (unless end
        (cond ((string= arg "--") (setq end t))
              ((or (string= arg "--word-diff") (string= arg "--color-words"))
               (setq enabled t))
              ((string-prefix-p "--word-diff=" arg)
               (setq enabled (not (equal (substring arg 12) "none"))))
              ((string-prefix-p "--color-words=" arg) (setq enabled t))
              ((or (string= arg "--word-diff-regex")
                   (string-prefix-p "--word-diff-regex=" arg))
               (setq enabled t)))))
    (ignore repo)
    enabled))

(defun ngit-diff-options--moved-settings (repo args)
  "Return the final color-moved mode and whitespace setting in ARGS."
  (let* ((config-mode (ngit-diff-options--color-moved-config
                       (ngit-config-get repo "diff.colormoved")))
         (mode config-mode)
         (ws-value (ngit-config-get repo "diff.colormovedws"))
         (ws (and (stringp ws-value) (cdr (ngit-diff-options--parse-moved-ws ws-value t))))
         (end nil))
    (while args
      (let ((arg (pop args)))
        (cond (end)
              ((string= arg "--") (setq end t))
              ((or (string= arg "--color-moved")
                   (string-prefix-p "--color-moved=" arg))
               (setq mode
                     (if (string= arg "--color-moved")
                         (or config-mode mode "zebra")
                       (ngit-diff-options--color-moved-option (substring arg 14)))))
              ((string= arg "--no-color-moved") (setq mode nil))
              ((or (string-prefix-p "--color-moved-ws=" arg)
                   (string= arg "--color-moved-ws"))
               (setq ws-value (if (string= arg "--color-moved-ws")
                                  (or (pop args)
                                      (ngit--die "fatal: Option '--color-moved-ws' requires a value"))
                                (substring arg 17))
                     ;; A value the option handler accepted was already
                     ;; reported there; report and exit for a bad one.
                     ws (let ((parsed (ngit-diff-options--parse-moved-ws ws-value t)))
                          (if (car parsed)
                              (ngit-diff-options--color-moved-ws ws-value)
                            (cdr parsed)))))
              ((string= arg "--no-color-moved-ws") (setq ws nil)))))
    (cons mode ws)))

(defun ngit-diff-options--moved-palette (repo)
  "Read the moved-line color slots configured for REPO."
  (let (palette)
    (dolist (row '((old "oldMoved" "oldMovedAlternative" "oldMovedDimmed" "oldMovedAlternativeDimmed")
                   (new "newMoved" "newMovedAlternative" "newMovedDimmed" "newMovedAlternativeDimmed")))
      (let ((kind (car row)) colors)
        (dolist (name (cdr row))
          (let ((spec (or (ngit-config-get repo (concat "color.diff." name))
                          (ngit-config-get repo (concat "diff.color." name)))))
            (push (and spec (ngit-diff-options--format-moved-color spec)) colors)))
        (push (cons kind (nreverse colors)) palette)))
    (nreverse palette)))

(defun ngit-diff-options--format-moved-color (spec)
  "Format Git color SPEC for a moved-line slot, with Git SGR ordering."
  (let ((words (split-string spec " +" t)) attrs colors)
    (dolist (word words)
      (let ((attr (assoc word '(("bold" . "1") ("dim" . "2") ("italic" . "3")
                                ("ul" . "4") ("blink" . "5") ("reverse" . "7")
                                ("strike" . "9"))))
            (negative (assoc word '(("nobold" . "22") ("no-bold" . "22")
                                    ("nodim" . "22") ("no-dim" . "22")
                                    ("noitalic" . "23") ("no-italic" . "23")
                                    ("noul" . "24") ("no-ul" . "24")
                                    ("noblink" . "25") ("no-blink" . "25")
                                    ("noreverse" . "27") ("no-reverse" . "27")
                                    ("nostrike" . "29") ("no-strike" . "29"))))
            (basic (assoc word '(("black" . 0) ("red" . 1) ("green" . 2)
                                 ("yellow" . 3) ("blue" . 4) ("magenta" . 5)
                                 ("cyan" . 6) ("white" . 7)
                                 ("brightblack" . 8) ("brightred" . 9)
                                 ("brightgreen" . 10) ("brightyellow" . 11)
                                 ("brightblue" . 12) ("brightmagenta" . 13)
                                 ("brightcyan" . 14) ("brightwhite" . 15)))))
        (cond
         (attr (unless (member (cdr attr) attrs) (push (cdr attr) attrs)))
         (negative (unless (member (cdr negative) attrs)
                     (push (cdr negative) attrs)))
         ((member word '("normal" "-1"))
          (when (>= (length colors) 2)
            (ngit--die "error: invalid color value: %s\nfatal: unable to parse moved-line color" spec))
          (push nil colors))
         ((equal word "reset")
          (unless (member "" attrs) (push "" attrs)))
         ((equal word "default")
          (when (>= (length colors) 2)
            (ngit--die "error: invalid color value: %s\nfatal: unable to parse moved-line color" spec))
          (push (if colors "49" "39") colors))
         (basic
          (when (>= (length colors) 2)
            (ngit--die "error: invalid color value: %s\nfatal: unable to parse moved-line color" spec))
          (let ((number (cdr basic)) (background (consp colors)))
            (push (number-to-string
                   (cond ((>= number 8) (+ (if background 100 90) (- number 8)))
                         (t (+ (if background 40 30) number)))) colors)))
         ((string-match-p "\\`[0-9]+\\'" word)
          (let ((number (string-to-number word)) (background (consp colors)))
            (when (or (>= (length colors) 2) (> number 255))
              (ngit--die "error: invalid color value: %s\nfatal: unable to parse moved-line color" spec))
            (push (cond ((< number 8)
                         (number-to-string (+ (if background 40 30) number)))
                        ((< number 16)
                         (number-to-string (+ (if background 100 90) (- number 8))))
                        (t (concat (if background "48;5;" "38;5;")
                                   (number-to-string number)))) colors)))
         ((or (string-match-p "\\`#[0-9a-fA-F]\\{6\\}\\'" word)
              (string-match-p "\\`#[0-9a-fA-F]\\{3\\}\\'" word))
          (when (>= (length colors) 2)
            (ngit--die "error: invalid color value: %s\nfatal: unable to parse moved-line color" spec))
          (let* ((short (equal (length word) 4))
                 (red (if short (substring word 1 2) (substring word 1 3)))
                 (green (if short (substring word 2 3) (substring word 3 5)))
                 (blue (if short (substring word 3 4) (substring word 5 7)))
                 (code (format "%s;2;%d;%d;%d" (if colors "48" "38")
                               (string-to-number (if short (concat red red) red) 16)
                               (string-to-number (if short (concat green green) green) 16)
                               (string-to-number (if short (concat blue blue) blue) 16))))
            (push code colors)))
         (t (ngit--die "error: invalid color value: %s\nfatal: unable to parse moved-line color" spec)))))
    (let ((params (append (sort attrs (lambda (a b) (< (string-to-number a)
                                                       (string-to-number b))))
                          (delq nil (nreverse colors)))))
      (if params (concat "\e[" (mapconcat #'identity params ";") "m") ""))))

(defun ngit-diff-options--word-color-state (repo args)
  "Return (WORD-COLOR . ENABLED) after positional color options in ARGS."
  (let ((color (or (ngit-config-get repo "color.diff")
                   (ngit-config-get repo "color.ui")))
        (word-color nil) (end nil))
    (dolist (arg args)
      (cond (end)
            ((string= arg "--") (setq end t))
            ((ngit--color-option-p arg)
             (setq color (cond ((string= arg "--color") "always")
                               ((string= arg "--no-color") "never")
                               (t (substring arg 8)))))
            ((or (string= arg "--color-words")
                 (string-prefix-p "--color-words=" arg)
                 (string= arg "--word-diff=color"))
             (setq word-color t color "always"))
            ((or (string= arg "--word-diff=plain")
                 (string= arg "--word-diff=porcelain")
                 (string= arg "--word-diff=none"))
             (setq word-color nil))))
    (cons word-color (equal color "always"))))

(defun ngit-diff-options--run-diff (repo original-args args base-color)
  "Run diff ARGS and render output using ORIGINAL-ARGS color settings."
  (let* ((has-word-color
          (and original-args
               (seq-some (lambda (arg) (or (string= arg "--color-words")
                                      (string-prefix-p "--color-words=" arg)
                                      (string= arg "--word-diff=color")))
                         original-args)))
         (word-state (and has-word-color
                          (ngit-diff-options--word-color-state repo original-args)))
         (color (if word-state (cdr word-state) base-color))
         (_log (when color (require 'ngit-log)))
         (ngit--pp-color color)
         (ngit-diff--mark-blank-eof color)
         (ngit-diff--aggregate-moved-output color)
         (moved-settings (and color (ngit-diff-options--moved-settings repo original-args)))
         (ngit-diff--color-opaque-used nil) (status nil)
         (text (let ((ngit--out nil))
                 (setq status (ngit--cmd-diff-1 repo args))
                 (if (and color ngit-diff--color-opaque-used)
                     (ngit-diff--color-output (nreverse ngit--out))
                   (let ((plain (apply #'concat (nreverse ngit--out))))
                     (if color (ngit--color-log-diff plain) plain))))))
    (when (and color (car moved-settings)
               (not (ngit-diff-options--word-diff-requested-p repo original-args)))
      (require 'ngit-color-moved)
      (setq text (ngit-color-moved-apply text (car moved-settings) (cdr moved-settings)
                                         (ngit-diff-options--moved-palette repo) repo)))
    (ngit--emit text)
    status))

(defun ngit-diff-options--line-ignored-p (line regexes)
  "Whether LINE matches one of REGEXES used by diff -I.
Like xdiff/xdiffi.c:record_matches_regex, matching is case-sensitive."
  (let ((case-fold-search nil))
    (catch 'matched
      (dolist (regexp regexes)
        (when (string-match regexp line) (throw 'matched t)))
      nil)))

(defun ngit-diff-options--range-ignored-p (records start count regexes)
  "Whether all COUNT records from START in RECORDS match diff -I REGEXES."
  (let ((i start) (end (+ start count)) (matched t))
    (while (and matched (< i end))
      (unless (ngit-diff-options--line-ignored-p (aref records i) regexes)
        (setq matched nil))
      (setq i (1+ i)))
    matched))

(defun ngit-diff-options--filter-ignored-script (old new script regexes)
  "Mark ignored-only changes in SCRIPT using REGEXES."
  (mapcar
   (lambda (change)
     (let ((old-start (aref change 0)) (new-start (aref change 1))
           (old-count (aref change 2)) (new-count (aref change 3)))
       (if (and (or (= old-count 0)
                    (ngit-diff-options--range-ignored-p old old-start old-count regexes))
                (or (= new-count 0)
                    (ngit-diff-options--range-ignored-p new new-start new-count regexes)))
           (let ((marked (if (= (length change) 4)
                             (vconcat change [nil]) (copy-sequence change))))
             (aset marked 4 t)
             marked)
         (if (= (length change) 4) (vconcat change [nil]) change))))
   script))

(provide 'ngit-diff-options)

;;; ngit-diff-options.el ends here
