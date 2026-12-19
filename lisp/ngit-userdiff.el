;;; ngit-userdiff.el --- built-in and configured userdiff drivers -*- lexical-binding: t; -*-

;;; Commentary:

;; The diff=<driver> attribute selects a driver (userdiff.c
;; userdiff_find_by_path): a hunk-header pattern (funcname), a word regex and
;; a binary setting.  Built-in drivers are transcribed from userdiff.c of git
;; 2.47.3; diff.<name>.funcname, .xfuncname, .binary and .wordRegex change a
;; driver in place or define a custom one (userdiff_config).  This module is
;; loaded only when a file selects a named driver or the default driver is
;; configured.

;;; Code:

(require 'ngit-ere)
(require 'ngit-xdiff)

(declare-function ngit-config-entries "ngit-config" (repo))
(declare-function ngit--config-boolean-value "ngit-config" (value key &optional environment))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-native-write-stderr "ngit-native" (text))
(declare-function ngit-diff-options--config-fatal "ngit-diff-options" (key where line))
(defvar ngit--config-entry-origins)

;; (NAME ICASE FUNCNAME WORD-REGEX), in userdiff.c order.  The word regex
;; is the driver-specific part; `ngit-userdiff--word-regex' appends the
;; common fallbacks.
(defconst ngit-userdiff--builtin-table
  '(
    ("ada" t
     "!^(.*[ \t])?(is[ \t]+new|renames|is[ \t]+separate)([ \t].*)?$\n!^[ \t]*with[ \t].*$\n^[ \t]*((procedure|function)[ \t]+.*)$\n^[ \t]*((package|protected|task)[ \t]+.*)$"
     "[a-zA-Z][a-zA-Z0-9_]*|[-+]?[0-9][0-9#_.aAbBcCdDeEfF]*([eE][+-]?[0-9_]+)?|=>|\\.\\.|\\*\\*|:=|/=|>=|<=|<<|>>|<>")
    ("bash" nil
     "^[ \t]*(([a-zA-Z_][a-zA-Z0-9_]*[ \t]*\\([ \t]*\\))|(function[ \t]+[a-zA-Z_][a-zA-Z0-9_]*(([ \t]*\\([ \t]*\\))|([ \t]+)))[ \t]*(\\{|\\(\\(?|\\[\\[))"
     "[^ \t]+")
    ("bibtex" nil
     "(@[a-zA-Z]{1,}[ \t]*\\{{0,1}[ \t]*[^ \t\"@',\\#}{~%]*).*$"
     "[={}\"]|[^={}\" \t]+")
    ("cpp" nil
     "!^[ \t]*[A-Za-z_][A-Za-z_0-9]*:[[:space:]]*($|/[/*])\n^((::[[:space:]]*)?[A-Za-z_].*)$"
     "[a-zA-Z_][a-zA-Z0-9_]*|[0-9][0-9.]*([Ee][-+]?[0-9]+)?[fFlLuU]*|0[xXbB][0-9a-fA-F]+[lLuU]*|\\.[0-9][0-9]*([Ee][-+]?[0-9]+)?[fFlL]?|[-+*/<>%&^|=!]=|--|\\+\\+|<<=?|>>=?|&&|\\|\\||::|->\\*?|\\.\\*|<=>")
    ("csharp" nil
     "!(^|[ \t]+)(do|while|for|foreach|if|else|new|default|return|switch|case|throw|catch|using|lock|fixed)([ \t(]+|$)\n^[ \t]*(([][[:alnum:]@_.](<[][[:alnum:]@_, \t<>]+>)?)+([ \t]+([][[:alnum:]@_.](<[][[:alnum:]@_, \t<>]+>)?)+)+[ \t]*\\([^;]*)$\n^[ \t]*(([][[:alnum:]@_.](<[][[:alnum:]@_, \t<>]+>)?)+([ \t]+([][[:alnum:]@_.](<[][[:alnum:]@_, \t<>]+>)?)+)+[^;=:,()]*)$\n^[ \t]*(((static|public|internal|private|protected|new|unsafe|sealed|abstract|partial)[ \t]+)*(class|enum|interface|struct|record)[ \t]+.*)$\n^[ \t]*(namespace[ \t]+.*)$"
     "[a-zA-Z_][a-zA-Z0-9_]*|[-+0-9.e]+[fFlL]?|0[xXbB]?[0-9a-fA-F]+[lL]?|[-+*/<>%&^|=!]=|--|\\+\\+|<<=?|>>=?|&&|\\|\\||::|->")
    ("css" t
     "![:;][[:space:]]*$\n^[:[@.#]?[_a-z0-9].*$"
     "-?[_a-zA-Z][-_a-zA-Z0-9]*|-?[0-9]+|\\#[0-9a-fA-F]+")
    ("dts" nil
     "!;\n!=\n^[ \t]*((/[ \t]*\\{|&?[a-zA-Z_]).*)"
     "[a-zA-Z0-9,._+?#-]+|[-+*/%&^|!~]|>>|<<|&&|\\|\\|")
    ("elixir" nil
     "^[ \t]*((def(macro|module|impl|protocol|p)?|test)[ \t].*)$"
     "[@:]?[a-zA-Z0-9@_?!]+|[-+]?0[xob][0-9a-fA-F]+|[-+]?[0-9][0-9_.]*([eE][-+]?[0-9_]+)?|:?(\\+\\+|--|\\.\\.|~~~|<>|\\^\\^\\^|<?\\|>|<<<?|>?>>|<<?~|~>?>|<~>|<=|>=|===?|!==?|=~|&&&?|\\|\\|\\|?|=>|<-|\\\\\\\\|->)|:?%[A-Za-z0-9_.]\\{\\}?")
    ("fortran" t
     "!^([C*]|[ \t]*!)\n!^[ \t]*MODULE[ \t]+PROCEDURE[ \t]\n^[ \t]*((END[ \t]+)?(PROGRAM|MODULE|BLOCK[ \t]+DATA|([^!'\" \t]+[ \t]+)*(SUBROUTINE|FUNCTION))[ \t]+[A-Z].*)$"
     "[a-zA-Z][a-zA-Z0-9_]*|\\.([Ee][Qq]|[Nn][Ee]|[Gg][TtEe]|[Ll][TtEe]|[Tt][Rr][Uu][Ee]|[Ff][Aa][Ll][Ss][Ee]|[Aa][Nn][Dd]|[Oo][Rr]|[Nn]?[Ee][Qq][Vv]|[Nn][Oo][Tt])\\.|[-+]?[0-9.]+([AaIiDdEeFfLlTtXx][Ss]?[-+]?[0-9.]*)?(_[a-zA-Z0-9][a-zA-Z0-9_]*)?|//|\\*\\*|::|[/<>=]=")
    ("fountain" t
     "^((\\.[^.]|(int|ext|est|int\\.?/ext|i/e)[. ]).*)$"
     "[^ \t-]+")
    ("golang" nil
     "^[ \t]*(func[ \t]*.*(\\{[ \t]*)?)\n^[ \t]*(type[ \t].*(struct|interface)[ \t]*(\\{[ \t]*)?)"
     "[a-zA-Z_][a-zA-Z0-9_]*|[-+0-9.eE]+i?|0[xX]?[0-9a-fA-F]+i?|[-+*/<>%&^|=!:]=|--|\\+\\+|<<=?|>>=?|&\\^=?|&&|\\|\\||<-|\\.{3}")
    ("html" nil
     "^[ \t]*(<[Hh][1-6]([ \t].*)?>.*)$"
     "[^<>= \t]+")
    ("java" nil
     "!^[ \t]*(catch|do|for|if|instanceof|new|return|switch|throw|while)\n^[ \t]*(([a-z-]+[ \t]+)*(class|enum|interface|record)[ \t]+.*)$\n^[ \t]*(([A-Za-z_<>&][][?&<>.,A-Za-z_0-9]*[ \t]+)+[A-Za-z_][A-Za-z_0-9]*[ \t]*\\([^;]*)$"
     "[a-zA-Z_][a-zA-Z0-9_]*|[-+0-9.e]+[fFlL]?|0[xXbB]?[0-9a-fA-F]+[lL]?|[-+*/<>%&^|=!]=|--|\\+\\+|<<=?|>>>?=?|&&|\\|\\|")
    ("kotlin" nil
     "^[ \t]*(([a-z]+[ \t]+)*(fun|class|interface)[ \t]+.*)$"
     "[a-zA-Z_][a-zA-Z0-9_]*|0[xXbB][0-9a-fA-F_]+[lLuU]*|[0-9][0-9_]*([.][0-9_]*)?([Ee][-+]?[0-9]+)?[fFlLuU]*|[.][0-9][0-9_]*([Ee][-+]?[0-9]+)?[fFlLuU]?|[-+*/<>%&^|=!]==?|--|\\+\\+|<<=|>>=|&&|\\|\\||->|\\.\\*|!!|[?:.][.:]")
    ("markdown" nil
     "^ {0,3}#{1,6}[ \t].*"
     "[^<>= \t]+")
    ("matlab" nil
     "^[[:space:]]*((classdef|function)[[:space:]].*)$|^(%%%?|##)[[:space:]].*$"
     "[a-zA-Z_][a-zA-Z0-9_]*|[-+0-9.e]+|[=~<>]=|\\.[*/\\^']|\\|\\||&&")
    ("objc" nil
     "!^[ \t]*(do|for|if|else|return|switch|while)\n^[ \t]*([-+][ \t]*\\([ \t]*[A-Za-z_][A-Za-z_0-9* \t]*\\)[ \t]*[A-Za-z_].*)$\n^[ \t]*(([A-Za-z_][A-Za-z_0-9]*[ \t]+)+[A-Za-z_][A-Za-z_0-9]*[ \t]*\\([^;]*)$\n^(@(implementation|interface|protocol)[ \t].*)$"
     "[a-zA-Z_][a-zA-Z0-9_]*|[-+0-9.e]+[fFlL]?|0[xXbB]?[0-9a-fA-F]+[lL]?|[-+*/<>%&^|=!]=|--|\\+\\+|<<=?|>>=?|&&|\\|\\||::|->")
    ("pascal" nil
     "^(((class[ \t]+)?(procedure|function)|constructor|destructor|interface|implementation|initialization|finalization)[ \t]*.*)$\n^(.*=[ \t]*(class|record).*)$"
     "[a-zA-Z_][a-zA-Z0-9_]*|[-+0-9.e]+|0[xXbB]?[0-9a-fA-F]+|<>|<=|>=|:=|\\.\\.")
    ("perl" nil
     "^package .*\n^sub [[:alnum:]_':]+[ \t]*(\\([^)]*\\)[ \t]*)?(:[^;#]*)?(\\{[ \t]*)?(#.*)?$\n^(BEGIN|END|INIT|CHECK|UNITCHECK|AUTOLOAD|DESTROY)[ \t]*(\\{[ \t]*)?(#.*)?$\n^=head[0-9] .*"
     "[[:alpha:]_'][[:alnum:]_']*|0[xb]?[0-9a-fA-F_]*|[0-9a-fA-F_]+(\\.[0-9a-fA-F_]+)?([eE][-+]?[0-9_]+)?|=>|-[rwxoRWXOezsfdlpSugkbctTBMAC>]|~~|::|&&=|\\|\\|=|//=|\\*\\*=|&&|\\|\\||//|\\+\\+|--|\\*\\*|\\.\\.\\.?|[-+*/%.^&<>=!|]=|=~|!~|<<|<>|<=>|>>")
    ("php" nil
     "^[\t ]*(((public|protected|private|static|abstract|final)[\t ]+)*function.*)$\n^[\t ]*((((final|abstract)[\t ]+)?class|enum|interface|trait).*)$"
     "[a-zA-Z_][a-zA-Z0-9_]*|[-+0-9.e]+|0[xXbB]?[0-9a-fA-F]+|[-+*/<>%&^|=!.]=|--|\\+\\+|<<=?|>>=?|===|&&|\\|\\||::|->")
    ("python" nil
     "^[ \t]*((class|(async[ \t]+)?def)[ \t].*)$"
     "[a-zA-Z_][a-zA-Z0-9_]*|[-+0-9.e]+[jJlL]?|0[xX]?[0-9a-fA-F]+[lL]?|[-+*/<>%&^|=!]=|//=?|<<=?|>>=?|\\*\\*=?")
    ("ruby" nil
     "^[ \t]*((class|module|def)[ \t].*)$"
     "(@|@@|\\$)?[a-zA-Z_][a-zA-Z0-9_]*|[-+0-9.e]+|0[xXbB]?[0-9a-fA-F]+|\\?(\\\\C-)?(\\\\M-)?.|//=?|[-+*/<>%&^|=!]=|<<=?|>>=?|===|\\.{1,3}|::|[!=]~")
    ("rust" nil
     "^[\t ]*((pub(\\([^\\)]+\\))?[\t ]+)?((async|const|unsafe|extern([\t ]+\"[^\"]+\"))[\t ]+)?(struct|enum|union|mod|trait|fn|impl|macro_rules!)[< \t]+[^;]*)$"
     "[a-zA-Z_][a-zA-Z0-9_]*|[0-9][0-9_a-fA-Fiosuxz]*(\\.([0-9]*[eE][+-]?)?[0-9_fF]*)?|[-+*\\/<>%&^|=!:]=|<<=?|>>=?|&&|\\|\\||->|=>|\\.{2}=|\\.{3}|::")
    ("scheme" nil
     "^[\t ]*(\\(((define|def(struct|syntax|class|method|rules|record|proto|alias)?)[-*/ \t]|(library|module|struct|class)[*+ \t]).*)$"
     "\\|([^\\\\]*)\\||([^][)(}{[ \t])+")
    ("tex" nil
     "^(\\\\((sub)*section|chapter|part)\\*{0,1}\\{.*)$"
     "\\\\[a-zA-Z@]+|\\\\.|([a-zA-Z0-9]|[^\001-\177])+")
    ))

;; A driver is [NAME BINARY FUNCNAME ERE ICASE WORD MATCHER ...].  BINARY is
;; `auto', t or nil; FUNCNAME the newline separated patterns or nil; MATCHER
;; the compiled hunk-header function or nil until first used.  Four more slots
;; follow: the TEXTCONV and external diff COMMAND, whether to TRUST the exit
;; code of the latter, and the KIND of ngit's own conversion (ngitTextconv).

(defvar ngit-userdiff--registry nil
  "(ENTRIES . DRIVERS): drivers built from the config entry list ENTRIES.")

(defconst ngit-userdiff--word-suffix
  "|[^[:space:]]|[\300-\377][\200-\277]+"
  "Fallback words every built-in word regex ends with (userdiff.c PATTERNS).")

(defconst ngit-userdiff--word-suffix-multibyte "|[^[:space:]]"
  "The same for a locale whose regexec matches whole multibyte characters.")

(defun ngit-userdiff--builtin (row)
  "Driver vector for built-in table ROW."
  (vector (nth 0 row) 'auto (nth 2 row) t (nth 1 row)
          (concat (nth 3 row) (if (ngit-ere-utf8-p)
                                  ngit-userdiff--word-suffix-multibyte
                                ngit-userdiff--word-suffix))
          nil nil nil nil nil))

(defun ngit-userdiff--builtins ()
  "Fresh driver alist (NAME . DRIVER) of the built-in drivers."
  (let (out)
    (dolist (row ngit-userdiff--builtin-table)
      (push (cons (car row) (ngit-userdiff--builtin row)) out))
    (push (cons "default" (vector "default" 'auto nil nil nil nil nil nil nil nil nil)) out)
    (nreverse out)))

(defun ngit-userdiff--config-key (key)
  "Split config KEY diff.<name>.<type> into (NAME . TYPE), else nil.
As parse_config_key: NAME may itself contain dots."
  (when (string-prefix-p "diff." key)
    (let ((dot (let ((i (1- (length key))))
                 (while (and (> i 4) (/= (aref key i) ?.)) (setq i (1- i)))
                 i)))
      (when (> dot 5)
        (cons (substring key 5 dot) (substring key (1+ dot)))))))

(defun ngit-userdiff--config-string (entry)
  "Value of config ENTRY, which git_config_string refuses as a bare boolean."
  (when (eq (cdr entry) t)
    (require 'ngit-diff-options)
    (let ((origin (and ngit--config-entry-origins
                       (gethash entry ngit--config-entry-origins))))
      (ngit-native-write-stderr (format "error: missing value for '%s'\n" (car entry)))
      (ngit-diff-options--config-fatal (car entry) (if (consp origin) (car origin) origin)
                                       (and (consp origin) (cdr origin)))))
  (cdr entry))

(defun ngit-userdiff--apply (drivers entry)
  "Apply config ENTRY (KEY . VALUE) to the driver alist DRIVERS (userdiff_config)."
  (let* ((key (car entry)) (value (cdr entry)) (split (ngit-userdiff--config-key key)))
    (when (and split (member (cdr split) '("funcname" "xfuncname" "binary" "wordregex" "textconv"
                                                 "command" "trustexitcode" "ngittextconv")))
      (let* ((name (car split)) (type (cdr split))
             (drv (cdr (assoc name drivers))))
        (unless drv
          (setq drv (vector name 'auto nil nil nil nil nil nil nil nil nil))
          (nconc drivers (list (cons name drv))))
        (cond
         ((member type '("funcname" "xfuncname"))
          (aset drv 2 (ngit-userdiff--config-string entry))
          (aset drv 3 (string= type "xfuncname"))
          (aset drv 4 nil)
          (aset drv 6 nil))
         ((string= type "binary")
          (aset drv 1 (if (and (stringp value) (string= (downcase value) "auto"))
                          'auto
                        (ngit--config-boolean-value value key))))
         ((string= type "textconv") (aset drv 7 (ngit-userdiff--config-string entry)))
         ((string= type "command") (aset drv 8 (ngit-userdiff--config-string entry)))
         ((string= type "trustexitcode") (aset drv 9 (ngit--config-boolean-value value key)))
         ((string= type "ngittextconv")
          (let ((kind (ngit-userdiff--config-string entry)))
            (unless (member kind '("" "office"))
              (ngit--die "fatal: unknown value '%s' for '%s'; ngit has the conversion 'office'"
                         kind key))
            (aset drv 10 (and (string= kind "office") 'office))))
         (t (let ((word (ngit-userdiff--config-string entry)))
              ;; userdiff_find_by_name replaces the word regex of a built-in
              ;; driver by its multibyte form after the config is read, in a
              ;; locale whose regexec takes whole characters.
              (unless (and (ngit-ere-utf8-p) (assoc name ngit-userdiff--builtin-table))
                (aset drv 5 word)))))))))

(defun ngit-userdiff--drivers (repo)
  "Driver alist for REPO's config, built once per config state."
  (let ((entries (ngit-config-entries repo)))
    (unless (and ngit-userdiff--registry (eq (car ngit-userdiff--registry) entries))
      (let ((drivers (ngit-userdiff--builtins)))
        (dolist (entry entries)
          (when (string-prefix-p "diff." (car entry))
            (ngit-userdiff--apply drivers entry)))
        (setq ngit-userdiff--registry (cons entries drivers))))
    (cdr ngit-userdiff--registry)))

(defun ngit-userdiff-driver (repo attr)
  "Driver for diff attribute ATTR of a regular file (diff_filespec_load_driver)."
  (cond ((eq attr 'set) (vector "diff=true" nil nil nil nil nil nil nil nil nil nil))
        ((eq attr 'unset) (vector "!diff" t nil nil nil nil nil nil nil nil nil))
        (t (let ((drivers (ngit-userdiff--drivers repo)))
             (or (and (stringp attr) (cdr (assoc attr drivers)))
                 (cdr (assoc "default" drivers)))))))

(defun ngit-userdiff-binary (repo attr)
  "The binary setting, `auto', t or nil, of the driver for ATTR."
  (aref (ngit-userdiff-driver repo attr) 1))

;;;; Hunk headers (xdiff-interface.c ff_regexp, xdiff_set_find_func)

(defun ngit-userdiff--isspace-p (c)
  "Whether byte C is C-locale isspace."
  (or (= c 32) (and (>= c 9) (<= c 13))))

(defun ngit-userdiff--line-end (rec)
  "Length of REC without its LF or CRLF terminator (ff_regexp)."
  (let ((len (length rec)))
    (if (and (> len 0) (= (aref rec (1- len)) ?\n))
        (if (and (> len 1) (= (aref rec (- len 2)) ?\r)) (- len 2) (1- len))
      len)))

(defun ngit-userdiff--trimmed (line start end)
  "LINE from START to END cut to the header size, trailing space removed."
  (let ((end (min end (+ start ngit-xdiff--func-buf-size))))
    (while (and (> end start) (ngit-userdiff--isspace-p (aref line (1- end))))
      (setq end (1- end)))
    (substring line start end)))

(defun ngit-userdiff--ff-match (exprs line)
  "Function name of LINE by the compiled EXPRS (NEGATED . REGEXP), or nil."
  (let ((hit nil) (negated nil))
    (while (and exprs (not hit) (not negated))
      (when (ngit-ere-search (cdar exprs) line)
        (if (caar exprs) (setq negated t)
          (setq hit (cdar exprs))))
      (setq exprs (cdr exprs)))
    (when hit
      ;; Group 1 when it took part, else the whole match.
      (let ((i (if (match-beginning 1) 1 0)))
        (ngit-userdiff--trimmed line (match-beginning i) (match-end i))))))

(defun ngit-userdiff--compile-ff (driver)
  "Compile DRIVER's hunk-header patterns as xdiff_set_find_func."
  (let* ((lines (split-string (aref driver 2) "\n")) (exprs nil))
    (while lines
      (let* ((line (car lines)) (negated (string-prefix-p "!" line))
             (expr (if negated (substring line 1) line)))
        (when (and negated (null (cdr lines)))
          (ngit--die "fatal: Last expression must not be negated: %s" line))
        (push (cons negated
                    (condition-case nil
                        (ngit-ere-compile expr (aref driver 3) (aref driver 4) nil)
                      (ngit-ere-error
                       (ngit--die "fatal: Invalid regexp to look for hunk header: %s"
                                  expr))))
              exprs))
      (setq lines (cdr lines)))
    (let ((exprs (nreverse exprs)))
      (lambda (rec)
        (let* ((len (ngit-userdiff--line-end rec))
               (line (if (= len (length rec)) rec (substring rec 0 len))))
          (ngit-userdiff--ff-match exprs line))))))

(defun ngit-userdiff-matcher (driver)
  "Hunk-header function of DRIVER, compiled once, or nil without a pattern."
  (when (aref driver 2)
    (or (aref driver 6)
        (aset driver 6 (ngit-userdiff--compile-ff driver)))))

(defun ngit-userdiff-find-func (repo attr-a attr-b)
  "Hunk-header function for a pair with diff attributes ATTR-A and ATTR-B.
The old side's driver wins when it has a pattern (diff.c builtin_diff)."
  (or (ngit-userdiff-matcher (ngit-userdiff-driver repo attr-a))
      (ngit-userdiff-matcher (ngit-userdiff-driver repo attr-b))))

;;;; Word regexes (diff.c init_diff_words_data)

(defun ngit-userdiff-word-regex (repo attr-a attr-b)
  "Word regex of the driver of the old side, else of the new side, or nil.
ATTR-A and ATTR-B are the diff attributes of the two sides."
  (or (aref (ngit-userdiff-driver repo attr-a) 5)
      (aref (ngit-userdiff-driver repo attr-b) 5)))

(provide 'ngit-userdiff)

;;; ngit-userdiff.el ends here
