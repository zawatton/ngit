;;; ngit-ere.el --- POSIX BRE/ERE to Emacs regexp translation -*- lexical-binding: t; -*-

;;; Commentary:

;; git compiles userdiff patterns with regcomp (xdiff-interface.c
;; xdiff_set_find_func, diff.c init_diff_words_data), which is glibc's POSIX
;; matcher.  This module parses a pattern the way glibc's regcomp.c does
;; (parse_reg_exp, parse_branch, parse_expression, parse_dup_op and
;; parse_bracket_exp), so that valid and invalid patterns agree with git, and
;; emits an equivalent Emacs regexp for the native matcher.  The parse tree is
;; also what `ngit-ere-longest' matches POSIX leftmost-longest on.
;;
;; Tree nodes: (char . C) (any) (set NEG ITEMS) (anchor KIND) (group N SUB)
;; (cat NODE...) (alt NODE...) (rep SUB MIN MAX) (backref N) (empty).  A set
;; item is a character, a (LO . HI) range or a class symbol.
;;
;; Subjects are unibyte records.  In a UTF-8 locale glibc matches whole
;; characters and rejects invalid bytes; see `ngit-ere-utf8-p'.

;;; Code:

(declare-function ngit-ere-longest--adjust "ngit-ere-longest" (re string))
(declare-function ngit-ere-vm-search "ngit-ere-vm" (re subj from longest))
(declare-function ngit-ere-ctype-ranges "ngit-ere-ctype" (class))

(define-error 'ngit-ere-error "Invalid regular expression")

(defconst ngit-ere--dup-max 32767
  "RE_DUP_MAX of glibc: the largest interval bound regcomp accepts.")

(defconst ngit-ere--class-names
  '("alnum" "alpha" "blank" "cntrl" "digit" "graph" "lower" "print"
    "punct" "space" "upper" "xdigit")
  "Class names regcomp accepts inside [:...:] (build_charclass).")

(defconst ngit-ere--ascii-classes
  '((alpha (65 . 90) (97 . 122)) (digit (48 . 57))
    (alnum (48 . 57) (65 . 90) (97 . 122))
    (upper (65 . 90)) (lower (97 . 122)) (space (9 . 13) (32 . 32))
    (blank (9 . 9) (32 . 32)) (cntrl (0 . 31) (127 . 127))
    (print (32 . 126)) (graph (33 . 126))
    (punct (33 . 47) (58 . 64) (91 . 96) (123 . 126))
    (xdigit (48 . 57) (65 . 70) (97 . 102)))
  "ISO C \"C\" locale ranges of each character class, as ctype.h defines them.")

(defun ngit-ere--err (message)
  "Signal a pattern error with MESSAGE, glibc's regerror text."
  (signal 'ngit-ere-error (list message)))

;;;; Tokens (regcomp.c peek_token)

;; Parser state: [PATTERN INDEX LENGTH ERE TOKEN-TYPE TOKEN-VALUE NGROUPS
;; COMPLETED-BACKREFS].

(defun ngit-ere--escape-token (ere c)
  "Token (TYPE VALUE 2) for the backslash escape of C; ERE selects the syntax."
  (cond
   ((= c ?|) (if ere (list 'char c 2) (list 'alt nil 2)))
   ((and (>= c ?1) (<= c ?9)) (list 'backref (- c ?0) 2))
   ((= c ?<) (list 'anchor 'wbeg 2))
   ((= c ?>) (list 'anchor 'wend 2))
   ((= c ?b) (list 'anchor 'wordb 2))
   ((= c ?B) (list 'anchor 'nwordb 2))
   ((= c ?`) (list 'anchor 'bos 2))
   ((= c ?') (list 'anchor 'eos 2))
   ((= c ?w) (list 'set '(set nil (alnum 95)) 2))
   ((= c ?W) (list 'set '(set t (alnum 95)) 2))
   ((= c ?s) (list 'set '(set nil (space)) 2))
   ((= c ?S) (list 'set '(set t (space)) 2))
   ((= c ?\() (if ere (list 'char c 2) (list 'open nil 2)))
   ((= c ?\)) (if ere (list 'char c 2) (list 'close nil 2)))
   ((= c ?+) (if ere (list 'char c 2) (list 'plus nil 2)))
   ((= c ??) (if ere (list 'char c 2) (list 'quest nil 2)))
   ((= c ?{) (if ere (list 'char c 2) (list 'open-dup nil 2)))
   ((= c ?}) (if ere (list 'char c 2) (list 'close-dup nil 2)))
   (t (list 'char c 2))))

(defun ngit-ere--dollar-token (st pos ere)
  "Token for a `$' at POS: an anchor, or a literal in a BRE middle."
  (if (or ere (= (1+ pos) (aref st 2))
          (memq (car (ngit-ere--token-at st (1+ pos) nil)) '(alt close)))
      (list 'anchor 'eol 1)
    (list 'char ?$ 1)))

(defun ngit-ere--plain-token (st pos c caret)
  "Token for the unescaped byte C at POS; CARET allows a BRE `^' anchor."
  (let ((ere (aref st 3)))
    (cond
     ((= c ?|) (if ere (list 'alt nil 1) (list 'char c 1)))
     ((= c ?*) (list 'star nil 1))
     ((= c ?+) (if ere (list 'plus nil 1) (list 'char c 1)))
     ((= c ??) (if ere (list 'quest nil 1) (list 'char c 1)))
     ((= c ?{) (if ere (list 'open-dup nil 1) (list 'char c 1)))
     ((= c ?}) (if ere (list 'close-dup nil 1) (list 'char c 1)))
     ((= c ?\() (if ere (list 'open nil 1) (list 'char c 1)))
     ((= c ?\)) (if ere (list 'close nil 1) (list 'char c 1)))
     ((= c ?\[) (list 'bracket nil 1))
     ((= c ?.) (list 'period nil 1))
     ((= c ?^) (if (or ere caret (= pos 0)) (list 'anchor 'bol 1)
                 (list 'char c 1)))
     ((= c ?$) (ngit-ere--dollar-token st pos ere))
     (t (list 'char c 1)))))

(defun ngit-ere--token-at (st pos caret)
  "Return (TYPE VALUE LENGTH) of the token at POS; see regcomp.c peek_token."
  (if (>= pos (aref st 2)) (list 'end nil 0)
    (let ((c (aref (aref st 0) pos)))
      (if (/= c ?\\)
          (ngit-ere--plain-token st pos c caret)
        (when (>= (1+ pos) (aref st 2))
          (ngit-ere--err "Trailing backslash"))
        (ngit-ere--escape-token (aref st 3) (aref (aref st 0) (1+ pos)))))))

(defun ngit-ere--fetch (st &optional caret)
  "Consume the next token into ST and return its type (fetch_token)."
  (let ((tok (ngit-ere--token-at st (aref st 1) caret)))
    (aset st 4 (car tok))
    (aset st 5 (cadr tok))
    (aset st 1 (+ (aref st 1) (nth 2 tok)))
    (car tok)))

;;;; Bracket expressions (regcomp.c parse_bracket_exp)

(defun ngit-ere--br-token (st)
  "Bracket-context token (TYPE VALUE LENGTH) at the parser position."
  (let ((i (aref st 1)) (pat (aref st 0)) (len (aref st 2)))
    (if (>= i len) (list 'end nil 0)
      (let ((c (aref pat i)))
        (cond
         ((and (= c ?\[) (< (1+ i) len) (memq (aref pat (1+ i)) '(?. ?= ?:)))
          (list (cdr (assq (aref pat (1+ i))
                           '((?. . open-coll) (?= . open-equiv) (?: . open-class))))
                c 2))
         ((= c ?\]) (list 'close c 1))
         ((= c ?^) (list 'nonmatch c 1))
         ((= c ?-) (list 'range c 1))
         (t (list 'char c 1)))))))

(defun ngit-ere--br-symbol (st type)
  "Parse the name of a [. .], [= =] or [: :] element; return its element."
  (let* ((pat (aref st 0)) (len (aref st 2)) (pos (aref st 1))
         (delim (cdr (assq type '((open-coll . ?.) (open-equiv . ?=)
                                  (open-class . ?:)))))
         (name nil) (n 0) (done nil))
    (while (not done)
      (when (or (>= pos len) (>= n 32)) (ngit-ere--err "Unmatched [, [^, [:, [., or [="))
      (let ((ch (aref pat pos)))
        (setq pos (1+ pos))
        (when (>= pos len) (ngit-ere--err "Unmatched [, [^, [:, [., or [="))
        (if (and (= ch delim) (= (aref pat pos) ?\]))
            (setq done t pos (1+ pos))
          (push ch name) (setq n (1+ n)))))
    (aset st 1 pos)
    (setq name (nreverse name))
    (if (eq type 'open-class)
        (let ((s (apply #'string name)))
          (unless (member s ngit-ere--class-names)
            (ngit-ere--err "Invalid character class name"))
          (cons 'class (intern s)))
      (unless (= n 1) (ngit-ere--err "Invalid collation character"))
      (cons (if (eq type 'open-coll) 'char 'equiv) (car name)))))

(defun ngit-ere--br-element (st tok accept-hyphen)
  "Consume bracket element TOK and return (KIND . VALUE)."
  (when (eq (car tok) 'end) (ngit-ere--err "Unmatched [, [^, [:, [., or [="))
  (aset st 1 (+ (aref st 1) (nth 2 tok)))
  (cond
   ((memq (car tok) '(open-coll open-equiv open-class))
    (ngit-ere--br-symbol st (car tok)))
   (t
    (when (and (eq (car tok) 'range) (not accept-hyphen)
               (not (eq (car (ngit-ere--br-token st)) 'close)))
      (ngit-ere--err "Invalid range end"))
    (cons 'char (cadr tok)))))

(defun ngit-ere--br-range (start end)
  "Item for the range START-END, or an error as build_range_exp."
  (unless (and (eq (car start) 'char) (eq (car end) 'char)
               (<= (cdr start) (cdr end)))
    (ngit-ere--err "Invalid range end"))
  ;; glibc's C.UTF-8 collates through tables that lack multibyte range
  ;; endpoints: regcomp reports an error (measured against the system
  ;; regcomp; a single-byte locale accepts them).
  (when (and (ngit-ere-utf8-p) (or (> (cdr start) 127) (> (cdr end) 127)))
    (ngit-ere--err "Invalid collation character"))
  (cons (cdr start) (cdr end)))

(defun ngit-ere--br-item (elem)
  "Set item for the single bracket element ELEM."
  (cdr elem))

(defun ngit-ere--br-step (st tok first)
  "Parse one element or range starting at TOK; return (ITEM . NEXT-TOKEN)."
  (let* ((start (ngit-ere--br-element st tok first))
         (next (ngit-ere--br-token st)) (end nil) (item nil))
    (when (and (eq (car start) 'char) (eq (car next) 'range))
      (aset st 1 (+ (aref st 1) (nth 2 next)))
      (let ((after (ngit-ere--br-token st)))
        (if (eq (car after) 'close)
            ;; A final `-' is an ordinary character.
            (progn (aset st 1 (- (aref st 1) (nth 2 next)))
                   (setq next (list 'char ?- 1)))
          (setq end (ngit-ere--br-element st after t)
                next (ngit-ere--br-token st)))))
    (setq item (if end (ngit-ere--br-range start end) (ngit-ere--br-item start)))
    (cons item next)))

(defun ngit-ere--parse-bracket (st)
  "Parse a bracket expression after its `['; return a (set NEG ITEMS) node."
  (let ((tok (ngit-ere--br-token st)) (neg nil) (items nil) (first t) (done nil))
    (when (eq (car tok) 'nonmatch)
      (setq neg t)
      (aset st 1 (+ (aref st 1) (nth 2 tok)))
      (setq tok (ngit-ere--br-token st)))
    (when (eq (car tok) 'close) (setq tok (list 'char ?\] 1)))
    (while (not done)
      (let ((step (ngit-ere--br-step st tok first)))
        (setq first nil)
        (push (car step) items)
        (setq tok (cdr step))
        (cond ((eq (car tok) 'end) (ngit-ere--err "Unmatched [, [^, [:, [., or [="))
              ((eq (car tok) 'close) (setq done t)))))
    (aset st 1 (+ (aref st 1) (nth 2 tok)))
    (list 'set neg (nreverse items))))

;;;; Expressions (regcomp.c parse_*)

(defun ngit-ere--cat (nodes)
  "Concatenation of NODES, simplified."
  (cond ((null nodes) '(empty))
        ((null (cdr nodes)) (car nodes))
        (t (cons 'cat nodes))))

(defun ngit-ere--fetch-number (st)
  "Read an interval bound (regcomp.c fetch_number): -1 none, -2 invalid."
  (let ((num -1) (done nil))
    (while (not done)
      (ngit-ere--fetch st)
      (let ((ty (aref st 4)) (c (aref st 5)))
        (cond
         ((eq ty 'end) (setq num -2 done t))
         ((or (eq ty 'close-dup) (and (eq ty 'char) (eql c ?,))) (setq done t))
         ((or (not (eq ty 'char)) (< c ?0) (> c ?9) (= num -2)) (setq num -2))
         (t (setq num (if (= num -1) (- c ?0)
                        (min (1+ ngit-ere--dup-max) (+ (* num 10) (- c ?0)))))))))
    num))

(defun ngit-ere--interval (st)
  "Parse `{m,n}' after its opening token; return (MIN . MAX), MAX nil if open."
  (let ((start (ngit-ere--fetch-number st)) end)
    (when (= start -1)
      (if (and (eq (aref st 4) 'char) (eql (aref st 5) ?,))
          (setq start 0)
        (ngit-ere--err "Invalid content of \\{\\}")))
    (when (/= start -2)
      (setq end (cond ((eq (aref st 4) 'close-dup) start)
                      ((and (eq (aref st 4) 'char) (eql (aref st 5) ?,))
                       (ngit-ere--fetch-number st))
                      (t -2))))
    (when (or (= start -2) (eql end -2))
      (ngit-ere--err (if (eq (aref st 4) 'end) "Unmatched { or \\{"
                       "Invalid content of \\{\\}")))
    (when (or (and (/= end -1) (> start end)) (not (eq (aref st 4) 'close-dup)))
      (ngit-ere--err "Invalid content of \\{\\}"))
    (when (> (if (= end -1) start end) ngit-ere--dup-max)
      (ngit-ere--err "Regular expression too big"))
    (cons start (if (= end -1) nil end))))

(defun ngit-ere--parse-dup (st node)
  "Apply the repetition operator at the current token to NODE."
  (let* ((type (aref st 4))
         (bounds (cond ((eq type 'star) (cons 0 nil))
                       ((eq type 'plus) (cons 1 nil))
                       ((eq type 'quest) (cons 0 1))
                       (t (ngit-ere--interval st)))))
    (ngit-ere--fetch st)
    (if (or (equal node '(empty)) (and (eql (car bounds) 0) (eql (cdr bounds) 0)))
        '(empty)
      (list 'rep node (car bounds) (cdr bounds)))))

(defun ngit-ere--literal-op-char (type)
  "Character of the repetition token TYPE when it starts an expression."
  (cdr (assq type '((star . ?*) (plus . ?+) (quest . ??)))))

(defun ngit-ere--parse-atom (st nest)
  "Parse the atom at the current token and fetch the next token."
  (let ((type (aref st 4)) (val (aref st 5)) (ere (aref st 3)) node)
    (cond
     ((eq type 'char) (setq node (cons 'char val)))
     ((eq type 'open) (setq node (ngit-ere--parse-sub st (1+ nest))))
     ((eq type 'bracket) (setq node (ngit-ere--parse-bracket st)))
     ((eq type 'period) (setq node '(any)))
     ((eq type 'set) (setq node val))
     ((eq type 'backref)
      (unless (/= 0 (logand (aref st 7) (ash 1 (1- val))))
        (ngit-ere--err "Invalid back reference"))
      (setq node (list 'backref val)))
     ((eq type 'open-dup)
      (ngit-ere--err "Invalid preceding regular expression"))
     ((memq type '(star plus quest))
      (when ere (ngit-ere--err "Invalid preceding regular expression"))
      (setq node (cons 'char (ngit-ere--literal-op-char type))))
     ((eq type 'close)
      (unless ere (ngit-ere--err "Unmatched ) or \\)"))
      (setq node (cons 'char ?\))))
     ((eq type 'close-dup) (setq node (cons 'char ?\})))
     (t (ngit-ere--err "Invalid regular expression")))
    (ngit-ere--fetch st)
    node))

(defun ngit-ere--parse-expression (st nest)
  "Parse one expression with its repetitions (regcomp.c parse_expression)."
  (let ((type (aref st 4)) node)
    (cond
     ((memq type '(alt end)) '(empty))
     ((eq type 'anchor)
      (setq node (list 'anchor (aref st 5)))
      (ngit-ere--fetch st)
      node)
     (t
      (setq node (ngit-ere--parse-atom st nest))
      (while (memq (aref st 4) '(star plus quest open-dup))
        (setq node (ngit-ere--parse-dup st node))
        ;; POSIX BRE forbids a repetition directly after a repetition.
        (when (and (not (aref st 3)) (memq (aref st 4) '(star open-dup)))
          (ngit-ere--err "Invalid preceding regular expression")))
      node))))

(defun ngit-ere--branch-continues-p (st nest)
  "Whether the current token continues a branch at depth NEST."
  (and (not (memq (aref st 4) '(alt end)))
       (or (= nest 0) (not (eq (aref st 4) 'close)))))

(defun ngit-ere--parse-branch (st nest)
  "Parse a concatenation of expressions."
  (let ((nodes (list (ngit-ere--parse-expression st nest))))
    (while (ngit-ere--branch-continues-p st nest)
      (push (ngit-ere--parse-expression st nest) nodes))
    (ngit-ere--cat (nreverse nodes))))

(defun ngit-ere--parse-reg-exp (st nest)
  "Parse alternatives of branches."
  (let ((branches (list (ngit-ere--parse-branch st nest))))
    (while (eq (aref st 4) 'alt)
      (ngit-ere--fetch st t)
      (push (if (ngit-ere--branch-continues-p st nest)
                (ngit-ere--parse-branch st nest)
              '(empty))
            branches))
    (if (cdr branches) (cons 'alt (nreverse branches)) (car branches))))

(defun ngit-ere--parse-sub (st nest)
  "Parse a group whose opening token was just read."
  (let ((n (aset st 6 (1+ (aref st 6)))) sub)
    (ngit-ere--fetch st t)
    (setq sub (if (eq (aref st 4) 'close) '(empty)
                (ngit-ere--parse-reg-exp st nest)))
    (unless (eq (aref st 4) 'close)
      (ngit-ere--err "Unmatched ( or \\("))
    (when (<= n 9) (aset st 7 (logior (aref st 7) (ash 1 (1- n)))))
    (list 'group n sub)))

(defun ngit-ere-parse (pattern ere)
  "Parse PATTERN (ERE when non-nil, else BRE); return (TREE . NGROUPS).
Signal `ngit-ere-error' when glibc's regcomp rejects it."
  (let ((st (vector pattern 0 (length pattern) ere nil nil 0 0)))
    (ngit-ere--fetch st t)
    (let ((tree (ngit-ere--parse-reg-exp st 0)))
      (unless (eq (aref st 4) 'end) (ngit-ere--err "Invalid regular expression"))
      (cons tree (aref st 6)))))

;;;; Character sets

(defvar ngit-ere--flags (vector nil nil nil 'byte)
  "Dynamic [ICASE NEWLINE STRICT MODE] while a tree is emitted or matched.
MODE is `byte' (a single-byte locale: bytes are characters), `ascii' (a
UTF-8 locale, subject known to be ASCII) or `wide' (a UTF-8 locale, subject
decoded into characters; invalid bytes become eight-bit characters that no
`.' or negated set matches, as regexec treats them).")

(defconst ngit-ere--eight-bit-min #x3fff80
  "First of the eight-bit characters decoded from bytes that are not UTF-8.")

(defun ngit-ere--wide-p ()
  "Whether the tree is being handled in `wide' mode."
  (eq (aref ngit-ere--flags 3) 'wide))

(defun ngit-ere--char-text (c)
  "Text of character C in the current mode; bytes above 127 stay unibyte."
  (if (ngit-ere--wide-p) (string c) (unibyte-string c)))

(defun ngit-ere--class-ranges (class icase)
  "Ranges of CLASS; with ICASE upper and lower mean alpha (build_charclass).
In `wide' mode the non-ASCII members come from `ngit-ere-ctype'."
  (let ((class (if (and icase (memq class '(upper lower))) 'alpha class)))
    (append (cdr (assq class ngit-ere--ascii-classes))
            (when (ngit-ere--wide-p)
              (require 'ngit-ere-ctype)
              (ngit-ere-ctype-ranges class)))))

(defun ngit-ere--case-variants (c)
  "Characters that differ from C only by simple case mapping."
  (let ((u (upcase c)) (d (downcase c)) out)
    (dolist (x (list u d)) (when (and (integerp x) (/= x c) (not (memq x out))) (push x out)))
    out))

(defun ngit-ere--add-case-variants (ranges)
  "RANGES plus the case variants of the characters of its small ranges.
Large ranges (character classes) are closed under case already; Emacs'
own case folding of such a range takes tens of seconds to compile."
  (let ((out (copy-sequence ranges)))
    (dolist (r ranges)
      (when (<= (- (cdr r) (car r)) 512)
        (let ((c (car r)))
          (while (<= c (cdr r))
            (dolist (v (ngit-ere--case-variants c)) (push (cons v v) out))
            (setq c (1+ c))))))
    out))

(defun ngit-ere--set-ranges (items icase)
  "Sorted, merged (LO . HI) ranges for set ITEMS."
  (let (ranges merged)
    (dolist (it items)
      (cond ((integerp it) (push (cons it it) ranges))
            ((consp it) (push it ranges))
            (t (dolist (r (ngit-ere--class-ranges it icase)) (push r ranges)))))
    (when (eq icase 'explicit) (setq ranges (ngit-ere--add-case-variants ranges)))
    (dolist (r (sort ranges (lambda (a b) (< (car a) (car b)))))
      (if (and merged (<= (car r) (1+ (cdar merged))))
          (when (> (cdr r) (cdar merged)) (setcdr (car merged) (cdr r)))
        (push (cons (car r) (cdr r)) merged)))
    (nreverse merged)))

(defun ngit-ere--bracket-piece (lo hi)
  "Bracket text for the range LO-HI; LO and HI are not `]', `^' or `-'.
Text is built unibyte: a byte above 127 must stay one raw byte."
  (cond ((= lo hi) (ngit-ere--char-text lo))
        ((= hi (1+ lo)) (concat (ngit-ere--char-text lo) (ngit-ere--char-text hi)))
        (t (concat (ngit-ere--char-text lo) "-" (ngit-ere--char-text hi)))))

(defun ngit-ere--split-special (ranges)
  "Split RANGES into (SPECIAL-CHARS . PLAIN-RANGES) around `]', `^' and `-'."
  (let (special plain)
    (dolist (r ranges)
      (let ((lo (car r)) (hi (cdr r)))
        (dolist (sp '(?\] ?^ ?-))
          (when (and (<= lo sp) (<= sp hi))
            (push sp special)
            (cond ((= lo hi) (setq lo 1 hi 0))
                  ((= lo sp) (setq lo (1+ lo)))
                  ((= hi sp) (setq hi (1- hi)))
                  (t (push (cons lo (1- sp)) plain) (setq lo (1+ sp)))))
          )
        (when (<= lo hi) (push (cons lo hi) plain))))
    (cons special (sort plain (lambda (a b) (< (car a) (car b)))))))

(defun ngit-ere--bracket (ranges neg extra)
  "Emacs bracket text for RANGES; NEG negates; EXTRA is appended as is."
  (let* ((split (ngit-ere--split-special ranges))
         (special (car split))
         (body (concat (if (memq ?\] special) "]" "")
                       (mapconcat (lambda (r) (ngit-ere--bracket-piece (car r) (cdr r)))
                                  (cdr split) "")
                       extra
                       (if (memq ?^ special) "^" "")
                       (if (memq ?- special) "-" ""))))
    (cond ((and (string= body "^") (not neg)) "\\^")
          ((and (string= body "") (not neg)) "\\`a\\`")
          ((string= body "") "\\(?:.\\|\n\\)")
          (t (concat "[" (if neg "^" "")
                     ;; A leading `^' would negate the set; move it away.
                     (if (and (not neg) (string-prefix-p "^" body) (> (length body) 1))
                         (concat (substring body 1) "^") body)
                     "]")))))

(defun ngit-ere--clip-ascii (ranges)
  "RANGES cut to the ASCII characters, for a subject known to be ASCII."
  (let (out)
    (dolist (r ranges)
      (when (<= (car r) 127) (push (cons (car r) (min (cdr r) 127)) out)))
    (nreverse out)))

(defun ngit-ere--emit-set (node newline)
  "Emacs text for set NODE; NEWLINE is REG_NEWLINE."
  (let* ((neg (nth 1 node)) (mode (aref ngit-ere--flags 3))
         (ranges (ngit-ere--set-ranges (nth 2 node) (aref ngit-ere--flags 0))))
    (when (eq mode 'ascii) (setq ranges (ngit-ere--clip-ascii ranges)))
    (when neg
      (when newline (push (cons ?\n ?\n) ranges))
      (when (eq mode 'wide)
        (push (cons ngit-ere--eight-bit-min #x3fffff) ranges)
        (push (cons #xd800 #xdfff) ranges))
      (setq ranges (ngit-ere--set-ranges ranges nil)))
    (ngit-ere--bracket ranges neg "")))

;;;; Emission

(defun ngit-ere--atomic-p (node)
  "Whether NODE emits a single Emacs regexp atom."
  (memq (car node) '(char any set group backref)))

(defun ngit-ere--emit-any ()
  "Text for `.': any byte but NUL (RE_DOT_NOT_NULL), and but LF under REG_NEWLINE.
The fast form `.' leaves NUL matchable and, without REG_NEWLINE, LF
unmatchable; callers use the strict form for subjects holding NUL and
only ever match LF-free records without REG_NEWLINE."
  (cond ((ngit-ere--wide-p)
         (concat "[^\0" (if (aref ngit-ere--flags 1) "\n" "")
                 (string #xd800) "-" (string #xdfff)
                 (string ngit-ere--eight-bit-min) "-" (string #x3fffff) "]"))
        ((aref ngit-ere--flags 2)
         (if (aref ngit-ere--flags 1) "[^\0\n]" "[^\0]"))
        (t ".")))

(defun ngit-ere--emit-rep (node)
  "Text for repetition NODE."
  (let* ((sub (nth 1 node)) (min (nth 2 node)) (max (nth 3 node))
         (text (ngit-ere--emit sub))
         (atom (if (ngit-ere--atomic-p sub) text (concat "\\(?:" text "\\)"))))
    (cond ((and (= min 0) (null max)) (concat atom "*"))
          ((and (= min 1) (null max)) (concat atom "+"))
          ((and (= min 0) (eql max 1)) (concat atom "?"))
          (t (concat atom "\\{" (number-to-string min)
                     (if (eql max min) "" (concat "," (and max (number-to-string max))))
                     "\\}")))))

(defun ngit-ere--emit-cat (nodes)
  "Text for concatenation NODES; `^' and `$' must open and close it."
  (let ((i 0) (n (length nodes)) (out nil))
    (dolist (nd nodes)
      (push (if (eq (car nd) 'anchor)
                (ngit-ere--emit-anchor (nth 1 nd) (= i 0) (= i (1- n)))
              (let ((text (ngit-ere--emit nd)))
                (if (eq (car nd) 'alt) (concat "\\(?:" text "\\)") text)))
            out)
      (setq i (1+ i)))
    (apply #'concat (nreverse out))))

(defun ngit-ere--emit-anchor (kind first last)
  "Emacs text for anchor KIND; FIRST and LAST locate it in its branch.
Without REG_NEWLINE `^' and `$' only match at the ends of the subject, which
is what the buffer anchors do; with it Emacs' line anchors serve, but only
where Emacs treats them as anchors."
  (let ((newline (aref ngit-ere--flags 1)))
    (cond ((eq kind 'bos) "\\`")
          ((eq kind 'eos) "\\'")
          ((and (eq kind 'bol) (not newline)) "\\`")
          ((and (eq kind 'eol) (not newline)) "\\'")
          ((and (eq kind 'bol) first) "^")
          ((and (eq kind 'eol) last) "$")
          (t (ngit-ere--err
              (format "unsupported anchor position: %s"
                      (cdr (assq kind '((bol . "^") (eol . "$") (wbeg . "\\<")
                                        (wend . "\\>") (wordb . "\\b")
                                        (nwordb . "\\B"))))))))))

(defun ngit-ere--emit-char (c)
  "Text matching character C; in `ascii' mode a non-ASCII one never matches."
  (cond ((and (> c 127) (eq (aref ngit-ere--flags 3) 'ascii)) "[^\0-\177]")
        ((and (eq (aref ngit-ere--flags 0) 'explicit) (ngit-ere--case-variants c))
         (concat "\\(?:" (regexp-quote (ngit-ere--char-text c))
                 (mapconcat (lambda (v) (concat "\\|" (regexp-quote (ngit-ere--char-text v))))
                            (ngit-ere--case-variants c) "")
                 "\\)"))
        (t (regexp-quote (ngit-ere--char-text c)))))

(defun ngit-ere--emit (node)
  "Emacs regexp text for NODE."
  (let ((type (car node)))
    (cond
     ((eq type 'char) (ngit-ere--emit-char (cdr node)))
     ((eq type 'empty) "")
     ((eq type 'any) (ngit-ere--emit-any))
     ((eq type 'set) (ngit-ere--emit-set node (aref ngit-ere--flags 1)))
     ((eq type 'anchor) (ngit-ere--emit-anchor (nth 1 node) t t))
     ((eq type 'group)
      (concat "\\(" (ngit-ere--emit (nth 2 node)) "\\)"))
     ((eq type 'backref) (format "\\%d" (nth 1 node)))
     ((eq type 'cat) (ngit-ere--emit-cat (cdr node)))
     ((eq type 'alt) (mapconcat #'ngit-ere--emit (cdr node) "\\|"))
     ((eq type 'rep) (ngit-ere--emit-rep node))
     (t (ngit-ere--err "unsupported pattern")))))

;;;; Locale

(defvar ngit-ere--utf8 'unknown
  "Whether the C library runs in a UTF-8 locale; `unknown' until first asked.")

(defun ngit-ere--locale-name ()
  "Name of LC_CTYPE as setlocale (LC_CTYPE, \"\") would pick it."
  (let ((name nil))
    (dolist (var '("LC_ALL" "LC_CTYPE" "LANG"))
      (let ((v (getenv var)))
        (when (and (not name) v (not (string= v ""))) (setq name v))))
    (or name "C")))

(defun ngit-ere-utf8-p ()
  "Whether git, started in this environment, matches regexps in UTF-8."
  (when (eq ngit-ere--utf8 'unknown)
    (setq ngit-ere--utf8
          (let ((case-fold-search t))
            (and (string-match-p "utf-?8" (ngit-ere--locale-name)) t))))
  ngit-ere--utf8)

;;;; Compiled patterns

;; A compiled pattern is [TREE NGROUPS ICASE NEWLINE REGEXP STRICT-REGEXP
;; LONGEST WIDE-REGEXP NESTED], LONGEST being non-nil when Emacs' first-match
;; choice among alternatives and repetitions may differ from POSIX
;; leftmost-longest, NESTED when a repetition holds another one and Emacs'
;; backtracking matcher can take exponential time (see `ngit-ere-vm').

(defvar ngit-ere--cache (make-hash-table :test 'equal)
  "Compiled patterns by (PATTERN ERE ICASE NEWLINE): each compiles once.")

(defun ngit-ere--emit-tree (tree icase newline strict &optional wide)
  "Emacs regexp text for TREE under the given flags; WIDE selects `wide' mode."
  (let ((ngit-ere--flags (vector icase newline strict
                                 (cond (wide 'wide) ((ngit-ere-utf8-p) 'ascii) (t 'byte)))))
    (ngit-ere--emit tree)))

(defun ngit-ere--tree-has-p (node types)
  "Whether NODE contains a node whose type is in TYPES."
  (or (memq (car node) types)
      (let ((subs (cond ((memq (car node) '(cat alt)) (cdr node))
                        ((eq (car node) 'group) (list (nth 2 node)))
                        ((eq (car node) 'rep) (list (nth 1 node))))))
        (seq-some (lambda (n) (ngit-ere--tree-has-p n types)) subs))))

(defun ngit-ere--end-anchored-p (node newline)
  "Whether every match of NODE must end at the end of the subject."
  (let ((type (car node)))
    (cond ((eq type 'anchor)
           (or (eq (nth 1 node) 'eos) (and (eq (nth 1 node) 'eol) (not newline))))
          ((eq type 'cat) (ngit-ere--end-anchored-p (car (last node)) newline))
          ((eq type 'alt) (seq-every-p (lambda (n) (ngit-ere--end-anchored-p n newline))
                                       (cdr node)))
          ((eq type 'group) (ngit-ere--end-anchored-p (nth 2 node) newline)))))

(defun ngit-ere--needs-longest-p (tree newline)
  "Whether Emacs' match of TREE can end earlier than POSIX's longest match."
  (and (ngit-ere--tree-has-p tree '(alt rep))
       (not (ngit-ere--tree-has-p tree '(backref)))
       (not (ngit-ere--end-anchored-p tree newline))))

;; Emacs' matcher needs time exponential in the record length on nested
;; unbounded repetitions only when the record is long; below this size it is
;; faster than the program-based matcher.
(defconst ngit-ere--vm-min-length 80
  "Record length from which a nested-repetition pattern uses `ngit-ere-vm'.")

(defun ngit-ere--nested-rep-p (node &optional inside)
  "Whether NODE has an unbounded-ish repetition inside another one."
  (let ((type (car node)))
    (cond ((eq type 'rep)
           (let ((many (or (null (nth 3 node)) (> (nth 3 node) 1))))
             (or (and inside many)
                 (ngit-ere--nested-rep-p (nth 1 node) (or inside many)))))
          ((memq type '(cat alt))
           (seq-some (lambda (n) (ngit-ere--nested-rep-p n inside)) (cdr node)))
          ((eq type 'group) (ngit-ere--nested-rep-p (nth 2 node) inside)))))

(defun ngit-ere--native-regexp (tree icase newline)
  "Emacs regexp of TREE, or nil when only `ngit-ere-vm' can match it.
That is the case for word anchors, whose meaning in Emacs depends on the
syntax table, and for line anchors inside a REG_NEWLINE pattern.  A back
reference needs the native matcher, so the error stands for a tree with both."
  (condition-case err
      (ngit-ere--emit-tree tree icase newline nil)
    (ngit-ere-error
     (if (ngit-ere--tree-has-p tree '(backref)) (signal (car err) (cdr err)) nil))))

(defun ngit-ere-compile (pattern ere &optional icase newline)
  "Compile PATTERN (ERE when non-nil, else BRE).
ICASE is REG_ICASE, NEWLINE REG_NEWLINE.  Signal `ngit-ere-error' for a
pattern regcomp rejects or this module cannot match faithfully."
  (let* ((pattern (cond ((and (ngit-ere-utf8-p) (not (multibyte-string-p pattern)))
                         (decode-coding-string pattern 'utf-8))
                        ((and (not (ngit-ere-utf8-p)) (multibyte-string-p pattern))
                         (encode-coding-string pattern 'utf-8))
                        (t pattern)))
         (key (list pattern ere icase newline))
         (hit (gethash key ngit-ere--cache)))
    (or hit
        (let* ((parsed (ngit-ere-parse pattern ere))
               (re (vector (car parsed) (cdr parsed) icase newline
                           (ngit-ere--native-regexp (car parsed) icase newline)
                           nil (ngit-ere--needs-longest-p (car parsed) newline) nil
                           (ngit-ere--nested-rep-p (car parsed)))))
          (puthash key re ngit-ere--cache)))))

(defun ngit-ere-regexp (re &optional strict wide)
  "Emacs regexp of compiled RE; STRICT keeps `.' from matching NUL.
WIDE gives the form for a subject decoded from UTF-8 (always strict)."
  (cond (wide (or (aref re 7)
                  ;; Case is folded by the pattern itself: see `ngit-ere--add-case-variants'.
                  (aset re 7 (ngit-ere--emit-tree (aref re 0) (and (aref re 2) 'explicit)
                                                  (aref re 3) t t))))
        ((not strict) (aref re 4))
        (t (or (aref re 5)
               (aset re 5 (ngit-ere--emit-tree (aref re 0) (aref re 2) (aref re 3) t))))))

(defun ngit-ere--ascii-p (string)
  "Whether the unibyte STRING holds only ASCII bytes."
  (let ((i 0) (n (length string)))
    (while (and (< i n) (< (aref string i) 128)) (setq i (1+ i)))
    (= i n)))

(defun ngit-ere--wide-subject-p (string)
  "Whether STRING must be decoded to match as a UTF-8 locale does."
  (and (ngit-ere-utf8-p) (not (multibyte-string-p string))
       (not (ngit-ere--ascii-p string))))

(defun ngit-ere--bytes-before (decoded index)
  "Bytes the first INDEX characters of DECODED had before decoding."
  (length (encode-coding-string (substring decoded 0 index) 'utf-8)))

(defun ngit-ere--match-data-to-bytes (decoded)
  "Rewrite the match data from character indices of DECODED to byte offsets."
  (set-match-data
   (mapcar (lambda (i) (and i (ngit-ere--bytes-before decoded i))) (match-data))))

(defun ngit-ere--search-vm (re subject start)
  "Match RE in SUBJECT from START with `ngit-ere-vm'; `unsupported' if it cannot."
  (require 'ngit-ere-vm)
  (ngit-ere-vm-search re subject start (aref re 6)))

(defun ngit-ere-prepare (string)
  "The subject to hand to `ngit-ere-search-in' for the unibyte STRING.
In a UTF-8 locale a non-ASCII STRING is decoded, so that a match takes whole
characters and invalid bytes never match as regexec does."
  (if (ngit-ere--wide-subject-p string) (decode-coding-string string 'utf-8) string))

(defun ngit-ere-search-in (re subject from)
  "Match RE in the prepared SUBJECT from index FROM, POSIX leftmost-longest.
Return the match start or nil; the match data holds indices into SUBJECT.
Emacs' matcher takes the first alternative that succeeds; when RE can
differ, the match is redone with the end `ngit-ere-longest-end' finds so that
the extent, and the groups chosen under it, are those of regexec.  A pattern
with nested repetitions is matched by `ngit-ere-vm' on a long SUBJECT, where
Emacs' matcher could take exponential time."
  (let* ((wide (multibyte-string-p subject))
         (case-fold-search (and (aref re 2) (not wide)))
         (found 'unsupported))
    (when (or (null (aref re 4))
              (and (aref re 8) (>= (length subject) ngit-ere--vm-min-length)))
      (setq found (ngit-ere--search-vm re subject from)))
    (when (and (eq found 'unsupported) (null (aref re 4)))
      (ngit-ere--err "regular expression too big"))
    (when (eq found 'unsupported)
      ;; The fast `.' matches neither LF (needed without REG_NEWLINE) nor
      ;; only non-NUL bytes; the strict form is right for both subjects.
      (setq found (string-match (ngit-ere-regexp re (and (not wide)
                                                         (or (string-search "\0" subject)
                                                             (and (not (aref re 3))
                                                                  (string-search "\n" subject)))
                                                         t)
                                                 wide)
                                subject from))
      (when (and found (aref re 6))
        (require 'ngit-ere-longest)
        (setq found (ngit-ere-longest--adjust re subject))))
    (and found (match-beginning 0))))

(defun ngit-ere-search (re string &optional start)
  "Match RE in the unibyte STRING from byte START (default 0), leftmost-longest.
Return the match start, or nil, and leave the match data set (byte offsets)."
  (let* ((subject (ngit-ere-prepare string))
         (wide (not (eq subject string)))
         (from (cond ((null start) 0)
                     (wide (length (decode-coding-string (substring string 0 start) 'utf-8)))
                     (t start)))
         (found (ngit-ere-search-in re subject from)))
    (when (and found wide) (ngit-ere--match-data-to-bytes subject))
    found))

(provide 'ngit-ere)

;;; ngit-ere.el ends here
