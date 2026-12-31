;;; ngit-grep-options.el --- Additional grep modes -*- lexical-binding: t; -*-

(require 'ngit-grep)
(require 'ngit-cli-options)
(require 'ngit-ls-files)

(declare-function ngit-submodule-walk-file "ngit-submodule-walk" (sub entry))
(declare-function ngit-submodule-walk-index "ngit-submodule-walk" (repo path prefix))
(declare-function ngit-submodule-walk-tree "ngit-submodule-walk" (repo path name commit tree-files))

(defvar ngit-grep--pager-paths nil)
(defvar ngit-grep--previous-output nil)
(defvar ngit-grep--pcre-patterns nil)

(declare-function ptr-call "ext:nelisp" (addr a b c d e f))
(declare-function ptr-read-bytes "ext:nelisp" (addr size))
(declare-function ptr-read-u32 "ext:nelisp" (addr offset))
(declare-function ptr-write-bytes "ext:nelisp" (addr bytes))
(declare-function ptr-write-u32 "ext:nelisp" (addr offset value))
(declare-function ptr-write-u64 "ext:nelisp" (addr offset value))
(declare-function ngit-diff--conversion "ngit-diff" (repo path mode))
(declare-function ngit-diff-helper-convert "ngit-diff-helper"
                  (repo conversion path mode data bin &optional worktree))
(declare-function ngit-diff-parallel--cpus "ngit-diff-parallel" ())
(declare-function ngit-diff-parallel--texts "ngit-diff-parallel"
                  (fn items &optional prewarm own workers))

(declare-function ngit-userdiff-find-func "ngit-userdiff" (repo attr-a attr-b))

(defun ngit-grep--term ()
  "Read one term of the pattern expression; nil when none starts here."
  (let ((a (car ngit-grep--tokens)))
    (cond ((integerp a) (pop ngit-grep--tokens))
          ((eq a 'not)
           (pop ngit-grep--tokens)
           (list 'not (or (ngit-grep--term)
                          (ngit--die "fatal: --not not followed by pattern expression"))))
          ((eq a 'open)
           (pop ngit-grep--tokens)
           (let ((expr (ngit-grep--or)))
             (unless (eq (pop ngit-grep--tokens) 'close)
               (ngit--die "fatal: unmatched ( for expression group"))
             (or expr (ngit--die "fatal: unmatched ( for expression group"))))
          ((eq a 'and) (ngit--die "fatal: --and not preceded by pattern expression")))))

(defun ngit-grep--and ()
  (let ((a (ngit-grep--term)))
    (while (and a (eq (car ngit-grep--tokens) 'and))
      (pop ngit-grep--tokens)
      (setq a (list 'and a (or (ngit-grep--term)
                               (ngit--die "fatal: --and not followed by pattern expression")))))
    a))

(defun ngit-grep--or ()
  (let ((a (ngit-grep--and)) b)
    (while (and a (setq b (ngit-grep--and)))
      (setq a (list 'or a b)))
    a))

(defun ngit-grep--expression ()
  "Read the whole pattern expression."
  (let ((expr (ngit-grep--or)) (left (car ngit-grep--tokens)))
    (when left
      (ngit--die "fatal: incomplete pattern expression group: %s"
                 (cdr (assq left '((and . "--and") (not . "--not") (open . "(") (close . ")"))))))
    expr))

(defun ngit-grep--lookahead-p (expr)
  (or (integerp expr)
      (and (eq (car expr) 'or) (ngit-grep--lookahead-p (cadr expr))
           (ngit-grep--lookahead-p (nth 2 expr)))))

(defun ngit-grep--literal-line-p (line literals expr word)
  (let ((mask 0) (bit 1))
    (dolist (pat literals)
      (let ((hit (string-search pat line)))
        (when word
          (while (and hit (not (ngit-grep--word-boundaries-p line hit (+ hit (length pat)))))
            (setq hit (string-search pat line (1+ hit)))))
        (when hit (setq mask (logior mask bit))))
      (setq bit (ash bit 1)))
    (ngit-grep--eval expr mask)))

(defun ngit-grep--regexp-match (pattern line pos word)
  (catch 'found
    (while (and (<= pos (length line)) (string-match pattern line pos))
      (let ((begin (match-beginning 0)) (end (match-end 0)))
        (when (or (not word) (and (< begin end) (ngit-grep--word-boundaries-p line begin end)))
          (throw 'found (cons begin end)))
        (setq pos (1+ begin))))
    nil))

(defun ngit-grep--masks (data lines patterns word &optional literals)
  "Mark pattern hits by line, searching each regexp over DATA only once."
  (let* ((n (length lines)) (starts (make-vector (1+ n) 0))
         (masks (make-vector n 0)) (offset 0) (bit 1))
    (dotimes (i n)
      (aset starts i offset) (setq offset (+ offset (length (aref lines i)) 1)))
    (aset starts n (1+ (length data)))
    (dolist (pat (or literals patterns))
      (let ((pos 0) (line 0) (limit (length data)) begin)
        (while (and (<= pos limit)
                    (setq begin (if literals (ngit-grep--find-literal pat data pos)
                                  (and (string-match pat data pos) (match-beginning 0)))))
          (let ((end (if literals (+ begin (length pat)) (match-end 0))))
            (while (and (< line n) (>= begin (aref starts (1+ line)))) (setq line (1+ line)))
            (when (and (< line n)
                       (if (<= end (1- (aref starts (1+ line))))
                           (or (not word)
                               (and (< begin end) (ngit-grep--word-boundaries-p data begin end)))
                         (ngit-grep--regexp-match pat (aref lines line) (- begin (aref starts line)) word)))
              (aset masks line (logior (aref masks line) bit)))
            ;; Once a line matched this pattern, skip its remaining matches.
            (setq pos (if (and (< line n) (/= (aref masks line) 0)
                               (/= 0 (logand (aref masks line) bit)))
                          (aref starts (1+ line))
                        (1+ begin))))))
      (setq bit (ash bit 1)))
    masks))

(defun ngit-grep--link-p (paths path)
  "Whether the tree walk enters the submodule at PATH, as tree_entry_interesting.
A gitlink is matched as a file, not a directory; a wildcard pattern also
enters it when its literal start agrees with PATH."
  (if (not (eq (cdar paths) 'magic))
      (or (ngit--ps-class path nil) (ngit--ps-class (concat path "/") nil))
    (let ((items (caar paths)))
      (or (ngit-pathspec-gitlink-match-p items path)
          (and (seq-some
                (lambda (item)
                  (and (vectorp item) (not (aref item 4))
                       (let ((special (string-match "[*?[\\\\]" (aref item 0))))
                         (and special
                              (string-prefix-p (substring (aref item 0) 0 special) path)))))
                items)
               (not (seq-some (lambda (item)
                                (and (vectorp item) (aref item 4)
                                     (ngit-pathspec-item-match-p item path)))
                              items)))))))

(defun ngit-grep--tree (repo bin prefix paths &optional recurse base)
  (let ((ngit--rv-paths paths) (files nil) (ngit-pathspec-tree-walk t))
    (dolist (e (ngit-parse-tree (ngit--tree-data repo bin)))
      (let* ((path (concat prefix (nth 1 e))) (mode (car e))
             (dirp (string= mode "40000"))
             (link (and recurse (string= mode "160000")))
             (match (or (null paths)
                        (if (eq (cdar paths) 'magic)
                            (ngit-pathspec-class (caar paths) path (or dirp link))
                          (ngit--ps-class path (or dirp link))))))
        (when (and link paths)
          (setq match (ngit-grep--link-p paths path)))
        (when match
          (cond (dirp (setq files (append files (ngit-grep--tree repo (nth 2 e) (concat path "/")
                                                                 paths recurse base))))
                (link
                 (require 'ngit-submodule-walk)
                 (setq files
                       (append files
                               (ngit-submodule-walk-tree
                                repo (substring path (length base)) path (nth 2 e)
                                (lambda (sub tree name)
                                  ;; Read the objects from the submodule.
                                  (mapcar (lambda (f)
                                            (let ((id (cdr f)))
                                              (cons (car f)
                                                    (if (functionp id) id
                                                      (lambda () (cdr (ngit-read-object sub id)))))))
                                          (ngit-grep--tree sub tree name paths recurse name)))))))
                ((member mode '("100644" "100755")) (push (cons path (nth 2 e)) files))))))
    ;; Recursion and leaves are sorted together in git tree order below.
    (sort files (lambda (a b) (string< (car a) (car b))))))

(defun ngit-grep--submodule-index (repo path cached path-matches)
  "Return the grep files of the submodule at PATH of REPO."
  (require 'ngit-submodule-walk)
  (let ((found (ngit-submodule-walk-index repo path path)) (files nil) (prev nil))
    (unless (eq found 'skip)
      (dolist (item found)
        (let ((name (car item)) (entry (nth 1 item)) (sub (nth 2 item)))
          (when (and (not (equal prev name)) (memq (aref entry 2) '(#o100644 #o100755))
                     (funcall path-matches name))
            (push (vector nil
                          (if cached
                              (lambda () (cdr (ngit-read-object sub (aref entry 1))))
                            (lambda () (ngit-submodule-walk-file sub entry)))
                          name nil entry)
                  files))
          (setq prev name))))
    (nreverse files)))

(defun ngit-grep--search (data search-data name patterns literals expr word invert
                             number count list-files quiet no-name null max-count binary
                             possible)
  (let* ((lines (vconcat (ngit-lines data)))
         (n (- (length lines) (if (or (equal data "") (string-suffix-p "\n" data)) 1 0)))
         (exclude (and invert (integerp expr) (not word) (car literals)))
         (masks (when (and possible (not exclude))
                  (ngit-grep--masks
                   search-data (if (= (length search-data) (length data)) lines
                                 (vconcat (ngit-lines search-data)))
                   patterns word literals)))
         (all (not possible))
         (total 0) matches)
    ;; Git's lookahead can reach the final NUL after an unmatched last line.
    (when (and masks (not invert) (> n 0) (< n (length lines))
               (ngit-grep--lookahead-p expr)
               (not (ngit-grep--eval expr (aref masks (1- n))))
               (ngit-grep--eval expr (aref masks n)))
      (setq n (1+ n)))
    (if (and all (not number) (or count list-files quiet binary (not max-count)))
        (setq total (if (and max-count (>= max-count 0)) (min n max-count) n))
      (let ((i 0) (limit (cond ((or quiet list-files (and binary (not count))) 1)
                               ((and max-count (>= max-count 0)) max-count)
                               (t n))))
        (while (and (< i n) (< total limit))
          (when (cond (all t)
                      (exclude (not (string-search exclude (aref lines i))))
                      (t (not (eq invert (and (ngit-grep--eval expr (aref masks i)) t)))))
            (setq total (1+ total))
            (unless (or count list-files quiet binary)
              (push (if number i (aref lines i)) matches)))
          (setq i (1+ i)))))
    (when (> total 0)
      (let* ((sep (if null "\0" ":")) (prefix (if no-name "" (concat name sep))))
        (cond (quiet nil)
              (list-files (ngit--emit name (if null "\0" "\n")))
              (count (ngit--emit prefix (number-to-string total) "\n"))
              (binary (ngit--emit "Binary file " name " matches\n"))
              (number
               (dolist (i (nreverse matches))
                 (ngit--emit prefix (number-to-string (1+ i)) sep (aref lines i) "\n")))
              (t
               (let ((selected (if (and all (not matches)) (seq-take lines total)
                                 (nreverse matches))))
                 (ngit--emit prefix (mapconcat #'identity selected (concat "\n" prefix)) "\n")))))
      t)))

(defun ngit-grep--config-color (value key)
  (let ((mode (if (stringp value) (downcase value) value)))
    (cond ((equal mode "always") t)
          ((equal mode "never") nil)
          ((or (equal mode "auto") (ngit--config-boolean-value value key))
           (ngit--config-pager-tty-p 1)))))

(defun ngit-grep--read-config (entries)
  (let (threads grep-color ui-color grep-color-set)
    (dolist (entry entries)
      (pcase (car entry)
        ("grep.threads"
         (setq threads (ngit--config-entry-int
                        entry (and ngit--config-entry-origins
                                   (gethash entry ngit--config-entry-origins))))
         (when (< threads 0)
           (ngit--die "fatal: invalid number of threads specified (%d) for grep.threads" threads)))
        ("color.grep"
         (setq grep-color (ngit-grep--config-color (cdr entry) (car entry))
               grep-color-set t))
        ("color.ui"
         (setq ui-color (ngit-grep--config-color (cdr entry) (car entry))))))
    (cons threads (if grep-color-set grep-color ui-color))))

(defun ngit-grep--option (repo arg args opts)
  "Return (OPTIONS . REMAINING) if ARG is an extended grep option."
  (let* ((eq-pos (string-search "=" arg))
         (name (if eq-pos (substring arg 0 eq-pos) arg))
         (arg-value (and eq-pos (substring arg (1+ eq-pos))))
         (key (cdr (assoc name '(("-L" . :without) ("--files-without-match" . :without)
                                ("--untracked" . :untracked) ("--no-index" . :no-index)
                                ("-I" . :ignore-binary) ("--all-match" . :all-match)
                                ("-o" . :only) ("--only-matching" . :only)
                                ("--full-name" . :full) ("--exclude-standard" . :exclude)
                                ("--column" . :column) ("-p" . :funcname) ("--show-function" . :funcname) ("--heading" . :heading) ("--break" . :break)
                                ("-W" . :function) ("--function-context" . :function)
                                ))))
         (unset (and (not key) (string-prefix-p "--no-" name))))
    (when unset
      (setq key (cdr (assoc (concat "--" (substring name 5))
                            '(("--files-without-match" . :without) ("--untracked" . :untracked)
                              ("--all-match" . :all-match) ("--only-matching" . :only)
                              ("--full-name" . :full) ("--exclude-standard" . :exclude)
                              ("--column" . :column) ("-p" . :funcname) ("--show-function" . :funcname) ("--heading" . :heading) ("--break" . :break)
                              ("--function-context" . :function))))))
    (cond
     ((and key (not eq-pos))
      (cons (plist-put opts key (if (eq key :exclude) (if unset 'no 'yes) (not unset))) args))
     ((and (member name '("-r" "--recursive" "--no-recursive")) (not eq-pos))
      (cons (plist-put opts :depth (if (equal name "--no-recursive") 0 -1)) args))
     ((equal name "--no-threads")
      (when eq-pos (ngit--die-with 129 "error: option `no-threads' takes no value"))
      (cons (plist-put opts :threads 0) args))
     ((member name '("-m" "--max-count" "--max-depth" "--threads" "-A" "-B" "-C"
                       "--after-context" "--before-context" "--context"))
      (let ((value (or arg-value (pop args))))
        (unless value (ngit-cli-options--missing-option-value "grep" name))
        (unless (string-match-p "\\`[ \t\n\r\f\013]*[+-]?[0-9]+\\'" value)
          (ngit--die-with 129 "error: option `%s' expects a numerical value"
                          (string-remove-prefix "--" name)))
        (let ((n (string-to-number value)))
          (cond ((member name '("-m" "--max-count")) (setq opts (plist-put opts :max-count n)))
                ((equal name "--max-depth") (setq opts (plist-put opts :depth n)))
                ((equal name "--threads")
                 (let ((int (logand (min (max n (- (ash 1 63))) (1- (ash 1 63))) #xffffffff)))
                   (setq opts (plist-put opts :threads (if (>= int #x80000000) (- int #x100000000) int)))))
                (t
                 (unless (member name '("-B" "--before-context")) (setq opts (plist-put opts :after n)))
                 (unless (member name '("-A" "--after-context")) (setq opts (plist-put opts :before n))))))
        (cons opts args)))
     ((member name '("--color" "--no-color"))
      (let ((value (or arg-value (if (equal name "--color") "always" "never"))))
        (when (and eq-pos (equal name "--no-color"))
          (ngit--die-with 129 "error: option `no-color' takes no value"))
        (unless (member value '("always" "auto" "never"))
          (ngit--die-with 129 "error: option `color' expects \"always\", \"auto\", or \"never\""))
        (cons (plist-put opts :color
                         (or (equal value "always")
                             (and (equal value "auto") (ngit--config-pager-tty-p 1)))) args)))
     ((member name '("-O" "--open-files-in-pager" "--no-open-files-in-pager"))
      (let ((pager (unless (equal name "--no-open-files-in-pager")
                     (or arg-value
                         (and (ngit--config-pager-tty-p 1)
                              (or (getenv "GIT_PAGER") (ngit-config-get repo "core.pager")
                                  (getenv "PAGER") (ngit-config-default-pager)))))))
        (cons (plist-put opts :pager pager) args)))
     ((equal name "--index") (cons (plist-put opts :no-index nil) args))
     (t nil))))

(defun ngit-grep--pattern-file (file)
  (split-string
   (if (equal file "-") (ngit-native-read-stdin)
     (unless (file-readable-p file)
       (ngit--die "fatal: cannot open '%s': No such file or directory" file))
     (with-temp-buffer
       (set-buffer-multibyte nil)
       (insert-file-contents-literally file)
       (buffer-string)))
   "\n" nil "\r$"))

(defun ngit-grep--directory-files (repo index path-matches opts)
  (let* ((top (file-name-as-directory (or (ngit-repo-toplevel repo) default-directory)))
         (no-index (plist-get opts :no-index))
         (standard (pcase (plist-get opts :exclude)
                     ('yes t) ('no nil) (_ (not no-index))))
         (entries (if no-index [] (aref index 0)))
         (others (ngit-ls-files--walk repo top entries ""
                                     (and standard (ngit-repo-gitdir repo) (ngit-ignore-global-patterns repo))
                                     standard nil nil))
         (names (append others (mapcar (lambda (e) (aref e 0)) entries)))
         files)
    (dolist (path (delete-dups (sort names #'string<)))
      (when (funcall path-matches path)
        (let ((st (ngit-wt-lstat path)))
          (when (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifreg))
            (push (vector nil nil path nil (aref st 2)) files)))))
    files))

(defun ngit-grep--all-terms (expr masks)
  (if (and (consp expr) (eq (car expr) 'or))
      (and (ngit-grep--all-terms (nth 1 expr) masks)
           (ngit-grep--all-terms (nth 2 expr) masks))
    (seq-some (lambda (mask) (ngit-grep--eval expr mask)) masks)))

(defun ngit-grep--file-name (name null opts)
  (if (plist-get opts :color)
      (ngit--emit "\e[35m" name "\e[m" (if null "\0" "\n"))
    (ngit--emit name (if null "\0" "\n"))))

(defun ngit-grep--color (data enabled code)
  (if (and enabled (not (equal data ""))) (ngit--emit code data "\e[m")
    (ngit--emit data)))

(defun ngit-grep--separator (sign null color)
  (ngit-grep--color (if null "\0" sign) (and color (not null)) "\e[36m"))

(defun ngit-grep--header (name i number column no-name null sign heading color)
  (unless (or no-name heading)
    (ngit-grep--color name color "\e[35m")
    (ngit-grep--separator sign null color))
  (when number
    (ngit-grep--color (number-to-string (1+ i)) color "\e[32m")
    (ngit-grep--separator sign null color))
  (when column
    (ngit-grep--color (number-to-string column) color "\e[32m")
    (ngit-grep--separator sign null color)))

(defun ngit-grep--bytes (text)
  (if (multibyte-string-p text) (encode-coding-string text 'utf-8) text))

(defun ngit-grep--column (expr line patterns inverted word)
  (if (integerp expr)
      (unless inverted
        (car (if ngit-grep--pcre-patterns
                 (ngit-grep-pcre--match (nth expr patterns) line 0 word)
               (ngit-grep--regexp-match (nth expr patterns) line 0 word))))
    (if (eq (car expr) 'not)
        (ngit-grep--column (cadr expr) line patterns (not inverted) word)
      (let ((a (ngit-grep--column (nth 1 expr) line patterns inverted word))
            (b (ngit-grep--column (nth 2 expr) line patterns inverted word)))
        (if (and a b) (min a b) (or a b))))))

(defun ngit-grep--render-line (name line i patterns word number column no-name null sign heading opts)
  (let ((only (plist-get opts :only)) (color (plist-get opts :color))
        (pos 0) (end (length line)) hit)
    (unless only (ngit-grep--header name i number column no-name null sign heading color))
    (when (or only color)
      (while (and (< pos end)
                  (setq hit (ngit-grep--next-match line patterns pos word))
                  (< (car hit) (cdr hit)))
        (if only (ngit-grep--header name i number column no-name null sign heading color)
          (ngit--emit (ngit-grep--bytes (substring line pos (car hit)))))
        (let ((bytes (ngit-grep--bytes (substring line (car hit) (cdr hit)))))
          (ngit-grep--color bytes color "\e[1;31m"))
        (when only (ngit--emit "\n"))
        (when column (setq column (+ column (length (ngit-grep--bytes
                                                      (substring line pos (cdr hit)))))))
        (setq pos (cdr hit))))
    (unless only (ngit--emit (ngit-grep--bytes (substring line pos)) "\n"))))

(defun ngit-grep--function-line-p (line matcher)
  (if matcher (funcall matcher (ngit-grep--bytes line))
    (and (> (length line) 0)
         (let ((c (aref line 0)))
           (or (<= ?a c ?z) (<= ?A c ?Z) (= c ?_) (= c ?$))))))

(defun ngit-grep--blank-line-p (line)
  (string-match-p "\\`[ \t\r\f\v]*\\'" line))

(defun ngit-grep--file-separator (opts)
  (cond ((plist-get opts :break) (ngit--emit "\n"))
        ((or (plist-get opts :function)
             (> (or (plist-get opts :before) 0) 0)
             (> (or (plist-get opts :after) 0) 0))
         (ngit-grep--color "--" (plist-get opts :color) "\e[36m")
         (ngit--emit "\n"))))

(defun ngit-grep--render-context (name lines matches n number no-name null opts)
  (let* ((heading (plist-get opts :heading))
         (before (max 0 (or (plist-get opts :before) 0)))
         (after (max 0 (or (plist-get opts :after) 0)))
         (context (or (> before 0) (> after 0)))
         (prefix (if (or no-name heading) "" name))
         (match-prefix (if (or no-name heading) "" (concat prefix (if null "\0" ":"))))
         (context-prefix (if (or no-name heading) "" (concat prefix (if null "\0" "-"))))
         (last -1))
    (when heading (ngit--emit name "\n"))
    (while matches
      (let* ((i (pop matches)) (start (max (1+ last) (- i before)))
             (end (min (1- n) (+ i after) (1- (or (car matches) n)))))
        (when (and context (>= last 0) (> start (1+ last))) (ngit--emit "--\n"))
        (while (<= start end)
          (let ((matched (= start i)))
            (if number
                (ngit--emit (if matched match-prefix context-prefix)
                            (number-to-string (1+ start)) (cond (null "\0") (matched ":") (t "-"))
                            (aref lines start) "\n")
              (ngit--emit (if matched match-prefix context-prefix) (aref lines start) "\n")))
          (setq start (1+ start)))
        (setq last end)))))

(defun ngit-grep--render-lines (name lines matches n patterns expr word invert number no-name null opts)
  (let* ((heading (plist-get opts :heading))
         (before (max 0 (or (plist-get opts :before) 0)))
         (after (max 0 (or (plist-get opts :after) 0)))
         (body (plist-get opts :function))
         (funcname (plist-get opts :funcname))
         (matcher (plist-get opts :matcher))
         (color (plist-get opts :color))
         (context (or (> before 0) (> after 0) body))
         (selected (make-vector n nil))
         (last -1))
    (dolist (i matches) (aset selected i t))
    (cl-labels ((function-line (i) (ngit-grep--function-line-p (aref lines i) matcher))
                (emit-line
                 (i sign)
                 (let* ((line (aref lines i))
                        (piece (and (plist-get opts :only)
                                    (ngit-grep--next-match line patterns 0 word))))
                   (unless (and (plist-get opts :only)
                                (or (not piece) (= (car piece) (cdr piece))))
                 (when (and context (>= last 0) (> i (1+ last)))
                   (ngit-grep--color "--" color "\e[36m") (ngit--emit "\n"))
                 (when (and heading (< last 0))
                   (ngit-grep--file-name name nil opts))
                 (setq last i)
                 (let* ((line (aref lines i))
                        (matched (equal sign ":"))
                        (offset (and (plist-get opts :column) (not (equal sign "="))
                                     (ngit-grep--column expr line patterns (and matched invert) word)))
                        (column (cond (offset (1+ (length (ngit-grep--bytes
                                                            (substring line 0 offset)))))
                                      ((and matched (plist-get opts :column)) 1))))
                   (ngit-grep--render-line name line i patterns word number column
                                          no-name null sign heading opts))))))
      (dolist (i matches)
        (let* ((original (max (1+ last) (- i before)))
               (start (if body (1+ last) original))
               (cur i) (end (min (1- n) (+ i after)))
               (needed (or funcname (and body (not (function-line i)))))
               (comments (and body (not needed))) signature)
          (while (> cur start)
            (setq cur (1- cur))
            (when (and comments (or (ngit-grep--blank-line-p (aref lines cur))
                                    (function-line cur)))
              (setq comments nil start original)
              (when (< cur start) (setq cur (1+ cur))))
            (when (and needed (< cur i) (function-line cur))
              (setq needed nil signature cur)
              (if body (setq comments t) (setq start original))))
          (when (and funcname needed)
            (let ((at (1- cur)) found)
              (while (and (> at last) (not found))
                (if (function-line at) (setq found at) (setq at (1- at))))
              (when found (emit-line found "="))))
          (when body
            (let ((at (1+ i)))
              (while (and (< at n) (not (function-line at)))
                (unless (ngit-grep--blank-line-p (aref lines at)) (setq end (max end at)))
                (setq at (1+ at)))))
          (while (< cur i)
            (emit-line cur (if (eq cur signature) "=" "-"))
            (setq cur (1+ cur)))
          (emit-line i ":")
          (setq cur (1+ i))
          (while (and (<= cur end) (not (aref selected cur)))
            (emit-line cur "-")
            (setq cur (1+ cur))))))))

(defun ngit-grep--next-match (line patterns pos word)
  (let (best)
    (dolist (pat patterns)
      (let ((hit (if ngit-grep--pcre-patterns
                     (ngit-grep-pcre--match pat line pos word)
                   (ngit-grep--regexp-match pat line pos word))))
        (when (and hit
                   (or (not best) (< (car hit) (car best))
                       (and (= (car hit) (car best)) (> (cdr hit) (cdr best)))))
          (setq best hit))))
    best))

(defun ngit-grep--search-options (path data search-data binary name patterns literals expr word invert
                                       number count list-files quiet no-name null opts possible first)
  (let ((without (plist-get opts :without))
        (max-count (plist-get opts :max-count))
        (all-match (plist-get opts :all-match)))
    (cond
     ((and (not possible) (not invert))
      (when (and without (not all-match))
        (unless quiet
          (if (plist-get opts :pager) (push path ngit-grep--pager-paths)
            (ngit-grep--file-name name null opts)))
        t))
     ((and first (integerp expr) (not invert) (not word) without) nil)
     ((and first (integerp expr) (not invert) (not word)
           (not (or (plist-get opts :color) (plist-get opts :pager) (plist-get opts :break)
                    (plist-get opts :heading) (plist-get opts :column) (plist-get opts :only)
                    (plist-get opts :function) (plist-get opts :funcname)
                    (plist-get opts :before) (plist-get opts :after))))
      (ngit-grep--literal data nil (car literals) first name number count list-files quiet
                          no-name null max-count binary))
     (t
      (let* ((styled (or (plist-get opts :color) (plist-get opts :only) (plist-get opts :column)))
             (simple (not (or styled (plist-get opts :function) (plist-get opts :funcname))))
             (lines (vconcat (ngit-lines data)))
             (n (- (length lines) (if (or (equal data "") (string-suffix-p "\n" data)) 1 0)))
             (search-lines (if (= (length search-data) (length data)) lines
                             (vconcat (ngit-lines search-data))))
             (masks (cond ((not possible) (and all-match (make-vector n 0)))
                          (ngit-grep--pcre-patterns
                           (ngit-grep-pcre--masks data n patterns word
                                                  (and (not invert) (not all-match)
                                                       (ngit-grep--lookahead-p expr))))
                          (t (ngit-grep--masks search-data search-lines patterns word literals))))
             (max-count (or max-count -1))
             (total 0) matches)
	(when (and masks (not invert) (not all-match)
                   (> n 0) (< n (length lines)) (ngit-grep--lookahead-p expr)
                   (not (ngit-grep--eval expr (aref masks (1- n))))
                   (ngit-grep--eval expr (aref masks n)))
          (setq n (1+ n)))
	(when (or (not all-match)
                  (ngit-grep--all-terms expr (seq-take masks n)))
          (let ((i 0) (limit (cond ((or without list-files quiet (plist-get opts :pager)
					(and binary (not count))) 1)
                                   ((< max-count 0) n)
                                   (t max-count))))
            (while (and (< i n) (< total limit))
              (when (or (not masks)
			(not (eq invert (if (integerp expr) (/= (aref masks i) 0)
                                          (and (ngit-grep--eval expr (aref masks i)) t)))))
		(push i matches)
		(setq total (1+ total)))
              (setq i (1+ i))))
          (when (if without (= total 0) (> total 0))
            (cond
             (quiet nil)
             ((plist-get opts :pager) (push path ngit-grep--pager-paths))
             ((or without list-files) (ngit-grep--file-name name null opts))
             (count (unless no-name
                      (ngit-grep--color name (plist-get opts :color) "\e[35m")
                      (ngit-grep--separator ":" null (plist-get opts :color)))
                    (ngit--emit (number-to-string total) "\n"))
             (binary (ngit--emit "Binary file ")
                     (ngit-grep--color name (plist-get opts :color) "\e[35m")
                     (ngit--emit " matches\n"))
             (t (when ngit-grep--previous-output (ngit-grep--file-separator opts))
		(if simple
                    (ngit-grep--render-context name lines (nreverse matches) n number no-name null opts)
                  (ngit-grep--render-lines
                   name (if ngit-grep--pcre-patterns lines
                          (vconcat (ngit-lines (if literals (decode-coding-string data 'utf-8)
						 search-data))))
                   (nreverse matches) n patterns expr word invert number no-name null opts))
		(setq ngit-grep--previous-output t)))
            t)))))))

(defvar ngit-grep-pcre--functions (make-hash-table :test 'equal))

(defun ngit-grep-pcre--call (name &rest args)
  "Call the PCRE2 function NAME, one of the POSIX wrapper unless it ends in _8."
  (let ((fn (or (gethash name ngit-grep-pcre--functions)
                (let* ((posix (not (string-suffix-p "_8" name)))
                       (address
                        (if (ngit-windows-p)
                            (ngit-win-symbol (if posix "libpcre2-posix-3.dll" "libpcre2-8-0.dll") name)
                          (ffi:library (if posix "libpcre2-posix.so.3" "libpcre2-8.so.0"))
                          (nl-ffi--resolve-via-dlsym name))))
                  (when (= address 0)
                    (ngit--die "fatal: cannot use Perl-compatible regexes without PCRE2"))
                  (puthash name address ngit-grep-pcre--functions)))))
    (apply #'ptr-call fn (append args (make-list (- 6 (length args)) 0)))))

(defun ngit-grep--check-regexp (pattern mode icase origin)
  "Die with the C library's words when PATTERN is no regexp of MODE.
The runtime's own regexps accept more.  ORIGIN says where PATTERN is from."
  (when (and (memq mode '(basic extended)) (not (ngit-windows-p)) (not (ngit-grep--plain-p pattern)))
    ;; The runtime does not look into the C library itself; one that needs
    ;; it, and is installed with it, leads there.
    (condition-case nil (ffi:library "libresolv.so.2") (error nil))
    (let* ((find (lambda (name) (nl-ffi--resolve-via-dlsym name))) (compile (funcall find "regcomp"))
           (pattern (if (multibyte-string-p pattern) (encode-coding-string pattern 'utf-8) pattern)))
      (unless (or (= compile 0) (string-search "\0" pattern))
        (let* ((owner (nl-ffi-memory-allocate 128)) (regex (nl-ffi-memory-address owner))
               (address (ngit-native--buffer-address 3 (1+ (length pattern)))))
          (unwind-protect
              (progn
                (ptr-write-bytes address (concat pattern "\0"))
                ;; REG_NEWLINE, and REG_EXTENDED and REG_ICASE.
                (let ((status (logand #xffffffff
                                      (ptr-call compile regex address
                                                (logior 4 (if (eq mode 'extended) 1 0) (if icase 2 0)) 0 0 0))))
                  (if (= status 0) (ptr-call (funcall find "regfree") regex 0 0 0 0 0)
                    (let* ((buffer (ngit-native--buffer-address 2 256))
                           (size (ptr-call (funcall find "regerror") status regex buffer 256 0 0)))
                      (ngit--die "fatal: %s'%s': %s" origin pattern
                                 (ptr-read-bytes buffer (max 0 (min 255 (1- size)))))))))
            (nl-ffi-memory-release owner)))))))

(defun ngit-grep-pcre--error (address size icase utf)
  "Why the pattern of SIZE bytes at ADDRESS does not compile, in PCRE2's words."
  (let ((buffer (ngit-native--buffer-address 2 256)))
    ;; PCRE2_MULTILINE, and CASELESS and UTF.
    (ngit-grep-pcre--call "pcre2_compile_8" address size
                          (logior #x400 (if icase 8 0) (if utf #x80000 0)) buffer (+ buffer 8))
    (let ((size (ngit-grep-pcre--call "pcre2_get_error_message_8" (ptr-read-u32 buffer 0) buffer 256)))
      (ptr-read-bytes buffer (max 0 (min 255 size))))))

(defun ngit-grep-pcre--compile (pattern icase &optional origin)
  "Compile the Perl regexp PATTERN; ORIGIN says in an error where it is from."
  ;; PCRE2's POSIX wrapper uses the same engine and a five-argument match
  ;; call. regex_t has three pointer, two size_t and one int fields.
  (let* ((owner (nl-ffi-memory-allocate 48))
         (regex (nl-ffi-memory-address owner))
         (pattern (if (multibyte-string-p pattern) (encode-coding-string pattern 'utf-8) pattern))
         (locale (or (getenv "LC_ALL") (getenv "LC_CTYPE") (getenv "LANG") ""))
         (utf (and (string-match-p "[Uu][Tt][Ff]-?8" locale)
                   (or icase (not (ngit-grep--plain-p pattern)))))
         ;; REG_PEND | REG_NEWLINE, plus ICASE and UTF/UCP.
         (flags (logior #x802 (if icase 1 0) (if utf #x440 0)))
         (address (ngit-native--buffer-address 3 (1+ (length pattern))))
         (ok nil))
    (unwind-protect
        (progn
          (ptr-write-bytes address pattern)
          (ptr-write-u64 regex 16 (+ address (length pattern)))
          (unless (= 0 (ngit-grep-pcre--call "pcre2_regcomp" regex address flags))
            (ngit--die "fatal: %s'%s': %s" (or origin "command line, ") pattern
                       (ngit-grep-pcre--error address (length pattern) icase utf)))
          (setq ok t)
          owner)
      (unless ok (nl-ffi-memory-release owner)))))

(defun ngit-grep-pcre--free (pattern)
  (unwind-protect (ngit-grep-pcre--call "pcre2_regfree" (nl-ffi-memory-address pattern))
    (nl-ffi-memory-release pattern)))

(defun ngit-grep-pcre--find (pattern address begin end inside)
  "The first match of PATTERN in the bytes BEGIN to END at ADDRESS, or nil.
INSIDE non-nil means that BEGIN is not the start of a line."
  (let ((match (ngit-native--buffer-address 2 8)))
    (ptr-write-u32 match 0 begin)
    (ptr-write-u32 match 4 end)
    ;; REG_STARTEND, and REG_NOTBOL.
    (let ((result (ngit-grep-pcre--call "pcre2_regexec" (nl-ffi-memory-address pattern)
                                        address 1 match (if inside #x84 #x80))))
      (cond ((= result 17) nil)
            ((= result 0) (cons (ptr-read-u32 match 0) (ptr-read-u32 match 4)))
            (t (ngit--die "fatal: PCRE2 match failed with error code %d" result))))))

(defun ngit-grep-pcre--word-find (pattern address data begin end inside)
  "Like `ngit-grep-pcre--find' in DATA, for a match that is whole words."
  (let ((pos begin) (found nil) hit)
    (while (and pos (setq hit (ngit-grep-pcre--find pattern address pos end inside)))
      (let ((from (car hit)) (to (cdr hit)))
        (if (and (< from to)
                 (or (= from pos) (not (ngit-grep--word-p (aref data (1- from)))))
                 (or (= to end) (not (ngit-grep--word-p (aref data to)))))
            (setq found hit pos nil)
          ;; Go on behind the next character that is not part of a word.
          (setq pos (1+ from) inside t)
          (while (and (< pos end) (ngit-grep--word-p (aref data (1- pos)))) (setq pos (1+ pos)))
          (when (>= pos end) (setq pos nil)))))
    found))

(defun ngit-grep-pcre--match (pattern line pos word)
  "The first match of PATTERN in LINE from POS on, as whole words with WORD."
  (let* ((line (if (multibyte-string-p line) (encode-coding-string line 'utf-8) line))
         (size (length line))
         (address (ngit-native--buffer-address 3 (1+ size))))
    (ptr-write-bytes address line)
    (if word (ngit-grep-pcre--word-find pattern address line pos size (> pos 0))
      (ngit-grep-pcre--find pattern address pos size (> pos 0)))))

(defun ngit-grep-pcre--masks (data n patterns word ahead)
  "Which of PATTERNS match in each of the N lines of DATA, as bits.
With AHEAD the next line to look at is where a pattern matches in all the
rest of DATA, as in git: \\A and \\z then mean the ends of that rest.  The
empty text behind the last newline counts as a line when that finds it."
  (let* ((size (length data)) (masks (make-vector (1+ n) 0)) (begin 0) (i 0)
         (address (ngit-native--buffer-address 3 (1+ size))))
    (ptr-write-bytes address data)
    (while (< i n)
      (when ahead
        (let ((first nil))
          (dolist (pattern patterns)
            (let ((hit (ngit-grep-pcre--find pattern address begin size nil)))
              (when (and hit (or (null first) (< (car hit) first))) (setq first (car hit)))))
          (if (null first) (setq i (1+ n))
            (let (newline)
              (while (and (setq newline (string-search "\n" data begin)) (< newline first))
                (setq begin (1+ newline) i (1+ i)))))))
      (when (<= i n)
        (let ((end (or (string-search "\n" data begin) size)) (bit 1) (mask 0))
          (dolist (pattern patterns)
            (when (if word (ngit-grep-pcre--word-find pattern address data begin end nil)
                    (ngit-grep-pcre--find pattern address begin end nil))
              (setq mask (logior mask bit)))
            (setq bit (ash bit 1)))
          (aset masks i mask)
          (setq begin (min size (1+ end)) i (1+ i)))))
    masks))

(defun ngit-grep--depth-ok (path selected depth)
  (or (not depth) (< depth 0) (not path)
      (seq-some (lambda (item)
                  (let ((root (if (vectorp item) (aref item 0) item)))
                    (or (and (stringp root) (ngit--glob-special-p root 0))
                        (equal path root)
                        (and (stringp root) (ngit-paths-covers-p root path)
                             (<= (cl-count ?/ (if (equal root "") path
                                                 (substring path (1+ (length root)))))
                                 depth)))))
                selected)))

(defun ngit-grep--option-source (repo file index selected patterns literals expr opts settings negative)
  (let* ((operand (aref file 0)) (bin (aref file 1)) (path (aref file 2))
         (tree (aref file 3)) (entry (aref file 4))
         (prefix (aref settings 0)))
    (when (ngit-grep--depth-ok path selected (plist-get opts :depth))
      (let* ((data (cond ((functionp bin) (funcall bin))
                         (bin (cdr (ngit-read-object repo bin)))
                         ((integerp entry) (ngit-wt-read path entry))
                         (t (ngit-grep--disk-data index entry))))
             (conversion (and (aref settings 5) data path
                              (let ((ngit-diff--textconv t))
                                (ngit-diff--conversion repo path #o100644))))
             (data (if conversion
                       (ngit-diff-helper-convert repo conversion path #o100644 data bin (null bin))
                     data))
             (search-data (and data (if (or literals ngit-grep--pcre-patterns
                                            (not (string-match-p "[^[:ascii:]]" data))) data
                                      (decode-coding-string data 'utf-8))))
             (single (and literals (integerp expr)))
             (first (and data single (string-search (car literals) data)))
             (possible (and data (or negative ngit-grep--pcre-patterns
                                     (if single first
                                       (ngit-grep--possible-p search-data patterns literals expr)))))
             (without (plist-get opts :without))
             (ignore-binary (plist-get opts :ignore-binary)))
        (when (and data (or possible (aref settings 3)
                            (and without (not (plist-get opts :all-match))))
                   (not (and without first (not (or (aref settings 2) (aref settings 3))))))
          (let ((binary (and (not (or (aref settings 4) conversion))
                             (or ignore-binary
                                 (not (or without (aref settings 7) (aref settings 8)
                                          (aref settings 9) (plist-get opts :pager))))
                             (ngit--binary-p (and path (ngit-repo-gitdir repo) repo) path data))))
            (unless (and binary ignore-binary)
              (let* ((name (ngit-grep--name operand path tree prefix (plist-get opts :full)
                                            (aref settings 11)))
                     (opts (if (and (or possible (aref settings 3)) path (ngit-repo-gitdir repo)
                                    (or (plist-get opts :function) (plist-get opts :funcname)))
                               (progn
                                 (require 'ngit-userdiff)
                                 (plist-put (copy-sequence opts) :matcher
                                            (ngit-userdiff-find-func
                                             repo (cdr (assoc "diff" (ngit-attrs repo path '("diff")))) nil)))
                             opts)))
                (ngit-grep--search-options
                 path data search-data binary name patterns literals expr (aref settings 2)
                 (aref settings 3) (aref settings 6) (aref settings 7) (aref settings 8)
                 (aref settings 9) (aref settings 10) (aref settings 11) opts possible first)))))))))

(defun ngit-grep--run-options (repo files index selected patterns literals expr opts settings)
  (let ((ngit-grep--pcre-patterns nil)
        (ngit-grep--pager-paths nil)
        (ngit-grep--previous-output nil) (case-fold-search (aref settings 1))
        (threads (plist-get opts :threads)) (pager (plist-get opts :pager))
        (quiet (aref settings 9)) (negative (ngit-grep--negative-p expr)) (hit nil))
    (when (aref settings 3) (setq opts (plist-put opts :only nil)))
    (when (and threads (> threads 1) (eq system-type 'gnu/linux) (not pager))
      (require 'ngit-diff-parallel)
      (setq threads (min threads (ngit-diff-parallel--cpus))))
    (unwind-protect
        (progn
          (when (plist-get opts :perl)
            (let ((origins (plist-get opts :origins)))
              (dolist (pat patterns)
                (push (ngit-grep-pcre--compile pat case-fold-search (pop origins)) ngit-grep--pcre-patterns)))
            (setq patterns (nreverse ngit-grep--pcre-patterns)))
          (let ((search (lambda (file) (ngit-grep--option-source repo file index selected
                                                                patterns literals expr opts settings negative))))
            (while files
              ;; Buffer only a bounded batch of file results, in input order.
              (let* ((parallel (and threads (> threads 1) (not pager) (not quiet) (cdr files)))
                     (batch (if parallel (seq-take files 32) (list (car files))))
                     (results
                      (when parallel
                        (require 'ngit-diff-parallel)
                        (ngit-diff-parallel--texts
                         (lambda (file)
                           (let* ((ngit-grep--previous-output nil)
                                  (matched (funcall search file)))
                             (setq ngit--out
                                   (nconc ngit--out
                                          (list (string (if matched ?1 ?0)
                                                        (if ngit-grep--previous-output ?1 ?0)))))))
                         batch nil nil threads))))
                (setq files (nthcdr (length batch) files))
                (if results
                    (dotimes (i (length results))
                      (let ((text (aref results i)))
                        (when (= (aref text 0) ?1) (setq hit t))
                        (when (= (aref text 1) ?1)
                          (when ngit-grep--previous-output (ngit-grep--file-separator opts))
                          (setq ngit-grep--previous-output t))
                        (ngit--emit (substring text 2))
                        (ngit--flush)))
                  (dolist (file batch)
                    (when (funcall search file) (setq hit t))
                    (ngit--flush)
                    (when (and hit quiet) (throw 'ngit-grep-done 0)))))))
          (when ngit-grep--pager-paths
            (throw 'ngit-grep-done
                   (ngit-grep--pager pager (nreverse ngit-grep--pager-paths)
                                     (plist-get opts :pager-pattern) case-fold-search)))
          hit)
      (dolist (pat ngit-grep--pcre-patterns) (ngit-grep-pcre--free pat)))))

(declare-function ngit-transport--spawn "ngit-transport-process"
                  (argv env &optional cwd stdout-mode no-stdin fallback report-exec))
(declare-function ngit-transport-close "ngit-transport-process" (proc))
(declare-function ngit-transport--exec-error "ngit-transport-process" (proc))
(declare-function ngit-transport--errno-string "ngit-transport-process" (errno))
(declare-function ngit-diff-helper--argv "ngit-diff-helper" (command args))
(declare-function ngit-exec-path-setup "ngit-exec-path" ())
(declare-function ngit-exec-path-find-command "ngit-exec-path" (name))

(defun ngit-grep--pager (pager paths pattern icase)
  (require 'ngit-transport-process)
  (require 'ngit-diff-helper)
  (ngit-exec-path-setup)
  (let ((program (file-name-nondirectory pager))
        (prefix (ngit-paths-prefix ngit--quote-policy-repo))
        args)
    (when (and icase (equal program "less")) (push "-I" args))
    (when (and pattern (member program '("less" "vi")))
      (push (concat (if (equal program "less") "+/*" "+/") pattern) args))
    (let* ((argv (ngit-diff-helper--argv
                  pager (nconc (nreverse args)
                               (mapcar (lambda (p) (ngit-paths-relative prefix p)) paths))))
           (executable (or (ngit-exec-path-find-command (car argv)) (car argv)))
           (proc (ngit-transport--spawn (cons executable (cdr argv)) process-environment
                                       default-directory 'inherit 'inherit nil t))
           (failure (ngit-transport--exec-error proc))
           (status (ngit-transport-close proc)))
      (if (not failure) status
        (ngit-native-write-stderr
         (format "error: cannot run %s: %s\n" (car argv) (ngit-transport--errno-string failure)))
        255))))

(provide 'ngit-grep-options)
