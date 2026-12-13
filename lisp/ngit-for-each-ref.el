;;; ngit-for-each-ref.el --- native for-each-ref command -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-branch)

(defun ngit-for-each-ref--add-selector (repo name value selectors)
  "Resolve VALUE and append it under NAME in SELECTORS."
  (let ((hex (condition-case nil (ngit-rev-parse repo value)
               (error nil))))
    (unless hex
      (pcase name
        (:points (ngit--die-with 129 "error: malformed object name '%s'" value))
        ((or :contains :no-contains)
         (ngit--die-with 129 "error: malformed object name %s" value))
        (_ (ngit--die "fatal: malformed object name %s" value))))
    (plist-put selectors name (append (plist-get selectors name) (list hex)))))


(defun ngit-for-each-ref--sort (repo rows keys)
  "Sort ROWS according to Git's multi-key ref sorting order."
  (sort rows
        (lambda (a b)
          (let ((decided nil) (result nil))
            (dolist (spec (reverse keys))
              (unless decided
                (let* ((reverse (string-prefix-p "-" spec))
                       (key (if reverse (substring spec 1) spec))
                       (av (cond
                           ((string-suffix-p "date" key)
                            (string-to-number (ngit--ref-atom repo (car a) (cadr a) (concat key ":unix"))))
                           ((equal key "objectsize")
                            (string-to-number (ngit--ref-atom repo (car a) (cadr a) key)))
                           (t (ngit--ref-atom repo (car a) (cadr a) key))))
                       (bv (cond
                           ((string-suffix-p "date" key)
                            (string-to-number (ngit--ref-atom repo (car b) (cadr b) (concat key ":unix"))))
                           ((equal key "objectsize")
                            (string-to-number (ngit--ref-atom repo (car b) (cadr b) key)))
                           (t (ngit--ref-atom repo (car b) (cadr b) key)))))
                  (unless (equal av bv)
                    (setq decided t result (if (numberp av) (if reverse (> av bv) (< av bv))
                                        (if reverse (string> av bv) (string< av bv))))))))
            (if decided result (string< (car a) (car b)))))))

(defun ngit-for-each-ref--match-p (ref patterns)
  "Return non-nil if REF matches any path glob in PATTERNS."
  (or (null patterns)
      (seq-some (lambda (pattern)
                  (or (ngit-wildmatch pattern ref t)
                      (string-prefix-p (concat (string-remove-suffix "/" pattern) "/") ref)))
                patterns)))

(defun ngit-for-each-ref--filter-p (repo row selectors)
  "Return non-nil if ROW meets SELECTORS."
  (if (null selectors)
      t
    (let* ((hex (cadr row))
           (peeled (and (plist-get selectors :points)
                        (condition-case nil (ngit-peel repo hex nil) (error nil))))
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
      (and (or (null points) (member hex points) (member peeled points))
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
      (push (substring input start length) patterns))
    (nreverse patterns)))

(defun ngit-cmd-for-each-ref (repo args)
  "List refs with ref-filter formatting, sorting, and reachability filters."
  (let ((format "%(objectname) %(objecttype)\t%(refname)")
        (sorts nil) (omit-empty nil) (patterns nil)
        (count nil) (stdin nil) (positional nil) (quote-styles nil)
        (selectors nil) (args (copy-sequence args)))
    (setq sorts nil)
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "--")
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
          (setq sorts (append sorts (list (if (equal arg "--sort")
                                             (if args (pop args) (ngit--option-missing "for-each-ref" arg))
                                           (substring arg 7))))))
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
                              (string-remove-prefix "--" arg)))
         (t (setq positional t patterns (append patterns (list arg)))))))
    (when (and count (< count 0))
      (ngit-for-each-ref--format-usage-error
       (format "error: invalid --count argument: `%s'" count)))
    (when (> (length quote-styles) 1)
      (ngit-for-each-ref--format-usage-error
       "error: more than one quoting style?"))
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
    (let* ((rows (ngit-list-refs repo))
           (rows (seq-filter (lambda (row) (ngit-for-each-ref--match-p (car row) patterns)) rows))
           (rows (seq-filter (lambda (row) (ngit-for-each-ref--filter-p repo row selectors)) rows))
           (rows (if sorts (ngit-for-each-ref--sort repo rows (append '("refname") sorts)) rows))
           (rows (if (and count (> count 0)) (seq-take rows count) rows)))
      (dolist (row rows)
        (let* ((ngit--ref-quote-style (car quote-styles))
               (value (ngit--ref-format repo (car row) (cadr row) format)))
          (unless (and omit-empty (string-empty-p value))
            (ngit--emit value "\n"))))
      (ngit--flush)
      0)))

(provide 'ngit-for-each-ref)
;;; ngit-for-each-ref.el ends here
