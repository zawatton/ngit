;;; ngit-patch-whitespace.el --- Whitespace handling for apply -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-attrs "ngit-match" (repo path names))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-native-write-stderr "ngit-native" (string))
(declare-function ngit-patch--strip-line "ngit-patch" (line))
(declare-function ngit-patch--unquote "ngit-patch" (text))
(declare-function ngit-xdiff--split "ngit-xdiff" (s))

(defvar ngit-patch--whitespace-rules)
(defvar ngit-patch--whitespace-tabwidth)
(defvar ngit-patch--whitespace-mode)
(defvar ngit-patch--ignore-space-mode)
(defvar ngit-patch--match-used-whitespace-fix)

;; Rule defaults and attributes follow Git v2.47.3 ws.c's
;; parse_whitespace_rule and whitespace_rule.
(defun ngit-patch--whitespace-rule-name (word)
  "Return the canonical whitespace rule abbreviated by WORD."
  (let ((name (if (string-prefix-p "-" word) (substring word 1) word)))
    (seq-some (lambda (valid) (and (<= (length name) (length valid))
                                   (string-prefix-p name valid)
                                   valid))
              '("trailing-space" "space-before-tab" "indent-with-non-tab"
                "cr-at-eol" "blank-at-eol" "blank-at-eof" "tab-in-indent"))))

(defun ngit-patch--parse-whitespace-rules (value &optional base-rules base-tabwidth)
  "Parse Git's whitespace rule VALUE into active rules and tab width."
  (let ((rules (copy-sequence (or base-rules '(blank-at-eol blank-at-eof space-before-tab))))
        (tabwidth (or base-tabwidth 8)))
    (dolist (word (split-string (or value "") "[, \t\n\r]+" t))
      (cond
       ((string-prefix-p "tabwidth=" word)
        (let* ((raw (substring word 9))
               (digits (if (string-match "\\`[+-]?[0-9]+" raw)
                           (match-string 0 raw) "0"))
               (width (string-to-number digits)))
          (if (and (> width 0) (< width 64))
              (setq tabwidth width)
            (ngit-native-write-stderr (format "warning: tabwidth %s out of range\n" raw)))))
       ((ngit-patch--whitespace-rule-name word)
        (let* ((negated (string-prefix-p "-" word))
               (name (ngit-patch--whitespace-rule-name word)))
          (setq rules (if (equal name "trailing-space")
                          (if negated (delq 'blank-at-eof (delq 'blank-at-eol rules))
                            (append '(blank-at-eol blank-at-eof) rules))
                        (if negated (delq (intern name) rules)
                          (cons (intern name) rules))))))
       (t nil)))
    (when (and (memq 'tab-in-indent rules) (memq 'indent-with-non-tab rules))
      (ngit--die "cannot enforce both tab-in-indent and indent-with-non-tab"))
    (cons rules tabwidth)))

(defun ngit-patch--patch-has-crlf-preimage-p (patch reverse)
  "Whether PATCH removes or matches any CRLF preimage line."
  (seq-some
   (lambda (hunk)
     (seq-some
      (lambda (line)
        (and (memq (aref line 0) (if reverse '(?\s ?+) '(?\s ?-)))
             (string-suffix-p "\r\n" line)))
      (aref hunk 4)))
   (plist-get patch :hunks)))

;; Error classification follows ws.c's ws_check_emit_1 and
;; whitespace_error_string.
(defun ngit-patch--ws-error-string (text)
  "Describe TEXT's errors under the active whitespace rules, or return nil."
  (let* ((end (length text)) (trail end) (i 0) (space nil) (before-tab nil)
         (indent-spaces 0) (tab-indent nil) (rules ngit-patch--whitespace-rules))
    (when (and (memq 'cr-at-eol rules) (> end 0) (= (aref text (1- end)) ?\r))
      (setq end (1- end) trail (1- trail)))
    (while (and (> trail 0) (memq (aref text (1- trail)) '(?\s ?\t ?\r ?\f ?\v)))
      (setq trail (1- trail)))
    (while (and (< i trail) (memq (aref text i) '(?\s ?\t)))
      (if (= (aref text i) ?\s)
          (setq space t indent-spaces (1+ indent-spaces))
        (setq tab-indent t)
        (when space (setq before-tab t))
        (setq space nil indent-spaces 0))
      (setq i (1+ i)))
    (let* ((trailing (and (< trail end) (memq 'blank-at-eol rules)))
           (bad-before (and before-tab (memq 'space-before-tab rules)))
           (bad-indent (and (>= indent-spaces ngit-patch--whitespace-tabwidth)
                            (memq 'indent-with-non-tab rules)))
           (bad-tab (and tab-indent (memq 'tab-in-indent rules)))
           (errors nil))
      (when trailing (push "trailing whitespace" errors))
      (when bad-before (push "space before tab in indent" errors))
      (when bad-indent (push "indent with spaces" errors))
      (when bad-tab (push "tab in indent" errors))
      (and errors (mapconcat #'identity (nreverse errors) ", ")))))

;; Line rewriting follows ws.c's ws_fix_copy.
(defun ngit-patch--ws-fix-line (data)
  "Return DATA fixed according to the active whitespace rules."
  (let* ((len (length data))
         (nl (and (> len 0) (= (aref data (1- len)) ?\n)))
         (end (if nl (1- len) len))
         (rules ngit-patch--whitespace-rules)
         (add-cr nil) (copy-start 0) (last-tab -1) (last-space -1)
         (need-fix nil) (indent-end 0) (out nil))
    (when (memq 'blank-at-eol rules)
      (when (and nl (> end 0) (= (aref data (1- end)) ?\r))
        (setq add-cr (memq 'cr-at-eol rules) end (1- end)))
      (while (and (> end 0)
                  (memq (aref data (1- end)) '(?\s ?\t ?\r ?\n ?\f ?\v)))
        (setq end (1- end))))
    (while (and (< indent-end end) (memq (aref data indent-end) '(?\s ?\t)))
      (if (= (aref data indent-end) ?\t)
          (progn
            (setq last-tab indent-end)
            (when (and (memq 'space-before-tab rules) (>= last-space 0))
              (setq need-fix t)))
        (setq last-space indent-end)
        (when (and (memq 'indent-with-non-tab rules)
                   (>= (- indent-end last-tab) ngit-patch--whitespace-tabwidth))
          (setq need-fix t)))
      (setq indent-end (1+ indent-end)))
    (cond
     (need-fix
      (setq copy-start (if (and (memq 'indent-with-non-tab rules)
                                (< last-tab last-space))
                           (1+ last-space) (1+ last-tab)))
      (let ((spaces 0) (i 0) (width ngit-patch--whitespace-tabwidth))
        (while (< i copy-start)
          (if (= (aref data i) ?\s)
              (progn
                (setq spaces (1+ spaces))
                (when (= spaces width) (setq out (cons ?\t out) spaces 0)))
            (setq spaces 0 out (cons (aref data i) out)))
          (setq i (1+ i)))
        (while (> spaces 0) (setq out (cons ?\s out) spaces (1- spaces)))))
     ((and (memq 'tab-in-indent rules) (>= last-tab 0))
      (setq copy-start (1+ last-tab))
      (let ((column 0) (i 0) (width ngit-patch--whitespace-tabwidth))
        (while (< i copy-start)
          (if (= (aref data i) ?\t)
              (let ((n (- width (% column width))))
                (dotimes (_ n) (setq out (cons ?\s out)))
                (setq column (+ column n)))
            (setq out (cons (aref data i) out) column (1+ column)))
          (setq i (1+ i))))))
    (concat (if out (apply #'string (nreverse out)) "")
            (substring data copy-start end)
            (if add-cr "\r" "") (if nl "\n" ""))))

;; Fragment diagnostics follow apply.c's parse_fragment and record_ws_error;
;; aggregate reporting follows apply_all_patches.
(defvar ngit-patch--ws-seen)
(declare-function ngit-patch--ws-error "ngit-patch" (line-no message text))

(defun ngit-patch--scan-whitespace (repo data reverse selected entered)
  "Record the whitespace errors in the lines that the patch DATA adds.
REPO gives the attributes; REVERSE takes the removed lines instead.
SELECTED returns the name in the work tree, or nil for one left out.  ENTERED is called
at the start of the part for each file.  Blank lines at the end of a
file show only when the patch is applied."
  (let ((line-no 0) (old-left 0) (new-left 0) (mode ngit-patch--whitespace-mode) (in-git nil) (in-hunk nil) (wanted t)
        (marker (if reverse ?- ?+)) (header (if reverse "--- " "+++ "))
        (current-path nil) (attr-loaded nil)
        ;; What starts the lines of a hunk that need no look.
        (plain (cond (reverse '(?\s ?+)) ((equal ngit-patch--whitespace-mode "fix") '(?-)) (t '(?\s ?-))))
        (default-rules ngit-patch--whitespace-rules)
        (default-tabwidth ngit-patch--whitespace-tabwidth))
    (dolist (line (append (ngit-xdiff--split data) (list "")))
      (setq line-no (1+ line-no))
      ;; The lines of a hunk are counted: "--- a/x" can follow at once.
      (cond ((not in-hunk) nil)
            ((or (> old-left 0) (> new-left 0))
             (let ((first (if (string-empty-p line) ?\n (aref line 0))))
               (when (memq first '(?\s ?- ?\n)) (setq old-left (1- old-left)))
               (when (memq first '(?\s ?+ ?\n)) (setq new-left (1- new-left)))))
            ((not (string-prefix-p "\\" line)) (setq in-hunk nil)))
      (unless (and in-hunk (> (length line) 1) (memq (aref line 0) plain)
                   (not (= (aref line (max 0 (- (length line) 2))) ?\r)))
        (cond ((string-prefix-p "diff --git " line) (setq in-git t in-hunk nil) (funcall entered))
              ((string-prefix-p "@@ -" line) (setq in-git nil in-hunk t old-left 1 new-left 1)
               (when (string-match "\\`@@ -[0-9]+\\(?:,\\([0-9]+\\)\\)? \\+[0-9]+\\(?:,\\([0-9]+\\)\\)?" line)
                 (when (match-beginning 1) (setq old-left (string-to-number (match-string 1 line))))
                 (when (match-beginning 2) (setq new-left (string-to-number (match-string 2 line))))))
              ((and (not in-git) (not in-hunk) (string-prefix-p "--- " line)) (setq in-git t) (funcall entered))
              ((and in-hunk (not (and (> (length line) 0) (memq (aref line 0) '(?+ ?- ?\s ?\\ ?\n))))) (setq in-hunk nil)))
        (when (and (not in-hunk) (string-prefix-p header line))
          (let* ((raw (ngit-patch--unquote (string-trim-right (substring line 4) "\n")))
                 (path (if (and (> (length raw) 2)
                                (member (substring raw 0 2) '("a/" "b/")))
                           (substring raw 2) raw)))
            (unless (string= path "/dev/null")
              (setq wanted (funcall selected path)
                    current-path (or wanted path) attr-loaded nil
                    ngit-patch--whitespace-rules default-rules
                    ngit-patch--whitespace-tabwidth default-tabwidth))))
        (when (and current-path (not attr-loaded)
                   (> (length line) 0)
                   (or (= (aref line 0) marker)
                       (and (equal mode "fix") (not reverse) (= (aref line 0) ?\s))
                       (and (string-suffix-p "\r\n" line)
                            (memq (aref line 0)
                                  (if reverse '(?\s ?+) '(?\s ?-)))))
                   (not (string-prefix-p header line))
                   (let ((text (ngit-patch--strip-line (substring line 1))))
                     (or (string= text "")
                         (memq (aref text 0) '(?\s ?\t))
                         (string-match-p "[ \t\r\f\v]\\'" text))))
          (setq attr-loaded t)
          (let* ((attr (cdr (assoc "whitespace"
                                   (ngit-attrs repo current-path '("whitespace")))))
                 (parsed (and (stringp attr) (ngit-patch--parse-whitespace-rules attr))))
            (setq ngit-patch--whitespace-rules
                  (cond ((eq attr 'unset) nil)
                        ((eq attr 'set)
                         '(blank-at-eol blank-at-eof space-before-tab indent-with-non-tab))
                        (parsed (car parsed))
                        (t default-rules))
                  ngit-patch--whitespace-tabwidth
                  (if parsed (cdr parsed) default-tabwidth))))
        (when (and (> (length line) 1) (string-suffix-p "\r\n" line)
                   (memq (aref line 0) (if reverse '(?\s ?+) '(?\s ?-)))
                   (not (memq 'cr-at-eol ngit-patch--whitespace-rules)))
          (setq ngit-patch--whitespace-rules
                (cons 'cr-at-eol ngit-patch--whitespace-rules)))
        (when (and (> (length line) 0)
                   (or (= (aref line 0) marker)
                       (and (equal mode "fix") (not reverse) (= (aref line 0) ?\s)))
                   in-hunk wanted)
          (let* ((text (substring line 1))
                 (text (if (string-suffix-p "\n" text) (substring text 0 -1) text))
                 (end (length text))
                 (problem (and (> end 0)
                               (or (<= (aref text 0) ?\s) (<= (aref text (1- end)) ?\s))
                               (ngit-patch--ws-error-string text))))
            (when problem
              (when (and (= (aref line 0) marker)
                         (or (/= (aref text (1- end)) ?\r)
                             (ngit-patch--ws-error-string (substring text 0 -1))))
                (aset ngit-patch--ws-seen 3 (1+ (aref ngit-patch--ws-seen 3))))
              (ngit-patch--ws-error line-no problem text))))))
    (setq ngit-patch--whitespace-rules default-rules
          ngit-patch--whitespace-tabwidth default-tabwidth)))

(provide 'ngit-patch-whitespace)
;;; ngit-patch-whitespace.el ends here
