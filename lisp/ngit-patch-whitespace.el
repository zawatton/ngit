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
(defun ngit-patch--warn-whitespace (repo data label reverse mode &optional quiet details-only summary-only)
  "Report whitespace problems in DATA using REPO attributes and MODE.
LABEL names the patch input; REVERSE selects reverse-apply line markers.
QUIET suppresses the aggregate line, DETAILS-ONLY skips that aggregate, and
SUMMARY-ONLY suppresses per-line detail while retaining counts."
  (let ((line-no 0) (count 0) (fixed 0) (details 0) (pending-blank nil)
        (marker (if reverse ?- ?+)) (header (if reverse "--- " "+++ "))
        (current-path nil) (attr-loaded nil)
        (default-rules ngit-patch--whitespace-rules)
        (default-tabwidth ngit-patch--whitespace-tabwidth))
    (dolist (line (append (ngit-xdiff--split data) (list "")))
      (setq line-no (1+ line-no))
      (when (string-prefix-p header line)
        (let* ((raw (ngit-patch--unquote (string-trim-right (substring line 4) "\n")))
               (path (if (and (> (length raw) 2)
                              (member (substring raw 0 2) '("a/" "b/")))
                         (substring raw 2) raw)))
          (unless (string= path "/dev/null")
            (setq current-path path attr-loaded nil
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
      (when (and (memq 'blank-at-eof ngit-patch--whitespace-rules)
                 pending-blank
                 (not (and (> (length line) 0) (= (aref line 0) marker)
                           (string= (ngit-patch--strip-line (substring line 1)) ""))))
        (when (or (string= line "") (string-prefix-p "-- " line)
                  (string-prefix-p "diff --git " line))
          (setq count (1+ count))
          (when (or (equal mode "error-all") (< details 5))
            (setq details (1+ details))
            (unless (or quiet summary-only)
              (ngit-native-write-stderr
               (concat label ":" (number-to-string pending-blank)
                       ": new blank line at EOF.\n+\n")))))
        (setq pending-blank nil))
      (when (and (> (length line) 0)
                 (or (= (aref line 0) marker)
                     (and (equal mode "fix") (not reverse) (= (aref line 0) ?\s)))
                 (not (string-prefix-p header line))
                 (not (string-prefix-p "-- " line)))
        (let* ((text (substring line 1))
               (text (if (string-suffix-p "\n" text) (substring text 0 -1) text)))
          (cond
           ((string= text "")
            (when (and (= (aref line 0) marker) (not pending-blank))
              (setq pending-blank line-no)))
           ((ngit-patch--ws-error-string text)
            (setq count (1+ count))
            (when (and (= (aref line 0) marker)
                       (ngit-patch--ws-error-string
                        (if (string-suffix-p "\r" text) (substring text 0 -1) text)))
              (setq fixed (1+ fixed)))
            (when (or (equal mode "error-all") (< details 5))
              (setq details (1+ details))
              (unless (or quiet summary-only)
                (ngit-native-write-stderr
                 (concat label ":" (number-to-string line-no) ": "
                         (ngit-patch--ws-error-string text) ".\n"
                         text "\n")))))))))
      (setq ngit-patch--whitespace-rules default-rules
            ngit-patch--whitespace-tabwidth default-tabwidth)
      (unless details-only
        (when (> count 0)
          (when (> count details)
            (unless quiet
              (ngit-native-write-stderr
               (format "warning: squelched %d whitespace error%s\n"
                       (- count details) (if (= (- count details) 1) "" "s")))))
          (unless quiet
            (ngit-native-write-stderr
             (if (and (equal mode "fix") (> fixed 0))
                 (format "warning: %d line%s applied after fixing whitespace errors.\n"
                         fixed (if (= fixed 1) "" "s"))
               (format "%s: %d line%s add%s whitespace errors.\n"
                       (if (member mode '("error" "error-all")) "error" "warning")
                       count (if (= count 1) "" "s") (if (= count 1) "s" "")))))))
    count))

(provide 'ngit-patch-whitespace)
;;; ngit-patch-whitespace.el ends here
