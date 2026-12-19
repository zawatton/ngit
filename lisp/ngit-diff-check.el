;;; ngit-diff-check.el --- whitespace diagnostics for diff --check -*- lexical-binding: t; -*-

;;; Commentary:

;; Implements the source-side checks in diff.c:checkdiff_consume and
;; ws.c:ws_check_emit_1.  Diagnostics are returned for the caller to print.

;;; Code:

(require 'ngit-xdiff)
(declare-function ngit-config-get "ngit-config" (repo key))

(defvar ngit-diff-check--configured nil "Parsed core.whitespace, as (VALUE . RULES).")
(defvar ngit--pp-color)
(defvar ngit-diff-format--ws-rules)
(declare-function ngit-diff-format--ws-check "ngit-diff-format" (line rules set ws))
(declare-function ngit-patch--parse-whitespace-rules "ngit-patch-whitespace"
                  (value &optional base-rules base-tabwidth))
(declare-function ngit-attrs "ngit-match" (repo path names))

(defun ngit-diff-check-rules (repo path)
  "Whitespace rules (NAMES . TABWIDTH) for PATH, as ws.c's whitespace_rule."
  (let* ((value (ngit-config-get repo "core.whitespace"))
         (default (if (stringp value)
                      (if (equal value (car ngit-diff-check--configured))
                          (cdr ngit-diff-check--configured)
                        (require 'ngit-patch-whitespace)
                        (cdr (setq ngit-diff-check--configured
                                   (cons value (ngit-patch--parse-whitespace-rules value)))))
                    ngit-diff-format--ws-rules))
         (attribute (and repo (cdr (assoc "whitespace"
                                          (ngit-attrs repo path '("whitespace")))))))
    (cond ((stringp attribute)
           (require 'ngit-patch-whitespace)
           (ngit-patch--parse-whitespace-rules attribute))
          ((eq attribute 'set)
           (cons '(blank-at-eol blank-at-eof space-before-tab indent-with-non-tab)
                 (cdr default)))
          ((eq attribute 'unset) (cons nil (cdr default)))
          (t default))))

(defun ngit-diff-check--tabwidth (repo)
  "Return the configured core.whitespace tabwidth from REPO."
  (let* ((raw (ngit-config-get repo "core.whitespace"))
         (items (and (stringp raw) (split-string raw "," t "[ \t]+")))
         (width 8))
    (dolist (item items)
      (when (string-match "\\`tabwidth=\\([0-9]+\\)\\'" item)
        (setq width (max 1 (string-to-number (match-string 1 item)))))
      (when (string-prefix-p "-tabwidth=" item)
        (setq width 8)))
    width))

(defconst ngit-diff-check--errors
  '((blank-at-eol . "trailing whitespace")
    (space-before-tab . "space before tab in indent")
    (indent-with-non-tab . "indent with spaces")
    (tab-in-indent . "tab in indent"))
  "ws.c's whitespace_error_string.")

(defun ngit-diff-check--scan (repo path old new &optional path-label)
  "Return Git-style diagnostics for changed lines from OLD to NEW.
REPO supplies core.whitespace; PATH is the repository-relative attribute
path; PATH-LABEL overrides the displayed path.  Diagnostics are in source
line order.  This corresponds to checkdiff_consume and ws_check_emit_1."
  (let* ((rules (ngit-diff-check-rules repo path))
         (shown (or path-label path))
         (r1 (ngit-xdiff--split-shared old))
         (r2 (ngit-xdiff--split-shared new))
         (script (ngit-xdiff--diff-script r1 r2 t))
         (out nil) (set (ngit-diff-slot 'new)) (ws (ngit-diff-slot 'whitespace))
         i line n)
    (dolist (change script)
      (let ((limit (+ (aref change 1) (aref change 3))))
        (setq i (aref change 1))
        (while (< i limit)
          (setq line (aref r2 i) n (length line))
          (when (and (> n 0) (= (aref line (1- n)) 10)) (setq n (1- n)))
          (when (and (>= n 7)
                     (or (string-prefix-p "<<<<<<< " (substring line 0 n))
                         (string-prefix-p "=======" (substring line 0 n))
                         (string-prefix-p ">>>>>>> " (substring line 0 n))))
            (push (format "%s:%d: leftover conflict marker" shown (1+ i)) out))
          (let* ((text (substring line 0 n))
                 (checked (ngit-diff-format--ws-check text rules set ws)))
            (when (car checked)
              (push (format "%s:%d: %s.\n%s\n" shown (1+ i)
                            (mapconcat #'cdr
                                       (seq-filter (lambda (e) (memq (car e) (car checked)))
                                                   ngit-diff-check--errors)
                                       ", ")
                            (if ngit--pp-color (concat set "+\e[m" (cdr checked))
                              (concat "+" text)))
                    out)))
          (setq i (1+ i)))))
    ;; diff.c:check_blank_at_eof reports the first newly added blank EOF line.
    (when (and (memq 'blank-at-eof (car rules))
               (> (ngit-diff-check--count-trailing-blank new)
                  (ngit-diff-check--count-trailing-blank old)))
      (let ((cnt (ngit-diff-check--count-trailing-blank new)))
        (push (format "%s:%d: new blank line at EOF." shown
                      (max 1 (- (ngit-diff-check--count-lines new) cnt -1))) out)))
    (nreverse out)))

(defun ngit-diff-check--count-lines (text)
  "Count LF-terminated lines and a final unterminated record in TEXT."
  (let ((i 0) (n (length text)) (count 0))
    (while (< i n)
      (when (= (aref text i) 10) (setq count (1+ count)))
      (setq i (1+ i)))
    (+ count (if (and (> n 0) (/= (aref text (1- n)) 10)) 1 0))))

(defun ngit-diff-check--count-trailing-blank (text)
  "Count blank records at the end of TEXT."
  (let* ((records (ngit-xdiff--split-shared text)) (i (1- (length records)))
         (count 0) (blank t) rec n j)
    (while (and (>= i 0) blank)
      (setq rec (aref records i) n (length rec) j 0)
      (when (and (> n 0) (= (aref rec (1- n)) 10)) (setq n (1- n)))
      (while (and (< j n) (memq (aref rec j) '(32 9 13))) (setq j (1+ j)))
      (if (= j n) (setq count (1+ count) i (1- i)) (setq blank nil)))
    count))

(provide 'ngit-diff-check)

;;; ngit-diff-check.el ends here
