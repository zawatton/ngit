;;; ngit-diff-check.el --- whitespace diagnostics for diff --check -*- lexical-binding: t; -*-

;;; Commentary:

;; Implements the source-side checks in diff.c:checkdiff_consume and
;; ws.c:ws_check_emit_1.  Diagnostics are returned for the caller to print.

;;; Code:

(require 'ngit-xdiff)
(declare-function ngit-config-get "ngit-config" (repo key))

(defun ngit-diff-check--whitespace (repo)
  "Return enabled core.whitespace names from REPO, with Git defaults."
  (let* ((raw (ngit-config-get repo "core.whitespace"))
         (items (and (stringp raw) (split-string raw "," t "[ \t]+")))
         (items (or items '("blank-at-eol" "blank-at-eof" "space-before-tab")))
         (enabled '("blank-at-eol" "blank-at-eof" "space-before-tab"))
         (known '("blank-at-eol" "blank-at-eof" "space-before-tab"
                  "indent-with-non-tab" "tab-in-indent" "cr-at-eol")))
    (dolist (item items)
      (let* ((negative (string-prefix-p "-" item))
             (name (if negative (substring item 1) item))
             (names (if (equal name "trailing-space")
                        '("blank-at-eol" "blank-at-eof")
                      (and (member name known) (list name)))))
        (dolist (flag names)
          (if negative
              (setq enabled (delete flag enabled))
            (unless (member flag enabled)
              (setq enabled (append enabled (list flag))))))))
    enabled))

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

(defun ngit-diff-check--scan (repo path old new &optional path-label)
  "Return Git-style diagnostics for changed lines from OLD to NEW.
REPO supplies core.whitespace; PATH is the repository-relative attribute
path; PATH-LABEL overrides the displayed path.  Diagnostics are in source
line order.  This corresponds to checkdiff_consume and ws_check_emit_1."
  (let* ((opts (ngit-diff-check--whitespace repo))
         (shown (or path-label path))
         (r1 (ngit-xdiff--split-shared old))
         (r2 (ngit-xdiff--split-shared new))
         (script (ngit-xdiff--diff-script r1 r2 t))
         (out nil) (tabwidth (ngit-diff-check--tabwidth repo)) i line n
         (rawline nil) (checks nil) problems)
    (dolist (change script)
      (let ((limit (+ (aref change 1) (aref change 3))))
        (setq i (aref change 1))
        (while (< i limit)
          (setq rawline (aref r2 i) line rawline n (length rawline))
          (when (and (> n 0) (= (aref line (1- n)) 10)) (setq n (1- n)))
          (when (and (> n 0) (= (aref line (1- n)) 13)
                     (member "cr-at-eol" opts))
            (setq n (1- n)))
          (setq checks (substring line 0 n))
          (setq problems nil)
          (when (and (member "blank-at-eol" opts) (> n 0)
                     (or (memq (aref line (1- n)) '(32 9))
                         (and (not (member "cr-at-eol" opts)) (= (aref line (1- n)) 13))))
            (push "trailing whitespace" problems))
          (when (and (member "space-before-tab" opts)
                     (string-match "\\` +\t" checks))
            (push "space before tab in indent" problems))
          (when (and (member "indent-with-non-tab" opts)
                     (string-match "\\` +" checks)
                     (>= (length (match-string 0 checks)) tabwidth))
            (push "indent with spaces" problems))
          (when (and (member "tab-in-indent" opts)
                     (string-match "\\`[ \t]*\t" checks))
            (push "tab in indent" problems))
          (when (and (>= n 7)
                     (or (string-prefix-p "<<<<<<< " (substring line 0 n))
                         (string-prefix-p "=======" (substring line 0 n))
                         (string-prefix-p ">>>>>>> " (substring line 0 n))))
            (push (format "%s:%d: leftover conflict marker" shown (1+ i)) out))
          (when problems
            (push (format "%s:%d: %s.\n+%s" shown (1+ i)
                          (mapconcat #'identity (nreverse problems) ", ")
                          (if (and (> (length rawline) 0)
                                   (= (aref rawline (1- (length rawline))) 10))
                              rawline (concat rawline "\n"))) out))
          (setq i (1+ i)))))
    ;; diff.c:check_blank_at_eof reports the first newly added blank EOF line.
    (when (and (member "blank-at-eof" opts)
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
