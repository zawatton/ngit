;;; ngit-patch.el --- Patch parsing and application -*- lexical-binding: t; -*-

;;; Commentary:

;; Unified patch application keeps strict context by default; explicit -C
;; permits Git-compatible outer-context reduction after a strict search fails.

;;; Code:

(require 'ngit-diff-stat-layout)
(require 'ngit-patch-common)
(require 'ngit-cli-usage)

(require 'ngit-checkout)


(defvar ngit-rerere-index-bytes)
(defvar ngit--attr-skip-index)
(defvar ngit-binary-patch-quiet)
(defvar ngit--stat-width-fixed)
(defvar ngit--pp-color)
(defvar ngit-diff--mark-blank-eof)
(defvar ngit-diff--word-diff-mode)
(defvar ngit-diff--word-diff-regex)
(defvar ngit-diff--color-moved-mode)
(defvar ngit-diff--color-moved-ws)
(defvar ngit-xdiff-algorithm)
(defvar ngit-xdiff-anchors)
(defvar ngit-xdiff-ignore-regexes)
(defvar ngit-xdiff-indent-heuristic)

(declare-function ngit-patch--recount-data "ngit-patch-options")
(declare-function ngit-patch--find-hunk-flex "ngit-patch-options")

(defvar ngit-patch--ignore-space-mode nil
  "Whitespace comparison mode for the current apply invocation.")
(defvar ngit-patch--whitespace-mode "warn"
  "Whitespace error policy for the current apply invocation.")
(defvar ngit-patch--whitespace-rules nil
  "Active whitespace rules for the current apply invocation.")
(defvar ngit-patch--whitespace-tabwidth 8
  "Tab width for whitespace checks in the current apply invocation.")
(defconst ngit-patch--default-whitespace-rules
  '(blank-at-eol blank-at-eof space-before-tab))
(defvar ngit-patch--match-used-whitespace-fix nil
  "Non-nil when the selected fragment match required whitespace fixing.")
(defvar ngit-patch--context-min nil "Minimum matching context required by git apply -C.")
(defvar ngit-patch--unidiff-zero nil "Whether context-free unified hunks are accepted.")
(defvar ngit-patch--inaccurate-eof nil "Whether to tolerate inaccurate final-newline markers.")
(defvar ngit-patch--allow-overlap nil "Whether later hunks may match already patched lines.")
(defvar ngit-patch--unsafe-paths nil "Whether paths outside the work tree are permitted.")
(defvar ngit-patch--verbose nil "Whether to tell which hunks moved or failed (apply --verbose).")
(defvar ngit-patch--ws-seen nil
  "[LABEL QUIET COUNT FIXED] for the whitespace errors of a patch, or nil to look for none.")
(defvar ngit-patch--parsed nil "The patches that `ngit-patch--parse' has finished, last first.")
(defvar ngit-patch--recount nil "Whether hunk line counts are recalculated from their bodies.")

;;;; Unified diff parser

(defun ngit-patch--strip-line (line)
  (if (and (> (length line) 0) (= (aref line (1- (length line))) ?\n))
      (substring line 0 -1) line))

(defun ngit-patch--unquote (text)
  "Decode a C-quoted header name, retaining unquoted spaces."
  (if (not (string-prefix-p "\"" text)) text
    (require 'ngit-match)
    (let ((decoded (ngit--attr-unquote text)))
      (if decoded (car decoded) text))))

(defvar ngit-patch--p-value 1)

(defun ngit-patch--dev-null-p (line prefix)
  "Test is_dev_null on the literal header, before C unquoting."
  (string-match-p (concat "\\`" (regexp-quote prefix) "/dev/null[ \t\r\n]") line))

(defun ngit-patch--tree-name (name)
  "Strip the selected number of tree components from NAME."
  (let ((start 0) (left ngit-patch--p-value) slash)
    (while (and (> left 0) (setq slash (string-search "/" name start)))
      (setq start (1+ slash) left (1- left)))
    (and (= left 0) (not (string-prefix-p "/" name)) (substring name start))))

(defun ngit-patch--header-name (line)
  "Find apply.c's default name only when both diff header names agree."
  (let ((text (substring (ngit-patch--strip-line line) 11)))
    (if (string-prefix-p "\"" text)
        (progn
          (require 'ngit-match)
          (let* ((first (ngit--attr-unquote text))
                 (a (and first (ngit-patch--tree-name (car first))))
                 ;; git_header_name compares an unquoted second name with
                 ;; the original line length, including its newline.
                 (rest (and first (string-trim-left (substring line (+ 11 (cdr first))))))
                 (b (and rest (ngit-patch--tree-name (ngit-patch--unquote rest)))))
            (and a (equal a b) a)))
      (let ((quote (string-search "\"" text)) found)
        (if quote
            (let* ((a (ngit-patch--tree-name (substring text 0 quote)))
                   (b (ngit-patch--tree-name (ngit-patch--unquote (substring text quote)))))
              (setq found (and a b (string-prefix-p (concat b " ") a) b)))
          (let ((start 0) space tab at)
            (while (and (not found)
                        (progn
                          (setq space (string-search " " text start)
                                tab (string-search "\t" text start)
                                at (if (and tab (or (not space) (< tab space))) tab space))))
              (let ((a (ngit-patch--tree-name (substring text 0 at)))
                    (b (ngit-patch--tree-name (substring text (1+ at)))))
                (when (and a (equal a b)) (setq found a)))
              (setq start (1+ at)))))
        found))))

(defun ngit-patch--path (line prefix &optional count fallback keep-tabs)
  "Read find_name's filename, component stripping and unquoted fallback."
  (let* ((text (substring (ngit-patch--strip-line line) (length prefix)))
         (left (or count ngit-patch--p-value)) (start 0) slash name decoded gnu)
    ;; find_name_gnu returns a successful empty string at -p0. If unquoting
    ;; or component stripping fails, find_name_common reads the ORIGINAL
    ;; header, including its quotes, and may use the default name.
    (when (string-prefix-p "\"" text)
      (require 'ngit-match)
      (setq decoded (ngit--attr-unquote text))
      (when decoded
        (let* ((quoted (car decoded)) (nul (string-search (unibyte-string 0) quoted))
               (strip left) (at 0))
          ;; strchr and the consumers of the detached C buffer stop at NUL.
          (when nul (setq quoted (substring quoted 0 nul)))
          (while (and (> strip 0) (setq slash (string-search "/" quoted at)))
            (setq at (1+ slash) strip (1- strip)))
          (when (= strip 0)
            (setq gnu t name (substring quoted at))))))
    (unless gnu
      (let ((tab (and (not keep-tabs) (string-search "\t" text))))
        (when tab (setq text (substring text 0 tab))))
      ;; Without an explicit end, find_name also stops at a carriage return.
      (when (string-suffix-p "\n" line)
        (setq text (substring text 0 (string-search "\r" text))))
      (while (and (> left 0) (setq slash (string-search "/" text start)))
        (setq start (1+ slash) left (1- left)))
      (when (and (= left 0) (< start (length text)))
        (setq name (substring text start)))
      (when (and fallback
                 (or (not name) (and (< (length fallback) (length name))
                                    (string-prefix-p fallback name))))
        (setq name fallback)))
    ;; /dev/null is recognized only by is_dev_null on the literal header.
    ;; find_name squashes slashes; git_header_name deliberately does not.
    (and name (replace-regexp-in-string "/+" "/" name))))

(defun ngit-patch--traditional-path (line prefix &optional count fallback)
  "Read a traditional filename, excluding apply.c's diff_timestamp_len suffix."
  (let* ((text (ngit-patch--strip-line line))
         (stamp (string-match
                      (concat "\\(?:\t\\| +\\)\\(?:[0-9][0-9]\\)?[0-9][0-9]-[0-9][0-9]-[0-9][0-9]"
                              "\\(?: [0-9][0-9]:[0-9][0-9]:[0-9][0-9]\\(?:\\.[0-9]+\\)?\\)?"
                              "\\(?: [+-][0-9][0-9]:?[0-9][0-9]\\)?\\'")
                      text (length prefix))))
    ;; A recognized timestamp supplies an explicit end, so earlier tabs
    ;; belong to the filename. Without one, find_name terminates at a tab.
    (ngit-patch--path (if stamp (substring text 0 stamp) line)
                      prefix count fallback (and stamp t))))

(defun ngit-patch--check-header-name (patch line)
  "Reject a Git header missing a required name after component stripping."
  (when (plist-get patch :git)
    (cond
     ((and (not (plist-get patch :old)) (not (plist-get patch :new)))
      (ngit--die-with 128
                      "error: git diff header lacks filename information when removing %d leading pathname component%s (line %d)"
                      ngit-patch--p-value (if (= ngit-patch--p-value 1) "" "s") line))
     ((or (and (not (plist-get patch :old)) (not (plist-get patch :is-new)))
          (and (not (plist-get patch :new)) (not (plist-get patch :is-delete)))
          (and (or (plist-get patch :old-header) (plist-get patch :new-header))
               (not (and (not (plist-get patch :rename)) (not (plist-get patch :copy))
                         (or (and (plist-get patch :is-new) (not (plist-get patch :old)))
                             (and (plist-get patch :is-delete) (not (plist-get patch :new))))))
               (or (and (not (plist-get patch :old-header)) (not (plist-get patch :is-new)))
                   (and (not (plist-get patch :new-header)) (not (plist-get patch :is-delete))))))
      (ngit--die-with 128 "error: git diff header lacks filename information (line %d)" line)))))

(defun ngit-patch--epoch-header-p (line)
  "Recognize GNU diff's epoch timestamp, including its numeric timezone."
  (when (string-match
         "\t\\(1969-12-31\\|1970-01-01\\) \\([0-2][0-9]\\):\\([0-5][0-9]\\):00\\(?:\\.0+\\)? \\([-+]\\)\\([0-2][0-9]\\):?\\([0-5][0-9]\\)\n\\'"
         line)
    (let ((day (match-string 1 line))
          (minutes (+ (* 60 (string-to-number (match-string 2 line)))
                      (string-to-number (match-string 3 line))))
          (zone (* (if (equal (match-string 4 line) "-") -1 1)
                   (+ (* 60 (string-to-number (match-string 5 line)))
                      (string-to-number (match-string 6 line))))))
      (= (- minutes zone) (if (equal day "1969-12-31") 1440 0)))))

(defun ngit-patch--hunk-header (line)
  (when (and (string-suffix-p "\n" line)
             (string-match "\\`@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@" line))
    (let ((section (substring line (match-end 0) (1- (length line)))))
      (vector (string-to-number (match-string 1 line))
            (string-to-number (or (match-string 2 line) "1"))
            (string-to-number (match-string 3 line))
            (string-to-number (or (match-string 4 line) "1")) nil 0 0 section nil nil))))

(defvar ngit-patch--directory nil
  "Where apply was started, from the top of the work tree, or nil there.")

(defvar ngit-patch--root nil
  "The argument of apply --directory with a final slash, or nil.")

(defun ngit-patch--guess-level (name)
  "How many leading directories to drop from NAME of a plain diff, or -1.
A name that leads into the directory of the command, with or without a
first part like a/, tells it."
  (let* ((name (and name (concat ngit-patch--root name)))
         (slash (and name (string-search "/" name))) (dir ngit-patch--directory))
    (cond ((null name) -1)
          ((null slash) 0)
          ((null dir) -1)
          ((string-prefix-p dir name) (cl-count ?/ dir))
          ((string-prefix-p dir (substring name (1+ slash))) (1+ (cl-count ?/ dir)))
          (t -1))))

(defun ngit-patch--parse (data &optional p-value retain-hunks)
  "Parse DATA into patch plists, ignoring mail and diffstat headers."
  (let* ((lines (ngit-xdiff--split data)) (n (length lines)) (i 0)
         (ngit-patch--p-value (or p-value 1)) (p-known (not (null p-value)))
         (patches nil) (no-newlines 0) current hunk malformed-traditional)
    (while (< i n)
      (let* ((line (aref lines i))
             (header-line (seq-some
                           (lambda (prefix) (string-prefix-p prefix line))
                           '("index " "old mode " "new mode " "new file mode "
                             "deleted file mode " "similarity index " "dissimilarity index "
                             "rename old " "rename new " "rename from " "rename to "
                             "copy from " "copy to " "--- " "+++ "))))
        ;; parse_single_patch consumes only consecutive fragments. A gap
        ;; returns to find_header, which rejects any later orphan fragment.
        (when (and current hunk (not (string-prefix-p "@@ -" line)))
          (plist-put current :hunks (append (plist-get current :hunks) (list hunk)))
          (setq ngit-patch--parsed (push current patches))
          (setq current nil hunk nil))
        ;; parse_git_diff_header stops at the first non-header line. Once
        ;; hunks or binary data begin, trailing mail prose is never metadata.
        (when (and (plist-get current :header-open)
                   (or (not header-line) (not (string-suffix-p "\n" line))))
          (ngit-patch--check-header-name current (- (1+ i) no-newlines))
          (setq current (plist-put current :header-open nil)))
        (cond
         ((and (not current) (string-prefix-p "@@ -" line)
               (string-suffix-p "\n" line)
               (ngit-patch--hunk-header line))
          (ngit--die-with 128 "error: patch fragment without header at line %d: %s"
                          (- (1+ i) no-newlines) (ngit-patch--strip-line line)))
         ((string-prefix-p "diff --git " line)
          (when current
            (ngit-patch--check-header-name current (- (1+ i) no-newlines))
            (when hunk (plist-put current :hunks (append (plist-get current :hunks) (list hunk))))
            (setq ngit-patch--parsed (push current patches)))
          (let ((name (ngit-patch--header-name line)))
            (setq current (list :hunks nil :old-mode #o100644 :new-mode #o100644
                                :mode-known nil :git t :header-open t
                                :header-line (- (+ i 2) no-newlines)
                                :old name :new name)
                  hunk nil)))
         ((and (plist-get current :header-open) (string-prefix-p "index " line))
          (let* ((text (ngit-patch--strip-line line))
                 (space (string-search " " text 6))
                 (dots (string-search ".." text 6)))
            (when dots
              (setq current (plist-put current :old-oid (substring text 6 dots)))
              (setq current (plist-put current :new-oid (substring text (+ dots 2) space))))
            (when space
              (let ((mode (substring text (1+ space))))
                (when (string-match-p "\\`[0-7]+\\'" mode)
                  (setq current (plist-put current :old-mode (string-to-number mode 8)))
                  (setq current (plist-put current :new-mode (string-to-number mode 8)))
                  (setq current (plist-put current :mode-known t)))))))
         ((and current (not hunk) (not (plist-get current :hunks))
               (or (equal line "GIT binary patch\n")
                   (and (or (string-prefix-p "Binary files " line)
                            (string-prefix-p "Files " line))
                        (string-suffix-p " differ\n" line))))
          (ngit-patch--check-header-name current (- (1+ i) no-newlines))
          (require 'ngit-binary-patch)
          (if (equal line "GIT binary patch\n")
              (let ((binary (ngit-binary-patch-parse lines (1+ i))))
                (setq current (plist-put current :binary (car binary))
                      i (1- (cdr binary))))
            (setq current (plist-put current :binary (list nil nil))))
          (when (= (plist-get current :old-mode) 0)
            (setq current (plist-put current :old nil)))
          (when (= (plist-get current :new-mode) 0)
            (setq current (plist-put current :new nil))))
         ((and (plist-get current :header-open)
               (or (string-prefix-p "similarity index " line)
                   (string-prefix-p "dissimilarity index " line)))
          (let ((score (string-to-number
                        (ngit-patch--strip-line
                         (substring line (if (string-prefix-p "similarity index " line) 17 20))))))
            (when (<= score 100)
              (setq current (plist-put current :score score)))))
         ((and (plist-get current :header-open) (string-prefix-p "new file mode " line))
          (setq current (plist-put current :is-new t))
          (setq current (plist-put current :old nil))
          (setq current (plist-put current :mode-known t))
          (setq current (plist-put current :old-mode 0))
          (setq current (plist-put current :new-mode (string-to-number (substring line 14) 8))))
         ((and (plist-get current :header-open) (string-prefix-p "deleted file mode " line))
          (setq current (plist-put current :is-delete t))
          (setq current (plist-put current :new nil))
          (setq current (plist-put current :mode-known t))
          (setq current (plist-put current :old-mode (string-to-number (substring line 18) 8)))
          (setq current (plist-put current :new-mode 0)))
         ((and (plist-get current :header-open) (string-prefix-p "old mode " line))
          (setq current (plist-put current :mode-change t))
          (setq current (plist-put current :mode-known t))
          (setq current (plist-put current :old-mode (string-to-number (substring line 9) 8))))
         ((and (plist-get current :header-open) (string-prefix-p "new mode " line))
          (setq current (plist-put current :mode-change t))
          (setq current (plist-put current :mode-known t))
          (setq current (plist-put current :new-mode (string-to-number (substring line 9) 8))))
         ((and (plist-get current :header-open)
               (or (string-prefix-p "rename from " line) (string-prefix-p "rename old " line)
                   (string-prefix-p "copy from " line)))
          (setq current (plist-put current :old-header t))
          (when (string-prefix-p "copy " line) (setq current (plist-put current :copy t)))
          (when (string-prefix-p "rename " line) (setq current (plist-put current :rename t)))
          (setq current (plist-put current :old
                                   (ngit-patch--path line
                                                     (cond ((string-prefix-p "copy from " line) "copy from ")
                                                           ((string-prefix-p "rename old " line) "rename old ")
                                                           (t "rename from "))
                                                     (max 0 (1- ngit-patch--p-value)) nil t))))
         ((and (plist-get current :header-open)
               (or (string-prefix-p "rename to " line) (string-prefix-p "rename new " line)
                   (string-prefix-p "copy to " line)))
          (setq current (plist-put current :new-header t))
          (when (string-prefix-p "copy " line) (setq current (plist-put current :copy t)))
          (when (string-prefix-p "rename " line) (setq current (plist-put current :rename t)))
          (setq current (plist-put current :new
                                   (ngit-patch--path line
                                                     (cond ((string-prefix-p "copy to " line) "copy to ")
                                                           ((string-prefix-p "rename new " line) "rename new ")
                                                           (t "rename to "))
                                                     (max 0 (1- ngit-patch--p-value)) nil t))))
         ((and (string-prefix-p "--- " line)
               (or (and (plist-get current :header-open) (not hunk)
                        (not (plist-get current :hunks)))
                   (and (>= (length line) 6) (< (+ i 2) n)
                        (string-prefix-p "+++ " (aref lines (1+ i)))
                        (string-prefix-p "@@ -" (aref lines (+ i 2))))))
          (if (and (plist-get current :header-open) (not hunk)
                   (not (plist-get current :hunks)))
              (let ((name (and (not (ngit-patch--dev-null-p line "--- "))
                               (ngit-patch--path line "--- "))))
                (when (and name (plist-get current :old)
                           (not (equal name (plist-get current :old))))
                  (ngit--die-with 128 "error: git apply: bad git-diff - inconsistent old filename on line %d"
                                  (plist-get current :header-line)))
                (setq current (plist-put current :old-header t))
                (setq current (plist-put current :old name)))
            (when current
              (ngit-patch--check-header-name current (- (1+ i) no-newlines))
              (when hunk (plist-put current :hunks (append (plist-get current :hunks) (list hunk))))
              (setq ngit-patch--parsed (push current patches)))
            (let* ((second (and (< (1+ i) n) (aref lines (1+ i))))
                   ;; is_dev_null tests the literal header, not find_name's
                   ;; result: an empty name may still fall back to the old one.
                   (old-null (ngit-patch--dev-null-p line "--- "))
                   (new-null (and second (ngit-patch--dev-null-p second "+++ ")))
                   (first-name (ngit-patch--traditional-path line "--- " 0))
                   (second-name (and second (ngit-patch--traditional-path second "+++ " 0)))
                   (p (if old-null -1 (ngit-patch--guess-level first-name)))
                   (q (if new-null -1 (ngit-patch--guess-level second-name))))
              (unless (and second (string-prefix-p "+++ " second))
                (ngit--die-with 128 "error: No valid patches in input"))
              (when (< p 0) (setq p q))
              (when (and (not p-known) (>= p 0) (= p q))
                (setq ngit-patch--p-value p p-known t))
              (let* ((old (ngit-patch--traditional-path line "--- "))
                     (name (if (and new-null (not old-null)) old
                             (ngit-patch--traditional-path second "+++ " nil
                                                           (and (not old-null) old))))
                     ;; parse_traditional_patch checks both /dev/null names
                     ;; before guessing creation/deletion from timestamps.
                     (creation (or old-null
                                   (and (not new-null) (ngit-patch--epoch-header-p line))))
                     (deletion (and (not creation)
                                    (or new-null (ngit-patch--epoch-header-p second)))))
                (unless name
                  (ngit--die-with 128 "error: unable to find filename in patch at line %d"
                                  (- (1+ i) no-newlines)))
                (setq current (list :hunks nil :old-mode #o100644 :new-mode #o100644
                                    :mode-known nil :old (and (not creation) name)
                                    :new (and (not deletion) name))
                      hunk nil i (1+ i))))))
         ((and (not current) (string-prefix-p "--- " line))
          ;; Skip prose before a later patch, but reject it as the only candidate.
          (setq malformed-traditional t))
         ((and (plist-get current :header-open) (string-prefix-p "+++ " line))
          (let ((name (and (not (ngit-patch--dev-null-p line "+++ "))
                           (ngit-patch--path line "+++ "))))
            (when (and name (plist-get current :new)
                       (not (equal name (plist-get current :new))))
              (ngit--die-with 128 "error: git apply: bad git-diff - inconsistent new filename on line %d"
                              (plist-get current :header-line)))
            (setq current (plist-put current :new-header t))
            (setq current (plist-put current :new name))))
         ((and current (string-prefix-p "@@ " line))
          (ngit-patch--check-header-name current (- (1+ i) no-newlines))
          (when hunk (plist-put current :hunks (append (plist-get current :hunks) (list hunk))))
          (setq hunk (ngit-patch--hunk-header line))
          ;; parse_fragment consumes exactly the two declared line counts.
          ;; A header, EOF, or an unterminated body before then is corruption,
          ;; never permission to replace bytes that were not in the preimage.
          (unless (and hunk (string-suffix-p "\n" line))
            (ngit--die-with 128 "error: corrupt patch at line %d" (- (1+ i) no-newlines)))
          (aset hunk 9 (- (1+ i) no-newlines))
          (let ((old (aref hunk 1)) (new (aref hunk 3))
                (j (1+ i)) (changes 0) body)
            (while (and (< j n) (or (/= old 0) (/= new 0)))
              (let* ((text (aref lines j))
                     (kind (and (> (length text) 0) (aref text 0))))
                (unless (and (string-suffix-p "\n" text)
                             (memq kind '(?\n ?\s ?- ?+ ?\\)))
                  (ngit--die-with 128 "error: corrupt patch at line %d" (- (1+ j) no-newlines)))
                (cond
                 ((= kind ?\\)
                  (unless (and (>= (length text) 12) (string-prefix-p "\\ " text))
                    (ngit--die-with 128 "error: corrupt patch at line %d" (- (1+ j) no-newlines)))
                  (when (and body (string-suffix-p "\n" (car body)))
                    (setcar body (substring (car body) 0 -1))))
                 (t
                  ;; GNU diff omits the space on empty context lines.
                  (when (= kind ?\n) (setq kind ?\s text " \n"))
                  (unless (= kind ?+) (setq old (1- old)))
                  (unless (= kind ?-) (setq new (1- new)))
                  (unless (= kind ?\s) (setq changes (1+ changes)))
                  (push text body))))
              (setq j (1+ j)))
            (unless (and (= old 0) (= new 0) (> changes 0))
              (ngit--die-with 128 "error: corrupt patch at line %d" (- (1+ j) no-newlines)))
            ;; The last no-newline marker is outside parse_fragment's loop,
            ;; and unlike interior markers does not advance state->linenr.
            (when (and (< j n) (> (length (aref lines j)) 12)
                       (string-prefix-p "\\ " (aref lines j)))
              (when (and body (string-suffix-p "\n" (car body)))
                (setcar body (substring (car body) 0 -1)))
              (setq j (1+ j) no-newlines (1+ no-newlines)))
            (when retain-hunks
              (aset hunk 8 (mapconcat #'identity (seq-subseq lines i j) "")))
            (aset hunk 4 (nreverse body))
            (aset hunk 5 (aref hunk 1))
            (aset hunk 6 (aref hunk 3))
            (setq i (1- j)))))
        ;; check_header_line rejects conflicting extensions immediately,
        ;; remembering the first extension's physical line for its diagnostic.
        (when (plist-get current :header-open)
          (let ((extensions 0) (lineno (- (1+ i) no-newlines)))
            (dolist (flag '(:is-new :is-delete :rename :copy))
              (when (plist-get current flag) (setq extensions (1+ extensions))))
            (when (> extensions 1)
              (ngit--die-with 128 "error: inconsistent header lines %d and %d"
                              (plist-get current :extension-line) lineno))
            (when (and (> extensions 0) (not (plist-get current :extension-line)))
              (setq current (plist-put current :extension-line lineno)))))
        (when (and (plist-get current :git) (not hunk)
                   (seq-some (lambda (prefix) (string-prefix-p prefix line))
                             '("diff --git " "index " "old mode " "new mode "
                               "new file mode " "deleted file mode "
                               "similarity index " "dissimilarity index "
                               "rename old " "rename new " "rename from " "rename to "
                               "copy from " "copy to "
                               "--- " "+++ ")))
          (setq current (plist-put current :header-end (- (+ i 2) no-newlines)))))
      (setq i (1+ i)))
    (when current
      (ngit-patch--check-header-name current (- (1+ i) no-newlines))
      (when hunk (plist-put current :hunks (append (plist-get current :hunks) (list hunk))))
      (setq ngit-patch--parsed (push current patches)))
    (when (and malformed-traditional (not patches))
      (ngit--die-with 128 "error: No valid patches in input (allow with \"--allow-empty\")"))
    (dolist (patch (reverse patches))
      (let ((old 0) (new 0))
        (dolist (fragment (plist-get patch :hunks))
          (setq old (+ old (aref fragment 1)) new (+ new (aref fragment 3))))
        ;; With no explicit creation marker, a single insertion-only hunk
        ;; may create a missing preimage. Existing files remain modifications.
        (when (and (not (plist-get patch :git))
                   (plist-get patch :old) (plist-get patch :new)
                   (= (length (plist-get patch :hunks)) 1))
          (when (= old 0) (plist-put patch :maybe-new t))
          (when (= new 0) (plist-put patch :maybe-delete t)))
        (when (and (not (plist-get patch :old)) (> old 0))
          (ngit--die-with 128 "error: new file %s depends on old contents" (plist-get patch :new)))
        (when (and (not (plist-get patch :new)) (> new 0))
          (ngit--die-with 128 "error: deleted file %s still has contents" (plist-get patch :old))))
      (when (and (plist-get patch :git) (not (plist-get patch :hunks))
                 (not (plist-get patch :binary))
                 (not (plist-get patch :is-new)) (not (plist-get patch :is-delete))
                 (not (plist-get patch :copy))
                 (not (plist-get patch :rename))
                 (equal (plist-get patch :old) (plist-get patch :new))
                 (= (plist-get patch :old-mode) (plist-get patch :new-mode)))
        (ngit--die-with 128 "error: patch with only garbage at line %d"
                        (or (plist-get patch :header-end) (plist-get patch :header-line)))))
    (nreverse patches)))

(defun ngit-patch--index-entry (repo path)
  "Return only a stage-zero entry, as index_name_pos does in apply.c."
  (let ((entry (and path (ngit-index-lookup (ngit-index-entries repo) path))))
    (and entry (= (aref entry 3) 0) entry)))

(defun ngit-patch--source (repo patch cached reverse)
  (let* ((path (if reverse (plist-get patch :new) (plist-get patch :old)))
         (entry (ngit-patch--index-entry repo path)))
    (cond
     ((null path) "")
     (cached
      (unless entry (ngit--die-with 1 "error: %s: does not exist in index" path))
      (if (= (aref entry 2) #o160000)
          (concat "Subproject commit " (ngit-hex (aref entry 1)) "\n")
        (cdr (ngit-read-object repo (aref entry 1)))))
     (t
      (ngit-wt-setup (ngit-repo-toplevel repo))
      (let* ((file (expand-file-name (decode-coding-string path 'utf-8)
                                     (ngit-repo-toplevel repo)))
             (st (ngit-wt-lstat path)))
        (unless st
          (ngit--die-with 1 "error: %s: %s" path
                          (if (ngit-patch--blocked-parent path) "Not a directory"
                            "No such file or directory")))
        (let* ((actual (logand (aref st 0) ngit-s-ifmt))
               (expected (if reverse (plist-get patch :new-mode)
                           (plist-get patch :old-mode))))
          (when (and (plist-get patch :mode-known)
                     (/= expected #o160000)
                     (/= actual (logand expected #o170000)))
            (ngit--die-with 1 "error: %s: wrong type" path))
          (cond
           ((= expected #o160000) "")
           ((= actual ngit-s-iflnk)
            (encode-coding-string (file-symlink-p file) 'utf-8))
           (t (let ((data (ngit--read-file file))
                    (keep-crlf nil))
		;; read_old_data uses KEEP_CRLF when the patch's preimage
		;; contains CRLF; otherwise it renormalizes without an index.
		(dolist (h (plist-get patch :hunks))
                  (dolist (line (aref h 4))
                    (when (and (memq (aref line 0) (if reverse '(?\s ?+) '(?\s ?-)))
                               (string-suffix-p "\r\n" line))
                      (setq keep-crlf t))))
                (ngit-convert-to-git repo path data (if keep-crlf 'keep-crlf 'renormalize)))))))))))

(defun ngit-patch--line-data (line) (substring line 1))

(defun ngit-patch--normalize-space (text mode)
  "Normalize whitespace in TEXT according to apply MODE."
  (let ((out nil) (i 0) (space nil))
    (while (< i (length text))
      (let ((byte (aref text i)))
        (if (and (/= byte ?\n) (memq byte '(9 11 12 13 32)))
            (setq space t)
          (when (and space (eq mode 'change)) (push " " out))
          (setq space nil)
          (unless (and space (eq mode 'all)) (push (string byte) out)))
        (setq i (1+ i))))
    (when (and space (eq mode 'change)) (push " " out))
    (apply #'concat (nreverse out))))

(defun ngit-patch--match-at (source pos body reverse &optional patched ending)
  (setq ngit-patch--match-used-whitespace-fix nil)
  (let ((at pos) (ok t) (different nil) (old-tail nil) (new-tail nil))
    (dolist (line body)
      (let ((kind (aref line 0)))
        (when reverse (setq kind (cond ((= kind ?+) ?-) ((= kind ?-) ?+) (t kind))))
        (when ngit-patch--inaccurate-eof
          (when (memq kind '(?\s ?-))
            (setq old-tail (ngit-patch--line-data line)))
          (when (memq kind '(?\s ?+))
            (setq new-tail (ngit-patch--line-data line))))
        (when (memq kind '(?\s ?-))
          (if (or (>= at (length source))
                  (and patched (not ngit-patch--allow-overlap) (aref patched at)))
              (setq ok nil)
            (let ((old (ngit-patch--line-data line)) (actual (aref source at)) hashes)
              (unless (string= old actual)
                (setq different t)
                ;; match_fragment first checks whitespace-insensitive line
                ;; hashes, then memcmp over the preimage's byte length.
                (dolist (text (list old actual))
                  (let ((hash 0) (i 0))
                    (while (< i (length text))
                      (let ((byte (aref text i)))
                        (unless (memq byte '(9 10 11 12 13 32))
                          (setq hash (logand #xffffffff (+ (* hash 3) byte)))))
                      (setq i (1+ i)))
                    (push hash hashes)))
              (unless (cond
                       (ngit-patch--ignore-space-mode
                        (string= (ngit-patch--normalize-space old ngit-patch--ignore-space-mode)
                                 (ngit-patch--normalize-space actual ngit-patch--ignore-space-mode)))
                       ((equal ngit-patch--whitespace-mode "fix")
                        (let ((same (string= (ngit-patch--ws-fix-line old)
                                             (ngit-patch--ws-fix-line actual))))
                          (when same (setq ngit-patch--match-used-whitespace-fix t))
                          same))
                       (t (= (car hashes) (cadr hashes))))
                (setq ok nil)))))
            (setq at (1+ at)))))
    (and ok
         (if (and (not different) (not ngit-patch--inaccurate-eof))
             t
           (let* ((need-text
                 (or ngit-patch--inaccurate-eof
                     (and different (not ngit-patch--ignore-space-mode)
                          (not (and (equal ngit-patch--whitespace-mode "fix")
                                    ngit-patch--match-used-whitespace-fix)))))
                (old nil) (actual nil))
           (when need-text
             (let ((source-at pos) (preimage nil) (target nil))
               (dolist (line body)
                 (let ((kind (aref line 0)))
                   (when reverse
                     (setq kind (cond ((= kind ?+) ?-) ((= kind ?-) ?+) (t kind))))
                   (when (memq kind '(?\s ?-))
                     (push (ngit-patch--line-data line) preimage)
                     (push (aref source source-at) target)
                     (setq source-at (1+ source-at)))))
               (setq old (apply #'concat (nreverse preimage))
                     actual (apply #'concat (nreverse target)))))
           (let ((inaccurate-image
                  (and ngit-patch--inaccurate-eof
                       (string-suffix-p "\n" (or old-tail ""))
                       (string-suffix-p "\n" (or new-tail ""))
                       (string-suffix-p "\n" (or old "")))))
           (or (and inaccurate-image
                    (if ending
                        (string= (substring old 0 -1) actual)
                      (string-prefix-p (substring old 0 -1) actual)))
               (and (not inaccurate-image)
                    (or (not different)
                        ngit-patch--ignore-space-mode
                        (and (equal ngit-patch--whitespace-mode "fix")
                             ngit-patch--match-used-whitespace-fix)
                        (if ending (string= old actual)
                          (string-prefix-p old actual)))))))))))

(defun ngit-patch--find-hunk (source expected body reverse beginning ending count patched)
  "Find a fragment using apply.c's find_pos and match_fragment order."
  (let* ((distance 0) found (n (length source))
         (start (cond (beginning 0) (ending (- n count)) (t expected))))
    ;; Reducing the context may move the start before the file: git, which
    ;; has no negative line numbers, searches from the end then.
    (when (or (< start 0) (> start n)) (setq start n))
    (while (and (not found) (<= distance n))
      ;; find_pos's even iteration advances forwards, then the odd one
      ;; advances backwards.  The larger line number wins equal distances.
      (dolist (pos (if (= distance 0) (list start)
                     (list (+ start distance) (- start distance))))
        (when (and (not found) (>= pos 0) (<= (+ pos count) n)
                   (or (not beginning) (= pos 0))
                   (or (not ending) (= (+ pos count) n))
                   (ngit-patch--match-at source pos body reverse patched ending))
          (setq found (cons pos (- pos expected)))))
      (setq distance (1+ distance)))
    found))

(defun ngit-patch--ws-error (line-no message text)
  "Count and perhaps show a whitespace error (record_ws_error)."
  (when ngit-patch--ws-seen
    (let ((count (aset ngit-patch--ws-seen 2 (1+ (aref ngit-patch--ws-seen 2)))))
      (when (and (not (aref ngit-patch--ws-seen 1))
                 (or (<= count 5) (equal ngit-patch--whitespace-mode "error-all")))
        (ngit-native-write-stderr
         (concat (aref ngit-patch--ws-seen 0) ":" (number-to-string line-no) ": " message ".\n" text "\n"))))))

(defun ngit-patch--ws-summary (applied)
  "Sum the whitespace errors up; die when they are fatal (apply_all_patches).
APPLIED tells whether the patches were applied."
  (let* ((count (if ngit-patch--ws-seen (aref ngit-patch--ws-seen 2) 0))
         (quiet (or (= count 0) (aref ngit-patch--ws-seen 1)))
         (fixed (if (and applied (equal ngit-patch--whitespace-mode "fix") (> count 0))
                    (aref ngit-patch--ws-seen 3) 0))
         (fatal (member ngit-patch--whitespace-mode '("error" "error-all")))
         (say (lambda (fmt n one many)
                (unless quiet (ngit-native-write-stderr (format fmt n (if (= n 1) one many)))))))
    (when (> count 0)
      (when (and (> count 5) (not (equal ngit-patch--whitespace-mode "error-all")))
        (funcall say "warning: squelched %d whitespace %s\n" (- count 5) "error" "errors"))
      (cond (fatal (funcall say "error: %d %s whitespace errors.\n" count "line adds" "lines add")
                   (ngit--die-with 128 ""))
            ((> fixed 0) (funcall say "warning: %d %s applied after fixing whitespace errors.\n" fixed "line" "lines"))
            (t (funcall say "warning: %d %s whitespace errors.\n" count "line adds" "lines add"))))))

(defun ngit-patch--apply-one (source patch reverse &optional no-add reject quiet)
  ;; apply.c's `apply_fragments' emits each reject diagnostic before moving
  ;; on to the next hunk.
  (let* ((lines (ngit-xdiff--split source))
         (patched (make-vector (length lines) nil))
         (hunks (plist-get patch :hunks)) (failed nil) (offsets nil) (nth 0))
    (dolist (h hunks)
      (setq nth (1+ nth))
      (unless (and failed (not reject))
        (let* ((start (if reverse (aref h 2) (aref h 0)))
               (new-start (if reverse (aref h 0) (aref h 2)))
               (expected (if (= new-start 0) 0 (1- new-start)))
               (old-count (if reverse (aref h 3) (aref h 1)))
               (leading (if ngit-patch--context-min
                          (let ((n 0) (before-change t))
                          (dolist (line (aref h 4))
                            (if (and before-change (= (aref line 0) ?\s))
                                (setq n (1+ n))
                              (setq before-change nil))) n) 0))
               (trailing (let ((n 0))
                           (dolist (line (aref h 4))
                             (setq n (if (= (aref line 0) ?\s) (1+ n) 0))) n))
               (flex (and ngit-patch--context-min
                          (ngit-patch--find-hunk-flex
                           lines expected (aref h 4) reverse
                           (and (not ngit-patch--unidiff-zero) (<= start 1))
                           (and (not ngit-patch--unidiff-zero) (= trailing 0))
                           old-count patched)))
               (found (if flex (aref flex 0)
                        (ngit-patch--find-hunk
                         lines expected (aref h 4) reverse
                         (and (not ngit-patch--unidiff-zero) (<= start 1))
                         (and (not ngit-patch--unidiff-zero) (= trailing 0))
                         old-count patched)))
               (body (if flex (aref flex 1) (aref h 4)))
               (count (if flex (aref flex 2) old-count)))
          (if (not found)
              (progn
                (setq failed t)
                (plist-put patch :failed-start start)
                (when (and (or reject ngit-patch--verbose) (not quiet))
                  (ngit-native-write-stderr "error: while searching for:\n")
                  (dolist (line (aref h 4))
                    (when (memq (aref line 0)
                                (if reverse '(?\s ?+) '(?\s ?-)))
                      (ngit-native-write-stderr (substring line 1))))
                  (ngit-native-write-stderr "\n"))
                (when reject
                  (unless quiet
                    (ngit-native-write-stderr
                     (format "error: patch failed: %s:%d\n"
                             (plist-get patch (if reverse :new :old)) start)))
                  (plist-put patch :rejected-hunks
                             (append (plist-get patch :rejected-hunks) (list h)))))
            (let ((pos (car found)) (source-at (car found)) (replacement nil)
                  (old-tail nil) (new-blank-lines-at-end 0) (blank-line 0)
                  (line-no (+ (or (aref h 9) 0) (if flex (aref flex 4) 0))))
              (when (/= (cdr found) 0)
                (push (cons start (cdr found)) offsets)
                (when ngit-patch--verbose
                  (let ((offset (if reverse (- (cdr found)) (cdr found))))
                    (ngit-native-write-stderr
                     (format "Hunk #%d succeeded at %d (offset %d line%s).\n" nth (1+ pos) offset
                             (if (= offset 1) "" "s"))))))
              (when (and flex (not quiet)
                         (or (> (aref flex 4) 0) (> (aref flex 5) 0)))
                (ngit-native-write-stderr
                 (format "Context reduced to (%d/%d) to apply fragment at %d\n"
                         (- leading (aref flex 4)) (- trailing (aref flex 5))
                         (1+ pos))))
              (dolist (line body)
                (setq line-no (1+ line-no))
                (let ((kind (aref line 0)))
                  (when reverse (setq kind (cond ((= kind ?+) ?-) ((= kind ?-) ?+) (t kind))))
                  (let ((blank (and (or ngit-patch--ws-seen (equal ngit-patch--whitespace-mode "fix"))
                                    (memq 'blank-at-eof ngit-patch--whitespace-rules)
                                    (string-match-p "\\`[ \t\r\n\f\v]*\\'"
                                                    (ngit-patch--line-data line)))))
                  (when (and ngit-patch--inaccurate-eof (memq kind '(?\s ?-)))
                    (setq old-tail (ngit-patch--line-data line)))
                  (cond
                   ((= kind ?\s)
                    (push (if ngit-patch--ignore-space-mode
                              (aref lines source-at)
                            (let ((data (ngit-patch--line-data line)))
                              (if (and (equal ngit-patch--whitespace-mode "fix")
                                       ngit-patch--match-used-whitespace-fix)
                                  (ngit-patch--ws-fix-line data) data))) replacement)
                    (setq source-at (1+ source-at)))
                   ((= kind ?-) (setq source-at (1+ source-at)))
                   ((and (= kind ?+) (not no-add))
                    (let ((data (ngit-patch--line-data line)))
                      (when (equal ngit-patch--whitespace-mode "fix")
                        (setq data (ngit-patch--ws-fix-line data)))
                      (push data replacement))))
                    (cond ((and blank (= kind ?+) (not no-add))
                           (when (= new-blank-lines-at-end 0) (setq blank-line line-no))
                           (setq new-blank-lines-at-end (1+ new-blank-lines-at-end)))
                          (blank nil)
                          (t (setq new-blank-lines-at-end 0))))))
              (when (and ngit-patch--inaccurate-eof
                         (string-suffix-p "\n" (or old-tail ""))
                         replacement (string-suffix-p "\n" (car replacement)))
                (setcar replacement (substring (car replacement) 0 -1)))
              (when (and (> new-blank-lines-at-end 0)
                         (>= (+ pos count) (length lines)))
                (ngit-patch--ws-error blank-line "new blank line at EOF" "+")
                (when (equal ngit-patch--whitespace-mode "fix")
                  (setq replacement (nthcdr new-blank-lines-at-end replacement))))
              (setq replacement (vconcat (nreverse replacement))
                    lines (vconcat (seq-subseq lines 0 pos) replacement
                                   (seq-subseq lines (+ pos count)))
                    patched (vconcat (seq-subseq patched 0 pos)
                                     (make-vector (length replacement) t)
                                     (seq-subseq patched (+ pos count)))))))))
    (if (and failed (not reject)) nil
      (cons (mapconcat #'identity lines "") (nreverse offsets)))))

(defun ngit-patch--target-path (patch reverse)
  (if reverse (plist-get patch :old) (plist-get patch :new)))

(defun ngit-patch--target-mode (patch reverse)
  ;; reverse_patches swaps modes only when the original new_mode is set.
  (if reverse (if (= (plist-get patch :new-mode) 0) #o100644
                (plist-get patch :old-mode))
    (plist-get patch :new-mode)))

(defun ngit-patch--blocked-parent (path)
  "Return a non-directory leading component of PATH, if any."
  (let ((start 0) slash blocked)
    (while (setq slash (ngit--byte-pos path ?/ start))
      (let ((st (ngit-wt-lstat (substring path 0 slash))))
        (when (and st (/= (ngit-wt-mode st) ngit-mode-tree))
          (setq blocked (substring path 0 slash))))
      (setq start (1+ slash)))
    blocked))

(defun ngit-patch--validate-path (path)
  "Require a single canonical spelling before path or symlink bookkeeping."
  (when path
    (when (ngit-windows-p) (ngit-win-validate-worktree-path path))
    (let ((parts (split-string path "/")))
      (when (or (and (not ngit-patch--unsafe-paths)
                     (or (string= path "") (= (aref path 0) ?/)
                         (member "" parts) (member "." parts) (member ".." parts)))
                (seq-some
                 (lambda (part)
                   (string= (downcase (replace-regexp-in-string "[ .]+\\'" "" part)) ".git"))
                 parts))
        (ngit--die-with 128 "error: invalid path '%s'" path)))))

(defun ngit-patch--safe-path (repo path &optional modes cached index-preimage)
  "Reject paths that escape the work tree or traverse a symlink."
  (when path
    (ngit-patch--validate-path path)
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (let ((start 0) slash)
      (while (setq slash (ngit--byte-pos path ?/ start))
        (let* ((parent (substring path 0 slash))
               (mode (and modes (gethash parent modes)))
               (entry (and cached (ngit-index-lookup (ngit-index-entries repo) parent)))
               (st (and (not mode) (not cached) (ngit-wt-lstat parent))))
          (when (= (logand (or mode (and entry (aref entry 2)) (and st (aref st 0)) 0)
                           #o170000) #o120000)
            (when (and index-preimage (ngit-patch--index-entry repo path)
                       (= (ngit-wt-lstat-result path) -2))
              (ngit--die-with 128 "fatal: cannot create directory at '%s': File exists" parent))
            (ngit--die-with 1 "error: affected file '%s' is beyond a symbolic link" path)))
        (setq start (1+ slash))))))

(defun ngit-patch--say-name (patch &optional reverse)
  "How messages name PATCH, which is applied in REVERSE (say_patch_name)."
  (let ((old (plist-get patch (if reverse :new :old))) (new (plist-get patch (if reverse :old :new))))
    (if (and old new (not (equal old new)))
        (concat (ngit-quote-path old) " => " (ngit-quote-path new))
      (ngit-quote-path (or new old)))))

(defun ngit-patch--prepare (repo patches cached reverse index-check &optional no-add quiet reject threeway favor verbose)
  (let ((prepared nil) (modes (make-hash-table :test 'equal))
        (results (make-hash-table :test 'equal))
        (removed (make-hash-table :test 'equal)) errors)
    ;; Inspect the whole post-patch tree before checking or writing any path.
    ;; A symlink introduced later in the input still protects its descendants.
    (dolist (patch patches)
      (let ((old (if reverse (plist-get patch :new) (plist-get patch :old))))
        (when (and old (plist-get patch (if reverse :maybe-delete :maybe-new))
                   (not (if (or cached index-check)
                            (ngit-patch--index-entry repo old)
                          (progn (ngit-wt-setup (ngit-repo-toplevel repo))
                                 (ngit-wt-lstat old)))))
          (plist-put patch (if reverse :new :old) nil)))
      (let ((old (if reverse (plist-get patch :new) (plist-get patch :old)))
            (path (ngit-patch--target-path patch reverse)))
        ;; Accepted names already have their find_name normalization and
        ;; contain no empty/dot components. All consumers use these names.
        ;; check_preimage diagnoses a quoted empty preimage before checking
        ;; path safety. Never turn it into the traditional default name.
        (when (equal old "")
          (ngit--die-with 1 "error: : %s"
                          (if (or cached index-check) "does not exist in index"
                            "No such file or directory")))
        (ngit-patch--validate-path old)
        (ngit-patch--validate-path path)
        (when (and old (not (equal old path)) (not (plist-get patch :copy)))
          (puthash old t removed)
          ;; A destination may already occupy this name in the postimage.
          ;; It must not hide the independent removal of this preimage.
          (unless (gethash old modes) (puthash old 0 modes)))
        (when (and path (= (logand (ngit-patch--target-mode patch reverse) #o170000) #o120000))
          (puthash path #o120000 modes))))
    (dolist (patch patches)
      (condition-case err
      (let* ((old-path (if reverse (plist-get patch :new) (plist-get patch :old)))
             (path (ngit-patch--target-path patch reverse))
             (mode (ngit-patch--target-mode patch reverse))
             (add-add (and threeway (not old-path) path
                           (if reverse (plist-get patch :is-delete)
                             (plist-get patch :is-new))))
             ;; previous_patch ignores copies and renames, whose sources
             ;; describe the original tree rather than an incremental diff.
             (previous (and old-path (not (plist-get patch :copy))
                            (not (plist-get patch :rename))
                            (or (not path) (equal old-path path))
                            (gethash old-path results)))
             source result merge-result)
        (when add-add
          (let ((entry (and (or cached index-check)
                            (ngit-patch--index-entry repo path)))
                (st (and (not cached)
                         (progn (ngit-wt-setup (ngit-repo-toplevel repo))
                                (ngit-wt-lstat path)))))
            (cond
             (entry nil)
             ((and st (/= (ngit-wt-mode st) ngit-mode-tree))
              (unless quiet
                (ngit-native-write-stderr "Performing three-way merge...\n")
                (ngit-native-write-stderr
                 (format "error: %s: does not exist in index\n" path))
                (ngit-native-write-stderr
                 (format "error: cannot read the current contents of '%s'\n" path)))
              (ngit--die-with 1 "error: %s: patch does not apply" path))
             (t (setq add-add nil)))))
        (when add-add
          (setq old-path path)
          (let ((entry (and (or cached index-check)
                            (ngit-patch--index-entry repo path)))
                (stat (and (not (or cached index-check))
                           (ngit-wt-lstat path))))
            (plist-put patch :old-mode
                       (if entry (aref entry 2) (ngit-wt-mode stat)))
            (plist-put patch :mode-known t)))
        (when (and (not quiet) (or reject verbose)
                   (not (plist-get patch :skip)))
          (ngit-native-write-stderr
           (format "Checking patch %s...\n"
                   (ngit-patch--say-name patch reverse))))
        (ngit-patch--safe-path repo old-path nil cached (and index-check (not cached) (not previous)))
        (ngit-patch--safe-path repo path modes cached)
        (when (and previous (not (plist-get previous :path)))
          (ngit--die-with 1 "error: path %s has been renamed/deleted" old-path))
        ;; verify_index_match runs before mode warnings and load_preimage.
        ;; Once verified, --index always reads the index, retaining CRLF
        ;; blobs stored before autocrlf was enabled.
        (when (and index-check old-path (not previous))
          (let* ((entry (ngit-patch--index-entry repo old-path))
                 (st (and entry (not cached) (ngit-wt-lstat old-path)))
                 (absent (and (not cached) (not st) (ngit-wt-lstat-result old-path))))
            (when (eq absent -20)
              (ngit--die-with 1 "error: %s: Not a directory" old-path))
            (unless entry
              (ngit--die-with 1 "error: %s: does not exist in index" old-path))
            (when (and (eq absent -2) (not (memq 'ita (aref entry 5)))
                       (ngit--checkout-leading-clear-p old-path))
              (ngit-checkout-entry repo entry))
            ;; verify_index_match accepts gitlinks first. ie_match_stat tests
            ;; CE_FSMONITOR_VALID before intent-to-add; FSMN stores its inverse.
            (when (and (not cached) (/= (logand (aref entry 2) #o170000) #o160000)
                       (memq 'ita (aref entry 5)))
              (let* ((index (ngit-read-index repo)) (raw (aref index 1))
                     (entries (aref index 0)) (last (aref entries (1- (length entries))))
                     (pos (aref last 4)) (flags (ngit--be16 raw (+ pos 40 ngit-hash-raw)))
                     (hdr (+ (if (= 0 (logand flags #x4000)) 42 44) ngit-hash-raw))
                     (ext (if (= (aref index 2) 4)
                              (1+ (ngit--byte-pos raw 0
                                                (cdr (ngit--index-varint raw (+ pos hdr)))))
                            (+ pos (logand (+ hdr (length (aref last 0)) 8) -8))))
                     (bit (seq-position entries entry #'eq))
                     (monitor (ngit-config-get repo "core.fsmonitor")) valid)
                (while (< (+ ext 8) (- (length raw) ngit-hash-raw))
                  (let ((len (ngit--be32 raw (+ ext 4))))
                    (when (and (equal (substring raw ext (+ ext 4)) "FSMN")
                               (and monitor (not (member (downcase monitor)
                                                         '("false" "no" "off" "0" "")))))
                      (let* ((version (ngit--be32 raw (+ ext 8)))
                             (map (if (= version 1) (+ ext 20)
                                    (1+ (ngit--byte-pos raw 0 (+ ext 12)))))
                             (bits (ngit--be32 raw (+ map 4)))
                             (words (ngit--be32 raw (+ map 8)))
                             (at (+ map 12)) (offset 0) dirty)
                        (while (and (< at (+ map 12 (* words 8))) (<= offset bit)
                                    (< bit bits))
                          (let* ((word (ngit--be64s raw at))
                                 (run (* 64 (logand (ash word -1) #xffffffff)))
                                 (literal (logand (ash word -33) #x7fffffff)))
                            (setq at (+ at 8))
                            (if (< bit (+ offset run))
                                (setq dirty (/= 0 (logand word 1)))
                              (when (< bit (+ offset run (* literal 64)))
                                (let* ((slot (- bit offset run))
                                       (byte (+ at (* (/ slot 64) 8) (- 7 (/ (% slot 64) 8)))))
                                  (setq dirty (/= 0 (logand (aref raw byte)
                                                           (ash 1 (% slot 8))))))))
                            (setq offset (+ offset run (* literal 64))
                                  at (+ at (* literal 8)))))
                        (setq valid (not dirty))))
                    (setq ext (+ ext 8 len))))
                (unless valid
                  (ngit--die-with 1 "error: %s: does not match index" old-path))))
            (when st
              (unless
                  (if (= (logand (aref entry 2) #o170000) #o160000)
                      (= (ngit-wt-mode st) ngit-mode-tree)
                    (or (memq 'ita (aref entry 5))
                        (ngit--checkout-stat-clean-p repo (ngit-read-index repo) entry)))
                (ngit--die-with 1 "error: %s: does not match index" old-path)))))
        (setq source
              (if previous (plist-get previous :data)
                (if add-add
                    (let* ((stat (and (not (or cached index-check))
                                      (ngit-wt-lstat path)))
                           (entry (and (or cached index-check)
                                       (ngit-patch--index-entry repo path)))
                           (copy (copy-sequence patch)))
                      (setq copy (plist-put copy :old path)
                            copy (plist-put copy :old-mode
                                            (if entry (aref entry 2) (ngit-wt-mode stat)))
                            copy (plist-put copy :mode-known t))
                      (ngit-patch--source repo copy (or cached index-check) reverse))
                  (ngit-patch--source repo patch (or cached index-check) reverse))))
        (when (and path (not (equal path old-path)) (not (gethash path removed)))
          (let ((entry (and (or cached index-check) (ngit-patch--index-entry repo path))))
            (when entry
              (if (memq 'ita (aref entry 5))
                  (unless cached (ngit--die-with 1 "error: %s: does not match index" path))
                (ngit--die-with 1 "error: %s: already exists in index" path))))
          (let ((st (and (not cached) (ngit-wt-lstat path))))
            (when (and st (/= (ngit-wt-mode st) ngit-mode-tree))
              (ngit--die-with 1 "error: %s: already exists in working directory" path))))
        (when old-path
          (let* ((entry (and (or cached index-check)
                             (ngit-patch--index-entry repo old-path)))
                 (st (and (not cached) (not previous) (ngit-wt-lstat old-path)))
                 (expected (if reverse (plist-get patch :new-mode) (plist-get patch :old-mode)))
                 (actual (or (and previous (plist-get previous :mode))
                             (and st (cond
                                      ((and (= expected #o160000)
                                            (= (ngit-wt-mode st) ngit-mode-tree)) #o160000)
                                      ;; ce_mode_from_stat preserves an indexed
                                      ;; symlink represented by a regular file.
                                      ((and entry (= (aref entry 2) ngit-mode-symlink)
                                            (= (logand (ngit-wt-mode st) ngit-s-ifmt) #o100000)
                                            (not (ngit-config-bool repo "core.symlinks" t)))
                                       ngit-mode-symlink)
                                      (t (ngit-wt-mode st))))
                             (and entry (aref entry 2)) expected)))
            (when (and (= (logand actual ngit-s-ifmt) #o100000)
                       (not (ngit-config-bool repo "core.filemode" t)))
              (setq actual (if entry (aref entry 2) expected)))
            (unless (plist-get patch :mode-known) (setq expected actual))
            (when (and (plist-get patch :mode-known)
                       (/= (logand actual ngit-s-ifmt) (logand expected ngit-s-ifmt)))
              (ngit--die-with 1 "error: %s: wrong type" old-path))
            (when (and (plist-get patch :mode-known) (/= actual expected))
              (ngit-native-write-stderr
               (format "warning: %s has type %s, expected %s\n"
                       old-path (ngit--octal6 actual) (ngit--octal6 expected))))
            (when (and path (not (plist-get patch :mode-change))) (setq mode actual))
            (when (and path (/= (logand expected ngit-s-ifmt) (logand mode ngit-s-ifmt)))
              (ngit--die-with 1
                              (if (equal old-path path)
                                  "error: new mode (%o) of %s does not match old mode (%o)"
                                "error: new mode (%o) of %s does not match old mode (%o) of %s")
                              mode path expected old-path))))
        ;; Without an index Git deliberately ignores gitlink hunks.
        (when (and old-path (not cached) (not index-check)
                   (= (if reverse (plist-get patch :new-mode) (plist-get patch :old-mode)) #o160000))
          (setq patch (plist-put patch :hunks nil)))
        (when (and threeway (not reject) (or old-path add-add)
                   (not (plist-get patch (if reverse :is-new :is-delete)))
                   (not (and (plist-get patch :rename)
                             (null (plist-get patch :hunks))))
                   (/= (logand mode #o170000) #o160000))
          (when (and add-add (not quiet))
            (ngit-native-write-stderr "Performing three-way merge...\n"))
          (setq merge-result (ngit-patch--threeway repo patch source reverse favor quiet))
          (when merge-result
            (setq result (cons (nth 0 merge-result) nil))
            (unless quiet
              (ngit-native-write-stderr
               (format (if (nth 1 merge-result)
                           "Applied patch to '%s' with conflicts.\n"
                         "Applied patch to '%s' cleanly.\n")
                       (or path old-path))))))
        (when (and threeway (not reject) (null merge-result) (not quiet))
          (ngit-native-write-stderr "Falling back to direct application...\n"))
        (unless result
          (let* ((ws-path (or path old-path))
                 (ws-attr (and (equal ngit-patch--whitespace-mode "fix")
                               ws-path (cdr (assoc "whitespace"
                                                   (ngit-attrs repo ws-path '("whitespace"))))))
                 (ws-crlf (and (equal ngit-patch--whitespace-mode "fix")
                               (ngit-patch--patch-has-crlf-preimage-p patch reverse)))
                 (ws-parsed (and (stringp ws-attr)
                                 (ngit-patch--parse-whitespace-rules ws-attr)))
                 (ngit-patch--whitespace-rules
                  (let ((rules (cond ((eq ws-attr 'unset) nil)
                                     ((eq ws-attr 'set)
                                      '(blank-at-eol blank-at-eof space-before-tab indent-with-non-tab))
                                     (ws-parsed (car ws-parsed))
                                     (t ngit-patch--whitespace-rules))))
                    (if (and ws-crlf (not (memq 'cr-at-eol rules)))
                        (cons 'cr-at-eol rules) rules)))
                 (ngit-patch--whitespace-tabwidth
                  (if ws-parsed (cdr ws-parsed) ngit-patch--whitespace-tabwidth)))
            (setq result (if (plist-get patch :binary)
                             (let ((ngit-binary-patch-quiet quiet))
                               (ngit-binary-patch-apply repo source patch reverse))
                           (ngit-patch--apply-one source patch reverse no-add reject quiet)))))
        (unless (or result (and reject (plist-get patch :rejected-hunks)))
          (unless (or quiet (plist-get patch :binary))
            (ngit-native-write-stderr (format "error: patch failed: %s:%d\n"
                                            (or old-path path) (or (plist-get patch :failed-start)
                                                                  (aref (car (plist-get patch :hunks))
                                                                        (if reverse 2 0))))))
          (ngit--die-with 1 "error: %s: patch does not apply" (or old-path path)))
        (when (and (null path) (not (equal (car result) "")))
          (ngit-native-write-stderr "error: removal patch leaves file contents\n")
          (ngit--die-with 1 "error: %s: patch does not apply" old-path))
        (let ((one (list :old old-path :path path :mode (or (nth 2 merge-result) mode)
                         :data (car result) :offsets (cdr result) :patch patch
                         :conflict-stages (nth 1 merge-result))))
          (when (and old-path (not (equal old-path path)) (not (plist-get patch :copy)))
            (puthash old-path (list :path nil) results))
          (when path (puthash path one results))
          (push one prepared)))
        (ngit-fatal
         ;; Git's die ends the process; its error only rejects this patch.
         (when (and (eql (nth 2 err) 128) (string-prefix-p "fatal: " (or (cadr err) "")))
           (signal (car err) (cdr err)))
         (unless quiet (ngit-native-write-stderr (concat (cadr err) "\n")))
         (plist-put patch :apply-error t)
         (setq errors t))))
    (when (and errors (not reject)) (ngit--die-with 1 ""))
    (nreverse prepared)))

(defun ngit-patch--apply-invocation-prefix (repo input)
  "Return the repository-relative invocation prefix for an apply command."
  (let ((top (ngit-repo-toplevel repo))
        (cwd (expand-file-name (or (and (boundp 'ngit--invocation-directory)
                                        ngit--invocation-directory)
                                   default-directory))))
    (when (and top (not input))
      (let ((relative (file-relative-name cwd top)))
        (unless (or (equal (directory-file-name relative) ".")
                    (string-prefix-p "../" relative)
                    (file-name-absolute-p relative))
          (file-name-as-directory relative))))))

(defun ngit-patch--quiet-fatal (quiet function)
  "Call FUNCTION, suppressing only `ngit-fatal' diagnostics when QUIET."
  (condition-case err
      (funcall function)
    (ngit-fatal
     (if quiet
         (signal 'ngit-fatal (list "" (nth 2 err)))
       (signal (car err) (cdr err))))))

(defun ngit-patch--remove-or-warn (file path directory)
  "Remove FILE, warning on failure as remove_or_warn does; return success."
  ;; Use the native result: delete-file on the standalone runtime may return
  ;; nil on failure, whereas host Emacs signals a file-error.
  (let* ((bytes (encode-coding-string file 'utf-8))
         (address (nl-ffi-memory-address (ngit-native--buffer 3 (1+ (length bytes))))))
    (ngit-native--write-bytes address bytes)
    (ptr-write-u8 address (length bytes) 0)
    ;; Linux x86-64 rmdir/unlink, matching the native I/O substrate.
    (let ((rc (if (ngit-windows-p)
                  (condition-case nil
                      (progn (if directory (ngit-delete-directory file) (ngit-delete-file file)) 0)
                    (file-error -13))
                (syscall-direct (if directory 84 87) address 0 0 0 0 0))))
      (if (or (= rc 0) (= rc -2)) t
        (ngit-native-write-stderr
         (format "warning: unable to %s '%s': %s\n" (if directory "rmdir" "unlink") path
                 (or (cdr (assq (- rc) '((16 . "Device or resource busy")
                                         (30 . "Read-only file system")
                                         (39 . "Directory not empty"))))
                     (ngit--config-access-message (- rc)))))
        nil))))

(defun ngit-patch--create-file (repo path file mode data)
  "Create FILE exclusively; replace a surviving preimage via a sibling."
  (let* ((symlink (and (= mode #o120000) (ngit-config-bool repo "core.symlinks" t)))
         (ngit-convert-filter-no-blob t)
         (perm (ngit-native-creation-mode (if (= mode #o100755) #o777 #o666)))
         (contents (cond (symlink (decode-coding-string data 'utf-8))
                         ((= (logand mode #o170000) #o100000) (ngit--checkout-smudge repo path data))
                         (t data)))
         (create (lambda (name)
                   (if symlink (make-symbolic-link contents name)
                     (ngit-write-file name contents t nil perm)))))
    (condition-case nil
        (funcall create file)
      (file-already-exists
       ;; create_one_file never truncates a file that unlink_or_warn left
       ;; behind. The parent must permit a new file and an atomic rename.
       (let ((number (emacs-pid)) temporary done)
         (while (not done)
           (setq temporary (concat file "~" (number-to-string number)))
           (condition-case nil
               (progn (funcall create temporary) (setq done t))
             (file-already-exists (setq number (1+ number)))))
         (unwind-protect (ngit-rename-file temporary file t)
           (when (or (file-exists-p temporary) (file-symlink-p temporary))
             (ngit-delete-file temporary))))))))

(defvar ngit-patch--prune-cwd nil
  "Saved process directory for empty-parent pruning in a patch series.")

(defun ngit-patch--write-worktree (repo prepared)
  ;; Remove preimages before creating any result, including symlinks that
  ;; the post-patch path checks treated as removed ancestors.
  (dolist (one prepared)
    (let ((old (plist-get one :old)))
      (when (and old (not (plist-get (plist-get one :patch) :copy)))
        (let ((file (expand-file-name (decode-coding-string old 'utf-8)
                                      (ngit-repo-toplevel repo))))
          ;; remove_file only prunes empty parents for deletions/renames.
          ;; Modifications must leave their existing directory modes intact.
          (when (and (ngit-patch--remove-or-warn
                      file old (and (file-directory-p file) (not (file-symlink-p file))))
                     (not (equal old (plist-get one :path))))
            (let ((dir (directory-file-name (file-name-directory file)))
                  (top (directory-file-name (ngit-repo-toplevel repo)))
                  (cwd (or ngit-patch--prune-cwd
                           (progn (require 'ngit-reset) (ngit--reset-original-cwd)))))
              (while (and (not (equal dir top)) (file-directory-p dir)
                          (not (equal dir cwd))
                          (null (ngit--dir-names (file-name-as-directory dir))))
                ;; dir.c:remove_path stops on rmdir failure, ignoring it.
                (condition-case nil
                    (progn
                      (ngit-delete-directory dir)
                      (setq dir (if (file-directory-p dir) top
                                  (directory-file-name (file-name-directory dir)))))
                  (file-error (setq dir top))))))))))
  (dolist (one prepared)
    (let* ((path (plist-get one :path))
           (file (and path (expand-file-name (decode-coding-string path 'utf-8)
                                             (ngit-repo-toplevel repo)))))
      (when (and path (/= (plist-get one :mode) 0))
	(if (= (plist-get one :mode) #o160000)
            (ngit-make-directory file t)
          (condition-case err
              (progn
		(let ((reason (and (ngit-patch--blocked-parent path) "Not a directory")))
		  (when (file-directory-p file)
		    (if (ngit--dir-names (file-name-as-directory file))
			(setq reason "Directory not empty")
		      (ngit-delete-directory file)))
		  (when reason
		    (ngit--die-with 128 "error: unable to write file '%s' mode %s: %s"
				    path (ngit--octal6 (plist-get one :mode)) reason)))
		(ngit-make-directory (file-name-directory file) t)
		(ngit-wt-setup (ngit-repo-toplevel repo))
		(ngit-patch--create-file repo path file (plist-get one :mode) (plist-get one :data)))
            (error
             (if (eq (car err) 'ngit-fatal) (signal (car err) (cdr err))
               ;; create_one_file probes lstat after EACCES, so a missing
               ;; target reports ENOENT, even when its parent is unwritable.
               (ngit--die-with 128 "error: unable to write file '%s' mode %o: %s"
                               path (plist-get one :mode)
                               (cond ((not (file-exists-p file)) "No such file or directory")
                                     ((not (file-writable-p (file-name-directory file))) "Permission denied")
                                     (t (error-message-string err))))))))))))

(defvar ngit-patch--index-result nil
  "When bound to a list, return the new index entries in its car.")

(defun ngit-patch--write-index (repo prepared &optional worktree intent-to-add)
  (let* ((index (ngit-read-index repo)) (entries (if intent-to-add [] (aref index 0)))
         (targets nil) (latest (make-hash-table :test 'equal))
         (conflict-targets nil)
         (directories (make-hash-table :test 'equal))
         (dropped (make-hash-table :test 'equal))
         (root (if (or intent-to-add ngit-patch--index-result) (ngit-ct-new)
                 (or (ngit-ct-root index) (ngit-ct-new)))))
    (dolist (one prepared)
      (let ((old (plist-get one :old)) (path (plist-get one :path)))
        (when (and old (not (plist-get (plist-get one :patch) :copy)))
          (puthash old t dropped) (ngit-ct-invalidate root old))
        (when path (ngit-ct-invalidate root path))))
    ;; add_index_entry refuses D/F conflicts with surviving stage-zero
    ;; entries. All removals precede additions; never let overlay silently
    ;; discard an unrelated ancestor or descendant of a result.
    (dolist (one prepared)
      (let ((path (plist-get one :path)) (mode (plist-get one :mode)))
        (when (plist-get one :conflict-stages)
          (dolist (spec (plist-get one :conflict-stages))
            (let* ((stage (car spec)) (oid (cadr spec)) (stage-mode (or (nth 2 spec) mode))
                   (entry (ngit-make-entry path oid stage-mode
                                           (concat (make-string 24 0)
                                                   (ngit--be32-bytes stage-mode)
                                                   (make-string 12 0)))))
              (aset entry 3 stage)
              (push entry conflict-targets))))
        (when (and path (/= mode 0) (not (plist-get one :conflict-stages)))
          (let* ((prefix (concat path "/")) (pos (ngit-index-find entries prefix))
                 (start 0) slash (conflict (gethash path directories)))
            (while (and (not conflict) (< pos (length entries))
                        (string-prefix-p prefix (aref (aref entries pos) 0)))
              (let ((entry (aref entries pos)))
                (when (and (= (aref entry 3) 0) (not (gethash (aref entry 0) dropped)))
                  (setq conflict t)))
              (setq pos (1+ pos)))
            (while (and (not conflict) (setq slash (ngit--byte-pos path ?/ start)))
              (let* ((ancestor (substring path 0 slash))
                     (entry (ngit-index-lookup entries ancestor)))
                (when (or (gethash ancestor latest)
                          (and entry (= (aref entry 3) 0) (not (gethash ancestor dropped))))
                  (setq conflict t)))
              (setq start (1+ slash)))
            (when conflict
              (ngit--die-with 128
                              "error: '%s' appears as both a file and as a directory\nerror: unable to add cache entry for %s"
                              path path))
            (setq start 0)
            (while (setq slash (ngit--byte-pos path ?/ start))
              (puthash (substring path 0 slash) t directories)
              (setq start (1+ slash))))
          (let* ((data (plist-get one :data))
                 (gitlink (= mode #o160000))
                 (intent (and intent-to-add path (not gitlink)))
                 (oid (if intent
                          (ngit-write-object repo "blob" "")
                        (if gitlink
                          (progn
                            (unless (string-match "\\`Subproject commit \\([0-9a-fA-F]\\{40,64\\}\\)" data)
                              (ngit--die-with 1 "error: corrupt patch for submodule %s" path))
                            (ngit-unhex (match-string 1 data)))
                        (ngit-write-object repo "blob" data))))
                 (stat (if (and worktree (not gitlink)
                                (not intent)
                                (progn (ngit-wt-setup (ngit-repo-toplevel repo))
                                       (ngit-wt-lstat path)))
                           (ngit-wt-stat-block mode)
                         (concat (make-string 24 0) (ngit--be32-bytes mode)
                                 (make-string 12 0)))))
          (unless (plist-get one :conflict-stages)
            (puthash path (if intent
                              (ngit-make-entry path oid mode stat '(ita))
                            (ngit-make-entry path oid mode stat)) latest))))))
    (maphash (lambda (_path entry) (push entry targets)) latest)
    (let ((conflicts (make-hash-table :test 'equal)) (old entries))
      (setq entries
            (ngit-index-overlay
             entries (sort targets #'ngit--entry-less) dropped
             (lambda (entry)
               (when (> (aref entry 3) 0) (puthash (aref entry 0) t conflicts)))))
      ;; D/F coexistence is legal across stages. Overlay's general-purpose
      ;; topology cleanup must not erase those unrelated conflict records.
      (when (> (hash-table-count conflicts) 0)
        (let (retained)
          (dotimes (i (length old))
            (let* ((entry (aref old i)) (name (aref entry 0)))
              (when (and (> (aref entry 3) 0) (gethash name conflicts)
                         (not (gethash name latest)) (not (gethash name dropped)))
                (push entry retained))))
          (setq entries (vconcat (sort (append entries retained) #'ngit--entry-less))))))
    (when conflict-targets
      (setq entries (vconcat (sort (append (append entries conflict-targets) nil)
                                   #'ngit--entry-less))))
    (if ngit-patch--index-result
        (setcar ngit-patch--index-result entries)
      (ngit-write-index repo index entries root))))

(defun ngit-patch--stat (patches reverse)
  (let ((files 0) (adds 0) (dels 0) (entries nil)
        (max-len 0) (max-change 0))
    (dolist (patch patches)
      (let ((a 0) (d 0) (binary (plist-get patch :binary)))
        (dolist (h (plist-get patch :hunks))
          (dolist (line (aref h 4))
            (cond ((= (aref line 0) ?+) (setq a (1+ a)))
                  ((= (aref line 0) ?-) (setq d (1+ d))))))
        (when reverse (let ((x a)) (setq a d d x)))
        (setq files (1+ files) adds (+ adds a) dels (+ dels d))
        (let* ((old (plist-get patch (if reverse :new :old)))
               (new (plist-get patch (if reverse :old :new)))
               (name (or new old))
               (quoted (ngit-quote-path name))
               (total (+ a d)))
          (dolist (candidate (delq nil (list old new)))
            (setq max-len (max max-len (length (ngit-quote-path candidate)))))
          (unless binary (setq max-change (max max-change total)))
          (push (list quoted a d total binary) entries))))
    (setq max-len (min max-len 50))
    (let ((max-bar (min max-change (- 70 max-len))))
      (dolist (entry (nreverse entries))
        (let* ((name (car entry))
               (a (nth 1 entry)) (d (nth 2 entry)) (total (nth 3 entry))
               (binary (nth 4 entry)))
          (when (> (length name) max-len)
            (let* ((start (+ (length name) 3 (- max-len)))
                   (slash (string-search "/" name start)))
              (setq name (concat "..." (substring name (or slash start))))))
          (if binary
              (ngit--emit " " name (make-string (- max-len (length name)) ?\s) " |  Bin\n")
            (let* ((scaled-total (if (> max-change 0)
                                   (/ (+ (* total max-bar) (/ max-change 2)) max-change)
                                 total))
                 (scaled-add (if (> max-change 0)
                                 (/ (+ (* a max-bar) (/ max-change 2)) max-change)
                               a))
                 (scaled-del (- scaled-total scaled-add)))
            (ngit--emit " " name (make-string (- max-len (length name)) ?\s) " |"
                        (format "%5d " total)
                        (make-string scaled-add ?+) (make-string scaled-del ?-) "\n"))))))
    (ngit--emit (ngit--stat-summary-line files adds dels))))

(defun ngit-patch--read-inputs (args &optional repo)
  (if args (mapconcat
            (lambda (f)
              (let* ((prefix (and repo (ngit-paths-prefix repo)))
                     (path (if (and repo (not (file-name-absolute-p f))
                                   (not (string= prefix "")))
                               (concat (file-name-as-directory prefix) f) f))
                     (full (expand-file-name
                            path (or (and repo (ngit-repo-toplevel repo)
                                          (ngit-repo-invocation-inside-worktree-p repo)
                                          (ngit-repo-toplevel repo))
                                     default-directory))))
                (when (file-directory-p full)
                  (ngit--die "error: failed to read patch: Is a directory"))
                (condition-case nil (ngit--read-file full)
                  (file-error
                   (if (file-directory-p full)
                       (ngit--die "error: failed to read patch: Is a directory")
                     (ngit--die "error: can't open patch '%s': No such file or directory"
                                path))))))
            args "\n")
    (let* ((owner (ngit-native--buffer 0 65536))
           (addr (nl-ffi-memory-address owner)) parts done)
      (while (not done)
        (let ((n (ngit-native-fd-read 0 addr 65536)))
          (cond ((< n 0) (error "ngit: stdin read failed (errno %d)" (- n)))
                ((= n 0) (setq done t))
                (t (push (ptr-read-bytes addr n) parts)))))
      (apply #'concat (nreverse parts)))))

(defun ngit-patch--whitespace-candidate-p (data &optional reverse mode)
  "Whether DATA may need whitespace diagnostics for MODE and REVERSE.
The scan accepts only leading indentation, blank added lines, or trailing
whitespace, so ordinary internal spaces avoid loading the diagnostic module."
  (let ((marker (if reverse "[-]" "[+]"))
        (context (and (equal mode "fix") (not reverse))))
    (string-match-p
             (concat "^\\(?:" marker (if context "\\| ") "\\)"
             "\\(?:[ \t]\\|[^\n]*[ \t\r\f\v]\\(?:\n\\|\\'\\)\\|\n\\)")
     data)))

(defun ngit-patch--preflight-windows (repo prepared index-write)
  "Validate the complete Windows patch result before any mutation."
  (when (ngit-windows-p)
    (let ((removed (make-hash-table :test 'equal))
          (replaced (make-hash-table :test 'equal)) targets)
      (dolist (one prepared)
        (let ((old (plist-get one :old)) (path (plist-get one :path)))
          (when (and old (not (plist-get (plist-get one :patch) :copy)))
            (puthash old t removed))
          (when (and path (/= (plist-get one :mode) 0))
            (puthash path t replaced)
            (push (vector path) targets))))
      (ngit-win-validate-worktree-records targets)
      (when index-write
        (let ((old (ngit-index-entries repo)) surviving)
          (ngit-win-validate-worktree-records old)
          (mapc (lambda (entry)
                  (unless (or (gethash (aref entry 0) removed)
                              (gethash (aref entry 0) replaced))
                    (push entry surviving))) old)
          (ngit-win-validate-worktree-records (append surviving targets)))))))

;;;###autoload
(defun ngit-cmd-apply (repo args &optional input)
  (when (member "-h" args)
    (require 'ngit-cli-usage)
    (ngit-cli-usage--exit "apply"))
  (let ((option-names '("--exclude" "--include" "--add" "--stat" "--no-stat"
                        "--numstat" "--no-numstat" "--summary" "--no-summary" "--check" "--no-check"
                        "--index" "--no-index" "--intent-to-add" "--cached" "--no-cached"
                        "--unsafe-paths" "--apply" "--3way" "--no-3way" "--ours" "--theirs"
                        "--union" "--whitespace" "--no-whitespace" "--ignore-space-change"
                        "--no-ignore-space-change" "--ignore-whitespace" "--no-ignore-whitespace"
                        "--reverse" "--no-reverse" "--unidiff-zero" "--no-unidiff-zero"
                        "--reject" "--no-reject" "--allow-overlap" "--no-allow-overlap"
                        "--verbose" "--no-verbose" "--quiet" "--no-quiet" "--inaccurate-eof"
                        "--no-inaccurate-eof" "--recount" "--no-recount" "--directory" "--no-directory"
                        "--allow-empty" "--no-allow-empty"))
        (options-ended nil))
    (setq args
          (mapcar (lambda (arg)
                    (when (string= arg "--") (setq options-ended t))
                    (let* ((equal-pos (and (not options-ended)
                                           (string-match "\\`\\(--[^=]+\\)=" arg)
                                           (match-end 1)))
                           (prefix (if equal-pos (substring arg 0 equal-pos) arg))
                           (matches (and (not options-ended) (string-prefix-p "--" prefix)
                                         (not (member prefix option-names))
                                         (seq-filter (lambda (name) (string-prefix-p prefix name))
                                                     option-names)))
                           (matches (cond ((equal prefix "--i")
                                           '("--ignore-whitespace" "--inaccurate-eof"))
                                          ((equal prefix "--in")
                                           '("--intent-to-add" "--inaccurate-eof"))
                                          ((equal prefix "--igno")
                                           '("--ignore-space-change" "--ignore-whitespace"))
                                          (t matches))))
                      (cond ((= (length matches) 1)
                             (concat (car matches) (if equal-pos (substring arg equal-pos) "")))
                            ((> (length matches) 1)
                             (ngit-native-write-stderr
                              (format "error: ambiguous option: %s (could be %s)\n"
                                      (substring prefix 2) (mapconcat #'identity matches " or ")))
                             (ngit-cli-usage--exit "apply"))
                            (t arg))))
                  args)))
  (let ((check nil) (cached nil) (index nil) (reverse nil) (reject nil) (threeway nil)
        (favor nil) (stat nil) (numstat nil)
        (summary nil) (quiet nil) (verbose nil) (nul nil) (allow-empty nil)
        (intent-to-add nil) (directory nil)
        (ngit-patch--context-min nil) (ngit-patch--unidiff-zero nil)
        (ngit-patch--inaccurate-eof nil) (ngit-patch--allow-overlap nil)
        (ngit-patch--unsafe-paths nil) (ngit-patch--recount nil)
        (ngit-patch--ignore-space-mode nil) (ngit-patch--whitespace-mode "warn")
        (whitespace-explicit nil)
        (filters nil) (apply-requested nil) (no-add nil) (dry-report nil) (fake-ancestor nil) (files nil) p-value
        (apply-status 0)
        (case-fold-search nil))
    (while args
      (setq args (ngit--short-options args "apply" "R" "pC" nil))
      (let ((arg (pop args)))
        (cond ((string= arg "--check") (setq check t))
              ((string= arg "--reject") (setq reject t))
              ((string= arg "--no-reject") (setq reject nil))
              ((member arg '("--3way" "-3")) (setq threeway t))
              ((string= arg "--no-3way") (setq threeway nil))
              ((string= arg "--ours") (setq favor 'ours))
              ((string= arg "--theirs") (setq favor 'theirs))
              ((string= arg "--union") (setq favor 'union))
              ((string= arg "--cached") (setq cached t))
              ((string= arg "--index") (setq index t))
              ((member arg '("-R" "--reverse")) (setq reverse t))
              ((string= arg "--stat") (setq stat t dry-report t))
              ((string= arg "--numstat") (setq numstat t dry-report t))
              ((string= arg "--summary") (setq summary t dry-report t))
              ((string-match "\\`-C\\([0-9]+\\)\\'" arg)
               (setq ngit-patch--context-min (string-to-number (match-string 1 arg))))
              ((string= arg "-C")
               (unless args
                 (require 'ngit-cli-options)
                 (ngit-cli-options--missing-option-value "apply" arg))
               (setq ngit-patch--context-min (string-to-number (pop args))))
              ((string= arg "--unidiff-zero") (setq ngit-patch--unidiff-zero t))
              ((string= arg "--no-unidiff-zero") (setq ngit-patch--unidiff-zero nil))
              ((string= arg "--inaccurate-eof") (setq ngit-patch--inaccurate-eof t))
              ((string= arg "--no-inaccurate-eof") (setq ngit-patch--inaccurate-eof nil))
              ((string= arg "--allow-overlap") (setq ngit-patch--allow-overlap t))
              ((string= arg "--no-allow-overlap") (setq ngit-patch--allow-overlap nil))
              ((string= arg "--unsafe-paths") (setq ngit-patch--unsafe-paths t))
              ((string= arg "--no-unsafe-paths") (setq ngit-patch--unsafe-paths nil))
              ((string= arg "--recount") (setq ngit-patch--recount t))
              ((string= arg "--no-recount") (setq ngit-patch--recount nil))
              ((string= arg "-z") (setq nul t))
              ((string= arg "--apply") (setq apply-requested t))
              ((string= arg "--no-apply") (setq apply-requested nil))
              ((member arg '("--quiet" "-q")) (setq quiet t verbose nil))
              ((member arg '("--verbose" "-v")) (setq verbose t quiet nil))
              ((string= arg "--no-quiet") (setq quiet nil))
              ((string= arg "--no-verbose") (setq verbose nil))
              ((string= arg "--no-directory") (setq directory nil))
              ((member arg '("--allow-binary-replacement" "--no-allow-binary-replacement")) nil)
              ((string= arg "--allow-empty") (setq allow-empty t))
              ((string= arg "--no-allow-empty") (setq allow-empty nil))
              ((string-prefix-p "--build-fake-ancestor=" arg)
               (setq fake-ancestor (substring arg 22)))
              ((string= arg "--build-fake-ancestor")
               (unless args (ngit--die "ngit: apply: --build-fake-ancestor requires a value"))
               (setq fake-ancestor (pop args)))
              ((string= arg "--no-build-fake-ancestor") (setq fake-ancestor nil))
              ((string-prefix-p "--whitespace=" arg)
               (let ((value (substring arg 13)))
                 (when (equal value "strip") (setq value "fix"))
                 (unless (member value '("nowarn" "warn" "fix" "error" "error-all"))
                   (ngit--die "ngit: apply: invalid whitespace mode %s" value))
                 (setq ngit-patch--whitespace-mode value whitespace-explicit t)))
              ((string= arg "--no-whitespace") (setq ngit-patch--whitespace-mode "warn" whitespace-explicit t))
              ((string-prefix-p "--no-whitespace=" arg)
               (setq ngit-patch--whitespace-mode "nowarn" whitespace-explicit t))
              ((string= arg "--ignore-space-change") (setq ngit-patch--ignore-space-mode 'change))
              ((string= arg "--ignore-whitespace") (setq ngit-patch--ignore-space-mode 'change))
              ((member arg '("--no-ignore-space-change" "--no-ignore-whitespace"))
               (setq ngit-patch--ignore-space-mode nil))
              ((member arg '("--intent-to-add" "-N")) (setq intent-to-add t))
              ((string= arg "--add") (setq no-add nil))
              ((string= arg "--no-add") (setq no-add t))
              ((string= arg "--binary") nil)
              ((string= arg "--no-binary") nil)
              ((string-prefix-p "--include=" arg) (push (cons t (substring arg 10)) filters))
              ((string-prefix-p "--exclude=" arg) (push (cons nil (substring arg 10)) filters))
              ((string-prefix-p "--directory=" arg) (setq directory (substring arg 12)))
              ((member arg '("--exclude" "--include"))
               (unless args
                 (require 'ngit-cli-options)
                 (ngit-cli-options--missing-option-value "apply" arg))
               (push (cons (eq (intern arg) '--include) (pop args)) filters))
              ((string= arg "--directory")
               (unless args
                 (require 'ngit-cli-options)
                 (ngit-cli-options--missing-option-value "apply" arg))
               (setq directory (pop args)))
              ((string= arg "--no-stat") (setq stat nil))
              ((string= arg "--no-summary") (setq summary nil))
              ((string= arg "--no-numstat") (setq numstat nil))
              ((string= arg "--no-check") (setq check nil))
              ((string= arg "--no-cached") (setq cached nil))
              ((string= arg "--no-index") (setq index nil))
              ((string= arg "--no-reverse") (setq reverse nil))
              ((string= arg "--no-reject") (setq reject nil))
              ((string= arg "--no-intent-to-add") (setq intent-to-add nil))
              ((string-match "\\`-p\\([0-9]+\\)\\'" arg)
               (setq p-value (string-to-number (match-string 1 arg))))
              ((string= arg "-p")
               (if args
                   (setq p-value (string-to-number (pop args)))
                 (require 'ngit-cli-options)
                 (ngit-cli-options--missing-option-value "apply" arg)))
              ((string= arg "--") (setq files (append files args) args nil))
              ((string-prefix-p "-" arg)
               (require 'ngit-cli-options)
               (ngit-cli-options--usage-error
                "apply" (if (string-prefix-p "--" arg) "error: unknown option `%s'"
                          "error: unknown switch `%s'")
                (string-trim-left arg "-+")))
              (t (setq files (append files (list arg)))))))
    (setq filters (nreverse filters))
    (when (and favor (not threeway))
      (ngit--die-with 128 "fatal: --ours, --theirs, and --union require --3way"))
    (when (and reject threeway)
      (ngit--die-with 128 "error: options '--reject' and '--3way' cannot be used together"))
    ;; apply.c disables unsafe paths whenever index safety is required.
    (when (or cached index threeway)
      (setq ngit-patch--unsafe-paths nil))
    (setq dry-report (or stat numstat summary))
    (unless whitespace-explicit
      (setq ngit-patch--whitespace-mode
            (or (ngit-config-get repo "apply.whitespace")
                (if (and (or check dry-report fake-ancestor) (not apply-requested)) "nowarn" "warn")))
      (when (equal ngit-patch--whitespace-mode "strip")
        (setq ngit-patch--whitespace-mode "fix")))
    (let* ((core-ws (ngit-config-get repo "core.whitespace"))
           (parsed-ws (if core-ws
                          (progn
                            (require 'ngit-patch-whitespace)
                            (ngit-patch--parse-whitespace-rules core-ws))
                        (cons ngit-patch--default-whitespace-rules 8)))
           (ngit-patch--whitespace-rules (car parsed-ws))
           (ngit-patch--whitespace-tabwidth (cdr parsed-ws)))
    (when (or ngit-patch--context-min ngit-patch--recount)
      (require 'ngit-patch-options))
    (let* ((data (or input (ngit-patch--read-inputs files repo)))
           ;; apply uses the directory left by setup, even outside the worktree.
           (repo (if (and repo (ngit-repo-toplevel repo)
                          (not (ngit-repo-invocation-inside-worktree-p repo)))
                     (let ((view (copy-sequence repo)))
                       (aset view 2 default-directory)
                       view)
                   repo))
           (invocation-prefix (ngit-patch--apply-invocation-prefix repo input))
           (ws-candidate
            (and (not (equal ngit-patch--whitespace-mode "nowarn"))
                 (ngit-patch--whitespace-candidate-p
                  data reverse ngit-patch--whitespace-mode)))
           (ngit-patch--ws-seen
            (and ws-candidate (vector (if (= (length files) 1) (car files) "<stdin>") quiet 0 0)))
           (ngit-patch--parsed nil)
           (ngit-patch--directory invocation-prefix)
           (ngit-patch--root (and directory (file-name-as-directory directory)))
           (now nil)
           (outside (lambda (patch)
                      ;; What lies outside the command's directory is left out.
                      (let ((new (plist-get patch :new)))
                        (and invocation-prefix
                             (not (string-prefix-p invocation-prefix
                                                   (if (and new (not (equal new "/dev/null"))) new
                                                     (or (plist-get patch :old) ""))))))))
           (enter (lambda (patch)
                    (dolist (key '(:old :new))
                      (when (and (plist-get patch key) (not (equal (plist-get patch key) "/dev/null")))
                        (plist-put patch key
                                   ;; Names behind "diff --git" start at the top.
                                   (concat (unless (plist-get patch :git) invocation-prefix)
                                           (and directory (file-name-as-directory directory))
                                           (plist-get patch key)))))
                    patch))
           (selected
            ;; The name in the work tree of the patch being read, or nil.
            (lambda (path)
              (let ((patch (or now (list :new path))))
                (and (not (funcall outside patch))
                     (or (null filters)
                         (progn (require 'ngit-patch-options)
                                (ngit-patch--apply-filter (list patch) filters)))
                     (or (plist-get patch (if reverse :old :new)) path)))))
           ;; Go through the parsed PATCHES and their part of the text as
           ;; apply_patch does: whitespace errors, and patches left out.
           (review
            (lambda (patches end)
              (let ((skipped (lambda ()
                               (let ((patch (pop patches)))
                                 (setq now patch)
                                 (when (and patch (or verbose reject) (not quiet)
                                            (or (funcall outside patch)
                                                (and filters
                                                     (not (ngit-patch--apply-filter (list patch) filters)))))
                                   (ngit-native-write-stderr
                                    (format "Skipped patch '%s'.\n" (ngit-patch--say-name patch reverse))))))))
                (when filters (require 'ngit-patch-options))
                (when ws-candidate
                  (require 'ngit-patch-whitespace)
                  (ngit-patch--scan-whitespace repo (substring data 0 end) reverse selected skipped))
                (while (and patches (or filters invocation-prefix)) (funcall skipped))))))
      (let* ((patches (condition-case err
                          (ngit-patch--parse
                           (if ngit-patch--recount (ngit-patch--recount-data data) data)
                           p-value reject)
                        (ngit-fatal
                         ;; What comes before the bad line has been handled.
                         (let ((last (and (string-match "line \\([0-9]+\\)" (or (cadr err) ""))
                                          (string-to-number (match-string 1 (cadr err)))))
                               (pos 0) (n 1))
                           (when last
                             (while (and pos (< n last))
                               (setq pos (ngit--byte-pos data ?\n pos) pos (and pos (1+ pos)) n (1+ n)))
                             (funcall review (mapcar enter (reverse ngit-patch--parsed)) pos)))
                         (if quiet (ngit--die-with (or (nth 2 err) 128) "") (signal (car err) (cdr err))))))
             (apply (or apply-requested (not (or check dry-report fake-ancestor)))))
      (unless (or patches allow-empty)
        (ngit--die-with 128 (if quiet "" "error: No valid patches in input (allow with \"--allow-empty\")")))
      (setq patches (mapcar enter patches))
      (funcall review patches nil)
      (when invocation-prefix (setq patches (seq-remove outside patches)))
      (when filters (setq patches (ngit-patch--apply-filter patches filters)))
      ;; Fatal whitespace errors keep everything from being written.
      (when (and ngit-patch--ws-seen (> (aref ngit-patch--ws-seen 2) 0)
                 (member ngit-patch--whitespace-mode '("error" "error-all")))
        (setq apply nil))
      (when threeway (require 'ngit-patch-3way))
      (when reverse (setq patches (reverse patches)))
      (when (and (or apply check) (not cached) repo (not (ngit-repo-toplevel repo)))
        (dolist (patch patches)
          (ngit-native-write-stderr
           (format "error: %s: No such file or directory\n"
                   (or (plist-get patch :old) (plist-get patch :new)))))
        (ngit--die-with 1 ""))
      (when (or check apply)
        (when (equal ngit-patch--whitespace-mode "fix")
          (require 'ngit-patch-whitespace))
        ;; git locks the index before it looks at, or writes, any file.
        (when (and apply repo (or cached index threeway intent-to-add)
                   (file-exists-p (concat (ngit-index-file repo) ".lock")))
          (ngit-lock (ngit-index-file repo)))
        (let* ((apply-patches patches) (index-bytes nil)
               (ngit-patch--verbose (and (or verbose reject) (not quiet)))
               (prepared (if quiet
                             (ngit-patch--quiet-fatal
                              t (lambda ()
                                  (ngit-patch--prepare repo apply-patches cached reverse
                                                       (or index threeway) no-add t reject threeway favor verbose)))
                           (ngit-patch--prepare repo apply-patches cached reverse
                                                (or index threeway) no-add nil reject threeway favor verbose))))
          (when (and ngit-patch--ws-seen (> (aref ngit-patch--ws-seen 2) 0)
                     (member ngit-patch--whitespace-mode '("error" "error-all")))
            (setq apply nil))
          (when (and threeway apply
                     (seq-some (lambda (one) (plist-get one :conflict-stages)) prepared))
            (setq apply-status 1))
          (if quiet
              (ngit-patch--quiet-fatal
               t (lambda () (ngit-patch--preflight-windows repo prepared (or cached index threeway))))
            (ngit-patch--preflight-windows repo prepared (or cached index threeway)))
          (when apply
            (unless cached
              (let (attributes removed)
                (dolist (one prepared)
                  (let ((old (plist-get one :old)) (path (plist-get one :path)))
                    (when (and old (equal (file-name-nondirectory old) ".gitattributes"))
                      (push old removed))
                    (when (and path (equal (file-name-nondirectory path) ".gitattributes"))
                      (setq attributes t))))
                ;; The checkout shares rules already read while refreshing
                ;; the index. Otherwise removed attributes are invisible
                ;; until the patch writes their replacements.
                (let ((ngit--checkout-attr-removed removed)
                      (ngit--checkout-attr-cache
                       (and (or attributes removed)
                            (or (and repo (aref repo 7)) (make-hash-table :test 'equal)))))
                  (ngit-patch--write-worktree repo prepared))))
            (when reject
              (require 'ngit-apply-reject)
              (ngit-patch--write-rejects repo prepared quiet))
            (when (and (or cached index intent-to-add threeway)
                       (not (and reject
                                 (seq-some (lambda (patch) (or (plist-get patch :rejected-hunks)
                                                               (plist-get patch :apply-error)))
                                           apply-patches))))
              ;; git writes the index after rerere ran, which shows when
              ;; rerere wants to stage something.
              (when (and threeway (not cached) (= apply-status 1) (ngit-rerere-enabled-p repo))
                (setq index-bytes (if (file-exists-p (ngit-index-file repo))
                                      (ngit--read-file (ngit-index-file repo)) 'none)))
              (ngit-patch--write-index
               repo prepared
               (not cached) (and intent-to-add (not cached) (not index))))
            (when (and verbose (not quiet) (not reject))
              (dolist (one prepared)
                (ngit-native-write-stderr
                 (format "Applied patch %s cleanly.\n"
                         (ngit-patch--say-name (list :old (plist-get one :old) :new (plist-get one :path)))))))
          (when (and threeway apply (not quiet))
            (dolist (path (sort (delq nil
                                     (mapcar (lambda (one)
                                               (and (plist-get one :conflict-stages)
                                                    (or (plist-get one :path)
                                                        (plist-get one :old))))
                                             prepared))
                                #'string<))
              (ngit-native-write-stderr (format "U %s\n" (ngit-quote-path path)))))
          (when index-bytes
            (aset repo 6 nil) (aset repo 7 nil)
            (let ((ngit-rerere-index-bytes index-bytes)) (ngit-rerere repo)))
          (when (and reject apply
                     (seq-some (lambda (patch) (or (plist-get patch :rejected-hunks)
                                                    (plist-get patch :apply-error))) patches))
            (setq apply-status 1)))))
      ;; A rejected hunk or a conflict ends the work on this patch.
      (when (= apply-status 0)
        (when fake-ancestor
          (require 'ngit-patch-ancestor)
          (let ((build (lambda () (ngit-patch-build-fake-ancestor repo patches reverse fake-ancestor))))
            (if quiet (ngit-patch--quiet-fatal t build) (funcall build))))
        (when (and dry-report ngit-patch--parsed (not quiet))
          (when stat
            (if patches (ngit-patch--stat patches reverse) (ngit--emit " 0 files changed\n")))
          (when (or numstat summary) (require 'ngit-patch-options))
          (when numstat (ngit-patch--apply-numstat patches reverse nul))
          (when summary (ngit-patch--apply-summary patches reverse (or check apply)))))
      (unless (and reject (= apply-status 1)) (ngit-patch--ws-summary apply))
      apply-status)))))

(autoload 'ngit-cmd-am "ngit-patch-am" nil t)
(autoload 'ngit-cmd-format-patch "ngit-format-patch" nil t)

(provide 'ngit-patch)

;;; ngit-patch.el ends here
