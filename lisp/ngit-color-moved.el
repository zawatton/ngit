;;; ngit-color-moved.el --- moved line coloring -*- lexical-binding: t; -*-

;;; Commentary:

;; Port moved-line matching and colors from diff.c:mark_color_as_moved.

;;; Code:

(declare-function ngit-diff-check--tabwidth "ngit-diff-check" (repo))
(declare-function ngit-attrs "ngit-match" (repo path names))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-patch--parse-whitespace-rules "ngit-patch-whitespace" (value &optional base-rules base-tabwidth))

(defconst ngit-color-moved--sgr-regexp "\e\\[[0-9;]*m")
(defconst ngit-color-moved--palette
  '((old "\e[1;35m" "\e[1;34m" "\e[2m" "\e[2;3m")
    (new "\e[1;36m" "\e[1;33m" "\e[2m" "\e[2;3m")))
(defconst ngit-color-moved--blank-delta 'ngit-color-moved--blank-delta)

(defun ngit-color-moved--plain (line)
  "Return LINE with ANSI SGR sequences removed."
  (replace-regexp-in-string ngit-color-moved--sgr-regexp "" line))

(defun ngit-color-moved--structural-prefix (line sign)
  "Return (BASE-POS BODY-BASE-POS RED-PREFIX BODY-POS) for colored LINE.
The positions identify only the wrapper emitted around SIGN and its content."
  (let* ((base (if (= sign ?-) "\e[31m" "\e[32m"))
         (needle (concat base (string sign)))
         ;; The base escape is structural only at the emitted line prefix;
         ;; a later identical CSI may be literal blob data.
         (start (and (string-prefix-p needle line) 0))
         (i (and start (length needle)))
         (red-prefix nil) (body-base nil))
    (when i
      (when (string-prefix-p "\e[m" (substring line i))
        (setq i (+ i 3)))
      ;; emit_line_ws_markup may paint initial whitespace before the body color.
      (when (string-prefix-p "\e[41m" (substring line i))
        (let* ((mark-start (+ i 5))
               (mark-end (string-match (regexp-quote "\e[m") line mark-start)))
          (when mark-end
            (setq red-prefix (substring line mark-start mark-end)
                  i (+ mark-end 3)))))
      (when (string-prefix-p base (substring line i))
        (setq body-base i i (+ i (length base))))
      (list start body-base red-prefix i))))

(defun ngit-color-moved--semantic-text (text)
  "Remove the trailing whitespace markup in TEXT, retaining literal CSI."
  ;; diff.c:emit_line_ws_markup closes a trailing red run after the line reset.
  (if (string-match "\e\\[m\e\\[41m\\([ \t\r\n]+\\)\\'" text)
      (concat (substring text 0 (match-beginning 0)) (match-string 1 text))
    text))

(defun ngit-color-moved--decode-line (line)
  "Return (SIGN . TEXT) from colored diff LINE, preserving payload escapes."
  (let* ((plain (ngit-color-moved--plain line))
         (sign (and (> (length plain) 0) (aref plain 0)))
         (prefix (and sign (ngit-color-moved--structural-prefix line sign))))
    (when (memq sign '(?- ?+))
      (if prefix
          (let ((text (concat (or (nth 2 prefix) "") (substring line (nth 3 prefix)))))
            (setq text (if (string-suffix-p "\e[m\r" text)
                           (concat (substring text 0 -4) "\r")
                         (if (string-suffix-p "\e[m" text) (substring text 0 -3) text)))
            (cons sign text))
        (cons sign (substring plain 1))))))

(defun ngit-color-moved--indent (text &optional tabw)
  "Return (WIDTH . OFFSET) for TEXT's leading whitespace and its byte offset."
  ;; Keep this aligned with diff.c:fill_es_indent_data.
  ;; Match the indentation offset and tab expansion in diff.c:fill_es_indent_data.
  (let ((i 0) (col 0) (len (length text)) (tabw (or tabw 8)))
    (while (and (< i len)
                (or (memq (aref text i) '(12 11))
                    (and (= (aref text i) 13) (< i (1- len)))))
      (setq i (1+ i)))
    (while (and (< i len) (memq (aref text i) '(32 9)))
      (setq col (if (= (aref text i) 9)
                    (* tabw (1+ (/ col tabw)))
                  (1+ col))
            i (1+ i)))
    (if (string-match-p "\\`[ \t\r\n\f\v]*\\'" (substring text i))
        (cons -1 len)
      (cons col i))))

(defun ngit-color-moved--normalize (text mode &optional tabw)
  "Normalize TEXT under whitespace MODE."
  (cond ((eq mode 'ignore-all-space) (replace-regexp-in-string "[ \t\r\n\f\v]+" "" text))
        ((eq mode 'ignore-space-change)
         (replace-regexp-in-string "[ \t\r\n\f\v]+\\'" ""
                                   (replace-regexp-in-string "[ \t\r\n\f\v]+" " " text)))
        ((eq mode 'ignore-space-at-eol) (replace-regexp-in-string "[ \t\r\n\f\v]+\\'" "" text))
        ((eq mode 'allow-indentation-change)
         (let ((indent (ngit-color-moved--indent text tabw)))
           (if (= (car indent) -1) "" (substring text (cdr indent)))))
        (t text)))

(defun ngit-color-moved--alnum-count (text)
  "Count ASCII alphanumeric bytes in TEXT (diff.c:adjust_last_block)."
  (let ((n 0))
    (dotimes (i (length text))
      (let ((c (aref text i)))
        (when (or (and (<= ?0 c) (<= c ?9)) (and (<= ?A c) (<= c ?Z))
                  (and (<= ?a c) (<= c ?z)))
          (setq n (1+ n)))))
    n))

(defun ngit-color-moved--render (line sign color)
  "Render moved LINE with SIGN and COLOR, keeping whitespace markup."
  ;; Replace the structural runs emitted by diff.c:emit_line_ws_markup only.
  (let* ((base (if (= sign ?-) "\e[31m" "\e[32m"))
         (prefix (ngit-color-moved--structural-prefix line sign))
         (body (and prefix (nth 1 prefix)))
         (start (and prefix (car prefix))))
    (when body
      (setq line (concat (substring line 0 body) color
                         (substring line (+ body (length base))))))
    (when start
      (setq line (concat (substring line 0 start) color
                         (substring line (+ start (length base)))))
    line)))

(defun ngit-color-moved--ws-mode (whitespace)
  "Resolve WHITESPACE mode or comma list using diff.c precedence."
  (let ((modes (if (stringp whitespace) (split-string whitespace "," t) whitespace)) active)
    (dolist (item modes)
      (setq item (if (stringp item) (intern (string-trim item)) item))
      (if (eq item 'no) (setq active nil) (push item active)))
    (cond ((and (memq 'allow-indentation-change active) (= (length active) 1)) 'allow-indentation-change)
          ((memq 'ignore-all-space active) 'ignore-all-space)
          ((memq 'ignore-space-change active) 'ignore-space-change)
          ((memq 'ignore-space-at-eol active) 'ignore-space-at-eol)
          (t 'default))))

(defun ngit-color-moved--palette-color (palette kind alt dim)
  "Select KIND, ALT and DIM color from PALETTE or the Git defaults."
  (let* ((row (assq kind palette))
         (default (nth (+ (if alt 1 0) (if dim 2 0))
                       (cdr (assq kind ngit-color-moved--palette)))))
    (or (and row (nth (+ (if alt 1 0) (if dim 2 0)) (cdr row))) default)))

(defun ngit-color-moved--check-path-tabwidth (repo header tabw)
  "Die unless every path HEADER may name uses tab width TABW.
diff.c:fill_es_indent_data takes each line's width from its file's
whitespace attribute (ws.c:whitespace_rule); this pass only knows the
configured width, so refuse rather than match indentation differently."
  (let ((rest (substring header (length "diff --git ")))
        (start 0) (candidates nil))
    (while (setq start (string-search " " rest start))
      (setq start (1+ start))
      (let* ((name (substring rest start))
             (slash (string-search "/" name)))
        (push name candidates)
        (when slash (push (substring name (1+ slash)) candidates))))
    (when (string-match-p "\"" rest)
      (ngit--die "ngit: unsupported --color-moved-ws=allow-indentation-change for a quoted path"))
    (dolist (path candidates)
      (unless (string-empty-p path)
        (let* ((attr (cdr (assoc "whitespace" (ngit-attrs repo path '("whitespace")))))
               ;; ws.c:whitespace_rule keeps core.whitespace's width for an
               ;; unspecified or set attribute; unset yields width 0.
               (width (cond ((memq attr '(nil unspecified set)) tabw)
                            ((stringp attr)
                             (require 'ngit-patch-whitespace)
                             (cdr (ngit-patch--parse-whitespace-rules attr)))
                            (t nil))))
          (unless (eql width tabw)
            (ngit--die "ngit: unsupported --color-moved-ws=allow-indentation-change with a whitespace attribute tab width")))))))

(defun ngit-color-moved-apply (hunks mode &optional whitespace palette repo)
  "Color moved lines in unified HUNKS according to MODE and WHITESPACE.
PALETTE is an optional alist mapping old/new to Git's four moved slots."
  (setq mode (if (stringp mode) (intern mode) mode)
        whitespace (ngit-color-moved--ws-mode whitespace))
  (if (or (null mode) (eq mode 'none) (string-empty-p hunks)) hunks
    (let* ((lines (vconcat (split-string hunks "\n" nil)))
           (records (make-vector (length lines) nil))
           (by-key (make-hash-table :test 'equal))
           (colors (make-vector (length lines) nil))
           (n (length lines)) (i 0) (in-hunk nil) (combined nil)
           (tabw (if (and repo (eq whitespace 'allow-indentation-change))
                          (progn (require 'ngit-diff-check)
                                 (ngit-diff-check--tabwidth repo))
                        8)))
      (while (< i n)
        (let* ((raw-line (aref lines i))
               (plain (ngit-color-moved--plain raw-line))
               (sign (and (> (length plain) 0) (aref plain 0)))
               (header (or (string-prefix-p "diff --" plain)
                           (and (not in-hunk)
                                (or (string-prefix-p "--- " plain) (string-prefix-p "+++ " plain)))))
               (text (and in-hunk (memq sign '(?- ?+)) (not header) (substring plain 1))))
          (when (string-prefix-p "diff --" plain) (setq in-hunk nil combined nil))
          (when (and repo (eq whitespace 'allow-indentation-change)
                     (string-prefix-p "diff --git " plain))
            (ngit-color-moved--check-path-tabwidth repo plain tabw))
          (when (string-prefix-p "@@@" plain) (setq in-hunk t combined t))
          (when (string-prefix-p "@@ " plain) (setq in-hunk t combined nil))
          (when (and in-hunk (not combined) text)
            (let* ((decoded (ngit-color-moved--decode-line raw-line))
                   (payload (if decoded (cdr decoded) text))
                   ;; diff.c:add_lines_to_move_detection interns source text,
                   ;; before emit_line_ws_markup adds SGR wrappers.
                   (key (ngit-color-moved--normalize
                         (ngit-color-moved--semantic-text payload) whitespace tabw))
                   (indent (ngit-color-moved--indent payload tabw))
                   (rec (list :index i :sign sign :text payload :key key
                              :indent (car indent)
                              ;; diff.c:adjust_last_block counts payload alnums, not SGR codes.
                              :alnum (ngit-color-moved--alnum-count
                                      (ngit-color-moved--semantic-text payload)))))
              (aset records i rec)
              (puthash key (cons rec (gethash key by-key)) by-key)))
          (setq i (1+ i))))
      (if (eq mode 'plain)
          (dotimes (idx n)
            (let ((rec (aref records idx)) (found nil))
              (when rec
                (dolist (candidate (gethash (plist-get rec :key) by-key))
                  (when (/= (plist-get candidate :sign) (plist-get rec :sign))
                    (setq found t)))
                (when found
                  (aset colors idx (list (if (= (plist-get rec :sign) ?-) 'old 'new) nil nil))))))
        (let ((i 0) (start nil) (block-length 0) (score 0) (moved-sign nil)
              (candidates nil) (flip 0) (previous-valid nil))
          (while (< i n)
            (let* ((line (aref records i))
                   (sign (and line (plist-get line :sign)))
                   (same (and line (gethash (plist-get line :key) by-key)))
                   (matches nil))
              (dolist (candidate same)
                (when (/= (plist-get candidate :sign) sign) (push candidate matches)))
              (when (and candidates (or (null matches) (/= sign moved-sign)))
                (setq previous-valid (>= score 20))
                (when previous-valid
                  (dotimes (k block-length)
                    (let ((rec (aref records (+ start k))))
                      (when rec
                        (aset colors (+ start k)
                              (list (if (= (plist-get rec :sign) ?-) 'old 'new)
                                    (and (memq mode '(default zebra dimmed-zebra)) (= flip 1)) nil))))))
                (when (and (not previous-valid) (> block-length 1))
                  (setq i start line nil matches nil))
                (setq candidates nil start nil block-length 0 score 0 flip 0 moved-sign nil))
              (when (and line matches)
                ;; Advance the opposite-sign candidate chains as in pmb_advance_or_null.
                (when candidates
                  (let (advanced)
                    (dolist (candidate candidates)
                      (let* ((prev (car candidate)) (delta (cdr candidate))
                             (next-index (1+ (plist-get prev :index)))
                             (next (and (< next-index n) (aref records next-index))))
                        (when (and next (/= (plist-get next :sign) sign)
                                   (equal (plist-get next :key) (plist-get line :key))
                                   (or (not (eq whitespace 'allow-indentation-change))
                                       (= (plist-get next :indent) -1)
                                       (and (eq delta ngit-color-moved--blank-delta)
                                            (setq delta (- (plist-get line :indent)
                                                           (plist-get next :indent))))
                                       (= (- (plist-get line :indent) (plist-get next :indent)) delta)))
                          (push (cons next delta) advanced))))
                    (setq candidates (nreverse advanced))))
                (when (null candidates)
                  (let ((contiguous (and (> block-length 0) (>= score 20)))
                        (old-sign moved-sign) (old-start start) (old-len block-length)
                        (old-score score) (old-flip flip))
                    (when (and (> old-len 0) (>= old-score 20))
                      (dotimes (k old-len)
                        (let ((rec (aref records (+ old-start k))))
                          (when rec
                            (aset colors (+ old-start k)
                                  (list (if (= (plist-get rec :sign) ?-) 'old 'new)
                                        (and (memq mode '(default zebra dimmed-zebra)) (= old-flip 1)) nil))))))
                    (when (and (> old-len 1) (< old-score 20))
                      (setq i old-start line nil matches nil candidates nil start nil
                            block-length 0 score 0 moved-sign nil flip 0))
                    (when (and line matches)
                      (setq candidates
                            (mapcar (lambda (r)
                                      (cons r (if (eq whitespace 'allow-indentation-change)
                                                  (if (and (= (plist-get line :indent) -1)
                                                           (= (plist-get r :indent) -1))
                                                      ngit-color-moved--blank-delta
                                                    (- (plist-get line :indent)
                                                       (plist-get r :indent)))
                                                0)))
                                    matches)
                            start i block-length 0 score 0 moved-sign sign
                            flip (if (and contiguous (= sign old-sign)) (logxor old-flip 1) 0))))))
                (when candidates
                  (setq block-length (1+ block-length) score (+ score (plist-get line :alnum)))))
              (setq i (1+ i)))
          (when (and candidates start (>= score 20))
            (dotimes (k block-length)
              (let ((rec (aref records (+ start k))))
                (when rec
                  (aset colors (+ start k)
                        (list (if (= (plist-get rec :sign) ?-) 'old 'new)
                              (and (memq mode '(default zebra dimmed-zebra)) (= flip 1)) nil))))))))
      (when (eq mode 'dimmed-zebra)
        ;; diff.c:dim_moved_lines dims non-boundary moved lines.
        (dotimes (j n)
          (let ((color (aref colors j)))
            (when color
              (let ((prev (and (> j 0) (aref colors (1- j))))
                    (next (and (< j (1- n)) (aref colors (1+ j)))))
                (unless (or (and prev (not (eq (cadr prev) (cadr color))))
                            (and next (not (eq (cadr next) (cadr color)))))
                  (setcar (cddr color) t)))))))
      (let (out)
        (dotimes (j n)
          (let ((line (aref lines j)) (color (aref colors j)))
            (push (if color
                      (ngit-color-moved--render
                       line (aref (ngit-color-moved--plain line) 0)
                       (ngit-color-moved--palette-color palette (car color) (cadr color) (caddr color)))
                    line) out)))
        (mapconcat #'identity (nreverse out) "\n")))))

(provide 'ngit-color-moved)
;;; ngit-color-moved.el ends here
