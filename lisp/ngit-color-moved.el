;;; ngit-color-moved.el --- moved line coloring -*- lexical-binding: t; -*-

;;; Commentary:

;; A compact presentation pass corresponding to Git's diffcore moved-line
;; coloring (diff.c:mark_color_as_moved and diff.c:emit_diff_symbol).  It is
;; lazy-loaded only for --color-moved.

;;; Code:

(defconst ngit-color-moved--sgr-regexp "\e\\[[0-9;]*m")

(defvar ngit-color-moved--unsupported-option)

(defun ngit-color-moved--plain (line)
  "Return LINE with ANSI SGR sequences removed."
  (replace-regexp-in-string ngit-color-moved--sgr-regexp "" line))

(defun ngit-color-moved--payload (line)
  "Return the payload of a diff LINE, without its sign or edge SGR."
  (let* ((plain (ngit-color-moved--plain line))
         (sign-pos (string-match "[-+]" plain))
         (source-pos 0)
         (visible-pos 0))
    ;; Locate the source position immediately after the first visible sign.
    (while (and (< source-pos (length line)) (<= visible-pos sign-pos))
      (if (string-match (concat "\\`" ngit-color-moved--sgr-regexp)
                        (substring line source-pos))
          (setq source-pos (+ source-pos (match-end 0)))
        (setq source-pos (1+ source-pos)
              visible-pos (1+ visible-pos))))
    (let ((payload (substring line source-pos)))
      ;; Generic diff coloring brackets the sign and payload separately.  Drop
      ;; those edge colors; SGR sequences within the payload can be whitespace
      ;; highlights and are retained.
      (let ((keep-strike t))
        (while (and keep-strike
                    (string-match (concat "\\`\e\\[\\([0-9;]*\\)m")
                                  payload))
          (let ((params (match-string 1 payload))
                (end (match-end 0)))
            ;; Retain bold/attribute SGR at the first payload character: Git
            ;; uses these for whitespace-error highlights.  Bare diff colors
            ;; and resets are only the generic line coloring.
            (if (string-match-p
                 "\\(?:\\`\\|;\\)\\(?:1\\|4\\|7\\|9\\)\\(?:;\\|\\'\\)"
                 params)
                (setq keep-strike nil)
              (setq payload (substring payload end))))))
      (replace-regexp-in-string
       (concat "\\(?:" ngit-color-moved--sgr-regexp "\\)*\\'") "" payload))))

(defun ngit-color-moved--render (line sign color)
  "Render moved LINE with SIGN and COLOR, retaining internal SGR highlights."
  (let ((payload (ngit-color-moved--payload line)))
    (if (= sign ?-)
        ;; Deletions use one continuous style across the sign and payload.
        (concat color "-" (replace-regexp-in-string
                           "\e\\[m" (lambda (_) (concat "\e[m" color)) payload t)
                "\e[m")
      ;; Insertions reset after the sign, then style the payload separately.
      (concat color "+\e[m" color
              (replace-regexp-in-string
               "\e\\[m" (lambda (_) (concat "\e[m" color)) payload t)
              "\e[m"))))

(defun ngit-color-moved--whitespace-mode (whitespace)
  "Resolve WHITESPACE mode or comma-list using Git's precedence."
  (let ((modes (cond ((null whitespace) nil)
                     ((stringp whitespace) (split-string whitespace "," t))
                     ((listp whitespace) whitespace)
                     (t (list whitespace))))
        (active nil))
    (dolist (mode modes)
      (setq mode (if (stringp mode) (intern (string-trim mode)) mode))
      (if (eq mode 'no)
          (setq active nil)
        (push mode active)))
    (cond ((and (memq 'allow-indentation-change active)
                (= (length active) 1)) 'allow-indentation-change)
          ((memq 'ignore-all-space active) 'ignore-all-space)
          ((memq 'ignore-space-change active) 'ignore-space-change)
          ((memq 'ignore-space-at-eol active) 'ignore-space-at-eol)
          (t 'default))))

(defun ngit-color-moved--normalize (line mode)
  "Normalize moved LINE according to Git color-moved whitespace MODE."
  (let ((text (substring (ngit-color-moved--plain line) 1)))
    (cond ((eq mode 'ignore-all-space)
           (replace-regexp-in-string "[ \t\r\n\f\v]+" "" text))
          ((eq mode 'ignore-space-change)
           (replace-regexp-in-string
            "[ \t\r\n\f\v]+\\'" ""
            (replace-regexp-in-string "[ \t\r\n\f\v]+" " " text)))
          ((eq mode 'ignore-space-at-eol)
           (replace-regexp-in-string "[ \t\r\n\f\v]+\\'" "" text))
          ;; `allow-indentation-change' permits a uniform leading indent
          ;; adjustment; full block-level validation is handled as exact
          ;; matching here, with the indentation removed.
          ((eq mode 'allow-indentation-change)
           (replace-regexp-in-string "\\`[ \t]*" "" text))
          (t text))))

(defun ngit-color-moved--eligible-p (text mode)
  "Whether TEXT can be a moved match in MODE.
diff.c:color_moved applies the 20-alphanumeric threshold to block modes;
plain mode matches any non-empty line."
  (or (and (eq mode 'plain) (> (length text) 0))
      (>= (length (replace-regexp-in-string "[^[:alnum:]]" "" text)) 20)))

(defun ngit-color-moved-apply (hunks mode &optional whitespace)
  "Color moved lines in unified HUNKS according to MODE.
MODE `plain' is supported. Other modes pass through unchanged.
WHITESPACE selects `ignore-all-space', `ignore-space-change',
`ignore-space-at-eol', or `allow-indentation-change'.
Returns ANSI strings using Git's bold magenta deletion and bold cyan
insertion colors for plain mode."
  (when ngit-color-moved--unsupported-option
    (ngit--die "unsupported diff option %s" ngit-color-moved--unsupported-option))
  (setq mode (if (stringp mode) (intern mode) mode)
        whitespace (ngit-color-moved--whitespace-mode whitespace))
  (if (or (null mode) (eq mode 'none) (string-empty-p hunks)
           (memq mode '(blocks zebra dimmed-zebra default)))
      hunks
    (let* ((lines (split-string hunks "\n" nil))
           (deleted (make-hash-table :test 'equal))
           (added (make-hash-table :test 'equal))
           (matched (make-hash-table :test 'equal))
           (seen (make-hash-table :test 'equal)) (out nil) (stripe 0))
      ;; Git diffcore matches moved lines across file pairs, so collect the
      ;; candidates before emitting any transformed line.
      (dolist (line lines)
        (let ((plain (ngit-color-moved--plain line)))
        (when (and (> (length plain) 1)
                   (memq (aref plain 0) '(?- ?+))
                   (not (string-prefix-p "--- " plain))
                   (not (string-prefix-p "+++ " plain))
                   (ngit-color-moved--eligible-p
                    (substring plain 1) mode))
          (puthash (ngit-color-moved--normalize line (or whitespace 'default)) t
                   (if (= (aref plain 0) ?-) deleted added)))))
      (maphash (lambda (key _value)
                 (when (gethash key added) (puthash key t matched))) deleted)
      (dolist (line lines)
        (let* ((plain (ngit-color-moved--plain line))
               (sign (and (> (length plain) 1) (aref plain 0)))
               (key (and (memq sign '(?- ?+))
                         (not (string-prefix-p "--- " plain))
                         (not (string-prefix-p "+++ " plain))
                         (ngit-color-moved--normalize
                          line (or whitespace 'default))))
               (move (and key (ngit-color-moved--eligible-p (substring plain 1) mode)
                          (gethash key matched)))
               (color (when move
                        (or (and (not (eq mode 'plain)) (gethash key seen))
                            (let ((picked
                                   (cond ((eq mode 'plain)
                                          (if (= sign ?+) "\e[1;36m" "\e[1;35m"))
                                         (t "\e[1;32m"))))
                              (setq stripe (1+ stripe))
                              (unless (eq mode 'plain) (puthash key picked seen))
                              picked)))))
          (push (if color
                    (ngit-color-moved--render line sign color)
                  line)
                out)))
      (mapconcat #'identity (nreverse out) "\n"))))

(provide 'ngit-color-moved)
;;; ngit-color-moved.el ends here
