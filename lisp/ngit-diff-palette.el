;;; ngit-diff-palette.el --- configured diff colors -*- lexical-binding: t; -*-

;;; Commentary:

;; color.diff.<slot>, color.decorate.<slot> and diff.wsErrorHighlight.
;; `ngit-diff-load-colors' loads this file only when one of them is set.

;;; Code:

(require 'ngit-cli)
(require 'ngit-config)

(defvar ngit--config-entry-origins)
(declare-function ngit--die "ngit-cli" (fmt &rest args))

(defconst ngit-diff-palette--diff-slots
  '("context" "meta" "frag" "old" "new" "commit" "whitespace" "func"
    "oldmoved" "oldmovedalternative" "oldmoveddimmed" "oldmovedalternativedimmed"
    "newmoved" "newmovedalternative" "newmoveddimmed" "newmovedalternativedimmed"
    "contextdimmed" "olddimmed" "newdimmed" "contextbold" "oldbold" "newbold"))

(defconst ngit-diff-palette--decorate-slots
  '("branch" "remotebranch" "tag" "stash" "head" "grafted"))

(defconst ngit-diff-palette--colors
  '("black" "red" "green" "yellow" "blue" "magenta" "cyan" "white"))

(defun ngit-diff-palette--color (word)
  "SGR parameters for color WORD as (FOREGROUND . BACKGROUND), `normal' or nil.
This is color.c's parse_color."
  (let* ((name (downcase word))
         (bright (string-prefix-p "bright" name))
         (index (seq-position ngit-diff-palette--colors
                              (if bright (substring name 6) name)))
         (number (cond (index (if bright (+ index 8) index))
                       ((string-match-p "\\`[+-]?[0-9]+\\'" word) (string-to-number word)))))
    (cond
     ((or (string= name "normal") (eql number -1)) 'normal)
     ((string= name "default") '("39" . "49"))
     ((string-match-p "\\`#\\(?:[0-9a-f]\\{3\\}\\|[0-9a-f]\\{6\\}\\)\\'" name)
      (let* ((short (= (length name) 4))
             (parts (mapcar (lambda (i)
                              (string-to-number
                               (if short (make-string 2 (aref name (1+ i)))
                                 (substring name (1+ (* 2 i)) (+ 3 (* 2 i))))
                               16))
                            '(0 1 2)))
             (rgb (mapconcat #'number-to-string parts ";")))
        (cons (concat "38;2;" rgb) (concat "48;2;" rgb))))
     ((or (null number) (< number 0) (> number 255)) nil)
     ((< number 8) (cons (number-to-string (+ 30 number)) (number-to-string (+ 40 number))))
     ((< number 16) (cons (number-to-string (+ 82 number)) (number-to-string (+ 92 number))))
     (t (cons (format "38;5;%d" number) (format "48;5;%d" number))))))

(defun ngit-diff-palette--attribute (word)
  "SGR number for attribute WORD, or nil; color.c's parse_attr."
  (let* ((negative (string-prefix-p "no" word))
         (name (cond ((string-prefix-p "no-" word) (substring word 3))
                     (negative (substring word 2))
                     (t word)))
         (value (cdr (assoc name '(("bold" . 1) ("dim" . 2) ("italic" . 3) ("ul" . 4)
                                   ("blink" . 5) ("reverse" . 7) ("strike" . 9))))))
    (and value (if negative (if (< value 3) 22 (+ value 20)) value))))

(defun ngit-diff-palette-parse (spec)
  "Escape sequence for Git color SPEC, or nil when it is invalid."
  (let ((attributes nil) (colors nil) (reset nil) (bad nil))
    (dolist (word (split-string spec "[ \t\n\r]+" t))
      (let ((color (and (not (string= (downcase word) "reset"))
                        (ngit-diff-palette--color word)))
            attribute)
        (cond ((string= (downcase word) "reset") (setq reset t))
              (color (if (cdr colors) (setq bad t) (push color colors)))
              ((setq attribute (ngit-diff-palette--attribute word))
               (unless (memq attribute attributes) (push attribute attributes)))
              (t (setq bad t)))))
    (unless bad
      (setq colors (nreverse colors))
      (let ((parameters
             (append (and reset '(""))
                     (mapcar #'number-to-string (sort attributes #'<))
                     (and (consp (car colors)) (list (car (car colors))))
                     (and (consp (cadr colors)) (list (cdr (cadr colors)))))))
        (if parameters (concat "\e[" (mapconcat #'identity parameters ";") "m") "")))))

(defun ngit-diff-palette-parse-ws-highlight (value)
  "Kinds selected by --ws-error-highlight VALUE: a list of new, old, context.
For a bad VALUE, return the number of characters accepted before the bad
word instead (diff.c's parse_ws_error_highlight)."
  (let ((mask nil) (pos 0) (bad nil) (n (length value)))
    (while (and (< pos n) (not bad))
      (let* ((end (or (string-search "," value pos) n))
             (word (substring value pos end)))
        (cond ((string= word "none") (setq mask nil))
              ((string= word "default") (setq mask (list 'new)))
              ((string= word "all") (setq mask (list 'new 'old 'context)))
              ((member word '("new" "old" "context"))
               (unless (memq (intern word) mask) (push (intern word) mask)))
              (t (setq bad t)))
        (unless bad (setq pos (min n (1+ end))))))
    (if bad pos mask)))

(defun ngit-diff-palette--fatal (entry message)
  "Die with MESSAGE for the bad config ENTRY, as config.c does."
  (let* ((origin (and ngit--config-entry-origins
                      (gethash entry ngit--config-entry-origins)))
         (where (if (consp origin) (car origin) origin))
         (line (and (consp origin) (cdr origin))))
    (if (equal where "command line:")
        (ngit--die "%s\nfatal: unable to parse '%s' from command-line config"
                   message (car entry))
      (ngit--die "%s\nfatal: bad config variable '%s' in file '%s' at line %s"
                 message (car entry)
                 (if (and where (string-prefix-p "file:" where)) (substring where 5) where)
                 (or line "?")))))

(defun ngit-diff-palette-load (entries history)
  "Return (PALETTE . WS-HIGHLIGHT) read from config ENTRIES.
WS-HIGHLIGHT is nil when unset, else a list whose car is the kinds.
Only HISTORY commands read color.decorate."
  (let ((palette nil) (highlight nil))
    (dolist (entry entries)
      (let* ((key (car entry)) (value (cdr entry))
             (diff (or (string-prefix-p "color.diff." key) (string-prefix-p "diff.color." key)))
             (name (cond (diff (substring key 11))
                         ((and history (string-prefix-p "color.decorate." key))
                          (substring key 15))))
             (name (if (and diff (string= name "plain")) "context" name)))
        (cond
         ((string= key "diff.wserrorhighlight")
          (when (eq value t)
            (ngit-diff-palette--fatal entry (format "error: missing value for '%s'" key)))
          (let ((kinds (ngit-diff-palette-parse-ws-highlight value)))
            (when (integerp kinds)
              (ngit-diff-palette--fatal
               entry (format "error: unknown value for config '%s': %s" key value)))
            (setq highlight (list kinds))))
         ((and name (member name (if diff ngit-diff-palette--diff-slots
                                   ngit-diff-palette--decorate-slots)))
          (when (eq value t)
            (ngit-diff-palette--fatal entry (format "error: missing value for '%s'" key)))
          (push (cons (intern (if diff name (concat "decorate-" name)))
                      (or (ngit-diff-palette-parse value)
                          (ngit-diff-palette--fatal
                           entry (format "error: invalid color value: %s" value))))
                palette)))))
    (cons palette highlight)))

(provide 'ngit-diff-palette)

;;; ngit-diff-palette.el ends here
