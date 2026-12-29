;;; ngit-column.el --- git column formatting -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)

(defun ngit-column--value (name arg args equals)
  "Return (VALUE . REMAINING-ARGS) for NAME in ARG and ARGS."
  (let ((value (and equals (substring arg (1+ equals)))))
    (unless equals
      (setq value (car args) args (cdr args)))
    (unless value
      (ngit--die-with 129 "error: option `%s' requires a value"
                      (if (string-prefix-p "--" name) (substring name 2) name)))
    (cons value args)))

(defun ngit-column--number (name value)
  "Parse nonnegative integer VALUE for NAME."
  (if (equal value "")
      (ngit--die-with 129 "error: option `%s' expects a numerical value" name)
    (string-to-number value)))

(defun ngit-column--pad (text width)
  (concat text (make-string (max 0 (- width (ngit-column--display-width text))) ?\s)))

(defun ngit-column--display-width (text)
  "Return terminal cells used by UTF-8 TEXT, ignoring ANSI CSI sequences."
  (let* ((decoded (decode-coding-string text 'utf-8))
         (plain (replace-regexp-in-string "\x1b\\[[0-?]*[ -/]*[@-~]" "" decoded)))
    (string-width plain)))

(defun ngit-column--layout-widths (items columns row-major dense &optional layout-rows)
  "Return column widths for ITEMS in the requested layout."
  (let* ((n (length items))
         (rows (or layout-rows
                   (if (= columns 0) 0 (/ (+ n columns -1) columns))))
         (global (if items (apply #'max (mapcar #'ngit-column--display-width items)) 0))
         (widths nil))
    (dotimes (col columns)
      (let ((width (if dense 0 global)))
        (when dense
          (dotimes (row rows)
            (let ((index (if row-major (+ (* row columns) col) (+ row (* col rows)))))
              (when (< index n)
                (setq width (max width (ngit-column--display-width (nth index items))))))))
        (push width widths)))
    (nreverse widths)))

(defun ngit-column--columns (items width padding indent row-major dense &optional raw)
  "Return the selected column count and row count for ITEMS."
  (let* ((n (length items))
         (available (- width (ngit-column--display-width indent)))
         (columns (max 1 n))
         (done nil))
    (if dense
        ;; Dense column layout can use a different number of rows in each
        ;; column.  Try the shortest layout first; when it does not fit,
        ;; add a row before reducing the number of columns.  This lets a
        ;; short final column sit beside a taller first column.
        (let ((rows 1) result)
          (while (and (<= rows n) (not result))
            (let* ((candidate-columns (/ (+ n rows -1) rows))
                   (candidate-rows (if row-major
                                       (/ (+ n candidate-columns -1)
                                          candidate-columns)
                                     rows))
                   (widths (ngit-column--layout-widths
                            items candidate-columns row-major dense candidate-rows))
                   ;; Git includes one padding cell per candidate column
                   ;; when deciding whether the layout fits.
                   (used (+ (apply #'+ widths) (* padding candidate-columns))))
              (if (<= used available)
                  (setq result (cons candidate-columns candidate-rows))
                (setq rows (1+ rows)))))
          (or result (cons 1 n)))
      (while (and (> columns 1) (not done))
        (let* ((widths (ngit-column--layout-widths items columns row-major nil))
               (used (+ (apply #'+ widths) (* padding columns))))
          (if (<= used available)
              (setq done t)
            (setq columns (1- columns)))))
      (setq columns (min n columns))
      (cons columns (if (= columns 0) 0 (/ (+ n columns -1) columns))))))

(defun ngit-column--prefix-p (prefix text)
  "Return non-nil when TEXT starts with PREFIX."
  (and (>= (length text) (length prefix))
       (string= (substring text 0 (length prefix)) prefix)))

(defun ngit-column--expand-equals (args)
  "Expand column options written as --name=value into two arguments."
  (let (out)
    (dolist (arg args)
      (let ((eqpos (and (string-prefix-p "--" arg) (string-search "=" arg))))
        (if (and eqpos (member (substring arg 0 eqpos)
                               '("--command" "--width" "--padding"
                                 "--indent" "--nl" "--raw-mode")))
            (setq out (cons (substring arg (1+ eqpos))
                            (cons (substring arg 0 eqpos) out)))
          (push arg out))))
    (nreverse out)))

(defun ngit-column--option-overrides (args)
  "Collect column option values written as --name=value from ARGS."
  (delq nil
        (mapcar
         (lambda (arg)
           (let ((eqpos (and (string-prefix-p "--" arg) (string-search "=" arg))))
             (when eqpos
               (let ((name (substring arg 0 eqpos)))
                 (when (or (equal name "--mode") (equal name "--command")
                           (equal name "--width") (equal name "--padding")
                           (equal name "--indent") (equal name "--nl")
                           (equal name "--raw-mode"))
                   (cons name (substring arg (1+ eqpos))))))))
         args)))

(defun ngit-column--render (items mode width padding indent nl &optional dense raw)
  "Lay out ITEMS according to MODE and return the formatted string."
  (let* ((n (length items))
         (row-major (equal mode "row"))
         (layout (ngit-column--columns items width padding indent row-major dense raw))
         (columns (car layout))
         (rows (cdr layout))
         (widths (ngit-column--layout-widths items columns row-major dense rows))
         (out ""))
    (dotimes (row rows)
      (let ((line indent))
        (dotimes (col columns)
          (let* ((idx (if row-major (+ (* row columns) col) (+ row (* col rows))))
                 (text (and (< idx n) (nth idx items)))
                 (colwidth (nth col widths)))
            (when text
              (let ((next-index (if row-major
                                    (1+ idx)
                                  (+ row (* (1+ col) rows)))))
                (setq line (concat line (if (and (< col (1- columns)) (< next-index n))
                                          (concat (ngit-column--pad text colwidth)
                                                  (make-string padding ?\s))
                                        text)))))
          ))
        (setq out (concat out line nl))))
    out))

(defun ngit-column--mode-settings (spec)
  "Return (ENABLED STYLE DENSE) for comma-separated column mode SPEC."
  (let ((enabled nil) (style "column") (dense nil))
    (dolist (word (split-string (or spec "auto") "[, ]+" t))
      (cond
       ((equal word "always") (setq enabled t))
       ((member word '("auto" "never")) (setq enabled nil))
       ((equal word "column") (setq enabled t style "column"))
       ((equal word "row") (setq enabled t style "row"))
       ((equal word "plain") (setq enabled t style "plain"))
       ((equal word "dense") (setq enabled t dense t))
       ((equal word "nodense") (setq enabled t dense nil))
       (t (ngit--die-with 129 "error: unsupported option '%s'" word))))
    (list enabled style dense)))

(defun ngit-cmd-column (repo args &optional cli-overrides)
  "Implement Git's column formatter for ARGS and standard input."
  (setq cli-overrides (ngit-column--option-overrides args))
  (require 'ngit-cli-options)
  (setq args (ngit-cli-options--normalize-long-prefixes
              "column" args))
  (let ((mode "auto") (mode-specified nil)
        (width (let ((columns (getenv "COLUMNS")))
                 (if (and columns (string-match-p "\\`[0-9]+\\'" columns)
                          (> (string-to-number columns) 0))
                     (max 1 (1- (string-to-number columns))) 80)))
        (padding 1) (indent "") (nl "\n") (raw nil)
        (command nil) (i 0) (argc (length args)))
    (while (< i argc)
      (let* ((arg (nth i args))
             (eqpos (and (string-prefix-p "--" arg) (string-search "=" arg)))
             (name (if eqpos (substring arg 0 eqpos) arg)))
        (when (and (string-prefix-p "-" arg) (not (equal arg "--"))
                   (not (member name '("--mode" "--no-mode" "--width"
                                       "--indent" "--nl" "--padding"
                                       "--raw-mode" "--command"))))
          (ngit-native-write-stderr
           (format "error: unknown option `%s'\n" (substring arg 2)))
          (require 'ngit-cli-usage)
          (ngit-native-write-stderr (ngit-cli--usage-text "column"))
          (ngit--die-with 129 ""))
        (setq i (1+ i))
        (cond
         ((equal arg "-h") (ngit--option-help "column"))
         ((ngit-column--prefix-p "--width=" arg)
          (setq width (ngit-column--number "width" (substring arg 8))))
         ((ngit-column--prefix-p "--indent=" arg) (setq indent (substring arg 9)))
         ((ngit-column--prefix-p "--nl=" arg) (setq nl (substring arg 5)))
         ((ngit-column--prefix-p "--padding=" arg)
          (setq padding (ngit-column--number "padding" (substring arg 10))))
         ((ngit-column--prefix-p "--raw-mode=" arg)
          (setq raw (ngit-column--number "raw-mode" (substring arg 11))))
         ((ngit-column--prefix-p "--command=" arg) (setq command (substring arg 10)))
         ((equal name "--mode")
          (setq mode (if eqpos (substring arg (1+ eqpos)) "column") mode-specified t))
         ((equal name "--no-mode") (setq mode nil mode-specified t))
         ((equal arg "--width")
          (unless (< i argc)
            (ngit--die-with 129 "error: option `width' requires a value"))
          (setq width (ngit-column--number "width" (prog1 (nth i args) (setq i (1+ i))))))
         ((equal arg "--indent")
          (unless (< i argc)
            (ngit--die-with 129 "error: option `indent' requires a value"))
          (setq indent (prog1 (nth i args) (setq i (1+ i)))))
         ((equal arg "--nl")
          (unless (< i argc)
            (ngit--die-with 129 "error: option `nl' requires a value"))
          (setq nl (prog1 (nth i args) (setq i (1+ i)))))
         ((member name '("--command" "--width" "--padding"
                         "--indent" "--nl" "--raw-mode"))
          (let ((v (if eqpos (substring arg (1+ eqpos))
                     (if (< i argc)
                         (prog1 (nth i args) (setq i (1+ i)))
                       (ngit--die-with 129 "error: option `%s' requires a value"
                                       (substring name 2))))))
            (cond
             ((equal name "--command") (setq command v))
             ((equal name "--width") (setq width (ngit-column--number "width" v)))
             ((equal name "--padding") (setq padding (ngit-column--number "padding" v)))
             ((equal name "--indent") (setq indent v))
             ((equal name "--nl") (setq nl v))
             ((equal name "--raw-mode")
              (setq raw (ngit-column--number "raw-mode" v))))))
         ((equal arg "--") (setq i argc))
         ((string-prefix-p "-" arg)
          (ngit-native-write-stderr
           (format "error: unknown option `%s'\n"
                   (if (string-prefix-p "--" arg) (substring arg 2)
                     (substring arg 1))))
          (require 'ngit-cli-usage)
          (ngit-native-write-stderr (ngit-cli--usage-text "column"))
          (ngit--die-with 129 ""))
         (t
          (require 'ngit-cli-usage)
          (ngit-native-write-stderr (ngit-cli--usage-text "column"))
          (ngit--die-with 129 "")))))
    (dolist (item cli-overrides)
      (pcase (car item)
        ("--mode" (setq mode (cdr item) mode-specified t))
        ("--command" (setq command (cdr item)))
        ("--width" (setq width (ngit-column--number "width" (cdr item))))
        ("--padding" (setq padding (ngit-column--number "padding" (cdr item))))
        ("--indent" (setq indent (cdr item)))
        ("--nl" (setq nl (cdr item)))
        ("--raw-mode" (setq raw (ngit-column--number "raw-mode" (cdr item))))))
    (when raw
      (let ((layout (logand raw 15)))
        (if (/= (logand raw 16) 0)
            (cond ((= layout 0) (setq mode "always,column" mode-specified t))
                  ((= layout 1) (setq mode "always,row" mode-specified t))
                  (t (ngit--die-with 129 "error: invalid raw column layout mode %s" layout)))
          (setq mode "never" mode-specified t))))
    (when (< padding 0) (ngit--die "fatal: --padding must be non-negative"))
    (let* ((config (and command
                        (require 'ngit-config)
                        (mapconcat #'identity
                                   (delq nil (list (ngit-config-get repo "column.ui")
                                                   (ngit-config-get repo (concat "column." command))))
                                   ",")))
           (spec (concat (or config "")
                         (if mode-specified (concat (if config "," "") (or mode "never"))
                           (if config "" "auto"))))
           (settings (ngit-column--mode-settings spec))
           (input (ngit-native-read-stdin))
           (items (if (equal input "") nil
                    (let ((lines (split-string input "\n" nil)))
                      (if (string-suffix-p "\n" input) (butlast lines) lines))))
           (enabled (car settings)) (style (nth 1 settings)) (dense (nth 2 settings)))
      (cond
       ((null enabled) (ngit--emit input))
       ((equal style "plain")
        (ngit--emit (mapconcat (lambda (item) (concat indent item nl)) items "")))
       ((member style '("column" "row" "dense"))
        (ngit--emit (ngit-column--render items style width padding indent nl dense raw)))
       (t (ngit--emit input))))
    0))

(provide 'ngit-column)
;;; ngit-column.el ends here
