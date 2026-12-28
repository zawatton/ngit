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
  (concat text (make-string (max 0 (- width (string-width text))) ?\s)))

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

(defun ngit-column--render (items mode width padding indent nl)
  "Lay out ITEMS according to MODE and return the formatted string."
  (let* ((n (length items))
         (maxwidth (if items (apply #'max (mapcar #'string-width items)) 0))
         (columns (max 1 (min n (if (= width 0) 1
                                 (max 1 (/ (+ width padding)
                                           (max 1 (+ maxwidth padding))))))))
         (rows (if (= columns 0) 0 (/ (+ n columns -1) columns)))
         (dense (equal mode "dense"))
         (row-major (equal mode "row"))
         (out ""))
    (dotimes (row rows)
      (let ((line indent))
        (dotimes (col columns)
          (let* ((idx (if row-major (+ (* row columns) col) (+ row (* col rows))))
                 (text (and (< idx n) (nth idx items)))
                 (colwidth maxwidth))
            (when dense
              (setq colwidth 0)
              (dotimes (r rows)
                (let ((i (if row-major (+ (* r columns) col) (+ r (* col rows)))))
                  (when (< i n)
                    (setq colwidth (max colwidth (string-width (nth i items))))))))
            (when text
              (let ((next-index (if row-major
                                    (1+ idx)
                                  (+ row (* (1+ col) rows)))))
                (setq line (concat line (if (< next-index n)
                                          (concat (ngit-column--pad text colwidth)
                                                  (make-string padding ?\s))
                                        text)))))
          ))
        (setq out (concat out line nl))))
    out))

(defun ngit-cmd-column (_repo args &optional cli-overrides)
  "Implement Git's column formatter for ARGS and standard input."
  (setq cli-overrides (ngit-column--option-overrides args))
  (require 'ngit-cli-options)
  (setq args (ngit-cli-options--normalize-long-prefixes
              "column" (ngit-column--expand-equals args)))
  (let ((mode "auto") (width 80) (padding 1) (indent "") (nl "\n") (raw nil)
        (command nil) (i 0) (argc (length args)))
    (while (< i argc)
      (let* ((arg (nth i args))
             (eqpos (and (string-prefix-p "--" arg) (string-search "=" arg)))
             (name (if eqpos (substring arg 0 eqpos) arg)))
        (when (and (string-prefix-p "-" arg)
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
          (setq mode (if eqpos (substring arg (1+ eqpos)) "column")))
         ((equal name "--no-mode") (setq mode nil))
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
             ((equal name "--raw-mode") (setq raw (ngit-column--number "raw-mode" v)))))
         ((equal arg "--") (ngit--option-help "column"))
         ((string-prefix-p "-" arg)
          (ngit-native-write-stderr
           (format "error: unknown option `%s'\n"
                   (if (string-prefix-p "--" arg) (substring arg 2)
                     (substring arg 1))))
          (require 'ngit-cli-usage)
          (ngit-native-write-stderr (ngit-cli--usage-text "column"))
          (ngit--die-with 129 ""))
         (t (ngit--option-help "column")))))
    (dolist (item cli-overrides)
      (pcase (car item)
        ("--mode" (setq mode (cdr item)))
        ("--command" (setq command (cdr item)))
        ("--width" (setq width (ngit-column--number "width" (cdr item))))
        ("--padding" (setq padding (ngit-column--number "padding" (cdr item))))
        ("--indent" (setq indent (cdr item)))
        ("--nl" (setq nl (cdr item)))
        ("--raw-mode" (setq raw (ngit-column--number "raw-mode" (cdr item))))))
    (when (< padding 0) (ngit--die "fatal: --padding must be non-negative"))
    (when (and mode (not (member mode '("column" "row" "plain" "dense"
                                         "nodense" "always" "auto" "never"))))
      (ngit--die-with 129 "error: unsupported option '%s'" mode))
    (let* ((input (ngit-native-read-stdin))
           (items (if (equal input "") nil
                    (let ((lines (split-string input "\n" nil)))
                      (if (string-suffix-p "\n" input) (butlast lines) lines))))
           (enabled (member mode '("column" "row" "plain" "dense" "nodense" "always")))
           (style (cond ((equal mode "plain") "plain")
                        ((equal mode "row") "row")
                        ((equal mode "dense") "dense")
                        (t "column"))))
      (cond
       ((or (null enabled) (member mode '("auto" "never"))) (ngit--emit input))
       ((equal style "plain")
        (ngit--emit (mapconcat (lambda (item) (concat indent item nl)) items "")))
       ((member style '("column" "row" "dense"))
        (ngit--emit (ngit-column--render items style width padding indent nl)))
       (t (ngit--emit input))))
    0)))

(provide 'ngit-column)
;;; ngit-column.el ends here
