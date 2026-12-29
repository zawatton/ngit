;;; ngit-column.el --- column command -*- lexical-binding: t; -*-

;;; Commentary:

;; column lays the lines of its input out in columns.  The layout is one
;; number, as --raw-mode takes it: bits 0-3 hold the order (0 down the
;; columns, 1 along the rows, 15 one column), bits 4 and 5 whether to lay out
;; at all (16 yes, 32 only on a terminal), and bit 7 is for narrow columns.

;;; Code:

(require 'ngit-config)

(declare-function ngit--print-columns "ngit-branch" (lines options padding &optional indent width nl))
(declare-function ngit-cli-options--normalize-long-prefixes "ngit-cli-options" (command args))

(defconst ngit-column--words
  '(("always" 48 . 16) ("never" 48 . 0) ("auto" 48 . 32)
    ("plain" 15 . 15) ("column" 15 . 0) ("row" 15 . 1)
    ("dense" 128 . 128) ("nodense" 128 . 0))
  "The words of a mode as (WORD MASK . VALUE).")

(defun ngit-column--read-mode (mode text fail)
  "Change the number MODE as the words of TEXT say; call FAIL on a bad one."
  (let ((order nil) (enable nil))
    (dolist (word (split-string text "[ ,]+" t))
      (let ((entry (cdr (or (assoc word ngit-column--words) (funcall fail word)))))
        (setq mode (logior (logand mode (lognot (car entry))) (cdr entry)))
        (cond ((= (car entry) 48) (setq enable t))
              ((= (car entry) 15) (setq order t)))))
    ;; Asking for an order asks for columns too.
    (if (and order (not enable)) (logior (logand mode (lognot 48)) 16) mode)))

(defun ngit-column--configured (repo command)
  "The mode the settings of REPO give for COMMAND."
  (let ((mode 0))
    (dolist (name (list "ui" command))
      (let ((value (and name (ngit-config-get repo (concat "column." name)))))
        (when value
          (setq mode (ngit-column--read-mode
                      mode value
                      (lambda (word)
                        (ngit-native-write-stderr (concat "error: unsupported option '" word "'\n"))
                        (ngit--die "fatal: bad config variable 'column.%s'" name)))))))
    mode))

(defun ngit-column--items (text)
  "The lines of TEXT without their ends."
  (let ((lines (split-string text "\n")))
    (when (equal (car (last lines)) "") (setq lines (butlast lines)))
    (mapcar (lambda (line) (string-remove-suffix "\r" line)) lines)))

(defun ngit-cmd-column (repo args)
  "Show the lines of the standard input in columns as ARGS say.
REPO, which may be nil, holds the settings for --command."
  (require 'ngit-cli-options)
  (let* ((command (and args (string-prefix-p "--command=" (car args)) (substring (car args) 10)))
         (mode (if command (ngit-column--configured repo command) 0))
         (width 0) (padding 1) (indent "") (nl "\n") (given nil))
    (setq args (ngit-cli-options--normalize-long-prefixes "column" args))
    (while args
      (let* ((arg (pop args)) (equal (and (string-prefix-p "--" arg) (string-search "=" arg)))
             (name (if equal (substring arg 0 equal) arg))
             (attached (and equal (substring arg (1+ equal))))
             (value (lambda () (or attached (pop args)
                                   (ngit--die-with 129 "error: option `%s' requires a value" (substring name 2)))))
             (number (lambda ()
                       (let ((text (funcall value)))
                         (unless (string-match-p "\\`[-+]?[0-9]+\\'" text)
                           (ngit--die-with 129 "error: option `%s' expects a numerical value" (substring name 2)))
                         (string-to-number text)))))
        (cond
         ((equal arg "-h") (ngit--option-help "column"))
         ((equal name "--command") (setq given (funcall value)))
         ((equal name "--no-command") (setq given nil))
         ((equal name "--mode")
          (setq mode (logior (logand mode (lognot 48)) 16))
          (when attached
            (setq mode (ngit-column--read-mode
                        mode attached
                        (lambda (word) (ngit--die-with 129 "error: unsupported option '%s'" word))))))
         ((equal arg "--no-mode") (setq mode (logand mode (lognot 48))))
         ((equal name "--raw-mode") (setq mode (funcall number)))
         ((equal name "--width") (setq width (funcall number)))
         ((equal name "--padding") (setq padding (funcall number)))
         ((equal name "--indent") (setq indent (funcall value)))
         ((equal name "--nl") (setq nl (funcall value)))
         ((member arg '("--no-raw-mode" "--no-width" "--no-padding" "--no-indent" "--no-nl"))
          (pcase arg
            ("--no-raw-mode" (setq mode 0)) ("--no-width" (setq width 0)) ("--no-padding" (setq padding 0))
            ("--no-indent" (setq indent "")) ("--no-nl" (setq nl "\n"))))
         ((and (equal arg "--") (null args)))
         ((and (string-prefix-p "-" arg) (not (member arg '("-" "--"))))
          (ngit--option-error "column" arg "error: unknown option `%s'"
                              (string-remove-prefix "-" (string-remove-prefix "-" arg))))
         (t (require 'ngit-cli-usage)
            (ngit-native-write-stderr (ngit-cli--usage-text "column"))
            (ngit--die-with 129 "")))))
    (when (< padding 0) (ngit--die "fatal: --padding must be non-negative"))
    (when (and given (not (equal given command)))
      (ngit--die "fatal: --command must be the first argument"))
    (let ((items (ngit-column--items (ngit-native-read-stdin))) (order (logand mode 15)))
      (cond
       ((null items))
       ((memq (logand mode 48) '(0 48)) (dolist (item items) (ngit--emit item "\n")))
       ((and (= (logand mode 48) 32) (not (ngit--config-pager-tty-p 1)))
        (dolist (item items) (ngit--emit item "\n")))
       ((= order 15) (dolist (item items) (ngit--emit indent item nl)))
       ((> order 1) (ngit--die-with 129 "error: invalid raw column layout mode %d" order))
       (t (require 'ngit-branch)
          (ngit--print-columns items (list (= order 1) (/= (logand mode 128) 0)) padding indent
                               (and (/= width 0) width) nl))))
    0))

(provide 'ngit-column)
;;; ngit-column.el ends here
