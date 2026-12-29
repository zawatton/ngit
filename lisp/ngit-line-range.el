;;; ngit-line-range.el --- the argument of -L in log and blame -*- lexical-binding: t; -*-

;;; Commentary:

;; START,END where each end is a number, a /regex/ or, for END, an offset
;; like +5 or -5; or :FUNCTION for the part of a file that begins with a
;; matching function line.

;;; Code:

(require 'ngit-diff)
(require 'ngit-xdiff)

(declare-function ngit--grep-re "ngit-log" (pattern kind))

(defun ngit-line-range--regex-end (spec at)
  "The place of the slash that ends the regex of SPEC starting after AT, or nil."
  (let ((i (1+ at)) (size (length spec)))
    (while (and (< i size) (/= (aref spec i) ?/))
      (setq i (+ i (if (= (aref spec i) ?\\) 2 1))))
    (and (< i size) i)))

(defun ngit-line-range--regex (pattern from)
  "The Emacs regexp for PATTERN, whose search starts at line FROM."
  (let ((re (ngit--grep-re pattern 'basic)))
    (condition-case err (string-match-p re "")
      (invalid-regexp
       (ngit--die "fatal: -L parameter '%s' starting at line %d: %s" pattern from
                  (if (string-prefix-p "Unmatched [" (cadr err)) "Unmatched [, [^, [:, [., or [="
                    (cadr err)))))
    re))

(defun ngit-line-range--search (pattern lines from)
  "The number of the first line of LINES from number FROM that matches PATTERN."
  (let* ((case-fold-search nil) (re (ngit-line-range--regex pattern from)) (i (1- from)) (n (length lines)) (found nil))
    (while (and (< i n) (not found))
      (when (string-match-p re (string-remove-suffix "\n" (aref lines i))) (setq found (1+ i)))
      (setq i (1+ i)))
    (cond (found)
          ;; The end of the text is an empty line for a regex.
          ((string-match-p re "") (1+ n))
          (t (ngit--die "fatal: -L parameter '%s' starting at line %d: No match" pattern from)))))

(defun ngit-line-range--place (spec at lines begin)
  "Read one end of a range in SPEC from AT; return (VALUE . NEXT).
BEGIN is the line after the start, for the end of a range, or the negated
line where the search for a start begins.  VALUE is nil when there is none.
Without LINES the value does not matter."
  (let ((size (length spec)))
    (cond
     ((and (> begin 0) (string-match "\\`[-+][0-9]+" (substring spec at)))
      (let* ((next (+ at (match-end 0))) (count (string-to-number (substring spec (1+ at) next))))
        (when (and lines (= count 0)) (ngit--die "fatal: -L invalid empty range"))
        (cons (if (= (aref spec at) ?-) (max 1 (- begin count)) (+ begin count -2)) next)))
     ((string-match "\\`[ \t]*[-+]?[0-9]+" (substring spec at))
      (let* ((next (+ at (match-end 0))) (value (string-to-number (string-trim-left (substring spec at next)))))
        (when (and lines (<= value 0)) (ngit--die "fatal: -L invalid line number: %d" value))
        (cons value next)))
     (t
      (let* ((from (cond ((> begin 0) begin)
                         ((and (< at size) (= (aref spec at) ?^)) (setq at (1+ at)) 1)
                         (t (- begin))))
             (end (and (< at size) (= (aref spec at) ?/) (ngit-line-range--regex-end spec at))))
        (if (not end) (cons nil at)
          (cons (and lines (ngit-line-range--search (substring spec (1+ at) end) lines from))
                (1+ end))))))))

(defun ngit-line-range--function-p (spec)
  "Whether SPEC starts with :FUNCTION or ^:FUNCTION."
  (string-match-p "\\`\\^?:" spec))

(defun ngit-line-range--function-end (spec)
  "Where the function name of SPEC ends, or nil without a name."
  (let* ((start (1+ (string-search ":" spec))) (i start) (size (length spec)))
    (while (and (< i size) (/= (aref spec i) ?:))
      (setq i (+ i (if (and (= (aref spec i) ?\\) (< (1+ i) size)) 2 1))))
    (and (> i start) (min i size))))

(defun ngit-line-range-split (spec)
  "Split SPEC, RANGE:FILE, into (RANGE . FILE); nil when it is not one."
  (let ((end (if (ngit-line-range--function-p spec) (ngit-line-range--function-end spec)
               (let ((next (cdr (ngit-line-range--place spec 0 nil -1))))
                 (if (and (< next (length spec)) (= (aref spec next) ?,))
                     (cdr (ngit-line-range--place spec (1+ next) nil 1))
                   next)))))
    (and end (< (1+ end) (length spec)) (= (aref spec end) ?:)
         (cons (substring spec 0 end) (substring spec (1+ end))))))

(defun ngit-line-range--function (repo spec path lines from)
  "The range of the function that SPEC names in LINES of PATH from line FROM."
  (let* ((case-fold-search nil) (end (ngit-line-range--function-end spec))
         (colon (string-search ":" spec)) (name (and end (substring spec (1+ colon) end)))
         (attr (ngit--diff-attr repo path)) (n (length lines))
         (matcher (progn (when (ngit--userdiff-needed-p repo attr)
                           (require 'ngit-userdiff)
                           (ngit-userdiff-find-func repo attr attr))))
         (heading (lambda (line)
                    (if matcher (stringp (funcall matcher line))
                      (string-match-p "\\`[A-Za-z_$]" line))))
         re begin i)
    (unless (and end (= end (length spec))) (ngit--die "fatal: malformed -L argument '%s'" spec))
    (when (> colon 0) (setq from 1))
    (setq re (ngit-line-range--regex name from) i (1- from))
    (while (and (< i n) (not begin))
      (when (and (string-match-p re (string-remove-suffix "\n" (aref lines i)))
                 (funcall heading (aref lines i)))
        (setq begin i))
      (setq i (1+ i)))
    (unless begin
      (ngit--die "fatal: -L parameter '%s' starting at line %d: no match" name from))
    (while (and (< i n) (not (funcall heading (aref lines i)))) (setq i (1+ i)))
    (cons begin i)))

(defun ngit-line-range-parse (repo spec path lines anchor &optional name)
  "The range (START . END) of SPEC in the vector LINES of PATH.
START counts from zero and END is the line after the range.  A search begins
at line ANCHOR.  NAME is the file name for messages."
  (let* ((n (length lines)) (anchor (min (max anchor 1) (1+ n))) begin end)
    (if (ngit-line-range--function-p spec)
        (let ((range (ngit-line-range--function repo spec path lines anchor)))
          (setq begin (1+ (car range)) end (cdr range)))
      (let* ((first (ngit-line-range--place spec 0 lines (- anchor))) (next (cdr first)))
        (setq begin (or (car first) 0) end 0)
        (when (and (< next (length spec)) (= (aref spec next) ?,))
          (let ((second (ngit-line-range--place spec (1+ next) lines (1+ begin))))
            (setq end (or (car second) 0) next (cdr second))))
        (when (< next (length spec)) (ngit--die "fatal: malformed -L argument '%s'" spec))
        (when (and (> begin 0) (> end 0) (< end begin))
          (setq begin (prog1 end (setq end begin))))))
    (when (or (and (= n 0) (or (/= begin 0) (/= end 0))) (< n begin))
      (ngit--die "fatal: file %s has only %d line%s" (or name path) n (if (= n 1) "" "s")))
    (cons (1- (max begin 1)) (if (or (< end 1) (< n end)) n end))))

(provide 'ngit-line-range)
;;; ngit-line-range.el ends here
