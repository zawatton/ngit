;;; ngit-range-diff.el --- range-diff command -*- lexical-binding: t; -*-

;;; Commentary:

;; Every commit of the two ranges becomes a text: its author, its message
;; and its patch without line numbers.  Equal texts belong together; the
;; other commits are paired so that the sum of the sizes of the differences
;; is the smallest one, where leaving a commit alone has a price too.  The
;; difference of a pair is an ordinary diff of its two texts.

;;; Code:

(require 'cl-lib)
(require 'ngit-diff)
(require 'ngit-log)

(defvar ngit-xdiff-find-func)
(defvar ngit--out)

(cl-defstruct (ngit-range-diff--commit (:constructor ngit-range-diff--commit-new)
                                       (:conc-name ngit-range-diff--c-))
  hex subject
  text                                  ; message and patch
  diff                                  ; what is compared to find its partner
  (size 0)                              ; lines of the patch part
  (match nil) (shown nil))

(defconst ngit-range-diff--impossible 65536
  "Cost of a pair that must not be made.")

;;;; Usage

(defun ngit-range-diff--usage (&optional stdout message)
  "Print range-diff usage and stop with status 129."
  (require 'ngit-cli-usage)
  (if stdout
      (princ (ngit-cli--usage-text "range-diff"))
    (ngit-native-write-stderr
     (concat (if message (concat "fatal: " message "\n\n") "")
             (ngit-cli--usage-text "range-diff"))))
  (ngit--die-with 129 ""))

;;;; Texts of the commits

(defun ngit-range-diff--capture (function)
  "Call FUNCTION and return the text it emits."
  (let ((ngit--out nil)
        ;; The marks of one walk must not reach the next.
        (ngit--commit-table (make-hash-table :test 'equal)))
    (funcall function)
    (apply #'concat (nreverse ngit--out))))

(defun ngit-range-diff--file-line (lines)
  "The heading for the file whose \"diff --git\" part starts LINES.
Return (HEADING FILE REST); REST starts at its first hunk or the next file."
  (let* ((first (pop lines)) (kind nil) (old nil) (new nil) (from nil) (to nil) (name nil) line
         (path (lambda (text) (if (string-prefix-p "\"" text) (ngit-range-diff--unquote text)
                                (string-remove-suffix "\t" text)))))
    ;; "NAME NAME", as nothing is put before the names.
    (let ((names (substring first 11)))
      (setq name (if (string-prefix-p "\"" names)
                     (funcall path (substring names 0 (/ (length names) 2)))
                   (substring names 0 (/ (length names) 2)))))
    (while (and lines
                (progn (setq line (car lines)) t)
                (string-match "\\`\\(old mode\\|new mode\\|new file mode\\|deleted file mode\\|similarity index\\|dissimilarity index\\|index\\|rename from\\|rename to\\|copy from\\|copy to\\|---\\|\\+\\+\\+\\) \\(.*\\)\\'" line))
      (let ((key (match-string 1 line)) (value (match-string 2 line)))
        (pcase key
          ("old mode" (setq old value))
          ("new mode" (setq new value))
          ("new file mode" (setq kind 'new))
          ("deleted file mode" (setq kind 'deleted))
          ("rename from" (setq from (funcall path value)))
          ("rename to" (setq to (funcall path value)))
          ("copy to" (setq name (funcall path value)))))
      (pop lines))
    (when to (setq name to))
    (list (concat " ## "
                  (cond ((eq kind 'new) (concat name " (new)"))
                        ((eq kind 'deleted) (concat name " (deleted)"))
                        (from (concat from " => " to))
                        (t name))
                  (if (and old new) (format " (mode change %s => %s)" old new) "")
                  " ##")
          name lines)))

(defun ngit-range-diff--unquote (text)
  "The name in the C quoted TEXT."
  (require 'ngit-patch)
  (ngit-patch--unquote text))

(declare-function ngit-patch--unquote "ngit-patch" (text))

(defun ngit-range-diff--one (lines)
  "Make the commit whose log output is LINES."
  (let ((commit (ngit-range-diff--commit-new :hex (substring (car lines) 7 (+ 7 (* 2 ngit-hash-raw)))))
        (out nil) (head nil) (header t) (file nil) (size 0) line)
    (setq lines (cdr lines))
    (while lines
      (setq line (car lines))
      (cond
       ((string-prefix-p "diff --git" line)
        (setq header nil)
        (push "\n" out)
        (unless head (setq head out out nil))
        (let ((one (ngit-range-diff--file-line lines)))
          (push (concat (car one) "\n") out)
          (setq file (nth 1 one) lines (cons nil (nth 2 one)) size (1+ size))))
       (header
        (cond ((string-prefix-p "Author: " line)
               (push (concat " ## Metadata ##\n" line "\n\n ## Commit message ##\n") out))
              ((and (string-prefix-p "Notes" line) (string-suffix-p ":" line))
               (push (concat "\n\n ## " (substring line 0 -1) " ##\n") out))
              ((string-prefix-p "    " line)
               (push (concat (string-trim-right line "[ \t\r\n\v\f]+") "\n") out))))
       ((string-prefix-p "@@ " line)
        (let ((end (string-search "@@" line 3)))
          (push (concat "@@" (if (and file end (> (length line) (+ end 2))) (concat " " file ":") "")
                        (if end (substring line (+ end 2)) "") "\n")
                out))
        (setq size (1+ size)))
       ((string-empty-p line))
       ;; The mark of a file without a last line end counts as context.
       (t (push (concat (if (eq (aref line 0) ?\\) " " "") line "\n") out)
          (setq size (1+ size))))
      (setq lines (cdr lines)))
    (let ((part (apply #'concat (nreverse out))) (start (and head (apply #'concat (nreverse head)))))
      ;; A commit that changes nothing is compared by its message.
      (setf (ngit-range-diff--c-diff commit) part
            (ngit-range-diff--c-size commit) size
            (ngit-range-diff--c-text commit) (concat start part)))
    commit))

(defun ngit-range-diff--commits (repo range log-args rest)
  "The commits of RANGE as a vector; LOG-ARGS and REST go to log."
  (let* ((text (condition-case stop
                   (ngit-range-diff--capture
                    (lambda ()
                      (ngit-cmd-log
                       repo (append '("--no-color" "-p" "--no-merges" "--reverse" "--date-order"
                                      "--decorate=no" "--no-prefix" "--submodule=short"
                                      "--no-abbrev-commit" "--pretty=medium")
                                    (or log-args '("--notes")) (list range) rest))))
                 (ngit-fatal
                  (ngit-native-write-stderr
                   (concat (string-remove-suffix "\n" (nth 1 stop))
                           (format "\nerror: could not parse log for '%s'\n" range)))
                  (ngit--die-with 255 ""))))
         (lines (split-string text "\n")) (current nil) (commits nil)
         (finish (lambda ()
                   (when current
                     (push (ngit-range-diff--one (nreverse current)) commits)))))
    ;; Lines of a message and of a patch never start at the margin with
    ;; this word.
    (dolist (line lines)
      (when (string-prefix-p "commit " line)
        (funcall finish)
        (setq current nil))
      (push line current))
    (when text (unless (string-empty-p text) (funcall finish)))
    (dolist (commit commits)
      (setf (ngit-range-diff--c-subject commit)
            (let* ((data (cdr (ngit-rev-read repo (ngit-range-diff--c-hex commit))))
                   (end (string-search "\n\n" data)))
              (if end (ngit--subject (substring data (+ end 2))) ""))))
    (vconcat (nreverse commits))))

;;;; Pairs

(defun ngit-range-diff--assign (n cost)
  "Give each of N columns a row of its own with the least sum of costs.
COST is a vector with the cost of column J and row I at J + N * I.  Return
the vector of the rows.  This is the shortest augmenting path algorithm of
Jonker and Volgenant (Computing 38, 1987); as equal sums are common, its
order of steps decides which answer comes out.  Like git this ends a path
at the column looked at last (SEEN), not always at the free one it found."
  (let ((row-of (make-vector n -1)) (column-of (make-vector n -1))
        (v (make-vector n 0)) (free nil))
    (cl-flet ((cost (j i) (aref cost (+ j (* n i)))))
      ;; Column reduction.
      (cl-loop for j downfrom (1- n) to 0 do
               (let ((best 0))
                 (cl-loop for i from 1 below n do
                          (when (> (cost j best) (cost j i)) (setq best i)))
                 (aset v j (cost j best))
                 (let ((have (aref column-of best)))
                   (cond ((= have -1)
                          (aset column-of best j)
                          (aset row-of j best))
                         ;; Below -1: assigned, but wanted by more columns.
                         ((>= have 0) (aset column-of best (- -2 have)))))))
      ;; Reduction transfer.
      (dotimes (i n)
        (let ((mine (aref column-of i)))
          (cond ((= mine -1) (push i free))
                ((< mine -1) (aset column-of i (- -2 mine)))
                (t (let ((least nil))
                     (dotimes (j n)
                       (unless (= j mine)
                         (let ((c (- (cost j i) (aref v j))))
                           (when (or (null least) (< c least)) (setq least c)))))
                     (aset v mine (- (aref v mine) least)))))))
      (setq free (nreverse free))
      ;; Augmenting row reduction, twice.
      (dotimes (_ 2)
        (let ((queue free) (left nil))
          (while (and free queue)
            (let* ((i (pop queue)) (j1 0) (j2 -1) (u1 (- (cost 0 i) (aref v 0))) (u2 nil))
              (cl-loop for j from 1 below n do
                       (let ((c (- (cost j i) (aref v j))))
                         (when (or (null u2) (> u2 c))
                           (if (< u1 c) (setq u2 c j2 j)
                             (setq u2 u1 u1 c j2 j1 j1 j)))))
              (when (< j2 0) (setq j2 j1 u2 u1))
              (let ((other (aref row-of j1)))
                (cond ((< u1 u2) (aset v j1 (- (aref v j1) (- u2 u1))))
                      ((>= other 0) (setq j1 j2 other (aref row-of j1))))
                (when (>= other 0)
                  (if (< u1 u2) (push other queue) (push other left)))
                (aset column-of i j1)
                (aset row-of j1 i))))
          (setq free (nreverse left))))
      ;; Augmentation.
      (dolist (start free)
        (let ((d (make-vector n 0)) (from (make-vector n start)) (col (make-vector n 0))
              (low 0) (up 0) (last 0) (least 0) (end nil) (seen -1))
          (dotimes (j n)
            (aset d j (- (cost j start) (aref v j)))
            (aset col j j))
          (while (not end)
            (when (= low up)
              (setq last low least (aref d (aref col up)) up (1+ up))
              (cl-loop for k from up below n do
                       (let* ((j (aref col k)) (c (aref d j)))
                         (setq seen j)
                         (when (<= c least)
                           (when (< c least) (setq up low least c))
                           (aset col k (aref col up))
                           (aset col up j)
                           (setq up (1+ up)))))
              (cl-loop for k from low below up until end do
                       (when (= (aref row-of (aref col k)) -1)
                         (setq end (if (< seen 0) (aref col k) seen)))))
            (unless end
              (let* ((j1 (aref col low)) (i (aref row-of j1))
                     (u (- (cost j1 i) (aref v j1) least)) (k up))
                (setq low (1+ low))
                (while (and (< k n) (not end))
                  (let* ((j (aref col k)) (c (- (cost j i) (aref v j) u)))
                    (setq seen j)
                    (when (< c (aref d j))
                      (aset d j c)
                      (aset from j i)
                      (when (= c least)
                        (if (= (aref row-of j) -1) (setq end j)
                          (aset col k (aref col up))
                          (aset col up j)
                          (setq up (1+ up))))))
                  (setq k (1+ k))))))
          (dotimes (k last)
            (let ((j (aref col k))) (aset v j (+ (aref v j) (- (aref d j) least)))))
          (let ((j end) (i nil))
            (while (not (eql i start))
              (setq i (aref from j))
              (aset row-of j i)
              (setq j (prog1 (aref column-of i) (aset column-of i j))))))))
    row-of))

(defun ngit-range-diff--distance (old new)
  "The number of lines of the diff between the texts OLD and NEW."
  (let ((ngit-xdiff-find-func (lambda (_line) nil)))
    (let ((text (ngit-xdiff-unified old new 3 t)) (count 0) (at 0))
      (while (setq at (ngit--byte-pos text ?\n at)) (setq count (1+ count) at (1+ at)))
      count)))

(defun ngit-range-diff--pair (old new factor)
  "Set the matches between the commits OLD and NEW.
A commit without partner costs FACTOR percent of the lines of its patch."
  (let* ((olds (length old)) (news (length new)) (n (+ olds news)) (table (make-hash-table :test 'equal)))
    (cl-loop for i downfrom (1- olds) to 0 do
             (push i (gethash (ngit-range-diff--c-diff (aref old i)) table)))
    (dotimes (j news)
      (let* ((diff (ngit-range-diff--c-diff (aref new j))) (all (gethash diff table)))
        (when all
          (setf (ngit-range-diff--c-match (aref new j)) (car all)
                (ngit-range-diff--c-match (aref old (car all))) j)
          (puthash diff (cdr all) table))))
    (when (> n 1)
      (let ((cost (make-vector (* n n) 0))
            (alone (lambda (commit)
                     (if (ngit-range-diff--c-match commit) ngit-range-diff--impossible
                       (/ (* (ngit-range-diff--c-size commit) factor) 100)))))
        (dotimes (i olds)
          (let ((one (aref old i)))
            (dotimes (j news)
              (let ((other (aref new j)))
                (aset cost (+ i (* n j))
                      (cond ((eql (ngit-range-diff--c-match one) j) 0)
                            ((or (ngit-range-diff--c-match one) (ngit-range-diff--c-match other))
                             ngit-range-diff--impossible)
                            (t (ngit-range-diff--distance (ngit-range-diff--c-diff one)
                                                          (ngit-range-diff--c-diff other)))))))
            (let ((price (funcall alone one)))
              (cl-loop for j from news below n do (aset cost (+ i (* n j)) price)))))
        (dotimes (j news)
          (let ((price (funcall alone (aref new j))))
            (cl-loop for i from olds below n do (aset cost (+ i (* n j)) price))))
        (let ((rows (ngit-range-diff--assign n cost)))
          (dotimes (i olds)
            (let ((j (aref rows i)))
              (when (< -1 j news)
                (setf (ngit-range-diff--c-match (aref old i)) j
                      (ngit-range-diff--c-match (aref new j)) i)))))))))

;;;; Output

(defun ngit-range-diff--find-func (line)
  "The heading that LINE of a commit text gives to the hunks after it."
  (let ((line (string-remove-suffix "\n" line)))
    (cond ((and (string-prefix-p " ## " line) (string-suffix-p " ##" line) (>= (length line) 7))
           (ngit-range-diff--cut (substring line 4 -3)))
          ((string-match "\\`[^\n]?@@ \\(.*\\)\\'" line)
           (ngit-range-diff--cut (match-string 1 line))))))

(defun ngit-range-diff--cut (text)
  "TEXT as a hunk heading: at most 80 bytes, no white space at its end."
  (string-trim-right (if (> (length text) 80) (substring text 0 80) text) "[ \t\r\n\v\f]+"))

(defun ngit-range-diff--dual (text)
  "Color the diff TEXT by its outer signs and, more softly, by its inner ones."
  (let ((reset "\e[m") (reverse "\e[7m") (out nil) (left nil)
        (bold (lambda (slot default) (or (ngit-diff-slot slot) default))))
    (dolist (line (split-string (string-remove-suffix "\n" text) "\n"))
      (let* ((kind (if (string-empty-p line) ?\s (aref line 0)))
             (rest (if (string-empty-p line) "" (substring line 1)))
             (inner (if (string-empty-p rest) 0 (aref rest 0))))
        (push
         (cond
          ((and (= kind ?@) (= (or (car left) 0) 0) (= (or (cdr left) 0) 0)
                (string-match "\\`@@ -[0-9]+\\(?:,\\([0-9]+\\)\\)? \\+[0-9]+\\(?:,\\([0-9]+\\)\\)? @@\\(?: \\(.*\\)\\)?\\'" line))
           (let ((old (match-string 1 line)) (new (match-string 2 line)) (func (match-string 3 line)))
             (setq left (cons (string-to-number (or old "1")) (string-to-number (or new "1"))))
             (concat reverse (ngit-diff-slot 'frag) "@@" reset
                     (if func (concat (ngit-diff-slot 'context) " " reset (ngit-diff-slot 'func) func reset) "")
                     "\n")))
          (t
           (unless (memq kind '(?+ ?\\)) (setcar left (1- (car left))))
           (unless (memq kind '(?- ?\\)) (setcdr left (1- (cdr left))))
           (let ((sign (ngit-diff-slot (pcase kind (?+ 'new) (?- 'old) (_ 'context))))
                 (set (pcase (cons kind inner)
                        (`(,_ . ?@) (ngit-diff-slot 'frag))
                        (`(?+ . ?+) (funcall bold 'newbold "\e[1;32m"))
                        (`(?+ . ?-) (funcall bold 'oldbold "\e[1;31m"))
                        (`(?+ . ,_) (funcall bold 'contextbold "\e[1m"))
                        (`(?- . ?+) (funcall bold 'newdimmed "\e[2;32m"))
                        (`(?- . ?-) (funcall bold 'olddimmed "\e[2;31m"))
                        (`(?- . ,_) (funcall bold 'contextdimmed "\e[2m"))
                        (`(,_ . ?+) (ngit-diff-slot 'new))
                        (`(,_ . ?-) (ngit-diff-slot 'old))
                        (_ (ngit-diff-slot 'context)))))
             (if (memq kind '(?+ ?-))
                 (concat reverse sign (char-to-string kind)
                         (if (string-empty-p rest) "" (concat reset set rest)) reset "\n")
               (concat set line reset "\n")))))
         out)))
    (apply #'concat (nreverse out))))

(defun ngit-range-diff--without-counts (text &optional dual)
  "The diff TEXT without its file header and the line numbers of its hunks.
DUAL shows colored hunk headers in reverse."
  (let ((out nil) (header nil) (old 0) (new 0))
    (dolist (line (and (not (string-empty-p text))
                       (split-string (string-remove-suffix "\n" text) "\n")))
      (let ((bare (replace-regexp-in-string "\e\\[[0-9;]*m" "" line)))
        (cond
         ((and (<= old 0) (<= new 0) (string-prefix-p "diff --git " bare)) (setq header t))
         ((and (<= old 0) (<= new 0)
               (string-match "\\`@@ -[0-9]+\\(?:,\\([0-9]+\\)\\)? \\+[0-9]+\\(?:,\\([0-9]+\\)\\)? @@" bare))
          (setq header nil
                old (string-to-number (or (match-string 1 bare) "1"))
                new (string-to-number (or (match-string 2 bare) "1")))
          (setq line (replace-regexp-in-string "@@ -[0-9,]+ \\+[0-9,]+ @@" "@@" line t t))
          (push (if (and dual (string-prefix-p "\e" line)) (concat "\e[7m" line) line) out))
         (header)
         (t (let ((c (if (string-empty-p bare) ?\s (aref bare 0))))
              (when (memq c '(?\s ?-)) (setq old (1- old)))
              (when (memq c '(?\s ?+)) (setq new (1- new))))
            (push line out)))))
    (nreverse out)))

(defun ngit-range-diff--indent (text)
  "TEXT with four blanks before each line."
  (if (string-empty-p text) ""
    (mapconcat (lambda (line) (concat "    " line "\n"))
               (split-string (string-remove-suffix "\n" text) "\n") "")))

(defun ngit-range-diff--general (repo old new args &optional dual)
  "Compare the texts OLD and NEW by diff with the options ARGS, see DUAL below.
diff knows the texts as the files \"a\" and \"b\"."
  (require 'ngit-diff-no-index)
  (let* ((folder (make-temp-file "ngit-range-diff-" t)) (default-directory (file-name-as-directory folder))
         (ngit--invocation-directory default-directory)
         (a (expand-file-name "a" folder)) (b (expand-file-name "b" folder)))
    (unwind-protect
        (progn
          (ngit-write-file a old)
          (ngit-write-file b new)
          (cl-letf (((symbol-function 'ngit--pair-find-func) (lambda (_repo) #'ngit-range-diff--find-func)))
            (mapconcat (lambda (line) (concat line "\n"))
                       (ngit-range-diff--without-counts
                        (ngit-range-diff--capture
                         (lambda ()
                           (ngit-cmd-diff repo (append '("--no-index") args '("a" "b")))))
                        dual)
                       "")))
      (delete-file a)
      (delete-file b)
      (delete-directory folder))))

(defun ngit-range-diff--difference (repo old new state)
  "The indented difference between the commits OLD and NEW under STATE."
  (let ((old (ngit-range-diff--c-text old)) (new (ngit-range-diff--c-text new))
        (color (plist-get state :color)) (dual (plist-get state :dual))
        (context (plist-get state :context)) (args (plist-get state :args))
        (default (car (ngit-diff-context-defaults repo))))
    (cond
     ((string= old new) "")
     ((and (plist-get state :format) (null args)) "")
     ((and (null args) (or dual (not color)))
      (let ((text (let ((ngit-xdiff-find-func #'ngit-range-diff--find-func))
                    (ngit-xdiff-unified old new (or context default)))))
        (ngit-range-diff--indent
         (if color (ngit-range-diff--dual text)
           (mapconcat (lambda (line) (concat line "\n")) (ngit-range-diff--without-counts text) "")))))
     ;; diff puts nothing before the lines of this format that hold changes.
     ((member "--word-diff=porcelain" args)
      (mapconcat (lambda (line)
                   (concat (if (string-match-p "\\`\\(?:~\\'\\|[-+]\\)" line) "" "    ") line "\n"))
                 (split-string (string-remove-suffix "\n" (ngit-range-diff--general
                                                           repo old new (append args '("--no-color"))))
                               "\n")
                 ""))
     (t (ngit-range-diff--indent
         (ngit-range-diff--general
          repo old new (append args (and (or context (not (plist-get state :format)))
                                      (list (format "-U%d" (or context default))))
                          (list (if color "--color" "--no-color")))
          (and color dual)))))))

(defun ngit-range-diff--heading (repo old i new j width state)
  "The line for the commits OLD, number I, and NEW, number J; one may be nil."
  (let* ((abbrev (plist-get state :abbrev)) (color (plist-get state :color))
         (slot (lambda (name) (if color (ngit-diff-slot name) ""))) (reset (if color "\e[m" ""))
         (short (lambda (commit) (ngit-abbrev repo (ngit-range-diff--c-hex commit) abbrev)))
         (dashes (make-string (length (funcall short (or old new))) ?-))
         (pad (lambda (text) (concat (make-string (max 0 (- width (length text))) ?\s) text)))
         (status (cond ((null new) "<") ((null old) ">")
                       ((string= (ngit-range-diff--c-text old) (ngit-range-diff--c-text new)) "=")
                       (t "!")))
         (changed (string= status "!")))
    (concat (funcall slot (pcase status ("<" 'old) (">" 'new) ("!" 'old) (_ 'commit)))
            (if old (concat (funcall pad (number-to-string (1+ i))) ":  " (funcall short old) " ")
              (concat (funcall pad "-") ":  " dashes " "))
            (if changed (concat reset (funcall slot 'commit)) "")
            status
            (if changed (concat reset (funcall slot 'new)) "")
            (if new (concat " " (funcall pad (number-to-string (1+ j))) ":  " (funcall short new))
              (concat " " (funcall pad "-") ":  " dashes))
            (if changed (concat reset (funcall slot 'commit)) "")
            " " (ngit-range-diff--c-subject (or old new)) reset "\n")))

(defun ngit-range-diff--emit (repo old new state)
  "Emit the comparison of the commits OLD and NEW in the order of NEW.
An old commit without partner comes as soon as those before it are out."
  (let* ((olds (length old)) (news (length new)) (i 0) (j 0)
         (width (length (number-to-string (max olds news 1)))))
    (while (or (< i olds) (< j news))
      (while (and (< i olds) (ngit-range-diff--c-shown (aref old i))) (setq i (1+ i)))
      (if (and (< i olds) (null (ngit-range-diff--c-match (aref old i))))
          (progn
            (unless (plist-get state :right-only)
              (ngit--emit (ngit-range-diff--heading repo (aref old i) i nil nil width state)))
            (setq i (1+ i)))
        (while (and (< j news) (null (ngit-range-diff--c-match (aref new j))))
          (unless (plist-get state :left-only)
            (ngit--emit (ngit-range-diff--heading repo nil nil (aref new j) j width state)))
          (setq j (1+ j)))
        (when (< j news)
          (let* ((k (ngit-range-diff--c-match (aref new j))) (one (aref old k)))
            (ngit--emit (ngit-range-diff--heading repo one k (aref new j) j width state))
            (unless (plist-get state :silent)
              (ngit--emit (ngit-range-diff--difference repo one (aref new j) state)))
            (setf (ngit-range-diff--c-shown one) t)
            (setq j (1+ j))))))))

(defun ngit-range-diff-show (repo range1 range2 state)
  "Compare the commits of RANGE1 with those of RANGE2 as STATE tells.
STATE is a plist: :factor, :color, :dual, :context, :args with more options
for diff, :log with options for log, :rest with paths, :silent, :abbrev,
:left-only and :right-only."
  (when (and (plist-get state :left-only) (plist-get state :right-only))
    (ngit--die-with 255 "error: options '--left-only' and '--right-only' cannot be used together"))
  (let ((old (ngit-range-diff--commits repo range1 (plist-get state :log) (plist-get state :rest)))
        (new (ngit-range-diff--commits repo range2 (plist-get state :log) (plist-get state :rest))))
    (ngit-range-diff--pair old new (or (plist-get state :factor) 60))
    (ngit-range-diff--emit repo old new state)))

;;;; Command

(defun ngit-range-diff--range-p (repo arg)
  "Whether ARG alone names a range of REPO: something in, something out.
What names nothing at all is fatal."
  (cl-flet ((known (name)
              (or (ngit-rev-try repo (if (string-empty-p name) "HEAD" name))
                  (ngit--die-with 128 "fatal: bad revision '%s'" arg))))
    (cond ((string-match "\\`\\(.*?\\)\\.\\.\\.?\\(.*\\)\\'" arg)
           (let ((a (match-string 1 arg)) (b (match-string 2 arg)))
             ;; One commit on both sides leaves nothing in the range.
             (not (equal (known a) (known b)))))
          ((string-match "\\`\\(.+\\)\\^\\(?:!\\|-[0-9]*\\)\\'" arg)
           (known (match-string 1 arg)))
          (t (known arg) nil))))

(defconst ngit-range-diff--format-options
  '("--stat" "--numstat" "--shortstat" "--dirstat" "--raw" "--name-only" "--name-status"
    "--summary" "--check" "--compact-summary" "--cumulative" "--dirstat-by-file" "-X"
    "--patch-with-raw" "--patch-with-stat")
  "Options that choose another output than a patch.")

(defun ngit-range-diff--long (arg)
  "The full name of the long option ARG, which may be shortened."
  (require 'ngit-cli-usage)
  (let* ((equal-at (string-search "=" arg)) (name (substring arg 0 equal-at))
         (own '("--creation-factor" "--no-creation-factor" "--no-dual-color" "--dual-color"
                "--notes" "--no-notes" "--left-only" "--no-left-only" "--right-only" "--no-right-only"))
         (all (append own (mapcar (lambda (one) (string-remove-suffix "=" one))
                                  (cdr (assoc "diff" ngit-cli--completion-options)))))
         (found (if (member name all) (list name)
                  (delete-dups (seq-filter (lambda (one) (string-prefix-p name one)) all)))))
    (cond ((null found)
           (ngit--option-error "range-diff" arg "error: unknown option `%s'" (substring arg 2)))
          ((cdr found)
           (ngit--die-with 129 "error: ambiguous option: %s (could be %s or %s)"
                           (substring name 2) (car found) (cadr found))))
    (car found)))

(defun ngit-cmd-range-diff (repo args)
  "Compare two patch ranges in REPO."
  (let ((all args) (names nil) (dashes nil) (factor nil) (dual t) (left nil) (right nil)
        (log nil) (more nil) (silent nil) (format nil) (context nil) (abbrev nil) (output nil) (words nil))
    (while args
      (let* ((arg (pop args)) (long (string-prefix-p "--" arg)))
        (cond
         ((string= arg "--") (setq dashes (length names) names (append (reverse args) names) args nil))
         ((string= arg "-h") (ngit-range-diff--usage t))
         ((not (string-prefix-p "-" arg)) (push arg names))
         ((string= arg "-") (push arg names))
         (t
          (let* ((name (if long (ngit-range-diff--long arg) (substring arg 0 2)))
                 (at (and long (string-search "=" arg)))
                 (value (if long (and at (substring arg (1+ at)))
                          (and (> (length arg) 2) (substring arg 2))))
                 (need (lambda ()
                         (or value
                             (progn (unless args
                                      (ngit--die-with 129 "error: option `%s' requires a value" (substring name 2)))
                                    (pop args))))))
            (pcase name
              ("--creation-factor"
               (setq value (funcall need))
               (unless (string-match-p "\\`-?[0-9]+\\'" value)
                 (ngit--die-with 129 "error: option `creation-factor' expects a numerical value"))
               (setq factor (string-to-number value)))
              ("--no-creation-factor" (setq factor 0))
              ("--dual-color" (setq dual t))
              ("--no-dual-color" (setq dual nil))
              ("--notes" (setq log (append log (list (if value (concat "--notes=" value) "--notes")))))
              ("--no-notes" (setq log (append log '("--no-notes"))))
              ("--left-only" (setq left t))
              ("--no-left-only" (setq left nil))
              ("--right-only" (setq right t))
              ("--no-right-only" (setq right nil))
              ((or "-s" "--no-patch") (setq silent t format nil more nil))
              ((or "-p" "-u" "--patch") (setq silent nil) (when format (push "-p" more)))
              ((or "-U" "--unified")
               (setq silent nil)
               (when value
                 (unless (string-match-p "\\`[0-9]+\\'" value)
                   (ngit--die-with 129 (if long "error: option `unified' expects a numerical value"
                                         "error: switch `U' expects a numerical value")))
                 (setq context (string-to-number value))))
              ((or "--color" "--no-color"))
              ("--abbrev" (when value (setq abbrev (string-to-number value))))
              ("--quiet" (setq silent t))
              ((or "-R" "--exit-code" "-W" "--function-context" "--no-function-context"))
              ("--output" (setq output (funcall need)))
              ("--line-prefix" (funcall need))
              (_
               (when (and (not long) (not (string-match-p "\\`-[abwBCDGIMOSXl]" arg)))
                 (ngit--option-error "range-diff" arg "error: unknown switch `%s'" (substring arg 1 2)))
               (when (member name ngit-range-diff--format-options)
                 ;; -p before it is still wanted.
                 (setq format t silent nil))
               (when (member name '("--color-words" "--word-diff"))
                 (when (or (string= name "--color-words") (equal value "color"))
                   (setq words t)))
               (unless (string= name "--summary")
                 ;; The two texts have the same mode: nothing to sum up.
                 (push (if (and long at) (concat name "=" value) (if long name arg)) more))
               (when (and (not value) args
                          (member name '("--word-diff-regex" "-G" "-S" "-I" "-O" "--inter-hunk-context"
                                         "--ignore-matching-lines" "--ws-error-highlight" "--diff-filter"
                                         "--diff-algorithm" "--anchored" "--color-moved-ws")))
                 (push (pop args) more)))))))))
    (when (and format (seq-some (lambda (one) (member one '("-p" "-u" "--patch"))) all)
               (not (member "-p" more)))
      (push "-p" more))
    (setq names (nreverse names) more (nreverse more))
    (let* ((count (or dashes (length names))) (first (car names)) (second (cadr names)) (third (nth 2 names))
           (wrong (lambda (fmt &rest args) (ngit-range-diff--usage nil (apply #'format fmt args))))
           range1 range2 rest)
      (cond
       ((or (eql dashes 3)
            (and (not dashes) (> count 2) (ngit-rev-try repo first) (ngit-rev-try repo second)
                 (ngit-rev-try repo third)))
        (dolist (one (list first second third))
          (unless (ngit-rev-try repo one) (funcall wrong "not a revision: '%s'" one)))
        (setq range1 (concat first ".." second) range2 (concat first ".." third) rest (nthcdr 3 names)))
       ((or (eql dashes 2)
            (and (not dashes) (> count 1) (ngit-range-diff--range-p repo first)
                 (ngit-range-diff--range-p repo second)))
        (dolist (one (list first second))
          (unless (ngit-range-diff--range-p repo one) (funcall wrong "not a commit range: '%s'" one)))
        (setq range1 first range2 second rest (nthcdr 2 names)))
       ((or (eql dashes 1) (and (not dashes) (> count 0) (string-search "..." first)))
        (let ((at (string-search "..." first)))
          (unless at (funcall wrong "not a symmetric range: '%s'" first))
          (let ((a (substring first 0 at)) (b (substring first (+ at 3))))
            (when (string-empty-p a) (setq a "HEAD"))
            (when (string-empty-p b) (setq b "HEAD"))
            (setq range1 (concat b ".." a) range2 (concat a ".." b) rest (cdr names)))))
       (t (funcall wrong "need two commit ranges")))
      (let* ((color (or (ngit--diff-color repo (append (and words '("--color")) all))))
             (state (list :factor factor :color color :dual dual :args more :log log :silent silent
                          :context context :format format
                          :rest (if dashes (cons "--" rest) rest)
                          :abbrev (or abbrev (ngit-default-abbrev repo))
                          :left-only left :right-only right)))
        (ngit-diff-load-colors repo)
        (if output
            (let ((text (ngit-range-diff--capture (lambda () (ngit-range-diff-show repo range1 range2 state)))))
              (require 'ngit-history-output)
              (ngit-history-output-write-file output text))
          (ngit-range-diff-show repo range1 range2 state)))
      0)))

(defun ngit-range-diff-text (repo range1 range2 factor)
  "The plain range-diff of RANGE1 and RANGE2, which can be empty, with FACTOR."
  (ngit-range-diff--capture
   (lambda ()
     (ngit-range-diff-show repo range1 range2
                           (list :factor factor :abbrev (ngit-default-abbrev repo))))))

(provide 'ngit-range-diff)

;;; ngit-range-diff.el ends here
