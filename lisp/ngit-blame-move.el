;;; ngit-blame-move.el --- moved and copied lines for blame -*- lexical-binding: t; -*-

;;; Commentary:

;; `blame -M' and `blame -C'.  Lines a commit seems to have introduced are
;; looked for elsewhere in the parents: each remaining range is compared by
;; itself with a whole older file, and the best common piece goes to that
;; file when it holds enough letters and digits.  What is left on both sides
;; of the piece is tried again.  Loaded only for these options.

;;; Code:

(defvar ngit-blame--diff-state)
(defvar ngit-hash-null)
(declare-function ngit-blame--blob "ngit-blame" (repo bin path))
(declare-function ngit-blame--lines "ngit-blame" (data))
(declare-function ngit-blame--origin "ngit-blame" (repo c path &optional mode bin))
(declare-function ngit-blame-diff "ngit-blame-diff" (state oldbin old newbin new))
(declare-function ngit-blame-diff-pass "ngit-blame-diff" (ranges script))
(declare-function ngit-native-hash "ngit-native" (data))
(declare-function ngit-parse-tree "ngit-tree" (data))
(declare-function ngit-read-object "ngit-store" (repo bin))
(declare-function ngit-diff-trees "ngit-changes" (repo a b &optional prefix))
(declare-function ngit-diff-tree-index "ngit-changes" (repo tree))

(defconst ngit-blame-move--cache-max 4000
  "Files whose lines are remembered before the memory is emptied.")

(defvar ngit-blame-move--known (make-hash-table :test 'equal)
  "Blob and path to the set of its lines.")

(defun ngit-blame-move-options (level value move-score copy-score copy)
  "Add one -M, or -C with COPY, with the text VALUE to the settings.
LEVEL is 0 for -M only and 1 to 3 for the number of -C.
Return (LEVEL MOVE-SCORE COPY-SCORE)."
  (let ((score (if (string-match "\\`[0-9]+\\'" value) (string-to-number value) 0)))
    (when (> score 0)
      (if copy (setq copy-score score) (setq move-score score)))
    (list (if copy (min 3 (1+ (or level 0))) (or level 0)) move-score copy-score)))

(defun ngit-blame-move--letters (line)
  "Return the number of ASCII letters and digits in LINE."
  (let ((i 0) (n (length line)) (count 0))
    (while (< i n)
      (let ((c (logior (aref line i) 32)))
        (when (or (and (<= ?a c) (<= c ?z))
                  (and (<= ?0 c) (<= c ?9) (>= (aref line i) ?0)))
          (setq count (1+ count))))
      (setq i (1+ i)))
    count))

(defun ngit-blame-move--sums (lines)
  "Return the letters before each line of LINES, and of all of them."
  (let* ((n (length lines)) (sums (make-vector (1+ n) 0)) (i 0) (sum 0))
    (while (< i n)
      (setq sum (+ sum (ngit-blame-move--letters (aref lines i))) i (1+ i))
      (aset sums i sum))
    sums))

(defun ngit-blame-move--score (sums range)
  "Return the weight of RANGE by SUMS."
  (1+ (- (aref sums (+ (nth 1 range) (nth 2 range))) (aref sums (nth 1 range)))))

(defun ngit-blame-move--key (line)
  "Return LINE as compared: without its spaces under -w."
  (if (aref ngit-blame--diff-state 2)
      (replace-regexp-in-string "[ \t\n\v\f\r]+" "" line t t)
    (if (string-suffix-p "\n" line) (substring line 0 -1) line)))

(defun ngit-blame-move--set (repo origin)
  "Return the set of the lines of ORIGIN."
  (let ((key (concat (aref origin 2) (aref origin 1))))
    (or (gethash key ngit-blame-move--known)
        (let ((set (make-hash-table :test 'equal))
              (lines (ngit-blame--lines
                      (ngit-blame--blob repo (aref origin 2) (aref origin 1)))))
          (dotimes (i (length lines))
            (puthash (ngit-blame-move--key (aref lines i)) t set))
          (when (>= (hash-table-count ngit-blame-move--known) ngit-blame-move--cache-max)
            (clrhash ngit-blame-move--known))
          (puthash key set ngit-blame-move--known)))))

(defun ngit-blame-move--best (repo range new sums minimum sources)
  "Return the heaviest piece of RANGE of the lines NEW found in SOURCES.
It is [SCORE ORIGIN OFFSET SOURCE COUNT], or nil below MINIMUM.  The last of
equally heavy pieces counts, as in Git."
  (let ((from (nth 1 range)) (count (nth 2 range)) (best nil)
        (keys nil) (data nil) (bin nil))
    (dotimes (i count)
      (push (cons (ngit-blame-move--key (aref new (+ from i)))
                  (- (aref sums (+ from i 1)) (aref sums (+ from i))))
            keys))
    (dolist (source sources)
      (let ((set (ngit-blame-move--set repo source)) (sum 1))
        ;; No comparison when the lines the file has at all are too few.
        (dolist (key keys)
          (when (gethash (car key) set) (setq sum (+ sum (cdr key)))))
        (when (> sum minimum)
          (unless data
            (setq data (let ((parts nil) (i (+ from count)))
                         (while (> i from)
                           (setq i (1- i))
                           (push (aref new i) parts))
                         (apply #'concat parts))
                  bin (ngit-native-hash data)))
          (dolist (piece (car (ngit-blame-diff-pass
                               (list (list 0 0 count))
                               (ngit-blame-diff
                                ngit-blame--diff-state (aref source 2)
                                (ngit-blame--blob repo (aref source 2) (aref source 1))
                                bin data))))
            (let ((score (ngit-blame-move--score
                          sums (list 0 (+ from (car piece)) (nth 2 piece)))))
              (when (or (null best) (>= score (aref best 0)))
                (setq best (vector score source (car piece) (nth 1 piece)
                                   (nth 2 piece)))))))))
    (and best (> (aref best 0) minimum) best)))

(defun ngit-blame-move--search (repo ranges new sums minimum sources give)
  "Look for RANGES of the lines NEW in SOURCES, calling GIVE for each find.
Return (LEFT . SMALL): those not found, and those too light to look for."
  (let ((left nil) (small nil))
    (while ranges
      (let ((again nil) (light nil))
        (dolist (range ranges)
          (let ((best (ngit-blame-move--best repo range new sums minimum sources)))
            (if (null best) (push range left)
              (let* ((at (aref best 2)) (count (aref best 4)) (end (+ at count)))
                (funcall give (aref best 1)
                         (list (+ (car range) at) (aref best 3) count))
                (when (> at 0)
                  (push (list (car range) (nth 1 range) at) again))
                (when (< end (nth 2 range))
                  (push (list (+ (car range) end) (+ (nth 1 range) end)
                              (- (nth 2 range) end))
                        again))))))
        (setq ranges nil)
        (dolist (range (nreverse again))
          (if (> (ngit-blame-move--score sums range) minimum) (push range ranges)
            (push range light)))
        (setq ranges (nreverse ranges) small (append small (nreverse light)))))
    (cons (nreverse left) small)))

(defun ngit-blame-move--merge (a b)
  "Merge the range lists A and B by source line, A first among equals."
  (let ((out nil))
    (while (and a b)
      (push (if (<= (nth 1 (car a)) (nth 1 (car b))) (pop a) (pop b)) out))
    (append (nreverse out) a b)))

(defun ngit-blame-move--tree (repo bin prefix emit)
  "Call EMIT with path, mode and blob of each file below tree BIN."
  (dolist (entry (ngit-parse-tree (cdr (ngit-read-object repo bin))))
    (let ((mode (if (stringp (car entry)) (string-to-number (car entry) 8) (car entry)))
          (path (concat prefix (nth 1 entry))))
      (if (= mode #o40000)
          (ngit-blame-move--tree repo (nth 2 entry) (concat path "/") emit)
        (funcall emit path mode (nth 2 entry))))))

(defun ngit-blame-move--sources (repo origin parent same all)
  "Return the files of the commit PARENT that ORIGIN may have copies from.
SAME is the file already compared.  Without ALL only files that changed
between the two commits are used."
  (let* ((out nil)
         (emit (lambda (path mode bin)
                 (unless (or (= mode #o160000)
                             (and same (string= path (aref same 1))))
                   (let ((source (ngit-blame--origin repo parent path mode bin)))
                     (when source (push source out)))))))
    (if all (ngit-blame-move--tree repo (ngit--tree-bin parent) "" emit)
      (dolist (change (if (string= (ngit--c-hex (aref origin 0)) ngit-hash-null)
                          (ngit-diff-tree-index repo (ngit--tree-bin parent))
                        (ngit-diff-trees repo (ngit--tree-bin parent)
                                         (ngit--tree-bin (aref origin 0)))))
        (when (and (aref change 3) (/= (aref change 2) 0))
          (funcall emit (aref change 0) (aref change 2) (aref change 3)))))
    (nreverse out)))

(defun ngit-blame-move-pass (repo origin parents ranges settings hand)
  "Give moved or copied lines among RANGES of ORIGIN to files of PARENTS.
PARENTS is a list of (COMMIT . FILE), and SETTINGS (LEVEL MOVE-SCORE
COPY-SCORE).  HAND is called with a file and its ranges.  Return what is
left, in the order Git reports it."
  (let* ((new (ngit-blame--lines (ngit-blame--blob repo (aref origin 2) (aref origin 1))))
         (sums (ngit-blame-move--sums new))
         (level (nth 0 settings)) (move (nth 1 settings)) (copy (nth 2 settings))
         (small nil) (given nil) (seen nil)
         (give (lambda (file range)
                 (let ((old (assq file given)))
                   (if old (setcdr old (cons range (cdr old)))
                     (push (list file range) given)))))
         (sift (lambda (minimum)
                 (let ((heavy nil) (light nil))
                   (dolist (range ranges)
                     (if (> (ngit-blame-move--score sums range) minimum) (push range heavy)
                       (push range light)))
                   (setq ranges (nreverse heavy)
                         small (append (nreverse light) small)))))
         (search (lambda (minimum sources)
                   (let ((found (ngit-blame-move--search
                                 repo ranges new sums minimum sources give)))
                     ;; As in Git, the light ones found last come first.
                     (setq ranges (car found) small (append (cdr found) small))))))
    ;; A parent with the blob of an earlier one counts as having no file.
    (setq parents
          (mapcar (lambda (pair)
                    (let ((file (cdr pair)))
                      (cond ((null file) pair)
                            ((member (aref file 2) seen) (list (car pair)))
                            (t (push (aref file 2) seen) pair))))
                  parents))
    (funcall sift move)
    (dolist (pair parents)
      (when (and ranges (cdr pair)) (funcall search move (list (cdr pair)))))
    (when (> level 0)
      (cond ((> copy move) (funcall sift copy))
            ((< copy move)
             (setq ranges (ngit-blame-move--merge ranges small)
                   small nil)
             (funcall sift copy)))
      (dolist (pair parents)
        (when ranges
          (let ((same (cdr pair)))
            (funcall search copy
                     (ngit-blame-move--sources
                      repo origin (car pair) same
                      (or (>= level 3)
                          (and (= level 2)
                               (not (and same (string= (aref same 1) (aref origin 1))))))))))))
    (dolist (entry (nreverse given))
      (funcall hand (car entry)
               (sort (nreverse (cdr entry)) (lambda (a b) (< (nth 1 a) (nth 1 b))))))
    (append small ranges)))

(provide 'ngit-blame-move)
;;; ngit-blame-move.el ends here
