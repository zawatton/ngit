;;; ngit-blame-move.el --- moved and copied blame lines -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-xdiff)

(defun ngit-blame-move--score (lines)
  "Return the blame score of LINES, counting ASCII letters and digits."
  (let ((score 1))
    (dotimes (j (length lines))
      (let ((line (aref lines j)))
      (dotimes (i (length line))
        (let ((c (aref line i)))
          (when (or (and (<= ?A c) (<= c ?Z))
                    (and (<= ?a c) (<= c ?z))
                    (and (<= ?0 c) (<= c ?9)))
            (setq score (1+ score)))))))
    score))

(defun ngit-blame-move--find (needle haystack ignore-space)
  "Find complete NEEDLE records in HAYSTACK, respecting IGNORE-SPACE.
Return its first line index, or nil."
  (let* ((ngit-xdiff--whitespace-options (and ignore-space '(ignore-all-space)))
         (n (length needle)) (m (length haystack)) (at 0) found)
    (while (and (not found) (<= (+ at n) m))
      (let ((i 0))
        (while (and (< i n)
                    (equal (ngit-xdiff--record-key (aref needle i))
                           (ngit-xdiff--record-key (aref haystack (+ at i)))))
          (setq i (1+ i)))
        (when (= i n) (setq found at)))
      (setq at (1+ at)))
    found))

(defun ngit-blame-move--candidates (repo origin parents)
  "Return same-path and changed-file parent candidates for ORIGIN."
  (let ((out (mapcar #'cdr parents)))
    (when ngit-blame--copy-level
      (dolist (pair parents)
        (let* ((commit (car pair))
               (changes (ngit-diff-trees repo (ngit--tree-bin commit)
                                         (ngit--tree-bin (aref origin 0)))))
          (dolist (change changes)
            (let ((mode (aref change 2)) (bin (aref change 3))
                  (path (aref change 0)))
              (when (and path bin (>= (logand mode #o170000) #o100000)
                         (< (logand mode #o170000) #o120000))
                (let ((candidate (ngit-blame--origin repo commit path mode bin)))
                  (when candidate (push candidate out)))))))))
    (delete-dups (delq nil out))))

(defun ngit-blame-move-search (repo origin parents ranges pending)
  "Search remaining RANGES from ORIGIN in PARENTS and add matches to PENDING.
This cold path is used only when blame move or copy options are active."
  (when (or ngit-blame--move-score ngit-blame--copy-level)
    (let ((queue ranges)
          (limit (or ngit-blame--move-score 20))
          (matches nil)
          (candidates (ngit-blame-move--candidates repo origin parents))
          (current (ngit-blame--lines
                    (ngit-blame--blob repo (aref origin 2) (aref origin 1)))))
      (while queue
        (let* ((range (pop queue)) (final (car range)) (source (nth 1 range))
               (count (nth 2 range))
               (piece (seq-subseq current source (+ source count)))
               (score (ngit-blame-move--score piece)) best)
          (when (> score limit)
            (dolist (parent candidates)
              (let* ((text (ngit-blame--blob repo (aref parent 2) (aref parent 1)))
                     (records (ngit-blame--lines text))
                     (at (ngit-blame-move--find piece records
                                                (aref ngit-blame--diff-state 2))))
                (when (and at (or (null best) (> score (car best))))
                  (setq best (list score parent at)))))
            (when best
              (push (list final (nth 1 best) (nth 2 best) count) matches)))))
      matches)))

(provide 'ngit-blame-move)
;;; ngit-blame-move.el ends here
