;;; ngit-xdiff-strategies.el --- Alternate xdiff anchors -*- lexical-binding: t; -*-

;; Loaded only for patience, histogram, or --anchored calls.

(defvar ngit-xdiff-algorithm)
(defvar ngit-xdiff-anchors)
(defvar ngit-xdiff--koff)
(defvar ngit-xdiff--kvdb)
(defvar ngit-xdiff--kvdf)
(defvar ngit-xdiff--mxcost)
(defvar ngit-xdiff--max-cost-min)
(defun ngit-xdiff--strategy-unique-pairs (ha1 ha2 a b c d)
  "Return unique matching pairs in A..B and C..D.
This follows `fill_hashmap' in xpatience.c."
  (let ((one (make-hash-table :test 'eql))
        (two (make-hash-table :test 'eql)) (i a) (j c) pairs)
    (while (< i b)
      (puthash (aref ha1 i) (cons (1+ (or (car (gethash (aref ha1 i) one)) 0)) i) one)
      (setq i (1+ i)))
    (while (< j d)
      (puthash (aref ha2 j) (cons (1+ (or (car (gethash (aref ha2 j) two)) 0)) j) two)
      (setq j (1+ j)))
    (maphash (lambda (key val)
               (let ((other (gethash key two)))
                 (when (and (= (car val) 1) other (= (car other) 1))
                   (push (cons (cdr val) (cdr other)) pairs))))
             one)
    (sort pairs (lambda (x y) (< (car x) (car y))))))

(defun ngit-xdiff--strategy-lis (pairs recs1)
  "Return the patience LIS of PAIRS.
This follows `find_longest_common_sequence' in xpatience.c."
  (let* ((n (length pairs)) (pairs (vconcat pairs)) (sequence (make-vector (max n 1) 0))
         (state (make-vector n nil)) (longest 0) (anchor-i -1) (i 0))
    (while (< i n)
      (let* ((p (aref pairs i)) (left -1) (right longest) middle
             (line (aref recs1 (car p))) anchor)
        (dolist (prefix ngit-xdiff-anchors)
          (when (and (<= (length prefix) (length line))
                     (string= prefix (substring line 0 (length prefix))))
            (setq anchor t)))
        (while (< (1+ left) right)
          (setq middle (+ left (/ (- right left) 2)))
          (if (> (cdr (aref pairs (aref sequence middle))) (cdr p))
              (setq right middle)
            (setq left middle)))
        (let ((idx (1+ left)))
          (aset state i (vector (and (>= left 0) (aref sequence left)) anchor))
          (unless (<= idx anchor-i)
            (aset sequence idx i)
            (if anchor
                (setq anchor-i idx longest (1+ idx))
              (when (= idx longest) (setq longest (1+ longest)))))))
      (setq i (1+ i)))
    (if (= longest 0)
        nil
      (let ((idx (aref sequence (1- longest))) out)
        (while idx
          (push (aref pairs idx) out)
          (setq idx (aref (aref state idx) 0)))
        out))))

(defun ngit-xdiff--strategy-histogram-block (ha1 ha2 a b c d)
  "Return the preferred low-frequency block, following `try_lcs' in xhistogram.c."
  (let ((places (ngit-xdiff--strategy-places ha1 a b))
        (best-start1 nil) (best-start2 nil) (best-length 1)
        (best-frequency 65) (j c))
    ;; Git's try_lcs scans the new file from the front, then occurrences in
    ;; the old file in ascending order.  Advancing both cursors past a found
    ;; block avoids reconsidering its interior.
    (while (< j d)
      (let* ((entry (gethash (aref ha2 j) places))
             (next-j (1+ j)) (from a))
        ;; How often the line occurs is checked once, before its first
        ;; place: a block found at one place does not rule out the others.
        (dolist (i (and entry (<= (car entry) best-frequency) (cdr entry)))
          (when (>= i from)
              (let ((start1 i) (start2 j) (end1 i) (end2 j) (frequency (car entry)))
                (while (and (> start1 a) (> start2 c)
                            (eq (aref ha1 (1- start1)) (aref ha2 (1- start2))))
                  (setq start1 (1- start1) start2 (1- start2)
                        frequency (min frequency
                                       (car (gethash (aref ha1 start1) places)))))
                (while (and (< (1+ end1) b) (< (1+ end2) d)
                            (eq (aref ha1 (1+ end1)) (aref ha2 (1+ end2))))
                  (setq end1 (1+ end1) end2 (1+ end2)
                        frequency (min frequency
                                       (car (gethash (aref ha1 end1) places)))))
                (setq next-j (max next-j (1+ end2)))
                (let ((length (1+ (- end1 start1))))
                  (when (or (> length best-length) (< frequency best-frequency))
                    (setq best-start1 start1 best-start2 start2
                          best-length length best-frequency frequency)))
                (setq from (1+ end1)))))
        (setq j next-j)))
    ;; A block of lines which are all too frequent is left to Myers.
    (when (and best-start1 (<= best-frequency 64))
      (let ((i 0) pairs)
        (while (< i best-length)
          (push (cons (+ best-start1 i) (+ best-start2 i)) pairs)
          (setq i (1+ i)))
        (nreverse pairs)))))

(defun ngit-xdiff--strategy-anchor-pairs (ha1 ha2 recs1 _recs2 a b c d)
  "Find anchor pairs for the current strategy within the given ranges."
  (let ((pairs (if (eq ngit-xdiff-algorithm 'histogram)
                   (ngit-xdiff--strategy-histogram-block ha1 ha2 a b c d)
                 (ngit-xdiff--strategy-unique-pairs ha1 ha2 a b c d))))
    (if (and (eq ngit-xdiff-algorithm 'histogram) (not ngit-xdiff-anchors))
        pairs
      (and pairs (ngit-xdiff--strategy-lis pairs recs1)))))

(defun ngit-xdiff--strategy-places (ha start end)
  "Map each class in HA from START below END to (COUNT . INDICES), ascending."
  (let ((table (make-hash-table :test 'eql)) (i (1- end)))
    (while (>= i start)
      (let ((entry (gethash (aref ha i) table)))
        (if entry
            (progn (setcar entry (1+ (car entry))) (setcdr entry (cons i (cdr entry))))
          (puthash (aref ha i) (list 1 i) table)))
      (setq i (1- i)))
    table))

(defun ngit-xdiff--strategy-myers-range (recs1 recs2 rchg1 rchg2 a b c d)
  "Run Git's classic fallback on ranges A..B and C..D.
This follows `fall_back_to_classic_diff' in xpatience.c."
  (let* ((sub1 (ngit-xdiff--strategy-slice recs1 a b))
         (sub2 (ngit-xdiff--strategy-slice recs2 c d))
         (ngit-xdiff-algorithm nil)
         (marked (ngit-xdiff--mark-changes sub1 sub2))
         (mr1 (aref marked 2)) (mr2 (aref marked 3)) (i 0))
    (while (< i (length sub1))
      (when (/= 0 (aref mr1 (1+ i)))
        (aset rchg1 (+ a i 1) 1))
      (setq i (1+ i)))
    (setq i 0)
    (while (< i (length sub2))
      (when (/= 0 (aref mr2 (1+ i)))
        (aset rchg2 (+ c i 1) 1))
      (setq i (1+ i)))))

(defun ngit-xdiff--strategy-slice (v start end)
  "Copy elements START through END exclusive from vector V."
  (let ((out (make-vector (max 0 (- end start)) nil)) (i start))
    (while (< i end)
      (aset out (- i start) (aref v i))
      (setq i (1+ i)))
    out))

(defun ngit-xdiff--strategy-mark (ha1 ha2 recs1 recs2 rchg1 rchg2)
  "Mark changes for the patience and histogram algorithms.
This follows `patience_diff' and `histogram_diff' in xpatience.c and
xhistogram.c."
  (let* ((n1 (length ha1)) (n2 (length ha2)))
    (setq ngit-xdiff--kvdf (make-vector (+ n1 n2 4) 0)
          ngit-xdiff--kvdb (make-vector (+ n1 n2 4) 0)
          ngit-xdiff--koff (1+ n2)
          ngit-xdiff--mxcost (max (ngit-xdiff--bogosqrt (+ n1 n2))
                                  ngit-xdiff--max-cost-min))
    (let ((stack (list (vector 0 n1 0 n2 nil))) (steps 0))
      (while stack
        (setq steps (1+ steps))
        (when (> steps (+ 10 (* 4 (+ n1 n2))))
          (error "xdiff strategy recursion did not converge: %d segments" steps))
        (let* ((r (pop stack)) (a (aref r 0)) (b (aref r 1))
               (c (aref r 2)) (d (aref r 3)) anchors)
          ;; xpatience.c computes top-level anchors before walking common
          ;; lines.  Child gaps and the final tail consume their common
          ;; prefix before recursively searching for more anchors.
          (when (and (aref r 4) (not (eq ngit-xdiff-algorithm 'histogram)))
            (while (and (< a b) (< c d) (eq (aref ha1 a) (aref ha2 c)))
              (setq a (1+ a) c (1+ c))))
          (setq anchors
                (ngit-xdiff--strategy-anchor-pairs ha1 ha2 recs1 recs2 a b c d))
          (if (null anchors)
              (ngit-xdiff--strategy-myers-range recs1 recs2 rchg1 rchg2 a b c d)
            (let ((left1 a) (left2 c) segments)
              (dolist (anchor anchors)
                (let ((next1 (car anchor)) (next2 (cdr anchor)))
                  ;; xpatience.c:walk_common_sequence grows common lines
                  ;; backward from each selected anchor before recursing.
                  (unless (eq ngit-xdiff-algorithm 'histogram)
                    (while (and (> next1 left1) (> next2 left2)
                                (eq (aref ha1 (1- next1))
                                    (aref ha2 (1- next2))) )
                      (setq next1 (1- next1) next2 (1- next2))))
                  (when (or (< left1 next1) (< left2 next2))
                  (push (vector left1 next1 left2 next2 t) segments)))
                (setq left1 (1+ (car anchor))
                      left2 (1+ (cdr anchor))))
              (when (or (< left1 b) (< left2 d))
                (push (vector left1 b left2 d t) segments))
              (setq stack (nconc (nreverse segments) stack))))))
    (setq ngit-xdiff--kvdf nil ngit-xdiff--kvdb nil))))

(provide 'ngit-xdiff-strategies)
;;; ngit-xdiff-strategies.el ends here
