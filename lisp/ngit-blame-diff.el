;;; ngit-blame-diff.el --- incremental diffs between blame versions -*- lexical-binding: t; -*-

;;; Commentary:
;; Blame diffs hundreds of versions of one file, each differing from its
;; neighbor in a few lines.  This module produces the edit script of
;; `ngit-xdiff--diff-script' (indent heuristic on) while doing per-line work
;; only on the part that differs:
;;
;; - The common head and tail are found by comparing blocks of bytes and cut
;;   back to record boundaries, as xdl_trim_ends does record by record.
;; - As in git's diffs without context, most of the common tail is first cut
;;   off; line counts of the shortened files come from tables per chunk.
;; - Line numbers come from short lists of [BYTES LINES TABLE] chunks.
;; - With -w, records compare by a key without whitespace while compaction
;;   scores the original lines, as git does.
;; - xdl_cleanup_records needs the occurrences of each middle record in the
;;   other whole file.  One count table is kept and moved from version to
;;   version by the middles already known.
;; - Change compaction runs on a window around the middle.  A group reaching
;;   near a window edge restarts with a larger window and finally with the
;;   whole file, so the result is that of the whole file.

;;; Code:

(require 'ngit-xdiff)

(defconst ngit-blame-diff--block 32768)
(defconst ngit-blame-diff--chunk 256 "Lines per chunk.")
(defconst ngit-blame-diff--max-eqlimit 1024)
(defconst ngit-blame-diff--window 100 "Context records of the first window.")
(defconst ngit-blame-diff--margin 30
  "Distance a group must keep from a window edge.
The indent heuristic looks at up to 20 blank lines and one more on each
side of a split.")

;; A version is [CHUNKS NREC PARENT DELTA]: PARENT is the blob this one was
;; first compared with and DELTA an alist (KEY . N), PARENT's count of KEY
;; less this version's; moved or unchanged records cancel out.  A state is
;; [VERSIONS COUNTS COUNTS-AT KEYS], KEYS mapping record to -w key or nil.

(defun ngit-blame-diff-state (&optional ignore-space)
  "Return an empty state for one blame run, IGNORE-SPACE for -w."
  (vector (make-hash-table :test 'equal) nil nil
          (and ignore-space (make-hash-table :test 'equal))))

(defun ngit-blame-diff--key (state rec)
  "Return what record REC compares as under STATE."
  (let ((keys (aref state 3)))
    (if (not keys)
        rec
      (or (gethash rec keys)
          (puthash rec (let ((ngit-xdiff--whitespace-options '(ignore-all-space)))
                         (ngit-xdiff--record-key rec))
                   keys)))))

(defun ngit-blame-diff--keys (state recs)
  "Return the keys of the record vector RECS."
  (if (not (aref state 3))
      recs
    (let ((keys (make-vector (length recs) nil)) (i 0))
      (while (< i (length recs))
        (aset keys i (ngit-blame-diff--key state (aref recs i)))
        (setq i (1+ i)))
      keys)))

;;;; Common head and tail

(defun ngit-blame-diff--first-difference (a b n)
  "Return the first position below N where A and B differ, else N."
  (let ((i 0) (found nil))
    (while (and (not found) (< i n))
      (let ((e (min n (+ i ngit-blame-diff--block))))
        (if (string= (substring a i e) (substring b i e))
            (setq i e)
          (let ((r (compare-strings a i e b i e)))
            (setq found t i (+ i (1- (abs r))))))))
    i))

(defun ngit-blame-diff--common-tail (a b ea eb n)
  "Return how many of the N bytes of A before EA and of B before EB are equal,
counting back from there."
  (let ((done 0) (step ngit-blame-diff--block))
    ;; Whole blocks first, then halve the block that differs.
    (while (> step 0)
      (let ((k (min step (- n done))))
        (if (and (> k 0)
                 (string= (substring a (- ea done k) (- ea done))
                          (substring b (- eb done k) (- eb done))))
            (setq done (+ done k))
          (setq step (/ step 2)))))
    done))

(defun ngit-blame-diff--line-start-p (s i)
  (or (= i 0) (= (aref s (1- i)) ?\n)))

(defun ngit-blame-diff--trim (a b ea eb)
  "Return (P QA QB) for the files A up to EA and B up to EB.
Their bytes differ only in the records in [P,QA) and [P,QB)."
  (let* ((n (min ea eb))
         (d (ngit-blame-diff--first-difference a b n)))
    (if (and (= d ea) (= d eb))
        (list ea ea eb)
      (let ((p d))
        (while (not (ngit-blame-diff--line-start-p a p)) (setq p (1- p)))
        (let* ((tail (ngit-blame-diff--common-tail a b ea eb (- n p)))
               (q (- ea tail)))
          ;; The tail must begin a record in both files.
          (unless (and (ngit-blame-diff--line-start-p a q)
                       (ngit-blame-diff--line-start-p b (+ (- q ea) eb)))
            (let ((nl (string-search "\n" a q)))
              (setq q (if (and nl (< nl ea)) (1+ nl) ea))))
          (list p q (+ (- q ea) eb)))))))

(defun ngit-blame-diff--next (s at end)
  "Return where the record of S at AT ends, not beyond END."
  (let ((nl (string-search "\n" s at)))
    (if (and nl (< nl end)) (1+ nl) end)))

(defun ngit-blame-diff--back (s at)
  "Return where the record of S before the record start AT begins."
  (setq at (1- at))
  (while (not (ngit-blame-diff--line-start-p s at))
    (setq at (1- at)))
  at)

(defun ngit-blame-diff--count-lines (s at end)
  "Return the number of records of S between AT and END."
  (let ((n 0))
    (while (< at end)
      (setq at (ngit-blame-diff--next s at end) n (1+ n)))
    n))

(defun ngit-blame-diff--extend (state a b trim)
  "Widen the common head and tail of TRIM by records with equal keys.
Return (LINES PA QA PB QB): LINES records were added to the head; A differs
in [PA,QA) and B in [PB,QB)."
  (let ((pa (nth 0 trim)) (pb (nth 0 trim)) (qa (nth 1 trim)) (qb (nth 2 trim))
        (lines 0) (go t))
    (while (and go (< pa qa) (< pb qb))
      (let ((i (ngit-blame-diff--next a pa qa)) (j (ngit-blame-diff--next b pb qb)))
        (if (equal (ngit-blame-diff--key state (substring a pa i))
                   (ngit-blame-diff--key state (substring b pb j)))
            (setq pa i pb j lines (1+ lines))
          (setq go nil))))
    (setq go t)
    (while (and go (< pa qa) (< pb qb))
      (let ((i (ngit-blame-diff--back a qa)) (j (ngit-blame-diff--back b qb)))
        (if (equal (ngit-blame-diff--key state (substring a i qa))
                   (ngit-blame-diff--key state (substring b j qb)))
            (setq qa i qb j)
          (setq go nil))))
    (list lines pa qa pb qb)))

;;;; Line numbers

(defun ngit-blame-diff--scan (s start end)
  "Return the chunks of the records of S between START and END."
  (let ((chunks nil) (from start) (i start) (lines 0))
    (while (< i end)
      (setq i (ngit-blame-diff--next s i end) lines (1+ lines))
      (when (= lines ngit-blame-diff--chunk)
        (push (vector (- i from) lines nil) chunks)
        (setq from i lines 0)))
    (when (> lines 0) (push (vector (- i from) lines nil) chunks))
    (nreverse chunks)))

(defun ngit-blame-diff--lines-before (chunks s pos)
  "Return the number of records of S before the record start POS."
  (let ((at 0) (lines 0))
    (while (and chunks (<= (+ at (aref (car chunks) 0)) pos))
      (setq at (+ at (aref (car chunks) 0)) lines (+ lines (aref (car chunks) 1))
            chunks (cdr chunks)))
    (+ lines (ngit-blame-diff--count-lines s at pos))))

(defun ngit-blame-diff--offset (chunks s line)
  "Return the byte offset in S of record number LINE."
  (let ((at 0) (lines 0))
    (while (and chunks (<= (+ lines (aref (car chunks) 1)) line))
      (setq at (+ at (aref (car chunks) 0)) lines (+ lines (aref (car chunks) 1))
            chunks (cdr chunks)))
    (while (< lines line)
      (setq at (ngit-blame-diff--next s at (length s)) lines (1+ lines)))
    at))

(defun ngit-blame-diff--splice (chunks old p qnew mnew qold mold)
  "Return the chunks of OLD from CHUNKS of the new version.
The new version has MNEW records in [P,QNEW) where OLD has MOLD in [P,QOLD)."
  (let ((head nil) (at 0) (bytes 0) (lines 0))
    (while (and chunks (<= (+ at (aref (car chunks) 0)) p))
      (setq at (+ at (aref (car chunks) 0)))
      (push (car chunks) head)
      (setq chunks (cdr chunks)))
    (while (and chunks (< (+ at bytes) qnew))
      (setq bytes (+ bytes (aref (car chunks) 0)) lines (+ lines (aref (car chunks) 1))
            chunks (cdr chunks)))
    (setq bytes (+ bytes (- qold qnew)) lines (+ lines (- mold mnew)))
    ;; Keep chunks from shrinking or growing without bound.
    (when (and chunks (< lines (/ ngit-blame-diff--chunk 4)))
      (setq bytes (+ bytes (aref (car chunks) 0)) lines (+ lines (aref (car chunks) 1))
            chunks (cdr chunks)))
    (nconc (nreverse head)
           (cond ((= bytes 0) nil)
                 ((> lines (* 2 ngit-blame-diff--chunk))
                  (ngit-blame-diff--scan old at (+ at bytes)))
                 (t (list (vector bytes lines nil))))
           chunks)))

;;;; Record counts of the whole file

(defun ngit-blame-diff--add (table delta sign)
  (dolist (d delta)
    (puthash (car d) (+ (gethash (car d) table 0) (* sign (cdr d))) table)))

(defun ngit-blame-diff--chain (versions bin)
  "Return BIN and the blobs it was reached through, root last."
  (let ((chain nil))
    (while bin
      (push bin chain)
      (setq bin (aref (gethash bin versions) 2)))
    (nreverse chain)))

(defun ngit-blame-diff--table (state text from to)
  "Return a table of the key counts of the records of TEXT in [FROM,TO)."
  (let ((recs (ngit-xdiff--split (substring text from to)))
        (table (make-hash-table :test 'equal)) (i 0))
    (while (< i (length recs))
      (let ((k (ngit-blame-diff--key state (aref recs i))))
        (puthash k (1+ (gethash k table 0)) table))
      (setq i (1+ i)))
    table))

(defun ngit-blame-diff--cut-tables (state chunks text from)
  "Return tables counting the records of TEXT from FROM on."
  (let ((at 0) (tables nil))
    (dolist (c chunks)
      (let ((end (+ at (aref c 0))))
        (cond ((<= end from))
              ((< at from) (push (ngit-blame-diff--table state text from end) tables))
              (t (push (or (aref c 2)
                           (aset c 2 (ngit-blame-diff--table state text at end)))
                       tables)))
        (setq at end)))
    tables))

(defun ngit-blame-diff--counts (state bin text)
  "Return the count table positioned at version BIN, whose bytes are TEXT."
  (let* ((versions (aref state 0)) (table (aref state 1)) (at (aref state 2))
         (up (and table (ngit-blame-diff--chain versions at)))
         (down nil) (b bin))
    (when table
      ;; Walk BIN towards the root until it meets the path of AT.
      (while (and b (not (member b up)))
        (push b down)
        (setq b (aref (gethash b versions) 2))))
    (if (not (and table b))
        (setq table (ngit-blame-diff--table state text 0 (length text)))
      (while (not (equal (car up) b))
        (ngit-blame-diff--add table (aref (gethash (pop up) versions) 3) 1))
      (dolist (x down)
        (ngit-blame-diff--add table (aref (gethash x versions) 3) -1)))
    (aset state 1 table)
    (aset state 2 bin)
    table))

;;;; The diff of one window

(defun ngit-blame-diff--classify (recs table)
  "Return the class numbers of RECS, extending TABLE."
  (let* ((n (length recs)) (ha (make-vector n 0)) (i 0))
    (while (< i n)
      (let ((c (gethash (aref recs i) table)))
        (unless c
          (setq c (hash-table-count table))
          (puthash (aref recs i) c table))
        (aset ha i c))
      (setq i (1+ i)))
    ha))

(defun ngit-blame-diff--outside (value mlim elsewhere key tables)
  "Return VALUE, a whole-file count of KEY, without what the cut TABLES hold.
Skip the count where it cannot matter to xdl_cleanup_records: the record is
ELSEWHERE in the kept part too and VALUE is below MLIM."
  (if (and tables (> value 0) (or (>= value mlim) (not elsewhere)))
      (dolist (table tables value)
        (setq value (- value (gethash key table 0))))
    value))

(defun ngit-blame-diff--mark-middle (mid1 mid2 ha1 ha2 size counts n1 n2 tables
                                          rchg1 rchg2 at)
  "Mark in RCHG1 and RCHG2, from window record AT, the changes of the middles.
HA1 and HA2 hold the classes, below SIZE, of the window records; MID1 and
MID2 are the keys of the middles.  COUNTS is the count table of the whole new
file, TABLES count the cut tail and N1 and N2 are the record counts of the
shortened files.  Return the count delta from the old file to the new."
  (let ((m1 (length mid1)) (m2 (length mid2)) (i 0) (delta nil))
    (if (or (= m1 0) (= m2 0))
        (progn
          (while (< i m1)
            (aset rchg1 (+ at i 1) 1)
            (push (cons (aref mid1 i) -1) delta)
            (setq i (1+ i)))
          (setq i 0)
          (while (< i m2)
            (aset rchg2 (+ at i 1) 1)
            (push (cons (aref mid2 i) 1) delta)
            (setq i (1+ i))))
      (let ((sub1 (make-vector m1 0)) (sub2 (make-vector m2 0))
            (in1 (make-vector size 0)) (in2 (make-vector size 0))
            (new (make-vector size nil)) (old (make-vector size nil))
            (mark1 (make-vector (+ m1 2) 0)) (mark2 (make-vector (+ m2 2) 0))
            (other1 (make-vector size nil))
            (mlim1 (min ngit-blame-diff--max-eqlimit (ngit-xdiff--bogosqrt n1)))
            (mlim2 (min ngit-blame-diff--max-eqlimit (ngit-xdiff--bogosqrt n2)))
            r1 r2 c)
        (while (< i m1)
          (setq c (aref ha1 (+ at i)))
          (aset sub1 i c)
          (unless (aref new c) (aset new c (gethash (aref mid1 i) counts 0)))
          (aset in1 c (1+ (aref in1 c)))
          (setq i (1+ i)))
        (setq i 0)
        (while (< i m2)
          (setq c (aref ha2 (+ at i)))
          (aset sub2 i c)
          (unless (aref new c) (aset new c (gethash (aref mid2 i) counts 0)))
          (aset in2 c (1+ (aref in2 c)))
          (setq i (1+ i)))
        ;; The old file holds what the new one does, with the middle swapped.
        (setq i 0)
        (while (< i m2)
          (setq c (aref sub2 i))
          (unless (aref old c)
            (aset old c (ngit-blame-diff--outside
                         (+ (- (aref new c) (aref in2 c)) (aref in1 c))
                         mlim2 (> (aref in1 c) 0) (aref mid2 i) tables)))
          (setq i (1+ i)))
        (setq i 0)
        (while (< i m1)
          (setq c (aref sub1 i))
          (unless (aref other1 c)
            (aset other1 c (ngit-blame-diff--outside
                            (aref new c) mlim1 (> (aref in2 c) 0) (aref mid1 i) tables)))
          (setq i (1+ i)))
        ;; One delta entry per class that changes.
        (let ((seen (make-vector size nil)))
          (setq i 0)
          (while (< i m1)
            (setq c (aref sub1 i))
            (unless (or (aref seen c) (= (aref in1 c) (aref in2 c)))
              (aset seen c t)
              (push (cons (aref mid1 i) (- (aref in2 c) (aref in1 c))) delta))
            (setq i (1+ i)))
          (setq i 0)
          (while (< i m2)
            (setq c (aref sub2 i))
            (unless (or (aref seen c) (= (aref in1 c) (aref in2 c)))
              (aset seen c t)
              (push (cons (aref mid2 i) (- (aref in2 c) (aref in1 c))) delta))
            (setq i (1+ i))))
        (setq r1 (ngit-xdiff--cleanup sub1 m1 0 (1- m1) other1 mark1 n1))
        (setq r2 (ngit-xdiff--cleanup sub2 m2 0 (1- m2) old mark2 n2))
        (ngit-xdiff--do-diff r1 r2 mark1 mark2)
        (setq i 0)
        (while (< i m1) (aset rchg1 (+ at i 1) (aref mark1 (1+ i))) (setq i (1+ i)))
        (setq i 0)
        (while (< i m2) (aset rchg2 (+ at i 1) (aref mark2 (1+ i))) (setq i (1+ i)))))
    delta))

(defun ngit-blame-diff--reached-edge-p (reach len head tail)
  "Whether REACH came near a cut edge of a window of LEN records.
HEAD and TAIL tell whether the window leaves records of the file out."
  (or (and head (< (car reach) ngit-blame-diff--margin))
      (and tail (> (cdr reach) (- len ngit-blame-diff--margin)))))

(defun ngit-blame-diff--window (state width p before1 before2 mid1 mid2
                                      after1 after2 rest counts n1 n2 tables)
  "Return (SCRIPT . DELTA) of a window; SCRIPT is `wider' when it is too narrow.
BEFORE1, BEFORE2, AFTER1 and AFTER2 are up to WIDTH records of the old and
new file around the middles MID1 and MID2, P the number of records before
the middle and REST the number after it."
  (let* ((recs1 (vconcat before1 mid1 after1))
         (recs2 (vconcat before2 mid2 after2))
         (keys1 (ngit-blame-diff--keys state recs1))
         (keys2 (ngit-blame-diff--keys state recs2))
         (w1 (length recs1)) (w2 (length recs2))
         (classes (make-hash-table :test 'equal))
         (ha1 (ngit-blame-diff--classify keys1 classes))
         (ha2 (ngit-blame-diff--classify keys2 classes))
         (rchg1 (make-vector (+ w1 2) 0)) (rchg2 (make-vector (+ w2 2) 0))
         (xdf1 (vector w1 ha1 rchg1 recs1 (make-vector (max w1 1) -2)))
         (xdf2 (vector w2 ha2 rchg2 recs2 (make-vector (max w2 1) -2)))
         (reach1 (cons w1 0)) (reach2 (cons w2 0))
         (head (> p width)) (tail (> rest width))
         (at (length before2))
         (lo (- p at))
         (delta (ngit-blame-diff--mark-middle
                 (ngit-blame-diff--keys state mid1) (ngit-blame-diff--keys state mid2)
                 ha1 ha2 (hash-table-count classes) counts n1 n2 tables
                 rchg1 rchg2 at)))
    (let ((ngit-xdiff--compact-reach reach1))
      (ngit-xdiff--change-compact xdf1 xdf2 t))
    (let ((ngit-xdiff--compact-reach reach2))
      (ngit-xdiff--change-compact xdf2 xdf1 t))
    (if (or (ngit-blame-diff--reached-edge-p reach1 w1 head tail)
            (ngit-blame-diff--reached-edge-p reach2 w2 head tail))
        (cons 'wider delta)
      (cons (mapcar (lambda (e)
                      (vector (+ (aref e 0) lo) (+ (aref e 1) lo) (aref e 2) (aref e 3)))
                    (ngit-xdiff--build-script rchg1 w1 rchg2 w2))
            delta))))

(defun ngit-blame-diff--link (versions oldbin newbin chunks n1 delta)
  "Record version OLDBIN as reached from NEWBIN."
  (unless (gethash oldbin versions)
    (puthash oldbin (vector chunks n1 newbin delta) versions)))

(defun ngit-blame-diff (state oldbin old newbin new)
  "Return the edit script between blobs OLDBIN and NEWBIN of bytes OLD and NEW."
  (let* ((small (min (length old) (length new)))
         (cut (ngit-xdiff--tail-cut
               old (ngit-blame-diff--common-tail old new (length old) (length new) small)))
         (ea (- (length old) cut)) (eb (- (length new) cut)))
    (if (or ngit-xdiff-algorithm ngit-xdiff--whitespace-options ngit-xdiff-ignore-regexes)
        (let ((ngit-xdiff--whitespace-options
               (if (aref state 3)
                   (cons 'ignore-all-space ngit-xdiff--whitespace-options)
                 ngit-xdiff--whitespace-options)))
          (ngit-xdiff--diff-script (ngit-xdiff--split (substring old 0 ea))
                                   (ngit-xdiff--split (substring new 0 eb)) t))
      (ngit-blame-diff--fast state oldbin old newbin new ea eb))))

(defun ngit-blame-diff--fast (state oldbin old newbin new ea eb)
  "Do `ngit-blame-diff' for the files OLD up to EA and NEW up to EB."
  (let* ((versions (aref state 0))
         (vnew (or (gethash newbin versions)
                   (let ((chunks (ngit-blame-diff--scan new 0 (length new))) (n 0))
                     (dolist (c chunks) (setq n (+ n (aref c 1))))
                     (puthash newbin (vector chunks n nil nil) versions))))
         (chunks (aref vnew 0))
         ;; Records wholly equal in bytes, then those equal by key.
         (trim (ngit-blame-diff--trim old new ea eb))
         (ext (if (aref state 3)
                  (ngit-blame-diff--extend state old new trim)
                (list 0 (nth 0 trim) (nth 1 trim) (nth 0 trim) (nth 2 trim))))
         (pa (nth 1 ext)) (qa (nth 2 ext)) (pb (nth 3 ext)) (qb (nth 4 ext))
         (mid1 (ngit-xdiff--split (substring old pa qa)))
         (mid2 (ngit-xdiff--split (substring new pb qb)))
         (m1 (length mid1)) (m2 (length mid2))
         (n2 (aref vnew 1)) (n1 (+ (- n2 m2) m1))
         (p (+ (ngit-blame-diff--lines-before chunks new (nth 0 trim)) (nth 0 ext)))
         ;; The cut tail is the same in both files.
         (dropped (- n2 (ngit-blame-diff--lines-before chunks new eb)))
         (s1 (- n1 dropped)) (s2 (- n2 dropped))
         (rest (- s2 p m2))
         (old-chunks
          (and (not (gethash oldbin versions))
               (let* ((start (nth 0 trim)) (qold (nth 1 trim)) (qnew (nth 2 trim)))
                 (ngit-blame-diff--splice
                  chunks old start qnew
                  ;; Without key widening the middles are these very records.
                  (if (aref state 3) (ngit-blame-diff--count-lines new start qnew) m2)
                  qold
                  (if (aref state 3) (ngit-blame-diff--count-lines old start qold) m1))))))
    (if (or (and (= m1 0) (= m2 0)) (= s1 0) (= s2 0))
        (let ((delta nil))
          (dotimes (i m1) (push (cons (ngit-blame-diff--key state (aref mid1 i)) -1) delta))
          (dotimes (i m2) (push (cons (ngit-blame-diff--key state (aref mid2 i)) 1) delta))
          (ngit-blame-diff--link versions oldbin newbin old-chunks n1 delta)
          (cond ((and (= m1 0) (= m2 0)) nil)
                ((= s1 0) (list (vector 0 0 0 s2)))
                (t (list (vector 0 0 s1 0)))))
      (let ((counts (and (> m1 0) (> m2 0)
                         (ngit-blame-diff--counts state newbin new)))
            (tables (and (> m1 0) (> m2 0) (< eb (length new))
                         (ngit-blame-diff--cut-tables state chunks new eb)))
            (width ngit-blame-diff--window)
            (result (cons 'wider nil)))
        (while (eq (car result) 'wider)
          (let* ((from (ngit-blame-diff--offset chunks new (max 0 (- p width))))
                 (to (ngit-blame-diff--offset chunks new (+ p m2 (min width rest))))
                 (before2 (ngit-xdiff--split (substring new from pb)))
                 (after2 (ngit-xdiff--split (substring new qb to)))
                 (before1 before2) (after1 after2))
            (when (aref state 3)
              ;; The common parts may differ in whitespace.
              (let ((i pa) (j qa))
                (dotimes (_ (length before2)) (setq i (ngit-blame-diff--back old i)))
                (dotimes (_ (length after2)) (setq j (ngit-blame-diff--next old j ea)))
                (setq before1 (ngit-xdiff--split (substring old i pa))
                      after1 (ngit-xdiff--split (substring old qa j)))))
            (setq result (ngit-blame-diff--window
                          state width p before1 before2 mid1 mid2 after1 after2
                          rest counts s1 s2 tables)
                  ;; A window that covers both ends cannot be too narrow.
                  width (* width 8))))
        (ngit-blame-diff--link versions oldbin newbin old-chunks n1 (cdr result))
        (car result)))))

;;;; Line ranges

;; A range is (FINAL SOURCE COUNT): COUNT consecutive lines of the final
;; file and where they are in the version being blamed.

(defun ngit-blame-diff-ranges (lines)
  "Turn LINES, (FINAL . SOURCE) conses in final order, into ranges."
  (let ((acc nil) (last nil))
    (dolist (line lines)
      (if (and last
               (= (car line) (+ (car last) (nth 2 last)))
               (= (cdr line) (+ (nth 1 last) (nth 2 last))))
          (setcar (nthcdr 2 last) (1+ (nth 2 last)))
        (setq last (list (car line) (cdr line) 1))
        (push last acc)))
    (nreverse acc)))

(defun ngit-blame-diff-normalize (ranges)
  "Sort RANGES by source line and join neighbors."
  (let ((acc nil) (last nil))
    (dolist (r (sort (copy-sequence ranges) (lambda (x y) (< (nth 1 x) (nth 1 y)))))
      (if (and last
               (= (car r) (+ (car last) (nth 2 last)))
               (= (nth 1 r) (+ (nth 1 last) (nth 2 last))))
          (setq last (list (car last) (nth 1 last) (+ (nth 2 last) (nth 2 r))))
        (when last (push last acc))
        (setq last r)))
    (when last (push last acc))
    (nreverse acc)))

(defun ngit-blame-diff-pass (ranges script)
  "Split RANGES, sorted by source, by SCRIPT.
Return (PASSED . REMAIN): the unchanged lines with their old positions and
the lines this version introduced."
  (let ((passed nil) (remain nil) (edits script) (delta 0))
    (dolist (range ranges)
      (let* ((final (car range)) (cur (nth 1 range)) (end (+ cur (nth 2 range))))
        ;; Ranges ascend, so edits ending before this one are done with.
        (while (and edits (<= (+ (aref (car edits) 1) (aref (car edits) 3)) cur))
          (let ((e (pop edits)))
            (setq delta (- (+ (aref e 0) (aref e 2)) (+ (aref e 1) (aref e 3))))))
        (let ((rest edits) (d delta))
          (while (< cur end)
            (let* ((e (car rest))
                   (from (if e (aref e 1) end))
                   (to (if e (+ from (aref e 3)) end))
                   k)
              (cond ((< cur from)
                     (setq k (- (min end from) cur))
                     (push (list final (+ cur d) k) passed))
                    ((< cur to)
                     (setq k (- (min end to) cur))
                     (push (list final cur k) remain))
                    (t
                     (setq k 0 rest (cdr rest)
                           d (- (+ (aref e 0) (aref e 2)) to))))
              (setq cur (+ cur k) final (+ final k)))))))
    (cons (nreverse passed) (nreverse remain))))

(provide 'ngit-blame-diff)
;;; ngit-blame-diff.el ends here
