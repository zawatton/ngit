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
;;   off; line counts of the cut part come from tables per chunk.
;; - Each record is interned once per run as a number.  A version is a list
;;   of immutable chunks holding those numbers.  The chunks of a new version
;;   are those of its neighbor wherever the bytes are found again, so only
;;   the lines between shared chunks are split and hashed.
;; - With -w, records compare by the number of a key without whitespace while
;;   compaction scores the original lines, as git does.
;; - xdl_cleanup_records needs the occurrences of each middle record in the
;;   other whole file.  Two count vectors, one for the old and one for the new
;;   side, are moved from version to version by the unshared chunks only.
;; - Change compaction runs on a window around the middle.  A group reaching
;;   near a window edge restarts with a larger window and finally with the
;;   whole file, so the result is that of the whole file.

;;; Code:

(require 'ngit-xdiff)

(defconst ngit-blame-diff--block 32768)
(defconst ngit-blame-diff--chunk 64
  "Lines per chunk.  Larger chunks make files below a thousand lines slower.")
(defconst ngit-blame-diff--window 100 "Context records of the first window.")
(defconst ngit-blame-diff--margin 30
  "Distance a group must keep from a window edge.
The indent heuristic looks at up to 20 blank lines and one more on each
side of a split.")

;; A version is [CHUNKS NREC].  A chunk is [BYTES LINES RAWS KEYS COUNTS MARK]:
;; RAWS and KEYS are vectors of record and key numbers (one object without -w),
;; COUNTS is nil or a table KEY -> occurrences, MARK is zero except while the
;; counts move.  A state is [VERSIONS RECORDS KEYWORDS STRINGS KEYOF NRAW NKEY
;; NEW-HELD NEW-COUNTS OLD-HELD OLD-COUNTS PRESENT SEEN STAMP KEPT SCRATCH]:
;; RECORDS maps record to number and STRINGS back, KEYWORDS maps -w key to
;; number (nil without -w), KEYOF the record number to it.  NEW-COUNTS counts
;; the keys of the chunk list NEW-HELD, OLD-COUNTS those of OLD-HELD.  PRESENT
;; and SEEN are scratch vectors by key, valid where they equal STAMP, and
;; KEPT holds a shortened count where SEEN is valid.

(defconst ngit-blame-diff--search 65536
  "Bytes beyond its own length in which a neighbor's chunk is looked for.")
(defconst ngit-blame-diff--tiny 16 "Chunks below this many lines are joined.")

(defun ngit-blame-diff-state (&optional ignore-space)
  "Return an empty state for one blame run, IGNORE-SPACE for -w."
  (vector (make-hash-table :test 'equal) (make-hash-table :test 'equal)
          (and ignore-space (make-hash-table :test 'equal))
          (make-vector 1024 nil) (make-vector 1024 0) 0 0
          nil (make-vector 1024 0) nil (make-vector 1024 0)
          (make-vector 1024 0) (make-vector 1024 0) 0
          (make-vector 1024 0) (make-vector ngit-blame-diff--chunk 0)))

(defun ngit-blame-diff--grow (v n)
  "Return V, or a zero-filled copy of at least N elements when it is shorter."
  (if (<= n (length v))
      v
    (vconcat v (make-vector (max (length v) (- n (length v))) 0))))

(defun ngit-blame-diff--intern (state rec)
  "Number the new record REC and its key under STATE."
  (let* ((id (aref state 5)) (keywords (aref state 2)) (key id))
    (puthash rec id (aref state 1))
    (aset state 5 (1+ id))
    (aset state 3 (ngit-blame-diff--grow (aref state 3) (1+ id)))
    (aset (aref state 3) id rec)
    (if (not keywords)
        (aset state 6 (1+ id))
      (let ((norm (let ((ngit-xdiff--whitespace-options '(ignore-all-space)))
                    (ngit-xdiff--record-key rec))))
        (setq key (gethash norm keywords))
        (unless key
          (setq key (aref state 6))
          (puthash norm key keywords)
          (aset state 6 (1+ key)))
        (aset state 4 (ngit-blame-diff--grow (aref state 4) (1+ id)))
        (aset (aref state 4) id key)))
    id))

;;;; Chunks

(defun ngit-blame-diff--chunk-of (state bytes lines raws)
  "Return a chunk of BYTES bytes and LINES records numbered RAWS."
  (let ((keys raws))
    (when (aref state 2)
      (let ((keyof (aref state 4)) (i 0))
        (setq keys (make-vector lines 0))
        (while (< i lines)
          (aset keys i (aref keyof (aref raws i)))
          (setq i (1+ i)))))
    (vector bytes lines raws keys nil 0)))

(defun ngit-blame-diff--scan (state s start end)
  "Return the chunks of the records of S between START and END."
  (let ((records (aref state 1)) (raws (aref state 15))
        (chunks nil) (from start) (i start) (n 0))
    (while (< i end)
      (let* ((next (ngit-blame-diff--next s i end))
             (rec (substring s i next)))
        (aset raws n (or (gethash rec records) (ngit-blame-diff--intern state rec)))
        (setq i next n (1+ n))
        (when (or (= n ngit-blame-diff--chunk) (= i end))
          (push (ngit-blame-diff--chunk-of state (- i from) n (ngit-xdiff--subvec raws 0 n))
                chunks)
          (setq from i n 0))))
    (nreverse chunks)))

(defun ngit-blame-diff--join (state chunks)
  "Join tiny neighbors in CHUNKS so that their number stays bounded."
  (let ((acc nil))
    (dolist (c chunks)
      (let ((last (car acc)))
        (if (and last
                 (or (< (aref last 1) ngit-blame-diff--tiny)
                     (< (aref c 1) ngit-blame-diff--tiny))
                 (<= (+ (aref last 1) (aref c 1)) (* 2 ngit-blame-diff--chunk)))
            (let ((raws (vconcat (aref last 2) (aref c 2))))
              (setcar acc (vector (+ (aref last 0) (aref c 0))
                                  (+ (aref last 1) (aref c 1))
                                  raws
                                  (if (aref state 2) (vconcat (aref last 3) (aref c 3)) raws)
                                  nil 0)))
          (push c acc))))
    (nreverse acc)))

(defun ngit-blame-diff--fits (needle old i end)
  "Whether the chunk text NEEDLE stands as whole records at I of OLD below END."
  (let ((len (length needle)))
    (and (<= (+ i len) end)
         (ngit-blame-diff--line-start-p old i)
         (or (= (aref needle (1- len)) ?\n) (= (+ i len) (length old)))
         (string= needle (substring old i (+ i len))))))

(defun ngit-blame-diff--find (needle old pos guess end)
  "Return where in [POS,END) of OLD the chunk text NEEDLE is found, or nil.
GUESS is where it stands if nothing before it changed its distance from the
end of the file."
  (cond
   ((ngit-blame-diff--fits needle old pos end) pos)
   ((and (> guess pos) (ngit-blame-diff--fits needle old guess end)) guess)
   (t (let ((window (substring old pos (min end (+ pos (length needle)
                                                   ngit-blame-diff--search))))
            (from 0) (found nil) i)
        (while (and (not found) (setq i (string-search needle window from)))
          (if (ngit-blame-diff--fits needle old (+ pos i) end)
              (setq found (+ pos i))
            (setq from (1+ i))))
        found))))

(defun ngit-blame-diff--resync (state chunks new old p qa qb)
  "Return the chunks of OLD, sharing what it can of CHUNKS of NEW.
The files are equal before P, and OLD from QA equals NEW from QB."
  (let ((at 0) (out nil) (middle nil) (shift (- qa qb)))
    (while (and chunks (<= (+ at (aref (car chunks) 0)) p))
      (setq at (+ at (aref (car chunks) 0)))
      (push (car chunks) out)
      (setq chunks (cdr chunks)))
    (let ((pos at))
      (while (and chunks (< at qb))
        (push (cons at (car chunks)) middle)
        (setq at (+ at (aref (car chunks) 0)) chunks (cdr chunks)))
      (let ((end (if chunks (+ at shift) (length old))))
        (dolist (m (nreverse middle))
          (when (< pos end)
            (let* ((off (car m)) (len (aref (cdr m) 0))
                   (needle (substring new off (+ off len)))
                   (i (ngit-blame-diff--find needle old pos (+ off shift) end)))
              (when i
                (dolist (c (ngit-blame-diff--scan state old pos i)) (push c out))
                (push (cdr m) out)
                (setq pos (+ i len))))))
        (dolist (c (ngit-blame-diff--scan state old pos end)) (push c out))))
    (ngit-blame-diff--join state (nconc (nreverse out) chunks))))

(defun ngit-blame-diff--version (chunks)
  "Return the version of CHUNKS."
  (let ((n 0))
    (dolist (c chunks) (setq n (+ n (aref c 1))))
    (vector chunks n)))

(defun ngit-blame-diff--slice (chunks from to field)
  "Return the FIELD numbers of the records FROM below TO of CHUNKS."
  (let ((out (make-vector (- to from) 0)) (at 0) (k 0))
    (while (and chunks (< at to))
      (let* ((c (car chunks)) (n (aref c 1)))
        (when (> (+ at n) from)
          (let ((v (aref c field)) (i (max 0 (- from at))) (end (min n (- to at))))
            (while (< i end)
              (aset out k (aref v i))
              (setq i (1+ i) k (1+ k)))))
        (setq at (+ at n) chunks (cdr chunks))))
    out))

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

(defun ngit-blame-diff--trim (a b ea eb tail)
  "Return (P QA QB) for the files A up to EA and B up to EB.
Their bytes differ only in the records in [P,QA) and [P,QB).  TAIL is the
number of equal bytes before EA and EB."
  (let* ((n (min ea eb))
         (d (ngit-blame-diff--first-difference a b n)))
    (if (and (= d ea) (= d eb))
        (list ea ea eb)
      (let ((p d))
        (while (not (ngit-blame-diff--line-start-p a p)) (setq p (1- p)))
        (let ((q (- ea (min tail (- n p)))))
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

(defun ngit-blame-diff--count-lines (s at end)
  "Return the number of records of S between AT and END."
  (let ((n 0))
    (while (< at end)
      (setq at (ngit-blame-diff--next s at end) n (1+ n)))
    n))

;;;; Line numbers

(defun ngit-blame-diff--lines-before (chunks s pos)
  "Return the number of records of S before the record start POS."
  (let ((at 0) (lines 0))
    (while (and chunks (<= (+ at (aref (car chunks) 0)) pos))
      (setq at (+ at (aref (car chunks) 0)) lines (+ lines (aref (car chunks) 1))
            chunks (cdr chunks)))
    (+ lines (ngit-blame-diff--count-lines s at pos))))

;;;; Record counts of the whole file

(defun ngit-blame-diff--move (state slot chunks)
  "Return the counts in SLOT of STATE moved to count the version CHUNKS."
  (let ((held (aref state slot))
        (counts (ngit-blame-diff--grow (aref state (1+ slot)) (aref state 6))))
    (dolist (c held) (aset c 5 (1- (aref c 5))))
    (dolist (c chunks) (aset c 5 (1+ (aref c 5))))
    ;; Shared chunks cancel; a chunk may stand in a version more than once.
    (dolist (list (list held chunks))
      (dolist (c list)
        (let ((times (aref c 5)))
          (unless (= times 0)
            (let ((keys (aref c 3)) (n (aref c 1)) (i 0))
              (while (< i n)
                (let ((k (aref keys i)))
                  (aset counts k (+ (aref counts k) times)))
                (setq i (1+ i))))
            (aset c 5 0)))))
    (aset state slot chunks)
    (aset state (1+ slot) counts)))

(defun ngit-blame-diff--table (keys from)
  "Return a table of the counts of the numbers in KEYS from index FROM on."
  (let ((table (make-hash-table :test 'eq)) (i from) (n (length keys)))
    (while (< i n)
      (let ((k (aref keys i)))
        (puthash k (1+ (gethash k table 0)) table))
      (setq i (1+ i)))
    table))

(defun ngit-blame-diff--cut-tables (chunks from)
  "Return tables counting the records of CHUNKS from record FROM on."
  (let ((at 0) (tables nil))
    (dolist (c chunks)
      (let ((end (+ at (aref c 1))))
        (cond ((<= end from))
              ((< at from) (push (ngit-blame-diff--table (aref c 3) (- from at)) tables))
              (t (push (or (aref c 4) (aset c 4 (ngit-blame-diff--table (aref c 3) 0)))
                       tables)))
        (setq at end)))
    tables))

(defun ngit-blame-diff--discard (state keys dstart dend counts other from to total tables rchg)
  "Do `ngit-xdiff--cleanup' for the middle of KEYS from DSTART to DEND.
COUNTS counts the other whole file, TABLES its cut tail, so that their
difference counts it as shortened.  Its middle is OTHER from FROM below TO.
TOTAL is the record count of the shortened file of KEYS."
  (let ((mlim (ngit-xdiff--mlim total))
        (dis (make-vector (1+ (length keys)) 0))
        (i dstart) c nm)
    (if (not tables)
        (while (<= i dend)
          (setq nm (aref counts (aref keys i)))
          (aset dis i (cond ((= nm 0) 0) ((>= nm mlim) 2) (t 1)))
          (setq i (1+ i)))
      (let* ((stamp (1+ (aref state 13)))
             (size (aref state 6))
             (present (ngit-blame-diff--grow (aref state 11) size))
             (seen (ngit-blame-diff--grow (aref state 12) size))
             (kept (ngit-blame-diff--grow (aref state 14) size))
             (j from))
        (aset state 11 present)
        (aset state 12 seen)
        (aset state 13 stamp)
        (aset state 14 kept)
        (while (< j to)
          (aset present (aref other j) stamp)
          (setq j (1+ j)))
        (while (<= i dend)
          (setq c (aref keys i) nm (aref counts c))
          ;; The cut tail cannot matter for a record that stays in the
          ;; middle of the other file and is rare enough with the tail.
          (when (and (> nm 0) (or (>= nm mlim) (/= (aref present c) stamp)))
            (if (= (aref seen c) stamp)
                (setq nm (aref kept c))
              (dolist (table tables)
                (setq nm (- nm (gethash c table 0))))
              (aset seen c stamp)
              (aset kept c nm)))
          (aset dis i (cond ((= nm 0) 0) ((>= nm mlim) 2) (t 1)))
          (setq i (1+ i)))))
    (ngit-xdiff--discard keys dis dstart dend rchg)))

;;;; The diff of one window

(defun ngit-blame-diff--mark-middle (state keys1 keys2 at end1 end2 n1 n2
                                          tables rchg1 rchg2)
  "Mark in RCHG1 and RCHG2 the changes of the middles of a window.
KEYS1 and KEYS2 are the key numbers of the old and new window records; the
middles run from AT below END1 and END2.  TABLES count the cut tail and N1
and N2 are the record counts of the shortened files.  The count vectors of
STATE hold the two whole files."
  (if (or (= at end1) (= at end2))
      (let ((i at))
        (while (< i end1) (aset rchg1 (1+ i) 1) (setq i (1+ i)))
        (setq i at)
        (while (< i end2) (aset rchg2 (1+ i) 1) (setq i (1+ i))))
    (let ((r1 (ngit-blame-diff--discard
               state keys1 at (1- end1) (aref state 8) keys2 at end2 n1 tables rchg1))
          (r2 (ngit-blame-diff--discard
               state keys2 at (1- end2) (aref state 10) keys1 at end1 n2 tables rchg2)))
      (ngit-xdiff--do-diff r1 r2 rchg1 rchg2))))

(defun ngit-blame-diff--reached-edge-p (reach len head tail)
  "Whether REACH came near a cut edge of a window of LEN records.
HEAD and TAIL tell whether the window leaves records of the file out."
  (or (and head (< (car reach) ngit-blame-diff--margin))
      (and tail (> (cdr reach) (- len ngit-blame-diff--margin)))))

(defun ngit-blame-diff--window (state width chunks1 chunks2 p qa qb rest s1 s2 tables)
  "Return the edit script of a window, or `wider' when it is too narrow.
CHUNKS1 and CHUNKS2 are the old and new versions, P the number of records
equal in bytes before the middle, which ends before record QA and QB of
each, REST the number after it, S1 and S2 the record counts of the shortened
files.  The head and tail are first widened by records with equal keys."
  (let* ((lo (- p (min p width)))
         (after (min width rest))
         (ha1 (ngit-blame-diff--slice chunks1 lo (+ qa after) 3))
         (ha2 (ngit-blame-diff--slice chunks2 lo (+ qb after) 3))
         (recs1 (if (aref state 2) (ngit-blame-diff--slice chunks1 lo (+ qa after) 2) ha1))
         (recs2 (if (aref state 2) (ngit-blame-diff--slice chunks2 lo (+ qb after) 2) ha2))
         (w1 (length ha1)) (w2 (length ha2))
         (rchg1 (make-vector (+ w1 2) 0)) (rchg2 (make-vector (+ w2 2) 0))
         (xdf1 (vector w1 ha1 rchg1 recs1 (make-vector (max w1 1) -2)))
         (xdf2 (vector w2 ha2 rchg2 recs2 (make-vector (max w2 1) -2)))
         (reach1 (cons w1 0)) (reach2 (cons w2 0))
         (at (- p lo)) (end1 (- qa lo)) (end2 (- qb lo))
         head tail
         (ngit-xdiff--record-strings (aref state 3)))
    ;; As xdl_trim_ends, head first.
    (while (and (< at end1) (< at end2) (eq (aref ha1 at) (aref ha2 at)))
      (setq at (1+ at)))
    (while (and (< at end1) (< at end2)
                (eq (aref ha1 (1- end1)) (aref ha2 (1- end2))))
      (setq end1 (1- end1) end2 (1- end2)))
    (setq head (> lo 0) tail (> rest width))
    (ngit-blame-diff--mark-middle state ha1 ha2 at end1 end2 s1 s2 tables
                                  rchg1 rchg2)
    (let ((ngit-xdiff--compact-reach reach1))
      (ngit-xdiff--change-compact xdf1 xdf2 t))
    (let ((ngit-xdiff--compact-reach reach2))
      (ngit-xdiff--change-compact xdf2 xdf1 t))
    (if (or (ngit-blame-diff--reached-edge-p reach1 w1 head tail)
            (ngit-blame-diff--reached-edge-p reach2 w2 head tail))
        'wider
      (mapcar (lambda (e)
                (vector (+ (aref e 0) lo) (+ (aref e 1) lo) (aref e 2) (aref e 3)))
              (ngit-xdiff--build-script rchg1 w1 rchg2 w2)))))

(defun ngit-blame-diff (state oldbin old newbin new)
  "Return the edit script between blobs OLDBIN and NEWBIN of bytes OLD and NEW."
  (let* ((small (min (length old) (length new)))
         (tail (ngit-blame-diff--common-tail old new (length old) (length new) small))
         (cut (ngit-xdiff--tail-cut old tail))
         (ea (- (length old) cut)) (eb (- (length new) cut)))
    (if (or ngit-xdiff-algorithm ngit-xdiff--whitespace-options ngit-xdiff-ignore-regexes)
        (let ((ngit-xdiff--whitespace-options
               (if (aref state 2)
                   (cons 'ignore-all-space ngit-xdiff--whitespace-options)
                 ngit-xdiff--whitespace-options)))
          (ngit-xdiff--diff-script (ngit-xdiff--split (substring old 0 ea))
                                   (ngit-xdiff--split (substring new 0 eb)) t))
      (ngit-blame-diff--fast state oldbin old newbin new ea eb (- tail cut)))))

(defun ngit-blame-diff--fast (state oldbin old newbin new ea eb tail)
  "Do `ngit-blame-diff' for the files OLD up to EA and NEW up to EB.
TAIL is the number of equal bytes before EA and EB."
  (let* ((versions (aref state 0))
         (vnew (or (gethash newbin versions)
                   (puthash newbin
                            (ngit-blame-diff--version
                             (ngit-blame-diff--scan state new 0 (length new)))
                            versions)))
         (chunks (aref vnew 0))
         ;; Records wholly equal in bytes.
         (trim (ngit-blame-diff--trim old new ea eb tail))
         (start (nth 0 trim))
         (vold (or (gethash oldbin versions)
                   (puthash oldbin
                            (ngit-blame-diff--version
                             (ngit-blame-diff--resync
                                    state chunks new old start (nth 1 trim) (nth 2 trim)))
                            versions)))
         (chunks1 (aref vold 0))
         (n1 (aref vold 1)) (n2 (aref vnew 1))
         (p (ngit-blame-diff--lines-before chunks new start))
         (qb (ngit-blame-diff--lines-before chunks new (nth 2 trim)))
         (qa (- n1 (- n2 qb)))
         ;; The cut tail is the same in both files.
         (dropped (- n2 (ngit-blame-diff--lines-before chunks new eb)))
         (s1 (- n1 dropped)) (s2 (- n2 dropped)))
    (cond
     ((and (= p qa) (= p qb)) nil)
     ((= s1 0) (list (vector 0 0 0 s2)))
     ((= s2 0) (list (vector 0 0 s1 0)))
     (t
      (let ((tables nil) (width ngit-blame-diff--window) (result 'wider))
        (when (and (< p qa) (< p qb))
          (ngit-blame-diff--move state 7 chunks)
          (ngit-blame-diff--move state 9 chunks1)
          (when (< s2 n2)
            (setq tables (ngit-blame-diff--cut-tables chunks s2))))
        (while (eq result 'wider)
          (setq result (ngit-blame-diff--window
                        state width chunks1 chunks p qa qb (- s2 qb) s1 s2 tables)
                ;; A window that covers both ends cannot be too narrow.
                width (* width 8)))
        result)))))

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
