;;; nl-xdiff.el --- Line diff of two strings, exactly as git's  -*- lexical-binding: t; -*-

;; Version: 0.1.0

;;; Commentary:

;; The default line diff of git 2.47 (xdiff's xprepare.c, xdiffi.c and
;; xemit.c): Myers algorithm, indent heuristic, no inter-hunk context and
;; the default function-name matcher.  Derived from git's xdiff, which is
;; based on LibXDiff by Davide Libenzi (LGPL-2.1-or-later).  Only plain
;; Emacs Lisp is needed; on NeLisp on x86-64 Linux the marking of changed
;; lines runs as machine code when `nl-xdiff-code' is on the load path.
;;
;; Public functions: `nl-xdiff-changes', `nl-xdiff-unified',
;; `nl-xdiff-stat' and `nl-xdiff-native-p'.  Inputs are unibyte strings.
;;
;; Representation notes:
;; - A record is one line including its trailing "\n" (the last line may
;;   lack it), exactly as xdiff stores records.
;; - Records are classified into equality classes (`ha' = class index).
;; - `rchg' vectors have one slot of padding on each side: C index I is
;;   stored at vector index (1+ I), so rchg[-1] and rchg[nrec] read 0.
;; - Myers kvdf/kvdb arrays are vectors addressed with offset KOFF.

;;; Code:

(declare-function ptr-call "ext:nelisp")
(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-read-u32 "ext:nelisp")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")
(declare-function syscall-direct "ext:nelisp")

(define-error 'nl-xdiff-error "Line diff error")


(defconst nl-xdiff--max-eqlimit 1024)
(defconst nl-xdiff--simscan-window 100)
(defconst nl-xdiff--kpdis-run 4)
(defconst nl-xdiff--max-cost-min 256)
(defconst nl-xdiff--heur-min-cost 256)
(defconst nl-xdiff--snake-cnt 20)
(defconst nl-xdiff--k-heur 4)
(defconst nl-xdiff--line-max most-positive-fixnum)

(defconst nl-xdiff--max-indent 200)
(defconst nl-xdiff--max-blanks 20)
(defconst nl-xdiff--indent-max-sliding 100)
(defconst nl-xdiff--func-buf-size 80)

;;;; Line splitting and classification (xprepare.c)

(defun nl-xdiff--split (s)
  "Split unibyte string S into a vector of records, newline included."
  (let ((n (length s)) (start 0) (acc nil) i)
    (while (and (< start n) (setq i (string-search "\n" s start)))
      (setq acc (cons (substring s start (1+ i)) acc))
      (setq start (1+ i)))
    (when (< start n)
      (setq acc (cons (substring s start) acc)))
    (vconcat (nreverse acc))))

(defun nl-xdiff--bogosqrt (n)
  "Integer square-root approximation from xutils.c."
  (let ((i 1))
    (while (> n 0)
      (setq i (* i 2))
      (setq n (/ n 4)))
    i))

(defun nl-xdiff--clean-mmatch (dis i s e)
  "Port of xdl_clean_mmatch."
  (let ((r 1) (rdis0 0) (rpdis0 1) (rdis1 0) (rpdis1 1) (stop nil) v)
    (when (> (- i s) nl-xdiff--simscan-window)
      (setq s (- i nl-xdiff--simscan-window)))
    (when (> (- e i) nl-xdiff--simscan-window)
      (setq e (+ i nl-xdiff--simscan-window)))
    (while (and (not stop) (>= (- i r) s))
      (setq v (aref dis (- i r)))
      (cond ((eq v 0) (setq rdis0 (1+ rdis0)))
            ((eq v 2) (setq rpdis0 (1+ rpdis0)))
            (t (setq stop t)))
      (setq r (1+ r)))
    (if (= rdis0 0)
        nil
      (setq r 1 stop nil)
      (while (and (not stop) (<= (+ i r) e))
        (setq v (aref dis (+ i r)))
        (cond ((eq v 0) (setq rdis1 (1+ rdis1)))
              ((eq v 2) (setq rpdis1 (1+ rpdis1)))
              (t (setq stop t)))
        (setq r (1+ r)))
      (if (= rdis1 0)
          nil
        (setq rdis1 (+ rdis1 rdis0))
        (setq rpdis1 (+ rpdis1 rpdis0))
        (< (* rpdis1 nl-xdiff--kpdis-run) (+ rpdis1 rdis1))))))

(defun nl-xdiff--cleanup (ha nrec dstart dend other-cnt rchg &optional total)
  "Port of one half of xdl_cleanup_records.
HA is the full class vector, OTHER-CNT the class counts of the other file.
Mark discarded records in RCHG and return (RINDEX . RHA) vectors.
TOTAL is the record count of the whole file when HA holds only a part."
  (let ((mlim (nl-xdiff--mlim (or total nrec)))
        (dis (make-vector (+ nrec 1) 0))
        (i dstart) nm)
    (while (<= i dend)
      (setq nm (aref other-cnt (aref ha i)))
      (aset dis i (cond ((= nm 0) 0) ((>= nm mlim) 2) (t 1)))
      (setq i (1+ i)))
    (nl-xdiff--discard ha dis dstart dend rchg)))

(defun nl-xdiff--mlim (total)
  "Return the count from which a record of TOTAL records matches too often."
  (min (nl-xdiff--bogosqrt total) nl-xdiff--max-eqlimit))

(defun nl-xdiff--discard (ha dis dstart dend rchg)
  "Finish `nl-xdiff--cleanup' for HA from DSTART to DEND.
DIS holds 0 for a record the other file lacks, 2 for one it has too often
and else 1."
  (let ((i dstart) (nreff 0) d
        (rindex (make-vector (max 0 (1+ (- dend dstart))) 0))
        (rha (make-vector (max 0 (1+ (- dend dstart))) 0)))
    (while (<= i dend)
      (setq d (aref dis i))
      (if (or (eq d 1)
              (and (eq d 2)
                   (not (nl-xdiff--clean-mmatch dis i dstart dend))))
          (progn
            (aset rindex nreff i)
            (aset rha nreff (aref ha i))
            (setq nreff (1+ nreff)))
        (aset rchg (1+ i) 1))
      (setq i (1+ i)))
    (cons (if (= nreff (length rindex)) rindex (nl-xdiff--subvec rindex 0 nreff))
          (if (= nreff (length rha)) rha (nl-xdiff--subvec rha 0 nreff)))))

(defun nl-xdiff--subvec (v from to)
  "Return a fresh vector of the elements of V from FROM below TO.
NeLisp's `substring' is much slower than this for vectors."
  (let* ((n (- to from)) (r (make-vector n 0)) (i 0))
    (while (< i n)
      (aset r i (aref v (+ from i)))
      (setq i (1+ i)))
    r))

;;;; Myers diff (xdiffi.c)

(defvar nl-xdiff--kvdf nil)
(defvar nl-xdiff--kvdb nil)
(defvar nl-xdiff--koff 0)
(defvar nl-xdiff--mxcost 0)

(defun nl-xdiff--split-point (ha1 off1 lim1 ha2 off2 lim2 need-min)
  "Port of xdl_split.  Return [I1 I2 MIN-LO MIN-HI]."
  (let* ((kvdf nl-xdiff--kvdf) (kvdb nl-xdiff--kvdb) (ko nl-xdiff--koff)
         (dmin (- off1 lim2)) (dmax (- lim1 off2))
         (fmid (- off1 off2)) (bmid (- lim1 lim2))
         (odd (= 1 (logand (- fmid bmid) 1)))
         (fmin fmid) (fmax fmid) (bmin bmid) (bmax bmid)
         (snake nl-xdiff--snake-cnt)
         (ec 1) got-snake d i1 i2 prev1 best dd v k found)
    (aset kvdf (+ fmid ko) off1)
    (aset kvdb (+ bmid ko) lim1)
    (catch 'done
      (while t
        (setq got-snake nil)
        ;; Forward pass.
        (if (> fmin dmin)
            (progn (setq fmin (1- fmin)) (aset kvdf (+ fmin -1 ko) -1))
          (setq fmin (1+ fmin)))
        (if (< fmax dmax)
            (progn (setq fmax (1+ fmax)) (aset kvdf (+ fmax 1 ko) -1))
          (setq fmax (1- fmax)))
        (setq d fmax)
        (while (>= d fmin)
          (if (>= (aref kvdf (+ d -1 ko)) (aref kvdf (+ d 1 ko)))
              (setq i1 (1+ (aref kvdf (+ d -1 ko))))
            (setq i1 (aref kvdf (+ d 1 ko))))
          (setq prev1 i1)
          (setq i2 (- i1 d))
          (while (and (< i1 lim1) (< i2 lim2)
                      (eq (aref ha1 i1) (aref ha2 i2)))
            (setq i1 (1+ i1) i2 (1+ i2)))
          (when (> (- i1 prev1) snake)
            (setq got-snake t))
          (aset kvdf (+ d ko) i1)
          (when (and odd (<= bmin d) (<= d bmax) (<= (aref kvdb (+ d ko)) i1))
            (throw 'done (vector i1 i2 t t)))
          (setq d (- d 2)))
        ;; Backward pass.
        (if (> bmin dmin)
            (progn (setq bmin (1- bmin))
                   (aset kvdb (+ bmin -1 ko) nl-xdiff--line-max))
          (setq bmin (1+ bmin)))
        (if (< bmax dmax)
            (progn (setq bmax (1+ bmax))
                   (aset kvdb (+ bmax 1 ko) nl-xdiff--line-max))
          (setq bmax (1- bmax)))
        (setq d bmax)
        (while (>= d bmin)
          (if (< (aref kvdb (+ d -1 ko)) (aref kvdb (+ d 1 ko)))
              (setq i1 (aref kvdb (+ d -1 ko)))
            (setq i1 (1- (aref kvdb (+ d 1 ko)))))
          (setq prev1 i1)
          (setq i2 (- i1 d))
          (while (and (> i1 off1) (> i2 off2)
                      (eq (aref ha1 (1- i1)) (aref ha2 (1- i2))))
            (setq i1 (1- i1) i2 (1- i2)))
          (when (> (- prev1 i1) snake)
            (setq got-snake t))
          (aset kvdb (+ d ko) i1)
          (when (and (not odd) (<= fmin d) (<= d fmax) (<= i1 (aref kvdf (+ d ko))))
            (throw 'done (vector i1 i2 t t)))
          (setq d (- d 2)))
        (unless need-min
          ;; Heuristic: look for a good snake when the cost grows.
          (when (and got-snake (> ec nl-xdiff--heur-min-cost))
            (setq best 0 found nil)
            (setq d fmax)
            (while (>= d fmin)
              (setq dd (if (> d fmid) (- d fmid) (- fmid d)))
              (setq i1 (aref kvdf (+ d ko)))
              (setq i2 (- i1 d))
              (setq v (- (+ (- i1 off1) (- i2 off2)) dd))
              (when (and (> v (* nl-xdiff--k-heur ec)) (> v best)
                         (<= (+ off1 snake) i1) (< i1 lim1)
                         (<= (+ off2 snake) i2) (< i2 lim2))
                (setq k 1)
                (catch 'brk
                  (while (eq (aref ha1 (- i1 k)) (aref ha2 (- i2 k)))
                    (when (= k snake)
                      (setq best v found (vector i1 i2 t nil))
                      (throw 'brk nil))
                    (setq k (1+ k)))))
              (setq d (- d 2)))
            (when (> best 0)
              (throw 'done found))
            (setq best 0)
            (setq d bmax)
            (while (>= d bmin)
              (setq dd (if (> d bmid) (- d bmid) (- bmid d)))
              (setq i1 (aref kvdb (+ d ko)))
              (setq i2 (- i1 d))
              (setq v (- (+ (- lim1 i1) (- lim2 i2)) dd))
              (when (and (> v (* nl-xdiff--k-heur ec)) (> v best)
                         (< off1 i1) (<= i1 (- lim1 snake))
                         (< off2 i2) (<= i2 (- lim2 snake)))
                (setq k 0)
                (catch 'brk
                  (while (eq (aref ha1 (+ i1 k)) (aref ha2 (+ i2 k)))
                    (when (= k (1- snake))
                      (setq best v found (vector i1 i2 nil t))
                      (throw 'brk nil))
                    (setq k (1+ k)))))
              (setq d (- d 2)))
            (when (> best 0)
              (throw 'done found)))
          ;; Cost limit reached: take the furthest reaching path.
          (when (>= ec nl-xdiff--mxcost)
            (let ((fbest -1) (fbest1 -1)
                  (bbest nl-xdiff--line-max) (bbest1 nl-xdiff--line-max))
              (setq d fmax)
              (while (>= d fmin)
                (setq i1 (min (aref kvdf (+ d ko)) lim1))
                (setq i2 (- i1 d))
                (when (< lim2 i2)
                  (setq i1 (+ lim2 d) i2 lim2))
                (when (< fbest (+ i1 i2))
                  (setq fbest (+ i1 i2) fbest1 i1))
                (setq d (- d 2)))
              (setq d bmax)
              (while (>= d bmin)
                (setq i1 (max off1 (aref kvdb (+ d ko))))
                (setq i2 (- i1 d))
                (when (< i2 off2)
                  (setq i1 (+ off2 d) i2 off2))
                (when (< (+ i1 i2) bbest)
                  (setq bbest (+ i1 i2) bbest1 i1))
                (setq d (- d 2)))
              (if (< (- (+ lim1 lim2) bbest) (- fbest (+ off1 off2)))
                  (throw 'done (vector fbest1 (- fbest fbest1) t nil))
                (throw 'done (vector bbest1 (- bbest bbest1) nil t))))))
        (setq ec (1+ ec))))))

(defun nl-xdiff--recs-cmp (ha1 rindex1 rchg1 off1 lim1
                                 ha2 rindex2 rchg2 off2 lim2 need-min)
  "Port of xdl_recs_cmp."
  (while (and (< off1 lim1) (< off2 lim2)
              (eq (aref ha1 off1) (aref ha2 off2)))
    (setq off1 (1+ off1) off2 (1+ off2)))
  (while (and (< off1 lim1) (< off2 lim2)
              (eq (aref ha1 (1- lim1)) (aref ha2 (1- lim2))))
    (setq lim1 (1- lim1) lim2 (1- lim2)))
  (cond
   ((= off1 lim1)
    (while (< off2 lim2)
      (aset rchg2 (1+ (aref rindex2 off2)) 1)
      (setq off2 (1+ off2))))
   ((= off2 lim2)
    (while (< off1 lim1)
      (aset rchg1 (1+ (aref rindex1 off1)) 1)
      (setq off1 (1+ off1))))
   (t
    (let* ((spl (nl-xdiff--split-point ha1 off1 lim1 ha2 off2 lim2 need-min))
           (s1 (aref spl 0)) (s2 (aref spl 1)))
      (nl-xdiff--recs-cmp ha1 rindex1 rchg1 off1 s1
                            ha2 rindex2 rchg2 off2 s2 (aref spl 2))
      (nl-xdiff--recs-cmp ha1 rindex1 rchg1 s1 lim1
                            ha2 rindex2 rchg2 s2 lim2 (aref spl 3))))))

;;;; Change compaction and the indent heuristic (xdiffi.c)

;; A file object is a vector [NREC HA RCHG RECS INDENT-CACHE].

(defvar nl-xdiff--record-strings nil
  "The records by number, for a file object whose RECS holds numbers.")

;; The kernel path makes no record strings.  It passes a source (STRING
;; BASE LO N) instead of a record vector: line I of the window of N lines
;; is the bytes of STRING between the u32 offsets at BASE + 4 * (LO + I)
;; and the next one.  The array at BASE covers the whole file.

(defun nl-xdiff--get-indent (xdf i)
  "Port of get_indent for record I of XDF, cached."
  (let* ((cache (aref xdf 4)) (c (aref cache i)))
    (if (not (eq c -2))
        c
      (let ((recs (aref xdf 3)) (ret 0) (res nil) rec j n ch)
        (if (consp recs)
            (let ((base (nth 1 recs)) (k (* 4 (+ (nth 2 recs) i))))
              (setq rec (car recs)
                    j (ptr-read-u32 base k)
                    n (ptr-read-u32 base (+ k 4))))
          (let ((raw (aref recs i)))
            (setq rec (if (integerp raw) (aref nl-xdiff--record-strings raw) raw)
                  j 0 n (length rec))))
        (while (and (not res) (< j n))
          (setq ch (aref rec j))
          (cond ((eq ch 32) (setq ret (1+ ret)))
                ((eq ch 9) (setq ret (+ ret (- 8 (% ret 8)))))
                ((or (eq ch 10) (eq ch 13)) nil)
                (t (setq res ret)))
          (when (and (not res) (>= ret nl-xdiff--max-indent))
            (setq res nl-xdiff--max-indent))
          (setq j (1+ j)))
        (unless res (setq res -1))
        (aset cache i res)
        res))))

(defun nl-xdiff--score-split (xdf split score)
  "Measure SPLIT in XDF and add it to SCORE, a cons (EFF-INDENT . PENALTY)."
  (let* ((nrec (aref xdf 0))
         (eof (>= split nrec))
         (indent (if eof -1 (nl-xdiff--get-indent xdf split)))
         (pre-blank 0) (pre-indent -1) (post-blank 0) (post-indent -1)
         (i (1- split)) (stop nil)
         (penalty (cdr score)) post-blank* total-blank ind any-blanks)
    (while (and (not stop) (>= i 0))
      (setq pre-indent (nl-xdiff--get-indent xdf i))
      (if (/= pre-indent -1)
          (setq stop t)
        (setq pre-blank (1+ pre-blank))
        (when (= pre-blank nl-xdiff--max-blanks)
          (setq pre-indent 0 stop t)))
      (setq i (1- i)))
    (setq i (1+ split) stop nil)
    (while (and (not stop) (< i nrec))
      (setq post-indent (nl-xdiff--get-indent xdf i))
      (if (/= post-indent -1)
          (setq stop t)
        (setq post-blank (1+ post-blank))
        (when (= post-blank nl-xdiff--max-blanks)
          (setq post-indent 0 stop t)))
      (setq i (1+ i)))
    ;; score_add_split
    (when (and (= pre-indent -1) (= pre-blank 0))
      (setq penalty (+ penalty 1)))
    (when eof
      (setq penalty (+ penalty 21)))
    (setq post-blank* (if (= indent -1) (1+ post-blank) 0))
    (setq total-blank (+ pre-blank post-blank*))
    (setq penalty (+ penalty (* -30 total-blank) (* 6 post-blank*)))
    (setq ind (if (/= indent -1) indent post-indent))
    (setq any-blanks (/= total-blank 0))
    (setcar score (+ (car score) ind))
    (cond ((= ind -1))
          ((= pre-indent -1))
          ((> ind pre-indent)
           (setq penalty (+ penalty (if any-blanks 10 -4))))
          ((= ind pre-indent))
          ((and (/= post-indent -1) (> post-indent ind))
           (setq penalty (+ penalty (if any-blanks 17 24))))
          (t
           (setq penalty (+ penalty (if any-blanks 17 23)))))
    (setcdr score penalty)
    score))

(defun nl-xdiff--score-cmp (s1 s2)
  (let ((a (car s1)) (b (car s2)))
    (+ (* 60 (cond ((> a b) 1) ((< a b) -1) (t 0)))
       (- (cdr s1) (cdr s2)))))

;; Groups are vectors [START END].

(defun nl-xdiff--rchg-at (rchg i)
  (aref rchg (1+ i)))

(defun nl-xdiff--group-init (xdf g)
  (let ((rchg (aref xdf 2)) (e 0))
    (while (/= 0 (aref rchg (1+ e)))
      (setq e (1+ e)))
    (aset g 0 0)
    (aset g 1 e)))

(defun nl-xdiff--group-next (xdf g)
  "Advance G; return non-nil on failure (end of file)."
  (if (= (aref g 1) (aref xdf 0))
      t
    (let ((rchg (aref xdf 2)) (e (1+ (aref g 1))))
      (aset g 0 e)
      (while (/= 0 (aref rchg (1+ e)))
        (setq e (1+ e)))
      (aset g 1 e)
      nil)))

(defun nl-xdiff--group-prev (xdf g)
  "Move G back; return non-nil on failure (start of file)."
  (if (= (aref g 0) 0)
      t
    (let ((rchg (aref xdf 2)) (s (1- (aref g 0))))
      (aset g 1 s)
      (while (/= 0 (aref rchg s))
        (setq s (1- s)))
      (aset g 0 s)
      nil)))

(defun nl-xdiff--slide-down (xdf g)
  (let ((ha (aref xdf 1)) (rchg (aref xdf 2)) (s (aref g 0)) (e (aref g 1)))
    (if (and (< e (aref xdf 0)) (eq (aref ha s) (aref ha e)))
        (progn
          (aset rchg (1+ s) 0)
          (aset rchg (1+ e) 1)
          (setq s (1+ s) e (1+ e))
          (while (/= 0 (aref rchg (1+ e)))
            (setq e (1+ e)))
          (aset g 0 s)
          (aset g 1 e)
          nil)
      t)))

(defun nl-xdiff--slide-up (xdf g)
  (let ((ha (aref xdf 1)) (rchg (aref xdf 2)) (s (aref g 0)) (e (aref g 1)))
    (if (and (> s 0) (eq (aref ha (1- s)) (aref ha (1- e))))
        (progn
          (setq s (1- s) e (1- e))
          (aset rchg (1+ s) 1)
          (aset rchg (1+ e) 0)
          (while (/= 0 (aref rchg s))
            (setq s (1- s)))
          (aset g 0 s)
          (aset g 1 e)
          nil)
      t)))

(defvar nl-xdiff--compact-reach nil
  "When a cons (LOW . HIGH), compaction widens it to the records groups reach.
A caller which diffs a window of a file uses this to learn whether
a group came close enough to a window edge to behave differently there.")

(defun nl-xdiff--change-compact (xdf xdfo &optional indent-heuristic)
  "Port of xdl_change_compact.
When INDENT-HEURISTIC is non-nil, apply XDF_INDENT_HEURISTIC."
  (let ((g (vector 0 0)) (go (vector 0 0))
        earliest-end end-matching-other groupsize done)
    (nl-xdiff--group-init xdf g)
    (nl-xdiff--group-init xdfo go)
    (while (not done)
      (unless (= (aref g 1) (aref g 0))
        (setq groupsize -1)
        (while (/= groupsize (- (aref g 1) (aref g 0)))
          (setq groupsize (- (aref g 1) (aref g 0)))
          (setq end-matching-other -1)
          (while (not (nl-xdiff--slide-up xdf g))
            (nl-xdiff--group-prev xdfo go))
          (setq earliest-end (aref g 1))
          (when (and nl-xdiff--compact-reach
                     (< (aref g 0) (car nl-xdiff--compact-reach)))
            (setcar nl-xdiff--compact-reach (aref g 0)))
          (when (> (aref go 1) (aref go 0))
            (setq end-matching-other (aref g 1)))
          (while (not (nl-xdiff--slide-down xdf g))
            (nl-xdiff--group-next xdfo go)
            (when (> (aref go 1) (aref go 0))
              (setq end-matching-other (aref g 1))))
          (when (and nl-xdiff--compact-reach
                     (> (aref g 1) (cdr nl-xdiff--compact-reach)))
            (setcdr nl-xdiff--compact-reach (aref g 1))))
        (cond
         ((= (aref g 1) earliest-end))
         ((/= end-matching-other -1)
          (while (= (aref go 1) (aref go 0))
            (nl-xdiff--slide-up xdf g)
            (nl-xdiff--group-prev xdfo go)))
         (indent-heuristic
          (let ((shift earliest-end) (best-shift -1) (best-score nil)
                (gend (aref g 1)) score)
            (when (> (- gend groupsize 1) shift)
              (setq shift (- gend groupsize 1)))
            (when (> (- gend nl-xdiff--indent-max-sliding) shift)
              (setq shift (- gend nl-xdiff--indent-max-sliding)))
            (while (<= shift gend)
              (setq score (cons 0 0))
              (nl-xdiff--score-split xdf shift score)
              (nl-xdiff--score-split xdf (- shift groupsize) score)
              (when (or (= best-shift -1)
                        (<= (nl-xdiff--score-cmp score best-score) 0))
                (setq best-score score best-shift shift))
              (setq shift (1+ shift)))
            (while (> (aref g 1) best-shift)
              (nl-xdiff--slide-up xdf g)
              (nl-xdiff--group-prev xdfo go))))))
      ;; Between changes both files advance one empty group per unchanged
      ;; line.  Step over such a run here, exactly as repeated group-next
      ;; calls would, instead of two calls per line.
      (let ((rchg (aref xdf 2)) (rchgo (aref xdfo 2))
            (n (aref xdf 0)) (no (aref xdfo 0))
            (e (aref g 1)) (eo (aref go 1)))
        (when (and (= (aref g 0) e) (= (aref go 0) eo))
          (while (and (< e n) (< eo no)
                      (= 0 (aref rchg (+ e 2))) (= 0 (aref rchgo (+ eo 2))))
            (setq e (1+ e) eo (1+ eo)))
          (aset g 0 e) (aset g 1 e) (aset go 0 eo) (aset go 1 eo)))
      (if (nl-xdiff--group-next xdf g)
          (setq done t)
        (nl-xdiff--group-next xdfo go)))))

(defun nl-xdiff--build-script (rchg1 n1 rchg2 n2)
  "Port of xdl_build_script.  Return ascending list of [I1 I2 CHG1 CHG2]."
  (let ((i1 n1) (i2 n2) (acc nil) l1 l2)
    (while (or (>= i1 0) (>= i2 0))
      (when (or (and (>= i1 0) (/= 0 (aref rchg1 i1)))
                (and (>= i2 0) (/= 0 (aref rchg2 i2))))
        (setq l1 i1 l2 i2)
        (while (and (>= i1 0) (/= 0 (aref rchg1 i1)))
          (setq i1 (1- i1)))
        (while (and (>= i2 0) (/= 0 (aref rchg2 i2)))
          (setq i2 (1- i2)))
        (setq acc (cons (vector i1 i2 (- l1 i1) (- l2 i2)) acc)))
      (setq i1 (1- i1) i2 (1- i2)))
    acc))

;;;; Emission (xemit.c, xutils.c)

(defun nl-xdiff--def-ff (rec)
  "Default function-name matcher; return header text or nil."
  (let ((len (length rec)) c)
    (when (> len 0)
      (setq c (aref rec 0))
      (when (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))
                (eq c ?_) (eq c ?$))
        (when (> len nl-xdiff--func-buf-size)
          (setq len nl-xdiff--func-buf-size))
        (while (and (> len 0)
                    (memq (aref rec (1- len)) '(32 9 10 13)))
          (setq len (1- len)))
        (substring rec 0 len)))))

(defun nl-xdiff--hunk-range (s c)
  (if (= c 1)
      (number-to-string s)
    (concat (number-to-string (if (= c 0) (1- s) s)) ","
            (number-to-string c))))

(defun nl-xdiff--sane-truncate-line (line)
  "Truncate LINE at the first invalid UTF-8 byte, as git does."
  (let ((len (length line)) (i 0) (valid t) c c1 step j)
    (while (and valid (< i len))
      (setq c (aref line i))
      (setq step (cond ((< c #x80) 1)
                       ((= (logand c #xe0) #xc0) 2)
                       ((= (logand c #xf0) #xe0) 3)
                       ((= (logand c #xf8) #xf0) 4)
                       (t 0)))
      (setq valid (and (> step 0) (<= (+ i step) len)) j 1)
      (while (and valid (< j step))
        (setq valid (= (logand (aref line (+ i j)) #xc0) #x80))
        (setq j (1+ j)))
      (when (and valid (> step 1))
        (setq c1 (aref line (1+ i)))
        ;; Match pick_one_utf8_char, including its noncharacter check.
        (setq valid
              (cond
               ((= step 2) (/= (logand c #xfe) #xc0))
               ((= step 3)
                (not (or (and (= c #xe0) (= (logand c1 #xe0) #x80))
                         (and (= c #xed) (= (logand c1 #xe0) #xa0))
                         (and (= c #xef) (= c1 #xbf)
                              (= (logand (aref line (+ i 2)) #xfe) #xbe)))))
               (t
                (not (or (and (= c #xf0) (= (logand c1 #xf0) #x80))
                         (and (= c #xf4) (> c1 #x8f))
                         (> c #xf4)))))))
      (when valid (setq i (+ i step))))
    (if valid
        line
      (concat (substring line 0 i)
              (if (and (> i 0) (= (aref line (1- i)) 10)) "" "\n")))))

(defun nl-xdiff--out-lines (recs from to prefix newline-prefix out)
  "Push the records FROM below TO of RECS, each after PREFIX, onto OUT.
OUT is reversed.  NEWLINE-PREFIX is a newline followed by PREFIX.  RECS
is a record vector or a source (STRING BASE LO N), whose run of lines is
copied at once."
  (cond
   ((>= from to))
   ((consp recs)
    (let* ((s (car recs)) (base (nth 1 recs)) (lo (nth 2 recs))
           (b (ptr-read-u32 base (* 4 (+ lo from))))
           (e (ptr-read-u32 base (* 4 (+ lo to))))
           (complete (eq (aref s (1- e)) 10))
           (text (substring s b (if complete (1- e) e))))
      (when (> (- to from) 1)
        (setq text (string-replace "\n" newline-prefix text)))
      (setq out (cons (if complete "\n" "\n\\ No newline at end of file\n")
                      (cons text (cons prefix out))))))
   (t
    (while (< from to)
      (let ((rec (aref recs from)))
        (setq out (cons rec (cons prefix out)))
        ;; A context record can lack its newline mid-hunk when whitespace
        ;; options pair it with one that has it (-w, -b).
        (unless (eq (aref rec (1- (length rec))) 10)
          (setq out (cons "\n\\ No newline at end of file\n" out))))
      (setq from (1+ from)))))
  out)

(defmacro nl-xdiff--ff (rec)
  "Header text of record REC by the local `find-func', else the default."
  `(if find-func
       (funcall find-func ,rec)
     (nl-xdiff--def-ff ,rec)))

(defun nl-xdiff--emit (recs1 recs2 script ctx &optional offset old start-byte
                              find-func next-hunk)
  "Port of xdl_emit_diff for SCRIPT (list of change vectors).
When the records are a window of the files, OFFSET records precede them
and the old file OLD continues before byte START-BYTE.  RECS1 and RECS2
may instead be sources (see `nl-xdiff--record-strings'); OLD and
START-BYTE are then unused.
FIND-FUNC, when non-nil, replaces `nl-xdiff--def-ff' as the
function-name matcher.  NEXT-HUNK, when non-nil, is called with the rest of
SCRIPT and CTX before each hunk and returns (START . LAST) tails of it, or
nil when no further hunk is wanted."
  (let ((offset (or offset 0))
        (n1 (if (consp recs1) (nth 3 recs1) (length recs1)))
        (n2 (if (consp recs2) (nth 3 recs2) (length recs2)))
        (out nil) (funclineprev -1) (func "")
        (max-common (* 2 ctx))
        xch xche s1 s2 e1 e2 lctx tail)
    (setq xch script)
    (while xch
      (if next-hunk
          (let ((hunk (funcall next-hunk xch ctx)))
            (if hunk
                (setq xch (car hunk) tail (cdr hunk) xche (car (cdr hunk)))
              (setq xch nil)))
        ;; The default xdl_get_hunk traversal.
        (setq tail xch)
        (while (and (cdr tail)
                    (let ((a (car tail)) (b (cadr tail)))
                      (<= (- (aref b 0) (+ (aref a 0) (aref a 2))) max-common)))
          (setq tail (cdr tail)))
        (setq xche (car tail)))
      (when xch
      (setq s1 (max (- (aref (car xch) 0) ctx) 0))
      (setq s2 (max (- (aref (car xch) 1) ctx) 0))
      (setq lctx ctx)
      (setq lctx (min lctx (- n1 (+ (aref xche 0) (aref xche 2)))))
      (setq lctx (min lctx (- n2 (+ (aref xche 1) (aref xche 3)))))
      (setq e1 (+ (aref xche 0) (aref xche 2) lctx))
      (setq e2 (+ (aref xche 1) (aref xche 3) lctx))
      ;; Function name lookup with git's caching across hunks.
      (let* ((start (+ offset (1- s1))) (limit funclineprev)
             (step (if (> start limit) -1 1)) (l start) (found nil))
        (if (consp recs1)
            ;; Read backwards from the offsets of the whole old file.
            (let ((str (car recs1)) (base (nth 1 recs1)))
              (while (and (not found) (> l limit) (>= l 0))
                (let* ((b (ptr-read-u32 base (* 4 l)))
                       (c (aref str b)))
                  (when (or find-func
                            (and (>= c ?a) (<= c ?z))
                            (and (>= c ?A) (<= c ?Z))
                            (eq c ?_) (eq c ?$))
                    (setq found (nl-xdiff--ff
                                 (substring str b (ptr-read-u32
                                                   base (* 4 (1+ l))))))))
                (setq l (1- l))))
          (while (and (not found) (/= l limit) (<= offset l) (< (- l offset) n1))
            (setq found (nl-xdiff--ff (aref recs1 (- l offset))))
            (setq l (+ l step)))
          ;; Search on in the head which the window leaves out.
          (when (and (not found) (< l offset) (= step -1) (> l limit))
            (setq found (nl-xdiff--find-func-back
                         old start-byte (- l (max limit -1))
                         find-func))))
        (when found (setq func found))
        (setq funclineprev (+ offset (1- s1))))
      (let ((header (concat "@@ -" (nl-xdiff--hunk-range (+ offset s1 1) (- e1 s1))
                            " +" (nl-xdiff--hunk-range (+ offset s2 1) (- e2 s2))
                            " @@"
                            (if (> (length func) 0) (concat " " func) "")
                            "\n")))
        ;; The prefix is ASCII; only non-ASCII function text needs decoding.
        ;; FUNC holds at most `nl-xdiff--func-buf-size' bytes; a byte loop
        ;; avoids a raw-byte regexp class, which costs about a millisecond
        ;; per match on NeLisp f135b2dd6.
        (when (let ((i 0) (n (length func)) (high nil))
                (while (and (not high) (< i n))
                  (setq high (>= (aref func i) 128) i (1+ i)))
                high)
          (setq header (nl-xdiff--sane-truncate-line header)))
        (setq out (cons header out)))
      ;; Pre-context.
      (setq out (nl-xdiff--out-lines recs2 s2 (aref (car xch) 1)
                                       " " "\n " out))
      (setq s1 (aref (car xch) 0) s2 (aref (car xch) 1))
      (let ((cur xch) (c nil) (stop nil) lim)
        (while (not stop)
          (setq c (car cur))
          (let ((k (min (- (aref c 0) s1) (- (aref c 1) s2))))
            (when (> k 0)
              (setq out (nl-xdiff--out-lines recs2 s2 (+ s2 k) " " "\n " out)
                    s1 (+ s1 k) s2 (+ s2 k))))
          (setq s1 (aref c 0) lim (+ (aref c 0) (aref c 2)))
          (setq out (nl-xdiff--out-lines recs1 s1 lim "-" "\n-" out))
          (setq s2 (aref c 1) lim (+ (aref c 1) (aref c 3)))
          (setq out (nl-xdiff--out-lines recs2 s2 lim "+" "\n+" out))
          (if (eq cur tail)
              (setq stop t)
            (setq s1 (+ (aref c 0) (aref c 2)))
            (setq s2 (+ (aref c 1) (aref c 3)))
            (setq cur (cdr cur)))))
      ;; Post-context.
      (setq out (nl-xdiff--out-lines recs2 (+ (aref xche 1) (aref xche 3)) e2
                                       " " "\n " out))
      (setq xch (cdr tail))))
    (apply #'concat (nreverse out))))
(defconst nl-xdiff--window 100 "Context records of the first window.")
(defconst nl-xdiff--margin 30
  "Distance a group must keep from a window edge.
The indent heuristic looks at up to 20 blank lines and one more on each
side of a split.")

(defconst nl-xdiff--trim-share 60
  "Trim when the middles are below this percentage of the bytes still to split.
Above it, splitting both whole files costs less; a caller's trimmed
diff uses this too.")

(defun nl-xdiff--count-lines (s at end)
  "Return the number of records of S between the record starts AT and END."
  (let ((n 0) (i at) nl)
    (while (and (setq nl (string-search "\n" s i)) (< nl end))
      (setq n (1+ n) i (1+ nl)))
    (if (< i end) (1+ n) n)))

(defun nl-xdiff--back (s end fn)
  "Call FN with the bounds of each record of S before END, last first.
END is a record start.  Stop when FN returns non-nil and return that."
  (let ((found nil) (size 4096))
    (while (and (not found) (> end 0))
      (let* ((from (max 0 (- end size)))
             (starts (and (= from 0) (list 0)))
             (i from) nl)
        (while (and (setq nl (string-search "\n" s i)) (< nl (1- end)))
          (setq i (1+ nl) starts (cons i starts)))
        (if (not starts)
            (setq size (* 2 size))
          (while (and starts (not found))
            (setq found (funcall fn (car starts) end)
                  end (car starts)
                  starts (cdr starts))))))
    found))

(defun nl-xdiff--find-func-back (s end count find-func)
  "Return the header text of the nearest of the COUNT records before END of S."
  (and (> count 0)
       (let ((r (nl-xdiff--back
                 s end
                 (lambda (beg e)
                   (setq count (1- count))
                   (let ((text (if find-func
                                   (funcall find-func (substring s beg e))
                                 (let ((c (aref s beg)))
                                   (and (or (and (>= c ?a) (<= c ?z))
                                            (and (>= c ?A) (<= c ?Z))
                                            (eq c ?_) (eq c ?$))
                                        (nl-xdiff--def-ff (substring s beg e)))))))
                     (cond (text) ((= count 0) t)))))))
         (and (stringp r) r))))

(defun nl-xdiff--near-edge-p (reach len head tail margin)
  "Whether REACH came within MARGIN of a cut edge of a window of LEN records.
HEAD and TAIL tell whether the window leaves records of the file out."
  (or (and head (< (car reach) margin))
      (and tail (> (cdr reach) (- len margin)))))

;;;; Kernel marks

(defun nl-xdiff--u32-vector (address from to)
  "Return the words FROM below TO of the u32 array at ADDRESS."
  (let ((v (make-vector (- to from) 0)) (i from))
    (while (< i to)
      (aset v (- i from) (ptr-read-u32 address (* 4 i)))
      (setq i (1+ i)))
    v))

(defun nl-xdiff--mark-vector (address from to)
  "Return the change marks of records FROM below TO as `rchg' of a window."
  (let ((v (make-vector (+ (- to from) 2) 0))
        (s (ptr-read-bytes (+ address 1 from) (- to from)))
        (i 0))
    (while (setq i (string-search "\1" s i))
      (setq i (1+ i))
      (aset v i 1))
    v))

(defun nl-xdiff--unified-kernel (old new context indent-heuristic run find-func)
  "Unified hunks from the marks, classes and offsets of the kernel's RUN.
No record strings are made: compaction and emission read the lines of
OLD and NEW at the kernel's offsets.  FIND-FUNC is that of `nl-xdiff--emit'."
  (let* ((work (aref run 1)) (n1 (aref run 2)) (n2 (aref run 3))
         (off1 (+ work 64))
         (off2 (+ off1 (logand (+ (* 4 (1+ n1)) 7) -8)))
         (class1 (+ off2 (logand (+ (* 4 (1+ n2)) 7) -8)))
         (class2 (+ class1 (logand (+ (* 4 n1) 7) -8)))
         (marks1 (+ class2 (logand (+ (* 4 n2) 7) -8)))
         (marks2 (+ marks1 (logand (+ n1 9) -8)))
         (h (ptr-read-u64 work 48)) (tail-n (ptr-read-u64 work 56))
         (margin (max nl-xdiff--margin context))
         (width (max nl-xdiff--window (+ context 70)))
         (result nil))
    ;; Changes spread over most of a file: take all of it at once.
    (when (>= (* 100 (- (ptr-read-u32 off1 (* 4 (- n1 tail-n)))
                        (ptr-read-u32 off1 (* 4 h))))
              (* nl-xdiff--trim-share (length old)))
      (setq width (max n1 n2)))
    (while (not result)
      (let* ((lo (max 0 (- h width)))
             (hi1 (min n1 (+ (- n1 tail-n) width)))
             (hi2 (min n2 (+ (- n2 tail-n) width)))
             (w1 (- hi1 lo)) (w2 (- hi2 lo))
             (recs1 (list old off1 lo w1))
             (recs2 (list new off2 lo w2))
             (rchg1 (nl-xdiff--mark-vector marks1 lo hi1))
             (rchg2 (nl-xdiff--mark-vector marks2 lo hi2))
             (xdf1 (vector w1 (nl-xdiff--u32-vector class1 lo hi1) rchg1
                           recs1 (make-vector (max w1 1) -2)))
             (xdf2 (vector w2 (nl-xdiff--u32-vector class2 lo hi2) rchg2
                           recs2 (make-vector (max w2 1) -2)))
             (reach1 (cons w1 0)) (reach2 (cons w2 0))
             (head (> lo 0)) (tail (or (< hi1 n1) (< hi2 n2))))
        (let ((nl-xdiff--compact-reach reach1))
          (nl-xdiff--change-compact xdf1 xdf2 indent-heuristic))
        (let ((nl-xdiff--compact-reach reach2))
          (nl-xdiff--change-compact xdf2 xdf1 indent-heuristic))
        (if (or (nl-xdiff--near-edge-p reach1 w1 head tail margin)
                (nl-xdiff--near-edge-p reach2 w2 head tail margin))
            (setq width (* width 8))
          (let ((script (nl-xdiff--build-script rchg1 w1 rchg2 w2)))
            (setq result
                  (if script
                      (nl-xdiff--emit recs1 recs2 script context lo nil nil
                                         find-func)
                    ""))))))
    result))

(defun nl-xdiff--do-diff (r1 r2 rchg1 rchg2 need-min)
  "Run xdl_do_diff on cleanup results R1 and R2, marking RCHG1 and RCHG2."
  (let* ((nreff1 (length (car r1))) (nreff2 (length (car r2)))
         (ndiags (+ nreff1 nreff2 3)))
    (setq nl-xdiff--kvdf (make-vector (+ ndiags 1) 0))
    (setq nl-xdiff--kvdb (make-vector (+ ndiags 1) 0))
    (setq nl-xdiff--koff (1+ nreff2))
    (setq nl-xdiff--mxcost (max (nl-xdiff--bogosqrt ndiags)
                                  nl-xdiff--max-cost-min))
    (nl-xdiff--recs-cmp (cdr r1) (car r1) rchg1 0 nreff1
                          (cdr r2) (car r2) rchg2 0 nreff2
                          need-min)
    (setq nl-xdiff--kvdf nil nl-xdiff--kvdb nil)))

(defun nl-xdiff--tail-cut (a common)
  "Return how many bytes of A's tail git drops before a diff without context.
COMMON is the length of the equal tail of the two files, or that of its
whole 1024-byte blocks.  git drops those blocks and gives back the bytes up
to and including the first newline in them."
  (let ((dropped (- common (% common 1024))))
    (if (= dropped 0)
        0
      (let* ((from (- (length a) dropped))
             (nl (string-search "\n" a from)))
        (if nl (- dropped (- (1+ nl) from)) 0)))))

(defun nl-xdiff--trim-common-tail (old new)
  "Return (OLD . NEW) as git's diffs with no context lines see them.
The diff, its record counts and compaction see only the shortened files.
Not for merges, nor when function context is asked for."
  (let* ((la (length old)) (lb (length new)) (small (min la lb)) (done 0))
    (while (and (<= (+ done 1024) small)
                (string= (substring old (- la done 1024) (- la done))
                         (substring new (- lb done 1024) (- lb done))))
      (setq done (+ done 1024)))
    (let ((cut (nl-xdiff--tail-cut old done)))
      (if (= cut 0)
          (cons old new)
        (cons (substring old 0 (- la cut)) (substring new 0 (- lb cut)))))))

(defun nl-xdiff--one-sided (text sign)
  "Return the one hunk which adds (SIGN \"+\") or deletes (\"-\") all of TEXT.
TEXT is not empty.  This is what `nl-xdiff--emit' writes for it, without
making a string per record."
  (let* ((end (length text))
         (open (not (eq (aref text (1- end)) 10)))
         (body (if open text (substring text 0 (1- end))))
         (range (nl-xdiff--hunk-range 1 (nl-xdiff--count-lines text 0 end))))
    (concat (if (equal sign "+") "@@ -0,0 +" "@@ -") range
            (if (equal sign "+") " @@\n" " +0,0 @@\n")
            sign (string-replace "\n" (concat "\n" sign) body)
            (if open "\n\\ No newline at end of file\n" "\n"))))

;;;; Lisp path

(defun nl-xdiff--classify (recs table counts which)
  "Map each record in RECS to its class index via TABLE.
COUNTS is a vector of two vectors (len1 len2); WHICH selects the slot.
Return a vector of class indices.  TABLE holds the key `:count' (callers
put it first) besides one entry per class, so the next free class index
is its entry count less one, without a lookup per new record."
  (let* ((n (length recs)) (ha (make-vector n 0)) (i 0)
         (cnt (aref counts which)) idx line)
    (while (< i n)
      (setq line (aref recs i))
      (setq idx (gethash line table))
      (unless idx
        (setq idx (1- (hash-table-count table)))
        (puthash line idx table))
      (aset cnt idx (1+ (aref cnt idx)))
      (aset ha i idx)
      (setq i (1+ i)))
    ha))

(defun nl-xdiff--mark-myers (ha1 ha2 n1 n2 counts rchg1 rchg2 need-min)
  "Mark in RCHG1 and RCHG2 the changes between the class vectors HA1 and HA2.
N1 and N2 are their lengths, COUNTS those of `nl-xdiff--classify'.
NEED-MIN asks for the minimal diff (XDF_NEED_MINIMAL)."
  (let ((i 0) (lim (min n1 n2)) dstart dend1 dend2 r1 r2)
    ;; xdl_trim_ends
    (while (and (< i lim) (eq (aref ha1 i) (aref ha2 i)))
      (setq i (1+ i)))
    (setq dstart i)
    (setq lim (- lim i) i 0)
    (while (and (< i lim)
                (eq (aref ha1 (- n1 1 i)) (aref ha2 (- n2 1 i))))
      (setq i (1+ i)))
    (setq dend1 (- n1 i 1) dend2 (- n2 i 1))
    ;; xdl_cleanup_records
    (setq r1 (nl-xdiff--cleanup ha1 n1 dstart dend1 (aref counts 1) rchg1))
    (setq r2 (nl-xdiff--cleanup ha2 n2 dstart dend2 (aref counts 0) rchg2))
    (nl-xdiff--do-diff r1 r2 rchg1 rchg2 need-min)))

(defun nl-xdiff--compacted-script (recs1 recs2 marks indent-heuristic)
  "Compact MARKS [HA1 HA2 RCHG1 RCHG2] of RECS1 and RECS2; return the script.
Apply XDF_INDENT_HEURISTIC when INDENT-HEURISTIC is non-nil."
  (let* ((n1 (length recs1)) (n2 (length recs2))
         (ha1 (aref marks 0)) (ha2 (aref marks 1))
         (rchg1 (aref marks 2)) (rchg2 (aref marks 3))
         (xdf1 (vector n1 ha1 rchg1 recs1 (make-vector (max n1 1) -2)))
         (xdf2 (vector n2 ha2 rchg2 recs2 (make-vector (max n2 1) -2))))
    (nl-xdiff--change-compact xdf1 xdf2 indent-heuristic)
    (nl-xdiff--change-compact xdf2 xdf1 indent-heuristic)
    (nl-xdiff--build-script rchg1 n1 rchg2 n2)))

(defun nl-xdiff--marks (recs1 recs2 minimal)
  "Return [HA1 HA2 RCHG1 RCHG2] of the record vectors RECS1 and RECS2."
  (let* ((n1 (length recs1)) (n2 (length recs2))
         (table (make-hash-table :test 'equal :size (+ n1 n2 1)))
         (counts (vector (make-vector (+ n1 n2 1) 0)
                         (make-vector (+ n1 n2 1) 0)))
         ha1 ha2
         (rchg1 (make-vector (+ n1 2) 0))
         (rchg2 (make-vector (+ n2 2) 0)))
    (puthash :count 0 table)
    (setq ha1 (nl-xdiff--classify recs1 table counts 0))
    (setq ha2 (nl-xdiff--classify recs2 table counts 1))
    (nl-xdiff--mark-myers ha1 ha2 n1 n2 counts rchg1 rchg2 minimal)
    (vector ha1 ha2 rchg1 rchg2)))

;;;; Machine code

(defconst nl-xdiff--max-bytes (* 64 1024 1024)
  "Largest pair of files, together, given to the machine code.")
(defconst nl-xdiff--max-records (* 1024 1024)
  "Largest number of records, together, given to the machine code.")

(defvar nl-xdiff-code nil "Machine code, see nl-xdiff-code.el.")

(defvar nl-xdiff-disable-native nil
  "Non-nil makes every function take the Lisp path.")

(defvar nl-xdiff--state nil
  "(PID . ENTRIES) of this process, or nil.")

(defun nl-xdiff-native-p ()
  "Return non-nil when the machine code is used.
It needs NeLisp on x86-64 Linux and `nl-xdiff-code' on the load path."
  (and (not nl-xdiff-disable-native)
       (fboundp 'ptr-call) (fboundp 'syscall-direct)
       (eq system-type 'gnu/linux)
       (string-prefix-p "x86_64" system-configuration)
       (require 'nl-xdiff-code nil t)
       t))

(defun nl-xdiff--allocate (size)
  "Address of SIZE bytes of zeroed memory."
  (let ((address (syscall-direct 9 0 (max size 1) 3 #x22 -1 0)))
    (unless (> address 0)
      (signal 'nl-xdiff-error (list "Cannot allocate memory" size)))
    address))

(defun nl-xdiff--release (address size)
  "Give back the SIZE bytes at ADDRESS."
  (syscall-direct 11 address (max size 1) 0 0 0 0))

(defun nl-xdiff--publish (unit)
  "Make the code UNIT executable; return its (NAME . ADDRESS) entries."
  (let* ((code (base64-decode-string (nth 1 unit)))
         (size (length code))
         (address (nl-xdiff--allocate size)))
    (ptr-write-bytes address code)
    ;; Never writable and executable at once.
    (unless (= 0 (syscall-direct 10 address size 5 0 0 0))
      (nl-xdiff--release address size)
      (signal 'nl-xdiff-error (list "Cannot make memory executable")))
    (mapcar (lambda (e) (cons (car e) (+ address (cdr e)))) (nth 2 unit))))

(defun nl-xdiff--entry (name)
  "Address of the machine code function NAME."
  (unless (eql (car nl-xdiff--state) (emacs-pid))
    (setq nl-xdiff--state
          (cons (emacs-pid)
                (apply #'append (mapcar #'nl-xdiff--publish nl-xdiff-code)))))
  (or (cdr (assq name (cdr nl-xdiff--state)))
      (signal 'nl-xdiff-error (list "No such code" name))))

(defun nl-xdiff--prepare (old new minimal)
  "Run the machine code over OLD and NEW.
Return [SIZE WORK N1 N2], WORK to be given back with `nl-xdiff--release',
or nil when the Lisp path has to be taken: too large files, too many
records or a search which exhausts the code's stack."
  (let ((la (length old)) (lb (length new)))
    (when (<= (+ la lb) nl-xdiff--max-bytes)
      (let* ((lines (nl-xdiff--entry 'xdiffLines))
             (run (nl-xdiff--entry 'xdiffRun))
             (a (nl-xdiff--allocate (+ la lb)))
             (b (+ a la))
             (work nil) (size 0) (result nil))
        (unwind-protect
            (let (n1 n2)
              (ptr-write-bytes a old)
              (ptr-write-bytes b new)
              (setq n1 (ptr-call lines a la 0 0 0 0)
                    n2 (ptr-call lines b lb 0 0 0 0))
              (when (<= (+ n1 n2) nl-xdiff--max-records)
                (setq size (+ 1024 (* 128 (+ n1 n2)))
                      work (nl-xdiff--allocate size))
                (ptr-write-u64 work 0 n1)
                (ptr-write-u64 work 8 n2)
                (ptr-write-u64 work 16 (if minimal 1 0))
                (let ((status (ptr-call run a la b lb work size)))
                  (cond ((= status 0) (setq result (vector size work n1 n2)))
                        ;; 4: exhausted stack.
                        ((/= status 4)
                         (signal 'nl-xdiff-error
                                 (list "Machine code failed" status)))))))
          (nl-xdiff--release a (+ la lb))
          (when (and work (not result))
            (nl-xdiff--release work size)))
        result))))

(defun nl-xdiff--kernel-script (old new heuristic run)
  "Return (RECS1 RECS2 . SCRIPT) from the marks of the whole files in RUN."
  (let* ((work (aref run 1)) (n1 (aref run 2)) (n2 (aref run 3))
         (off1 (+ work 64))
         (off2 (+ off1 (logand (+ (* 4 (1+ n1)) 7) -8)))
         (class1 (+ off2 (logand (+ (* 4 (1+ n2)) 7) -8)))
         (class2 (+ class1 (logand (+ (* 4 n1) 7) -8)))
         (marks1 (+ class2 (logand (+ (* 4 n2) 7) -8)))
         (marks2 (+ marks1 (logand (+ n1 9) -8)))
         (recs1 (list old off1 0 n1))
         (recs2 (list new off2 0 n2))
         (rchg1 (nl-xdiff--mark-vector marks1 0 n1))
         (rchg2 (nl-xdiff--mark-vector marks2 0 n2))
         (xdf1 (vector n1 (nl-xdiff--u32-vector class1 0 n1) rchg1
                       recs1 (make-vector (max n1 1) -2)))
         (xdf2 (vector n2 (nl-xdiff--u32-vector class2 0 n2) rchg2
                       recs2 (make-vector (max n2 1) -2))))
    (nl-xdiff--change-compact xdf1 xdf2 heuristic)
    (nl-xdiff--change-compact xdf2 xdf1 heuristic)
    (cons recs1 (cons recs2 (nl-xdiff--build-script rchg1 n1 rchg2 n2)))))

;;;; Public functions

(defun nl-xdiff--check (old new)
  "Signal `nl-xdiff-error' unless OLD and NEW are unibyte strings."
  (dolist (s (list old new))
    (unless (and (stringp s) (not (multibyte-string-p s)))
      (signal 'nl-xdiff-error (list "Not a unibyte string" s)))))

(defun nl-xdiff--native (old new options fn)
  "Call FN with the machine code's run over OLD and NEW, or return nil.
FN must return non-nil.  nil means the caller takes the Lisp path."
  (when (and (> (length old) 0) (> (length new) 0) (nl-xdiff-native-p))
    (let ((run (nl-xdiff--prepare old new (plist-get options :minimal))))
      (when run
        (unwind-protect (funcall fn run)
          (nl-xdiff--release (aref run 1) (aref run 0)))))))

;;;###autoload
(defun nl-xdiff-changes (old new &optional options)
  "Return the changes from unibyte string OLD to NEW.
Each is (OLD-START OLD-COUNT NEW-START NEW-COUNT) in lines counted from 0,
in ascending order; these are the runs of `-' and `+' lines of git's
default diff.  OPTIONS is a plist: :minimal non-nil asks for the smallest
diff, :no-indent-heuristic non-nil leaves out the indent heuristic."
  (nl-xdiff--check old new)
  (unless (string= old new)
    (let* ((heuristic (not (plist-get options :no-indent-heuristic)))
           (script
            (cond
             ((= (length old) 0)
              (list (vector 0 0 0 (nl-xdiff--count-lines new 0 (length new)))))
             ((= (length new) 0)
              (list (vector 0 0 (nl-xdiff--count-lines old 0 (length old)) 0)))
             ((cddr (nl-xdiff--native
                     old new options
                     (lambda (run)
                       (nl-xdiff--kernel-script old new heuristic run)))))
             (t
              (let ((recs1 (nl-xdiff--split old))
                    (recs2 (nl-xdiff--split new)))
                (nl-xdiff--compacted-script
                 recs1 recs2
                 (nl-xdiff--marks recs1 recs2 (plist-get options :minimal))
                 heuristic))))))
      (mapcar (lambda (c) (list (aref c 0) (aref c 2) (aref c 1) (aref c 3)))
              script))))

;;;###autoload
(defun nl-xdiff-unified (old new &optional context options)
  "Return the hunks of git's unified diff from unibyte OLD to NEW.
The result is a unibyte string without file headers, \"\" when the inputs
are equal.  CONTEXT is the number of context lines, 3 by default.  OPTIONS
are those of `nl-xdiff-changes'."
  (nl-xdiff--check old new)
  (unless context (setq context 3))
  (unless (natnump context)
    (signal 'nl-xdiff-error (list "Not a number of context lines" context)))
  (if (string= old new)
      ""
    (when (= context 0)
      (let ((cut (nl-xdiff--trim-common-tail old new)))
        (setq old (car cut) new (cdr cut))))
    (let ((heuristic (not (plist-get options :no-indent-heuristic))))
      (cond
       ((= (length old) 0) (nl-xdiff--one-sided new "+"))
       ((= (length new) 0) (nl-xdiff--one-sided old "-"))
       ((nl-xdiff--native
         old new options
         (lambda (run)
           (nl-xdiff--unified-kernel old new context heuristic run nil))))
       (t
        (let* ((recs1 (nl-xdiff--split old))
               (recs2 (nl-xdiff--split new))
               (script (nl-xdiff--compacted-script
                        recs1 recs2
                        (nl-xdiff--marks recs1 recs2 (plist-get options :minimal))
                        heuristic)))
          (if script
              (nl-xdiff--emit recs1 recs2 script context)
            "")))))))

;;;###autoload
(defun nl-xdiff-stat (old new &optional options)
  "Return (ADDED . DELETED), the numbers of lines of git's diffstat.
OLD and NEW are unibyte strings, OPTIONS as for `nl-xdiff-changes'."
  (nl-xdiff--check old new)
  (cond
   ((string= old new) (cons 0 0))
   ((or (= (length old) 0) (= (length new) 0))
    (cons (nl-xdiff--count-lines new 0 (length new))
          (nl-xdiff--count-lines old 0 (length old))))
   ((nl-xdiff--native
     old new options
     (lambda (run)
       (cons (ptr-read-u64 (aref run 1) 24) (ptr-read-u64 (aref run 1) 32)))))
   (t
    (let* ((m (nl-xdiff--marks (nl-xdiff--split old) (nl-xdiff--split new)
                               (plist-get options :minimal)))
           (rchg1 (aref m 2)) (rchg2 (aref m 3))
           (add 0) (del 0))
      (dotimes (k (length rchg1))
        (when (= (aref rchg1 k) 1) (setq del (1+ del))))
      (dotimes (k (length rchg2))
        (when (= (aref rchg2 k) 1) (setq add (1+ add))))
      (cons add del)))))

(provide 'nl-xdiff)

;;; nl-xdiff.el ends here
