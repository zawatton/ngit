;;; ngit-xdiff.el --- Byte-exact port of git's xdiff unified diff  -*- lexical-binding: t; -*-

;;; Commentary:

;; A port of git 2.47 xdiff (xprepare.c, xdiffi.c, xemit.c) restricted to
;; the settings `git diff' uses by default: Myers algorithm without
;; XDF_NEED_MINIMAL, indent heuristic on, interhunk context 0 and the
;; default function-name matcher (def_ff).  Only plain Emacs Lisp is used
;; (no cl-lib) so the file runs on the NeLisp standalone runtime.
;;
;; Entry point: (ngit-xdiff-unified OLD NEW CONTEXT) returns the hunks as a
;; unibyte string, or "" when the inputs are equal.
;;
;; Representation notes:
;; - A record is one line including its trailing "\n" (the last line may
;;   lack it), exactly as xdiff stores records.
;; - Records are classified into equality classes (`ha' = class index).
;; - `rchg' vectors have one slot of padding on each side: C index I is
;;   stored at vector index (1+ I), so rchg[-1] and rchg[nrec] read 0.
;; - Myers kvdf/kvdb arrays are vectors addressed with offset KOFF.

;;; Code:

(require 'ngit-codec-xdiff)
(declare-function ptr-read-u32 "ext:nelisp")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-read-bytes "ext:nelisp")
(declare-function nl-ffi-memory-release "ext:nelisp")

(defconst ngit-xdiff--max-eqlimit 1024)
(defconst ngit-xdiff--simscan-window 100)
(defconst ngit-xdiff--kpdis-run 4)
(defconst ngit-xdiff--max-cost-min 256)
(defconst ngit-xdiff--heur-min-cost 256)
(defconst ngit-xdiff--snake-cnt 20)
(defconst ngit-xdiff--k-heur 4)
(defconst ngit-xdiff--line-max most-positive-fixnum)

(defconst ngit-xdiff--max-indent 200)
(defconst ngit-xdiff--max-blanks 20)
(defconst ngit-xdiff--indent-max-sliding 100)
(defconst ngit-xdiff--func-buf-size 80)

(defvar ngit-xdiff--whitespace-options nil
  "Whitespace comparison options active for xdiff calls.
Recognized symbols are `ignore-all-space', `ignore-space-change',
`ignore-space-at-eol', `ignore-cr-at-eol', and `ignore-blank-lines'.")
;; Diff option state shared by diff, log, show and format-patch.  It
;; lives here so that log need not load ngit-diff.el.
(defvar ngit-diff--word-diff-mode nil)
(defvar ngit-diff--word-diff-regex nil
  "Word regex given on the command line (diff.c o->word_regex), or nil.")
(defvar ngit-diff--word-diff-regex-cfg nil
  "diff.wordRegex (diff.c diff_word_regex_cfg): the last choice after the drivers.")
(defvar ngit-diff--pair-word-regex nil
  "Word regex of the userdiff driver of the file pair being emitted, or nil.")
(defvar ngit-diff--color-moved-mode nil)
(defvar ngit-diff--color-moved-ws nil)

(defun ngit-diff--advanced-option-p (arg)
  "Whether ARG needs the lazy diff option parser."
  (and (> (length arg) 1)
       (= (aref arg 0) ?-)
       (or (= (aref arg 1) ?I)
           (and (> (length arg) 2)
                (= (aref arg 1) ?-)
                (string-match-p
                 "\\`--\\(?:minimal\\|patience\\|histogram\\|diff-algorithm\\|indent-heuristic\\|no-indent-heuristic\\|anchored\\|ignore-matching-lines\\|word-diff\\|color-words\\|color-moved\\|no-color-moved\\)"
                 arg)))))

(defvar ngit-xdiff-ignore-regexes nil
  "ERE patterns used by diff -I to ignore complete changes.")

(defvar ngit-xdiff-algorithm nil
  "Diff algorithm: nil or `myers', `minimal', `patience', or `histogram'.")
(defvar ngit-xdiff-anchors nil
  "List of line prefixes used as anchors by the patience algorithm.")
(defvar ngit-xdiff-indent-heuristic t
  "Whether change compaction uses Git's indent heuristic.")

(defun ngit-xdiff--whitespace-option (arg)
  "Return the xdiff option symbol for whitespace flag ARG, or nil."
  (cdr (assoc arg '(("-w" . ignore-all-space)
                    ("--ignore-all-space" . ignore-all-space)
                    ("-b" . ignore-space-change)
                    ("--ignore-space-change" . ignore-space-change)
                    ("--ignore-space-at-eol" . ignore-space-at-eol)
                    ("--ignore-cr-at-eol" . ignore-cr-at-eol)
                    ("--ignore-blank-lines" . ignore-blank-lines)))))

;;;; Line splitting and classification (xprepare.c)

(defun ngit-xdiff--split (s)
  "Split unibyte string S into a vector of records, newline included."
  (let ((n (length s)) (start 0) (acc nil) i)
    (while (and (< start n) (setq i (string-search "\n" s start)))
      (setq acc (cons (substring s start (1+ i)) acc))
      (setq start (1+ i)))
    (when (< start n)
      (setq acc (cons (substring s start) acc)))
    (vconcat (nreverse acc))))

(defvar ngit-xdiff--split-shared-cache (make-hash-table :test 'eq)
  "STRING -> RECORDS for recent strings given to `ngit-xdiff--split-shared'.")

(defvar ngit-xdiff--split-shared-order nil
  "Cached strings, newest first, for eviction.")

(defvar ngit-xdiff--split-shared-bytes 0
  "Total length of the cached strings.")

(defconst ngit-xdiff--split-shared-limit (* 48 1024 1024)
  "Most bytes of source text whose records `ngit-xdiff--split-shared' keeps.
log --stat reuses a blob after every other file of a commit and of its
parent, so the cache is bounded by bytes, not entries.")

(defun ngit-xdiff--split-shared-clear ()
  "Forget every record vector of `ngit-xdiff--split-shared'."
  (clrhash ngit-xdiff--split-shared-cache)
  (setq ngit-xdiff--split-shared-order nil ngit-xdiff--split-shared-bytes 0))

(defun ngit-xdiff--split-shared (s)
  "Like `ngit-xdiff--split', reusing the records of a recent identical S.
The match is by identity: `ngit--diff-blob' returns the same string for
the same blob, and log -p and log --stat diff most blobs twice, once as
the new side of a commit and once as the old side of the next.  Callers
must not modify the result."
  (or (gethash s ngit-xdiff--split-shared-cache)
      (let ((recs (ngit-xdiff--split s)))
        (puthash s recs ngit-xdiff--split-shared-cache)
        (push s ngit-xdiff--split-shared-order)
        (setq ngit-xdiff--split-shared-bytes (+ ngit-xdiff--split-shared-bytes (length s)))
        (when (> ngit-xdiff--split-shared-bytes ngit-xdiff--split-shared-limit)
          ;; Keep the newest strings that fit in half the limit.
          (let ((keep 0) (l ngit-xdiff--split-shared-order) (prev nil))
            (while (and l (<= (+ keep (length (car l))) (/ ngit-xdiff--split-shared-limit 2)))
              (setq keep (+ keep (length (car l))) prev l l (cdr l)))
            (dolist (old l) (remhash old ngit-xdiff--split-shared-cache))
            (if prev (setcdr prev nil) (setq ngit-xdiff--split-shared-order nil))
            (setq ngit-xdiff--split-shared-bytes keep)))
        recs)))

(defun ngit-xdiff--bogosqrt (n)
  "Integer square-root approximation from xutils.c."
  (let ((i 1))
    (while (> n 0)
      (setq i (* i 2))
      (setq n (/ n 4)))
    i))

(defun ngit-xdiff--classify (recs table counts which)
  "Map each record in RECS to its class index via TABLE.
COUNTS is a vector of two vectors (len1 len2); WHICH selects the slot.
Return a vector of class indices.  TABLE holds the key `:count' (callers
put it first) besides one entry per class, so the next free class index
is its entry count less one, without a lookup per new record."
  (let* ((n (length recs)) (ha (make-vector n 0)) (i 0)
         (cnt (aref counts which)) idx line)
    (if (not ngit-xdiff--whitespace-options)
        ;; Preserve the original hot loop for the default path.
        (while (< i n)
          (setq line (aref recs i))
          (setq idx (gethash line table))
          (unless idx
            (setq idx (1- (hash-table-count table)))
            (puthash line idx table))
          (aset cnt idx (1+ (aref cnt idx)))
          (aset ha i idx)
          (setq i (1+ i)))
      ;; Keep original records for output and indent; normalize equality
      ;; keys as xdl_recmatch/xdl_hash_record do.
      (setq recs (ngit-xdiff--record-keys recs))
      (while (< i n)
        (setq line (aref recs i))
        (setq idx (gethash line table))
        (unless idx
          (setq idx (1- (hash-table-count table)))
          (puthash line idx table))
        (aset cnt idx (1+ (aref cnt idx)))
        (aset ha i idx)
        (setq i (1+ i))))
    ha))

(defun ngit-xdiff--ws-byte-p (ch)
  "Whether byte CH is whitespace for Git's xdiff matching rules."
  (or (= ch 32) (= ch 9) (= ch 13)))

(defvar ngit-xdiff--key-cache nil
  "(OPTIONS . TABLE) for `ngit-xdiff--record-keys'; TABLE maps record to key.")

(defconst ngit-xdiff--key-cache-limit 200000
  "Records in `ngit-xdiff--key-cache' from which it starts again.")

(defun ngit-xdiff--record-keys (recs)
  "Return the equality keys of RECS under `ngit-xdiff--whitespace-options'.
xdl_recmatch compares line contents, not the final newline, so an absent
one is equivalent under every whitespace mode.  Removing spaces is slow and
most lines stand in both files and in the next version, so -w and -b keep
the keys, and make the new ones by rewriting their joined text."
  (let ((options ngit-xdiff--whitespace-options))
    (cond
     ((or (memq 'ignore-all-space options) (memq 'ignore-space-change options))
      (unless (and (equal (car ngit-xdiff--key-cache) options)
                   (< (hash-table-count (cdr ngit-xdiff--key-cache))
                      ngit-xdiff--key-cache-limit))
        (setq ngit-xdiff--key-cache
              (cons (copy-sequence options) (make-hash-table :test 'equal))))
      (let* ((table (cdr ngit-xdiff--key-cache)) (n (length recs))
             (keys (make-vector n nil)) (new nil) (i 0) rec key)
        (while (< i n)
          (setq rec (aref recs i) key (gethash rec table))
          (cond (key (aset keys i key))
                (t (puthash rec "" table) ; seen: its key follows below
                   (setq new (cons rec new))))
          (setq i (1+ i)))
        (when new
          ;; Only the last record may lack a newline, but NEW may hold one
          ;; from anywhere: give every record exactly one.
          (let* ((lines (mapcar (lambda (rec)
                                  (if (string-suffix-p "\n" rec) rec (concat rec "\n")))
                                new))
                 (text (ngit-xdiff--squeeze (apply #'concat lines)
                                            (memq 'ignore-all-space options)))
                 (made (ngit-xdiff--split-keys text (length new))))
            (setq i 0)
            (dolist (rec new)
              (puthash rec (aref made i) table)
              (setq i (1+ i)))
            (setq i 0)
            (while (< i n)
              (aset keys i (gethash (aref recs i) table))
              (setq i (1+ i)))))
        keys))
     ((or (memq 'ignore-space-at-eol options) (memq 'ignore-cr-at-eol options))
      (let* ((n (length recs)) (keys (make-vector n nil))
             (eol (memq 'ignore-space-at-eol options)) (i 0))
        (while (< i n)
          (let* ((rec (aref recs i)) (end (length rec))
                 (complete (and (> end 0) (= (aref rec (1- end)) 10))))
            (when complete (setq end (1- end)))
            (if eol
                (while (and (> end 0) (ngit-xdiff--ws-byte-p (aref rec (1- end))))
                  (setq end (1- end)))
              ;; Only before a newline is a CR part of the line ending.
              (when (and complete (> end 0) (= (aref rec (1- end)) 13))
                (setq end (1- end))))
            (aset keys i (substring rec 0 end)))
          (setq i (1+ i)))
        keys))
     (t recs))))

(defun ngit-xdiff--squeeze (text all)
  "Return the complete lines TEXT without whitespace if ALL, as for -w.
Else make each run one space and drop those at line ends, as for -b."
  (if all
      (dolist (space '(" " "\t" "\r") text)
        (setq text (string-replace space "" text)))
    (setq text (string-replace "\r" " " (string-replace "\t" " " text)))
    (while (string-search "  " text)
      (setq text (string-replace "  " " " text)))
    (string-replace " \n" "\n" text)))

(defun ngit-xdiff--split-keys (text n)
  "Return the N lines of TEXT without their newlines."
  (let ((keys (make-vector n "")) (start 0) (i 0) nl)
    (while (< i n)
      (setq nl (string-search "\n" text start))
      (aset keys i (substring text start nl))
      (setq start (if nl (1+ nl) (length text)) i (1+ i)))
    keys))

(defun ngit-xdiff--record-key (rec)
  "Return REC's equality key under `ngit-xdiff--whitespace-options'."
  (aref (ngit-xdiff--record-keys (vector rec)) 0))

(defun ngit-xdiff--clean-mmatch (dis i s e)
  "Port of xdl_clean_mmatch."
  (let ((r 1) (rdis0 0) (rpdis0 1) (rdis1 0) (rpdis1 1) (stop nil) v)
    (when (> (- i s) ngit-xdiff--simscan-window)
      (setq s (- i ngit-xdiff--simscan-window)))
    (when (> (- e i) ngit-xdiff--simscan-window)
      (setq e (+ i ngit-xdiff--simscan-window)))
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
        (< (* rpdis1 ngit-xdiff--kpdis-run) (+ rpdis1 rdis1))))))

(defun ngit-xdiff--cleanup (ha nrec dstart dend other-cnt rchg &optional total)
  "Port of one half of xdl_cleanup_records.
HA is the full class vector, OTHER-CNT the class counts of the other file.
Mark discarded records in RCHG and return (RINDEX . RHA) vectors.
TOTAL is the record count of the whole file when HA holds only a part."
  (let ((mlim (ngit-xdiff--mlim (or total nrec)))
        (dis (make-vector (+ nrec 1) 0))
        (i dstart) nm)
    (while (<= i dend)
      (setq nm (aref other-cnt (aref ha i)))
      (aset dis i (cond ((= nm 0) 0) ((>= nm mlim) 2) (t 1)))
      (setq i (1+ i)))
    (ngit-xdiff--discard ha dis dstart dend rchg)))

(defun ngit-xdiff--mlim (total)
  "Return the count from which a record of TOTAL records matches too often."
  (min (ngit-xdiff--bogosqrt total) ngit-xdiff--max-eqlimit))

(defun ngit-xdiff--discard (ha dis dstart dend rchg)
  "Finish `ngit-xdiff--cleanup' for HA from DSTART to DEND.
DIS holds 0 for a record the other file lacks, 2 for one it has too often
and else 1."
  (let ((i dstart) (nreff 0) d
        (rindex (make-vector (max 0 (1+ (- dend dstart))) 0))
        (rha (make-vector (max 0 (1+ (- dend dstart))) 0)))
    (while (<= i dend)
      (setq d (aref dis i))
      (if (or (eq d 1)
              (and (eq d 2)
                   (not (ngit-xdiff--clean-mmatch dis i dstart dend))))
          (progn
            (aset rindex nreff i)
            (aset rha nreff (aref ha i))
            (setq nreff (1+ nreff)))
        (aset rchg (1+ i) 1))
      (setq i (1+ i)))
    (cons (if (= nreff (length rindex)) rindex (ngit-xdiff--subvec rindex 0 nreff))
          (if (= nreff (length rha)) rha (ngit-xdiff--subvec rha 0 nreff)))))

(defun ngit-xdiff--subvec (v from to)
  "Return a fresh vector of the elements of V from FROM below TO.
NeLisp's `substring' is much slower than this for vectors."
  (let* ((n (- to from)) (r (make-vector n 0)) (i 0))
    (while (< i n)
      (aset r i (aref v (+ from i)))
      (setq i (1+ i)))
    r))

;;;; Myers diff (xdiffi.c)

(defvar ngit-xdiff--kvdf nil)
(defvar ngit-xdiff--kvdb nil)
(defvar ngit-xdiff--koff 0)
(defvar ngit-xdiff--mxcost 0)

(defun ngit-xdiff--split-point (ha1 off1 lim1 ha2 off2 lim2 need-min)
  "Port of xdl_split.  Return [I1 I2 MIN-LO MIN-HI]."
  (let* ((kvdf ngit-xdiff--kvdf) (kvdb ngit-xdiff--kvdb) (ko ngit-xdiff--koff)
         (dmin (- off1 lim2)) (dmax (- lim1 off2))
         (fmid (- off1 off2)) (bmid (- lim1 lim2))
         (odd (= 1 (logand (- fmid bmid) 1)))
         (fmin fmid) (fmax fmid) (bmin bmid) (bmax bmid)
         (snake ngit-xdiff--snake-cnt)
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
                   (aset kvdb (+ bmin -1 ko) ngit-xdiff--line-max))
          (setq bmin (1+ bmin)))
        (if (< bmax dmax)
            (progn (setq bmax (1+ bmax))
                   (aset kvdb (+ bmax 1 ko) ngit-xdiff--line-max))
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
          (when (and got-snake (> ec ngit-xdiff--heur-min-cost))
            (setq best 0 found nil)
            (setq d fmax)
            (while (>= d fmin)
              (setq dd (if (> d fmid) (- d fmid) (- fmid d)))
              (setq i1 (aref kvdf (+ d ko)))
              (setq i2 (- i1 d))
              (setq v (- (+ (- i1 off1) (- i2 off2)) dd))
              (when (and (> v (* ngit-xdiff--k-heur ec)) (> v best)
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
              (when (and (> v (* ngit-xdiff--k-heur ec)) (> v best)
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
          (when (>= ec ngit-xdiff--mxcost)
            (let ((fbest -1) (fbest1 -1)
                  (bbest ngit-xdiff--line-max) (bbest1 ngit-xdiff--line-max))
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

(defun ngit-xdiff--recs-cmp (ha1 rindex1 rchg1 off1 lim1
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
    (let* ((spl (ngit-xdiff--split-point ha1 off1 lim1 ha2 off2 lim2 need-min))
           (s1 (aref spl 0)) (s2 (aref spl 1)))
      (ngit-xdiff--recs-cmp ha1 rindex1 rchg1 off1 s1
                            ha2 rindex2 rchg2 off2 s2 (aref spl 2))
      (ngit-xdiff--recs-cmp ha1 rindex1 rchg1 s1 lim1
                            ha2 rindex2 rchg2 s2 lim2 (aref spl 3))))))

;;;; Change compaction and the indent heuristic (xdiffi.c)

;; A file object is a vector [NREC HA RCHG RECS INDENT-CACHE].

(defvar ngit-xdiff--record-strings nil
  "The records by number, for a file object whose RECS holds numbers.")

;; The kernel path makes no record strings.  It passes a source (STRING
;; BASE LO N) instead of a record vector: line I of the window of N lines
;; is the bytes of STRING between the u32 offsets at BASE + 4 * (LO + I)
;; and the next one.  The array at BASE covers the whole file.

(defun ngit-xdiff--get-indent (xdf i)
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
            (setq rec (if (integerp raw) (aref ngit-xdiff--record-strings raw) raw)
                  j 0 n (length rec))))
        (while (and (not res) (< j n))
          (setq ch (aref rec j))
          (cond ((eq ch 32) (setq ret (1+ ret)))
                ((eq ch 9) (setq ret (+ ret (- 8 (% ret 8)))))
                ((or (eq ch 10) (eq ch 13)) nil)
                (t (setq res ret)))
          (when (and (not res) (>= ret ngit-xdiff--max-indent))
            (setq res ngit-xdiff--max-indent))
          (setq j (1+ j)))
        (unless res (setq res -1))
        (aset cache i res)
        res))))

(defun ngit-xdiff--score-split (xdf split score)
  "Measure SPLIT in XDF and add it to SCORE, a cons (EFF-INDENT . PENALTY)."
  (let* ((nrec (aref xdf 0))
         (eof (>= split nrec))
         (indent (if eof -1 (ngit-xdiff--get-indent xdf split)))
         (pre-blank 0) (pre-indent -1) (post-blank 0) (post-indent -1)
         (i (1- split)) (stop nil)
         (penalty (cdr score)) post-blank* total-blank ind any-blanks)
    (while (and (not stop) (>= i 0))
      (setq pre-indent (ngit-xdiff--get-indent xdf i))
      (if (/= pre-indent -1)
          (setq stop t)
        (setq pre-blank (1+ pre-blank))
        (when (= pre-blank ngit-xdiff--max-blanks)
          (setq pre-indent 0 stop t)))
      (setq i (1- i)))
    (setq i (1+ split) stop nil)
    (while (and (not stop) (< i nrec))
      (setq post-indent (ngit-xdiff--get-indent xdf i))
      (if (/= post-indent -1)
          (setq stop t)
        (setq post-blank (1+ post-blank))
        (when (= post-blank ngit-xdiff--max-blanks)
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

(defun ngit-xdiff--score-cmp (s1 s2)
  (let ((a (car s1)) (b (car s2)))
    (+ (* 60 (cond ((> a b) 1) ((< a b) -1) (t 0)))
       (- (cdr s1) (cdr s2)))))

;; Groups are vectors [START END].

(defun ngit-xdiff--rchg-at (rchg i)
  (aref rchg (1+ i)))

(defun ngit-xdiff--group-init (xdf g)
  (let ((rchg (aref xdf 2)) (e 0))
    (while (/= 0 (aref rchg (1+ e)))
      (setq e (1+ e)))
    (aset g 0 0)
    (aset g 1 e)))

(defun ngit-xdiff--group-next (xdf g)
  "Advance G; return non-nil on failure (end of file)."
  (if (= (aref g 1) (aref xdf 0))
      t
    (let ((rchg (aref xdf 2)) (e (1+ (aref g 1))))
      (aset g 0 e)
      (while (/= 0 (aref rchg (1+ e)))
        (setq e (1+ e)))
      (aset g 1 e)
      nil)))

(defun ngit-xdiff--group-prev (xdf g)
  "Move G back; return non-nil on failure (start of file)."
  (if (= (aref g 0) 0)
      t
    (let ((rchg (aref xdf 2)) (s (1- (aref g 0))))
      (aset g 1 s)
      (while (/= 0 (aref rchg s))
        (setq s (1- s)))
      (aset g 0 s)
      nil)))

(defun ngit-xdiff--slide-down (xdf g)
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

(defun ngit-xdiff--slide-up (xdf g)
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

(defvar ngit-xdiff--compact-reach nil
  "When a cons (LOW . HIGH), compaction widens it to the records groups reach.
ngit-blame-diff.el diffs a window of a file and uses this to learn whether
a group came close enough to a window edge to behave differently there.")

(defun ngit-xdiff--change-compact (xdf xdfo &optional indent-heuristic)
  "Port of xdl_change_compact.
When INDENT-HEURISTIC is non-nil, apply XDF_INDENT_HEURISTIC."
  (let ((g (vector 0 0)) (go (vector 0 0))
        earliest-end end-matching-other groupsize done)
    (ngit-xdiff--group-init xdf g)
    (ngit-xdiff--group-init xdfo go)
    (while (not done)
      (unless (= (aref g 1) (aref g 0))
        (setq groupsize -1)
        (while (/= groupsize (- (aref g 1) (aref g 0)))
          (setq groupsize (- (aref g 1) (aref g 0)))
          (setq end-matching-other -1)
          (while (not (ngit-xdiff--slide-up xdf g))
            (ngit-xdiff--group-prev xdfo go))
          (setq earliest-end (aref g 1))
          (when (and ngit-xdiff--compact-reach
                     (< (aref g 0) (car ngit-xdiff--compact-reach)))
            (setcar ngit-xdiff--compact-reach (aref g 0)))
          (when (> (aref go 1) (aref go 0))
            (setq end-matching-other (aref g 1)))
          (while (not (ngit-xdiff--slide-down xdf g))
            (ngit-xdiff--group-next xdfo go)
            (when (> (aref go 1) (aref go 0))
              (setq end-matching-other (aref g 1))))
          (when (and ngit-xdiff--compact-reach
                     (> (aref g 1) (cdr ngit-xdiff--compact-reach)))
            (setcdr ngit-xdiff--compact-reach (aref g 1))))
        (cond
         ((= (aref g 1) earliest-end))
         ((/= end-matching-other -1)
          (while (= (aref go 1) (aref go 0))
            (ngit-xdiff--slide-up xdf g)
            (ngit-xdiff--group-prev xdfo go)))
         (indent-heuristic
          (let ((shift earliest-end) (best-shift -1) (best-score nil)
                (gend (aref g 1)) score)
            (when (> (- gend groupsize 1) shift)
              (setq shift (- gend groupsize 1)))
            (when (> (- gend ngit-xdiff--indent-max-sliding) shift)
              (setq shift (- gend ngit-xdiff--indent-max-sliding)))
            (while (<= shift gend)
              (setq score (cons 0 0))
              (ngit-xdiff--score-split xdf shift score)
              (ngit-xdiff--score-split xdf (- shift groupsize) score)
              (when (or (= best-shift -1)
                        (<= (ngit-xdiff--score-cmp score best-score) 0))
                (setq best-score score best-shift shift))
              (setq shift (1+ shift)))
            (while (> (aref g 1) best-shift)
              (ngit-xdiff--slide-up xdf g)
              (ngit-xdiff--group-prev xdfo go))))))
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
      (if (ngit-xdiff--group-next xdf g)
          (setq done t)
        (ngit-xdiff--group-next xdfo go)))))

(defun ngit-xdiff--build-script (rchg1 n1 rchg2 n2)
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

(defun ngit-xdiff--def-ff (rec)
  "Default function-name matcher; return header text or nil."
  (let ((len (length rec)) c)
    (when (> len 0)
      (setq c (aref rec 0))
      (when (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))
                (eq c ?_) (eq c ?$))
        (when (> len ngit-xdiff--func-buf-size)
          (setq len ngit-xdiff--func-buf-size))
        (while (and (> len 0)
                    (memq (aref rec (1- len)) '(32 9 10 13)))
          (setq len (1- len)))
        (substring rec 0 len)))))

(defvar ngit-xdiff-find-func nil
  "Function taking a record and returning its hunk-header text, or nil.
Non-nil replaces `ngit-xdiff--def-ff' (xdemitconf_t.find_func); callers bind
it for one file pair when a userdiff driver supplies a pattern.")

(defmacro ngit-xdiff--ff (rec)
  "Header text of record REC by `ngit-xdiff-find-func', else the default."
  `(if ngit-xdiff-find-func
       (funcall ngit-xdiff-find-func ,rec)
     (ngit-xdiff--def-ff ,rec)))

(defun ngit-xdiff--hunk-range (s c)
  (if (= c 1)
      (number-to-string s)
    (concat (number-to-string (if (= c 0) (1- s) s)) ","
            (number-to-string c))))

(defun ngit-xdiff--sane-truncate-line (line)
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

(defun ngit-xdiff--out-lines (recs from to prefix newline-prefix out)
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

(defun ngit-xdiff--emit (recs1 recs2 script ctx &optional offset old start-byte)
  "Port of xdl_emit_diff for SCRIPT (list of change vectors).
When the records are a window of the files, OFFSET records precede them
and the old file OLD continues before byte START-BYTE.  RECS1 and RECS2
may instead be sources (see `ngit-xdiff--record-strings'); OLD and
START-BYTE are then unused."
  (let ((offset (or offset 0))
        (n1 (if (consp recs1) (nth 3 recs1) (length recs1)))
        (n2 (if (consp recs2) (nth 3 recs2) (length recs2)))
        (out nil) (funclineprev -1) (func "")
        (max-common (* 2 ctx))
        xch xche s1 s2 e1 e2 lctx tail)
    (setq xch script)
    (while xch
      (if (or ngit-xdiff-ignore-regexes
              (memq 'ignore-blank-lines ngit-xdiff--whitespace-options))
          (let ((hunk (ngit-xdiff--ignored-hunk xch ctx)))
            (if hunk
                (setq xch (car hunk) tail (cdr hunk) xche (car (cdr hunk)))
              (setq xch nil)))
        ;; Preserve the default xdl_get_hunk traversal when no blank-line
        ;; option is active.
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
                  (when (or ngit-xdiff-find-func
                            (and (>= c ?a) (<= c ?z))
                            (and (>= c ?A) (<= c ?Z))
                            (eq c ?_) (eq c ?$))
                    (setq found (ngit-xdiff--ff
                                 (substring str b (ptr-read-u32
                                                   base (* 4 (1+ l))))))))
                (setq l (1- l))))
          (while (and (not found) (/= l limit) (<= offset l) (< (- l offset) n1))
            (setq found (ngit-xdiff--ff (aref recs1 (- l offset))))
            (setq l (+ l step)))
          ;; Search on in the head which the window leaves out.
          (when (and (not found) (< l offset) (= step -1) (> l limit))
            (setq found (ngit-xdiff--find-func-back
                         old start-byte (- l (max limit -1))))))
        (when found (setq func found))
        (setq funclineprev (+ offset (1- s1))))
      (let ((header (concat "@@ -" (ngit-xdiff--hunk-range (+ offset s1 1) (- e1 s1))
                            " +" (ngit-xdiff--hunk-range (+ offset s2 1) (- e2 s2))
                            " @@"
                            (if (> (length func) 0) (concat " " func) "")
                            "\n")))
        ;; The prefix is ASCII; only non-ASCII function text needs decoding.
        ;; FUNC holds at most `ngit-xdiff--func-buf-size' bytes; a byte loop
        ;; avoids a raw-byte regexp class, which costs about a millisecond
        ;; per match on NeLisp f135b2dd6.
        (when (let ((i 0) (n (length func)) (high nil))
                (while (and (not high) (< i n))
                  (setq high (>= (aref func i) 128) i (1+ i)))
                high)
          (setq header (ngit-xdiff--sane-truncate-line header)))
        (setq out (cons header out)))
      ;; Pre-context.
      (setq out (ngit-xdiff--out-lines recs2 s2 (aref (car xch) 1)
                                       " " "\n " out))
      (setq s1 (aref (car xch) 0) s2 (aref (car xch) 1))
      (let ((cur xch) (c nil) (stop nil) lim)
        (while (not stop)
          (setq c (car cur))
          (let ((k (min (- (aref c 0) s1) (- (aref c 1) s2))))
            (when (> k 0)
              (setq out (ngit-xdiff--out-lines recs2 s2 (+ s2 k) " " "\n " out)
                    s1 (+ s1 k) s2 (+ s2 k))))
          (setq s1 (aref c 0) lim (+ (aref c 0) (aref c 2)))
          (setq out (ngit-xdiff--out-lines recs1 s1 lim "-" "\n-" out))
          (setq s2 (aref c 1) lim (+ (aref c 1) (aref c 3)))
          (setq out (ngit-xdiff--out-lines recs2 s2 lim "+" "\n+" out))
          (if (eq cur tail)
              (setq stop t)
            (setq s1 (+ (aref c 0) (aref c 2)))
            (setq s2 (+ (aref c 1) (aref c 3)))
            (setq cur (cdr cur)))))
      ;; Post-context.
      (setq out (ngit-xdiff--out-lines recs2 (+ (aref xche 1) (aref xche 3)) e2
                                       " " "\n " out))
      (setq xch (cdr tail))))
    (apply #'concat (nreverse out))))

;;;; Trimmed diffs
;; The common head and tail of the two files are found by comparing bytes;
;; only the lines between them are split and classified.  The result is that
;; of the whole files: xdl_cleanup_records still sees how often a middle
;; record occurs in the other whole file (up to mlim), and compaction runs on
;; a window that grows until no group comes near a cut edge.

(defconst ngit-xdiff--block 32768)
(defconst ngit-xdiff--window 100 "Context records of the first window.")
(defconst ngit-xdiff--margin 30
  "Distance a group must keep from a window edge.
The indent heuristic looks at up to 20 blank lines and one more on each
side of a split.")
(defconst ngit-xdiff--walk-ratio 25
  "Cost of walking a byte of the common part over searching a byte for one record.
Counting the middle records by one `string-search' each is chosen while
their number times the file length stays below this times the common
length; else the common lines are split once and counted by hash.")

;;;; Common head and tail

(defun ngit-xdiff--first-difference (a b n)
  "Return the first position below N where A and B differ, else N."
  (let ((i 0) (found nil))
    (while (and (not found) (< i n))
      (let ((e (min n (+ i ngit-xdiff--block))))
        (if (string= (substring a i e) (substring b i e))
            (setq i e)
          (let ((r (compare-strings a i e b i e)))
            (setq found t i (+ i (1- (abs r))))))))
    i))

(defun ngit-xdiff--common-tail (a b ea eb n)
  "Return how many of the N bytes of A before EA and of B before EB are equal,
counting back from there."
  (let ((done 0) (step ngit-xdiff--block))
    ;; Whole blocks first, then halve the block that differs.
    (while (> step 0)
      (let ((k (min step (- n done))))
        (if (and (> k 0)
                 (string= (substring a (- ea done k) (- ea done))
                          (substring b (- eb done k) (- eb done))))
            (setq done (+ done k))
          (setq step (/ step 2)))))
    done))

(defun ngit-xdiff--line-start-p (s i)
  (or (= i 0) (= (aref s (1- i)) ?\n)))

(defun ngit-xdiff--trim (a b ea eb tail)
  "Return (P QA QB) for the files A up to EA and B up to EB.
Their bytes differ only in the records in [P,QA) and [P,QB).  TAIL is the
number of equal bytes before EA and EB."
  (let* ((n (min ea eb))
         (d (ngit-xdiff--first-difference a b n)))
    (if (and (= d ea) (= d eb))
        (list ea ea eb)
      (let ((p d))
        (while (not (ngit-xdiff--line-start-p a p)) (setq p (1- p)))
        (let ((q (- ea (min tail (- n p)))))
          ;; The tail must begin a record in both files.
          (unless (and (ngit-xdiff--line-start-p a q)
                       (ngit-xdiff--line-start-p b (+ (- q ea) eb)))
            (let ((nl (string-search "\n" a q)))
              (setq q (if (and nl (< nl ea)) (1+ nl) ea))))
          (list p q (+ (- q ea) eb)))))))

(defun ngit-xdiff--next (s at end)
  "Return where the record of S at AT ends, not beyond END."
  (let ((nl (string-search "\n" s at)))
    (if (and nl (< nl end)) (1+ nl) end)))

(defconst ngit-xdiff--trim-share 60
  "Trim when the middles are below this percentage of the bytes still to split.
Above it, splitting both whole files costs less, and their records stay in
`ngit-xdiff--split-shared-cache' for the next commit of a log.")

(defun ngit-xdiff--plain-p ()
  "Whether the current options allow a trimmed diff."
  (not (or ngit-xdiff-ignore-regexes ngit-xdiff--whitespace-options
           (memq ngit-xdiff-algorithm '(patience histogram)))))

(defun ngit-xdiff--bytes-trim (old new)
  "Return (P QA QB) for the unequal files OLD and NEW.
They differ only in the records in [P,QA) of OLD and [P,QB) of NEW."
  (let ((la (length old)) (lb (length new)))
    (ngit-xdiff--trim old new la lb
                      (ngit-xdiff--common-tail old new la lb (min la lb)))))

(defun ngit-xdiff--count-lines (s at end)
  "Return the number of records of S between the record starts AT and END."
  (let ((n 0) (i at) nl)
    (while (and (setq nl (string-search "\n" s i)) (< nl end))
      (setq n (1+ n) i (1+ nl)))
    (if (< i end) (1+ n) n)))

(defun ngit-xdiff--back (s end fn)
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

(defun ngit-xdiff--find-func-back (s end count)
  "Return the header text of the nearest of the COUNT records before END of S."
  (and (> count 0)
       (let ((r (ngit-xdiff--back
                 s end
                 (lambda (beg e)
                   (setq count (1- count))
                   (let ((text (if ngit-xdiff-find-func
                                   (funcall ngit-xdiff-find-func (substring s beg e))
                                 (let ((c (aref s beg)))
                                   (and (or (and (>= c ?a) (<= c ?z))
                                            (and (>= c ?A) (<= c ?Z))
                                            (eq c ?_) (eq c ?$))
                                        (ngit-xdiff--def-ff (substring s beg e)))))))
                     (cond (text) ((= count 0) t)))))))
         (and (stringp r) r))))

(defun ngit-xdiff--occurrences (s rec limit)
  "Return how often record REC occurs in S, counting at most to LIMIT."
  (let ((len (length rec)) (n 0))
    (if (eq (aref rec (1- len)) ?\n)
        (let ((needle (concat "\n" rec)) (from 0) i)
          (when (and (<= len (length s)) (string= rec (substring s 0 len)))
            (setq n 1))
          (while (and (< n limit) (setq i (string-search needle s from)))
            (setq n (1+ n) from (+ i len))))
      ;; Without a newline REC can only be the last record.
      (let ((at (- (length s) len)))
        (when (and (>= at 0) (string= rec (substring s at))
                   (ngit-xdiff--line-start-p s at))
          (setq n 1))))
    n))

(defun ngit-xdiff--count-common (s from to table common nclass)
  "Add to COMMON the records of S between FROM and TO that TABLE classes.
Classes of NCLASS and above are not counted."
  (let ((i from))
    (while (< i to)
      (let* ((next (ngit-xdiff--next s i to))
             (c (gethash (substring s i next) table)))
        (when (and c (< c nclass))
          (aset common c (1+ (aref common c))))
        (setq i next)))))

(defun ngit-xdiff--middle (old new p qa qb)
  "Split and classify the middles [P,QA) of OLD and [P,QB) of NEW.
Return [RECS1 RECS2 HA1 HA2 TABLE CNT1 CNT2 SHARED], SHARED meaning that
some record occurs in both middles and both have records."
  (let* ((recs1 (ngit-xdiff--split (substring old p qa)))
         (recs2 (ngit-xdiff--split (substring new p qb)))
         (size (+ (length recs1) (length recs2) 1))
         (table (make-hash-table :test 'equal :size size))
         (counts (vector (make-vector size 0) (make-vector size 0)))
         ha1 ha2 (shared nil) (i 0))
    (puthash :count 0 table)
    (setq ha1 (ngit-xdiff--classify recs1 table counts 0))
    (setq ha2 (ngit-xdiff--classify recs2 table counts 1))
    (let ((cnt1 (aref counts 0)) (n (length ha2)))
      (while (and (not shared) (< i n))
        (setq shared (> (aref cnt1 (aref ha2 i)) 0) i (1+ i))))
    (vector recs1 recs2 ha1 ha2 table (aref counts 0) (aref counts 1) shared)))

(defun ngit-xdiff--whole-counts (old p qa mid n1 n2)
  "Return (OTHER1 . OTHER2) for the middles MID of a file pair.
OTHER1 counts each class in the whole new file and OTHER2 in the whole old
file, exactly as far as mlim of N1 resp. N2 matters.  P and QA bound the
middle of OLD; what precedes and follows it is in both files."
  (let* ((table (aref mid 4)) (cnt1 (aref mid 5)) (cnt2 (aref mid 6))
         (nclass (1- (hash-table-count table)))
         (mlim1 (ngit-xdiff--mlim n1)) (mlim2 (ngit-xdiff--mlim n2))
         (need (make-vector (1+ nclass) 0)) (common (make-vector (1+ nclass) 0))
         (wanted 0) (c 0)
         (len (length old)) (outside (+ p (- (length old) qa))))
    (while (< c nclass)
      (let ((w (max (if (> (aref cnt1 c) 0) (- mlim1 (aref cnt2 c)) 0)
                    (if (> (aref cnt2 c) 0) (- mlim2 (aref cnt1 c)) 0))))
        (when (> w 0)
          (aset need c w)
          (setq wanted (1+ wanted))))
      (setq c (1+ c)))
    (cond
     ((or (= outside 0) (= wanted 0)))
     ((> (* wanted len) (* ngit-xdiff--walk-ratio outside))
      (ngit-xdiff--count-common old 0 p table common nclass)
      (ngit-xdiff--count-common old qa len table common nclass))
     (t
      (let ((recs1 (aref mid 0)) (recs2 (aref mid 1))
            (ha1 (aref mid 2)) (ha2 (aref mid 3)))
        (dolist (side (list (cons recs1 ha1) (cons recs2 ha2)))
          (let ((recs (car side)) (ha (cdr side)) (i 0))
            (while (< i (length ha))
              (let* ((k (aref ha i)) (w (aref need k)))
                (when (> w 0)
                  (aset need k 0)
                  (aset common k (max 0 (- (ngit-xdiff--occurrences
                                            old (aref recs i) (+ w (aref cnt1 k)))
                                           (aref cnt1 k))))))
              (setq i (1+ i))))))))
    (let ((other1 (make-vector (1+ nclass) 0)) (other2 (make-vector (1+ nclass) 0))
          (k 0))
      (while (< k nclass)
        (aset other1 k (+ (aref cnt2 k) (aref common k)))
        (aset other2 k (+ (aref cnt1 k) (aref common k)))
        (setq k (1+ k)))
      (cons other1 other2))))

(defun ngit-xdiff--mark-middle (mid others n1 n2 at ha1 ha2 rchg1 rchg2)
  "Mark in RCHG1 and RCHG2 the changes of the middles MID.
HA1 and HA2 are the class vectors of the windows, whose middles start at
AT.  OTHERS are the counts of `ngit-xdiff--whole-counts', nil when every
middle record changed."
  (let ((end1 (+ at (length (aref mid 2)))) (end2 (+ at (length (aref mid 3))))
        (s at))
    ;; As xdl_trim_ends; the byte trim leaves nothing for it here.
    (while (and (< s end1) (< s end2) (eq (aref ha1 s) (aref ha2 s)))
      (setq s (1+ s)))
    (while (and (< s end1) (< s end2) (eq (aref ha1 (1- end1)) (aref ha2 (1- end2))))
      (setq end1 (1- end1) end2 (1- end2)))
    (if (not others)
        (let ((i s))
          (while (< i end1) (aset rchg1 (1+ i) 1) (setq i (1+ i)))
          (setq i s)
          (while (< i end2) (aset rchg2 (1+ i) 1) (setq i (1+ i))))
      (ngit-xdiff--do-diff
       (ngit-xdiff--cleanup ha1 (length ha1) s (1- end1) (car others) rchg1 n1)
       (ngit-xdiff--cleanup ha2 (length ha2) s (1- end2) (cdr others) rchg2 n2)
       rchg1 rchg2))))

(defun ngit-xdiff--changed-lines-trimmed (old new trim)
  "Return (ADDED . DELETED) for the unequal files OLD and NEW."
  (let* ((p (nth 0 trim)) (qa (nth 1 trim)) (qb (nth 2 trim)))
    (if (or (= p qa) (= p qb))
        (cons (ngit-xdiff--count-lines new p qb) (ngit-xdiff--count-lines old p qa))
      (let* ((mid (ngit-xdiff--middle old new p qa qb))
             (m1 (length (aref mid 2))) (m2 (length (aref mid 3))))
        (if (not (aref mid 7))
            (cons m2 m1)
          (let* ((outside (+ (ngit-xdiff--count-lines old 0 p)
                             (ngit-xdiff--count-lines old qa (length old))))
                 (n1 (+ outside m1)) (n2 (+ outside m2))
                 (rchg1 (make-vector (+ m1 2) 0)) (rchg2 (make-vector (+ m2 2) 0))
                 (add 0) (del 0) (k 1))
            (ngit-xdiff--mark-middle
             mid (ngit-xdiff--whole-counts old p qa mid n1 n2) n1 n2 0
             (aref mid 2) (aref mid 3) rchg1 rchg2)
            (while (<= k m1)
              (when (= (aref rchg1 k) 1) (setq del (1+ del)))
              (setq k (1+ k)))
            (setq k 1)
            (while (<= k m2)
              (when (= (aref rchg2 k) 1) (setq add (1+ add)))
              (setq k (1+ k)))
            (cons add del)))))))

(defun ngit-xdiff--near-edge-p (reach len head tail margin)
  "Whether REACH came within MARGIN of a cut edge of a window of LEN records.
HEAD and TAIL tell whether the window leaves records of the file out."
  (or (and head (< (car reach) margin))
      (and tail (> (cdr reach) (- len margin)))))

(defun ngit-xdiff--worth-trimming (old new)
  "Return the byte trim of OLD and NEW when a trimmed diff pays, else nil."
  (let ((unsplit (+ (if (gethash old ngit-xdiff--split-shared-cache) 0 (length old))
                    (if (gethash new ngit-xdiff--split-shared-cache) 0 (length new)))))
    (and (> unsplit 0)
         (let* ((trim (ngit-xdiff--bytes-trim old new))
                (p (nth 0 trim)))
           (and (< (* 100 (+ (- (nth 1 trim) p) (- (nth 2 trim) p)))
                   (* ngit-xdiff--trim-share unsplit))
                trim)))))

(defun ngit-xdiff--unified-trimmed (old new context indent-heuristic trim)
  "Return the hunks between the unequal files OLD and NEW."
  (let* ((p (nth 0 trim)) (qa (nth 1 trim)) (qb (nth 2 trim))
         (mid (ngit-xdiff--middle old new p qa qb))
         (m1 (length (aref mid 2))) (m2 (length (aref mid 3)))
         (nhead (ngit-xdiff--count-lines old 0 p))
         (ntail (and (aref mid 7) (ngit-xdiff--count-lines old qa (length old))))
         (n1 (and ntail (+ nhead m1 ntail))) (n2 (and ntail (+ nhead m2 ntail)))
         (others (and ntail (ngit-xdiff--whole-counts old p qa mid n1 n2)))
         (margin (max ngit-xdiff--margin context))
         (width (max ngit-xdiff--window (+ context 70)))
         (result nil))
    (while (not result)
      (let* ((lo p) (npre 0) (hi qa) (npost 0) (la (length old)) pre post)
        (when (> width 0)
          (ngit-xdiff--back old p (lambda (beg _end)
                                    (setq lo beg npre (1+ npre))
                                    (>= npre width)))
          (while (and (< npost width) (< hi la))
            (setq hi (ngit-xdiff--next old hi la) npost (1+ npost))))
        (setq pre (ngit-xdiff--split (substring old lo p))
              post (ngit-xdiff--split (substring old qa hi)))
        (let* ((table (aref mid 4))
               (classes (lambda (recs)
                          (let ((v (make-vector (length recs) 0)) (i 0) k)
                            (while (< i (length recs))
                              (setq k (gethash (aref recs i) table))
                              (unless k
                                (setq k (1- (hash-table-count table)))
                                (puthash (aref recs i) k table))
                              (aset v i k)
                              (setq i (1+ i)))
                            v)))
               (hpre (funcall classes pre)) (hpost (funcall classes post))
               (ha1 (vconcat hpre (aref mid 2) hpost))
               (ha2 (vconcat hpre (aref mid 3) hpost))
               (recs1 (vconcat pre (aref mid 0) post))
               (recs2 (vconcat pre (aref mid 1) post))
               (w1 (length ha1)) (w2 (length ha2))
               (rchg1 (make-vector (+ w1 2) 0)) (rchg2 (make-vector (+ w2 2) 0))
               (xdf1 (vector w1 ha1 rchg1 recs1 (make-vector (max w1 1) -2)))
               (xdf2 (vector w2 ha2 rchg2 recs2 (make-vector (max w2 1) -2)))
               (reach1 (cons w1 0)) (reach2 (cons w2 0))
               (head (> lo 0)) (tail (< hi la)))
          (ngit-xdiff--mark-middle mid others n1 n2 npre ha1 ha2 rchg1 rchg2)
          (let ((ngit-xdiff--compact-reach reach1))
            (ngit-xdiff--change-compact xdf1 xdf2 indent-heuristic))
          (let ((ngit-xdiff--compact-reach reach2))
            (ngit-xdiff--change-compact xdf2 xdf1 indent-heuristic))
          (if (or (ngit-xdiff--near-edge-p reach1 w1 head tail margin)
                  (ngit-xdiff--near-edge-p reach2 w2 head tail margin))
              (setq width (* width 8))
            (setq result
                  (ngit-xdiff--emit recs1 recs2
                                    (ngit-xdiff--build-script rchg1 w1 rchg2 w2)
                                    context (- nhead npre) old lo))))))
    result))

;;;; Kernel marks

(defun ngit-xdiff--u32-vector (address from to)
  "Return the words FROM below TO of the u32 array at ADDRESS."
  (let ((v (make-vector (- to from) 0)) (i from))
    (while (< i to)
      (aset v (- i from) (ptr-read-u32 address (* 4 i)))
      (setq i (1+ i)))
    v))

(defun ngit-xdiff--mark-vector (address from to)
  "Return the change marks of records FROM below TO as `rchg' of a window."
  (let ((v (make-vector (+ (- to from) 2) 0))
        (s (ptr-read-bytes (+ address 1 from) (- to from)))
        (i 0))
    (while (setq i (string-search "\1" s i))
      (setq i (1+ i))
      (aset v i 1))
    v))

(defun ngit-xdiff--unified-kernel (old new context indent-heuristic run)
  "`ngit-xdiff-unified' from the marks, classes and offsets of RUN.
No record strings are made: compaction and emission read the lines of
OLD and NEW at the kernel's offsets."
  (let* ((work (aref run 1)) (n1 (aref run 2)) (n2 (aref run 3))
         (off1 (+ work 64))
         (off2 (+ off1 (logand (+ (* 4 (1+ n1)) 7) -8)))
         (class1 (+ off2 (logand (+ (* 4 (1+ n2)) 7) -8)))
         (class2 (+ class1 (logand (+ (* 4 n1) 7) -8)))
         (marks1 (+ class2 (logand (+ (* 4 n2) 7) -8)))
         (marks2 (+ marks1 (logand (+ n1 9) -8)))
         (h (ptr-read-u64 work 48)) (tail-n (ptr-read-u64 work 56))
         (margin (max ngit-xdiff--margin context))
         (width (max ngit-xdiff--window (+ context 70)))
         (result nil))
    ;; Changes spread over most of a file: take all of it at once.
    (when (>= (* 100 (- (ptr-read-u32 off1 (* 4 (- n1 tail-n)))
                        (ptr-read-u32 off1 (* 4 h))))
              (* ngit-xdiff--trim-share (length old)))
      (setq width (max n1 n2)))
    (while (not result)
      (let* ((lo (max 0 (- h width)))
             (hi1 (min n1 (+ (- n1 tail-n) width)))
             (hi2 (min n2 (+ (- n2 tail-n) width)))
             (w1 (- hi1 lo)) (w2 (- hi2 lo))
             (recs1 (list old off1 lo w1))
             (recs2 (list new off2 lo w2))
             (rchg1 (ngit-xdiff--mark-vector marks1 lo hi1))
             (rchg2 (ngit-xdiff--mark-vector marks2 lo hi2))
             (xdf1 (vector w1 (ngit-xdiff--u32-vector class1 lo hi1) rchg1
                           recs1 (make-vector (max w1 1) -2)))
             (xdf2 (vector w2 (ngit-xdiff--u32-vector class2 lo hi2) rchg2
                           recs2 (make-vector (max w2 1) -2)))
             (reach1 (cons w1 0)) (reach2 (cons w2 0))
             (head (> lo 0)) (tail (or (< hi1 n1) (< hi2 n2))))
        (let ((ngit-xdiff--compact-reach reach1))
          (ngit-xdiff--change-compact xdf1 xdf2 indent-heuristic))
        (let ((ngit-xdiff--compact-reach reach2))
          (ngit-xdiff--change-compact xdf2 xdf1 indent-heuristic))
        (if (or (ngit-xdiff--near-edge-p reach1 w1 head tail margin)
                (ngit-xdiff--near-edge-p reach2 w2 head tail margin))
            (setq width (* width 8))
          (let ((script (ngit-xdiff--build-script rchg1 w1 rchg2 w2)))
            (setq result
                  (if script
                      (ngit-xdiff--emit recs1 recs2 script context lo)
                    ""))))))
    result))

;;;; Entry point

(defun ngit-xdiff--diff-script (recs1 recs2 &optional indent-heuristic)
  "Return an xdiff edit script between record vectors RECS1 and RECS2.
Each script entry is [OLD-START NEW-START OLD-COUNT NEW-COUNT].  Apply
XDF_INDENT_HEURISTIC when INDENT-HEURISTIC is non-nil.
When one side is empty the script is that whole side, which the full
computation also returns; an added or deleted file then skips
classifying every line."
  (let* ((n1 (length recs1)) (n2 (length recs2))
         (script (cond ((and (= n1 0) (= n2 0)) nil)
                       ((= n1 0) (list (vector 0 0 0 n2)))
                       ((= n2 0) (list (vector 0 0 n1 0)))
                       (t (ngit-xdiff--diff-script-1 recs1 recs2 indent-heuristic)))))
    (setq script
          (if (or ngit-xdiff-ignore-regexes
                  (memq 'ignore-blank-lines ngit-xdiff--whitespace-options))
              ;; xdl_mark_ignorable_lines runs only for --ignore-blank-lines;
              ;; -I alone marks just the changes its regexes match.
              (let ((blank (memq 'ignore-blank-lines ngit-xdiff--whitespace-options)))
                (mapcar (lambda (change)
                          (vconcat change
                                   (vector
                                    (and blank
                                         (ngit-xdiff--blank-range-p recs1 (aref change 0) (aref change 2))
                                         (ngit-xdiff--blank-range-p recs2 (aref change 1) (aref change 3))))))
                        script))
            script))
    (if ngit-xdiff-ignore-regexes
        (progn
          (require 'ngit-diff-options)
          (ngit-diff-options--filter-ignored-script
           recs1 recs2 script ngit-xdiff-ignore-regexes))
      script)))

(defun ngit-xdiff--do-diff (r1 r2 rchg1 rchg2)
  "Run xdl_do_diff on cleanup results R1 and R2, marking RCHG1 and RCHG2."
  (let* ((nreff1 (length (car r1))) (nreff2 (length (car r2)))
         (ndiags (+ nreff1 nreff2 3)))
    (setq ngit-xdiff--kvdf (make-vector (+ ndiags 1) 0))
    (setq ngit-xdiff--kvdb (make-vector (+ ndiags 1) 0))
    (setq ngit-xdiff--koff (1+ nreff2))
    (setq ngit-xdiff--mxcost (max (ngit-xdiff--bogosqrt ndiags)
                                  ngit-xdiff--max-cost-min))
    (ngit-xdiff--recs-cmp (cdr r1) (car r1) rchg1 0 nreff1
                          (cdr r2) (car r2) rchg2 0 nreff2
                          (eq ngit-xdiff-algorithm 'minimal))
    (setq ngit-xdiff--kvdf nil ngit-xdiff--kvdb nil)))

(defun ngit-xdiff--mark-changes (recs1 recs2)
  "Classify RECS1 and RECS2 and mark their changed records, as xdiff does
before compaction.  Return [HA1 HA2 RCHG1 RCHG2]: class indices and
change marks (index K+1 for record K)."
  (let* ((n1 (length recs1)) (n2 (length recs2))
         (table (make-hash-table :test 'equal :size (+ n1 n2 1)))
         (counts (vector (make-vector (+ n1 n2 1) 0)
                         (make-vector (+ n1 n2 1) 0)))
         ha1 ha2 rchg1 rchg2 dstart dend1 dend2 r1 r2 lim i)
    (puthash :count 0 table)
    (setq ha1 (ngit-xdiff--classify recs1 table counts 0))
    (setq ha2 (ngit-xdiff--classify recs2 table counts 1))
    (setq rchg1 (make-vector (+ n1 2) 0))
    (setq rchg2 (make-vector (+ n2 2) 0))
    (if (memq ngit-xdiff-algorithm '(patience histogram))
        (progn
          (require 'ngit-xdiff-strategies)
          (ngit-xdiff--strategy-mark ha1 ha2 recs1 recs2 rchg1 rchg2))
      ;; xdl_trim_ends
      (setq i 0 lim (min n1 n2))
      (while (and (< i lim) (eq (aref ha1 i) (aref ha2 i)))
        (setq i (1+ i)))
      (setq dstart i)
      (setq lim (- lim i) i 0)
      (while (and (< i lim)
                  (eq (aref ha1 (- n1 1 i)) (aref ha2 (- n2 1 i))))
        (setq i (1+ i)))
      (setq dend1 (- n1 i 1) dend2 (- n2 i 1))
      ;; xdl_cleanup_records
      (setq r1 (ngit-xdiff--cleanup ha1 n1 dstart dend1 (aref counts 1) rchg1))
      (setq r2 (ngit-xdiff--cleanup ha2 n2 dstart dend2 (aref counts 0) rchg2))
      (ngit-xdiff--do-diff r1 r2 rchg1 rchg2))
    (vector ha1 ha2 rchg1 rchg2)))

(defun ngit-xdiff--diff-script-1 (recs1 recs2 indent-heuristic)
  "The general case of `ngit-xdiff--diff-script'."
  (let* ((n1 (length recs1)) (n2 (length recs2))
         (m (ngit-xdiff--mark-changes recs1 recs2))
         (ha1 (aref m 0)) (ha2 (aref m 1)) (rchg1 (aref m 2)) (rchg2 (aref m 3)))
    (let ((xdf1 (vector n1 ha1 rchg1 recs1 (make-vector (max n1 1) -2)))
          (xdf2 (vector n2 ha2 rchg2 recs2 (make-vector (max n2 1) -2))))
      (ngit-xdiff--change-compact xdf1 xdf2 indent-heuristic)
      (ngit-xdiff--change-compact xdf2 xdf1 indent-heuristic))
    (ngit-xdiff--build-script rchg1 n1 rchg2 n2)))

(defun ngit-xdiff--blank-range-p (recs start count)
  "Whether COUNT records at START in RECS are all blank, as xdl_blankline."
  (let ((i start) (end (+ start count)) (blank t) rec j n
        (flex (or (memq 'ignore-all-space ngit-xdiff--whitespace-options)
                  (memq 'ignore-space-change ngit-xdiff--whitespace-options)
                  (memq 'ignore-space-at-eol ngit-xdiff--whitespace-options)
                  (memq 'ignore-cr-at-eol ngit-xdiff--whitespace-options))))
    (while (and blank (< i end))
      (setq rec (aref recs i) j 0 n (length (aref recs i)))
      (when (and (> n 0) (= (aref rec (1- n)) 10)) (setq n (1- n)))
      (while (and (< j n) (ngit-xdiff--ws-byte-p (aref rec j)))
        (setq j (1+ j)))
      ;; xdl_blankline: without whitespace flags a record of at most one
      ;; byte is blank, so a lone final character without newline counts.
      (unless (if flex (= j n) (<= (length rec) 1))
        (setq blank nil))
      (setq i (1+ i)))
    blank))

(defun ngit-xdiff--ignored-hunk (script-tail context &optional inter-hunk-context)
  "Return (START . LAST) tails for the next emitted hunk.
Port of xdl_get_hunk from Git's xdiff/xemit.c.  Atoms marked at slot 4
are blank-only changes and may be omitted when distant from real changes.
INTER-HUNK-CONTEXT widens the merge distance as interhunkctxlen does."
  (let ((start script-tail) prev next last
        (max-common (+ (* 2 context) (or inter-hunk-context 0)))
        (max-ignorable context) (ignored 0) distance)
    ;; Discard leading ignorable atoms too far from the next real change.
    (setq prev start next (cdr prev))
    (while (and prev (aref (car prev) 4))
      (when (or (null next)
                (>= (- (aref (car next) 0)
                       (+ (aref (car prev) 0) (aref (car prev) 2)))
                    max-ignorable))
        (setq start next))
      (setq prev next next (and prev (cdr prev))))
    (when start
      (setq last start prev start next (cdr prev))
      (while next
        (setq distance (- (aref (car next) 0)
                          (+ (aref (car prev) 0) (aref (car prev) 2))))
        (if (> distance max-common)
            (setq next nil)
          (cond
           ((and (< distance max-ignorable)
                 (or (not (aref (car next) 4)) (eq last prev)))
            (setq last next ignored 0))
           ((and (< distance max-ignorable) (aref (car next) 4))
            (setq ignored (+ ignored (aref (car next) 3))))
           ((and (not (eq last prev))
                 (> (- (+ (aref (car next) 0) ignored)
                       (+ (aref (car last) 0) (aref (car last) 2)))
                    max-common))
            (setq next nil))
           ((not (aref (car next) 4))
            (setq last next ignored 0))
           (t
            (setq ignored (+ ignored (aref (car next) 3)))))
          (when next (setq prev next next (cdr next)))))
      (cons start last))))

(defun ngit-xdiff--tail-cut (a common)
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

(defun ngit-xdiff--trim-common-tail (old new)
  "Return (OLD . NEW) as git's diffs with no context lines see them.
The diff, its record counts and compaction see only the shortened files.
Not for merges, nor when function context is asked for."
  (let* ((la (length old)) (lb (length new)) (small (min la lb)) (done 0))
    (while (and (<= (+ done 1024) small)
                (string= (substring old (- la done 1024) (- la done))
                         (substring new (- lb done 1024) (- lb done))))
      (setq done (+ done 1024)))
    (let ((cut (ngit-xdiff--tail-cut old done)))
      (if (= cut 0)
          (cons old new)
        (cons (substring old 0 (- la cut)) (substring new 0 (- lb cut)))))))

(defun ngit-xdiff--one-sided (text sign)
  "Return the one hunk which adds (SIGN \"+\") or deletes (\"-\") all of TEXT.
TEXT is not empty.  This is what `ngit-xdiff--emit' writes for it, without
making a string per record."
  (let* ((end (length text))
         (open (not (eq (aref text (1- end)) 10)))
         (body (if open text (substring text 0 (1- end))))
         (range (ngit-xdiff--hunk-range 1 (ngit-xdiff--count-lines text 0 end))))
    (concat (if (equal sign "+") "@@ -0,0 +" "@@ -") range
            (if (equal sign "+") " @@\n" " +0,0 @@\n")
            sign (string-replace "\n" (concat "\n" sign) body)
            (if open "\n\\ No newline at end of file\n" "\n"))))

(defun ngit-xdiff--unified-lisp (old new context heuristic)
  "`ngit-xdiff-unified' of unequal OLD and NEW without the kernel."
  ;; An added or deleted file has no common part, and the script of
  ;; `ngit-xdiff--diff-script' needs no classes then.
  (let ((trim (and (ngit-xdiff--plain-p) (> (length old) 0) (> (length new) 0)
                   (ngit-xdiff--worth-trimming old new))))
    (cond
     (trim (ngit-xdiff--unified-trimmed old new context heuristic trim))
     ((and (ngit-xdiff--plain-p) (= (length old) 0))
      (ngit-xdiff--one-sided new "+"))
     ((and (ngit-xdiff--plain-p) (= (length new) 0))
      (ngit-xdiff--one-sided old "-"))
     (t
      (let* ((recs1 (ngit-xdiff--split-shared old))
             (recs2 (ngit-xdiff--split-shared new))
             (script (ngit-xdiff--diff-script recs1 recs2 heuristic)))
        (if script
            (ngit-xdiff--emit recs1 recs2 script context)
          ""))))))

(defun ngit-xdiff-unified (old new context &optional no-indent-heuristic)
  "Return git-style unified diff hunks between unibyte strings OLD and NEW.
CONTEXT is the number of context lines.  NO-INDENT-HEURISTIC disables
xdiff's indent heuristic; existing callers keep it enabled.
Return \"\" when equal."
  (if (string= old new)
      ""
    (when (eql context 0)
      (let ((cut (ngit-xdiff--trim-common-tail old new)))
        (setq old (car cut) new (cdr cut))))
    (let* ((heuristic (and (not no-indent-heuristic) ngit-xdiff-indent-heuristic))
           (run (and (ngit-xdiff--plain-p) (> (length old) 0) (> (length new) 0)
                     (not (string= old new))
                     (ngit-codec-xdiff--prepare old new))))
      (if run
          (unwind-protect
              (ngit-xdiff--unified-kernel old new context heuristic run)
            (nl-ffi-memory-release (aref run 0)))
        (ngit-xdiff--unified-lisp old new context heuristic)))))

(defun ngit-xdiff-changed-lines (old new &optional context)
  "Return (ADDED . DELETED) lines between OLD and NEW, as git's diffstat.
The counts are those of the whole files, as xdiff classifies them:
identical leading and trailing lines decide which changed lines
xdl_cleanup_records may discard, so forgetting them changes the result
\(53-mu4e-tools.org in anvil: 25/13, 23/11 when cut).  Compaction moves
changes but never changes their number, so it is skipped.  Only plain
options use `ngit-xdiff--changed-lines-trimmed'; the others split both
files with `ngit-xdiff--split-shared'."
  (if (string= old new)
      (cons 0 0)
    (when (eql context 0)
      (let ((cut (ngit-xdiff--trim-common-tail old new)))
        (setq old (car cut) new (cdr cut))))
    (cond
     ((and (ngit-xdiff--plain-p) (string= old new)) (cons 0 0))
     ((and (ngit-xdiff--plain-p)
           (> (length old) 0) (> (length new) 0)
           (ngit-codec-xdiff-changed-lines old new)))
     ((and (ngit-xdiff--plain-p)
           (let ((trim (ngit-xdiff--worth-trimming old new)))
             (and trim (ngit-xdiff--changed-lines-trimmed old new trim)))))
     ((or ngit-xdiff-ignore-regexes
            (memq 'ignore-blank-lines ngit-xdiff--whitespace-options))
        (let* ((recs1 (ngit-xdiff--split-shared old))
               (recs2 (ngit-xdiff--split-shared new))
               (script (ngit-xdiff--diff-script recs1 recs2 t))
               (tail script) (add 0) (del 0) hunk last)
          (if (or ngit-xdiff-ignore-regexes
                  (memq 'ignore-blank-lines ngit-xdiff--whitespace-options))
              (while tail
                (setq hunk (ngit-xdiff--ignored-hunk tail (or context 3)))
                (if (not hunk)
                    (setq tail nil)
                  (setq last (cdr hunk) tail (car hunk))
                  (while tail
                    (setq del (+ del (aref (car tail) 2))
                          add (+ add (aref (car tail) 3)))
                    (if (eq tail last) (setq tail nil) (setq tail (cdr tail))))
                  (setq tail (cdr last))))
            (dolist (change script)
              (setq del (+ del (aref change 2))
                    add (+ add (aref change 3)))))
          (cons add del)))
     ;; Nothing to compare in an added or deleted file.
     ((or (= (length old) 0) (= (length new) 0))
      (cons (ngit-xdiff--count-lines new 0 (length new))
            (ngit-xdiff--count-lines old 0 (length old))))
     (t
      (let* ((m (ngit-xdiff--mark-changes (ngit-xdiff--split-shared old)
                                        (ngit-xdiff--split-shared new)))
           (rchg1 (aref m 2)) (rchg2 (aref m 3))
           (add 0) (del 0) (k 1) (n1 (- (length rchg1) 2)) (n2 (- (length rchg2) 2)))
      (while (<= k n1) (when (= (aref rchg1 k) 1) (setq del (1+ del))) (setq k (1+ k)))
      (setq k 1)
      (while (<= k n2) (when (= (aref rchg2 k) 1) (setq add (1+ add))) (setq k (1+ k)))
      (cons add del))))))

(provide 'ngit-xdiff)

;;; ngit-xdiff.el ends here
;;
