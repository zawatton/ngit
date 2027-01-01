;;; ngit-xdiff.el --- Byte-exact port of git's xdiff unified diff  -*- lexical-binding: t; -*-

;;; Commentary:

;; A port of git 2.47 xdiff (xprepare.c, xdiffi.c, xemit.c) restricted to
;; the settings `git diff' uses by default: Myers algorithm without
;; XDF_NEED_MINIMAL, indent heuristic on, interhunk context 0 and the
;; default function-name matcher (def_ff).  Only plain Emacs Lisp is used
;; (no cl-lib) so the file runs on the NeLisp standalone runtime.
;;
;; The algorithm which does not depend on an option is in nl-xdiff.el; this
;; file adds the options, the trimmed diffs and ngit's native kernel cache.
;;
;; Entry point: (ngit-xdiff-unified OLD NEW CONTEXT) returns the hunks as a
;; unibyte string, or "" when the inputs are equal.
;;

;; Representation notes (see also nl-xdiff.el):
;; - A record is one line including its trailing "\n" (the last line may
;;   lack it), exactly as xdiff stores records.
;; - Records are classified into equality classes (`ha' = class index).
;; - `rchg' vectors have one slot of padding on each side: C index I is
;;   stored at vector index (1+ I), so rchg[-1] and rchg[nrec] read 0.
;; - Myers kvdf/kvdb arrays are vectors addressed with offset KOFF.

;;; Code:

(require 'ngit-codec-xdiff)
(require 'nl-xdiff)
(declare-function ptr-read-u32 "ext:nelisp")
(declare-function nl-ffi-memory-release "ext:nelisp")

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
  "Like `nl-xdiff--split', reusing the records of a recent identical S.
The match is by identity: `ngit--diff-blob' returns the same string for
the same blob, and log -p and log --stat diff most blobs twice, once as
the new side of a commit and once as the old side of the next.  Callers
must not modify the result."
  (or (gethash s ngit-xdiff--split-shared-cache)
      (let ((recs (nl-xdiff--split s)))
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

(defun ngit-xdiff--classify (recs table counts which)
  "`nl-xdiff--classify' of RECS under `ngit-xdiff--whitespace-options'.
Original records stay in use for output and indent; only the equality keys
are normalized, as xdl_recmatch/xdl_hash_record do."
  (nl-xdiff--classify (if ngit-xdiff--whitespace-options
                          (ngit-xdiff--record-keys recs)
                        recs)
                      table counts which))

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

(defvar ngit-xdiff-find-func nil
  "Function taking a record and returning its hunk-header text, or nil.
Non-nil replaces `nl-xdiff--def-ff' (xdemitconf_t.find_func); callers bind
it for one file pair when a userdiff driver supplies a pattern.")

(defmacro ngit-xdiff--ff (rec)
  "Header text of record REC by `ngit-xdiff-find-func', else the default."
  `(if ngit-xdiff-find-func
       (funcall ngit-xdiff-find-func ,rec)
     (nl-xdiff--def-ff ,rec)))

;;;; Trimmed diffs
;; The common head and tail of the two files are found by comparing bytes;
;; only the lines between them are split and classified.  The result is that
;; of the whole files: xdl_cleanup_records still sees how often a middle
;; record occurs in the other whole file (up to mlim), and compaction runs on
;; a window that grows until no group comes near a cut edge.

(defconst ngit-xdiff--block 32768)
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
  (let* ((recs1 (nl-xdiff--split (substring old p qa)))
         (recs2 (nl-xdiff--split (substring new p qb)))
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
         (mlim1 (nl-xdiff--mlim n1)) (mlim2 (nl-xdiff--mlim n2))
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
      (nl-xdiff--do-diff
       (nl-xdiff--cleanup ha1 (length ha1) s (1- end1) (car others) rchg1 n1)
       (nl-xdiff--cleanup ha2 (length ha2) s (1- end2) (cdr others) rchg2 n2)
       rchg1 rchg2 (eq ngit-xdiff-algorithm 'minimal)))))

(defun ngit-xdiff--changed-lines-trimmed (old new trim)
  "Return (ADDED . DELETED) for the unequal files OLD and NEW."
  (let* ((p (nth 0 trim)) (qa (nth 1 trim)) (qb (nth 2 trim)))
    (if (or (= p qa) (= p qb))
        (cons (nl-xdiff--count-lines new p qb) (nl-xdiff--count-lines old p qa))
      (let* ((mid (ngit-xdiff--middle old new p qa qb))
             (m1 (length (aref mid 2))) (m2 (length (aref mid 3))))
        (if (not (aref mid 7))
            (cons m2 m1)
          (let* ((outside (+ (nl-xdiff--count-lines old 0 p)
                             (nl-xdiff--count-lines old qa (length old))))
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

(defun ngit-xdiff--worth-trimming (old new)
  "Return the byte trim of OLD and NEW when a trimmed diff pays, else nil."
  (let ((unsplit (+ (if (gethash old ngit-xdiff--split-shared-cache) 0 (length old))
                    (if (gethash new ngit-xdiff--split-shared-cache) 0 (length new)))))
    (and (> unsplit 0)
         (let* ((trim (ngit-xdiff--bytes-trim old new))
                (p (nth 0 trim)))
           (and (< (* 100 (+ (- (nth 1 trim) p) (- (nth 2 trim) p)))
                   (* nl-xdiff--trim-share unsplit))
                trim)))))

(defun ngit-xdiff--unified-trimmed (old new context indent-heuristic trim)
  "Return the hunks between the unequal files OLD and NEW."
  (let* ((p (nth 0 trim)) (qa (nth 1 trim)) (qb (nth 2 trim))
         (mid (ngit-xdiff--middle old new p qa qb))
         (m1 (length (aref mid 2))) (m2 (length (aref mid 3)))
         (nhead (nl-xdiff--count-lines old 0 p))
         (ntail (and (aref mid 7) (nl-xdiff--count-lines old qa (length old))))
         (n1 (and ntail (+ nhead m1 ntail))) (n2 (and ntail (+ nhead m2 ntail)))
         (others (and ntail (ngit-xdiff--whole-counts old p qa mid n1 n2)))
         (margin (max nl-xdiff--margin context))
         (width (max nl-xdiff--window (+ context 70)))
         (result nil))
    (while (not result)
      (let* ((lo p) (npre 0) (hi qa) (npost 0) (la (length old)) pre post)
        (when (> width 0)
          (nl-xdiff--back old p (lambda (beg _end)
                                    (setq lo beg npre (1+ npre))
                                    (>= npre width)))
          (while (and (< npost width) (< hi la))
            (setq hi (ngit-xdiff--next old hi la) npost (1+ npost))))
        (setq pre (nl-xdiff--split (substring old lo p))
              post (nl-xdiff--split (substring old qa hi)))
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
          (let ((nl-xdiff--compact-reach reach1))
            (nl-xdiff--change-compact xdf1 xdf2 indent-heuristic))
          (let ((nl-xdiff--compact-reach reach2))
            (nl-xdiff--change-compact xdf2 xdf1 indent-heuristic))
          (if (or (nl-xdiff--near-edge-p reach1 w1 head tail margin)
                  (nl-xdiff--near-edge-p reach2 w2 head tail margin))
              (setq width (* width 8))
            (setq result
                  (ngit-xdiff--emit recs1 recs2
                                    (nl-xdiff--build-script rchg1 w1 rchg2 w2)
                                    context (- nhead npre) old lo))))))
    result))

;;;; Entry point

(defun ngit-xdiff--emit (recs1 recs2 script ctx &optional offset old start-byte)
  "`nl-xdiff--emit' under the current function-name and ignore options."
  (nl-xdiff--emit recs1 recs2 script ctx offset old start-byte
                  ngit-xdiff-find-func
                  (and (or ngit-xdiff-ignore-regexes
                           (memq 'ignore-blank-lines ngit-xdiff--whitespace-options))
                       #'ngit-xdiff--ignored-hunk)))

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

(defun ngit-xdiff--mark-changes (recs1 recs2)
  "Classify RECS1 and RECS2 and mark their changed records, as xdiff does
before compaction.  Return [HA1 HA2 RCHG1 RCHG2]: class indices and
change marks (index K+1 for record K)."
  (let* ((n1 (length recs1)) (n2 (length recs2))
         (table (make-hash-table :test 'equal :size (+ n1 n2 1)))
         (counts (vector (make-vector (+ n1 n2 1) 0)
                         (make-vector (+ n1 n2 1) 0)))
         ha1 ha2 rchg1 rchg2)
    (puthash :count 0 table)
    (setq ha1 (ngit-xdiff--classify recs1 table counts 0))
    (setq ha2 (ngit-xdiff--classify recs2 table counts 1))
    (setq rchg1 (make-vector (+ n1 2) 0))
    (setq rchg2 (make-vector (+ n2 2) 0))
    (if (memq ngit-xdiff-algorithm '(patience histogram))
        (progn
          (require 'ngit-xdiff-strategies)
          (ngit-xdiff--strategy-mark ha1 ha2 recs1 recs2 rchg1 rchg2))
      (nl-xdiff--mark-myers ha1 ha2 n1 n2 counts rchg1 rchg2
                            (eq ngit-xdiff-algorithm 'minimal)))
    (vector ha1 ha2 rchg1 rchg2)))

(defun ngit-xdiff--diff-script-1 (recs1 recs2 indent-heuristic)
  "The general case of `ngit-xdiff--diff-script'."
  (nl-xdiff--compacted-script recs1 recs2 (ngit-xdiff--mark-changes recs1 recs2)
                              indent-heuristic))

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

(defun ngit-xdiff--unified-lisp (old new context heuristic)
  "`ngit-xdiff-unified' of unequal OLD and NEW without the kernel."
  ;; An added or deleted file has no common part, and the script of
  ;; `ngit-xdiff--diff-script' needs no classes then.
  (let ((trim (and (ngit-xdiff--plain-p) (> (length old) 0) (> (length new) 0)
                   (ngit-xdiff--worth-trimming old new))))
    (cond
     (trim (ngit-xdiff--unified-trimmed old new context heuristic trim))
     ((and (ngit-xdiff--plain-p) (= (length old) 0))
      (nl-xdiff--one-sided new "+"))
     ((and (ngit-xdiff--plain-p) (= (length new) 0))
      (nl-xdiff--one-sided old "-"))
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
      (let ((cut (nl-xdiff--trim-common-tail old new)))
        (setq old (car cut) new (cdr cut))))
    (let* ((heuristic (and (not no-indent-heuristic) ngit-xdiff-indent-heuristic))
           (run (and (ngit-xdiff--plain-p) (> (length old) 0) (> (length new) 0)
                     (not (string= old new))
                     (ngit-codec-xdiff--prepare old new))))
      (if run
          (unwind-protect
              (nl-xdiff--unified-kernel old new context heuristic run
                                          ngit-xdiff-find-func)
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
      (let ((cut (nl-xdiff--trim-common-tail old new)))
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
      (cons (nl-xdiff--count-lines new 0 (length new))
            (nl-xdiff--count-lines old 0 (length old))))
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
