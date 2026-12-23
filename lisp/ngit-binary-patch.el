;;; ngit-binary-patch.el --- Git binary patch bodies -*- lexical-binding: t; -*-

;;; Commentary:
;; format-patch needs binary bodies when an attribute selector includes -diff.
;; Each direction is a deflated delta (diff-delta.c) when one is smaller
;; than the deflated literal, as diff.c's emit_binary_diff_explicit does.
;; Input accepts literal and delta bodies and verifies both object names.

;;; Code:

(defconst ngit-binary-patch--alphabet
  "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz!#$%&()*+-;<=>?@^_`{|}~")

(defconst ngit-binary-patch--decode
  (let ((table (make-vector 256 -1)) (i 0))
    (while (< i 85)
      (aset table (aref ngit-binary-patch--alphabet i) i)
      (setq i (1+ i)))
    table))

(defun ngit-binary-patch--corrupt (lines position)
  (ngit-native-write-stderr
   (format "error: corrupt binary patch at line %d: %s\n" (1+ position)
           (if (< position (length lines))
               (ngit-patch--strip-line (aref lines position)) "")))
  (ngit--die-with 128 "error: No valid patches in input (allow with \"--allow-empty\")"))

(defun ngit-binary-patch--decode-line (lines position)
  "Decode one length-prefixed base85 line in four-byte words."
  (let* ((line (aref lines position)) (size (length line))
         (first (aref line 0))
         (count (cond ((and (<= ?A first) (<= first ?Z)) (1+ (- first ?A)))
                      ((and (<= ?a first) (<= first ?z)) (+ 27 (- first ?a)))))
         (maximum (* 4 (/ (- size 2) 5)))
         (offset 1) (parts nil) (table ngit-binary-patch--decode))
    (unless (and (>= size 7) (= (aref line (1- size)) ?\n)
                 (= (% (- size 2) 5) 0) count
                 (<= count maximum) (> count (- maximum 4)))
      (ngit-binary-patch--corrupt lines position))
    (while (< offset (- size 1))
      (let* ((a (aref table (aref line offset)))
             (b (aref table (aref line (+ offset 1))))
             (c (aref table (aref line (+ offset 2))))
             (d (aref table (aref line (+ offset 3))))
             (e (aref table (aref line (+ offset 4))))
             (word (+ (* (+ (* (+ (* (+ (* a 85) b) 85) c) 85) d) 85) e)))
        (when (< (min a b c d e) 0)
          (ngit-native-write-stderr
           (format "error: invalid base85 alphabet %c\n"
                   (aref line (+ offset (cond ((< a 0) 0) ((< b 0) 1)
                                             ((< c 0) 2) ((< d 0) 3) (t 4))))))
          (ngit-binary-patch--corrupt lines position))
        (when (> word #xffffffff)
          (ngit-native-write-stderr
           (format "error: invalid base85 sequence %s\n" (substring line offset (+ offset 5))))
          (ngit-binary-patch--corrupt lines position))
        (push (ngit--be32-bytes word) parts))
      (setq offset (+ offset 5)))
    (substring (apply #'concat (nreverse parts)) 0 count)))

(defun ngit-binary-patch--hunk (lines position)
  "Parse a binary hunk as (METHOD DATA NEXT-LINE), or nil if absent."
  (when (< position (length lines))
    (let* ((header (aref lines position))
           (method (cond ((string-prefix-p "literal " header) 'literal)
                         ((string-prefix-p "delta " header) 'delta))))
      (when method
        (let ((size (string-to-number (substring header (if (eq method 'literal) 8 6))))
              (parts nil) inflated)
          (setq position (1+ position))
          (while (and (< position (length lines)) (not (equal (aref lines position) "\n")))
            (push (ngit-binary-patch--decode-line lines position) parts)
            (setq position (1+ position)))
          (unless (< position (length lines))
            (ngit-binary-patch--corrupt lines position))
          (let ((data (apply #'concat (nreverse parts))))
            (ptr-write-bytes (ngit-native--buffer-address 0 (length data)) data)
            (setq inflated (ngit-native--inflate-once (length data) (max 1 size))))
          (unless (and (= (car inflated) 0) (= (length (cadr inflated)) size))
            (ngit-binary-patch--corrupt lines position))
          (list method (cadr inflated) (1+ position)))))))

(defun ngit-binary-patch-parse (lines position)
  "Return ((FORWARD REVERSE) . NEXT-LINE), validating both binary bodies."
  (let ((forward (ngit-binary-patch--hunk lines position)) reverse)
    (unless forward
      (ngit-native-write-stderr (format "error: unrecognized binary patch at line %d\n" position))
      (ngit--die-with 128 "error: No valid patches in input (allow with \"--allow-empty\")"))
    (setq reverse (ngit-binary-patch--hunk lines (nth 2 forward)))
    (cons (list forward reverse) (nth 2 (or reverse forward)))))

(defvar ngit-binary-patch-quiet nil
  "Non-nil mutes errors, as apply.c's mute_routine does for --quiet.")

(defun ngit-binary-patch--fail (message &rest args)
  (unless ngit-binary-patch-quiet
    (ngit-native-write-stderr (concat "error: " (apply #'format message args) "\n")))
  (throw 'ngit-binary-patch-invalid nil))

(defun ngit-binary-patch--delta-size (delta position)
  "Read a delta size, stopping at the input end like get_delta_hdr_size."
  (let ((value 0) (shift 0) (more t))
    (while (and more (< position (length delta)))
      (let* ((byte (aref delta position)) (digit (logand byte 127))
             (effective (% shift 64)))
        (when (and (= shift 63) (> digit 1))
          (ngit--die-with 128 "fatal: size_t overflow: %d << %d" digit shift))
        ;; Keep the native 64-bit shift/result semantics for extended headers
        ;; without relying on arbitrary-precision bitwise operations.
        (when (> effective 57)
          (setq digit (logand digit (1- (ash 1 (- 64 effective))))))
        (setq value (logior value (ash digit effective))
              more (/= (logand byte 128) 0)
              shift (+ shift 7) position (1+ position))))
    (cons value position)))

(defun ngit-binary-patch--delta-bad (name &optional opcode)
  (ngit-native-write-stderr
   (if opcode "error: unexpected delta opcode 0\n" "error: delta replay has gone wild\n"))
  (ngit-binary-patch--fail "binary patch does not apply to '%s'" name))

(defun ngit-binary-patch--delta (source delta name)
  "Apply DELTA with patch-delta.c's bounds checks and diagnostic order."
  (when (< (length delta) 4)
    (ngit-binary-patch--fail "binary patch does not apply to '%s'" name))
  (let* ((base (ngit-binary-patch--delta-size delta 0))
         (source-size (length source)))
    ;; Check the base before reading the result size; a mismatched base is
    ;; a silent rejection, even if the remaining header is truncated.
    (unless (= (car base) source-size)
      (ngit-binary-patch--fail "binary patch does not apply to '%s'" name))
    (let* ((result (ngit-binary-patch--delta-size delta (cdr base)))
           (remaining (car result)) (position (cdr result))
           (size (length delta)) (parts nil))
      (while (< position size)
        (let ((command (aref delta position)))
          (setq position (1+ position))
          (cond
           ((/= (logand command 128) 0)
            (let ((offset 0) (count 0) (shift 0))
              (dolist (bit '(1 2 4 8))
                (when (/= (logand command bit) 0)
                  (when (>= position size) (ngit-binary-patch--delta-bad name))
                  (setq offset (logior offset (ash (aref delta position) shift))
                        position (1+ position)))
                (setq shift (+ shift 8)))
              (setq shift 0)
              (dolist (bit '(16 32 64))
                (when (/= (logand command bit) 0)
                  (when (>= position size) (ngit-binary-patch--delta-bad name))
                  (setq count (logior count (ash (aref delta position) shift))
                        position (1+ position)))
                (setq shift (+ shift 8)))
              (when (= count 0) (setq count #x10000))
              (when (or (> (+ offset count) source-size) (> count remaining))
                (ngit-binary-patch--delta-bad name))
              (push (substring source offset (+ offset count)) parts)
              (setq remaining (- remaining count))))
           ((> command 0)
            (when (or (> command remaining) (> (+ position command) size))
              (ngit-binary-patch--delta-bad name))
            (push (substring delta position (+ position command)) parts)
            (setq position (+ position command) remaining (- remaining command)))
           (t (ngit-binary-patch--delta-bad name t)))))
      (unless (= remaining 0) (ngit-binary-patch--delta-bad name))
      (apply #'concat (nreverse parts)))))

(defun ngit-binary-patch-apply (repo source patch reverse)
  "Verify PATCH's preimage and return its binary result, or nil on failure."
  (catch 'ngit-binary-patch-invalid
    (let* ((name (or (plist-get patch :old) (plist-get patch :new)))
           (old (plist-get patch (if reverse :new-oid :old-oid)))
           (new (plist-get patch (if reverse :old-oid :new-oid)))
           (old-path (plist-get patch (if reverse :new :old)))
           result)
      (unless (and old new (string-match-p "\\`[0-9a-fA-F]\\{40\\}\\'" old)
                   (string-match-p "\\`[0-9a-fA-F]\\{40\\}\\'" new))
        (ngit-binary-patch--fail "cannot apply binary patch to '%s' without full index line" name))
      (when (and old-path (not (equal old (ngit-hex (ngit-hash-blob source)))))
        (ngit-binary-patch--fail
         "the patch applies to '%s' (%s), which does not match the current contents."
         name (ngit-hex (ngit-hash-blob source))))
      (if (equal new (make-string 40 ?0)) (setq result "")
        (if (ngit-object-exists-p repo (ngit-unhex new))
            ;; Git prefers an available postimage, after validating the body
            ;; framing and old OID, without executing its binary delta.
            (setq result (cdr (ngit-read-object repo (ngit-unhex new))))
          (let ((fragment (nth (if reverse 1 0) (plist-get patch :binary))))
            (unless fragment
              (ngit-native-write-stderr
               (format (if (and reverse (car (plist-get patch :binary)))
                           "error: cannot reverse-apply a binary patch without the reverse hunk to '%s'\n"
                         "error: missing binary patch data for '%s'\n") name))
              (ngit-binary-patch--fail "binary patch does not apply to '%s'" name))
            (setq result
                  (if (eq (car fragment) 'literal) (nth 1 fragment)
                    (ngit-binary-patch--delta source (nth 1 fragment) name)))
            (unless (equal new (ngit-hex (ngit-hash-blob result)))
              (ngit-binary-patch--fail
               "binary patch to '%s' creates incorrect result (expecting %s, got %s)"
               name new (ngit-hex (ngit-hash-blob result)))))))
      (cons result nil))))

(defun ngit-binary-patch--deflate (data level)
  "Compress DATA at Git's configured zlib LEVEL (default one)."
  (let* ((size (length data)) (capacity (+ size (/ size 8) 64))
         (source (nl-ffi-memory-address (ngit-native--buffer 0 size)))
         (destination (nl-ffi-memory-address (ngit-native--buffer 1 capacity)))
         (length-address (nl-ffi-memory-address (ngit-native--buffer 2 8))))
    (ptr-write-bytes source data)
    (ptr-write-u64 length-address 0 capacity)
    (unless (= 0 (ngit-native--zlib-call "compress2" #'ngit-native--compress2
                                        destination length-address source size level))
      (error "ngit: binary patch compression failed"))
    (ptr-read-bytes destination (ptr-read-u64 length-address 0))))

;;;; Delta creation, ported from diff-delta.c byte for byte

(defconst ngit-binary-patch--rabin-t
  (let ((basis [#xab59b4d1 #x56b369a2 #x063f6795 #x0c7ecf2a
                #x18fd9e54 #x31fb3ca8 #x63f67950 #x6cb54671])
        (v (make-vector 256 0)))
    (dotimes (i 256)
      (let ((n i) (bit 0) (x 0))
        (while (> n 0)
          (when (= (logand n 1) 1) (setq x (logxor x (aref basis bit))))
          (setq n (ash n -1) bit (1+ bit)))
        (aset v i x)))
    v)
  "diff-delta.c's T table: the Rabin polynomial contribution of the top byte.")

(defconst ngit-binary-patch--rabin-u
  (let ((v (make-vector 256 0)))
    (dotimes (i 256)
      (let ((x i) (j 0))
        (while (< j 15)
          (setq x (logand #xffffffff
                          (logxor (ash x 8)
                                  (aref ngit-binary-patch--rabin-t (ash x -23))))
                j (1+ j)))
        (aset v i x)))
    v)
  "diff-delta.c's U table: removes the byte leaving the 16-byte window.")

(defun ngit-binary-patch--delta-index (base)
  "Return create_delta_index for BASE as (MASK HEADS PTRS VALS).
Bucket I holds entries HEADS[I] .. HEADS[I+1]-1 of PTRS and VALS, in
increasing offset order, culled to 64 entries as Git culls them."
  (let* ((size (length base)) (entries (/ (1- size) 16))
         (target (/ entries 4)) (bits 4))
    (while (< (ash 1 bits) target) (setq bits (1+ bits)))
    (let* ((hsize (ash 1 bits)) (mask (1- hsize))
           (buckets (make-vector hsize nil)) (counts (make-vector hsize 0))
           (tab ngit-binary-patch--rabin-t)
           (prev #xffffffff) last (pos (- (* entries 16) 16)) (total 0))
      ;; Walking down, prepending, leaves each bucket lowest offset first.
      (while (>= pos 0)
        (let ((val 0) (i 1))
          (while (<= i 16)
            (setq val (logand #xffffffff
                              (logxor (logior (ash val 8) (aref base (+ pos i)))
                                      (aref tab (ash val -23))))
                  i (1+ i)))
          (if (= val prev)
              ;; Keep the lowest of consecutive identical blocks.
              (setcar last (+ pos 16))
            (let ((cell (cons (+ pos 16) val)) (b (logand val mask)))
              (aset buckets b (cons cell (aref buckets b)))
              (aset counts b (1+ (aref counts b)))
              (setq last cell prev val))))
        (setq pos (- pos 16)))
      ;; HASH_LIMIT culling, with the accumulator walk of the C code.
      (dotimes (b hsize)
        (let ((count (aref counts b)))
          (when (> count 64)
            (let ((excess (- count 64)) (acc 0) (rest (aref buckets b)) keep)
              (while rest
                (push (car rest) keep)
                (setq acc (+ acc excess))
                (while (> acc 0)
                  (setq rest (cdr rest) acc (- acc 64)))
                (setq rest (cdr rest)))
              (aset buckets b (nreverse keep))
              (aset counts b 64))))
        (setq total (+ total (aref counts b))))
      (let ((heads (make-vector (1+ hsize) 0))
            (ptrs (make-vector total 0)) (vals (make-vector total 0)) (k 0))
        (dotimes (b hsize)
          (aset heads b k)
          (dolist (cell (aref buckets b))
            (aset ptrs k (car cell)) (aset vals k (cdr cell)) (setq k (1+ k))))
        (aset heads hsize k)
        (list mask heads ptrs vals)))))

(defun ngit-binary-patch--create-delta (base target max-size)
  "Return diff_delta from BASE to TARGET, or nil when longer than MAX-SIZE.
Both must be non-empty unibyte strings."
  (let* ((index (ngit-binary-patch--delta-index base))
         (mask (nth 0 index)) (heads (nth 1 index))
         (ptrs (nth 2 index)) (vals (nth 3 index))
         (tab ngit-binary-patch--rabin-t) (utab ngit-binary-patch--rabin-u)
         (ref-top (length base)) (top (length target))
         ;; OUT may hold one stray slot past OUTPOS, as the C buffer does.
         (out (make-string (+ top (/ top 2) 64) 0)) (outpos 0)
         (data 0) (val 0) (inscnt 0) (moff 0) (msize 0))
    (dolist (l (list ref-top top))
      (while (>= l #x80)
        (aset out outpos (logior #x80 (logand l #x7f)))
        (setq outpos (1+ outpos) l (ash l -7)))
      (aset out outpos l)
      (setq outpos (1+ outpos)))
    (setq outpos (1+ outpos))
    (while (and (< inscnt 16) (< data top))
      (let ((c (aref target data)))
        (aset out outpos c)
        (setq outpos (1+ outpos) data (1+ data) inscnt (1+ inscnt)
              val (logand #xffffffff
                          (logxor (logior (ash val 8) c) (aref tab (ash val -23)))))))
    (while (< data top)
      (when (< msize 4096)
        (setq val (logxor val (aref utab (aref target (- data 16))))
              val (logand #xffffffff
                          (logxor (logior (ash val 8) (aref target data))
                                  (aref tab (ash val -23)))))
        (let* ((b (logand val mask)) (e (aref heads b)) (end (aref heads (1+ b))))
          (while (< e end)
            (if (/= (aref vals e) val)
                (setq e (1+ e))
              (let* ((ref (aref ptrs e))
                     (ref-size (min (- ref-top ref) (- top data))) (n 0))
                (if (<= ref-size msize)
                    (setq e end)
                  (while (and (< n ref-size)
                              (= (aref target (+ data n)) (aref base (+ ref n))))
                    (setq n (1+ n)))
                  (when (< msize n)
                    (setq msize n moff ref)
                    (when (>= msize 4096) (setq e end)))
                  (setq e (1+ e))))))))
      (if (< msize 4)
          (progn
            (when (= inscnt 0) (setq outpos (1+ outpos)))
            (aset out outpos (aref target data))
            (setq outpos (1+ outpos) data (1+ data) inscnt (1+ inscnt) msize 0)
            (when (= inscnt #x7f)
              (aset out (- outpos inscnt 1) inscnt)
              (setq inscnt 0)))
        (when (> inscnt 0)
          (let ((going t))
            (while (and going (> moff 0)
                        (= (aref base (1- moff)) (aref target (1- data))))
              ;; Match one byte back, taking it from the pending insert.
              (setq msize (1+ msize) moff (1- moff) data (1- data)
                    outpos (1- outpos) inscnt (1- inscnt))
              (when (= inscnt 0)
                (setq outpos (1- outpos) inscnt -1 going nil))))
          (when (>= inscnt 0)
            (aset out (- outpos inscnt 1) inscnt))
          (setq inscnt 0))
        (let* ((left (if (< msize #x10000) 0 (- msize #x10000)))
               (op outpos) (i #x80))
          (setq msize (- msize left) outpos (1+ outpos))
          (dotimes (k 4)
            (let ((byte (logand (ash moff (* -8 k)) #xff)))
              (when (/= byte 0)
                (aset out outpos byte)
                (setq outpos (1+ outpos) i (logior i (ash 1 k))))))
          (dotimes (k 2)
            (let ((byte (logand (ash msize (* -8 k)) #xff)))
              (when (/= byte 0)
                (aset out outpos byte)
                (setq outpos (1+ outpos) i (logior i (ash #x10 k))))))
          (aset out op i)
          (setq data (+ data msize) moff (+ moff msize) msize left)
          (when (> moff #xffffffff) (setq msize 0))
          (when (< msize 4096)
            (setq val 0)
            (let ((j (- data 16)))
              (while (< j data)
                (setq val (logand #xffffffff
                                  (logxor (logior (ash val 8) (aref target j))
                                          (aref tab (ash val -23))))
                      j (1+ j)))))))
      (when (>= (+ outpos 32) (length out))
        (setq out (concat out (make-string (length out) 0))))
      ;; Git gives up past MAX-SIZE only after an iteration, never before
      ;; the first: a copy reaching back into the opening insert shrinks it.
      (when (> outpos max-size) (setq data top)))
    (when (> inscnt 0)
      (aset out (- outpos inscnt 1) inscnt))
    (and (<= outpos max-size) (substring out 0 outpos))))

;;;; Emission

(defun ngit-binary-patch--lines (compressed)
  "Emit COMPRESSED as Git's base85 binary patch lines and a blank line."
  (let ((size (length compressed)) (start 0))
    (while (< start size)
      (let* ((count (min 52 (- size start)))
             (end (+ start count))
             (padded (concat (substring compressed start end) (make-string 3 0)))
             (line (make-string (1+ (* 5 (/ (+ count 3) 4))) 0))
             (position 0) (out 1))
        (aset line 0 (if (<= count 26) (+ ?A count -1) (+ ?a count -27)))
        ;; Each iteration encodes a four-byte word, without per-byte scans.
        (while (< position count)
          (let* ((word (ngit--be32 padded position))
                 (a (/ word 85)) (b (/ a 85)) (c (/ b 85)) (d (/ c 85)))
            (aset line out (aref ngit-binary-patch--alphabet d))
            (aset line (+ out 1) (aref ngit-binary-patch--alphabet (% c 85)))
            (aset line (+ out 2) (aref ngit-binary-patch--alphabet (% b 85)))
            (aset line (+ out 3) (aref ngit-binary-patch--alphabet (% a 85)))
            (aset line (+ out 4) (aref ngit-binary-patch--alphabet (% word 85))))
          (setq position (+ position 4) out (+ out 5)))
        (ngit--emit line "\n")
        (setq start end))))
  (ngit--emit "\n"))

(defun ngit-binary-patch--explicit (one two level)
  "Emit the ONE to TWO half: a delta when it deflates smaller, else literal."
  (let* ((literal (ngit-binary-patch--deflate two level))
         (delta (and (> (length one) 0) (> (length two) 0)
                     (ngit-binary-patch--create-delta one two (length literal))))
         (packed (and delta (ngit-binary-patch--deflate delta level))))
    (if (and packed (< (length packed) (length literal)))
        (progn (ngit--emit "delta " (number-to-string (length delta)) "\n")
               (ngit-binary-patch--lines packed))
      (ngit--emit "literal " (number-to-string (length two)) "\n")
      (ngit-binary-patch--lines literal))))

(defun ngit-binary-patch-emit (old new level)
  "Emit forward and reverse bodies for OLD and NEW, as emit_binary_diff."
  (ngit--emit "GIT binary patch\n")
  (ngit-binary-patch--explicit old new level)
  (ngit-binary-patch--explicit new old level))

(provide 'ngit-binary-patch)
;;; ngit-binary-patch.el ends here
