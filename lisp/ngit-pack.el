;;; ngit-pack.el --- pack writing and inspection -*- lexical-binding: t; -*-

;;; Commentary:

;; Pack v2 writer, index v2 writer/reader commands, and verify-pack output.
;; Existing packs are the fast path: a wholly selected pack is copied as one
;; byte range, preserving its compressed entries, OFS deltas, and CRCs.

;;; Code:

(defvar ngit--replace-disabled)
(require 'ngit-objects)
(require 'ngit-write)

(declare-function ptr-call "ext:nelisp")

(defconst ngit-pack--o-wronly #o1)
(defconst ngit-pack--o-creat #o100)
(defconst ngit-pack--o-trunc #o1000)
(defconst ngit-pack--o-cloexec #o2000000)
(defconst ngit-pack--copy-chunk (* 4 1024 1024))

(defvar ngit-pack--hash-stream nil
  "Dynamically bound SHA-1 stream for the pack body.")

(defvar ngit-pack--payload-temp nil
  "Dynamically bound reusable temp path for large pack payloads.")

(defconst ngit-pack--direct-compress-limit (* 64 1024 1024)
  "Largest payload copied directly to zlib's reusable native buffer.")

(defconst ngit-pack--native-loose-threshold (* 64 1024)
  "Minimum compressed loose-object size for native pack emission.")

(defconst ngit-pack--index-pack-usage
  "usage: git index-pack [-v] [-o <index-file>] [--keep | --keep=<msg>] [--[no-]rev-index] [--verify] [--strict[=<msg-id>=<severity>...]] [--fsck-objects[=<msg-id>=<severity>...]] (<pack-file> | --stdin [--fix-thin] [<pack-file>])\n")

(defun ngit-pack--u32 (v)
  (unibyte-string (logand (ash v -24) 255) (logand (ash v -16) 255)
                  (logand (ash v -8) 255) (logand v 255)))

(defun ngit-pack--u64 (v)
  (concat (ngit-pack--u32 (ash v -32)) (ngit-pack--u32 v)))

(defun ngit-pack--type-id (type)
  (cond ((eq type 'commit) 1) ((eq type 'tree) 2) ((eq type 'blob) 3)
        ((eq type 'tag) 4) ((eq type 'ofs-delta) 6) ((eq type 'ref-delta) 7)
        (t (error "ngit: cannot pack object type %s" type))))

(defun ngit-pack--entry-header (type size)
  (let ((id (if (numberp type) type (ngit-pack--type-id type)))
        (first t) out)
    (while (or first (> size 0))
      (let ((byte (if first
                      (logior (ash id 4) (logand size 15))
                    (logand size 127))))
        (setq size (ash size (if first -4 -7)) first nil)
        (when (> size 0) (setq byte (logior byte 128)))
        (push byte out)))
    (apply #'unibyte-string (nreverse out))))

(defun ngit-pack--ofs-bytes (distance)
  (let ((bytes (list (logand distance 127))))
    (setq distance (ash distance -7))
    (while (> distance 0)
      (setq distance (1- distance))
      (push (logior 128 (logand distance 127)) bytes)
      (setq distance (ash distance -7)))
    (apply #'unibyte-string bytes)))

(defun ngit-pack--staging-file (directory prefix)
  "Reserve a uniquely named staging file in DIRECTORY with PREFIX."
  (let* ((path (make-temp-file (expand-file-name prefix directory)))
         (name (file-name-nondirectory path))
         (normalized (string-replace "-" "_" name)))
    (if (equal normalized name)
        path
      (let ((target (expand-file-name normalized directory)))
        (ngit-rename-file path target)
        target))))

(defun ngit-pack--open-output (path)
  (let* ((bytes (encode-coding-string path 'utf-8))
         (owner (ngit-native--buffer 3 (1+ (length bytes))))
         (addr (nl-ffi-memory-address owner)))
    (ptr-write-bytes addr bytes)
    (ptr-write-u8 addr (length bytes) 0)
    (let ((fd (ngit-native-fd-open path
                              (logior ngit-pack--o-wronly ngit-pack--o-creat
                                      ngit-pack--o-trunc ngit-pack--o-cloexec)
                              (ngit-native-creation-mode #o666))))
      (if (< fd 0) (error "ngit: cannot create %s (errno %d)" path (- fd)) fd))))

(defun ngit-pack--write-pointer (fd addr len)
  (let ((done 0))
    (while (< done len)
      (let ((n (ngit-native-fd-write fd (+ addr done) (- len done))))
        (when (<= n 0) (error "ngit: pack write failed (errno %d)" (- n)))
        (when ngit-pack--hash-stream
          (ngit-native-sha1-stream-update ngit-pack--hash-stream (+ addr done) n))
        (setq done (+ done n))))))

(defun ngit-pack--write-bytes (fd bytes)
  (when (> (length bytes) 0)
    (let* ((owner (ngit-native--buffer 0 (length bytes)))
           (addr (nl-ffi-memory-address owner)))
      (ptr-write-bytes addr bytes)
      (ngit-pack--write-pointer fd addr (length bytes)))))

(defun ngit-pack--crc-pointer (crc addr len)
  (let ((fn (ngit-native--codec-address "crc32")))
    (if (= fn 0)
        (ngit-codec-checksum-crc32 addr len crc)
      (logand (ptr-call fn crc addr len 0 0 0) #xffffffff))))

(defun ngit-pack--crc-bytes (bytes &optional crc)
  (if (= (length bytes) 0) (or crc 0)
    (let* ((owner (ngit-native--buffer 0 (length bytes)))
           (addr (nl-ffi-memory-address owner)))
      (ptr-write-bytes addr bytes)
      (ngit-pack--crc-pointer (or crc 0) addr (length bytes)))))

(defun ngit-pack--copy-range (src dst offset len &optional crc)
  "Copy LEN bytes of SRC at OFFSET to DST.  Return updated CRC when non-nil."
  (let ((left len) (at offset) (sum crc))
    (while (> left 0)
      (let* ((want (min left ngit-pack--copy-chunk))
             (owner (ngit-native--buffer 0 want))
             (got (ngit-native--pread src owner at want))
             (addr (nl-ffi-memory-address owner)))
        (unless (= got want) (error "ngit: short read from %s" src))
        (when sum (setq sum (ngit-pack--crc-pointer sum addr got)))
        (ngit-pack--write-pointer dst addr got)
        (setq at (+ at got) left (- left got))))
    sum))

(defun ngit-pack--crc-range (path offset len)
  (let ((left len) (at offset) (crc 0))
    (while (> left 0)
      (let* ((want (min left ngit-pack--copy-chunk))
             (owner (ngit-native--buffer 0 want))
             (got (ngit-native--pread path owner at want)))
        (unless (= got want) (error "ngit: short read from %s" path))
        (setq crc (ngit-pack--crc-pointer crc (nl-ffi-memory-address owner) got)
              at (+ at got) left (- left got))))
    crc))

(defun ngit-pack--sha1-stream-open ()
  (unless (ngit-windows-p) (ngit-native-sha1-stream-open)))

(defun ngit-pack--sha1-stream-final (stream)
  (when stream
    (unwind-protect (ngit-native-sha1-stream-final stream)
      (ngit-native-sha1-stream-close stream))))

(defun ngit-pack--sha1-file (path len)
  "Return binary SHA-1 of the first LEN bytes of PATH."
  (if (ngit-windows-p)
      (ngit-native-hash (ngit-native-read-bytes path 0 len))
    (let* ((address (ngit-native--buffer-address 0 (max 1 (min len ngit-pack--copy-chunk))))
           (stream (ngit-native-sha1-stream-open))
           (at 0))
      (unwind-protect
          (progn
            (while (< at len)
              (let* ((want (min (- len at) ngit-pack--copy-chunk))
                     (got (ngit-native--pread-at path address at want)))
                (unless (= got want) (error "ngit: short read from %s" path))
                (ngit-native-sha1-stream-update stream address got)
                (setq at (+ at got))))
            (ngit-native-sha1-stream-final stream))
        (ngit-native-sha1-stream-close stream)))))

(defun ngit-pack--parse-header-bytes (h offset &optional hash-width)
  "Parse entry bytes H at absolute OFFSET; return [TYPE SIZE DATA-OFF BASE]."
  (let* ((c (aref h 0)) (type (aref ngit--type-names (logand (ash c -4) 7)))
         (size (logand c 15)) (shift 4) (p 1) base)
    (while (/= 0 (logand c 128))
      (setq c (aref h p) size (+ size (ash (logand c 127) shift))
            shift (+ shift 7) p (1+ p)))
    (cond
     ((eq type 'ofs-delta)
      (setq c (aref h p) p (1+ p) base (logand c 127))
      (while (/= 0 (logand c 128))
        (setq c (aref h p) p (1+ p)
              base (+ (ash (1+ base) 7) (logand c 127))))
      (setq base (- offset base)))
     ((eq type 'ref-delta)
      (let ((width (or hash-width ngit-hash-raw)))
        (setq base (substring h p (+ p width)) p (+ p width)))))
    (vector type size (+ offset p) base)))

(defun ngit-pack--parse-header (path offset &optional hash-width)
  "Return [TYPE SIZE DATA-OFF BASE] for the entry at OFFSET in PATH."
  (ngit-pack--parse-header-bytes (ngit-native-read-bytes path offset 64) offset hash-width))

(defconst ngit-pack--header-window (* 4 1024 1024))

(defun ngit-pack--parse-header-windowed (path offset cache)
  "Parse PATH entry at OFFSET using the native read-ahead CACHE.
CACHE is [OWNER ADDR START LENGTH FILE-SIZE]."
  (let ((start (aref cache 2)) (got (aref cache 3)))
    (when (or (< offset start) (> (+ offset 64) (+ start got)))
      (let* ((left (- (aref cache 4) offset))
             (want (min ngit-pack--header-window left))
             (n (ngit-native--pread path (aref cache 0) offset want)))
        (unless (= n want) (error "ngit: short read from %s" path))
        (aset cache 2 offset) (aset cache 3 n)
        (setq start offset got n)))
    (ngit-pack--parse-header-bytes
     (ptr-read-bytes (+ (aref cache 1) (- offset start))
                     (min 64 (- got (- offset start))))
     offset)))

(defmacro ngit-pack--ptr-be32 (addr offset)
  "Read a big-endian unsigned 32-bit integer at ADDR+OFFSET.
A macro: an index has two such words per object, and calls cost more
than the reads."
  `(let ((a (+ ,addr ,offset)))
     (+ (* (ptr-read-u8 a 0) 16777216) (* (ptr-read-u8 a 1) 65536)
        (* (ptr-read-u8 a 2) 256) (ptr-read-u8 a 3))))

(defun ngit-pack--idx-info (pack)
  "Return entries [BIN CRC OFFSET HEX] from PACK's v2 index."
  (let* ((n (aref pack 2))
         (width ngit-hash-raw)
         (bytes (* n (+ width 8)))
         (owner (nl-ffi-memory-allocate (max 1 bytes)))
         (addr (nl-ffi-memory-address owner))
         (crc-at (* n width)) (off-at (* n (+ width 4))) out)
    (unwind-protect
        (progn
          (unless (= (ngit-native--pread (aref pack 1) owner 1032 bytes) bytes)
            (error "ngit: short pack index %s" (aref pack 1)))
          (dotimes (i n)
            (let* ((off (ngit-pack--ptr-be32 addr (+ off-at (* i 4))))
                   (off (if (zerop (logand off #x80000000)) off
                          (let* ((j (logand off #x7fffffff))
                                 (b (ngit-native-read-bytes
                                     (aref pack 1) (+ 1032 (* n (+ width 8)) (* j 8)) 8)))
                            (logior (ash (ngit--be32 b 0) 32) (ngit--be32 b 4))))))
              (let ((bin (ptr-read-bytes (+ addr (* i width)) width)))
                (push (vector bin (ngit-pack--ptr-be32 addr (+ crc-at (* i 4)))
                              off (ngit-object--hex bin))
                      out))))
          (nreverse out))
      (nl-ffi-memory-release owner))))

(defconst ngit-pack--pick-ratio 4
  "Above 1/RATIO of a pack's entries, reading its whole index pays.")

(defconst ngit-pack--pick-names 1024
  "Selections this small are looked up one by one in any pack.")

(defconst ngit-pack--pick-size-limit (* 1024 1024)
  "Largest entry whose end `ngit-pack--pick' finds by inflating it.")

(defun ngit-pack--entry-end (head cache)
  "Offset past the entry with parsed HEAD inside window CACHE, or nil.
The index has no lengths; the zlib stream tells its own."
  (let ((size (aref head 1)) (data (aref head 2))
        (start (aref cache 2)) (got (aref cache 3)))
    (when (and (<= size ngit-pack--pick-size-limit) (< data (+ start got)))
      (let ((result (ngit-native-inflate-pointer
                     (+ (aref cache 1) (- data start)) (- (+ start got) data)
                     (ngit-native--buffer-address 1 (max 1 size)) (max 1 size))))
        (and (= (car result) 0) (= (nth 2 result) size)
             (+ data (nth 1 result)))))))

(defun ngit-pack--pick (pack names done)
  "Index entries of the objects NAMES, a list of (HEX . BIN), found in PACK.
Return [BIN CRC OFFSET HEX END] vectors in offset order; END is nil for
names already in table DONE.  Return `full' when the whole index is
needed: unmapped index, a wanted name stored twice, or an END not found."
  (let ((map (ngit--pack-map pack)) (n (aref pack 2)) found)
    (catch 'full
      (unless map (throw 'full 'full))
      (dolist (name names)
        (let ((pos (ngit--pack-find pack (cdr name))))
          (when pos
            (when (and (< (1+ pos) n)
                       (string= (ptr-read-bytes
                                 (+ map 1032 (* ngit-hash-raw (1+ pos))) ngit-hash-raw)
                                (cdr name)))
              (throw 'full 'full))
            (push (vector (cdr name)
                          (ngit-pack--ptr-be32 map (+ 1032 (* ngit-hash-raw n) (* 4 pos)))
                          (ngit--pack-offset pack pos) (car name) nil)
                  found))))
      (when (> (* ngit-pack--pick-ratio (length found)) n)
        (throw 'full 'full))
      (setq found (sort found (lambda (a b) (< (aref a 2) (aref b 2)))))
      (when found
        (let* ((path (aref pack 0))
               (size (ngit-native-file-size path))
               (owner (nl-ffi-memory-allocate ngit-pack--header-window))
               (cache (vector owner (nl-ffi-memory-address owner) 0 0 size)))
          (unwind-protect
              (dolist (info found)
                (unless (gethash (aref info 3) done)
                  (let* ((at (aref info 2))
                         (head (ngit-pack--parse-header-windowed path at cache))
                         (end (or (ngit-pack--entry-end head cache)
                                  ;; Cut off by the window: start one here.
                                  (progn
                                    (aset cache 3 0)
                                    (setq head (ngit-pack--parse-header-windowed
                                                path at cache))
                                    (ngit-pack--entry-end head cache)))))
                    (unless (and end (<= end (- size ngit-hash-raw))) (throw 'full 'full))
                    (aset info 4 end))))
            (nl-ffi-memory-release owner))))
      found)))

(defvar ngit-pack--validated-sources (make-hash-table :test 'equal))

(defun ngit-pack--validate-source (pack)
  "Validate PACK's pack and index checksums before copying trusted bytes."
  (let ((pack-path (aref pack 0)) (idx-path (aref pack 1)))
    (unless (gethash pack-path ngit-pack--validated-sources)
      (let* ((width ngit-hash-raw)
             (pack-size (ngit-native-file-size pack-path))
             (pack-sum (ngit-native-read-bytes pack-path (- pack-size width) width)))
        (unless (string= pack-sum (ngit-pack--sha1-file pack-path (- pack-size width)))
          (error "fatal: pack checksum mismatch in %s" pack-path))
        (let* ((idx (ngit--read-file idx-path))
               (n (length idx)))
          (unless (and (>= n (* 2 width))
                       (string= (substring idx (- n (* 2 width)) (- n width)) pack-sum)
                       (string= (substring idx (- n width))
                                (ngit-native-hash (substring idx 0 (- n width)))))
            (error "fatal: pack index checksum mismatch in %s" idx-path)))
        (puthash pack-path t ngit-pack--validated-sources)))))

(defun ngit-pack--hash-bytes (algorithm bytes)
  "Return BINARY hash of BYTES using Git hash ALGORITHM."
  (if (equal algorithm ngit-hash-name)
      (ngit-native-hash bytes)
    (secure-hash (intern algorithm) bytes nil nil t)))

(defun ngit-pack--hash-width (algorithm)
  (if (equal algorithm "sha256") 32 20))

(defun ngit-pack--idx-bytes (records pack-sum &optional object-format)
  "Return an exact v2 index for RECORDS [BIN CRC OFFSET] and PACK-SUM."
  (let* ((algorithm (or object-format ngit-hash-name))
         (radix (if (>= (length records) 16384) 65536 256))
         (buckets (make-vector radix nil)) (fan (make-vector 256 0))
         names crcs offs large (large-i 0))
    (dolist (r records)
      (let* ((oid (aref r 0)) (first (aref oid 0))
             (bucket (if (= radix 256) first
                       (+ (ash first 8) (aref oid 1)))))
        (aset buckets bucket (cons r (aref buckets bucket)))
        (aset fan first (1+ (aref fan first)))))
    ;; Two OID bytes give small radix buckets even for large repositories.
    ;; Numeric bucket order is the first two bytes of Git's lexical order.
    (dotimes (i radix)
      (let ((bucket (aref buckets i)))
        (when (cdr bucket)
          (aset buckets i
                (sort bucket
                      (lambda (a b)
                        (let ((aoid (aref a 0)) (boid (aref b 0)))
                          (or (string< aoid boid)
                              (and (string= aoid boid)
                                   (< (aref a 2) (aref b 2)))))))))))
    (let ((sum 0)) (dotimes (i 256) (setq sum (+ sum (aref fan i))) (aset fan i sum)))
    (dotimes (i radix)
      (dolist (r (aref buckets i))
        (push (aref r 0) names)
        (push (ngit-pack--u32 (aref r 1)) crcs)
        (if (< (aref r 2) #x80000000)
            (push (ngit-pack--u32 (aref r 2)) offs)
          (push (ngit-pack--u32 (logior #x80000000 large-i)) offs)
          (push (ngit-pack--u64 (aref r 2)) large)
          (setq large-i (1+ large-i)))))
    (let ((body (concat (unibyte-string 255 116 79 99 0 0 0 2)
                        (apply #'concat (mapcar #'ngit-pack--u32 (append fan nil)))
                        (apply #'concat (nreverse names))
                        (apply #'concat (nreverse crcs))
                        (apply #'concat (nreverse offs))
                        (apply #'concat (nreverse large)) pack-sum)))
      (concat body (ngit-pack--hash-bytes algorithm body)))))

(defun ngit-pack--deflate (data level)
  (let ((tmp (make-temp-file "ngit-pack-zlib-")))
    (unwind-protect
        (progn (ngit-write-file tmp data)
               (ngit-native-deflate-file tmp (length data) level))
      (when (file-exists-p tmp) (ngit-delete-file tmp)))))

(defun ngit-pack--compress-entry (fd payload level header)
  "Write HEADER and compressed PAYLOAD to FD; return (CRC . BYTE-COUNT).
The compressed result stays in zlib's reusable destination buffer, avoiding
a large Lisp-string-to-native copy for blobs."
  (let* ((n (length payload)) (tmp nil) (own-temp nil) src got)
    (unwind-protect
        (progn
          (setq src (ngit-native--buffer 0 n))
          (if (<= n ngit-pack--direct-compress-limit)
              (progn
                ;; Small commits and trees are dominated by temp-file setup.
                ;; One native copy is much cheaper than create/write/open/read.
                (ptr-write-bytes (nl-ffi-memory-address src) payload)
                (setq got n))
            (cond ((eq ngit-pack--payload-temp 'deferred)
                   (setq ngit-pack--payload-temp (make-temp-file "ngit-pack-zlib-")
                         tmp ngit-pack--payload-temp))
                  ((stringp ngit-pack--payload-temp)
                   (setq tmp ngit-pack--payload-temp))
                  (t
                   (setq tmp (make-temp-file "ngit-pack-zlib-") own-temp t)))
            (ngit-write-file tmp payload)
            (setq got (prog1 (ngit-native--pread tmp src 0 n)
                        (ngit-native-close tmp))))
          (unless (= got n) (error "ngit: short read from %s" tmp))
          (let* ((cap (+ got (ash got -12) (ash got -14) 64))
                 (da (ngit-native--buffer-address 1 cap))
                 (zlen (ngit-native-deflate-pointer
                        (nl-ffi-memory-address src) got da cap level))
                 (crc (ngit-pack--crc-bytes header)))
            (ngit-pack--write-bytes fd header)
            (setq crc (ngit-pack--crc-pointer crc da zlen))
            (ngit-pack--write-pointer fd da zlen)
            (cons crc (+ (length header) zlen))))
      (when (and own-temp tmp (file-exists-p tmp)) (ngit-delete-file tmp)))))

(defvar ngit-pack--compression-level-override nil
  "Dynamic compression level selected by maintenance's pack writer.")

(defun ngit-pack--compression-level (repo)
  (or ngit-pack--compression-level-override
  (ngit-config-compression-level repo "pack.compression"
                   (ngit-config-compression-level repo "core.compression" 6))))

;;;; Delta creation (diff-delta.c)

(defconst ngit-pack--delta-search-limit (* 4 1024)
  "Largest object searched byte-for-byte by the interpreted delta port.")

(defconst ngit-pack--delta-work-budget (* 32 1024)
  "Maximum aggregate base+target bytes examined for new deltas per pack.")

(defvar ngit-pack--delta-work-left 0)

(defconst ngit-pack--rabin-basis
  [#xab59b4d1 #x56b369a2 #x063f6795 #x0c7ecf2a
   #x18fd9e54 #x31fb3ca8 #x63f67950 #x6cb54671])

(defconst ngit-pack--rabin-t
  (let ((v (make-vector 256 0)))
    (dotimes (i 256)
      (let ((n i) (bit 0) (x 0))
        (while (> n 0)
          (when (= (logand n 1) 1) (setq x (logxor x (aref ngit-pack--rabin-basis bit))))
          (setq n (ash n -1) bit (1+ bit)))
        (aset v i x)))
    v))

(defconst ngit-pack--rabin-u
  (let ((v (make-vector 256 0)))
    (dotimes (i 256)
      (let ((x i) (j 0))
        (while (< j 15)
          (setq x (logand #xffffffff
                          (logxor (ash x 8) (aref ngit-pack--rabin-t (ash x -23))))
                j (1+ j)))
        (aset v i x)))
    v))

(defun ngit-pack--rabin-step (value byte)
  (logand #xffffffff
          (logxor (logior (ash value 8) byte)
                  (aref ngit-pack--rabin-t (ash value -23)))))

(defun ngit-pack--delta-size-header (n)
  (let (out)
    (while (>= n 128) (push (logior 128 (logand n 127)) out) (setq n (ash n -7)))
    (push n out)
    (nreverse out)))

(defun ngit-pack--delta-index (base)
  "Build diff-delta.c's 16-byte Rabin index for BASE."
  (let* ((entries (/ (1- (length base)) 16))
         (hsize 16) (goal (/ entries 4)))
    (while (< hsize goal) (setq hsize (* hsize 2)))
    (let ((buckets (make-vector hsize nil)) (prev -1) last
          (pos (- (* entries 16) 16)))
      (while (>= pos 0)
        (let ((val 0) (i 1))
          (while (<= i 16)
            (setq val (ngit-pack--rabin-step val (aref base (+ pos i))) i (1+ i)))
          (if (= val prev)
              (aset last 0 (+ pos 16))
            (let ((entry (vector (+ pos 16) val)))
              (aset buckets (logand val (1- hsize))
                    (cons entry (aref buckets (logand val (1- hsize)))))
              (setq last entry prev val))))
        (setq pos (- pos 16)))
      ;; Iteration above prepends while walking backwards, hence each bucket
      ;; is already in increasing source-offset order.  Git caps a bucket at
      ;; 64 probes; uniform thinning only affects adversarial repeated data.
      (dotimes (i hsize)
        (let ((bucket (aref buckets i)))
          (when (> (length bucket) 64)
            (let ((n (length bucket)) keep)
              (dotimes (k 64)
                (push (nth (/ (* k n) 64) bucket) keep))
              (aset buckets i (nreverse keep))))))
      (vector (1- hsize) buckets))))

(defun ngit-pack--delta-copy-op (offset size)
  (let ((op 128) bytes)
    (dotimes (i 4)
      (let ((b (logand (ash offset (- (* i 8))) 255)))
        (when (/= b 0) (setq op (logior op (ash 1 i))) (push b bytes))))
    (dotimes (i 2)
      (let ((b (logand (ash size (- (* i 8))) 255)))
        (when (/= b 0) (setq op (logior op (ash 1 (+ 4 i)))) (push b bytes))))
    (cons op (nreverse bytes))))

(defvar ngit-pack--strict-delta-limit nil
  "Stop delta generation when temporary output crosses the requested limit.")

(defun ngit-pack--create-delta (base target &optional max-size)
  "Return Git-format delta from BASE to TARGET, or nil above MAX-SIZE."
  (when (> (length target) 0)
    (let* ((index (ngit-pack--delta-index base))
           (mask (aref index 0)) (buckets (aref index 1))
           (out (reverse (append (ngit-pack--delta-size-header (length base))
                                 (ngit-pack--delta-size-header (length target)))))
           (out-len (length out))
           (data 0) (top (length target)) (val 0) (i 0)
           (ins 0) placeholder (moff 0) (msize 0))
      ;; The first window starts as an insert, leaving its count byte open.
      (setq placeholder (cons 0 out) out placeholder out-len (1+ out-len))
      (while (and (< i 16) (< data top))
        (push (aref target data) out)
        (setq val (ngit-pack--rabin-step val (aref target data))
              data (1+ data) i (1+ i) ins (1+ ins)
              out-len (1+ out-len)))
      (while (< data top)
        (when (< msize 4096)
          (setq val (logxor val (aref ngit-pack--rabin-u (aref target (- data 16))))
                val (ngit-pack--rabin-step val (aref target data)))
          (let ((entries (aref buckets (logand val mask))))
            (while entries
              (let* ((entry (car entries)) (ref (aref entry 0))
                     (src data) (limit (min (- (length base) ref) (- top data)))
                     (n 0))
                (when (and (= (aref entry 1) val) (> limit msize))
                  (while (and (< n limit) (= (aref target (+ src n)) (aref base (+ ref n))))
                    (setq n (1+ n)))
                  (when (> n msize) (setq msize n moff ref))))
              (setq entries (cdr entries)))))
        (if (< msize 4)
            (progn
              (when (= ins 0)
                (setq placeholder (cons 0 out) out placeholder out-len (1+ out-len)))
              (push (aref target data) out)
              (setq data (1+ data) ins (1+ ins) msize 0 out-len (1+ out-len))
              (when (= ins 127) (setcar placeholder ins) (setq ins 0 placeholder nil)))
          (when (> ins 0)
            (while (and (> moff 0) (> ins 0)
                        (= (aref base (1- moff)) (aref target (1- data))))
              (setq msize (1+ msize) moff (1- moff) data (1- data)
                    out (cdr out) ins (1- ins) out-len (1- out-len)))
            (if (> ins 0) (setcar placeholder ins)
              (setq out (cdr out) out-len (1- out-len)))
            (setq ins 0 placeholder nil))
          (let* ((left (if (< msize #x10000) 0 (- msize #x10000)))
                 (size (- msize left)) (op (ngit-pack--delta-copy-op moff size)))
            (push (car op) out)
            (setq out-len (1+ out-len))
            (dolist (b (cdr op)) (push b out) (setq out-len (1+ out-len)))
            (setq data (+ data size) moff (+ moff size) msize left)
            (when (and (< msize 4096) (< data top))
              (setq val 0 i (max 0 (- data 16)))
              (while (< i data)
                (setq val (ngit-pack--rabin-step val (aref target i)) i (1+ i))))))
        (when (and max-size (> out-len (+ max-size (if ngit-pack--strict-delta-limit 0 64))))
          (setq data top out nil out-len 0)))
      (when out
        (when (> ins 0) (setcar placeholder ins))
        (let ((delta (apply #'unibyte-string (nreverse out))))
          (and (or (null max-size) (<= (length delta) max-size)) delta))))))

;;;; Pack writer

(defun ngit-pack--emit-large-loose (fd hex path offset level)
  "Emit a large loose HEX without copying its payload into a Lisp string.
Return (RECORD CANDIDATE SIZE), or nil when the ordinary path is cheaper."
  (let ((compressed-size (and path (ngit-native-file-size path))))
    (when (and compressed-size
               (>= compressed-size ngit-pack--native-loose-threshold))
      (unwind-protect
          (catch 'fallback
            (let* ((compressed (ngit-native--buffer 0 compressed-size))
                   (got (ngit-native--pread path compressed 0 compressed-size))
                   (head-address (ngit-native--buffer-address 1 128)))
              (unless (= got compressed-size)
                (error "ngit: short read of loose object %s" hex))
              (let* ((head-result (ngit-native-inflate-pointer
                                   (nl-ffi-memory-address compressed) got head-address 128))
                     (head-length (nth 2 head-result))
                     (head (ptr-read-bytes head-address head-length))
                     (space (ngit--byte-pos head ?\s 0))
                     (nul (and space (ngit--byte-pos head 0 (1+ space)))))
                (unless (memq (car head-result) (list ngit-native--z-ok ngit-native--z-buf-error))
                  (throw 'fallback nil))
                (unless (and space (> space 0) nul (> nul (1+ space)))
                  (throw 'fallback nil))
                (let* ((type-name (substring head 0 space))
                       (size-text (substring head (1+ space) nul))
                       (valid-type (member type-name '("commit" "tree" "blob" "tag")))
                       (digits t) (i 0))
                  (while (and digits (< i (length size-text)))
                    (let ((c (aref size-text i)))
                      (unless (and (>= c ?0) (<= c ?9)) (setq digits nil)))
                    (setq i (1+ i)))
                  (unless (and valid-type digits)
                    (throw 'fallback nil))
                  (let* ((payload-size (string-to-number size-text))
                         (header-size (1+ nul)))
                    (when (<= payload-size ngit-pack--delta-search-limit)
                      (throw 'fallback nil))
                    (let* ((raw-size (+ header-size payload-size))
                           (raw (ngit-native--buffer 1 raw-size))
                           (raw-address (nl-ffi-memory-address raw)))
                      (let ((result (ngit-native-inflate-pointer
                                     (nl-ffi-memory-address compressed)
                                     compressed-size raw-address raw-size)))
                        (unless (and (= (car result) 0) (= (nth 2 result) raw-size))
                          (throw 'fallback nil)))
                      (unless (string= (ptr-read-bytes raw-address header-size)
                                       (substring head 0 header-size))
                        (throw 'fallback nil))
                      (let* ((type (intern type-name))
                             (pack-head (ngit-pack--entry-header type payload-size))
                             ;; Both helpers use native buffer 0, so consume
                             ;; the loose compressed input before writing the
                             ;; pack header and calculating its CRC.
                             (crc (ngit-pack--crc-bytes pack-head)))
                        (ngit-pack--write-bytes fd pack-head)
                        (let* ((cap (+ payload-size (ash payload-size -12)
                                       (ash payload-size -14) 64))
                               (packed-address (ngit-native--buffer-address 0 cap)))
                          (let ((packed-size (ngit-native-deflate-pointer
                                              (+ raw-address header-size) payload-size
                                              packed-address cap level)))
                            (setq crc (ngit-pack--crc-pointer
                                       crc packed-address packed-size))
                            (ngit-pack--write-pointer fd packed-address packed-size)
                            (list (vector (ngit-unhex hex) crc offset)
                                  (vector type nil offset 0 hex payload-size)
                                  (+ (length pack-head) packed-size)))))))))))
        (ngit-native-close path)))))

(defvar ngit-pack--delta-plan nil
  "Planned reference deltas for a pathless pack, indexed by object name.")

(defvar ngit-pack--plan-offsets nil
  "Whether planned deltas use offsets in the output pack.")

(defun ngit-pack--emit-planned (fd hex position obj level offsets)
  (let* ((delta (gethash hex ngit-pack--delta-plan))
         (payload (if delta (nth 1 delta) (cdr obj)))
         (base (and delta ngit-pack--plan-offsets (gethash (car delta) offsets)))
         (kind (cond (base 'ofs-delta) (delta 'ref-delta) (t (car obj))))
         (header (concat (ngit-pack--entry-header kind (length payload))
                         (cond (base (ngit-pack--ofs-bytes (- position base)))
                               (delta (ngit-unhex (car delta))))))
         (packed (ngit-pack--compress-entry fd payload level header)))
    (list (vector (ngit-unhex hex) (car packed) position)
          (vector (car obj) nil position (or (nth 2 delta) 0) hex (length (cdr obj)))
          (cdr packed))))

(defconst ngit-pack--delta-min-size 50
  "Minimum size of a full object considered for new deltas.")

(defun ngit-pack--emit-materialized (fd repo hex offset recent window depth level
                                        &optional object)
  "Write HEX as a full object or an OFS delta; return (RECORD CANDIDATE SIZE)."
  (let* ((obj (or object (ngit-read-object repo (ngit-unhex hex))))
         (type (car obj)) (data (cdr obj)) (data-size (length data))
         (delta-limit (- (/ data-size 2) ngit-hash-raw))
         (best nil) (best-base nil)
         (candidates recent) (left window))
    (while (and candidates (> left 0) (> depth 0) (> delta-limit 0)
                (>= data-size ngit-pack--delta-min-size)
                (<= data-size ngit-pack--delta-search-limit)
                (<= data-size ngit-pack--delta-work-left))
      (let* ((c (car candidates)) (candidate-size (aref c 5)))
        (when (and (eq type (aref c 0)) (< (aref c 3) depth)
                   (>= candidate-size ngit-pack--delta-min-size)
                   (<= candidate-size ngit-pack--delta-search-limit))
          (let ((cost (+ data-size candidate-size)))
            (when (and (aref c 1)
                     (<= cost ngit-pack--delta-work-left))
              (setq ngit-pack--delta-work-left (- ngit-pack--delta-work-left cost))
              (let ((d (ngit-pack--create-delta
                        (aref c 1) data
                        (if best (1- (length best)) delta-limit))))
                (when (and d (or (null best) (< (length d) (length best))))
                  (setq best d best-base c))))))
        (setq candidates (cdr candidates) left (1- left))))
    (let* ((payload (or best data))
           (kind (if best 'ofs-delta type))
           (header (concat (ngit-pack--entry-header kind (length payload))
                           (if best (ngit-pack--ofs-bytes (- offset (aref best-base 2))) "")))
           (d (if best (1+ (aref best-base 3)) 0)))
      (let ((packed (ngit-pack--compress-entry fd payload level header)))
        (list (vector (ngit-unhex hex) (car packed) offset)
              (vector type (and (<= data-size ngit-pack--delta-search-limit) data)
                      offset d hex data-size)
              (cdr packed))))))

(defun ngit-pack--normalize-oid (hex)
  "Validate HEX as a full object name and return lowercase HEX."
  (unless (and (stringp hex) (= (length hex) ngit-hash-hex))
    (error "ngit: invalid object name %s" hex))
  (let ((i 0) (upper nil) (valid t))
    (while (and valid (< i ngit-hash-hex))
      (let ((c (aref hex i)))
        (cond ((or (and (>= c ?0) (<= c ?9))
                   (and (>= c ?a) (<= c ?f))))
              ((and (>= c ?A) (<= c ?F)) (setq upper t))
              (t (setq valid nil))))
      (setq i (1+ i)))
    (unless valid (error "ngit: invalid object name %s" hex))
    (if upper (downcase hex) hex)))

(defun ngit-pack--wanted (hex-list &optional trusted)
  (if (and trusted (boundp 'ngit-object--closure) (consp ngit-object--closure)
           (eq hex-list (car ngit-object--closure)))
      ;; A reachability walk already built this exact validated, normalized
      ;; list and membership table.  Reuse both on the maintenance hot path.
      (cons (cdr ngit-object--closure) hex-list)
    (let ((seen (make-hash-table :test 'equal)) out)
      (dolist (h hex-list)
        (if (not trusted)
            (setq h (ngit-pack--normalize-oid h))
          ;; Graph callers have already validated the names.  Bulk case
          ;; conversion is still required for upper-case reflog text.
          (setq h (downcase h)))
        (unless (gethash h seen) (puthash h t seen) (push h out)))
      (cons seen (nreverse out)))))

(defvar ngit-pack--loose-only nil
  "Non-nil when the caller has verified every selected object is loose.")
(defvar ngit-pack--entry-ranks nil
  "Preferred output positions when relaying entries from an input pack.")

(defconst ngit-pack--small-store-bytes (* 256 1024)
  "Packs of at most this size together have their deltas computed anew on request.")

(defconst ngit-pack--small-store-loose 1000
  "The number of loose objects up to which a store is small.")

(defun ngit-pack-small-store-p (repo)
  "Whether REPO is small enough to compute all its deltas anew.
The delta search is interpreted and passes over larger objects, so on a
real history it is slow and gives a much larger pack than the deltas that
git or a server found: `repack -f' and `gc --aggressive' keep those there."
  (let ((bytes 0))
    (dolist (pack (ngit-repo-packs repo))
      (setq bytes (+ bytes (or (file-attribute-size (file-attributes (aref pack 0))) 0))))
    (and (<= bytes ngit-pack--small-store-bytes)
         (<= (length (ngit-pack-loose-oids repo t)) ngit-pack--small-store-loose))))

(defvar ngit-pack--no-reuse-deltas nil
  "Recompute delta entries even when reusing compressed full objects.")

(defvar ngit-pack--no-reuse-objects nil
  "Non-nil when pack writing must materialize existing packed objects.")

(defvar ngit-pack--ordered-reuse nil
  "Compressed source records used when writing explicit object order.")

(defun ngit-pack--plan-ordered-reuse (oids sources &optional full-only)
  "Return OIDS in delta-family order and reusable source records from SOURCES.
SOURCES maps each selected name to the pack that supplies it.
With FULL-ONLY, discard old deltas and reuse only compressed full objects."
  (let ((packs (make-hash-table :test 'eq))
        (records (make-hash-table :test 'equal))
        (children (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        ordered)
    (dolist (oid oids) (puthash (gethash oid sources) t packs))
    (maphash
     (lambda (pack _)
       (ngit-pack--validate-source pack)
       (let* ((path (aref pack 0))
              (end (- (ngit-native-file-size path) ngit-hash-raw))
              (entries (sort (ngit-pack--idx-info pack)
                             (lambda (a b) (> (aref a 2) (aref b 2)))))
              (by-offset (make-hash-table :test 'eql)))
         (dolist (entry entries) (puthash (aref entry 2) (aref entry 3) by-offset))
         (dolist (entry entries)
           (let ((offset (aref entry 2)) (oid (aref entry 3)))
             (when (eq pack (gethash oid sources))
               (let* ((header (ngit-pack--parse-header path offset))
                      (type (aref header 0))
                      (base (pcase type
                              ('ofs-delta (gethash (aref header 3) by-offset))
                              ('ref-delta (ngit-hex (aref header 3)))))
                      (delta (memq type '(ofs-delta ref-delta))))
                 (when (or (not delta) (and (not full-only) (gethash base sources)))
                   (puthash oid (vector path offset end header base (aref entry 1)) records))))
             (setq end offset)))))
     packs)
    (dolist (oid (reverse oids))
      (when-let* ((raw (gethash oid records))
                  (base (aref raw 4)))
        (push oid (gethash base children))))
    (dolist (oid oids)
      (unless (gethash oid seen)
        (let ((root oid) (ancestors (make-hash-table :test 'equal)) raw)
          (while (and (not (gethash root seen))
                      (setq raw (gethash root records))
                      (aref raw 4))
            (when (gethash root ancestors) (error "fatal: delta cycle in pack"))
            (puthash root t ancestors)
            (setq root (aref raw 4)))
          (let ((queue (list (if (gethash root seen) oid root))))
            (while queue
              (let ((next (pop queue)))
                (unless (gethash next seen)
                  (puthash next t seen)
                  (push next ordered)
                  (setq queue (nconc queue (copy-sequence (gethash next children)))))))))))
    (cons (nreverse ordered) records)))

(defun ngit-pack--emit-ordered-reuse (fd hex position offsets)
  (when-let* ((raw (gethash hex ngit-pack--ordered-reuse)))
    (let* ((path (aref raw 0)) (start (aref raw 1)) (end (aref raw 2))
           (header (aref raw 3)) (base (aref raw 4))
           (len (- end start)) (crc (aref raw 5)))
      (if (null base)
          (ngit-pack--copy-range path fd start len)
        (let* ((base-offset (gethash base offsets))
               (head (concat (ngit-pack--entry-header 'ofs-delta (aref header 1))
                             (ngit-pack--ofs-bytes (- position base-offset))))
               (payload (aref header 2))
               (size (- end payload)))
          (ngit-pack--write-bytes fd head)
          (setq crc (ngit-pack--copy-range path fd payload size (ngit-pack--crc-bytes head))
                len (+ (length head) size))))
      (list (vector (ngit-unhex hex) crc position) nil len))))

(defvar ngit-pack--observe-output nil
  "Optional function receiving the written pack, index records and reuse count.")

(defun ngit-pack-write (repo hex-list base-name &optional window depth trusted destination)
  "Pack HEX-LIST and write BASE-NAME-SHA.pack/.idx; return SHA.
WINDOW defaults to 10 and DEPTH to 50.  The exact unique input set is
written.  Existing compressed entries and deltas are retained when safe.
TRUSTED skips textual OID validation for a caller-provided graph closure.
DESTINATION defaults to REPO and supplies the shared permission policy.
Use `temporary' for a pack that will be streamed and discarded, `stream'
for one whose index is not needed either."
  ;; A partial clone that has to send promised blobs fetches them at once.
  (when (ngit--partial-p repo)
    (require 'ngit-promisor)
    (ngit-promisor-prefetch repo hex-list))
  (let* ((wanted-pair (ngit-pack--wanted hex-list trusted))
         (wanted (car wanted-pair)) (ordered (cdr wanted-pair))
         (small-set (and (<= (length ordered) 32) (mapcar #'ngit-unhex ordered)))
         (count (length ordered)) (window (if (null window) 10 window))
         (depth (if (null depth) 50 depth))
         (level (ngit-pack--compression-level repo))
         (target (pcase destination
                   ('temporary nil) ('stream repo) (_ (or destination repo))))
         (shared (ngit-repo-shared-mode target))
         (tmp (concat base-name "-tmp-" (number-to-string (emacs-pid))))
         (fd nil) (position 12) records recent reused
         (ngit-pack--hash-stream nil)
         (ngit-pack--payload-temp 'deferred)
         (ngit-pack--delta-work-left ngit-pack--delta-work-budget)
         (out-offset (make-hash-table :test 'equal))
         names)
    (let ((dir (file-name-directory (expand-file-name base-name))))
      (if (and shared (string-prefix-p (ngit--objects-dir target)
                                       (expand-file-name dir)))
          (ngit-repo-make-directory target dir)
        (ngit-create-directory dir t)))
    (setq fd (ngit-pack--open-output tmp))
    (unwind-protect
        (progn
          (setq ngit-pack--hash-stream (ngit-pack--sha1-stream-open))
          (ngit-pack--write-bytes fd (concat "PACK" (ngit-pack--u32 2) (ngit-pack--u32 count)))
          (dolist (pack (when (and ordered (not ngit-pack--loose-only)
                                  (not ngit-pack--ordered-reuse)
                                  (not ngit-pack--no-reuse-objects))
                          (let ((packs (ngit--all-packs repo)))
                            (if small-set
                                (seq-filter (lambda (pack)
                                              (seq-some (lambda (oid) (ngit--pack-find pack oid)) small-set))
                                            packs)
                              packs))))
            (ngit-pack--validate-source pack)
            (let* ((picked
                    (if (> count (max ngit-pack--pick-names
                                     (/ (aref pack 2) ngit-pack--pick-ratio)))
                        'full
                      (unless names
                        (setq names (mapcar (lambda (hex) (cons hex (ngit-unhex hex)))
                                            ordered)))
                      (ngit-pack--pick pack names out-offset)))
                   (full (eq picked 'full))
                   (infos (if full (ngit-pack--idx-info pack) picked))
                   (chosen-count 0) duplicate previous)
              (dolist (info infos)
                (let* ((hex (aref info 3))
                       (same (and previous (string= previous hex))))
                  ;; Duplicate records are adjacent in an OID-sorted index.
                  ;; Detect them even when the duplicated object is not
                  ;; selected: another selected delta may depend on one.
                  (when same (setq duplicate t))
                  (when (and (gethash hex wanted) (not (gethash hex out-offset)))
                    ;; Count selected OIDs rather than physical records.
                    (unless same (setq chosen-count (1+ chosen-count))))
                  (setq previous hex)))
              (cond
               ;; Duplicate entries can participate in otherwise legal
               ;; forward REF/OFS chains.  Dropping one physical occurrence
               ;; while retaining those deltas can create a cycle, so resolve
               ;; this rare source pack completely and emit each selected OID
               ;; once from its materialized value.
               ((and (or duplicate ngit-pack--no-reuse-deltas) (> chosen-count 0))
                (dolist (entry (ngit-pack--scan (aref pack 0)))
                  (let ((hex (ngit-object--hex (aref entry 8))))
                    (when (and (gethash hex wanted)
                               (not (gethash hex out-offset)))
                      (let ((r (if (and (not duplicate)
                                        (not (memq (aref entry 2) '(ofs-delta ref-delta))))
                                   (let* ((old (aref entry 0)) (size (- (aref entry 1) old)))
                                     (ngit-pack--copy-range (aref pack 0) fd old size)
                                     (list (vector (aref entry 8) (aref entry 11) position)
                                           (vector (aref entry 6) (aref entry 7) position 0 hex
                                                   (length (aref entry 7)))
                                           size))
                                 (ngit-pack--emit-materialized
                                  fd repo hex position recent window depth level
                                  (cons (aref entry 6) (aref entry 7))))))
                        (push (car r) records) (push (cadr r) recent)
                        (when (> (length recent) window)
                          (setq recent (butlast recent)))
                        (puthash hex position out-offset)
                        (setq position (+ position (nth 2 r))))))))
               ;; Whole-pack bulk path.  All raw entry bytes and OFS distances
               ;; remain identical after a constant offset translation.
               ((and (not ngit-pack--entry-ranks) (> chosen-count 0) (= chosen-count (aref pack 2)))
                (let* ((path (aref pack 0))
                       (body (- (ngit-native-file-size path) (+ 12 ngit-hash-raw)))
                       (shift (- position 12)))
                  (ngit-pack--copy-range path fd 12 body)
                  (dolist (info infos)
                    (let ((hex (aref info 3)))
                      (push (vector (aref info 0) (aref info 1) (+ shift (aref info 2))) records)
                      (puthash hex (+ shift (aref info 2)) out-offset)))
                  (setq position (+ position body))))
               ((> chosen-count 0)
                (let* ((by-offset (if full
                                      (sort (copy-sequence infos)
                                            (lambda (a b) (< (aref a 2) (aref b 2))))
                                    infos))
                       (end-by (make-hash-table :test 'eql))
                       (oid-by (make-hash-table :test 'eql))
                       chosen
                       (path (aref pack 0))
                       (pack-size (ngit-native-file-size path))
                       (pack-end (- pack-size ngit-hash-raw))
                       (header-owner (nl-ffi-memory-allocate ngit-pack--header-window))
                       (header-cache (vector header-owner
                                             (nl-ffi-memory-address header-owner)
                                             0 0 pack-size))
                       raw-start raw-end)
                  (unwind-protect
                      (progn
                        (let ((xs by-offset))
                          (while xs
                            (let* ((cur (car xs))
                                   (hex (aref cur 3)))
                              (when full
                                (puthash (aref cur 2)
                                         (if (cdr xs) (aref (cadr xs) 2) pack-end)
                                         end-by))
                              (puthash (aref cur 2) hex oid-by)
                              ;; Reuse this physical-order pass to select the
                              ;; entries without sorting a second list.
                              (when (and (gethash hex wanted)
                                         (not (gethash hex out-offset)))
                                (push cur chosen)))
                            (setq xs (cdr xs))))
                        (setq chosen (nreverse chosen))
                        (when ngit-pack--entry-ranks
                          (setq chosen
                                (sort chosen
                                      (lambda (a b)
                                        (< (gethash (aref a 3) ngit-pack--entry-ranks count)
                                           (gethash (aref b 3) ngit-pack--entry-ranks count))))))
                        (dolist (info chosen)
                          (let* ((hex (aref info 3))
                                 (old (aref info 2))
                                 (end (if full (gethash old end-by) (aref info 4)))
                                 (head (ngit-pack--parse-header-windowed path old header-cache))
                                 (type (aref head 0)) (base (aref head 3))
                                 (base-hex
                                  (cond ((eq type 'ofs-delta)
                                         (gethash base oid-by))
                                        ((eq type 'ref-delta) (ngit-object--hex base))))
                                 (base-offset (and base-hex
                                                   (gethash base-hex out-offset)))
                                 (safe (or (not (memq type '(ofs-delta ref-delta)))
                                           (and base-hex (gethash base-hex wanted)
                                                (or (eq type 'ref-delta)
                                                    base-offset))))
                                 ;; An OFS entry can retain its complete raw bytes
                                 ;; when base and child moved by the same amount.
                                 (raw (and safe
                                           (or (not (eq type 'ofs-delta))
                                               (= (- position old)
                                                  (- base-offset base))))))
                            (cond
                             (raw
                              (unless (and raw-start (= old raw-end))
                                (when raw-start
                                  (ngit-pack--copy-range path fd raw-start (- raw-end raw-start)))
                                (setq raw-start old))
                              (setq raw-end end)
                              (push (vector (aref info 0) (aref info 1) position) records)
                              (puthash hex position out-offset)
                              (setq position (+ position (- end old))))
                             ((not safe)
                              (when raw-start
                                (ngit-pack--copy-range path fd raw-start (- raw-end raw-start))
                                (setq raw-start nil raw-end nil))
                              (let* ((ngit--replace-disabled t)
                                    (r (ngit-pack--emit-materialized fd repo hex position recent
                                                                     window depth level)))
                                (push (car r) records) (push (cadr r) recent)
                                (when (> (length recent) window)
                                  (setq recent (butlast recent)))
                                (puthash hex position out-offset)
                                (setq position (+ position (nth 2 r)))))
                             (t
                              (when raw-start
                                (ngit-pack--copy-range path fd raw-start (- raw-end raw-start))
                                (setq raw-start nil raw-end nil))
                              (let* ((new-head
                                      (concat (ngit-pack--entry-header
                                               'ofs-delta (aref head 1))
                                              (ngit-pack--ofs-bytes
                                               (- position base-offset))))
                                     (payload-at (aref head 2))
                                     (payload-len (- end payload-at))
                                     (crc (ngit-pack--crc-bytes new-head)))
                                (ngit-pack--write-bytes fd new-head)
                                (setq crc (ngit-pack--copy-range
                                           path fd payload-at payload-len crc))
                                (push (vector (aref info 0) crc position) records)
                                (puthash hex position out-offset)
                                (setq position (+ position (length new-head) payload-len)))))))
                        (when raw-start
                          (ngit-pack--copy-range path fd raw-start (- raw-end raw-start))))
                    (nl-ffi-memory-release header-owner)))))))
          (when ngit-pack--observe-output
            (setq reused (hash-table-count out-offset)))
          ;; Objects not owned by a source pack (normally loose objects).
          (dolist (hex ordered)
            (unless (gethash hex out-offset)
              ;; The ordinary path has already visited every pack index.
              ;; Ordered writes may still need to materialize a packed delta
              ;; whose base was excluded.
              (let* ((raw (and ngit-pack--ordered-reuse
                               (ngit-pack--emit-ordered-reuse fd hex position out-offset)))
                     (materialize (or ngit-pack--ordered-reuse ngit-pack--no-reuse-objects))
                     (path (unless materialize (ngit--find-loose-path repo hex)))
                     (obj (unless raw
                            (if materialize (ngit-read-object repo (ngit-unhex hex))
                              (and path (ngit--read-loose repo hex path)))))
                     (r (or raw (and (not materialize)
                                 (ngit-pack--emit-large-loose
                                  fd hex path position level))
                            (cond
                             ((null obj) (error "fatal: bad object %s" hex))
                             (ngit-pack--delta-plan
                              (ngit-pack--emit-planned fd hex position obj level out-offset))
                             (t
                              (ngit-pack--emit-materialized
                               fd repo hex position recent window depth level obj))))))
                (push (car r) records)
                (when (cadr r) (push (cadr r) recent))
                (when (> (length recent) window) (setq recent (butlast recent)))
                (puthash hex position out-offset)
                (setq position (+ position (nth 2 r))))))
          (unless (= (length records) count)
            (error "ngit: packed %d objects, expected %d" (length records) count))
          (let* ((stream ngit-pack--hash-stream)
                 (stream-sum (progn
                               (setq ngit-pack--hash-stream nil)
                               (ngit-pack--sha1-stream-final stream))))
            (let* ((sum (or stream-sum (ngit-pack--sha1-file tmp position)))
                   (hex (ngit-hex sum))
                   (pack-path (concat base-name "-" hex ".pack"))
                   (idx-path (concat base-name "-" hex ".idx")))
              (ngit-pack--write-bytes fd sum)
              (ngit-native-fd-close fd) (setq fd nil)
              (unless (ngit-windows-p)
                (set-file-modes tmp (ngit-native-creation-mode #o444)))
              (when shared (ngit--adjust-shared-permissions tmp shared))
              (unless (file-exists-p pack-path) (ngit-rename-file tmp pack-path))
              (when (file-exists-p tmp) (ngit-delete-file tmp))
              (when ngit-pack--observe-output
                (funcall ngit-pack--observe-output pack-path records reused))
              (unless (eq destination 'stream)
                (let ((idx-tmp (concat idx-path ".tmp-" (number-to-string (emacs-pid)))))
                  (ngit-write-file idx-tmp (ngit-pack--idx-bytes records sum) nil nil
                                   (ngit-native-creation-mode #o444))
                  (when shared (ngit--adjust-shared-permissions idx-tmp shared))
                  (ngit-rename-file idx-tmp idx-path t)))
              hex)))
      (ngit-native-sha1-stream-close ngit-pack--hash-stream)
      (when (stringp ngit-pack--payload-temp)
        (ngit-native-close ngit-pack--payload-temp)
        (when (file-exists-p ngit-pack--payload-temp)
          (ngit-delete-file ngit-pack--payload-temp)))
      (when fd (ngit-native-fd-close fd))
      (when (file-exists-p tmp) (ngit-delete-file tmp)))))

;;;; Pack scanning and commands

(defun ngit-pack--object-id (type data &optional object-format)
  (if (and object-format (not (equal object-format ngit-hash-name)))
      (secure-hash (intern object-format)
                   (concat (encode-coding-string
                            (format "%s %d\0" type (length data)) 'binary)
                           (string-as-unibyte data))
                   nil nil t)
    (ngit-native-object-id type data)))

(defvar ngit-pack--thin-bases nil
  "External base objects discovered while fixing a thin pack.")

(defvar ngit-pack--last-entry-offset nil
  "Pack entry offset whose payload is being decoded by `ngit-pack--scan'.")

(defun ngit-pack--install-record (record algorithm by-oid &optional unpack-entry base)
  "Resolve RECORD and announce it once when unpacking a stream."
  (let ((resolved (aref record 8)))
    (unless resolved
      (aset record 6 (if base (aref base 6) (aref record 2)))
      (aset record 7 (if base (ngit--apply-delta (aref base 7) (aref record 4))
                       (aref record 4)))
      (aset record 8 (ngit-pack--object-id (aref record 6) (aref record 7) algorithm))
      (aset record 9 (if base (1+ (aref base 9)) 0))
      (when base (aset record 10 (aref base 8)))
      (puthash (aref record 8) record by-oid)
      (when unpack-entry (funcall unpack-entry (aref record 6) (aref record 7))))))

(defvar ngit-pack--index-commit-hook nil
  "Optional one-shot check when strict indexing sees a complete commit entry.")

(defvar ngit-pack--index-input-limit nil
  "Limit on bytes consumed while indexing the original pack input.")

(defvar ngit-pack--index-staged-input nil
  "Private input spool for an index-pack writing to the object store.")

(defun ngit-pack--format-bytes (size)
  (cond ((>= size 1073741824) (format "%.2f GiB" (/ size 1073741824.0)))
        ((>= size 1048576) (format "%.2f MiB" (/ size 1048576.0)))
        ((>= size 1024) (format "%.2f KiB" (/ size 1024.0)))
        ((= size 1) "1 byte")
        (t (format "%d bytes" size))))

(defun ngit-pack--check-index-input-limit (position)
  (when (and ngit-pack--index-input-limit (> position ngit-pack--index-input-limit))
    (when ngit-pack--index-staged-input
      (let* ((input ngit-pack--index-staged-input)
             (size (ngit-native-file-size input))
             (limit ngit-pack--index-input-limit)
             ;; Leave only the bytes flushed to pack staging before the
             ;; input limit was discovered, never the unvalidated suffix.
             (prefix (if (= position size)
                         (max 0 (min limit (- size ngit-hash-raw)))
                       (* 8192 (/ (min size limit) 8192))))
             (path (ngit-pack--staging-file (file-name-directory input) "tmp_pack_"))
             (fd (ngit-pack--open-output path)))
        (unwind-protect
            (ngit-pack--copy-range input fd 0 prefix)
          (ngit-native-fd-close fd))))
    (ngit--die "fatal: pack exceeds maximum allowed size (%s)"
               (ngit-pack--format-bytes ngit-pack--index-input-limit))))


(defun ngit-pack--inflate-index-entry (path offset size)
  (condition-case failure
      (ngit-native-inflate-file path offset size)
    (error
     (when (and ngit-native--last-inflate-message
                (> ngit-native--last-inflate-end ngit-pack--index-input-limit)
                (string-match-p "inflate of .* failed (zlib -3)" (error-message-string failure)))
       (ngit-native-write-stderr
        (format "error: inflate: data stream error (%s)\n" ngit-native--last-inflate-message))
       (ngit-pack--check-index-input-limit ngit-native--last-inflate-end))
     (signal (car failure) (cdr failure)))))

(defun ngit-pack--scan (path &optional object-format repo unpack-entry unpack-limit unpack-recover
                                        unpack-dry-run)
  "Validate PATH and return resolved entry records in pack order.
Records are [OFF END STORED-TYPE STORED-SIZE PAYLOAD BASE TYPE DATA OID
DEPTH BASE-OID CRC].
When UNPACK-ENTRY is supplied, call it with each direct entry's type
and data as they are resolved.  Return (TRAILER-OFFSET . RECORDS), leaving
trailer validation to the caller.  UNPACK-LIMIT bounds bytes consumed.
UNPACK-RECOVER may handle an inflate error or an unknown type and resume
at the consumed offset.  UNPACK-DRY-RUN checks the stream without
resolving or installing objects."
  (let* ((algorithm (or object-format ngit-hash-name))
         (hash-width (ngit-pack--hash-width algorithm))
         (size (ngit-native-file-size path))
         (head (ngit-native-read-bytes path 0 12)))
    (if unpack-entry
        (progn
          (when (< size 12) (error "fatal: early EOF"))
          (unless (string= (substring head 0 4) "PACK")
            (error "fatal: bad pack file"))
          (unless (memq (ngit--be32 head 4) '(2 3))
            (error "fatal: unknown pack file version %d" (ngit--be32 head 4))))
      (when (< size 12) (error "fatal: early EOF"))
      (unless (string= (substring head 0 4) "PACK")
        (error "fatal: pack signature mismatch"))
      (unless (memq (ngit--be32 head 4) '(2 3))
        (error "fatal: pack version %d unsupported" (ngit--be32 head 4))))
    (ngit-pack--check-index-input-limit 12)
    (when (and unpack-limit (< unpack-limit 12))
      (ngit--die "fatal: pack exceeds maximum allowed size"))
    (let* ((count (ngit--be32 head 8)) (position 12) records
           (by-offset (make-hash-table :test 'eql))
           (by-oid (make-hash-table :test 'equal)))
      (dotimes (_ count)
        (let* ((off position)
               (h (condition-case nil (ngit-pack--parse-header path off hash-width)
                    (args-out-of-range (error "fatal: early EOF"))))
               (type (aref h 0)) (stored-size (aref h 1)) (data-at (aref h 2))
               (_ (setq ngit-pack--last-entry-offset off))
               (_ (when (and unpack-limit (> data-at unpack-limit))
                    (ngit--die "fatal: pack exceeds maximum allowed size")))
               (inflated
                (progn
                  (ngit-pack--check-index-input-limit data-at)
                  (cond
                   ((null type)
                    (let ((code (logand (ash (aref (ngit-native-read-bytes path off 1) 0) -4) 7)))
                      (unless unpack-entry
                        (ngit--die "fatal: pack has bad object at offset %d: unknown object type %d" off code))
                      (ngit-native-write-stderr (format "error: bad object type %d\n" code))
                      (unless unpack-recover (ngit--die-with 1 ""))
                      (funcall unpack-recover 'bad-type data-at)
                      nil))
                   (unpack-recover
                    (condition-case failure
                        (ngit-native-inflate-file path data-at stored-size)
                      (error
                       (unless (funcall unpack-recover (error-message-string failure) data-at)
                         (signal (car failure) (cdr failure)))
                       nil)))
                   (ngit-pack--index-input-limit
                    (ngit-pack--inflate-index-entry path data-at stored-size))
                   (t (ngit-native-inflate-file path data-at stored-size))))))
          (if (null inflated)
              (setq position (if type ngit-native--last-inflate-end data-at))
            (let* ((payload (car inflated)) (end (+ data-at (cdr inflated)))
                  (r (vector off end type stored-size payload (aref h 3)
                             nil nil nil nil nil (ngit-pack--crc-range path off (- end off)))))
              (ngit-pack--check-index-input-limit end)
              (when (and ngit-pack--index-commit-hook (eq type 'commit))
                (funcall ngit-pack--index-commit-hook)
                (setq ngit-pack--index-commit-hook nil))
              (when (and unpack-limit (> end unpack-limit))
                (ngit--die "fatal: pack exceeds maximum allowed size"))
              (when (and unpack-entry (not unpack-dry-run))
                (cond
                 ((memq type '(commit tree blob tag))
                  (ngit-pack--install-record r algorithm by-oid unpack-entry))
                 (t
                  (let ((base (cond ((eq type 'ofs-delta) (gethash (aref r 5) by-offset))
                                    ((eq type 'ref-delta) (gethash (aref r 5) by-oid)))))
                    (when (and base (aref base 8))
                      (ngit-pack--install-record r algorithm by-oid unpack-entry base))))))
              (push r records) (puthash off r by-offset) (setq position end)))))
      (setq records (nreverse records))
      (unless unpack-entry
        (cond ((> (+ position hash-width) size) (error "fatal: early EOF"))
              ((< (+ position hash-width) size) (error "fatal: pack has junk at the end")))
        (ngit-pack--check-index-input-limit (+ position hash-width))
        (let ((expected (ngit-native-read-bytes path position hash-width))
              (actual (if (equal algorithm ngit-hash-name)
                          (ngit-pack--sha1-file path position)
                        (ngit-pack--hash-bytes algorithm
                                               (ngit-native-read-bytes path 0 position)))))
          (unless (string= expected actual) (error "fatal: pack checksum mismatch"))))
      (unless unpack-dry-run
        ;; Resolve direct entries first.  Delta resolution below is a fixed
        ;; point: a legal OFS delta may depend on an earlier REF delta whose
        ;; named base appears later in the pack.
        (dolist (r records)
          (let ((stored (aref r 2)))
            (when (memq stored '(commit tree blob tag))
              (aset r 6 stored) (aset r 7 (aref r 4)) (aset r 9 0)
              (aset r 8 (ngit-pack--object-id stored (aref r 7) algorithm))
              (puthash (aref r 8) r by-oid))))
        (when repo
          (let ((seen (make-hash-table :test 'equal)))
            (dolist (r records)
              (when (and (eq (aref r 2) 'ref-delta)
                         (not (gethash (aref r 5) by-oid))
                         (not (gethash (aref r 5) seen)))
                (let ((base (condition-case nil
                                (ngit-read-object repo (aref r 5))
                              (error nil))))
                  (when base
                    (let* ((type (car base)) (data (cdr base)) (oid (aref r 5))
                           (record (vector nil nil type (length data) data nil type data oid 0 nil nil)))
                      (puthash oid record by-oid)
                      (puthash oid t seen)
                      (push (list type data oid) ngit-pack--thin-bases))))))))
        (let ((progress t))
          (while progress
            (setq progress nil)
            (dolist (r records)
              (when (and (memq (aref r 2) '(ofs-delta ref-delta)) (null (aref r 8)))
                (let ((base (if (eq (aref r 2) 'ofs-delta)
                                (gethash (aref r 5) by-offset)
                              (gethash (aref r 5) by-oid))))
                  (when base
                    (when (aref base 8)
                      (ngit-pack--install-record r algorithm by-oid unpack-entry base)
                      (setq progress t)))))))
          (dolist (r records)
            (unless (aref r 8)
              (if unpack-entry
                  (ngit--die "fatal: unresolved deltas left after unpacking")
                (error "fatal: unresolved %s base %s" (aref r 2)
                       (if (stringp (aref r 5)) (ngit-hex (aref r 5)) (aref r 5))))))))
      (if unpack-entry (cons position records) records))))

(declare-function ngit-commit-graph--check-pack-trees "ngit-commit-graph"
                  (repo path oids &optional on-missing-parent))
(declare-function ngit-commit-graph--load-diagnostic "ngit-commit-graph" (path))
(declare-function ngit-commit-graph--fanout-diagnostic "ngit-commit-graph" (path))

(defun ngit-pack--checked-links (hex obj)
  "Read links of OBJ for strict validation, reporting an invalid tree."
  (condition-case failure
      (ngit-object-links obj)
    (error
     (unless (eq (car obj) 'tree) (signal (car failure) (cdr failure)))
     (ngit-native-write-stderr
      (format (concat "error: too-short tree object\n"
                      "error: object %s: badTree: cannot be parsed as a tree\n")
              hex))
     (ngit--die "fatal: fsck error in packed object"))))

(defun ngit-pack--report-index-graph (repo)
  (let ((graph (expand-file-name "info/commit-graph" (ngit--objects-dir repo))))
    (when (and (ngit-config-bool repo "core.commitGraph" t) (file-exists-p graph))
      (require 'ngit-commit-graph)
      (let ((diagnostic (ngit-commit-graph--fanout-diagnostic graph)))
        (when diagnostic (ngit-native-write-stderr diagnostic))))))

(defun ngit-pack--check-index-links (repo records &optional graph-checked)
  "Verify the object references of RECORDS before publishing their index."
  (let ((types (make-hash-table :test 'equal))
        (received (make-hash-table :test 'equal))
        pending)
    (dolist (record records)
      (let* ((hex (ngit-hex (aref record 8)))
             (type (aref record 6))
             (known (gethash hex types)))
        (when (and known (not (eq known type)))
          (ngit-native-write-stderr
           (format "error: object %s is a %s, not a %s\n" hex known type))
          (ngit--die "fatal: invalid %s object %s" type hex))
        (when (and repo (eq type 'commit) (not graph-checked))
          (setq graph-checked t)
          (ngit-pack--report-index-graph repo))
        (puthash hex type types)
        (puthash hex t received)
        (let ((edges (ngit-pack--checked-links hex (cons type (aref record 7)))))
          (dolist (edge edges)
            (let* ((target (cdr edge))
                   (expected (car edge))
                   (actual (gethash target types)))
              (when (and expected actual (not (eq actual expected)))
                (ngit-native-write-stderr
                 (format "error: object %s is a %s, not a %s\n" target actual expected))
                (ngit--die "fatal: Not all child objects of %s are reachable" hex))
              (unless actual
                (puthash target expected types)
                (push edge pending)))))))
    (dolist (edge (nreverse pending))
      (let ((expected (car edge)) (hex (cdr edge)))
        (unless (gethash hex received)
          (let* ((obj (and repo (ngit-hex-p hex (* 2 ngit-hash-raw))
                           (condition-case nil (ngit-read-object repo (ngit-unhex hex))
                             (error nil))))
                 (actual (car-safe obj)))
            (unless actual
              (ngit--die "fatal: did not receive expected object %s" hex))
            (when (and expected (not (eq actual expected)))
              (ngit--die "fatal: object %s: expected type %s, found %s"
                         hex expected actual))))))))

(defun ngit-pack--index-pack (path idx-path &optional repo strict)
  "Index PATH at IDX-PATH; return its hexadecimal checksum and records."
  (let* ((ngit-pack--index-commit-hook
          (and strict repo (lambda () (ngit-pack--report-index-graph repo))))
         (records (condition-case failure
                      (ngit-pack--scan path)
                    (error
                     (if (and ngit-native--last-inflate-at-eof
                              (string-match-p "inflate of .* failed (zlib -5)"
                                              (error-message-string failure)))
                         (ngit--die "fatal: early EOF")
                       (signal (car failure) (cdr failure))))))
         (size (ngit-native-file-size path))
         (sum (ngit-native-read-bytes path (- size ngit-hash-raw) ngit-hash-raw))
         index)
    (when strict
      (ngit-pack--check-index-links repo records (null ngit-pack--index-commit-hook)))
    (dolist (r records)
      (push (vector (aref r 8) (aref r 11) (aref r 0)) index))
    (let ((tmp (concat idx-path ".tmp-" (number-to-string (emacs-pid))))
          (bytes (ngit-pack--idx-bytes index sum)))
      (ngit-write-file tmp bytes)
      (ngit-rename-file tmp idx-path t))
    (cons (ngit-hex sum) records)))

(defun ngit-pack--write-reverse-index (repo idx-path &optional force mode)
  "Write IDX-PATH's reverse index if its pack does not already have one.
Do nothing when pack.writeReverseIndex is false, unless FORCE.
Use MODE for the new file when supplied."
  (let* ((pack (ngit--open-pack idx-path))
         (count (aref pack 2))
         (reverse-path (concat (file-name-sans-extension idx-path) ".rev")))
    (unless (or (file-exists-p reverse-path)
                (not (or force (ngit-config-bool repo "pack.writeReverseIndex" t))))
      (let* ((data (make-string (+ 12 ngit-hash-raw (* 4 count)) 0))
             (size (ngit-native-file-size idx-path))
             ordered)
        (dotimes (pos count)
          (push (logior (ash (ngit--pack-offset pack pos) 32) pos) ordered))
        (store-substring data 0 "RIDX")
        (store-substring data 4 (ngit-pack--u32 1))
        (store-substring data 8 (ngit-pack--u32 (if (= ngit-hash-raw 32) 2 1)))
        (let ((cursor 12))
          (dolist (entry (sort ordered #'<))
            (store-substring data cursor (ngit-pack--u32 (logand entry #xffffffff)))
            (setq cursor (+ cursor 4)))
          (store-substring data cursor
                           (ngit-native-read-bytes idx-path (- size (* 2 ngit-hash-raw))
                                                  ngit-hash-raw)))
        (ngit-write-file reverse-path (concat data (ngit-native-hash data)) t nil (or mode #o444))
        (ngit-repo-adjust-shared-permissions repo reverse-path)))))

(defun ngit-pack--append-bytes (path bytes)
  "Append BYTES to PATH using the native file interface."
  (let* ((fd (ngit-native-fd-open path #o2001 (ngit-native-creation-mode #o666)))
         (owner (ngit-native--buffer 0 (length bytes))))
    (when (< fd 0) (error "ngit: cannot append to %s (errno %d)" path (- fd)))
    (unwind-protect
        (progn
          (ptr-write-bytes (nl-ffi-memory-address owner) bytes)
          (ngit-pack--write-pointer fd (nl-ffi-memory-address owner) (length bytes)))
      (ngit-native-fd-close fd))))

(defun ngit-pack--fix-thin (path repo)
  "Append missing REF_DELTA bases to thin pack PATH from REPO."
  (let ((ngit-pack--thin-bases nil))
    (condition-case failure
        (ngit-pack--scan path nil repo)
      (error
       (let ((message (error-message-string failure)))
         (if (string-match-p "inflate of .* failed (zlib -5)" message)
             (if ngit-native--last-inflate-at-eof
                 (ngit--die "fatal: early EOF")
               (ngit--die
                "fatal: pack has bad object at offset %d: inflate returned -5"
                (or ngit-pack--last-entry-offset 0)))
           (if (string-match-p "inflate of .* failed (zlib -3)" message)
               (if ngit-native--last-inflate-message
             (progn
               (ngit-native-write-stderr
                (format "error: inflate: data stream error (%s)\n"
                        ngit-native--last-inflate-message))
               (ngit--die
                "fatal: pack has bad object at offset %d: inflate returned -3"
                (or ngit-pack--last-entry-offset 0)))
                 (ngit--die "fatal: early EOF"))
             (signal (car failure) (cdr failure)))))))
    (when ngit-pack--thin-bases
      (let* ((size (ngit-native-file-size path))
             (header (ngit-native-read-bytes path 0 12))
             (count (ngit--be32 header 8))
             (fixed (concat path ".fixed"))
             (fd (ngit-pack--open-output fixed)))
        (unwind-protect
            (progn
              (ngit-pack--write-bytes
               fd (concat (substring header 0 8)
                          (ngit-pack--u32 (+ count (length ngit-pack--thin-bases)))))
              (ngit-pack--copy-range path fd 12 (- size 12 ngit-hash-raw))
              (dolist (base (nreverse ngit-pack--thin-bases))
                (ngit-pack--compress-entry fd (nth 1 base) (ngit-pack--compression-level repo)
                                          (ngit-pack--entry-header (car base)
                                                                   (length (nth 1 base)))))
              (ngit-native-fd-close fd)
              (setq fd nil))
          (when fd (ngit-native-fd-close fd)))
        (let* ((payload (ngit-native-file-size fixed))
               (checksum (if (equal ngit-hash-name "sha1")
                             (ngit-pack--sha1-file fixed payload)
                           (ngit-pack--hash-bytes ngit-hash-name
                                                  (ngit-native-read-bytes fixed 0 payload)))))
          (ngit-pack--append-bytes fixed checksum))
        (ngit-native-close fixed)
        (ngit-native-close path)
        (remhash path ngit-native--sizes)
        (ngit-delete-file path)
        (ngit-rename-file fixed path t)
        (remhash path ngit-native--sizes)))))

(defun ngit-pack--copy-stdin-raw (fd &optional input-fd)
  "Copy INPUT-FD, defaulting to standard input, byte-for-byte to FD."
  (let* ((owner (ngit-native--buffer 0 65536))
         (addr (nl-ffi-memory-address owner))
         (done nil))
    (while (not done)
      (let ((n (ngit-native-fd-read (or input-fd 0) addr 65536)))
        (cond ((< n 0) (error "ngit: stdin read failed (errno %d)" (- n)))
              ((= n 0) (setq done t))
              (t (ngit-pack--write-pointer fd addr n)))))))

(defun ngit-pack--stdin-lines ()
  (split-string (decode-coding-string (ngit-native-read-stdin) 'utf-8) "[\r\n]+" t))

(defun ngit-pack--check-revision-metadata (repo)
  "Report damaged metadata before walking resolved pack revisions."
  (require 'ngit-commit-graph)
  (let* ((graph (expand-file-name
                 "info/commit-graph"
                 (expand-file-name "objects" (ngit-repo-commondir repo))))
         (message (and (ngit-config-bool repo "core.commitGraph" t)
                       (ngit-commit-graph--load-diagnostic graph)))
         (midx (expand-file-name
                "pack/multi-pack-index"
                (expand-file-name "objects" (ngit-repo-commondir repo)))))
    (when message (ngit-native-write-stderr message))
    (require 'ngit-multi-pack-index)
    (ngit-multi-pack-index--check-existing-fanout midx)))

(defun ngit-pack--exclude-sparse-trees (repo positive negative excluded)
  "Mark NEGATIVE objects only at tree paths visited from POSITIVE."
  (let ((pending (list (cons positive negative))))
    (while pending
      (let* ((pair (pop pending))
             (included (delete-dups (car pair)))
             (omitted (delete-dups (cdr pair))))
        (dolist (tree omitted) (puthash tree t excluded))
        (when (and omitted (seq-some (lambda (tree) (not (member tree omitted))) included))
          (let ((paths (make-hash-table :test 'equal)))
            (dotimes (side 2)
              (dolist (tree (if (= side 0) included omitted))
                (dolist (entry (ngit-parse-tree (cdr (ngit-read-object repo (ngit-unhex tree)))))
                  (let ((mode (car entry)) (name (cadr entry)) (id (ngit-hex (nth 2 entry))))
                    (cond
                     ((string= mode "40000")
                      (let ((children (or (gethash name paths) (vector nil nil))))
                        (aset children side (cons id (aref children side)))
                        (puthash name children paths)))
                     ((and (= side 1) (not (string= mode "160000")))
                      (puthash id t excluded)))))))
            (maphash (lambda (_ children)
                       (when (aref children 1)
                         (push (cons (aref children 0) (aref children 1)) pending)))
                     paths)))))))

(defun ngit-pack--revision-exclusions (repo positive negative sparse)
  "Mark negative commits and the objects at the edges of POSITIVE history."
  (let ((excluded (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        commits trees endpoints positive-trees boundary-trees)
    (dolist (oid negative)
      (while (and (not (gethash oid excluded)) (eq (ngit--object-type repo oid) 'tag))
        (puthash oid t excluded)
        (setq oid (cdr (car (ngit-object-links (ngit-read-object repo (ngit-unhex oid)))))))
      (if (eq (ngit--object-type repo oid) 'commit)
          (progn (push oid commits) (push oid endpoints))
        (push oid trees)))
    (while commits
      (let ((oid (pop commits)))
        (unless (gethash oid excluded)
          (puthash oid t excluded)
          (setq commits (nconc (ngit-commit-parents repo oid) commits)))))
    (setq commits (delq nil (mapcar (lambda (oid) (ngit-peel repo oid 'commit t)) positive)))
    (while commits
      (let ((oid (pop commits)))
        (unless (gethash oid seen)
          (puthash oid t seen)
          (if (gethash oid excluded)
              (push oid endpoints)
            (when sparse (push (ngit-peel repo oid 'tree) positive-trees))
            (setq commits (nconc (ngit-commit-parents repo oid) commits))))))
    (dolist (oid (delete-dups endpoints))
      (push (ngit-peel repo oid 'tree) boundary-trees))
    (when sparse
      (dolist (oid positive)
        (let ((tip (ngit-peel repo oid nil)))
          (when (eq (ngit--object-type repo tip) 'tree) (push tip positive-trees))))
      (ngit-pack--exclude-sparse-trees repo positive-trees boundary-trees excluded))
    (dolist (oid (ngit-pack-reachable repo (if sparse trees (append trees boundary-trees))))
      (puthash oid t excluded))
    excluded))

(defun ngit-pack--check-selected-graph (repo oids &optional on-missing-parent)
  (let ((graph (expand-file-name "info/commit-graph" (ngit--objects-dir repo))))
    (when (and oids (ngit-config-bool repo "core.commitGraph" t) (file-exists-p graph))
      (require 'ngit-commit-graph)
      (ngit-commit-graph--check-pack-trees repo graph oids on-missing-parent))))

(defun ngit-pack--revision-set (repo lines all sparse)
  (let (positive negative (negative-mode nil))
    (when all
      (setq positive (ngit-pack-roots repo))
      (when positive (ngit-pack--check-revision-metadata repo)))
    (dolist (line lines)
      (cond
       ((equal line "--not") (setq negative-mode (not negative-mode)))
       ((equal line "--all") (ngit--die "fatal: not a rev '--all'"))
       (t
        (let* ((caret (string-prefix-p "^" line))
               (rev (if caret (substring line 1) line))
               (hex (condition-case nil
                        (ngit-rev-parse repo rev)
                        (error (ngit--die "fatal: bad revision '%s'" line)))))
          (if (if negative-mode (not caret) caret)
              (push hex negative)
            (push hex positive))))))
    (when (and (not all) (or positive negative))
      (ngit-pack--check-revision-metadata repo))
    (let ((oids (ngit-pack-reachable
                 repo positive (and negative (ngit-pack--revision-exclusions repo positive negative sparse)))))
      (ngit-pack--check-selected-graph repo oids)
      oids)))

(defun ngit-cmd-pack-objects (repo args)
  (let ((ngit--replace-disabled t) (stdout nil) (revs nil) (all nil) (window 10) (depth 50)
        (thin nil) (unpacked nil) (filter nil) (include-tag nil)
        (non-empty nil) (no-reuse-delta nil)
        (sparse (ngit-config-bool repo "pack.useSparse" t)) base)
    (while args
      (let ((a (pop args)))
        (cond ((string= a "--stdout") (setq stdout t))
              ((string= a "--revs") (setq revs t))
              ((string= a "--all") (setq all t))
              ((string= a "--sparse") (setq sparse t))
              ((string= a "--no-sparse") (setq sparse nil))
              ((string= a "-q") nil)
              ((string= a "--thin") (setq thin t))
              ((member a '("--unpacked" "--incremental")) (setq unpacked t))
              ((string= a "--include-tag") (setq include-tag t))
              ((equal a "--non-empty") (setq non-empty t))
              ((equal a "--no-reuse-delta") (setq no-reuse-delta t))
              ((member a '("--local" "--keep-true-parents" "--delta-base-offset")) nil)
              ((string-prefix-p "--filter=" a) (setq filter (substring a 9)))
              ((string= a "--filter")
               (setq filter (or (pop args)
                                (ngit--die-with 129 "error: option '--filter' requires a value"))))
              ((string-prefix-p "--window=" a) (setq window (string-to-number (substring a 9))))
              ((string= a "--window") (setq window (string-to-number (pop args))))
              ((string-prefix-p "--depth=" a) (setq depth (string-to-number (substring a 8))))
              ((string= a "--depth") (setq depth (string-to-number (pop args))))
              ((string-prefix-p "-" a) (ngit--die "fatal: unsupported pack-objects option %s" a))
              (base (ngit--die "fatal: too many pack base names"))
              (t (setq base a)))))
    (unless (or stdout base) (ngit--die "fatal: pack-objects requires a base name or --stdout"))
    (when (and thin (not stdout))
      (ngit--die "fatal: --thin cannot be used to build an indexable pack"))
    (let* ((lines (ngit-pack--stdin-lines))
           ;; --all names all refs for the revision walker even when the
           ;; redundant --revs spelling is omitted; unreachable objects are
           ;; not selected.
           (oids (if (or revs all) (ngit-pack--revision-set repo lines all sparse) lines))
           (_ (when unpacked
                (setq oids (seq-remove (lambda (oid)
                                         (ngit--find-packed repo (ngit-unhex oid)))
                                       oids))))
           (_ (when include-tag
                (let ((selected (make-hash-table :test 'equal)) tags)
                  (dolist (oid oids) (puthash oid t selected))
                  (dolist (ref (ngit-list-refs repo))
                    (when (string-prefix-p "refs/tags/" (car ref))
                      (let ((obj (condition-case nil
                                     (ngit-read-object repo (ngit-unhex (nth 1 ref)))
                                   (error nil))))
                        (when (and obj (eq (car obj) 'tag)
                                   (gethash (ngit-peel repo (nth 1 ref) nil) selected))
                          (push (nth 1 ref) tags)))))
                  (setq oids (append oids (nreverse tags))))))
           (_ (when filter
                (require 'ngit-filter-spec)
                (setq oids
                      (car (ngit-filter-spec-apply
                            repo oids nil (ngit-filter-spec-parse filter))))))
           (prefix (or base (make-temp-file "ngit-pack-stdout-")))
           (_ (when (and stdout (file-exists-p prefix)) (ngit-delete-file prefix)))
           (hex (unless (and non-empty (null oids))
                  (let ((ngit-pack--no-reuse-objects (and no-reuse-delta (ngit-pack-small-store-p repo))))
                    (ngit-pack-write repo oids prefix window depth nil
                                     (and stdout 'temporary)))))
           (path (concat prefix "-" hex ".pack")))
      (unless (or stdout (null hex))
        (ngit-pack--write-reverse-index repo (concat prefix "-" hex ".idx")))
      (if (null hex)
          nil
        (if stdout
          (unwind-protect
              (ngit-pack--copy-range path 1 0 (ngit-native-file-size path))
            (ngit-delete-file path)
            (let ((idx (concat prefix "-" hex ".idx")))
              (when (file-exists-p idx) (ngit-delete-file idx))))
          (ngit--emit hex "\n")))
      0)))

(defun ngit-pack--keep (pack message &optional mode)
  "Create PACK's keep marker, returning non-nil if it was created."
  (when message
    (let ((path (concat (file-name-sans-extension pack) ".keep")))
      (condition-case nil
          (progn
            (ngit-write-file path (if (string-empty-p message) "" (concat message "\n"))
                             t nil (or mode #o444))
            t)
        (file-already-exists nil)))))

(defun ngit-pack--open-named-input (path name)
  "Create the explicit destination of an index-pack stdin operation."
  (let ((fd (ngit-native-fd-open path
                                 (logior ngit-pack--o-wronly ngit-pack--o-creat
                                         ngit-pack--o-cloexec #o200)
                                 (ngit-native-creation-mode #o444))))
    (when (< fd 0)
      (ngit--die "fatal: unable to create '%s': %s" name
                 (pcase fd
                   (-2 "No such file or directory")
                   (-13 "Permission denied")
                   (-17 "File exists")
                   (-21 "Is a directory")
                   (_ (format "error %d" (- fd))))))
    fd))

(defun ngit-cmd-index-pack (repo args &optional input-fd)
  (when (member "-h" args)
    (ngit-native-write-stderr ngit-pack--index-pack-usage)
    (ngit--die-with 129 ""))
  (let ((stdin nil) (fix-thin nil)
        (rev-index (or (not input-fd) (ngit-config-bool repo "pack.writeReverseIndex" t)))
        (keep-message nil)
        (max-input-size nil) strict path index-output)
    (while args
      (let ((a (pop args)))
        (cond ((string= a "--")
             (ngit-native-write-stderr ngit-pack--index-pack-usage)
             (ngit--die-with 129 ""))
            ((string= a "-o")
             (when (or index-output (null args))
               (ngit-native-write-stderr ngit-pack--index-pack-usage)
               (ngit--die-with 129 ""))
             (setq index-output (pop args)))
            ((string= a "--stdin") (setq stdin t))
            ((string= a "--keep") (setq keep-message ""))
            ((string-prefix-p "--keep=" a) (setq keep-message (substring a 7)))
            ((and (string-prefix-p "--" a) (string-prefix-p a "--fix-thin"))
             (setq fix-thin t))
            ((string-prefix-p "--max-input-size=" a)
             (setq max-input-size (string-to-number (substring a 17))))
            ((string= a "--max-input-size")
             (setq max-input-size (string-to-number (or (pop args) "0"))))
            ((member a '("-v" "--verbose")) nil)
            ((member a '("--no-rev-index" "--rev-index"))
             (setq rev-index (string= a "--rev-index")))
            ((equal a "--strict") (setq strict t))
            ((string-prefix-p "-" a)
             (ngit-native-write-stderr ngit-pack--index-pack-usage)
             (ngit--die-with 129 ""))
            (path (ngit--die "fatal: too many pack files"))
            (t (setq path a)))))
    (when (and fix-thin (not stdin))
      (ngit-native-write-stderr ngit-pack--index-pack-usage)
      (ngit--die-with 129 ""))
    (unless (or stdin path) (ngit--die "fatal: index-pack requires a pack file"))
    (when (and path (or (null index-output) keep-message)
               (not (string-suffix-p ".pack" path)))
      (ngit--die "fatal: packfile name '%s' does not end with '.pack'" path))
    (when (and index-output rev-index (not (string-suffix-p ".idx" index-output)))
      (ngit--die "fatal: packfile name '%s' does not end with '.idx'" index-output))
    (when (and path (null index-output))
      (setq index-output (concat (substring path 0 -5) ".idx")))
    (when (and strict repo (ngit-config-bool repo "core.multiPackIndex" t))
      (ngit--midx-table repo))
    (if stdin
        (let* ((top (ngit-repo-toplevel repo))
               ;; Git's index-pack uses a local .git directory when invoked
               ;; from below a worktree root, even though repository discovery
               ;; found the parent worktree for object validation.
               (dir (if (and top
                             (not (equal (file-name-as-directory top)
                                         (file-name-as-directory default-directory))))
                        (expand-file-name ".git/objects/pack/" default-directory)
                      (expand-file-name "objects/pack/" (ngit-repo-commondir repo))))
               (_ (unless path (ngit-repo-make-directory repo dir)))
               (tmp (if path (expand-file-name path)
                      (expand-file-name (concat "pack-tmp-" (number-to-string (emacs-pid))) dir)))
               (ngit-pack--index-staged-input (unless path tmp))
               (tmp-idx (concat tmp ".ngit-idx-" (number-to-string (emacs-pid))))
               (fd (if path (ngit-pack--open-named-input tmp path)
                     (ngit-pack--open-output tmp))))
          (unwind-protect
              (progn
                (ngit-pack--copy-stdin-raw fd input-fd)
                (ngit-native-fd-close fd) (setq fd nil)
                (when fix-thin
                  (let ((ngit-pack--index-input-limit max-input-size))
                    (ngit-pack--fix-thin tmp repo)))
                ;; Validate and build the index entirely under temporary
                ;; names before publishing either file.
                (let* ((result
                        (condition-case failure
                            (let ((ngit-pack--index-input-limit (and (not fix-thin) max-input-size)))
                              (ngit-pack--index-pack tmp tmp-idx repo strict))
                          (error
                           (let ((message (error-message-string failure)))
                             (if (string-match-p "inflate of .* failed (zlib -5)"
                                                 message)
                                 (if ngit-native--last-inflate-at-eof
                                     (ngit--die "fatal: early EOF")
                                   (ngit--die
                                    "fatal: pack has bad object at offset %d: inflate returned -5"
                                    (or ngit-pack--last-entry-offset 0)))
                               (if (string-match-p "inflate of .* failed (zlib -3)"
                                                   message)
                                   (if ngit-native--last-inflate-message
                                       (progn
                                         (ngit-native-write-stderr
                                          (format "error: inflate: data stream error (%s)\n"
                                                  ngit-native--last-inflate-message))
                                         (ngit--die
                                          "fatal: pack has bad object at offset %d: inflate returned -3"
                                          (or ngit-pack--last-entry-offset 0)))
                                     (ngit--die "fatal: early EOF"))
                                 (signal (car failure) (cdr failure))))))))
                       (hex (car result))
                       (pack (if path tmp (expand-file-name (concat "pack-" hex ".pack") dir)))
                       (idx (if index-output (expand-file-name index-output)
                              (expand-file-name (concat "pack-" hex ".idx") dir)))
                       (shared (ngit-repo-shared-mode repo)))
                  (when (or shared input-fd)
                    (dolist (file (list tmp tmp-idx))
                      (set-file-modes file (ngit-native-creation-mode #o444))
                      (when shared (ngit--adjust-shared-permissions file shared))))
                  (unless (file-directory-p (file-name-directory idx))
                    (ngit--die "fatal: unable to create '%s': No such file or directory" index-output))
                  (unless path
                    (if (file-exists-p pack) (ngit-delete-file tmp) (ngit-rename-file tmp pack)))
                  (if index-output
                      (ngit-rename-file tmp-idx idx t)
                    ;; A repository pack already has its canonical index. Keep
                    ;; that file and its metadata when another writer won.
                    (condition-case nil
                        (ngit-rename-file tmp-idx idx)
                      (file-already-exists nil)))
                  (when rev-index
                    (ngit-pack--write-reverse-index repo idx t
                                                    (and input-fd (ngit-native-creation-mode #o444))))
                  (ngit--emit (if (ngit-pack--keep pack keep-message
                                                 (and input-fd (ngit-native-creation-mode #o666)))
                                  "keep\t" "pack\t")
                              hex "\n")))
            (when fd (ngit-native-fd-close fd))
            (when (and (not path) (file-exists-p tmp)) (ngit-delete-file tmp))
            (when (file-exists-p tmp-idx) (ngit-delete-file tmp-idx))))
      (let ((idx (expand-file-name index-output)))
        (unless (file-directory-p (file-name-directory idx))
          (ngit--die "fatal: unable to create '%s': No such file or directory" index-output))
        (let ((ngit-pack--index-input-limit max-input-size))
          (let ((result (ngit-pack--index-pack (expand-file-name path) idx repo strict)))
            (when rev-index (ngit-pack--write-reverse-index repo idx t))
            (ngit-pack--keep (expand-file-name path) keep-message)
            (ngit--emit (car result) "\n")))))
    0))

(defun ngit-pack--plural (n)
  (if (= n 1) "object" "objects"))

(defun ngit-cmd-verify-pack (_repo args)
  ;; Match parse_options() and verify_pack_file() in builtin/verify-pack.c.
  (let ((verbose nil) (stat-only nil)
        (repo-format ngit-hash-name)
        (object-format nil) (end-options nil) (status 0) files)
    (while args
      (let ((a (car args)))
      (setq args (cdr args))
      (cond (end-options (push a files))
            ((string= a "--") (setq end-options t))
            ((or (string= a "-v") (string= a "--verbose")) (setq verbose t))
            ((and (string-prefix-p "-" a) (not (string-prefix-p "--" a))
                  (> (length a) 2))
             (let ((shorts (substring a 1)))
               (while (> (length shorts) 0)
                 (pcase (aref shorts 0)
                   (?v (setq verbose t))
                   (?s (setq stat-only t))
                   (_ (ngit--die "fatal: unsupported verify-pack option -%c" (aref shorts 0))))
                 (setq shorts (substring shorts 1)))))
            ((or (string= a "-s") (string= a "--stat-only")) (setq stat-only t))
            ((or (string= a "--no-verbose") (string= a "--no-stat-only"))
             (if (string= a "--no-verbose") (setq verbose nil) (setq stat-only nil)))
            ((string-prefix-p "--object-format=" a)
             (setq object-format (substring a (length "--object-format="))))
            ((string= a "--object-format")
             (unless args (ngit--die "fatal: option '--object-format' requires a value"))
             (setq object-format (car args) args (cdr args)))
            ((string= a "--no-object-format") (setq object-format nil))
            ((string-prefix-p "-" a) (ngit--die "fatal: unsupported verify-pack option %s" a))
            (t (push a files)))))
    (setq object-format (or object-format repo-format))
    (unless (member object-format '("sha1" "sha256"))
      (ngit--die "fatal: unknown hash algorithm '%s'" object-format))
    (dolist (arg (nreverse files))
      (let* ((base (cond ((string-suffix-p ".idx" arg) (substring arg 0 -4))
                         ((string-suffix-p ".pack" arg) (substring arg 0 -5))
                         (t arg)))
             (display-pack (concat base ".pack"))
             (display-index (concat base ".idx"))
             (idx (expand-file-name display-index))
             (pack (expand-file-name display-pack))
             (missing (cond ((not (file-exists-p pack)) "pack file")
                            ((not (file-exists-p idx)) "pack idx file for"))))
        (if missing
            (progn
              (ngit-native-write-stderr
               (format "fatal: Cannot open existing %s '%s'\n" missing display-index))
              (when (or verbose stat-only) (ngit--emit display-pack ": bad\n"))
              (setq status 1))
          (let ((records (ngit-pack--scan pack object-format))
                (non 0) (chains (make-hash-table :test 'eql)) (max-depth 0))
            (when (string-suffix-p ".idx" idx)
              (let* ((hash-width (ngit-pack--hash-width object-format))
                     (sum (ngit-native-read-bytes pack (- (ngit-native-file-size pack) hash-width)
                                                  hash-width))
                     index)
                (dolist (r records)
                  (push (vector (aref r 8) (aref r 11) (aref r 0)) index))
                (unless (string= (ngit--read-file idx)
                                 (ngit-pack--idx-bytes index sum object-format))
                  (error "fatal: pack index %s is corrupt" idx))))
            (when (or verbose stat-only)
              (dolist (r records)
                (let ((depth (aref r 9)))
                  (when (and verbose (not stat-only))
                    (ngit--emit (ngit-hex (aref r 8)) " "
                                (format "%-6s %d %d %d" (symbol-name (aref r 6))
                                        (if (> depth 0) (aref r 3) (length (aref r 7)))
                                        (- (aref r 1) (aref r 0)) (aref r 0)))
                    (if (> depth 0)
                        (ngit--emit " " (number-to-string depth) " "
                                    (ngit-hex (aref r 10)) "\n")
                      (ngit--emit "\n")))
                  (if (> depth 0)
                      (progn
                        (puthash depth (1+ (or (gethash depth chains) 0)) chains)
                        (setq max-depth (max max-depth depth)))
                    (setq non (1+ non)))))
              (when records
                (ngit--emit "non delta: " (number-to-string non) " " (ngit-pack--plural non) "\n")
                (let ((d 1))
                  (while (<= d max-depth)
                    (let ((n (gethash d chains)))
                      (when n (ngit--emit "chain length = " (number-to-string d) ": "
                                          (number-to-string n) " " (ngit-pack--plural n) "\n")))
                    (setq d (1+ d))))))
            (when (and verbose (not stat-only)) (ngit--emit display-pack ": ok\n"))))))
    status))

(provide 'ngit-pack)

;;; ngit-pack.el ends here
