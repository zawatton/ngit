;;; ngit-transport-index.el --- bounded-memory received-pack indexing -*- lexical-binding: t; -*-

;;; Commentary:

;; The inspection scanner intentionally retains every inflated object.  A
;; received clone pack can be much larger than the Lisp heap, so this indexer
;; retains only compact metadata and object names.  Delta bases are inflated
;; on demand and held in a cache bounded by both entries and bytes.  OFS
;; workers walk descendants while their parent is live, avoiding repeated
;; reconstruction when a delta chain exceeds the cache.

;;; Code:

(require 'ngit-pack)
(require 'ngit-transport-delta)
(require 'ngit-transport-memory
         (expand-file-name "ngit-transport-memory.el"
                           (file-name-directory
                            (or (and (boundp 'byte-compile-current-file)
                                     byte-compile-current-file)
                                load-file-name buffer-file-name))))

(defconst ngit-transport-index--cache-count 512)
(defconst ngit-transport-index--cache-bytes (* 1024 1024 1024))
(defconst ngit-transport-index--cache-object-limit (* 128 1024 1024))
(defconst ngit-transport-index--native-threshold (* 1024 1024))
(defconst ngit-transport-index--sys-mmap 9)
(defconst ngit-transport-index--sys-munmap 11)
(defconst ngit-transport-index--prot-read 1)
(defconst ngit-transport-index--map-private 2)

;; Records are [OFF END STORED SIZE DATA-AT BASE TYPE OID CRC DEPTH CHILDREN
;; ROOT/WORKER FOREST-WEIGHT].
(defvar ngit-transport-index-types nil
  "When a hash table, `ngit-transport-index-pack' maps binary names to types.")
(defvar ngit-transport-index--path nil)
(defvar ngit-transport-index--by-offset nil)
(defvar ngit-transport-index--by-oid nil)
(defvar ngit-transport-index--cache nil)
(defvar ngit-transport-index--cache-order nil)
(defvar ngit-transport-index--cache-tail nil)
(defvar ngit-transport-index--cached-count 0)
(defvar ngit-transport-index--cache-size 0)
(defvar ngit-transport-index--map-address nil)
(defvar ngit-transport-index--map-size nil)
(defvar ngit-transport-index--inflated-id nil)
(defvar ngit-transport-index--workers 8)
(defvar ngit-transport-index--parallel-threshold 1500
  "Minimum object count for resolving deltas in worker processes.")
(defvar ngit-transport-index--kernel-threshold 16384
  "Minimum object count that pays for compiling the delta kernel.")

(defun ngit-transport-index--single-thread-p ()
  (= (length (directory-files
              (concat "/proc/" (number-to-string (emacs-pid)) "/task")
              nil "\\`[0-9]")) 1))

(declare-function ngit-diff-parallel--cpus "ngit-diff-parallel" ())
(declare-function nl-ffi--dlsym "ext:nelisp" (handle name))
(declare-function ptr-call "ext:nelisp")

(defun ngit-transport-index--memcpy (destination source count)
  ;; glibc exposes memcpy as an indirect symbol.
  (let ((address (nl-ffi--dlsym 0 "memcpy")))
    (unless (> address 0) (error "ngit: cannot resolve memcpy for pack indexing"))
    (ptr-call address destination source count 0 0 0)))

(defun ngit-transport-index--data-size (data)
  (if (stringp data) (length data) (aref data 2)))

(defun ngit-transport-index--release (data)
  (when (and (vectorp data) (> (aref (aref data 0) 1) 0))
    (nl-ffi-memory-release (aref data 0))))

(defun ngit-transport-index--native-copy (address size)
  (let* ((owner (nl-ffi-memory-allocate size))
         (destination (nl-ffi-memory-address owner)) success)
    (unwind-protect
        (progn
          (if (ngit-windows-p)
              (ngit-win-call "ucrtbase.dll" "memcpy" destination address size)
            (ngit-transport-index--memcpy destination address size))
          (setq success t)
          (vector owner destination size))
      (unless success (nl-ffi-memory-release owner)))))

(defun ngit-transport-index--apply (base delta)
  (let* ((header (ngit--delta-varint delta 0))
         (size (car (ngit--delta-varint delta (cdr header)))))
    (if (and (not (and (boundp 'ngit-transport-kernel--ready)
                       ngit-transport-kernel--ready (> (length delta) 1024)))
             (stringp base)
             (< (length base) ngit-transport-index--native-threshold)
             (< size ngit-transport-index--native-threshold))
        (condition-case nil
            (ngit--apply-delta base delta)
          ;; The data of this error holds the whole object.
          (args-out-of-range (error "fatal: invalid delta in received pack")))
      (let ((temporary nil) result)
        (unwind-protect
            (progn
              (when (stringp base)
                (let* ((owner (nl-ffi-memory-allocate (length base)))
                       (address (nl-ffi-memory-address owner)))
                  (setq temporary (vector owner address (length base)))
                  (ptr-write-bytes address base)
                  (setq base temporary)))
              (setq result (ngit-transport-delta-apply (aref base 1) (aref base 2) delta))
              (if (< (aref result 2) ngit-transport-index--native-threshold)
                  (unwind-protect (ptr-read-bytes (aref result 1) (aref result 2))
                    (ngit-transport-index--release result))
                result))
          (when temporary (ngit-transport-index--release temporary)))))))

(defun ngit-transport-index--cache-get (off)
  (gethash off ngit-transport-index--cache))

(defun ngit-transport-index--cache-put (off data)
  (when (and (> ngit-transport-index--cache-count 0)
             (<= (ngit-transport-index--data-size data)
                 ngit-transport-index--cache-object-limit)
             (<= (ngit-transport-index--data-size data)
                 ngit-transport-index--cache-bytes))
    (unless (gethash off ngit-transport-index--cache)
      (puthash off data ngit-transport-index--cache)
      (let ((cell (list off)))
        (if ngit-transport-index--cache-tail
            (setcdr ngit-transport-index--cache-tail cell)
          (setq ngit-transport-index--cache-order cell))
        (setq ngit-transport-index--cache-tail cell))
      (setq ngit-transport-index--cached-count
            (1+ ngit-transport-index--cached-count))
      (setq ngit-transport-index--cache-size
            (+ ngit-transport-index--cache-size (ngit-transport-index--data-size data))))
    (while (or (> ngit-transport-index--cached-count
                  ngit-transport-index--cache-count)
               (> ngit-transport-index--cache-size
                  ngit-transport-index--cache-bytes))
      (let* ((old (car ngit-transport-index--cache-order))
             (old-data (gethash old ngit-transport-index--cache)))
        (setq ngit-transport-index--cache-size
              (- ngit-transport-index--cache-size (ngit-transport-index--data-size old-data)))
        (ngit-transport-index--release old-data)
        (remhash old ngit-transport-index--cache)
        (setq ngit-transport-index--cached-count
              (1- ngit-transport-index--cached-count))
        (setq ngit-transport-index--cache-order
              (cdr ngit-transport-index--cache-order))
        (unless ngit-transport-index--cache-order
          (setq ngit-transport-index--cache-tail nil)))))
  data)

(defun ngit-transport-index--base (record)
  (if (eq (aref record 2) 'ofs-delta)
      (gethash (aref record 5) ngit-transport-index--by-offset)
    (gethash (aref record 5) ngit-transport-index--by-oid)))

(defun ngit-transport-index--object-id (type data)
  (if (vectorp data)
      (ngit-native-object-id-pointer type (aref data 1) (aref data 2))
    (ngit-native-object-id type data)))

(defun ngit-transport-index--inflate (data-at size &optional direct-type force-data omit-data)
  "Inflate mapped entry at DATA-AT to exactly SIZE bytes.
Return (DATA . CONSUMED-COMPRESSED-BYTES).  When DIRECT-TYPE names a
non-delta object, hash the native output in place and set
`ngit-transport-index--inflated-id'.  Large direct objects return nil DATA."
  (when (or (< data-at 12) (> data-at (- ngit-transport-index--map-size ngit-hash-raw))
            (< size 0) (> size #x7fffffff))
    (error "fatal: malformed pack entry bounds"))
  (let* ((available (- ngit-transport-index--map-size ngit-hash-raw data-at))
         (dst (ngit-native--buffer-address 1 (max 1 size)))
         (result (ngit-native-inflate-pointer
                  (+ ngit-transport-index--map-address data-at) available dst size))
         (rc (car result)))
    (unless (= rc ngit-native--z-ok)
      (error "fatal: pack inflate failed at %d (zlib %d)" data-at rc))
    (unless (= (nth 2 result) size)
      (error "fatal: pack entry inflated size mismatch at %d" data-at))
      (setq ngit-transport-index--inflated-id
            (and direct-type
                 (ngit-native-object-id-pointer direct-type dst size)))
      (cons (and (not omit-data) (or force-data (null direct-type)
                                     (<= size ngit-transport-index--cache-object-limit))
                 (if (and direct-type (>= size ngit-transport-index--native-threshold))
                     (ngit-transport-index--native-copy dst size)
                   (ptr-read-bytes dst size)))
            (nth 1 result))))

(defun ngit-transport-index--header (offset)
  (when (or (< offset 12) (>= offset (- ngit-transport-index--map-size ngit-hash-raw)))
    (error "fatal: truncated pack entry"))
  (ngit-pack--parse-header-bytes
   (ptr-read-bytes (+ ngit-transport-index--map-address offset)
                   (min 64 (- ngit-transport-index--map-size ngit-hash-raw offset)))
   offset))

(defun ngit-transport-index--delta-varint-pointer (address offset size)
  "Read one bounded Git delta varint at ADDRESS+OFFSET within SIZE."
  (let ((value 0) (shift 0) (count 0) byte)
    (while (progn
             (when (or (>= offset size) (>= count 9))
               (error "fatal: malformed pack delta varint"))
             (setq byte (ptr-read-u8 address offset)
                   offset (1+ offset)
                   value (+ value (* (ash 1 shift) (logand byte 127)))
                   shift (+ shift 7)
                   count (1+ count))
             (/= 0 (logand byte 128))))
    (cons value offset)))

(defun ngit-transport-index--delta-output-size (size)
  "Return result size from the delta currently in native inflate buffer 1."
  (let* ((address (nl-ffi-memory-address (aref ngit-native--buffers 1)))
         (base (ngit-transport-index--delta-varint-pointer address 0 size)))
    (car (ngit-transport-index--delta-varint-pointer
          address (cdr base) size))))

(defun ngit-transport-index--materialize (record)
  "Return fully materialized data for resolved RECORD."
  (or (ngit-transport-index--cache-get (aref record 0))
      (let* ((stored (aref record 2))
             (direct (memq stored '(commit tree blob tag)))
             (payload (car (ngit-transport-index--inflate
                            (aref record 4) (aref record 3) (and direct stored) t)))
             (data (if (memq stored '(commit tree blob tag)) payload
                     (let ((base (ngit-transport-index--base record)))
                       (unless (and base (aref base 7))
                         (error "fatal: unresolved %s base" stored))
                       (ngit-transport-index--apply-base base payload)))))
        (ngit-transport-index--cache-put (aref record 0) data))))

(defun ngit-transport-index--apply-base (record delta)
  (let ((data (ngit-transport-index--materialize record)))
    (unwind-protect (ngit-transport-index--apply data delta)
      (unless (eq data (ngit-transport-index--cache-get (aref record 0)))
        (ngit-transport-index--release data)))))

(defun ngit-transport-index--resolve (record &optional payload)
  "Resolve RECORD when its base is known; return non-nil on success."
  (unless (aref record 7)
    (let ((stored (aref record 2)))
      (if (memq stored '(commit tree blob tag))
          (aset record 6 stored)
        (let ((base (ngit-transport-index--base record)))
          ;; OFS bases always precede their delta, so recursive resolution is
          ;; acyclic even when a worker starts in the middle of a pack.
          (when (and base (eq stored 'ofs-delta) (not (aref base 7)))
            (ngit-transport-index--resolve base))
          (when (and base (aref base 7))
            (aset record 6 (aref base 6))
            (aset record 9 (1+ (aref base 9))))))
      (when (aref record 6)
        (let ((data (if payload
                        (if (memq stored '(commit tree blob tag)) payload
                          (ngit-transport-index--apply-base
                           (ngit-transport-index--base record) payload))
                      (ngit-transport-index--materialize record))))
          (unwind-protect
              (progn
                (aset record 7 (ngit-transport-index--object-id (aref record 6) data))
                (puthash (aref record 7) record ngit-transport-index--by-oid)
                (ngit-transport-index--cache-put (aref record 0) data))
            (unless (eq data (ngit-transport-index--cache-get (aref record 0)))
              (ngit-transport-index--release data)))
          t)))))

(defun ngit-transport-index--walk (record base-data type worker)
  "Resolve RECORD and its children assigned to WORKER while DATA stays live."
  ;; Children bypass the eviction cache, so recursive siblings cannot free
  ;; a pinned parent.  Iterate through the last child to bound linear chains.
  (let* ((stored (aref record 2))
         (direct (memq stored '(commit tree blob tag)))
         (payload (and (not direct)
                       (car (ngit-transport-index--inflate
                             (aref record 4) (aref record 3)))))
         (data (if direct (ngit-transport-index--materialize record)
                 (ngit-transport-index--apply base-data payload)))
         (current record) (current-type type) children next parent)
    (unwind-protect
        (while current
          (unless (memq (aref current 2) '(commit tree blob tag))
            (aset current 6 current-type)
            (aset current 9 (1+ (aref (ngit-transport-index--base current) 9))))
          (unless (aref current 7)
            (aset current 7 (ngit-transport-index--object-id (aref current 6) data))
            (puthash (aref current 7) current ngit-transport-index--by-oid))
          (setq children nil)
          (dolist (child (aref current 10))
            (when (eq (aref child 11) worker) (push child children)))
          (while (cdr children)
            (ngit-transport-index--walk
             (car children) data (aref current 6) worker)
            (setq children (cdr children)))
          (if children
              (progn
                (setq next
                      (ngit-transport-index--apply
                       data (car (ngit-transport-index--inflate
                                  (aref (car children) 4)
                                  (aref (car children) 3)))))
                (setq parent data)
                (setq current-type (aref current 6))
                (setq current (car children))
                (setq data next)
                (setq next nil)
                (unless (eq parent
                            (ngit-transport-index--cache-get
                             (aref (ngit-transport-index--base current) 0)))
                  (ngit-transport-index--release parent))
                (setq parent nil))
            (unless (eq data
                        (ngit-transport-index--cache-get (aref current 0)))
              (ngit-transport-index--release data))
            (setq data nil)
            (setq current nil)))
      (when data
        (unless (eq data (ngit-transport-index--cache-get (aref current 0)))
          (ngit-transport-index--release data))))))

(defun ngit-transport-index--walk-worker (records worker)
  "Resolve complete OFS forests assigned to WORKER."
  (dolist (record records)
    (when (and (eq (aref record 11) worker)
               (memq (aref record 2) '(commit tree blob tag))
               (aref record 10))
      (ngit-transport-index--walk record nil (aref record 6) worker))))

(defun ngit-transport-index--memfd ()
  "Return the descriptor of a new file in memory."
  (ngit-native--with-memory (name 16)
    (let ((address (nl-ffi-memory-address name)))
      (ptr-write-bytes address "ngit-index\0")
      (let ((fd (syscall-direct 319 address 1 0 0 0 0)))
        (when (< fd 0) (error "fatal: memfd_create failed (errno %d)" (- fd)))
        fd))))

(defun ngit-transport-index--write-all (fd data)
  (ngit-native--with-memory (memory (max 1 (length data)))
    (let ((address (nl-ffi-memory-address memory)) (at 0) n)
      (ptr-write-bytes address data)
      (while (< at (length data))
        (setq n (ngit-native-fd-write fd (+ address at) (- (length data) at)))
        (unless (> n 0) (error "fatal: cannot write pack index worker result"))
        (setq at (+ at n))))))

(defun ngit-transport-index--parallel (records)
  "Resolve complete OFS forests in bounded fork workers.
Return nil, with no name set, when a worker failed: the serial code then
does the work and reports the error."
  (let* ((loads (make-vector ngit-transport-index--workers 0))
         roots children (status (nl-ffi-memory-allocate 8))
         (profile (equal (getenv "NGIT_PROFILE") "1"))
         (status-address (nl-ffi-memory-address status)) success failed)
    (unwind-protect
        (progn
          (dolist (record records)
            (when (eq (aref record 11) record) (push record roots)))
          (setq roots
                (sort roots (lambda (a b) (> (aref a 12) (aref b 12)))))
          ;; Largest-processing-time-first scheduling keeps every ancestry
          ;; forest intact while balancing expanded bytes and delta work.
          (dolist (root roots)
            (let ((worker 0) (candidate 1))
              (while (< candidate ngit-transport-index--workers)
                (when (< (aref loads candidate) (aref loads worker))
                  (setq worker candidate))
                (setq candidate (1+ candidate)))
              (aset root 11 worker)
              (aset loads worker (+ (aref loads worker) (aref root 12)))))
          (dolist (record records)
            (unless (integerp (aref record 11))
              (aset record 11 (aref (aref record 11) 11))))
          (when profile
            (ngit-native-write-stderr
             (format "profile/transport-forests: %d loads=%S\n"
                     (length roots) loads)))
          (unless (ngit-transport-index--single-thread-p)
            (error "fatal: threaded runtime cannot fork pack index workers"))
          (let ((worker 0))
            (while (< worker ngit-transport-index--workers)
              (let* ((file (ngit-transport-index--memfd))
                     (pid (syscall-direct 57 0 0 0 0 0 0)))
                (when (< pid 0)
                  (ngit-native-fd-close file)
                  (error "fatal: cannot fork pack indexer"))
                (when (= pid 0)
                  (let ((exit-code 1))
                    (unwind-protect
                        (condition-case err
                            (let ((done 0) ids)
                              (ngit-transport-index--walk-worker records worker)
                              (dolist (record records)
                                (when (eq (aref record 11) worker)
                                  (unless (aref record 7)
                                    (error "fatal: unresolved pack delta"))
                                  (push (aref record 7) ids)
                                  (setq done (1+ done))
                                  (when (and profile (= (% done 2000) 0))
                                    (ngit-native-write-stderr
                                     (format "profile/transport-worker %d: %d\n"
                                             worker done)))))
                              (ngit-transport-index--write-all
                               file (apply #'concat (nreverse ids)))
                              (setq exit-code 0))
                          ;; The parent repeats the work and reports.
                          (error (when profile
                                   (ngit-native-write-stderr
                                    (concat (error-message-string err) "\n")))))
                      (syscall-direct 60 exit-code 0 0 0 0 0))))
                (push (vector pid file worker nil) children)
                (setq worker (1+ worker)))))
          (dolist (child children)
            (let ((waited -4))
              (while (= waited -4)
                (setq waited (syscall-direct 61 (aref child 0) status-address 0 0 0 0)))
              (unless (= waited (aref child 0))
                (error "fatal: cannot wait for pack index worker"))
              (aset child 3 t)
              (unless (= (ptr-read-u32 status-address 0) 0) (setq failed t))))
          (dolist (child (and (not failed) children))
            (let ((bytes (ngit--read-file
                          (format "/proc/self/fd/%d" (aref child 1))))
                  (worker (aref child 2)) (position 0))
              (dolist (record records)
                (when (eq (aref record 11) worker)
                  (when (> (+ position ngit-hash-raw) (length bytes))
                    (error "fatal: truncated pack index worker result"))
                  (aset record 7 (substring bytes position (+ position ngit-hash-raw)))
                  (setq position (+ position ngit-hash-raw))))
              (unless (= position (length bytes))
                (error "fatal: invalid pack index worker result"))))
          (setq success t)
          (not failed))
      (dolist (child children)
        (unless (aref child 3)
          (unless success (syscall-direct 62 (aref child 0) 15 0 0 0 0))
          (let ((waited -4))
            (while (= waited -4)
              (setq waited (syscall-direct 61 (aref child 0) status-address 0 0 0 0)))))
        (ngit-native-fd-close (aref child 1)))
      (nl-ffi-memory-release status))))

(defun ngit-transport-index--map-file (fd size)
  "Map SIZE bytes from FD read-only, with platform-specific ownership."
  (if (not (ngit-windows-p))
      (syscall-direct ngit-transport-index--sys-mmap 0 size
                      ngit-transport-index--prot-read
                      ngit-transport-index--map-private fd 0)
    (let* ((handle (ngit-win-call "ucrtbase.dll" "_get_osfhandle" fd))
           (mapping (ngit-win-call "kernel32.dll" "CreateFileMappingW"
                                   handle 0 2 0 0 0)))
      (when (= mapping 0) (error "fatal: cannot create pack mapping"))
      (unwind-protect
          (let ((view (ngit-win-call "kernel32.dll" "MapViewOfFile" mapping 4 0 0 size)))
            (when (= view 0) (error "fatal: cannot map pack"))
            view)
        (ngit-win-call "kernel32.dll" "CloseHandle" mapping)))))

(defun ngit-transport-index--unmap-file (address size)
  (if (ngit-windows-p)
      (unless (/= 0 (ngit-win-call "kernel32.dll" "UnmapViewOfFile" address))
        (error "fatal: cannot unmap pack"))
    (syscall-direct ngit-transport-index--sys-munmap address size 0 0 0 0)))

(defun ngit-transport-index--scan (path)
  "Validate PATH and return compact resolved metadata records."
  (let* ((file-size (ngit-native-file-size path))
         (ngit-transport-index--workers
          (ngit-transport-memory-workers ngit-transport-index--workers))
         (ngit-transport-index--cache-bytes
          (ngit-transport-memory-cache-bytes
           ngit-transport-index--workers ngit-transport-index--cache-bytes))
         (ngit-transport-index--cache-object-limit
          (min ngit-transport-index--cache-object-limit
               ngit-transport-index--cache-bytes))
         (head (ngit-native-read-bytes path 0 12)))
    (unless (and (>= file-size (+ 12 ngit-hash-raw)) (= (length head) 12)
                 (string= (substring head 0 4) "PACK")
                 (= (ngit--be32 head 4) 2))
      (error "fatal: pack is not a version 2 pack file"))
    (let* ((count (ngit--be32 head 8)) (position 12) records
           (prepared (when (and (not (ngit-windows-p))
                                (>= count ngit-transport-index--kernel-threshold)
                                (fboundp 'ngit-transport-kernel-prepare))
                       ;; Without compiler sources the Lisp code applies deltas.
                       (ngit-transport-kernel-prepare)))
           (parallel (and (not (ngit-windows-p))
                          (>= count ngit-transport-index--parallel-threshold)
                          ;; A few huge objects at once could exceed the
                          ;; memory budget.
                          (or (>= count ngit-transport-index--kernel-threshold)
                              (< file-size (* 512 1024 1024)))
                          (progn
                            (require 'ngit-diff-parallel)
                            (setq ngit-transport-index--workers
                                  (min ngit-transport-index--workers
                                       (ngit-diff-parallel--cpus)))
                            (> ngit-transport-index--workers 1))
                          (ngit-transport-index--single-thread-p)))
           (ref-deltas nil)
           (profile (equal (getenv "NGIT_PROFILE") "1"))
           (ngit-transport-index--path path)
           (ngit-transport-index--by-offset (make-hash-table :test 'eql))
           (ngit-transport-index--by-oid (make-hash-table :test 'equal))
           (ngit-transport-index--cache (make-hash-table :test 'eql))
           (ngit-transport-index--cache-order nil)
           (ngit-transport-index--cache-tail nil)
           (ngit-transport-index--cached-count 0)
           (ngit-transport-index--cache-size 0)
           (fd (ngit-native--open path))
           (ngit-transport-index--map-size file-size)
           (ngit-transport-index--map-address
            (ngit-transport-index--map-file fd file-size)))
      (when (< ngit-transport-index--map-address 0)
        (error "fatal: cannot map pack (errno %d)"
               (- ngit-transport-index--map-address)))
      (unwind-protect
          (progn
            (dotimes (_ count)
              (when (and profile (= (% _ 10000) 0))
                (ngit-native-write-stderr
                 (format "profile/transport-index: %d/%d\n" _ count)))
              (let* ((off position) (h (ngit-transport-index--header off))
                     (stored (aref h 0)) (size (aref h 1)) (data-at (aref h 2))
                     (direct (memq stored '(commit tree blob tag)))
                     (inflated (ngit-transport-index--inflate
                                data-at size (and direct stored) nil parallel))
                     (delta-output (and (not direct)
                                        (ngit-transport-index--delta-output-size size)))
                     (direct-id ngit-transport-index--inflated-id)
                     (end (+ data-at (cdr inflated))))
                (when (> end (- file-size ngit-hash-raw)) (error "fatal: truncated pack entry"))
                (let ((record
                       (vector off end stored size data-at (aref h 3) nil nil
                               (ngit-pack--crc-pointer
                                0 (+ ngit-transport-index--map-address off) (- end off))
                               0 nil nil 0)))
                  (push record records)
                  (cond
                   (direct
                    (aset record 11 record)
                    (aset record 12 (+ size 64)))
                   ((eq stored 'ref-delta)
                    ;; REF deltas disable parallel resolution, but remain a
                    ;; valid root for a following OFS-delta chain.
                    (aset record 11 record)
                    (aset record 12 (+ delta-output (* 8 size))))
                   ((eq stored 'ofs-delta)
                    (unless (and (< (aref h 3) off)
                                 (gethash (aref h 3) ngit-transport-index--by-offset))
                      (error "fatal: invalid OFS delta base"))
                    (let ((base (gethash (aref h 3)
                                         ngit-transport-index--by-offset)))
                      (aset base 10 (cons record (aref base 10)))
                      (aset record 11 (aref base 11))
                      (aset (aref record 11) 12
                            (+ (aref (aref record 11) 12)
                               delta-output (* 8 size))))))
                  (puthash off record ngit-transport-index--by-offset)
                  (when (and (eq stored 'ref-delta) (not ref-deltas))
                    (setq ref-deltas t)
                    ;; Workers cannot follow REF deltas.  Resolve in order
                    ;; from here instead of inflating every delta twice.
                    (when parallel
                      (setq parallel nil)
                      (dolist (earlier (reverse (cdr records)))
                        (ngit-transport-index--resolve earlier))))
                  (if direct
                      (progn
                        (aset record 6 stored)
                        (aset record 7 direct-id)
                        (puthash direct-id record ngit-transport-index--by-oid)
                        (when (car inflated)
                          (ngit-transport-index--cache-put off (car inflated))))
                    (unless parallel
                      (ngit-transport-index--resolve record (car inflated)))))
                (setq position end)))
            (setq records (nreverse records))
            (unless (= position (- file-size ngit-hash-raw))
              (error "fatal: pack has junk at the end"))
            (let ((expected (ptr-read-bytes
                             (+ ngit-transport-index--map-address position)
                             ngit-hash-raw))
                  (actual (ngit-pack--sha1-file path position)))
              (unless (string= expected actual)
                (error "fatal: pack checksum mismatch")))
            ;; Ordered deltas were resolved during scanning.  Repeated passes
            ;; handle the uncommon forward REF_DELTA chains.
            (when (and parallel (not ref-deltas))
              (ngit-transport-index--parallel records))
            (let ((left count) (progress t))
              (while (and (> left 0) progress)
                (setq progress nil left 0)
                (dolist (record records)
                  (unless (aref record 7)
                    (setq left (1+ left))
                    (when (ngit-transport-index--resolve record)
                      (setq progress t left (1- left))))))
              (when (> left 0)
                (let ((record nil) (tail records))
                  (while (and tail (not record))
                    (unless (aref (car tail) 7) (setq record (car tail)))
                    (setq tail (cdr tail)))
                  (error "fatal: unresolved %s base %s" (aref record 2)
                         (if (stringp (aref record 5))
                             (ngit-hex (aref record 5)) (aref record 5))))))
            (when ngit-transport-index-types
              ;; Workers do not report delta types.  A base precedes its
              ;; delta here, since REF deltas were resolved in this process.
              (dolist (record records)
                (unless (aref record 6)
                  (aset record 6 (aref (ngit-transport-index--base record) 6)))
                (puthash (aref record 7) (aref record 6)
                         ngit-transport-index-types)))
            records)
        (dolist (offset ngit-transport-index--cache-order)
          (ngit-transport-index--release (gethash offset ngit-transport-index--cache)))
        (ngit-transport-index--unmap-file
         ngit-transport-index--map-address file-size)))))

(defvar ngit-transport-index--observe nil
  "Optional function called with the verified incoming pack records.")

(defun ngit-transport-index-pack (path idx-path)
  "Index received pack PATH at IDX-PATH and return (HEX-SHA . nil)."
  (let* ((records (ngit-transport-index--scan path))
         (file-size (ngit-native-file-size path))
         (sum (ngit-native-read-bytes path (- file-size ngit-hash-raw) ngit-hash-raw))
         index)
    (when ngit-transport-index--observe
      (funcall ngit-transport-index--observe records))
    (dolist (record records)
      (push (vector (aref record 7) (aref record 8) (aref record 0)) index))
    (let ((tmp (concat idx-path ".tmp-" (number-to-string (emacs-pid)))))
      (unwind-protect
          (progn
            (ngit-write-file tmp (ngit-pack--idx-bytes index sum))
            (ngit-rename-file tmp idx-path t))
        (when (file-exists-p tmp) (ngit-delete-file tmp))))
    (cons (ngit-hex sum) nil)))

(provide 'ngit-transport-index)

;;; ngit-transport-index.el ends here
