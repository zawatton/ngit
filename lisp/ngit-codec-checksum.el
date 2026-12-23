;;; ngit-codec-checksum.el --- native Git checksums -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ngit-native)
(require 'ngit-codec-cache)

(declare-function ptr-call "ext:nelisp")
(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-read-u32 "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function ptr-write-u32 "ext:nelisp")
(declare-function ptr-write-u8 "ext:nelisp")

(cl-defstruct (ngit-codec-checksum--sha1
               (:constructor ngit-codec-checksum--make-sha1))
  owner address kernel (length 0) digest)

(defvar ngit-codec-checksum--crc-table nil)

(defun ngit-codec-checksum--kernel (name)
  (ngit-codec-cache-address name 'ngit-codec-checksum-source
                            'ngit-codec-checksum--program))

(defun ngit-codec-checksum--range (address length)
  (unless (and (integerp address) (integerp length) (>= length 0)
               (if (= length 0) (>= address 0) (> address 0)))
    (error "ngit: invalid checksum byte range")))

(defun ngit-codec-checksum-sha1-create ()
  "Allocate a streaming SHA-1 context.  Release it after use."
  (let* ((kernel (ngit-codec-checksum--kernel 'ngitSha1Blocks))
         (owner (nl-ffi-memory-allocate 480))
         (address (nl-ffi-memory-address owner)))
    ;; Layout: 32 bytes of state, 320 bytes of schedule, 128 bytes of padding.
    (ptr-write-u32 address 0 #x67452301)
    (ptr-write-u32 address 4 #xefcdab89)
    (ptr-write-u32 address 8 #x98badcfe)
    (ptr-write-u32 address 12 #x10325476)
    (ptr-write-u32 address 16 #xc3d2e1f0)
    (ngit-codec-checksum--make-sha1 :owner owner :address address :kernel kernel)))

(defun ngit-codec-checksum--blocks (kernel state source length)
  (unless (= 0 (ptr-call kernel state (+ state 32) source length 32 320))
    (error "ngit: invalid SHA-1 buffer lengths")))

(defun ngit-codec-checksum-sha1-update (context address length)
  "Feed LENGTH bytes from native ADDRESS to CONTEXT."
  (ngit-codec-checksum--range address length)
  (unless (and (ngit-codec-checksum--sha1-owner context)
               (not (ngit-codec-checksum--sha1-digest context)))
    (error "ngit: SHA-1 context is closed"))
  (let* ((state (ngit-codec-checksum--sha1-address context))
         (kernel (ngit-codec-checksum--sha1-kernel context))
         (tail (+ state 352))
         (offset (logand (ngit-codec-checksum--sha1-length context) 63))
         (total (+ (ngit-codec-checksum--sha1-length context) length)))
    (when (>= total (ash 1 61))
      (error "ngit: SHA-1 message length exceeds its 64-bit bit count"))
    (when (and (> offset 0) (> length 0))
      (let ((count (min length (- 64 offset))))
        (ptr-write-bytes (+ tail offset) (ptr-read-bytes address count))
        (when (= (+ offset count) 64)
          (ngit-codec-checksum--blocks kernel state tail 64))
        (setq address (+ address count) length (- length count))))
    (let ((blocks (- length (logand length 63))))
      (when (> blocks 0)
        (ngit-codec-checksum--blocks kernel state address blocks))
      (when (< blocks length)
        (ptr-write-bytes tail (ptr-read-bytes (+ address blocks) (- length blocks)))))
    (setf (ngit-codec-checksum--sha1-length context) total))
  context)

(defun ngit-codec-checksum-sha1-final (context)
  "Finalize CONTEXT and return a raw 20-byte SHA-1 digest."
  (or (ngit-codec-checksum--sha1-digest context)
      (progn
        (unless (ngit-codec-checksum--sha1-owner context)
          (error "ngit: SHA-1 context is closed"))
        (let* ((state (ngit-codec-checksum--sha1-address context))
               (tail (+ state 352))
               (total (ngit-codec-checksum--sha1-length context))
               (offset (logand total 63))
               (size (if (< offset 56) 64 128)))
          (ptr-write-bytes (+ tail offset) (make-string (- size offset) 0))
          (ptr-write-u8 tail offset 128)
          (dotimes (i 8)
            (ptr-write-u8 tail (- size 1 i)
                          (logand 255 (ash total (- 3 (* 8 i))))))
          (ngit-codec-checksum--blocks (ngit-codec-checksum--sha1-kernel context)
                                       state tail size)
          (dotimes (i 5)
            (let ((word (ptr-read-u32 state (* i 4))))
              (dotimes (j 4)
                (ptr-write-u8 tail (+ (* i 4) j)
                              (logand 255 (ash word (* -8 (- 3 j))))))))
          (setf (ngit-codec-checksum--sha1-digest context)
                (ptr-read-bytes tail 20))))))

(defun ngit-codec-checksum-sha1-release (context)
  "Release the native memory owned by CONTEXT."
  (let ((owner (ngit-codec-checksum--sha1-owner context)))
    (when owner
      (nl-ffi-memory-release owner)
      (setf (ngit-codec-checksum--sha1-owner context) nil))))

(defun ngit-codec-checksum-sha1 (address length)
  "Return the raw SHA-1 digest of LENGTH bytes at ADDRESS."
  (let ((context (ngit-codec-checksum-sha1-create)))
    (unwind-protect
        (progn
          (ngit-codec-checksum-sha1-update context address length)
          (ngit-codec-checksum-sha1-final context))
      (ngit-codec-checksum-sha1-release context))))

(defun ngit-codec-checksum--crc-table ()
  (unless ngit-codec-checksum--crc-table
    (let* ((owner (nl-ffi-memory-allocate 4096))
           (table (nl-ffi-memory-address owner)))
      (dotimes (i 256)
        (let ((crc i))
          (dotimes (_ 8)
            (setq crc (logxor (ash crc -1)
                              (if (= (logand crc 1) 0) 0 #xedb88320))))
          (ptr-write-u32 table (* i 4) crc)))
      (dotimes (i 768)
        (let ((crc (ptr-read-u32 table (* i 4))))
          (ptr-write-u32 table (* (+ i 256) 4)
                         (logxor (ash crc -8)
                                 (ptr-read-u32 table (* 4 (logand crc 255)))))))
      (setq ngit-codec-checksum--crc-table owner)))
  (nl-ffi-memory-address ngit-codec-checksum--crc-table))

(defun ngit-codec-checksum-crc32 (address length &optional crc)
  "Return IEEE CRC32 of LENGTH bytes at ADDRESS, starting with CRC or zero."
  (ngit-codec-checksum--range address length)
  (when (and crc (not (and (integerp crc) (<= 0 crc #xffffffff))))
    (error "ngit: invalid initial CRC32"))
  (let ((result (ptr-call (ngit-codec-checksum--kernel 'ngitCrc32)
                          address length (or crc 0) (ngit-codec-checksum--crc-table)
                          4096 0)))
    (when (< result 0) (error "ngit: invalid CRC32 buffer lengths"))
    result))

(defun ngit-codec-checksum-adler32 (address length &optional adler)
  "Return Adler-32 of LENGTH bytes at ADDRESS, starting with ADLER or one."
  (ngit-codec-checksum--range address length)
  (when (and adler (not (and (integerp adler) (<= 0 adler #xffffffff))))
    (error "ngit: invalid initial Adler-32"))
  (ptr-call (ngit-codec-checksum--kernel 'ngitAdler32) address length (or adler 1) 0 0 0))

(provide 'ngit-codec-checksum)
;;; ngit-codec-checksum.el ends here
