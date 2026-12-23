;;; ngit-codec-inflate.el --- Native zlib and raw DEFLATE decompression -*- lexical-binding: t; -*-

(require 'ngit-codec-cache)

(declare-function ptr-call "ext:nelisp"
                  (address arg1 arg2 arg3 arg4 arg5 arg6))
(declare-function ptr-read-u64 "ext:nelisp" (address offset))
(declare-function ptr-write-u64 "ext:nelisp" (address offset value))

(defconst ngit-codec-inflate--scratch-size 2896)
(defconst ngit-codec-inflate--stream-size 34736)

(defun ngit-codec-inflate (source source-length dest dest-cap &optional raw)
  "Inflate SOURCE into DEST and return (STATUS CONSUMED PRODUCED).
SOURCE and DEST are native addresses for buffers of SOURCE-LENGTH and DEST-CAP
bytes.  RAW selects bare DEFLATE.  Status -5 indicates a full output buffer,
with the decoded prefix available in DEST.  Status -3 indicates invalid input."
  (let ((kernel (ngit-codec-cache-address 'ngitInflateKernel
                                         'ngit-codec-inflate-source
                                         'ngit-codec-inflate--program))
        (scratch (nl-ffi-memory-allocate ngit-codec-inflate--scratch-size)))
    (unwind-protect
        (let* ((work (nl-ffi-memory-address scratch))
               (status (ptr-call kernel source source-length dest dest-cap work
                                 (+ (* 2 ngit-codec-inflate--scratch-size) (if raw 1 0)))))
          (when (= status -2) (error "ngit: invalid inflate buffer lengths"))
          (list status (ptr-read-u64 work 0) (ptr-read-u64 work 8)))
      (nl-ffi-memory-release scratch))))

(defun ngit-codec-inflate-stream-open (&optional raw)
  "Allocate a DEFLATE stream, with zlib framing unless RAW is non-nil."
  (let* ((stream (nl-ffi-memory-allocate ngit-codec-inflate--stream-size))
         (state (nl-ffi-memory-address stream)))
    (ptr-write-u64 state 1872 (if raw 1 0))
    (ptr-write-u64 state 1880 0)
    (ptr-write-u64 state 1888 0)
    (ptr-write-u64 state 1896 (if raw 1 0))
    (ptr-write-u64 state 1904 0)
    (ptr-write-u64 state 1912 32768)
    (ptr-write-u64 state 1920 0)
    (ptr-write-u64 state 1928 0)
    (ptr-write-u64 state 1936 0)
    (ptr-write-u64 state 1944 0)
    (ptr-write-u64 state 1952 1)
    (ptr-write-u64 state 1960 0)
    stream))

(defun ngit-codec-inflate-stream-feed (stream source source-length dest dest-cap)
  "Feed STREAM from SOURCE into DEST and return (STATUS CONSUMED PRODUCED).
The addresses and lengths describe just this call's input and output.  Status
0 ends the stream, -3 reports malformed data, and -5 requests more output space.
Status 1 requests more input.  Retain the unconsumed suffix and append the next
bytes before feeding again.  Output buffers may be disjoint."
  (let* ((kernel (ngit-codec-cache-address 'ngitInflateStream
                                          'ngit-codec-inflate-source
                                          'ngit-codec-inflate--program))
         (state (nl-ffi-memory-address stream))
         (status (ptr-call kernel source source-length dest dest-cap state
                           (+ (* 2 ngit-codec-inflate--stream-size)
                              (ptr-read-u64 state 1872)))))
    (when (= status -2) (error "ngit: invalid inflate stream buffer lengths"))
    (list status (ptr-read-u64 state 0) (ptr-read-u64 state 8))))

(defun ngit-codec-inflate-stream-close (stream)
  "Release native storage owned by STREAM."
  (nl-ffi-memory-release stream))

(provide 'ngit-codec-inflate)
;;; ngit-codec-inflate.el ends here
