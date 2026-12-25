;;; ngit-native-codec-stream.el --- streaming codecs -*- lexical-binding: t; -*-

(require 'ngit-native)

(declare-function ptr-call "ext:nelisp")
(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function ptr-write-u8 "ext:nelisp")
(declare-function ptr-write-u32 "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")

(autoload 'ngit-codec-checksum-sha1-create "ngit-codec-checksum")
(autoload 'ngit-codec-checksum-sha1-update "ngit-codec-checksum")
(autoload 'ngit-codec-checksum-sha1-final "ngit-codec-checksum")
(autoload 'ngit-codec-checksum-sha1-release "ngit-codec-checksum")

(defvar ngit-native--sha1-context nil)
(defvar ngit-native--sha1-functions nil)
(defvar ngit-native--gnutls-stream nil)

(defun ngit-native-sha1-stream-open ()
  "Open a stream of the repository's hash.
SHA-1 falls back to the raw kernel if GnuTLS refuses."
  (let ((functions
         (or ngit-native--gnutls-stream
             (setq ngit-native--gnutls-stream
                   (vconcat (mapcar #'ngit-native--codec-address
                                    '("gnutls_hash_init" "gnutls_hash"
                                      "gnutls_hash_output" "gnutls_hash_deinit")))))))
    (or (when (and (> (aref functions 0) 0) (> (aref functions 1) 0)
                   (> (aref functions 2) 0) (> (aref functions 3) 0))
          (let ((slot (ngit-native--buffer-address 3 8)))
            (ptr-write-u64 slot 0 0)
            (when (= 0 (ptr-call (aref functions 0) slot
                                 (if (= ngit-hash-raw 32) 6 3) 0 0 0 0))
              (let ((handle (ptr-read-u64 slot 0)))
                (when (> handle 0) handle)))))
        (if (= ngit-hash-raw 32)
            (error "ngit: SHA-256 packs need GnuTLS")
          (ngit-codec-checksum-sha1-create)))))

(defun ngit-native-sha1-stream-update (stream source length)
  (if (integerp stream)
      (let ((rc (ngit-native--signed-status
                 (ptr-call (aref ngit-native--gnutls-stream 1) stream source length 0 0 0))))
        (unless (= rc 0) (error "ngit: GnuTLS SHA-1 update failed (%d)" rc)))
    (ngit-codec-checksum-sha1-update stream source length)))

(defun ngit-native-sha1-stream-final (stream)
  (if (integerp stream)
      (let ((out (ngit-native--buffer-address 3 32)))
        (ptr-call (aref ngit-native--gnutls-stream 2) stream out 0 0 0 0)
        (ptr-read-bytes out ngit-hash-raw))
    (ngit-codec-checksum-sha1-final stream)))

(defun ngit-native-sha1-stream-close (stream)
  (when stream
    (if (integerp stream)
        (ptr-call (aref ngit-native--gnutls-stream 3) stream 0 0 0 0 0)
      (ngit-codec-checksum-sha1-release stream))))

(defun ngit-native-object-id (type data)
  "Return the binary Git object name of TYPE and unibyte DATA."
  (let ((address (nl-ffi-memory-address (ngit-native--buffer 0 (length data)))))
    (ptr-write-bytes address data)
    (ngit-native-object-id-pointer type address (length data))))

(defun ngit-native-object-id-pointer (type address length)
  "Hash a Git object already held at ADDRESS without copying its payload."
  (if (ngit-windows-p)
      (progn
        (when (= ngit-hash-raw 32)
          (error "ngit: SHA-256 repositories are not supported on Windows"))
        (ngit-native--library-object-id-pointer type address length))
    (let ((context (ngit-native-sha1-stream-open))
          (header (concat (if (symbolp type) (symbol-name type) type) " "
                          (number-to-string length) "\0")))
      (unwind-protect
          (let ((head (ngit-native--buffer-address 3 (length header))))
            (ptr-write-bytes head header)
            (ngit-native-sha1-stream-update context head (length header))
            (ngit-native-sha1-stream-update context address length)
            (ngit-native-sha1-stream-final context))
        (ngit-native-sha1-stream-close context)))))

(defun ngit-native--library-object-id-pointer (type address length)
  "Hash a Git object already held at ADDRESS without copying its payload.
Use an independent SHA_CTX, header and digest allocation: inflate's source,
destination and length buffers remain live throughout this call."
  (unless ngit-native--sha1-context
    ;; OpenSSL's public SHA_CTX occupies 96 bytes.  Reserve 128 for the
    ;; context, then 32 for the digest and 96 for the small object header.
    (setq ngit-native--sha1-context (nl-ffi-memory-allocate 256)
          ngit-native--sha1-functions
          (vector (ngit-native--resolve "SHA1_Init")
                  (ngit-native--resolve "SHA1_Update")
                  (ngit-native--resolve "SHA1_Final")))
    (dotimes (i 3)
      (when (zerop (aref ngit-native--sha1-functions i))
        (error "ngit: missing SHA-1 crypto function"))))
  (let* ((context (nl-ffi-memory-address ngit-native--sha1-context))
         (digest (+ context 128)) (header-address (+ context 160))
         (header (concat (if (symbolp type) (symbol-name type) type) " "
                         (number-to-string length) "\0"))
         (functions ngit-native--sha1-functions))
    (when (> (length header) 96) (error "ngit: invalid object type"))
    (ptr-write-bytes header-address header)
    (unless (and (= 1 (ptr-call (aref functions 0) context 0 0 0 0 0))
                 (= 1 (ptr-call (aref functions 1) context header-address (length header) 0 0 0))
                 (= 1 (ptr-call (aref functions 1) context address length 0 0 0))
                 (= 1 (ptr-call (aref functions 2) digest context 0 0 0 0)))
      (error "ngit: SHA-1 crypto failure"))
    (ptr-read-bytes digest 20)))

(defun ngit-native--inflate-raw-library (source length dest capacity)
  "Inflate bare DEFLATE with the Linux x86-64 z_stream ABI."
  (let ((init (ngit-native--codec-address "inflateInit2_"))
        (inflate (ngit-native--codec-address "inflate"))
        (end (ngit-native--codec-address "inflateEnd"))
        (version (ngit-native--codec-address "zlibVersion")))
    (when (and (> init 0) (> inflate 0) (> end 0) (> version 0)
               (<= length #xffffffff) (<= capacity #xffffffff))
      (let ((stream (ngit-native--buffer-address 2 112)))
        (dotimes (i 14) (ptr-write-u64 stream (* 8 i) 0))
        (ptr-write-u64 stream 0 source)
        (ptr-write-u32 stream 8 length)
        (ptr-write-u64 stream 24 dest)
        (ptr-write-u32 stream 32 capacity)
        (let ((rc (ngit-native--signed-status
                   (ptr-call init stream -15 (ptr-call version 0 0 0 0 0 0) 112 0 0))))
          (unless (= rc 0) (error "ngit: raw inflate initialization failed (%d)" rc)))
        (unwind-protect
            (let ((rc (ngit-native--signed-status (ptr-call inflate stream 4 0 0 0 0))))
              (list (cond ((= rc 1) 0) ((= rc 0) -5) (t rc))
                    (ptr-read-u64 stream 16) (ptr-read-u64 stream 40)))
          (let ((rc (ngit-native--signed-status (ptr-call end stream 0 0 0 0 0))))
            (unless (= rc 0) (error "ngit: raw inflate cleanup failed (%d)" rc))))))))

(provide 'ngit-native-codec-stream)
;;; ngit-native-codec-stream.el ends here
