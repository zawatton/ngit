;;; nl-deflate.el --- Deflate, zlib and gzip data in memory  -*- lexical-binding: t; -*-

;; Version: 0.1.0

;;; Commentary:

;; Compress and decompress unibyte strings without starting a program and
;; without zlib.  The work is done by x86-64 machine code that NeLisp's own
;; compiler made from Lisp (`nl-deflate-code'), so this needs NeLisp on
;; x86-64 Linux; elsewhere `nl-deflate-available-p' is nil and every other
;; function signals `nl-deflate-error'.

;;; Code:

(declare-function ptr-call "ext:nelisp")
(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-read-u32 "ext:nelisp")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function ptr-write-u32 "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")
(declare-function syscall-direct "ext:nelisp")

(define-error 'nl-deflate-error "Deflate error")

(defvar nl-deflate-code nil "Machine code, see nl-deflate-code.el.")

(defconst nl-deflate--deflate-table-size 133216)
(defconst nl-deflate--deflate-scratch-size 1056892)
(defconst nl-deflate--inflate-scratch-size 2896)
(defconst nl-deflate-max-output (ash 1 30)
  "Largest number of bytes that `nl-deflate-decompress' returns by default.")

(defvar nl-deflate--state nil
  "(PID ENTRIES CRC-TABLE DEFLATE-TABLE) of this process, or nil.")

;;;; Memory

(defun nl-deflate--allocate (size)
  "Address of SIZE bytes of zeroed memory."
  (let ((address (syscall-direct 9 0 (max size 1) 3 #x22 -1 0)))
    (unless (> address 0) (signal 'nl-deflate-error (list "Cannot allocate memory" size)))
    address))

(defun nl-deflate--release (address size)
  "Give back the SIZE bytes at ADDRESS."
  (syscall-direct 11 address (max size 1) 0 0 0 0))

(defmacro nl-deflate--with-memory (bindings &rest body)
  "Run BODY with each (VAR SIZE) of BINDINGS bound to the address of new memory."
  (declare (indent 1) (debug ((&rest (symbolp form)) body)))
  (if (null bindings) (macroexp-progn body)
    (let ((size (make-symbol "size")))
      `(let* ((,size ,(nth 1 (car bindings)))
              (,(caar bindings) (nl-deflate--allocate ,size)))
         (unwind-protect (nl-deflate--with-memory ,(cdr bindings) ,@body)
           (nl-deflate--release ,(caar bindings) ,size))))))

;;;; Code and tables

(defun nl-deflate-available-p ()
  "Whether this process can run the machine code."
  (and (fboundp 'ptr-call) (fboundp 'syscall-direct)
       (eq system-type 'gnu/linux)
       (string-prefix-p "x86_64" system-configuration)))

(defun nl-deflate--publish (unit)
  "Make the code UNIT executable; return its (NAME . ADDRESS) entries."
  (let* ((code (base64-decode-string (nth 1 unit)))
         (size (length code))
         (address (nl-deflate--allocate size)))
    (ptr-write-bytes address code)
    ;; Never writable and executable at once.
    (unless (= 0 (syscall-direct 10 address size 5 0 0 0))
      (nl-deflate--release address size)
      (signal 'nl-deflate-error (list "Cannot make memory executable")))
    (mapcar (lambda (e) (cons (car e) (+ address (cdr e)))) (nth 2 unit))))

(defun nl-deflate--start ()
  "State for this process, made on the first use and after a fork."
  (unless (nl-deflate-available-p)
    (signal 'nl-deflate-error (list "NeLisp on x86-64 Linux is needed")))
  (unless (eql (car nl-deflate--state) (emacs-pid))
    (require 'nl-deflate-code)
    (setq nl-deflate--state
          (list (emacs-pid) (apply #'append (mapcar #'nl-deflate--publish nl-deflate-code))
                nil nil)))
  nl-deflate--state)

(defun nl-deflate--entry (name)
  "Address of the machine code function NAME."
  (or (cdr (assq name (nth 1 (nl-deflate--start))))
      (signal 'nl-deflate-error (list "No such code" name))))

(defun nl-deflate--make-crc-table ()
  "Address of the four CRC-32 tables."
  (let ((table (nl-deflate--allocate 4096)))
    (dotimes (i 256)
      (let ((crc i))
        (dotimes (_ 8)
          (setq crc (logxor (ash crc -1) (if (= (logand crc 1) 0) 0 #xedb88320))))
        (ptr-write-u32 table (* i 4) crc)))
    (dotimes (i 768)
      (let ((crc (ptr-read-u32 table (* i 4))))
        (ptr-write-u32 table (* (+ i 256) 4)
                       (logxor (ash crc -8) (ptr-read-u32 table (* 4 (logand crc 255)))))))
    table))

(defun nl-deflate--reverse (code width)
  "The low WIDTH bits of CODE in reverse order."
  (let ((out 0))
    (dotimes (_ width)
      (setq out (+ (* out 2) (logand code 1)) code (ash code -1)))
    out))

(defun nl-deflate--make-deflate-table ()
  "Address of the tables of fixed codes that the encoder reads."
  (let ((address (nl-deflate--allocate nl-deflate--deflate-table-size))
        (bases [3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115
                  131 163 195 227 258])
        (index 0) (len 3))
    (dotimes (symbol 257)
      (let* ((width (cond ((< symbol 144) 8) ((< symbol 256) 9) (t 7)))
             (code (cond ((< symbol 144) (+ 48 symbol)) ((< symbol 256) (+ 256 symbol)) (t 0))))
        (ptr-write-u32 address (* 4 symbol)
                       (+ (ash width 18) (nl-deflate--reverse code width)))))
    (while (<= len 258)
      (when (and (< index 28) (>= len (aref bases (1+ index)))) (setq index (1+ index)))
      (let* ((symbol (+ 257 index))
             (width (if (< symbol 280) 7 8))
             (code (if (< symbol 280) (- symbol 256) (- symbol 88)))
             (extra (if (or (< index 8) (= index 28)) 0 (1+ (/ (- index 8) 4)))))
        (ptr-write-u32 address (+ 1028 (* 4 len))
                       (+ (ash index 24) (ash (+ width extra) 18)
                          (ash (- len (aref bases index)) width)
                          (nl-deflate--reverse code width))))
      (setq len (1+ len)))
    (unless (= 0 (ptr-call (nl-deflate--entry 'ngitDeflateInitTables)
                           address nl-deflate--deflate-table-size 0 0 0 0))
      (signal 'nl-deflate-error (list "Bad table size")))
    address))

(defun nl-deflate--table (slot make)
  "Address in SLOT of the state, from MAKE on the first use."
  (let ((state (nl-deflate--start)))
    (or (nth slot state) (setf (nth slot state) (funcall make)))))

;;;; Bytes

(defun nl-deflate--check (bytes)
  "Signal unless the code can run and BYTES is a string of bytes."
  (nl-deflate--start)
  (unless (and (stringp bytes) (not (multibyte-string-p bytes)))
    (signal 'wrong-type-argument (list 'unibyte-string-p bytes))))

(defun nl-deflate--le32 (n)
  "N as four bytes, the lowest first."
  (unibyte-string (logand n 255) (logand (ash n -8) 255)
                  (logand (ash n -16) 255) (logand (ash n -24) 255)))

(defun nl-deflate--u32 (bytes at)
  "Number in the four BYTES from AT, the lowest first."
  (logior (aref bytes at) (ash (aref bytes (+ at 1)) 8)
          (ash (aref bytes (+ at 2)) 16) (ash (aref bytes (+ at 3)) 24)))

(defun nl-deflate-crc32 (bytes &optional crc)
  "CRC-32 of the unibyte string BYTES, going on from CRC (default 0)."
  (nl-deflate--check bytes)
  (nl-deflate--with-memory ((source (length bytes)))
    (ptr-write-bytes source bytes)
    (ptr-call (nl-deflate--entry 'ngitCrc32) source (length bytes) (or crc 0)
              (nl-deflate--table 2 #'nl-deflate--make-crc-table) 4096 0)))

(defun nl-deflate-adler32 (bytes &optional adler)
  "Adler-32 of the unibyte string BYTES, going on from ADLER (default 1)."
  (nl-deflate--check bytes)
  (nl-deflate--with-memory ((source (length bytes)))
    (ptr-write-bytes source bytes)
    (ptr-call (nl-deflate--entry 'ngitAdler32) source (length bytes) (or adler 1) 0 0 0)))

;;;; Compression

(defun nl-deflate--zlib (bytes level)
  "Zlib stream of BYTES at LEVEL."
  (let* ((size (length bytes))
         (capacity (+ size (/ size 4) 1024))
         (options (if (= level 0) (ash 8 4)
                    (+ level (ash nl-deflate--deflate-scratch-size 4)
                       (ash nl-deflate--deflate-table-size 28)))))
    (nl-deflate--with-memory ((source size) (dest capacity)
                              (scratch nl-deflate--deflate-scratch-size))
      (ptr-write-bytes source bytes)
      (unless (= level 0)
        (ptr-write-u64 scratch 0 (nl-deflate--table 3 #'nl-deflate--make-deflate-table)))
      (let ((n (ptr-call (nl-deflate--entry 'ngitDeflateKernel)
                         source size dest capacity options scratch)))
        (when (< n 0) (signal 'nl-deflate-error (list "Cannot compress" n)))
        (ptr-read-bytes dest n)))))

(defun nl-deflate-compress (bytes &optional format level)
  "Compress the unibyte string BYTES.
FORMAT is `zlib' (the default), `gzip' or `raw' (no header or checksum).
LEVEL is 0 (stored) to 9, by default 6."
  (nl-deflate--check bytes)
  (let ((format (or format 'zlib)) (level (or level 6)))
    (unless (memq format '(zlib gzip raw)) (signal 'nl-deflate-error (list "Unknown format" format)))
    (unless (and (integerp level) (<= 0 level 9)) (signal 'args-out-of-range (list level 0 9)))
    (let ((zlib (nl-deflate--zlib bytes level)))
      (if (eq format 'zlib) zlib
        (let ((raw (substring zlib 2 -4)))
          (if (eq format 'raw) raw
            (concat (unibyte-string #x1f #x8b 8 0 0 0 0 0 0 3) raw
                    (nl-deflate--le32 (nl-deflate-crc32 bytes))
                    (nl-deflate--le32 (logand (length bytes) #xffffffff)))))))))

;;;; Decompression

(defun nl-deflate--inflate (bytes start raw limit)
  "Decompress BYTES from START; return (OUTPUT . END).
RAW is non-nil for data without zlib header.  Signal above LIMIT bytes."
  (let* ((size (- (length bytes) start))
         (capacity (min limit (max 4096 (* 4 size))))
         (result nil))
    (nl-deflate--with-memory ((source size) (work nl-deflate--inflate-scratch-size))
      (ptr-write-bytes source (if (= start 0) bytes (substring bytes start)))
      (while (not result)
        (nl-deflate--with-memory ((dest capacity))
          (let ((status (ptr-call (nl-deflate--entry 'ngitInflateKernel)
                                  source size dest capacity work
                                  (+ (* 2 nl-deflate--inflate-scratch-size) (if raw 1 0)))))
            (cond ((= status 0)
                   (setq result (cons (ptr-read-bytes dest (ptr-read-u64 work 8))
                                      (+ start (ptr-read-u64 work 0)))))
                  ((/= status -5) (signal 'nl-deflate-error (list "Damaged data")))
                  ((>= capacity limit) (signal 'nl-deflate-error (list "Output too large" limit))))))
        (setq capacity (min limit (* 4 capacity)))))
    result))

(defun nl-deflate--gzip-start (bytes start)
  "Index of the compressed data of the gzip member at START of BYTES."
  (let ((n (length bytes)) (at (+ start 10)))
    (unless (and (<= (+ start 18) n) (= (aref bytes start) #x1f)
                 (= (aref bytes (+ start 1)) #x8b) (= (aref bytes (+ start 2)) 8)
                 (= 0 (logand (aref bytes (+ start 3)) #xe0)))
      (signal 'nl-deflate-error (list "Not gzip data")))
    (let ((flags (aref bytes (+ start 3))))
      (when (/= 0 (logand flags 4))
        (setq at (+ at 2 (aref bytes at) (ash (aref bytes (1+ at)) 8))))
      ;; File name and comment.
      (dolist (bit '(8 16))
        (when (/= 0 (logand flags bit))
          (let ((end (and (< at n) (string-search "\0" bytes at))))
            (unless end (signal 'nl-deflate-error (list "Damaged data")))
            (setq at (1+ end)))))
      (when (/= 0 (logand flags 2)) (setq at (+ at 2)))
      (when (> at (- n 8)) (signal 'nl-deflate-error (list "Damaged data")))
      at)))

(defun nl-deflate--gunzip (bytes limit)
  "Decompress the gzip members of BYTES, at most LIMIT bytes."
  (let ((start 0) (n (length bytes)) out)
    (while (< start n)
      (let* ((r (nl-deflate--inflate bytes (nl-deflate--gzip-start bytes start) t limit))
             (data (car r)) (end (cdr r)))
        (unless (and (<= (+ end 8) n)
                     (= (nl-deflate--u32 bytes end) (nl-deflate-crc32 data))
                     (= (nl-deflate--u32 bytes (+ end 4)) (logand (length data) #xffffffff)))
          (signal 'nl-deflate-error (list "Checksum does not match")))
        (setq limit (- limit (length data)) start (+ end 8))
        (push data out)))
    (unless out (signal 'nl-deflate-error (list "Not gzip data")))
    (apply #'concat (nreverse out))))

(defun nl-deflate-decompress (bytes &optional format limit)
  "Decompress the unibyte string BYTES, which must hold nothing else.
FORMAT is as for `nl-deflate-compress'; gzip data may have several members.
Signal `nl-deflate-error' for damaged data, and for more than LIMIT bytes of
output (default `nl-deflate-max-output').  Raw data has no checksum."
  (nl-deflate--check bytes)
  (let ((format (or format 'zlib)) (limit (or limit nl-deflate-max-output)))
    (cond
     ((eq format 'gzip) (nl-deflate--gunzip bytes limit))
     ((memq format '(zlib raw))
      (let ((r (nl-deflate--inflate bytes 0 (eq format 'raw) limit)))
        (unless (= (cdr r) (length bytes))
          (signal 'nl-deflate-error (list "Data after the end" (cdr r))))
        (car r)))
     (t (signal 'nl-deflate-error (list "Unknown format" format))))))

(provide 'nl-deflate)

;;; nl-deflate.el ends here
