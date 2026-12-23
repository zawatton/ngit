;;; ngit-codec-deflate.el --- native zlib encoder -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ngit-codec-cache)
(declare-function ptr-call "ext:nelisp" (address arg0 arg1 arg2 arg3 arg4 arg5))
(declare-function ptr-write-u32 "ext:nelisp" (address offset value))
(declare-function ptr-write-u64 "ext:nelisp" (address offset value))

(defvar ngit-codec-deflate--table nil)
(defconst ngit-codec-deflate--table-size (+ 133140 (* 4 19)))
(defconst ngit-codec-deflate--scratch-size (+ 8 524288 262144 262144 1264 1264 3584 1268))

(defun ngit-codec-deflate--reverse (code width)
  (let ((reverse-code 0))
    (dotimes (_ width)
      (setq reverse-code (+ (* reverse-code 2) (logand code 1))
            code (ash code -1)))
    reverse-code))

(defun ngit-codec-deflate--make-table ()
  (let* ((owner (nl-ffi-memory-allocate ngit-codec-deflate--table-size))
         (address (nl-ffi-memory-address owner))
         ready)
    (unwind-protect
        (progn
          (dotimes (symbol 257)
            (let* ((width (if (< symbol 144) 8 (if (< symbol 256) 9 7)))
                   (code (if (< symbol 144) (+ 48 symbol)
                           (if (< symbol 256) (+ 256 symbol) 0))))
              (ptr-write-u32 address (* 4 symbol)
                             (+ (ash width 18) (ngit-codec-deflate--reverse code width)))))
          (let ((bases [3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258])
                (index 0))
            (cl-loop for len from 3 to 258 do
                     (when (and (< index 28) (>= len (aref bases (1+ index))))
                       (setq index (1+ index)))
                     (let* ((symbol (+ 257 index))
                            (width (if (< symbol 280) 7 8))
                            (code (if (< symbol 280) (- symbol 256) (- symbol 88)))
                            (extra (if (or (< index 8) (= index 28)) 0 (1+ (/ (- index 8) 4)))))
                       (ptr-write-u32 address (+ 1028 (* 4 len))
                                      (+ (ash index 24) (ash (+ width extra) 18)
                                         (ash (- len (aref bases index)) width)
                                         (ngit-codec-deflate--reverse code width))))))
          (let ((entry (ngit-codec-cache-address 'ngitDeflateInitTables
                                                 'ngit-codec-deflate-source
                                                 'ngit-codec-deflate--program)))
            (unless (= 0 (ptr-call entry address ngit-codec-deflate--table-size 0 0 0 0))
              (error "ngit: invalid deflate table length")))
          (setq ready t)
          owner)
      (unless ready (nl-ffi-memory-release owner)))))

(defun ngit-codec-deflate (source source-length dest dest-cap level)
  "Encode SOURCE into DEST and return (STATUS . PRODUCED)."
  (if (or (not (integerp source-length)) (< source-length 0)
          (not (integerp dest-cap)) (< dest-cap 0)
          (not (integerp level)) (< level -1) (> level 9))
      (cons -2 0)
    (let* ((entry (ngit-codec-cache-address 'ngitDeflateKernel
                                            'ngit-codec-deflate-source
                                            'ngit-codec-deflate--program))
           (scratch-size (if (= level 0) 8 ngit-codec-deflate--scratch-size))
           (scratch (nl-ffi-memory-allocate scratch-size))
           (options (+ (if (= level -1) 6 level) (ash scratch-size 4)
                       (if (= level 0) 0 (ash ngit-codec-deflate--table-size 28))))
           (scratch-address (nl-ffi-memory-address scratch))
           (code 0))
      (unwind-protect
          (progn
            (unless (= level 0)
              (unless ngit-codec-deflate--table
                (setq ngit-codec-deflate--table (ngit-codec-deflate--make-table)))
              (ptr-write-u64 scratch-address 0 (nl-ffi-memory-address ngit-codec-deflate--table)))
            (setq code (ptr-call entry source source-length dest dest-cap
                                 options scratch-address))
            (if (< code 0) (cons code 0) (cons 0 code)))
        (nl-ffi-memory-release scratch)))))

(provide 'ngit-codec-deflate)
;;; ngit-codec-deflate.el ends here
