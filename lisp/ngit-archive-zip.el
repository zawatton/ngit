;;; ngit-archive-zip.el --- Native deflate archive formats -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'ngit-native)
(require 'ngit-pack)
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ptr-read-bytes "ext:nelisp" (address size))
(declare-function ptr-write-bytes "ext:nelisp" (address bytes))

(defun ngit-archive-zip--le (width value)
  (let ((bytes (make-string width 0)))
    (dotimes (i width)
      (aset bytes i (logand 255 (ash value (* -8 i)))))
    bytes))

(defun ngit-archive-zip--words (&rest values)
  (mapconcat (lambda (value) (ngit-archive-zip--le 2 value)) values ""))

(defun ngit-archive-zip--longs (&rest values)
  (mapconcat (lambda (value) (ngit-archive-zip--le 4 value)) values ""))

(defun ngit-archive-zip--deflate (bytes level)
  "Compress BYTES as raw deflate using the built-in zlib backend."
  (let* ((size (length bytes))
         (capacity (+ size (ash size -12) (ash size -14) 64))
         (source (ngit-native--buffer-address 0 (max size 1)))
         (output (ngit-native--buffer-address 1 capacity)))
    (ptr-write-bytes source bytes)
    (let ((written (ngit-native-deflate-pointer source size output capacity level)))
      ;; The backend returns a zlib stream with a two-byte header and Adler-32.
      (ptr-read-bytes (+ output 2) (- written 6)))))

(defun ngit-archive-gzip (write level producer)
  "Write gzip members formed from bounded chunks supplied by PRODUCER."
  (let ((limit (* 1024 1024)) (size 0) parts)
    (cl-labels
        ((flush ()
           (when (> size 0)
             (let ((raw (apply #'concat (nreverse parts))))
               (funcall write (unibyte-string #x1f #x8b 8 0 0 0 0 0
                                              (cond ((= level 9) 2) ((= level 1) 4) (t 0)) 3))
               (funcall write (ngit-archive-zip--deflate raw level))
               (funcall write (ngit-archive-zip--longs (ngit-pack--crc-bytes raw) size)))
             (setq size 0 parts nil))))
      (funcall producer
               (lambda (bytes)
                 (let ((at 0) (end (length bytes)))
                   (while (< at end)
                     (let ((next (min end (+ at (- limit size)))))
                       (push (if (and (= at 0) (= next end)) bytes (substring bytes at next)) parts)
                       (setq size (+ size (- next at)) at next)
                       (when (= size limit) (flush)))))))
      (flush))))

(defun ngit-archive-zip--dos-time (stamp)
  (pcase-let ((`(,second ,minute ,hour ,day ,month ,year . ,_) (decode-time stamp)))
    (ngit-archive-zip--words
     (logior (ash hour 11) (ash minute 5) (ash second -1))
     (logior (ash (- year 1980) 9) (ash month 5) day))))

(defun ngit-archive-zip--central-entry (host fields internal external offset path extra)
  "Construct one central directory entry, adding a ZIP64 offset if needed."
  (let ((zip64 (> offset #xffffffff)))
    (when zip64
      (setq extra (concat extra (ngit-archive-zip--words 1 8)
                          (ngit-archive-zip--le 8 offset))
            fields (concat (ngit-archive-zip--words 45)
                           (substring fields 2 -2)
                           (ngit-archive-zip--words (length extra)))))
    (concat "PK\1\2" (ngit-archive-zip--words host) fields
            (ngit-archive-zip--words 0 0 internal)
            (ngit-archive-zip--longs external (min #xffffffff offset)) path extra)))

(defun ngit-archive-zip--end (count size offset comment)
  "Return ZIP end records for COUNT members and the central directory extent."
  (concat
   (when (or (> count #xffff) (> size #xffffffff) (> offset #xffffffff))
     (concat "PK\6\6" (ngit-archive-zip--le 8 44)
             (ngit-archive-zip--words 0 45)
             (ngit-archive-zip--longs 0 0)
             (mapconcat (lambda (value) (ngit-archive-zip--le 8 value))
                        (list count count size offset) "")
             "PK\6\7" (ngit-archive-zip--longs 0)
             (ngit-archive-zip--le 8 (+ offset size))
             (ngit-archive-zip--longs 1)))
   "PK\5\6" (ngit-archive-zip--words 0 0 (min count #xffff) (min count #xffff))
   (ngit-archive-zip--longs (min size #xffffffff) (min offset #xffffffff))
   (ngit-archive-zip--words (length comment)) comment))

(defun ngit-archive-zip (write stamp commit level entries)
  "Write a ZIP stream plus its central directory to WRITE."
  (let ((extra (concat "UT\5\0\1" (ngit-archive-zip--longs stamp)))
        (dos-time (ngit-archive-zip--dos-time stamp))
        (offset 0) (count 0) directory)
    (funcall
     entries
     (lambda (path mode _oid data)
       (let* ((dir (memq mode '(#o40000 #o160000)))
              (symlink (= mode #o120000))
              (data (or data ""))
              (size (length data))
              (_ (when (or (> (length path) #xffff) (> size #xffffffff))
                   (ngit--die "fatal: ZIP archive member exceeds the supported size")))
              (crc (if dir 0 (ngit-pack--crc-bytes data)))
              (compressed (and (not symlink) (> size 0) (/= level 0)
                               (ngit-archive-zip--deflate data level)))
              (deflated (and compressed (< (length compressed) size)))
              (payload (if deflated compressed data))
              (host (if (and (not dir) (/= mode #o100644)) #x317 0))
              (external (cond (dir 16) (symlink (ash #o120777 16)) ((/= host 0) (ash mode 16)) (t 0)))
              (flags (if (and (string-match-p "[\200-\377]" path)
                              (equal path (encode-coding-string (decode-coding-string path 'utf-8) 'utf-8)))
                         #x800 0))
              (internal (if (or dir (string-match-p "\0" (substring data 0 (min size 8000)))) 0 1))
              (fields (concat (ngit-archive-zip--words 10 flags (if deflated 8 0)) dos-time
                              (ngit-archive-zip--longs crc (length payload) size)
                              (ngit-archive-zip--words (length path) (length extra))))
              (local (concat "PK\3\4" fields path extra)))
         (funcall write local)
         (unless dir (funcall write payload))
         (push (ngit-archive-zip--central-entry host fields internal external offset path extra)
               directory)
         (setq offset (+ offset (length local) (length payload))
               count (1+ count)))))
    (let ((size 0) (comment (or commit "")))
      (dolist (entry (nreverse directory))
        (funcall write entry)
        (setq size (+ size (length entry))))
      (funcall write (ngit-archive-zip--end count size offset comment)))))

(provide 'ngit-archive-zip)
;;; ngit-archive-zip.el ends here
