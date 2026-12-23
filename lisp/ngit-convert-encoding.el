;;; ngit-convert-encoding.el --- Work tree encodings -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-charset)
(require 'ngit-worktree)

(defconst ngit-convert-encoding--unicode
  '(("UTF16" 2 nil required) ("UTF16LE" 2 t nil) ("UTF16BE" 2 nil nil)
    ("UTF16LE-BOM" 2 t optional) ("UTF16BE-BOM" 2 nil optional)
    ("UTF32" 4 nil required) ("UTF32LE" 4 t nil) ("UTF32BE" 4 nil nil)))

(defvar ngit-convert-encoding--encoders (make-hash-table :test 'eq))

(defun ngit-convert-encoding--unit (bytes at width little)
  (let ((value 0))
    (dotimes (i width)
      (setq value (+ (ash value 8)
                     (aref bytes (+ at (if little (- width i 1) i))))))
    value))

(defun ngit-convert-encoding--bytes (value width little)
  (let (bytes)
    (dotimes (_ width)
      (push (logand value 255) bytes)
      (setq value (ash value -8)))
    (apply #'unibyte-string (if little (nreverse bytes) bytes))))

(defun ngit-convert-encoding--ucs-decode (data width little start)
  (let ((size (length data)) chars (valid t))
    (when (= (% (- size start) width) 0)
      (while (and valid (< start size))
        (let ((char (ngit-convert-encoding--unit data start width little)))
          (setq start (+ start width))
          (when (and (= width 2) (<= #xd800 char #xdbff) (< start size))
            (let ((low (ngit-convert-encoding--unit data start width little)))
              (when (<= #xdc00 low #xdfff)
                (setq char (+ #x10000 (ash (- char #xd800) 10) (- low #xdc00))
                      start (+ start width)))))
          (if (or (<= #xd800 char #xdfff) (> char #x10ffff))
              (setq valid nil)
            (push char chars))))
      (when valid (encode-coding-string (concat (nreverse chars)) 'utf-8)))))

(defun ngit-convert-encoding--utf8 (data)
  "Decode strict UTF-8 DATA or return nil."
  (let ((i 0) (size (length data)) (valid t))
    (while (and valid (< i size))
      (let* ((head (aref data i))
             (tail (cond ((< head 128) 0) ((<= #xc2 head #xdf) 1)
                         ((<= #xe0 head #xef) 2) ((<= #xf0 head #xf4) 3)))
             (value (and tail (logand head (ash 127 (- tail))))))
        (if (or (null tail) (>= (+ i tail) size)) (setq valid nil)
          (dotimes (_ tail)
            (setq i (1+ i))
            (let ((byte (aref data i)))
              (unless (<= #x80 byte #xbf) (setq valid nil))
              (setq value (+ (ash value 6) (logand byte 63)))))
          (setq valid (and valid (>= value (aref [0 128 2048 65536] tail))
                           (<= value #x10ffff) (not (<= #xd800 value #xdfff)))))
        (setq i (1+ i))))
    (when valid (decode-coding-string data 'utf-8))))

(defun ngit-convert-encoding--ucs-encode (chars width little bom)
  (let ((parts (and bom (list (ngit-convert-encoding--bytes #xfeff width little)))))
    (dotimes (i (length chars))
      (let ((char (aref chars i)))
        (when (and (= width 2) (> char #xffff))
          (push (ngit-convert-encoding--bytes
                 (+ #xd800 (ash (- char #x10000) -10)) width little) parts)
          (setq char (+ #xdc00 (logand (- char #x10000) #x3ff))))
        (push (ngit-convert-encoding--bytes char width little) parts)))
    (apply #'concat (nreverse parts))))

(defconst ngit-convert-encoding--aliases
  '(("SJIS" (#x5c . #x5c) (#x7e . #x7e)
     (#xffe0 . #x8191) (#xffe1 . #x8192) (#xffe2 . #x81ca))
    ("CP932" (#xa2 . #x8191) (#xa3 . #x8192) (#xa5 . #x5c) (#xac . #x81ca)
     (#x2014 . #x815c) (#x2016 . #x8161) (#x203e . #x7e) (#x2212 . #x817c) (#x301c . #x8160))
    ("EUC-JP" (#xa5 . #x5c) (#x203e . #x7e))
    ("EUC-JP-MS" (#xa2 . #xa1f1) (#xa3 . #xa1f2) (#xa5 . #x5c) (#xa6 . #x8fa2c3)
     (#xac . #xa2cc) (#x2014 . #xa1bd) (#x2016 . #xa1c2) (#x203e . #x7e)
     (#x2116 . #xade2) (#x2212 . #xa1dd) (#x301c . #xa1c1))
    ("BIG5" (#x5341 . #xa451) (#x5345 . #xa4ca))
    ("BIG5HKSCS" (#x2550 . #xf9f9) (#x255e . #xf9e9) (#x2561 . #xf9eb) (#x256a . #xf9ea)
     (#x256d . #xf9fa) (#x256e . #xf9fb) (#x256f . #xf9fd) (#x2570 . #xf9fc))
    ("EUC-KR" (#x20a9 . #xa3dc)))
  "Encoding aliases and preferred bytes where iconv uses a different inverse.")

(defun ngit-convert-encoding--canonical-name (name)
  (let ((name (upcase name)))
    (or (cadr (seq-find (lambda (entry) (member name (cdr entry))) ngit-charset-names))
        name)))

(defun ngit-convert-encoding--index-row (map row first &optional ibm-extension)
  (dotimes (i (length row))
    (let* ((char (aref row i))
           (prior (gethash char map)))
      (when (and (/= char #xfffd)
                 (or (null prior) (and ibm-extension (<= #xed40 prior #xeefc))))
        (puthash char (+ first i) map)))))

(defun ngit-convert-encoding--inverse (decoder name)
  (or (gethash decoder ngit-convert-encoding--encoders)
      (let* ((map (make-hash-table :test 'eql))
             (low (aref decoder 0)) (high (aref decoder 1))
             (least (aref decoder 2)) (rows (aref decoder 3)) (rows3 (aref decoder 4))
             (canonical (ngit-convert-encoding--canonical-name name))
             (cp932 (equal canonical "CP932")))
        (dotimes (i 128)
          (let* ((entry (assq i low)) (char (if entry (cdr entry) i)))
            (when char (puthash char i map))))
        (when high (ngit-convert-encoding--index-row map high 128))
        (dotimes (i 128)
          (let ((row (and rows (aref rows i))) (row3 (and rows3 (aref rows3 i))))
            (when row
              (ngit-convert-encoding--index-row map row (+ (ash (+ i 128) 8) least)
                                               (and cp932 (>= i (- #xfa 128)))))
            (when row3
              (ngit-convert-encoding--index-row map row3 (+ #x8f0000 (ash (+ i 128) 8) least)))))
        (dolist (alias (cdr (assoc canonical ngit-convert-encoding--aliases)))
          (puthash (car alias) (cdr alias) map))
        (puthash decoder map ngit-convert-encoding--encoders))))

(defun ngit-convert-encoding--four-index (ranges char)
  (let ((index (and (>= char #x10000) (+ 189000 (- char #x10000)))))
    (while (and (null index) (cdr ranges))
      (let ((range (pop ranges)))
        (when (and (cdr range) (<= 0 (- char (cdr range)) (1- (- (caar ranges) (car range)))))
          (setq index (+ (car range) (- char (cdr range)))))))
    index))

(defun ngit-convert-encoding--table-encode (data chars name)
  (let ((decoder (ngit-charset--decoder name)))
    (cond
     ((eq decoder 'ascii) (ngit-charset-to-utf8 data name))
     ((vectorp decoder)
      (let ((map (ngit-convert-encoding--inverse decoder name))
            (ranges (aref decoder 5)) (extra (aref decoder 6))
            (i 0) (valid t) parts)
        (while (and valid (< i (length chars)))
          (let* ((char (aref chars i))
                 (pair (and extra (< (1+ i) (length chars))
                            (seq-find (lambda (entry)
                                        (and (= (aref (cdr entry) 0) char)
                                             (= (aref (cdr entry) 1) (aref chars (1+ i)))))
                                      extra)))
                 (code (if pair (car pair) (gethash char map)))
                 (four (and (null code) ranges
                            (ngit-convert-encoding--four-index ranges char))))
            (cond
             (code
              (push (ngit-convert-encoding--bytes code (cond ((< code 256) 1)
                                                            ((< code 65536) 2) (t 3)) nil) parts))
             (four
              (push (unibyte-string (+ #x81 (/ four 12600)) (+ #x30 (% (/ four 1260) 10))
                                    (+ #x81 (% (/ four 10) 126)) (+ #x30 (% four 10))) parts))
             (t (setq valid nil)))
            (setq i (+ i (if pair 2 1)))))
        (when valid (apply #'concat (nreverse parts))))))))

(defun ngit-convert-encoding--bom-error (path name width present write)
  (let ((generic (format "UTF-%d" (* width 8))))
    (ngit-native-write-stderr
     (if present
         (format "hint: The file '%s' contains a byte order mark (BOM). Please use %s as working-tree-encoding.\n"
                 path generic)
       (format "hint: The file '%s' is missing a byte order mark (BOM). Please use %sBE or %sLE (depending on the byte order) as working-tree-encoding.\n"
               path generic generic)))
    (let ((message (format "BOM is %s in '%s' if encoded as %s"
                           (if present "prohibited" "required") path name)))
      (if write (ngit--die "fatal: %s" message)
        (ngit-native-write-stderr (concat "error: " message "\n"))))))

(defun ngit-convert-encoding--decode (data name unicode path write)
  (if (null unicode)
      (unless (consp (ngit-charset--decoder name)) (ngit-charset-to-utf8 data name))
    (let* ((width (nth 1 unicode)) (little (nth 2 unicode)) (mode (nth 3 unicode))
           (be (string-prefix-p (ngit-convert-encoding--bytes #xfeff width nil) data))
           (le (string-prefix-p (ngit-convert-encoding--bytes #xfeff width t) data)))
      (cond
       ;; Git converts into UTF-16BE-BOM but rejects it as a source.
       ((and (eq mode 'optional) (not little)) nil)
       ((and (eq mode 'required) (not (or be le)))
        (ngit-convert-encoding--bom-error path name width nil write)
        'bom-error)
       ((and (null mode) (or be le))
        (ngit-convert-encoding--bom-error path name width t write)
        'bom-error)
       (t
        (ngit-convert-encoding--ucs-decode
         data width (if (and mode (or be le)) le little)
         (if (and mode (or be le)) width 0)))))))

(defun ngit-convert-encoding--encode (data name unicode)
  (let ((chars (ngit-convert-encoding--utf8 data)))
    (when chars
      (if unicode
          (let ((mode (nth 3 unicode)))
            (ngit-convert-encoding--ucs-encode
             chars (nth 1 unicode) (or (eq mode 'required) (nth 2 unicode)) mode))
        (ngit-convert-encoding--table-encode data chars name)))))

(defun ngit-convert-encoding (repo path data name clean write)
  "Convert DATA between UTF-8 and NAME, reporting Git's diagnostics."
  (let ((key (upcase name)))
    (when (string-prefix-p "UTF-" key) (setq key (concat "UTF" (substring key 4))))
    (if (or (string= key "UTF8") (string= name "") (string= data "")) data
      (let* ((unicode (assoc key ngit-convert-encoding--unicode))
             (converted (if clean
                            (ngit-convert-encoding--decode data name unicode path write)
                          (ngit-convert-encoding--encode data name unicode))))
        (cond
         ((eq converted 'bom-error) data)
         ((null converted)
          (let ((message (format "failed to encode '%s' from %s to %s" path
                                 (if clean name "UTF-8") (if clean "UTF-8" name))))
            (if write (ngit--die "fatal: %s" message)
              (ngit-native-write-stderr (concat "error: " message "\n"))
              data)))
         (t
          (when (and clean write
                     (let ((value (or (ngit-config-get repo "core.checkroundtripencoding") "SHIFT-JIS")))
                       (and (stringp value)
                            (member (upcase name) (split-string (upcase value) "[, \t]+" t))))
                     (not (equal data (ngit-convert-encoding--encode converted name unicode))))
            (ngit--die "fatal: encoding '%s' from %s to UTF-8 and back is not the same" path name))
          converted))))))

(provide 'ngit-convert-encoding)
;;; ngit-convert-encoding.el ends here
