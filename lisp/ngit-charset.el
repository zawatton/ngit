;;; ngit-charset.el --- Convert mail charsets to UTF-8 -*- lexical-binding: t; -*-

;;; Commentary:

;; The runtime has no tables for charsets other than UTF-8, so ngit brings
;; its own.  tools/gen-charsets.py reads them out of the C library's iconv,
;; the converter git uses: what iconv maps to another character than one may
;; expect (Shift_JIS 5C is a yen sign) or refuses is the same here.
;; Only the tables of the charset in question are loaded.

;;; Code:

(require 'ngit-charset-names)

(defvar ngit-charset--cache nil "Charsets looked up before, as (NAME . DECODER).")

(defconst ngit-charset--ascii
  '("US-ASCII" "ASCII" "ANSI_X3.4-1968" "ANSI_X3.4-1986" "ISO646-US" "ISO_646.IRV:1991"
    "ISO-IR-6" "US" "IBM367" "CP367" "CSASCII" "ANSI_X3.4")
  "Names of ASCII.")

(defun ngit-charset--table (part name)
  "The generated table NAME of the file for PART."
  (let ((feature (intern (format "ngit-charset-%s" part))))
    (require feature)
    (cdr (assoc name (symbol-value (intern (format "ngit-charset-%s-tables" part)))))))

(defun ngit-charset--rows (part table slot)
  "The rows in SLOT of TABLE and the tables it shares, a vector by lead byte."
  (let ((rows (if (aref table 2)
                  (ngit-charset--rows part (ngit-charset--table part (aref table 2)) slot)
                (make-vector 128 nil))))
    (dolist (row (aref table slot)) (aset rows (- (car row) 128) (cdr row)))
    rows))

(defun ngit-charset--decoder (name)
  "The decoder of charset NAME, or nil when it is unknown.
It is `ascii', (stateful . NAME) or a vector
\[LOW HIGH LEAST ROWS ROWS3 RANGES EXTRA]: the characters of bytes below
80 that differ from ASCII, those of the other single bytes, the first
second byte of ROWS, the rows after a byte 8F, the four byte ranges of
GB18030 and the codes that stand for two characters."
  (setq name (upcase name))
  (when (string= name "LATIN-1") (setq name "ISO-8859-1"))
  (let ((known (assoc name ngit-charset--cache)))
    (unless known
      (let* ((entry (seq-find (lambda (one) (member name (cdr one))) ngit-charset-names))
             (part (car entry)) (real (cadr entry)))
        (setq known
              (cons name
                    (cond
                     ((member name ngit-charset--ascii) 'ascii)
                     ((null entry) nil)
                     ((eq part 'stateful) (cons 'stateful real))
                     (t (let ((table (ngit-charset--table part real)) (four (string= real "GB18030")))
                          (vector (aref table 0) (aref table 1) (aref table 3)
                                  (and (not (eq part 'single)) (ngit-charset--rows part table 4))
                                  (and (or (aref table 5) (aref table 2)) (ngit-charset--rows part table 5))
                                  (and four (aref table 6)) (and (not four) (aref table 6))))))))
        (push known ngit-charset--cache)))
    (cdr known)))

(defun ngit-charset--in-row (row index)
  "The character at INDEX of ROW, or nil."
  (and row (>= index 0) (< index (length row))
       (let ((char (aref row index))) (and (/= char #xfffd) char))))

(defun ngit-charset--four (text at ranges)
  "The GB18030 character of the four bytes of TEXT from AT, by RANGES."
  (when (<= (+ at 4) (length text))
    (let ((a (- (aref text at) #x81)) (b (- (aref text (+ at 1)) #x30))
          (c (- (aref text (+ at 2)) #x81)) (d (- (aref text (+ at 3)) #x30)))
      (when (and (<= 0 a #x7d) (<= 0 b 9) (<= 0 c #x7d) (<= 0 d 9))
        (let ((index (+ (* 12600 a) (* 1260 b) (* 10 c) d)) (range nil))
          (if (>= index 189000)
              (and (<= index (+ 189000 #xfffff)) (+ #x10000 (- index 189000)))
            (while (and ranges (<= (car (car ranges)) index)) (setq range (pop ranges)))
            (and (cdr range) (+ (cdr range) (- index (car range))))))))))

(defun ngit-charset--decode (text decoder)
  "The characters of bytes TEXT by DECODER, or nil when TEXT is malformed."
  (let ((low (aref decoder 0)) (high (aref decoder 1)) (least (aref decoder 2))
        (rows (aref decoder 3)) (rows3 (aref decoder 4)) (ranges (aref decoder 5))
        (extra (aref decoder 6)) (i 0) (n (length text)) (out nil) (good t))
    (while (and good (< i n))
      (let* ((c (aref text i)) (next (if (< (1+ i) n) (aref text (1+ i)) -1)) (char nil) (size 1))
        (cond
         ((< c 128) (setq char (if low (let ((other (assq c low))) (if other (cdr other) c)) c)))
         ((setq char (ngit-charset--in-row high (- c 128))))
         ((and (= c #x8f) rows3 (>= next 128) (aref rows3 (- next 128)))
          (setq size 3
                char (and (< (+ i 2) n)
                          (ngit-charset--in-row (aref rows3 (- next 128)) (- (aref text (+ i 2)) least)))))
         ((and ranges (<= #x30 next #x39))
          (setq size 4 char (ngit-charset--four text i ranges)))
         (rows
          (setq size 2 char (and (>= next 0) (ngit-charset--in-row (aref rows (- c 128)) (- next least))))
          (unless char
            (let ((pair (assq (+ (* 256 c) next) extra)))
              (when pair
                (push (aref (cdr pair) 0) out)
                (setq char (aref (cdr pair) 1)))))))
        (if (null char) (setq good nil)
          (push char out)
          (setq i (+ i size)))))
    (and good (or (nreverse out) t))))

(defun ngit-charset--decode-2022 (text name)
  "The characters of TEXT in the ISO 2022 charset NAME, or nil when malformed."
  (let* ((korean (string= name "ISO-2022-KR")) (two (string= name "ISO-2022-JP-2"))
         (i 0) (n (length text)) (out nil) (good t) (set nil) (g2 nil)
         ;; Escape sequences: the bytes after ESC and what they select.
         (escapes (append
                   (unless korean '(("(B" . nil) ("(J" . roman) ("$@" . "EUC-JP") ("$B" . "EUC-JP")))
                   (when two '(("(I" . kana) ("$A" . "EUC-CN") ("$(C" . "EUC-KR") ("$(D" . jisx0212)))
                   (when korean '(("$)C" . same)))))
         (double (lambda (name three)
                   (let ((decoder (ngit-charset--decoder name)))
                     (ngit-charset--in-row
                      (aref (aref decoder (if three 4 3)) (aref text i))
                      (- (logior 128 (aref text (1+ i))) (aref decoder 2)))))))
    (while (and good (< i n))
      (let ((c (aref text i)) (char nil) (size 1) (escape nil))
        (cond
         ((>= c 128))
         ((and (= c 27)
               (setq escape (seq-find (lambda (one) (string-prefix-p (car one) (substring text (1+ i))))
                                      escapes)))
          (unless (eq (cdr escape) 'same) (setq set (cdr escape)))
          (setq size (1+ (length (car escape))) char 'none))
         ((and (= c 27) two (< (+ i 2) n) (= (aref text (1+ i)) ?.)
               (memq (aref text (+ i 2)) '(?A ?F)))
          (setq g2 (if (= (aref text (+ i 2)) ?A) "ISO-8859-1" "ISO-8859-7") size 3 char 'none))
         ((and (= c 27) two (< (+ i 2) n) (= (aref text (1+ i)) ?N))
          (setq size 3
                char (let ((byte (aref text (+ i 2))))
                       ;; Latin 1 takes any byte here, Greek only printable ones.
                       (and g2 (or (< 31 byte 128) (string= g2 "ISO-8859-1"))
                            (ngit-charset--in-row (aref (ngit-charset--decoder g2) 1) (logand byte 127))))))
         ;; The C library waits for the rest of a possible escape sequence.
         ((and (= c 27) (if korean (string-prefix-p (substring text i) "\e$)C")
                          (or (>= (+ i 2) n)
                              (and two (= (+ i 3) n) (= (aref text (1+ i)) ?$) (= (aref text (+ i 2)) ?\())))))
         ((and korean (= c 14)) (setq set "EUC-KR" char 'none))
         ((and korean (= c 15)) (setq set nil char 'none))
         ((or (null set) (< c 33) (= c 127))
          ;; Korean text must return to ASCII before a control character.
          (setq char (and (not (and korean set)) c)))
         ((eq set 'kana) (setq char (and (< c #x60) (+ #xff40 c))))
         ((eq set 'roman) (setq char (cond ((= c 92) #xa5) ((= c 126) #x203e) (t c))))
         ((< (1+ i) n)
          (setq size 2
                char (and (< 32 (aref text (1+ i)) 127)
                          (if (eq set 'jisx0212) (funcall double "EUC-JP" t) (funcall double set nil))))))
        (cond ((null char) (setq good nil))
              ((eq char 'none))
              (t (push char out)))
        (setq i (+ i size))))
    (and good (or (nreverse out) t))))

(defun ngit-charset-to-utf8 (text name)
  "Convert bytes TEXT from charset NAME to UTF-8 bytes.
Return nil when the charset is unknown or TEXT is not valid in it."
  (let ((decoder (ngit-charset--decoder name)) chars)
    (cond
     ((null decoder) nil)
     ((eq decoder 'ascii) (and (not (string-match-p "[^\000-\177]" text)) text))
     ((and (if (consp decoder) (not (string-match-p "[\016\017\e]" text)) (null (aref decoder 0)))
           (not (string-match-p "[^\000-\177]" text)))
      text)
     (t
      (setq chars (if (consp decoder) (ngit-charset--decode-2022 text (cdr decoder))
                    (ngit-charset--decode text decoder)))
      (cond ((null chars) nil)
            ((eq chars t) "")
            (t (encode-coding-string (concat chars) 'utf-8 t)))))))

(provide 'ngit-charset)

;;; ngit-charset.el ends here
