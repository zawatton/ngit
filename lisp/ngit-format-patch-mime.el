;;; ngit-format-patch-mime.el --- RFC 2047 header encoding -*- lexical-binding: t; -*-

;;; Commentary:

;; pretty.c add_rfc2047 for format-patch From and Subject headers that are
;; not plain ASCII.  Split from ngit-format-patch so that ordinary mails do
;; not load it.

;;; Code:

(require 'ngit-format-patch)

(defun ngit-patch--utf8-len (s i)
  "Bytes of the UTF-8 character at I of unibyte S, or 1 when invalid."
  (let* ((b (aref s i)) (n (length s))
         (len (cond ((< b #x80) 1) ((= (logand b #xe0) #xc0) 2)
                    ((= (logand b #xf0) #xe0) 3) ((= (logand b #xf8) #xf0) 4) (t 1)))
         (ok (<= (+ i len) n)) (k 1))
    (while (and ok (< k len))
      (unless (= (logand (aref s (+ i k)) #xc0) #x80) (setq ok nil))
      (setq k (1+ k)))
    (if ok len 1)))

(defun ngit-patch--rfc2047 (s used address)
  "pretty.c add_rfc2047: S as UTF-8 Q encoded words, USED columns of the
current line already taken; ADDRESS selects the stricter phrase set."
  (let* ((s (ngit-patch--bytes s)) (n (length s)) (i 0)
         (name (ngit-i18n-charset)) (utf8 (ngit-i18n-utf8-p name))
         (open (concat "=?" name "?q?")) (extra (length name))
         (out (list open)) (line-len (+ used extra 5)))
    (while (< i n)
      (let* ((len (if utf8 (ngit-patch--utf8-len s i) 1)) (ch (aref s i))
             (special (or (> len 1) (>= ch 128) (< ch 32) (= ch 127)
                          (memq ch '(?\s ?\t ?\n ?\v ?\f ?\r ?= ?? ?_))
                          (and address
                               (not (or (and (>= ch ?a) (<= ch ?z)) (and (>= ch ?A) (<= ch ?Z))
                                        (and (>= ch ?0) (<= ch ?9))
                                        (memq ch '(?! ?* ?+ ?- ?/)))))))
             (enc-len (if special (* 3 len) 1)))
        (when (> (+ line-len enc-len 2) 76)
          (push (concat "?=\n " open) out)
          (setq line-len (+ extra 5 1)))
        (dotimes (k len)
          (push (if special (format "=%02X" (aref s (+ i k))) (string ch)) out))
        (setq line-len (+ line-len enc-len) i (+ i len))))
    (push "?=" out)
    (apply #'concat (nreverse out))))

(provide 'ngit-format-patch-mime)

;;; ngit-format-patch-mime.el ends here
