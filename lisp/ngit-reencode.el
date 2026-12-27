;;; ngit-reencode.el --- Convert commit text between encodings -*- lexical-binding: t; -*-

;;; Commentary:

;; Git converts a commit as a whole from the charset its "encoding" header
;; names (UTF-8 without one) and keeps the bytes it cannot convert.  This
;; is loaded only for commits that need it; ngit-store.el decides which.

;;; Code:

(require 'ngit-store)
(require 'ngit-charset)

(declare-function ngit-commit--verify-utf8 "ngit-commit" (text))

;; ISO-2022-JP is JIS X 0208 as in EUC-JP, without the high bits, between
;; escape sequences.  iconv refuses half-width kana and JIS X 0212.
(defun ngit-reencode--iso-2022-jp (utf8)
  "Encode bytes UTF8 as ISO-2022-JP, or return nil when impossible."
  (let ((out nil) (mode 'ascii) (i 0) (n (length utf8)) (ok t))
    (while (and ok (< i n))
      (let* ((c (aref utf8 i))
             (end (min n (+ i (cond ((< c 128) 1) ((< c #xe0) 2) ((< c #xf0) 3) (t 4)))))
             (char (substring utf8 i end))
             (euc nil) (next 'ascii) (bytes char))
        (cond
         ((< c 128))
         ;; The yen sign and the overline are in JIS X 0201 only.
         ((string= char "\302\245") (setq next 'roman bytes "\\"))
         ((string= char "\342\200\276") (setq next 'roman bytes "~"))
         ((and (setq euc (ngit-reencode-string char "UTF-8" "EUC-JP"))
               (= (length euc) 2) (>= (aref euc 0) #xa1))
          (setq next 'kanji
                bytes (unibyte-string (- (aref euc 0) 128) (- (aref euc 1) 128))))
         (t (setq ok nil)))
        ;; Roman has the ASCII characters except for these two.
        (when (and (eq next 'ascii) (eq mode 'roman) (not (memq c '(?\\ ?~ ?\n ?\r))))
          (setq next 'roman))
        (unless (eq mode next)
          (push (cdr (assq next '((ascii . "\e(B") (roman . "\e(J") (kanji . "\e$B")))) out)
          (setq mode next))
        (push bytes out)
        (setq i end)))
    ;; Like git, do not go back to ASCII at the end.
    (when ok (apply #'concat (nreverse out)))))

(defun ngit-reencode-string (text from to)
  "Convert bytes TEXT from charset FROM to TO, or nil when impossible."
  (cond
   ((ngit-i18n-same-p from to) text)
   ((ngit-i18n-utf8-p to) (ngit-charset-to-utf8 text from))
   (t (let ((utf8 (if (ngit-i18n-utf8-p from) text
                    (ngit-charset-to-utf8 text from))))
        (cond
         ((null utf8) nil)
         ((member (upcase to) '("ISO-2022-JP" "ISO2022JP" "CSISO2022JP"))
          (ngit-reencode--iso-2022-jp utf8))
         (t
          (require 'ngit-convert-encoding)
          (let ((key (upcase to)))
            (when (string-prefix-p "UTF-" key) (setq key (concat "UTF" (substring key 4))))
            (ngit-convert-encoding--encode
             utf8 to (assoc key ngit-convert-encoding--unicode)))))))))

(defun ngit-reencode-commit (data from to)
  "Commit DATA, whose encoding header is FROM or nil, as charset TO.
The header names TO, or is removed for UTF-8.  DATA is returned as it is
for an empty TO or when it cannot be converted."
  (let (new end at)
    (cond
     ((or (equal to "") (null (setq new (ngit-reencode-string data (or from "UTF-8") to))))
      data)
     ((and from (setq end (string-search "\n\n" new))
           (setq at (string-search "\nencoding " new))
           (< at end))
      (concat (substring new 0 at)
              (unless (ngit-i18n-utf8-p to) (concat "\nencoding " to))
              (substring new (string-search "\n" new (1+ at)))))
     (t new))))

(defun ngit-reencode-commit-body (repo body)
  "The new commit object for BODY, as git's commit_tree writes it.
With i18n.commitEncoding the header is added; otherwise bytes that are
no UTF-8 are read as Latin 1."
  (let ((encoding (ngit-i18n-commit-encoding repo)))
    (unless (ngit-i18n-utf8-p encoding)
      ;; Idents and messages are bytes: concatenated with a multibyte
      ;; string they must become the same bytes again.
      (when (multibyte-string-p body)
        (setq body (encode-coding-string body 'utf-8))))
    (cond
     ((not (ngit-i18n-utf8-p encoding))
      (let ((end (string-search "\n\n" body)))
        (concat (substring body 0 end) "\nencoding " (encode-coding-string encoding (quote utf-8))
                (substring body end))))
     ((or (multibyte-string-p body) (not (string-match-p "[^\000-\177]" body))) body)
     (t (require 'ngit-commit)
        (ngit-commit--verify-utf8 body)))))

(defun ngit-reencode-user (repo c to function)
  "Call FUNCTION with commit C read in UTF-8 and convert its result to TO."
  (let* ((copy (copy-sequence c))
         (data (cdr (ngit-read-object repo (ngit-unhex (aref c 0)))))
         (from (ngit-header (ngit-parse-commit data) "encoding"))
         (data (if from (ngit-reencode-commit data from "UTF-8") data))
         (parsed (ngit-parse-commit data)))
    (aset copy 5 data)
    (aset copy 6 (or (ngit-header parsed "author") ""))
    (aset copy 7 (or (ngit-header parsed "committer") ""))
    (aset copy 8 (plist-get parsed :message))
    (let ((text (funcall function copy)))
      (when (multibyte-string-p text)
        (setq text (encode-coding-string text 'utf-8)))
      (or (and (not (equal to "")) (ngit-reencode-string text "UTF-8" to))
          text))))

(provide 'ngit-reencode)

;;; ngit-reencode.el ends here
