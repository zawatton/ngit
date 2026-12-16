;;; ngit-patch-common.el --- helpers shared by apply, am and format-patch -*- lexical-binding: t; -*-

;;; Commentary:

;; Split from ngit-patch (git apply) so that format-patch, which needs only
;; these, does not load apply and, through it, the sequencer and merge
;; machinery.

;;; Code:

(declare-function ngit--byte-pos "ngit-store" (s byte start))

(defconst ngit-patch--version "2.47.3")

(defun ngit-patch--subject (message)
  (let ((eol (or (ngit--byte-pos message ?\n 0) (length message))))
    (substring message 0 eol)))

(defun ngit-patch--bytes (s)
  (if (multibyte-string-p s) (encode-coding-string s 'utf-8 t) s))

(provide 'ngit-patch-common)

;;; ngit-patch-common.el ends here
