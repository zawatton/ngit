;;; ngit-display-width.el --- display width helpers -*- lexical-binding: t; -*-

;;; Code:

(defun ngit--char-width (ch)
  "Columns of character CH, after Git's utf8_width for common Unicode ranges."
  (cond ((< ch #x300) 1)
        ((<= ch #x36f) 0)
        ((< ch #x1100) 1)
        ((or (<= ch #x115f)
             (and (>= ch #x2e80) (<= ch #xa4cf) (/= ch #x303f))
             (and (>= ch #xac00) (<= ch #xd7a3))
             (and (>= ch #xf900) (<= ch #xfaff))
             (and (>= ch #xfe30) (<= ch #xfe4f))
             (and (>= ch #xff00) (<= ch #xff60))
             (and (>= ch #xffe0) (<= ch #xffe6))
             (and (>= ch #x1f300) (<= ch #x1f64f))
             (and (>= ch #x20000) (<= ch #x3fffd)))
         2)
        (t 1)))

(defun ngit--display-width (s)
  "Display columns of the UTF-8 byte string S."
  (let ((w 0) (i 0) (n (length s)) (ascii t))
    (while (and ascii (< i n))
      (when (>= (aref s i) 128) (setq ascii nil))
      (setq i (1+ i)))
    (if ascii
        n
      (dolist (ch (string-to-list (decode-coding-string s 'utf-8)))
        (setq w (+ w (ngit--char-width ch))))
      w)))

(provide 'ngit-display-width)
;;; ngit-display-width.el ends here
