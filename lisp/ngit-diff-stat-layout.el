;;; ngit-diff-stat-layout.el --- shared diffstat helpers -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-xdiff)

(defvar ngit--g-state)
(defvar ngit--g-padding-line)
(defvar ngit--g-width)
(defvar ngit--graph nil)
(defvar ngit-xdiff-ignore-regexes nil)

(defun ngit--decimal-width (n)
  (length (number-to-string n)))

(defun ngit--char-width (ch)
  "Columns of character CH, after git's utf8_width (wcwidth) for the common
cases: combining marks are zero and East Asian wide characters two."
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

(defun ngit--stat-print-name (c)
  (if (memq (aref c 1) '(?R ?C))
      (ngit--pprint-rename (aref c 8) (aref c 0))
    (ngit-quote-path (aref c 0))))


(defun ngit--prewarm-diff-attrs (repo changes)
  "Look up the diff attribute of every path of CHANGES, in order.
Run before forking workers: their warnings then match a serial run, and
the workers share the cached attribute stacks."
  (require 'ngit-match)
  (dolist (c changes)
    (ngit-attrs repo (aref c 0) '("diff"))
    (when (aref c 8) (ngit-attrs repo (aref c 8) '("diff")))))


(defun ngit--stat-summary-line (files adds dels)
  (concat (format (if (= files 1) " %d file changed" " %d files changed") files)
          (if (or (> adds 0) (= dels 0))
              (format (if (= adds 1) ", %d insertion(+)" ", %d insertions(+)") adds)
            "")
          (if (or (> dels 0) (= adds 0))
              (format (if (= dels 1) ", %d deletion(-)" ", %d deletions(-)") dels)
            "")
          "\n"))

(defun ngit--scale-linear (it width max-change)
  (if (= it 0) 0 (+ 1 (/ (* it (1- width)) max-change))))

(defvar ngit--stat-width-fixed nil
  "When non-nil, the diffstat width regardless of COLUMNS: format-patch
sets diffopt.stat_width to MAIL_DEFAULT_WRAP (72).")

(defun ngit--stat-width ()
  (let* ((env (if ngit--stat-width-fixed (number-to-string ngit--stat-width-fixed)
                (getenv "COLUMNS")))
         (n (and env (string-to-number env))))
    ;; show_stats subtracts strlen of the line prefix (the graph padding
    ;; line, its color codes included) from the terminal width.
    (- (if (and n (> n 0)) n 80)
       (cond ((not ngit--graph) 0)
             ;; A padding line in this state changes no graph state.
             ((eq ngit--g-state 'padding) (length (ngit--g-padding-line)))
             (t ngit--g-width)))))


(provide 'ngit-diff-stat-layout)
;;; ngit-diff-stat-layout.el ends here
