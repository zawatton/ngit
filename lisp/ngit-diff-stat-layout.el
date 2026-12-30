;;; ngit-diff-stat-layout.el --- shared diffstat helpers -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-xdiff)

(defvar ngit--g-state)
(defvar ngit--g-padding-line)
(defvar ngit--g-width)
(defvar ngit--graph nil)
(defvar ngit-xdiff-ignore-regexes nil)
(defvar ngit-mode-gitlink)
(defvar ngit-diff-stat--index-attributes nil
  "Non-nil for a stat over staged changes with separate attribute contexts.")

(defvar ngit-attr-diagnostic-context)
(declare-function ngit-attrs "ngit-match" (repo path names))

(declare-function ngit-diff--display "ngit-diff" (path))
(declare-function ngit-diff--parallel-texts "ngit-diff" (worker items &optional prepare own))
(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit--unmerged-stages "ngit-diff" (change))
(declare-function ngit--count-changed-lines "ngit-diff" (old new &optional context))
(declare-function ngit--count-lines "ngit-diff" (text))
(declare-function ngit--binary-p "ngit-diff" (repo path data &optional other-data))
(declare-function ngit--diff-blob "ngit-diff" (repo mode hash))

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

(defun ngit--decimal-width (n)
  (length (number-to-string n)))

(defvar ngit-diff--blob-pair)

(defun ngit--stat-print-name (c)
  (if (and (aref c 8)
           (or ngit-diff--blob-pair (memq (aref c 1) '(?R ?C))))
      (ngit--pprint-rename (aref c 8) (aref c 0))
    (ngit-quote-path (aref c 0))))


(defun ngit--prewarm-diff-attrs (repo changes)
  "Look up the diff attribute of every path of CHANGES, in order.
Run before forking workers: their warnings then match a serial run, and
the workers share the cached attribute stacks."
  (require 'ngit-match)
  (dolist (c changes)
    (when (aref c 8) (ngit-attrs repo (aref c 8) '("diff")))
    (ngit-attrs repo (aref c 0) '("diff"))))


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

(defun ngit-diff--stat-counts (repo c context)
  "Return (ADDED DELETED BINARY) for ordinary change C."
  (let* ((path (aref c 0)) (old-path (or (aref c 8) path))
         (old (or (and (> (length c) 10) (aref c 10))
                  (ngit--diff-blob repo (aref c 2) (aref c 3))))
         (new (or (aref c 7) (ngit--diff-blob repo (aref c 4) (aref c 5))))
         (binary (if (string= old-path path)
                     (ngit--binary-p repo path old new)
                   (if (ngit--binary-p repo old-path old)
                       (progn
                         (when ngit-attr-diagnostic-context (ngit-attrs repo path nil))
                         t)
                     (ngit--binary-p repo path new)))))
    (cond
     (binary (if (string= old new) (list 0 0 t)
               (list (length new) (length old) t)))
     ((and (= (aref c 1) ?M) (> (length c) 9) (integerp (aref c 9)))
      ;; emit_rewrite_diff and builtin_diffstat count every line on both
      ;; sides, including identical lines that xdiff would leave as context.
      (list (ngit--count-lines new) (ngit--count-lines old) nil))
     (t (let ((counts (ngit--count-changed-lines old new context)))
          (list (car counts) (cdr counts) nil))))))

(defun ngit-diff--stat-entries (repo changes &optional context)
  "Build diffstat entries using unstored work-tree bytes when available.
Without unmerged paths, large runs are counted in workers."
  (let* ((ngit-attr-diagnostic-context
          (when ngit-diff-stat--index-attributes (make-hash-table :test 'eq)))
         (texts (and (cdr changes)
                    (not (seq-some #'ngit--unmerged-stages changes))
                    (ngit-diff--parallel-texts
                     (lambda (c)
                       (let ((r (ngit-diff--stat-counts repo c context)))
                         (ngit--emit (format "%d %d %s" (nth 0 r) (nth 1 r)
                                             (if (nth 2 r) "1" "0")))))
                     changes
                     (lambda () (ngit--prewarm-diff-attrs repo changes)))))
         (i 0) out)
    (dolist (c changes)
      (if (ngit--unmerged-stages c)
          (progn
            (when ngit-attr-diagnostic-context
              (let (ngit-attr-diagnostic-context)
                (ngit-attrs repo (aref c 0) nil)))
            (push (vector c 0 0 'unmerged) out))
        (let ((r (if texts
                     (let ((f (split-string (aref texts i) " ")))
                       (list (string-to-number (nth 0 f)) (string-to-number (nth 1 f))
                             (string= (nth 2 f) "1")))
                   (ngit-diff--stat-counts repo c context)))
              (display (copy-sequence c)))
          (aset display 0 (ngit-diff--display (aref c 0)))
          (when (aref c 8) (aset display 8 (ngit-diff--display (aref c 8))))
          ;; builtin_diffstat omits a modified file left with no counted
          ;; line by whitespace options or -I, or one with only new times.
          (unless (and (or ngit-xdiff--whitespace-options ngit-xdiff-ignore-regexes
                           (and (null (aref c 6)) (aref c 3) (equal (aref c 3) (aref c 5))))
                       (= (aref c 1) ?M) (= (aref c 2) (aref c 4))
                       (not (nth 2 r)) (= (nth 0 r) 0) (= (nth 1 r) 0))
            (push (vector display (nth 0 r) (nth 1 r) (nth 2 r)) out))))
      (setq i (1+ i)))
    (nreverse out)))


(provide 'ngit-diff-stat-layout)
;;; ngit-diff-stat-layout.el ends here
