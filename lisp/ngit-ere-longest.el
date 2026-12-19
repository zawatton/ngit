;;; ngit-ere-longest.el --- POSIX leftmost-longest ends for ngit-ere trees -*- lexical-binding: t; -*-

;;; Commentary:

;; regexec returns the longest match among those starting leftmost.  Emacs'
;; backtracking matcher returns the first one its alternatives allow.  The
;; leftmost start is the same for both, so `ngit-ere-longest-end' takes the
;; start from the native match and computes the set of end positions the
;; parse tree allows there; the largest is the POSIX end.  Back references
;; are not supported (`ngit-ere-compile' leaves such trees to the native
;; matcher).

;;; Code:

(require 'ngit-ere)

(defvar ngit-ere-longest--icase nil "REG_ICASE of the tree being matched.")
(defvar ngit-ere-longest--newline nil "REG_NEWLINE of the tree being matched.")
(defvar ngit-ere-longest--tests (make-hash-table :test 'eq)
  "Predicate closures of set nodes, by node, for narrow subjects.")
(defvar ngit-ere-longest--wide-tests (make-hash-table :test 'eq)
  "The same for subjects decoded from UTF-8.")

(defun ngit-ere-longest--fold (c)
  "ASCII lowercase of byte C when matching case-insensitively."
  (if (and ngit-ere-longest--icase (>= c ?A) (<= c ?Z)) (+ c 32) c))

(defun ngit-ere-longest--table ()
  "Set-test cache for the current mode."
  (if (ngit-ere--wide-p) ngit-ere-longest--wide-tests ngit-ere-longest--tests))

(defun ngit-ere-longest--set-test (node)
  "Predicate on a byte for set NODE."
  (or (gethash node (ngit-ere-longest--table))
      (let* ((neg (nth 1 node)) (icase ngit-ere-longest--icase)
             (ranges (ngit-ere--set-ranges (nth 2 node) icase))
             (newline ngit-ere-longest--newline) (wide (ngit-ere--wide-p)))
        (puthash node
                 (lambda (b)
                   (let ((in (seq-some (lambda (r) (and (>= b (car r)) (<= b (cdr r))))
                                       ranges)))
                     (when (and icase (not in))
                       (let ((alt (cond ((and (>= b ?a) (<= b ?z)) (- b 32))
                                        ((and (>= b ?A) (<= b ?Z)) (+ b 32)))))
                         (when alt
                           (setq in (seq-some (lambda (r) (and (>= alt (car r)) (<= alt (cdr r))))
                                              ranges)))))
                     (if neg (and (not in) (not (and newline (= b 10)))
                                  (not (and wide (or (>= b ngit-ere--eight-bit-min)
                                                     (and (>= b #xd800) (<= b #xdfff))))))
                       in)))
                 (ngit-ere-longest--table)))))

(defun ngit-ere-longest--advance (ps subj pred)
  "Positions after one byte of SUBJ for each position of PS where PRED holds."
  (let ((len (length subj)) out)
    (dolist (p ps)
      (when (and (< p len) (funcall pred (aref subj p)))
        (push (1+ p) out)))
    (nreverse out)))

(defun ngit-ere-longest--word-p (subj i)
  "Whether element I of SUBJ is a word constituent (alnum or `_')."
  (and (>= i 0) (< i (length subj))
       (let ((c (aref subj i)))
         (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))
             (and (>= c ?0) (<= c ?9)) (= c ?_)
             (and (> c 127) (ngit-ere--wide-p)
                  (seq-some (lambda (r) (and (>= c (car r)) (<= c (cdr r))))
                            (ngit-ere--class-ranges 'alnum nil)))))))

(defun ngit-ere-longest--anchor-ok (kind subj p)
  "Whether anchor KIND holds at position P of SUBJ."
  (let ((len (length subj)) (nl ngit-ere-longest--newline)
        (before (ngit-ere-longest--word-p subj (1- p)))
        (after (ngit-ere-longest--word-p subj p)))
    (cond ((eq kind 'bos) (= p 0))
          ((eq kind 'eos) (= p len))
          ((eq kind 'bol) (or (= p 0) (and nl (= (aref subj (1- p)) 10))))
          ((eq kind 'eol) (or (= p len) (and nl (= (aref subj p) 10))))
          ((eq kind 'wbeg) (and (not before) after))
          ((eq kind 'wend) (and before (not after)))
          ((eq kind 'wordb) (not (eq before after)))
          ((eq kind 'nwordb) (eq before after)))))

(defun ngit-ere-longest--union (a b)
  "Sorted union of position lists A and B, leaving both untouched."
  (sort (delete-dups (append a (copy-sequence b))) #'<))

(defun ngit-ere-longest--rep (node subj ps)
  "End positions of repetition NODE from positions PS.
Each position is expanded once: the ends of a sub-match from a set of
starts are the union of the ends from each start, so only positions new to
the result need another round (this keeps `.*' on a long record linear)."
  (let* ((sub (nth 1 node)) (min (nth 2 node)) (max (nth 3 node))
         (cur ps) (i 0) (seen (make-hash-table :test 'eql)) (acc nil))
    (while (and cur (< i min))
      (setq cur (ngit-ere-longest--ends sub subj cur) i (1+ i)))
    (dolist (p cur) (puthash p t seen))
    ;; Copies: `delete-dups' and `sort' below must not alter the caller's list.
    (setq acc (copy-sequence cur))
    (while (and cur (or (null max) (< i max)))
      (let ((fresh nil))
        ;; With a finite MAX the iteration count is part of the state, so
        ;; nothing can be dropped.
        (dolist (p (ngit-ere-longest--ends sub subj cur))
          (when (or max (not (gethash p seen)))
            (puthash p t seen) (push p fresh)))
        (setq i (1+ i) acc (append fresh acc) cur fresh)))
    (sort (delete-dups acc) #'<)))

(defun ngit-ere-longest--pred (node)
  "Predicate on one subject element for the single-element NODE (char, any, set)."
  (let ((type (car node)))
    (cond
     ((eq type 'char)
      (let ((c (ngit-ere-longest--fold (cdr node))))
        (lambda (b) (= (ngit-ere-longest--fold b) c))))
     ((eq type 'any)
      (let ((nl ngit-ere-longest--newline) (wide (ngit-ere--wide-p)))
        (lambda (b) (and (/= b 0) (not (and nl (= b 10)))
                         (not (and wide (or (>= b ngit-ere--eight-bit-min)
                                            (and (>= b #xd800) (<= b #xdfff)))))))))
     (t (ngit-ere-longest--set-test node)))))

(defun ngit-ere-longest--ends (node subj ps)
  "Sorted end positions of NODE in SUBJ starting from any position of PS."
  (let ((type (car node)))
    (cond
     ((null ps) nil)
     ((memq type '(char any set))
      (ngit-ere-longest--advance ps subj (ngit-ere-longest--pred node)))
     ((eq type 'anchor)
      (seq-filter (lambda (p) (ngit-ere-longest--anchor-ok (nth 1 node) subj p)) ps))
     ((eq type 'empty) ps)
     ((eq type 'group) (ngit-ere-longest--ends (nth 2 node) subj ps))
     ((eq type 'cat)
      (let ((cur ps) (rest (cdr node)))
        (while (and rest cur)
          (setq cur (ngit-ere-longest--ends (car rest) subj cur) rest (cdr rest)))
        cur))
     ((eq type 'alt)
      (let (out)
        (dolist (n (cdr node)) (setq out (ngit-ere-longest--union out (ngit-ere-longest--ends n subj ps))))
        out))
     ((eq type 'rep) (ngit-ere-longest--rep node subj ps))
     (t (ngit-ere--err "unsupported pattern")))))

(defun ngit-ere-longest-end (re subj start)
  "Largest end of a match of compiled RE in SUBJ beginning at START, or nil."
  (let* ((ngit-ere-longest--icase (aref re 2))
         (ngit-ere-longest--newline (aref re 3))
         (ngit-ere--flags (vector (aref re 2) (aref re 3) nil
                                  (cond ((multibyte-string-p subj) 'wide)
                                        ((ngit-ere-utf8-p) 'ascii) (t 'byte)))))
    (car (last (ngit-ere-longest--ends (aref re 0) subj (list start))))))

(defun ngit-ere-longest--adjust (re string)
  "Redo the native match of RE in STRING so it ends at the POSIX end.
The match data of the native match is current; return its result."
  (let* ((start (match-beginning 0)) (end (match-end 0))
         (best (ngit-ere-longest-end re string start)))
    (if (or (null best) (= best end)) start
      (let* ((wide (multibyte-string-p string)) (case-fold-search (and (aref re 2) (not wide))))
        (string-match (concat "\\(?:" (ngit-ere-regexp re (and (not wide) (string-search "\0" string) t) wide)
                              "\\)\\'")
                      (substring string 0 best) start)))))

(provide 'ngit-ere-longest)

;;; ngit-ere-longest.el ends here
