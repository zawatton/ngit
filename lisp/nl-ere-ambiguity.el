;;; nl-ere-ambiguity.el --- Find patterns that backtrack exponentially  -*- lexical-binding: t; -*-

;;; Commentary:

;; A backtracking matcher needs time exponential in the subject length when a
;; repetition can match the same text along two different paths, as in (a*)*
;; or (a|a)*.  `nl-ere-ambiguity-p' decides this on the position automaton of
;; the pattern (Glushkov): the pattern is bad when some position can be
;; reached again from itself along two different paths over the same text.
;; Paths are counted, so an edge that exists for two reasons is two paths.
;; Counted repetitions are treated as open ones: (a?){20} is as bad.
;;
;; `nl-ere-simplify' rewrites such repetitions to simpler ones that match the
;; same texts, such as (a*)* to a* and (a+ *)+ to (a *)+.  It drops the groups,
;; so the result only tells whether and where a match starts.

;;; Code:

(require 'nl-ere)

(defconst nl-ere-ambiguity--max-positions 60
  "Positions above which the automaton is not analysed.")

(defconst nl-ere-ambiguity--max-steps 20000
  "Steps after which the search for two paths gives up.")

(defvar nl-ere-ambiguity--sets nil "Ranges of the positions, last first.")
(defvar nl-ere-ambiguity--edges nil "List of (FROM . TO), once per reason.")
(defvar nl-ere-ambiguity--count 0 "Number of positions so far.")

(defun nl-ere-ambiguity--node-ranges (node newline)
  "Sorted ranges of the characters that the atom NODE matches.
A set with a class is taken to match every non-ASCII character."
  (let ((type (car node)))
    (cond
     ((eq type 'char) (nl-ere--set-ranges (list (cdr node)) 'explicit))
     ((eq type 'any) (list (cons 1 #x3fffff)))
     (t (let* ((items (nth 2 node))
               (neg (nth 1 node))
               (class (seq-some (lambda (it) (not (or (integerp it) (consp it)))) items))
               (ranges (nl-ere--set-ranges
                        (if (and class (not neg)) (cons (cons 128 #x3fffff) items) items)
                        'explicit)))
          (if (not neg) ranges
            (let ((lo 0) out)
              (dolist (r (nl-ere--set-ranges (if newline (cons ?\n ranges) ranges) nil))
                (when (< lo (car r)) (push (cons lo (1- (car r))) out))
                (setq lo (1+ (cdr r))))
              (nreverse (cons (cons lo #x3fffff) out)))))))))

(defun nl-ere-ambiguity--link (from to)
  "Add an edge from each position of FROM to each one of TO."
  (dolist (p from)
    (dolist (q to) (push (cons p q) nl-ere-ambiguity--edges))))

(defun nl-ere-ambiguity--times (list ways)
  "LIST repeated for each of WAYS, which is 0, 1 or 2."
  (cond ((= ways 0) nil) ((= ways 1) list) (t (append list list))))

(defun nl-ere-ambiguity--walk (node newline)
  "Number the positions of NODE and record its edges.
Return (EMPTY FIRST LAST): the ways to match nothing (2 for more), and the
positions that can start and end a match, once per way."
  (let ((type (car node)))
    (cond
     ((memq type '(char any set))
      (when (>= nl-ere-ambiguity--count nl-ere-ambiguity--max-positions)
        (throw 'nl-ere-ambiguity 'unknown))
      (let ((p (list nl-ere-ambiguity--count)))
        (push (nl-ere-ambiguity--node-ranges node newline) nl-ere-ambiguity--sets)
        (setq nl-ere-ambiguity--count (1+ nl-ere-ambiguity--count))
        (list 0 p p)))
     ((memq type '(empty anchor)) (list 1 nil nil))
     ((eq type 'group) (nl-ere-ambiguity--walk (nth 2 node) newline))
     ((eq type 'alt)
      (let ((empty 0) first last)
        (dolist (sub (cdr node))
          (let ((r (nl-ere-ambiguity--walk sub newline)))
            (setq empty (min 2 (+ empty (nth 0 r)))
                  first (append (nth 1 r) first)
                  last (append (nth 2 r) last))))
        (list empty first last)))
     ((eq type 'cat)
      (let ((empty 1) first last)
        (dolist (sub (cdr node))
          (let ((r (nl-ere-ambiguity--walk sub newline)))
            (nl-ere-ambiguity--link last (nth 1 r))
            (setq first (append first (nl-ere-ambiguity--times (nth 1 r) empty))
                  last (append (nth 2 r) (nl-ere-ambiguity--times last (nth 0 r)))
                  empty (min 2 (* empty (nth 0 r))))))
        (list empty first last)))
     ((eq type 'rep)
      (let* ((r (nl-ere-ambiguity--walk (nth 1 node) newline))
             (empty (nth 0 r)))
        (unless (eql (nth 3 node) 1)
          ;; A round that matches nothing is one more way to go on.
          (nl-ere-ambiguity--link (nth 2 r) (nl-ere-ambiguity--times
                                             (nth 1 r) (if (= empty 0) 1 2))))
        (list (if (eql (nth 2 node) 0) (min 2 (1+ empty)) empty) (nth 1 r) (nth 2 r))))
     (t (throw 'nl-ere-ambiguity 'unknown)))))

(defun nl-ere-ambiguity--overlap-p (a b)
  "Whether the sorted range lists A and B share a character."
  (let (hit)
    (while (and a b (not hit))
      (cond ((< (cdar a) (caar b)) (setq a (cdr a)))
            ((< (cdar b) (caar a)) (setq b (cdr b)))
            (t (setq hit t))))
    hit))

(defun nl-ere-ambiguity--reach (from follow n)
  "Vector telling which of the N positions FROM reaches through FOLLOW."
  (let ((seen (make-vector n nil)) (todo (list from)))
    (while todo
      (dolist (q (aref follow (pop todo)))
        (unless (aref seen q) (aset seen q t) (push q todo))))
    seen))

(defun nl-ere-ambiguity--two-paths-p (q follow sets reach n)
  "Whether two different paths over one text lead from Q back to Q."
  (let ((seen (make-hash-table)) (todo nil) (steps 0) (hit nil)
        (goal (+ (* q n) q)))
    (let ((next (lambda (p r distinct)
                  (dolist (a (aref follow p))
                    (when (aref (aref reach a) q)
                      (dolist (b (aref follow r))
                        (setq steps (1+ steps))
                        (when (and (not (and distinct (= a b)))
                                   (aref (aref reach b) q)
                                   (not (gethash (+ (* a n) b) seen))
                                   (nl-ere-ambiguity--overlap-p (aref sets a) (aref sets b)))
                          (puthash (+ (* a n) b) t seen)
                          (push (cons a b) todo))))))))
      (funcall next q q t)
      (while (and todo (not hit))
        (when (> steps nl-ere-ambiguity--max-steps) (throw 'nl-ere-ambiguity 'unknown))
        (let ((pair (pop todo)))
          (if (= (+ (* (car pair) n) (cdr pair)) goal) (setq hit t)
            (funcall next (car pair) (cdr pair) nil)))))
    hit))

(defun nl-ere-ambiguity-p (tree newline)
  "Whether a backtracking matcher can take exponential time on TREE.
NEWLINE is REG_NEWLINE.  Return `unknown' for a tree that is too large or
has a back reference."
  (let ((nl-ere--flags (vector nil newline nil 'byte))
        (nl-ere-ambiguity--sets nil)
        (nl-ere-ambiguity--edges nil)
        (nl-ere-ambiguity--count 0))
    (catch 'nl-ere-ambiguity
      (nl-ere-ambiguity--walk tree newline)
      (let* ((n nl-ere-ambiguity--count)
             (sets (vconcat (nreverse nl-ere-ambiguity--sets)))
             (follow (make-vector n nil))
             (reach (make-vector n nil))
             (double nil) (hit nil) (q 0))
        (dolist (e nl-ere-ambiguity--edges)
          (if (memq (cdr e) (aref follow (car e))) (push e double)
            (aset follow (car e) (cons (cdr e) (aref follow (car e))))))
        (dotimes (i n) (aset reach i (nl-ere-ambiguity--reach i follow n)))
        (dolist (e double)
          (when (aref (aref reach (cdr e)) (car e)) (setq hit t)))
        (while (and (not hit) (< q n))
          (when (aref (aref reach q) q)
            (setq hit (nl-ere-ambiguity--two-paths-p q follow sets reach n)))
          (setq q (1+ q)))
        hit))))

;;;; Simpler repetitions

(defun nl-ere-simplify--nullable-p (node)
  "Whether NODE can match nothing."
  (let ((type (car node)))
    (cond ((memq type '(empty anchor)) t)
          ((eq type 'group) (nl-ere-simplify--nullable-p (nth 2 node)))
          ((eq type 'rep) (or (eql (nth 2 node) 0) (nl-ere-simplify--nullable-p (nth 1 node))))
          ((eq type 'cat) (seq-every-p #'nl-ere-simplify--nullable-p (cdr node)))
          ((eq type 'alt) (seq-some #'nl-ere-simplify--nullable-p (cdr node))))))

(defun nl-ere-simplify--alt (nodes)
  "Alternatives NODES without empty and repeated ones."
  (let (out)
    (dolist (node nodes)
      (dolist (n (if (eq (car node) 'alt) (cdr node) (list node)))
        (unless (or (equal n '(empty)) (member n out)) (push n out))))
    (cond ((null out) '(empty)) ((null (cdr out)) (car out)) (t (cons 'alt (nreverse out))))))

(defun nl-ere-simplify--round (node)
  "A simpler node for simplified NODE as the body of an open repetition.
Any number of rounds of it matches what any number of rounds of NODE does."
  (let ((type (car node)))
    (cond
     ((and (eq type 'rep) (<= (nth 2 node) 1)) (nl-ere-simplify--round (nth 1 node)))
     ((eq type 'alt) (nl-ere-simplify--alt (mapcar #'nl-ere-simplify--round (cdr node))))
     ((eq type 'cat)
      (let ((solid (seq-remove #'nl-ere-simplify--nullable-p (cdr node))))
        (cond
         ((nl-ere-tree-has-p node '(anchor)) node)
         ((null solid) (nl-ere-simplify--alt (mapcar #'nl-ere-simplify--round (cdr node))))
         ;; The other parts can be left out, so rounds of the solid part alone
         ;; replace its own repetition.
         ((null (cdr solid))
          (nl-ere--cat (mapcar (lambda (n) (if (eq n (car solid)) (nl-ere-simplify--round n) n))
                               (cdr node))))
         (t node))))
     (t node))))

(defun nl-ere-simplify--rep (sub min max)
  "Repetition of the simplified SUB from MIN to MAX times, simplified."
  (let ((inner (and (eq (car sub) 'rep) sub)))
    (cond
     ((equal sub '(empty)) sub)
     ((eql max 1) (if (eql min 1) sub (list 'rep sub min max)))
     ((null max)
      (if (nl-ere-tree-has-p sub '(anchor)) (list 'rep sub min max)
        (let ((body (nl-ere-simplify--round sub)))
          (cond ((equal body '(empty)) body)
                ((nl-ere-simplify--nullable-p sub) (list 'rep body 0 nil))
                ((<= min 1) (list 'rep body min nil))
                (t (list 'rep sub min nil))))))
     ;; (X?){m,n} is X{0,n}, (X*){m,n} is X* and (X+){m,n} is X{m,}.
     ((and inner (eql (nth 2 inner) 0) (eql (nth 3 inner) 1)) (list 'rep (nth 1 inner) 0 max))
     ((and inner (eql (nth 2 inner) 0) (null (nth 3 inner))) inner)
     ((and inner (eql (nth 2 inner) 1) (null (nth 3 inner)))
      (list 'rep (nth 1 inner) min nil))
     (t (list 'rep sub min max)))))

(defun nl-ere-simplify (node)
  "NODE without groups and with simpler repetitions; it matches the same texts."
  (let ((type (car node)))
    (cond ((eq type 'group) (nl-ere-simplify (nth 2 node)))
          ((eq type 'cat)
           (nl-ere--cat (seq-mapcat (lambda (n)
                                      (let ((s (nl-ere-simplify n)))
                                        (cond ((eq (car s) 'cat) (copy-sequence (cdr s)))
                                              ((equal s '(empty)) nil)
                                              (t (list s)))))
                                    (cdr node))))
          ((eq type 'alt) (cons 'alt (mapcar #'nl-ere-simplify (cdr node))))
          ((eq type 'rep)
           (nl-ere-simplify--rep (nl-ere-simplify (nth 1 node)) (nth 2 node) (nth 3 node)))
          (t node))))

(defun nl-ere-ambiguity-regexp (re)
  "Emacs regexp that matches where compiled RE does without exponential time.
It is for unibyte subjects and tells only where a match starts.  Return nil
when there is none."
  (let ((tree (nl-ere-simplify (aref re 0))))
    (unless (or (nl-ere-tree-has-p tree '(backref))
                (nl-ere-ambiguity-p tree (aref re 3)))
      (condition-case nil (nl-ere--emit-tree tree (aref re 2) (aref re 3) t)
        (nl-ere-error nil)))))

(provide 'nl-ere-ambiguity)

;;; nl-ere-ambiguity.el ends here
