;;; ngit-ere-vm.el --- polynomial-time matcher for ngit-ere trees -*- lexical-binding: t; -*-

;;; Commentary:

;; Emacs' regexp matcher backtracks, so a pattern with nested unbounded
;; repetitions (userdiff.c's csharp funcname: `(A(<B+>)?)+' repeated inside
;; another `+') takes exponential time on a record that almost matches.
;; glibc's regexec does not.  This module matches the same parse tree with
;; a backtracking virtual machine that remembers every (branch point,
;; position) pair it has tried, so no state is explored twice and the cost is
;; O(program size * record length) states.  It keeps the priority order of Emacs'
;; matcher (first alternative, greedy repetition), so the groups agree with
;; the native result where that finishes.  The POSIX longest end is the
;; largest position of any reachable match state, found by a full reachability
;; search over the same program.  Back references are not supported; trees
;; that hold one never reach this module.

;;; Code:

(require 'ngit-ere)
(require 'ngit-ere-longest)

(defconst ngit-ere-vm--max-program 40000
  "Largest instruction count compiled; a bigger tree is left to the native matcher.")

;; Instructions are vectors [OP A B INDEX]: OP is `pred' (A the element
;; test), `split' (try A, then B; INDEX numbers the branch point), `jmp' (A),
;; `save' (A the capture slot), `anchor' (A the kind) or `match'.

(defvar ngit-ere-vm--code nil "Instruction list under construction, last first.")
(defvar ngit-ere-vm--count 0 "Instructions emitted so far.")
(defvar ngit-ere-vm--splits 0 "Branch points emitted so far.")

(defun ngit-ere-vm--emit (op a b)
  "Append instruction OP with operands A and B; return its address."
  (when (>= ngit-ere-vm--count ngit-ere-vm--max-program)
    (throw 'ngit-ere-vm-too-big nil))
  (push (vector op a b (and (eq op 'split)
                            (prog1 ngit-ere-vm--splits
                              (setq ngit-ere-vm--splits (1+ ngit-ere-vm--splits)))))
        ngit-ere-vm--code)
  (prog1 ngit-ere-vm--count (setq ngit-ere-vm--count (1+ ngit-ere-vm--count))))

(defun ngit-ere-vm--instr (addr)
  "The instruction at ADDR while the program is still a list."
  (nth (- ngit-ere-vm--count addr 1) ngit-ere-vm--code))

(defun ngit-ere-vm--gen-alt (branches)
  "Emit BRANCHES (tree nodes) as prioritized alternatives."
  (let (jumps)
    (while (cdr branches)
      (let ((split (ngit-ere-vm--emit 'split nil nil)))
        (aset (ngit-ere-vm--instr split) 1 ngit-ere-vm--count)
        (ngit-ere-vm--gen (car branches))
        (push (ngit-ere-vm--emit 'jmp nil nil) jumps)
        (aset (ngit-ere-vm--instr split) 2 ngit-ere-vm--count))
      (setq branches (cdr branches)))
    (ngit-ere-vm--gen (car branches))
    (dolist (j jumps) (aset (ngit-ere-vm--instr j) 1 ngit-ere-vm--count))))

(defun ngit-ere-vm--gen-rep (node)
  "Emit repetition NODE: MIN copies, then a loop or optional copies."
  (let ((sub (nth 1 node)) (min (nth 2 node)) (max (nth 3 node)) exits)
    (dotimes (_ min) (ngit-ere-vm--gen sub))
    (if (null max)
        (let* ((loop (ngit-ere-vm--emit 'split nil nil)))
          (aset (ngit-ere-vm--instr loop) 1 ngit-ere-vm--count)
          (ngit-ere-vm--gen sub)
          (ngit-ere-vm--emit 'jmp loop nil)
          (aset (ngit-ere-vm--instr loop) 2 ngit-ere-vm--count))
      (dotimes (_ (- max min))
        (let ((split (ngit-ere-vm--emit 'split nil nil)))
          (aset (ngit-ere-vm--instr split) 1 ngit-ere-vm--count)
          (push split exits)
          (ngit-ere-vm--gen sub)))
      (dolist (s exits) (aset (ngit-ere-vm--instr s) 2 ngit-ere-vm--count)))))

(defun ngit-ere-vm--gen (node)
  "Emit instructions for tree NODE."
  (let ((type (car node)))
    (cond
     ((memq type '(char any set))
      (ngit-ere-vm--emit 'pred (ngit-ere-longest--pred node) nil))
     ((eq type 'anchor) (ngit-ere-vm--emit 'anchor (nth 1 node) nil))
     ((eq type 'empty) nil)
     ((eq type 'group)
      (ngit-ere-vm--emit 'save (* 2 (nth 1 node)) nil)
      (ngit-ere-vm--gen (nth 2 node))
      (ngit-ere-vm--emit 'save (1+ (* 2 (nth 1 node))) nil))
     ((eq type 'cat) (dolist (n (cdr node)) (ngit-ere-vm--gen n)))
     ((eq type 'alt) (ngit-ere-vm--gen-alt (cdr node)))
     ((eq type 'rep) (ngit-ere-vm--gen-rep node))
     (t (ngit-ere--err "unsupported pattern")))))

(defvar ngit-ere-vm--programs (make-hash-table :test 'eq)
  "Compiled programs of compiled patterns: RE -> alist (WIDE . PROGRAM).")

(defun ngit-ere-vm--program (re)
  "Program of compiled pattern RE for the current subject mode, or nil.
nil means the tree is too large.  The result is (INSTRUCTIONS . BRANCH-POINTS)."
  (let* ((wide (ngit-ere--wide-p))
         (hit (assq wide (gethash re ngit-ere-vm--programs))))
    (if hit (cdr hit)
      (let* ((ngit-ere-longest--icase (aref re 2))
             (ngit-ere-longest--newline (aref re 3))
             (ngit-ere-vm--code nil) (ngit-ere-vm--count 0) (ngit-ere-vm--splits 0)
             (done (catch 'ngit-ere-vm-too-big
                     (ngit-ere-vm--gen (aref re 0))
                     (ngit-ere-vm--emit 'match nil nil)
                     t))
             (prog (and done (cons (vconcat (nreverse ngit-ere-vm--code))
                                   ngit-ere-vm--splits))))
        (puthash re (cons (cons wide prog) (gethash re ngit-ere-vm--programs))
                 ngit-ere-vm--programs)
        prog))))

;;;; Running

(defun ngit-ere-vm--restore (stack caps)
  "Pop STACK down to the next alternative, undoing captures; return (ALT . REST)."
  (let (alt)
    (while (and stack (not alt))
      (let ((top (car stack)))
        (if (vectorp top) (aset caps (aref top 0) (aref top 1)) (setq alt top))
        (setq stack (cdr stack))))
    (cons alt stack)))

(defun ngit-ere-vm--first (code subj start want-end visited stride caps)
  "Priority-first match of CODE at START; the end position, or nil.
WANT-END, when non-nil, is the only acceptable end.  VISITED (bits of
STRIDE positions per branch point) is shared by the caller across calls."
  (let ((len (length subj)) (pc 0) (pos start) (stack nil) (result nil) (live t))
    (while live
      (let* ((ins (aref code pc)) (op (aref ins 0)) (fail nil))
        (cond
         ((eq op 'pred)
          (if (and (< pos len) (funcall (aref ins 1) (aref subj pos)))
              (setq pc (1+ pc) pos (1+ pos))
            (setq fail t)))
         ((eq op 'split)
          (let ((key (+ (* (aref ins 3) stride) pos)))
            (if (gethash key visited) (setq fail t)
              (puthash key t visited)
              (push (cons (aref ins 2) pos) stack)
              (setq pc (aref ins 1)))))
         ((eq op 'jmp) (setq pc (aref ins 1)))
         ((eq op 'save)
          (push (vector (aref ins 1) (aref caps (aref ins 1))) stack)
          (aset caps (aref ins 1) pos)
          (setq pc (1+ pc)))
         ((eq op 'anchor)
          (if (ngit-ere-longest--anchor-ok (aref ins 1) subj pos)
              (setq pc (1+ pc))
            (setq fail t)))
         (t (if (and want-end (/= pos want-end)) (setq fail t)
              (setq result pos live nil))))
        (when fail
          (let ((back (ngit-ere-vm--restore stack caps)))
            (if (null (car back)) (setq live nil)
              (setq pc (car (car back)) pos (cdr (car back)) stack (cdr back)))))))
    result))

(defun ngit-ere-vm--longest (code subj start)
  "Largest end of any match of CODE at START, or nil (reachability search)."
  (let* ((len (length subj)) (stride (1+ len))
         (seen (make-hash-table :test 'eql))
         (stack (list (cons 0 start))) (best nil))
    (while stack
      (let* ((st (car stack)) (pc (car st)) (pos (cdr st)) (key (+ (* pc stride) pos)))
        (setq stack (cdr stack))
        (unless (gethash key seen)
          (puthash key t seen)
          (let* ((ins (aref code pc)) (op (aref ins 0)))
            (cond
             ((eq op 'pred)
              (when (and (< pos len) (funcall (aref ins 1) (aref subj pos)))
                (push (cons (1+ pc) (1+ pos)) stack)))
             ((eq op 'split)
              (push (cons (aref ins 2) pos) stack)
              (push (cons (aref ins 1) pos) stack))
             ((eq op 'jmp) (push (cons (aref ins 1) pos) stack))
             ((eq op 'save) (push (cons (1+ pc) pos) stack))
             ((eq op 'anchor)
              (when (ngit-ere-longest--anchor-ok (aref ins 1) subj pos)
                (push (cons (1+ pc) pos) stack)))
             (t (when (or (null best) (> pos best)) (setq best pos))))))))
    best))

(defun ngit-ere-vm-search (re subj from longest)
  "Leftmost match of compiled RE in SUBJ at or after FROM; set the match data.
Return the start or nil, or `unsupported' when the program is too large.
LONGEST asks for the POSIX longest end instead of the first-priority one.
The match data holds the groups of a match with that end."
  (let* ((ngit-ere-longest--icase (aref re 2))
         (ngit-ere-longest--newline (aref re 3))
         (ngit-ere--flags (vector (aref re 2) (aref re 3) nil
                                  (cond ((multibyte-string-p subj) 'wide)
                                        ((ngit-ere-utf8-p) 'ascii) (t 'byte))))
         (prog (ngit-ere-vm--program re)))
    (if (null prog) 'unsupported
      (let* ((code (car prog)) (len (length subj)) (stride (1+ len))
             (visited (make-hash-table :test 'eql))
             (caps (make-vector (* 2 (1+ (aref re 1))) nil))
             (start from) (found nil))
        (while (and (not found) (<= start len))
          (let ((end (ngit-ere-vm--first code subj start nil visited stride caps)))
            (if end (setq found (cons start end)) (setq start (1+ start)))))
        (when found
          (let ((end (cdr found)))
            (when longest
              (let ((best (ngit-ere-vm--longest code subj (car found))))
                (when (and best (/= best end))
                  (setq end best)
                  (fillarray caps nil)
                  (ngit-ere-vm--first code subj (car found) end
                                      (make-hash-table :test 'eql)
                                      stride caps))))
            (aset caps 0 (car found))
            (aset caps 1 end)
            (set-match-data (append caps nil))
            (car found)))))))

(provide 'ngit-ere-vm)

;;; ngit-ere-vm.el ends here
