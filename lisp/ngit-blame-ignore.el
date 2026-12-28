;;; ngit-blame-ignore.el --- ignored revisions for blame -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-rev)

(defun ngit-blame-ignore--resolve (repo text)
  "Resolve TEXT to a commit id in REPO, ignoring invalid names."
  (let ((hex (ngit-rev-try repo text)))
    (when hex
      (let ((commit (ngit-peel repo hex 'commit t)))
        (and commit (ngit--c-hex (ngit-commit commit)))))))

(defun ngit-blame-ignore--file (repo name set)
  "Read ignore revisions from NAME into SET, accepting Git's comment syntax."
  (let ((path (expand-file-name name (or (ngit-repo-toplevel repo) default-directory))))
    (when (file-readable-p path)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally path)
        (dolist (line (split-string (buffer-string) "\n" t))
          (let ((id (string-trim (replace-regexp-in-string "\\r$" "" line))))
            (unless (or (string-empty-p id) (string-prefix-p "#" id))
              (let ((hex (ngit-blame-ignore--resolve repo id)))
                (unless hex (ngit--die "fatal: invalid object name: %s" id))
                (puthash hex t set)))))))
    (when (not (file-readable-p path))
      (ngit--die "fatal: could not open object name list: %s" name))))

(defun ngit-blame-ignore-revisions (repo command-values)
  "Return ignored commit ids from REPO config and COMMAND-VALUES.
COMMAND-VALUES contains (rev . VALUE), (file . VALUE), or (clear)."
  (let ((set (make-hash-table :test 'equal)))
    (dolist (value (ngit-config-get-all repo "blame.ignoreRevsFile"))
      (when (and value (not (equal value "")))
        (ngit-blame-ignore--file repo value set)))
    (dolist (entry command-values)
      (pcase (car entry)
        ('clear (clrhash set))
        ('rev (let ((hex (ngit-blame-ignore--resolve repo (cdr entry))))
                (unless hex (ngit--die "fatal: cannot find revision %s to ignore" (cdr entry)))
                (puthash hex t set)))
        ('file (if (equal (cdr entry) "") (clrhash set)
                 (ngit-blame-ignore--file repo (cdr entry) set)))))
    set))

(defun ngit-blame-ignore--pair-counts (line)
  "Return the weighted byte-pair multiset of one line."
  (let ((bytes (append '(32) line '(32))) (counts (make-hash-table :test 'equal)) (prev nil))
    (dolist (c bytes)
      (setq c (cond ((or (= c 9) (= c 10) (= c 11) (= c 12) (= c 13) (= c 32)) 32)
                    ((and (>= c 65) (<= c 90)) (+ c 32))
                    (t c)))
      (when (and prev (not (and (= prev 32) (= c 32))))
        (let ((key (cons prev c))) (puthash key (1+ (gethash key counts 0)) counts)))
      (setq prev c))
    counts))

(defun ngit-blame-ignore--score (a b)
  (let ((score 0))
    (maphash (lambda (key count)
               (setq score (+ score (min count (gethash key b 0))))) a)
    score))

(defun ngit-blame-ignore--subtract (from used)
  "Subtract multiset USED from FROM, retaining only positive counts."
  (maphash (lambda (key count)
             (let ((left (- (gethash key from 0) count)))
               (if (> left 0) (puthash key left from) (remhash key from))))
           used))

(defun ngit-blame-ignore--match-hunk
    (new-lines old-lines new-start old-start tn pn expected-lines radius)
  "Return a vector mapping TN hunk lines to parent-local lines, or -1."
  (let ((new-keys (make-vector tn nil)) (old-keys (make-vector pn nil))
        (matches (make-vector tn -1)) (pending (make-vector tn t)) done)
    (dotimes (i tn)
      (aset new-keys i (ngit-blame-ignore--pair-counts (aref new-lines (+ new-start i)))))
    (dotimes (j pn)
      (aset old-keys j (ngit-blame-ignore--pair-counts (aref old-lines (+ old-start j)))))
    (while (not done)
      (let ((chosen-i nil) (chosen-j nil) (chosen-cert -1))
        (dotimes (i tn)
          (when (aref pending i)
            (let* ((expected (if expected-lines (aref expected-lines i)
                               (/ (* (1+ (* 2 i)) pn) (* 2 tn))))
                   (lo (max 0 (- expected radius)))
                   (hi (min (1- pn) (+ expected radius)))
                   (j nil) (best-j nil) (best-score 0) (second-score 0))
              ;; Matches chosen above and below this line bound its search.
              ;; Git keeps each hunk's inferred mapping monotone.
              (dotimes (k tn)
                (when (and (not (aref pending k)) (>= (aref matches k) 0))
                  (if (< k i)
                      (setq lo (max lo (aref matches k)))
                    (when (> k i)
                      (setq hi (min hi (aref matches k)))))))
              (setq j lo)
              (while (<= j hi)
                (let* ((common (ngit-blame-ignore--score (aref new-keys i) (aref old-keys j)))
                       (score (* common (- 1000 (abs (- j expected))))))
                  (cond ((> score best-score)
                         (setq second-score best-score best-score score best-j j))
                        ((> score second-score) (setq second-score score))))
                (setq j (1+ j)))
              (when (and best-j (> best-score 0))
                (let ((certainty (- (* 2 best-score) second-score)))
                  (when (> certainty chosen-cert)
                    (setq chosen-i i chosen-j best-j chosen-cert certainty)))))))
        (if (null chosen-i)
            (setq done t)
          (aset matches chosen-i chosen-j)
          (aset pending chosen-i nil)
          (ngit-blame-ignore--subtract (aref old-keys chosen-j)
                                       (aref new-keys chosen-i)))))
    matches))

(defun ngit-blame-ignore--hunks (script parent-count)
  "Return paired and insertion edit hunks from SCRIPT in coordinate order."
  (let (hunks)
    (dolist (edit script)
      (let ((old-start (aref edit 0)) (new-start (aref edit 1))
            (pn (aref edit 2)) (tn (aref edit 3)))
        ;; Git only guesses within the replaced parent side of this hunk.
        ;; Insertions have no parent lines and cannot be assigned by matching.
        (when (and (> pn 0) (> tn 0))
          (push (vector new-start old-start tn pn nil (min 10 (1- pn))) hunks))))
    (nreverse hunks)))

(defun ngit-blame-ignore-pass (ranges current parent script)
  "Map remaining RANGES through ignored hunks in SCRIPT.
CURRENT and PARENT are line vectors; every new line in each hunk participates."
  (let ((requested (make-vector (length current) -1))
        (mapping (make-vector (length current) -1)) (passed nil) (remain nil))
    (dolist (range ranges)
      (let ((final (car range)) (src (cadr range)) (count (caddr range)))
        (while (> count 0)
          (aset requested src final)
          (setq final (1+ final) src (1+ src) count (1- count)))))
    (dolist (hunk (ngit-blame-ignore--hunks script (length parent)))
      (let ((new-start (aref hunk 0)) (old-start (aref hunk 1))
            (tn (aref hunk 2)) (pn (aref hunk 3)) (expected (aref hunk 4))
            (radius (aref hunk 5)))
        (when (and (> tn 0) (> pn 0) (>= new-start 0) (>= old-start 0)
                   (<= (+ new-start tn) (length current))
                   (<= (+ old-start pn) (length parent)))
          (let ((matches (ngit-blame-ignore--match-hunk
                          current parent new-start old-start tn pn expected radius)))
            (dotimes (i tn)
              (when (>= (aref matches i) 0)
                (aset mapping (+ new-start i) (+ old-start (aref matches i)))))))))
    (dotimes (src (length current))
      (let ((final (aref requested src)))
        (when (>= final 0)
          (let ((old (aref mapping src)))
            (if (>= old 0) (push (list final old 1) passed)
              (push (list final src 1) remain))))))
    (cons (nreverse passed) (nreverse remain))))

(provide 'ngit-blame-ignore)
;;; ngit-blame-ignore.el ends here
