;;; ngit-blame-ignore.el --- ignored revisions for blame -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-rev)

;; What git 2.47 does was found by experiment: a line of a revisions file is
;; a complete object id after the comment and the blanks around it are gone; one
;; which names no commit of this repository is passed over.  --ignore-rev
;; takes any revision and insists on a commit.
(defun ngit-blame-ignore--commit (repo hex)
  "Return the id of the commit HEX names in REPO, or nil."
  (when (and hex (ngit-object-exists-p repo (ngit-unhex hex)))
    (ngit-peel repo hex 'commit t)))

(defun ngit-blame-ignore--file (repo name set)
  "Add the commits listed in the file NAME to SET.
A relative NAME starts at the top of the work tree, also in a subdirectory."
  (let ((path (expand-file-name name (or (ngit-repo-toplevel repo) default-directory))))
    (unless (and (file-readable-p path) (not (file-directory-p path)))
      (ngit--die "fatal: could not open object name list: %s" name))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally path)
      (dolist (line (split-string (buffer-string) "\n" t))
        (let ((id (string-trim (substring line 0 (string-match "[#\0]" line)))))
          (unless (string-empty-p id)
            (unless (and (= (length id) ngit-hash-hex)
                         (string-match-p "\\`[0-9a-fA-F]+\\'" id))
              (ngit--die "fatal: invalid object name: %s" id))
            (let ((hex (ngit-blame-ignore--commit repo (downcase id))))
              (when hex (puthash hex t set)))))))))

(defun ngit-blame-ignore-revisions (repo values)
  "Return the set of ignored commit ids from REPO's settings and VALUES.
VALUES holds (rev . REV), (file . NAME), (clear-revs) and (clear-files) in
command line order; an empty NAME there also clears the files before it."
  (let ((set (make-hash-table :test 'equal)) (files nil) (revs nil))
    ;; An empty setting clears nothing.
    (dolist (name (ngit-config-get-all repo "blame.ignoreRevsFile"))
      (unless (member name '(nil "")) (push name files)))
    (dolist (value values)
      (pcase (car value)
        ('clear-revs (setq revs nil))
        ('clear-files (setq files nil))
        ('rev (push (cdr value) revs))
        ('file (if (equal (cdr value) "") (setq files nil) (push (cdr value) files)))))
    (dolist (name (nreverse files)) (ngit-blame-ignore--file repo name set))
    (dolist (rev (nreverse revs))
      (let ((hex (ngit-blame-ignore--commit
                  repo (if (and (= (length rev) ngit-hash-hex)
                                (string-match-p "\\`[0-9a-fA-F]+\\'" rev))
                           (downcase rev)
                         (ngit-rev-try repo rev)))))
        (unless hex (ngit--die "fatal: cannot find revision %s to ignore" rev))
        (puthash hex t set)))
    set))

(defun ngit-blame-ignore-mark (flags guessed kept)
  "Return the marks of a line with FLAGS before its commit id.
GUESSED and KEPT tell which of the two marks are wanted."
  (concat (and kept (/= 0 (logand 2 flags)) "*")
          (and guessed (/= 0 (logand 1 flags)) "?")))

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

(defun ngit-blame-ignore--parent-key (keys lines at)
  "Return the pairs of line AT of LINES that no match has used, cached in KEYS."
  (or (aref keys at)
      (aset keys at (ngit-blame-ignore--pair-counts (aref lines at)))))

(defun ngit-blame-ignore--match-hunk
    (new-lines old-lines parent-keys new-start old-start tn pn expected-lines radius)
  "Return a vector mapping TN hunk lines to parent-local lines, or -1.
PARENT-KEYS caches the pairs of OLD-LINES; a match takes its pairs away."
  (let ((new-keys (make-vector tn nil)) (old-keys (make-vector pn nil))
        (matches (make-vector tn -1)) (pending (make-vector tn t)) done)
    (dotimes (i tn)
      (aset new-keys i (ngit-blame-ignore--pair-counts (aref new-lines (+ new-start i)))))
    (dotimes (j pn)
      (aset old-keys j (ngit-blame-ignore--parent-key parent-keys old-lines (+ old-start j))))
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
        (when (> tn 0)
          (push (vector new-start old-start tn pn nil (min 10 (max 0 (1- pn)))) hunks))))
    (nreverse hunks)))

(defun ngit-blame-ignore--scan (key line parent parent-keys)
  "Return the line of the whole parent most like KEY of new line LINE, or -1.
What matches took from PARENT-KEYS no longer counts.
A line counts from ten common pairs on; of equals the one nearest to LINE wins,
of two equally near ones the later."
  (let ((best -1) (best-score 10) (j 0) (count (length parent-keys)))
    (while (< j count)
      (let ((score (ngit-blame-ignore--score
                    key (ngit-blame-ignore--parent-key parent-keys parent j))))
        (when (or (> score best-score)
                  (and (= score best-score)
                       (or (< best 0) (<= (abs (- j line)) (abs (- best line))))))
          (setq best j best-score score)))
      (setq j (1+ j)))
    best))

(defun ngit-blame-ignore-pass (ranges current parent script)
  "Map remaining RANGES through ignored hunks in SCRIPT.
CURRENT and PARENT are line vectors; every new line in each hunk participates."
  (let ((requested (make-vector (length current) -1))
        (mapping (make-vector (length current) -1))
        (hunk-of (make-vector (length current) -1)) (passed nil) (remain nil) (parent-keys (make-vector (length parent) nil)))
    (dolist (range ranges)
      (let ((final (car range)) (src (cadr range)) (count (caddr range)))
        (while (> count 0)
          (aset requested src final)
          (setq final (1+ final) src (1+ src) count (1- count)))))
    (dolist (hunk (ngit-blame-ignore--hunks script (length parent)))
      (let ((new-start (aref hunk 0)) (old-start (aref hunk 1))
            (tn (aref hunk 2)) (pn (aref hunk 3)) (expected (aref hunk 4))
            (radius (aref hunk 5)))
        (when (and (> tn 0) (>= new-start 0) (>= old-start 0)
                   (<= (+ new-start tn) (length current))
                   (<= (+ old-start pn) (length parent)))
          (let ((matches (ngit-blame-ignore--match-hunk
                          current parent parent-keys new-start old-start tn pn expected radius)))
            (dotimes (i tn)
              (let ((line (+ new-start i)))
                (aset hunk-of line new-start)
                (cond
                 ((>= (aref matches i) 0)
                  (aset mapping line (+ old-start (aref matches i))))
                 ;; Nothing alike in the hunk: any line of the parent will do.
                 ((>= (aref requested line) 0)
                  (aset mapping line
                        (ngit-blame-ignore--scan
                         (ngit-blame-ignore--pair-counts (aref current line))
                         line parent parent-keys))))))))))
    ;; Neighbours of one range and one hunk stay together.
    (dolist (range ranges)
      (let ((final (car range)) (src (nth 1 range)) (last nil) (guessed nil))
        (dotimes (_ (nth 2 range))
          (let* ((old (aref mapping src)) (to (if (>= old 0) old src)))
            (if (and last (eq guessed (>= old 0)) (= to (+ (nth 1 last) (nth 2 last)))
                     (= (aref hunk-of src) (aref hunk-of (1- src))))
                (setcar (nthcdr 2 last) (1+ (nth 2 last)))
              (setq last (list final to 1) guessed (>= old 0))
              (if guessed (push last passed) (push last remain))))
          (setq final (1+ final) src (1+ src)))))
    (cons (nreverse passed) (nreverse remain))))

(provide 'ngit-blame-ignore)
;;; ngit-blame-ignore.el ends here
