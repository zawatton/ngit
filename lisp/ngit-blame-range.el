;;; ngit-blame-range.el --- optional blame range options -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-blame-range-option-p (argument option)
  "Return non-nil when ARGUMENT unambiguously abbreviates OPTION."
  (and (string-prefix-p argument option)
       (> (length argument) 2)
       (= 1 (length (seq-filter (lambda (name) (string-prefix-p argument name))
                                '("--first-parent" "--reverse" "--root" "--range"))))))

(defvar ngit-blame--range-boundaries nil)
(defvar ngit-blame--range-since nil)

(defun ngit-blame-range-parse-date (text)
  "Parse blame's revision date limit TEXT to epoch seconds."
  (require 'ngit-date)
  (ngit--parse-approxidate text))

(defun ngit-blame-range-excluded (repo revision)
  "Return the commits reachable from REVISION, including REVISION itself."
  (let ((seen (make-hash-table :test 'equal)) (todo nil))
    (let ((hex (ngit-rev-try repo revision)))
      (unless hex (ngit--die "fatal: bad revision '%s'" revision))
      (let ((commit (ngit-peel repo hex 'commit t)))
        (unless commit (ngit--die "fatal: Non commit %s?" revision))
        (push (ngit-commit commit) todo)))
    (while todo
      (let* ((commit (pop todo)) (hex (ngit--c-hex commit)))
        (unless (gethash hex seen)
          (puthash hex t seen)
          (ngit-parse-commit-object repo commit)
          (setq todo (append (ngit--c-orig-parents commit) todo)))))
    seen))

(defun ngit-blame-range-split (repo revision)
  "Parse REVISION as A..B and return (B . boundary-table), or nil."
  (let ((dots (string-match "\\.\\." revision)))
    (when dots
      (let ((left (substring revision 0 dots))
            (right (substring revision (+ dots 2))))
        (when (or (string= left "") (string= right ""))
          (ngit--die "fatal: bad revision '%s'" revision))
        (cons right (ngit-blame-range-excluded repo left))))))

(defun ngit-blame-range-map-line (line script)
  "Map old LINE through a blame edit SCRIPT, or return nil if deleted."
  (let ((delta 0) (edits script) (answer nil) (done nil))
    (while (and edits (not done))
      (let* ((edit (car edits)) (old (aref edit 0)) (new (aref edit 1))
             (old-count (aref edit 2)) (new-count (aref edit 3)))
        (cond
         ((< line old) (setq answer (+ line delta) done t))
         ((and (> old-count 0) (< line (+ old old-count)))
          (setq answer nil done t))
         (t (setq delta (+ delta (- new-count old-count)) edits (cdr edits))))))
    (unless done (setq answer (+ line delta)))
    answer))

(defun ngit-blame-range-reverse-owners (repo start target path first-parent)
  "Return reverse blame owners for lines in START up to TARGET."
  (let* ((start-hex (ngit--c-hex (aref start 0)))
         (raw (or (ngit-rev-try repo target)
                  (ngit--die "fatal: bad revision '%s'" target)))
         (target-hex (or (ngit-peel repo raw 'commit t)
                         (ngit--die "fatal: Non commit %s?" target)))
         (seen (make-hash-table :test 'equal))
         (todo (list (ngit-commit target-hex)))
         (pending nil) (processed (make-hash-table :test 'equal))
         (positions-by-commit (make-hash-table :test 'equal))
         (data (ngit-blame--blob repo (aref start 2) path))
         (lines (ngit-blame--lines data))
         (positions (make-vector (length lines) nil))
         (owners (make-vector (length lines) nil)))
    (dotimes (i (length lines))
      (aset positions i i)
      (aset owners i (cons start i)))
    (puthash start-hex positions positions-by-commit)
    (puthash start-hex t processed)
    (puthash start-hex t seen)
    (while todo
      (let* ((commit (pop todo)) (hex (ngit--c-hex commit)))
        (unless (or (string= hex start-hex) (gethash hex seen))
          (puthash hex t seen)
          (push commit pending)
          (ngit-parse-commit-object repo commit)
          (dolist (parent (if first-parent
                              (and (ngit--c-orig-parents commit)
                                   (list (car (ngit--c-orig-parents commit))))
                            (ngit--c-orig-parents commit)))
            (unless (or (string= (ngit--c-hex parent) start-hex)
                        (gethash (ngit--c-hex parent) seen))
              (push parent todo))))))
    (unless (or (string= target-hex start-hex) (gethash start-hex seen))
      (ngit--die "fatal: %s is not an ancestor of %s" start-hex target))
    ;; Repeatedly settle commits after their in-range parents.
    (while pending
      (let ((ready nil) (tail pending))
        (while (and tail (not ready))
          (let* ((commit (car tail)) (parents (ngit--c-orig-parents commit)))
            (when (seq-every-p (lambda (parent)
                                 (or (not (gethash (ngit--c-hex parent) seen))
                                     (gethash (ngit--c-hex parent) processed))) parents)
              (setq ready commit)))
          (setq tail (cdr tail)))
        (unless ready (setq ready (car pending)))
        (setq pending (delq ready pending))
        (let* ((hex (ngit--c-hex ready))
               (next (ngit-blame--origin repo ready path))
               (next-positions (make-vector (length lines) nil)))
          (when next
            (dolist (parent (ngit--c-orig-parents ready))
              (let* ((ph (ngit--c-hex parent))
                     (parent-positions (gethash ph positions-by-commit))
                     (parent-origin (if (string= ph start-hex) start
                                      (and parent-positions
                                           (ngit-blame--origin repo parent path))))
                     (script (and parent-origin
                                  (ngit-blame--script repo parent-origin next))))
                (when parent-positions
                  (dotimes (i (length lines))
                    (let ((pos (aref parent-positions i)))
                      (when (numberp pos)
                        (let ((mapped (ngit-blame-range-map-line pos script)))
                          (when (numberp mapped)
                            (aset next-positions i mapped)
                            (aset owners i (cons next mapped))))))))))
          (puthash hex next-positions positions-by-commit)
          (puthash hex t processed)))))
    owners))

(provide 'ngit-blame-range)
;;; ngit-blame-range.el ends here
