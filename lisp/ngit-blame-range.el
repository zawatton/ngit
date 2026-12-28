;;; ngit-blame-range.el --- optional blame range options -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-blame-range-option-p (argument option)
  "Return non-nil when ARGUMENT unambiguously abbreviates OPTION."
  (and (string-prefix-p argument option)
       (> (length argument) 2)
       (= 1 (length (seq-filter (lambda (name) (string-prefix-p argument name))
                                '("--first-parent" "--reverse" "--root"
                                  "--color-lines" "--color-by-age"
                                  "--no-color-lines" "--no-color-by-age"
                                  "--since" "--after" "--until" "--before"))))))

(defvar ngit-blame--range-boundaries nil)
(defvar ngit-blame--range-since nil)

(defun ngit-blame-range-parse-date (text)
  "Parse blame's revision date limit TEXT to epoch seconds."
  (require 'ngit-date)
  (ngit--parse-approxidate text))

(defun ngit-blame-range-color (repo slot)
  "Return (START . RESET) for color SLOT when REPO's blame output is forced."
  (let ((when-color (or (ngit-config-get repo "color.blame")
                        (ngit-config-get repo "color.ui"))))
    (when (equal when-color "always")
      (require 'ngit-diff-palette)
      (let ((start (ngit-diff-palette-parse
                    (or (ngit-config-get repo (concat "color.blame." slot))
                        (if (string= slot "repeatedLines") "cyan" "")))))
        (when (and start (not (eq start 'normal)))
          (cons start "\e[m"))))))

(defun ngit-blame-range-age-buckets (repo)
  "Return (THRESHOLD . STYLE) buckets for highlightRecent in REPO."
  (require 'ngit-diff-palette)
  (require 'ngit-date)
  (let* ((setting (or (ngit-config-get repo "color.blame.highlightRecent")
                      "blue,12 months ago,white"))
         (parts (mapcar #'string-trim (split-string setting "," nil)))
         (buckets nil))
    (when (or (< (length parts) 1) (= (% (length parts) 2) 0))
      (ngit--die "fatal: invalid color.blame.highlightRecent"))
    (while (cdr parts)
      (let ((style (ngit-diff-palette-parse (car parts)))
            (date (ngit--parse-approxidate (cadr parts))))
        (unless style (ngit--die "fatal: invalid color in color.blame.highlightRecent"))
        (push (cons date (cons style "\e[m")) buckets))
      (setq parts (cddr parts)))
    (setq buckets (nreverse buckets))
    (setq buckets (append buckets
                          (list (cons most-positive-fixnum
                                      (cons (ngit-diff-palette-parse (car parts)) "\e[m")))))
    buckets))

(defun ngit-blame-range-age-style (buckets timestamp)
  "Select the highlightRecent color in BUCKETS for TIMESTAMP."
  (let ((rest buckets))
    (while (and (cdr rest) (> timestamp (caar rest)))
      (setq rest (cdr rest)))
    (cdar rest)))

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
        (unless (and (ngit-rev-try repo left) (ngit-rev-try repo right))
          (ngit--die "fatal: bad revision '%s'" revision))
        (cons right (ngit-blame-range-excluded repo left))))))

(defun ngit-blame-range-map-line (line script &optional _old-lines _new-lines)
  "Map old LINE through SCRIPT, returning nil when it was deleted or moved."
  (let ((delta 0) (edits script) (answer nil) (done nil))
    (while (and edits (not done))
      (let* ((edit (car edits)) (old (aref edit 0))
             (old-count (aref edit 2)) (new-count (aref edit 3)))
        (cond
         ((< line old) (setq answer (+ line delta) done t))
         ((and (> old-count 0) (< line (+ old old-count)))
          (setq answer nil done t))
         (t (setq delta (+ delta (- new-count old-count)) edits (cdr edits))))))
    (unless done (setq answer (+ line delta)))
    answer))

(defun ngit-blame-range-line-same (left right)
  "Compare line contents while allowing only a missing final newline."
  (or (equal left right)
      (let* ((left-newline (string-suffix-p "\n" left))
             (right-newline (string-suffix-p "\n" right))
             (left-end (if left-newline
                           (if (string-suffix-p "\r\n" left) (- (length left) 2)
                             (1- (length left)))
                         (length left)))
             (right-end (if right-newline
                            (if (string-suffix-p "\r\n" right) (- (length right) 2)
                              (1- (length right)))
                          (length right))))
        (and (not (eq left-newline right-newline))
             (equal (substring left 0 left-end)
                    (substring right 0 right-end))))))

(defun ngit-blame-range-unique-line (line lines)
  "Return LINE's sole position in LINES, or nil if it is not unique."
  (let ((found nil) (count 0) (i 0))
    (dotimes (i (length lines))
      (when (ngit-blame-range-line-same line (aref lines i))
        (setq found i count (1+ count))))
    (and (= count 1) found)))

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
         (owners-by-commit (make-hash-table :test 'equal))
         (data (ngit-blame--blob repo (aref start 2) path))
         (lines (ngit-blame--lines data))
         (positions (make-vector (length lines) nil))
         (owners (make-vector (length lines) nil)))
    (dotimes (i (length lines))
      (aset positions i i)
      (aset owners i (cons start i)))
    (puthash start-hex positions positions-by-commit)
    (puthash start-hex owners owners-by-commit)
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
               (next-positions (make-vector (length lines) nil))
               (next-owners (make-vector (length lines) nil))
               (prior-parent (car (ngit--c-orig-parents ready)))
               (prior (and prior-parent
                           (gethash (ngit--c-hex prior-parent) owners-by-commit))))
          (when (vectorp prior)
            (dotimes (i (min (length lines) (length prior)))
              (aset next-owners i (aref prior i))))
          (when next
            (dolist (parent (if first-parent
                                (and (ngit--c-orig-parents ready)
                                     (list (car (ngit--c-orig-parents ready))))
                              (ngit--c-orig-parents ready)))
              (let* ((ph (ngit--c-hex parent))
                     (parent-positions (gethash ph positions-by-commit))
                     (parent-owners (gethash ph owners-by-commit))
                     (parent-origin (if (string= ph start-hex) start
                                      (and parent-positions
                                           (ngit-blame--origin repo parent path))))
                     (parent-lines (and parent-origin
                                        (ngit-blame--lines
                                         (ngit-blame--blob repo (aref parent-origin 2) path))))
                     (next-lines (ngit-blame--lines
                                  (ngit-blame--blob repo (aref next 2) path)))
                     (script (and parent-origin
                                  (ngit-blame--script repo parent-origin next))))
                (when parent-positions
                  (dotimes (i (length lines))
                    (let ((pos (aref parent-positions i)))
                      (when (numberp pos)
                        (let* ((mapped (ngit-blame-range-map-line
                                        pos script parent-lines next-lines))
                               (fallback
                                (and (not (numberp mapped))
                                     (> (length (ngit--c-orig-parents ready)) 1)
                                     parent-lines (< pos (length parent-lines))
                                     (let ((line (aref parent-lines pos)))
                                       (and (numberp (ngit-blame-range-unique-line
                                                      line parent-lines))
                                            (ngit-blame-range-unique-line
                                             line next-lines))))))
                          (when (and (or (numberp mapped) (numberp fallback))
                                     (not (numberp (aref next-positions i))))
                            (aset next-positions i (or mapped fallback))
                            (aset next-owners i
                                  (if fallback
                                      (or (and (vectorp parent-owners)
                                               (< i (length parent-owners))
                                               (aref parent-owners i))
                                          (cons start i))
                                    (cons next (or mapped fallback)))))
                          (when (and (not (numberp mapped)) (not (numberp fallback))
                                     (not (numberp (aref next-positions i)))
                                     (vectorp parent-owners)
                                     (< i (length parent-owners)))
                            (aset next-owners i (aref parent-owners i)))))))))
          (puthash hex next-positions positions-by-commit)
          (puthash hex next-owners owners-by-commit)
          (puthash hex t processed))))))
    (let ((result (or (gethash target-hex owners-by-commit) owners)))
      result)))

(provide 'ngit-blame-range)
;;; ngit-blame-range.el ends here
