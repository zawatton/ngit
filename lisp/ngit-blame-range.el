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

(defun ngit-blame-range-map-line (line script &optional old-lines new-lines)
  "Map old LINE through SCRIPT, recognizing a uniquely moved equal line."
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
    (or answer
        (when (and old-lines new-lines (< line (length old-lines)))
          (let ((i 0) (found nil) (matches 0) (text (aref old-lines line)))
            (while (< i (length new-lines))
              (when (string= text (aref new-lines i))
                (setq found i matches (1+ matches)))
              (setq i (1+ i)))
            (and (= matches 1) found))))))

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
            (dolist (parent (if first-parent
                                (and (ngit--c-orig-parents ready)
                                     (list (car (ngit--c-orig-parents ready))))
                              (ngit--c-orig-parents ready)))
              (let* ((ph (ngit--c-hex parent))
                     (parent-positions (gethash ph positions-by-commit))
                     (parent-origin (if (string= ph start-hex) start
                                      (and parent-positions
                                           (ngit-blame--origin repo parent path))))
                     (parent-lines (and parent-origin
                                        (ngit-blame--lines
                                         (ngit-blame--blob repo (aref parent-origin 2) path))))
                     (next-lines (and next
                                      (ngit-blame--lines
                                       (ngit-blame--blob repo (aref next 2) path))))
                     (script (and parent-origin
                                  (ngit-blame--script repo parent-origin next))))
                (when parent-positions
                  (dotimes (i (length lines))
                    (let ((pos (aref parent-positions i)))
                      (when (numberp pos)
                        (let ((mapped (ngit-blame-range-map-line
                                       pos script parent-lines next-lines)))
                          (when (numberp mapped)
                            (aset next-positions i mapped)
                            (aset owners i (cons next mapped))))))))))
          (puthash hex next-positions positions-by-commit)
          (puthash hex t processed)))))
    owners))

(provide 'ngit-blame-range)
;;; ngit-blame-range.el ends here
