;;; ngit-log-line.el --- line history for log -*- lexical-binding: t; -*-

;;; Commentary:

;; The initial log -L path reuses blame's line ancestry walk.  It is loaded
;; only for a log command that contains -L.

;;; Code:

(require 'ngit-blame)

(defun ngit-log-line--split-spec (spec)
  "Split line-range SPEC into its range and file parts."
  (let ((colon (string-match ":[^:]*\\'" spec)))
    (unless colon (ngit--die-with 129 "fatal: -L requires a range and file"))
    (cons (substring spec 0 colon) (substring spec (1+ colon)))))

(defun ngit-log-line--file-lines (repo commit path)
  "Return PATH's lines at COMMIT, or nil when the path is absent."
  (let ((origin (ngit-blame--origin repo commit path)))
    (when origin (ngit-blame--lines (ngit-blame--blob repo (aref origin 2) path)))))

(defun ngit-log-line--history (repo commit path range)
  "Return commits that changed selected lines in RANGE along first parents."
  (let ((current commit) (result nil))
    (while current
      (ngit-parse-commit-object repo current)
      (let* ((lines (ngit-log-line--file-lines repo current path))
             (parent (car (ngit--c-orig-parents current)))
             (old-lines (and parent (ngit-log-line--file-lines repo parent path)))
             (changed nil))
        (when lines
          (let ((i (car range)))
            (while (and (< i (cdr range)) (not changed))
              (when (or (not old-lines) (>= i (length old-lines))
                        (not (equal (aref lines i) (aref old-lines i))))
                (setq changed t))
              (setq i (1+ i))))
          (when changed (push (ngit--c-hex current) result)))
        (setq current parent)))
    (nreverse result)))

(defun ngit-log-line--run (repo args)
  "Run the supported suppressed-patch subset of log -L in REPO."
  (let ((rest args) (range-spec nil) (path nil) (rev "HEAD") (options nil)
        (suppress nil) (literal nil))
    (while rest
      (let ((arg (pop rest)))
        (cond
         ((string= arg "--") (setq literal t))
         ((and (not literal) (string= arg "-L"))
          (unless rest (ngit--option-missing "log" arg))
          (let ((parts (ngit-log-line--split-spec (pop rest))))
            (setq range-spec (car parts) path (cdr parts))))
         ((and (not literal) (string-prefix-p "-L" arg))
          (let ((parts (ngit-log-line--split-spec (substring arg 2))))
            (setq range-spec (car parts) path (cdr parts))))
         ((member arg '("-s" "--no-patch"))
          (setq suppress t options (append options (list arg))))
         ((member arg '("--oneline" "--graph" "--color" "--no-color"))
          (setq options (append options (list arg))))
         ((or (string-prefix-p "--format=" arg) (string-prefix-p "--pretty=" arg))
          (setq options (append options (list arg))))
         ((and (not literal) (string-prefix-p "-" arg))
          (ngit--die "fatal: unsupported log -L option %s" arg))
         ((not literal) (setq rev arg))
         (t (ngit--die "fatal: unsupported log -L path %s" arg)))))
    (unless (and range-spec path)
      (ngit--die-with 129 "fatal: -L requires a range and file"))
    (unless suppress
      (ngit--die "fatal: log -L currently requires -s or --no-patch"))
    (let* ((raw (or (ngit-rev-try repo rev)
                    (ngit--die "fatal: bad revision '%s'" rev)))
           (hex (or (ngit-peel repo raw 'commit t)
                    (ngit--die "fatal: Non commit %s?" rev)))
           (commit (ngit-commit hex))
           (ngit-blame--origins (make-hash-table :test 'equal))
           (ngit-blame--entries (make-hash-table :test 'equal))
           (ngit-blame--blobs (make-hash-table :test 'equal))
           (ngit-blame--recent nil)
           (ngit-blame--diff-state (ngit-blame-diff-state nil))
           (ngit-blame--convert nil)
           (start (ngit-blame--origin repo commit path))
           (found nil))
      (unless start (ngit--die "fatal: no such path %s in %s" path rev))
      (let* ((lines (ngit-blame--lines (ngit-blame--blob repo (aref start 2) path)))
             (range (car (ngit-blame--ranges (list range-spec) lines path)))
             (selected nil))
        (unless range (ngit--die "fatal: invalid line range %s" range-spec))
        (let ((i (car range)))
          (while (< i (cdr range))
            (push (cons i i) selected)
            (setq i (1+ i))))
        (setq found (ngit-log-line--history repo commit path range))
        (when found
          (ngit--cmd-log-impl
           repo (append options (list "--no-walk=unsorted") found)))))))

(provide 'ngit-log-line)

;;; ngit-log-line.el ends here
