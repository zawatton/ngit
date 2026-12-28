;;; ngit-blame-move.el --- moved-line detection for blame -*- lexical-binding: t; -*-

;;; Commentary:
;; This module is loaded only when blame asks to find moved lines.

;;; Code:

(defun ngit-blame-move--score (line)
  "Return Git's alphanumeric score for LINE."
  (let ((i 0) (n (length line)) (score 0))
    (while (< i n)
      (let ((c (aref line i)))
        (when (or (and (<= ?a c) (<= c ?z))
                  (and (<= ?A c) (<= c ?Z))
                  (and (<= ?0 c) (<= c ?9)))
          (setq score (1+ score))))
      (setq i (1+ i)))
    score))

(defun ngit-blame-move--key (line)
  "Return the matching key for LINE, honoring blame's -w option."
  (if (and (boundp 'ngit-blame--diff-state)
           (aref ngit-blame--diff-state 2))
      (replace-regexp-in-string "[ \t\r\n]+" "" line t t)
    line))

(defun ngit-blame-move-pass (old new script remain minimum)
  "Find same-file moved lines in REMAIN between OLD and NEW.
SCRIPT is the edit script and MINIMUM is the score threshold.
Return (PASSED . REMAIN) in blame range format."
  (let ((candidates (make-hash-table :test 'equal)) (added (make-hash-table :test 'eql))
        (used (make-hash-table :test 'eql))
        (mapping (make-hash-table :test 'eql)) (passed nil) (left nil))
    (let ((i 0))
      (while (< i (length old))
        (let* ((line (aref old i)) (key (ngit-blame-move--key line)))
          (puthash key (append (gethash key candidates)
                               (list (cons i (ngit-blame-move--score line)))) candidates))
        (setq i (1+ i))))
    (dolist (edit script)
      (let ((j (aref edit 1)) (new-end (+ (aref edit 1) (aref edit 3))))
        (while (< j new-end) (puthash j t added) (setq j (1+ j)))))
    (dolist (range remain)
      (let ((final (car range)) (source (nth 1 range)) (end (+ (nth 1 range) (nth 2 range))))
        (while (< source end)
          (let* ((line (aref new source))
                 (key (ngit-blame-move--key line))
                 (choices (gethash key candidates)) (old-index (gethash source mapping)))
            (while (and (gethash source added) (null old-index)
                        (not (gethash source mapping)) choices)
              (let ((candidate (caar choices)) (j 0) (score 0) (valid t))
                (while (and valid (gethash (+ source j) added)
                            (< (+ candidate j) (length old))
                            (string= (ngit-blame-move--key (aref new (+ source j)))
                                     (ngit-blame-move--key (aref old (+ candidate j)))))
                  (setq score (+ score (ngit-blame-move--score (aref old (+ candidate j))))
                        j (1+ j)))
                (when (and (> j 0) (/= candidate source) (>= score minimum)
                           (not (gethash candidate used)))
                  (let ((k 0))
                    (while (< k j)
                      (puthash (+ candidate k) t used)
                      (puthash (+ source k) (+ candidate k) mapping)
                      (setq k (1+ k)))))
                (setq choices (cdr choices))))
            (setq old-index (gethash source mapping))
            (if old-index
                (push (list final old-index 1) passed)
              (push (list final source 1) left)))
          (setq final (1+ final) source (1+ source)))))
    (cons (nreverse passed)
          (ngit-blame-diff-normalize (nreverse left)))))

(provide 'ngit-blame-move)
;;; ngit-blame-move.el ends here
