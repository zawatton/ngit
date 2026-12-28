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
        (used (make-hash-table :test 'eql)) (passed nil) (left nil))
    (dolist (edit script)
      (let ((i (aref edit 0)) (old-end (+ (aref edit 0) (aref edit 2)))
            (j (aref edit 1)) (new-end (+ (aref edit 1) (aref edit 3))))
        (while (< i old-end)
          (let* ((line (aref old i)) (key (ngit-blame-move--key line)))
            (puthash key (append (gethash key candidates)
                                 (list (cons i (ngit-blame-move--score line)))) candidates))
          (setq i (1+ i)))
        (while (< j new-end) (puthash j t added) (setq j (1+ j)))))
    (dolist (range remain)
      (let ((final (car range)) (source (nth 1 range)) (end (+ (nth 1 range) (nth 2 range))))
        (while (< source end)
          (let* ((line (aref new source))
                 (key (ngit-blame-move--key line))
                 (choices (gethash key candidates)) (match nil))
            (while (and choices (not match))
              (when (and (not (gethash (caar choices) used))
                         (>= (cdar choices) minimum))
                (setq match (car choices)))
              (setq choices (cdr choices)))
            (unless (gethash source added) (setq match nil))
            (if match
                (progn (puthash (car match) t used)
                       (push (list final (car match) 1) passed))
              (push (list final source 1) left)))
          (setq final (1+ final) source (1+ source)))))
    (cons (nreverse passed)
          (ngit-blame-diff-normalize (nreverse left)))))

(provide 'ngit-blame-move)
;;; ngit-blame-move.el ends here
