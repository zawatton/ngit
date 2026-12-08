;;; ngit-lines.el --- native line scans -*- lexical-binding: t; -*-

;;; Commentary:
;; `string-search' with a START position costs time proportional to the
;; scanned span on the supported NeLisp runtime, so whole inputs are split
;; directly.  (Runtimes before 2026-12 converted the complete input on each
;; call and needed chunked scans.)

;;; Code:

(defun ngit-lines (data)
  "Split DATA at LF, retaining empty fields, including the final field."
  (let ((start 0) (size (length data)) (lines nil) nl)
    (while (and (< start size) (setq nl (string-search "\n" data start)))
      (push (substring data start nl) lines)
      (setq start (1+ nl)))
    (push (substring data start) lines)
    (nreverse lines)))

(provide 'ngit-lines)
;;; ngit-lines.el ends here
