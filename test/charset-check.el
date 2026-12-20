;;; charset-check.el --- Run the cases of charset-check.py -*- lexical-binding: t; -*-
(let ((lisp (getenv "NGIT_TEST_LISP")) (good 0) (bad 0) data
      (bytes (lambda (hex) (if (string= hex "-") ""
                             (let ((out nil) (i 0))
                               (while (< i (length hex))
                                 (push (string-to-number (substring hex i (+ i 2)) 16) out)
                                 (setq i (+ i 2)))
                               (apply #'unibyte-string (nreverse out)))))))
  (setq load-path (cons lisp load-path))
  (require 'ngit-charset)
  (setq data (with-temp-buffer (insert-file-contents (getenv "NGIT_TEST_CASES")) (buffer-string)))
  (dolist (line (split-string data "\n" t))
    (let* ((word (split-string line " "))
           (want (if (string= (nth 2 word) "!") nil (funcall bytes (nth 2 word))))
           (got (ngit-charset-to-utf8 (funcall bytes (nth 1 word)) (nth 0 word))))
      (if (equal got want) (setq good (1+ good))
        (setq bad (1+ bad))
        (when (<= bad 20) (princ (format "FAIL %s got %S\n" line got))))))
  (princ (format "charset: %d passed, %d failed\n" good bad)))
