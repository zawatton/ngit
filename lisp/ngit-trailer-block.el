;;; ngit-trailer-block.el --- Recognize Git trailer blocks -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(defconst ngit-trailer-block--generated
  '("Signed-off-by: " "(cherry picked from commit "))

(defun ngit-trailer-block-blank-p (line)
  (string-match-p "\\`[ \t\r]*\\'" line))

(defun ngit-trailers--separator (line separators)
  (let ((i 0))
    (while (and (< i (length line))
                (let ((byte (aref line i)))
                  (or (<= ?a byte ?z) (<= ?A byte ?Z) (<= ?0 byte ?9) (= byte ?-))))
      (setq i (1+ i)))
    (when (> i 0)
      (while (and (< i (length line)) (memq (aref line i) '(32 9)))
        (setq i (1+ i)))
      (when (and (< i (length line)) (string-search (substring line i (1+ i)) separators))
        i))))

(defun ngit-trailer-block-start (lines separators known-keys comment)
  "Find the trailer paragraph in LINES, a vector without its ignored suffix."
  (let* ((end (length lines))
         (title-end 0)
         (i (1- end))
         (trailers 0)
         (other 0)
         (possible-continuations 0)
         recognized seen-content found done)
    (while (and (< title-end end) (not (ngit-trailer-block-blank-p (aref lines title-end))))
      (setq title-end (1+ title-end)))
    (while (and (>= i title-end) (not done))
      (let ((line (aref lines i)))
        (cond
         ((string-prefix-p comment line)
          (cl-incf other possible-continuations)
          (setq possible-continuations 0))
         ((ngit-trailer-block-blank-p line)
          (when seen-content
            (cl-incf other possible-continuations)
            (setq done t)
            (when (or (and recognized (>= (* 3 trailers) other))
                      (and (> trailers 0) (= other 0)))
              (setq found (1+ i)))))
         (t
          (setq seen-content t)
          (let* ((generated (seq-some (lambda (prefix) (string-prefix-p prefix line))
                                      ngit-trailer-block--generated))
                 (separator (ngit-trailers--separator line separators)))
            (cond
             ((or generated separator)
              (cl-incf trailers)
              (setq possible-continuations 0
                    recognized
                    (or recognized generated
                        (let ((key (substring line 0 separator)))
                          (seq-some (lambda (name) (string-prefix-p key name t)) known-keys)))))
             ((memq (aref line 0) '(32 9 13))
              (cl-incf possible-continuations))
             (t
              (cl-incf other (1+ possible-continuations))
              (setq possible-continuations 0)))))))
      (setq i (1- i)))
    found))

(provide 'ngit-trailer-block)
;;; ngit-trailer-block.el ends here
