;;; ngit-word-diff.el --- word diff presentation -*- lexical-binding: t; -*-

;;; Commentary:

;; Word token presentation corresponding to Git's diff_words and
;; diff_words_show (diff.c).  This module is loaded only when a word-diff
;; option is used.

;;; Code:

(require 'ngit-xdiff)

(defun ngit-word-diff--newline-class (regex start)
  "Return (END . TEXT) for the bracket class in REGEX at START."
  (let* ((n (length regex)) (i (1+ start))
         (negated (and (< i n) (= (aref regex i) ?^)))
         (out (list "[")) (done nil))
    (when negated (push "^" out) (setq i (1+ i)))
    (when (and (< i n) (= (aref regex i) ?\]))
      (push "]" out) (setq i (1+ i)))
    (when negated (push "\n" out))
    (while (and (< i n) (not done))
      (let ((ch (aref regex i)))
        (cond
         ((= ch ?\\)
          (push (substring regex i (min n (+ i 2))) out)
          (setq i (min n (+ i 2))))
         ((and (= ch ?\[) (< (1+ i) n)
               (memq (aref regex (1+ i)) '(?: ?. ?=)))
          (let* ((marker (aref regex (1+ i)))
                 (close (string-match
                         (concat (regexp-quote (char-to-string marker)) "]")
                         regex (+ i 2))))
            (if close
                (progn (push (substring regex i (+ close 2)) out)
                       (setq i (+ close 2)))
              (push "[" out) (setq i (1+ i)))))
         ((= ch ?\])
          (push "]" out) (setq i (1+ i) done t))
         (t
          (push (substring regex i (1+ i)) out)
          (setq i (1+ i))))))
    (cons i (apply #'concat (nreverse out)))))

(defun ngit-word-diff--newline-regex (regex)
  "Add LF to exclusions in negated bracket classes in translated REGEX."
  (let ((i 0) (n (length regex)) out)
    (while (< i n)
      (let ((ch (aref regex i)))
        (cond
         ((= ch ?\\)
          (push (substring regex i (min n (+ i 2))) out)
          (setq i (min n (+ i 2))))
         ((= ch ?\[)
          (let ((class (ngit-word-diff--newline-class regex i)))
            (push (cdr class) out)
            (setq i (car class))))
         (t (push (substring regex i (1+ i)) out)
            (setq i (1+ i))))))
    (apply #'concat (nreverse out))))

(defun ngit-word-diff--longest-match (regex suffix start ordinary-end)
  "Return the longest end for REGEX at its leftmost START in SUFFIX.
Test increasingly large arbitrary tails while keeping the same suffix and
prefix, preserving anchors and POSIX ERE leftmost-longest behavior."
  (let* ((prefix (substring suffix 0 start))
         (max-tail (- (length suffix) ordinary-end))
         (low 0) (high max-tail))
    (while (< low high)
      (let* ((mid (/ (+ low high) 2))
             (pattern (concat "\\`" (regexp-quote prefix)
                              "\\(?:" regex "\\)"
                              "\\(?:.\\|\n\\)\\{0,"
                              (number-to-string mid) "\\}\\'")))
        (if (string-match-p pattern suffix)
            (setq high mid)
          (setq low (1+ mid)))))
    (cons start (- (length suffix) low))))

(defun ngit-word-diff--tokens (text regex)
  "Return REGEX matches in TEXT as (START END TEXT) records.
Text outside matches is ignored; searches restart at each suffix as in Git."
  (let* ((pos 0) (n (length text)) out (case-fold-search nil)
        (default-regex (equal regex "[^[:space:]]+")))
    (unless default-regex
      (setq regex (ngit-word-diff--newline-regex regex)))
    (while (< pos n)
      (let* ((suffix (unless default-regex (substring text pos)))
             (source (if default-regex text suffix))
             (found (string-match regex source (if default-regex pos 0))))
        (if (not found)
            (setq pos n)
          (let* ((start (if default-regex (- (match-beginning 0) pos)
                          (match-beginning 0)))
                 (end (if default-regex (- (match-end 0) pos)
                        (match-end 0)))
                 (bounds (if (and (not default-regex)
                                  (string-match-p (regexp-quote "\\|") regex))
                             (ngit-word-diff--longest-match
                              regex suffix start end)
                           (cons start end)))
                 (start (car bounds)) (end (cdr bounds))
                 (newline (if default-regex
                              (let ((at (string-search "\n" text (+ pos start))))
                                (and at (- at pos)))
                            (string-search "\n" suffix start))))
            (when (and newline (< newline end)) (setq end newline))
            (if (= start end)
                (setq pos (+ pos (max 1 (1+ start))))
              (push (list (+ pos start) (+ pos end)
                          (substring text (+ pos start) (+ pos end))) out)
              (setq pos (+ pos end)))))))
    (nreverse out)))

(defun ngit-word-diff--ranges (old new regex)
  "Return changed byte ranges for OLD and NEW using xdiff on REGEX words.
This follows Git diff.c:diff_words: token records are compared with xdiff
at zero context and with the indent heuristic disabled."
  (let* ((ot (vconcat (mapcar #'vconcat (ngit-word-diff--tokens old regex))))
         (nt (vconcat (mapcar #'vconcat (ngit-word-diff--tokens new regex))))
         (r1 (vconcat (mapcar (lambda (tok) (concat (aref tok 2) "\n"))
                              (append ot nil))))
         (r2 (vconcat (mapcar (lambda (tok) (concat (aref tok 2) "\n"))
                              (append nt nil))))
         (ngit-xdiff-algorithm nil) (ngit-xdiff-anchors nil)
         (ngit-xdiff-indent-heuristic nil)
         (ngit-xdiff--whitespace-options nil) (ngit-xdiff-ignore-regexes nil)
         (script (ngit-xdiff--diff-script r1 r2 nil)) (ranges nil))
    (dolist (change script (nreverse ranges))
      (let* ((os (aref change 0)) (ns (aref change 1))
             (oc (aref change 2)) (nc (aref change 3))
             (ob (if (= oc 0) (if (= os 0) 0 (aref (aref ot (1- os)) 1))
                   (aref (aref ot os) 0)))
             (oe (if (= oc 0) ob (aref (aref ot (1- (+ os oc))) 1)))
             (nb (if (= nc 0) (if (= ns 0) 0 (aref (aref nt (1- ns)) 1))
                   (aref (aref nt ns) 0)))
             (ne (if (= nc 0) nb (aref (aref nt (1- (+ ns nc))) 1))))
        (push (vector ob oe nb ne) ranges)))))

(defun ngit-word-diff--emit-chunk (text side mode)
  "Render changed TEXT on SIDE in word-diff MODE."
  (let ((pos 0) (n (length text)) (out nil)
        (color (when (memq mode '(color plain-color porcelain-color))
                 (if (eq side 'old) "\e[31m" "\e[32m"))))
    (while (< pos n)
      (let* ((newline (string-search "\n" text pos))
             (end (or newline n))
             (chunk (substring text pos end)))
        (when (> (length chunk) 0)
          (push (concat (or color "")
                        (cond ((memq mode '(plain plain-color))
                               (concat (if (eq side 'old) "[-" "{+") chunk
                                       (if (eq side 'old) "-]" "+}")))
                              ((memq mode '(porcelain porcelain-color))
                               (concat (if (eq side 'old) "-" "+") chunk "\n"))
                              (t chunk))
                        (if color "\e[m" "")) out))
        (when newline
          (push (if (memq mode '(porcelain porcelain-color)) "~\n" "\n") out))
        (setq pos (if newline (1+ newline) n))))
    (apply #'concat (nreverse out))))

(defun ngit-word-diff--emit-context (text mode)
  "Write unchanged TEXT between word ranges for MODE."
  (if (not (memq mode '(porcelain porcelain-color))) text
    (let ((pos 0) (n (length text)) (out nil))
      (while (< pos n)
        (let* ((newline (string-search "\n" text pos))
               (end (or newline n)))
          (when (< pos end)
            (push (concat " " (substring text pos end) "\n") out))
          (when newline (push "~\n" out))
          (setq pos (if newline (1+ newline) n))))
      (apply #'concat (nreverse out)))))

(defun ngit-word-diff-apply (hunks mode regex)
  "Apply word-diff MODE and REGEX to raw unified HUNKS.
Supported modes are `plain', `plain-color', `porcelain',
`porcelain-color', `color', and `none'. Preserve hunk headers and context;
tokenize each deletion/addition run as Git diff.c:diff_words_show does."
  (setq mode (if (stringp mode) (intern mode) mode))
  (if (or (null mode) (eq mode 'none) (string-empty-p hunks)) hunks
    (let ((effective-regex (or regex "[^[:space:]]+"))
          (lines (split-string hunks "\n" nil)) (out nil)
          (deletions nil) (additions nil) (word-color-active nil) flush)
      (setq flush
            (lambda ()
              (when (or deletions additions)
                (let* ((old (if deletions
                                (concat (mapconcat #'identity
                                                   (nreverse deletions) "\n")
                                        "\n")
                              ""))
                       (new (if additions
                                (concat (mapconcat #'identity
                                                   (nreverse additions) "\n")
                                        "\n")
                              "")))
                  (if (and (not (string-empty-p old)) (string-empty-p new))
                      ;; Git's diff_words special-cases a deletion-only run.
                      (push (ngit-word-diff--emit-chunk old 'old mode) out)
                    (let ((ranges (ngit-word-diff--ranges old new effective-regex))
                          (new-pos 0))
                      (dolist (range ranges)
                        (let ((ob (aref range 0)) (oe (aref range 1))
                              (nb (aref range 2)) (ne (aref range 3)))
                          (when (> nb new-pos)
                            (push (ngit-word-diff--emit-context
                                   (substring new new-pos nb) mode) out))
                          (when (> oe ob)
                            (push (ngit-word-diff--emit-chunk
                                   (substring old ob oe) 'old mode) out))
                          (when (> ne nb)
                            (push (ngit-word-diff--emit-chunk
                                   (substring new nb ne) 'new mode) out))
                          (setq new-pos ne)))
                      (when (< new-pos (length new))
                        (push (ngit-word-diff--emit-context
                               (substring new new-pos) mode) out)))))
                (setq deletions nil additions nil))))
        (dolist (line lines)
          (cond ((string= line "\\ No newline at end of file")
                 nil)
                ((string-prefix-p "-" line)
                 (push (substring line 1) deletions))
                ((string-prefix-p "+" line)
                 (push (substring line 1) additions))
              (t
               (funcall flush)
               (if (string-prefix-p "@@" line)
                   (if (memq mode '(color plain-color porcelain-color))
                       (progn
                         (when word-color-active (push "\0WEND\n" out))
                         (push (concat line "\n") out)
                         (push "\0W\n" out)
                         (setq word-color-active t))
                     (push (concat line "\n") out))
                 (push
                  (cond
                   ((and (memq mode '(porcelain porcelain-color))
                         (string-prefix-p " " line))
                    (concat line
                            (if (and (eq mode 'porcelain-color)
                                     (> (length (substring line 1)) 0))
                                "\e[m" "")
                            "\n~\n"))
                   ((string-prefix-p " " line)
                    (concat (if (memq mode '(porcelain porcelain-color)) " " "")
                            (substring line 1)
                            (if (and (memq mode '(color plain-color))
                                     (> (length (substring line 1)) 0))
                                "\e[m" "")
                            "\n"))
                   (t line))
                  out)))))
        (funcall flush)
        (when word-color-active (push "\0WEND\n" out))
      (apply #'concat (nreverse out)))))

(provide 'ngit-word-diff)
;;; ngit-word-diff.el ends here
