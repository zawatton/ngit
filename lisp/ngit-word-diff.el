;;; ngit-word-diff.el --- word diff presentation -*- lexical-binding: t; -*-

;;; Commentary:

;; Word token presentation corresponding to Git's diff_words and
;; diff_words_show (diff.c).  This module is loaded only when a word-diff
;; option is used.

;;; Code:

(require 'ngit-xdiff)
(require 'ngit-ere)
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--flush "ngit-cli" ())

;; Words are found as diff.c find_word_boundaries does: regexec (compiled
;; REG_EXTENDED | REG_NEWLINE) on the rest of the buffer, the leftmost
;; longest match, cut at a newline, an empty match skipped by one byte.

(defun ngit-word-diff--default-tokens (text)
  "Whitespace separated words of TEXT as (START END TEXT) records."
  (let ((pos 0) (n (length text)) out)
    (while (< pos n)
      (while (and (< pos n)
                  (memq (aref text pos) '(9 10 11 12 13 32)))
        (setq pos (1+ pos)))
      (let ((start pos))
        (while (and (< pos n)
                    (not (memq (aref text pos) '(9 10 11 12 13 32))))
          (setq pos (1+ pos)))
        (when (> pos start)
          (push (list start pos (substring text start pos)) out))))
    (nreverse out)))

(defun ngit-word-diff--char-offsets (subject)
  "Vector of the byte offset of each character index of decoded SUBJECT."
  (let* ((n (length subject)) (v (make-vector (1+ n) 0)) (b 0) (i 0))
    (while (< i n)
      (aset v i b)
      ;; An undecodable byte is an eight-bit character of one byte.
      (setq b (+ b (cond ((< (aref subject i) #x80) 1) ((< (aref subject i) #x800) 2)
                         ((< (aref subject i) #x10000) 3)
                         ((>= (aref subject i) ngit-ere--eight-bit-min) 1)
                         (t 4)))
            i (1+ i)))
    (aset v n b)
    v))

(defun ngit-word-diff--regex-tokens (text regex)
  "Matches of the ERE REGEX in TEXT as (START END TEXT) records in bytes."
  (let* ((re (condition-case nil (ngit-ere-compile regex t nil t)
              (ngit-ere-error
               ;; git has printed the files before this one by now.
               (ngit--flush)
               (ngit--die "fatal: invalid regular expression: %s" regex))))
         (anchored (ngit-ere--tree-has-p (aref re 0) '(anchor)))
         (subject (ngit-ere-prepare text))
         (wide (not (eq subject text)))
         (offsets (and wide (ngit-word-diff--char-offsets subject)))
         (pos 0) (n (length subject)) out)
    (while (< pos n)
      ;; An anchor sees the rest of the buffer as the whole subject.
      (let* ((rest (if anchored (substring subject pos) subject))
             (base (if anchored pos 0))
             (found (ngit-ere-search-in re rest (if anchored 0 pos))))
        (if (not found) (setq pos n)
          (let* ((start (+ base (match-beginning 0))) (end (+ base (match-end 0)))
                 (nl (string-search "\n" subject start))
                 (end (if (and nl (< nl end)) nl end)))
            (if (= start end) (setq pos (1+ start))
              (let ((bs (if wide (aref offsets start) start))
                    (be (if wide (aref offsets end) end)))
                (push (list bs be (substring text bs be)) out))
              (setq pos end))))))
    (nreverse out)))

(defun ngit-word-diff--tokens (text regex)
  "Return the words of TEXT by the ERE REGEX (nil: split at white space)."
  (if regex (ngit-word-diff--regex-tokens text regex)
    (ngit-word-diff--default-tokens text)))

(defun ngit-word-diff--ranges (old new regex)
  "Return changed byte ranges for OLD and NEW using xdiff on REGEX words.
This follows Git diff.c:diff_words: token records are compared with xdiff
at zero context, so without their common tail, and with the indent heuristic
disabled."
  (let* ((ot (vconcat (mapcar #'vconcat (ngit-word-diff--tokens old regex))))
         (nt (vconcat (mapcar #'vconcat (ngit-word-diff--tokens new regex))))
         (texts (ngit-xdiff--trim-common-tail
                 (mapconcat (lambda (tok) (concat (aref tok 2) "\n")) ot "")
                 (mapconcat (lambda (tok) (concat (aref tok 2) "\n")) nt "")))
         (r1 (ngit-xdiff--split (car texts)))
         (r2 (ngit-xdiff--split (cdr texts)))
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
                 (ngit-diff-slot side))))
    (while (< pos n)
      (let* ((newline (string-search "\n" text pos))
             (end (or newline n))
             (line (substring text pos end))
             (cr (if (and (string-suffix-p "\r" line)
                          (> (length line) 1)
                          (not (memq (aref line (- (length line) 2)) '(?\s ?\t))))
                     "\r" ""))
             (chunk (substring line 0 (- (length line) (length cr)))))
        (when (> (length chunk) 0)
          (push (concat (or color "")
                        (cond ((memq mode '(plain plain-color))
                               (concat (if (eq side 'old) "[-" "{+") chunk
                                       (if (eq side 'old) "-]" "+}") cr))
                              ((memq mode '(porcelain porcelain-color))
                               (concat (if (eq side 'old) "-" "+") chunk "\n"
                                       (if (string= cr "") "" (concat " " cr "\n"))))
                              (t (concat chunk (if (member color '(nil "")) "" "\e[m") cr)))
                        (if (and (memq mode '(plain plain-color))
                                 (not (member color '(nil "")))) "\e[m" "")) out))
        (when newline
          (push (if (memq mode '(porcelain porcelain-color)) "~\n" "\n") out))
        (setq pos (if newline (1+ newline) n))))
    (apply #'concat (nreverse out))))

(defun ngit-word-diff--emit-context (text mode)
  "Write unchanged TEXT between word ranges for MODE."
  (if (and (not (memq mode '(porcelain porcelain-color)))
           (or (eq mode 'plain) (string= (ngit-diff-slot 'context) "")))
      text
    (let* ((pos 0) (n (length text)) (out nil)
           (porcelain (memq mode '(porcelain porcelain-color)))
           (color (if (eq mode 'porcelain) "" (ngit-diff-slot 'context)))
           (reset (if (string= color "") "" "\e[m")))
      (while (< pos n)
        (let* ((newline (string-search "\n" text pos))
               (end (or newline n)))
          (when (< pos end)
            (push (concat color (if porcelain " " "") (substring text pos end)
                          (if porcelain "\n" "") reset)
                  out))
          (when newline (push (if porcelain "~\n" "\n") out))
          (setq pos (if newline (1+ newline) n))))
      (apply #'concat (nreverse out)))))

(defun ngit-word-diff--reset-line (text)
  "TEXT in the context color; diff.c emit_line puts the reset before a final CR."
  (let* ((cr (if (string-suffix-p "\r" text) "\r" ""))
         (body (substring text 0 (- (length text) (length cr)))))
    (concat (if (string= body "") "" (concat (ngit-diff-slot 'context) body "\e[m")) cr)))

(defun ngit-word-diff-apply (hunks mode regex)
  "Apply word-diff MODE and REGEX to raw unified HUNKS.
Supported modes are `plain', `plain-color', `porcelain',
`porcelain-color', `color', and `none'. Preserve hunk headers and context;
tokenize each deletion/addition run as Git diff.c:diff_words_show does."
  (setq mode (if (stringp mode) (intern mode) mode))
  (if (or (null mode) (eq mode 'none) (string-empty-p hunks)) hunks
    (let ((effective-regex regex)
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
                  (cond
                   ((and old new
                         (equal (mapcar #'caddr
                                        (ngit-word-diff--tokens old effective-regex))
                                (mapcar #'caddr
                                        (ngit-word-diff--tokens new effective-regex))))
                    ;; Word mode leaves whitespace-only changes as ordinary
                    ;; context from the new side; there is no word range to
                    ;; decorate.
                    (push (ngit-word-diff--emit-context new mode) out))
                   ((string-empty-p old)
                    (push (ngit-word-diff--emit-chunk new 'new mode) out))
                   ((string-empty-p new)
                    ;; Git's diff_words special-cases a deletion-only run.
                    (push (ngit-word-diff--emit-chunk old 'old mode) out))
                   (t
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
                               (substring new new-pos) mode) out))))))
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
                    (concat (if (eq mode 'porcelain-color)
                                (ngit-word-diff--reset-line line)
                              line)
                            "\n~\n"))
                   ((string-prefix-p " " line)
                    (concat (if (memq mode '(color plain-color))
                                (ngit-word-diff--reset-line (substring line 1))
                              (substring line 1))
                            "\n"))
                   (t line))
                  out)))))
        (funcall flush)
        (when word-color-active (push "\0WEND\n" out))
      (apply #'concat (nreverse out)))))

(provide 'ngit-word-diff)
;;; ngit-word-diff.el ends here
