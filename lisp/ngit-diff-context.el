;;; ngit-diff-context.el --- optional xdiff context emission -*- lexical-binding: t; -*-

;;; Commentary:

;; Optional -W and --inter-hunk-context emission, ported from
;; xdiff/xemit.c (xdl_get_hunk and xdl_emit_diff).

;;; Code:

(require 'ngit-xdiff)

(defun ngit-xdiff--empty-rec-p (rec)
  "Whether REC holds only whitespace, as xemit.c's is_empty_rec (XDL_ISSPACE)."
  (let ((i 0) (n (length rec)))
    (while (and (< i n) (memq (aref rec i) '(32 9 10 11 12 13)))
      (setq i (1+ i)))
    (= i n)))

(defun ngit-xdiff--emit-with-context (old new context inter-hunk-context
                                     &optional function-context)
  "Emit OLD/NEW diff using CONTEXT and INTER-HUNK-CONTEXT.
When FUNCTION-CONTEXT is non-nil, include the preceding function header.
This is the xdl_get_hunk/xdl_emit_diff path in xemit.c.  The regular
`ngit-xdiff-unified' path stays specialized for the common default case."
  (when (and (eql context 0) (not function-context))
    (let ((cut (ngit-xdiff--trim-common-tail old new)))
      (setq old (car cut) new (cdr cut))))
  (let* ((recs1 (ngit-xdiff--split-shared old))
         (recs2 (ngit-xdiff--split-shared new))
         (script (ngit-xdiff--diff-script recs1 recs2 ngit-xdiff-indent-heuristic)))
    (if (not script) ""
      ;; xdl_get_hunk groups changes whose unchanged gap fits the sum of
      ;; both context bands and the explicitly requested inter-hunk band.
      (let ((max-common (+ (* 2 context) inter-hunk-context))
            (out nil) (tail script) first last start1 start2 end1 end2
            (n1 (length recs1)) (n2 (length recs2)) rec nl-marker func
            (funclineprev -1) xchp restart
            (ignorable (or ngit-xdiff-ignore-regexes
                           (memq 'ignore-blank-lines ngit-xdiff--whitespace-options))))
        (setq nl-marker "\n\\ No newline at end of file\n")
        (while tail
          ;; xdl_get_hunk: with ignorable (blank-only or -I) atoms, skip
          ;; distant ones and group by the ignored-line rules.
          (if ignorable
              (let ((hunk (ngit-xdiff--ignored-hunk tail context inter-hunk-context)))
                (setq xchp tail first (car hunk) last (cdr hunk)))
            (setq xchp tail first tail last tail)
            (while (and (cdr last)
                        (<= (- (aref (cadr last) 0)
                               (+ (aref (car last) 0) (aref (car last) 2)))
                            max-common))
              (setq last (cdr last))))
          (if (null first) (setq tail nil)
          (setq restart t)
          (while restart
          (setq restart nil
                start1 (max 0 (- (aref (car first) 0) context))
                start2 (max 0 (- (aref (car first) 1) context)))
          ;; xdl_emit_diff pre_context_calculation: extend to the function
          ;; line at or before the first change (get_func_line (i1, -1)),
          ;; or to the start of the file when there is none.
          (when function-context
            (let* ((change (car first)) (i1 (aref change 0)) (whole nil))
              ;; Appended chunk: no extra context when a whole function
              ;; was added; otherwise scan from the last pre-image line.
              (when (>= i1 n1)
                (let ((j (aref change 1)))
                  (while (and (< j n2) (not whole))
                    (setq whole (ngit-xdiff--ff (aref recs2 j)) j (1+ j))))
                (setq i1 (1- n1)))
              (unless whole
                (let ((fs1 i1))
                  (while (and (>= fs1 0) (< fs1 n1)
                              (not (ngit-xdiff--ff (aref recs1 fs1))))
                    (setq fs1 (1- fs1)))
                  (when (>= fs1 n1) (setq fs1 -1))
                  (while (and (> fs1 0)
                              (not (ngit-xdiff--empty-rec-p (aref recs1 (1- fs1))))
                              (not (ngit-xdiff--ff (aref recs1 (1- fs1)))))
                    (setq fs1 (1- fs1)))
                  (when (< fs1 0) (setq fs1 0))
                  (when (< fs1 start1)
                    (setq start2 (max 0 (- start2 (- start1 fs1))) start1 fs1)
                    ;; Extended upwards into an ignored change?  Then show
                    ;; it after all and recompute the pre-context.
                    (while (and (not (eq xchp first))
                                (<= (+ (aref (car xchp) 0) (aref (car xchp) 2)) start1)
                                (<= (+ (aref (car xchp) 1) (aref (car xchp) 3)) start2))
                      (setq xchp (cdr xchp)))
                    (unless (eq xchp first)
                      (setq first xchp restart t))))))))
          ;; post_context_calculation: one trailing context length for both
          ;; sides; with -W extend through the line before the next function
          ;; line (blank lines trimmed) or to the end of the file, and absorb
          ;; a following change that overlaps or has no function line between.
          (let ((repeat t) lctx fe1 l)
            (while repeat
              (setq repeat nil
                    lctx (min context
                              (- n1 (+ (aref (car last) 0) (aref (car last) 2)))
                              (- n2 (+ (aref (car last) 1) (aref (car last) 3))))
                    end1 (+ (aref (car last) 0) (aref (car last) 2) lctx)
                    end2 (+ (aref (car last) 1) (aref (car last) 3) lctx))
              (when function-context
                (setq fe1 (+ (aref (car last) 0) (aref (car last) 2)))
                (while (and (< fe1 n1) (not (ngit-xdiff--ff (aref recs1 fe1))))
                  (setq fe1 (1+ fe1)))
                (if (>= fe1 n1)
                    (setq fe1 n1)
                  (while (and (> fe1 0) (ngit-xdiff--empty-rec-p (aref recs1 (1- fe1))))
                    (setq fe1 (1- fe1))))
                (when (> fe1 end1)
                  (setq end2 (min (+ end2 (- fe1 end1)) n2) end1 fe1))
                (when (cdr last)
                  (setq l (min (aref (cadr last) 0) (1- n1)))
                  (when (or (<= (- l context) end1)
                            ;; get_func_line (l, end1): l down to end1 + 1.
                            (let ((j l) (found nil))
                              (while (and (not found) (/= j end1) (<= 0 j) (< j n1))
                                (setq found (ngit-xdiff--ff (aref recs1 j))
                                      j (if (> l end1) (1- j) (1+ j))))
                              (not found)))
                    (setq last (cdr last) repeat t))))))
          ;; Match the cached header lookup used by xdl_emit_diff for every
          ;; emitted hunk, even when function-context itself is disabled.
          (let* ((scan (1- start1)) (limit funclineprev)
                 (step (if (> scan limit) -1 1)) (found nil))
            (while (and (not found) (/= scan limit) (<= 0 scan) (< scan n1))
              (setq found (ngit-xdiff--ff (aref recs1 scan))
                    scan (+ scan step)))
            (when found (setq func found))
            (setq funclineprev (1- start1)))
          (push (format "@@ -%s +%s @@%s\n"
                        (ngit-xdiff--hunk-range (1+ start1) (- end1 start1))
                        (ngit-xdiff--hunk-range (1+ start2) (- end2 start2))
                        (if (and func (> (length func) 0)) (concat " " func) "")) out)
          ;; Stop at this hunk's last change: the next group's changes are
          ;; outside [start, end), and walking into them never advanced.
          (let ((i1 start1) (i2 start2) (cur first) (stop-at (cdr last)) change)
            (while (or (and cur (not (eq cur stop-at))) (and (< i1 end1) (< i2 end2)))
              (setq change (and (not (eq cur stop-at)) (car cur)))
              (if (and change (= i1 (aref change 0)) (= i2 (aref change 1)))
                (let ((stop (+ i1 (aref change 2))))
                  (while (< i1 stop)
                    (setq rec (aref recs1 i1) out (cons rec (cons "-" out))
                          i1 (1+ i1))
                    (unless (eq (aref rec (1- (length rec))) 10)
                      (push nl-marker out)))
                  (setq stop (+ i2 (aref change 3)))
                  (while (< i2 stop)
                    (setq rec (aref recs2 i2) out (cons rec (cons "+" out))
                          i2 (1+ i2))
                    (unless (eq (aref rec (1- (length rec))) 10)
                      (push nl-marker out)))
                  (setq cur (cdr cur)))
                (when (and (< i1 end1) (< i2 end2))
                  (setq rec (aref recs2 i2) out (cons rec (cons " " out))
                        i1 (1+ i1) i2 (1+ i2))
                  (unless (eq (aref rec (1- (length rec))) 10)
                    (push nl-marker out))))
          (setq tail (cdr last))))))
        (apply #'concat (nreverse out))))))

(provide 'ngit-diff-context)

;;; ngit-diff-context.el ends here
