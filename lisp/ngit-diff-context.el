;;; ngit-diff-context.el --- optional xdiff context emission -*- lexical-binding: t; -*-

;;; Commentary:

;; Optional -W and --inter-hunk-context emission, ported from
;; xdiff/xemit.c (xdl_get_hunk and xdl_emit_diff).

;;; Code:

(require 'ngit-xdiff)

(defun ngit-xdiff--emit-with-context (old new context inter-hunk-context
                                     &optional function-context)
  "Emit OLD/NEW diff using CONTEXT and INTER-HUNK-CONTEXT.
When FUNCTION-CONTEXT is non-nil, include the preceding function header.
This is the xdl_get_hunk/xdl_emit_diff path in xemit.c.  The regular
`ngit-xdiff-unified' path stays specialized for the common default case."
  (let* ((recs1 (ngit-xdiff--split-shared old))
         (recs2 (ngit-xdiff--split-shared new))
         (script (ngit-xdiff--diff-script recs1 recs2 t)))
    (if (not script) ""
      ;; xdl_get_hunk groups changes whose unchanged gap fits the sum of
      ;; both context bands and the explicitly requested inter-hunk band.
      (let ((max-common (+ (* 2 context) inter-hunk-context))
            (out nil) (tail script) first last start1 start2 end1 end2
            (n1 (length recs1)) (n2 (length recs2)) rec nl-marker func
            (funclineprev -1))
        (setq nl-marker "\n\\ No newline at end of file\n")
        (while tail
          (setq first tail last tail)
          (while (and (cdr last)
                      (<= (- (aref (cadr last) 0)
                             (+ (aref (car last) 0) (aref (car last) 2)))
                          max-common))
            (setq last (cdr last)))
          (setq start1 (max 0 (- (aref (car first) 0) context))
                start2 (max 0 (- (aref (car first) 1) context))
                end1 (min n1 (+ (aref (car last) 0) (aref (car last) 2) context))
                end2 (min n2 (+ (aref (car last) 1) (aref (car last) 3) context)))
          ;; xdl_emit_diff's function-context path extends the prefix to the
          ;; nearest preceding def_ff match and carries it in the hunk header.
          (when function-context
            (let* ((change (car first))
                   (scan (if (>= (aref change 0) n1) (1- n1) (aref change 0)))
                   (appended (>= (aref change 0) n1))
                   (found-new nil) (found nil))
              ;; For a pure append, first look for a new function on the new
              ;; side; if one begins there, no old-side prefix is needed.
              (when appended
                (let ((j (aref change 1)))
                  (while (and (< j n2) (not found-new))
                    (setq found-new (ngit-xdiff--def-ff (aref recs2 j))
                          j (if found-new j (1+ j)))))
                (when found-new (setq scan -1)))
              (while (and (>= scan 0) (not found))
                (setq found (ngit-xdiff--def-ff (aref recs1 scan)))
                (unless found (setq scan (1- scan))))
              (when (and found (not found-new))
                ;; Include nonblank declarative lines immediately before the
                ;; matched header, as xdl_emit_diff's fs1 walk does.
                (while (and (> scan 0)
                            (not (ngit-xdiff--blank-range-p recs1 (1- scan) 1))
                            (not (ngit-xdiff--def-ff (aref recs1 (1- scan)))))
                  (setq scan (1- scan)))
                (when (< scan start1)
                  (setq start2 (max 0 (- start2 (- start1 scan)))
                        start1 scan func found))))
            ;; xdl_emit_diff extends through the next function header (or the
            ;; end of the file), then absorbs overlapping changes and retries.
            (let ((repeat t) fe1 next-start)
              (while repeat
                (setq end1 (min n1 (+ (aref (car last) 0)
                                       (aref (car last) 2) context))
                      end2 (min n2 (+ (aref (car last) 1)
                                       (aref (car last) 3) context))
                      fe1 (+ (aref (car last) 0) (aref (car last) 2)))
                (while (and (< fe1 n1)
                            (not (ngit-xdiff--def-ff (aref recs1 fe1))))
                  (setq fe1 (1+ fe1)))
                (while (and (> fe1 0)
                            (ngit-xdiff--blank-range-p recs1 (1- fe1) 1))
                  (setq fe1 (1- fe1)))
                (when (> fe1 end1)
                  (setq end2 (min n2 (+ end2 (- fe1 end1))) end1 fe1))
                (setq repeat nil)
                (when (cdr last)
                  (setq next-start (aref (cadr last) 0))
                  (when (or (<= (- next-start context) end1)
                            (let ((j next-start) (found nil))
                              (while (and (<= j end1) (< j n1) (not found))
                                (setq found (ngit-xdiff--def-ff (aref recs1 j))
                                      j (1+ j)))
                              (not found)))
                    (setq last (cdr last) repeat t))))))
          ;; Match the cached header lookup used by xdl_emit_diff for every
          ;; emitted hunk, even when function-context itself is disabled.
          (let* ((scan (1- start1)) (limit funclineprev)
                 (step (if (> scan limit) -1 1)) (found nil))
            (while (and (not found) (/= scan limit) (<= 0 scan) (< scan n1))
              (setq found (ngit-xdiff--def-ff (aref recs1 scan))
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
                        i1 (1+ i1) i2 (1+ i2))))
          (setq tail (cdr last)))))
        (apply #'concat (nreverse out))))))

(provide 'ngit-diff-context)

;;; ngit-diff-context.el ends here
