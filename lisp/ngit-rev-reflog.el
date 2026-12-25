;;; ngit-rev-reflog.el --- Reflog revision lookup -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-rev)

(defun ngit-rev--entry-time (line)
  "(STAMP . TZ) of reflog LINE."
  (let* ((tab (or (string-search "\t" line) (length line)))
         (parts (split-string (substring line 0 tab) " " t))
         (n (length parts)))
    (cons (string-to-number (nth (- n 2) parts)) (nth (1- n) parts))))

(defun ngit-rev--reflog-at (repo base n &optional at)
  "The object name of BASE@{N}: the new value in its Nth newest reflog entry.
With AT (N nil), BASE@{date}: the newest entry made at or before time AT
(read_ref_at), warning when the log only goes back to a later time.
An empty BASE is the current branch (or HEAD when detached).  Other
names are found like dwim_log: the first ref rule that resolves and has
a reflog, its own or its symref target's.  nil when there is none.  N
equal to the entry count gives the oldest entry's old value when that
is not null; otherwise a log with N or fewer entries dies (silently
under `ngit-rev-quietly')."
  (let* ((it (and (string-search "@{" base) (ngit-rev-interpret-branch repo base)))
         (log nil) (label base))
    (cond
     ((string= base "")
      (ngit-rev-head-oid repo "")
      (let ((head (ngit-read-ref repo "HEAD")))
        (setq log (if (and head (string-prefix-p "ref: " head)) (substring head 5) "HEAD")
              label (if (string-prefix-p "refs/heads/" log) (substring log 11) "HEAD"))))
     ;; An upstream or push ref is the one candidate.
     ((cdr it) (when (file-exists-p (ngit-rev--log-file repo (car it)))
                 (setq log (car it))))
     (t
      (let ((name (if it (car it) base)) (rules ngit--ref-rules) check)
        (unless (and (string-search "@{" base) (null it))
          (while (and rules (or (not log) check))
            (let ((match (ngit-rev--rule-ref repo (pop rules) name)))
              (when match
                (let ((full (car match)) (target (car match)) raw (k 0) candidate)
                  (while (and (< k 10) (setq raw (ngit-read-ref repo target))
                              (string-prefix-p "ref: " raw))
                    (setq target (substring raw 5) k (1+ k)))
                  (setq candidate
                        (cond ((file-exists-p (ngit-rev--log-file repo full)) full)
                              ((file-exists-p (ngit-rev--log-file repo target)) target)))
                  (when candidate
                    (if log
                        (progn (ngit-rev--warn-ambiguous base) (setq check nil))
                      (setq log candidate
                            check (and (not ngit-rev-quietly)
                                       (ngit-config-bool repo "core.warnambiguousrefs" t)))))))))))))
    (when log
      (let* ((file (ngit-rev--log-file repo log))
             (lines (and (file-exists-p file)
                         (split-string (ngit--read-file file) "\n" t)))
             (count (length lines))
             (null-old (lambda (line) (string-prefix-p ngit-hash-null line))))
        ;; An empty log still gives the ref itself for @{0}.
        (when (= count 0)
          (if (eql n 0)
              (setq lines (list (concat ngit-hash-null "0" (ngit-resolve-ref repo log)))
                    count 1)
            (if ngit-rev-quietly (ngit--die-with 128 "")
              (ngit--die "fatal: log for %s is empty" log))))
        (if at
            (let ((ref-hex (ngit-resolve-ref repo log)) (rev (reverse lines))
                  (prev nil) (found nil) (warn nil))
              (require 'ngit-log)
              (setq warn (lambda (fmt line)
                           (let ((tm (ngit-rev--entry-time line)))
                             (ngit-native-write-stderr
                              (concat "warning: " (format fmt (ngit-show-date (car tm) (cdr tm) '(rfc)))
                                      "\n")))))
              (while (and rev (not found))
                (let* ((line (car rev)) (new (substring line (1+ ngit-hash-hex) (+ 1 (* 2 ngit-hash-hex)))))
                  (if (> (car (ngit-rev--entry-time line)) at)
                      (setq prev line rev (cdr rev))
                    (setq found
                          (cond
                           ((and prev (not (funcall null-old prev)))
                            (unless (string-prefix-p new prev)
                              (funcall warn (concat "log for ref " log " has gap after %s") line))
                            new)
                           ((= (car (ngit-rev--entry-time line)) at) new)
                           (t (unless (equal new ref-hex)
                                (funcall warn (concat "log for ref " log " unexpectedly ended on %s")
                                         line))
                              ref-hex))))))
              ;; Time 0 (never) reads as an entry count of -1: too few entries.
              (when (= at 0)
                (if ngit-rev-quietly (ngit--die-with 128 "")
                  (ngit--die "fatal: log for '%s' only has %d entries" label count)))
              (or found
                  (let ((oldest (car lines)))
                    (unless ngit-rev-quietly
                      (funcall warn (concat "log for '" label "' only goes back to %s") oldest))
                    (if (funcall null-old oldest) (substring oldest (1+ ngit-hash-hex) (+ 1 (* 2 ngit-hash-hex)))
                      (substring oldest 0 ngit-hash-hex)))))
        ;; One past the newest entries is the oldest entry's old value,
        ;; unless that is the null object (the ref was created there).
        (if (and (= n count) (> count 0)
                 (not (string-prefix-p ngit-hash-null (car lines))))
            (substring (car lines) 0 ngit-hash-hex)
          (when (>= n count)
            (if ngit-rev-quietly (ngit--die-with 128 "")
              (ngit--die "fatal: log for '%s' only has %d entries" label count)))
          (substring (nth (- count 1 n) lines)
                     (1+ ngit-hash-hex) (+ 1 (* 2 ngit-hash-hex)))))))))

(provide 'ngit-rev-reflog)
;;; ngit-rev-reflog.el ends here
