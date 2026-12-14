;;; ngit-diff-stat.el --- command diffstat rendering -*- lexical-binding: t; -*-

;;; Commentary:

;; History shares the ordinary stat layout.  Work-tree diff additionally
;; needs unstored content and unmerged placeholders that do not count as files.

;;; Code:

(require 'ngit-diff-stat-layout)

(defvar ngit-diff--zero nil)
(defvar ngit-mode-symlink)
(defvar ngit-diff-stat--width nil)
(defvar ngit-diff-stat--name-width nil)
(defvar ngit-diff-stat--graph-width nil)
(defvar ngit-diff-stat--count nil)
(defvar ngit-diff-stat--compact-summary nil)
(defvar ngit-diff-stat--dirstat nil)
(defvar ngit-diff-stat--dirstat-cumulative nil)

(defun ngit-diff-stat--parse-number (value _option)
  "Parse an integer VALUE for _OPTION, or signal Git's usage error."
  (unless (string-match-p "\\`-?[0-9]+\\'" value)
    (ngit--die-with 129 "error: invalid --stat value: %s" value))
  (string-to-number value))

(defun ngit-diff-stat--parse-stat-option (value)
  "Parse --stat VALUE (nil means bare --stat) into dynamic stat fields."
  (if (null value)
      nil
    (let ((parts (split-string value "," nil))
          (index 0))
      (when (> (length parts) 3)
        (ngit--die-with 129 "error: invalid --stat value: %s" value))
      (dolist (part parts)
        (let ((n (and (not (string= part ""))
                      (ngit-diff-stat--parse-number part "--stat"))))
          (pcase index
            (0 (setq ngit-diff-stat--width (and n (> n 0) n)))
            (1 (setq ngit-diff-stat--name-width (and n (> n 0) n)))
            (2 (setq ngit-diff-stat--count (and n (/= n 0) (max 0 n))))))
        (setq index (1+ index))))))

(defun ngit-diff-stat--set-width-option (kind value)
  "Set stat width KIND from VALUE."
  (let ((n (if (string-match-p "\\`-?[0-9]+\\'" value)
               (string-to-number value)
             (ngit--die-with
              129 "error: stat-%s expects a numerical value"
              (pcase kind ('stat "width") ('name "name-width")
                ('graph "graph-width") (_ "count"))))))
    (pcase kind
      ('stat (setq ngit-diff-stat--width (and (> n 0) n)))
      ('name (setq ngit-diff-stat--name-width (and (> n 0) n)))
      ('graph (setq ngit-diff-stat--graph-width (and (> n 0) n)))
      ('count (setq ngit-diff-stat--count (and (/= n 0) (max 0 n))))
      (_ (ngit--die-with 129 "fatal: invalid stat width kind")))))

(defun ngit-diff-stat--parse-dirstat-option (value)
  "Parse dirstat VALUE into (MODE PERMILLE CUMULATIVE-SETTING).
When VALUE is nil, preserve the current setting or use Git's defaults."
  (let* ((current (or ngit-diff-stat--dirstat '(changes 30)))
         (mode (if (memq (nth 0 current) '(changes files lines))
                   (nth 0 current) 'changes))
         (current-threshold (or (nth 1 current) 30))
         (permille (if (floatp current-threshold)
                       (round (* current-threshold 10))
                     current-threshold))
         (cumulative (or (nth 2 current)
                         (and (eq (nth 0 current) 'cumulative) 'cumulative)))
         (parts (if (and value (not (string= value "")))
                    (split-string value "," nil) nil))
         (errors nil))
    (dolist (part parts)
      (cond
       ((equal part "changes") (setq mode 'changes))
       ((equal part "lines") (setq mode 'lines))
       ((equal part "files") (setq mode 'files))
       ((equal part "cumulative") (setq cumulative 'cumulative))
       ((equal part "noncumulative") (setq cumulative 'noncumulative))
       ((and (string-match "\\`\\([0-9]+\\)\\(?:\\.\\([0-9]+\\)\\)?\\'" part))
        (setq permille (* 10 (string-to-number (match-string 1 part))))
        (when (match-string 2 part)
          (setq permille (+ permille (- (aref (match-string 2 part) 0) ?0)))))
       ((and (> (length part) 0) (>= (aref part 0) ?0) (<= (aref part 0) ?9))
        (push (cons 'cutoff part) errors))
       ((not (string= part "")) (push (cons 'unknown part) errors))))
    (when errors
      (ngit--die-with
       128 "fatal: Failed to parse --dirstat/-X option parameter:\n%s"
       (mapconcat
        (lambda (error)
          (if (eq (car error) 'cutoff)
              (format " Failed to parse dirstat cut-off percentage '%s'\n" (cdr error))
            (format " Unknown dirstat parameter '%s'\n" (cdr error))))
        (nreverse errors) "")))
    (list mode permille cumulative)))
(declare-function ngit-diff--color-opaque-mark "ngit-diff" (marker))
(defvar ngit-diff--color-opaque-start)
(defvar ngit-diff--color-opaque-end)

(defun ngit-diff--emit-numstat-entry (entry)
  "Emit one [CHANGE ADDED DELETED BINARY] numstat record.
Use NUL-separated raw paths when `ngit-diff--zero' is non-nil."
  (let* ((change (aref entry 0))
         (unmerged (eq (aref entry 3) 'unmerged))
         (old-name (aref change 8))
         (new-name (aref change 0))
         (old-name (and old-name (if unmerged (ngit-diff--display old-name) old-name)))
         (new-name (if unmerged (ngit-diff--display new-name) new-name))
         (numbers (cond (unmerged "0\t0\t")
                        ((aref entry 3) "-\t-\t")
                        (t (format "%d\t%d\t" (aref entry 1) (aref entry 2))))))
    (ngit-diff--emit-machine-record
     (concat numbers
             (if ngit-diff--zero
                 (if (and old-name (not (equal old-name new-name)))
                     (concat "\0" old-name "\0" new-name)
                   new-name)
               (ngit--stat-print-name change))
             (if ngit-diff--zero "\0" "\n")))))

(defun ngit-diff--stat-summary (entries adds dels)
  (let ((files 0))
    (dolist (e entries) (unless (eq (aref e 3) 'unmerged) (setq files (1+ files))))
    (if (= files 0) " 0 files changed\n" (ngit--stat-summary-line files adds dels))))

(defun ngit-diff-stat--compact-name (change)
  "Return CHANGE's diffstat label with compact summary markers."
  (let* ((status (aref change 1))
         (name (ngit--stat-print-name change))
         (old-mode (aref change 2)) (new-mode (aref change 4)))
    (concat name
            (cond ((= status ?A)
                   (cond ((= new-mode ngit-mode-symlink) " (new +l)")
                         ((= (logand new-mode #o777) #o755) " (new +x)")
                         (t " (new)")))
                  ((= status ?D) " (gone)")
                  ((and (= old-mode ngit-mode-symlink)
                        (/= new-mode ngit-mode-symlink)) " (mode -l)")
                  ((and (/= old-mode ngit-mode-symlink)
                        (= new-mode ngit-mode-symlink)) " (mode +l)")
                  ((/= old-mode new-mode)
                   (cond ((and (= (logand old-mode #o777) #o644)
                               (= (logand new-mode #o777) #o755)) " (mode +x)")
                         ((and (= (logand old-mode #o777) #o755)
                               (= (logand new-mode #o777) #o644)) " (mode -x)")))
                  (t "")))))

(defun ngit-diff--stat-counts (repo c context)
  "(ADDED DELETED BINARY) of the ordinary change C."
  (let* ((path (aref c 0)) (old-path (or (aref c 8) path))
         (old (or (and (> (length c) 10) (aref c 10))
                  (ngit--diff-blob repo (aref c 2) (aref c 3))))
         (new (or (aref c 7) (ngit--diff-blob repo (aref c 4) (aref c 5))))
         (binary (or (ngit--binary-p repo old-path old) (ngit--binary-p repo path new))))
    (cond
     (binary
      (if (string= old new) (list 0 0 t)
        (list (length new) (length old) t)))
     ((and (= (aref c 1) ?M) (> (length c) 9) (integerp (aref c 9)))
      ;; emit_rewrite_diff and builtin_diffstat count every line on both
      ;; sides, including identical lines that xdiff would leave as context.
      (list (ngit--count-lines new) (ngit--count-lines old) nil))
     (t
      (let ((counts (ngit--count-changed-lines old new context)))
        (list (car counts) (cdr counts) nil))))))

(defun ngit-diff--stat-entries (repo changes &optional context)
  "Build diffstat entries using unstored work-tree bytes when available.
Without unmerged paths, large runs are counted in workers
(`ngit-diff--parallel-texts')."
  (let ((texts (and (cdr changes)
                    (not (seq-some #'ngit--unmerged-stages changes))
                    (ngit-diff--parallel-texts
                     (lambda (c)
                       (let ((r (ngit-diff--stat-counts repo c context)))
                         (ngit--emit (format "%d %d %s" (nth 0 r) (nth 1 r)
                                             (if (nth 2 r) "1" "0")))))
                     changes
                     (lambda () (ngit--prewarm-diff-attrs repo changes)))))
        (i 0) out)
    (dolist (c changes)
      (if (ngit--unmerged-stages c)
          (push (vector c 0 0 'unmerged) out)
        (let ((r (if texts
                     (let ((f (split-string (aref texts i) " ")))
                       (list (string-to-number (nth 0 f)) (string-to-number (nth 1 f))
                             (string= (nth 2 f) "1")))
                   (ngit-diff--stat-counts repo c context)))
              (display (copy-sequence c)))
          (aset display 0 (ngit-diff--display (aref c 0)))
          (when (aref c 8) (aset display 8 (ngit-diff--display (aref c 8))))
          (unless (and ngit-xdiff--whitespace-options
                       (= (aref c 1) ?M) (= (aref c 2) (aref c 4))
                       (not (nth 2 r)) (= (nth 0 r) 0) (= (nth 1 r) 0))
            (push (vector display (nth 0 r) (nth 1 r) (nth 2 r)) out))))
      (setq i (1+ i)))
    (nreverse out)))

(defun ngit-diff--emit-stat (entries)
  "git's show_stats for ENTRIES."
  (when entries
    (let* ((display-entries (if ngit-diff-stat--count
                                (seq-take entries ngit-diff-stat--count) entries))
           (max-change 0) (max-len 0) (bin-width 0) (number-width 0)
          (names (make-hash-table :test 'eq)))
      (dolist (e display-entries)
        (let ((name (if ngit-diff-stat--compact-summary
                        (ngit-diff-stat--compact-name (aref e 0))
                      (ngit--stat-print-name (aref e 0)))))
          (puthash e name names)
          (setq max-len (max max-len (ngit--display-width name)))
          (if (eq (aref e 3) 'unmerged)
              nil
           (if (aref e 3)
              (setq bin-width (max bin-width (+ 14 (ngit--decimal-width (aref e 1))
                                                (ngit--decimal-width (aref e 2))))
                    number-width 3)
            (setq max-change (max max-change (+ (aref e 1) (aref e 2))))))))
      (let* ((width (or ngit-diff-stat--width (ngit--stat-width)))
             (number-width (max number-width (ngit--decimal-width max-change)))
             (width (max width (+ 16 6 number-width)))
             (graph-width (if (> (+ max-change 4) bin-width) max-change (- bin-width 4)))
             (graph-width (if (and ngit-diff-stat--graph-width
                                   (> ngit-diff-stat--graph-width 0))
                              (min graph-width ngit-diff-stat--graph-width) graph-width))
             (name-width (if (and ngit-diff-stat--name-width
                                  (> ngit-diff-stat--name-width 0))
                             (min max-len ngit-diff-stat--name-width) max-len)))
        (setq graph-width (max 0 graph-width)
              name-width (max 0 name-width))
        (when (> (+ name-width number-width 6 graph-width) width)
          (when (> graph-width (- (/ (* width 3) 8) number-width 6))
            (setq graph-width (max 6 (- (/ (* width 3) 8) number-width 6))))
          (if (> name-width (- width number-width 6 graph-width))
              (setq name-width (- width number-width 6 graph-width))
            (setq graph-width (- width number-width 6 name-width))))
        (let ((adds 0) (dels 0))
          (dolist (e entries)
            (unless (aref e 3)
              (setq adds (+ adds (aref e 1)) dels (+ dels (aref e 2)))))
          (let ((remaining (- (length entries) (length display-entries))))
          (dolist (e display-entries)
            (let* ((name (gethash e names))
                   (len name-width)
                   (prefix "")
                   (added (aref e 1)) (deleted (aref e 2))
                   (name-len (ngit--display-width name)))
              (when (< name-width name-len)
                (setq prefix "..." len (- len 3))
                ;; As show_stats: skip NAME-LEN - LEN bytes, then cut at a slash.
                (setq name (substring name (min (length name) (max 0 (- name-len len)))))
                (let ((slash (ngit--byte-pos name ?/ 0)))
                  (when slash (setq name (substring name slash)))))
              (let ((padding (make-string (max 0 (- len (ngit--display-width name))) ?\s)))
                (if (eq (aref e 3) 'unmerged)
                    (ngit--emit " " prefix name padding " | Unmerged\n")
                 (if (aref e 3)
                    (ngit--emit " " prefix name padding " | "
                                (format (format "%%%ds" number-width) "Bin")
                                (if (and (= added 0) (= deleted 0))
                                    "\n"
                                  (format " %d -> %d bytes\n" deleted added)))
                  (let ((add added) (del deleted))
                    (when (<= graph-width max-change)
                      (let ((total (ngit--scale-linear (+ add del) graph-width max-change)))
                        (when (and (< total 2) (> add 0) (> del 0)) (setq total 2))
                        (if (< add del)
                            (setq add (ngit--scale-linear add graph-width max-change)
                                  del (- total add))
                          (setq del (ngit--scale-linear del graph-width max-change)
                                add (- total del)))))
                    (ngit--emit " " prefix name padding " | "
                                (format (format "%%%dd" number-width) (+ added deleted))
                                (if (> (+ added deleted) 0) " " "")
                                (make-string (max 0 add) ?+) (make-string (max 0 del) ?-) "\n")))))
              ))
          (when (> remaining 0) (ngit--emit " ...\n")))
          (ngit--emit (ngit-diff--stat-summary entries adds dels)))))))

(defun ngit-diff--emit-dirstat (repo changes)
  "Emit line, file or cumulative dirstat for CHANGES in REPO."
  (require 'ngit-diff-format)
  (ngit-diff-format--emit-dirstat repo changes))

(defun ngit-diff--emit-stats (repo changes formats &optional context)
  "Emit requested FORMATS in Git's numstat, stat, shortstat order.
NUL-terminated numstat records follow diff.c:show_numstat."
  (let* ((ngit-diff-stat--name-width
          (or ngit-diff-stat--name-width
              (let ((v (ngit-config-get repo "diff.statNameWidth")))
                (and v (string-to-number v)))))
         (ngit-diff-stat--graph-width
          (or ngit-diff-stat--graph-width
              (let ((v (ngit-config-get repo "diff.statGraphWidth")))
                (and v (string-to-number v)))))
         (ngit-diff-stat--dirstat
          (or ngit-diff-stat--dirstat
              (let ((v (ngit-config-get repo "diff.dirstat")))
                (when v (ngit-diff-stat--parse-dirstat-option v)))))
         (entries (ngit-diff--stat-entries repo changes context)))
    (when (memq 'numstat formats)
      (ngit-diff--color-opaque-mark ngit-diff--color-opaque-start)
      (if ngit-diff--zero
          (dolist (e entries) (ngit-diff--emit-numstat-entry e))
        (dolist (e entries)
          (ngit--emit (cond ((eq (aref e 3) 'unmerged) "0\t0\t")
                            ((aref e 3) "-\t-\t")
                            (t (format "%d\t%d\t" (aref e 1) (aref e 2))))
                      (ngit--stat-print-name (aref e 0)) "\n")))
      (ngit-diff--color-opaque-mark ngit-diff--color-opaque-end))
    (when (memq 'stat formats) (ngit-diff--emit-stat entries))
    (when (and (memq 'shortstat formats) entries)
      (let ((adds 0) (dels 0))
        (dolist (e entries)
          (unless (aref e 3)
            (setq adds (+ adds (aref e 1)) dels (+ dels (aref e 2)))))
        (ngit--emit (ngit-diff--stat-summary entries adds dels))))
    (when (memq 'dirstat formats)
      (ngit-diff--emit-dirstat repo changes))))

(provide 'ngit-diff-stat)
;;; ngit-diff-stat.el ends here
