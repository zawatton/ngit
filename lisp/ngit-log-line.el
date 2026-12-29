;;; ngit-log-line.el --- line history for log -*- lexical-binding: t; -*-

;;; Commentary:

;; The initial log -L path reuses blame's line ancestry walk.  It is loaded
;; only for a log command that contains -L.

;;; Code:

(require 'ngit-blame)
(require 'ngit-rename)

(defun ngit-log-line--split-spec (spec)
  "Split line-range SPEC into its range and file parts."
  (let ((colon (string-match ":[^:]*\\'" spec)))
    (unless colon
      (ngit--die-with 128
                      "fatal: -L argument not 'start,end:file' or ':funcname:file': %s"
                      spec))
    (cons (substring spec 0 colon) (substring spec (1+ colon)))))

(defun ngit-log-line--file-lines (repo commit path)
  "Return PATH's lines at COMMIT, or nil when the path is absent."
  (let ((origin (ngit-blame--origin repo commit path)))
    (when origin (ngit-blame--lines (ngit-blame--blob repo (aref origin 2) path)))))

(defun ngit-log-line--range (repo range-spec path lines)
  "Resolve RANGE-SPEC for PATH against LINES."
  (if (and (> (length range-spec) 1) (= (aref range-spec 0) ?:))
      (let* ((name (substring range-spec 1))
             (extension (downcase (or (file-name-extension path) "")))
             (header-re
              (cond ((member extension '("c" "h" "cc" "cpp" "cxx"))
                     "^[ \t]*\\(?:[[:alnum:]_*]+[ \t]+\\)+[[:alpha:]_][[:alnum:]_]*[ \t]*(")
                    ((member extension '("py")) "^[ \t]*\\(?:async[ \t]+\\)?def[ \t]+")
                    ((member extension '("el")) "^[ \t]*(defun\\|defmacro)[ \t]+")
                    (t "^[ \t]*\\(?:function[ \t]+\\|def[ \t]+\\|[[:alpha:]_][[:alnum:]_]*[ \t]*(\\)")))
             (n (length lines)) (start nil) (end nil) (i 0))
        (while (and (< i n) (not start))
          (when (and (string-match-p header-re (aref lines i))
                     (string-match-p name (aref lines i)))
            (setq start i))
          (setq i (1+ i)))
        (unless start (ngit--die "fatal: -L parameter '%s' starting at line 1: no match" name))
        (setq i (1+ start))
        (while (and (< i n) (not end))
          (when (string-match-p header-re (aref lines i)) (setq end i))
          (setq i (1+ i)))
        (cons start (or end n)))
    (car (ngit-blame--ranges (list range-spec) lines path))))

(defun ngit-log-line--merge-ranges (ranges)
  "Merge adjacent or overlapping selected RANGES for each path."
  (let ((by-path (make-hash-table :test 'equal)) (result nil))
    (dolist (item ranges)
      (puthash (car item) (cons (cdr item) (gethash (car item) by-path)) by-path))
    (maphash
     (lambda (path spans)
       (setq spans (sort spans (lambda (a b) (< (car a) (car b)))))
       (let ((current nil))
         (dolist (span spans)
           (if (and current (<= (car span) (cdr current)))
               (setcdr current (max (cdr current) (cdr span)))
             (when current (push (cons path current) result))
             (setq current (cons (car span) (cdr span)))))
         (when current (push (cons path current) result))))
     by-path)
    (nreverse result)))

(defun ngit-log-line--parent-map (repo current parent ranges)
  "Map line RANGES in CURRENT to PARENT and report selected-line changes."
  (let ((changed nil) (next nil))
    (dolist (item ranges)
      (let* ((path (car item)) (range (cdr item))
             (origin (ngit-blame--origin repo current path))
             (parent-origin
              (and origin
                   (or (ngit-blame--same-path repo origin parent)
                       (ngit-blame--parent repo origin parent))))
             (old-path (and parent-origin (aref parent-origin 1)))
             (selected nil) (i (car range)) (script nil) (mapped nil))
        (when origin
          (while (< i (cdr range))
            (push (cons i i) selected)
            (setq i (1+ i)))
          (setq selected (ngit-blame-diff-ranges (nreverse selected))))
        (when parent-origin
          (setq script (ngit-blame--script repo parent-origin origin))
          (let ((split (ngit-blame-diff-pass selected script)))
            (dolist (pass (car split))
              (push (cons (nth 1 pass) (+ (nth 1 pass) (nth 2 pass))) mapped))
            (when (cdr split) (setq changed t)))
          (dolist (edit script)
            (when (and (> (aref edit 3) 0)
                       (< (car range) (+ (aref edit 1) (aref edit 3)))
                       (< (aref edit 1) (cdr range)))
              (setq changed t)
              (when (> (aref edit 2) 0)
                (push (cons (aref edit 0) (+ (aref edit 0) (aref edit 2))) mapped))))
          (when (and old-path mapped)
            (let ((lo (car (car mapped))) (hi (cdr (car mapped))))
              (dolist (r (cdr mapped))
                (setq lo (min lo (car r)) hi (max hi (cdr r))))
              (push (cons old-path (cons lo hi)) next))))
        (when (and origin (not parent-origin)) (setq changed t))))
    (cons changed (nreverse next))))

(defun ngit-log-line--history (repo commit ranges)
  "Return commits that changed selected lines, traversing every parent."
  (let ((pending (list (cons commit ranges))) (seen (make-hash-table :test 'equal))
        (result nil))
    (while pending
      (let* ((task (pop pending)) (current (car task)) (current-ranges (cdr task))
             (hex (ngit--c-hex current)))
        (unless (gethash hex seen)
          (puthash hex t seen)
          (ngit-parse-commit-object repo current)
          (let ((parents (ngit--c-orig-parents current)))
            (if (null parents)
                (when (seq-some (lambda (item)
                                  (ngit-blame--origin repo current (car item)))
                                current-ranges)
                  (push hex result))
              (let ((maps (mapcar (lambda (parent)
                                    (ngit-log-line--parent-map
                                     repo current parent current-ranges))
                                  parents)))
                (when (seq-every-p #'car maps) (push hex result))
                (cl-mapc (lambda (parent parent-map)
                           (when (cdr parent-map)
                             (push (cons parent (cdr parent-map)) pending)))
                         parents maps)))))))
    (nreverse result)))

(defun ngit-log-line--format-count (start count)
  "Format a hunk START and COUNT pair."
  (format "%d,%d" start count))

(defun ngit-log-line--trim-hunk (header body range)
  "Trim HEADER and BODY to the zero based half-open RANGE."
  (let* ((plain (replace-regexp-in-string "\033\\[[0-9;]*m" "" header))
         (start (and (string-match
                      "\\`@@ -\\([0-9]+\\)\\(,[0-9]+\\)? +\\+\\([0-9]+\\)\\(,[0-9]+\\)? @@"
                      plain)
                     (match-beginning 0)))
         (old-start (and start (string-to-number (match-string 1 plain))))
         (old-count (and start (string-to-number (or (match-string 2 plain) ",1"))))
         (new-start (and start (string-to-number (match-string 3 plain))))
         (new-count (and start (string-to-number (or (match-string 4 plain) ",1"))))
         (tail "")
         (lo (1+ (car range))) (hi (cdr range))
         (old-pos old-start) (new-pos new-start)
         (first-old nil) (first-new nil) (first-old-cursor nil) (first-new-cursor nil)
         (kept-old 0) (kept-new 0) (kept nil))
    (when start
      (dolist (line body)
        (let* ((plain-line (replace-regexp-in-string "\033\\[[0-9;]*m" "" line))
               (kind (and (> (length plain-line) 0) (aref plain-line 0)))
               (keep nil))
          (cond
           ((= kind ?\s )
            (setq keep (or (and (<= lo old-pos) (<= old-pos hi))
                           (and (<= lo new-pos) (<= new-pos hi))))
            (when keep
              (unless first-old (setq first-old old-pos first-old-cursor old-pos))
              (unless first-new (setq first-new new-pos first-new-cursor new-pos))
              (setq kept-old (1+ kept-old) kept-new (1+ kept-new)))
            (setq old-pos (1+ old-pos) new-pos (1+ new-pos)))
           ((= kind ?-)
            (setq keep (and (<= lo old-pos) (<= old-pos hi)))
            (when keep
              (unless first-old (setq first-old old-pos first-old-cursor old-pos))
              (unless first-new-cursor (setq first-new-cursor new-pos))
              (setq kept-old (1+ kept-old)))
            (setq old-pos (1+ old-pos)))
           ((= kind ?+)
            (setq keep (and (<= lo new-pos) (<= new-pos hi)))
            (when keep
              (unless first-new (setq first-new new-pos first-new-cursor new-pos))
              (unless first-old-cursor (setq first-old-cursor old-pos))
              (setq kept-new (1+ kept-new)))
            (setq new-pos (1+ new-pos)))
           ((= kind ?\\) (setq keep (or (> kept-old 0) (> kept-new 0)))))
          (when keep
            (push (replace-regexp-in-string
                   "\033\\[m\\([ \t]*\\)\033\\[32m" "\\1" line)
                  kept))))
      (when (or (> kept-old 0) (> kept-new 0))
        (let* ((old-hstart
                (if (and (= old-count 0) (> old-start 0) (> kept-new 0))
                    (or first-new new-start)
                  (max 0 (or first-old (1- first-old-cursor)))))
               (new-hstart
                (if (and (= new-count 0) (> new-start 0) (> kept-old 0))
                    (or first-old old-start)
                  (max 0 (or first-new (1- first-new-cursor)))))
               (body-lines (nreverse kept))
               (colored (string-match-p "\033\\[" header))
               (new-header
                (concat (if colored "\033[36m" "")
                        (format "@@ -%s +%s @@%s"
                                (ngit-log-line--format-count old-hstart kept-old)
                                (ngit-log-line--format-count new-hstart kept-new)
                                tail)
                        (if colored "\033[m" ""))))
          (cons new-header body-lines))))))

(defun ngit-log-line--hunk-range (header ranges)
  "Find the selected line range intersecting unified diff HEADER in RANGES."
  (let ((plain (replace-regexp-in-string "\033\\[[0-9;]*m" "" header)))
    (when (string-match
           "\\`@@ -\\([0-9]+\\)\\(,\\([0-9]+\\)\\)? +\\+\\([0-9]+\\)\\(,\\([0-9]+\\)\\)? @@"
           plain)
      (let* ((old-start (string-to-number (match-string 1 plain)))
             (old-count (string-to-number (or (match-string 3 plain) "1")))
             (new-start (string-to-number (match-string 4 plain)))
             (new-count (string-to-number (or (match-string 6 plain) "1"))))
        (let ((remaining ranges) (found nil))
          (while remaining
            (let* ((item (pop remaining))
                   (lo (car (cdr item))) (hi (cdr (cdr item))))
              (when (or (and (> old-count 0) (<= lo (+ old-start old-count -1))
                             (>= hi old-start))
                        (and (> new-count 0) (<= lo (+ new-start new-count -1))
                             (>= hi new-start)))
                (setq found
                      (if found
                          (cons (car found)
                                (cons (min (car (cdr found)) lo)
                                      (max (cdr (cdr found)) hi)))
                        (cons (car item) (cons lo hi)))))))
          found)))))

(defun ngit-log-line--hunk-changes-range-p (header body range)
  "Return non-nil when HEADER and BODY change a line in RANGE."
  (let* ((plain (replace-regexp-in-string "\033\\[[0-9;]*m" "" header))
         (lo (1+ (car range))) (hi (cdr range))
         (old-pos nil) (new-pos nil) (changed nil))
    (when (string-match
           "\\`@@ -\\([0-9]+\\)\\(,\\([0-9]+\\)\\)? +\\+\\([0-9]+\\)\\(,\\([0-9]+\\)\\)? @@"
           plain)
      (setq old-pos (string-to-number (match-string 1 plain))
            new-pos (string-to-number (match-string 4 plain)))
      (dolist (line body)
        (let* ((clean (replace-regexp-in-string "\033\\[[0-9;]*m" "" line))
               (kind (and (> (length clean) 0) (aref clean 0))))
          (cond
           ((= kind ?\s ) (setq old-pos (1+ old-pos) new-pos (1+ new-pos)))
           ((= kind ?-) (when (and (<= lo old-pos) (<= old-pos hi))
                          (setq changed t))
            (setq old-pos (1+ old-pos)))
           ((= kind ?+) (when (and (<= lo new-pos) (<= new-pos hi))
                          (setq changed t))
            (setq new-pos (1+ new-pos)))))))
    changed))

(defun ngit-log-line--patch-output (text ranges)
  "Adjust ordinary diff TEXT to the metadata and line ranges in RANGES."
  (let ((lines (split-string text "\n" nil)) (out nil) (path nil)
        (single-range (and (= (length ranges) 1) (cdar ranges))))
    (when (and lines (string-empty-p (car (last lines))))
      (setq lines (butlast lines)))
    (while lines
      (let* ((line (pop lines))
             (plain (replace-regexp-in-string "\033\\[[0-9;]*m" "" line)))
        (cond
         ((string-prefix-p "diff --git " plain)
          (when (and out (not (string-empty-p (car out)))) (push "" out))
          (when (string-match "\\`diff --git a/\\(.*\\) b/\\(.*\\)\\'" plain)
            (setq path (match-string 2 plain))
            (when (string-prefix-p "\"" path)
              (require 'ngit-patch)
              (setq path (ngit-patch--unquote path)))
            (when (string-prefix-p "b/" path) (setq path (substring path 2))))
          (push line out))
         ((string-match-p "\\`@@ -" plain)
          (let ((body nil))
            (while (and lines
                        (let ((next (replace-regexp-in-string
                                     "\033\\[[0-9;]*m" "" (car lines))))
                          (and (> (length next) 0)
                               (memq (aref next 0) '(?\s ?+ ?- ?\\)))))
              (push (pop lines) body))
            (let* ((eligible
                    (if (and ranges
                             (seq-every-p (lambda (item)
                                            (equal (car item) (car (car ranges))))
                                          ranges))
                        ranges
                      (seq-filter (lambda (item) (equal (car item) path)) ranges)))
                   (body (nreverse body))
                   (selected
                    (if single-range
                        (list (cons (car (car eligible)) single-range))
                      (seq-filter
                       (lambda (item)
                         (ngit-log-line--hunk-changes-range-p line body (cdr item)))
                       eligible))))
              (dolist (item selected)
                (let ((trimmed (ngit-log-line--trim-hunk line body (cdr item))))
                  (when trimmed
                    (push (car trimmed) out)
                    (dolist (body-line (cdr trimmed)) (push body-line out))))))))
         ((or (string-prefix-p "new file mode " plain)
              (string-prefix-p "deleted file mode " plain)
              (string-prefix-p "index " plain)))
         (t
          (when (string-prefix-p "diff --git " plain)
            (when (and out (not (string-empty-p (car out)))) (push "" out)))
          (push line out)))))
    (concat (mapconcat #'identity (nreverse out) "\n") "\n")))

(defun ngit-log-line--graph-output (repo text commits)
  "Prefix line-history TEXT with a graph column for COMMITS."
  (let ((lines (split-string text "\n" nil)) (remaining commits)
        (edge "  ") (out nil))
    (when (and lines (string-empty-p (car (last lines))))
      (setq lines (butlast lines)))
    (dolist (line lines)
      (let ((plain (replace-regexp-in-string "\033\\[[0-9;]*m" "" line)))
        (if (and remaining
                 (string-prefix-p (substring (car remaining) 0 7) plain))
            (let ((commit (ngit-parse-commit-object repo (ngit-commit (pop remaining)))))
              (setq edge (if (ngit--c-orig-parents commit) "| " "  "))
              (push (concat "* " line) out))
          (push (concat edge line) out))))
    (concat (mapconcat #'identity (nreverse out) "\n") "\n")))

(defun ngit-log-line--run (repo args)
  "Run line-history output for log -L in REPO."
  (let ((rest args) (specs nil) (rev "HEAD") (options nil)
        (suppress nil) (graph nil) (literal nil))
    (while rest
      (let ((arg (pop rest)))
        (cond
         ((string= arg "--") (setq literal t))
         ((and (not literal) (string= arg "-L"))
          (unless rest (ngit--option-missing "log" arg))
          (let ((parts (ngit-log-line--split-spec (pop rest))))
            (push parts specs)))
         ((and (not literal) (string-prefix-p "-L" arg))
          (let ((parts (ngit-log-line--split-spec (substring arg 2))))
            (push parts specs)))
         ((member arg '("-s" "--no-patch"))
          (setq suppress t options (append options (list arg))))
         ((member arg '("-p" "--patch"))
          (setq options (append options (list arg))))
         ((string= arg "--graph") (setq graph t))
         ((member arg '("--oneline" "--color" "--color=always" "--color=never"
                        "--color=auto" "--no-color" "--reverse"
                        "-M" "-C" "--find-renames" "--no-renames"
                        "--stat" "--name-only" "--name-status"))
          (if (member arg '("--stat" "--name-only" "--name-status"))
              (ngit--die "fatal: -L does not yet support diff formats besides -p and -s")
            (setq options (append options (list arg)))))
         ((string-prefix-p "--word-diff" arg)
          (unless (string= arg "--word-diff")
            (setq options (append options (list arg)))))
         ((string-prefix-p "-U" arg)
          (unless (member arg '("-U0" "--unified=0"))
            (setq options (append options (list arg)))))
         ((string-match-p "\\`-[0-9]+\\'" arg)
          (setq options (append options (list arg))))
         ((or (string-prefix-p "--format=" arg) (string-prefix-p "--pretty=" arg))
          (setq options (append options (list arg))))
         ((and (not literal) (string-prefix-p "-" arg))
          (ngit--die "fatal: unsupported log -L option %s" arg))
         ((not literal) (setq rev arg))
         (t (ngit--die "fatal: -L<range>:<file> cannot be used with pathspec")))))
    (unless specs
      (ngit--die-with 129 "fatal: -L requires a range and file"))
    (let* ((raw (or (ngit-rev-try repo rev)
                    (ngit--die "fatal: bad revision '%s'" rev)))
           (hex (or (ngit-peel repo raw 'commit t)
                    (ngit--die "fatal: Non commit %s?" rev)))
           (commit (ngit-commit hex))
           (ngit-blame--origins (make-hash-table :test 'equal))
           (ngit-blame--entries (make-hash-table :test 'equal))
           (ngit-blame--blobs (make-hash-table :test 'equal))
           (ngit-blame--recent nil)
           (ngit-blame--diff-state (ngit-blame-diff-state nil))
           (ngit-blame--convert nil)
           (ranges nil) (max-count nil)
           (found nil))
      (dolist (spec (nreverse specs))
        (let* ((range-spec (car spec)) (path (cdr spec))
               (start (ngit-blame--origin repo commit path)))
          (unless start (ngit--die "fatal: There is no path %s in the commit" path))
          (let* ((lines (ngit-blame--lines (ngit-blame--blob repo (aref start 2) path)))
                 (range (ngit-log-line--range repo range-spec path lines)))
            (unless range (ngit--die "fatal: invalid line range %s" range-spec))
            (push (cons path range) ranges))))
      (setq ranges (ngit-log-line--merge-ranges (nreverse ranges))
            found (ngit-log-line--history repo commit ranges))
      ;; The line walk discovers parents as it follows the selected lines,
      ;; which can differ from log's default date order when a later change
      ;; replaces a line introduced on another path through the history.
      ;; Match log's stable newest-committer-date ordering before asking the
      ;; ordinary formatter to render the selected commits without walking.
      (setq found
            (mapcar (lambda (c) (aref c 0))
                    (let ((commits
                           (mapcar (lambda (id)
                                     (ngit-parse-commit-object repo (ngit-commit id)))
                                   found)))
                      (sort commits
                            (lambda (a b)
                              (if (= (ngit--c-date a) (ngit--c-date b))
                                  (and (not (eq a b)) (ngit--history-reaches a b))
                                (> (ngit--c-date a) (ngit--c-date b))))))))
      (when (member "--reverse" options)
        (setq found (nreverse found)))
      ;; `show -L' formats the line history for the requested commit only;
      ;; unlike `log -L', it does not walk back through all commits that
      ;; touched the selected lines.
      (when (equal ngit-command-name "show")
        (setq found (seq-take found (min 1 (length found)))))
      (setq max-count
            (or (seq-some
                 (lambda (option)
                   (when (string-match "\\`-\\([0-9]+\\)\\'" option)
                     (string-to-number (match-string 1 option))))
                 options)
                (seq-some
                 (lambda (option)
                   (when (string-match "\\`--max-count=\\([0-9]+\\)\\'" option)
                     (string-to-number (match-string 1 option))))
                 options)))
      (when max-count (setq found (seq-take found (min max-count (length found)))))
      (when found
        (when (and graph (not (member "--oneline" options)))
          (ngit--die "fatal: log -L --graph currently requires --oneline"))
        (unless suppress
          (unless (or (member "-p" options) (member "--patch" options))
            (setq options (append options '("-p"))))
          ;; Line history needs the whole selected span available for cropping;
          ;; ordinary unified context can end before an open-ended -L range.
          (setq options (append options '("-U999999"))))
        (let ((text nil))
          (dolist (id found)
            (let* ((entry (ngit-parse-commit-object repo (ngit-commit id)))
                   (selected-ranges
                    (if (and (> (length ranges) 1)
                             (null (ngit--c-orig-parents entry)))
                        (list (car ranges))
                      ranges))
                   (piece
                    (let ((ngit--out nil))
                      (ngit--cmd-log-impl
                       repo (append options (list "--no-walk=unsorted" id)))
                      (apply #'concat (nreverse ngit--out)))))
              (push (if suppress piece
                      (ngit-log-line--patch-output piece selected-ranges))
                    text)
              (when (and (cdr (member id found))
                         (not (seq-some (lambda (option)
                                          (or (string-prefix-p "--format=" option)
                                              (string-prefix-p "--pretty=" option)))
                                        options))
                         (or (not (member "--oneline" options))
                             (and (not suppress)
                                  (> (length (ngit--c-orig-parents entry)) 1)))
                (push "\n" text)))))
          (setq text (apply #'concat (nreverse text)))
          (ngit--emit (if graph (ngit-log-line--graph-output repo text found) text)))))))

(provide 'ngit-log-line)

;;; ngit-log-line.el ends here
