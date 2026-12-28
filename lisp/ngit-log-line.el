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

(defun ngit-log-line--history (repo commit ranges)
  "Return commits that changed any PATH/RANGE pair in RANGES along first parents."
  (let ((current commit) (result nil))
    (while current
      (ngit-parse-commit-object repo current)
      (let ((parent (car (ngit--c-orig-parents current))) (changed nil) (next nil))
        (dolist (item ranges)
          (let* ((path (car item)) (range (cdr item))
                 (origin (ngit-blame--origin repo current path))
                 (parent-origin
                  (and parent origin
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
            (when (and origin (not parent-origin)) (setq changed t)))
          (when changed (push (ngit--c-hex current) result)))
        (setq ranges (nreverse next) current parent)))
    (nreverse result)))

(defun ngit-log-line--patch-output (text)
  "Adjust ordinary diff TEXT to the metadata and hunk form used by log -L."
  (let ((lines (split-string text "\n" nil)) (out nil))
    (when (and lines (string-empty-p (car (last lines))))
      (setq lines (butlast lines)))
    (dolist (line lines)
      (let ((plain (replace-regexp-in-string "\033\\[[0-9;]*m" "" line)))
      (unless (or (string-prefix-p "new file mode " plain)
                  (string-prefix-p "deleted file mode " plain)
                  (string-prefix-p "index " plain))
        (when (string-prefix-p "diff --git " line)
          (when (and out (not (string-empty-p (car out)))) (push "" out)))
        (when (string-match
               "\\`@@ -\\([0-9]+\\)\\(,[0-9]+\\)? +\\+\\([0-9]+\\)\\(,[0-9]+\\)? @@"
               line)
          (let ((old-start (match-string 1 line))
                (old-count (or (match-string 2 line) ",1"))
                (new-start (match-string 3 line))
                (new-count (or (match-string 4 line) ",1"))
                (tail (substring line (match-end 0))))
            (setq line (format "@@ -%s%s +%s%s @@%s" old-start old-count
                               new-start new-count tail))))
        (push line out))))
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
                        "--stat" "--name-only" "--name-status" "--word-diff"))
          (if (member arg '("--stat" "--name-only" "--name-status" "--word-diff"))
              (ngit--die "fatal: -L does not yet support diff formats besides -p and -s")
            (setq options (append options (list arg)))))
         ((string-prefix-p "-U" arg)
          (setq options (append options (list arg))))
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
           (ranges nil)
           (found nil))
      (dolist (spec (nreverse specs))
        (let* ((range-spec (car spec)) (path (cdr spec))
               (start (ngit-blame--origin repo commit path)))
          (unless start (ngit--die "fatal: There is no path %s in the commit" path))
          (let* ((lines (ngit-blame--lines (ngit-blame--blob repo (aref start 2) path)))
                 (range (ngit-log-line--range repo range-spec path lines)))
            (unless range (ngit--die "fatal: invalid line range %s" range-spec))
            (push (cons path range) ranges))))
      (setq found (ngit-log-line--history repo commit (nreverse ranges)))
      (when found
        (when (and graph (not (member "--oneline" options)))
          (ngit--die "fatal: log -L --graph currently requires --oneline"))
        (unless suppress
          (unless (or (member "-p" options) (member "--patch" options))
            (setq options (append options '("-p")))))
        (let ((text
               (let ((ngit--out nil))
                 (ngit--cmd-log-impl
                  repo (append options (list "--no-walk=unsorted") found
                               (and (not suppress)
                                    (append (list "--")
                                            (delete-dups (mapcar #'car (nreverse ranges)))))))
                 (apply #'concat (nreverse ngit--out)))))
          (if graph
              (dolist (line (split-string text "\n" t))
                (ngit--emit "* " line "\n"))
            (ngit--emit (if suppress text (ngit-log-line--patch-output text)))))))))

(provide 'ngit-log-line)

;;; ngit-log-line.el ends here
