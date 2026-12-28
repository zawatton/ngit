;;; ngit-patch-mode.el --- patch mode of add, reset, checkout, stash -*- lexical-binding: t -*-

;;; Commentary:

;; The hunk selection loop behind `add -p' and its relatives.  The hunks come
;; from ngit's own plumbing diff and the selection is applied with ngit's own
;; `apply', which changes nothing when a patch does not apply.  Answers are
;; read from standard input one line at a time.

;;; Code:

(require 'ngit-native)

(declare-function ngit-cmd-apply "ngit-patch" (repo args &optional input))
(declare-function ngit-cmd-diff-plumbing "ngit-diff-plumbing" (repo args))
(declare-function ngit-update-index-command "ngit-update-index" (repo args))
(declare-function ngit-editor-run "ngit-editor" (repo file))
(declare-function ngit-editor-comment "ngit-editor" (repo))
(declare-function ngit-editor-process "ngit-editor" (repo argv))
(declare-function ngit-grep--regexp "ngit-grep" (pat mode))

;;;; Modes

;; (NAME DIFF APPLY CHECK REVERSE VERB ING TARGET)
(defconst ngit-patch-mode--modes
  '((add ("diff-files" "--ignore-submodules=dirty") ("--cached") ("--cached")
         nil "stage" "staging" "")
    (stash ("diff-index") ("--cached") ("--cached")
           nil "stash" "stashing" "")
    (reset-head ("diff-index" "--cached") ("-R" "--cached") ("-R" "--cached")
                t "unstage" "unstaging" "")
    (reset-other ("diff-index" "-R" "--cached") ("--cached") ("--cached")
                 nil "apply" "applying" " to index")
    (checkout-index ("diff-files") ("-R") ("-R")
                    t "discard" "discarding" " from worktree")
    (checkout-head ("diff-index") nil ("-R")
                   t "discard" "discarding" " from index and worktree")
    (checkout-other ("diff-index" "-R") nil nil
                    nil "apply" "applying" " to index and worktree")
    (worktree-head ("diff-index") ("-R") ("-R")
                   t "discard" "discarding" " from worktree")
    (worktree-other ("diff-index" "-R") nil nil
                    nil "apply" "applying" " to worktree")))

(defun ngit-patch-mode--diff-args (mode) (nth 1 mode))
(defun ngit-patch-mode--apply-args (mode) (nth 2 mode))
(defun ngit-patch-mode--check-args (mode) (nth 3 mode))
(defun ngit-patch-mode--reverse (mode) (nth 4 mode))
(defun ngit-patch-mode--verb (mode) (nth 5 mode))
(defun ngit-patch-mode--ing (mode) (nth 6 mode))
(defun ngit-patch-mode--target (mode) (nth 7 mode))

;;;; State

(defvar ngit-patch-mode--repo nil)
(defvar ngit-patch-mode--unmerged nil
  "Non-nil when the diff named unmerged paths.")
(defvar ngit-patch-mode--edited nil
  "Table from edited hunks to the number of pieces they had before.")
(defvar ngit-patch-mode--mode nil)
(defvar ngit-patch-mode--colors nil
  "Plist of the prompt, header, help and error colors, nil without color.")
(defvar ngit-patch-mode--input ""
  "Bytes read from standard input and not yet consumed.")
(defvar ngit-patch-mode--eof nil)
(defvar ngit-patch-mode--single-key nil
  "Non-nil with interactive.singleKey: `echo' once git's warning was given.")

(defvar ngit-patch-mode--shared nil
  "(INPUT . EOF) of a caller, such as the menu of `add -i', or nil.")

;;;; Input and output

(defun ngit-patch-mode--read-line (&optional crlf)
  "Read one line of standard input without its end; nil at end of input.
With CRLF, a carriage return before the end of line goes too."
  (ngit--flush)
  (ngit-native-check-interrupt)
  (let (line unfinished)
    (while (not line)
      (let ((end (string-search "\n" ngit-patch-mode--input)))
        (cond
         (end (setq line (substring ngit-patch-mode--input 0 end)
                    ngit-patch-mode--input
                    (substring ngit-patch-mode--input (1+ end))))
         (ngit-patch-mode--eof
          (if (equal ngit-patch-mode--input "")
              (setq line 'eof)
            (setq line ngit-patch-mode--input ngit-patch-mode--input ""
                  unfinished t)))
         (t
          (ngit-native-check-interrupt 0 1 -1)
          (let* ((address (ngit-native--buffer-address 0 65536))
                 (n (ngit-native-fd-read 0 address 4096)))
            (if (<= n 0)
                (setq ngit-patch-mode--eof t)
              (setq ngit-patch-mode--input
                    (concat ngit-patch-mode--input
                            (ptr-read-bytes address n)))))))))
    (cond ((eq line 'eof) nil)
          ((and crlf (not unfinished) (string-suffix-p "\r" line)) (substring line 0 -1))
          (t line))))

(defun ngit-patch-mode--answer ()
  "Read the answer to a prompt, as git does under interactive.singleKey.
Without a terminal git warns once, reads a line and writes it back."
  (if (not ngit-patch-mode--single-key)
      (ngit-patch-mode--read-line)
    (unless (eq ngit-patch-mode--single-key 'echo)
      (ngit--flush)
      (ngit-native-write-stderr
       "warning: reading single keystrokes not supported on this platform; reading line instead\n")
      (setq ngit-patch-mode--single-key 'echo))
    (let ((line (ngit-patch-mode--read-line t)))
      (ngit--emit (or line "") "\n")
      line)))

(defun ngit-patch-mode--colored (slot text)
  (if ngit-patch-mode--colors
      (concat (plist-get ngit-patch-mode--colors slot) text "\e[m")
    text))

(defun ngit-patch-mode--say (slot fmt &rest args)
  "Print the line FMT of ARGS on standard output in the color of SLOT."
  (ngit--emit (ngit-patch-mode--colored slot (apply #'format fmt args)) "\n"))

(defun ngit-patch-mode--error (fmt &rest args)
  (apply #'ngit-patch-mode--say :error fmt args))

(defun ngit-patch-mode--yes-no (prompt)
  "Ask PROMPT until the answer is y or n; return t, nil or `eof'."
  (let (answer)
    (while (not answer)
      (ngit--emit (ngit-patch-mode--colored :prompt prompt))
      (let ((line (ngit-patch-mode--answer)))
        (cond ((not line) (setq answer 'eof))
              ((equal line ""))
              ((memq (aref line 0) '(?y ?Y)) (setq answer 'yes))
              ((memq (aref line 0) '(?n ?N)) (setq answer 'no)))))
    (cond ((eq answer 'yes) t) ((eq answer 'eof) 'eof))))

;;;; Parsing

;; A file is a vector
;;   [PRE POST MODE-HUNK ADDED DELETED BINARY HUNKS COLOR-PRE COLOR-POST]
;; with PRE and POST the header lines around the mode change, and a hunk is
;;   [OLD OLD-COUNT NEW NEW-COUNT EXTRA LINES COLORS USE DELTA COLOR-HEADER MODE]
;; LINES are the body lines with their newlines, COLORS the colored lines
;; parallel to them (or nil), and USE is nil, `yes' or `no'.

(defmacro ngit-patch-mode--field (name index)
  `(defsubst ,name (x) (aref x ,index)))

(ngit-patch-mode--field ngit-patch-mode--old 0)
(ngit-patch-mode--field ngit-patch-mode--old-count 1)
(ngit-patch-mode--field ngit-patch-mode--new 2)
(ngit-patch-mode--field ngit-patch-mode--new-count 3)
(ngit-patch-mode--field ngit-patch-mode--extra 4)
(ngit-patch-mode--field ngit-patch-mode--lines 5)
(ngit-patch-mode--field ngit-patch-mode--colors-of 6)
(ngit-patch-mode--field ngit-patch-mode--use 7)
(ngit-patch-mode--field ngit-patch-mode--delta 8)
(ngit-patch-mode--field ngit-patch-mode--color-header 9)
(ngit-patch-mode--field ngit-patch-mode--is-mode 10)

(defun ngit-patch-mode--lines-of (text)
  "Split TEXT into lines that keep their newlines."
  (let ((start 0) (n (length text)) out)
    (while (< start n)
      (let ((end (string-search "\n" text start)))
        (setq end (if end (1+ end) n))
        (push (substring text start end) out)
        (setq start end)))
    (nreverse out)))

(defun ngit-patch-mode--parse-header (line)
  "Return (OLD OLD-COUNT NEW NEW-COUNT EXTRA) of the hunk header LINE."
  (unless (string-match
           "\\`@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
           line)
    (ngit--die "error: could not parse hunk header '%s'" (string-trim-right line)))
  (list (string-to-number (match-string 1 line))
        (if (match-string 2 line) (string-to-number (match-string 2 line)) 1)
        (string-to-number (match-string 3 line))
        (if (match-string 4 line) (string-to-number (match-string 4 line)) 1)
        (substring line (match-end 0))))

(defun ngit-patch-mode--parse (plain colored)
  "Parse the diff lines PLAIN, with COLORED parallel to them or nil."
  (let (files file hunk seen-mode)
    (cl-labels
        ((close-hunk ()
           (when (and hunk file)
             (aset hunk 5 (nreverse (aref hunk 5)))
             (aset hunk 6 (and (car (aref hunk 6)) (nreverse (aref hunk 6))))
             (if (eq (aref hunk 10) t)
                 (aset file 2 hunk)
               (push hunk (aref file 6))))
           (setq hunk nil))
         (close-file ()
           (close-hunk)
           (when file
             (dolist (i '(0 1 7 8)) (aset file i (nreverse (aref file i))))
             (aset file 6 (nreverse (aref file 6)))
             (when (aref file 2) (push (aref file 2) (aref file 6)))
             (aset file 6 (vconcat (aref file 6)))
             (push file files)
             (setq file nil))))
      (dolist (line plain)
        (let ((color (pop colored)))
          (cond
           ((string-prefix-p "diff " line)
            (close-file)
            (setq file (vector (list line) nil nil nil nil nil nil
                               (list color) nil)
                  seen-mode nil))
           ((not file))
           ((string-prefix-p "* Unmerged path " line))
           ;; A deletion is one hunk, from its mode line to the end.
           ((and (string-prefix-p "@@ " line) (not (aref file 4)))
            (close-hunk)
            (let ((header (ngit-patch-mode--parse-header line)))
              (setq hunk (vector (nth 0 header) (nth 1 header)
                                 (nth 2 header) (nth 3 header)
                                 (nth 4 header) nil nil nil 0 color nil))))
           ((string-prefix-p "deleted file " line)
            (aset file 4 t)
            (setq hunk (vector 0 0 0 0 "" (list line) (list color) nil 0 nil 'deletion)))
           ((and hunk (or (not (aref hunk 10)) (eq (aref hunk 10) 'deletion)))
            (push line (aref hunk 5))
            (push color (aref hunk 6)))
           ((string-prefix-p "old mode " line)
            (setq seen-mode t
                  hunk (vector 0 0 0 0 "" (list line) (list color) nil 0 nil t)))
           ((and hunk (string-prefix-p "new mode " line))
            (push line (aref hunk 5))
            (push color (aref hunk 6))
            (close-hunk))
           (t
            (cond ((string-prefix-p "new file " line) (aset file 3 t))
                  ((or (string-prefix-p "Binary files " line)
                       (string-prefix-p "GIT binary patch" line))
                   (aset file 5 t)))
            (let ((pre (if seen-mode 1 0)))
              (push line (aref file pre))
              (push color (aref file (+ 7 pre))))))))
      (close-file))
    (nreverse files)))

(defun ngit-patch-mode--marker (line)
  (let ((c (aref line 0))) (if (= c ?\n) ?\s c)))

(defun ngit-patch-mode--groups (hunk)
  "Count the groups of changed lines of HUNK."
  (let ((groups 0) (marker ?\s))
    (unless (ngit-patch-mode--is-mode hunk)
      (dolist (line (ngit-patch-mode--lines hunk))
        (let ((c (ngit-patch-mode--marker line)))
          (unless (= c ?\\)
            (when (and (memq c '(?- ?+)) (not (memq marker '(?- ?+))))
              (setq groups (1+ groups)))
            (setq marker c)))))
    groups))

(defun ngit-patch-mode--counts (lines)
  "Return (OLD . NEW), the line counts of the hunk body LINES."
  (let ((old 0) (new 0))
    (dolist (line lines)
      (pcase (ngit-patch-mode--marker line)
        (?- (setq old (1+ old)))
        (?+ (setq new (1+ new)))
        (?\s (setq old (1+ old) new (1+ new)))))
    (cons old new)))

(defun ngit-patch-mode--splittable (hunk)
  "How many pieces HUNK can be split into.
git does not count again after an edit."
  (or (gethash hunk ngit-patch-mode--edited)
      (ngit-patch-mode--groups hunk)))

(defun ngit-patch-mode--split (hunk)
  "Return the pieces of HUNK, one for each group of changed lines."
  (let* ((lines (vconcat (ngit-patch-mode--lines hunk)))
         (colors (vconcat (ngit-patch-mode--colors-of hunk)))
         (n (length lines))
         (marker ?\s)
         (run nil)              ; start of the context run after a change
         (changed nil)
         (starts (list 0))
         ends)
    (dotimes (i n)
      (let ((c (ngit-patch-mode--marker (aref lines i))))
        (unless (= c ?\\)
          (cond ((memq c '(?- ?+))
                 (when (and run changed)
                   ;; The context run belongs to both pieces.
                   (push i ends)
                   (push run starts))
                 (setq run nil changed t))
                ((memq marker '(?- ?+)) (setq run i)))
          (setq marker c))))
    (setq starts (nreverse starts)
          ends (nreverse (cons n ends)))
    (let ((old (ngit-patch-mode--old hunk))
          (new (ngit-patch-mode--new hunk))
          (previous-end 0)
          (first t)
          pieces)
      (while starts
        (let* ((start (pop starts))
               (end (pop ends))
               (body (append (seq-subseq lines start end) nil))
               (count (ngit-patch-mode--counts body)))
          (unless first
            (let* ((shared (ngit-patch-mode--counts
                            (append (seq-subseq lines start previous-end) nil)))
                   (previous (car pieces)))
              (setq old (- (+ (ngit-patch-mode--old previous)
                              (ngit-patch-mode--old-count previous))
                           (car shared))
                    new (- (+ (ngit-patch-mode--new previous)
                              (ngit-patch-mode--new-count previous))
                           (cdr shared)))))
          (push (vector old (car count) new (cdr count)
                        (if first (ngit-patch-mode--extra hunk) "\n")
                        body (and (> (length colors) 0)
                                  (append (seq-subseq colors start end) nil))
                        ;; Every piece keeps the choice already made, as in git.
                        (ngit-patch-mode--use hunk)
                        (if first (ngit-patch-mode--delta hunk) 0)
                        (let ((header (ngit-patch-mode--color-header hunk)))
                          (if first header
                            (and header
                                 (concat (substring header 0 (or (string-search "@@" header) 0))
                                         "@@ @@\e[m\n"))))
                        nil)
                pieces)
          (setq first nil previous-end end)))
      (nreverse pieces))))

;;;; Rendering

(defun ngit-patch-mode--header-text (old old-count new new-count)
  (concat "@@ -" (number-to-string old)
          (if (= old-count 1) "" (format ",%d" old-count))
          " +" (number-to-string new)
          (if (= new-count 1) "" (format ",%d" new-count))
          " @@"))

(defun ngit-patch-mode--render (hunk delta colored)
  "Render HUNK shifted by DELTA lines; use its colored lines with COLORED."
  (let ((body (apply #'concat (if colored (ngit-patch-mode--colors-of hunk)
                                (ngit-patch-mode--lines hunk)))))
    (if (ngit-patch-mode--is-mode hunk)
        body
      (let* ((reverse (ngit-patch-mode--reverse ngit-patch-mode--mode))
             (text (ngit-patch-mode--header-text
                    (if reverse (- (ngit-patch-mode--old hunk) delta)
                      (ngit-patch-mode--old hunk))
                    (ngit-patch-mode--old-count hunk)
                    (if reverse (ngit-patch-mode--new hunk)
                      (+ (ngit-patch-mode--new hunk) delta))
                    (ngit-patch-mode--new-count hunk)))
             (header (and colored (ngit-patch-mode--color-header hunk))))
        (if header
            (let* ((start (or (string-search "@@" header) 0))
                   (end (string-search "@@" header (+ start 2))))
              ;; git writes its own colour here: what a diffFilter put in
              ;; front of it goes.
              (concat (substring header (min start (or (string-search "\e" header) start))
                                 start)
                      text
                      (if end (substring header (+ end 2)) "\n")
                      body))
          (concat text (ngit-patch-mode--extra hunk) body))))))

(defun ngit-patch-mode--file-header (file with-mode colored)
  (let ((mode (aref file 2)))
    (concat (apply #'concat (aref file (if colored 7 0)))
            (if (and with-mode mode)
                (ngit-patch-mode--render mode 0 colored)
              "")
            (apply #'concat (aref file (if colored 8 1))))))

(defun ngit-patch-mode--merge (hunk next)
  "Append NEXT, which touches or overlaps HUNK, to HUNK.
Return the result, or nil after naming the lines that do not overlap."
  (let* ((overlap (- (+ (ngit-patch-mode--new hunk)
                        (ngit-patch-mode--new-count hunk))
                     (+ (ngit-patch-mode--new next)
                        (ngit-patch-mode--delta hunk))))
         (rest (ngit-patch-mode--lines next))
         (left overlap)
         (count 0)
         shared bad)
    ;; The shared lines of NEXT have to be context.
    (while (and rest (> left 0) (not bad))
      (setq count (1+ count))
      (if (memq (ngit-patch-mode--marker (car rest)) '(?- ?+))
          (setq bad t)
        (setq left (1- left))
        (push (pop rest) shared)))
    ;; git compares only the last of the shared lines.
    (setq shared (car shared))
    (if (or bad
            (and shared
                 (not (equal shared (car (last (ngit-patch-mode--lines hunk)))))))
        (progn
          (ngit--flush)
          (ngit-native-write-stderr
           (if bad
               (format "error: expected context line #%d in\n%s\n" count
                       (apply #'concat (ngit-patch-mode--lines next)))
             (format "error: hunks do not overlap:\n%s\n\tdoes not end with:\n%s\n"
                     (apply #'concat (ngit-patch-mode--lines hunk)) shared)))
          nil)
      (vector (ngit-patch-mode--old hunk)
            (- (+ (ngit-patch-mode--old-count hunk)
                  (ngit-patch-mode--old-count next))
               overlap)
            (ngit-patch-mode--new hunk)
            (- (+ (ngit-patch-mode--new-count hunk)
                  (ngit-patch-mode--new-count next))
               overlap)
            (ngit-patch-mode--extra hunk)
            (append (ngit-patch-mode--lines hunk) rest)
            nil 'yes
            (+ (ngit-patch-mode--delta hunk) (ngit-patch-mode--delta next))
            nil nil))))

(defun ngit-patch-mode--reassemble (file use-all)
  "Return the patch of the chosen hunks of FILE, or of all with USE-ALL."
  (let* ((hunks (aref file 6))
         (n (length hunks))
         (mode (aref file 2))
         (i (if mode 1 0))
         (delta 0)
         (out (list (ngit-patch-mode--file-header
                     file (and mode (or use-all (eq (ngit-patch-mode--use (aref hunks 0)) 'yes)))
                     nil))))
    (while (< i n)
      (let ((hunk (aref hunks i))
            (start-index i)
            (merging t))
        (if (not (or use-all (eq (ngit-patch-mode--use hunk) 'yes)))
            (setq delta (+ delta (- (ngit-patch-mode--old-count hunk)
                                    (ngit-patch-mode--new-count hunk))))
          (while (and merging
                      (< (1+ i) n)
                      (let ((next (aref hunks (1+ i))))
                        (and (or use-all (eq (ngit-patch-mode--use next) 'yes))
                             ;; git's rule looks at the new side only: pieces
                             ;; that start at one line stay apart.
                             (let ((start (+ (ngit-patch-mode--new next)
                                             (ngit-patch-mode--delta hunk))))
                               (and (< (ngit-patch-mode--new hunk) start)
                                    (>= (+ (ngit-patch-mode--new hunk)
                                           (ngit-patch-mode--new-count hunk))
                                        start))))))
            (let ((merged (ngit-patch-mode--merge hunk (aref hunks (1+ i)))))
              (if merged
                  (setq hunk merged i (1+ i))
                ;; As git: emit what was merged, then carry on after the
                ;; first of these hunks, and let apply judge the patch.
                (setq merging nil i start-index))))
          (push (ngit-patch-mode--render hunk delta nil) out)
          (setq delta (+ delta (ngit-patch-mode--delta hunk)))))
      (setq i (1+ i)))
    (apply #'concat (nreverse out))))

;;;; Running the diff and apply

(defun ngit-patch-mode--diff (revision paths color)
  "Return the diff text of the current mode for REVISION and PATHS."
  (require 'ngit-diff-plumbing)
  (let* ((repo ngit-patch-mode--repo)
         (command (ngit-patch-mode--diff-args ngit-patch-mode--mode))
         (algorithm (or (ngit-config-get repo "interactive.diffalgorithm")
                        (ngit-config-get repo "diff.algorithm")))
         (args (append (cdr command)
                       (list "-p" (if color "--color=always" "--no-color"))
                       (and algorithm
                            (list (concat "--diff-algorithm=" algorithm)))
                       (and revision (list revision))
                       (list "--")
                       paths)))
    (let ((text (ngit--collect-output
                 (lambda ()
                   (let ((ngit-cli--option-dispatch-command (car command)))
                     (ngit-cmd-diff-plumbing repo args)))
                 (lambda (parts) (apply #'concat parts)))))
      ;; ngit's plumbing diffs do not read this setting yet.
      (if (ngit-config-bool repo "diff.suppressblankempty" nil)
          (mapconcat (lambda (line) (if (equal line " ") "" line))
                     (split-string text "\n") "\n")
        text))))

(defun ngit-patch-mode--filter (text filter)
  "Return TEXT passed through the shell command FILTER."
  (require 'ngit-editor)
  (require 'ngit-write)
  (let* ((gitdir (ngit-repo-gitdir ngit-patch-mode--repo))
         (in (expand-file-name "addp-filter.in" gitdir))
         (out (expand-file-name "addp-filter.out" gitdir)))
    (ngit-write-file in text)
    (unwind-protect
        (let ((result (ngit-editor-process
                       ngit-patch-mode--repo
                       (list "/bin/sh" "-c"
                             (concat "(" filter "\n) <\"$1\" >\"$2\"")
                             "sh" in out))))
          (unless (= (car result) 0)
            (ngit--die "error: failed to run '%s'" filter))
          (or (ngit--read-file out) ""))
      (ngit-unlock in)
      (ngit-unlock out))))

(defun ngit-patch-mode--ui-color-p ()
  "Non-nil when color.ui colors this command.
Only `add' and `commit' read it; the diff colors follow it alone."
  (and (eq (car ngit-patch-mode--mode) 'add)
       (equal (ngit-config-get ngit-patch-mode--repo "color.ui") "always")))

(defun ngit-patch-mode--configured-colors (repo)
  "The colors of prompts and messages in REPO, or nil."
  (let ((value (ngit-config-get repo "color.interactive")))
    (and (if value (equal value "always") (ngit-patch-mode--ui-color-p))
         (list :prompt "\e[1;34m" :header "\e[1m"
               :help "\e[1;31m" :error "\e[1;31m"))))

(defun ngit-patch-mode--files (revision paths)
  (let* ((repo ngit-patch-mode--repo)
         (plain (ngit-patch-mode--lines-of
                 (ngit-patch-mode--diff revision paths nil)))
         colored)
    (when (and plain (ngit-patch-mode--ui-color-p)
               (not (member (ngit-config-get repo "color.interactive")
                            '("never" "false"))))
      (let ((text (ngit-patch-mode--diff revision paths t))
            (filter (ngit-config-get repo "interactive.difffilter")))
        (when filter
          (setq text (ngit-patch-mode--filter text filter)))
        (setq colored (ngit-patch-mode--lines-of text))
        (unless (= (length colored) (length plain))
          (ngit--die-with
           1 (concat "error: mismatched output from interactive.diffFilter\n"
                     (if (equal (or (ngit-config-get repo "color.advice")
                                    (ngit-config-get repo "color.ui"))
                                "always")
                         (concat "\e[33mhint: Your filter must maintain a one-to-one correspondence\e[m\n"
                                 "\e[33mhint: between its input and output lines.\e[m")
                       (concat "hint: Your filter must maintain a one-to-one correspondence\n"
                               "hint: between its input and output lines.")))))))
    (setq ngit-patch-mode--unmerged
          (seq-some (lambda (line)
                      (or (string-prefix-p "* Unmerged path " line)
                          (string-prefix-p "diff --cc " line)))
                    plain))
    (ngit-patch-mode--parse plain (copy-sequence colored))))

(defun ngit-patch-mode--apply (patch args)
  "Apply PATCH with `apply' ARGS; return non-nil on success."
  (require 'ngit-patch)
  (ngit--flush)
  (let ((ngit--invocation-directory nil))
    (eql 0 (condition-case err
               (ngit-cmd-apply ngit-patch-mode--repo (copy-sequence args) patch)
             (ngit-fatal
              (ngit--flush)
              (unless (equal (cadr err) "")
                (ngit-native-write-stderr (concat (cadr err) "\n")))
              (or (nth 2 err) 128))))))

(defun ngit-patch-mode--apply-checkout (patch reverse)
  "Apply PATCH to the index and the work tree, or ask what to do."
  (let* ((args (and reverse '("-R")))
         (index (ngit-patch-mode--apply patch (append '("--cached" "--check") args)))
         (tree (ngit-patch-mode--apply patch (cons "--check" args))))
    (cond ((not index)
           (ngit-patch-mode--error "The selected hunks do not apply to the index!")
           (if (not (eq t (ngit-patch-mode--yes-no "Apply them to the worktree anyway? ")))
               (ngit-patch-mode--error "Nothing was applied.\n")
             (unless (ngit-patch-mode--apply patch args)
               (ngit--flush))))
          ((and tree (ngit-patch-mode--apply patch args))
           (ngit-patch-mode--apply patch (cons "--cached" args))))))

(defun ngit-patch-mode--refresh (&optional quiet)
  "Refresh the index, naming the unmerged paths unless QUIET."
  (require 'ngit-update-index)
  ;; git leaves the refresh out, silently, when the index is locked.
  (unless (file-exists-p (concat (ngit-index-file ngit-patch-mode--repo) ".lock"))
    (let ((refresh (lambda ()
                     (ngit-update-index-command ngit-patch-mode--repo
                                                (list "-q" "--refresh")))))
      (if quiet
          (ngit--collect-output refresh (lambda (_parts) ""))
        (funcall refresh)))))

;;;; Editing a hunk

(defun ngit-patch-mode--edit-once (hunk)
  "Edit HUNK in the editor.
Return the new hunk, nil when every line was removed, or `failed'."
  (require 'ngit-editor)
  (require 'ngit-write)
  (let* ((repo ngit-patch-mode--repo)
         (mode ngit-patch-mode--mode)
         (comment (ngit-editor-comment repo))
         (reverse (ngit-patch-mode--reverse mode))
         (file (expand-file-name "addp-hunk-edit.diff" (ngit-repo-gitdir repo)))
         (commented (lambda (text)
                      (mapconcat (lambda (line)
                                   (if (equal line "\n") (concat comment "\n")
                                     (concat comment " " line)))
                                 (ngit-patch-mode--lines-of text) ""))))
    (ngit-write-file
     file
     (concat
      (funcall commented "Manual hunk edit mode -- see bottom for a quick guide.\n")
      (ngit-patch-mode--render hunk 0 nil)
      (funcall
       commented
       (format (concat "---\n"
                       "To remove '%c' lines, make them ' ' lines (context).\n"
                       "To remove '%c' lines, delete them.\n"
                       "Lines starting with %s will be removed.\n"
                       "If the patch applies cleanly, the edited hunk will immediately be marked for %s.\n"
                       "If it does not apply cleanly, you will be given an opportunity to\n"
                       "edit again.  If all lines of the hunk are removed, then the edit is\n"
                       "aborted and the hunk is left unchanged.\n")
               (if reverse ?+ ?-) (if reverse ?- ?+) comment
               (ngit-patch-mode--ing mode)))))
    (ngit--flush)
    (let ((text (and (= (ngit-editor-run repo file) 0)
                     (or (ngit--read-file file) ""))))
      (ngit-unlock file)
    (unless text
      (ngit-native-write-stderr
       "error: could not edit '.git/addp-hunk-edit.diff': Success\n"))
    (if (not text)
        'failed
      (let ((lines (seq-remove
                    (lambda (line) (string-prefix-p comment line))
                    (ngit-patch-mode--lines-of text))))
        (when lines
          (let ((header nil))
            (when (string-prefix-p "@" (car lines))
              (setq header (condition-case nil
                               (ngit-patch-mode--parse-header (car lines))
                             (ngit-fatal nil))
                    lines (cdr lines))
              (unless header (ngit-patch-mode--error "could not parse hunk header")))
            (let ((count (ngit-patch-mode--counts lines)))
              (vector (if header (nth 0 header) (ngit-patch-mode--old hunk))
                      (car count)
                      (if header (nth 2 header) (ngit-patch-mode--new hunk))
                      (cdr count)
                      (if header (nth 4 header) (ngit-patch-mode--extra hunk))
                      lines
                      (and (ngit-patch-mode--colors-of hunk)
                           (mapcar (lambda (line)
                                     (let ((color (pcase (aref line 0)
                                                    (?- "\e[31m") (?+ "\e[32m"))))
                                       (if color
                                           (concat color (string-trim-right line "\n")
                                                   "\e[m\n")
                                         line)))
                                   lines))
                      nil
                      (+ (ngit-patch-mode--delta hunk)
                         (- (ngit-patch-mode--old-count hunk)
                            (ngit-patch-mode--new-count hunk)
                            (car count))
                         (cdr count))
                      (ngit-patch-mode--color-header hunk)
                      nil)))))))))

(defun ngit-patch-mode--edit (file index)
  "Edit hunk INDEX of FILE until it applies or the user gives up.
Return non-nil when the hunk was replaced."
  (let ((backup (aref (aref file 6) index))
        done result)
    (while (not done)
      (let ((edited (ngit-patch-mode--edit-once backup)))
        (cond
         ((not edited) (setq done t))
         (t
          (unless (eq edited 'failed)
            (puthash edited (ngit-patch-mode--splittable backup)
                     ngit-patch-mode--edited)
            (aset (aref file 6) index edited)
            (let ((patch (ngit-patch-mode--reassemble file t))
                  (args (ngit-patch-mode--check-args ngit-patch-mode--mode)))
              (when patch
                (if (ngit-patch-mode--apply patch (cons "--check" args))
                    (setq done t result t)
                  (ngit--flush)
                  (ngit-native-write-stderr
                   "error: 'git apply --cached' failed\n")))))
          (unless done
            (aset (aref file 6) index backup)
            (unless (eq t (ngit-patch-mode--yes-no
                           "Your edited hunk does not apply. Edit again (saying \"no\" discards!) [y/n]? "))
              (setq done t)))))))
    result))

;;;; The loop over one file

(defun ngit-patch-mode--help (permitted)
  (let ((verb (ngit-patch-mode--verb ngit-patch-mode--mode))
        (target (ngit-patch-mode--target ngit-patch-mode--mode)))
    ;; git colours this block with its last newline inside.
    (ngit--emit
     (ngit-patch-mode--colored
      :help
     (concat (mapconcat
      #'identity
      (list (format "y - %s this hunk%s" verb target)
            (format "n - do not %s this hunk%s" verb target)
            (format "q - quit; do not %s this hunk or any of the remaining ones" verb)
            (format "a - %s this hunk and all later hunks in the file" verb)
            (format "d - do not %s this hunk or any of the later hunks in the file" verb))
      "\n") "\n")))
    (dolist (line '("j - leave this hunk undecided, see next undecided hunk"
                    "J - leave this hunk undecided, see next hunk"
                    "k - leave this hunk undecided, see previous undecided hunk"
                    "K - leave this hunk undecided, see previous hunk"
                    "g - select a hunk to go to"
                    "/ - search for a hunk matching the given regex"
                    "s - split the current hunk into smaller hunks"
                    "e - manually edit the current hunk"
                    "p - print the current hunk, 'P' to use the pager"
                    "? - print help"))
      (when (or (= (aref line 0) ??)
                (string-search (string ?, (aref line 0)) permitted))
        (ngit-patch-mode--say :help "%s" line)))))

(defun ngit-patch-mode--summary (hunk)
  (let* ((head (format " -%d,%d +%d,%d " (ngit-patch-mode--old hunk)
                       (ngit-patch-mode--old-count hunk)
                       (ngit-patch-mode--new hunk)
                       (ngit-patch-mode--new-count hunk)))
         (head (if (< (length head) 20)
                   (concat head (make-string (- 20 (length head)) ?\s))
                 head))
         (line (seq-find (lambda (l) (/= (aref l 0) ?\s))
                         (ngit-patch-mode--lines hunk)))
         (text (concat head line)))
    (when (> (length text) 80) (setq text (substring text 0 80)))
    (if (string-suffix-p "\n" text) text (concat text "\n"))))

(defun ngit-patch-mode--goto (hunks index argument first)
  "Run the g command; return the new hunk index."
  (let ((n (length hunks))
        (start (max first (- index 10)))
        (answer argument)
        (eof nil))
    (while (and (equal answer "") (not eof))
      (let ((end (min n (+ start 20))))
        (while (< start end)
          (let ((hunk (aref hunks start)))
            (ngit--emit (pcase (ngit-patch-mode--use hunk)
                          ('yes "+") ('no "-") (_ " "))
                        (format "%2d: " (1+ start))
                        (ngit-patch-mode--summary hunk)))
          (setq start (1+ start))))
      (ngit--emit (if (< start n) "go to which hunk (<ret> to see more)? "
                    "go to which hunk? "))
      (let ((line (ngit-patch-mode--read-line t)))
        (if line (setq answer line) (setq eof t))))
    (setq answer (string-trim answer))
    (cond ((not (string-match-p "\\`[+-]?[0-9]+\\'" answer))
           (ngit-patch-mode--error "Invalid number: '%s'" answer)
           index)
          ((let ((number (string-to-number answer)))
             (and (> number 0) (<= number n)))
           (1- (string-to-number answer)))
          (t (ngit-patch-mode--error (if (= n 1) "Sorry, only %d hunk available."
                                       "Sorry, only %d hunks available.")
                                     n)
             index))))

(defun ngit-patch-mode--regexp-error (pattern)
  "The text regcomp(3) gives for the bad extended regexp PATTERN."
  (cond
   ((string-match-p "\\`[?+*]" pattern) "Invalid preceding regular expression")
   ;; glibc has another text for a bracket that nothing follows.
   ((string-suffix-p "[" pattern) "Invalid regular expression")
   ((string-match-p "\\[" pattern) "Unmatched [, [^, [:, [., or [=")
   ((string-match-p "\\\\\\'" pattern) "Trailing backslash")
   ((string-match-p "(" pattern) "Unmatched ( or \\(")
   (t "Invalid regular expression")))

(defun ngit-patch-mode--search (hunks index argument subject)
  "Run the / command; return the new hunk index, or `eof'."
  (let ((pattern argument) regexp)
    ;; git asks once more; a second empty line gives the command up.
    (when (equal pattern "")
      (ngit--emit "search for regex? ")
      (setq pattern (ngit-patch-mode--read-line t)))
    (cond
     ((not pattern) 'eof)
     ((equal pattern "") index)
     (t
      (require 'ngit-grep)
      (condition-case nil
          (progn (setq regexp (ngit-grep--regexp pattern 'extended))
                 (string-match-p regexp ""))
        (error (setq regexp nil)))
      ;; regcomp(3) rejects a repetition that has nothing before it.
      (when (string-match-p "\\`[?+*]" pattern) (setq regexp nil))
      (if (not regexp)
          (progn (ngit-patch-mode--error "Malformed search regexp %s: %s" pattern
                                         (ngit-patch-mode--regexp-error pattern))
                 index)
        (let ((i index) (n (length hunks)) found)
          (while (not found)
            ;; git appends each rendered hunk to the buffer that still
            ;; holds the prompt's keys, and searches all of it.
            (setq subject (concat subject (ngit-patch-mode--render (aref hunks i) 0 nil)))
            (if (let ((case-fold-search nil))
                  (string-match-p regexp subject))
                (setq found i)
              (setq i (% (1+ i) n))
              (when (= i index)
                (ngit-patch-mode--error "No hunk matches the given pattern")
                (setq found index))))
          found))))))

(defun ngit-patch-mode--prompt (file index count)
  (let* ((verb (ngit-patch-mode--verb ngit-patch-mode--mode))
         (word (concat (upcase (substring verb 0 1)) (substring verb 1)))
         (target (ngit-patch-mode--target ngit-patch-mode--mode))
         (what (cond ((aref file 4) "deletion")
                     ((aref file 3) "addition")
                     ((and (aref file 2) (= index 0)) "mode change")
                     (t "this hunk"))))
    (concat (format "(%d/%d) " (1+ index) (max count 1))
            word " " what target " [y,n,q,a,d")))

(defun ngit-patch-mode--file (file)
  "Ask about the hunks of FILE and apply the chosen ones; non-nil to quit."
  (let* ((hunks (aref file 6))
         (head (and (= (length hunks) 0) (vector 0 0 0 0 "" nil nil nil 0 nil nil)))
         (index 0)
         (rendered -1)
         (quit nil)
         (done nil)
         ;; git never takes back a permission within one file, so a key
         ;; works once any prompt has offered it.
         (allowed ""))
    (ngit--emit (ngit-patch-mode--file-header file nil (and (car (aref file 7)) t)))
    (while (not done)
      (let ((n (length hunks)))
        (when (>= index n) (setq index 0))
        (let* ((hunk (if (> n 0) (aref hunks index) head))
               (previous (let ((i (1- index)) found)
                           (while (and (>= i 0) (not found))
                             (unless (ngit-patch-mode--use (aref hunks i))
                               (setq found i))
                             (setq i (1- i)))
                           found))
               (next (let ((i (1+ index)) found)
                       (while (and (< i n) (not found))
                         (unless (ngit-patch-mode--use (aref hunks i))
                           (setq found i))
                         (setq i (1+ i)))
                       found))
               (permitted ""))
          (if (and (not previous) (not next) (ngit-patch-mode--use hunk))
              (setq done t)
            (when (> n 0)
              (unless (eql rendered index)
                (ngit--emit (ngit-patch-mode--render
                             hunk 0 (and (ngit-patch-mode--colors-of hunk) t)))
                (setq rendered index))
              (setq permitted
                    (concat (if previous ",k" "")
                            (if (> index 0) ",K" "")
                            (if next ",j" "")
                            (if (< (1+ index) n) ",J" "")
                            (if (> n 1) ",g,/" "")
                            (if (> (ngit-patch-mode--splittable hunk) 1) ",s" "")
                            (if (and (>= (1+ index) (1+ (if (aref file 2) 1 0)))
                                     (not (aref file 4)))
                                ",e" "")
                            ",p"))
              (setq allowed (concat allowed permitted)))
            (ngit--emit (ngit-patch-mode--colored
                         :prompt (concat (ngit-patch-mode--prompt file index n)
                                         permitted ",?]? ")))
            (let* ((line (ngit-patch-mode--answer))
                   (char (and line (> (length line) 0) (aref line 0)))
                   (key (and char (downcase char)))
                   (soft nil))
              (cond
               ((not line) (setq done t))
               ((equal line ""))
               ((and (> (length line) 1) (not (memq char '(?g ?/))))
                (ngit-patch-mode--error "Only one letter is expected, got '%s'" line))
               ((= key ?y) (aset hunk 7 'yes) (setq soft t))
               ((= key ?n) (aset hunk 7 'no) (setq soft t))
               ((memq key '(?a ?d ?q))
                (let ((use (if (= key ?a) 'yes 'no)))
                  (while (< index n)
                    (unless (ngit-patch-mode--use (aref hunks index))
                      (aset (aref hunks index) 7 use))
                    (setq index (1+ index)))
                  (when (= n 0) (aset hunk 7 use)))
                (when (= key ?q) (setq quit t done t)))
               ((= char ?K)
                (if (string-search ",K" allowed) (setq index (max 0 (1- index)))
                  (ngit-patch-mode--error "No previous hunk")))
               ((= char ?J)
                (if (string-search ",J" allowed) (setq index (1+ index))
                  (ngit-patch-mode--error "No next hunk")))
               ((= char ?k)
                (if (string-search ",k" allowed) (setq index (or previous 0))
                  (ngit-patch-mode--error "No previous hunk")))
               ((= char ?j)
                (if (string-search ",j" allowed) (setq index (or next 0))
                  (ngit-patch-mode--error "No next hunk")))
               ((= char ?g)
                (if (< n 2) (ngit-patch-mode--error "No other hunks to goto")
                  (setq index (ngit-patch-mode--goto
                               hunks index (string-trim (substring line 1))
                               (if (aref file 2) 1 0)))))
               ((= char ?/)
                (if (< n 2) (ngit-patch-mode--error "No other hunks to search")
                  (let ((found (ngit-patch-mode--search
                                hunks index (substring line 1) permitted)))
                    (if (eq found 'eof) (setq done t) (setq index found)))))
               ((= char ?s)
                (if (not (string-search ",s" allowed))
                    (ngit-patch-mode--error "Sorry, cannot split this hunk")
                  (let* ((splittable (ngit-patch-mode--splittable hunk))
                         (pieces (if (> splittable 1)
                                     (ngit-patch-mode--split hunk)
                                   (list hunk))))
                    (setq hunks (vconcat (seq-subseq hunks 0 index) pieces
                                         (seq-subseq hunks (1+ index)))
                          rendered -1)
                    (aset file 6 hunks)
                    (ngit-patch-mode--say :header "Split into %d hunks."
                                          (if (> splittable 1) (length pieces)
                                            splittable)))))
               ((= char ?e)
                (cond ((not (string-search ",e" allowed))
                       (ngit-patch-mode--error "Sorry, cannot edit this hunk"))
                      ((ngit-patch-mode--edit file index)
                       (aset (aref hunks index) 7 'yes)
                       (setq soft t))))
               ((memq key '(?p)) (setq rendered -1))
               ((= char ??) (ngit-patch-mode--help permitted))
               (t (ngit-patch-mode--error "Unknown command '%s' (use '?' for help)" line)))
              (when soft
                ;; The hunks after a choice: the next undecided one.
                (let ((i (1+ index)) found)
                  (while (and (< i n) (not found))
                    (unless (ngit-patch-mode--use (aref hunks i)) (setq found i))
                    (setq i (1+ i)))
                  (setq index (or found n)))))))))
    (when (if (> (length hunks) 0)
              (seq-some (lambda (h) (eq (ngit-patch-mode--use h) 'yes)) hunks)
            (eq (ngit-patch-mode--use head) 'yes))
      (let ((patch (ngit-patch-mode--reassemble file nil))
            (mode ngit-patch-mode--mode))
        (cond
         ((not patch))
         ((memq (car mode) '(checkout-head checkout-other))
          (ngit-patch-mode--apply-checkout patch (ngit-patch-mode--reverse mode)))
         ((not (ngit-patch-mode--apply patch (ngit-patch-mode--apply-args mode)))
          (ngit--flush)
          (ngit-native-write-stderr "error: 'git apply' failed\n")))
        (ngit-patch-mode--refresh)))
    (ngit--emit "\n")
    quit))

;;;###autoload
(defun ngit-patch-mode--of (kind revision)
  "The mode of KIND (reset, checkout or worktree) for REVISION."
  (let ((head (equal revision "HEAD")))
    (cond ((eq kind 'reset) (if (or head (not revision)) 'reset-head 'reset-other))
          ((not revision) 'checkout-index)
          ((eq kind 'checkout) (if head 'checkout-head 'checkout-other))
          (t (if head 'worktree-head 'worktree-other)))))

(declare-function ngit--commit-check-unmerged "ngit-commit" (repo entries))
(declare-function ngit-cmd-commit "ngit-commit" (repo args))
(defvar ngit-commit--patched)

;;;###autoload
(defun ngit-patch-mode-interruptible (function)
  "Call FUNCTION so that a signal unwinds it, then die of that signal."
  (if ngit-native-interrupt-fd
      (funcall function)
    (condition-case err
        (ngit-native-call-with-interrupts
         (lambda ()
           (prog1 (funcall function) (ngit-native-check-interrupt))))
      (ngit-native-interrupt
       (ignore-errors (ngit--flush))
       (syscall-direct 62 (emacs-pid) (cadr err) 0 0 0 0)
       (ngit--die-with (+ 128 (cadr err)) "")))))

;;;###autoload
(defun ngit-patch-mode-commit (repo args paths dry-run &optional selector)
  "Run `commit -p' with ARGS: select hunks of PATHS, then commit them.
The selection goes into a copy of the index held in the index lock, which
replaces the index only when the commit succeeds.
SELECTOR, if given, is called with REPO and PATHS instead of patch mode."
  (ngit-patch-mode-interruptible
   (lambda () (ngit-patch-mode--commit repo args paths dry-run selector))))

(defun ngit-patch-mode--commit (repo args paths dry-run selector)
  (require 'ngit-write)
  (let* ((index (ngit-index-file repo))
         (lock (concat index ".lock"))
         (saved (getenv "GIT_INDEX_FILE"))
         (status nil)
         (held nil)
         selection)
    ;; git gives up on an unmerged index before asking about any hunk.
    (ngit--commit-check-unmerged repo (ngit-index-entries repo))
    (aset repo 6 nil)
    (unwind-protect
        (progn
          (ngit-lock index)
          (setq held t)
          (if (file-exists-p index)
              (progn (ngit-write-file lock (ngit--read-file index))
                     (setq selection lock))
            ;; With no index yet the lock only guards: the selection goes
            ;; into a file of its own.
            (setq selection (format "%s.patch.%d" index (emacs-pid))))
          (setenv "GIT_INDEX_FILE" selection)
          (aset repo 6 nil)
          (condition-case err
              (if selector
                  (funcall selector repo paths)
                (ngit-patch-mode-run repo 'add nil paths))
            ;; git commit turns a failed selection into its own death.
            (ngit-fatal
             (unless (eql (nth 2 err) 1)
               (signal (car err) (cdr err)))
             (ngit--flush)
             (ngit-native-write-stderr (concat (nth 1 err) "\n"))
             (ngit--die "fatal: interactive add failed")))
          (aset repo 6 nil)
          (ngit-native-check-interrupt)
          (setq status (let ((ngit-commit--patched t))
                         (ngit-cmd-commit repo args)))
          (when (and (eql status 0) (not dry-run) (file-exists-p selection))
            (ngit-rename-file selection index t)
            (when (equal selection lock) (setq held nil))))
      (setenv "GIT_INDEX_FILE" saved)
      (aset repo 6 nil)
      (when (and selection (not (equal selection lock)))
        (ngit-unlock selection))
      (when held (ngit-unlock lock)))
    status))

;;;###autoload
(defun ngit-patch-mode-stash (repo head base paths)
  "Select changes of PATHS to stash, against HEAD and its tree BASE.
The choice is made in a temporary index holding HEAD.  Return the tree
of that index and its changes from BASE, or nil when nothing was chosen."
  (require 'ngit-write)
  (require 'ngit-read-tree)
  (let ((index (format "%s.stash.%d" (ngit-index-file repo) (emacs-pid)))
        (saved (getenv "GIT_INDEX_FILE")))
    (unwind-protect
        (progn
          (setenv "GIT_INDEX_FILE" index)
          (aset repo 6 nil)
          (ngit-cmd-read-tree repo (list head))
          (aset repo 6 nil)
          (ngit-patch-mode-run repo 'stash head paths)
          (aset repo 6 nil)
          (let ((changes (ngit-diff-tree-index repo base)))
            (and changes
                 (cons (ngit-ct-update repo (ngit-ct-new)
                                       (aref (ngit-read-index repo) 0))
                       changes))))
      (setenv "GIT_INDEX_FILE" saved)
      (aset repo 6 nil)
      (when (file-exists-p index) (delete-file index)))))

;;;###autoload
(defun ngit-patch-mode-select (repo kind revision paths)
  "Run patch mode of KIND (reset, checkout or worktree) on REVISION."
  (let ((mode (ngit-patch-mode--of kind revision)))
    (ngit-patch-mode-run
     repo mode
     ;; An unborn HEAD stands for the empty tree.
     (if (and (equal revision "HEAD") (not (ngit-resolve-ref repo "HEAD")))
         ngit-hash-empty-tree
       revision)
     paths)))

(defun ngit-patch-mode-run (repo mode revision paths)
  "Select hunks of REPO interactively in MODE for REVISION and PATHS."
  (ngit-patch-mode-interruptible
   (lambda () (ngit-patch-mode--select-hunks repo mode revision paths))))

(defun ngit-patch-mode--select-hunks (repo mode revision paths)
  (let* ((ngit-patch-mode--repo repo)
         (ngit-patch-mode--mode (assq mode ngit-patch-mode--modes))
         (ngit-patch-mode--input (or (car ngit-patch-mode--shared) ""))
         (ngit-patch-mode--edited (make-hash-table :test 'eq))
         (ngit-patch-mode--eof (cdr ngit-patch-mode--shared))
         (ngit-patch-mode--single-key
          (ngit-config-bool repo "interactive.singlekey" nil))
         (ngit-patch-mode--colors (ngit-patch-mode--configured-colors repo)))
    ;; `reset -p' starts without naming the unmerged paths.
    (ngit-patch-mode--refresh
     (memq (car ngit-patch-mode--mode) '(reset-head reset-other)))
    (let ((files (ngit-patch-mode--files revision paths))
          (binary 0)
          (quit nil))
      (dolist (file files)
        (cond
         (quit)
         ((and (= (length (aref file 6)) 0) (aref file 5))
          (setq binary (1+ binary)))
         ((and (= (length (aref file 6)) 0)
               (not (aref file 3)) (not (aref file 4))))
         (t (setq quit (ngit-patch-mode--file file)))))
      (cond ((null files)
             ;; Unmerged paths are changes without hunks to git.
             (unless ngit-patch-mode--unmerged
               (ngit-patch-mode--error "No changes.")))
            ((= binary (length files))
             (ngit-patch-mode--error "Only binary files changed."))))
    (when ngit-patch-mode--shared
      (setcar ngit-patch-mode--shared ngit-patch-mode--input)
      (setcdr ngit-patch-mode--shared ngit-patch-mode--eof))
    0))

(provide 'ngit-patch-mode)
;;; ngit-patch-mode.el ends here
