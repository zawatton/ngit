;;; ngit-blame.el --- line provenance -*- lexical-binding: t; -*-

;;; Commentary:
;; Pass unchanged lines to parents, following whole-file renames by default.
;; Origins cache trees, blobs and diff records across merge paths.

;;; Code:

(require 'ngit-log)
(require 'ngit-lines)
(require 'ngit-paths)
(require 'ngit-blame-diff)

(defvar ngit-blame--origins nil)
(defvar ngit-blame--entries nil
  "Table TREE + rest of the path -> (ENTRY) already looked up.")
(defvar ngit-blame--blobs nil)
(defvar ngit-blame--recent nil
  "Alist BIN -> DATA of the latest blobs read, newest first.")
(defconst ngit-blame--recent-max 6)
(defvar ngit-blame--diff-state nil)
(defvar ngit-blame--root nil
  "Non-nil under --root: root commits are not marked as boundaries.")
(defvar ngit-blame--report nil
  "Function called by --incremental with an origin and its settled ranges.")
(defvar ngit-blame--first-parent nil)
(defvar ngit-blame--range-boundaries nil)
(defvar ngit-blame--range-since nil)
(defvar ngit-blame--color-mode nil)
(defvar ngit-blame--config-color-mode nil)
(defvar ngit-blame--annotate-command nil)
(defvar ngit-blame--reverse-target nil)

(defvar ngit-diff--textconv)
(defvar ngit--attr-skip-index)
(declare-function ngit-diff--conversion "ngit-diff" (repo path mode))
(declare-function ngit-diff-helper-convert "ngit-diff-helper"
                  (repo conversion path mode data bin &optional worktree))

(defun ngit-blame--lines (data)
  "Split DATA into records, retaining newlines."
  (ngit-xdiff--split data))

(defvar ngit-blame--convert nil
  "Whether diff.<driver>.textconv and ngit's own conversions apply.")

(defun ngit-blame--conversion (repo path)
  (when ngit-blame--convert
    (require 'ngit-diff)
    (let ((ngit-diff--textconv t)) (ngit-diff--conversion repo path #o100644))))

(defun ngit-blame--blob (repo bin path)
  "Return the bytes of blob BIN read as PATH.
`ngit-blame--blobs' pins what cannot be read again cheaply or at all: the
uncommitted file and converted text.  Other blobs stay for a short while
and are marked `plain', so that reading one again as another path does not
convert what was compared unconverted."
  (let ((known (gethash bin ngit-blame--blobs)))
    (or
     (and (stringp known) known)
     (cdr (assoc bin ngit-blame--recent))
     (let* ((data (cdr (ngit-read-object repo bin)))
             (conversion (and (not known) (ngit-blame--conversion repo path)))
             (data (if conversion
                       (ngit-diff-helper-convert repo conversion path #o100644 data bin)
                     data))
             (blob data))
        (if conversion
            (puthash bin blob ngit-blame--blobs)
          (puthash bin 'plain ngit-blame--blobs)
          (push (cons bin blob) ngit-blame--recent)
          (let ((last (nthcdr (1- ngit-blame--recent-max) ngit-blame--recent)))
            (when last (setcdr last nil))))
        blob))))

(defun ngit-blame--entry (repo tree path)
  "As `ngit--literal-entry', but read each directory on PATH once per run.
Most commits leave the directory of the file alone."
  (let ((slash (string-search "/" path)))
    (if (not slash)
        (ngit--tree-entry repo tree path)
      (let ((dir (ngit--tree-entry repo tree (substring path 0 slash))))
        (when (and dir (= (car dir) ngit-mode-tree))
          (let* ((rest (substring path (1+ slash))) (key (concat (cdr dir) rest))
                 (known (gethash key ngit-blame--entries)))
            (unless known
              (setq known (list (ngit-blame--entry repo (cdr dir) rest)))
              (puthash key known ngit-blame--entries))
            (car known)))))))

(defun ngit-blame--origin (repo c path &optional mode bin)
  "An origin is [COMMIT PATH BIN RECORDS PREVIOUS BOUNDARY MODE].
MODE and BIN are those of PATH in C when they are known."
  (let ((key (concat (ngit--c-hex c) ":" path)))
    (or (gethash key ngit-blame--origins)
        (progn
          (ngit-parse-commit-object repo c)
          (let ((entry (or (and bin (cons mode bin))
                           (ngit-blame--entry repo (ngit--tree-bin c) path))))
            (when (and entry (not (= (car entry) ngit-mode-tree)))
              (puthash key (vector c path (cdr entry) nil nil
                               (and (not ngit-blame--root) (null (ngit--c-orig-parents c)))
                               (car entry))
                       ngit-blame--origins)))))))

(defun ngit-blame--same-path (repo origin parent)
  "Return PARENT's file at the path of ORIGIN, or nil.
As in Git, a file does not come from a symbolic link or the reverse."
  (let ((found (ngit-blame--origin repo parent (aref origin 1))))
    (and found
         (= (logand (aref found 6) #o170000) (logand (aref origin 6) #o170000))
         found)))

(defun ngit-blame--parent (repo origin parent)
  "Return the file of PARENT that was renamed to ORIGIN, or nil."
  (let* ((raw (if (string= (ngit--c-hex (aref origin 0)) ngit-hash-null)
                  ;; The work-tree image is compared through the index.
                  (ngit-diff-tree-index repo (ngit--tree-bin parent))
                (ngit-diff-trees repo (ngit--tree-bin parent)
                                 (ngit--tree-bin (aref origin 0)))))
         ;; blame.c sets single_follow: only this destination participates
         ;; in rename detection, even in a repository-wide import.
         (changes (ngit-diffcore-rename
                   repo (seq-filter (lambda (ch)
                                      (or (= (aref ch 1) ?D)
                                          (and (= (aref ch 1) ?A)
                                               (string= (aref ch 0) (aref origin 1))))) raw)))
         (found nil))
    (dolist (ch changes)
      (when (and (= (aref ch 1) ?R) (string= (aref ch 0) (aref origin 1)))
        (setq found (ngit-blame--origin repo parent (aref ch 8) (aref ch 2) (aref ch 3)))))
    found))

(defun ngit-blame--script (repo old new)
  "Return the edit script from origin OLD to origin NEW."
  (let ((a (ngit-blame--blob repo (aref old 2) (aref old 1)))
        (b (ngit-blame--blob repo (aref new 2) (aref new 1))))
    (ngit-blame-diff ngit-blame--diff-state (aref old 2) a (aref new 2) b)))

(defun ngit-blame--assign (repo start selected owners)
  "Assign SELECTED (FINAL . SOURCE) lines starting at origin START."
  (let ((pending (make-hash-table :test 'equal)) (queue nil))
    (puthash (concat (ngit--c-hex (aref start 0)) ":" (aref start 1))
             (ngit-blame-diff-ranges selected) pending)
    (push start queue)
    (while queue
      (let* ((origin (pop queue)) (c (aref origin 0))
             (key (concat (ngit--c-hex c) ":" (aref origin 1)))
             (lines (if ngit-blame--report
                        ;; --incremental shows Git's entries as they were split.
                        (sort (copy-sequence (gethash key pending))
                              (lambda (x y) (< (nth 1 x) (nth 1 y))))
                      (ngit-blame-diff-normalize (gethash key pending))))
             (parents nil) (whole nil))
        (puthash key nil pending)
        ;; A revision-range boundary is itself blamed but its parents are not.
        (when (and ngit-blame--range-boundaries
                   (gethash (ngit--c-hex c) ngit-blame--range-boundaries))
          (aset origin 5 t))
        (when (and ngit-blame--range-since
                   (< (ngit--c-date c) ngit-blame--range-since))
          (aset origin 5 t))
        ;; Git tests all same-path parents before looking for renames.
        (dolist (p (if (aref origin 5) nil
                     (if ngit-blame--first-parent
                         (and (ngit--c-orig-parents c)
                              (list (car (ngit--c-orig-parents c))))
                       (ngit--c-orig-parents c))))
          (let ((po (ngit-blame--same-path repo origin p)))
            (push (cons p po) parents)))
        (setq parents (nreverse parents))
        (dolist (pair parents)
          (let ((po (cdr pair)))
            (when (and po (equal (aref po 2) (aref origin 2)) (not whole)) (setq whole po))))
        ;; A same-blob parent settles the complete origin without examining
        ;; renames on other merge sides, as pass_blame() does.
        (when whole (setq parents (list (cons (aref whole 0) whole))))
        (dolist (pair parents)
          (unless (cdr pair) (setcdr pair (ngit-blame--parent repo origin (car pair)))))
        (dolist (pair parents)
          (let ((po (cdr pair)))
            (when (and po (not (aref origin 4))) (aset origin 4 po))
            (when (and po (equal (aref po 2) (aref origin 2)) (not whole)) (setq whole po))))
        (when whole (setq parents (list (cons (aref whole 0) whole))))
        (dolist (pair parents)
          (let ((po (cdr pair)))
            (when (and po lines)
              (let ((passed nil) (remain nil))
                (if whole
                    ;; The same blob keeps every source index: hand the
                    ;; ranges over unchanged.
                    (setq passed lines)
                  (let ((split (ngit-blame-diff-pass
                                lines (ngit-blame--script repo po origin))))
                    (setq passed (car split) remain (cdr split))))
                (setq lines remain)
                (when passed
                  (let* ((pk (concat (ngit--c-hex (aref po 0)) ":" (aref po 1)))
                         (old (gethash pk pending)))
                    (puthash pk (if old (append passed old) passed) pending)
                    (unless old
                      ;; Keep newest suspects first so merge contributions coalesce.
                      (let ((before nil) (tail queue) (date (ngit--c-date (aref po 0))))
                        (while (and tail (>= (ngit--c-date (aref (car tail) 0)) date))
                          (push (pop tail) before))
                        (setq queue (append (nreverse before) (cons po tail)))))))))))
        (when (and ngit-blame--report lines)
          (funcall ngit-blame--report origin lines))
        (dolist (range lines)
          (let ((i (car range)) (src (nth 1 range)) (n (nth 2 range)))
            (while (> n 0)
              (aset owners i (cons origin src))
              (setq i (1+ i) src (1+ src) n (1- n)))))))))


(defun ngit-blame--width (name)
  "utf8_strwidth: columns of NAME, or its bytes when it is no UTF-8."
  (let ((i 0) (n (length name)) (valid t))
    (while (and valid (< i n))
      (let* ((c (aref name i))
             (tail (cond ((< c 128) 0) ((< c #xc2) nil) ((< c #xe0) 1) ((< c #xf0) 2)
                         ((< c #xf5) 3))))
        (setq valid (and tail (< (+ i tail) n))
              i (1+ i))
        (dotimes (_ (if valid tail 0))
          (unless (= (logand (aref name i) #xc0) #x80) (setq valid nil))
          (setq i (1+ i)))))
    (cond
     ((not valid) n)
     ;; git_wcwidth gives control characters no column.
     ((string-match-p "[\000-\037\177]" name)
      (ngit--display-width (replace-regexp-in-string "[\000-\037\177]" "" name t t)))
     (t (ngit--display-width name)))))

(defun ngit-blame--ident (ident)
  (let* ((p (ngit--split-ident ident)) (s (car p)) (lt (string-search "<" s)))
    (list (if lt (string-trim-right (substring s 0 lt)) s)
          (if lt (substring s lt) "<>") (nth 1 p) (nth 2 p))))

(defun ngit-blame--porcelain-meta (origin)
  (let* ((c (aref origin 0)) (a (ngit-blame--ident (ngit--c-author c)))
         (co (ngit-blame--ident (ngit--c-committer c))))
    (dolist (pair (list (cons "author" a) (cons "committer" co)))
      (let ((prefix (car pair)) (p (cdr pair)))
        (ngit--emit prefix " " (car p) "\n" prefix "-mail " (nth 1 p) "\n"
                    prefix "-time " (number-to-string (nth 2 p)) "\n"
                    prefix "-tz " (nth 3 p) "\n")))
    (ngit--emit "summary "
                (let ((message (ngit--c-message c)))
                  (if (string-match "\\`\n*\\([^\n]*\\)" message) (match-string 1 message) ""))
                "\n")
    (when (aref origin 5) (ngit--emit "boundary\n"))))

(defun ngit-blame--range-pos (spec lines start)
  "Resolve a numeric or /regexp/ range endpoint, returning a one-based line."
  (cond ((string= spec "") nil)
        ((string-prefix-p "/" spec)
         (let* ((case-fold-search nil)
                (end (if (string-suffix-p "/" spec) (1- (length spec)) (length spec)))
                (re (ngit--grep-re (substring spec 1 end) 'basic)) (i start) (found nil))
           (while (and (< i (length lines)) (not found))
             (when (string-match-p re (aref lines i)) (setq found (1+ i)))
             (setq i (1+ i)))
           (or found
               (ngit--die "fatal: -L parameter '%s' starting at line %d: No match"
                          (substring spec 1 end) (1+ start)))))
        (t (string-to-number spec))))

(defun ngit-blame--ranges (specs lines &optional path)
  (let ((ranges nil) (anchor 0) (n (length lines)))
    (dolist (spec specs)
      (let* ((comma (if (string-prefix-p "/" spec)
                        (let ((close (string-search "/," spec))) (and close (1+ close)))
                      (string-search "," spec)))
             (left (if comma (substring spec 0 comma) spec))
             (right (and comma (substring spec (1+ comma))))
             (a (or (ngit-blame--range-pos left lines anchor) 1))
             (open (or (null right) (string= right "")))
             (b (cond (open n)
                      ((string-prefix-p "+" right) (+ a (string-to-number right) -1))
                      ((string-prefix-p "-" right) (prog1 a (setq a (+ a (string-to-number right) 1))))
                      (t (ngit-blame--range-pos
                          right lines (if (string-prefix-p "/" right) a (1- a)))))))
        (when (and (> a b) (not open)) (let ((tmp a)) (setq a b b tmp)))
        (when (< a 1) (ngit--die "fatal: -L invalid line number: %d" a))
        (when (and (< b 1) (not open)) (ngit--die "fatal: -L invalid line number: %d" b))
        (when (> a n)
          (ngit--die "fatal: file %s has only %d %s" (or path "") n
                     (if (= n 1) "line" "lines")))
        (push (cons (1- a) (min n b)) ranges) (setq anchor (min n b))))
    (or ranges (list (cons 0 n)))))

(declare-function ngit-cli-options--usage-error "ngit-cli-options" (command fmt &rest args))

(defun ngit--blame-usage ()
  (require 'ngit-cli-options)
  (ngit-cli-options--usage-error "blame" ""))

(defun ngit-blame--merge-heads (repo)
  "Return the commits of an unfinished merge."
  (let ((file (expand-file-name "MERGE_HEAD" (ngit-repo-gitdir repo))))
    (when (file-exists-p file)
      (mapcar (lambda (hex) (ngit-commit (ngit-peel repo hex 'commit)))
              (split-string (ngit--read-file file) "\n" t)))))

(defun ngit-blame--check-path (repo parents path)
  "Fail unless one of the commits PARENTS or the index has the file PATH."
  (unless (or (seq-some (lambda (c)
                          (ngit-parse-commit-object repo c)
                          (let ((entry (ngit-blame--entry repo (ngit--tree-bin c) path)))
                            (and entry (not (= (car entry) ngit-mode-tree)))))
                        parents)
              (let ((index (ngit-read-index repo)) (name (encode-coding-string path 'utf-8)))
                (or (ngit-index-lookup (aref index 0) name)
                    (seq-some (lambda (e) (string= (aref e 0) name)) (aref index 9)))))
    (ngit--die "fatal: no such path '%s' in HEAD" path)))

(defun ngit-blame--worktree-data (repo path)
  "Return the contents of PATH in the work tree as Git would store them."
  (let* ((file (expand-file-name path (ngit-repo-toplevel repo)))
         (type (file-attributes file)))
    (cond
     ((null type)
      (let ((dir (directory-file-name (file-name-directory file))))
        (while (not (file-attributes dir))
          (setq dir (directory-file-name (file-name-directory dir))))
        (ngit--die "fatal: Cannot lstat '%s': %s" path
                   (if (file-directory-p dir) "No such file or directory" "Not a directory"))))
     ((stringp (car type)) (encode-coding-string (car type) 'utf-8-unix))
     ((car type) (ngit--die "fatal: unsupported file type %s" path))
     (t (ngit-convert-to-git repo (encode-coding-string path 'utf-8) (ngit--read-file file))))))

(defun ngit-blame--contents-data (repo path file)
  "What --contents=FILE puts in place of PATH's work-tree file."
  (let ((data (if (string= file "-") (ngit-native-read-stdin)
                (let ((name (expand-file-name file)))
                  (unless (file-exists-p name)
                    (ngit--die "fatal: Cannot stat '%s': No such file or directory" file))
                  (ngit--read-file name)))))
    (ngit-convert-to-git repo (encode-coding-string path 'utf-8) data)))

(defun ngit-blame--incremental (repo)
  "Return the reporter of --incremental for REPO."
  (let ((shown (make-hash-table :test 'equal)))
    (lambda (origin lines)
      (let ((h (ngit--c-hex (aref origin 0))))
        (ngit-parse-commit-object repo (aref origin 0))
        (dolist (range (sort (copy-sequence lines) (lambda (a b) (< (nth 1 a) (nth 1 b)))))
          (ngit--emit h " " (number-to-string (1+ (nth 1 range))) " "
                      (number-to-string (1+ (car range))) " "
                      (number-to-string (nth 2 range)) "\n")
          (unless (gethash h shown)
            (puthash h t shown)
            (ngit-blame--porcelain-meta origin))
          (when (aref origin 4)
            (ngit--emit "previous " (ngit--c-hex (aref (aref origin 4) 0)) " "
                        (ngit-quote-path (aref (aref origin 4) 1)) "\n"))
          (ngit--emit "filename " (ngit-quote-path (aref origin 1)) "\n"))))))

(defun ngit-cmd-blame (repo args)
  (let* ((short nil) (email 'unset) (porcelain nil) (line-porcelain nil) (ranges nil) (space nil)
        (abbrev nil) (positional nil) (explicit nil) (textconv t)
        (root 'unset) (names nil) (numbers nil) (incremental nil) (progress nil) (contents nil)
        (long nil) (stamp nil) (blank nil) (annotate nil) (date-spec nil) (minimal nil)
        (reverse nil) (ngit-blame--reverse-target nil)
        (ngit-blame--first-parent nil) (ngit-blame--range-boundaries nil)
        (ngit-blame--range-since nil)
        (ngit-blame--config-color-mode
         (unless ngit-blame--annotate-command
           (let ((setting (ngit-config-get repo "blame.coloring")))
             (cond ((and setting (string-equal setting "repeatedLines")) 'repeatedLines)
                   ((and setting (string-equal setting "highlightRecent")) 'highlightRecent)))))
        (color-mode ngit-blame--config-color-mode)
        (color-option-mode nil))
    ;; Long-option prefix parsing is cold; commands without a long option
    ;; retain the existing blame startup path.
    (when (seq-some (lambda (argument)
                      (and (stringp argument) (string-prefix-p "--" argument)))
                    args)
      (require 'ngit-cli-options)
      (setq args (ngit-cli-options--normalize-long-prefixes "blame" args)))
    (while args
      (setq args (ngit--short-options args "blame" "sewefnltbcp" "L" nil))
      (let ((a (pop args)))
        (cond ((ngit--end-of-options-p a)
               ;; Blame records parse-options' stopping position even when
               ;; the marker was removed from argv.
               (pcase (length args)
                 (2 (let ((rev (car args)))
                      (unless (or (string-prefix-p "-" rev) (ngit-rev-try repo rev))
                        (ngit-verify-filename repo rev t (lambda () (ngit--misspelt-revision repo rev))))
                      (setq positional (append positional
                                               (unless (or (string-prefix-p "-" rev)
                                                           (not (ngit-rev-try repo rev)))
                                                 (list rev))
                                               (cdr args)))))
                 (3 (if positional (ngit--blame-usage)
                      (let ((rev (nth 2 args)))
                        (setq positional (append (unless (string-prefix-p "-" rev) (list rev))
                                                 (list (nth 1 args)))))))
                 (_ (ngit--blame-usage)))
               (setq args nil))
              ((equal a "--")
               ;; With no preceding revision, extra words after the file are
               ;; parsed by Git as revision arguments before the final file.
               (if (and (null positional) (= (length args) 2))
                   (setq positional (list (cadr args) (car args)))
                 (setq positional (append positional args)))
               (setq args nil))
              ((string= a "-s") (setq short t))
              ((member a '("-e" "--show-email")) (setq email t))
              ((string= a "--no-show-email") (setq email nil))
              ((member a '("-f" "--show-name")) (setq names t))
              ((member a '("-n" "--show-number")) (setq numbers t))
              ((string= a "-l") (setq long t))
              ((string= a "-t") (setq stamp t))
              ((string= a "-b") (setq blank t))
              ((string= a "-c") (setq annotate t))
              ((string= a "--minimal") (setq minimal t))
              ((and (string-prefix-p "--col" a)
                    (progn (require 'ngit-blame-range)
                           (ngit-blame-range-option-p a "--color-lines")))
               (unless ngit-blame--annotate-command
                 (setq color-mode 'repeatedLines color-option-mode 'repeatedLines)))
              ((and (string-prefix-p "--col" a)
                    (progn (require 'ngit-blame-range)
                           (ngit-blame-range-option-p a "--color-by-age")))
               (unless ngit-blame--annotate-command
                 (setq color-mode 'highlightRecent color-option-mode 'highlightRecent)))
              ((string= a "--first-parent") (setq ngit-blame--first-parent t))
              ((string= a "--reverse")
               (require 'ngit-blame-range)
               (setq reverse t))
              ((string= a "--no-minimal") (setq minimal nil))
              ((string-prefix-p "--date=" a) (setq date-spec (substring a 7)))
              ((string= a "--date")
               (unless args (ngit--die "fatal: Option '--date' requires a value"))
               (setq date-spec (pop args)))
              ((or (string-prefix-p "--since=" a) (string-prefix-p "--after=" a))
               (require 'ngit-blame-range)
               (setq ngit-blame--range-since
                     (ngit-blame-range-parse-date (substring a (1+ (string-match "=" a))))))
              ((member a '("--since" "--after"))
               (unless args (ngit--die "fatal: Option '%s' requires a value" a))
               (require 'ngit-blame-range)
               (setq ngit-blame--range-since
                     (ngit-blame-range-parse-date (pop args))))
              ((or (string-prefix-p "--until=" a) (string-prefix-p "--before=" a))
               ;; Git's upper date limit does not mark older origins as
               ;; boundaries; the initial blame image still includes HEAD.
               (require 'ngit-blame-range)
               (ngit-blame-range-parse-date (substring a (1+ (string-match "=" a)))))
              ((member a '("--until" "--before"))
               (unless args (ngit--die "fatal: Option '%s' requires a value" a))
               (require 'ngit-blame-range)
               (ngit-blame-range-parse-date (pop args)))
              ((string= a "--root") (setq root t))
              ((string= a "--no-root") (setq root nil))
              ((string= a "--incremental") (setq incremental t))
              ((string= a "--progress") (setq progress t))
              ((string= a "--no-progress") (setq progress nil))
              ((string= a "--no-porcelain") (setq porcelain nil))
              ((string= a "--no-line-porcelain") (setq line-porcelain nil))
              ((string= a "--no-contents") (setq contents nil))
              ;; Each of these asks for what is done without it.
              ((member a '("--no-ignore-rev" "--no-ignore-revs-file")))
              ((and (string-prefix-p "--no-col" a)
                    (progn (require 'ngit-blame-range)
                           (or (ngit-blame-range-option-p a "--no-color-lines")
                               (ngit-blame-range-option-p a "--no-color-by-age"))))
               (setq color-mode ngit-blame--config-color-mode color-option-mode 'disabled))
              ((string= a "--abbrev") (setq abbrev nil))
              ((string= a "--no-abbrev") (setq abbrev 0))
              ((string-prefix-p "--contents=" a) (setq contents (substring a 11)))
              ((string= a "--contents")
               (unless args
                 (require 'ngit-cli-options)
                 (ngit-cli-options--missing-option-value "blame" a))
               (setq contents (pop args)))
              ((string= a "--line-porcelain") (setq porcelain t line-porcelain t))
              ((member a '("--porcelain" "-p")) (setq porcelain t))
              ((string= a "-w") (setq space t))
              ((string= a "--textconv") (setq textconv t))
              ((string= a "--no-textconv") (setq textconv nil))
              ((string= a "-L")
               (unless args
                 (require 'ngit-cli-options)
                 (ngit-cli-options--missing-option-value "blame" a))
               (push (pop args) ranges))
              ((string-prefix-p "-L" a) (push (substring a 2) ranges))
              ((string-prefix-p "--abbrev=" a) (setq abbrev (string-to-number (substring a 9))))
              ((string= a "-"))
              ((string-prefix-p "-" a)
               (require 'ngit-cli-options)
               (ngit-cli-options--missing-if-required "blame" a args)
               (or (ngit-cli-options--option-error
                    "blame" a "error: unknown option `%s'" a)
                   (ngit--die "unsupported blame option %s" a)))
              (t (setq positional (append positional (list a)))))))
    ;; Git's legacy -c format is annotate output and does not use blame colors.
    (when (and annotate (not ngit-blame--annotate-command))
      (setq color-mode nil color-option-mode nil))
    (when (and reverse (= (length positional) 2))
      (let ((spec (car positional)))
        (if (string-match "\\.\\." spec)
            (let ((split (ngit-blame-range-split repo spec)))
              (setq ngit-blame--reverse-target (car split)
                    positional (cons (substring spec 0 (string-match "\\.\\." spec))
                                     (cdr positional))))
          (setq ngit-blame--reverse-target "HEAD"))))
    (when (and reverse (not ngit-blame--reverse-target))
      (ngit--die "fatal: No commit to dig up from?"))
    (when (and (not reverse) (= (length positional) 3)
               (string-prefix-p "^" (car positional)))
      (setq positional
            (list (concat (substring (car positional) 1) ".." (cadr positional))
                  (nth 2 positional))))
    (when (and (not reverse) (= (length positional) 2) (string-match "\\.\\." (car positional)))
      (require 'ngit-blame-range)
      (let ((range (ngit-blame-range-split repo (car positional))))
        (setq ngit-blame--range-boundaries (cdr range)
              positional (cons (car range) (cdr positional)))))
    (when date-spec (ngit-parse-date-mode date-spec))
    (unless (and positional (<= (length positional) 2)) (ngit--die "usage: git blame [rev] -- file"))
    (when (and progress (or porcelain incremental))
      (ngit--die "fatal: --progress can't be used with --incremental or porcelain formats"))
    (let* ((email (if (eq email 'unset) (ngit-config-bool repo "blame.showemail" nil) email))
           (blank (or blank (ngit-config-bool repo "blame.blankboundary" nil)))
           (date-mode (let ((spec (or date-spec (ngit-config-get repo "blame.date"))))
                        (if spec (ngit-parse-date-mode spec) '(iso))))
           (date-width (cond ((memq (car date-mode) '(rfc)) 31)
                             ((memq (car date-mode) '(iso iso-strict)) 25)
                             ((memq (car date-mode) '(raw human)) 16)
                             ((memq (car date-mode) '(unix short)) 10)
                             ((eq (car date-mode) 'relative) 22)
                             ((eq (car date-mode) 'normal) 30)
                             (t (length (ngit-show-date 0 "+0000" date-mode)))))
           (ngit-xdiff-algorithm (if minimal 'minimal ngit-xdiff-algorithm))
           (ngit-blame--root (if (eq root 'unset) (ngit-config-bool repo "blame.showroot" nil) root))
           (path (car (ngit-paths-items repo (last positional))))
           (rev (if (cdr positional) (car positional) "HEAD"))
           (raw (or (ngit-rev-try repo rev)
                    (ngit--die "fatal: bad revision '%s'" rev)))
           (_ (unless (ngit-object-exists-p repo (ngit-unhex raw))
                (ngit--die "fatal: bad object %s" rev)))
           (hex (or (ngit-peel repo raw 'commit t)
                    (ngit--die "fatal: Non commit %s?" rev)))
           (c (ngit-commit hex))
           (ngit-blame--origins (make-hash-table :test 'equal))
           (ngit-blame--entries (make-hash-table :test 'equal))
           (ngit-blame--blobs (make-hash-table :test 'equal))
           (ngit-blame--recent nil)
           (ngit-blame--diff-state (ngit-blame-diff-state space))
           (ngit-blame--convert textconv)
           ;; With a revision Git never reads the index.
           (ngit--attr-skip-index (and (cdr positional) t))
           (start (ngit-blame--origin repo c path)))
      (setq explicit (and (cdr positional) t))
      (unless (or start (not explicit) contents) (ngit--die "fatal: no such path %s in %s" path rev))
      ;; The default final image is the work tree, including uncommitted lines.
      (when (or contents (not explicit))
        (let ((parents (cons c (ngit-blame--merge-heads repo))))
          (ngit-blame--check-path repo parents path)
          (let* ((data (if contents (ngit-blame--contents-data repo path contents)
                         (ngit-blame--worktree-data repo path)))
                 (bin (ngit-native-hash data))
                 (mode (if (and (not contents)
                                (file-symlink-p (expand-file-name path (ngit-repo-toplevel repo))))
                           #o120000 #o100644)))
            (unless (and (not contents) start
                         (= (logand (aref start 6) #o170000) (logand mode #o170000))
                         (string= data (cdr (ngit-read-object repo (aref start 2)))))
              (let* ((zero ngit-hash-null) (fake (ngit-commit zero))
                     (now (floor (float-time))) (tz (ngit--tz-string (ngit-local-offset now))))
                (aset fake 2 parents) (aset fake 11 parents) (aset fake 3 now)
                (aset fake 4 (ngit--c-tree c)) (aset fake 10 t)
                (aset fake 6 (concat (if contents "External file (--contents) <external.file> "
                                       "Not Committed Yet <not.committed.yet> ")
                                     (number-to-string now) " " tz))
                (aset fake 7 (aref fake 6)) (aset fake 8 (concat "Version of " path " from "
                                     (cond ((null contents) path)
                                           ((string= contents "-") "standard input")
                                           (t contents))
                                     "\n"))
                (let ((conversion (ngit-blame--conversion repo path)))
                  (when conversion
                    (setq data (ngit-diff-helper-convert repo conversion path #o100644
                                                         data nil t))))
                (puthash bin data
                         ngit-blame--blobs)
                (setq start (vector fake path bin nil nil nil mode)))))))
      (unless start (ngit--die "fatal: no such path %s" path))
      (let* ((lines (ngit-blame--lines
                     (ngit-blame--blob repo (aref start 2) (aref start 1))))
             (owners (make-vector (length lines) nil)) (selected nil)
             (repeated-style (and (eq color-mode 'repeatedLines)
                                  (progn (require 'ngit-blame-range)
                                         (ngit-blame-range-color repo "repeatedLines"))))
             (age-buckets (and (eq color-mode 'highlightRecent)
                               (progn (require 'ngit-blame-range)
                                      (ngit-blame-range-age-buckets repo))))
             (chosen (make-vector (length lines) nil)) (author-width 0) (file-width 0)
             (line-width 1) (number-width 1) (hash-width (if abbrev (if (= abbrev 0) ngit-hash-hex (1+ abbrev))
                                           (1+ (ngit-default-abbrev repo))))
             (show-path nil) (seen (make-hash-table :test 'equal)) (metadata (make-hash-table :test 'equal)))
        (dolist (range (ngit-blame--ranges (nreverse ranges) lines path))
          (let ((i (car range)))
            (while (< i (cdr range))
              (unless (aref chosen i) (aset chosen i t) (push (cons i i) selected))
              (setq i (1+ i)))))
        (setq selected (sort selected (lambda (a b) (< (car a) (car b)))))
        (if reverse
            (setq owners (ngit-blame-range-reverse-owners
                          repo start ngit-blame--reverse-target path ngit-blame--first-parent))
          (let ((ngit-blame--report (and incremental (ngit-blame--incremental repo))))
            (ngit-blame--assign repo start selected owners)))
        (when incremental (setq selected nil))
        (dolist (line selected)
          (let* ((i (car line)) (origin (car (aref owners i))) (c (aref origin 0))
                 (h (ngit--c-hex c)) (m (gethash h metadata)))
            (unless m
              (let* ((a (ngit-blame--ident (ngit--c-author c)))
                     (name (nth (if email 1 0) a))
                     (date (if stamp (format "%s %s" (nth 2 a) (nth 3 a))
                             (let ((d (ngit-show-date (nth 2 a) (nth 3 a) date-mode)))
                               (concat d (make-string (max 0 (- date-width (ngit-blame--width d)))
                                                      ?\s))))))
                (setq m (cons name date)) (puthash h m metadata)
                (unless abbrev (setq hash-width (max hash-width (1+ (length (ngit-abbrev repo h))))))))
            (setq author-width (max author-width (ngit-blame--width (car m)))
                  file-width (max file-width (length (aref origin 1)))
                  line-width (max line-width (length (number-to-string (1+ i))))
                  number-width (max number-width (length (number-to-string (1+ (cdr (aref owners i)))))))
            (unless (string= path (aref origin 1)) (setq show-path t))))
        (when names (setq show-path t))
        (let ((remaining selected))
          (while remaining
            (let* ((i (caar remaining)) (owner (aref owners i)) (origin (car owner))
                   (c (aref origin 0)) (h (ngit--c-hex c)) (source (cdr owner))
                   (group (list i)) (tail (cdr remaining)) (next (1+ i)) (src (1+ source)))
              (while (and tail (= (caar tail) next)
                          (eq (car (aref owners next)) origin) (= (cdr (aref owners next)) src))
                (push next group) (setq tail (cdr tail) next (1+ next) src (1+ src)))
              (setq group (nreverse group) remaining tail)
              (let ((first t))
                (dolist (ln group)
                  (let ((line-style
                         (and (not porcelain)
                              (or (and repeated-style (not first) repeated-style)
                                  (and age-buckets
                                       (ngit-blame-range-age-style
                                        age-buckets (ngit--c-date (aref origin 0))))))))
                    (when line-style (ngit--emit (car line-style)))
                  (if porcelain
                      (progn
                        (ngit--emit h " " (number-to-string (1+ (cdr (aref owners ln)))) " "
                                    (number-to-string (1+ ln))
                                    (if first (concat " " (number-to-string (length group))) "") "\n")
                        ;; Git's emit_one_suspect_detail() repeats metadata
                        ;; for OUTPUT_LINE_PORCELAIN, while ordinary porcelain
                        ;; emits it once per commit.
                        (when (or line-porcelain (and first (not (gethash h seen))))
                          (ngit-blame--porcelain-meta origin)
                          (when (aref origin 4)
                            (ngit--emit "previous " (ngit--c-hex (aref (aref origin 4) 0)) " "
                                        (ngit-quote-path (aref (aref origin 4) 1)) "\n"))
                          (ngit--emit "filename " (ngit-quote-path (aref origin 1)) "\n")
                          (unless line-porcelain (puthash h t seen)))
                        (ngit--emit "\t"))
                    (let ((width (if long ngit-hash-hex (min ngit-hash-hex hash-width))))
                      (ngit--emit (cond ((and blank (aref origin 5)) (make-string width ?\s))
                                        ((and (aref origin 5) (not annotate))
                                         (concat "^" (substring h 0 (1- width))))
                                        (t (substring h 0 width)))))
                    (if annotate
                        (let ((m (gethash h metadata)))
                          (ngit--emit "\t("
                                      (make-string (max 0 (- 10 (ngit-blame--width (car m)))) ?\s)
                                      (car m) "\t"
                                      (make-string (max 0 (- 10 (ngit-blame--width (cdr m)))) ?\s)
                                      (cdr m) "\t" (number-to-string (1+ ln)) ")"))
                      (when show-path
                        (ngit--emit " " (aref origin 1) (make-string (- file-width (length (aref origin 1))) ?\s)))
                      (when numbers
                        (let ((n (number-to-string (1+ (cdr (aref owners ln))))))
                          (ngit--emit " " (make-string (max 0 (- number-width (length n))) ?\s) n)))
                      (unless short
                        (let ((m (gethash h metadata)))
                          (ngit--emit " (" (car m) (make-string (- author-width (ngit-blame--width (car m))) ?\s)
                                      " " (make-string (max 0 (- 10 (ngit-blame--width (cdr m)))) ?\s) (cdr m))))
                      (ngit--emit " " (make-string (- line-width (length (number-to-string (1+ ln)))) ?\s)
                                  (number-to-string (1+ ln)) ") ")))
                  (when line-style (ngit--emit (cdr line-style)))
                  (let ((text (aref lines ln)))
                    (ngit--emit text)
                    (when (or (= (length text) 0) (/= (aref text (1- (length text))) ?\n)) (ngit--emit "\n")))
                  (setq first nil))))))))
      0)))

(defun ngit-cmd-annotate (repo args)
  "Run annotate-compatible blame on REPO with ARGS."
  (let ((ngit-blame--annotate-command t))
    (ngit-cmd-blame repo (cons "-c" args))))

(provide 'ngit-blame)
;;; ngit-blame.el ends here
