;;; ngit-log-line.el --- line history for log -*- lexical-binding: t; -*-

;;; Commentary:

;; log -L follows ranges of lines from one commit back through history.  A
;; commit is shown when its diff touches a range.  Its parents then take the
;; ranges over: the lines that did not change are moved by the hunks before
;; them, and a hunk that touches a range brings all its old lines along.
;;
;; The tracked lines of a commit are a list of entries [PATH RANGES PAIR
;; HUNKS].  RANGES is a sorted list of (START . END), counted from zero, END
;; not included.  PAIR, the change of the file, and HUNKS, the hunks of it
;; that touch the ranges as (OLD . NEW) ranges, are set once the commit was
;; looked at.

;;; Code:

(require 'cl-lib)
(require 'ngit-log)
(require 'ngit-diff)
(require 'ngit-rename)
(require 'ngit-line-range)

(defvar ngit--rv-lines)

(defvar ngit-log-line--table nil "The tracked lines of each commit.")
(defvar ngit-log-line--quiet nil "Whether no patch is wanted.")
(defvar ngit-log-line--contents nil "The lines of the blobs read last.")

;;;; Sets of lines

(defun ngit-log-line--merged (ranges)
  "RANGES sorted, without empty ones, and joined where they touch."
  (let ((out nil))
    (dolist (range (sort (copy-sequence ranges)
                         (lambda (a b) (or (< (car a) (car b))
                                           (and (= (car a) (car b)) (< (cdr a) (cdr b)))))))
      (cond ((= (car range) (cdr range)))
            ((and out (<= (car range) (cdar out)))
             (setcdr (car out) (max (cdar out) (cdr range))))
            (t (push (cons (car range) (cdr range)) out))))
    (nreverse out)))

(defun ngit-log-line--without (ranges others)
  "The lines of RANGES that are not in OTHERS."
  (let ((out nil))
    (dolist (range ranges)
      (let ((start (car range)) (end (cdr range)))
        (while (< start end)
          (while (and others (>= start (cdar others))) (setq others (cdr others)))
          (cond ((or (null others) (<= end (caar others)))
                 (push (cons start end) out)
                 (setq start end))
                (t (when (< start (caar others)) (push (cons start (caar others)) out))
                   (setq start (cdar others)))))))
    (nreverse out)))

(defun ngit-log-line--touched (ranges hunks)
  "The HUNKS whose new side overlaps RANGES."
  (let ((out nil))
    (while (and hunks ranges)
      (let ((new (cdar hunks)))
        (while (and ranges (> (car new) (cdar ranges))) (setq ranges (cdr ranges)))
        (when ranges
          (when (and (> (cdr new) (caar ranges)) (> (cdar ranges) (car new)))
            (push (car hunks) out))
          (setq hunks (cdr hunks)))))
    (nreverse out)))

(defun ngit-log-line--shifted (ranges hunks)
  "RANGES of the new file, none of them in HUNKS, as lines of the old file."
  (let ((offset 0))
    (mapcar (lambda (range)
              (while (and hunks (>= (car range) (cadr (car hunks))))
                (let ((old (caar hunks)) (new (cdar hunks)))
                  (setq offset (+ offset (- (- (cdr old) (car old)) (- (cdr new) (car new))))
                        hunks (cdr hunks))))
              (cons (+ (car range) offset) (+ (cdr range) offset)))
            ranges)))

;;;; Files

(defun ngit-log-line--data (repo mode bin)
  "The lines of the blob BIN of MODE as a vector, each with its line end."
  (or (cdr (assoc bin ngit-log-line--contents))
      (let ((lines (ngit-log-line--split (ngit--diff-blob repo mode bin))))
        (setq ngit-log-line--contents (cons (cons bin lines) (seq-take ngit-log-line--contents 7)))
        lines)))

(defun ngit-log-line--split (text)
  "The lines of TEXT as a vector, each with its line end."
  (let ((out nil) (at 0) (size (length text)))
    (while (< at size)
      (let* ((end (ngit--byte-pos text ?\n at)) (next (if end (1+ end) size)))
        (push (substring text at next) out)
        (setq at next)))
    (vconcat (nreverse out))))

(defun ngit-log-line--hunks (repo change)
  "The hunks of CHANGE as (OLD . NEW) ranges."
  (let* ((old-mode (aref change 2)) (new-mode (aref change 4))
         (old (if (= old-mode 0) "" (ngit--diff-blob repo old-mode (aref change 3))))
         (new (ngit--diff-blob repo new-mode (aref change 5)))
         (ngit-xdiff-indent-heuristic nil))
    (if (string= old new) nil
      (mapcar (lambda (edit)
                (cons (cons (aref edit 0) (+ (aref edit 0) (aref edit 2)))
                      (cons (aref edit 1) (+ (aref edit 1) (aref edit 3)))))
              (aref (ngit--xdiff-script old new) 2)))))

(defun ngit-log-line--changes (repo commit parent entries)
  "The changes from PARENT, or nothing, to COMMIT for the files of ENTRIES."
  (when parent (ngit--parse parent))
  (let* ((old-tree (and parent (ngit--tree-bin parent)))
         (wanted (lambda (change) (assoc (aref change 0) (mapcar (lambda (one) (cons (aref one 0) t)) entries))))
         (all (ngit-diff-trees repo old-tree (ngit--tree-bin commit)))
         (mine (seq-filter (lambda (change) (and (/= (aref change 4) 0) (funcall wanted change))) all)))
    ;; Only a file that seems to be new can come from another name.
    (if (and ngit--ld-renames (seq-some (lambda (change) (= (aref change 2) 0)) mine))
        (seq-filter (lambda (change) (and (/= (aref change 4) 0) (funcall wanted change)))
                    (ngit--log-diffcore
                     repo old-tree
                     (seq-filter (lambda (change) (or (= (aref change 4) 0) (funcall wanted change))) all)))
      mine)))

(defun ngit-log-line--old-path (change)
  "The name CHANGE has on its old side."
  (or (aref change 8) (aref change 0)))

;;;; Commits

(defun ngit-log-line--take-over (repo commit parent entries)
  "Trace ENTRIES of COMMIT to PARENT; return (CHANGED . ENTRIES-OF-PARENT)."
  (let ((changed nil) (next (mapcar (lambda (one) (vector (aref one 0) (aref one 1) nil nil)) entries)))
    (dolist (change (ngit-log-line--changes repo commit parent entries))
      (let ((mine (seq-find (lambda (one) (string= (aref one 0) (aref change 0))) entries))
            (theirs (seq-find (lambda (one) (string= (aref one 0) (aref change 0))) next)))
        (when (and mine theirs (aref mine 1))
          (let* ((ranges (aref theirs 1)) (hunks (ngit-log-line--hunks repo change))
                 (touched (ngit-log-line--touched ranges hunks))
                 (kept (ngit-log-line--without ranges (mapcar #'cdr touched))))
            (aset theirs 0 (ngit-log-line--old-path change))
            (aset theirs 1 (ngit-log-line--merged
                            (append (ngit-log-line--shifted kept hunks) (mapcar #'car touched))))
            (when touched
              ;; git shows no patch for a merge.
              (when (or (null parent) (null (cdr (ngit--c-parents commit))))
                (aset mine 2 change)
                (aset mine 3 touched))
              (setq changed t))))))
    (cons changed next)))

(defun ngit-log-line--give (commit entries)
  "Add ENTRIES to the lines tracked for COMMIT."
  (let ((old (gethash commit ngit-log-line--table)))
    (if (null old)
        (puthash commit (mapcar #'copy-sequence entries) ngit-log-line--table)
      (let ((out nil))
        (while (or old entries)
          (let ((a (car old)) (b (car entries)))
            (cond ((or (null b) (and a (string< (aref a 0) (aref b 0))))
                   (push (vector (aref a 0) (aref a 1) nil nil) out) (setq old (cdr old)))
                  ((or (null a) (string< (aref b 0) (aref a 0)))
                   (push (vector (aref b 0) (aref b 1) nil nil) out) (setq entries (cdr entries)))
                  (t (push (vector (aref a 0) (ngit-log-line--merged (append (aref a 1) (aref b 1))) nil nil) out)
                     (setq old (cdr old) entries (cdr entries))))))
        (puthash commit (nreverse out) ngit-log-line--table)))))

(defun ngit-log-line-wanted-p (repo commit)
  "Whether COMMIT changes tracked lines; its parents get what they track."
  (let* ((entries (gethash commit ngit-log-line--table)) (changed nil)
         ;; Without a walk all lines count as new.
         (parents (and (not ngit--rv-no-walk) (ngit--c-parents commit))))
    (when entries
      (if (null (cdr parents))
          (let ((result (ngit-log-line--take-over repo commit (car parents) entries)))
            (setq changed (car result))
            (when parents (ngit-log-line--give (car parents) (cdr result))))
        (let ((results nil) (free nil))
          (dolist (parent (if ngit--rv-first-parent (list (car parents)) parents))
            (unless free
              (let ((result (ngit-log-line--take-over repo commit parent entries)))
                (if (car result) (push (cons parent (cdr result)) results)
                  ;; This parent has all the lines: no other one matters.
                  (setq free parent)
                  (ngit-log-line--give parent (cdr result))
                  (aset commit 2 (list parent))))))
          (unless free
            (setq changed t)
            (dolist (result (nreverse results)) (ngit-log-line--give (car result) (cdr result)))))))
    (unless changed (ngit--set commit ngit-treesame))
    changed))

(defun ngit-log-line--parent (commit)
  "The commit that stands for parent COMMIT among the shown ones, or nil."
  (let ((found nil) (none nil))
    (while (not (or found none))
      (cond ((or (cdr (ngit--c-parents commit)) (ngit--has commit ngit-uninteresting)
                 (not (ngit--has commit ngit-treesame)))
             (setq found commit))
            ((null (ngit--c-parents commit)) (setq none t))
            (t (setq commit (car (ngit--c-parents commit))))))
    found))

(defun ngit-log-line-filter (repo commits)
  "The COMMITS that change tracked lines, with parents among each other."
  (let ((out (seq-filter (lambda (commit) (ngit-log-line-wanted-p repo commit)) commits)))
    (dolist (commit out)
      (let ((parents nil))
        (dolist (parent (ngit--c-parents commit))
          (let ((one (ngit-log-line--parent parent)))
            (when (and one (not (memq one parents))) (push one parents))))
        (aset commit 2 (nreverse parents))))
    out))

;;;; Start

(defun ngit-log-line--name (commit last)
  "What the command line calls COMMIT, by its LAST or first name there."
  (or (cdr (assq commit (if last ngit--log-source-names (reverse ngit--log-source-names))))
      (ngit--c-hex commit)))

(defun ngit-log-line-start (repo starts)
  "Read the -L arguments for a walk in REPO from STARTS."
  (when (seq-some (lambda (format) (not (memq format '(patch none)))) ngit--ld-formats)
    (ngit--die "fatal: -L does not yet support diff formats besides -p and -s"))
  (setq ngit--ld-formats nil
        ngit--rv-topo (or ngit--rv-topo 'graph)
        ngit-log-line--table (make-hash-table :test 'eq))
  (let ((tip nil) (entries nil) (top (ngit-repo-toplevel repo)))
    (dolist (start starts)
      (when (= 0 (logand (cdr start) ngit-uninteresting))
        (when tip
          (ngit--die "fatal: More than one commit to dig from: %s and %s?"
                     (ngit-log-line--name (car start) t) (ngit-log-line--name tip nil)))
        (setq tip (car start))))
    (unless tip (ngit--die "fatal: No commit specified?"))
    (ngit--parse tip)
    (let ((files (ngit-diff-trees repo nil (ngit--tree-bin tip))))
      (dolist (spec ngit--rv-lines)
        (let* ((parts (or (ngit-line-range-split spec)
                          (ngit--die "fatal: -L argument not 'start,end:file' or ':funcname:file': %s" spec)))
               (name (cdr parts))
               (path (if top (file-relative-name
                              (expand-file-name name (or ngit--invocation-directory default-directory)) top)
                       name))
               (file (or (seq-find (lambda (one) (string= (aref one 0) path)) files)
                         (ngit--die "fatal: There is no path %s in the commit" path)))
               (lines (ngit-log-line--data repo (aref file 4) (aref file 5)))
               (entry (seq-find (lambda (one) (string= (aref one 0) path)) entries))
               (anchor (if (and entry (aref entry 1)) (1+ (cdr (car (last (aref entry 1))))) 1))
               (range (ngit-line-range-parse repo (car parts) path lines anchor name)))
          (unless entry
            (setq entry (vector path nil nil nil))
            (push entry entries))
          (aset entry 1 (append (aref entry 1) (list range))))))
    (dolist (entry entries) (aset entry 1 (ngit-log-line--merged (aref entry 1))))
    (puthash tip (sort entries (lambda (a b) (string< (aref a 0) (aref b 0)))) ngit-log-line--table)))

;;;; Output

(defun ngit-log-line--file-text (repo entry)
  "The patch of ENTRY: whole ranges with the hunks that touch them."
  (let* ((change (aref entry 2)) (color ngit--pp-color) (reset (if color "\e[m" ""))
         (slot (lambda (name) (if color (ngit-diff-slot name) "")))
         (old-name (ngit-log-line--old-path change)) (new-name (aref change 0)) (fresh (= (aref change 2) 0))
         (old (if fresh [] (ngit-log-line--data repo (aref change 2) (aref change 3))))
         (new (ngit-log-line--data repo (aref change 4) (aref change 5)))
         (hunks (vconcat (aref entry 3))) (count (length hunks)) (j 0)
         (out (list (concat (funcall slot 'meta) "diff --git a/" old-name " b/" new-name reset "\n"
                            (funcall slot 'meta) "--- " (if fresh "/dev/null" (concat "a/" old-name)) reset "\n"
                            (funcall slot 'meta) "+++ b/" new-name reset "\n"))))
    (cl-labels ((old-of (k) (car (aref hunks k)))
                (new-of (k) (cdr (aref hunks k)))
                (put (sign name line)
                  (let ((whole (string-suffix-p "\n" line)))
                    (push (concat (funcall slot name) sign (string-remove-suffix "\n" line) reset "\n"
                                  (if whole "" "\\ No newline at end of file\n"))
                          out))))
      (dolist (range (aref entry 1))
        (let ((start (car range)) (end (cdr range)))
          ;; A hunk that belongs to several ranges is shown for the first only.
          (while (and (< j count) (< (cdr (new-of j)) start)) (setq j (1+ j)))
          (when (and (< j count) (< (car (new-of j)) end))
            (let* ((last j) (at start) (first-new (new-of j)) (first-old (old-of j)) from to)
              (while (and (< last count) (< (car (new-of last)) end)) (setq last (1+ last)))
              (when (> last j) (setq last (1- last)))
              (setq from (- (car first-old) (max 0 (- (car first-new) start)))
                    to (+ (cdr (old-of last)) (max 0 (- end (cdr (new-of last))))))
              (when (and (= from 0) (= to 0)) (setq from -1 to -1))
              (push (format "%s@@ -%d,%d +%d,%d @@%s\n" (funcall slot 'frag)
                            (1+ from) (- to from) (1+ start) (- end start) reset)
                    out)
              (while (and (< j count) (< (car (new-of j)) end))
                (while (< at (car (new-of j))) (put " " 'context (aref new at)) (setq at (1+ at)))
                (cl-loop for k from (car (old-of j)) below (cdr (old-of j)) do (put "-" 'old (aref old k)))
                (while (and (< at (cdr (new-of j))) (< at end)) (put "+" 'new (aref new at)) (setq at (1+ at)))
                (setq j (1+ j)))
              (while (< at end) (put " " 'context (aref new at)) (setq at (1+ at))))))))
    (apply #'concat (nreverse out))))

(defun ngit-log-line-show (repo commit)
  "Emit the patches of the tracked lines of COMMIT."
  (unless ngit-log-line--quiet
    (let ((text (concat "\n" (mapconcat (lambda (entry) (if (aref entry 2) (ngit-log-line--file-text repo entry) ""))
                                        (gethash commit ngit-log-line--table) ""))))
      (if (not ngit--graph) (ngit--emit text)
        ;; git puts the graph before all lines but this one.
        (let ((mark "\n\\ No newline at end of file\n") (at 0) next)
          (while (setq next (string-search mark text at))
            (ngit--graph-prefix-lines (substring text at (1+ next)))
            (setq at (+ next (length mark)))
            (ngit--emit (substring mark 1)))
          (when (< at (length text)) (ngit--graph-prefix-lines (substring text at))))))))

;;;; Command line

(defun ngit-log-line--run (repo args)
  "Run log with ARGS, which hold -L options, in REPO."
  (let ((specs nil) (rest nil) (quiet nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((ngit--option-stop-p arg)
          (when args (ngit--die "fatal: -L<range>:<file> cannot be used with pathspec"))
          (push arg rest))
         ((string= arg "-L")
          (unless args (ngit--die-with 129 "error: switch `L' requires a value"))
          (push (pop args) specs))
         ((string-prefix-p "-L" arg) (push (substring arg 2) specs))
         (t (cond ((member arg '("-s" "--no-patch")) (setq quiet t))
                  ((or (member arg '("-p" "-u" "--patch")) (string-match-p "\\`\\(?:-U\\|--unified\\)" arg))
                   (setq quiet nil)))
            (push arg rest)))))
    (let ((ngit--rv-lines (nreverse specs)) (ngit-log-line--quiet quiet)
          (ngit-log-line--table nil) (ngit-log-line--contents nil))
      (ngit-cmd-log repo (nreverse rest)))))

(provide 'ngit-log-line)
;;; ngit-log-line.el ends here
