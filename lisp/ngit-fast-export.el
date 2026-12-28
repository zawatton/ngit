;;; ngit-fast-export.el --- fast-export stream writer -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-describe)
(require 'ngit-changes)

(defconst ngit-fast-export--usage
  "usage: git fast-export [<options>] <revision-range>\n\n"
  "Short usage for fast-export.")

(defun ngit-fast-export--data (data &optional delimiter)
  (ngit--emit (format "data %d\n" (string-bytes data)) data
              (when (or delimiter
                        (not (and (> (length data) 0)
                                  (= (aref data (1- (length data))) ?\n))))
                "\n")))

(defun ngit-fast-export--usage-error ()
  (require 'ngit-cli-usage)
  (ngit-native-write-stderr (ngit-cli--usage-text "fast-export"))
  (ngit--die-with 129 ""))

(defvar ngit-fast-export--next-mark 0)
(defvar ngit-fast-export--no-data nil)
(defvar ngit-fast-export--show-original-ids nil)

(defun ngit-fast-export--blob (repo bin marks)
  (let ((hex (ngit-hex bin)))
    (or (gethash hex marks)
        (let* ((obj (ngit-read-object repo bin))
               (mark (format ":%d" (cl-incf ngit-fast-export--next-mark))))
          (unless (eq (car obj) 'blob)
            (ngit--die "fatal: expected blob object %s" hex))
          (puthash hex mark marks)
          (ngit--emit "blob\nmark " mark "\n")
          (when ngit-fast-export--show-original-ids
            (ngit--emit "original-oid " hex "\n"))
          (ngit-fast-export--data (cdr obj) t)
          mark))))

(defun ngit-fast-export--modify-command (repo mode bin path marks)
  (format "M %o %s %s\n" mode
          (if ngit-fast-export--no-data
              (ngit-hex bin)
            (ngit-fast-export--blob repo bin marks))
          (ngit-quote-path path)))

(defun ngit-fast-export--tree (repo tree marks)
  (let (lines)
    (ngit--flatten-tree
     repo tree ""
     (lambda (path mode bin)
       (let ((mark (ngit-fast-export--blob repo bin marks)))
         (push (format "M %o %s %s\n" mode mark path) lines))))
    (apply #'ngit--emit (nreverse lines))))

(defun ngit-cmd-fast-export (repo args)
  "Export the commit objects selected by ARGS to a basic fast-import stream."
  (require 'ngit-cli-options)
  (setq args (ngit-cli-options--normalize-long-prefixes "fast-export" args))
  (let ((no-data nil) (full-tree nil) (show-original-ids nil)
        (rename-score nil) (copy-detection nil) (marks-file nil)
        (import-marks-files nil) (rest nil))
    (while args
      (let ((arg (pop args)))
      (cond ((equal arg "--no-data") (setq no-data t))
            ((equal arg "--data") (setq no-data nil))
            ((equal arg "--full-tree") (setq full-tree t))
            ((equal arg "--no-full-tree") (setq full-tree nil))
            ((equal arg "--show-original-ids") (setq show-original-ids t))
            ((equal arg "--no-show-original-ids") (setq show-original-ids nil))
            ((equal arg "--export-marks")
             (setq marks-file (or (pop args) (ngit--option-missing "fast-export" arg))))
            ((string-prefix-p "--export-marks=" arg)
             (setq marks-file (substring arg (length "--export-marks="))))
            ((equal arg "--no-export-marks") (setq marks-file nil))
            ((member arg '("--import-marks" "--import-marks-if-exists"))
             (let ((path (or (pop args) (ngit--option-missing "fast-export" arg))))
               (push (cons path (equal arg "--import-marks-if-exists")) import-marks-files)))
            ((string-prefix-p "--import-marks-if-exists=" arg)
             (push (cons (substring arg (length "--import-marks-if-exists=")) t)
                   import-marks-files))
            ((string-prefix-p "--import-marks=" arg)
             (push (cons (substring arg (length "--import-marks=")) nil) import-marks-files))
            ((member arg '("--no-import-marks" "--no-import-marks-if-exists"))
             (setq import-marks-files nil))
            ((equal arg "-M") (setq rename-score 30000))
            ((equal arg "-C") (setq rename-score (or rename-score 30000)
                                      copy-detection t))
            ((and (string-match "\\`-M\\([0-9]+\\)%?\\'" arg)
                  (<= (string-to-number (match-string 1 arg)) 100))
             (setq rename-score (* 600 (string-to-number (match-string 1 arg)))))
            (t (push arg rest)))))
    (setq args (nreverse rest))
  (when (null args)
    (ngit-fast-export--usage-error))
  (let ((bad (seq-find (lambda (a) (and (string-prefix-p "-" a)
                                        (not (equal a "--all")))) args)))
    (when bad (ngit-fast-export--usage-error)))
  (let* ((ngit-fast-export--no-data no-data)
         (ngit-fast-export--show-original-ids show-original-ids)
         (marks (make-hash-table :test 'equal))
         (commit-mark (make-hash-table :test 'equal))
         (exported-commit-marks nil)
         (commits nil)
         (reset-sent nil))
    (setq ngit-fast-export--next-mark 0)
    (dolist (entry (nreverse import-marks-files))
      (let ((path (expand-file-name (car entry))))
        (if (not (file-exists-p path))
            (unless (cdr entry)
              (ngit--die "fatal: could not read marks file '%s'" (car entry)))
          (dolist (line (split-string (ngit--read-file path) "\n" t))
            (unless (string-match "\\`:\\([0-9]+\\) \\([[:xdigit:]]+\\)\\'" line)
              (ngit--die "fatal: marks file '%s' contains invalid line" (car entry)))
            (let* ((mark (concat ":" (match-string 1 line)))
                   (hex (downcase (match-string 2 line)))
                   (obj (ngit-read-object repo (ngit-unhex hex))))
              (puthash hex mark marks)
              (when (eq (car obj) 'commit)
                (puthash hex mark commit-mark)
                (push (concat mark " " hex "\n") exported-commit-marks))
              (setq ngit-fast-export--next-mark
                    (max ngit-fast-export--next-mark (string-to-number (substring mark 1)))))))))
    (setq commits (ngit-inspect--walk repo args t)
          commits (seq-remove (lambda (c) (gethash (ngit--c-hex c) commit-mark)) commits))
    (dolist (c (reverse commits))
      (ngit-parse-commit-object repo c)
      (let* ((hex (ngit--c-hex c))
             (parsed (ngit-parse-commit (aref c 5)))
             (mark nil)
             (tree (ngit-header parsed "tree"))
             (parent (car (ngit--c-parents c)))
             (parent-tree (and parent
                               (ngit-header
                                (ngit-parse-commit
                                 (cdr (ngit-read-object repo (ngit-unhex (ngit--c-hex parent)))))
                                "tree")))
             (initial-range (and parent (not (gethash (ngit--c-hex parent) commit-mark))))
             (tree-lines nil))
        ;; Emit unique blobs first, as required by fast-import.
        (if (or full-tree initial-range)
            (ngit--flatten-tree
             repo (ngit-unhex tree) ""
             (lambda (path mode bin)
               (push (ngit-fast-export--modify-command repo mode bin path marks) tree-lines)))
          (let ((changes (ngit-diff-trees repo
                                          (and parent-tree (ngit-unhex parent-tree))
                                          (ngit-unhex tree))))
            (when rename-score
              (require 'ngit-rename)
              (setq changes (ngit-diffcore-rename repo changes nil rename-score copy-detection)))
            (dolist (change changes)
              (cond ((= (aref change 1) ?D)
                     (push (concat "D " (ngit-quote-path (aref change 0)) "\n") tree-lines))
                    ((= (aref change 1) ?R)
                     (push (format "R %s %s\n" (ngit-quote-path (aref change 8))
                                   (ngit-quote-path (aref change 0))) tree-lines))
                    ((= (aref change 1) ?C)
                     (push (format "C %s %s\n" (ngit-quote-path (aref change 8))
                                   (ngit-quote-path (aref change 0))) tree-lines))
                    (t (push (ngit-fast-export--modify-command
                              repo (aref change 4) (aref change 5) (aref change 0) marks)
                             tree-lines))))))
        (setq mark (format ":%d" (cl-incf ngit-fast-export--next-mark)))
        (puthash hex mark commit-mark)
        (push (concat mark " " hex "\n") exported-commit-marks)
        (unless reset-sent
          (unless parent (ngit--emit "reset refs/heads/master\n"))
          (setq reset-sent t))
        (ngit--emit "commit refs/heads/master"
                    "\nmark " mark "\n")
        (when ngit-fast-export--show-original-ids
          (ngit--emit "original-oid " hex "\n"))
        (ngit--emit "author " (ngit-header parsed "author") "\n"
                    "committer " (ngit-header parsed "committer") "\n")
        (ngit-fast-export--data (plist-get parsed :message))
        (when (and parent (gethash (ngit--c-hex parent) commit-mark))
          (ngit--emit "from " (gethash (ngit--c-hex parent) commit-mark) "\n"))
        (when full-tree (ngit--emit "deleteall\n"))
        (apply #'ngit--emit (nreverse tree-lines))
        (ngit--emit "\n")))
    (when marks-file
      (ngit-write-file (expand-file-name marks-file)
                       (apply #'concat (nreverse exported-commit-marks))))
    0)))

(provide 'ngit-fast-export)
;;; ngit-fast-export.el ends here
