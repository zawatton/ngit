;;; ngit-merge-driver.el --- low-level three-way merge drivers -*- lexical-binding: t; -*-

;;; Commentary:

;; A port of Git v2.47.3 merge-ll.c.  `ngit-ll-merge' chooses a driver from
;; the `merge' attribute, `merge.default' and `merge.<name>.*' settings:
;; the built-in text, union and binary drivers, or a user's program run
;; through the shell with %O %A %B %L %P %S %X %Y expanded.  Every caller
;; that merges file contents (merge-ort, apply -3, checkout -m, rerere)
;; goes through it, as every Git caller goes through ll_merge.

;;; Code:

(require 'ngit-merge-file)

(declare-function ngit-attrs "ngit-match" (repo path names))
(declare-function ngit-config-get "ngit-config" (repo key))
(declare-function ngit-config-entries "ngit-config" (repo))
(declare-function ngit-repo-toplevel "ngit-core" (repo))
(declare-function ngit-write-file "ngit-write" (path data &optional excl append mode))
(declare-function ngit--read-file "ngit-core" (file))
(declare-function ngit--byte-pos "ngit-core" (string byte start))
(declare-function ngit--die "ngit-core" (format &rest args))
(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit-windows-p "ngit-windows" ())
(declare-function ngit-diff-helper--run "ngit-diff-helper" (repo command args &optional env))

(declare-function ngit-convert-to-git "ngit-worktree" (repo path data &optional flags))
(declare-function ngit-convert-to-worktree "ngit-convert" (repo path data &optional stack-reader))

(defvar ngit-merge-renormalize 'config
  "Whether to normalize inputs, or read merge.renormalize.")

(defun ngit-merge-normalize-input (repo path data)
  "Virtually check out and add DATA at PATH."
  (require 'ngit-worktree)
  (ngit-convert-to-git repo path (ngit-convert-to-worktree repo path data) 'renormalize))

(define-error 'ngit-merge-driver-failed "Merge driver failed")

(defconst ngit-ll-merge--max-size (ash 1 30)
  "MAX_XDIFF_SIZE: larger inputs are merged as binary.")

(defun ngit-ll-merge--binary-p (data)
  "Whether DATA is binary as buffer_is_binary decides (a NUL in 8000 bytes)."
  (or (> (length data) ngit-ll-merge--max-size)
      (and (ngit--byte-pos (if (> (length data) 8000) (substring data 0 8000) data) 0 0)
           t)))

;;;; Drivers (read_merge_config, find_ll_merge_driver)

(defun ngit-ll-merge--user-drivers (repo)
  "Return (DEFAULT . DRIVERS) from REPO's config.
DRIVERS is a list of (NAME CMDLINE RECURSIVE) in first-seen order; any
merge.<name>.<var> creates an entry, as read_merge_config does."
  (let ((default nil) (drivers nil))
    (dolist (e (ngit-config-entries repo))
      (let* ((key (car e)) (value (cdr e))
             (last (and (string-prefix-p "merge." key)
                        (let ((i (1- (length key))))
                          (while (/= (aref key i) ?.) (setq i (1- i)))
                          i))))
        (cond
         ((string= key "merge.default")
          (unless (stringp value) (ngit--die "fatal: missing value for 'merge.default'"))
          (setq default value))
         ((and last (> last 5))
          (let* ((name (substring key 6 last))
                 (var (substring key (1+ last)))
                 (driver (or (assoc name drivers)
                             (car (push (list name nil nil) drivers)))))
            (when (member var '("driver" "recursive"))
              (unless (stringp value) (ngit--die "fatal: missing value for '%s'" key))
              (setcar (nthcdr (if (string= var "driver") 1 2) driver) value)))))))
    (cons default (nreverse drivers))))

(defun ngit-ll-merge--find (config attr)
  "The driver for merge attribute value ATTR given CONFIG from
`ngit-ll-merge--user-drivers': `text', `union', `binary' or a user entry."
  (let ((name (cond ((eq attr 'set) nil)
                    ((eq attr 'unset) nil)
                    ((or (null attr) (eq attr 'unspecified)) (car config))
                    (t attr))))
    (cond
     ((eq attr 'set) 'text)
     ((eq attr 'unset) 'binary)
     ((null name) 'text)
     ((assoc name (cdr config)))
     ((string= name "binary") 'binary)
     ((string= name "union") 'union)
     (t 'text))))

;;;; The user's program (ll_ext_merge)

(defun ngit-ll-merge--sq (string)
  "STRING quoted for the shell as sq_quote_buf does."
  (concat "'" (replace-regexp-in-string "\\(['!]\\)" "'\\\\\\1'" (or string "")) "'"))

(defun ngit-ll-merge--temp (top data)
  "Write DATA to a fresh .merge_file_XXXXXX below TOP; return its name."
  (let ((chars "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")
        (name nil))
    (while (or (null name) (file-exists-p (expand-file-name name top))
               (file-symlink-p (expand-file-name name top)))
      (setq name (concat ".merge_file_"
                         (apply #'string (mapcar (lambda (_) (aref chars (random 62)))
                                                 (make-list 6 0))))))
    (let ((file (expand-file-name name top)))
      (ngit-write-file file data t nil #o600))
    name))

(defun ngit-ll-merge--expand (format temps marker path labels)
  "Expand the driver command FORMAT as ll_ext_merge does."
  (let ((out nil) (i 0) (n (length format)))
    (while (< i n)
      (let ((c (aref format i)))
        (if (or (/= c ?%) (= (1+ i) n))
            (progn (push (string c) out) (setq i (1+ i)))
          (let ((d (aref format (1+ i))))
            (setq i (+ i 2))
            (pcase d
              (?% (push "%" out))
              (?O (push (nth 0 temps) out))
              (?A (push (nth 1 temps) out))
              (?B (push (nth 2 temps) out))
              (?L (push (number-to-string marker) out))
              (?P (push (ngit-ll-merge--sq path) out))
              (?S (push (ngit-ll-merge--sq (nth 0 labels)) out))
              (?X (push (ngit-ll-merge--sq (nth 1 labels)) out))
              (?Y (push (ngit-ll-merge--sq (nth 2 labels)) out))
              (_ (push "%" out) (setq i (1- i))))))))
    (apply #'concat (nreverse out))))

(defun ngit-ll-merge--external (repo driver path base ours theirs labels marker)
  "Run the user's merge DRIVER; return (STATUS . RESULT)."
  (unless (nth 1 driver)
    (ngit--die "fatal: custom merge driver %s lacks command line." (car driver)))
  (when (and (fboundp 'ngit-windows-p) (ngit-windows-p))
    (ngit--die "fatal: running merge driver '%s' is unsupported on Windows" (car driver)))
  (require 'ngit-diff-helper)
  (require 'ngit-write)
  (let* ((top (file-name-as-directory
               (expand-file-name (or (ngit-repo-toplevel repo)
                                     ngit--invocation-directory default-directory))))
         temps)
    (unwind-protect
        (progn
          (dolist (data (list base ours theirs))
            (push (ngit-ll-merge--temp top data) temps))
          (setq temps (nreverse temps))
          (let* ((command (ngit-ll-merge--expand (nth 1 driver) temps marker path labels))
                 (run (ngit-diff-helper--run repo command nil))
                 (status (car run))
                 (target (expand-file-name (nth 1 temps) top))
                 (result (and (file-regular-p target) (ngit--read-file target))))
            (unless (equal (cdr run) "") (ngit--emit (cdr run)))
            (cons (cond ((eql status 0) 'ok)
                        ((or (null status) (<= status 128)) 'conflict)
                        (t 'error))
                  result)))
      (dolist (temp temps)
        (condition-case nil
            (delete-file (expand-file-name temp top))
          (file-error nil))))))

;;;; Entry point (ll_merge)

(defun ngit-ll-merge (repo path base ours theirs labels &rest options)
  "Merge BASE, OURS and THEIRS for PATH as Git's ll_merge does.
LABELS is (ANCESTOR OURS THEIRS); an element may be nil.  OPTIONS:
:favor `ours'/`theirs'/`union' (the -X or apply variant), :virtual for
the inner merge of a recursive merge, :extra-marker added to the marker
width, and :style `merge'/`diff3'/`zdiff3' (nil reads
merge.conflictStyle).
Return (STATUS . RESULT): STATUS is `ok', `conflict', `binary' (a binary
conflict, RESULT being OURS) or `error'; RESULT is nil when the user's
program left no result."
  (let* ((attrs (ngit-attrs repo path '("merge" "conflict-marker-size")))
         (attr (let ((v (cdr (assoc "merge" attrs)))) (if (eq v 'unspecified) nil v)))
         (size (cdr (assoc "conflict-marker-size" attrs)))
         (marker (let ((n (and (stringp size) (string-to-number size))))
                   (if (and n (> n 0)) n 7)))
         (config (and (or (stringp attr) (null attr)) (ngit-ll-merge--user-drivers repo)))
         (driver (ngit-ll-merge--find config attr))
         (favor (plist-get options :favor))
         (virtual (plist-get options :virtual)))
    (when (eq ngit-merge-renormalize t)
      (setq base (ngit-merge-normalize-input repo path base)
            ours (ngit-merge-normalize-input repo path ours)
            theirs (ngit-merge-normalize-input repo path theirs)))
    (when (and virtual (consp driver) (nth 2 driver))
      (setq driver (ngit-ll-merge--find config (nth 2 driver))))
    (setq marker (+ marker (or (plist-get options :extra-marker) 0)))
    (if (consp driver)
        (ngit-ll-merge--external repo driver path base ours theirs labels marker)
      (if (or (eq driver 'binary)
              (ngit-ll-merge--binary-p base) (ngit-ll-merge--binary-p ours)
              (ngit-ll-merge--binary-p theirs))
          (cond (virtual (cons 'ok base))
                ((eq favor 'ours) (cons 'ok ours))
                ((eq favor 'theirs) (cons 'ok theirs))
                (t (cons 'binary ours)))
        (let* ((style (or (plist-get options :style)
                          (let ((s (ngit-config-get repo "merge.conflictstyle")))
                            (cond ((equal s "diff3") 'diff3)
                                  ((equal s "zdiff3") 'zdiff3)
                                  (t 'merge)))))
               (merged (ngit-merge-file
                        base ours theirs :labels labels :style style :level 2
                        :favor (cond ((eq driver 'union) 'union)
                                     ((and (not virtual) (memq favor '(ours theirs union))) favor)
                                     (t 'none))
                        :marker-size marker)))
          (cons (if (> (cdr merged) 0) 'conflict 'ok) (car merged)))))))

(provide 'ngit-merge-driver)

;;; ngit-merge-driver.el ends here
