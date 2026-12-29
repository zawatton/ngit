;;; ngit-patch-options.el --- Extended apply output helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Cold path helpers for git-apply filters and numeric reports.  Loaded only
;; when one of these extended options is used.

;;; Code:

(defvar ngit-patch--allow-overlap)
(defvar ngit-patch--context-min)
(declare-function ngit-patch--find-hunk "ngit-patch")

(defun ngit-patch--recount-data (data)
  "Return DATA with unified hunk counts recalculated from each body.
This follows apply.c's recount_diff boundary at the next hunk header."
  (let ((lines (split-string data "\n" nil)) out)
    (while lines
      (let ((line (pop lines)))
        (if (not (string-match
                  "\\`\\(@@ -\\)\\([0-9]+\\)\\(?:,[0-9]+\\)?\\( +\\+\\)\\([0-9]+\\)\\(?:,[0-9]+\\)?\\( @@.*\\)\\'" line))
            (push line out)
          (let ((prefix (match-string 1 line)) (old-start (match-string 2 line))
                (separator (match-string 3 line)) (new-start (match-string 4 line))
                (suffix (match-string 5 line)) (old 0) (new 0) body-lines)
            (while (and lines (not (string-prefix-p "@@ -" (car lines)))
                        (not (string-prefix-p "diff --git " (car lines))))
              (let* ((body-line (pop lines))
                     (kind (and (> (length body-line) 0) (aref body-line 0))))
                (push body-line body-lines)
                (when (memq kind '(?\s ?- ?+))
                  (unless (= kind ?+) (setq old (1+ old)))
                  (unless (= kind ?-) (setq new (1+ new))))))
            (push (concat prefix old-start
                          (if (= old 1) "" (concat "," (number-to-string old)))
                          separator new-start
                          (if (= new 1) "" (concat "," (number-to-string new)))
                          suffix) out)
            (dolist (body-line (nreverse body-lines))
              (push body-line out))))))
    (mapconcat #'identity (nreverse out) "\n")))

(defun ngit-patch--find-hunk-flex (source expected body reverse beginning ending count patched)
  "Find a hunk, reducing outer context only after a strict search fails.
Return a vector of the match, adjusted body, old-line count, expected line,
and numbers of removed leading and trailing context lines."
  ;; Git apply.c's apply_one_fragment first searches strictly, then trims
  ;; outer context while preserving the remaining preimage and postimage.
  (let* ((work (append body nil)) (want-count count)
         (leading 0) (trailing 0) (trim-left 0) (trim-right 0) found)
    (when (and ngit-patch--allow-overlap beginning ending
               (/= (- (length source) count) 0))
      (setq beginning nil))
    (while (and (< leading (length work)) (= (aref (nth leading work) 0) ?\s))
      (setq leading (1+ leading)))
    (while (and (< trailing (length work))
                (= (aref (nth (- (length work) trailing 1) work) 0) ?\s))
      (setq trailing (1+ trailing)))
    (setq found (ngit-patch--find-hunk
                 source expected work reverse beginning ending want-count patched))
    ;; A hunk without context to spare stays bound to the ends of the file.
    (unless (or found (and (<= leading ngit-patch--context-min)
                           (<= trailing ngit-patch--context-min)))
      (setq found (ngit-patch--find-hunk source expected work reverse nil nil
                                         want-count patched)))
    (while (and (not found)
                (or (> leading ngit-patch--context-min)
                    (> trailing ngit-patch--context-min)))
      (when (>= leading trailing)
        (setq work (cdr work) leading (1- leading) trim-left (1+ trim-left)
              expected (1- expected) want-count (1- want-count)))
      (when (> trailing leading)
        (setq work (butlast work) trailing (1- trailing) trim-right (1+ trim-right)
              want-count (1- want-count)))
      (setq found (ngit-patch--find-hunk source expected work reverse nil nil
                                         want-count patched)))
    (vector found work want-count expected trim-left trim-right)))

(defun ngit-patch--apply-filter (patches filters)
  "Filter PATCHES using ordered apply FILTERS (include/exclude pairs)."
  (if (null filters) patches
    (seq-filter
     (lambda (patch)
       (unless (fboundp 'ngit-wildmatch) (require 'ngit-match))
       (let ((path (or (plist-get patch :new) (plist-get patch :old)))
             (selected (not (seq-some #'car filters))))
         (catch 'matched
           (dolist (filter filters)
             (when (and path (ngit-wildmatch (cdr filter) path))
               (setq selected (car filter))
               (throw 'matched selected)))
         selected)))
     patches)))

(defun ngit-patch--apply-numstat (patches reverse nul)
  "Emit apply --numstat records for PATCHES."
  (dolist (patch patches)
    (let ((adds 0) (dels 0))
      (dolist (h (plist-get patch :hunks))
        (dolist (line (aref h 4))
          (let ((kind (aref line 0)))
            (when reverse (setq kind (cond ((= kind ?+) ?-) ((= kind ?-) ?+) (t kind))))
            (cond ((= kind ?+) (setq adds (1+ adds)))
                  ((= kind ?-) (setq dels (1+ dels)))))))
      (let ((path (or (plist-get patch (if reverse :old :new))
                      (plist-get patch (if reverse :new :old)))))
        (if nul
            (ngit--emit (format "%s\t%s\t%s\0"
                                (if (plist-get patch :binary) "-" (number-to-string adds))
                                (if (plist-get patch :binary) "-" (number-to-string dels)) path))
          (ngit--emit (format "%s\t%s\t%s\n"
                             (if (plist-get patch :binary) "-" (number-to-string adds))
                             (if (plist-get patch :binary) "-" (number-to-string dels))
                             (ngit-quote-path path))))))))

(defun ngit-patch--apply-summary-rename-copy (kind old new score)
  "Emit KIND summary for OLD and NEW with Git's common-directory elision."
  ;; Git apply.c's summary_patch_list prints rename/copy names and score.
  (let ((i 0) (limit (min (length old) (length new))) slash)
    (while (and (< i limit) (= (aref old i) (aref new i)))
      (when (= (aref old i) ?/) (setq slash (1+ i)))
      (setq i (1+ i)))
    (if slash
        (ngit--emit " " kind " " (substring old 0 slash) "{"
                    (substring old slash) " => " (substring new slash) "} ("
                    (number-to-string score) "%)\n")
      (ngit--emit " " kind " " old " => " new " (" (number-to-string score) "%)\n"))))

(defun ngit-patch--apply-summary (patches reverse checked)
  "Emit the file summary for PATCHES.
CHECKED tells that they were compared with the files, which gives a file
that comes back in REVERSE a mode."
  ;; Match the metadata cases emitted by Git apply.c's summary_patch_list.
  (dolist (patch patches)
    (let ((old (plist-get patch (if reverse :new :old)))
          (new (plist-get patch (if reverse :old :new)))
          (old-mode (plist-get patch (if reverse :new-mode :old-mode)))
          (new-mode (cond ((not reverse) (plist-get patch :new-mode))
                          ;; reverse_patches does not swap an unset mode.
                          ((/= (or (plist-get patch :new-mode) 0) 0) (plist-get patch :old-mode))
                          (checked #o100644))))
      (cond ((null old)
             ;; A plain diff names no mode; checking the patch finds one.
             (if (and new-mode (/= new-mode 0) (or checked (plist-get patch :git)))
                 (ngit--emit " create mode " (ngit--octal6 new-mode) " " new "\n")
               (ngit--emit " create " new "\n")))
            ((null new)
             (if (and old-mode (/= old-mode 0) (or checked (plist-get patch :git)))
                 (ngit--emit " delete mode " (ngit--octal6 old-mode) " " old "\n")
               (ngit--emit " delete " old "\n")))
            ((plist-get patch :copy)
             (ngit-patch--apply-summary-rename-copy
              "copy" old new (or (plist-get patch :score) 0))
             (when (plist-get patch :mode-change)
               (ngit--emit " mode change " (ngit--octal6 old-mode) " => "
                           (ngit--octal6 new-mode) "\n")))
            ((plist-get patch :rename)
             (ngit-patch--apply-summary-rename-copy
              "rename" old new (or (plist-get patch :score) 0))
             (when (plist-get patch :mode-change)
               (ngit--emit " mode change " (ngit--octal6 old-mode) " => "
                           (ngit--octal6 new-mode) "\n")))
            ((and (plist-get patch :score) (> (plist-get patch :score) 0))
             (ngit--emit " rewrite " new " ("
                         (number-to-string (plist-get patch :score)) "%)\n")
             (when (plist-get patch :mode-change)
               (ngit--emit " mode change " (ngit--octal6 old-mode) " => "
                           (ngit--octal6 new-mode) "\n")))
            ((plist-get patch :mode-change)
             (ngit--emit " mode change " (ngit--octal6 old-mode) " => "
                         (ngit--octal6 new-mode) " " new "\n"))))))

(provide 'ngit-patch-options)
;;; ngit-patch-options.el ends here
