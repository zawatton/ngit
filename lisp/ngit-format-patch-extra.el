;;; ngit-format-patch-extra.el --- Rare format-patch output modes -*- lexical-binding: t; -*-

;;; Commentary:

;; Empty commits, notes, --no-stat and explicit diff formats need the extended
;; mail body renderer. The ordinary format-patch path stays in ngit-format-patch.

;;; Code:

(declare-function ngit--color-log-diff "ngit-log" (diff))
(declare-function ngit-diff--emit-dirstat "ngit-diff-stat" (repo changes))
(declare-function ngit-diff--emit-stats "ngit-diff-stat" (repo changes formats &optional context))
(declare-function ngit-diff-stat--counts-separator-p "ngit-diff-stat" (repo formats))
(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit--emit-patch "ngit-diff" (repo c ctx &optional reverse))
(declare-function ngit--stat-entries "ngit-log" (repo changes))
(declare-function ngit--emit-stat "ngit-log" (entries))
(declare-function ngit--emit-summary "ngit-log" (changes))

;; Special variables bound or read here; without these the let-bindings
;; below would be lexical and the renderers would not see them.
(defvar ngit-patch--reverse)
(defvar ngit-patch--boundary)
(defvar ngit-patch--part-mark)
(defvar ngit-diff--mark-blank-eof)
(defvar ngit--pp-color)
(defvar ngit-diff-stat--dirstat)
(defvar ngit-patch--context)
(defvar ngit-diff-stat--name-width)
(defvar ngit-diff-stat--graph-width)
(defvar ngit--stat-width-fixed)
(defvar ngit-patch--color)
(defvar ngit-patch--diff-formats)
(defvar ngit-patch--explicit-diff-format)
(defvar ngit-patch--no-stat)
(defvar ngit-patch--moved-settings)
(defvar ngit-patch--moved-palette)
(defvar ngit-diff--word-diff-mode)
(defvar ngit-diff-format--moved)
(declare-function ngit-patch--collect-diff "ngit-format-patch" (emit))

(defun ngit-patch--mail-extra-diff (repo changes note)
  "Emit the non-default diff body for format-patch, including NOTE."
    ;; log-tree.c:show_log emits this separator only when a diff or an
    ;; explicitly requested diff summary exists.
    (when (or changes ngit-patch--explicit-diff-format note)
      ;; Only the diff output is colored, never the headers, the message or
      ;; the signature.
      (let* ((ngit--pp-color ngit-patch--color)
           (ngit-diff--mark-blank-eof ngit-patch--color)
           (_options (when ngit-patch--color (require 'ngit-diff-options))))
        (if (not ngit-patch--explicit-diff-format)
            ;; Preserve the baseline accumulator layout for the common path.
            (let* ((diff (ngit-patch--collect-diff
                          (lambda ()
                           (unless ngit-patch--no-stat
                             (let ((entries (ngit--stat-entries repo changes))
                                   (ngit--stat-width-fixed 72))
                               (ngit--emit-stat entries)
                               (ngit--emit-summary changes)))
                           (when changes
                             (ngit--emit "\n" (if (and ngit-patch--boundary (not ngit-patch--no-stat))
                                                  ngit-patch--part-mark "")))
                           (dolist (change changes)
                             (ngit--emit-patch repo change (if (boundp 'ngit-patch--context) ngit-patch--context 3)
                                               ngit-patch--reverse))))))
            (ngit--emit (if (or note (not ngit-patch--no-stat)) "---\n" "")
                        note
                        (if (and note changes) "\n" "")
                          (let ((diff (if (and note ngit-patch--no-stat
                                               (string-prefix-p "\n" diff))
                                          (substring diff 1) diff)))
                            (if ngit-patch--color
                              (ngit-patch--color-moved-output diff repo)
                              diff))))
            (let* ((stats (ngit-patch--collect-diff
                           (lambda ()
                          (when (or (memq 'stat ngit-patch--diff-formats)
                                    (memq 'numstat ngit-patch--diff-formats)
                                    (memq 'shortstat ngit-patch--diff-formats)
                                    (memq 'dirstat ngit-patch--diff-formats))
                            (require 'ngit-diff-stat)
                            ;; cmd_format_patch never calls init_diffstat_widths:
                            ;; widths left 0 ignore diff.statNameWidth and
                            ;; diff.statGraphWidth.
                            (let ((ngit-diff-stat--name-width (or ngit-diff-stat--name-width 0))
                                  (ngit-diff-stat--graph-width (or ngit-diff-stat--graph-width 0)))
                              (ngit-diff--emit-stats repo changes ngit-patch--diff-formats)))
                          (when (and (memq 'summary ngit-patch--diff-formats)
                                     (seq-find (lambda (c) (or (memq (aref c 1) '(?A ?D ?R ?C))
                                                               (/= (aref c 2) (aref c 4))))
                                               changes))
                            (ngit--emit-summary changes)))))
                 (patch (ngit-patch--collect-diff
                         (lambda ()
                          (dolist (change changes) (ngit--emit-patch repo change (if (boundp 'ngit-patch--context) ngit-patch--context 3)
                                               ngit-patch--reverse)))))
                 (part (if (and ngit-patch--boundary changes) ngit-patch--part-mark ""))
                 (diff (cond
                        ((and (memq 'dirstat ngit-patch--diff-formats)
                              (not (memq 'stat ngit-patch--diff-formats)))
                         ;; The dirstat summary is separated from the patch
                         ;; even when an explicit cutoff leaves no rows.
                         (if (and (null changes) (string-empty-p stats))
                             patch
                           (concat "\n" stats
                                   ;; diff.c:diff_flush counts a separator after
                                   ;; numstat, shortstat, dirstat by lines, or a
                                   ;; non-empty summary.
                                   (if (or (ngit-diff-stat--counts-separator-p
                                            repo ngit-patch--diff-formats)
                                           (and (memq 'summary ngit-patch--diff-formats)
                                                (seq-find (lambda (c) (or (memq (aref c 1) '(?A ?D ?R ?C))
                                                                          (/= (aref c 2) (aref c 4))))
                                                          changes)))
                                       (concat "\n" part) "")
                                   patch)))
                        ((string-empty-p stats)
                         ;; log-tree.c:log_tree_diff_flush preserves the
                         ;; requested summary section even when this commit
                         ;; has no summary rows.
                         (if (and changes (memq 'summary ngit-patch--diff-formats)
                                  (not (memq 'stat ngit-patch--diff-formats)))
                             (concat "\n" patch)
                           patch))
                        (t (concat (if (memq 'stat ngit-patch--diff-formats)
                                       "---\n" "\n")
                                   stats "\n" part patch)))))
            (ngit--emit (if note
                            (let ((body (if (string-prefix-p "---\n" diff)
                                            (substring diff 4)
                                          (if (string-prefix-p "\n" diff)
                                              (substring diff 1) diff))))
                              (concat "---\n" note (if changes "\n" "")
                                      (if ngit-patch--color
                                          (ngit-patch--color-moved-output body repo)
                                        body)))
                          (if ngit-patch--color
                            (ngit-patch--color-moved-output diff repo)
                          diff)))))))
)

(defun ngit-patch--color-moved-output (diff repo)
  "Color the complete DIFF, moved lines included."
  (let ((ngit-diff-format--moved
         (and (car ngit-patch--moved-settings)
              (not ngit-diff--word-diff-mode)
              (list (car ngit-patch--moved-settings) (cdr ngit-patch--moved-settings)
                    ngit-patch--moved-palette repo))))
    (ngit--color-log-diff diff)))

(provide 'ngit-format-patch-extra)
;;; ngit-format-patch-extra.el ends here
