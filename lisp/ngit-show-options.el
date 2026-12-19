;;; ngit-show-options.el --- lazy show-specific diff and output options -*- lexical-binding: t; -*-

;;; Commentary:

;; Show's option and output-file support is loaded only when an option or
;; output file is used, keeping the no-argument commit display path small.

;;; Code:

(declare-function ngit-attrs "ngit-match" (repo path names))
(declare-function ngit-config-get "ngit-config" (repo key))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit-read-object "ngit-store" (repo bin))
(declare-function ngit-unhex "ngit-store" (hex))

(declare-function ngit--show-object "ngit-show")
(declare-function ngit-history-output-write-file "ngit-history-output")

(defvar ngit--out)
(defvar ngit-diff--textconv)
(declare-function ngit-diff--conversion "ngit-diff" (repo path mode))
(declare-function ngit-diff-helper-convert "ngit-diff-helper"
                  (repo conversion path mode data bin &optional worktree))
(defvar ngit--log-show-state)

(defun ngit-show-options-blob-text (repo name data)
  "DATA of the blob NAME, COMMIT:PATH, as `show --textconv' prints it."
  (let* ((colon (string-search ":" name))
         (path (and colon (substring name (1+ colon))))
         (conversion
          (and path (progn (require 'ngit-diff)
                           (let ((ngit-diff--textconv t))
                             (ngit-diff--conversion repo path #o100644))))))
    (if conversion
        (ngit-diff-helper-convert repo conversion path #o100644 data nil)
      data)))

(defun ngit-show-options--strip-output-options (args)
  "Return ARGS without output-file controls, retaining their other order."
  (let ((rest nil) (end nil))
    (while args
      (let ((arg (pop args)))
        (cond
         (end (push arg rest))
         ((equal arg "--") (setq end t) (push arg rest))
         ((string-prefix-p "--output=" arg))
         ((equal arg "--output") (when args (pop args)))
         (t (push arg rest)))))
    (nreverse rest)))

(defun ngit-show-options--render-objects (repo entries opts paths tag-format date-mode output-file)
  "Render no-walk ENTRIES with output-file-specific routing."
  (require 'ngit-history-output)
  (ngit-history-output-write-file output-file "")
  (let ((file-output "") (status 0) (pending-separators 0))
    (dolist (entry entries)
      (when (= status 0)
        (let* ((hex (car entry))
               (obj (ngit-read-object repo (ngit-unhex hex)))
               (kind (car obj)))
          (when (memq kind '(tree tag))
            ;; show_log's separator is putchar(stdout), while the object
            ;; body is written through diffopt.file.  Defer separators until
            ;; after all object bodies so they follow any raw blob bytes.
            (when (aref ngit--log-show-state 0)
              (setq pending-separators (1+ pending-separators))
              (aset ngit--log-show-state 0 nil)))
          (if (eq kind 'blob)
              (let ((result (ngit--show-object repo hex (cdr entry) opts paths tag-format date-mode)))
                (when (numberp result) (setq status result)))
            (let ((ngit--out nil)
                  (show-opts (ngit-show-options--strip-output-options opts)))
              (let ((result (ngit--show-object repo hex (cdr entry) show-opts paths tag-format date-mode)))
                (when (numberp result) (setq status result)))
              (setq file-output
                    (concat file-output (apply #'concat (nreverse ngit--out)))))
            ))))
    (when (> pending-separators 0)
      (ngit--emit (make-string pending-separators ?\n)))
    (ngit-history-output-write-file output-file file-output)
    status))

(provide 'ngit-show-options)

;;; ngit-show-options.el ends here
