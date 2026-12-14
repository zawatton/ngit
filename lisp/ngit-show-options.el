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
(defvar ngit--log-show-state)

(defun ngit-show-options--check-blob-textconv (repo name)
  "Reject configured textconv for raw blob NAME, when unsupported."
  (let* ((colon (string-search ":" name))
         (path (and colon (substring name (1+ colon)))))
    (when path
      (require 'ngit-match)
      (let* ((driver (cdr (assoc "diff" (ngit-attrs repo path '("diff")))))
             (key (and (stringp driver)
                       (concat "diff." driver ".textconv"))))
        (when (and key (ngit-config-get repo key))
          (ngit--die "unsupported diff option --textconv"))))))

(defun ngit-show-options--diff-format-option-p (arg)
  "Whether ARG selects a diff output format for show's default-patch rule."
  (or (member arg '("-p" "-u" "--patch" "-s" "--no-patch" "-q" "--quiet"
                    "--raw" "--patch-with-raw" "--stat" "--shortstat" "--numstat"
                    "--name-only" "--name-status" "--summary" "--check"
                    "--compact-summary" "--dirstat" "--dirstat-by-file"
                    "--cumulative" "--stat-width" "--stat-name-width"
                    "--stat-graph-width" "--stat-count"))
      (seq-some (lambda (prefix) (string-prefix-p prefix arg))
                '("--stat=" "--stat-width=" "--stat-name-width="
                  "--stat-graph-width=" "--stat-count=" "--dirstat="))))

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
