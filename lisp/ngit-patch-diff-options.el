;;; ngit-patch-diff-options.el --- lazy format-patch diff options -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit--die "ngit-cli" (fmt &rest args))

(require 'ngit-diff-format)
(defvar ngit-patch--no-stat)

(declare-function ngit--cmd-format-patch-impl "ngit-format-patch")
(declare-function ngit--config-boolean-value "ngit-config")
(declare-function ngit--copy-harder-sources "ngit-diff")
(declare-function ngit--diffcore-apply-options "ngit-diff")
(declare-function ngit-diffcore-rename "ngit-rename")
(declare-function ngit--parse-rename-score "ngit-diff")

(defvar ngit-diff--check)
(defvar ngit-diff--filter)
(defvar ngit-diff--force-text)
(defvar ngit-diff--function-context)
(defvar ngit-diff--inter-hunk-context)
(defvar ngit-diff--irreversible-delete)
(defvar ngit-diff--ita-visible)
(defvar ngit-diff--pickaxe)
(defvar ngit-diff--pickaxe-all)
(defvar ngit-diff--pickaxe-regex)
(defvar ngit-diff--rename-empty)
(defvar ngit-patch--detect)
(defvar ngit-patch--rename-minimum)
(defvar ngit-patch--copies-harder)
(defvar ngit-diff--rotate-to)
(defvar ngit-diff--skip-to)
(defvar ngit-diff--ws-error-highlight)
(defvar ngit-diff--ext-diff)
(defvar ngit-diff--textconv)
(defvar ngit-diff-format--src-prefix)
(defvar ngit-diff-format--dst-prefix)
(defvar ngit-diff-format--line-prefix)
(defvar ngit-diff-format--indicator-new)
(defvar ngit-diff-format--indicator-old)
(defvar ngit-diff-format--indicator-context)
(defvar ngit-diff-stat--width)
(defvar ngit-diff-stat--name-width)
(defvar ngit-diff-stat--graph-width)
(defvar ngit-diff-stat--count)
(defvar ngit-diff-stat--compact-summary)
(defvar ngit-diff-stat--dirstat)
(defvar ngit-diff-stat--dirstat-cumulative)
(defvar ngit-patch--diff-formats)
(defvar ngit-patch--explicit-diff-format)
(defvar ngit-patch--color)
(defvar ngit-xdiff-ignore-regexes)
(defvar ngit-diff--word-diff-mode)
(defvar ngit-diff--word-diff-regex)
(defvar ngit-diff--color-moved-mode)
(defvar ngit-diff--color-moved-ws)
(defvar ngit-xdiff-algorithm)
(defvar ngit-xdiff-anchors)
(defvar ngit-xdiff-indent-heuristic)
(defvar ngit--out)
(defvar ngit--ld-formats)

(defun ngit-patch-diff-options--option-p (arg)
  "Whether ARG belongs to the format-patch diff option family."
  (or (member arg '("--src-prefix" "--dst-prefix" "--line-prefix"
                    "--no-prefix" "--default-prefix"
                    "--output-indicator-new" "--output-indicator-old"
                    "--output-indicator-context" "-W" "-D" "-a"
                    "--function-context" "--no-function-context"
                    "--irreversible-delete" "--text" "--no-text"
                    "--ext-diff" "--no-ext-diff" "--textconv" "--no-textconv"
                    "--pickaxe-regex" "--pickaxe-all" "--ita-visible-in-index"
                    "--ita-invisible-in-index" "--rename-empty" "--no-rename-empty"
                    "--submodule" "--check" "--ws-error-highlight" "--diff-filter"
                    "--rotate-to" "--skip-to" "--inter-hunk-context"
                    "-S" "-G" "--pickaxe-string" "--find-object"
                    "--stat" "--no-stat" "--numstat" "--summary" "--stat-width" "--stat-name-width"
                    "--stat-graph-width" "--stat-count" "--dirstat" "--shortstat"
                    "--dirstat-by-file" "--cumulative" "--compact-summary"
                    "--no-compact-summary" "-M" "--find-renames"
                    "--no-renames" "-C" "--find-copies"
                    "--find-copies-harder" "-p"))
      (and (> (length arg) 2)
           (member (substring arg 0 2) '("-M" "-C")))
      (seq-some (lambda (prefix) (string-prefix-p prefix arg))
                '("--src-prefix=" "--dst-prefix=" "--line-prefix="
                  "--output-indicator-new=" "--output-indicator-old="
                  "--output-indicator-context=" "--inter-hunk-context="
                  "--submodule=" "--ws-error-highlight=" "--diff-filter="
                  "--rotate-to=" "--skip-to=" "--pickaxe-string="
                  "--find-object=" "--stat=" "--stat-width="
                  "--stat-name-width=" "--stat-graph-width="
                  "--stat-count=" "--dirstat=" "--find-renames="
                  "--find-copies="))
      (and (> (length arg) 2)
           (member (substring arg 0 2) '("-S" "-G")))))

(defun ngit-patch-diff-options--config-detect (entries)
  "diff.renames from config ENTRIES as git_config_rename reads it."
  (let ((found nil))
    (while entries
      (when (string= (car (car entries)) "diff.renames") (setq found (car entries)))
      (setq entries (cdr entries)))
    (cond ((null found) 'rename)
          ((and (stringp (cdr found)) (member (downcase (cdr found)) '("copy" "copies")))
           'copy)
          ((ngit--config-boolean-value (cdr found) "diff.renames") 'rename))))

(defun ngit-patch-diff-options--detect-changes (repo raw old items)
  "Apply format-patch's rename or copy detection to RAW changes from OLD."
  (cond
   (ngit-patch--copies-harder
    (ngit--diffcore-apply-options
     repo raw t ngit-patch--rename-minimum 2
     (and old (ngit--copy-harder-sources repo old raw items)) nil))
   ((eq ngit-patch--detect 'rename)
    (ngit-diffcore-rename repo raw nil ngit-patch--rename-minimum))
   ((eq ngit-patch--detect 'copy)
    (ngit--diffcore-apply-options repo raw t ngit-patch--rename-minimum 1 nil nil))
   (t raw)))

(defun ngit-patch-diff-options--score (arg)
  "The rename score of -M/-C ARG (parse_rename_score), nil when absent."
  (let ((value (cond ((string-match "\\`--find-\\(?:renames\\|copies\\)=" arg)
                      (substring arg (match-end 0)))
                     ((string-match "\\`-[MC]" arg) (substring arg 2)))))
    (and value (not (string= value "")) (ngit--parse-rename-score value))))

(defun ngit-patch-diff-options--parse (arg args)
  "Parse format-patch diff ARG and return the option result pair."
  (cond
   ;; diff.c: rename options apply in argv order; -M and -C also reset the
   ;; score.  diff_opt_find_copies: a second -C (or -C after
   ;; diff.renames=copies) means --find-copies-harder.
   ((or (member arg '("-M" "--find-renames"))
        (string-prefix-p "-M" arg) (string-prefix-p "--find-renames=" arg))
    (setq ngit-patch--detect 'rename
          ngit-patch--rename-minimum (ngit-patch-diff-options--score arg))
    (cons t args))
   ((string= arg "--no-renames") (setq ngit-patch--detect nil) (cons t args))
   ((string= arg "--find-copies-harder") (setq ngit-patch--copies-harder t) (cons t args))
   ((or (member arg '("-C" "--find-copies"))
        (string-prefix-p "-C" arg) (string-prefix-p "--find-copies=" arg))
    (when (eq ngit-patch--detect 'copy) (setq ngit-patch--copies-harder t))
    (setq ngit-patch--detect 'copy
          ngit-patch--rename-minimum (ngit-patch-diff-options--score arg))
    (cons t args))
   ;; builtin/log.c: format-patch documents -p as a synonym of --no-stat
   ;; (both set DIFF_FORMAT_PATCH, which drops the default diffstat).
   ((member arg '("-p" "--no-stat"))
    (setq ngit-patch--no-stat t)
    (cons t args))
   ((ngit-diff-format--shared-option-p arg)
    (when (string= arg "--check")
      (ngit--die "fatal: --check does not make sense"))
    (let ((parsed (ngit-diff-format--parse-shared-option
                   "format-patch" arg args nil)))
      (cons t (car parsed))))
   ((or (member arg '("--src-prefix" "--dst-prefix" "--line-prefix"
                      "--no-prefix" "--default-prefix"
                      "--output-indicator-new" "--output-indicator-old"
                      "--output-indicator-context"))
        (string-prefix-p "--src-prefix=" arg)
        (string-prefix-p "--dst-prefix=" arg)
        (string-prefix-p "--line-prefix=" arg)
        (string-prefix-p "--output-indicator-new=" arg)
        (string-prefix-p "--output-indicator-old=" arg)
        (string-prefix-p "--output-indicator-context=" arg))
    (cons t (ngit-diff-format--parse-option "format-patch" arg args)))
   (t
    (let ((parsed (ngit-diff-format--parse-stat-option
                   arg args ngit-patch--diff-formats "format-patch")))
      (when (cdr parsed)
        (setq ngit-patch--explicit-diff-format t))
      (setq ngit-patch--diff-formats (cdr parsed)
            ngit-diff-stat--dirstat-cumulative
            (or ngit-diff-stat--dirstat-cumulative
                (memq 'dirstat (cdr parsed))))
      (cons t (car parsed))))))

(defun ngit-patch-diff-options--run (repo args)
  "Run format-patch with isolated diff state and output capture."
  (let ((ngit-diff--check nil) (ngit-diff--filter nil)
        (ngit-diff--force-text nil) (ngit-diff--function-context nil)
        (ngit-diff--inter-hunk-context 0) (ngit-diff--irreversible-delete nil)
        (ngit-diff--ita-visible nil) (ngit-diff--pickaxe nil)
        (ngit-diff--pickaxe-all nil) (ngit-diff--pickaxe-regex nil)
        (ngit-diff--rename-empty t) (ngit-diff--rotate-to nil)
        (ngit-diff--skip-to nil) (ngit-diff--ws-error-highlight nil)
        (ngit-diff--ext-diff nil) (ngit-diff--textconv nil)
        (ngit-diff-format--src-prefix nil) (ngit-diff-format--dst-prefix nil)
        (ngit-diff-format--line-prefix "")
        (ngit-diff-format--indicator-new nil) (ngit-diff-format--indicator-old nil)
        (ngit-diff-format--indicator-context nil)
        (ngit-diff-stat--width nil) (ngit-diff-stat--name-width nil)
        (ngit-diff-stat--graph-width nil) (ngit-diff-stat--count nil)
        (ngit-diff-stat--compact-summary nil) (ngit-diff-stat--dirstat nil)
        (ngit-diff-stat--dirstat-cumulative nil)
        (ngit-patch--diff-formats nil) (ngit-patch--explicit-diff-format nil)
        (ngit-patch--no-stat nil)
        (scan args) (end nil) (has-output nil))
    (while (and scan (not end) (not has-output))
      (let ((arg (pop scan)))
        (cond ((equal arg "--") (setq end t))
              ((or (equal arg "--output")
                   (string-prefix-p "--output=" arg))
               (setq has-output t)))))
    (if has-output
        (let ((ngit--out nil)) (ngit--cmd-format-patch-impl repo args))
      (ngit--cmd-format-patch-impl repo args))))

(provide 'ngit-patch-diff-options)

;;; ngit-patch-diff-options.el ends here
