;;; ngit-patch-diff-options.el --- lazy format-patch diff options -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-diff-context-defaults "ngit-diff" (repo))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-config-get "ngit-config" (repo key))
(declare-function ngit-diff-stat--parse-dirstat-option "ngit-diff-stat" (value &optional config))

(require 'ngit-diff-format)
(defvar ngit-patch--no-stat)

(declare-function ngit--cmd-format-patch-impl "ngit-format-patch")
(declare-function ngit--config-boolean-value "ngit-config")
(declare-function ngit--copy-harder-sources "ngit-diff")
(declare-function ngit--diffcore-apply-options "ngit-diff")
(declare-function ngit-diffcore-rename "ngit-rename")
(declare-function ngit--parse-rename-score "ngit-diff")
(declare-function ngit-repo-toplevel "ngit-store")
(declare-function ngit-paths-prefix "ngit-paths")
(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit-diff--parse-abbrev "ngit-diff")
(declare-function ngit-xdiff--whitespace-option "ngit-xdiff")
(declare-function ngit--config-boolean-value "ngit-config" (value key &optional environment))
(declare-function ngit-diff--display "ngit-diff")

(defvar ngit-diff--check)
(defvar ngit-diff--filter)
(defvar ngit-diff--abbrev-length)
(defvar ngit-diff--full-index)
(defvar ngit-diff--relative-prefix)
(defvar ngit-xdiff--whitespace-options)
(defvar ngit-patch--context)
(defvar ngit-patch--binary-enabled)
(defvar ngit-patch--relative-active)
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
                    "--full-index" "--no-full-index" "--abbrev" "--no-abbrev"
                    "--binary" "--no-binary" "--relative" "--no-relative"
                    "--unified"
                    "-b" "-w" "--ignore-all-space" "--ignore-space-change"
                    "--ignore-space-at-eol" "--ignore-cr-at-eol" "--ignore-blank-lines"
                    "-S" "-G" "--pickaxe-string" "--find-object"
                    "--stat" "--no-stat" "--numstat" "--summary" "--stat-width" "--stat-name-width"
                    "--stat-graph-width" "--stat-count" "--dirstat" "--shortstat"
                    "--dirstat-by-file" "--cumulative" "--compact-summary"
                    "--no-compact-summary" "-M" "--find-renames"
                    "--no-renames" "-C" "--find-copies"
                    "--find-copies-harder" "-p"))
      (string-prefix-p "-U" arg)
      (string-prefix-p "--unified=" arg)
      (string-prefix-p "--full-index" arg)
      (string-prefix-p "--no-full-index" arg)
      (string-prefix-p "--binary" arg)
      (string-prefix-p "--no-binary" arg)
      (string-prefix-p "--abbrev" arg)
      (string-prefix-p "--no-abbrev" arg)
      (string-prefix-p "--relative" arg)
      (string-prefix-p "--no-relative" arg)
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
      (string-prefix-p "--unified=" arg)
      (string-prefix-p "--abbrev=" arg)
      (string-prefix-p "--relative=" arg)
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

(defun ngit-patch-diff-options--relative-prefix (repo arg)
  "The diff prefix for format-patch --relative ARG in REPO.
diff_opt_relative keeps an explicit <path> verbatim (no slash added, no
\"./\" removed); a bare --relative uses the cwd prefix, as ngit diff does."
  (if (string= arg "--relative")
      (let ((prefix (if (ngit-repo-toplevel repo) (ngit-paths-prefix repo) "")))
        (if (string= prefix "") "" (concat prefix "/")))
    (substring arg 11)))

(defun ngit-patch-diff-options--config-relative (repo value)
  "Apply diff.relative VALUE: on, paths are relative to the cwd prefix."
  (if (ngit--config-boolean-value value "diff.relative")
      (setq ngit-patch--relative-active 'config
            ngit-diff--relative-prefix
            (ngit-patch-diff-options--relative-prefix repo "--relative"))
    (setq ngit-patch--relative-active 'unset
          ngit-diff--relative-prefix "")))

(defun ngit-patch-diff-options--relative-changes (changes)
  "Drop raw CHANGES outside the relative prefix, as diff_change and
diff_addremove do before rename detection."
  (if (or (null ngit-diff--relative-prefix) (string= ngit-diff--relative-prefix ""))
      changes
    (seq-filter (lambda (change)
                  (string-prefix-p ngit-diff--relative-prefix (aref change 0)))
                changes)))

(defun ngit-patch-diff-options--relative-stat-entries (entries)
  "Show stat ENTRIES' paths as strip_prefix does (ngit-diff--display)."
  (if (or (null ngit-diff--relative-prefix) (string= ngit-diff--relative-prefix ""))
      entries
    (mapcar (lambda (entry)
              (let ((copy (copy-sequence entry))
                    (change (copy-sequence (aref entry 0))))
                (aset change 0 (ngit-diff--display (aref change 0)))
                (when (aref change 8)
                  (aset change 8 (ngit-diff--display (aref change 8))))
                (aset copy 0 change)
                copy))
            entries)))

(defun ngit-patch-diff-options--parse (arg args repo)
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
   ;; Git 2.47.3 diff.c:diff_opt_parse sets these on DIFF_OPTIONS; format-patch
   ;; always supplies --binary, so only --no-binary changes the mail body.
   ((or (string-match "\\`-U\\([0-9]+\\)\\'" arg)
        (string-match "\\`--unified=\\([0-9]+\\)\\'" arg))
    (setq ngit-patch--context (string-to-number (match-string 1 arg)))
    (cons t args))
   ;; diff_opt_unified: without a value -U only turns on the patch, which
   ;; format-patch always shows.
   ((member arg '("-U" "--unified")) (cons t args))
   ((string-match-p "\\`\\(?:-U\\|--unified=\\)-[0-9]+\\'" arg)
    (ngit--die "ngit: format-patch: unsupported argument %s" arg))
   ((or (string-prefix-p "-U" arg) (string-prefix-p "--unified=" arg))
    (ngit--die-with 129 "error: --unified expects a numerical value"))
   ((string-prefix-p "--full-index=" arg)
    (ngit--die-with 129 "error: option `full-index' takes no value"))
   ((string-prefix-p "--no-full-index=" arg)
    (ngit--die-with 129 "error: option `no-full-index' takes no value"))
   ((string-prefix-p "--binary=" arg)
    (ngit--die-with 129 "error: option `no-no-binary' takes no value"))
   ((string-prefix-p "--no-binary=" arg)
    (ngit--die-with 129 "error: option `no-binary' takes no value"))
   ((string-prefix-p "--no-abbrev=" arg)
    (ngit--die-with 129 "error: option `no-abbrev' takes no value"))
   ((string-prefix-p "--no-relative=" arg)
    (ngit--die-with 129 "error: option `no-relative' takes no value"))
   ((or (string= arg "--full-index") (string= arg "--no-full-index"))
    (setq ngit-diff--full-index (string= arg "--full-index")) (cons t args))
   ((string= arg "--binary") (setq ngit-patch--binary-enabled t) (cons t args))
   ((string= arg "--no-binary") (setq ngit-patch--binary-enabled nil) (cons t args))
   ((string= arg "--abbrev") (setq ngit-diff--abbrev-length nil) (cons t args))
   ((string= arg "--no-abbrev") (cons t args))
   ((string-prefix-p "--abbrev=" arg)
    (setq ngit-diff--abbrev-length (ngit-diff--parse-abbrev (substring arg 9))) (cons t args))
   ((or (string= arg "--relative") (string-prefix-p "--relative=" arg)
        (string= arg "--no-relative"))
    ;; t or off: given on the command line, so diff.relative is ignored.
    (setq ngit-patch--relative-active (if (string= arg "--no-relative") 'off t)
          ngit-diff--relative-prefix
          (if (string= arg "--no-relative") ""
            (ngit-patch-diff-options--relative-prefix repo arg))) (cons t args))
   ((ngit-xdiff--whitespace-option arg)
    (push (ngit-xdiff--whitespace-option arg) ngit-xdiff--whitespace-options)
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
      (setq ngit-patch--diff-formats (cdr parsed))
      (cons t (car parsed))))))

(defun ngit-patch-diff-options--run (repo args)
  "Run format-patch with isolated diff state and output capture."
  (let ((ngit-diff--check nil) (ngit-diff--filter nil)
        (ngit-diff--full-index nil) (ngit-diff--abbrev-length nil)
        (ngit-diff--relative-prefix "") (ngit-xdiff--whitespace-options nil)
        (ngit-patch--context (car (ngit-diff-context-defaults repo)))
        (ngit-patch--binary-enabled t)
        (ngit-patch--relative-active 'unset)
        (ngit-diff--force-text nil) (ngit-diff--function-context nil)
        (ngit-diff--inter-hunk-context (cdr (ngit-diff-context-defaults repo)))
        (ngit-diff--irreversible-delete nil)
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
        (ngit-diff-stat--compact-summary nil)
        ;; git_diff_ui_config reads diff.dirstat before the command line.
        (ngit-diff-stat--dirstat
         (let ((value (ngit-config-get repo "diff.dirstat")))
           (when value
             (require 'ngit-diff-stat)
             (ngit-diff-stat--parse-dirstat-option value t))))
        (ngit-diff-stat--dirstat-cumulative nil)
        (ngit-patch--diff-formats nil) (ngit-patch--explicit-diff-format nil)
        (ngit-patch--no-stat nil)
        (scan args) (end nil) (has-output nil) (funcctx nil) (unified nil))
    (while (and scan (not end))
      (let ((arg (pop scan)))
        (cond ((equal arg "--") (setq end t))
              ((or (equal arg "--output")
                   (string-prefix-p "--output=" arg))
               (setq has-output t))
              ((member arg '("-W" "--function-context")) (setq funcctx t))
              ((member arg '("--no-function-context")) (setq funcctx nil))
              ((string-match-p "\\`\\(?:-U\\|--unified=\\)[0-9]" arg) (setq unified arg)))))
    ;; xemit.c's function-context extension with a non-default context is
    ;; not ported exactly (ngit diff -U0 -W differs too): refuse it.
    (when (and funcctx unified)
      (ngit--die "ngit: format-patch: -W with %s is not supported" unified))
    (when (and funcctx (/= ngit-patch--context 3))
      (ngit--die "ngit: format-patch: -W with diff.context=%d is not supported"
                 ngit-patch--context))
    (if has-output
        (let ((ngit--out nil)) (ngit--cmd-format-patch-impl repo args))
      (ngit--cmd-format-patch-impl repo args))))

(provide 'ngit-patch-diff-options)

;;; ngit-patch-diff-options.el ends here
