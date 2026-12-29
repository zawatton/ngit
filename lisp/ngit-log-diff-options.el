;;; ngit-log-diff-options.el --- lazy history diff options -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-diff-context-defaults "ngit-diff" (repo))
(declare-function ngit-attrs "ngit-match" (repo path names))
(declare-function ngit--cmd-log-impl "ngit-log" (repo args))
(declare-function ngit-config-get "ngit-config" (repo key))
(declare-function ngit-diff-stat--parse-dirstat-option "ngit-diff-stat" (value &optional config))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit-graph-update "ngit-log" (c))
(declare-function ngit--log-changes "ngit-log" (repo c))
(declare-function ngit-walk-next "ngit-log" ())
(defvar ngit--rv-max-count)
(defvar ngit--rv-reverse)
(defvar ngit--rv-first-parent)
(defvar ngit--ld-merge)
(defvar ngit--ld-parent)
(defvar ngit--ld-selection-only)
(defvar ngit--ld-selection-count)

(require 'ngit-diff-format)

(defvar ngit-diff--submodule-format)
(defvar ngit-submodule-ignore-argument)

(declare-function ngit-history-output-write-file "ngit-history-output")

(defvar ngit-diff--check)
(defvar ngit-diff--check-lines)
(defvar ngit-diff--check-failed)
(defvar ngit-diff--filter)
(defvar ngit-diff--ext-diff)
(defvar ngit-diff--textconv)
(defvar ngit-diff--force-text)
(defvar ngit-diff--function-context)
(defvar ngit-diff--inter-hunk-context)
(defvar ngit-diff--irreversible-delete)
(defvar ngit-diff--ita-visible)
(defvar ngit-diff--pickaxe)
(defvar ngit-diff--pickaxe-all)
(defvar ngit-diff--pickaxe-regex)
(defvar ngit-diff--rename-empty)
(defvar ngit-diff--rotate-to)
(defvar ngit-diff--skip-to)
(defvar ngit-diff--ws-error-highlight)
(defvar ngit-diff--ignore-submodules)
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
(defvar ngit--ld-formats)
(defvar ngit--log-diff-options-active)
(defvar ngit--out)
(defvar ngit--invocation-directory)

(defun ngit-log-diff-options--select ()
  "Show only commits with a selected diff, and count only those.
With --reverse the commits are counted before they are selected."
  (unless ngit--ld-selection-only
    (setq ngit--ld-selection-only t)
    (unless ngit--rv-reverse
      (setq ngit--ld-selection-count (and (>= ngit--rv-max-count 0) ngit--rv-max-count)
            ngit--rv-max-count -1))))

(defun ngit-log-diff-options--shown-p (repo c)
  "Whether REPO's commit C has a selected diff, or is a merge shown combined."
  (cond ((or ngit--rv-first-parent (null (cdr (ngit--c-parents c))))
         (ngit--log-changes repo c))
        ((and ngit--ld-formats (memq ngit--ld-merge '(dense combined))) t)
        ((eq ngit--ld-merge 'separate)
         (let ((shown nil))
           (dolist (parent (ngit--c-parents c))
             (let ((ngit--ld-parent parent))
               (when (ngit--log-changes repo c) (setq shown t))))
           shown))))

(defun ngit-log-diff-options--finish-parse ()
  "Apply history selection and check modes after parsing log arguments."
  (when (or ngit-diff--pickaxe ngit-diff--filter)
    (ngit-log-diff-options--select))
  ;; diff_setup_done suppresses every normal output format for --check.
  (when ngit-diff--check (setq ngit--ld-formats '(check))))

(defun ngit-log-diff-options--emit-check (formats)
  "Emit --check diagnostics when FORMATS requests them."
  (when (and ngit-diff--check (memq 'check formats))
    (dolist (line ngit-diff--check-lines)
      (ngit--emit line (unless (string-suffix-p "\n" line) "\n")))))

(defun ngit-log-diff-options--status ()
  "Return log's exit status for the active diff option modes."
  (if (and ngit-diff--check ngit-diff--check-failed) 2 0))

(defun ngit-log-diff-options--prepare-changes (repo changes)
  "Select REPO's CHANGES when configured."
  (when (or ngit-diff--filter ngit-diff--pickaxe ngit-diff--rotate-to
            ngit-diff--skip-to ngit-diff--check)
    (when ngit-diff--check (setq ngit-diff--check-lines nil))
    (setq changes
          (condition-case err
              (ngit-diff-format--prepare-changes repo changes t)
            (invalid-regexp
             (if ngit-diff--pickaxe
                 (ngit--die-with 128 "fatal: invalid regex: Invalid regular expression")
               (signal (car err) (cdr err)))))))
  changes)

(defun ngit-log-diff-options--next-selected (repo)
  "Walk to the next commit whose REPO diff satisfies the requested selector."
  (let ((found nil) (candidate nil))
    (while (and (not found)
                (or (null ngit--ld-selection-count)
                    (> ngit--ld-selection-count 0))
                (setq candidate (ngit-walk-next)))
      (if (ngit-log-diff-options--shown-p repo candidate)
          (progn
            (setq found candidate)
            (when ngit--ld-selection-count
              (setq ngit--ld-selection-count (1- ngit--ld-selection-count))))
        ;; get_revision updates graph.c for every walked commit, including
        ;; commits hidden by diff-filter or pickaxe.
        (when ngit--graph (ngit-graph-update candidate))))
    found))

(defun ngit-log-diff-options--needed-p (arg)
  "Whether ARG requires the lazy log diff option support layer."
  (and (stringp arg) (> (length arg) 1) (= (aref arg 0) ?-)
       (cond
        ((= (aref arg 1) ?-)
         (or (member arg '("--output" "--line-prefix" "--src-prefix"
                         "--dst-prefix" "--no-prefix" "--default-prefix"
                         "--output-indicator-new" "--output-indicator-old"
                         "--output-indicator-context" "--check" "-W" "-D" "-a"
                         "--text" "--no-text" "--function-context"
                         "--no-function-context" "--irreversible-delete"
                         "--ext-diff" "--no-ext-diff" "--textconv" "--no-textconv"
                         "--pickaxe-regex" "--pickaxe-all" "--ita-visible-in-index"
                         "--ita-invisible-in-index" "--rename-empty" "--no-rename-empty"
                         "--submodule" "--ignore-submodules" "--ws-error-highlight" "--diff-filter"
                         "--rotate-to" "--skip-to" "--inter-hunk-context"
                         "--stat" "--stat-width" "--stat-name-width"
                         "--stat-graph-width" "--stat-count" "--dirstat"
                         "--dirstat-by-file" "--cumulative" "--compact-summary"
                         "--no-compact-summary" "-S" "-G" "--pickaxe-string"
                         "--find-object"))
             (string-match-p
              "\\`--\\(?:output=\\|line-prefix=\\|src-prefix=\\|dst-prefix=\\|output-indicator-.*=\\|stat=\\|stat-width=\\|stat-name-width=\\|stat-graph-width=\\|stat-count=\\|dirstat=\\|ws-error-highlight=\\|diff-filter=\\|rotate-to=\\|skip-to=\\|inter-hunk-context=\\|submodule=\\|ignore-submodules=\\|pickaxe-string=\\|find-object=\\)"
              arg)))
        ((memq (aref arg 1) '(?S ?G)) t)
        ((memq (aref arg 1) '(?W ?D ?a)) (= (length arg) 2)))))

(defun ngit--log-shared-diff-option-p (arg)
  "Whether ARG is handled by the shared diff-format option parser."
  (or (member arg '("-W" "-D" "-a" "--text" "--no-text"
                    "--function-context" "--no-function-context"
                    "--irreversible-delete" "--ext-diff" "--no-ext-diff"
                    "--textconv" "--no-textconv" "--pickaxe-regex"
                    "--pickaxe-all" "--ita-visible-in-index"
                    "--ita-invisible-in-index" "--rename-empty"
                    "--no-rename-empty" "--submodule" "--ignore-submodules" "--check"
                    "--ws-error-highlight" "--diff-filter" "--rotate-to"
                    "--skip-to" "--inter-hunk-context" "-S" "-G"
                    "--pickaxe-string" "--find-object"))
      (seq-some (lambda (prefix) (string-prefix-p prefix arg))
                '("-S" "-G" "--inter-hunk-context=" "--submodule=" "--ignore-submodules="
                  "--ws-error-highlight=" "--diff-filter=" "--rotate-to="
                  "--skip-to=" "--pickaxe-string=" "--find-object="))))

(defun ngit--log-format-option-p (arg)
  "Whether ARG is a shared diff path-prefix or output-indicator option."
  (or (member arg '("--src-prefix" "--dst-prefix" "--line-prefix"
                    "--no-prefix" "--default-prefix"
                    "--output-indicator-new" "--output-indicator-old"
                    "--output-indicator-context"))
      (seq-some (lambda (prefix) (string-prefix-p prefix arg))
                '("--src-prefix=" "--dst-prefix=" "--line-prefix="
                  "--output-indicator-new=" "--output-indicator-old="
                  "--output-indicator-context="))))

(defun ngit-log-diff-options--parse (arg args)
  "Parse ARG from ARGS as a shared log diff option, or return nil."
  (cond
   ((ngit--log-format-option-p arg)
    (cons t (ngit-diff-format--parse-option "log" arg args)))
   ((ngit--log-shared-diff-option-p arg)
    (let ((parsed (ngit-diff-format--parse-shared-option "log" arg args nil)))
      (cons t (car parsed))))
   ((or (member arg '("--stat" "--stat-width" "--stat-name-width"
                      "--stat-graph-width" "--stat-count" "--dirstat"
                      "--dirstat-by-file" "--cumulative" "--compact-summary"
                      "--no-compact-summary"))
        (string-prefix-p "--stat=" arg)
        (string-prefix-p "--stat-width=" arg)
        (string-prefix-p "--stat-name-width=" arg)
        (string-prefix-p "--stat-graph-width=" arg)
        (string-prefix-p "--stat-count=" arg)
        (string-prefix-p "--dirstat=" arg))
    (let ((parsed (ngit-diff-format--parse-stat-option
                   arg args ngit--ld-formats "log")))
      (setq ngit--ld-formats (cdr parsed))
      (cons t (car parsed))))))

(defun ngit-log-diff-options--run (repo args)
  "Run log with shared diff option state, output capture and line prefix."
  (let* ((has-output (seq-some (lambda (arg)
                                 (or (equal arg "--output")
                                     (string-prefix-p "--output=" arg))) args))
         (output-option (and has-output
                             (ngit-diff-format--extract-output args "log")))
         (output (car-safe output-option))
         (args (or (cdr-safe output-option) args))
         (prefix nil) (scan args) (end nil))
    (while scan
      (let ((arg (pop scan)))
        (cond
         ((equal arg "--") (setq end t))
         ((and (not end) (string-prefix-p "--line-prefix=" arg))
          (setq prefix (substring arg (length "--line-prefix="))))
         ((and (not end) (equal arg "--line-prefix") scan)
          (setq prefix (pop scan))))))
    (let* ((captured
            (let* ((ngit--log-diff-options-active t)
                   (ngit-diff--check nil) (ngit-diff--check-lines nil)
                   (ngit-diff--check-failed nil) (ngit-diff--filter nil)
                   (ngit-diff--ext-diff nil) (ngit-diff--textconv t)
                   (ngit-diff--force-text nil) (ngit-diff--function-context nil)
                   (ngit-diff--inter-hunk-context
                    (cdr (ngit-diff-context-defaults repo)))
                   (ngit-diff--irreversible-delete nil)
                   (ngit-diff--ita-visible nil) (ngit-diff--pickaxe nil)
                   (ngit-diff--pickaxe-all nil) (ngit-diff--pickaxe-regex nil)
                   (ngit-diff--rename-empty t) (ngit-diff--rotate-to nil)
                   (ngit-diff--skip-to nil) (ngit-diff--ws-error-highlight nil)
                   (ngit-diff--ignore-submodules nil)
                   (ngit-submodule-ignore-argument nil)
                   (ngit-diff--submodule-format nil)
                   (ngit-diff-format--src-prefix nil) (ngit-diff-format--dst-prefix nil)
                   (ngit-diff-format--line-prefix "")
                   (ngit-diff-format--indicator-new nil)
                   (ngit-diff-format--indicator-old nil)
                   (ngit-diff-format--indicator-context nil)
                   (ngit-diff-stat--width nil) (ngit-diff-stat--name-width nil)
                   (ngit-diff-stat--graph-width nil) (ngit-diff-stat--count nil)
                   (ngit-diff-stat--compact-summary nil)
                   ;; git_diff_ui_config reads diff.dirstat before the
                   ;; command line, so --dirstat starts from it.
                   (ngit-diff-stat--dirstat
                    (let ((value (ngit-config-get repo "diff.dirstat")))
                      (when value
                        (require 'ngit-diff-stat)
                        (ngit-diff-stat--parse-dirstat-option value t))))
                   (ngit-diff-stat--dirstat-cumulative nil)
                   (ngit--out nil)
                   (status (ngit--cmd-log-impl repo args)))
              (cons status (apply #'concat (nreverse ngit--out)))))
           (status (car captured))
           (text (cdr captured)))
      (when prefix
        (setq text (if (string-search "\0" text)
                       (ngit-diff-format--line-prefix-zero-text text prefix args)
                     (ngit-diff-format--line-prefix-text text prefix))))
      (if output
          (progn
            (require 'ngit-history-output)
            (ngit-history-output-write-file output text))
        (ngit--emit text))
      status)))

(declare-function ngit-refname-bytes "ngit-rev" (name))
(declare-function ngit--glob-special-p "ngit-match" (s from))
(declare-function ngit-wildmatch "ngit-match" (pattern text &optional pathname ignore-case))

(defun ngit-log-ref-pattern (pattern)
  (ngit-refname-bytes
   (if (or (equal pattern "HEAD") (string-prefix-p "refs/" pattern))
       pattern
     (concat "refs/" pattern))))

(defun ngit-log-ref-visible-p (ref includes excludes)
  (let ((match (lambda (pattern)
                 (if (ngit--glob-special-p pattern 0) (ngit-wildmatch pattern ref)
                   (or (equal pattern ref) (string-prefix-p (concat pattern "/") ref))))))
    (and (not (seq-some match excludes))
         (or (null includes) (seq-some match includes)))))

(provide 'ngit-log-diff-options)

;;; ngit-log-diff-options.el ends here
