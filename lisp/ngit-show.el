;;; ngit-show.el --- object display command -*- lexical-binding: t; -*-

;;; Commentary:

;; builtin/log.c's cmd_show dispatch, reusing log's revision walk and
;; pretty printer.  Dense combined diff output lives in ngit-show-merge.el
;; and loads only when a combined patch is actually requested.

;;; Code:

(require 'ngit-log)
(require 'ngit-diff)

(declare-function ngit-show-options--render-objects "ngit-show-options")
(declare-function ngit-show-options-blob-text "ngit-show-options" (repo name data))
(declare-function ngit-show-options--diff-format-option-p "ngit-show-options")

;;;; Object dispatch

(defun ngit--show-tag-format (spec)
  "The pp_user_info style associated with pretty format SPEC."
  (if (null spec) 'medium
    (if (or (string= spec "") (string-search "%" spec)
            (string-prefix-p "format:" spec) (string-prefix-p "tformat:" spec))
        'user
      (let ((found nil))
        (dolist (name '("raw" "medium" "short" "fuller" "full" "oneline" "reference"))
          (when (and (string-prefix-p (downcase spec) name)
                     (or (null found) (< (length name) (length found))))
            (setq found name)))
        (if (and found (not (string= found "reference"))) (intern found) 'user)))))

(defun ngit--show-object (repo hex name opts paths tag-format date-mode)
  "Display HEX, retaining NAME for tree headers through tag chains."
  (let ((obj (ngit-read-object repo (ngit-unhex hex))))
    (pcase (car obj)
      ('blob
       (when (and (member "--textconv" opts)
                  (not (member "--no-textconv" opts)))
         (require 'ngit-show-options)
         (setq obj (cons 'blob (ngit-show-options-blob-text repo name (cdr obj)))))
       (ngit--emit (cdr obj)))
      ('tree
       (when (aref ngit--log-show-state 0) (ngit--emit "\n"))
       (ngit--emit (if ngit--pp-color (concat (ngit-diff-slot 'commit) "tree " name "\e[m") (concat "tree " name)) "\n\n")
       (dolist (e (ngit-parse-tree (cdr obj)))
         (ngit--emit (nth 1 e) (if (string= (ngit-mode-type (car e)) "tree") "/" "") "\n"))
       (aset ngit--log-show-state 0 t))
      ('tag
       (let* ((parsed (ngit-parse-commit (cdr obj)))
              (tagger (ngit-header parsed "tagger")))
         (when (aref ngit--log-show-state 0) (ngit--emit "\n"))
         (ngit--emit (if ngit--pp-color (ngit-diff-slot 'commit) "") "tag " (ngit-header parsed "tag")
                     (if ngit--pp-color "\e[m" "") "\n")
         (when (and tagger (not (eq tag-format 'oneline)))
           (ngit--emit (ngit--pp-user "Tagger" tagger tag-format date-mode)))
         (ngit--emit "\n" (plist-get parsed :message))
         (aset ngit--log-show-state 0 t)
         (ngit--show-object repo (ngit-header parsed "object") name opts paths tag-format date-mode)))
      ('commit
       (ngit-cmd-log repo (append opts (list hex) paths))))))

(defun ngit--show-diff-format-option-p (arg)
  "Whether ARG explicitly selects a diff format in the show command."
  (or (member arg '("-p" "-u" "--patch" "-s" "--no-patch" "-q" "--quiet"
                    "--raw" "--patch-with-raw" "--stat" "--shortstat" "--numstat"
                    "--name-only" "--name-status" "--summary" "--check"
                    "--compact-summary" "--dirstat" "--dirstat-by-file"
                    "--cumulative" "--stat-width" "--stat-name-width"
                    "--stat-graph-width" "--stat-count"))
      (seq-some (lambda (prefix) (string-prefix-p prefix arg))
                '("--stat=" "--stat-width=" "--stat-name-width="
                  "--stat-graph-width=" "--stat-count=" "--dirstat="))))

;;;###autoload
(defun ngit-cmd-show (repo args)
  "Display objects in command-line order, or walk an explicit range."
  (let ((ngit--attr-skip-index t)
        (opts nil) (objects nil) (paths nil) (walk nil) (graph-walk nil) (diff-given nil)
        (graph-option nil) (reverse-option nil) (output-file nil)
        (status 0)
        (tag-format (ngit--show-tag-format (ngit-config-get repo "format.pretty")))
        (date-mode '(normal))
        (ngit--commit-table (make-hash-table :test 'equal))
        (ngit--log-show-state (vector nil t)) (range nil)
        (_colors (ngit-diff-load-colors repo t))
        (ngit--pp-color (ngit--diff-color repo args)))
    (let ((cfg (ngit-config-get repo "log.date")))
      (when cfg (setq date-mode (ngit-parse-date-mode cfg))))
    (while args
      (setq args
            (if (and (> (length (car args)) 2)
                     (string-prefix-p "-q" (car args)))
                (ngit--short-options args nil "q" "" nil t)
              (ngit--short-options args nil "psuzwbR" "" '((?U . "--unified")))))
      (let ((a (pop args)) (option-value nil))
        (cond
         ((string= a "--") (setq paths (cons "--" args) args nil))
         ((string-prefix-p ":(" a) (setq paths (cons "--" (cons a args)) args nil))
         ((member a '("--no-walk" "--no-walk=unsorted" "--no-walk=sorted"))
          ;; Only a range still needs log, which then shows its ends.
          (setq graph-walk nil walk range))
         ((string= a "--do-walk") (setq walk t graph-walk t))
         ((string-prefix-p "-" a)
          (when (ngit--show-diff-format-option-p a) (setq diff-given t))
          (when (or (string-prefix-p "--output=" a)
                    (member a '("--output" "--src-prefix" "--dst-prefix" "--line-prefix"
                                "--output-indicator-new" "--output-indicator-old"
                                "--output-indicator-context" "--stat-width" "--stat-name-width"
                                "--stat-graph-width" "--stat-count" "--ws-error-highlight"
                                "--inter-hunk-context" "--diff-filter"
                                "--rotate-to" "--skip-to" "--pickaxe-string"
                                "--find-object" "-S" "-G" "-I" "--ignore-matching-lines"
                                "--anchored" "--word-diff-regex" "--color-moved-ws"
                                "--diff-algorithm")))
            (let* ((attached (string-match "\\`\\(?:--output\\|--src-prefix\\|--dst-prefix\\|--line-prefix\\|--output-indicator-new\\|--output-indicator-old\\|--output-indicator-context\\|--stat-width\\|--stat-name-width\\|--stat-graph-width\\|--stat-count\\|--ws-error-highlight\\|--inter-hunk-context\\|--submodule\\|--diff-filter\\|--rotate-to\\|--skip-to\\|--pickaxe-string\\|--find-object\\)=" a))
                   (needs-value (or (member a '("--output" "--src-prefix" "--dst-prefix" "--line-prefix"
                                                 "--output-indicator-new" "--output-indicator-old"
                                                 "--output-indicator-context" "--stat-width" "--stat-name-width"
                                                 "--stat-graph-width" "--stat-count" "--ws-error-highlight"
                                                 "--inter-hunk-context" "--diff-filter"
                                                 "--rotate-to" "--skip-to" "--pickaxe-string"
                                                 "--find-object" "-S" "-G" "-I"
                                                 "--ignore-matching-lines" "--anchored"
                                                 "--word-diff-regex" "--color-moved-ws"
                                                 "--diff-algorithm"))
                                      (and (null attached)
                                           (member a '("-S" "-G")))))
                   (value (or (and attached (substring a (1+ (string-match "=" a))))
                              (and needs-value (car args)))))
              (when (and needs-value (null args))
                (require 'ngit-cli-options)
                (ngit-cli-options--missing-option-value "show" a))
              (when (string-prefix-p "--output=" a)
                (setq output-file (substring a 9)))
              (when (and (string= a "--output") value) (setq output-file value))
              (when needs-value
                (setq args (cdr args))
                (setq option-value value))))
          (when (and (string= a "-n") (null args))
            (ngit--die "error: -n requires an argument"))
          (when (string-prefix-p "--quiet=" a)
            (require 'ngit-cli-options)
            (when (ngit-cli-options--known-option-p "show" a)
              (ngit-cli-options--option-error
               "show" a "fatal: unrecognized argument: %s" a)))
          (push a opts)
          (when option-value (push option-value opts))
          (cond ((string= a "--graph") (setq graph-option t))
                ((string= a "--no-graph") (setq graph-option nil)))
          (when (string= a "--reverse") (setq reverse-option t))
          (when (or (member a '("--not" "-n" "--max-count"))
                    (string-prefix-p "--max-count=" a) (string-prefix-p "-n" a)
                    (and (> (length a) 1) (>= (aref a 1) ?0) (<= (aref a 1) ?9)))
            (setq walk t graph-walk t))
          (when (or (member a '("--all" "--branches" "--tags" "--remotes"))
                    (string-prefix-p "--branches=" a) (string-prefix-p "--tags=" a)
                    (string-prefix-p "--remotes=" a))
            (setq walk t))
          (cond
           ((string= a "--oneline") (setq tag-format 'oneline))
           ((member a '("--pretty" "--format")) (setq tag-format 'medium))
           ((or (string-prefix-p "--format=" a) (string-prefix-p "--pretty=" a))
            (let ((spec (substring a (1+ (string-search "=" a)))))
              (setq tag-format (ngit--show-tag-format spec))))
           ((string-prefix-p "--date=" a) (setq date-mode (ngit-parse-date-mode (substring a 7)))))
          (when (member a '("-n" "--max-count" "--skip" "--date" "--since" "--after" "--until"
                             "--before" "--author" "--committer" "--grep"))
            (when args
              (let ((v (pop args)))
                (push v opts)
                (when (string= a "--date") (setq date-mode (ngit-parse-date-mode v)))))))
         (t
          (if (and (not (member "--" args))
                   (file-exists-p (expand-file-name a (or ngit--invocation-directory default-directory)))
                   (let ((resolved (condition-case err (ngit-rev-parse repo a)
                                     (error
                                      (let ((message (error-message-string err)))
                                        ;; A missing tree path is unresolved revision
                                        ;; syntax too; retain corruption/ref errors.
                                        (if (or (string-prefix-p "fatal: ambiguous argument" message)
                                                (and (string-prefix-p "fatal: path " message)
                                                     (string-search " does not exist in " message)))
                                            nil
                                          (signal (car err) (cdr err))))))))
                     (when resolved
                       (ngit--die "fatal: ambiguous argument '%s': both revision and filename\nUse '--' to separate paths from revisions, like this:\n'git <command> [<revision>...] -- [<file>...]'" a))
                     (not resolved)))
              ;; As in log, everything after the first path is a path.
              (progn
                (dolist (rest args)
                  (unless (file-exists-p (expand-file-name rest (or ngit--invocation-directory default-directory)))
                    (ngit--die "fatal: %s: no such path in the working tree.\nUse 'git <command> -- <path>...' to specify paths that do not exist locally." rest)))
                (setq paths (cons "--" (cons a args)) args nil))
            (unless (string-search ":" a)
              (when (or (string-search ".." a) (string-prefix-p "^" a)
                        (string-suffix-p "^!" a) (string-suffix-p "^@" a)
                        (string-search "^-" a)) (setq walk t graph-walk t range t)))
            (push a objects))))))
    (setq opts (nreverse opts) objects (nreverse objects))
    (when (and graph-option reverse-option)
      (ngit--die "fatal: options '--graph' and '--reverse' cannot be used together"))
    (when (and graph-option (not graph-walk))
      (ngit--die "fatal: options '--no-walk' and '--graph' cannot be used together"))
    (unless diff-given (setq opts (cons "-p" opts)))
    (if (if graph-option graph-walk walk)
        (progn
          (aset ngit--log-show-state 1 nil)
          (setq status (ngit-cmd-log
                        repo (append opts objects
                                     ;; Given after the range, it still applies.
                                     (unless graph-walk '("--no-walk")) paths))))
      (unless objects (setq objects '("HEAD")))
      ;; Resolve every argument before producing output, as setup_revisions.
      (let ((pending nil) (seen (make-hash-table :test 'equal)))
        (dolist (name objects)
          (let* ((colon (string-search ":" name))
                 (path (and colon (substring name (1+ colon))))
                 ;; revision:path stays root-relative, except Git's explicit
                 ;; ./ and ../ spellings which use the invocation directory.
                 (spec (if (and path (or (string-prefix-p "./" path)
                                         (string-prefix-p "../" path)))
                           (concat (encode-coding-string (substring name 0 (1+ colon)) 'utf-8)
                                   (car (ngit-paths-items repo (list path))))
                         (if colon (encode-coding-string name 'utf-8) name)))
                 (hex (condition-case err (ngit-rev-parse repo spec)
                       (error
                        (if (string-prefix-p "fatal: ambiguous argument" (error-message-string err))
                            (if paths (ngit--die "fatal: bad revision '%s'" name)
                              (ngit--bad-revision name))
                          (signal (car err) (cdr err)))))))
            (unless hex (ngit--bad-revision name))
            (unless (ngit-object-exists-p repo (ngit-unhex hex))
              (ngit--die "fatal: bad object %s" name))
            (unless (gethash hex seen)
              (puthash hex t seen) (push (cons hex name) pending))))
        (when (and graph-option (member "--reverse" opts))
          (ngit--die "fatal: options '--graph' and '--reverse' cannot be used together"))
        ;; builtin/log.c:cmd_show defaults to no-walk; revision.c:setup_revisions
        ;; rejects --graph with that mode after checking the graph/reverse pair.
        (when (and graph-option (not graph-walk))
          (ngit--die "fatal: options '--no-walk' and '--graph' cannot be used together"))
        (if output-file
            (progn
              (require 'ngit-show-options)
              (setq status
                    (ngit-show-options--render-objects
                     repo (nreverse pending) opts paths tag-format date-mode output-file)))
          (dolist (entry (nreverse pending))
            (setq status (or (ngit--show-object repo (car entry) (cdr entry)
                                                opts paths tag-format date-mode)
                             status)))))
    status)))

(provide 'ngit-show)

;;; ngit-show.el ends here
