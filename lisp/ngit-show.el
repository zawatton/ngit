;;; ngit-show.el --- object display command -*- lexical-binding: t; -*-

;;; Commentary:

;; builtin/log.c's cmd_show dispatch, reusing log's revision walk and
;; pretty printer.  Dense combined diff output lives in ngit-show-merge.el
;; and loads only when a combined patch is actually requested.

;;; Code:

(require 'ngit-log)
(require 'ngit-diff)

(declare-function ngit-worktree-other-heads "ngit-worktree-heads" (repo))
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

(defun ngit-show--resolve (repo name paths &optional whole)
  "The object NAME names in REPO; a bad name dies as git show does.
PATHS is non-nil when paths were given; WHOLE is the argument when
NAME, part of it, cannot be a path."
  (let* ((colon (string-search ":" name))
         (path (and colon (substring name (1+ colon))))
         ;; revision:path stays root-relative, except Git's explicit
         ;; ./ and ../ spellings which use the invocation directory.
         (spec (if (and path (or (string-prefix-p "./" path) (string-prefix-p "../" path)))
                   (concat (encode-coding-string (substring name 0 (1+ colon)) 'utf-8)
                           (car (ngit-paths-items repo (list path))))
                 (if colon (encode-coding-string name 'utf-8) name)))
         (hex (condition-case err (ngit-rev-parse repo spec)
                (error
                 (cond ((eq (car err) 'ngit-fatal) (signal (car err) (cdr err)))
                       ((or paths whole)
                        (ngit--die "fatal: bad revision '%s'" (or whole name)))
                       ((string-prefix-p "fatal: ambiguous argument" (error-message-string err))
                        (ngit--bad-revision name))
                       (t (signal (car err) (cdr err))))))))
    (unless hex (ngit--bad-revision name))
    (unless (ngit-object-exists-p repo (ngit-unhex hex))
      (ngit--die "fatal: bad object %s" name))
    hex))

(defun ngit-show--range-p (arg)
  "Whether ARG names several commits or excludes one."
  (and (not (string-search ":" arg)) (not (string= arg ".."))
       (or (string-search ".." arg) (string-prefix-p "^" arg)
           (string-suffix-p "^!" arg) (string-suffix-p "^@" arg)
           (string-search "^-" arg))))

(defvar ngit-show--excluding nil
  "Set when `ngit-show--pending' meets an excluded object.")

(defun ngit-show--excludes-p (repo token exclude paths)
  "Whether TOKEN, after --not when EXCLUDE, excludes an object of REPO."
  (let ((ngit--commit-table (make-hash-table :test 'equal)) (ngit-show--excluding nil))
    (ngit-show--pending repo (if exclude (list "--not" token) (list token)) paths)
    ngit-show--excluding))

(defun ngit-show--pending (repo tokens paths)
  "The objects TOKENS select in REPO, as revision.c's pending list.
Return (HEX . NAME) in order.  Excluded objects are included, and
marked so that log shows no commit among them; PATHS as in
`ngit-show--resolve'."
  (let ((out nil) (exclude nil) (given nil) (ngit--rv-repo repo) (seen (make-hash-table :test 'equal)))
    (let* ((add
            (lambda (hex name excluded)
              (let* ((hidden (not (eq excluded exclude)))
                     (commit (and (or hidden (gethash hex seen))
                                  (eq (car (ngit-read-object repo (ngit-unhex hex))) 'commit))))
                (when hidden (setq ngit-show--excluding t))
                (when (and commit hidden)
                  (ngit--set (ngit-commit hex) ngit-uninteresting))
                ;; A commit is shown once; tags, trees and blobs each time.
                (unless (and commit (gethash hex seen))
                  (puthash hex t seen)
                  (push (cons hex name) out)))))
           (refs
            (lambda (prefix pattern)
              (dolist (r (ngit-list-refs repo prefix))
                (when (or (null pattern)
                          (ngit--ref-glob-match
                           (if (string-prefix-p "refs/" pattern) pattern
                             (concat prefix pattern))
                           (nth 0 r)))
                  (funcall add (nth 1 r)
                           (if pattern (nth 0 r) (string-remove-prefix prefix (nth 0 r)))
                           nil))))))
      (dolist (token tokens)
        (unless (string= token "--not") (setq given t))
        (cond
         ((string= token "--not") (setq exclude (not exclude)))
         ((string= token "--all")
          (dolist (r (ngit-list-refs repo "refs/"))
            (funcall add (nth 1 r) (nth 0 r) nil))
          (let ((head (ngit-resolve-ref repo "HEAD")))
            (when head (funcall add head "HEAD" nil)))
          (require 'ngit-worktree-heads)
          (dolist (hex (ngit-worktree-other-heads repo)) (funcall add hex "HEAD" nil)))
         ((string-match "\\`--\\(branches\\|tags\\|remotes\\)\\(?:=\\(.*\\)\\)?\\'" token)
          (funcall refs (cdr (assoc (match-string 1 token)
                                    '(("branches" . "refs/heads/") ("tags" . "refs/tags/")
                                      ("remotes" . "refs/remotes/"))))
                   (match-string 2 token)))
         ((ngit-show--range-p token)
          (let ((dots (string-search ".." token)))
            (cond
             ((and dots (not (string-prefix-p "^" token)))
              (let* ((symmetric (string-prefix-p "..." (substring token dots)))
                     (a (substring token 0 dots))
                     (b (substring token (+ dots (if symmetric 3 2))))
                     (a (if (string= a "") "HEAD" a)) (b (if (string= b "") "HEAD" b))
                     (ca (ngit--rev-commit repo a)) (cb (ngit--rev-commit repo b)))
                (unless (and ca cb) (ngit--bad-revision token))
                (when symmetric
                  (dolist (base (ngit-merge-bases repo ca (list cb)))
                    (funcall add (ngit--c-hex base) token t)))
                (funcall add (ngit-show--resolve repo a paths) a (not symmetric))
                (funcall add (ngit-show--resolve repo b paths) b nil)))
             (t
              (let* ((negated (string-prefix-p "^" token))
                     (whole token)
                     (token (if negated (substring token 1) token))
                     (mark (string-search "^-" token))
                     (all (string-suffix-p "^@" token))
                     (only (string-suffix-p "^!" token))
                     (plain (not (or all only mark)))
                     (name (if plain token (substring token 0 (if (or all only) -2 mark))))
                     (digits (if (or all only plain) "" (substring token (+ mark 2))))
                     (n (cond ((string= digits "") 1)
                              ((string-match-p "\\`[0-9]+\\'" digits) (string-to-number digits))))
                     (c (and n (> n 0) (ngit--rev-commit repo name)))
                     (parents (and c (progn (ngit--parse c) (ngit--c-parents c)))))
                (when (and (not plain)
                           (or (null c) (and mark (not all) (not only)
                                             (null (nth (1- n) parents)))))
                  (if (or paths negated) (ngit--die "fatal: bad revision '%s'" whole)
                    (ngit--bad-revision whole)))
                (dolist (p (if (or all only plain) (and (not plain) parents) (list (nth (1- n) parents))))
                  (funcall add (ngit--c-hex p) name (eq negated (and all t))))
                (unless all
                  (funcall add (ngit-show--resolve repo name paths (and negated whole))
                           name negated)))))))
         (t (funcall add (ngit-show--resolve repo token paths) token nil))))
      (unless given (funcall add (ngit-show--resolve repo "HEAD" paths) "HEAD" nil)))
    (nreverse out)))

;;;###autoload
(defun ngit-cmd-show (repo args)
  "Display objects in command-line order, or walk an explicit range."
  (let ((ngit--attr-skip-index t)
        (opts nil) (objects nil) (paths nil) (diff-given nil) (dashdash nil)
        ;; rev.no_walk is on until an option or an excluded commit clears it.
        (walk nil) (exclude nil)
        (graph-option nil) (reverse-option nil) (output-file nil)
        (status 0)
        (tag-format (ngit--show-tag-format (ngit-config-get repo "format.pretty")))
        (date-mode '(normal))
        (ngit--commit-table (make-hash-table :test 'equal))
        (ngit--log-show-state (vector nil t))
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
         ((string= a "--") (setq paths (cons "--" args) args nil dashdash t))
         ((string-prefix-p ":(" a) (setq paths (cons "--" (cons a args)) args nil))
         ((member a '("--no-walk" "--no-walk=unsorted" "--no-walk=sorted"))
          (setq walk nil))
         ((string= a "--do-walk") (setq walk t))
         ;; Their place among the revisions matters.
         ((string= a "--not") (push a objects) (setq exclude (not exclude)))
         ((or (member a '("--all" "--branches" "--tags" "--remotes"))
              (string-prefix-p "--branches=" a) (string-prefix-p "--tags=" a)
              (string-prefix-p "--remotes=" a))
          (push a objects)
          (when (and exclude (ngit-show--excludes-p repo a t nil)) (setq walk t)))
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
          (when (or (member a '("-n" "--max-count"))
                    (string-prefix-p "--max-count=" a) (string-prefix-p "-n" a)
                    (and (> (length a) 1) (>= (aref a 1) ?0) (<= (aref a 1) ?9)))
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
                   (not (condition-case err
                            (if (ngit-show--range-p a)
                                (progn (ngit-show--excludes-p repo a nil nil) t)
                              (ngit-rev-parse repo a))
                          (error
                           (let ((message (error-message-string err)))
                             ;; A missing tree path is unresolved revision
                             ;; syntax too; retain corruption/ref errors.
                             (if (or (string-prefix-p "fatal: ambiguous argument" message)
                                     (and (string-prefix-p "fatal: path " message)
                                          (or (string-search " does not exist in " message)
                                              (string-search " exists on disk, but not in " message))))
                                 nil
                               (signal (car err) (cdr err))))))))
              ;; As in log, everything after the first path is a path.
              (progn
                (dolist (rest args)
                  (unless (file-exists-p (expand-file-name rest (or ngit--invocation-directory default-directory)))
                    (ngit--die "fatal: %s: no such path in the working tree.\nUse 'git <command> -- <path>...' to specify paths that do not exist locally." rest)))
                (setq paths (cons "--" (cons a args)) args nil))
            (when (if (ngit-show--range-p a)
                      (ngit-show--excludes-p repo a exclude (member "--" args))
                    exclude)
              (setq walk t))
            (unless (member "--" args)
              (condition-case err (ngit--verify-revision-name repo a)
                (error
                 ;; A bad name before this one is reported first.
                 (ngit-show--pending repo (reverse objects) nil)
                 (signal (car err) (cdr err)))))
            (push a objects))))))
    (setq opts (nreverse opts) objects (nreverse objects))
    (when (and graph-option reverse-option)
      (ngit--die "fatal: options '--graph' and '--reverse' cannot be used together"))
    (when (and graph-option (not walk))
      (ngit--die "fatal: options '--no-walk' and '--graph' cannot be used together"))
    (unless diff-given (setq opts (cons "-p" opts)))
    (if walk
        (progn
          (aset ngit--log-show-state 1 nil)
          (setq status (ngit-cmd-log repo (append opts objects paths))))
      ;; Resolve every argument before producing output, as setup_revisions.
      (let ((pending (ngit-show--pending repo objects dashdash)))
        (if output-file
            (progn
              (require 'ngit-show-options)
              (setq status
                    (ngit-show-options--render-objects
                     repo pending opts paths tag-format date-mode output-file)))
          (dolist (entry pending)
            (setq status (or (ngit--show-object repo (car entry) (cdr entry)
                                                opts paths tag-format date-mode)
                             status)))))
    status)))

(provide 'ngit-show)

;;; ngit-show.el ends here
