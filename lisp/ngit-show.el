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
       (let* ((ngit--log-source-label name)
              (ngit-diff--relative-prefix
               (if (ngit-config-bool repo "diff.relative" nil)
                   (let ((prefix (ngit-paths-prefix repo)))
                     (if (string= prefix "") "" (concat prefix "/")))
                 "")))
         (ngit-cmd-log repo (append opts (list hex) paths)))))))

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

(defvar ngit-show--resolved nil
  "Alist of (NAME . HEX) for the arguments `ngit-cmd-show' has looked up.")

(defun ngit-show--unknown-name-p (err)
  "Whether ERR says that a name is no revision, not that an object is bad.
A missing TREE:PATH is an unknown name too."
  (let ((message (if (stringp (cadr err)) (cadr err) (error-message-string err))))
    (or (string-prefix-p "fatal: ambiguous argument" message)
        (string-prefix-p "fatal: bad revision" message)
        (and (string-prefix-p "fatal: path " message)
             (or (string-search " does not exist in " message)
                 (string-search " exists on disk, but not in " message))))))

(defun ngit-show--resolve (repo name paths &optional whole)
  "The object NAME names in REPO; a bad name dies as git show does.
PATHS is non-nil when paths were given; WHOLE is the argument when
NAME, part of it, cannot be a path."
  (let* ((hex (condition-case err (or (cdr (assoc name ngit-show--resolved))
                                      (ngit-rev-parse repo name))
                (error
                 (cond ((eq (car err) 'ngit-fatal) (signal (car err) (cdr err)))
                       ((or paths whole)
                        (ngit--die "fatal: bad revision '%s'" (or whole name)))
                       ((eq (car err) 'ngit-rev-unknown-name)
                        (ngit--bad-revision name))
                       (t (signal (car err) (cdr err))))))))
    (unless hex (ngit--bad-revision name))
    (unless (ngit-object-exists-p repo (ngit-unhex hex))
      (ngit--die "fatal: bad object %s" name))
    hex))

(defun ngit-show--range-p (repo arg)
  "Whether ARG names several objects or excludes one."
  (let ((dots (string-search ".." arg))
        (path (string-search ":" arg)))
    (and (not (string= arg ".."))
         (or (string-prefix-p "^" arg)
             (and dots (or (not path) (ngit-rev-range repo arg)))
             (and (not path)
                  (or (string-suffix-p "^!" arg) (string-suffix-p "^@" arg)
                      (string-search "^-" arg)))))))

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
  (let ((out nil) (exclude nil) (given nil) (literal nil) (ngit--rv-repo repo) (seen (make-hash-table :test 'equal)))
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
        (unless (and (not literal) (member token '("--not" "--end-of-options")))
          (setq given t))
        (cond
         ((and (not literal) (ngit--end-of-options-p token)) (setq literal t))
         ((and (not literal) (string= token "--not")) (setq exclude (not exclude)))
         ((and (not literal) (string= token "--all"))
          (dolist (r (ngit-list-refs repo "refs/"))
            (funcall add (nth 1 r) (nth 0 r) nil))
          (let ((head (ngit-resolve-ref repo "HEAD")))
            (when head (funcall add head "HEAD" nil)))
          (require 'ngit-worktree-heads)
          (dolist (hex (ngit-worktree-other-heads repo)) (funcall add hex "HEAD" nil)))
         ((and (not literal) (string-match "\\`--\\(branches\\|tags\\|remotes\\)\\(?:=\\(.*\\)\\)?\\'" token))
          (funcall refs (cdr (assoc (match-string 1 token)
                                    '(("branches" . "refs/heads/") ("tags" . "refs/tags/")
                                      ("remotes" . "refs/remotes/"))))
                   (match-string 2 token)))
         ((ngit-show--range-p repo token)
          (let ((dots (string-search ".." token)))
            (cond
             ((and dots (not (string-prefix-p "^" token)))
              (let* ((symmetric (string-prefix-p "..." (substring token dots)))
                     (a (substring token 0 dots))
                     (b (substring token (+ dots (if symmetric 3 2))))
                     (a (if (string= a "") "HEAD" a)) (b (if (string= b "") "HEAD" b))
                     (ca (and symmetric (ngit--rev-commit repo a)))
                     (cb (and symmetric (ngit--rev-commit repo b))))
                (when symmetric
                  (unless (and ca cb) (ngit--bad-revision token))
                  (dolist (base (ngit-merge-bases repo ca (list cb)))
                    (funcall add (ngit--c-hex base) token t)))
                (funcall add (ngit-show--resolve repo a paths (and paths token)) a (not symmetric))
                (funcall add (ngit-show--resolve repo b paths (and paths token)) b nil)))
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
(declare-function ngit-log-line--run "ngit-log-line" (repo args))

(defun ngit-cmd-show (repo args)
  "Display objects in command-line order, or walk an explicit range."
  (if (seq-some (lambda (arg) (string-prefix-p "-L" arg))
                (seq-take args (or (seq-position args "--") (length args))))
      (progn (require 'ngit-log-line)
             (ngit-log-line--run repo (if (member "--do-walk" args) (remove "--do-walk" args)
                                        (cons "--no-walk" args))))
    (ngit-show--objects repo args)))

(defun ngit-show--objects (repo args)
  "Run show with ARGS in REPO."
  (let ((ngit--attr-skip-index t)
        (opts nil) (objects nil) (paths nil) (diff-given nil) (dashdash nil)
        (ngit-show--resolved nil)
        ;; rev.no_walk is on until an option or an excluded commit clears it.
        (walk nil) (exclude nil) (literal nil)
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
      (unless literal
        (setq args
            (if (and (> (length (car args)) 2)
                     (string-prefix-p "-q" (car args)))
                (ngit--short-options args nil "q" "" nil t)
              (ngit--short-options args nil "psuzwbR" "" '((?U . "--unified"))))))
      (let ((a (pop args)) (option-value nil))
        (ngit--revision-option-case a literal
            (setq paths (cons "--" args) args nil dashdash t)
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
          ;; The revision parser requires full signature option names. Validate
          ;; them before printing tag metadata or showing the tagged commit.
          (when (and (not (member a '("--show-signature" "--no-show-signature")))
                     (seq-some (lambda (name)
                                 (or (and (> (length a) 2) (string-prefix-p a name))
                                     (string-prefix-p (concat name "=") a)))
                               '("--show-signature" "--no-show-signature")))
            (ngit--die "fatal: unrecognized argument: %s" a))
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
                             "--before" "--author" "--committer" "--grep"
                             "--decorate-refs" "--decorate-refs-exclude"))
            (when args
              (let ((v (pop args)))
                (push v opts)
                (when (string= a "--date") (setq date-mode (ngit-parse-date-mode v)))))))
         (t
          (when (and literal (not (member "--end-of-options" objects)))
            (push "--end-of-options" objects))
          (let* ((dashdash (member "--" args)) (range (ngit-show--range-p repo a))
                 ;; Without "--", why A is no revision; then it starts the paths.
                 (failure
                  (condition-case err
                      (progn
                        (cond (range
                               (when (ngit-show--excludes-p repo a exclude dashdash)
                                 (setq walk t)))
                              ((not dashdash)
                               (push (cons a (ngit-show--resolve repo a nil))
                                     ngit-show--resolved)))
                        nil)
                    (error
                     (if (and (not dashdash) (ngit-show--unknown-name-p err)) err
                       (signal (car err) (cdr err)))))))
            (if failure
                (setq paths (cons "--" (ngit-verify-paths
                                        repo a args nil
                                        (lambda () (ngit--misspelt-revision repo a))))
                      args nil)
              (when (and exclude (not range)) (setq walk t))
              (unless dashdash (ngit--verify-revision-name repo a))
              (push a objects)))))))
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
