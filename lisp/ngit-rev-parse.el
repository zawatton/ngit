;;; ngit-rev-parse.el --- extended rev-parse options -*- lexical-binding: t; -*-

;;; Commentary:

;; Lazy option handling for rev-parse's shell quoting and local environment
;; queries.  The main revision parser remains in ngit-cli.el.

;;; Code:

(require 'ngit-rev)
(declare-function ngit-rev-parse-paths--option "ngit-rev-parse-paths" (repo option remaining))

(defconst ngit-rev-parse--local-env-vars
  '("GIT_ALTERNATE_OBJECT_DIRECTORIES" "GIT_CONFIG"
    "GIT_CONFIG_PARAMETERS" "GIT_CONFIG_COUNT" "GIT_OBJECT_DIRECTORY"
    "GIT_DIR" "GIT_WORK_TREE" "GIT_IMPLICIT_WORK_TREE" "GIT_GRAFT_FILE"
    "GIT_INDEX_FILE" "GIT_NO_REPLACE_OBJECTS" "GIT_REPLACE_REF_BASE"
    "GIT_PREFIX" "GIT_SHALLOW_FILE" "GIT_COMMON_DIR")
  "Environment variables reported by builtin/rev-parse.c.")

(defun ngit-rev-parse--sq (arg)
  "Quote ARG with the apostrophe-only escaping used by `--sq'."
  (concat "'" (replace-regexp-in-string "'"
                                         (lambda (_c) (concat "'" (string ?\\) "''"))
                                         arg t t) "'"))

(defun ngit-rev-parse--sq-quote (arg)
  "Quote ARG with Git's `sq_quote_buf' apostrophe and exclamation escaping."
  (concat "'" (replace-regexp-in-string "['!]"
                                         (lambda (c)
                                           (concat "'" (string ?\\)
                                                   (if (equal c "'") "''" "!'")))
                                         arg t t) "'"))

(defun ngit-rev-parse--full-ref (repo name)
  "Return the full ref selected for NAME, following symbolic references."
  (let* ((d (ngit-dwim-ref repo (if (string= name "@") "HEAD" name)))
         (full (car-safe d)) (raw nil) (n 0))
    (while (and full (< n 10) (setq raw (ngit-read-ref repo full))
                (string-prefix-p "ref: " raw))
      (setq full (substring raw 5) n (1+ n)))
    (and d (cons full (cdr d)))))

(defun ngit-rev-parse--ambiguous-ref (repo name &optional warning error)
  "Report ambiguous NAME as requested, returning non-nil when ambiguous."
  (require 'ngit-config)
  (when (ngit-config-bool repo "core.warnambiguousrefs" t)
    (let ((key (if (string= name "@") "HEAD" name)) (matches 0))
      (dolist (rule ngit--ref-rules)
        (when (ngit-resolve-ref repo (format rule key))
          (setq matches (1+ matches))))
      (when (> matches 1)
        (when warning
          (ngit-native-write-stderr
           (format "warning: refname '%s' is ambiguous.\n" name)))
        (when error
          (ngit-native-write-stderr
           (format "error: refname '%s' is ambiguous\n" name)))
        t))))

(defun ngit-rev-parse--shorten-ref (repo ref strict)
  "Shorten REF using strict or loose `--abbrev-ref' candidate rules."
  (let ((rules (reverse ngit--ref-rules)) (result nil)
        (count (length ngit--ref-rules)))
    (while (and rules (not result))
      (let* ((rule (car rules)) (i (1- (length rules)))
             (at (string-search "%s" rule))
             (prefix (substring rule 0 at)) (suffix (substring rule (+ at 2))))
        (when (and (> i 0) (string-prefix-p prefix ref)
                   (string-suffix-p suffix ref)
                   (> (length ref) (+ (length prefix) (length suffix))))
          (let ((short (substring ref (length prefix) (- (length ref) (length suffix))))
                (ambiguous nil) (j 0))
            (while (and (< j count) (not ambiguous))
              (when (and (/= i j) (or strict (< j i))
                         (ngit-resolve-ref repo (format (nth j ngit--ref-rules) short)))
                (setq ambiguous t))
              (setq j (1+ j)))
            (unless ambiguous (setq result short))))
        (setq rules (cdr rules))))
    (or result ref)))

(defun ngit-cmd-rev-parse-extended (repo args)
  "builtin/rev-parse.c's argument loop, for the options ngit supports.
Options act where they appear.  A non-option is A..B or A...B
(try_difference), then X^!, X^@ or X^-N (try_parent_shorthands), all
printed at once, else a revision (\"^X\" excluded).  Under --verify
(implied by --short) a revision is only counted and the one revision
is printed at the end; anything else is \"Needed a single revision\",
silent with -q.  The first argument that is no revision is a path: it
and all later arguments are printed and must exist (verify_filename).
After \"--\" arguments are printed as they are, and an unknown name
before it is a bad revision."
  (if (equal (car args) "--sq-quote")
      (progn
        (dolist (arg (cdr args))
          (ngit--emit " " (ngit-rev-parse--sq-quote arg)))
        (ngit--emit "\n")
        0)
  (let ((short nil) (abbrev-ref nil) (symbolic nil) (full-name nil)
        (strict-abbrev 'default) (sq nil) (quiet nil) (negate nil)
        (verify nil)
        (path-argument-next nil) (path-scan args)
        (as-is nil) (end-of-options nil) (has-dashdash (member "--" args))
        (count 0) (last nil))
    (let* ((emit-arg (lambda (&rest strings)
                       (let* ((newline (member "\n" strings))
                              (parts (if newline (butlast strings) strings))
                              (caret (and (> (length parts) 1) (equal (car parts) "^")))
                              (arg (mapconcat #'identity (if caret (cdr parts) parts) "")))
                         (if sq
                             (ngit--emit (if caret "^" "")
                                         (ngit-rev-parse--sq arg) " ")
                           (ngit--emit (if caret "^" "") arg
                                       (if newline "\n" ""))))))
           (show (lambda (hex excluded)
                   (funcall emit-arg (if excluded "^" "")
                                   (cond ((integerp short)
                                      (ngit-abbrev repo hex (max 4 short)))
                                     (short (ngit-abbrev repo hex))
                                     (t hex)) "\n")))
           ;; show_rev's --abbrev-ref: the ref NAME resolves to, shortened;
           ;; nil (print nothing) when NAME is a valid non-ref.
           (abbrev-name
            (lambda (name)
              (let ((d (ngit-rev-parse--full-ref repo name)))
                (when d
                    (require 'ngit-config)
                    (ngit-rev-parse--shorten-ref
                     repo (car d)
                     (if (eq strict-abbrev 'default)
                         (ngit-config-bool repo "core.warnambiguousrefs" t)
                       strict-abbrev))))))
           ;; show_rev: under --abbrev-ref a named revision is its ref,
           ;; or nothing at all.
           (show-rev (lambda (hex excluded name &optional _enumerated)
                       (setq excluded (if negate (not excluded) excluded))
                       (cond
                        ((and (or abbrev-ref full-name) name)
                         (let ((ref (funcall abbrev-name name)))
                           (when ref
                             (let ((ambiguous
                                     (and (or (and full-name (not abbrev-ref))
                                              (and abbrev-ref
                                                   (ngit-config-bool
                                                    repo "core.warnambiguousrefs" t)))
                                          (ngit-rev-parse--ambiguous-ref
                                           repo name nil t))))
                               (unless ambiguous
                                 (funcall emit-arg (if excluded "^" "")
                                          (if (and full-name (not abbrev-ref))
                                              (car (ngit-rev-parse--full-ref repo name))
                                            ref) "\n"))))))
                        ((and symbolic name)
                         (funcall emit-arg (if excluded "^" "") name "\n"))
                        (t (funcall show hex excluded)))))
           (no-single (lambda ()
                        (if quiet (ngit--die-with 1 "")
                          (ngit--die "fatal: Needed a single revision"))))
           (verify-filename (lambda (arg diagnose failure)
                              (ngit-verify-filename repo arg diagnose failure))))
      (dolist (a args)
        (unless (or repo (equal a "--local-env-vars"))
          (setq repo (ngit-discover)))
        (setq path-scan (cdr path-scan))
        (cond
         ;; The argument of a separate `--git-path PATH'.
         (path-argument-next
          (setq path-argument-next nil))
         ;; --verify (and --short) stop show_file printing paths and "--".
         (as-is
          (unless verify
            (funcall emit-arg a "\n")
            (when (eq as-is 1) (funcall verify-filename a nil nil))))
         ((string= a "--") (setq as-is 2) (unless verify (funcall emit-arg a "\n")))
         ((and (not end-of-options) (string-prefix-p "-" a))
          (cond ((ngit--end-of-options-p a)
                 (setq end-of-options t) (unless verify (funcall emit-arg a "\n")))
                ((string= a "--verify") (setq verify t))
                ((member a '("--quiet" "-q")) (setq quiet t))
                ((string= a "--abbrev-ref") (setq abbrev-ref t))
                ((string= a "--abbrev-ref=strict") (setq abbrev-ref t strict-abbrev t))
                ((string= a "--abbrev-ref=loose") (setq abbrev-ref t strict-abbrev nil))
                ((string-prefix-p "--abbrev-ref=" a)
                 (ngit--die "fatal: unknown mode for --abbrev-ref: %s"
                            (substring a (length "--abbrev-ref="))))
                ((string= a "--symbolic") (setq symbolic t full-name nil))
                ((string= a "--symbolic-full-name") (setq full-name t symbolic nil))
                ((string= a "--sq") (setq sq t))
                ((string= a "--sq-quote") (funcall emit-arg a "\n"))
                ((string= a "--not") (setq negate (not negate)))
                ((or (member a '("--all" "--branches" "--tags" "--remotes"))
                     (string-prefix-p "--branches=" a)
                     (string-prefix-p "--tags=" a)
                     (string-prefix-p "--remotes=" a))
                 (let* ((base (car (split-string a "=")))
                        (pattern (and (string-match "=" a) (substring a (1+ (string-match "=" a)))))
                        (prefix (cond ((string= base "--branches") "refs/heads/")
                                      ((string= base "--tags") "refs/tags/")
                                      ((string= base "--remotes") "refs/remotes/")
                                      (t "refs/")))
                        (pattern (and pattern
                                      (concat prefix pattern
                                              (unless (or (string-match-p "[*?]" pattern)
                                                          (string-match-p "\\[" pattern))
                                                "/*"))))
                        ;; git shows a broken ref with the null name.
                        (rows (ngit-list-refs
                               repo prefix
                               (lambda (name reason)
                                 (unless (eq reason 'dangling)
                                   (list name ngit-hash-null nil))))))
                   (dolist (row rows)
                     (when (or (null pattern)
                       (progn
                         (require 'ngit-match)
                         (ngit-wildmatch pattern (car row))))
                       (funcall show-rev
                                (cadr row) nil
                                (if (not (string= base "--all"))
                                    (substring (car row) (length prefix))
                                  (car row)) t)))))
                ((string= a "--local-env-vars")
                 (dolist (name ngit-rev-parse--local-env-vars)
                   (ngit--emit name "\n")))
                ((string= a "--short") (setq short t verify t))
                ((string-prefix-p "--short=" a)
                 (setq short (string-to-number (substring a 8)) verify t))
                ((string= a "--show-toplevel")
                 (let ((top (ngit-repo-toplevel repo)))
                   (unless top (ngit--die "fatal: this operation must be run in a work tree"))
                   (ngit--emit (directory-file-name (file-truename top)) "\n")))
                ;; Repository path queries share ngit-rev-parse-paths.el with
                ;; the plain rev-parse loop in ngit-cli.el.
                ((let ((handled
                        (when (member a '("--git-dir" "--absolute-git-dir"
                                          "--git-common-dir" "--git-path"
                                          "--show-prefix" "--show-cdup"
                                          "--show-superproject-working-tree"
                                          "--shared-index-path"))
                          (require 'ngit-rev-parse-paths)
                          (ngit-rev-parse-paths--option repo a path-scan))))
                   (when (eq handled :consume) (setq path-argument-next t))
                   handled)
                 nil)
                ;; ngit reads only SHA-1 object stores and the files ref
                ;; backend, so these report git's defaults.
                ((member a '("--show-object-format" "--show-object-format=storage"
                             "--show-object-format=input" "--show-object-format=output"))
                 (ngit--emit (concat ngit-hash-name "\n")))
                ((string= a "--show-ref-format") (ngit--emit "files\n"))
                ;; rev-parse.c:show_datestring prints the parsed limit, not
                ;; the original date option spelling.
                ((or (string-prefix-p "--since=" a) (string-prefix-p "--after=" a)
                     (string-prefix-p "--until=" a) (string-prefix-p "--before=" a))
                 (require 'ngit-date)
                 (require 'ngit-log)
                 (let* ((since (or (string-prefix-p "--since=" a)
                                   (string-prefix-p "--after=" a)))
                        (eqpos (string-match "=" a))
                        (stamp (ngit--parse-approxidate (substring a (1+ eqpos)))))
                   (funcall emit-arg (if since "--max-age=" "--min-age=")
                            (number-to-string stamp) "\n")))
                ((string= a "--is-inside-work-tree")
                 (ngit--emit (if (ngit-repo-invocation-inside-worktree-p repo) "true" "false") "\n"))
                ((string= a "--is-bare-repository")
                 (let ((bare
                        (and (not (ngit-repo-toplevel repo))
                             (ngit--discovery-bool
                              repo "core.bare"
                              (or (and (boundp 'ngit--bare-option)
                                       ngit--bare-option)
                                  (not (getenv "GIT_DIR")))))))
                   (ngit--emit (if bare "true" "false") "\n")))
                ((string= a "--is-inside-git-dir")
                 (let* ((gitdir (file-name-as-directory
                                 (file-truename (ngit-repo-gitdir repo))))
                        (cwd (file-name-as-directory
                              (file-truename
                               (or (and (boundp 'ngit--invocation-directory)
                                        ngit--invocation-directory)
                                   default-directory)))))
                   (ngit--emit (if (string-prefix-p gitdir cwd) "true" "false") "\n")))
                ((and (string= a "--prefix")
                      (equal (last args) '("--prefix")))
                 (ngit--die "fatal: --prefix requires an argument"))
                ;; Git 2.47.3 has no --git-path=PATH spelling: show_flag
                ;; treats it like any other unknown flag.
                ((and (string-prefix-p "--git-path=" a) (not verify))
                 (funcall emit-arg a "\n"))
                ((string-prefix-p "--git-path=" a) (funcall no-single))
                ((progn
                   (require 'ngit-cli-options)
                   (ngit-cli-options--known-option-p "rev-parse" a))
                 (ngit--die "unsupported rev-parse option %s" a))
                (verify (funcall no-single))
                ;; builtin/rev-parse.c's cmd_rev_parse passes unknown flags
                ;; to show_flag, which prints them when --verify is absent.
                ;; Keep Git-known-but-unimplemented flags on the existing
                ;; unsupported-option path above.
                (t (funcall emit-arg a "\n"))))
         (t
          (let* ((range (ngit-rev-range repo a))
                 (shorthand (and (not range) (ngit-rev-parent-shorthand repo a))))
            (dolist (e (car range))
              (funcall show-rev (nth 0 e) (nth 1 e) (nth 2 e)))
            (dolist (msg (cdr range))
              (when (stringp msg) (ngit-native-write-stderr (concat msg "\n"))))
            (cond
             ((and range (null (cdr range))))
             (shorthand
              (let* ((suffix (string-match "\\^[!@-][0-9]*\\'" a))
                     (base (substring a 0 suffix))
                     (has-base (not (string-suffix-p "^@" a)))
                     (parent-number 0) (first has-base))
                (dolist (entry (cdr shorthand))
                  (let ((name nil))
                    (if first
                        (setq name base first nil)
                      (setq parent-number (1+ parent-number))
                      (when (or symbolic full-name)
                        (setq name (format "%s^%d" base
                                           (if (= (aref a (1+ suffix)) ?-)
                                               (let ((n (substring a (+ suffix 2))))
                                                 (if (string-empty-p n) 1
                                                   (string-to-number n)))
                                             parent-number)))))
                    (funcall show-rev (car entry) (cdr entry) name)))))
             (t
              ;; Like get_oid, a full object name need not exist.
              (let* ((excluded (string-prefix-p "^" a))
                     (name (if excluded (substring a 1) a))
                     (failure nil)
                     (hex (condition-case err
                              ;; Only an ordinary name exits quietly: ranges
                              ;; and X^! report a short reflog.
                              (let ((ngit-rev-quietly quiet)) (ngit-rev-parse repo name))
                            ;; X@{u} errors die; -q makes them an unknown name.
                            ;; A short reflog under -q exits 128 silently.
                            (ngit-fatal
                             (unless (and quiet (not (string-prefix-p ":" name))
                                          (string-search "@{" (substring name 0 (ngit-rev--colon name)))
                                          (not (equal (cadr err) "")))
                               (signal (car err) (cdr err))))
                            (error (setq failure (lambda ()
                                                   (ngit-rev-misspelt-error repo a err)))
                                   nil))))
                (cond
                 ;; Under --verify the one revision is printed last.
                 ((and hex verify) (setq count (1+ count) last (list hex excluded name)))
                 (hex (funcall show-rev hex excluded name))
                 (verify (funcall no-single))
                 (has-dashdash (ngit--die "fatal: bad revision '%s'" a))
                 (t
                  ;; The first non-revision starts the paths.
                  (setq as-is 1)
                  (funcall emit-arg a "\n")
                  (funcall verify-filename a t failure))))))))))
         (when verify
        (if (= count 1) (apply show-rev last) (funcall no-single))))
    0)))


(provide 'ngit-rev-parse)
;;; ngit-rev-parse.el ends here
