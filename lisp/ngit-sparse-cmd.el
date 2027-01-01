;;; ngit-sparse-cmd.el --- git sparse-checkout -*- lexical-binding: t; -*-

;;; Commentary:

;; The sparse-checkout command.  The index is always written full: a request
;; for a sparse index sets index.sparse, which Git may act on later.

;;; Code:

(require 'ngit-cli)
(require 'ngit-add)
(require 'ngit-checkout)
(require 'ngit-sparse)
(require 'ngit-match)
(require 'ngit-config-edit)
(require 'subr-x)
(declare-function ngit--last-slash "ngit-paths")

(defconst ngit-sparse--usage
  "usage: git sparse-checkout (init | list | set | add | reapply | disable | check-rules) [<options>]\n")

(defconst ngit-sparse--usages
  '(("set" . "usage: git sparse-checkout set [--[no-]cone] [--[no-]sparse-index] [--skip-checks] (--stdin | <patterns>)

    --[no-]cone           initialize the sparse-checkout in cone mode
    --[no-]sparse-index   toggle the use of a sparse index
    --skip-checks         skip some sanity checks on the given paths that might give false positives
    --stdin               read patterns from standard in

")
    ("add" . "usage: git sparse-checkout add [--skip-checks] (--stdin | <patterns>)

    --skip-checks         skip some sanity checks on the given paths that might give false positives
    --[no-]stdin          read patterns from standard in

")
    ("list" . "usage: git sparse-checkout list\n\n")
    ("init" . "usage: git sparse-checkout init [--cone] [--[no-]sparse-index]

    --[no-]cone           initialize the sparse-checkout in cone mode
    --[no-]sparse-index   toggle the use of a sparse index

")
    ("reapply" . "usage: git sparse-checkout reapply [--[no-]cone] [--[no-]sparse-index]

    --[no-]cone           initialize the sparse-checkout in cone mode
    --[no-]sparse-index   toggle the use of a sparse index

")
    ("disable" . "usage: git sparse-checkout disable\n\n")
    ("check-rules" . "usage: git sparse-checkout check-rules [-z] [--skip-checks][--[no-]cone] [--rules-file <file>]

    -z                    terminate input and output files by a NUL character
    --[no-]cone           when used with --rules-file interpret patterns as cone mode patterns
    --[no-]rules-file <file>
                          use patterns in <file> instead of the current ones.

")))

(defun ngit-sparse--usage-die (message usage)
  (ngit-native-write-stderr (concat (and message (concat message "\n")) usage))
  (ngit--die-with 129 ""))

(defun ngit-sparse--options (sub args allowed)
  "Parse ARGS of subcommand SUB.  Return (OPTIONS . OPERANDS).
ALLOWED lists the accepted option names."
  (let ((options nil) (operands nil) (usage (cdr (assoc sub ngit-sparse--usages))))
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("--" "--end-of-options"))
          (setq operands (append (reverse args) operands) args nil))
         ((equal arg "-h") (ngit-sparse--usage-die nil usage))
         ((and (equal arg "-z") (member "z" allowed)) (push '(z . t) options))
         ((and (> (length arg) 2) (string-prefix-p "--" arg))
          (let* ((eq (string-search "=" arg))
                 (name (substring arg 2 eq))
                 (no (string-prefix-p "no-" name))
                 (base (if no (substring name 3) name)))
            (unless (and (member base allowed)
                         (or (not no) (not (member base '("skip-checks")))))
              (ngit-sparse--usage-die (format "error: unknown option `%s'" (substring arg 2))
                                      usage))
            (if (not (equal base "rules-file"))
                (push (cons (intern base) (not no)) options)
              (push (cons 'rules-file
                          (cond (no nil)
                                (eq (substring arg (1+ eq)))
                                (args (pop args))
                                (t (ngit-native-write-stderr
                                    "error: option `rules-file' requires a value\n")
                                   (ngit--die-with 129 ""))))
                    options))))
         ((and (> (length arg) 1) (string-prefix-p "-" arg))
          (ngit-sparse--usage-die (format "error: unknown switch `%c'" (aref arg 1)) usage))
         (t (push arg operands)))))
    (cons options (nreverse operands))))

(defun ngit-sparse--stdin-lines (nul)
  (let* ((text (ngit-native-read-stdin))
         (lines (split-string text (if nul "\0" "\n"))))
    (when (equal (car (last lines)) "") (setq lines (butlast lines)))
    (if nul lines
      (mapcar (lambda (l) (if (string-suffix-p "\r" l) (substring l 0 -1) l)) lines))))

(defun ngit-sparse--unquote (line)
  (if (not (string-prefix-p "\"" line)) line
    (require 'ngit-attr-parse)
    (let ((decoded (ngit--attr-unquote line)))
      (unless (and decoded (= (cdr decoded) (length line)))
        (ngit--die "fatal: unable to unquote C-style string '%s'" line))
      (car decoded))))

(defun ngit-sparse--normalize (prefix path)
  "Join PREFIX and PATH, resolving `.' and `..' and repeated slashes."
  (let ((parts nil))
    (dolist (part (split-string (if (string= prefix "") path (concat prefix "/" path)) "/" t))
      (cond ((equal part "."))
            ((equal part "..")
             (if parts (pop parts)
               (when (string= prefix "")
                 (ngit--die "fatal: could not normalize path %s" path))
               (ngit--die "fatal: '%s' is outside repository at '%s'" path
                          (directory-file-name (ngit-repo-toplevel (ngit-discover))))))
            (t (push part parts))))
    (mapconcat #'identity (nreverse parts) "/")))

(defun ngit-sparse--escape (dir)
  (if (not (string-match-p "[][*?\\\\]" dir)) dir
    (replace-regexp-in-string "[][*?\\\\]" "\\\\\\&" dir)))

(defun ngit-sparse--cone-text (dirs)
  "Return the pattern file that includes the directories DIRS recursively."
  (let ((recursive (make-hash-table :test 'equal))
        (parents (make-hash-table :test 'equal))
        (kept nil) (above nil) (out '("/*\n!/*/\n")))
    (dolist (d dirs) (unless (string= d "") (puthash d t recursive)))
    (maphash (lambda (d _)
               (let ((slash (ngit--last-slash d)))
                 (unless (and slash (ngit-sparse--below-p recursive (substring d 0 slash)))
                   (push d kept))))
             recursive)
    (dolist (d kept)
      (let (slash (p d))
        (while (setq slash (ngit--last-slash p))
          (setq p (substring p 0 slash))
          (puthash p t parents))))
    (maphash (lambda (p _) (push p above)) parents)
    (dolist (p (sort above #'string<))
      (let ((e (ngit-sparse--escape p)))
        (push (concat "/" e "/\n!/" e "/*/\n") out)))
    (dolist (d (sort kept #'string<))
      (push (concat "/" (ngit-sparse--escape d) "/\n") out))
    (apply #'concat (nreverse out))))

(defun ngit-sparse--write-file (repo text)
  (let ((file (ngit-sparse-file repo)))
    (make-directory (file-name-directory file) t)
    (let ((lock (ngit-lock file 'defer)))
      (ngit-commit-lock lock text))))

(defun ngit-sparse--config (repo writes)
  "Apply WRITES, a list of (KEY . VALUE), to REPO's config.worktree."
  (unless (ngit-config-bool repo "extensions.worktreeConfig" nil)
    (ngit-config-set repo "extensions.worktreeConfig" "true"))
  (let ((ngit-config-file-override
         (expand-file-name "config.worktree" (ngit-repo-gitdir repo))))
    (dolist (write writes)
      (ngit-config-set repo (car write) (cdr write)))))

(defun ngit-sparse--bool (value) (if value "true" "false"))

(defun ngit-sparse--set-config (repo options default-cone)
  "Make REPO sparse, with the mode that OPTIONS or DEFAULT-CONE select."
  (let* ((given (assq 'cone options))
         (cone (cond (given (cdr given))
                     ((ngit-config-bool repo "core.sparseCheckout" nil)
                      (ngit-config-bool repo "core.sparseCheckoutCone" t))
                     (t default-cone)))
         (index (assq 'sparse-index options)))
    (ngit-sparse--config
     repo (append (list (cons "core.sparseCheckout" "true")
                        (cons "core.sparseCheckoutCone" (ngit-sparse--bool cone)))
                  (and index (list (cons "index.sparse" (ngit-sparse--bool (cdr index)))))))
    cone))

(defun ngit-sparse--untracked-dirs (repo index m)
  "Delete tracked directories outside cone M that hold nothing to keep.
Git removes their ignored files with them and keeps any directory with an
untracked file, with a warning."
  (when (and m (aref m 0) (not (aref m 1)))
    (let ((entries (aref index 0)) (state (make-hash-table :test 'equal))
          (order nil) (top (file-name-as-directory (ngit-repo-toplevel repo))))
      ;; A directory outside the cone is kept when anything below it is
      ;; still wanted in the work tree.
      (dotimes (i (length entries))
        (let* ((e (aref entries i)) (path (aref e 0)) (start 0) slash
               (wanted (or (/= (aref e 3) 0) (not (memq 'skip-worktree (aref e 5))))))
          (while (setq slash (ngit--byte-pos path ?/ start))
            (let* ((d (substring path 0 slash))
                   (old (gethash d state)))
              (unless (or (gethash d (aref m 2)) (ngit-sparse--below-p (aref m 3) d))
                (unless old (push d order))
                (puthash d (if (or wanted (eq old 'kept)) 'kept 'sparse) state)))
            (setq start (1+ slash)))))
      (ngit-wt-setup top)
      (dolist (dir (sort order #'string<))
        ;; Only the topmost of the directories that can go is examined.
        (let ((st (and (eq (gethash dir state) 'sparse)
                       (let ((slash (ngit--last-slash dir)))
                         (not (and slash (eq (gethash (substring dir 0 slash) state) 'sparse))))
                       (ngit-wt-lstat dir))))
          (when (and st (= (ngit-wt-mode st) ngit-mode-tree))
            (if (or (car (ngit-add-untracked repo (list dir) (ngit--tracked-set entries)))
                    ;; Never delete a repository, even an ignored one.
                    (ngit-sparse--holds-git-p
                     (expand-file-name (decode-coding-string dir 'utf-8) top)))
                (ngit-native-write-stderr
                 (format "warning: directory '%s/' contains untracked files, but is not in the sparse-checkout cone\n"
                         dir))
              (ngit-sparse--delete-tree
               (expand-file-name (decode-coding-string dir 'utf-8) top)))))))))

(defun ngit-sparse--holds-git-p (dir)
  (let ((found nil))
    (dolist (name (directory-files dir nil nil t))
      (unless (or found (member name '("." "..")))
        (let ((file (concat dir "/" name)))
          (setq found (or (equal name ".git")
                          (and (eq (car (file-attributes file)) t)
                               (ngit-sparse--holds-git-p file)))))))
    found))

(defun ngit-sparse--delete-tree (dir)
  (dolist (name (directory-files dir nil nil t))
    (unless (member name '("." ".."))
      (let ((file (concat dir "/" name)))
        (if (eq (car (file-attributes file)) t)
            (ngit-sparse--delete-tree file)
          (ngit-delete-file file)))))
  (ngit-delete-directory dir))

(defun ngit-sparse--update (repo m)
  "Bring the work tree of REPO in line with matcher M."
  (ngit-sparse-reapply repo m t)
  (aset repo 6 nil)
  (ngit-sparse--untracked-dirs repo (ngit-read-index repo) m))

(defun ngit-sparse--recursive-dirs (m)
  (let (out) (maphash (lambda (d _) (push d out)) (aref m 3)) (sort out #'string<)))

(defun ngit-sparse--existing-lines (repo)
  (let ((file (ngit-sparse-file repo)))
    (and (file-exists-p file) (ngit-sparse-lines (ngit--read-file file)))))

(defun ngit-sparse--check-shape (arg)
  "Die when ARG does not look like a directory, as cone mode requires."
  (cond
   ((string-prefix-p "/" arg)
    (ngit--die "fatal: specify directories rather than patterns (no leading slash)"))
   ((string-prefix-p "!" arg)
    (ngit--die "fatal: specify directories rather than patterns.  If your directory starts with a '!', pass --skip-checks"))
   ((string-match-p "[][*?\\\\]" arg)
    (ngit--die "fatal: specify directories rather than patterns.  If your directory really has any of '*?[]\\' in it, pass --skip-checks"))))

(defun ngit-sparse--check (repo cone args)
  "Die or warn about questionable ARGS, as git's sanity checks do."
  (when (and cone (not (string= (ngit-paths-prefix repo) "")))
    (let ((top (ngit-repo-toplevel repo)))
      (dolist (arg args)
        (when (and (string-prefix-p "/" arg)
                   (not (file-in-directory-p (expand-file-name arg) top)))
          (ngit--die "fatal: '%s' is outside repository at '%s'" arg (directory-file-name top))))))
  (let ((entries (ngit-index-entries repo)))
    (when cone (mapc #'ngit-sparse--check-shape args))
    (dolist (arg args)
      (let ((entry (and (not (string= arg ""))
                        (ngit-index-lookup entries (string-remove-prefix "/" arg)))))
        (when (and entry (/= (aref entry 2) ngit-mode-gitlink))
          (cond
           (cone
            (ngit--die "fatal: '%s' is not a directory; to treat it as a directory anyway, rerun with --skip-checks"
                       arg))
           ((not (string-prefix-p "/" arg))
            (ngit-native-write-stderr
             (format "warning: pass a leading slash before paths such as '%s' if you want a single file (see NON-CONE PROBLEMS in the git-sparse-checkout manual).\n"
                     arg)))))))))

(defun ngit-sparse--modify (repo sub args)
  "Implement set and add."
  (let* ((add (equal sub "add"))
         (parsed (ngit-sparse--options
                  sub args (if add '("skip-checks" "stdin")
                             '("cone" "sparse-index" "skip-checks" "stdin"))))
         (options (car parsed))
         (stdin (cdr (assq 'stdin options)))
         (prefix (ngit-paths-prefix repo))
         (was (ngit-config-bool repo "core.sparseCheckout" nil))
         (cone (cond ((assq 'cone options) (cdr (assq 'cone options)))
                     (was (ngit-config-bool repo "core.sparseCheckoutCone" t))
                     (t (not add))))
         (words (if stdin (ngit-sparse--stdin-lines nil) (cdr parsed))))
    (when (and add (not was)) (ngit--die "fatal: no sparse-checkout to add to"))
    (when (and (not cone) (not (string= prefix "")))
      (ngit--die "fatal: please run from the toplevel directory in non-cone mode"))
    (when cone
      (setq words (mapcar (if stdin #'ngit-sparse--unquote #'identity) words)))
    ;; Git records the settings before it looks at the arguments.
    (unless add (ngit-sparse--set-config repo options t))
    (unless (cdr (assq 'skip-checks options))
      (ngit-sparse--check repo cone (if (and cone (not stdin))
                                        (mapcar (lambda (w)
                                                  (if (or (string= prefix "") (string-prefix-p "/" w)) w
                                                    (concat prefix "/" w)))
                                                words)
                                      words)))
    (let ((text
           (if cone
               (let ((dirs (mapcar (lambda (w) (ngit-sparse--normalize (if stdin "" prefix) w))
                                   words)))
                 (when add
                   (let ((old (ngit-sparse--existing-lines repo)))
                     (when old
                       (let ((m (ngit-sparse--cone old)))
                         (unless m
                           (ngit--die "fatal: existing sparse-checkout patterns do not use cone mode"))
                         (setq dirs (append (ngit-sparse--recursive-dirs m) dirs))))))
                 (ngit-sparse--cone-text dirs))
             (let ((lines (append (and add (ngit-sparse--existing-lines repo)) words)))
               (when (and (not add) (not words) (not stdin))
                 (setq lines '("/*" "!/*/")))
               (mapconcat (lambda (l) (concat l "\n")) lines "")))))
      (ngit-sparse--write-file repo text)
      (ngit-sparse--update repo (ngit-sparse-compile (ngit-sparse-lines text) cone)))))

(defun ngit-sparse--list (repo args)
  (ngit-sparse--options "list" args nil)
  (unless (ngit-config-bool repo "core.sparseCheckout" nil)
    (ngit--die "fatal: this worktree is not sparse"))
  (let ((file (ngit-sparse-file repo)))
    (if (not (file-exists-p file))
        (ngit-native-write-stderr
         "warning: this worktree is not sparse (sparse-checkout file may not exist)\n")
      (let* ((lines (ngit-sparse--existing-lines repo))
             (m (and (ngit-config-bool repo "core.sparseCheckoutCone" t)
                     (ngit-sparse--cone lines))))
        (if m
            (dolist (dir (ngit-sparse--recursive-dirs m))
              (ngit--emit (ngit-quote-path dir) "\n"))
          (dolist (line lines) (ngit--emit line "\n")))))))

(defun ngit-sparse--check-rules (repo args)
  (let* ((options (car (ngit-sparse--options "check-rules" args
                                             '("z" "skip-checks" "cone" "rules-file"))))
         (z (cdr (assq 'z options)))
         (rules (cdr (assq 'rules-file options)))
         (cone (if (assq 'cone options) (cdr (assq 'cone options))
                 (or rules (ngit-config-bool repo "core.sparseCheckoutCone" t))))
         (m (if rules
                (let* ((file (expand-file-name rules))
                       (lines (split-string
                               (if (file-exists-p file) (ngit--read-file file)
                                 (ngit--die "fatal: could not open '%s' for reading" rules))
                               "\n" t)))
                  (ngit-sparse-compile
                   (if cone
                       (ngit-sparse-lines
                        (ngit-sparse--cone-text
                         (mapcar (lambda (l) (ngit-sparse--normalize "" (ngit-sparse--unquote l)))
                                 lines)))
                     (ngit-sparse-lines (mapconcat #'identity lines "\n")))
                   cone))
              (let ((file (ngit-sparse-file repo)))
                (and (file-exists-p file)
                     (ngit-sparse-compile (ngit-sparse--existing-lines repo) cone))))))
    (dolist (line (ngit-sparse--stdin-lines z))
      (let ((path (if z line (ngit-sparse--unquote line))))
        (when (ngit-sparse-in-p m path)
          (ngit--emit (if z (concat path "\0") (concat (ngit-quote-path path) "\n"))))))))

(defun ngit-sparse-clone (repo)
  "Make the new REPO of `clone --sparse' a cone checkout of its root files."
  (ngit-sparse--set-config repo nil t)
  (ngit-sparse--write-file repo "/*\n!/*/\n"))

(defun ngit-cmd-sparse-checkout (repo args)
  (let ((sub (car args)) (rest (cdr args)))
    (cond
     ((equal sub "-h") (ngit-sparse--usage-die nil (concat ngit-sparse--usage "\n")))
     ((not sub)
      (ngit-sparse--usage-die "error: need a subcommand" (concat ngit-sparse--usage "\n")))
     ((not (assoc sub ngit-sparse--usages))
      (ngit-sparse--usage-die
       (if (string-prefix-p "-" sub) (format "error: unknown option `%s'" (string-trim-left sub "-+"))
         (format "error: unknown subcommand: `%s'" sub))
       (concat ngit-sparse--usage "\n"))))
    (ngit-require-worktree repo)
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (pcase sub
      ((or "set" "add") (ngit-sparse--modify repo sub rest))
      ("list" (ngit-sparse--list repo rest))
      ("check-rules" (ngit-sparse--check-rules repo rest))
      ("init"
       (let ((options (car (ngit-sparse--options "init" rest '("cone" "sparse-index")))))
         (let ((cone (ngit-sparse--set-config repo options t)))
           (unless (file-exists-p (ngit-sparse-file repo))
             (ngit-sparse--write-file repo "/*\n!/*/\n"))
           (ngit-sparse--update repo (ngit-sparse-compile (ngit-sparse--existing-lines repo)
                                                          cone)))))
      ("reapply"
       (unless (ngit-config-bool repo "core.sparseCheckout" nil)
         (ngit--die "fatal: must be in a sparse-checkout to reapply sparsity patterns"))
       (let ((options (car (ngit-sparse--options "reapply" rest '("cone" "sparse-index")))))
         (when options (ngit-sparse--set-config repo options t))
         (ngit-sparse--update repo (ngit-sparse-load repo))))
      ("disable"
       (ngit-sparse--options "disable" rest nil)
       ;; Include everything while the settings still say sparse, so that
       ;; reading the index drops the bit of files that are already there.
       (ngit-sparse--update repo (ngit-sparse-compile '("/*") nil))
       (ngit-sparse--config repo '(("core.sparseCheckout" . "false")
                                   ("core.sparseCheckoutCone" . "false")
                                   ("index.sparse" . "false")))
       ;; Store a sparse index whole again.
       (aset repo 6 nil)
       (let ((index (ngit-read-index repo)))
         (when (plist-get (ngit-index-extra index) :trees)
           (ngit-write-index repo index (aref index 0) (ngit-ct-root index))))))
  0))

(provide 'ngit-sparse-cmd)
;;; ngit-sparse-cmd.el ends here
