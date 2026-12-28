;;; ngit-clean.el --- remove untracked work-tree files -*- lexical-binding: t; -*-

;;; Commentary:

;; Implements the non-interactive clean modes.  The walker keeps ignored
;; entries visible while deciding whether a whole directory can be removed;
;; this is the distinction between "dir/" and individual paths in Git's
;; clean output.

;;; Code:

(require 'ngit-add)

(defun ngit-clean--path-item (repo arg)
  "Return ARG as a repository-relative unibyte path."
  (let* ((top (file-name-as-directory (ngit-repo-toplevel repo)))
         (abs (directory-file-name (expand-file-name arg default-directory)))
         (rel (cond ((string= (file-name-as-directory abs) top) "")
                    ((string-prefix-p top abs) (substring abs (length top)))
                    (t "../"))))
    (when (string-prefix-p "../" rel)
      (ngit--die "fatal: %s: '%s' is outside repository at '%s'"
                 arg arg (directory-file-name top)))
    (encode-coding-string rel 'utf-8)))

(defun ngit-clean--compile-pathspecs (repo args)
  (let ((items
         (mapcar (lambda (arg)
                   (when (string= arg "")
                     (ngit--die "fatal: empty string is not a valid pathspec. please use . instead if you meant to match all paths"))
                   (or (ngit-pathspec-compile repo arg)
                       (ngit-pathspec-compile repo (concat ":()" arg))))
                 (or args '(".")))))
    (if (seq-every-p (lambda (item) (aref item 4)) items)
        (cons (ngit-pathspec-compile repo ":().") items)
      items)))

(defun ngit-clean--literal-prefix (item)
  ;; The compiler's fixed prefix already treats the invocation directory
  ;; literally; rescanning from zero would interpret its metacharacters.
  (if (aref item 3) (substring (aref item 0) 0 (aref item 7))
    (aref item 9)))

(defvar ngit-clean--prefixes nil)
(defvar ngit-clean--display-prefix "")
(defvar ngit-clean--cwd nil)
(defvar ngit-clean--from-cwd nil)
(defvar ngit-clean--removal-prefix nil)

(defun ngit-clean--descend-p (items path)
  "Whether git walks into directory PATH for ITEMS instead of taking it whole.
dir.c ranks a positive item which names the directory, exactly or by a
wildcard, above one which may lead into it, and that above one which
merely covers it."
  (let ((directory (concat path "/")) (named nil) (leading nil))
    (dolist (item items)
      (unless (aref item 4)
        (let* ((pattern (aref item 0)) (prefix (aref item 7))
               (fixed (aref item 9))
               (spelled (if (aref item 5) (concat pattern "/") pattern))
               (wild (< (length fixed) (length pattern))))
          (when (or (and (aref item 5) (string= spelled directory))
                    (and wild (string-prefix-p (substring pattern 0 prefix) directory)
                         (ngit-wildmatch (substring spelled prefix)
                                         (substring directory prefix)
                                         (aref item 2) (aref item 3))))
            (setq named t))
          (when (or (and (> (length pattern) (length directory))
                         (string-prefix-p directory pattern))
                    (and wild (string-prefix-p fixed directory)))
            (setq leading t)))))
    (and leading (not named))))

(defun ngit-clean--quiet-names (top directory)
  "The entries of DIRECTORY from TOP, nil when it cannot be read.
The walk itself warns about such a folder."
  (condition-case nil
      (ngit--dir-names (concat top (decode-coding-string directory 'utf-8)))
    (file-error nil)))

(defun ngit-clean--match-below-p (items top directory)
  "Whether ITEMS select a file or a directory below DIRECTORY, from TOP."
  (seq-some (lambda (name)
              (let* ((path (concat directory name)) (st (ngit-wt-lstat path)))
                (and st (if (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)
                            (or (and (ngit-pathspec-match-p items (concat path "/"))
                                     (not (ngit-clean--descend-p items path)))
                                ;; A repository of its own is not looked into.
                                (and (not (ngit-clean--repository-p
                                           (expand-file-name
                                            (decode-coding-string path 'utf-8) top)))
                                     (ngit-clean--match-below-p
                                      items top (concat path "/"))))
                          (ngit-pathspec-match-p items path)))))
            (ngit-clean--quiet-names top directory)))

(defun ngit-clean--excluded-directory-p (items path)
  "Whether an exclusion in ITEMS names the directory PATH, slash included.
git does not walk into such a directory unless it holds tracked files."
  (let ((directory (concat path "/")))
    (seq-some (lambda (item)
                (and (aref item 4) (ngit-pathspec-item-match-p item directory)))
              items)))

(defun ngit-clean--linked-p (top common)
  "Whether a folder named by COMMON, below TOP, is a symbolic link."
  (let ((path (directory-file-name (concat top (decode-coding-string common 'utf-8))))
        (stop (directory-file-name top))
        (linked nil))
    (while (and (not linked) (> (length path) (length stop)))
      (setq linked (file-symlink-p path)
            path (directory-file-name (file-name-directory path))))
    linked))

(defun ngit-clean--final-p (items common linked ignored-only candidate)
  "Whether CANDIDATE, a folder with its slash, passes the whole pathspec.
This is the second look git takes at what its walk collected.  Git reads
nothing outside COMMON, the folder the positive items share, so only
CANDIDATE below it, or an ancestor of it, stays; it reaches no ancestor
through a symbolic link, which LINKED reports.  Ignored folders under
IGNORED-ONLY are not matched again."
  (and (or (string-prefix-p common candidate)
           (and (not linked) (string-suffix-p "/" candidate)
                (string-prefix-p candidate common)))
       (or ignored-only
           (ngit-pathspec-match-p items candidate))))

(defun ngit-clean--whole-directory-p (items top path)
  "Whether Git removes directory PATH, which ITEMS match, as one entry.
A directory with subdirectories needs a match below it."
  (let ((directory (concat path "/")))
    (or (not (seq-some (lambda (name)
                         (let ((st (ngit-wt-lstat (concat directory name))))
                           (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))))
                       (ngit-clean--quiet-names top directory)))
        (ngit-clean--match-below-p items top directory))))

(defun ngit-clean--pathspec-class (items top path dirp)
  "Return full, partial, or nil for PATH below TOP against compiled ITEMS."
  (if (and (ngit-pathspec-match-p items (if dirp (concat path "/") path))
           (or (not dirp)
               (and (not (ngit-clean--descend-p items path))
                    (ngit-clean--whole-directory-p items top path))))
      'full
    (and dirp
         (let ((directory (concat path "/")))
           (seq-some (lambda (prefix)
                       (or (string-prefix-p prefix directory)
                           (string-prefix-p directory prefix))) ngit-clean--prefixes))
         'partial)))

(defun ngit-clean--untracked-class (items top path)
  "Like `ngit-pathspec-untracked-class', walking into PATH as git does."
  (let ((class (ngit-pathspec-untracked-class items path)))
    (if (and (eq class 'full)
             (or (ngit-clean--descend-p items path)
                 (not (ngit-clean--whole-directory-p items top path))))
        'partial class)))

(defun ngit-clean--ignored-class (items path)
  "Admit ignored directory PATH by positive lexical ITEMS.
Git skips full pathspec matching for ignored directories.  The preliminary
nowildcard-prefix check still bounds traversal, with case folding limited
to the pattern after the invocation prefix.  Leading ignored ancestors
are admitted whole too (dir.c treat_leading_path).
Two things git does are left out on purpose, since they delete what the
user did not select: `clean -X sub' also takes ignored folders of `sub2',
and an exclusion does not protect an ignored folder."
  (let ((directory (concat path "/")) (selected nil) (excluded nil))
    (dolist (item items)
      (if (aref item 4)
          (when (ngit-pathspec-item-match-p item directory) (setq excluded t))
        (let* ((pattern (aref item 0)) (prefix (aref item 9))
               (name directory) (fixed (substring pattern 0 (aref item 7))))
          ;; Git's simple_length stops at metacharacters in the literal cwd,
          ;; then clamps nowildcard_len to the invocation prefix.  Preserve
          ;; that ignored-admission rule without wildcard-matching the cwd.
          (when (and (not (aref item 1)) (ngit--glob-special-p fixed 0))
            (setq prefix fixed))
          (when (or (not (aref item 3))
                    (string-prefix-p fixed name) (string-prefix-p name fixed))
            (when (aref item 3)
              (setq pattern (downcase pattern) prefix (downcase prefix)
                    name (downcase name)))
            (when (or (if (< (length prefix) (length pattern))
                          (string-prefix-p prefix name)
                        (ngit-paths-covers-p pattern (substring name 0 -1)))
                      (string-prefix-p name prefix))
              (setq selected 'full))))))
    (and (not excluded) selected)))

(defun ngit-clean--display (path)
  (let ((display
         (if (and ngit-clean--removal-prefix
                  (string-prefix-p (car ngit-clean--removal-prefix) path))
             ;; remove_dirs keeps the selected ancestor's lexical ../ path
             ;; while recursing, including when it reaches the original cwd.
             (concat (cdr ngit-clean--removal-prefix)
                     (substring path (length (car ngit-clean--removal-prefix))))
           (ngit-paths-relative ngit-clean--display-prefix path))))
    (ngit-quote-path (if (and ngit-clean--from-cwd
                              (not (string-prefix-p "../" display))
                              (not (string-prefix-p "./" display)))
                         (concat "./" display) display))))

(defun ngit-clean--tracked-under-p (entries dir)
  (ngit-index-dir-p entries (concat dir "/")))

(defun ngit-clean--basename-start (path)
  (let ((i (1- (length path))))
    (while (and (>= i 0) (/= (aref path i) ?/)) (setq i (1- i)))
    (1+ i)))

(defun ngit-clean--repository-p (directory)
  "Whether DIRECTORY holds a repository, as is_nonbare_repository_dir does.
A `.git' which leads nowhere does not protect the folder."
  (let ((dotgit (expand-file-name ".git" (file-name-as-directory directory))))
    (cond
     ((file-directory-p dotgit) (ngit-clean--git-directory-p dotgit))
     ((file-regular-p dotgit)
      ;; A gitfile which cannot be read is kept.
      (or (not (file-readable-p dotgit))
          (let ((data (ngit--trim-eol (ngit--read-file dotgit))))
            (and (> (length data) 8) (string-prefix-p "gitdir: " data)
                 (ngit-clean--git-directory-p
                  (ngit--discovery-expand
                   (substring data 8)
                   (file-name-as-directory directory))))))))))

(defun ngit-clean--git-directory-p (dir)
  "Whether DIR is a git directory, its HEAD included."
  (let ((head (expand-file-name "HEAD" dir)))
    (and (ngit--git-directory-p dir)
         (let ((target (file-symlink-p head)))
           (if target (string-prefix-p "refs/" target)
             (and (file-readable-p head)
                  (let ((case-fold-search nil))
                    (string-match-p
                     "\\`\\(ref:[ \t\n\r]*refs/\\|[0-9a-fA-F]\\{40\\}\\)"
                     (ngit--read-file head)))))))))

;; Under -X everything in an ignored folder is ignored, whatever its own name.
(defvar ngit-clean--inside nil)

(defvar ngit-clean--failed nil "Non-nil once something could not be removed.")

(defun ngit-clean--names (abs dir)
  "The entries of ABS, repository folder DIR, in the order git reads them.
Warn and return nil when the folder cannot be read."
  (condition-case err
      (ngit--dir-names abs)
    (file-error
     (ngit-native-write-stderr
      (format "warning: could not open directory '%s': %s\n"
              (decode-coding-string dir 'utf-8)
              (if (stringp (nth 2 err)) (nth 2 err) "Permission denied")))
     nil)))

(defun ngit-clean--visit (entries top dir)
  "Warn for unreadable folders in the ignored folder DIR, which git still
reads because of the tracked ENTRIES below it."
  (dolist (name (ngit-clean--names (concat top (decode-coding-string dir 'utf-8)) dir))
    (when (ngit-clean--tracked-under-p entries (concat dir name))
      (ngit-clean--visit entries top (concat dir name "/")))))

(defun ngit-clean--warn (name reason)
  "Report that NAME stays for REASON; git goes on and exits 1."
  (setq ngit-clean--failed t)
  (ngit-native-write-stderr
   (ngit-refname-bytes
    (format "warning: failed to remove %s: %s\n"
            (ngit-refname-text (ngit-clean--display name)) reason))))

(defun ngit-clean--remove (abs name &optional directory)
  "Delete the file, or empty DIRECTORY, at ABS; return non-nil when gone.
NAME is what a warning calls it."
  (let ((reason nil))
    (condition-case err
        (if directory (ngit-delete-directory abs) (ngit-delete-file abs))
      (file-error (setq reason (and (stringp (nth 2 err)) (nth 2 err)))))
    ;; A file deletion which failed does not always signal.
    (or (not (or (file-symlink-p abs) (file-exists-p abs)))
        (progn (ngit-clean--warn name (or reason "Permission denied")) nil))))

(defun ngit-clean--scan (repo entries top dir stack cmd-stack pathspecs
                              remove-dirs ignored-all ignored-only force)
  "Return (CANDIDATES . PROTECTED) below DIR.
PROTECTED means the directory contains something this invocation must keep."
  (let* ((abs (concat top (decode-coding-string dir 'utf-8)))
         ;; Under -x only the -e patterns in CMD-STACK exclude.
         (own (and (not ignored-all)
                   (ngit-read-ignore-file
                    (concat (file-name-as-directory abs) ".gitignore") dir t)))
         (stack (if own (cons (ngit-compile-ignore own) stack) stack))
         (candidates nil) (protected nil))
    (dolist (name (ngit-clean--names abs dir))
      (let* ((path (concat dir name))
             (st (ngit-wt-lstat path))
             (dirp (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)))
             (tracked (and st (ngit-index-lookup entries path)))
             (tracked-under (and dirp (ngit-clean--tracked-under-p entries path)))
             (class (and st
                         (if (and dirp (not tracked-under)
                                  (or ignored-only (ngit-pathspec-attr-p pathspecs)))
                             ;; DIR_SHOW_IGNORED_TOO admits an ignored directory
                             ;; before attribute matching; clean -X removes it
                             ;; whole if its literal prefix can be relevant.
                             (if (and ignored-only
                                      (or ngit-clean--inside
                                          (ngit-excluded-p
                                           (if cmd-stack (cons cmd-stack stack) stack)
                                           path (ngit-clean--basename-start path) t)))
                                 (ngit-clean--ignored-class pathspecs path)
                               (ngit-clean--untracked-class pathspecs top path))
                           (unless (and dirp (not tracked-under)
                                        (ngit-clean--excluded-directory-p pathspecs path))
                             (ngit-clean--pathspec-class pathspecs top path dirp))))))
        ;; Ordinary clean must retain ignored content even when pathspec
        ;; matching would skip it or descend through a partial directory.
        ;; Otherwise a selected ancestor could be collapsed around that data.
        ;; -x admits it, while -X has its own ignored-directory admission.
        (when (and st (not ignored-only)
                   (ngit-excluded-p (if cmd-stack (cons cmd-stack stack) stack)
                                    path (ngit-clean--basename-start path) dirp))
          (when (and class tracked-under remove-dirs)
            (ngit-clean--visit entries top (concat path "/")))
          ;; With one -f git passes a repository over before it asks whether
          ;; it is ignored, so it does not keep its parent from being taken
          ;; whole; the removal then skips it.
          (unless (and dirp (< force 2) (not tracked-under)
                       (ngit-clean--repository-p
                        (expand-file-name (decode-coding-string path 'utf-8) top)))
            (setq protected t))
          (setq class nil))
        (when (and st class)
          (cond
           ((and tracked (or (not dirp) (= (aref tracked 2) ngit-mode-gitlink))))
           (tracked-under
            (let ((sub (let ((ngit-clean--inside
                              (or ngit-clean--inside
                                  (and ignored-only
                                       (ngit-excluded-p
                                        (if cmd-stack (cons cmd-stack stack) stack)
                                        path (ngit-clean--basename-start path) t)))))
                         (ngit-clean--scan
                          repo entries top (concat path "/") stack cmd-stack
                          pathspecs remove-dirs ignored-all ignored-only force))))
              (setq candidates (append (car sub) candidates)
                    protected (or protected (cdr sub)))))
           (dirp
            (let* ((nested (ngit-clean--repository-p
                            (expand-file-name
                             (decode-coding-string path 'utf-8) top)))
                   (excluded (or ngit-clean--inside
                                 (ngit-excluded-p
                                  (if cmd-stack (cons cmd-stack stack) stack)
                                  path (ngit-clean--basename-start path) t))))
              (cond
               ((and nested (< force 2)))
               ;; A repository is never walked into: what a pathspec could
               ;; only select inside it stays, and so does its parent.
               ((and nested (eq class 'partial)) (setq protected t))
               ((eq class 'partial)
                (let ((sub (let ((ngit-clean--inside
                                  (or ngit-clean--inside (and ignored-only excluded))))
                             (ngit-clean--scan
                              repo entries top (concat path "/") stack cmd-stack
                              pathspecs remove-dirs ignored-all ignored-only force))))
                  (setq candidates (append (car sub) candidates)
                        protected (or protected (cdr sub)))))
               ;; -X without -d still removes the ignored files of a folder
               ;; which also holds other content.  Scan as -d would to tell
               ;; such a folder from a wholly ignored one, and keep the
               ;; folders themselves.
               ((and ignored-only (not remove-dirs) (not excluded) (not nested))
                (let ((sub (ngit-clean--scan
                            repo entries top (concat path "/") stack cmd-stack
                            pathspecs t ignored-all ignored-only force)))
                  (when (cdr sub)
                    (setq candidates
                          (append (seq-remove (lambda (p) (string-suffix-p "/" p))
                                              (car sub))
                                  candidates)))
                  (setq protected t)))
               ((not remove-dirs) (setq protected t))
               ;; A repository of its own is one opaque entry, never searched.
               ((and nested (not excluded))
                (if ignored-only
                    (setq protected t)
                  (unless tracked (push (concat path "/") candidates))))
               ((and ignored-only excluded)
                (unless tracked (push (concat path "/") candidates)))
               ((and ignored-only (not excluded))
                (let ((sub (ngit-clean--scan
                            repo entries top (concat path "/") stack cmd-stack
                            pathspecs remove-dirs ignored-all ignored-only force)))
                  (if (and (car sub) (not (cdr sub)))
                      (unless tracked (push (concat path "/") candidates))
                    (setq candidates (append (car sub) candidates)
                          ;; Empty or non-ignored content keeps this directory.
                          protected t))))
               ((and (not ignored-all) excluded) (setq protected t))
               (t
                (let ((sub (ngit-clean--scan
                            repo entries top (concat path "/") stack cmd-stack
                            pathspecs remove-dirs ignored-all ignored-only force)))
                  (if (cdr sub)
                      (setq candidates (append (car sub) candidates)
                            protected t)
                    (unless tracked (push (concat path "/") candidates))))))))
           (t
            (let ((excluded (or ngit-clean--inside
                                (ngit-excluded-p
                                 (if cmd-stack (cons cmd-stack stack) stack)
                                 path (ngit-clean--basename-start path) nil))))
              (cond ((and ignored-only excluded) (push path candidates))
                    (ignored-only (setq protected t))
                    ((and (not ignored-all) excluded) (setq protected t))
                    (t (push path candidates)))))))))
    (cons candidates protected)))

(defun ngit-clean--delete-directory (directory rel force dry-run quiet
                                              &optional warn-name)
  "Remove DIRECTORY recursively and return non-nil when it is gone.
REL is its repository-relative name without a trailing slash, and WARN-NAME
what a warning calls it.  With fewer
than two FORCE flags, retain nested repositories.  If that leaves this
directory in place, report successfully removed direct children as Git's
remove_dirs does."
  (let* ((cwd-p (string= (directory-file-name (file-truename directory)) ngit-clean--cwd))
         (ngit-clean--from-cwd (or ngit-clean--from-cwd cwd-p))
         (gone t) (deleted nil))
    ;; An unsorted list is in the reverse of the order git reads.
    (dolist (path (nreverse (condition-case nil
                                (directory-files directory t nil t)
                              ;; rmdir below still removes it when empty.
                              (file-error nil))))
      (let ((name (file-name-nondirectory path)))
        (unless (member name '("." ".."))
          (let* ((bytes (if (multibyte-string-p name)
                            (encode-coding-string name 'utf-8) name))
                 (child (concat rel "/" bytes)))
            (cond
             ((file-symlink-p path)
              (if (or dry-run (ngit-clean--remove path child))
                  (push child deleted)
                (setq gone nil)))
             ((file-directory-p path)
              (if (and (< force 2) (ngit-clean--repository-p path))
                  (progn
                    (setq gone nil)
                    (unless quiet
                      (ngit--emit (if dry-run "Would skip repository "
                                    "Skipping repository ")
                                  (ngit-clean--display child) "\n")))
                (if (ngit-clean--delete-directory
                     path child force dry-run quiet)
                    (push child deleted)
                  (setq gone nil))))
             (t
              (if (or dry-run (ngit-clean--remove path child))
                  (push child deleted)
                (setq gone nil))))))))
    (when (and gone cwd-p)
      (ngit--emit (if dry-run "Would refuse to remove current working directory\n"
                    "Refusing to remove current working directory\n"))
      (setq gone nil))
    (when (and gone (not dry-run))
      (setq gone (ngit-clean--remove directory (or warn-name rel) t)))
    (if gone
        t
      (unless quiet
        (dolist (path (nreverse deleted))
          (ngit--emit (if dry-run "Would remove " "Removing ")
                      (ngit-clean--display path) "\n")))
      nil)))

;;;###autoload
(defun ngit-cmd-clean (repo args)
  "Implement clean -n/-f/-d/-x/-X/-e with pathspecs."
  (ngit-require-worktree repo)
  (let ((dry-run nil) (force 0) (remove-dirs nil) (ignored-all nil)
        (ignored-only nil) (quiet nil) (excludes nil) (paths nil) (interactive nil)
        (ngit-clean--display-prefix (ngit-paths-prefix repo)))
    (while args
      (let ((arg (pop args)))
        (cond
         ((ngit--option-stop-p arg) (setq paths (append (reverse args) paths) args nil))
         ((member arg '("--dry-run")) (setq dry-run t))
         ((string= arg "--interactive") (setq interactive t))
         ((string= arg "--no-interactive") (setq interactive nil))
         ((string= arg "--quiet") (setq quiet t))
         ((string= arg "--no-quiet") (setq quiet nil))
         ((member arg '("--force")) (setq force (1+ force)))
         ((string= arg "--exclude")
          (unless args
            (require 'ngit-cli-options)
            (ngit-cli-options--missing-option-value "clean" "--exclude"))
          (push (pop args) excludes))
         ((string-prefix-p "--exclude=" arg) (push (substring arg 10) excludes))
         ((string-prefix-p "--" arg)
          (require 'ngit-cli-options)
          (or (ngit-cli-options--option-error "clean" arg "error: unknown option `%s'" arg)
              (ngit--die-with 129 "error: unknown option `%s'" arg)))
         ((and (> (length arg) 1) (= (aref arg 0) ?-))
          (let ((i 1))
            (while (< i (length arg))
              (pcase (aref arg i)
                (?n (setq dry-run t))
                (?f (setq force (1+ force)))
                (?d (setq remove-dirs t))
                (?x (setq ignored-all t))
                (?X (setq ignored-only t))
                (?q (setq quiet t))
                (?i (setq interactive t))
                (?e
                 (let ((value (if (< (1+ i) (length arg))
                                  (substring arg (1+ i))
                                (unless args
                                  (progn (require 'ngit-cli-options)
                                         (ngit-cli-options--missing-option-value "clean" "-e")))
                                (pop args))))
                   (push value excludes)
                   (setq i (length arg))))
                (_
                 (require 'ngit-cli-options)
                 (or (ngit-cli-options--option-error
                      "clean" (concat "-" (char-to-string (aref arg i)))
                      "error: unknown switch `%c'" (aref arg i))
                     (ngit--die-with 129 "error: unknown switch `%c'" (aref arg i)))))
              (setq i (1+ i)))))
         (t (push arg paths)))))
    (setq paths (nreverse paths) excludes (nreverse excludes))
    (when (and ignored-all ignored-only)
      (ngit--die "fatal: options '-x' and '-X' cannot be used together"))
    (when (and (not dry-run) (not interactive) (= force 0)
               (ngit-config-bool repo "clean.requireforce" t))
      (ngit--die
       "fatal: clean.requireForce is true and -f not given: refusing to clean"))
    (when paths (setq remove-dirs t))
    (let* ((top (file-name-as-directory (ngit-repo-toplevel repo)))
           (entries (ngit-index-entries repo))
           (standard (unless ignored-all (ngit-ignore-global-patterns repo)))
           (cmd (and excludes
                     (ngit-compile-ignore
                      (let ((out nil))
                        (dolist (pattern excludes)
                          (push (ngit-parse-pattern pattern "") out))
                        out))))
           (specs (ngit-clean--compile-pathspecs repo paths))
           (ngit-clean--prefixes
            (mapcar #'ngit-clean--literal-prefix
                    (seq-filter (lambda (item) (not (aref item 4))) specs)))
           (ngit-clean--cwd (directory-file-name
                            (file-truename (or ngit--invocation-directory default-directory))))
           (scan nil) (candidates nil) (ngit-clean--failed nil))
      (ngit-pathspec-directory-warning repo specs (not ignored-all) entries)
      (ngit-wt-setup top)
      (setq scan (ngit-clean--scan repo entries top "" standard cmd specs
                                   remove-dirs ignored-all ignored-only force)
            candidates (let* ((common (ngit-pathspec--walk-prefix specs))
                              (linked (ngit-clean--linked-p top common)))
                         (seq-filter
                          (lambda (c)
                            (ngit-clean--final-p
                             specs common linked ignored-only c))
                          (sort (delete-dups (car scan)) #'string<))))
      (when (and interactive candidates)
        ;; Nothing is deleted before the menu has returned.
        (require 'ngit-interactive-menu)
        (setq candidates
              (ngit-interactive-menu-clean
               repo (mapcar (lambda (path)
                              (cons (ngit-paths-relative ngit-clean--display-prefix path)
                                    path))
                            candidates))))
      (dolist (path candidates)
        ;; A path which left while the menu waited is passed over, as git
        ;; looks at each one again.
        (let* ((dirp (string-suffix-p "/" path))
               (rel (if dirp (substring path 0 -1) path))
               (abs (expand-file-name (decode-coding-string rel 'utf-8) top))
               ;; git takes the kind from what is there now, not from the list.
               (folder (and (file-directory-p abs) (not (file-symlink-p abs))))
               (ngit-clean--removal-prefix
                (and folder
                     (cons (concat rel "/")
                           (ngit-paths-relative ngit-clean--display-prefix
                                                (concat rel "/"))))))
          (cond
           ((and interactive (not (file-exists-p abs)) (not (file-symlink-p abs))))
           ;; A folder which became a repository while the menu waited.
           ((and folder (< force 2) (ngit-clean--repository-p abs))
            (unless quiet
              (ngit--emit (if dry-run "Would skip repository " "Skipping repository ")
                          (ngit-clean--display path) "\n")))
           (folder
            (when (ngit-clean--delete-directory abs rel force dry-run quiet path)
              (unless quiet
                (ngit--emit (if dry-run "Would remove " "Removing ")
                            (ngit-clean--display path) "\n"))))
           ((or dry-run
                (not (or (file-exists-p abs) (file-symlink-p abs)))
                (ngit-clean--remove abs path))
            (unless quiet
              (ngit--emit (if dry-run "Would remove " "Removing ")
                          (ngit-clean--display path) "\n"))))))
      (if ngit-clean--failed 1 0))))

(provide 'ngit-clean)

;;; ngit-clean.el ends here
