;;; ngit-init.el --- repository initialization -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-write)
(require 'ngit-config-edit)
(require 'ngit-branch)

(autoload 'ngit--shared-spec "ngit-shared")

(declare-function ngit--adjust-shared-permissions "ngit-shared" (path shared))
(declare-function ngit-setup--realpath "ngit-setup-cold" (path &optional missing-last))
(declare-function ngit--discovery-errno-string "ngit-discovery-kernel" (errno))
(declare-function syscall-direct nil (number a b c d e f))

;; The global and command-line settings do not change while init writes the
;; repository's own file, yet every read of them after one of the repository
;; parses everything again.  Within one initialization one read serves all.
(defvar ngit-init--global nil
  "(ENTRIES) once read, the symbol `unread' before, nil outside one.")

(defun ngit-init--global (key)
  "Return the last value of the lower-case KEY outside any repository."
  (let ((entries (if (consp ngit-init--global)
                     (car ngit-init--global)
                   (ngit-config-entries nil)))
        value)
    (when (eq ngit-init--global 'unread)
      (setq ngit-init--global (list entries)))
    (dolist (entry entries)
      (when (equal (car entry) key) (setq value (cdr entry))))
    value))

(defun ngit-init--valid-branch-p (name)
  (and (stringp name) (not (equal name ""))
       (ngit--valid-branch-name-p (concat "init/" name))))

(defun ngit-init--adjust (path shared)
  (when shared
    (require 'ngit-shared)
    (ngit--adjust-shared-permissions path shared)))

(defun ngit-init--mkdir (path shared)
  (unless (file-directory-p path)
    (ngit-make-directory path t)
    (ngit-init--adjust path shared)))

(defun ngit-init--copy-template (source target shared)
  "Copy missing entries from SOURCE into TARGET."
  (dolist (name (directory-files source nil nil t))
    (unless (string-prefix-p "." name)
      (let* ((from (expand-file-name name source))
             (to (expand-file-name name target))
             (link (file-symlink-p from))
             (exists (or (file-exists-p to) (file-symlink-p to))))
        (cond
         ((and (not link) (file-directory-p from)
               (or (not exists) (and (file-directory-p to) (not (file-symlink-p to)))))
          (ngit-init--mkdir to shared)
          (ngit-init--copy-template from to shared))
         (exists nil)
         (link (make-symbolic-link link to))
         ((file-regular-p from)
          (ngit-write-file to (ngit--read-file from) t nil
                           (ngit-native-creation-mode
                            (if (zerop (logand (file-modes from) #o111)) #o666 #o777)))
          (ngit-init--adjust to shared))
         (t (ngit--die "fatal: cannot copy '%s' to '%s': unsupported file type" from to)))))))

(defun ngit-init--extension-value (key value allowed)
  (unless (stringp value)
    (ngit-native-write-stderr (format "error: missing value for '%s'\n" key))
    (ngit--config-bad-line))
  (when (and allowed (not (member value allowed)))
    (ngit-native-write-stderr (format "error: invalid value for '%s': '%s'\n" key value))
    (ngit--config-bad-line)))

(defun ngit-init--extension-problem (label extensions)
  (format "%s extension%s found:\n\t%s" label
          (if (cdr extensions) "s" "")
          (mapconcat #'identity (nreverse extensions) "\n\t")))

(defun ngit-init--repository-format (dir &optional repo)
  "Check the repository format declared in DIR/config.
REPO, when given, makes messages name the file as Git does."
  (let ((file (concat (file-name-as-directory dir) "config")))
    (when (file-exists-p file)
      (let* (version storage unknown version-one
            (ngit--config-entry-callback
             (lambda (entry)
               (let ((key (car entry)) (value (cdr entry)))
                 (cond
                  ((equal key "core.repositoryformatversion")
                   (setq version (ngit--config-entry-int entry (concat "file:" file))))
                  ((string-prefix-p "extensions." key)
                   (let ((name (substring key (length "extensions."))))
                     (pcase name
                       ("objectformat"
                        (ngit-init--extension-value key value '("sha1" "sha256"))
                        (push name version-one))
                       ("refstorage"
                        (ngit-init--extension-value key value '("files" "reftable"))
                        (setq storage value)
                        (push name version-one))
                       ("noop-v1" (push name version-one))
                       ("partialclone" (ngit-init--extension-value key value nil))
                       ((or "preciousobjects" "worktreeconfig")
                        (ngit--config-boolean-value value key))
                       ("noop" nil)
                       (_ (push name unknown))))))))))
        (ngit--config-read file repo nil nil
                           (if repo (ngit--config-display-file file repo) file))
        (cond
         ((and version (> version 1))
          (format "Expected git repo version <= 1, found %d" version))
         ((and (eq version 0) version-one)
          (ngit-init--extension-problem "repo version is 0, but v1-only" version-one))
         ((and (eq version 1) unknown)
          (ngit-init--extension-problem "unknown repository" unknown))
         ((and (eq version 1) (equal storage "reftable"))
          (format "ref storage format '%s' is not supported by ngit" storage)))))))

(defun ngit-init--template (template target shared)
  (let* ((configured (ngit-init--global "init.templatedir"))
         (directory
          (or template (getenv "GIT_TEMPLATE_DIR")
              (and (stringp configured)
                   (if (string-prefix-p "~" configured)
                       (expand-file-name configured)
                     configured))))
         (source (or directory "/usr/share/git-core/templates")))
    (cond
     ((equal source "") nil)
     ((file-accessible-directory-p source)
      (let ((problem (ngit-init--repository-format source)))
        (if problem
            (ngit-native-write-stderr
             (format "warning: not copying templates from '%s': %s\n" source problem))
          (ngit-init--copy-template source target shared))))
     (directory
      (ngit-native-write-stderr (format "warning: templates not found in %s\n" source)))
     (t
      (dolist (dir '("branches" "hooks" "info"))
        (ngit-init--mkdir (expand-file-name dir target) shared))
      (dolist (entry '(("description" . "Unnamed repository; edit this file 'description' to name the repository.\n")
                       ("info/exclude" . "# git ls-files --others --exclude-from=.git/info/exclude\n# Lines that start with '#' are comments.\n# For a project mostly in C, the following would be a good set of\n# exclude patterns (uncomment them if you want to use them):\n# *.[oa]\n# *~\n")))
        (let ((path (expand-file-name (car entry) target)))
          (unless (or (file-exists-p path) (file-symlink-p path))
            (ngit-write-file path (cdr entry) t)
            (ngit-init--adjust path shared))))))))

(defun ngit-init--format (option env key supported unavailable description)
  (let ((selected (or option (getenv env)))
        (configured (ngit-init--global key)))
    (when (and selected (not (member selected (list supported unavailable))))
      (ngit--die "fatal: unknown %s '%s'" description selected))
    (unless selected
      (when (stringp configured)
        (if (member configured (list supported unavailable))
            (setq selected configured)
          (ngit-native-write-stderr
           (format "warning: unknown %s '%s'\n" description configured)))))
    (when (equal selected unavailable)
      (ngit--die "fatal: %s '%s' is not supported by ngit" description unavailable))))

(defun ngit-init--shared (value key)
  "Return Git's config spelling and permission mask for shared VALUE."
  (when value (ngit--shared-spec value key)))

(defconst ngit-init--branch-hint
  "hint: Using 'master' as the name for the initial branch. This default branch name\nhint: is subject to change. To configure the initial branch name to use in all\nhint: of your new repositories, which will suppress this warning, call:\nhint:\nhint: \tgit config --global init.defaultBranch <name>\nhint:\nhint: Names commonly chosen instead of 'master' are 'main', 'trunk' and\nhint: 'development'. The just-created branch can be renamed via this command:\nhint:\nhint: \tgit branch -m <name>\n")

(defun ngit-init--head (repo branch quiet)
  (let ((env (getenv "GIT_TEST_DEFAULT_INITIAL_BRANCH_NAME"))
        (configured (ngit-init--global "init.defaultbranch"))
        (head (expand-file-name "HEAD" (ngit-repo-gitdir repo))))
    (if (or (file-exists-p head) (file-symlink-p head))
        (when branch
          (ngit-native-write-stderr
           (format "warning: re-init: ignored --initial-branch=%s\n" branch)))
      (let ((name (or branch env (and (stringp configured) configured) "master")))
        (unless (ngit-init--valid-branch-p name)
          (if branch
              (ngit--die "fatal: invalid initial branch name: '%s'" branch)
            (ngit--die "fatal: invalid branch name: init.defaultBranch = %s" name)))
        (unless (or quiet branch env (stringp configured) ngit--no-advice)
          (ngit-native-write-stderr ngit-init--branch-hint))
        (ngit-ref-write repo "HEAD" (concat "ref: refs/heads/" name))
        head))))

(defun ngit-init-repository (path bare branch &optional template gitdir options)
  "Initialize PATH and return its repository vector.
BARE and BRANCH select layout and initial branch. TEMPLATE and GITDIR override
their defaults. OPTIONS may specify :shared, :object-format, :ref-format,
:quiet, and :separate (write a gitfile at PATH/.git)."
  (let ((ngit-init--global 'unread))
    (car (ngit-init--repository path bare branch template gitdir options))))

(defun ngit-init--repository (path bare branch template gitdir options)
  "Return the repository and whether its HEAD was already present."
  (let* ((root (ngit--discovery-expand path default-directory))
         (dotgit (expand-file-name ".git" root))
         (gitdir (file-name-as-directory (or gitdir (if bare root dotgit))))
         (repo (ngit--make-repo gitdir (and (not bare) root)))
         (common (ngit--common-directory gitdir default-directory))
         (head (expand-file-name "HEAD" gitdir))
         reinit object-format
         (shared-value (plist-get options :shared))
         (shared-spec (or (and shared-value (ngit-init--shared shared-value "arg"))
                          (and (not shared-value)
                               (ngit-init--shared (ngit-config-get repo "core.sharedrepository")
                                                 "core.sharedrepository"))))
         (shared (cdr shared-spec))
         (original-shared shared)
         (op (getenv "GIT_OBJECT_DIRECTORY"))
         (objects (if op (ngit--discovery-expand op default-directory)
                    (expand-file-name "objects" common))))
    (aset repo 1 common)
    (let ((problem (ngit-init--repository-format common)))
      (when problem (ngit--die "fatal: %s" problem)))
    (unless (plist-get options :formats-checked)
      (setq object-format (ngit-init--resolve-formats options nil)))
    (condition-case err
        (ngit-make-directory gitdir t)
      (file-error
       (ngit--die-with 1 "%s: %s" (directory-file-name gitdir)
                       (ngit-init--mkdir-error gitdir err))))
    (when (plist-get options :separate)
      (ngit-write-file dotgit (encode-coding-string
                              (format "gitdir: %s\n" (directory-file-name gitdir)) 'utf-8)))
    (ngit-init--mkdir common nil)
    (ngit-init--template template common shared)
    (setq reinit (or (file-exists-p head) (file-symlink-p head)))
    (if reinit
        (let ((existing (or (ngit-config-get repo "extensions.objectformat") "sha1"))
              (asked (plist-get options :object-format)))
          (when (and asked (not (equal asked existing)))
            (ngit--die "fatal: attempt to reinitialize repository with different hash"))
          (ngit-hash-use existing))
      (ngit-hash-use (or object-format (plist-get options :resolved-format)
                         (ngit-init--object-format options))))
    (unless shared-value
      (setq shared-spec (ngit-init--shared (ngit-config-get repo "core.sharedrepository")
                                           "core.sharedrepository")
            shared (cdr shared-spec)))
    (let ((refs (expand-file-name "refs" gitdir)))
      (ngit-init--mkdir refs shared)
      (ngit-init--adjust refs shared)
      (ngit-init--mkdir (expand-file-name "heads" refs) shared)
      (ngit-init--mkdir (expand-file-name "tags" refs) shared))
    ;; One write of a new file instead of one per key.
    (let (writes)
      (push (cons "core.repositoryformatversion"
                  (if (equal ngit-hash-name "sha256") "1" "0"))
            writes)
      (push (cons "core.filemode" (if (ngit-windows-p) "false" "true")) writes)
      (when (ngit-windows-p) (push (cons "core.symlinks" "false") writes))
      (push (cons "core.bare" (if bare "true" "false")) writes)
      (unless bare
        ;; None of the writes above can set this key.
        (unless (ngit-config-get repo "core.logallrefupdates")
          (push (cons "core.logallrefupdates" "true") writes))
        (when (and (not (plist-get options :separate))
                   (not (equal gitdir (file-name-as-directory dotgit))))
          (push (cons "core.worktree" (directory-file-name root)) writes)))
      (when (equal ngit-hash-name "sha256")
        (push (cons "extensions.objectformat" "sha256") writes))
      (ngit-config-set-batch repo (nreverse writes)))
    (let ((new-head (ngit-init--head repo branch (or (not (plist-member options :quiet))
                                                    (plist-get options :quiet)))))
      (when new-head (ngit-init--adjust new-head shared)))
    (when shared
      (ngit-config-set-batch repo (list (cons "core.sharedrepository" (car shared-spec))
                                        (cons "receive.denyNonFastforwards" "true")))
      (when (and original-shared (not reinit))
        (ngit-init--adjust (expand-file-name "config" common) shared))
      (ngit-init--adjust gitdir shared))
    (ngit-init--mkdir objects shared)
    (ngit-init--mkdir (expand-file-name "info" objects) shared)
    (ngit-init--mkdir (expand-file-name "pack" objects) shared)
    (cons repo reinit)))

(defun ngit-init--mkdir-error (path error-data)
  (let ((parent (file-name-directory (directory-file-name path))))
    (if (and (file-directory-p parent) (not (file-writable-p parent)))
        "Permission denied"
      (nth 2 error-data))))

(defun ngit-init--canonical (path)
  (if (ngit-windows-p)
      (file-truename path)
    (require 'ngit-setup-cold)
    (or (ngit-setup--realpath path t) path)))

(defun ngit-init--target (path)
  (if (null path)
      default-directory
    (when (equal path "") (ngit--die "fatal: cannot mkdir : No such file or directory"))
    (let ((dir (if (string-prefix-p "/" path) "/" default-directory)))
      (dolist (component (split-string path "/" t))
        (let ((next (expand-file-name (concat "./" component) dir)))
          (unless (file-directory-p next)
            (when (file-exists-p next)
              (ngit--die "fatal: cannot mkdir %s: File exists" path))
            (condition-case err
                (ngit-make-directory next)
              (file-error
               (ngit--die "fatal: cannot mkdir %s: %s" path
                          (ngit-init--mkdir-error next err)))))
          (setq dir (file-name-as-directory (ngit-init--canonical next)))))
      dir)))

(defun ngit-init--gitfile-target (file)
  (let ((line (ngit--trim-eol (ngit--read-file file))))
    (unless (and (string-prefix-p "gitdir: " line) (> (length line) 8))
      (ngit--die "fatal: invalid gitfile format: %s" file))
    (let* ((name (substring line 8))
           (raw (if (string-prefix-p "/" name) name
                  (concat (file-name-directory file) name)))
           (dir (ngit--discovery-expand name (file-name-directory file))))
      (unless (and (file-exists-p (expand-file-name "HEAD" dir))
                   (file-directory-p (expand-file-name "objects" dir))
                   (file-directory-p (expand-file-name "refs" dir)))
        (ngit--die "fatal: not a git repository: %s" raw))
      (file-name-as-directory (ngit-init--canonical dir)))))

(defun ngit-init--move (old new)
  "Move a git directory OLD to NEW using rename semantics."
  (if (ngit-windows-p)
      (condition-case err
          (ngit-rename-file old new t)
        (file-error (ngit--die "fatal: unable to move %s to %s: %s" old new (nth 2 err))))
    ;; Lisp rename-file treats an existing directory as a container.
    (let ((from (nl-ffi-memory-cstring (encode-coding-string old 'utf-8)))
          (to (nl-ffi-memory-cstring (encode-coding-string new 'utf-8))))
      (unwind-protect
          (let ((rc (syscall-direct 82 (nl-ffi-memory-address from)
                                   (nl-ffi-memory-address to) 0 0 0 0)))
            (when (< rc 0)
              (require 'ngit-discovery-kernel)
              (ngit--die "fatal: unable to move %s to %s: %s" old new
                         (or (cdr (assq (- rc) '((17 . "File exists")
                                                (18 . "Invalid cross-device link")
                                                (22 . "Invalid argument")
                                                (39 . "Directory not empty"))))
                             (ngit--discovery-errno-string (- rc))))))
        (nl-ffi-memory-release from)
        (nl-ffi-memory-release to)))))

(defun ngit-init--object-format (options)
  "Return the object format that OPTIONS, the environment or config ask for."
  (let ((selected (or (plist-get options :object-format) (getenv "GIT_DEFAULT_HASH"))))
    (when (and selected (not (member selected '("sha1" "sha256"))))
      (ngit--die "fatal: unknown hash algorithm '%s'" selected))
    (let ((configured (ngit-init--global "init.defaultobjectformat")))
      (when (stringp configured)
        (if (member configured '("sha1" "sha256"))
            (unless selected (setq selected configured))
          (ngit-native-write-stderr
           (format "warning: unknown hash algorithm '%s'\n" configured)))))
    (or selected "sha1")))

(defun ngit-init--resolve-formats (options check-unsupported)
  "Check the formats that OPTIONS ask for and return the object format.
With CHECK-UNSUPPORTED only refuse what ngit lacks; Git finds a wrong name
after it has made the directory."
  (let ((option (plist-get options :ref-format))
        (object (unless check-unsupported (ngit-init--object-format options))))
    (if check-unsupported
        (when (equal (or option (getenv "GIT_DEFAULT_REF_FORMAT")
                         (ngit-init--global "init.defaultrefformat"))
                     "reftable")
          (ngit--die "fatal: ref storage format 'reftable' is not supported by ngit"))
      (ngit-init--format option "GIT_DEFAULT_REF_FORMAT" "init.defaultrefformat"
                         "files" "reftable" "ref storage format"))
    object))

(defun ngit-cmd-init (_repo args)
  "Implement Git's init command for ARGS."
  (let ((ngit-init--global 'unread)
        (bare ngit--bare-option) quiet branch template separate shared object ref paths literal)
    (while args
      (unless literal (setq args (ngit--short-options args "init" "q" "b" nil)))
      (let* ((arg (pop args))
             (equal-pos (and (not literal) (string-prefix-p "--" arg) (string-search "=" arg)))
             (option (if equal-pos (substring arg 0 equal-pos) arg))
             (value (and equal-pos (substring arg (1+ equal-pos)))))
        (cond
         (literal (push arg paths))
         ((ngit--option-stop-p arg) (setq literal t))
         ((equal arg "-h") (ngit--option-help "init"))
         ((member arg '("-q" "--quiet")) (setq quiet t))
         ((equal arg "--no-quiet") (setq quiet nil))
         ((equal arg "--bare") (setq bare t))
         ((equal arg "--no-bare") (setq bare nil))
         ((equal option "--shared") (setq shared (or value "group")))
         ((equal arg "--no-template") (setq template nil))
         ((equal arg "--no-initial-branch") (setq branch nil))
         ((equal arg "--no-separate-git-dir") (setq separate nil))
         ((equal arg "--no-object-format") (setq object nil))
         ((equal arg "--no-ref-format") (setq ref nil))
         ((member option '("-b" "--initial-branch" "--template" "--separate-git-dir"
                           "--object-format" "--ref-format"))
          (setq value (or value (pop args) (ngit--option-missing "init" option)))
          (pcase option
            ((or "-b" "--initial-branch") (setq branch value))
            ("--template" (setq template value))
            ("--separate-git-dir" (setq separate value))
            ("--object-format" (setq object value))
            ("--ref-format" (setq ref value))))
         ((and (not (equal arg "-")) (string-prefix-p "-" arg))
          (ngit--option-error "init" arg "error: unknown option '%s'" arg))
         (t (push arg paths)))))
    (when (cdr paths)
      (ngit-native-write-stderr
       "usage: git init [-q | --quiet] [--bare] [--template=<template-directory>]\n         [--separate-git-dir <git-dir>] [--object-format=<format>]\n         [--ref-format=<format>]\n         [-b <branch-name> | --initial-branch=<branch-name>]\n         [--shared[=<permissions>]] [<directory>]\n")
      (ngit--die-with 129 ""))
    (when shared (ngit-init--shared shared "arg"))
    (when (and bare separate)
      (ngit--die "fatal: options '--separate-git-dir' and '--bare' cannot be used together"))
    (let* ((options (list :quiet quiet :shared shared :object-format object :ref-format ref))
           (separate-dir (and separate (ngit--discovery-worktree-path separate default-directory)))
           (template (if (and template (not (equal template "")))
                         (directory-file-name (ngit--discovery-expand template default-directory))
                       template)))
      (ngit-init--resolve-formats options t)
      (let* ((target (ngit-init--target (car paths)))
             (default-directory target)
             (environment (getenv "GIT_DIR"))
             (worktree (getenv "GIT_WORK_TREE"))
             (git-name (if (and bare (or paths (null environment))) target
                         (or environment ".git")))
             (location (directory-file-name (ngit--discovery-expand git-name target)))
             (root (if worktree (ngit--discovery-worktree-path worktree target)
                     (file-name-directory location)))
             (gitfile (file-regular-p location))
             (original (if gitfile (ngit-init--gitfile-target location)
                         (file-name-as-directory (ngit-init--canonical location))))
             (gitdir (or separate-dir original)))
        (when (and worktree (or bare (null environment)))
          (ngit--die "fatal: GIT_WORK_TREE (or --work-tree=<directory>) not allowed without specifying GIT_DIR (or --git-dir=<directory>)"))
        (setq bare (or bare (and (not worktree)
                                 (not (equal (file-name-nondirectory location) ".git")))))
        (when (and bare separate)
          (ngit--die "fatal: --separate-git-dir incompatible with bare repository"))
        (setq options (plist-put options :resolved-format
                                 (ngit-init--resolve-formats options nil)))
        (when separate-dir
          (let ((problem (ngit-init--repository-format
                          (ngit--common-directory original target))))
            (when problem (ngit--die "fatal: %s" problem)))
          (let ((destination (directory-file-name separate-dir)))
            (when (file-regular-p destination)
              (setq gitdir (ngit-init--gitfile-target destination)))
            (when (and (file-directory-p original) (not (equal original gitdir)))
              (ngit-init--move (directory-file-name original) (directory-file-name gitdir)))))
        (setq options (plist-put options :formats-checked t))
        (setq options (plist-put options :separate (or separate gitfile)))
        (let* ((result (ngit-init--repository root bare branch template gitdir options))
               (repo (car result))
               (reinit (cdr result)))
          (unless quiet
            (let ((kind (if (ngit-init--shared (or shared (ngit-config-get repo "core.sharedrepository"))
                                              "core.sharedrepository")
                            "shared Git" "Git")))
              (ngit--emit
               (format "%s %s repository in %s\n"
                       (if reinit "Reinitialized existing" "Initialized empty") kind gitdir))))))))
  0)

(provide 'ngit-init)
;;; ngit-init.el ends here
