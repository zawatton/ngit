;;; ngit-submodule.el --- the submodule command -*- lexical-binding: t; -*-

;;; Commentary:

;; git-submodule.sh parses the options; submodule--helper.c does the work.
;; `add' and `update' live in ngit-submodule-update.el and `summary' in
;; ngit-submodule-summary.el.

;;; Code:

(require 'ngit-submodule-common)
(require 'ngit-paths)
(require 'ngit-write)

(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit--flush "ngit-cli" ())
(declare-function ngit-exec-path-value "ngit-exec-path" ())
(declare-function ngit-config-set "ngit-config-edit" (repo key value &optional add))
(declare-function ngit-config-rename-section "ngit-config-edit" (repo old new &optional copy))
(declare-function ngit-config-cmd--set-file "ngit-config-cmd" (file key value &optional add))
(declare-function ngit-rm--print-files "ngit-rm" (files singular plural hint))
(declare-function ngit-worktree-cmd--delete-directory "ngit-worktree-cmd" (directory))
(declare-function ngit--literal-entry "ngit-log" (repo tree path))
(declare-function ngit-resolve-ref "ngit-rev" (repo name &optional depth))
(declare-function ngit-pathspec-gitlink-match-p "ngit-pathspec" (items path))
(declare-function ngit-pathspec-item-match-p "ngit-pathspec" (item path))
(declare-function syscall-direct nil (number a b c d e f))
(declare-function ptr-write-u8 nil (address offset value))
(declare-function ngit-peel "ngit-rev" (repo hex want &optional soft))

(autoload 'ngit-submodule-cmd-add "ngit-submodule-update")
(autoload 'ngit-submodule-cmd-update "ngit-submodule-update")
(autoload 'ngit-submodule-cmd-summary "ngit-submodule-summary")

(defconst ngit-submodule--commands
  '(("add" . ngit-submodule-cmd-add)
    ("update" . ngit-submodule-cmd-update)
    ("status" . ngit-submodule-cmd-status)
    ("init" . ngit-submodule-cmd-init)
    ("deinit" . ngit-submodule-cmd-deinit)
    ("sync" . ngit-submodule-cmd-sync)
    ("set-url" . ngit-submodule-cmd-set-url)
    ("set-branch" . ngit-submodule-cmd-set-branch)
    ("foreach" . ngit-submodule-cmd-foreach)
    ("summary" . ngit-submodule-cmd-summary)
    ("absorbgitdirs" . ngit-submodule-cmd-absorbgitdirs))
  "Subcommands: functions of REPO, ARGS and the leading QUIET flag.")

(defconst ngit-submodule--usage
  "usage: git submodule [--quiet] [--cached]
   or: git submodule [--quiet] add [-b <branch>] [-f|--force] [--name <name>] [--reference <repository>] [--] <repository> [<path>]
   or: git submodule [--quiet] status [--cached] [--recursive] [--] [<path>...]
   or: git submodule [--quiet] init [--] [<path>...]
   or: git submodule [--quiet] deinit [-f|--force] (--all| [--] <path>...)
   or: git submodule [--quiet] update [--init [--filter=<filter-spec>]] [--remote] [-N|--no-fetch] [-f|--force] [--checkout|--merge|--rebase] [--[no-]recommend-shallow] [--reference <repository>] [--recursive] [--[no-]single-branch] [--] [<path>...]
   or: git submodule [--quiet] set-branch (--default|--branch <branch>) [--] <path>
   or: git submodule [--quiet] set-url [--] <path> <newurl>
   or: git submodule [--quiet] summary [--cached|--files] [--summary-limit <n>] [commit] [--] [<path>...]
   or: git submodule [--quiet] foreach [--recursive] <command>
   or: git submodule [--quiet] sync [--recursive] [--] [<path>...]
   or: git submodule [--quiet] absorbgitdirs [--] [<path>...]")

(defvar ngit-submodule--cached nil
  "Non-nil when --cached came before the subcommand.")

(defun ngit-submodule-usage ()
  (ngit--die-with 1 "%s" ngit-submodule--usage))

(defun ngit-cmd-submodule (repo args)
  "Run \"submodule ARGS\" in REPO."
  (if (equal (car args) "-h")
      (progn (ngit--emit ngit-submodule--usage "\n") 0)
    (unless (and repo (ngit-repo-toplevel repo)
                 (ngit-repo-invocation-inside-worktree-p repo))
      (require 'ngit-exec-path)
      (ngit--die-with 1 "fatal: %s/git-submodule cannot be used without a working tree."
                      (ngit-exec-path-value)))
    ;; URLs found in submodules do not come from the user.
    (ngit-hook-setenv "GIT_PROTOCOL_FROM_USER" "0")
    (let (command quiet cached)
      (while (and args (not command))
        (let ((arg (car args)))
          (cond
           ((assoc arg ngit-submodule--commands) (setq command arg) (pop args))
           ((member arg '("-q" "--quiet")) (setq quiet t) (pop args))
           ((equal arg "--cached") (setq cached t) (pop args))
           (t (ngit-submodule-usage)))))
      (unless command (setq command "status"))
      (when (and cached (not (member command '("status" "summary"))))
        (ngit-submodule-usage))
      (let ((ngit-submodule--cached cached))
        (funcall (cdr (assoc command ngit-submodule--commands)) repo args quiet)))))

(defun ngit-submodule-options (args handle &optional no-end)
  "Consume the leading options of ARGS the way git-submodule.sh does.
HANDLE takes an option and the arguments after it, and returns the number
of those it used, or nil when it does not know the option.  Return the
remaining arguments.  NO-END means that \"--\" is not accepted."
  (let (done)
    (while (and args (not done))
      (let ((arg (car args)))
        (cond
         ((and (equal arg "--") (not no-end)) (pop args) (setq done t))
         ((string-prefix-p "-" arg)
          (let ((used (funcall handle arg (cdr args))))
            (unless used (ngit-submodule-usage))
            (setq args (nthcdr (1+ used) args))))
         (t (setq done t)))))
    args))

;;;; Modules of one repository

(defun ngit-submodule--prefix (repo)
  (ngit-paths-prefix repo))

(defun ngit-submodule-display (repo path super)
  "Return the name under which PATH of REPO is shown.
SUPER is the display path of the enclosing submodule with a slash, or nil."
  (ngit-submodule-file-name
   (if super
       (concat super path)
     (ngit-paths-relative (ngit-submodule--prefix repo) path))))

(defun ngit-submodule-directory (repo path)
  (file-name-as-directory
   (expand-file-name (ngit-submodule-file-name path) (ngit-repo-toplevel repo))))

(defun ngit-submodule-entries (repo paths)
  "Return the gitlinks of REPO's index that PATHS select, one per path.
Report every path that matches nothing and then exit with status 1."
  (let ((items (and paths (ngit-pathspec-items repo paths)))
        (entries (ngit-index-entries repo))
        (singles (mapcar (lambda (path) (car (ngit-pathspec-items repo (list path))))
                         paths))
        (seen (make-vector (length paths) nil))
        (last nil) (found nil) (missing nil))
    (dotimes (i (length entries))
      (let* ((entry (aref entries i))
             (path (aref entry 0))
             (gitlink (= (aref entry 2) #o160000))
             (j 0))
        (dolist (item singles)
          (unless (aref seen j)
            (when (if gitlink (ngit-pathspec-gitlink-match-p (list item) path)
                    (ngit-pathspec-item-match-p item path))
              (aset seen j t)))
          (setq j (1+ j)))
        (when (and gitlink (not (equal path last))
                   (or (null items) (ngit-pathspec-gitlink-match-p items path)))
          (setq last path)
          (push entry found))))
    (let ((j 0))
      (dolist (path paths)
        (let ((item (nth j singles)))
          (unless (or (aref seen j) (and (vectorp item) (aref item 4)))
            (setq missing t)
            (ngit-native-write-stderr
             (format "error: pathspec '%s' did not match any file(s) known to git\n" path))))
        (setq j (1+ j))))
    (when missing (ngit--die-with 1 ""))
    (nreverse found)))

(defun ngit-submodule-check-path (repo path)
  "Refuse to work through the submodule PATH if it could leave REPO."
  (let ((parts (split-string path "/"))
        (prefix nil))
    (while parts
      (let ((part (pop parts)))
        (when (member (downcase part) '("" "." ".." ".git"))
          (ngit--die "fatal: refusing unsafe submodule path '%s'"
                     (ngit-submodule-file-name path)))
        (setq prefix (if prefix (concat prefix "/" part) part))
        (when (file-symlink-p (expand-file-name (ngit-submodule-file-name prefix)
                                                (ngit-repo-toplevel repo)))
          (ngit--die (if parts
                         "error: expected '%s' in submodule path '%s' not to be a symbolic link"
                       "error: expected submodule path '%s%s' not to be a symbolic link")
                     (if parts (ngit-submodule-file-name prefix) "")
                     (ngit-submodule-file-name path)))))))

(defun ngit-submodule-gitdir (directory)
  "Return the git directory of the work tree DIRECTORY, or nil."
  (let ((dotgit (expand-file-name ".git" directory))
        (gitdir nil))
    (cond
     ((file-directory-p dotgit) (setq gitdir dotgit))
     ((file-regular-p dotgit)
      (let ((text (ngit--trim-eol (ngit--read-file dotgit))))
        (when (string-prefix-p "gitdir: " text)
          (setq gitdir (expand-file-name (ngit-submodule-file-name (substring text 8))
                                         directory))))))
    (and gitdir (file-directory-p gitdir)
         (ngit--git-directory-p (file-name-as-directory gitdir))
         (file-name-as-directory gitdir))))

(defun ngit-submodule-open (directory)
  "Return the repository checked out in DIRECTORY, or nil."
  (let ((gitdir (ngit-submodule-gitdir directory)))
    (and gitdir (ngit--make-repo gitdir (file-name-as-directory directory)))))

(defun ngit-submodule-nested (directory failure function)
  "Call FUNCTION in DIRECTORY; die with FAILURE when it fails."
  (condition-case err
      (let ((default-directory directory)
            (ngit--invocation-directory directory))
        (funcall function))
    (ngit-fatal
     (ngit--flush)
     (unless (equal (cadr err) "")
       (ngit-native-write-stderr (concat (cadr err) "\n")))
     (ngit--die "%s" failure))))

(defun ngit-submodule--no-url (display)
  (ngit--die "fatal: No url found for submodule path '%s' in .gitmodules" display))

(defun ngit-submodule--say (quiet fmt &rest args)
  (unless quiet (ngit--emit (apply #'format fmt args))))

(defun ngit-submodule--warn (fmt &rest args)
  (ngit--flush)
  (ngit-native-write-stderr (apply #'format fmt args)))

(defun ngit-submodule--set-config (repo key value)
  "Set KEY of REPO's own config to the byte string VALUE."
  (require 'ngit-config-edit)
  (ngit-config-set repo (ngit-submodule-file-name key)
                   (and value (ngit-submodule-file-name value))))

;;;; status

(defun ngit-submodule--describe (directory hex)
  "Return Git's name for commit HEX of the submodule in DIRECTORY, or nil."
  (let ((ways '(nil ("--tags") ("--contains") ("--all" "--always")))
        (name nil))
    (while (and ways (not name))
      (let ((result (ngit-submodule-spawn
                     directory
                     (append '("/bin/sh" "-c" "exec \"$@\" 2>/dev/null" "sh")
                             (ngit-submodule-self-command
                              (append '("describe") (pop ways) (list hex))))
                     'capture '("GIT_DIR=.git"))))
        (when (and (equal (car result) 0) (> (length (cdr result)) 0))
          (setq name (string-trim-right
                      (decode-coding-string (cdr result) 'utf-8) "\n")))))
    name))

(defun ngit-submodule--status (repo entries cached recursive quiet super)
  (let ((modules (ngit-submodule-modules repo)))
    (dolist (entry entries)
      (let* ((path (aref entry 0))
             (module (ngit-submodule-by-path modules path)))
        (unless module
          (ngit--die "fatal: no submodule mapping found in .gitmodules for path '%s'"
                     (ngit-submodule-file-name path)))
        (ngit-submodule-check-path repo path)
        (let* ((display (ngit-submodule-display repo path super))
               (directory (ngit-submodule-directory repo path))
               (sub (and (= (aref entry 3) 0)
                         (ngit-submodule-active-p repo module path)
                         (ngit-submodule-open directory)))
               (head (and sub (ngit-resolve-ref sub "HEAD")))
               (hex (ngit-hex (aref entry 1)))
               state)
          (cond
           ((> (aref entry 3) 0) (setq state "U" hex (make-string 40 ?0)))
           ((not sub) (setq state "-"))
           ((or (not head) (equal head hex)) (setq state " "))
           (t (setq state "+") (unless cached (setq hex head))))
          (unless quiet
            (let ((name (and (member state '(" " "+"))
                             (ngit-submodule--describe directory hex))))
              (ngit--emit state hex " " display (if name (concat " (" name ")") "") "\n")))
          (when (and recursive (member state '(" " "+")))
            (ngit-submodule-nested
             directory
             (format "fatal: failed to recurse into submodule '%s'"
                     (ngit-submodule-file-name path))
             (lambda ()
               (ngit-submodule--status sub (ngit-submodule-entries sub nil) cached t quiet
                                       (concat (encode-coding-string display 'utf-8)
                                               "/"))))))))))

(defun ngit-submodule-cmd-status (repo args quiet)
  (let ((cached ngit-submodule--cached) recursive)
    (setq args (ngit-submodule-options
                args (lambda (arg _rest)
                       (cond ((member arg '("-q" "--quiet")) (setq quiet t) 0)
                             ((equal arg "--cached") (setq cached t) 0)
                             ((equal arg "--recursive") (setq recursive t) 0)))))
    (ngit-submodule--status repo (ngit-submodule-entries repo args)
                            cached recursive quiet nil)
    0))

;;;; init

(defun ngit-submodule-cmd-init (repo args quiet)
  (setq args (ngit-submodule-options
              args (lambda (arg _rest)
                     (when (member arg '("-q" "--quiet")) (setq quiet t) 0))))
  (let ((entries (ngit-submodule-entries repo args))
        (modules (ngit-submodule-modules repo)))
    (when (and (not args) (ngit-config-get repo "submodule.active"))
      (setq entries (seq-filter
                     (lambda (entry)
                       (let ((path (aref entry 0)))
                         (ngit-submodule-active-p
                          repo (ngit-submodule-by-path modules path) path)))
                     entries)))
    (dolist (entry entries)
      (let* ((path (aref entry 0))
             (display (ngit-submodule-display repo path nil))
             (module (ngit-submodule-by-path modules path)))
        (unless module (ngit-submodule--no-url display))
        (let* ((name (plist-get module :name))
               (key (concat "submodule." name)))
          (unless (ngit-submodule-active-p repo module path)
            (ngit-submodule--set-config repo (concat key ".active") "true"))
          (unless (ngit-submodule-config repo name "url")
            (let ((url (plist-get module :url)))
              (unless (stringp url) (ngit-submodule--no-url display))
              (setq url (ngit-submodule-resolve-url repo url))
              (unless (ngit-submodule--set-config repo (concat key ".url") url)
                (ngit--die "fatal: Failed to register url for submodule path '%s'" display))
              (unless quiet
                (ngit-submodule--warn "Submodule '%s' (%s) registered for path '%s'\n"
                                      (ngit-submodule-file-name name)
                                      (ngit-submodule-file-name url) display))))
          (when (and (plist-get module :update)
                     (not (ngit-submodule-config repo name "update")))
            (unless (ngit-submodule--set-config repo (concat key ".update")
                                                (plist-get module :update))
              (ngit--die "fatal: Failed to register update mode for submodule path '%s'"
                         display))))))
    0))

;;;; sync, set-url and set-branch

(defun ngit-submodule--sync-one (repo modules path quiet recursive super)
  (let ((module (ngit-submodule-by-path modules path)))
    (when (and module (ngit-submodule-active-p repo module path))
      (ngit-submodule-check-path repo path)
      (let* ((url (or (and (stringp (plist-get module :url)) (plist-get module :url)) ""))
             (up "")
             (display (ngit-submodule-display repo path super))
             (name (plist-get module :name))
             (directory (ngit-submodule-directory repo path))
             remote-url config-url)
        (dolist (_part (split-string path "/"))
          (setq up (concat up "../")))
        (setq remote-url (ngit-submodule-resolve-url repo url up t)
              config-url (ngit-submodule-resolve-url repo url nil t))
        (ngit-submodule--say quiet "Synchronizing submodule url for '%s'\n" display)
        (unless (ngit-submodule--set-config repo (concat "submodule." name ".url")
                                            config-url)
          (ngit--die "fatal: failed to register url for submodule path '%s'" display))
        (let ((sub (ngit-submodule-open directory)))
          (when sub
            (unless (ngit-submodule--set-config
                     sub (concat "remote." (ngit-submodule-default-remote sub) ".url")
                     remote-url)
              (ngit--die "fatal: failed to update remote for submodule '%s'"
                         (ngit-submodule-file-name path)))
            (when recursive
              (ngit-submodule-nested
               directory
               (format "fatal: failed to recurse into submodule '%s'"
                       (ngit-submodule-file-name path))
               (lambda ()
                 (ngit-submodule--sync sub (ngit-submodule-entries sub nil) quiet t
                                       (concat (encode-coding-string display 'utf-8)
                                               "/")))))))))))

(defun ngit-submodule--sync (repo entries quiet recursive super)
  (let ((modules (ngit-submodule-modules repo)))
    (dolist (entry entries)
      (ngit-submodule--sync-one repo modules (aref entry 0) quiet recursive super))))

(defun ngit-submodule-cmd-sync (repo args quiet)
  (let (recursive)
    (setq args (ngit-submodule-options
                args (lambda (arg _rest)
                       (cond ((member arg '("-q" "--quiet")) (setq quiet t) 0)
                             ((equal arg "--recursive") (setq recursive t) 0)))))
    (ngit-submodule--sync repo (ngit-submodule-entries repo args) quiet recursive nil)
    0))

(defun ngit-submodule--write-modules (repo module variable value)
  "Set submodule.NAME.VARIABLE of MODULE in .gitmodules to VALUE, or unset it."
  (require 'ngit-config-cmd)
  (require 'ngit-config-edit)
  (let ((file (expand-file-name ".gitmodules" (ngit-repo-toplevel repo)))
        (links 0))
    ;; Write through a symbolic link, as Git's lock file does.
    (while (and (file-symlink-p file) (< links 5))
      (setq file (expand-file-name (file-symlink-p file) (file-name-directory file))
            links (1+ links)))
    (ngit-config-cmd--set-file
     file (ngit-submodule-file-name
           (concat "submodule." (plist-get module :name) "." variable))
     (and value (ngit-submodule-file-name value)))))

(defun ngit-submodule--mapped (modules path)
  (or (ngit-submodule-by-path modules (encode-coding-string path 'utf-8))
      (ngit--die "fatal: no submodule mapping found in .gitmodules for path '%s'" path)))

(defun ngit-submodule-cmd-set-url (repo args quiet)
  (setq args (ngit-submodule-options
              args (lambda (arg _rest)
                     (when (member arg '("-q" "--quiet")) (setq quiet t) 0))))
  (unless (= (length args) 2)
    (ngit--die-with 129 "usage: git submodule set-url [--quiet] <path> <newurl>\n
    -q, --[no-]quiet      suppress output for setting url of a submodule\n"))
  (let* ((modules (ngit-submodule-modules repo))
         (module (ngit-submodule--mapped modules (car args)))
         (url (encode-coding-string (cadr args) 'utf-8)))
    (ngit-submodule--write-modules repo module "url" url)
    ;; Git keeps what it read before and overlays the new URL.
    (plist-put module :url url)
    (ngit-submodule--sync-one repo modules (plist-get module :path) quiet nil nil)
    0))

(defun ngit-submodule-cmd-set-branch (repo args _quiet)
  (let (branch default)
    (setq args (ngit-submodule-options
                args (lambda (arg rest)
                       (cond ((member arg '("-q" "--quiet")) 0)
                             ((member arg '("-d" "--default")) (setq default t) 0)
                             ((member arg '("-b" "--branch"))
                              (unless (and rest (not (equal (car rest) "")))
                                (ngit-submodule-usage))
                              (setq branch (car rest))
                              1)))))
    (unless (or branch default) (ngit--die "fatal: --branch or --default required"))
    (when (and branch default)
      (ngit--die "fatal: options '--branch' and '--default' cannot be used together"))
    (unless (= (length args) 1)
      (ngit--die-with 129 "usage: git submodule set-branch [-q|--quiet] (-d|--default) <path>
   or: git submodule set-branch [-q|--quiet] (-b|--branch) <branch> <path>\n
    -d, --[no-]default    set the default tracking branch to master
    -b, --[no-]branch <branch>
                          set the default tracking branch\n"))
    (let ((module (ngit-submodule--mapped (ngit-submodule-modules repo) (car args))))
      (if (ngit-submodule--write-modules
           repo module "branch" (and branch (encode-coding-string branch 'utf-8)))
          0
        1))))

;;;; foreach

(defun ngit-submodule--shell-quote (text)
  (concat "'" (replace-regexp-in-string
               "[!']" (lambda (match) (concat "'\\" match "'")) text t t)
          "'"))

(defun ngit-submodule--foreach-argv (args env path)
  "Return the argument vector and environment that run ARGS in a submodule."
  (if (cdr args)
      (let ((program (car args)))
        (cons (if (string-match "[|&;<>()$`\\\\\"' \t\n*?[#~=%]" program)
                  (append (list "/bin/sh" "-c" (concat program " \"$@\"")) args)
                (let ((found (if (string-search "/" program) program
                               (executable-find program))))
                  (unless found
                    (ngit-submodule--warn
                     "error: cannot run %s: No such file or directory\n" program))
                  (and found (cons found (cdr args)))))
              (list "GIT_DIR=.git")))
    ;; One argument goes to the shell, which can also use the variables.
    (let ((script (concat "path=" (ngit-submodule--shell-quote path) "; " (car args))))
      (cons (list "/bin/sh" "-c" script script) env))))

(defun ngit-submodule--foreach (repo args quiet recursive super)
  (let ((modules (ngit-submodule-modules repo)))
    (dolist (entry (ngit-submodule-entries repo nil))
      (let* ((path (aref entry 0))
             (display (ngit-submodule-display repo path super))
             (module (ngit-submodule-by-path modules path)))
        (unless module (ngit-submodule--no-url display))
        (ngit-submodule-check-path repo path)
        (let* ((directory (ngit-submodule-directory repo path))
               (sub (ngit-submodule-open directory)))
          (when sub
            (ngit-submodule--say quiet "Entering '%s'\n" display)
            (when args
              (let* ((sm-path (ngit-submodule-file-name path))
                     (env (list "GIT_DIR=.git"
                                (concat "name=" (ngit-submodule-file-name
                                                 (plist-get module :name)))
                                (concat "sm_path=" sm-path)
                                (concat "displaypath=" display)
                                (concat "sha1=" (ngit-hex (aref entry 1)))
                                (concat "toplevel=" (directory-file-name
                                                     (file-truename
                                                      (ngit-repo-toplevel repo))))))
                     (command (ngit-submodule--foreach-argv args env sm-path)))
                (unless (and (car command)
                             (equal (ngit-submodule-spawn directory (car command)
                                                          nil (cdr command) t)
                                    0))
                  (ngit--die "fatal: run_command returned non-zero status for %s\n."
                             display))))
            (when recursive
              (ngit-submodule-nested
               directory
               (format "fatal: run_command returned non-zero status while recursing in the nested submodules of %s\n."
                       display)
               (lambda ()
                 (ngit-submodule--foreach
                  sub args quiet t
                  (concat (encode-coding-string display 'utf-8) "/")))))))))))

(defun ngit-submodule-cmd-foreach (repo args quiet)
  (let (recursive)
    (setq args (ngit-submodule-options
                args (lambda (arg _rest)
                       (cond ((member arg '("-q" "--quiet")) (setq quiet t) 0)
                             ((equal arg "--recursive") (setq recursive t) 0)))
                t))
    (ngit-submodule--foreach repo args quiet recursive nil)
    0))

;;;; absorbgitdirs

(defun ngit-submodule--rename (old new)
  "Rename the directory OLD to NEW with rename(2), never by copying."
  (require 'ngit-native)
  (let (buffers)
    (unwind-protect
        (let ((addresses
               (mapcar (lambda (name)
                         (let* ((bytes (encode-coding-string name 'utf-8))
                                (buffer (nl-ffi-memory-allocate (1+ (length bytes))))
                                (address (nl-ffi-memory-address buffer)))
                           (push buffer buffers)
                           (ngit-native--write-bytes address bytes)
                           (ptr-write-u8 address (length bytes) 0)
                           address))
                       (list old new))))
          (syscall-direct 82 (car addresses) (cadr addresses) 0 0 0 0))
      (mapc #'nl-ffi-memory-release buffers))))

(defun ngit-submodule--connect (directory gitdir)
  "Write the gitfile of DIRECTORY and core.worktree of GITDIR."
  (require 'ngit-config-cmd)
  (require 'ngit-config-edit)
  (let ((tree (directory-file-name (file-truename directory)))
        (git (directory-file-name (file-truename gitdir))))
    (ngit-write-file
     (expand-file-name ".git" tree)
     (encode-coding-string
      (concat "gitdir: " (file-relative-name git (file-name-as-directory tree)) "\n")
      'utf-8))
    (ngit-config-cmd--set-file (expand-file-name "config" git) "core.worktree"
                               (file-relative-name tree (file-name-as-directory git)))))

(defun ngit-submodule-git-dir (repo name)
  "Return where REPO keeps the git directory of the submodule NAME."
  ;; Each linked work tree has its own "modules".
  (expand-file-name (concat "modules/" (ngit-submodule-file-name name))
                    (ngit-repo-gitdir repo)))

(defun ngit-submodule--inside-git-dir-p (repo name)
  "Say so and return non-nil when the git directory of NAME is inside another."
  (let ((directory (expand-file-name "modules" (ngit-repo-gitdir repo)))
        (parts (butlast (split-string (ngit-submodule-file-name name) "/" t)))
        (inside nil))
    (while (and parts (not inside))
      (setq directory (expand-file-name (pop parts) directory))
      (when (and (file-directory-p directory)
                 (ngit--git-directory-p (file-name-as-directory directory)))
        (setq inside directory)))
    (when inside
      (let ((top (file-name-as-directory (ngit-repo-toplevel repo))))
        (ngit-submodule--warn
         "error: submodule git dir '%s' is inside git dir '%s'\n"
         (file-relative-name (ngit-submodule-git-dir repo name) top)
         (file-relative-name inside top))))
    inside))

(defun ngit-submodule--relocate (repo modules path directory super)
  (let ((dotgit (expand-file-name ".git" directory))
        (shown (ngit-submodule-file-name path)))
    (when (file-symlink-p dotgit)
      (ngit--die "fatal: refusing to move '%s': .git is a symbolic link" shown))
    (let ((worktrees (expand-file-name ".git/worktrees" directory)))
      (when (and (file-directory-p worktrees)
                 (directory-files worktrees nil "\\`\\([^.]\\|\\.[^.]\\|\\.\\..\\)" t))
        (ngit--die "fatal: relocate_gitdir for submodule '%s' with more than one worktree not supported"
                   shown)))
    ;; A gitfile needs no migration.
    (when (file-directory-p dotgit)
      (let* ((module (or (ngit-submodule-by-path modules path)
                         (ngit--die "fatal: could not lookup name for submodule '%s'" shown)))
             (name (plist-get module :name))
             (old (directory-file-name (file-truename dotgit)))
             (new (ngit-submodule-git-dir repo name)))
        (unless (ngit-submodule-name-p name)
          (ngit--die "fatal: ignoring suspicious submodule name: %s" name))
        (when (ngit-submodule--inside-git-dir-p repo name)
          (ngit--die "fatal: refusing to move '%s' into an existing git dir" old))
        (ngit-make-directory (file-name-directory new) t)
        (setq new (expand-file-name (file-name-nondirectory new)
                                    (file-truename (file-name-directory new))))
        (ngit-submodule--warn "Migrating git directory of '%s%s' from\n'%s' to\n'%s'\n"
                              (ngit-submodule-file-name (or super "")) shown old new)
        (let ((result (ngit-submodule--rename old new)))
          (when (< result 0)
            (ngit--die "fatal: could not migrate git directory from '%s' to '%s': %s"
                       old new (pcase result
                                 (-39 "Directory not empty")
                                 (-18 "Invalid cross-device link")
                                 (-20 "Not a directory")
                                 (-13 "Permission denied")
                                 (-30 "Read-only file system")
                                 (_ (format "error %d" (- result)))))))
        (ngit-submodule--connect directory new)))))

(defun ngit-submodule-absorb (repo modules path super)
  "Move the git directory of the submodule PATH into REPO, and of those in it.
SUPER is the path of REPO below the outermost superproject, or nil."
  (ngit-submodule-check-path repo path)
  (let* ((directory (ngit-submodule-directory repo path))
         (dotgit (expand-file-name ".git" directory))
         (gitdir (ngit-submodule-gitdir directory)))
    (cond
     (gitdir
      (unless (string-prefix-p
               (file-name-as-directory (file-truename (ngit-repo-commondir repo)))
               (file-name-as-directory (file-truename gitdir)))
        (ngit-submodule--relocate repo modules path directory super)))
     ((file-regular-p dotgit)
      ;; A gitfile that leads nowhere is connected again.
      (let* ((module (or (ngit-submodule-by-path modules path)
                         (ngit--die "fatal: could not lookup name for submodule '%s'"
                                    (ngit-submodule-file-name path))))
             (target (ngit-submodule-git-dir repo (plist-get module :name))))
        (when (and (file-directory-p target)
                   (ngit--git-directory-p (file-name-as-directory target)))
          (ngit-submodule--connect directory target)))))
    (let ((sub (ngit-submodule-open directory)))
      (when sub
        (let ((deeper (concat (or super "") path "/")))
          (ngit-submodule-nested
           directory
           (format "fatal: could not absorb the git directories in submodule '%s'"
                   (ngit-submodule-file-name path))
           (lambda ()
             (let ((inner (ngit-submodule-modules sub)))
               (dolist (entry (ngit-submodule-entries sub nil))
                 (ngit-submodule-absorb sub inner (aref entry 0) deeper))))))))))

(defun ngit-submodule-cmd-absorbgitdirs (repo args _quiet)
  ;; The script hands these arguments to the helper's own option parser.
  (let ((usage "usage: git submodule absorbgitdirs [<options>] [<path>...]\n")
        paths)
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "--") (setq paths (append (reverse args) paths) args nil))
         ((equal arg "-h") (ngit--emit usage "\n") (ngit--die-with 129 ""))
         ((string-prefix-p "--super-prefix=" arg))
         ((equal arg "--super-prefix")
          (unless args
            (ngit--die-with 129 "error: option `super-prefix' requires a value"))
          (pop args))
         ((and (string-prefix-p "-" arg) (> (length arg) 1))
          (ngit--die-with 129 "error: unknown %s `%s'\n%s"
                          (if (string-prefix-p "--" arg) "option" "switch")
                          (if (string-prefix-p "--" arg) (substring arg 2) (substring arg 1 2))
                          usage))
         (t (push arg paths)))))
    (let ((entries (ngit-submodule-entries repo (nreverse paths)))
          (modules (ngit-submodule-modules repo)))
      (dolist (entry entries)
        (ngit-submodule-absorb repo modules (aref entry 0) nil))
      0)))

;;;; deinit

(defun ngit-submodule--empty-directory-p (directory)
  (null (directory-files directory nil "\\`\\([^.]\\|\\.[^.]\\|\\.\\..\\)" t)))

(defun ngit-submodule--dirty-p (directory hex)
  "Whether removing DIRECTORY, a checkout of commit HEX, would lose something."
  (and (file-directory-p directory)
       (not (ngit-submodule--empty-directory-p directory))
       (let ((sub (and (file-regular-p (expand-file-name ".git" directory))
                       (ngit-submodule-open directory))))
         (or (not sub)
             (not (equal (ngit-resolve-ref sub "HEAD") hex))
             (let ((result (ngit-submodule-run directory '("status" "--porcelain")
                                               'capture)))
               (unless (equal (car result) 0)
                 (ngit--die "fatal: could not run 'git status' in submodule '%s'"
                            directory))
               (> (length (cdr result)) 0))
             ;; The status of a nested submodule may be configured away.
             (let ((entries (ngit-index-entries sub))
                   (dirty nil) (i 0))
               (while (and (not dirty) (< i (length entries)))
                 (let ((entry (aref entries i)))
                   (when (= (aref entry 2) #o160000)
                     (setq dirty (ngit-submodule--dirty-p
                                  (ngit-submodule-directory sub (aref entry 0))
                                  (ngit-hex (aref entry 1))))))
                 (setq i (1+ i)))
               dirty)))))

(defun ngit-submodule--check-removal (repo entry)
  "Return non-nil after saying why `git rm -n' would refuse ENTRY of REPO."
  (require 'ngit-log)
  (require 'ngit-rm)
  (let* ((path (aref entry 0))
         (head (ngit-resolve-ref repo "HEAD"))
         (tree (and head (ngit-unhex (ngit-peel repo head 'tree))))
         (old (and tree (ngit--literal-entry repo tree path)))
         (unmerged (> (aref entry 3) 0))
         (staged (not (and old (= (car old) #o160000) (equal (cdr old) (aref entry 1)))))
         (local (or unmerged
                    (ngit-submodule--dirty-p (ngit-submodule-directory repo path)
                                             (ngit-hex (aref entry 1)))))
         (hint (if (ngit-config-bool repo "advice.rmhints" t) t nil))
         (force-hint (if hint "\n(use --cached to keep the file, or -f to force removal)" "")))
    (cond
     (unmerged
      (ngit-rm--print-files (list path) "the following file has local modifications:"
                            nil force-hint)
      t)
     ((and staged local)
      (ngit-rm--print-files
       (list path)
       "the following file has staged content different from both the\nfile and the HEAD:"
       nil (if hint "\n(use -f to force removal)" ""))
      t)
     (staged
      (ngit-rm--print-files (list path) "the following file has changes staged in the index:"
                            nil force-hint)
      t)
     (local
      (ngit-rm--print-files (list path) "the following file has local modifications:"
                            nil force-hint)
      t))))

(defun ngit-submodule--deinit-one (repo modules entry force quiet)
  (let* ((path (aref entry 0))
         (module (ngit-submodule-by-path modules path)))
    (when module
      (ngit-submodule-check-path repo path)
      (let* ((name (plist-get module :name))
             (display (ngit-submodule-display repo path nil))
             (directory (ngit-submodule-directory repo path))
             (plain (directory-file-name directory)))
        (when (file-directory-p plain)
          (when (and (file-directory-p (expand-file-name ".git" directory)) (not quiet))
            (ngit-submodule--warn
             "warning: Submodule work tree '%s' contains a .git directory. This will be replaced with a .git file by using absorbgitdirs.\n"
             display))
          ;; This also moves away the git directories of nested submodules,
          ;; whose commits would otherwise go with the work tree.
          (when (file-exists-p (expand-file-name ".git" directory))
            (ngit-submodule-absorb repo modules path nil))
          (when (and (not force) (ngit-submodule--check-removal repo entry))
            (ngit--die "fatal: Submodule work tree '%s' contains local modifications; use '-f' to discard them"
                       display))
          ;; Never remove a repository that is not kept elsewhere.
          (when (file-directory-p (expand-file-name ".git" directory))
            (ngit--die "fatal: Submodule work tree '%s' still contains a .git directory"
                       display))
          (require 'ngit-worktree-cmd)
          (ngit-worktree-cmd--delete-directory plain)
          (ngit-submodule--say quiet "Cleared directory '%s'\n" display)
          (require 'ngit-config-cmd)
          (require 'ngit-config-edit)
          (unless (ngit-config-cmd--set-file
                   (expand-file-name "config" (ngit-submodule-git-dir repo name))
                   "core.worktree" nil)
            (ngit-submodule--warn
             "warning: Could not unset core.worktree setting in submodule '%s'\n"
             (ngit-submodule-file-name path))))
        (cond
         ((not (file-exists-p plain)) (ngit-make-directory plain))
         ((not (file-directory-p plain))
          (ngit--emit "could not create empty submodule directory " display)))
        (let ((section (concat "submodule." (ngit-submodule-file-name name))))
          (when (seq-some (lambda (item) (string-prefix-p (concat section ".") (car item)))
                          (ngit-config-entries repo))
            (require 'ngit-config-edit)
            (ngit-config-rename-section repo section nil)
            (ngit-submodule--say
             quiet "Submodule '%s' (%s) unregistered for path '%s'\n"
             (ngit-submodule-file-name name)
             (ngit-submodule-file-name (or (plist-get module :url) "(null)"))
             display)))))))

(defun ngit-submodule-cmd-deinit (repo args quiet)
  (let (force all)
    (setq args (ngit-submodule-options
                args (lambda (arg _rest)
                       (cond ((member arg '("-f" "--force")) (setq force t) 0)
                             ((member arg '("-q" "--quiet")) (setq quiet t) 0)
                             ((equal arg "--all") (setq all t) 0)))))
    (when (and all args)
      (ngit--die-with 129 "error: pathspec and --all are incompatible
usage: git submodule deinit [--quiet] [-f | --force] [--all | [--] [<path>...]]\n
    -q, --[no-]quiet      suppress submodule status output
    -f, --[no-]force      remove submodule working trees even if they contain local changes
    --[no-]all            unregister all submodules\n"))
    (unless (or all args)
      (ngit--die "fatal: Use '--all' if you really want to deinitialize all submodules"))
    (let ((entries (ngit-submodule-entries repo args))
          (modules (ngit-submodule-modules repo)))
      (dolist (entry entries)
        (ngit-submodule--deinit-one repo modules entry force quiet))
      0)))

(provide 'ngit-submodule)
;;; ngit-submodule.el ends here
