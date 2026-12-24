;;; ngit-submodule-update.el --- submodule add and update -*- lexical-binding: t; -*-

;;; Commentary:

;; "submodule add", "submodule update" and the recursion of
;; "clone --recurse-submodules", after git-submodule.sh and
;; submodule--helper.c.  Clone, fetch, checkout, merge and rebase run as
;; child processes of this program.  Paths and names are byte strings.

;;; Code:

(require 'ngit-submodule-common)
(require 'ngit-store)
(require 'ngit-rev)

(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit--flush "ngit-cli" ())
(declare-function ngit-cmd-add "ngit-add" (repo args))
(declare-function ngit-cmd-check-ignore "ngit-check-ignore" (repo args))
(declare-function ngit-config-cmd--set-file "ngit-config-cmd" (file key value &optional add))
(declare-function ngit-config-set "ngit-config-edit" (repo key value &optional add))
(declare-function ngit-paths-match-p "ngit-paths" (items path))
(declare-function ngit-pathspec-items "ngit-paths" (repo paths))
(declare-function ngit-remote-inspect--rewrite "ngit-remote-inspect" (repo url kind))
(defvar ngit--invocation-directory)
(defvar ngit--config-startup-entries)

(defconst ngit-submodule--shell-usage "\
usage: git submodule [--quiet] [--cached]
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
   or: git submodule [--quiet] absorbgitdirs [--] [<path>...]
")

(defconst ngit-submodule--filter-usage "\
usage: git submodule [--quiet] update [--init [--filter=<filter-spec>]] [--remote] [-N|--no-fetch] [-f|--force] [--checkout|--merge|--rebase] [--[no-]recommend-shallow] [--reference <repository>] [--recursive] [--[no-]single-branch] [--] [<path>...]

    -f, --[no-]force      force checkout updates
    --[no-]init           initialize uninitialized submodules before update
    --[no-]remote         use SHA-1 of submodule's remote tracking branch
    --[no-]recursive      traverse submodules recursively
    -N, --no-fetch        don't fetch new objects from the remote site
    --fetch               opposite of --no-fetch
    --[no-]checkout       use the 'checkout' update strategy (default)
    -m, --[no-]merge      use the 'merge' update strategy
    -r, --[no-]rebase     use the 'rebase' update strategy
    --[no-]reference <repo>
                          reference repository
    --[no-]ref-format <format>
                          specify the reference format to use
    --[no-]dissociate     use --reference only while cloning
    --[no-]depth <n>      create a shallow clone truncated to the specified number of revisions
    -j, --[no-]jobs <n>   parallel jobs
    --[no-]recommend-shallow
                          whether the initial clone should follow the shallow recommendation
    -q, --[no-]quiet      don't print cloning progress
    --[no-]progress       force cloning progress
    --[no-]require-init   disallow cloning into non-empty directory, implies --init
    --[no-]single-branch  clone only one branch, HEAD or --branch
    --[no-]filter <args>  object filtering

")

;;; Small helpers

(declare-function ngit-submodule--jobs "ngit-submodule-parallel" (repo options items))
(declare-function ngit-submodule--clone-parallel "ngit-submodule-parallel"
                  (repo items options jobs))
(declare-function ngit-submodule--update-all "ngit-submodule-parallel"
                  (repo items options))
(declare-function ngit--cfg-events "ngit-config-edit" (text))
(declare-function ngit--cfg-split-key "ngit-config-edit" (key))
(declare-function ngit--cfg-section-header "ngit-config-edit" (base))
(declare-function ngit--cfg-pair "ngit-config-edit" (name value))
(declare-function ngit--config-file "ngit-config-edit" (repo))
(declare-function ngit--config-write "ngit-config-edit" (repo text &optional path))

(defmacro ngit-submodule--keeping-config (&rest body)
  "Run BODY, which reads or writes a submodule, and keep the parsed config.
There is one cache slot: without this every submodule read makes the next
superproject read parse its files again."
  `(let ((ngit--config-cache ngit--config-cache)
         (ngit--config-entry-origins ngit--config-entry-origins))
     ,@body))

(defun ngit-submodule--stderr (format &rest args)
  (ngit--flush)
  (ngit-native-write-stderr (apply #'format format args)))

(defun ngit-submodule--quit (status &optional format &rest args)
  "Print FORMAT and leave the running subcommand with STATUS."
  (when format (apply #'ngit-submodule--stderr format args))
  (throw 'ngit-submodule-exit status))

(defun ngit-submodule--tell (format &rest args)
  (ngit--emit (apply #'format format args))
  (ngit--flush))

(defun ngit-submodule--bad-usage ()
  (ngit-submodule--quit 1 "%s" ngit-submodule--shell-usage))

(defun ngit-submodule--require-worktree (repo)
  (unless (and (ngit-repo-toplevel repo)
               (ngit-repo-invocation-inside-worktree-p repo))
    (ngit-submodule--quit
     1 "fatal: /usr/lib/git-core/git-submodule cannot be used without a working tree.\n")))

(defun ngit-submodule--top (repo)
  (file-name-as-directory (ngit-repo-toplevel repo)))

(defun ngit-submodule--cwd-prefix (repo)
  "Return the invocation directory relative to the top of REPO, \"\" at the top."
  (let ((top (file-name-as-directory (file-truename (ngit-submodule--top repo))))
        (cwd (file-name-as-directory
              (file-truename (or ngit--invocation-directory default-directory)))))
    (if (and (string-prefix-p top cwd) (not (equal top cwd)))
        (ngit-submodule--bytes (substring cwd (length top)))
      "")))

(defun ngit-submodule--full (repo path)
  "Return the file name of byte string PATH below the top of REPO."
  (concat (ngit-submodule--top repo) (ngit-submodule-file-name path)))

(defun ngit-submodule--open (directory)
  "Return the repository of the work tree DIRECTORY, or nil."
  (ngit-submodule--keeping-config (ngit-submodule--open-1 directory)))

(defun ngit-submodule--open-1 (directory)
  (let ((dot (expand-file-name ".git" directory)))
    (when (file-exists-p dot)
      (let* ((gitdir (if (file-directory-p dot) (file-name-as-directory dot)
                       (ngit--gitdir-from-file dot (file-name-as-directory directory)))))
        (when (ngit--git-directory-p gitdir)
          (ngit-with-other-repo
            (ngit-discover (file-name-as-directory directory))))))))

(defun ngit-submodule--head (repo)
  "Return the hex id of HEAD in REPO, or nil."
  (ngit-with-other-repo (ngit-resolve-ref repo "HEAD")))

(defun ngit-submodule--branch (repo)
  "Return the full name of the branch of REPO, or nil when detached."
  (let ((value (ngit-with-other-repo (ngit-read-ref repo "HEAD"))))
    (and value (string-prefix-p "ref: " value) (substring value 5))))

;;; Protection of paths and git directories

(defun ngit-submodule--check-path (repo path)
  "Refuse PATH when one of its components is a symbolic link."
  (let ((top (ngit-submodule--top repo)) (start 0) end)
    (while (progn
             (setq end (string-search "/" path start))
             (let ((part (substring path 0 end)))
               (when (file-symlink-p (concat top (ngit-submodule-file-name part)))
                 (if end
                     (ngit-submodule--quit
                      128 "error: expected '%s' in submodule path '%s' not to be a symbolic link\n"
                      (ngit-submodule-file-name part) (ngit-submodule-file-name path))
                   (ngit-submodule--quit
                    128 "error: expected submodule path '%s' not to be a symbolic link\n"
                    (ngit-submodule-file-name path)))))
             end)
      (setq start (1+ end)))))

(defun ngit-submodule--gitdir (repo name)
  "Return the git directory of submodule NAME of REPO, after validating it."
  (let* ((base (concat (file-name-as-directory
                        (expand-file-name (ngit-repo-gitdir repo)))
                       "modules/"))
         (file (ngit-submodule-file-name name))
         (gitdir (concat base file))
         (start 0) end)
    (unless (ngit-submodule-name-p name)
      (ngit--die "fatal: '%s' is not a valid submodule name" file))
    (while (setq end (string-search "/" file start))
      (when (ngit--git-directory-p (concat base (substring file 0 end)))
        (ngit-submodule--stderr "error: submodule git dir '%s' is inside git dir '%s'\n"
                                gitdir (concat base (substring file 0 end)))
        (ngit--die "fatal: refusing to create/use '%s' in another submodule's git dir" gitdir))
      (setq start (1+ end)))
    ;; A link below modules/ would lead the clone elsewhere.
    (let ((part base))
      (dolist (component (split-string file "/" t))
        (setq part (concat part component))
        (when (file-symlink-p part)
          (ngit--die "fatal: refusing to use symbolic link '%s' as a submodule git directory" part))
        (setq part (concat part "/"))))
    gitdir))

(defun ngit-submodule--attach (worktree gitdir)
  "Point WORKTREE and GITDIR at each other with relative paths."
  (require 'ngit-config-cmd)
  (let ((tree (directory-file-name (file-truename worktree)))
        (git (directory-file-name (file-truename gitdir))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert "gitdir: "
              (encode-coding-string
               (file-relative-name git (file-name-as-directory tree)) 'utf-8)
              "\n")
      (let ((coding-system-for-write 'no-conversion))
        (write-region (point-min) (point-max) (concat tree "/.git") nil 'quiet)))
    (ngit-config-cmd--set-file
     (concat git "/config") "core.worktree"
     (file-relative-name tree (file-name-as-directory git)))
    (ngit--config-invalidate)))

;;; The clone step

(defvar ngit-submodule--alternate nil
  "(LOCATION . STRATEGY) of the superproject while its submodules are cloned.
Each finished clone drops the parsed configuration.")

(defun ngit-submodule--alternate-settings (repo)
  (or ngit-submodule--alternate
      (cons (ngit-config-get repo "submodule.alternatelocation")
            (ngit-config-get repo "submodule.alternateerrorstrategy"))))

(defun ngit-submodule--alternate-references (repo name)
  "Return reference repositories for NAME from the alternates of REPO."
  (let* ((settings (ngit-submodule--alternate-settings repo))
         (location (car settings))
         (strategy (or (cdr settings) "die"))
         (file (expand-file-name "objects/info/alternates" (ngit-repo-commondir repo)))
        references)
    (when (and location (not (member location '("superproject" "no"))))
      (ngit--die "fatal: Value '%s' for submodule.alternateLocation is not recognized" location))
    (unless (member strategy '("die" "info" "ignore"))
      (ngit--die "fatal: Value '%s' for submodule.alternateErrorStrategy is not recognized" strategy))
    (when (and (equal location "superproject") (file-exists-p file))
      (dolist (line (split-string (ngit--read-file file) "\n" t))
        (let ((objects (directory-file-name
                        (expand-file-name
                         line (expand-file-name "objects/" (ngit-repo-commondir repo))))))
          (when (string-suffix-p "/objects" objects)
            (let* ((other (concat (substring objects 0 -7) "modules/"
                                  (ngit-submodule-file-name name) "/"))
                   (problem
                    (cond ((ngit--git-directory-p other) (push other references) nil)
                          ((file-exists-p other)
                           (format "reference repository '%s' is not a local repository." other))
                          (t (format "path '%s' does not exist" other)))))
              (when (and problem (not (equal strategy "ignore")))
                (when (and (equal strategy "die")
                           (ngit-config-bool repo "advice.submoduleAlternateErrorStrategyDie" t))
                  (ngit-submodule--stderr
                   "hint: An alternate computed from a superproject's alternate is invalid.\nhint: To allow Git to clone without an alternate in such a case, set\nhint: submodule.alternateErrorStrategy to 'info' or, equivalently, clone with\nhint: '--reference-if-able' instead of '--reference'.\n"))
                (ngit-submodule--stderr
                 "%ssubmodule '%s' cannot add alternate: %s\n"
                 (if (equal strategy "die") "fatal: " "")
                 (ngit-submodule-file-name name) problem)
                (when (equal strategy "die") (throw 'ngit-submodule-alternate 'failed))))))))
    (nreverse references)))

(defun ngit-submodule-clone (repo options)
  "Clone one submodule of REPO, or attach its existing git directory.
OPTIONS is a plist with :path :name :url :depth :reference :dissociate
:quiet :progress :single-branch (`yes', `no' or nil), :require-init and
:ref-format.  Return nil after a failure that was reported."
  (let ((plan (ngit-submodule--clone-plan repo options)))
    (cond
     ((not plan) nil)
     ((and (car plan)
           (/= 0 (ngit-submodule-spawn (ngit-submodule--top repo)
                                       (ngit-submodule-self-command (car plan)))))
      (ngit-submodule--stderr "fatal: clone of '%s' into submodule path '%s' failed\n"
                              (ngit-submodule-file-name (plist-get options :url))
                              (ngit-submodule--full repo (plist-get options :path)))
      nil)
     (t (funcall (cdr plan))))))

(defun ngit-submodule--clone-plan (repo options)
  "Prepare the clone of OPTIONS; return nil after a reported failure.
Otherwise return (ARGS . FINISH): the clone arguments, or nil when nothing
has to be cloned, and the function that attaches the work tree."
  (let* ((path (plist-get options :path))
         (name (plist-get options :name))
         (url (plist-get options :url))
         (full (ngit-submodule--full repo path))
         (gitdir (progn (ngit-submodule--check-path repo path)
                        (ngit-submodule--gitdir repo name)))
         (nonempty (and (plist-get options :require-init)
                        (file-directory-p full)
                        (directory-files full nil directory-files-no-dot-files-regexp t)))
         (references (and (plist-get options :reference)
                          (list (plist-get options :reference))))
         (ok t)
         (clone nil))
    (cond
     (nonempty
      (ngit-submodule--stderr "fatal: directory not empty: '%s'\n" full)
      (setq ok nil))
     ((file-exists-p gitdir)
      (make-directory full t)
      (let ((index (concat gitdir "/index")))
        (when (file-exists-p index) (delete-file index))))
     ((eq 'failed (catch 'ngit-submodule-alternate
                    (setq references
                          (append references
                                  (ngit-submodule--alternate-references repo name)))))
      (setq ok nil))
     (t
      (make-directory (file-name-directory gitdir) t)
      (let ((args (list "clone" "--no-checkout"))
            (depth (plist-get options :depth)))
        (when (plist-get options :quiet) (setq args (append args '("--quiet"))))
        (when (plist-get options :progress) (setq args (append args '("--progress"))))
        (when depth (setq args (append args (list (format "--depth=%d" depth)))))
        (dolist (reference references)
          (setq args (append args (list "--reference" reference))))
        (when (plist-get options :dissociate) (setq args (append args '("--dissociate"))))
        (when (plist-get options :ref-format)
          (setq args (append args (list (concat "--ref-format=" (plist-get options :ref-format))))))
        (pcase (plist-get options :single-branch)
          ('yes (setq args (append args '("--single-branch"))))
          ('no (setq args (append args '("--no-single-branch")))))
        (setq args (append args (list "--separate-git-dir" gitdir "--"
                                      (ngit-submodule-file-name url) full)))
        (setq clone args))))
    (when ok
      (cons clone
            (lambda ()
              (ngit-submodule--finish-clone repo full gitdir)
              t)))))

(defun ngit-submodule--finish-clone (repo full gitdir)
  "Attach the work tree FULL to GITDIR, as a submodule of REPO."
  (let* ((settings (ngit-submodule--alternate-settings repo))
         (location (car settings))
         (strategy (cdr settings)))
    (ngit-submodule--keeping-config
      (ngit-submodule--attach full gitdir)
      (require 'ngit-config-cmd)
      (when location
        (ngit-config-cmd--set-file (concat gitdir "/config")
                                   "submodule.alternateLocation" location))
      (when strategy
        (ngit-config-cmd--set-file (concat gitdir "/config")
                                   "submodule.alternateErrorStrategy" strategy)))))

;;; add

(defun ngit-submodule--take-value (args)
  "Return the non-empty value after the option that starts ARGS."
  (when (member (cadr args) '(nil "")) (ngit-submodule--bad-usage))
  (cadr args))

(defun ngit-submodule--parse-add (args)
  "Return (OPTIONS . REST) for the arguments of \"submodule add\"."
  (let (options done)
    (while (and args (not done))
      (let* ((a (car args))
             (value nil)
             (valued (member a '("-b" "--branch" "--reference" "--ref-format"
                                 "--name" "--depth"))))
        (when valued
          (setq value (ngit-submodule--take-value args) args (cdr args)))
        (cond
         ((member a '("-b" "--branch")) (setq options (plist-put options :branch value)))
         ((equal a "--reference") (setq options (plist-put options :reference value)))
         ((string-prefix-p "--reference=" a)
          (setq options (plist-put options :reference (substring a 12))))
         ((equal a "--ref-format") (setq options (plist-put options :ref-format value)))
         ((string-prefix-p "--ref-format=" a)
          (setq options (plist-put options :ref-format (substring a 13))))
         ((equal a "--name") (setq options (plist-put options :name value)))
         ((equal a "--depth")
          (setq options (plist-put options :depth (ngit-submodule--number "depth" value))))
         ((string-prefix-p "--depth=" a)
          (setq options (plist-put options :depth
                                   (ngit-submodule--number "depth" (substring a 8)))))
         ((member a '("-f" "--force")) (setq options (plist-put options :force t)))
         ((member a '("-q" "--quiet")) (setq options (plist-put options :quiet t)))
         ((equal a "--progress") (setq options (plist-put options :progress t)))
         ((equal a "--dissociate") (setq options (plist-put options :dissociate t)))
         ((equal a "--") (setq done t))
         ((string-prefix-p "-" a) (ngit-submodule--bad-usage))
         (t (setq done 'here)))
        (unless (eq done 'here) (setq args (cdr args)))))
    (when (member (car args) '(nil "")) (ngit-submodule--bad-usage))
    (when (cddr args) (ngit-submodule--bad-usage))
    (cons options args)))

(defun ngit-submodule--number (option value)
  (unless (string-match-p "\\`-?[0-9]+\\'" value)
    (ngit-submodule--quit 129 "error: option `%s' expects a numerical value\n" option))
  (string-to-number value))

(defun ngit-submodule--normalize (repo prefix path)
  "Return PATH, typed in PREFIX, as a clean path from the top of REPO."
  (let ((top (file-name-as-directory (file-truename (ngit-submodule--top repo))))
        (parts nil))
    (if (file-name-absolute-p path)
        (let ((full (expand-file-name path)))
          (unless (string-prefix-p top full)
            (ngit--die "fatal: %s: '%s' is outside repository at '%s'"
                       path path (directory-file-name top)))
          (setq path (substring full (length top))))
      (setq path (concat (ngit-submodule-file-name prefix) path)))
    (dolist (part (split-string path "/" t))
      (cond ((equal part "."))
            ((equal part "..")
             (unless parts
               (ngit--die "fatal: %s: '%s' is outside repository at '%s'"
                          path path (directory-file-name top)))
             (pop parts))
            (t (push part parts))))
    (unless parts (ngit--die "fatal: '%s' does not name a submodule path" path))
    (ngit-submodule--bytes (mapconcat #'identity (nreverse parts) "/"))))

(defun ngit-submodule--index-check (repo path force)
  "Refuse to add PATH over index entries of REPO."
  (let ((file (ngit-submodule-file-name path)))
    (dolist (entry (append (aref (ngit-read-index repo) 0) nil))
      (let ((name (aref entry 0)))
        (cond
         ((or (equal name path) (string-prefix-p (concat path "/") name))
          (unless force (ngit--die "fatal: '%s' already exists in the index" file))
          (unless (= (aref entry 2) #o160000)
            (ngit--die "fatal: '%s' already exists in the index and is not a submodule" file)))
         ((and (= (aref entry 2) #o160000) (string-prefix-p (concat name "/") path))
          (ngit--die "fatal: Pathspec '%s' is in submodule '%s'"
                     file (ngit-submodule-file-name name))))))))

(defun ngit-submodule--git-add (top &rest args)
  "Run \"add ARGS\" at TOP in this process and return its status."
  (require 'ngit-add)
  (let ((default-directory top)
        (ngit--invocation-directory top))
    (prog1 (ngit-cmd-add (ngit-discover top) args)
      (ngit--flush))))

(defun ngit-submodule-cmd-add (repo args quiet)
  "Run \"submodule add ARGS\" in REPO."
  (catch 'ngit-submodule-exit
    (let ((process-environment (cons "GIT_PROTOCOL_FROM_USER=0" process-environment)))
      (ngit-submodule--add repo args quiet))))

(defun ngit-submodule--add (repo args quiet)
  (ngit-submodule--require-worktree repo)
  (let* ((parsed (ngit-submodule--parse-add args))
         (options (car parsed))
         (url (nth 0 (cdr parsed)))
         (given (nth 1 (cdr parsed)))
         (force (plist-get options :force))
         (branch (plist-get options :branch))
         (reference (plist-get options :reference))
         (top (ngit-submodule--top repo))
         (prefix (ngit-submodule--cwd-prefix repo))
         (gitmodules (concat top ".gitmodules"))
         path file name real)
    (when (plist-get options :quiet) (setq quiet t))
    (unless (or (file-exists-p gitmodules)
                (and (not (ngit-index-lookup (aref (ngit-read-index repo) 0) ".gitmodules"))
                     (not (ngit-submodule--head-modules repo))))
      (ngit--die "fatal: please make sure that the .gitmodules file is in the working tree"))
    (when reference
      (setq reference (expand-file-name reference
                                        (or ngit--invocation-directory default-directory))))
    (unless given
      (require 'ngit-transport)
      (setq given (ngit-clone--basename url nil nil)))
    (cond
     ((ngit-submodule-relative-url-p url)
      (unless (equal prefix "")
        (ngit--die "fatal: Relative path can only be used from the toplevel of the working tree"))
      (setq real (ngit-submodule-file-name
                  (ngit-submodule-resolve-url repo (ngit-submodule--bytes url) nil t))))
     ((or (string-prefix-p "/" url) (string-search ":" url)) (setq real url))
     (t (ngit--die "fatal: repo URL: '%s' must be absolute or begin with ./|../" url)))
    (setq path (ngit-submodule--normalize repo prefix given)
          file (ngit-submodule-file-name path))
    (ngit-submodule--index-check repo path force)
    (ngit-submodule--check-path repo path)
    (when (file-exists-p (concat top file "/.git"))
      (let ((inner (ngit-submodule--open (concat top file))))
        (when (and inner (not (ngit-submodule--head inner)))
          (ngit--die "fatal: '%s' does not have a commit checked out" file))))
    (unless force
      (require 'ngit-check-ignore)
      (let ((default-directory top)
            (ngit--invocation-directory top))
        (when (eq 0 (ngit-cmd-check-ignore repo (list "-q" "--" file)))
          (ngit-submodule--quit
           1 "The following paths are ignored by one of your .gitignore files:\n%s\nhint: Use -f if you really want to add them.\nhint: Disable this message with \"git config advice.addIgnoredFile false\"\n"
           file))))
    (setq name (ngit-submodule--bytes (or (plist-get options :name) file)))
    (unless (ngit-submodule-name-p name)
      (ngit--die "fatal: '%s' is not a valid submodule name" (ngit-submodule-file-name name)))
    (cond
     ((file-directory-p (concat top file))
      (unless (ngit-submodule--open (concat top file))
        (ngit--die "fatal: '%s' already exists and is not a valid git repo" file))
      (ngit-submodule--tell "Adding existing repo at '%s' to the index\n" file))
     (t
      (let ((gitdir (ngit-submodule--gitdir repo name)))
        (when (file-directory-p gitdir)
          (if force
              (ngit-submodule--tell "Reactivating local git directory for submodule '%s'\n"
                                   (ngit-submodule-file-name name))
            (ngit--die
             "fatal: A git directory for '%s' is found locally with remote(s):\n%sIf you want to reuse this local git directory instead of cloning again from\n  %s\nuse the '--force' option. If the local git directory is not the correct repo\nor you are unsure what this means choose another name with the '--name' option."
             (ngit-submodule-file-name name) (ngit-submodule--remotes gitdir) real))))
      (unless (ngit-submodule-clone
               repo (list :path path :name name :url (ngit-submodule--bytes real)
                          :quiet quiet :progress (plist-get options :progress)
                          :reference reference :dissociate (plist-get options :dissociate)
                          :depth (plist-get options :depth)
                          :ref-format (plist-get options :ref-format)))
        (ngit-submodule--quit 128))
      (unless (or branch (ngit-submodule--head (ngit-submodule--open (concat top file))))
        (ngit-submodule--stderr "fatal: You are on a branch yet to be born\n")
        (ngit--die "fatal: unable to checkout submodule '%s'" file))
      (unless (= 0 (ngit-submodule-run
                    (concat top file)
                    (append '("checkout" "-f" "-q")
                            (and branch (list "-B" branch (concat "origin/" branch))))))
        (ngit--die "fatal: unable to checkout submodule '%s'" file))))
    (ngit-submodule--register repo path name url real branch force)
    0))

(defun ngit-submodule--head-modules (repo)
  (let ((head (ngit-resolve-ref repo "HEAD")))
    (and head
         (progn (require 'ngit-log)
                (ngit--literal-entry repo (ngit-unhex head) ".gitmodules")))))

(declare-function ngit--literal-entry "ngit-log" (repo tree path))
(declare-function ngit-clone--basename "ngit-transport" (source bare bundle))
(declare-function ngit-index-lookup "ngit-index" (entries name))

(defun ngit-submodule--remotes (gitdir)
  "Return the fetch remotes of GITDIR as the error message lists them."
  (let ((repo (ngit-with-other-repo (ngit--setup-repo (file-name-as-directory gitdir)
                                                      default-directory nil nil)))
        (lines nil))
    (dolist (entry (ngit-config-entries repo))
      (when (string-match "\\`remote\\.\\(.*\\)\\.url\\'" (car entry))
        (push (format "  %s\t%s\n" (match-string 1 (car entry)) (cdr entry)) lines)))
    (apply #'concat (sort lines #'string<))))

(defun ngit-submodule--register (repo path name url real branch force)
  "Record the added submodule in the configuration, index and .gitmodules."
  (require 'ngit-config-cmd)
  (require 'ngit-config-edit)
  (let* ((top (ngit-submodule--top repo))
         (file (ngit-submodule-file-name path))
         (section (concat "submodule." (ngit-submodule-file-name name) "."))
         (modules (concat top ".gitmodules")))
    (ngit-config-set repo (concat section "url") real)
    (unless (= 0 (apply #'ngit-submodule--git-add top
                        (append (and force '("--force"))
                                (list "--no-warn-embedded-repo" "--" file))))
      (ngit--die "fatal: Failed to add submodule '%s'" file))
    ;; Never write through a link that .gitmodules may be.
    (when (file-symlink-p modules)
      (ngit-submodule--stderr
       "error: invalid path '.gitmodules'\nerror: unable to add '.gitmodules' to index\nfatal: adding files failed\n")
      (ngit--die "fatal: Failed to register submodule '%s'" file))
    (ngit-config-cmd--set-file modules (concat section "path") file)
    (ngit-config-cmd--set-file modules (concat section "url") url)
    (when branch (ngit-config-cmd--set-file modules (concat section "branch") branch))
    (ngit--config-invalidate)
    (unless (= 0 (ngit-submodule--git-add top "--force" "--" ".gitmodules"))
      (ngit--die "fatal: Failed to register submodule '%s'" file))
    (let ((specs (ngit-config-get-all repo "submodule.active")))
      (unless (and specs
                   (progn
                     (require 'ngit-paths)
                     (let ((ngit--invocation-directory top))
                       (ngit-paths-match-p (ngit-pathspec-items repo specs) path))))
        (ngit-config-set repo (concat section "active") "true")))))

;;; update

(defconst ngit-submodule--update-flags
  '(("-q" :quiet t) ("--quiet" :quiet t) ("-v" :quiet nil) ("--verbose" :quiet nil)
    ("--progress" :progress t) ("-i" :init t) ("--init" :init t)
    ("--require-init" :require-init t :init t) ("--remote" :remote t)
    ("-N" :no-fetch t) ("--no-fetch" :no-fetch t) ("-f" :force t) ("--force" :force t)
    ("-r" :strategy "rebase") ("--rebase" :strategy "rebase")
    ("-m" :strategy "merge") ("--merge" :strategy "merge")
    ("--checkout" :strategy "checkout") ("--dissociate" :dissociate t)
    ("--recursive" :recursive t) ("--recommend-shallow" :recommend-shallow t)
    ("--no-recommend-shallow" :recommend-shallow nil)
    ("--single-branch" :single-branch yes) ("--no-single-branch" :single-branch no))
  "Options of \"submodule update\" without a value.")

(defconst ngit-submodule--update-values
  '(("--ref-format" . :ref-format) ("--reference" . :reference) ("--depth" . :depth)
    ("-j" . :jobs) ("--jobs" . :jobs) ("--filter" . :filter))
  "Options of \"submodule update\" with a value.")

(defun ngit-submodule--parse-update (args quiet)
  "Return (OPTIONS . PATHS) for the arguments of \"submodule update\"."
  (let ((options (list :quiet quiet :recommend-shallow t)) done)
    (while (and args (not done))
      (let* ((a (car args))
             (equals (and (string-prefix-p "--" a) (string-search "=" a)))
             (option (if equals (substring a 0 equals) a))
             (key (cdr (assoc option ngit-submodule--update-values)))
             (flags (cdr (assoc a ngit-submodule--update-flags))))
        (cond
         (key
          (let ((value (if equals
                           (substring a (1+ equals))
                         (prog1 (ngit-submodule--take-value args) (setq args (cdr args))))))
            (when (memq key '(:depth :jobs))
              (setq value (ngit-submodule--number (substring option (if (equal option "-j") 1 2))
                                                  value)))
            (setq options (plist-put options key value))))
         (flags
          (while flags
            (setq options (plist-put options (car flags) (cadr flags))
                  flags (cddr flags))))
         ((equal a "--") (setq done t))
         ((string-prefix-p "-" a) (ngit-submodule--bad-usage))
         (t (setq done 'here)))
        (unless (eq done 'here) (setq args (cdr args)))))
    (cons options args)))

(defun ngit-submodule-cmd-update (repo args quiet)
  "Run \"submodule update ARGS\" in REPO."
  (let ((super (getenv "NGIT_SUBMODULE_SUPER_PREFIX"))
        (process-environment (cons "GIT_PROTOCOL_FROM_USER=0" process-environment)))
    ;; Only the recursion sets it; hooks and commands must not see it.
    (setenv "NGIT_SUBMODULE_SUPER_PREFIX" nil)
    (catch 'ngit-submodule-exit
      (ngit-submodule--update repo args quiet super))))

(defun ngit-submodule--list (repo paths)
  "Return (PATH BIN UNMERGED) for the gitlinks of REPO that PATHS select."
  (let* ((index (ngit-read-index repo))
         (entries (aref index 0))
         (unmerged (mapcar (lambda (entry) (aref entry 0)) (aref index 9)))
         (items (and paths
                     (progn (require 'ngit-paths)
                            (mapcar (lambda (path) (ngit-pathspec-items repo (list path)))
                                    paths))))
         (matched (make-vector (length paths) nil))
         (found nil) (last nil))
    (dolist (entry (append entries nil))
      (let* ((name (aref entry 0))
             (selected (null items)))
        (let ((i 0))
          (dolist (item items)
            (when (ngit-paths-match-p item name) (aset matched i t) (setq selected t))
            (setq i (1+ i))))
        (when (and selected (not (equal name last))
                   (if (member name unmerged)
                       (seq-some (lambda (other) (and (equal (aref other 0) name)
                                                      (= (aref other 2) #o160000)))
                                 (aref index 9))
                     (= (aref entry 2) #o160000)))
          (setq last name)
          (push (list name (aref entry 1) (and (member name unmerged) t)) found))))
    (let ((i 0) (failed nil))
      (dolist (path paths)
        (unless (aref matched i)
          (setq failed t)
          (ngit-submodule--stderr
           "error: pathspec '%s' did not match any file(s) known to git\n" path))
        (setq i (1+ i)))
      (when failed (ngit-submodule--quit 1)))
    (nreverse found)))

(defun ngit-submodule--display (super prefix path)
  "Return how messages name PATH, below SUPER or as seen from PREFIX."
  (ngit-submodule-file-name
   (cond (super (concat (ngit-submodule--bytes super) path))
         ((equal prefix "") path)
         (t (ngit-submodule--bytes
             (file-relative-name (concat "/r/" (ngit-submodule-file-name path))
                                 (concat "/r/" (ngit-submodule-file-name prefix))))))))

(defun ngit-submodule--set-later (repo pending key value)
  (if pending
      (push (cons key value) (car pending))
    (ngit-config-set repo key value)))

(defun ngit-submodule--init (repo modules path display quiet &optional pending)
  "Register the submodule of REPO at PATH in the configuration.
With PENDING, a cell holding a list, collect the writes there instead: a
write drops the parsed configuration, which the next submodule reads."
  (require 'ngit-config-edit)
  (let ((module (ngit-submodule-by-path modules path)))
    (unless module
      (ngit--die "fatal: No url found for submodule path '%s' in .gitmodules" display))
    (let* ((name (plist-get module :name))
           (text (ngit-submodule-file-name name))
           (section (concat "submodule." text ".")))
      (unless (ngit-submodule-active-p repo module path)
        (ngit-submodule--set-later repo pending (concat section "active") "true"))
      (unless (ngit-submodule-config repo name "url")
        (let ((url (plist-get module :url)))
          (unless url
            (ngit--die "fatal: No url found for submodule path '%s' in .gitmodules" display))
          (setq url (ngit-submodule-file-name (ngit-submodule-resolve-url repo url)))
          (ngit-submodule--set-later repo pending (concat section "url") url)
          (unless quiet
            (ngit-submodule--stderr "Submodule '%s' (%s) registered for path '%s'\n"
                                    text url display))))
      (let ((update (plist-get module :update)))
        (when (and update (not (ngit-submodule-config repo name "update")))
          (ngit-submodule--set-later repo pending (concat section "update") update))))))

(defun ngit-submodule--config-text (repo)
  (let ((file (ngit--config-file repo)))
    (and (file-exists-p file) (decode-coding-string (ngit--read-file file) 'utf-8))))

(defun ngit-submodule--config-end (text)
  "Split TEXT where `ngit-config-set' adds a new section: (HEAD . TAIL)."
  (let* ((events (ngit--cfg-events text))
         (pos (if (> (length events) 0) (aref (aref events (1- (length events))) 2) 0)))
    (when (and (> pos 0) (< pos (length text))
               (/= (aref text (1- pos)) ?\n) (= (aref text pos) ?\n))
      (setq pos (1+ pos)))
    (cons (concat (substring text 0 pos)
                  (if (and (> pos 0) (/= (aref text (1- pos)) ?\n)) "\n" ""))
          (substring text pos))))

(defun ngit-submodule--write-init (repo writes)
  "Set the (KEY . VALUE) pairs WRITES in REPO's configuration, in order.
The bytes are those of one `ngit-config-set' per pair, but the file is
written once for pairs that only extend its new sections."
  (when writes
    (require 'ngit-config-edit)
    (let ((original (let ((text (ngit-submodule--config-text repo)) names)
                      (when text
                        (dolist (event (append (ngit--cfg-events text) nil))
                          (when (eq (aref event 0) 'section) (push (aref event 3) names))))
                      names))
          ;; HEAD (reversed parts) and TAIL of the file not yet written.
          (head nil) (tail nil) (appended nil) (last nil) (keys nil))
      (unwind-protect
          (dolist (write writes)
            (let* ((split (ngit--cfg-split-key (car write)))
                   (base (car split))
                   (new (not (or (member base original) (member base appended)))))
              (if (and head (or new (equal base last))
                       (not (member (car write) keys)))
                  (progn
                    (unless (equal base last)
                      (push (ngit--cfg-section-header base) head)
                      (push base appended)
                      (setq last base keys nil))
                    (push (ngit--cfg-pair (cdr split) (cdr write)) head)
                    (push (car write) keys))
                (when head
                  (let ((text (apply #'concat (append (reverse head) (list tail)))))
                    (setq head nil)
                    (ngit--config-write repo text)))
                (ngit-config-set repo (car write) (cdr write))
                (when new
                  (let ((end (ngit-submodule--config-end (ngit-submodule--config-text repo))))
                    (setq head (list (car end)) tail (cdr end)
                          last base keys (list (car write)))
                    (push base appended))))))
        (when head
          (ngit--config-write repo (apply #'concat (append (reverse head) (list tail)))))))))

(defun ngit-submodule--configured-update (repo module)
  "Return the update mode of MODULE from the configuration or .gitmodules."
  (or (ngit-submodule-config repo (plist-get module :name) "update")
      (plist-get module :update)))

(defun ngit-submodule--prepare (repo modules item options super prefix warn)
  "Decide what to do with ITEM.  Return a plist, or nil to skip it."
  (pcase-let ((`(,path ,bin ,unmerged) item))
    (let* ((display (ngit-submodule--display super prefix path))
           (module (ngit-submodule-by-path modules path))
           (missing (lambda ()
                      (when warn
                        (ngit-submodule--stderr
                         "Submodule path '%s' not initialized\nMaybe you want to use 'update --init'?\n"
                         display)))))
      (cond
       (unmerged (ngit-submodule--stderr "Skipping unmerged submodule %s\n" display) nil)
       ((not module) (funcall missing) nil)
       ((let ((strategy (plist-get options :strategy)))
          (if strategy (equal strategy "none")
            (equal (ngit-submodule--configured-update repo module) "none")))
        (ngit-submodule--stderr "Skipping submodule '%s'\n" display)
        nil)
       ((not (ngit-submodule-active-p repo module path)) (funcall missing) nil)
       (t (let ((url (ngit-submodule-config repo (plist-get module :name) "url")))
            (unless (stringp url)
              (setq url (plist-get module :url))
              (when url (setq url (ngit-submodule-resolve-url repo url))))
            (ngit-submodule--check-path repo path)
            (list :path path :oid (ngit-hex bin) :module module :display display
                  :url url
                  ;; Read now: reads of submodules drop the parsed config.
                  :configured (ngit-submodule-config repo (plist-get module :name) "update")
                  :branch (and (plist-get options :remote)
                               (ngit-submodule-config repo (plist-get module :name)
                                                      "branch"))
                  :clone (not (file-exists-p
                               (concat (ngit-submodule--full repo path) "/.git"))))))))))

(defun ngit-submodule--clone-options (item options)
  (let* ((module (plist-get item :module))
         (name (ngit-submodule-file-name (plist-get module :name))))
    (unless (plist-get item :url)
      (ngit--die "fatal: cannot clone submodule '%s' without a URL" name))
    (list :path (plist-get item :path) :name (plist-get module :name)
          :url (plist-get item :url)
          :depth (if (and (plist-get options :recommend-shallow)
                          (eq (plist-get module :shallow) 'yes))
                     1 (plist-get options :depth))
          :quiet (plist-get options :quiet) :progress (plist-get options :progress)
          :reference (plist-get options :reference)
          :dissociate (plist-get options :dissociate)
          :single-branch (plist-get options :single-branch)
          :require-init (plist-get options :require-init)
          :ref-format (plist-get options :ref-format))))

(defun ngit-submodule--clone-all (repo items options)
  "Clone what ITEMS lack; each failure is tried once more at the end."
  (let* ((queue (seq-filter (lambda (item) (plist-get item :clone)) items))
        (retry nil)
        (jobs (progn (require 'ngit-submodule-parallel)
                     (ngit-submodule--jobs repo options queue)))
        (ngit-submodule--alternate (and queue (ngit-submodule--alternate-settings repo))))
    (when (> jobs 1)
      (ngit-submodule--clone-parallel repo queue options jobs)
      (setq queue nil))
    (dolist (item queue)
      (unless (ngit-submodule-clone repo (ngit-submodule--clone-options item options))
        (ngit-submodule--stderr "Failed to clone '%s'. Retry scheduled\n"
                                (ngit-submodule-file-name (plist-get item :path)))
        (push item retry)))
    (dolist (item (nreverse retry))
      (unless (ngit-submodule-clone repo (ngit-submodule--clone-options item options))
        (ngit-submodule--quit 1 "Failed to clone '%s' a second time, aborting\n"
                              (ngit-submodule-file-name (plist-get item :path)))))))

(defun ngit-submodule--update (repo args quiet super)
  (ngit-submodule--require-worktree repo)
  (let* ((parsed (ngit-submodule--parse-update args quiet))
         (options (car parsed))
         (paths (cdr parsed))
         (init (plist-get options :init))
         (prefix (ngit-submodule--cwd-prefix repo)))
    (when (plist-get options :filter)
      (unless init
        (ngit-submodule--quit 129 "%s" ngit-submodule--filter-usage))
      (ngit--die "fatal: submodule update --filter is not supported"))
    (when (plist-get options :reference)
      (setq options (plist-put options :reference
                               (expand-file-name
                                (plist-get options :reference)
                                (or ngit--invocation-directory default-directory)))))
    (let ((list (ngit-submodule--list repo paths)))
      (when (and init list)
        (let ((modules (ngit-submodule-modules repo))
              (only-active (and (not paths)
                                (ngit-config-get-all repo "submodule.active"))))
          (let ((writes (list nil)))
            (unwind-protect
                (dolist (item list)
                  (let* ((path (car item))
                         (display (ngit-submodule--display super prefix path)))
                    (when (or (not only-active)
                              (let ((module (ngit-submodule-by-path modules path)))
                                (and module (ngit-submodule-active-p repo module path))))
                      (ngit-submodule--init repo modules path display
                                            (plist-get options :quiet) writes))))
              (ngit-submodule--write-init repo (nreverse (car writes)))))))
      (let* ((modules (and list (ngit-submodule-modules repo)))
             (items (delq nil (mapcar (lambda (item)
                                        (ngit-submodule--prepare
                                         repo modules item options super prefix
                                         (and paths t)))
                                      list)))
             (status 0))
        (ngit-submodule--clone-all repo items options)
        (when items
          (setq status (ngit-submodule--update-all repo items options)))
        status))))

(defun ngit-submodule--reachable-p (directory sub oid)
  "Whether the commit OID is reachable from a ref in the submodule."
  (or (equal (ngit-submodule--head sub) oid)
      ;; A missing commit is not reachable; rev-list would complain about it.
      (and (ngit-with-other-repo (ngit-object-exists-p sub (ngit-unhex oid)))
           (let ((result (ngit-submodule-run
                     directory (list "rev-list" "-n" "1" oid "--not" "--all") 'capture)))
        (and (= (car result) 0) (equal (cdr result) ""))))))

(defun ngit-submodule--fetch (directory options &optional remote oid)
  (let ((args (list "fetch")))
    (when (plist-get options :quiet) (setq args (append args '("--quiet"))))
    (when (plist-get options :depth)
      (setq args (append args (list (format "--depth=%d" (plist-get options :depth))))))
    (when oid (setq args (append args (list remote oid))))
    (= 0 (ngit-submodule-run directory args))))

(defun ngit-submodule--remote-branch (repo item)
  (let* ((module (plist-get item :module))
         (branch (or (plist-get item :branch) (plist-get module :branch))))
    (cond ((not branch) "HEAD")
          ((equal branch ".")
           (let ((current (ngit-submodule--branch repo)))
             (unless current
               (ngit--die "fatal: Submodule (%s) branch configured to inherit branch from superproject, but the superproject is not on any branch"
                          (ngit-submodule-file-name (plist-get module :name))))
             (ngit-refname-text (if (string-prefix-p "refs/heads/" current)
                                  (substring current 11) current))))
          (t (ngit-submodule-file-name branch)))))

(defun ngit-submodule--update-mode (item options display)
  (let* ((module (plist-get item :module))
         (configured (plist-get item :configured))
         (mode (or (plist-get options :strategy)
                   (and configured
                        (let ((text (if (eq configured t) ""
                                      (ngit-submodule-file-name configured))))
                          (unless (or (member text '("none" "checkout" "merge" "rebase"))
                                      (string-prefix-p "!" text))
                            (ngit--die "fatal: Invalid update mode '%s' configured for submodule path '%s'"
                                       text display))
                          text))
                   (plist-get module :update)
                   "checkout")))
    (if (and (plist-get item :clone) (member mode '("merge" "rebase" "none")))
        "checkout"
      mode)))

(defun ngit-submodule--update-check (repo item options)
  "Check the submodule of ITEM in REPO; return (SUB MODE CURRENT)."
  (let* ((path (plist-get item :path))
         (display (plist-get item :display))
         (directory (ngit-submodule--full repo path))
         (sub (ngit-submodule--open directory))
         (mode (ngit-submodule--update-mode item options display))
         (current nil))
    (unless sub
      (ngit--die "fatal: could not get a repository handle for submodule '%s'"
                 (ngit-submodule-file-name path)))
    (ngit-submodule--keeping-config
      ;; The setting is normally in the local file, which opening has read.
      (unless (ngit-with-other-repo
                (ngit--config-startup sub)
                (or (assoc "core.worktree" ngit--config-startup-entries)
                    (ngit-config-get sub "core.worktree")))
        (ngit-submodule--attach directory (ngit-repo-gitdir sub))))
    (unless (plist-get item :clone)
      (unless (setq current (ngit-submodule--head sub))
        (ngit--die "fatal: Unable to find current revision in submodule path '%s'" display)))
    (list sub mode current)))

(defun ngit-submodule--update-one (repo item options)
  "Bring one submodule of REPO to its commit; return the exit status."
  (pcase-let* ((`(,sub ,mode ,current) (ngit-submodule--update-check repo item options))
               (display (plist-get item :display))
               (directory (ngit-submodule--full repo (plist-get item :path)))
               (quiet (plist-get options :quiet))
               (oid (plist-get item :oid)))
    (when (plist-get options :remote)
      (let ((ref (concat "refs/remotes/" (ngit-submodule-default-remote sub) "/"
                         (ngit-submodule--remote-branch repo item))))
        (unless (or (plist-get options :no-fetch)
                    (ngit-submodule--fetch directory options))
          (ngit--die "fatal: Unable to fetch in submodule path '%s'" display))
        (unless (setq oid (ngit-with-other-repo
                            (ngit-resolve-ref (ngit--discovered-again directory)
                                              (ngit-refname-bytes ref))))
          (ngit--die "fatal: Unable to find %s revision in submodule path '%s'" ref display))))
    (let ((status 0))
      (when (or (plist-get options :force) (not (equal oid current)))
        (setq status (ngit-submodule--checkout directory sub item options mode oid current)))
      (if (and (= status 0) (plist-get options :recursive))
          (ngit-submodule--recurse directory display options quiet)
        status))))

(defun ngit--discovered-again (directory)
  "Open DIRECTORY afresh, after a child changed its refs."
  (ngit-discover (file-name-as-directory directory)))

(defun ngit-submodule--checkout-arguments (options oid current)
  (append '("checkout" "-q")
          (and (or (not current) (plist-get options :force)) '("-f"))
          (list oid)))

(defun ngit-submodule--checkout (directory sub item options mode oid current)
  (let* ((display (plist-get item :display))
         (quiet (plist-get options :quiet))
         (command (and (string-prefix-p "!" mode) (substring mode 1)))
         status)
    (unless (or (plist-get options :no-fetch)
                (ngit-submodule--reachable-p directory sub oid))
      (unless (or (ngit-submodule--fetch directory options) quiet)
        (ngit-submodule--stderr
         "Unable to fetch in submodule path '%s'; trying to directly fetch %s\n" display oid))
      (unless (or (ngit-submodule--reachable-p
                   directory (ngit-with-other-repo (ngit--discovered-again directory)) oid)
                  (ngit-submodule--fetch
                   directory options
                   (ngit-submodule-default-remote sub) oid))
        (ngit-submodule--quit
         128 "fatal: Fetched in submodule path '%s', but it did not contain %s. Direct fetching of that commit failed.\n"
         display oid)))
    (setq status
          (cond
           (command
            (ngit-submodule-spawn
             directory (list "/bin/sh" "-c" (concat command " \"$@\"") command oid)
             nil '("GIT_DIR=.git")))
           ((equal mode "checkout")
            (ngit-submodule-run
             directory (ngit-submodule--checkout-arguments options oid current)))
           (t (ngit-submodule-run
               directory (append (list mode) (and quiet '("--quiet")) (list oid))))))
    (ngit-submodule--checkout-report item options mode oid status)))

(defun ngit-submodule--checkout-report (item options mode oid status)
  "Report the STATUS of moving ITEM to OID by MODE; return the result."
  (let* ((display (plist-get item :display))
         (quiet (plist-get options :quiet))
         (command (and (string-prefix-p "!" mode) (substring mode 1))))
    (cond
     ((= status 0)
      (unless quiet
        (cond (command (ngit-submodule--tell "Submodule path '%s': '%s %s'\n"
                                            display command oid))
              ((equal mode "checkout")
               (ngit-submodule--tell "Submodule path '%s': checked out '%s'\n" display oid))
              ((equal mode "merge")
               (ngit-submodule--tell "Submodule path '%s': merged in '%s'\n" display oid))
              (t (ngit-submodule--tell "Submodule path '%s': rebased into '%s'\n" display oid))))
      0)
     (command
      (ngit-submodule--quit 128 "fatal: Execution of '%s %s' failed in submodule path '%s'\n"
                            command oid display))
     ((equal mode "checkout")
      (ngit-submodule--stderr "fatal: Unable to checkout '%s' in submodule path '%s'\n"
                              oid display)
      ;; Git goes on after a refused checkout, not after a fatal one.
      (if (= status 128) 128 1))
     (t (ngit-submodule--quit 128 "fatal: Unable to %s '%s' in submodule path '%s'\n"
                              mode oid display)))))

(defun ngit-submodule--update-arguments (options)
  "Return the command line that repeats OPTIONS."
  (let (args)
    (dolist (pair '((:init . "--init") (:require-init . "--require-init")
                    (:remote . "--remote") (:no-fetch . "--no-fetch")
                    (:force . "--force") (:recursive . "--recursive")
                    (:quiet . "--quiet") (:progress . "--progress")
                    (:dissociate . "--dissociate")))
      (when (plist-get options (car pair)) (push (cdr pair) args)))
    (unless (plist-get options :recommend-shallow) (push "--no-recommend-shallow" args))
    (when (plist-get options :strategy)
      (push (concat "--" (plist-get options :strategy)) args))
    (when (plist-get options :depth)
      (push (format "--depth=%d" (plist-get options :depth)) args))
    (when (plist-get options :reference)
      (push (concat "--reference=" (plist-get options :reference)) args))
    (when (plist-get options :ref-format)
      (push (concat "--ref-format=" (plist-get options :ref-format)) args))
    (pcase (plist-get options :single-branch)
      ('yes (push "--single-branch" args))
      ('no (push "--no-single-branch" args)))
    (nreverse args)))

(defun ngit-submodule--recurse (directory display options _quiet)
  "Update the submodules of the submodule at DIRECTORY; return the status."
  (let ((sub (ngit-with-other-repo (ngit--discovered-again directory))))
    ;; Without a gitlink the child process would have nothing to do.
    (if (not (seq-some (lambda (entry) (= (aref entry 2) #o160000))
                       (ngit-with-other-repo (aref (ngit-read-index sub) 0))))
        0
      (let ((status (ngit-submodule-run
                     directory
                     (append '("submodule" "update")
                             (ngit-submodule--update-arguments options))
                     nil (list (concat "NGIT_SUBMODULE_SUPER_PREFIX=" display "/")))))
        (unless (= status 0)
          (ngit-submodule--stderr "fatal: Failed to recurse into submodule path '%s'\n"
                                  display))
        status))))

;;; clone

(defun ngit-submodule-clone-parameters (specs references)
  "Return the settings that clone --recurse-submodules=SPECS writes, newest first.
REFERENCES are the --reference options as (PATH . OPTIONAL) pairs."
  (let ((parameters (mapcar (lambda (spec) (concat "submodule.active=" spec)) specs)))
    (when (ngit-config-bool nil "submodule.stickyrecursiveclone" nil)
      (setq parameters (append parameters '("submodule.recurse=true"))))
    (when references
      (when (and (seq-some #'cdr references) (seq-some (lambda (r) (not (cdr r))) references))
        (ngit--die "fatal: clone --recursive is not compatible with both --reference and --reference-if-able"))
      (setq parameters
            (append parameters
                    (list "submodule.alternateLocation=superproject"
                          (concat "submodule.alternateErrorStrategy="
                                  (if (cdr (car references)) "info" "die"))))))
    (reverse parameters)))

(defun ngit-submodule-clone-recurse (repo options)
  "Initialize the submodules of the freshly cloned REPO; return the status.
OPTIONS is a plist with :quiet :progress :shallow :remote :single-branch."
  (let ((top (ngit-submodule--top repo))
        (args (list "submodule" "update" "--require-init" "--init" "--recursive")))
    (when (plist-get options :jobs)
      (setq args (append args (list (concat "--jobs=" (plist-get options :jobs))))))
    (when (plist-get options :shallow) (setq args (append args '("--depth=1"))))
    (when (plist-get options :progress) (setq args (append args '("--progress"))))
    (when (plist-get options :quiet) (setq args (append args '("--quiet"))))
    (when (plist-get options :remote)
      (setq args (append args '("--remote" "--no-fetch"))))
    (setq args (append args (list (if (plist-get options :single-branch)
                                      "--single-branch" "--no-single-branch"))))
    (ngit-submodule-spawn
     top (ngit-submodule-self-command args) nil
     (list (concat "GIT_DIR=" (expand-file-name (ngit-repo-gitdir repo)))
           (concat "GIT_WORK_TREE=" (directory-file-name (expand-file-name top)))
           "GIT_PROTOCOL_FROM_USER=0"))))

(provide 'ngit-submodule-update)
;;; ngit-submodule-update.el ends here
