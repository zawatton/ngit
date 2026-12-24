;;; ngit-submodule-common.el --- .gitmodules and submodule children -*- lexical-binding: t; -*-

;;; Commentary:

;; Shared by every command that knows about submodules.  Names, paths and
;; other values are byte strings, like the paths of index entries.

;;; Code:

(require 'ngit-config)
(require 'ngit-index)
(require 'ngit-transport-process)

(defvar ngit--invocation-directory)
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-peel "ngit-rev" (repo hex type))
(declare-function ngit-read-ref "ngit-rev" (repo name))
(declare-function ngit-resolve-ref "ngit-rev" (repo name &optional depth))
(declare-function ngit-paths-match-p "ngit-paths" (items path))
(declare-function ngit-pathspec-items "ngit-paths" (repo paths))
(declare-function ngit--flush "ngit-cli" ())
(declare-function ngit--literal-entry "ngit-log" (repo tree path))
(declare-function ngit-filter--io "ngit-filter" (conn data))

(defconst ngit-submodule--main-file
  (expand-file-name "ngit-main.el" (file-name-directory load-file-name)))

(defun ngit-submodule--bytes (value)
  (if (stringp value) (encode-coding-string value 'utf-8) value))

(defun ngit-submodule-file-name (path)
  "Return byte string PATH as a file name for Lisp file functions."
  (decode-coding-string path 'utf-8))

(defun ngit-submodule-name-p (name)
  "Whether NAME is not empty and has no \"..\" component."
  (and (not (equal name ""))
       (not (member ".." (split-string name "[/\\]")))))

(defun ngit-submodule--set (modules name key value origin overwrite)
  "Store one KEY and VALUE of submodule NAME in the table MODULES."
  (let* ((module (or (gethash name modules)
                     (puthash name (list :name name) modules)))
         (field (cdr (assoc key '(("path" . :path) ("url" . :url)
                                  ("update" . :update) ("branch" . :branch)
                                  ("ignore" . :ignore) ("shallow" . :shallow)
                                  ("fetchrecursesubmodules" . :fetch-recurse)))))
         (setting (concat "submodule." name "." key)))
    (when field
      (when (and (eq value t) (member key '("path" "url" "update" "branch" "ignore")))
        (ngit-native-write-stderr (format "error: missing value for '%s'\n" setting))
        (ngit--config-bad-line))
      (cond
       ((and (not overwrite) (plist-member module field))
        (ngit-native-write-stderr
         (format "warning: %s:.gitmodules, multiple configurations found for '%s'. Skipping second one!\n"
                 origin setting)))
       ((and (member key '("path" "url")) (string-prefix-p "-" value))
        (ngit-native-write-stderr
         (format "warning: ignoring '%s' which may be interpreted as a command-line option: %s\n"
                 setting value)))
       ((and (equal key "ignore") (not (member value '("untracked" "dirty" "all" "none"))))
        (ngit-native-write-stderr
         (format "warning: Invalid parameter '%s' for config option '%s'\n" value setting)))
       ((and (equal key "update") (not (member value '("none" "checkout" "rebase" "merge"))))
        ;; A command is accepted from the configuration only.
        (ngit--die "fatal: invalid value for '%s'" setting))
       (t
        (when (equal key "shallow")
          (setq value (if (ngit--config-boolean-value value setting) 'yes 'no)))
        (when (equal key "fetchrecursesubmodules")
          (setq value (ngit-submodule-fetch-recurse-value value setting)))
        (puthash name (plist-put module field value) modules))))))

(defun ngit-submodule-fetch-recurse-value (value setting)
  "Parse the fetchRecurseSubmodules VALUE of SETTING: `yes', `no' or `on-demand'."
  (cond ((or (eq value t) (member (downcase value) '("true" "yes" "on"))) 'yes)
        ((equal value "on-demand") 'on-demand)
        ((member (downcase value) '("false" "no" "off" "")) 'no)
        (t (let ((number (ngit--config-parse-integer value)))
             (cond ((cdr number) (ngit--die "fatal: bad %s argument: %s" setting value))
                   ((= (car number) 0) 'no)
                   (t 'yes))))))

(defvar ngit-submodule--parsed (make-hash-table :test 'equal)
  "Modules already parsed: Git reads each .gitmodules, and warns, once.")

(defun ngit-submodule--parse (text source origin overwrite)
  "Parse .gitmodules TEXT read from SOURCE into a list of modules."
  (let ((key (list text source origin overwrite)))
    (or (gethash key ngit-submodule--parsed)
        (puthash key (ngit-submodule--parse-1 text source origin overwrite)
                 ngit-submodule--parsed))))

(defun ngit-submodule--parse-1 (text source origin overwrite)
  (let* ((modules (make-hash-table :test 'equal)) names
         (ngit--config-source source) (ngit--config-line 0)
         (ngit--config-locations nil) (ngit--config-source-kind 'file))
    (ngit--config-parse
     text
     (lambda (entry)
       (let* ((key (ngit-submodule--bytes (car entry)))
              (end (and (string-match "\\.[^.]*\\'" key) (match-beginning 0))))
         (when (and (string-prefix-p "submodule." key) end (> end 9))
           (let ((name (substring key 10 end)))
             (if (not (ngit-submodule-name-p name))
                 (ngit-native-write-stderr
                  (format "warning: ignoring suspicious submodule name: %s\n" name))
               (unless (gethash name modules) (push name names))
               (ngit-submodule--set modules name (substring key (1+ end))
                                    (ngit-submodule--bytes (cdr entry))
                                    origin overwrite)))))))
    (mapcar (lambda (name) (gethash name modules)) (nreverse names))))

(defun ngit-submodule--blob-modules (repo bin origin overwrite)
  (ngit-submodule--parse
   (decode-coding-string (cdr (ngit-read-object repo bin)) 'utf-8)
   (concat "blob " (ngit-hex bin)) origin overwrite))

(defun ngit-submodule-modules (repo &optional entries)
  "Return the modules that .gitmodules of REPO names, in file order.
The work tree file comes first, then the index (ENTRIES, when the caller
already has them), then HEAD.  A module is a plist with :name, :path,
:url, :update, :branch, :ignore, :shallow (`yes' or `no') and
:fetch-recurse (`yes', `no' or `on-demand'); unset keys are absent."
  (let* ((top (ngit-repo-toplevel repo))
         (file (and top (expand-file-name ".gitmodules" top))))
    (if (and file (file-exists-p file))
        (ngit-submodule--parse (decode-coding-string (ngit--read-file file) 'utf-8)
                               file "WORKTREE" t)
      (let* ((entry (ngit-index-lookup (or entries (aref (ngit-read-index repo) 0))
                                       ".gitmodules"))
             (head (and (not entry) (ngit-resolve-ref repo "HEAD"))))
        (cond (entry (ngit-submodule--blob-modules repo (aref entry 1) "WORKTREE" t))
              (head (ngit-submodule-tree-modules repo (ngit-unhex head) "WORKTREE" t)))))))

(defun ngit-submodule-tree-modules (repo commit &optional origin overwrite)
  "Return the modules that .gitmodules of the binary id COMMIT names.
Unless OVERWRITE is set, the first of two equal keys wins with a warning."
  (require 'ngit-log)
  (let* ((tree (ngit-unhex (ngit-peel repo (ngit-hex commit) 'tree)))
         (entry (ngit--literal-entry repo tree ".gitmodules")))
    (when entry
      (ngit-submodule--blob-modules repo (cdr entry) (or origin (ngit-hex commit))
                                    overwrite))))

(defun ngit-submodule-by-path (modules path)
  "Return the module of MODULES at byte string PATH; the last one wins."
  (let (found)
    (dolist (module modules found)
      (when (equal (plist-get module :path) path) (setq found module)))))

(defun ngit-submodule-by-name (modules name)
  "Return the module of MODULES called NAME."
  (seq-find (lambda (module) (equal (plist-get module :name) name)) modules))

(defun ngit-submodule-config (repo name variable)
  "Return submodule.NAME.VARIABLE of REPO's configuration as bytes, t or nil."
  (ngit-submodule--bytes
   (ngit-config-get repo (concat "submodule." (ngit-submodule-file-name name)
                                 "." variable))))

(defun ngit-submodule-active-p (repo module path)
  "Whether the submodule MODULE at PATH is active, by the rules of Git."
  (when module
    (let* ((name (plist-get module :name))
           (own (ngit-submodule-config repo name "active")))
      (if own
          (ngit--config-boolean-value own (concat "submodule." name ".active"))
        (let ((specs (ngit-config-get-all repo "submodule.active")))
          (if specs
              (let ((ngit--invocation-directory (ngit-repo-toplevel repo)))
                (ngit-paths-match-p (ngit-pathspec-items repo specs) path))
            (and (ngit-submodule-config repo name "url") t)))))))

(defun ngit-submodule-default-remote (repo)
  "Return the name of the remote that REPO's branch fetches from."
  (let ((head (ngit-read-ref repo "HEAD")))
    (or (and head (string-prefix-p "ref: refs/heads/" head)
             (ngit-config-get repo (concat "branch." (decode-coding-string
                                                     (substring head 16) 'utf-8)
                                           ".remote")))
        "origin")))

(defun ngit-submodule-relative-url-p (url)
  "Whether the submodule URL is relative to the superproject's remote."
  (or (string-prefix-p "./" url) (string-prefix-p "../" url)))

(defun ngit-submodule-resolve-url (repo url &optional up-path quiet)
  "Resolve the byte string URL of .gitmodules against REPO's default remote.
A URL that does not start with \"./\" or \"../\" is returned as it is.
UP-PATH is put before a result that is a relative path.  QUIET suppresses
the warning about a repository without a remote URL."
  (if (not (ngit-submodule-relative-url-p url))
      url
    (let* ((key (concat "remote." (ngit-submodule-default-remote repo) ".url"))
           (remote (ngit-submodule--bytes (ngit-config-get repo key)))
           relative colon)
      (unless (and (stringp remote) (not (equal remote "")))
        (unless quiet
          (ngit--flush)
          (ngit-native-write-stderr
           (format "warning: could not look up configuration '%s'. Assuming this repository is its own authoritative upstream.\n"
                   key)))
        (setq remote (ngit-submodule--bytes
                      (directory-file-name (file-truename (ngit-repo-toplevel repo))))))
      (when (string-suffix-p "/" remote) (setq remote (substring remote 0 -1)))
      (let ((slash (string-search "/" remote))
            (mark (string-search ":" remote)))
        (setq relative (and (or (not mark) (and slash (< slash mark)))
                            (not (string-prefix-p "/" remote)))))
      (when (and relative (not (ngit-submodule-relative-url-p remote)))
        (setq remote (concat "./" remote)))
      (while (ngit-submodule-relative-url-p url)
        (if (string-prefix-p "./" url)
            (setq url (substring url 2))
          (setq url (substring url 3))
          (let ((cut (ngit-submodule--last remote ?/)))
            (cond
             (cut (setq remote (substring remote 0 cut)))
             ((setq cut (ngit-submodule--last remote ?:))
              (setq remote (substring remote 0 cut) colon t))
             ((or relative (equal remote "."))
              (ngit--die "fatal: cannot strip one component off url '%s'"
                         (decode-coding-string remote 'utf-8)))
             (t (setq remote "."))))))
      (let ((result (concat remote (if colon ":" "/") url)))
        (when (string-suffix-p "/" url) (setq result (substring result 0 -1)))
        (when (string-prefix-p "./" result) (setq result (substring result 2)))
        (if (and up-path relative) (concat up-path result) result)))))

(defun ngit-submodule--last (string char)
  "Return the position of the last CHAR in STRING, or nil."
  (let ((i (1- (length string))))
    (while (and (>= i 0) (/= (aref string i) char)) (setq i (1- i)))
    (and (>= i 0) i)))

(defun ngit-submodule-self-command (args)
  "Return the argument vector that runs this program with ARGS."
  (let* ((directory (file-name-directory ngit-submodule--main-file))
         (launcher (expand-file-name "../bin/ngit" directory))
         (runtime (or (getenv "NGIT_NELISP") "")))
    ;; The launcher uses the startup image.  See `ngit-tr--service-command'.
    (if (and (file-executable-p launcher)
             (seq-every-p (lambda (value)
                            (or (not (string-search "/" value))
                                (file-name-absolute-p value)))
                          (list runtime (or (getenv "NGIT_NELISP_ROOT") "")))
             (or (not (equal runtime ""))
                 (file-executable-p (expand-file-name "../runtime/nelisp" directory))
                 (executable-find "nelisp")))
        (cons launcher args)
      (append (list (file-truename "/proc/self/exe") "--load"
                    ngit-submodule--main-file "--" "--@")
              (mapcar (lambda (arg) (concat "@" arg)) args)))))

(defun ngit-submodule-spawn (directory argv &optional output env stdin)
  "Run ARGV in DIRECTORY without the environment of the current repository.
OUTPUT nil keeps standard output; `capture' returns (STATUS . BYTES)
instead of the status; `stderr' joins it to standard error.  ENV is a list
of \"NAME=VALUE\" strings to add.  Standard input is /dev/null, or the
caller's own when STDIN is non-nil."
  (require 'ngit-filter)
  (ngit--flush)
  (let* ((conn (ngit-transport--spawn
                argv (append env (ngit--other-repo-environment t)) directory
                (pcase output ('capture nil) ('stderr t) (_ 'inherit))
                (if stdin 'inherit t)))
         (bytes nil) (status nil))
    (unwind-protect
        (when (eq output 'capture) (setq bytes (ngit-filter--io conn "")))
      (setq status (ngit-transport-close conn)))
    (if (eq output 'capture) (cons status bytes) status)))

(defun ngit-submodule-run (directory args &optional output env)
  "Run ngit with ARGS in the submodule checked out in DIRECTORY.
OUTPUT and ENV are as in `ngit-submodule-spawn'."
  (ngit-submodule-spawn directory (ngit-submodule-self-command args) output
                        (cons "GIT_DIR=.git" env)))

(provide 'ngit-submodule-common)
;;; ngit-submodule-common.el ends here
