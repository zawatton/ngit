;;; ngit-command-list.el --- static Git 2.47.3 command catalogs -*- lexical-binding: t; -*-

;;; Code:

(defvar ngit--commands)
(defvar ngit-native--dir)
(declare-function ngit-config-entries "ngit-config" (repo))
(declare-function ngit-config-get "ngit-config" (repo key))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-discover "ngit-store" (&optional dir))

(defconst ngit-cli--git-2473-builtins
  '("add" "am" "annotate" "apply" "archive" "bisect" "blame" "branch"
    "bugreport" "bundle" "cat-file" "check-attr" "check-ignore"
    "check-mailmap" "check-ref-format" "checkout" "checkout--worker"
    "checkout-index" "cherry" "cherry-pick" "clean" "clone" "column"
    "commit" "commit-graph" "commit-tree" "config" "count-objects"
    "credential" "credential-cache" "credential-cache--daemon"
    "credential-store" "describe" "diagnose" "diff" "diff-files"
    "diff-index" "diff-tree" "difftool" "fast-export" "fast-import"
    "fetch" "fetch-pack" "fmt-merge-msg" "for-each-ref" "for-each-repo"
    "format-patch" "fsck" "fsck-objects" "fsmonitor--daemon" "gc"
    "get-tar-commit-id" "grep" "hash-object" "help" "hook" "index-pack"
    "init" "init-db" "interpret-trailers" "log" "ls-files" "ls-remote"
    "ls-tree" "mailinfo" "mailsplit" "maintenance" "merge" "merge-base"
    "merge-file" "merge-index" "merge-ours" "merge-recursive"
    "merge-recursive-ours" "merge-recursive-theirs" "merge-subtree"
    "merge-tree" "mktag" "mktree" "multi-pack-index" "mv" "name-rev"
    "notes" "pack-objects" "pack-redundant" "pack-refs" "patch-id"
    "pickaxe" "prune" "prune-packed" "pull" "push" "range-diff"
    "read-tree" "rebase" "receive-pack" "reflog" "refs" "remote"
    "remote-ext" "remote-fd" "repack" "replace" "replay" "rerere"
    "reset" "restore" "rev-list" "rev-parse" "revert" "rm" "send-pack"
    "shortlog" "show" "show-branch" "show-index" "show-ref"
    "sparse-checkout" "stage" "stash" "status" "stripspace"
    "submodule--helper" "switch" "symbolic-ref" "tag" "unpack-file"
    "unpack-objects" "update-index" "update-ref" "update-server-info"
    "upload-archive" "upload-archive--writer" "upload-pack" "var"
    "verify-commit" "verify-pack" "verify-tag" "version" "whatchanged"
    "worktree" "write-tree")
  "Git 2.47.3 builtin command names excluded from the external `others' group.")

(defun ngit-command-list--distance (left right)
  "Return the Levenshtein distance between LEFT and RIGHT."
  (let* ((n (length left)) (m (length right))
         (row (make-vector (1+ m) 0)) (previous nil))
    (dotimes (j (1+ m)) (aset row j j))
    (dotimes (i n)
      (setq previous (copy-sequence row))
      (aset row 0 (1+ i))
      (dotimes (j m)
        (aset row (1+ j)
              (min (1+ (aref previous (1+ j)))
                   (1+ (aref row j))
                   (+ (aref previous j)
                      (if (= (aref left i) (aref right j)) 0 1))))))
    (aref row m)))

(defun ngit-command-list--common-subsequence-length (left right)
  "Return the longest common subsequence length of LEFT and RIGHT."
  (let ((row (make-vector (1+ (length right)) 0)))
    (dotimes (i (length left))
      (let ((previous 0))
        (dotimes (j (length right))
          (let ((old (aref row (1+ j))))
            (aset row (1+ j)
                  (if (= (aref left i) (aref right j))
                      (1+ previous)
                    (max (aref row j) old)))
            (setq previous old)))))
    (aref row (length right))))

(defun ngit-command-list--common-prefix-length (left right)
  "Return the number of initial characters shared by LEFT and RIGHT."
  (let ((i 0) (limit (min (length left) (length right))))
    (while (and (< i limit) (= (aref left i) (aref right i)))
      (setq i (1+ i)))
    i))

(defun ngit-command-list--aliases ()
  "Names of the configured aliases."
  (let ((repo (condition-case nil (ngit-discover) (error nil))) (names nil))
    (dolist (entry (ngit--config-load repo t) names)
      (when (string-prefix-p "alias." (car entry))
        (push (substring (car entry) 6) names)))))

(defun ngit-command-list--similar (name)
  "Return Git-like close builtin command suggestions for NAME."
  (let ((best nil) (distance nil))
    (dolist (command (sort (delete-dups
                            (append (ngit-command-list--aliases) ngit-cli--git-2473-builtins nil))
                           (function string<)))
      (let ((d (ngit-command-list--distance name command)))
        (when (or (null distance) (< d distance))
          (setq best (list command) distance d))
        (when (and (= d distance) (not (member command best)))
          (setq best (append best (list command))))))
    (setq best (sort best (function string<)))
    (when (= (length name) 2)
      (let ((maximum 0) (filtered nil))
        (dolist (command best)
          (setq maximum (max maximum
                             (ngit-command-list--common-subsequence-length name command))))
        (dolist (command best)
          (when (= maximum
                   (ngit-command-list--common-subsequence-length name command))
            (push command filtered)))
        (setq best
              (sort (nreverse filtered)
                    (lambda (left right)
                      (let ((left-prefix
                             (ngit-command-list--common-prefix-length name left))
                            (right-prefix
                             (ngit-command-list--common-prefix-length name right)))
                        (if (= left-prefix right-prefix)
                            (string< left right)
                          (> left-prefix right-prefix))))))))
    (when (> (length name) 2) (setq best (list (car best))))
    (while (> (length best) 5) (setq best (butlast best)))
    (and (<= distance (max 2 (/ (length name) 2))) best)))

(defconst ngit-cli--git-2473-command-categories
  '(("ancillaryinterrogators" . ("annotate" "blame" "bugreport" "count-objects" "diagnose" "difftool" "fsck" "help" "instaweb" "merge-tree" "rerere" "show-branch" "verify-commit" "verify-tag" "version" "whatchanged" "gitweb"))
    ("ancillarymanipulators" . ("config" "fast-export" "fast-import" "filter-branch" "mergetool" "pack-refs" "prune" "reflog" "refs" "remote" "repack" "replace"))
    ("developerinterfaces" . ("format-bundle" "format-chunk" "format-commit-graph" "format-index" "format-pack" "format-signature" "protocol-capabilities" "protocol-common" "protocol-http" "protocol-pack" "protocol-v2"))
    ("foreignscminterface" . ("archimport" "cvsexportcommit" "cvsimport" "cvsserver" "imap-send" "p4" "quiltimport" "request-pull" "send-email" "svn"))
    ("guide" . ("core-tutorial" "credentials" "cvs-migration" "diffcore" "everyday" "faq" "glossary" "namespaces" "remote-helpers" "submodules" "tutorial" "tutorial-2" "workflows"))
    ("mainporcelain" . ("add" "am" "archive" "bisect" "branch" "bundle" "checkout" "cherry-pick" "citool" "clean" "clone" "commit" "describe" "diff" "fetch" "format-patch" "gc" "grep" "gui" "init" "log" "maintenance" "merge" "mv" "notes" "pull" "push" "range-diff" "rebase" "reset" "restore" "revert" "rm" "shortlog" "show" "sparse-checkout" "stash" "status" "submodule" "switch" "tag" "worktree" "gitk" "scalar"))
    ("plumbinginterrogators" . ("cat-file" "cherry" "diff-files" "diff-index" "diff-tree" "for-each-ref" "for-each-repo" "get-tar-commit-id" "ls-files" "ls-remote" "ls-tree" "merge-base" "name-rev" "pack-redundant" "rev-list" "rev-parse" "show-index" "show-ref" "unpack-file" "var" "verify-pack"))
    ("plumbingmanipulators" . ("apply" "checkout-index" "commit-graph" "commit-tree" "hash-object" "index-pack" "merge-file" "merge-index" "mktag" "mktree" "multi-pack-index" "pack-objects" "prune-packed" "read-tree" "replay" "symbolic-ref" "unpack-objects" "update-index" "update-ref" "write-tree"))
    ("purehelpers" . ("check-attr" "check-ignore" "check-mailmap" "check-ref-format" "column" "credential" "credential-cache" "credential-store" "fmt-merge-msg" "hook" "interpret-trailers" "mailinfo" "mailsplit" "merge-one-file" "patch-id" "sh-i18n" "sh-setup" "stripspace"))
    ("synchelpers" . ("http-fetch" "http-push" "receive-pack" "shell" "upload-archive" "upload-pack"))
    ("synchingrepositories" . ("daemon" "fetch-pack" "http-backend" "send-pack" "update-server-info"))
    ("userinterfaces" . ("attributes" "cli" "hooks" "ignore" "mailmap" "modules" "repository-layout" "revisions"))
    ("info" . ("bisect" "diff" "grep" "log" "show" "status"))
    ("complete" . ("apply" "blame" "cherry" "config" "difftool" "fsck" "help" "instaweb" "mergetool" "prune" "reflog" "refs" "remote" "repack" "replace" "request-pull" "send-email" "show-branch" "stage" "whatchanged"))
    ("history" . ("branch" "commit" "merge" "rebase" "reset" "switch" "tag"))
    ("init" . ("clone" "init"))
    ("remote" . ("fetch" "pull" "push"))
    ("worktree" . ("add" "mv" "restore" "rm")))
  "Static Git 2.47.3 help.c command category memberships.")

(defconst ngit-cli--git-2473-main
  '("add" "am" "annotate" "apply" "archive" "bisect" "blame" "branch" "bugreport" "bundle" "cat-file" "check-attr" "check-ignore" "check-mailmap" "check-ref-format" "checkout" "checkout--worker" "checkout-index" "cherry" "cherry-pick" "clean" "clone" "column" "commit" "commit-graph" "commit-tree" "config" "count-objects" "credential" "credential-cache" "credential-cache--daemon" "credential-store" "daemon" "describe" "diagnose" "diff" "diff-files" "diff-index" "diff-tree" "difftool" "difftool--helper" "fast-export" "fast-import" "fetch" "fetch-pack" "filter-branch" "fmt-merge-msg" "for-each-ref" "for-each-repo" "format-patch" "fsck" "fsck-objects" "fsmonitor--daemon" "gc" "get-tar-commit-id" "grep" "hash-object" "help" "hook" "http-backend" "http-fetch" "http-push" "imap-send" "index-pack" "init" "init-db" "instaweb" "interpret-trailers" "log" "ls-files" "ls-remote" "ls-tree" "mailinfo" "mailsplit" "maintenance" "merge" "merge-base" "merge-file" "merge-index" "merge-octopus" "merge-one-file" "merge-ours" "merge-recursive" "merge-recursive-ours" "merge-recursive-theirs" "merge-resolve" "merge-subtree" "merge-tree" "mergetool" "mktag" "mktree" "multi-pack-index" "mv" "name-rev" "notes" "pack-objects" "pack-redundant" "pack-refs" "patch-id" "pickaxe" "prune" "prune-packed" "pull" "push" "quiltimport" "range-diff" "read-tree" "rebase" "receive-pack" "reflog" "refs" "remote" "remote-ext" "remote-fd" "remote-ftp" "remote-ftps" "remote-http" "remote-https" "repack" "replace" "replay" "request-pull" "rerere" "reset" "restore" "rev-list" "rev-parse" "revert" "rm" "send-pack" "sh-i18n--envsubst" "shell" "shortlog" "show" "show-branch" "show-index" "show-ref" "sparse-checkout" "stage" "stash" "status" "stripspace" "submodule" "submodule--helper" "subtree" "switch" "symbolic-ref" "tag" "unpack-file" "unpack-objects" "update-index" "update-ref" "update-server-info" "upload-archive" "upload-archive--writer" "upload-pack" "var" "verify-commit" "verify-pack" "verify-tag" "version" "web--browse" "whatchanged" "worktree" "write-tree"))

(defconst ngit-cli--git-2473-parseopt
  '("add" "am" "annotate" "apply" "archive" "bisect" "blame" "branch"
    "bugreport" "bundle" "cat-file" "check-attr" "check-ignore"
    "check-mailmap" "checkout" "checkout--worker" "checkout-index" "cherry"
    "cherry-pick" "clean" "clone" "column" "commit" "commit-graph"
    "commit-tree" "config" "count-objects" "credential-cache"
    "credential-cache--daemon" "credential-store" "describe" "diagnose"
    "difftool" "fast-export" "fetch" "fmt-merge-msg" "for-each-ref"
    "for-each-repo" "format-patch" "fsck" "fsck-objects" "fsmonitor--daemon"
    "gc" "grep" "hash-object" "help" "hook" "init" "init-db"
    "interpret-trailers" "log" "ls-files" "ls-remote" "ls-tree" "mailinfo"
    "maintenance" "merge" "merge-base" "merge-file" "merge-tree" "mktag"
    "mktree" "multi-pack-index" "mv" "name-rev" "notes" "pack-objects"
    "pack-refs" "pickaxe" "prune" "prune-packed" "pull" "push" "range-diff"
    "read-tree" "rebase" "receive-pack" "reflog" "refs" "remote" "repack"
    "replace" "replay" "rerere" "reset" "restore" "revert" "rm" "send-pack"
    "shortlog" "show" "show-branch" "show-index" "show-ref" "sparse-checkout"
    "stage" "stash" "status" "stripspace" "submodule--helper" "switch"
    "symbolic-ref" "tag" "update-index" "update-ref" "update-server-info"
    "upload-pack" "verify-commit" "verify-pack" "verify-tag" "version"
    "whatchanged" "worktree" "write-tree")
  "Git 2.47.3 parseopt names, in command-list order.")

(defun ngit-cli--list-cmds-others ()
  "Return external git-* executable names visible through PATH."
  (require 'ngit-command-list)
  (let ((directories (parse-colon-path (or (getenv "PATH") "")))
        (exec-path (or (and (boundp 'ngit--exec-path-option)
                            ngit--exec-path-option)
                       (getenv "GIT_EXEC_PATH")
                       (expand-file-name "../bin" ngit-native--dir))) names)
    (dolist (directory directories)
      (when (file-directory-p directory)
        (dolist (file (directory-files directory t "\\`git-.*\\'"))
          (let ((name (replace-regexp-in-string
                       "\\.exe\\'" "" (substring (file-name-nondirectory file) 4))))
            (when (and (file-executable-p file) (not (file-directory-p file))
                       (not (member name ngit-cli--git-2473-builtins))
                       (not (and (not (and (boundp 'ngit--exec-path-option) ngit--exec-path-option))
                                 (not (getenv "GIT_EXEC_PATH"))
                                 (member name '("cvsserver" "shell"))))
                       (not (and exec-path
                                 (let ((base (expand-file-name (concat "git-" name)
                                                               exec-path)))
                                   (or (and (file-regular-p base)
                                            (file-executable-p base))
                                       (and (file-regular-p (concat base ".exe"))
                                            (file-executable-p (concat base ".exe"))))))))
              (push name names))))))
    (sort (delete-dups names) #'string<)))

(defun ngit-cli--list-cmds-config (commands)
  "Apply completion.commands entries to accumulated command NAMES."
  (let* ((repo (condition-case nil (ngit-discover) (error nil)))
         (value (ngit-config-get repo "completion.commands")))
    (if (null value)
        commands
      (let ((commands (sort (delete-dups commands) #'string<)))
        (unless (equal value "")
          (dolist (name (split-string value " " nil))
            (if (string-prefix-p "-" name)
                (setq commands (delete (substring name 1) commands))
              (setq commands (append commands (list name))))))
        (sort (delete-dups commands) #'string<)))))

(defun ngit-cli--list-cmds-remove-helpers (commands)
  "Remove helper names containing `--' from COMMANDS using Git's swap-delete order."
  (let ((items (vconcat commands)) (index 0) (length (length commands)) result)
    (while (< index length)
      (if (string-match-p "--" (aref items index))
          (let ((last (1- length)))
            (aset items index (aref items last))
            (setq length last))
        (setq index (1+ index))))
    (while (> length 0)
      (push (aref items (1- length)) result)
      (setq length (1- length)))
    result))

(defun ngit-cli--list-cmds-validate (types)
  "Validate TYPES and reproduce Git's unknown command-list diagnostics."
  (unless (equal types '("parseopt"))
    (let ((remaining types) bad)
      (while (and remaining (not bad))
        (let* ((type (car remaining))
               (listing (and (stringp type) (string-prefix-p "list-" type)))
               (category (if listing (substring type 5) type))
               (known (if listing
                          (progn
                            (require 'ngit-command-list)
                            (assoc category ngit-cli--git-2473-command-categories))
                        (member category '("alias" "builtins" "config" "main"
                                           "nohelpers" "others"))))
               (supported (and known (not (equal type "")))))
          (unless (or supported
                      (and (equal type "") (null (cdr remaining))))
            (setq bad remaining))
          (setq remaining (cdr remaining))))
      (when bad
        (let ((type (car bad)))
          (if (and (stringp type) (string-prefix-p "list-" type))
              (ngit--die "fatal: unsupported command listing type '%s'"
                         (if (> (length type) 5) (substring type 5) type))
            (ngit--die "fatal: unsupported command listing type '%s'"
                       (mapconcat #'identity bad ","))))))))

(defun ngit-cli--list-cmds (spec)
  "Print command names for the ordered command-list selector SPEC.
Supported categories follow git.c handle_options and help.c list_commands.
`main' documents Git 2.47.3 command names."
  (let* ((raw-types (if (stringp spec)
                        (if (equal spec "") nil (split-string spec "," nil))
                      spec))
         (types (if (and (not (equal raw-types '("parseopt"))) raw-types
                         (equal (car (last raw-types)) ""))
                    (butlast raw-types) raw-types)))
    (ngit-cli--list-cmds-validate raw-types)
    (if (equal raw-types '("parseopt"))
        (progn
          (require 'ngit-command-list)
          (princ (concat (mapconcat #'identity ngit-cli--git-2473-parseopt " ") " "))
          0)
      (let ((commands nil))
    (dolist (type types)
      (let ((category (if (string-prefix-p "list-" type)
                          (substring type 5) type)))
        (pcase category
          ("main" (setq commands (append commands ngit-cli--git-2473-main)))
          ("builtins" (require 'ngit-command-list)
                      (setq commands (append commands ngit-cli--git-2473-builtins)))
          ("others" (setq commands (append commands
                                            (ngit-cli--list-cmds-others))))
          ("alias" (let ((repo (condition-case nil (ngit-discover) (error nil))))
                     (dolist (entry (ngit-config-entries repo))
                       (when (string-prefix-p "alias." (car entry))
                         (setq commands
                               (append commands (list (substring (car entry) 6))))))))
          ("config" (setq commands (ngit-cli--list-cmds-config commands)))
          ("nohelpers" (setq commands
                              (ngit-cli--list-cmds-remove-helpers commands)))
          (_ (require 'ngit-command-list)
             (let ((names (cdr (assoc category
                                      ngit-cli--git-2473-command-categories))))
               (if names
                   (setq commands (append commands names))
                 (ngit--die "fatal: unsupported command listing category '%s'"
                            category)))))))
    (dolist (name commands)
      (princ name)
      (princ "\n"))
    0))))
(provide 'ngit-command-list)

;;; ngit-command-list.el ends here
