;;; ngit-submodule-fetch.el --- fetch --recurse-submodules -*- lexical-binding: t; -*-

;;; Commentary:

;; Fetch the submodules after the superproject, as submodule.c of Git does.
;; Children run one after another in the order of Git's output.

;;; Code:

(require 'cl-lib)
(require 'ngit-submodule-common)
(require 'ngit-submodule-update)
(require 'ngit-changes)

(declare-function ngit-inspect--walk "ngit-describe" (repo args &optional require-revision))
(declare-function ngit-tr--local-refs "ngit-transport" (repo))
(declare-function ngit-parse-commit "ngit-store" (data))
(declare-function ngit-read-ref "ngit-rev" (repo name))
(declare-function ngit-abbrev "ngit-cli" (repo hex &optional len))
(declare-function ngit--flush "ngit-cli" ())
(declare-function ngit--c-hex "ngit-log" (commit))
(defvar ngit--commit-table)

(defun ngit-submodule-fetch--top (repo path)
  (concat (file-name-as-directory (ngit-repo-toplevel repo))
          (ngit-submodule-file-name path)))

(defun ngit-submodule-fetch--link-p (repo path)
  "Whether a component of PATH is a symbolic link."
  (let ((start 0) end found)
    (while (progn (setq end (string-search "/" path start))
                  (when (file-symlink-p (ngit-submodule-fetch--top repo (substring path 0 end)))
                    (setq found t))
                  (and end (not found)))
      (setq start (1+ end)))
    found))

(defun ngit-submodule-fetch--populated (repo path)
  "Return the git directory of the submodule checked out at PATH, or nil."
  (unless (ngit-submodule-fetch--link-p repo path)
    (let* ((directory (file-name-as-directory (ngit-submodule-fetch--top repo path)))
           (dot (concat directory ".git")))
      (when (file-exists-p dot)
        (let ((gitdir (if (file-directory-p dot) (file-name-as-directory dot)
                        (ngit--gitdir-from-file dot directory))))
          (and (ngit--git-directory-p gitdir) gitdir))))))

(defun ngit-submodule-fetch--gitdir (repo name path)
  "Return the git directory of the submodule NAME at PATH, or nil."
  ;; A link in PATH would lead elsewhere: refuse it as Git does.
  (ngit-submodule--check-path repo path)
  (or (ngit-submodule-fetch--populated repo path)
      (and (ngit-submodule-name-p name)
           (file-exists-p (expand-file-name
                           (concat "modules/" (ngit-submodule-file-name name) "/HEAD")
                           (ngit-repo-gitdir repo)))
           (file-name-as-directory (ngit-submodule--gitdir repo name)))))

(defun ngit-submodule-fetch--lost-worktree (gitdir)
  "Return the core.worktree of GITDIR when it names no directory, or nil.
Git cannot run there; ngit would run or fail with another message."
  (let ((file (concat gitdir "config")) value)
    (when (file-exists-p file)
      (let ((ngit--config-source file) (ngit--config-line 0)
            (ngit--config-locations nil) (ngit--config-source-kind 'file))
        (ngit--config-parse
         (decode-coding-string (ngit--read-file file) 'utf-8)
         (lambda (entry)
           (when (equal (car entry) "core.worktree") (setq value (cdr entry)))))))
    (and (stringp value)
         (not (file-directory-p (expand-file-name value gitdir)))
         value)))

(defun ngit-submodule-fetch--git (gitdir args)
  "Run ARGS in GITDIR.  Return (STATUS . OUTPUT)."
  ;; Only the objects matter here: the work tree may be gone.
  (ngit-submodule-spawn gitdir (ngit-submodule-self-command args)
                        'capture '("GIT_DIR=." "GIT_WORK_TREE=.")))

(defun ngit-submodule-fetch--has-p (gitdir oids &optional reachable)
  "Whether GITDIR has the commits OIDS, with REACHABLE from one of its refs."
  (and (seq-every-p (lambda (oid)
                      (= 0 (car (ngit-submodule-fetch--git
                                 gitdir (list "cat-file" "-e" oid)))))
                    oids)
       (or (not reachable)
           (let ((result (ngit-submodule-fetch--git
                          gitdir (append '("rev-list" "-n" "1") oids '("--not" "--all")))))
             (and (= (car result) 0) (equal (cdr result) ""))))))

(defun ngit-submodule-fetch--commit (repo hex)
  "Peel the tags of HEX; return the commit id or nil."
  (let (object)
    (while (and hex (ngit-object-exists-p repo (ngit-unhex hex))
                (eq (car (setq object (ngit-read-object repo (ngit-unhex hex)))) 'tag))
      (setq hex (and (string-match "\\`object \\([0-9a-f]+\\)\n" (cdr object))
                     (match-string 1 (cdr object)))))
    (and (eq (car object) 'commit) hex)))

(defun ngit-submodule-fetch--tree (repo commit)
  (ngit-unhex (ngit-header (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex commit))))
                           "tree")))

(defun ngit-submodule-fetch--links (repo commit)
  "Return (PATH . HEX) for the gitlinks that COMMIT changes from all its parents."
  (let* ((tree (ngit-submodule-fetch--tree repo commit))
         (parents (ngit-commit-parents repo commit))
         (result nil) (first t))
    (dolist (parent parents (nreverse result))
      (let (links)
        (dolist (change (ngit-diff-trees repo (ngit-submodule-fetch--tree repo parent) tree))
          (when (eql (aref change 4) ngit-mode-gitlink)
            (push (cons (aref change 0) (ngit-hex (aref change 5))) links)))
        ;; A merge counts only what differs from every parent.
        (setq result (if first links
                       (seq-filter (lambda (link) (assoc (car link) links)) result))
              first nil)))))

(defun ngit-submodule-fetch-collect (repo new befores)
  "Return the submodules changed by the commits NEW and not in BEFORES.
An element is a vector [NAME PATH SUPER-COMMIT OIDS]."
  (let (changed modules-cache
        ;; A walk marks its commits; each call needs unmarked ones.
        (ngit--commit-table (make-hash-table :test 'equal)))
    (when new
      (require 'ngit-describe)
      (dolist (walked (ngit-inspect--walk
                       repo (append new (and befores (cons "--not" befores)))))
        (let* ((commit (ngit--c-hex walked))
               (links (ngit-submodule-fetch--links repo commit)))
          (when links
            (unless (assoc commit modules-cache)
              (push (cons commit (ngit-submodule-tree-modules repo (ngit-unhex commit)))
                    modules-cache))
            (dolist (link links)
              (let* ((path (car link))
                     (module (ngit-submodule-by-path (cdr (assoc commit modules-cache)) path))
                     (name (cond (module (plist-get module :name))
                                 ((ngit-submodule-fetch--populated repo path) path)))
                     (item (and name (seq-find (lambda (c) (equal (aref c 0) name)) changed))))
                (cond (item (unless (member (cdr link) (aref item 3))
                              (aset item 3 (append (aref item 3) (list (cdr link))))))
                      (name (push (vector name path commit (list (cdr link))) changed)))))))))
    changed))

(defun ngit-submodule-fetch--changed (repo tips)
  "Return the submodules that the new commits of TIPS change, sorted by name.
TIPS holds (OID) or (OID REF . OLD)."
  (let ((old (make-hash-table :test 'equal)) new befores changed)
    (dolist (tip tips)
      (let ((commit (ngit-submodule-fetch--commit repo (car tip))))
        (when commit (push commit new)))
      (when (cdr tip) (puthash (cadr tip) (or (cddr tip) 'none) old)))
    (dolist (local (ngit-tr--local-refs repo))
      (let* ((previous (gethash (car local) old))
             (hex (cond ((eq previous 'none) nil) (previous) (t (cadr local))))
             (commit (and hex (not (string-prefix-p
                                    "ref: " (or (ngit-read-ref repo (car local)) "")))
                          (ngit-submodule-fetch--commit repo hex))))
        (when commit (push commit befores))))
    (maphash (lambda (_ hex)
               (unless (eq hex 'none)
                 (let ((commit (ngit-submodule-fetch--commit repo hex)))
                   (when commit (push commit befores)))))
             old)
    (setq changed (ngit-submodule-fetch-collect repo (nreverse new) befores))
    ;; Nothing to do when the submodule already has all of them.
    (let ((modules (and changed (ngit-submodule-modules repo))))
      (sort (seq-remove (lambda (item) (ngit-submodule-fetch--complete-p repo modules item))
                        changed)
            (lambda (a b) (string< (aref a 0) (aref b 0)))))))

(defun ngit-submodule-fetch--complete-p (repo modules item)
  "Whether Git finds all commits of the changed submodule ITEM."
  (let* ((path (or (plist-get (ngit-submodule-by-name modules (aref item 0)) :path)
                   (aref item 1)))
         (gitdir (ngit-submodule-fetch--gitdir repo (aref item 0) path)))
    (and gitdir
         (ngit-submodule-fetch--has-p gitdir (aref item 3))
         (if (ngit-submodule-fetch--populated repo path)
             (ngit-submodule-fetch--has-p gitdir (aref item 3) t)
           ;; Git asks in the work tree; without one it cannot tell.
           (when (file-directory-p (ngit-submodule-fetch--top repo path))
             (ngit--flush)
             (ngit-native-write-stderr "fatal: not a git repository: '.git'\n"))
           nil))))

(defun ngit-submodule-fetch--mode (repo name module options)
  "Return how to fetch submodule NAME: `yes', `on-demand' or `no'."
  (or (plist-get options :mode)
      (let ((value (ngit-submodule-config repo name "fetchrecursesubmodules")))
        (and value (ngit-submodule-fetch-recurse-value
                    value (concat "submodule." name ".fetchrecursesubmodules"))))
      (plist-get module :fetch-recurse)
      (plist-get options :default)
      'on-demand))

(defun ngit-submodule-fetch--child (gitdir path options mode tail &optional removed log)
  "Fetch in GITDIR. Return the exit status or, with LOG, a running connection.
REMOVED marks a submodule found only in history."
  (let ((lost (and (not removed) (ngit-submodule-fetch--lost-worktree gitdir))))
    (if lost
        (let ((message (concat "fatal: cannot chdir to '" (encode-coding-string lost 'utf-8)
                               "': No such file or directory\n")))
          (if log (ngit-write-file log message)
            (ngit--flush)
            (ngit-native-write-stderr message))
          128)
      (let ((argv (ngit-submodule-self-command
                   (append (list "fetch") (plist-get options :args)
                           (list "--recurse-submodules-default" (if (eq mode 'yes) "yes" "on-demand")
                                 "--submodule-prefix"
                                 (decode-coding-string
                                  (concat (plist-get options :prefix) path "/") 'utf-8))
                           tail)))
            (env (cons "GIT_DIR=." (and removed '("GIT_WORK_TREE=.")))))
        (if log
            (ngit-transport--spawn-log argv (append env (ngit--other-repo-environment t)) gitdir log)
          (ngit-submodule-spawn gitdir argv nil env))))))

(defun ngit-submodule-fetch--parallel (tasks jobs options finish)
  "Fetch TASKS with at most JOBS children and call FINISH in task order."
  (let ((directory (make-temp-file "ngit-submodule-fetch-" t))
        (serial 0) active ordered)
    (unwind-protect
        (while (or tasks ordered)
          (while (and tasks (< (length active) jobs))
            (let* ((task (pop tasks))
                   (log (expand-file-name (number-to-string serial) directory))
                   (conn (ngit-submodule-fetch--child
                          (aref task 2) (aref task 1) options (aref task 3)
                          nil (aref task 6) log))
                   (entry (vector task log (and (vectorp conn) conn)
                                  (and (integerp conn) conn))))
              (setq serial (1+ serial))
              (when (vectorp conn) (push entry active))
              (setq ordered (nconc ordered (list entry)))))
          (dolist (entry active)
            (let* ((conn (aref entry 2)) (raw (ngit-transport--wait conn 1)))
              (when raw
                (aset entry 3 (ngit-transport--status raw))
                (setq active (delq entry active)))))
          (while (and ordered (aref (car ordered) 3))
            (let ((entry (pop ordered)))
              (funcall finish (aref entry 0) (aref entry 3)
                       (and (file-exists-p (aref entry 1)) (ngit--read-file (aref entry 1))))))
          (when (and active (or (null tasks) (>= (length active) jobs)))
            (ngit-native-check-interrupt nil nil 10)))
      (dolist (entry active)
        (ngit-transport-abort (aref entry 2)))
      (ngit-delete-directory directory t))))

(defun ngit-submodule-fetch (repo tips options)
  "Fetch the submodules of REPO after a fetch that brought TIPS.
OPTIONS is a plist of :mode, :default, :jobs, :prefix, :quiet and :args.
Return the exit status of the command."
  (let* ((entries (aref (ngit-read-index repo) 0))
         (gitlinks (seq-filter (lambda (e) (= (aref e 2) ngit-mode-gitlink))
                               (append entries nil))))
    (if (not (or gitlinks
                 (file-directory-p (expand-file-name "modules" (ngit-repo-gitdir repo)))))
        0
      (catch 'ngit-submodule-exit
        (ngit-submodule-fetch--run repo tips options entries gitlinks)))))

(defun ngit-submodule-fetch--run (repo tips options entries gitlinks)
  (let ((changed (and tips (ngit-submodule-fetch--changed repo tips)))
        (modules (ngit-submodule-modules repo entries))
        (prefix (plist-get options :prefix))
        (jobs (or (plist-get options :jobs) 1))
        (seen nil) (errors nil) (retries nil) (status 0) queued)
    (when (< jobs 0) (ngit--die "fatal: submodule.fetchJobs cannot be negative"))
    (setq jobs (cond ((ngit-windows-p) 1)
                     ((zerop jobs) (max 1 (num-processors)))
                     (t jobs)))
    (cl-labels
        ((announce (path suffix)
           (unless (plist-get options :quiet)
             (ngit--flush)
             (ngit-native-write-stderr
              (concat "Fetching submodule " prefix path suffix "\n"))))
         (failed (name)
           (setq status 1)
           (setq errors (append errors (list name))))
         (finish-fetch (task result output)
           (when output (ngit-native-write-stderr output))
           (unless (= 0 result) (failed (aref task 0)))
           (let ((item (aref task 4)) (gitdir (aref task 2)))
             (when (and item (not (ngit-submodule-fetch--has-p gitdir (aref item 3))))
               (push (list (aref task 0) (aref task 1) gitdir (aref item 3) (aref task 6)) retries))))
         (schedule-fetch (name path gitdir mode item suffix &optional removed)
           (push name seen)
           (let ((task (vector name path gitdir mode item suffix removed)))
             (if (> jobs 1)
                 (push task queued)
               (announce path suffix)
               (finish-fetch task (ngit-submodule-fetch--child gitdir path options mode nil removed) nil)))))
      (dolist (entry gitlinks)
        (let* ((path (aref entry 0))
               (module (ngit-submodule-by-path modules path))
               (name (cond (module (plist-get module :name))
                           ((ngit-submodule-fetch--populated repo path) path))))
          (when (and name (not (member name seen)))
            (let ((mode (ngit-submodule-fetch--mode repo name module options))
                  (item (seq-find (lambda (c) (equal (aref c 0) name)) changed)))
              (when (or (eq mode 'yes) (and (eq mode 'on-demand) item))
                (let ((gitdir (ngit-submodule-fetch--gitdir repo name path))
                      (directory (ngit-submodule-fetch--top repo path)))
                  (cond
                   (gitdir (schedule-fetch name path gitdir mode item ""))
                   ((not (and (file-directory-p directory)
                              (not (file-symlink-p directory))
                              (null (directory-files directory nil
                                                     directory-files-no-dot-files-regexp))))
                    (setq status 1)
                    (ngit-native-write-stderr
                     (concat "Could not access submodule '" path "'\n"))))))))))
      (dolist (item changed)
        (let ((name (aref item 0)) (path (aref item 1)) (commit (aref item 2)))
          (unless (member name seen)
            (let ((module (ngit-submodule-by-path
                           (ngit-submodule-tree-modules repo (ngit-unhex commit)) path)))
              (when (ngit-submodule-active-p repo module path)
                (let ((mode (ngit-submodule-fetch--mode repo name module options)))
                  (unless (eq mode 'no)
                    (let ((gitdir (ngit-submodule-fetch--gitdir repo name path))
                          (short (ngit-abbrev repo commit)))
                      (if gitdir
                          (schedule-fetch name path gitdir mode item (concat " at commit " short) t)
                        (setq status 1)
                        (ngit-native-write-stderr
                         (concat "Could not access submodule '" path "' at commit "
                                 short "\n")))))))))))
      (when queued
        (ngit--flush)
        (ngit-submodule-fetch--parallel
         (nreverse queued) jobs options
         (lambda (task result output)
           (announce (aref task 1) (aref task 5))
           (finish-fetch task result output))))
      ;; Ask by name for the commits that the branches did not bring.
      (pcase-dolist (`(,name ,path ,gitdir ,oids ,removed) retries)
        (let ((remote (let* ((head (ngit--read-file (concat gitdir "HEAD")))
                             (branch (and (string-match "\\`ref: refs/heads/\\([^\n]+\\)" head)
                                          (match-string 1 head)))
                             (inner (ngit-submodule-fetch--git
                                     gitdir (list "config" (concat "branch." (or branch "") ".remote")))))
                        (if (and branch (= (car inner) 0))
                            (decode-coding-string (string-trim-right (cdr inner) "\n") 'utf-8)
                          "origin"))))
          (unless (= 0 (ngit-submodule-fetch--child gitdir path options 'on-demand
                                                    (cons remote oids) removed))
            (failed name)))))
    (when errors
      (ngit-native-write-stderr
       (concat "Errors during submodule fetch:\n"
               (mapconcat (lambda (name) (concat "\t" name "\n")) errors ""))))
    status))

(provide 'ngit-submodule-fetch)
;;; ngit-submodule-fetch.el ends here
