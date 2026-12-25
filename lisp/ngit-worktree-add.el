;;; ngit-worktree-add.el --- create linked worktrees -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-worktree-cmd)

(declare-function ngit-remote--names "ngit-remote" (repo))

(defun ngit-worktree-add--initial-head-log (repo hex ident)
  (let ((file (expand-file-name "logs/HEAD" (ngit-repo-gitdir repo))))
    (ngit-repo-make-directory repo (file-name-directory file))
    (ngit-write-file file (concat (make-string 40 ?0) " " hex " " ident "\n"))
    (ngit-repo-adjust-shared-permissions repo file)))

(defun ngit-worktree-add--write-initial-head (hook-repo view value)
  "Write VIEW's initial HEAD while hooks run in HOOK-REPO's context."
  (let* ((file (ngit--ref-file view "HEAD"))
         (new (if (string-prefix-p "ref: " value)
                  (concat "ref:" (substring value 5)) value))
         (lock (progn (ngit-repo-make-directory hook-repo (file-name-directory file))
                      (ngit-repo-lock hook-repo file)))
         input)
    (unwind-protect
        (progn
          (setq input (ngit-ref-prepare
                       hook-repo (list (list nil new "HEAD")) nil (list lock)))
          (ngit-commit-lock lock (concat value "\n"))
          (setq lock nil)
          (aset view 4 nil)
          (ngit-ref-finish hook-repo input))
      (when lock (ngit-unlock lock)))))

(defun ngit-worktree-add--start-commit (repo name)
  (let ((oid (ngit-rev-try repo name)))
    (and oid (ngit-rev-lookup-commit repo oid))))

(defun ngit-worktree-add--tracking-start (repo name)
  "Find the tracking ref for NAME, honoring checkout.defaultRemote."
  (let ((source (concat "refs/heads/" name))
        (default (ngit-config-get repo "checkout.defaultremote"))
        hits preferred)
    (dolist (entry (ngit-config-entries repo))
      (let ((key (car entry)))
        (when (and (string-prefix-p "remote." key)
                   (string-suffix-p ".fetch" key))
          (let* ((remote (substring key 7 -6))
                 (ref (ngit-rev--apply-refspecs (list (cdr entry)) source)))
            (when (and ref (ngit-resolve-ref repo ref) (not (assoc remote hits)))
              (push (cons remote ref) hits)
              (when (equal remote default) (setq preferred ref)))))))
    (or preferred (and (null (cdr hits)) (cdar hits)))))

(defun ngit-worktree-add--id (path)
  (let* ((base (file-name-nondirectory (directory-file-name path)))
         (name (replace-regexp-in-string "[][[:cntrl:] ~^:?*\\\\]" "-" base)))
    (setq name (replace-regexp-in-string "\\.\\.+" "." name)
          name (replace-regexp-in-string "@{" "-{" name t t))
    (when (string-prefix-p "." name) (setq name (concat "-" (substring name 1))))
    (while (string-suffix-p ".lock" name) (setq name (substring name 0 -5)))
    (if (equal name "@") "-" name)))

(defun ngit-worktree-add--reserve (repo path)
  (let* ((root (ngit-worktree-cmd--admin-root repo))
         (base (ngit-worktree-add--id path)) (id base) (counter 0) admin)
    (ngit-repo-make-directory repo root)
    (while (not admin)
      (let ((candidate (expand-file-name id root)))
        (condition-case nil
            (progn
              (ngit-make-directory candidate)
              (when (ngit-repo-shared-mode repo)
                (set-file-modes candidate (logand (file-modes candidate) #o2700)))
              (setq admin candidate))
          (file-already-exists
           (setq counter (1+ counter) id (concat base (number-to-string counter)))))))
    (file-name-as-directory admin)))

(defun ngit-worktree-add--branch (repo start)
  (let* ((interpreted (ngit-rev-interpret-branch repo start))
         (name (or (car interpreted) start))
         (ref (concat "refs/heads/" name)))
    (and (ngit--valid-branch-name-p name) (ngit-resolve-ref repo ref) name)))

(defun ngit-worktree-add--checked-out (repo branch)
  (let ((used (ngit--branch-checked-out repo (concat "refs/heads/" branch))))
    (when used (ngit--die "fatal: '%s' is already used by worktree at '%s'" branch used))))

(defun ngit-worktree-add--local-refs (repo quiet)
  (or (ngit-resolve-ref repo "HEAD")
      (when (ngit-list-refs repo "refs/heads/")
        (unless quiet
          (let ((file (expand-file-name "HEAD" (ngit-repo-gitdir repo))))
            (ngit-native-write-stderr
             (format "warning: HEAD points to an invalid (or orphaned) reference.\nHEAD path: '%s'\nHEAD contents: '%s'\n"
                     file (string-trim (ngit--read-file file))))))
        t)))

(defun ngit-worktree-add--validate-orphan (repo branch)
  (ngit--check-branch-name branch)
  (when (ngit-resolve-ref repo (concat "refs/heads/" branch))
    (ngit--die "fatal: a branch named '%s' already exists" branch)))

;; git opens the path, so it empties the target of a symbolic link; it then
;; cannot remove the link itself.
(defun ngit-worktree-add--remove-tree (path)
  (if (not (file-symlink-p (directory-file-name path)))
      (ngit-worktree-cmd--delete-directory path)
    (dolist (entry (directory-files (file-name-as-directory path) t nil t))
      (unless (member (file-name-nondirectory entry) '("." ".."))
        (if (and (file-directory-p entry) (not (file-symlink-p entry)))
            (ngit-worktree-cmd--delete-directory entry)
          (ngit-delete-file entry))))))

(defun ngit-worktree-add--copy-sparse (repo admin)
  "Give the new worktree at ADMIN the sparse checkout settings of REPO's."
  (dolist (name (list (and (ngit-config-bool repo "extensions.worktreeConfig" nil)
                           "config.worktree")
                      (and (ngit-config-bool repo "core.sparseCheckout" nil)
                           "info/sparse-checkout")))
    (let ((source (and name (expand-file-name name (ngit-repo-gitdir repo))))
          (target (and name (expand-file-name name admin))))
      (when (and source (file-exists-p source))
        (unless (file-directory-p (file-name-directory target))
          (ngit-repo-make-directory repo (file-name-directory target)))
        (ngit-write-file target (ngit--read-file source))
        (ngit--config-invalidate)))))

(defun ngit-worktree-add--create (repo path raw-head hex checkout quiet reason)
  (let* ((admin (ngit-worktree-add--reserve repo path))
         (gitfile (expand-file-name ".git" path))
         (locked (expand-file-name "locked" admin))
         (created-path nil) (created-file nil) (ready nil))
    (unwind-protect
        (progn
          (ngit-write-file locked
                           (cond ((or (equal reason "") (and reason (string-suffix-p "\n" reason))) reason)
                                 (t (concat (or reason "initializing") "\n"))))
          (unless (file-directory-p path)
            (ngit-repo-make-directory repo path)
            (setq created-path t))
          (unless (ngit-worktree-cmd--directory-empty-p path)
            (ngit--die "fatal: '%s' already exists" path))
          (ngit-write-file (expand-file-name "gitdir" admin)
                           (concat (ngit-worktree-cmd--realpath gitfile) "\n"))
          (ngit-write-file gitfile (concat "gitdir: " (ngit-worktree-cmd--realpath admin) "\n") t)
          (setq created-file t)
          (ngit-write-file (expand-file-name "commondir" admin) "../..\n")
          (ngit-repo-make-directory repo (expand-file-name "refs" admin))
          (ngit-worktree-add--copy-sparse repo admin)
          (let ((view (ngit--make-repo admin (file-name-as-directory path))))
            (ngit-worktree-add--write-initial-head repo view raw-head)
            (let ((ident (and hex (ngit-ident repo "COMMITTER"))))
              (when hex (ngit-worktree-add--initial-head-log view hex ident))
              (when checkout
                (ngit-worktree-cmd--with-child view
                  (ngit-worktree-cmd--check-index view)
                  (let ((ngit-convert-filter-revision (and hex (cons "HEAD" hex))))
                    (ngit--reset-hard view (and hex (ngit--switch-tree repo hex)) "HEAD"))
                  (when hex
                    (let ((ngit-ref-hook-env '("GIT_WORK_TREE=.")))
                      (ngit-ref-write view "ORIG_HEAD" hex)
                      (ngit-update-head view hex hex ident "reset: moving to HEAD")
                      ;; reset_head clears AUTO_MERGE in sequencer and merge cleanup.
                      (ngit-ref-delete-state view "AUTO_MERGE")
                      (ngit-ref-delete-state view "AUTO_MERGE")))))
              (unless (or quiet (not checkout) (not hex))
                (let ((subject (ngit--subject-of repo hex)))
                  (ngit--emit "HEAD is now at " (ngit-abbrev repo hex)
                              (unless (equal subject "")
                                (concat " " (decode-coding-string subject 'utf-8))) "\n"))))
            (unless reason (ngit-delete-file locked))
            (setq ready t)
            (if (and checkout hex)
                (ngit-hook-run view "post-checkout" (list (make-string 40 ?0) hex "1")
                               nil '("GIT_DIR" "GIT_WORK_TREE"))
              0)))
      (unless ready
        ;; Like remove_junk: the tree was empty when our gitfile claimed it.
        (cond (created-file (ngit-worktree-add--remove-tree path))
              ((and created-path (ngit-worktree-cmd--directory-empty-p path))
               (ngit-delete-directory path)))
        (ngit-worktree-cmd--delete-directory admin)))))

(defun ngit-worktree-add (repo args)
  (when (equal args '("-h")) (ngit--option-help "worktree add"))
  (let ((force 0) (checkout t) (guess (ngit-config-bool repo "worktree.guessremote" nil))
        branch reset detach orphan locked reason quiet track operands)
    (while args
      (setq args (ngit--short-options args "worktree add" "dfq" "bB" nil))
      (let ((arg (pop args)))
        (cond
         ((equal arg "-b") (setq branch (or (pop args) (ngit--option-missing "worktree add" arg))))
         ((equal arg "-B") (setq reset (or (pop args) (ngit--option-missing "worktree add" arg))))
         ((member arg '("-d" "--detach")) (setq detach t))
         ((equal arg "--no-detach") (setq detach nil))
         ((member arg '("-f" "--force")) (setq force (1+ force)))
         ((equal arg "--no-force") (setq force 0))
         ((member arg '("-q" "--quiet" "--no-quiet")) (setq quiet (not (equal arg "--no-quiet"))))
         ((member arg '("--orphan" "--no-orphan")) (setq orphan (equal arg "--orphan")))
         ((member arg '("--checkout" "--no-checkout")) (setq checkout (equal arg "--checkout")))
         ((member arg '("--lock" "--no-lock")) (setq locked (equal arg "--lock")))
         ((member arg '("--guess-remote" "--no-guess-remote")) (setq guess (equal arg "--guess-remote")))
         ((equal arg "--reason") (setq reason (or (pop args) (ngit--option-missing "worktree add" arg))))
         ((string-prefix-p "--reason=" arg) (setq reason (substring arg 9)))
         ((equal arg "--no-reason") (setq reason nil))
         ((member arg '("--track" "--no-track")) (setq track arg))
         ((or (string-prefix-p "--track=" arg) (string-prefix-p "--no-track=" arg))
          (ngit--die-with 129 "error: option %c%s' takes no value" 96
                          (substring arg 2 (string-search "=" arg))))
         ((member arg '("--" "--end-of-options"))
          (setq operands (append (reverse args) operands) args nil))
         ((and (not (equal arg "-")) (string-prefix-p "-" arg))
          (ngit-worktree-cmd--unknown "worktree add" arg))
         (t (push arg operands)))))
    (when (> (+ (if detach 1 0) (if branch 1 0) (if reset 1 0)) 1)
      (ngit--die "fatal: options '-b', '-B', and '--detach' cannot be used together"))
    (when (and orphan (or detach track (not checkout)))
      (ngit--die "fatal: options '--orphan' and '%s' cannot be used together"
                 (cond (detach "--detach") (track "--track") (t "--no-checkout"))))
    (when (and orphan (= (length operands) 2))
      (ngit--die "fatal: option '--orphan' and commit-ish cannot be used together"))
    (when (and reason (not locked))
      (ngit--die "fatal: the option '--reason' requires '--lock'"))
    (unless (memq (length operands) '(1 2)) (ngit-worktree-cmd--usage "worktree add"))
    (setq operands (nreverse operands))
    (let* ((display (ngit-worktree-cmd--path-arg repo (car operands)))
           (path (directory-file-name (expand-file-name (car operands))))
           (basename (file-name-nondirectory path))
           (start (or (cadr operands) "HEAD"))
           (start (if (equal start "-") "@{-1}" start))
           (new (or reset branch)) (explicit-new new) hex local remote)
      (when (and reset (= force 0) (ngit-worktree-add--branch repo reset))
        (ngit-worktree-add--checked-out repo reset))
      (cond
       (orphan (setq new (or new basename)))
       ((not (or detach (cadr operands)))
        (unless new
          (if (ngit-worktree-add--branch repo basename) (setq start basename)
            (setq new basename)
            (when guess (setq remote (ngit-worktree-add--tracking-start repo basename)))
            (when remote (setq start remote))))
        (unless (or remote (ngit-worktree-add--local-refs repo quiet)
                    (and guess (not explicit-new) (ngit-list-refs repo "refs/remotes/")))
          (when (and guess (not explicit-new) (= force 0)
                     (progn (require 'ngit-remote) (ngit-remote--names repo)))
            (ngit--die "fatal: No local or remote refs exist despite at least one remote\npresent, stopping; use 'add -f' to override or fetch a remote first"))
          (unless quiet (ngit-native-write-stderr "No possible source branch, inferring '--orphan'\n"))
          (when (or track (not checkout))
            (ngit--die "fatal: options '--orphan' and '%s' cannot be used together"
                       (if track "--track" "--no-checkout")))
          (setq orphan t)))
       ((and (not detach) (not (ngit-worktree-add--start-commit repo start)))
        (when (setq remote (ngit-worktree-add--tracking-start repo start))
          (setq new start start remote))))
      (when (and (not orphan) (equal start "HEAD") (or detach (cadr operands)))
        (ngit-worktree-add--local-refs repo quiet))
      (unless orphan
        (setq hex (ngit-worktree-add--start-commit repo start)
              local (and (not detach) (ngit-worktree-add--branch repo start)))
        (unless hex
          (when (and (not quiet) (not (cadr operands))
                     (ngit-config-bool repo "advice.worktreeaddorphan" t))
            (ngit-native-write-stderr
             (concat "hint: If you meant to create a worktree containing a new unborn branch\n"
                     "hint: (branch with no commits) for this repository, you can do so\n"
                     "hint: using the --orphan flag:\nhint:\n"
                     (if explicit-new (format "hint:     git worktree add --orphan -b %s %s\n" new display)
                       (format "hint:     git worktree add --orphan %s\n" display))
                     "hint:\nhint: Disable this message with \"git config advice.worktreeAddOrphan false\"\n")))
          (ngit--die "fatal: invalid reference: %s" start)))
      (unless quiet
        (let ((old (and reset (ngit-worktree-add--start-commit repo new))))
          (ngit-native-write-stderr
           (cond (old (format "Preparing worktree (resetting branch '%s'; was at %s)\n" new (ngit-abbrev repo old)))
                 (new (format "Preparing worktree (new branch '%s')\n" new))
                 (local (format "Preparing worktree (checking out '%s')\n" start))
                 (t (format "Preparing worktree (detached HEAD %s)\n" (ngit-abbrev repo hex)))))))
      (cond
       ((and new (not orphan))
        (condition-case err
            (ngit-cmd-branch repo (append (and reset '("--force")) (and quiet '("--quiet"))
                                         (and track (list track)) (list new start)))
          (ngit-fatal (ngit--die-with 255 "%s" (cadr err)))))
       ((and track (not orphan))
        (ngit--die "fatal: --[no-]track can only be used if a new branch is created")))
      (ngit-worktree-cmd--candidate repo path display force "add")
      (when orphan (ngit-worktree-add--validate-orphan repo new))
      (setq local (or new local))
      (when (and local (not orphan) (= force 0))
        (ngit-worktree-add--checked-out repo local))
      (ngit-worktree-add--create repo path (if local (concat "ref: refs/heads/" local) hex)
                                 hex checkout quiet (and locked (or reason "added with --lock"))))))

(provide 'ngit-worktree-add)
;;; ngit-worktree-add.el ends here
