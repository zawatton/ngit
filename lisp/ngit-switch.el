;;; ngit-switch.el --- switch branches with a two-tree merge -*- lexical-binding: t; -*-

;;; Commentary:

;; Branch switching shared by `switch' and the branch form of `checkout'.
;; The index merge follows unpack-trees.c's twoway_merge rules.  It starts
;; with the current index and visits only paths changed between the old and
;; new trees, so equal subtrees in a large repository remain untouched.

;;; Code:

(declare-function ngit-autostash-finish-merge "ngit-autostash" (repo &optional save))
(require 'ngit-checkout)
(require 'ngit-reset)
(autoload 'ngit-worktree-leading-blocker "ngit-worktree-shape")

(defvar ngit-merge--restoring-local) ; ngit-index.el
(defun ngit--switch-hook-oid (hex)
  (or hex ngit-hash-null))
(require 'ngit-branch)
(require 'ngit-commit)

(defun ngit--switch-same-entry-p (entry mode bin)
  (and entry (= (aref entry 3) 0) (= (aref entry 2) mode)
       (equal (aref entry 1) bin)))

(defun ngit--switch-tree (repo commit)
  (and commit (ngit-unhex (ngit-peel repo commit 'tree))))

(defun ngit--switch-entry (path mode bin old)
  (ngit-make-entry
   path bin mode
   (concat (make-string 24 0) (ngit--be32-bytes mode) (make-string 12 0))
   (and old (memq 'skip-worktree (aref old 5)) '(skip-worktree))))

(defun ngit--switch-worktree-clean-p (repo index entry)
  "Non-nil when ENTRY is clean or absent in the work tree."
  (or (and (= (aref entry 2) ngit-mode-gitlink)
           ;; Git does not look into a submodule that it will not update.
           (progn (ngit-wt-setup (ngit-repo-toplevel repo))
                  (let ((st (ngit-wt-lstat (aref entry 0))))
                    (and st (= (ngit-wt-mode st) ngit-mode-tree))))) (ngit--checkout-stat-clean-p repo index entry)
      (ngit--checkout-content-clean-p repo index entry)
      (progn
        (ngit-wt-setup (ngit-repo-toplevel repo))
        (= (ngit-wt-lstat-result (aref entry 0)) -2))))

(defun ngit--switch-error-paths (command local untracked &optional removed dirs staged)
  (dolist (paths (list staged local))
    (when paths
      (ngit-native-write-stderr
       (concat "error: Your local changes to the following files would be overwritten by "
               (if (string= command "merge") "merge" "checkout") ":\n"
               (mapconcat (lambda (p) (concat "\t" p "\n"))
                          (sort (delete-dups paths) #'string<) "")
               (if (string= command "merge")
                   "Please commit your changes or stash them before you merge.\n"
                 "Please commit your changes or stash them before you switch branches.\n")))))
  (when dirs
    (ngit-native-write-stderr
     (concat "error: Updating the following directories would lose untracked files in them:\n"
             (mapconcat (lambda (p) (concat "\t" p "\n"))
                        (sort (delete-dups dirs) #'string<) "") "\n")))
  (when untracked
    (ngit-native-write-stderr
     (concat "error: The following untracked working tree files would be overwritten by "
             (if (string= command "merge") "merge" "checkout") ":\n"
             (mapconcat (lambda (p) (concat "\t" p "\n"))
                        (sort untracked #'string<) "")
             (if (string= command "merge")
                 "Please move or remove them before you merge.\n"
               "Please move or remove them before you switch branches.\n"))))
  (when removed
    (ngit-native-write-stderr
     (concat "error: The following untracked working tree files would be removed by "
             (if (string= command "merge") "merge" "checkout") ":\n"
             (mapconcat (lambda (p) (concat "\t" p "\n"))
                        (sort (delete-dups removed) #'string<) "")
             (if (string= command "merge")
                 "Please move or remove them before you merge.\n"
               "Please move or remove them before you switch branches.\n"))))
  (when (or local untracked removed dirs staged)
    (ignore command)
    (ngit--die-with 1 "Aborting")))

(defun ngit--switch-untracked-conflicts (untracked path)
  "Return untracked names that conflict with writing PATH."
  (let ((out nil) (dir (concat path "/")))
    (dolist (u untracked)
      (when (or (string= u path)
                (string-prefix-p (concat (string-remove-suffix "/" u) "/") path)
                (string-prefix-p dir u))
        (push u out)))
    out))

(defun ngit--switch-overlay (old dropped targets)
  "Overlay TARGETS on OLD after omitting exact names in DROPPED."
  (ngit-index-overlay old targets dropped))

(defun ngit--switch-tree-changes (repo old-tree new-tree initial)
  "Return two-tree changes, adding every target path for INITIAL checkout."
  (let ((changes (ngit-diff-trees repo old-tree new-tree)))
    (when initial
      (let ((seen (make-hash-table :test 'equal)))
        (dolist (change changes) (puthash (aref change 0) t seen))
        (dolist (change (ngit-diff-trees repo nil new-tree))
          (unless (gethash (aref change 0) seen) (push change changes)))
        (setq changes
              (sort changes
                    (lambda (left right)
                      (string< (aref left 0) (aref right 0)))))))
    (ngit--prefetch-changes repo changes 4)
    changes))

(defvar ngit--switch-allow-merge nil)
(defvar ngit--switch-keep-ignored nil
  "Non-nil under --no-overwrite-ignore: an ignored file is not overwritten.")

(autoload 'ngit--switch-merge-local "ngit-worktree-unpack")

(defun ngit--switch-twoway (repo old-tree new-tree command &optional known-untracked)
  "Merge OLD-TREE and NEW-TREE through the current index and work tree.
KNOWN-UNTRACKED, when supplied, wraps an already expanded list of paths."
  (let* ((index (ngit-read-index repo))
         (old (aref index 0))
         (initial (string= (aref index 1) ""))
         (changes (ngit--switch-tree-changes repo old-tree new-tree initial))
         (dropped (make-hash-table :test 'equal))
         (planned nil) (deletes nil) (writes nil)
         (local nil) (staged nil) (df-blockers nil) (need-untracked nil) (removed-check nil)
         (dirty-dirs nil) (removed-index-dirs nil)
         (root (ngit-ct-root index)) (i 0)
         (sparse (and (not ngit-merge--restoring-local)
                      (ngit-sparse-if-enabled repo)))
         (candidates (list nil)))
    (let ((unmerged nil))
      (while (< i (length old))
        (let ((entry (aref old i)))
          (when (and (/= (aref entry 3) 0) (not (equal (aref entry 0) (car unmerged))))
            (push (aref entry 0) unmerged)))
        (setq i (1+ i)))
      (when unmerged
        (when (member command '("checkout" "switch"))
          (dolist (path (nreverse unmerged)) (ngit--emit path ": needs merge\n")))
        (ngit--die-with 1 "error: you need to resolve your current index first")))
    ;; Decide every path before touching either the work tree or the index.
    (dolist (c changes)
      (let* ((path (aref c 0))
             (old-mode (aref c 2)) (old-bin (aref c 3))
             (new-mode (aref c 4)) (new-bin (aref c 5))
             (current (ngit-index-lookup old path))
             (same-old (and (/= old-mode 0)
                            (ngit--switch-same-entry-p current old-mode old-bin)))
             (same-new (and (/= new-mode 0)
                            (ngit--switch-same-entry-p current new-mode new-bin))))
        (cond
         ;; twoway_merge keeps an index entry that already equals the target.
         (same-new nil)
         ;; A staged deletion carries only when both trees agree.  CHANGES
         ;; means they do not, so it conflicts whenever the new tree has data.
         ((null current)
          (if (= new-mode 0)
              (progn (setq need-untracked t)
                     (let ((blocker (and (string-search "/" path)
                                         (progn (ngit-wt-setup (ngit-repo-toplevel repo))
                                                (ngit-worktree-leading-blocker path)))))
                       (push (or (car blocker) path) removed-check))
                     (when (ngit-index-dir-p old (concat path "/"))
                       (push path removed-index-dirs)))
            (if (and (/= old-mode 0) (not initial))
                (push path staged)
              (ngit-wt-setup (ngit-repo-toplevel repo))
              (unless (and (= (ngit-wt-lstat-result path) -2)
                           (ngit--checkout-leading-clear-p path))
                (setq need-untracked t))
              (push (list 'write
                          (ngit--switch-entry path new-mode new-bin nil)) planned))))
         ((and (= old-mode 0)
               (seq-some (lambda (parent) (string-prefix-p (concat parent "/") path))
                         removed-index-dirs)
               (ngit--switch-worktree-clean-p repo index current))
          (puthash path t dropped)
          (push (list 'write (ngit--switch-entry path new-mode new-bin current) current) planned))
         ;; An unchanged index entry may advance with the target tree.
         (same-old
          ;; A verified tracked leaf cannot hide untracked siblings.  Gitlinks
          ;; are directories and still require the untracked preflight.
          (when (= (aref current 2) ngit-mode-gitlink) (setq need-untracked t))
          (if (ngit--switch-worktree-clean-p repo index current)
              (if (= new-mode 0)
                  (progn
                    (puthash path t dropped)
                    (push (list 'delete current) planned))
                (progn
                  (puthash path t dropped)
                  (push (list 'write
                              (ngit--switch-entry path new-mode new-bin current)
                              current) planned)))
            (push path local)
            (when (= new-mode 0)
              (let ((st (and (ngit--checkout-leading-clear-p path) (ngit-wt-lstat path))))
                (when (and st (= (ngit-wt-mode st) ngit-mode-tree))
                  (setq need-untracked t)
                  (push path dirty-dirs))))))
         ;; All other index states are staged changes that would be lost.
         (t (push path staged)))))
    (dolist (path removed-index-dirs)
      (when (let ((target (ngit--literal-entry repo new-tree path)))
              (or (not target) (= (car target) ngit-mode-tree)))
        (let* ((prefix (concat path "/")) (j (ngit-index-find old prefix)))
          (while (and (< j (length old)) (string-prefix-p prefix (aref (aref old j) 0)))
            (let* ((entry (aref old j)) (child (aref entry 0))
                   (target (ngit--literal-entry repo new-tree child)))
              (when (and (not (gethash child dropped)) (not target))
                (if (ngit--switch-worktree-clean-p repo index entry)
                    (progn (puthash child t dropped) (push entry deletes))
                  (push child local))))
            (setq j (1+ j))))))
    ;; A file replacing a directory verifies the work-tree descendants
    ;; against the index, then removes the whole indexed directory.
    (dolist (one planned)
      (when (and (eq (car one) 'write) (not (nth 2 one)))
        (let* ((target (cadr one)) (path (aref target 0))
               (prefix (concat path "/")) (j (ngit-index-find old prefix)))
          (while (and (< j (length old))
                      (string-prefix-p prefix (aref (aref old j) 0)))
            (let* ((entry (aref old j)) (child (aref entry 0)))
              (unless (gethash child dropped)
                (setq staged (delete child staged))
                (if (ngit--switch-worktree-clean-p repo index entry)
                    (progn
                      (setq local (delete child local))
                      (puthash child t dropped)
                      (push entry deletes))
                  (push child local))))
            (setq j (1+ j)))
          (let ((start 0) (slash nil))
            (while (setq slash (ngit--byte-pos path ?/ start))
              (let* ((ancestor (substring path 0 slash))
                     (entry (ngit-index-lookup old ancestor)))
                (when (and entry (not (gethash ancestor dropped)))
                  (push ancestor df-blockers)))
              (setq start (1+ slash)))))))
    (let ((collisions nil) (dirs nil)
          (removed nil)
          (all-untracked (and need-untracked
                              (if (and known-untracked (not dirty-dirs)) (car known-untracked)
                                (let ((tracked (ngit--tracked-set old)))
                                  (dolist (path dirty-dirs) (remhash path tracked))
                                  (car (ngit-add-untracked repo '("") tracked)))))))
      (setq collisions (seq-remove (lambda (p) (or (member p staged) (member p local)))
                                   df-blockers))
      (dolist (one planned)
        (when (eq (car one) 'write)
          (setq collisions
                (append (ngit--gitlink-obstructions repo old (list (aref (cadr one) 0)))
                        collisions))))
      (dolist (one planned)
        (when (and all-untracked (eq (car one) 'write)
                   ;; Git does not look at paths that stay out of the checkout.
                   (or (not sparse) (ngit-sparse-in-p sparse (aref (cadr one) 0))))
          (let* ((path (aref (cadr one) 0)) (prefix (concat path "/")))
            (dolist (u all-untracked)
              (cond ((string-prefix-p prefix u) (push path dirs))
                    ((or (string= u path)
                         (string-prefix-p
                          (concat (string-remove-suffix "/" u) "/") path))
                     (push u collisions)))))))
      (when ngit--switch-keep-ignored
        (ngit-wt-setup (ngit-repo-toplevel repo))
        (dolist (one planned)
          (when (eq (car one) 'write)
            (let* ((path (aref (cadr one) 0))
                   (result (ngit-wt-lstat-result path)))
              (cond
               ((ngit-index-lookup old path))
               ;; An untracked file where a directory has to be.
               ((= result -20)
                (let ((start 0) slash)
                  (while (setq slash (ngit--byte-pos path ?/ start))
                    (let ((prefix (substring path 0 slash))
                          (st nil))
                      (setq start (1+ slash))
                      (when (and (setq st (ngit-wt-lstat prefix))
                                 (/= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
                        (setq start (length path))
                        (unless (or (ngit-index-lookup old prefix)
                                    (member prefix collisions))
                          (push prefix collisions)))))))
               ((= result -2))
               ((ngit--switch-tracked-directory-p repo old path))
               ((let ((st (ngit-wt-lstat path)))
                  (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)))
                (setq collisions (delete path collisions))
                (unless (member path dirs) (push path dirs)))
               ((not (member path collisions))
                (push path collisions)))))))
      (dolist (path removed-check)
        (cond ((or (member path all-untracked)
                   (and (ngit-index-lookup old path) (not (gethash path dropped))))
               (push path removed))
              ((and (not (member path removed-index-dirs))
                    (seq-some (lambda (p) (string-prefix-p (concat path "/") p)) all-untracked))
               (push path dirs))))
      (dolist (path dirty-dirs)
        (when (seq-some (lambda (p) (string-prefix-p (concat path "/") p)) all-untracked)
          (setq local (delete path local))
          (push path dirs)))
      (when dirs
        (setq dirs (seq-remove (lambda (path)
                                 (or (seq-some (lambda (parent)
                                                 (string-prefix-p (concat parent "/") path))
                                               dirs)
                                     (seq-some (lambda (child)
                                                 (string-prefix-p (concat path "/") child))
                                               local)))
                               dirs))
        (setq collisions
              (seq-remove (lambda (p)
                            (seq-some (lambda (dir)
                                        (or (equal p dir) (string-prefix-p (concat dir "/") p)))
                                      dirs))
                          collisions)))
      (setq collisions (seq-remove (lambda (p) (or (member p staged) (member p local)))
                                   collisions))
      (setq removed (seq-remove (lambda (path) (or (member path dirs) (member path local)
                                                   (member path staged)
                                                   (member path collisions))) removed))
      (when collisions
        (setq local (seq-remove (lambda (path)
                                  (seq-some (lambda (p) (string-prefix-p (concat p "/") path))
                                            collisions))
                                local)))
      (when (and ngit--switch-allow-merge (or local staged collisions removed dirs))
        (throw 'ngit-switch-merge-needed 'merge))
      (ngit--switch-error-paths command local collisions removed dirs staged))
    (ngit-win-validate-worktree-records old)
    (ngit-win-validate-worktree-records (mapcar #'cadr planned))
    (when (ngit-windows-p)
      (ngit-win-validate-worktree-records
       (ngit--switch-overlay old dropped
                             (mapcar #'cadr (seq-filter (lambda (operation)
                                                       (eq (car operation) 'write)) planned)))))
    (let ((lock (ngit-repo-lock repo (ngit-index-file repo)))
          (fresh nil)
          (moves (ngit--submodule-plan
                  repo old
                  (mapcar (lambda (one) (aref (cadr one) 0))
                          (seq-filter (lambda (one) (eq (car one) 'delete)) planned))
                  (mapcar #'cadr (seq-filter (lambda (one) (eq (car one) 'write)) planned))
                  nil nil (if (equal command "checkout") 'checkout
                            (if (equal command "switch") 'checkout 'reset))))
          (checked (make-hash-table :test 'eql))
          (ngit--checkout-attr-direction 'index-first)
          (ngit--checkout-attr-cache (make-hash-table :test 'equal)))
      (unwind-protect
          (progn
            ;; Attribute lookup for work-tree writes must see the target
            ;; index, including a newly checked out .gitattributes file.
            (let ((targets nil))
              (dolist (one planned)
                (when (eq (car one) 'write) (push (cadr one) targets)))
              (setq targets (nreverse targets))
              (aset index 0 (ngit--switch-overlay old dropped targets))
              (aset repo 7 nil))
            ;; Remove old paths before creating replacements so file/directory
            ;; transitions do not delete unrelated untracked siblings.
            (dolist (one planned)
              (when (eq (car one) 'delete)
                (let ((e (cadr one)))
                  (puthash (aref e 0) t dropped)
                  (push e deletes))))
            (ngit--submodule-remove moves)
            (dolist (e deletes)
              (when root (ngit-ct-invalidate root (aref e 0)))
              (ngit--unlink-entry repo e))
            (dolist (one planned)
              (when (eq (car one) 'write)
                (let ((e (cadr one)))
                  (puthash (aref e 0) t dropped)
                  (push (or (and sparse (ngit-sparse-withhold
                                         repo index sparse (nth 2 one) e))
                            (ngit-checkout-entry repo e t))
                        fresh)
                  (when root (ngit-ct-invalidate root (aref e 0))))))
            (ngit--submodule-update moves)
            (let ((entries (ngit--switch-overlay old dropped (nreverse fresh))))
              (aset index 0 entries)
              (when (and (null new-tree) (= (length entries) 0))
                (unless root (setq root (ngit-ct-new)))
                (aset root 0 0)
                (aset root 1 (ngit-unhex ngit-hash-empty-tree)))
              ;; unpack_trees refreshes carried entries too.  This updates
              ;; clean entries whose work-tree stat changed while retaining
              ;; the old stat data for genuinely dirty entries.
              (ngit--reset-refresh repo index entries checked t candidates)
              (ngit-commit-lock lock (ngit-index-bytes repo index entries root checked))
              (setq lock nil)
              (aset repo 6 nil)
              (when sparse (ngit-sparse-after repo))
              candidates))
        (when lock (ngit-unlock lock))))))

(autoload 'ngit--switch-protect-untracked "ngit-worktree-unpack")

(defun ngit--switch-show-local (repo tree quiet &optional candidates)
  (unless quiet
    (dolist (c (ngit--compose-tree-wt repo
                (ngit-diff-tree-index repo tree)
                (ngit-wt-changes
                 repo t t
                 (and candidates
                      (let ((entries (ngit-index-entries repo)))
                        (vconcat (delq nil
                                       (mapcar (lambda (path)
                                                 (ngit-index-lookup entries path))
                                               (sort (car candidates) #'string<)))))))
                t))
      (unless (and (bound-and-true-p ngit-sparse--kept-out)
                   (gethash (aref c 0) ngit-sparse--kept-out))
        (ngit--emit (string (aref c 1)) "\t" (ngit-quote-path (aref c 0)) "\n")))))

(defun ngit--switch-ahead-behind (repo ours theirs)
  "Return exact (AHEAD . BEHIND) counts without assuming date topology."
  (if (equal ours theirs)
      (cons 0 0)
    (let ((flags (make-hash-table :test 'equal)) (keys nil))
      (dolist (start (list (cons ours 1) (cons theirs 2)))
        (let ((stack (list start)))
          (while stack
            (let* ((item (pop stack)) (bin (car item)) (side (cdr item))
                   (old (gethash bin flags 0)))
              (when (= 0 (logand old side))
                (when (= old 0) (push bin keys))
                (puthash bin (logior old side) flags)
                (dolist (parent (ngit-commit-parents repo (ngit-hex bin)))
                  (push (cons (ngit-unhex parent) side) stack)))))))
      (let ((ahead 0) (behind 0))
        (dolist (bin keys)
          (pcase (gethash bin flags)
            (1 (setq ahead (1+ ahead)))
            (2 (setq behind (1+ behind)))))
        (cons ahead behind)))))

(defun ngit--switch-tracking-info (repo branch)
  "Return checkout's tracking paragraph for BRANCH."
  (let ((up (ngit--upstream repo branch)))
    (when up
      (let ((base (ngit-shorten-ref repo up))
            (theirs (ngit-resolve-ref repo up))
            (ours (ngit-resolve-ref repo (concat "refs/heads/" branch))))
        (if (null theirs)
            (concat "Your branch is based on '" base "', but the upstream is gone.\n"
                    "  (use \"git branch --unset-upstream\" to fixup)\n")
          (let* ((ab (ngit--switch-ahead-behind
                      repo (ngit-unhex ours) (ngit-unhex theirs)))
                 (ahead (car ab)) (behind (cdr ab)))
            (cond
             ((and (= ahead 0) (= behind 0))
              (concat "Your branch is up to date with '" base "'.\n"))
             ((= behind 0)
              (concat "Your branch is ahead of '" base "' by "
                      (number-to-string ahead)
                      (if (= ahead 1) " commit.\n" " commits.\n")
                      "  (use \"git push\" to publish your local commits)\n"))
             ((= ahead 0)
              (concat "Your branch is behind '" base "' by "
                      (number-to-string behind)
                      (if (= behind 1) " commit, and can be fast-forwarded.\n"
                        " commits, and can be fast-forwarded.\n")
                      "  (use \"git pull\" to update your local branch)\n"))
             (t
              (concat "Your branch and '" base "' have diverged,\n"
                      "and have " (number-to-string ahead) " and "
                      (number-to-string behind)
                      (if (= (+ ahead behind) 1)
                          " different commit each, respectively.\n"
                        " different commits each, respectively.\n")
                      "  (use \"git pull\" if you want to integrate the remote branch with yours)\n")))))))))

(defun ngit--switch-remote-candidate (repo name)
  "Return the unique remote ref ending in /NAME, honoring defaultRemote."
  (let ((hits nil) (preferred nil)
        (name-bytes (ngit-refname-bytes name))
        (default (ngit-config-get repo "checkout.defaultremote")))
    (when default (setq default (ngit-refname-bytes default)))
    (dolist (r (ngit-list-refs repo "refs/remotes/"))
      (let ((ref (ngit-refname-bytes (car r))))
        (when (not (nth 2 r))
          (let* ((short (substring ref 13))
                 (slash (string-search "/" short))
                 (branch (and slash (substring short (1+ slash)))))
            (when (and branch (string= branch name-bytes))
              (push ref hits)
              (when (and (stringp default)
                         (string-prefix-p (concat "refs/remotes/" default "/") ref))
                (setq preferred ref)))))))
    (cond (preferred (ngit-refname-text preferred))
          ((null (cdr hits)) (and hits (ngit-refname-text (car hits))))
          ((cdr hits)
           (ngit-native-write-stderr
            "hint: If you meant to check out a remote tracking branch on, e.g. 'origin',\nhint: you can do so by fully qualifying the name with the --track option:\nhint:\nhint:     git checkout --track origin/<name>\nhint:\nhint: If you'd like to always have checkouts of an ambiguous <name> prefer\nhint: one remote, e.g. the 'origin' remote, consider setting\nhint: checkout.defaultRemote=origin in your config.\n")
           (ngit--die "fatal: '%s' matched multiple (%d) remote tracking branches"
                      name (length hits)))
          (t nil))))

(defvar ngit--switch-has-paths #'ignore
  "Function telling whether checkout was given paths.
The errors of paths come first.  It may resolve a name and print what git
prints then, so call it only once the answer decides.")

(defun ngit--switch-parse (repo args checkout)
  "Parse switch-style ARGS.  CHECKOUT selects -b/-B spellings."
  (let ((quiet nil) (create nil) (force-create nil) (detach nil)
        (force nil) (discard nil) (orphan nil) (track 'default)
        (guess (ngit-config-bool repo "checkout.guess" t))
        (pos nil) (merge nil) (style nil) (create-log nil)
        (keep-ignored nil) (discard-changes nil) (any-worktree nil) (path-option nil) (stage nil))
    (while args
      (setq args (ngit--short-options args (if checkout "checkout" "switch")
                                      (if checkout "qfmdl" "qfmd")
                                      (if checkout "bB" "cC")
                                      nil))
      (let ((a (pop args)))
        (cond
         ((ngit--option-stop-p a) (setq pos (append pos args) args nil))
         ((string= a "-") (setq pos (append pos (list a))))
         ((member a '("-q" "--quiet")) (setq quiet t))
         ((string= a "--no-quiet") (setq quiet nil))
         ((string= a "--no-force") (setq force nil discard nil))
         ((string= a "--no-merge") (setq merge nil style nil))
         ((and checkout (member a '("--ignore-skip-worktree-bits"
                                    "--no-ignore-skip-worktree-bits")))
          nil)
         ((member a '("--progress" "--no-progress")) nil)
         ((string= a "--overwrite-ignore") (setq keep-ignored nil))
         ((string= a "--no-overwrite-ignore") (setq keep-ignored t))
         ((string= a "--ignore-other-worktrees") (setq any-worktree t))
         ((string= a "--no-ignore-other-worktrees") (setq any-worktree nil))
         ((and (not checkout) (string= a "--no-create")) (setq create nil))
         ((and (not checkout) (string= a "--no-force-create")) (setq force-create nil))
         ((and (not checkout) (string= a "--no-discard-changes"))
          (setq discard force discard-changes nil))
         ((and checkout (member a '("--overlay" "--no-overlay")))
          (setq path-option "--[no]-overlay"))
         ((and checkout (member a '("--ours" "--theirs" "-2" "-3")))
          (setq stage "--ours/--theirs"))
         ((and checkout (string= a "-l")) (setq create-log t))
         ((member a '("-f" "--force")) (setq force t discard t))
         ((member a '("-m" "--merge")) (setq merge t))
         ((string-prefix-p "--conflict=" a)
          (setq merge t style (substring a 11))
          (unless (member style '("merge" "diff3" "zdiff3"))
            (ngit--die-with 129 "error: unknown conflict style '%s'" style)))
         ((and (string= a "--conflict") (null args))
          (require 'ngit-cli-options)
          (ngit-cli-options--missing-option-value
           (if checkout "checkout" "switch") a))
         ((string= a "--track=inherit") (setq track 'inherit))
         ((string= a "--discard-changes") (setq discard t discard-changes t))
         ((member a '("-d" "--detach")) (setq detach t))
         ((string= a "--no-guess") (setq guess nil))
         ((string= a "--guess") (setq guess t))
         ((member a '("-t" "--track" "--track=direct")) (setq track 'explicit))
         ((string= a "--no-track") (setq track 'none))
         ((or (and checkout (string= a "-b"))
              (and (not checkout) (member a '("-c" "--create"))))
          (setq create (or (pop args)
                           (progn (require 'ngit-cli-options)
                                  (ngit-cli-options--missing-option-value
                                   (if checkout "checkout" "switch")
                                   a)))))
         ((or (and checkout (string= a "-B"))
              (and (not checkout) (member a '("-C" "--force-create"))))
          (setq force-create (or (pop args)
                                 (progn (require 'ngit-cli-options)
                                        (ngit-cli-options--missing-option-value
                                         (if checkout "checkout" "switch")
                                         a)))))
         ((string-prefix-p "--create=" a) (setq create (substring a 9)))
         ((string-prefix-p "--force-create=" a) (setq force-create (substring a 15)))
         ((and checkout (string-prefix-p "-b" a) (> (length a) 2))
          (setq create (substring a 2)))
         ((and checkout (string-prefix-p "-B" a) (> (length a) 2))
          (setq force-create (substring a 2)))
         ((and (not checkout) (string-prefix-p "-c" a) (> (length a) 2))
          (setq create (substring a 2)))
         ((and (not checkout) (string-prefix-p "-C" a) (> (length a) 2))
          (setq force-create (substring a 2)))
         ((string= a "--orphan")
          (setq orphan (or (pop args)
                            (progn (require 'ngit-cli-options)
                                   (ngit-cli-options--missing-option-value
                                    (if checkout "checkout" "switch") "--orphan")))))
         ((string-prefix-p "--orphan=" a) (setq orphan (substring a 9)))
         ((string-prefix-p "-" a)
          (require 'ngit-cli-options)
          (or (ngit-cli-options--option-error
               (if checkout "checkout" "switch") a "error: unknown option `%s'"
               (string-remove-prefix "--" (string-remove-prefix "-" a)))
              (ngit--die-with 129 "error: unknown option `%s'"
                              (string-remove-prefix "--" (string-remove-prefix "-" a)))))
         (t (setq pos (append pos (list a)))))))
    (when (> (+ (if create 1 0) (if force-create 1 0) (if orphan 1 0)) 1)
      (ngit--die "fatal: options %s cannot be used together"
                 (if checkout "'-b', '-B', and '--orphan'" "'-c', '-C', and '--orphan'")))
    (when (and orphan (not (eq track 'default)))
      (ngit--die "fatal: '--orphan' cannot be used with '-t'"))
    ;; Git validates the new branch name before the options which do not
    ;; go with creating it.
    (let ((name (or create orphan)))
      (when (and name
                 (or (and detach (null (cdr pos))) path-option stage
                     (and merge (or discard discard-changes)))
                 (not (funcall ngit--switch-has-paths))
                 (ngit-resolve-ref repo (concat "refs/heads/" name)))
        (ngit--die "fatal: a branch named '%s' already exists" name)))
    (when (and style (not (member style '("merge" "diff3" "zdiff3"))))
      (ngit--die "fatal: unknown style '%s' given for 'merge.conflictstyle'" style))
    ;; The options of path checkouts are refused before these.
    (unless (or stage path-option (not merge) (not (or discard discard-changes))
                (funcall ngit--switch-has-paths))
      (when (and merge discard-changes)
        (ngit--die "fatal: '--discard-changes' cannot be used with '--merge'"))
      (when (and merge discard) (ngit--die "fatal: '-f' cannot be used with '-m'")))
    (list :merge merge :style style :quiet quiet :create create :force-create force-create
          :detach detach :force force :discard discard :orphan orphan :track track
          :guess guess :pos pos :checkout checkout :create-log create-log
          :keep-ignored keep-ignored :any-worktree any-worktree
          :stage stage :path-option path-option)))

(defun ngit--switch-expected-branch-got (repo name)
  "Describe NAME for \"a branch is expected, got ...\", as git's
die_expecting_a_branch: by its ref when exactly one ref rule matches."
  (let ((hits nil) (case-fold-search nil))
    (dolist (rule ngit--ref-rules)
      (let ((full (format rule name)))
        (when (and (or (string-prefix-p "refs/" full)
                       (string-match-p "\\`[A-Z_]+\\'" full))
                   (ngit-resolve-ref repo full))
          ;; dwim_ref reports the ref a symbolic ref (HEAD) points to.
          (let ((depth 0) (val (ngit-read-ref repo full)))
            (while (and (< depth 5) val (string-prefix-p "ref: " val))
              (setq full (substring val 5) val (ngit-read-ref repo full)
                    depth (1+ depth))))
          (push full hits))))
    (if (cdr hits)
        (format "commit '%s'" name)
      (let ((ref (car hits)))
        (cond ((null ref) (format "commit '%s'" name))
              ((string-prefix-p "refs/tags/" ref) (format "tag '%s'" (substring ref 10)))
              ((string-prefix-p "refs/remotes/" ref)
               (format "remote branch '%s'" (substring ref 13)))
              (t (format "'%s'" ref)))))))

(defun ngit--switch-resolve (repo opts old-name source)
  "Resolve OPTS to (DISPLAY REF HEX START NEW FORCE ORPHAN DETACH)."
  (let* ((pos (plist-get opts :pos))
         (create (or (plist-get opts :create) (plist-get opts :force-create)))
         (forcing (and (plist-get opts :force-create) t))
         (orphan (plist-get opts :orphan))
         (detach (plist-get opts :detach))
         (track (plist-get opts :track))
         (arg (car pos))
         (start (ngit--checkout-reference-name (or arg "HEAD")))
         (raw nil)
         (new create))
    (when (cdr pos) (ngit--die "fatal: only one reference expected"))
    (setq raw (or source (ngit-rev-try-merge-base repo start)))
    (when (and raw (string-match "\\`@{-\\([0-9]+\\)}\\'" start))
      (setq start (or (ngit-rev-nth-prior repo (string-to-number (match-string 1 start)))
                      start)))
    (when (and (eq track 'explicit) (not new) (not orphan))
      (unless arg (ngit--die "fatal: --track needs a branch name"))
      (let ((slash (string-search "/" arg)))
        (unless (and slash (< (1+ slash) (length arg)))
          (ngit--die "fatal: missing branch name; try -%s"
                     (if (plist-get opts :checkout) "b" "c")))
        (setq new (substring arg (1+ slash)))))
    (if orphan
        (progn
          (when detach
            (ngit--die "fatal: '%s' cannot be used with '%s'" "--detach" "-b/-B/--orphan"))
          (when (and arg (null raw))
            (ngit--die "fatal: invalid reference: %s" start))
          (when raw (ngit--checkout-source-tree repo raw))
          (when (and arg (not (plist-get opts :checkout)))
            (ngit--die "fatal: '--orphan' cannot take <start-point>"))
          (let ((hex (and (plist-get opts :checkout) (ngit--checkout-commit repo raw start))))
            (list orphan (concat "refs/heads/" orphan) hex start t nil t nil)))
      (let* ((local-name (or new start))
             (local-ref (concat "refs/heads/" local-name))
             (local-hex (and (ngit--valid-branch-name-p start t)
                             (ngit-resolve-ref repo (concat "refs/heads/" start))))
             (remote nil))
        ;; As parse_branchname_arg: a remote branch is guessed only when
        ;; START names nothing, so a tag or commit wins over a remote of
        ;; the same name (and no remote ref list is read for them).
        (when (and (not local-hex) (not new) (eq track 'default)
                   (plist-get opts :guess)
                   (null raw))
          (setq remote (ngit--switch-remote-candidate repo start))
          (when remote
            (setq new start start remote local-ref (concat "refs/heads/" new)
                  raw (ngit-rev-try-merge-base repo remote))))
        (let* ((oid (or local-hex raw))
               (_ (when oid (ngit--checkout-source-tree repo oid)))
               (_ (when (and detach new)
                    (ngit--die "fatal: '%s' cannot be used with '%s'" "--detach" "-b/-B/--orphan")))
               (hex (and oid (ngit--checkout-commit repo oid start)))
               (ref (cond ((and (plist-get opts :checkout) (string= start "HEAD")
                                (not detach) (not new) old-name)
                           (concat "refs/heads/" old-name))
                          ((and (not detach) (not new) local-hex) local-ref))))
          (unless hex
            (ngit--die "fatal: invalid reference: %s" start))
          (when (and (not (plist-get opts :checkout)) (not detach) (not new) (null ref))
            (ngit-native-write-stderr
             (concat "fatal: a branch is expected, got "
                     (ngit--switch-expected-branch-got repo start) "\n"))
            (ngit--die-with 128
                            "hint: If you want to detach HEAD at the commit, try again with the --detach option."))
          (list (or new (and ref local-name) start)
                (or (and new (concat "refs/heads/" new)) ref)
                hex start (and new t) forcing nil
               (or detach (and (plist-get opts :checkout) (null ref) (null new)
                               (not (string= start "HEAD"))))))))))

(defun ngit--switch-write-head (repo ref hex old-hex msg &optional expected)
  (let* ((file (ngit--ref-file repo "HEAD"))
         (lock (ngit-repo-lock repo file)) input)
    (unwind-protect
        (progn
          (setq input (ngit-ref-prepare repo (list (list expected (if ref (concat "ref:" ref) hex)
                                                           "HEAD")) nil (list lock)))
          (ngit-commit-lock lock (if ref (concat "ref: " ref "\n") (concat hex "\n")))
          (setq lock nil)
          (ngit--append-reflog repo "HEAD" old-hex hex (ngit-ident repo "COMMITTER") msg)
          (ngit-ref-finish repo input))
      (when lock (ngit-unlock lock)))))

(defun ngit--switch-write-orphan-head (repo ref)
  "Point HEAD symbolically at unborn REF without adding a reflog record."
  (ngit-ref-write repo "HEAD" (concat "ref: " (ngit-refname-bytes ref))))

(defun ngit--switch-detach-advice (name)
  (ngit-native-write-stderr
   (concat "Note: switching to '" name "'.\n\n"
           "You are in 'detached HEAD' state. You can look around, make experimental\n"
           "changes and commit them, and you can discard any commits you make in this\n"
           "state without impacting any branches by switching back to a branch.\n\n"
           "If you want to create a new branch to retain commits you create, you may\n"
           "do so (now or later) by using -c with the switch command. Example:\n\n"
           "  git switch -c <new-branch-name>\n\n"
           "Or undo this operation with:\n\n"
           "  git switch -\n\n"
           "Turn off this advice by setting config variable advice.detachedHead to false\n\n")))

(defun ngit--switch-reachable-p (repo commit targets)
  (let ((found nil) (c (ngit--commit-of repo commit)))
    (dolist (hex targets)
      (let ((target (ngit--commit-of repo hex)))
        (when (and (not found) c target
                   (ngit--in-merge-bases repo c target))
          (setq found t))))
    found))

(defun ngit--switch-unreachable-commits (repo old-hex targets)
  "Return commits from OLD-HEX outside TARGETS in Git's date order."
  (let ((starts (list (cons (ngit--commit-of repo old-hex) 0))))
    (dolist (hex targets)
      (let ((commit (ngit--commit-of repo hex)))
        (when commit (push (cons commit ngit-uninteresting) starts))))
    ;; Revision state and cached object flags belong to this one walk.
    (let ((ngit--commit-table (make-hash-table :test 'equal))
          (ngit--rv-repo nil) (ngit--rv-commits nil)
          (ngit--rv-limited nil) (ngit--rv-first-parent nil)
          (ngit--rv-paths nil) (ngit--rv-dense t)
          (ngit--rv-simplify-history t) (ngit--rv-rewrite-parents nil)
          (ngit--rv-topo nil) (ngit--rv-max-age nil) (ngit--rv-min-age nil)
          (ngit--rv-min-parents 0) (ngit--rv-max-parents -1)
          (ngit--rv-grep nil) (ngit--rv-max-count -1) (ngit--rv-skip 0)
          (ngit--rv-reverse nil) (ngit--rv-boundary nil)
          (ngit--rv-no-walk nil) (lost nil) commit)
      ;; Recreate STARTS in the walk-local commit table.
      (setq starts
            (mapcar (lambda (start)
                      (cons (ngit-commit (ngit--c-hex (car start))) (cdr start)))
                    starts))
      (ngit-walk-prepare repo (nreverse starts))
      (while (setq commit (ngit-walk-next))
        (push (ngit--c-hex commit) lost))
      (nreverse lost))))

(defun ngit--switch-leaving-detached (repo old-hex new-hex quiet)
  (unless (or quiet (null old-hex) (equal old-hex new-hex))
    (let ((targets nil))
      (dolist (r (ngit-list-refs repo))
        (push (nth 1 r) targets))
      (when new-hex (push new-hex targets))
      (if (ngit--switch-reachable-p repo old-hex targets)
          (ngit-native-write-stderr
           (concat "Previous HEAD position was " (ngit-abbrev repo old-hex) " "
                   (decode-coding-string (ngit--subject-of repo old-hex) 'utf-8) "\n"))
        (let ((abbrev (ngit-abbrev repo old-hex))
              (lost (ngit--switch-unreachable-commits repo old-hex targets)))
          (let* ((count (length lost)) (shown nil) (i 0))
            (dolist (hex lost)
              (when (< i 4)
                (push (concat "  " (ngit-abbrev repo hex) " "
                              (decode-coding-string (ngit--subject-of repo hex) 'utf-8) "\n")
                      shown))
              (setq i (1+ i)))
            (setq shown (nreverse shown))
            (when (= count 5)
              (setq shown (append shown
                                  (list (concat "  " (ngit-abbrev repo (car (last lost))) " "
                                                (decode-coding-string
                                                 (ngit--subject-of repo (car (last lost))) 'utf-8)
                                                "\n")))))
            (when (> count 5)
              (setq shown (append shown (list (format " ... and %d more.\n" (- count 4))))))
          (ngit-native-write-stderr
             (concat "Warning: you are leaving " (number-to-string count) " "
                     (if (= count 1) "commit" "commits") " behind, not connected to\n"
                     "any of your branches:\n\n" (apply #'concat shown) "\n"
                     "If you want to keep " (if (= count 1) "it" "them")
                     " by creating a new branch, this may be a good time\n"
                     "to do so with:\n\n git branch <new-branch-name> " abbrev "\n\n"))))))))

(defun ngit--switch-create-branch (repo name start force quiet track old-ref)
  (let ((ref (concat "refs/heads/" name)))
    (if (and force (equal (ngit-refname-bytes ref) old-ref))
        (let ((r (ngit--dwim-start repo start track))
              (previous (ngit-resolve-ref repo ref)))
          (unless (equal previous (car r))
            (ngit--write-ref repo ref (car r) previous
                             (concat "branch: Reset to " start) t))
          (ngit--append-reflog repo "HEAD" previous (car r)
                               (ngit-ident repo "COMMITTER")
                               (concat "branch: Reset to " start))
          (when (and (cdr r) (not (eq track 'none)))
            (ngit--setup-tracking repo name (cdr r) track quiet)))
      (ngit--branch-create repo name start force quiet
                           (unless (eq track 'none) track)
                           (or (and old-ref (substring old-ref 11)) "HEAD")))))

(defun ngit--switch-check-operation (repo)
  (let ((dir (ngit-repo-gitdir repo)))
    (dolist (state '(("MERGE_HEAD" "while merging" "merge")
                     ("rebase-apply/applying" "in the middle of an am session" "am")
                     ("rebase-apply" "while rebasing" "rebase")
                     ("rebase-merge" "while rebasing" "rebase")
                     ("CHERRY_PICK_HEAD" "while cherry-picking" "cherry-pick")
                     ("REVERT_HEAD" "while reverting" "revert")))
      (when (file-exists-p (expand-file-name (car state) dir))
        (ngit--die "fatal: cannot switch branch %s\nConsider \"git %s --quit\" or \"git worktree add\"."
                   (nth 1 state) (nth 2 state))))
    (when (file-exists-p (expand-file-name "BISECT_START" dir))
      (ngit-native-write-stderr "warning: you are switching branch while bisecting\n"))))

(defun ngit--switch-create-orphan-log (repo ref)
  (let ((config (ngit-config-get repo "core.logallrefupdates"))
        (file (ngit-rev--log-file repo ref)))
    (when (and config (not (equal config "always"))
               (not (ngit-config-bool repo "core.logallrefupdates" nil))
               (not (file-exists-p file)))
      (ngit-repo-make-directory repo (file-name-directory file))
      (ngit-write-file file "" nil t)
      (ngit-repo-adjust-shared-permissions repo file))))

(defun ngit--switch-tracked-directory-p (repo old path)
  "Non-nil when directory PATH holds nothing but entries of the index OLD."
  (let ((top (file-name-as-directory (ngit-repo-toplevel repo))))
    (and (ngit-index-dir-p old (concat path "/"))
         (file-directory-p (concat top path))
         (not (seq-some (lambda (file)
                          (not (ngit-index-lookup old (substring file (length top)))))
                        (ngit--switch-files (concat top path)))))))

(defun ngit--switch-files (directory)
  "Return the files and links below DIRECTORY."
  (let ((out nil))
    (dolist (name (directory-files directory nil nil t) out)
      (unless (member name '("." ".."))
        (let ((file (concat directory "/" name)))
          (if (and (file-directory-p file) (not (file-symlink-p file)))
              (setq out (nconc (ngit--switch-files file) out))
            (push file out)))))))

(defun ngit--switch-reject-path-options (opts)
  "Refuse the path checkout options of OPTS when switching branches."
  (let ((stage (plist-get opts :stage)) (path-option (plist-get opts :path-option)))
    (when (or path-option stage)
      (dolist (key '(:create :force-create :orphan))
        (when (plist-get opts key) (ngit--check-branch-name (plist-get opts key)))))
    (when path-option
      (ngit--die "fatal: '%s' cannot be used with switching branches" path-option))
    (when (and stage (null (plist-get opts :pos))
               (not (or (plist-get opts :create) (plist-get opts :force-create)
                        (plist-get opts :orphan) (plist-get opts :detach))))
      (ngit--die "fatal: '%s' needs the paths to check out" stage))
    (when stage
      (ngit--die "fatal: '%s' cannot be used with switching branches" stage))))

(defun ngit--switch-run (repo args checkout &optional source skip-default-merge)
  (ngit-require-worktree repo)
  (catch 'ngit-switch-done
   (let* ((opts (ngit--switch-parse repo args checkout))
         (ngit--switch-keep-ignored (plist-get opts :keep-ignored))
         (quiet (plist-get opts :quiet))
         (raw-head (ngit-read-ref repo "HEAD"))
         (old-ref (and raw-head (string-prefix-p "ref: refs/heads/" raw-head)
                       (substring raw-head 5)))
         (old-name (and old-ref (ngit-refname-text (substring old-ref 11))))
         (old-hex (ngit-resolve-ref repo "HEAD")))
    (ngit--switch-reject-path-options opts)
    (when (and old-ref (null old-hex)
               (or (plist-get opts :create) (plist-get opts :force-create))
               (null (plist-get opts :pos)))
      (unless checkout (ngit--switch-check-operation repo))
      (let ((name (or (plist-get opts :create) (plist-get opts :force-create))))
        (ngit--check-branch-name name)
        (when (ngit-resolve-ref repo (concat "refs/heads/" name))
          (ngit--die "fatal: a branch named '%s' already exists" name))
        (ngit--switch-write-orphan-head repo (concat "refs/heads/" name))
        (unless quiet
          (ngit-native-write-stderr (format "Switched to a new branch '%s'\n" name)))
        (throw 'ngit-switch-done
               (if (= (ngit-hook-run repo "post-checkout"
                                     (list (ngit--switch-hook-oid old-hex)
                                           ngit-hash-null "1"))
                      0)
                   0 1))))
    (when (and (not checkout) (not (memq (plist-get opts :track) '(nil default)))
               (not (or (plist-get opts :create) (plist-get opts :force-create)
                        (plist-get opts :orphan))))
      (require 'ngit-checkout-errors)
      (ngit-checkout--track-name (car (plist-get opts :pos)) "-c"))
    (when (and (not checkout) (null (plist-get opts :pos))
               (null (plist-get opts :create))
               (null (plist-get opts :force-create))
               (null (plist-get opts :orphan))
               (not (plist-get opts :detach)))
      (ngit--die "fatal: missing branch or commit argument"))
    (let* ((resolved (ngit--switch-resolve repo opts old-name source))
           (display (ngit-refname-text (nth 0 resolved)))
           (ref (and (nth 1 resolved) (ngit-refname-bytes (nth 1 resolved))))
           (hex (nth 2 resolved)) (start (nth 3 resolved))
           (new (nth 4 resolved)) (force-create (nth 5 resolved))
           (orphan (nth 6 resolved)) (detach (nth 7 resolved))
           (noop-head (and checkout (string= display "HEAD") (not detach) (not new)))
           (branch-existed (and ref (ngit-resolve-ref repo ref)))
           (new-tree (and hex (ngit--switch-tree repo hex)))
           (old-tree (and old-hex (ngit--switch-tree repo old-hex)))
           (ngit-convert-filter-metadata (ngit-convert-filter-context ref hex))
           (skip-merge (and (or (not checkout) skip-default-merge)
                            (not (plist-get opts :pos)) (not orphan)))
           (candidates nil))
      ;; Reject branch/ref problems before the tree merge can write anything.
      (when new
        (ngit--check-branch-name display)
        (when (and branch-existed (not force-create))
          (ngit--die "fatal: a branch named '%s' already exists" display)))
      (unless checkout (ngit--switch-check-operation repo))
      (when (and ref branch-existed (not (equal ref old-ref))
                 (not (plist-get opts :any-worktree)))
        (let ((path (ngit--branch-checked-out repo ref)))
          (when path
            (ngit--die "fatal: '%s' is already used by worktree at '%s'" display path))))
      (unless skip-merge
        (if (plist-get opts :discard)
            (progn
              (unless (plist-get opts :force)
                (ngit--switch-protect-untracked
                 repo old-tree new-tree (if checkout "checkout" "switch") nil t))
              (ngit--reset-hard repo new-tree start))
          (let ((ngit--switch-allow-merge (plist-get opts :merge)))
            (setq candidates
                  (catch 'ngit-switch-merge-needed
                    (ngit--switch-twoway repo old-tree new-tree (if checkout "checkout" "switch")))))
          (when (eq candidates 'merge)
            (setq candidates (ngit--switch-merge-local repo old-tree new-tree display quiet
                                                       (plist-get opts :style)
                                                       (or old-name (ngit-abbrev repo old-hex))))))
        (unless (eq candidates 'merged)
          (ngit--switch-show-local repo new-tree (or quiet (plist-get opts :discard)) candidates)))
      (ngit--flush)
      (when (and (null old-ref) old-hex (not (equal old-hex hex)))
        (ngit--switch-leaving-detached repo old-hex hex quiet))
      (when new
        (unless orphan
          (let ((ngit--force-reflog (and (plist-get opts :create-log) ref)))
            (ngit--switch-create-branch repo display start force-create quiet
                                       (plist-get opts :track) old-ref))
          (ngit--flush)))
      (let* ((old-desc (or old-name old-hex "(invalid)"))
             (new-head (if (and new ref (not orphan)) (ngit-resolve-ref repo ref) hex))
             (action (getenv "GIT_REFLOG_ACTION"))
             (msg (or action (concat "checkout: moving from " old-desc " to " display))))
        ;; `checkout HEAD' is the one no-op expression that does not detach.
        (if orphan
            (progn
              (when (plist-get opts :create-log)
                (ngit--switch-create-orphan-log repo ref))
              (ngit--switch-write-orphan-head repo ref))
          ;; Git logs nothing when a detached HEAD stays at its commit.
          (unless (or (and checkout (string= display "HEAD") (not detach) (not new))
                      (and (null old-ref) (or detach (not ref)) (equal old-hex new-head)))
            (ngit--switch-write-head
             repo (and (not detach) ref) new-head
             (if (and force-create (equal ref old-ref)) new-head old-hex) msg))))
      (unless quiet
        (unless noop-head
          (cond
           (detach
            (when (and checkout old-ref (not (plist-get opts :detach))
                       (ngit-config-bool repo "advice.detachedhead" t))
              (ngit--switch-detach-advice start))
            (ngit-native-write-stderr
             (concat "HEAD is now at " (ngit-abbrev repo hex) " "
                     (decode-coding-string (ngit--subject-of repo hex) 'utf-8) "\n")))
           ((and old-ref (equal old-ref ref))
            (ngit-native-write-stderr
             (format (if force-create "Reset branch '%s'\n" "Already on '%s'\n") display)))
           (new
            (ngit-native-write-stderr
             (format (if (and force-create branch-existed)
                         "Switched to and reset branch '%s'\n"
                       "Switched to a new branch '%s'\n") display)))
           (t (ngit-native-write-stderr (format "Switched to branch '%s'\n" display)))))
        (when (and ref (not detach)
                   (or (not new) (and force-create branch-existed)))
          (let ((info (ngit--switch-tracking-info
                       repo (if noop-head old-name display))))
            (when info (ngit--emit info)))))
      (let ((picking (and (not quiet) (ngit-read-ref repo "CHERRY_PICK_HEAD")))
            (reverting (and (not quiet) (ngit-read-ref repo "REVERT_HEAD"))))
        (ngit-commit-clear-merge-state repo)
        (when picking (ngit-native-write-stderr "warning: cancelling a cherry picking in progress\n"))
        (when reverting (ngit-native-write-stderr "warning: cancelling a revert in progress\n")))
      (ngit-ref-delete-state repo "AUTO_MERGE")
      (when (file-exists-p (expand-file-name "MERGE_AUTOSTASH" (ngit-repo-gitdir repo)))
        (require 'ngit-autostash)
        (ngit-autostash-finish-merge repo t))
      (if (= (ngit-hook-run repo "post-checkout"
                            (list (ngit--switch-hook-oid old-hex)
                                  (ngit--switch-hook-oid hex) "1"))
             0)
          0 1)))))

(defun ngit-cmd-switch (repo args)
  (let* ((split (ngit--recurse-args repo args))
         (ngit-submodule-recursing (car split)))
    (ngit--switch-run repo (cdr split) nil)))

(defun ngit--checkout-option-p (a)
  (or (member a '("-b" "-B" "--orphan" "-d" "--detach" "-t" "--track"
                   "--track=direct" "--track=inherit" "--no-track"))
      (string-prefix-p "-b" a) (string-prefix-p "-B" a)
      (string-prefix-p "--orphan=" a)))

(declare-function ngit-checkout--unreadable-tree "ngit-checkout-errors" (hex))
(declare-function ngit-checkout--noncommit "ngit-checkout-errors" (name))
(declare-function ngit-checkout--branch-paths "ngit-checkout-errors"
                  (repo paths detach create source track))
(declare-function ngit-verify-non-filename "ngit-cli" (repo arg))
(declare-function ngit--rev-parse-file-p "ngit-cli" (repo arg))
(declare-function ngit-rev-try "ngit-rev" (repo rev))
(declare-function ngit-rev-lookup-tree "ngit-rev" (repo hex))
(declare-function ngit-rev-lookup-commit "ngit-rev" (repo hex &optional quiet))

(defun ngit--checkout-reference-name (name)
  (cond ((equal name "-") "@{-1}")
        ((equal name "@") "HEAD")
        (t name)))

(defun ngit--checkout-source-tree (repo hex)
  "Return the tree for HEX, or report an invalid checkout source."
  (or (ngit-rev-lookup-tree repo hex)
      (progn
        (require 'ngit-checkout-errors)
        (ngit-checkout--unreadable-tree hex))))

(defun ngit--checkout-commit (repo hex name)
  (or (and hex (ngit-rev-lookup-commit repo hex t))
      (progn
        (require 'ngit-checkout-errors)
        (ngit-checkout--noncommit name))))

(defun ngit-dispatch-checkout (repo args)
  "Dispatch checkout ARGS between path checkout and branch switching."
  (let* ((split (ngit--recurse-args repo args))
         (ngit-submodule-recursing (car split)))
    (ngit--dispatch-checkout repo (cdr split))))

(defun ngit--dispatch-checkout (repo args)
  (let ((before nil) (after nil) (explicit nil) (scan args)
        (branch-options nil) (literal nil) (create-log nil) (plain nil) (guess (ngit-config-bool repo "checkout.guess" t))
        (spec (list nil nil)) (from-file nil) (patch nil))
    (when (seq-some (lambda (a) (string-match-p "\\`--\\(?:no-\\)?pathspec-" a)) args)
      (require 'ngit-cli-options)
      (let ((rest args) (kept nil))
        (while rest
          (let ((used (and (not (member (car rest) '("--" "--end-of-options")))
                           (ngit-cli-options--pathspec-option "checkout" rest spec))))
            (cond (used (setq rest (cdr used)))
                  ((member (car rest) '("--" "--end-of-options"))
                   (setq kept (append (reverse rest) kept) rest nil))
                  (t (push (pop rest) kept)))))
        (setq args (nreverse kept) scan args)))
    (while scan
      (unless literal (setq scan (ngit--short-options scan "checkout" "qfmdl23p" "bB" nil)))
      (let ((a (pop scan)))
        (cond
         ((equal a "--") (setq explicit t after scan scan nil))
         (literal (push a plain) (push a before))
         ((ngit--end-of-options-p a) (setq literal t) (push a before))
         ((member a '("-p" "--patch")) (setq patch t))
         ((equal a "--no-patch") (setq patch nil))
         ((member a '("-b" "-B" "--orphan" "--conflict"))
          (when (ngit--checkout-option-p a) (setq branch-options t))
          (push a before)
          (when scan (push (pop scan) before)))
         (t
          (when (ngit--checkout-option-p a) (setq branch-options t))
          (cond ((equal a "-l") (setq create-log t))
                ((equal a "--no-guess") (setq guess nil))
                ((equal a "--guess") (setq guess t))
                ((or (equal a "-") (not (string-prefix-p "-" a))) (push a plain)))
          (push a before)))))
    (setq before (nreverse before) plain (nreverse plain))
    (when (and explicit (cdr plain))
      (ngit--die "fatal: only one reference expected, %d given." (length plain)))
    (let* ((name (and plain (ngit--checkout-reference-name (car plain))))
           (resolved nil)
           ;; Resolve once: a name may come with warnings.
           (resolve (lambda ()
                      (cdr (or resolved
                               (setq resolved
                                     (cons t (and name (ngit-rev-try-merge-base
                                                        repo name))))))))
           (opts (and branch-options
                      (let ((ngit--switch-has-paths
                             (lambda ()
                               (or after (cdr plain)
                                   (and plain (not (funcall resolve)))))))
                        (ngit--switch-parse repo before t))))
           (create (or (plist-get opts :create) (plist-get opts :force-create)
                       (plist-get opts :orphan)))
           (detach (plist-get opts :detach))
           (track (plist-get opts :track))
           (oid (funcall resolve))
           (hex (and oid (or (and (ngit--valid-branch-name-p name t)
                                 (ngit-resolve-ref repo (concat "refs/heads/" name)))
                            oid)))
           (remote (and name (null hex) guess (null create)
                        (or (null track) (eq track 'default))
                        (null (cdr plain)) (null after)
                        (or explicit (not (ngit--glob-special-p name 0)))
                        (ngit--switch-remote-candidate repo name)))
           (tree (and hex (ngit--checkout-source-tree repo hex)))
           (paths (cond (explicit after) (tree (cdr plain)) (t plain))))
      (when (and track (not (eq track 'default)) (null create))
        (require 'ngit-checkout-errors)
        (let ((new (ngit-checkout--track-name (car plain) "-b")))
          (when (and paths (not tree))
            (ngit-checkout--early-paths repo paths detach new))))
      (when (and paths (or detach (and create (not tree)))
                 (not (and explicit name (null hex))))
        (require 'ngit-checkout-errors)
        (ngit-checkout--early-paths repo paths detach (and (not tree) create)))
      (when (or (car spec) (cadr spec))
        (when (and (car spec) detach)
          (ngit--die "fatal: options '--pathspec-from-file' and '--detach' cannot be used together"))
        (setq paths (ngit-cli-options--pathspec-file spec paths)
              from-file paths))
      (when (and remote (not explicit) (ngit--rev-parse-file-p repo name))
        (ngit--die "fatal: '%s' could be both a local file and a tracking branch.\nPlease use -- (and optionally --no-guess) to disambiguate" name))
      (when (and explicit name (null hex) (null remote))
        (ngit--die "fatal: invalid reference: %s" name))
      (when (and tree (not explicit) paths)
        (ngit-verify-non-filename repo name))
      (when (and patch (car spec))
        (ngit--die "fatal: options '--pathspec-from-file' and '--patch' cannot be used together"))
      (cond
       ((and (not patch) (or (and remote (not from-file)) (null paths)))
        (ngit--switch-run repo before t hex
                          (and (equal (car args) "-b") (= (length args) 2)
                               (not (car spec)) (not (cadr spec)))))
       (t
        (when (or paths patch)
          (require 'ngit-checkout-errors)
          (ngit-checkout--branch-paths
           repo paths detach create
           (and (or (plist-get opts :create) (plist-get opts :orphan)) create)
           track create-log before))
        (let ((ngit-convert-filter-revision (and tree (cons name hex))))
          (if patch
              (progn
                (require 'ngit-patch-mode)
                (ngit-patch-mode-select
                 repo 'checkout
                 (cond ((not tree) nil)
                       ((equal name "HEAD") "HEAD")
                       (t hex))
                 paths))
          (ngit--checkout-path-command repo args (list (and tree (ngit-unhex tree)) tree paths
                                                     (if from-file (null plain) explicit))))))))))

(provide 'ngit-switch)

;;; ngit-switch.el ends here
