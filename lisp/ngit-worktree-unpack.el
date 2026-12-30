;;; ngit-worktree-unpack.el --- Preserving resets and checkout merges -*- lexical-binding: t; -*-

(require 'ngit-switch)
(require 'ngit-merge-tree)
(eval-when-compile (require 'subr-x))

(defvar ngit--switch-keep-ignored)
(defvar ngit--no-excludes)

(defun ngit--switch-merge-local (repo base target label quiet style ancestor)
  "Merge local work-tree edits across a branch change after two-tree refusal."
  (let* ((index (ngit-read-index repo)) (old (aref index 0))
         (_ (when (ngit-windows-p)
              (ngit-win-validate-worktree-records old)
              (ngit-win-validate-worktree-records (ngit-merge-tree-entries repo base))
              (ngit-win-validate-worktree-records (ngit-merge-tree-entries repo target))))
         ;; Git counts intent-to-add entries as staged changes here.
         (staged (sort (append
                        (ngit-diff-tree-index repo base)
                        (let ((changed (mapcar (lambda (c) (aref c 0))
                                               (ngit-diff-tree-index repo base))))
                          (seq-filter (lambda (e)
                                        (and (memq 'ita (aref e 5))
                                             (not (member (aref e 0) changed))))
                                      old)))
                       (lambda (x y) (string< (aref x 0) (aref y 0)))))
         (wt (ngit-wt-changes repo nil t))
         (drop (make-hash-table :test 'equal)) (local nil))
    (when staged
      (ngit--die "fatal: cannot continue with staged changes in the following files:\n%s"
                 (mapconcat (lambda (c) (aref c 0)) staged " ")))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dolist (c wt)
      (let ((path (aref c 0)) (mode (aref c 4)))
        (puthash path t drop)
        (when (/= mode 0)
          (let ((bin (if (= mode ngit-mode-gitlink) (aref c 5)
                       (ngit-write-object repo "blob"
                                          (ngit-wt-content repo path (ngit-wt-lstat path) 'write)))))
            (push (ngit--switch-entry path mode bin nil) local)))))
    (let* ((work-entries (ngit-index-overlay old local drop))
           (work (ngit-ct-update repo (ngit-ct-new) work-entries))
           ;; Git's `add -u' comes first: a tracked path gone from the work
           ;; tree is no longer in the index, so writing it may not clobber
           ;; whatever is in its place now.
           (_ (ngit--switch-protect-untracked
               repo base target "checkout"
               (let ((entries (ngit-merge-tree-entries repo target)))
                 (delq nil (mapcar (lambda (c)
                                     (and (= (aref c 4) 0)
                                          (ngit-index-lookup entries (aref c 0))))
                                   wt)))))
           (ngit--config-cache (cons repo (append (ngit-config-entries repo)
                                                  (and style (list (cons "merge.conflictstyle" style))))))
           (ngit-merge-ancestor-label ancestor)
           (ngit-merge-unique-worktree-root (ngit-repo-toplevel repo))
           (result
            (condition-case nil
                (ngit-merge-trees repo base target work label "local")
              (ngit-merge-driver-failed
               ;; checkout.c merge_working_tree has already reset the work
               ;; tree to the new branch; the index lock is rolled back.
               (ngit--switch-protect-untracked repo nil target "checkout")
               (let* ((file (ngit-index-file repo))
                      (saved (and (file-exists-p file) (ngit--read-file file))))
                 (ngit--reset-hard repo target nil)
                 (when saved (ngit-write-file file saved))
                 (ngit--die-with 128 "error: failed to execute internal merge")))))
           (image (plist-get result :worktree))
           (conflicts (plist-get result :conflicts))
           (target-entries (ngit-merge-tree-entries repo target))
           (final target-entries)
           (relocations (make-hash-table :test 'equal))
           (directory-conflicts nil)
           (unmerged nil) (dropped (make-hash-table :test 'equal))
           (retained (make-hash-table :test 'equal)) writes
           (lock nil) (i 0) (moves nil))
      (dolist (e (append image nil))
        (let* ((path (aref e 0))
               (before (ngit-index-lookup work-entries path))
               (destination (ngit-index-lookup target-entries path))
               (mode (aref e 2)) (oid (aref e 1)))
          (if (and (ngit--switch-same-entry-p before mode oid)
                   (ngit--switch-same-entry-p destination mode oid)
                   (or (gethash path drop)
                       (ngit--switch-worktree-clean-p repo index before)))
              (puthash path t retained)
            (push e writes))))
      (ngit--switch-protect-untracked repo base (plist-get result :tree) "checkout" writes)
      ;; Checkout's recursive merge keeps D/F conflict stages at the original
      ;; path.  Only the work-tree copy moves aside; reset_tree then skips
      ;; target descendants obstructed by those unmerged stages.
      (dolist (e local)
        (let* ((path (aref e 0)) (stem (concat path "~local")))
          (when (ngit-index-dir-p final (concat path "/"))
            (dolist (c conflicts)
              (when (and (or (equal c stem)
                             (and (string-prefix-p (concat stem "_") c)
                                  (string-match-p "\\`[0-9]+\\'" (substring c (1+ (length stem))))))
                         (seq-some (lambda (entry)
                                     (and (equal (aref entry 0) c) (= (aref entry 3) 3)
                                          (equal (aref entry 1) (aref e 1))))
                                   (append (plist-get result :entries) nil)))
                (puthash c path relocations)
                (push path directory-conflicts))))))
      (when directory-conflicts
        (setq final (vconcat
                     (seq-remove (lambda (e)
                                   (seq-some (lambda (path) (string-prefix-p (concat path "/") (aref e 0)))
                                             directory-conflicts))
                                 (append final nil)))))
      (dolist (path conflicts) (puthash path t dropped))
      (dolist (e (append (plist-get result :entries) nil))
        (when (gethash (aref e 0) dropped)
          (let ((original (gethash (aref e 0) relocations)))
            (when original
              (setq e (copy-sequence e))
              (aset e 0 original)
              (puthash original t dropped))
            (push e unmerged))))
      (setq final (ngit-index-overlay final unmerged dropped))
      (ngit-win-validate-worktree-records old)
      (ngit-win-validate-worktree-records image)
      (ngit-win-validate-worktree-records final)
      (setq moves (ngit--switch-merge-submodules repo old final local))
      (setq lock (ngit-repo-lock repo (ngit-index-file repo)))
      (unwind-protect
          (progn
            (ngit--submodule-remove moves)
            (while (< i (length old))
              (let ((e (aref old i)))
                (unless (ngit-index-lookup image (aref e 0)) (ngit--unlink-entry repo e)))
              (setq i (1+ i)))
            (aset index 0 final)
            (let ((ngit--checkout-attr-direction 'index-first)
                  (ngit--checkout-attr-cache (make-hash-table :test 'equal)))
              (dolist (e (append image nil))
                (let* ((path (aref e 0))
                       (installed (ngit-index-lookup final path))
                       (mode (aref e 2)) (oid (aref e 1))
                       (stat nil))
                  ;; The fallback resets the updated index to the destination
                  ;; and then writes the merge result. A path retained by both
                  ;; steps keeps the bytes already in the work tree.
                  (if (gethash path retained)
                      (when (ngit-wt-lstat path)
                        (setq stat (ngit-wt-stat-block mode)))
                    (setq stat (aref (ngit-checkout-entry repo e t) 6)))
                  (when (and stat (ngit--switch-same-entry-p installed mode oid))
                    (aset installed 6 stat)))))
            (ngit-commit-lock lock (ngit-index-bytes repo index final (ngit-ct-new) nil))
            (setq lock nil) (aset repo 6 nil) (aset repo 7 nil)
            (ngit--submodule-update moves))
        (when lock (ngit-unlock lock)))
      (ngit--switch-show-local repo target quiet)
      'merged)))

(defun ngit--switch-merge-submodules (repo old final local)
  "Plan the submodule moves of a merging checkout from OLD to FINAL.
Gitlinks in LOCAL keep the commit the user has there.  Unlike git, which
forces the move here, refuse before any write when it would lose changes."
  (when ngit-submodule-recursing
    (let (writes removed)
      (dotimes (i (length old))
        (let* ((e (aref old i))
               (path (aref e 0))
               (next (and (= (aref e 2) ngit-mode-gitlink) (= (aref e 3) 0)
                          (not (seq-some (lambda (one)
                                                (and (equal (aref one 0) path)
                                                     (not (equal (aref one 1) (aref e 1)))))
                                              local))
                          (ngit-index-lookup final path))))
          (cond
           ((and next (not (equal (aref next 1) (aref e 1)))) (push next writes))
           ((and (= (aref e 2) ngit-mode-gitlink) (= (aref e 3) 0)
                 (not (seq-some (lambda (one) (equal (aref one 0) path)) final)))
            (push path removed)))))
      (ngit--submodule-plan repo old removed writes nil nil 'checkout))))

(defun ngit--switch-protect-untracked (repo old-tree new-tree command &optional writes index-wins)
  "Refuse untracked files that discard-changes would overwrite.
With INDEX-WINS follow git's one-way merge: a path both in the index and
in NEW-TREE is written whatever is in its place, and a path only in the
index is not removed when its place holds untracked files."
  (let* ((entries (ngit-index-entries repo))
         (tracked (ngit--tracked-set entries))
         (changes (append (ngit-diff-trees repo old-tree new-tree)
                          (mapcar (lambda (entry)
                                    (vector (aref entry 0) ?M (aref entry 2) nil (aref entry 2)))
                                  writes)))
         (untracked nil) (collisions nil) (removed nil) (dirs nil)
         (dropped nil))
    ;; A path taken out of the index is written again, even when the two
    ;; trees agree on it.
    (let ((listed (mapcar (lambda (c) (aref c 0)) changes)))
      (dolist (c (ngit-diff-tree-index repo new-tree))
        (let ((path (aref c 0)))
          (cond
           ((= (aref c 2) 0)
            ;; The directory of a gitlink stays when it is not empty.
            (let ((entry (and index-wins (ngit-index-lookup entries path))))
              (when (and index-wins
                         (not (and entry (= (aref entry 2) ngit-mode-gitlink))))
                (push path dropped))))
           ((or (member path listed) (ngit-index-lookup entries path)))
           (t (push (vector path ?A (aref c 2) nil (aref c 2)) changes))))))
    ;; Expand untracked directories so a target directory can be diagnosed
    ;; precisely while ignored-only directories remain replaceable.
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dolist (c (append changes (mapcar (lambda (path) (vector path ?D 0 nil 0))
                                       dropped)))
      (let* ((path (aref c 0))
             (st (and (gethash path tracked) (ngit--checkout-leading-clear-p path)
                      (ngit-wt-lstat path))))
        (when (and st (/= (aref c 2) ngit-mode-gitlink)
                   (= (ngit-wt-mode st) ngit-mode-tree))
          (remhash path tracked))))
    ;; --no-overwrite-ignore protects ignored files like any untracked one.
    (let ((ngit--no-excludes ngit--switch-keep-ignored))
      (ngit--walk-untracked
       repo (file-name-as-directory (ngit-repo-toplevel repo)) tracked ""
       (ngit-ignore-global-patterns repo)
       (lambda (path) (push path untracked)) nil t))
    (dolist (path dropped)
      (let ((prefix (concat path "/"))
            (st (and (ngit--checkout-leading-clear-p path) (ngit-wt-lstat path))))
        (when (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)
                   (seq-some (lambda (name) (string-prefix-p prefix name)) untracked))
          (push path dirs))))
    (dolist (c (if index-wins
                   (seq-remove (lambda (c) (and (/= (aref c 4) 0)
                                                (ngit-index-lookup entries (aref c 0))))
                               changes)
                 changes))
      (let ((path (aref c 0)))
        (if (= (aref c 4) 0)
            (when (member path untracked) (push path removed))
          (let* ((prefix (concat path "/"))
                 (descendant (seq-find
                              (lambda (name) (string-prefix-p prefix name))
                              untracked))
                 (st (and descendant (ngit--checkout-leading-clear-p path)
                          (ngit-wt-lstat path))))
            (if (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
                (push path dirs)
              (setq collisions
                    (append (ngit--switch-untracked-conflicts untracked path)
                            collisions)))))))
    (setq collisions
          (append (ngit--gitlink-obstructions
                   repo entries
                   (delq nil (mapcar (lambda (c) (and (/= (aref c 4) 0) (aref c 0)))
                                     changes)))
                  collisions))
    (when (or dirs collisions removed)
      (if (member command '("rebase-start" "rebase-apply-start"))
          (condition-case err
              (ngit--switch-error-paths "checkout" nil collisions removed dirs)
            (ngit-fatal
             (ngit--die-with 1 "%s\nerror: %s detach HEAD" (cadr err)
                             (if (equal command "rebase-apply-start") "Could not" "could not"))))
        (let ((first (car (sort (append dirs collisions removed) #'string<))))
          (cond
           ((member first dirs)
            (ngit--die "error: Updating '%s' would lose untracked files in it" first))
           ((member first collisions)
            (ngit--die "error: Untracked working tree file '%s' would be overwritten by merge." first))
           (t
            (ngit--die "error: Untracked working tree file '%s' would be removed by merge." first))))))))

(defun ngit--reset-uptodate-p (repo index entry)
  "Check unpack-trees' stat contract without refreshing the index first."
  (or (= (ngit-wt-lstat-result (aref entry 0)) -2)
      ;; unpack-trees never finds a gitlink out of date; a recursing
      ;; command asks the submodule itself.
      (= (aref entry 2) ngit-mode-gitlink)
      (let* ((pos (aref entry 4)) (mode (aref entry 2))
             (filemode (ngit-config-bool repo "core.filemode" t))
             (st (and pos (ngit-entry-lstat index entry))))
        ;; The reference Git build does not enable USE_NSEC.  A refresh can
        ;; retain old ctime nanoseconds when every checked stat field agrees.
        (and st (ngit--checkout-leading-clear-p (aref entry 0))
             (let ((wmode (ngit-wt-mode st)))
               (when (or (and (not filemode) (= (logand mode #o170000) #o100000)
                              (= (logand wmode #o170000) #o100000))
                         (and (= mode ngit-mode-symlink) (= wmode #o100644)
                              (not (ngit-config-bool repo "core.symlinks" t)))
                         (and (= mode ngit-mode-gitlink) (= wmode ngit-mode-tree)))
                 (setq wmode mode))
               (and (= wmode mode)
                    (ngit--stat-match-p (aref index 1) pos st)
                    (not (ngit--racily-modified-p repo index entry filemode))))))))

(defun ngit--reset-dirty-child (repo index prefix)
  "Return the first dirty indexed file below PREFIX."
  (let* ((old (aref index 0))
         (i (ngit-index-find old prefix))
         (child nil))
    (while (and (not child) (< i (length old))
                (string-prefix-p prefix (aref (aref old i) 0)))
      (let ((entry (aref old i)))
        (when (and (= (aref entry 3) 0)
                   (not (ngit--reset-uptodate-p repo index entry)))
          (setq child (aref entry 0))))
      (setq i (1+ i)))
    child))

(defun ngit--reset-untracked-errors (repo changes index errors)
  "Record untracked obstructions to CHANGES before changing the work tree."
  (let* ((old (aref index 0)) (untracked nil) (tracked (ngit--tracked-set old))
         (removals (make-hash-table :test 'equal)))
    (dolist (change changes)
      (when (= (aref change 2) 0) (puthash (aref change 0) t removals)))
    (dotimes (i (length old))
      (let* ((entry (aref old i)) (path (aref entry 0))
             (st (and (or (/= (aref entry 3) 0) (gethash path removals))
                      (ngit--checkout-leading-clear-p path) (ngit-wt-lstat path))))
        ;; A submodule that goes away keeps its directory.
        (when (and st (= (ngit-wt-mode st) ngit-mode-tree)
                   (/= (aref entry 2) ngit-mode-gitlink))
          (remhash path tracked))))
    (ngit--walk-untracked
     repo (file-name-as-directory (ngit-repo-toplevel repo))
     tracked "" (ngit-ignore-global-patterns repo)
     (lambda (path) (push path untracked)) nil t)
    (setq untracked (nreverse untracked))
    (dolist (c changes)
      (when (/= (aref c 2) 0)
        (let ((found (ngit--gitlink-obstructions repo old (list (aref c 0)))))
          (when found
            (puthash (aref c 0)
                     (format "Untracked working tree file '%s' would be overwritten by merge."
                             (car found))
                     errors)))))
    (dolist (c changes)
      (let* ((path (aref c 0)) (remove (= (aref c 2) 0))
             (prefix (concat path "/"))
             (descendant (seq-some (lambda (p) (string-prefix-p prefix p)) untracked))
             (collision (seq-find (lambda (p)
                                    (or (equal p path)
                                        (and (not remove)
                                             (string-prefix-p
                                              (concat (string-remove-suffix "/" p) "/") path))))
                                  untracked))
             (dir (and (not remove) (ngit--checkout-leading-clear-p path)
                       (let ((st (ngit-wt-lstat path)))
                         (and st (= (ngit-wt-mode st) ngit-mode-tree))))))
        (unless (gethash path errors)
          (cond
           (descendant
            (let ((child (and dir (ngit--reset-dirty-child repo index prefix))))
              (puthash path (if child
                                (format "Entry '%s' not uptodate. Cannot merge." child)
                              (format "Updating '%s' would lose untracked files in it" path))
                       errors)))
           ((and dir (equal (ngit--reset-original-cwd)
                            (directory-file-name (file-truename (ngit-wt-absolute path)))))
            (puthash path (format "Refusing to remove '%s' since it is the current working directory." path)
                     errors))
           (collision
            (puthash path (format "Untracked working tree file '%s' would be %s by merge."
                                  collision (if remove "removed" "overwritten"))
                     errors))))))))

(defun ngit--reset-preserving (repo tree head-tree rev keep)
  "Reset to TREE with unpack-trees merge/keep safety checks before writes."
  (let* ((index (ngit-read-index repo)) (old (aref index 0))
         (changes (ngit-diff-tree-index repo tree))
         (head-changes (and keep (ngit-diff-trees repo head-tree tree)))
         (head-diff (make-hash-table :test 'equal))
         (replaced-files nil)
         (destinations (make-hash-table :test 'equal))
         (parents (make-hash-table :test 'equal))
         (write-changes nil)
         (errors (make-hash-table :test 'equal))
         (drop (make-hash-table :test 'equal))
         (sparse (ngit-sparse-if-enabled repo))
         (targets nil) (writes nil) (deletes nil)
         (root (ngit-ct-root index)) (i 0))
    ;; The ordinary diff omits ITA additions.  Two-way unpack-trees must
    ;; still verify/remove them, even when both trees lack their paths.
    ;; Fold this into the existing stage cleanup scan to avoid another pass
    ;; over ordinary indexes.
    (let ((added nil) (known nil))
      (while (< i (length old))
        (let ((e (aref old i)))
          (when (/= (aref e 3) 0) (puthash (aref e 0) t drop))
          (when (memq 'ita (aref e 5))
            (unless known
              (setq known (make-hash-table :test 'equal))
              (dolist (c changes) (puthash (aref c 0) t known)))
            (unless (gethash (aref e 0) known)
              (puthash (aref e 0) t known)
              (push (ngit-change (aref e 0) ?A 0 nil (aref e 2) (aref e 1) 'ita) changes)
              (setq added t))))
        (setq i (1+ i)))
      (when added
        (setq changes (sort changes (lambda (a b) (string< (aref a 0) (aref b 0)))))))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (when keep
      (when (or (file-exists-p (expand-file-name "MERGE_HEAD" (ngit-repo-gitdir repo)))
                (seq-some (lambda (e) (/= (aref e 3) 0)) old))
        (ngit--die "fatal: Cannot do a keep reset in the middle of a merge."))
      (dolist (c head-changes)
        (let ((path (aref c 0)))
          (puthash path c head-diff)
          (when (and (= (aref c 4) 0) (/= (aref c 2) 0)
                     (ngit-index-dir-p old (concat path "/")))
            (push (concat path "/") replaced-files)))))
    (setq write-changes (if keep
                            (seq-filter (lambda (c) (gethash (aref c 0) head-diff)) changes)
                          changes))
    (dolist (c write-changes)
      (when (/= (aref c 2) 0)
        (let ((path (aref c 0)) (start 0) (slash nil))
          (puthash path t destinations)
          (while (setq slash (ngit--byte-pos path ?/ start))
            (puthash (substring path 0 slash) t parents)
            (setq start (1+ slash))))))
    (ngit--reset-untracked-errors
     repo (append write-changes
                  (and keep
                       (mapcar (lambda (c)
                                 (vector (aref c 0) (aref c 1)
                                         (aref c 4) (aref c 5) (aref c 2) (aref c 3)))
                               head-changes)))
     index errors)
    (when keep
      (dolist (c head-changes)
        (let* ((path (aref c 0))
               (blocker (and (/= (aref c 4) 0) (string-search "/" path)
                             (car (ngit-worktree-leading-blocker path)))))
          (when (and blocker (ngit-index-lookup old blocker)
                     (not (gethash blocker head-diff)))
            (puthash path (format "Untracked working tree file '%s' would be overwritten by merge."
                                  blocker)
                     errors)))))
    ;; Check even entries that already equal the target: --keep first merges
    ;; HEAD -> target, then resets the remaining staged changes without writing.
    (let ((check (lambda (path current mode bin changed)
                   (when changed
                     (let ((error-kind nil))
                       (cond
                        ((and keep (null current) (/= mode 0)
                              (let ((h (ngit--literal-entry repo head-tree path)))
                                (and h (/= (car h) ngit-mode-tree))))
                         (setq error-kind "would be overwritten by merge. Cannot merge"))
                        ((and keep current
                              (not (ngit--switch-same-entry-p current mode bin))
                              (not (seq-some (lambda (prefix) (string-prefix-p prefix path))
                                             replaced-files))
                              (let ((h (ngit--literal-entry repo head-tree path)))
                                (not (and h (ngit--switch-same-entry-p current (car h) (cdr h))))))
                         (setq error-kind "would be overwritten by merge. Cannot merge"))
                        ((and current (= (aref current 3) 0)
                              (not (ngit--switch-same-entry-p current mode bin))
                              (not (ngit--reset-uptodate-p repo index current)))
                         (setq error-kind "not uptodate. Cannot merge")))
                       (when (and error-kind (not (gethash path errors)))
                         (puthash path (format "Entry '%s' %s." path error-kind) errors)))))))
      (when keep
        (dolist (c head-changes)
          (funcall check (aref c 0) (ngit-index-lookup old (aref c 0)) (aref c 4) (aref c 5) t)))
      (dolist (c changes)
        (let* ((path (aref c 0)) (current (ngit-index-lookup old path))
               (unmerged (and current (/= (aref current 3) 0)))
               ;; Git also removes staged files below a path that HEAD has as a file.
               (replaced (and keep (seq-some (lambda (prefix) (string-prefix-p prefix path))
                                             replaced-files)))
               (write (or unmerged (not keep) replaced (gethash path head-diff)))
               (target (and (/= (aref c 2) 0)
                            (ngit--switch-entry path (aref c 2) (aref c 3) nil))))
          (unless keep (funcall check path current (aref c 2) (aref c 3) t))
          (when keep
            (let ((topology (gethash path parents)) (start 0) (slash nil))
              (while (and (not topology) (setq slash (ngit--byte-pos path ?/ start)))
                (setq topology (gethash (substring path 0 slash) destinations)
                      start (1+ slash)))
              (when (and (or topology replaced) current (not (gethash path errors))
                         (not (ngit--reset-uptodate-p repo index current)))
                (puthash path (format "Entry '%s' not uptodate. Cannot merge." path) errors))))
          (puthash path t drop)
          (when root (ngit-ct-invalidate root path))
          (when target (push target targets))
          (when write
            (if target (push target writes) (when current (push current deletes)))))))
    (let ((first nil))
      (maphash (lambda (path _)
                 (when (or (null first) (string< path first)) (setq first path)))
               errors)
      (when first
        (ngit--die "error: %s\nfatal: Could not reset index file to revision '%s'."
                   (gethash first errors) rev)))
    (let* ((entries (ngit-index-overlay old targets drop))
           (_ (progn (ngit-win-validate-worktree-records old)
                     (ngit-win-validate-worktree-records deletes)
                     (ngit-win-validate-worktree-records writes)
                     (ngit-win-validate-worktree-records entries)))
           (moves (ngit--submodule-plan
                   repo old (mapcar (lambda (e) (aref e 0)) deletes) writes
                   (not keep) nil 'reset rev))
           (lock (ngit-repo-lock repo (ngit-index-file repo)))
           (checked (make-hash-table :test 'eql))
           (ngit--checkout-attr-cache (make-hash-table :test 'equal)))
      (unwind-protect
          (progn
            (aset index 0 entries)
            (ngit--submodule-remove moves)
            (dolist (e deletes) (ngit--unlink-entry repo e))
            (dolist (e writes)
              (let ((fresh (or (and sparse (ngit-sparse-withhold repo index sparse nil e))
                               (ngit-checkout-entry repo e t))))
                (aset entries (ngit-index-find entries (aref e 0)) fresh)))
            (ngit--submodule-update moves)
            (ngit--reset-refresh repo index entries checked t)
            (aset index 8 nil)
            (aset index 9 nil)
            (ngit-commit-lock lock (ngit-index-bytes repo index entries root checked))
            (setq lock nil) (aset repo 6 nil) (aset repo 7 nil)
            (when sparse (ngit-sparse-after repo)))
        (when lock (ngit-unlock lock))))))

(provide 'ngit-worktree-unpack)
