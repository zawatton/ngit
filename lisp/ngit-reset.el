;;; ngit-reset.el --- soft, mixed and hard reset -*- lexical-binding: t; -*-

;;; Commentary:

;; Follow builtin/reset.c's read_from_tree: replace only differing
;; entries, invalidate their cache-tree paths, then refresh the entire
;; index.  Path resets use the same operation without updating refs.

;;; Code:

(declare-function ngit-autostash-finish-merge "ngit-autostash" (repo &optional save))
(require 'ngit-command-paths)
(require 'ngit-branch)
(require 'ngit-commit)
(require 'ngit-checkout)

(defvar ngit-sparse--per-path) ; ngit-sparse

(defun ngit--reset-covered-p (items path)
  (eq (ngit-command-path-class items path nil) 'full))

(defun ngit--reset-invalidate (root replaced path)
  (puthash path t replaced)
  (when root (ngit-ct-invalidate root path)))

(defun ngit--last-slash (path)
  "Position of the last \"/\" in PATH, or nil."
  (let ((i (1- (length path))))
    (while (and (>= i 0) (/= (aref path i) ?/)) (setq i (1- i)))
    (and (>= i 0) i)))

(defun ngit--shared-dir-length (dir name)
  "Length of the longest prefix of DIR (ending in \"/\") that is also a
directory prefix of NAME, its final slash included; 0 when none."
  (let* ((c (compare-strings dir nil nil name nil nil))
         (m (if (eq c t) (length dir) (1- (abs c)))))
    (while (and (> m 0) (/= (aref dir (1- m)) ?/)) (setq m (1- m)))
    m))

(defun ngit--reset-new-components-symlink-p (path start end)
  "Non-nil when a directory of PATH ending between START and END (the
position of its last slash) is a symbolic link."
  (let ((found nil) (slash nil))
    (while (and (not found) (setq slash (ngit--byte-pos path ?/ start)) (<= slash end))
      (let ((st (ngit-wt-lstat (substring path 0 slash))))
        (setq found (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-iflnk))
              start (1+ slash))))
    found))

(defun ngit--reset-leading-symlink-p (path cache)
  "Like has_symlink_leading_path, caching shared directory prefixes."
  (let ((start 0) (slash nil) (found nil))
    (while (and (not found) (setq slash (ngit--byte-pos path ?/ start)))
      (let* ((prefix (substring path 0 slash))
             (kind (gethash prefix cache)))
        (unless kind
          (let ((st (ngit-wt-lstat prefix)))
            (setq kind (if (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-iflnk))
                           'symlink 'other))
            (puthash prefix kind cache)))
        (setq found (eq kind 'symlink) start (1+ slash))))
    found))

(defvar ngit--reset-needs-merge nil
  "Non-nil when a quiet reset still reports unmerged paths.")

(defun ngit--reset-refresh (repo index entries checked quiet &optional candidates report)
  "Refresh ENTRIES, including new entries with zero stat data.
Keep dirty entries' stat data, as read-cache.c refresh_cache_ent does.
If CANDIDATES is a cons, collect unverified paths in its car for a later diff.
REPORT, if non-nil, is called with the status and name of each changed or
unmerged path instead of printing them."
  (let ((raw (aref index 1)) (ts (aref index 4))
        (filemode (ngit-config-bool repo "core.filemode" t))
        (prefixes (make-hash-table :test 'equal))
        ;; Sorted entries share directories: reuse the leading-symlink
        ;; answer while the directory stays the same (11 -> ~2 ms on
        ;; 2,441 entries).
        (dir nil) (dir-leading nil)
        (first t) (i 0) (unmerged nil))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (while (< i (length entries))
      (let* ((e (aref entries i)) (pos (aref e 4)) (mode (aref e 2))
             (valid (or (/= (aref e 3) 0)
                        (memq 'skip-worktree (aref e 5))
                        (and pos (/= 0 (logand (aref raw (+ pos 40 ngit-hash-raw)) #x80)))))
             (skipped valid) (status nil))
        (unless valid
          (let* ((name (aref e 0))
                 (leading
                  (if (and dir (eq t (compare-strings dir nil nil name 0 (length dir)))
                           (not (string-search "/" name (length dir))))
                      dir-leading
                    (let ((slash (ngit--last-slash name)))
                      (setq dir-leading
                            (and slash
                                 (if (and dir (not dir-leading))
                                     ;; The previous directory is clean, so
                                     ;; only the components past the part it
                                     ;; shares with this one need lstat.
                                     (ngit--reset-new-components-symlink-p
                                      name (ngit--shared-dir-length dir name) slash)
                                   (ngit--reset-leading-symlink-p name prefixes)))
                            dir (and slash (substring name 0 (1+ slash))))
                      dir-leading)))
                 (st (unless leading (ngit-entry-lstat index e))))
            (cond
             ;; Fast path for the common clean entry, as in
             ;; `ngit-refresh-entries'.
             ((and st filemode pos (null (aref e 5)) (= (ngit-wt-mode st) mode)
                   (/= mode ngit-mode-gitlink) (ngit--stat-clean-p index e st))
              (setq valid t))
             ((null st)
              (setq status
                    (cond ((or leading
                                 (= (ngit-wt-lstat-result (aref e 0)) -2))
                             "D")
                            ;; A path below a file is not "missing".
                            ((memq 'ita (aref e 5)) "A")
                            (t "M"))))
             (t
              (let ((wmode (ngit-wt-mode st)))
                (when (and (not filemode) (= (logand mode #o170000) #o100000)
                           (= (logand wmode #o170000) #o100000))
                  (setq wmode mode))
                (cond
                 ((memq 'ita (aref e 5)) (setq status "A"))
                 ((= mode ngit-mode-gitlink)
                  (let ((head (and (= wmode ngit-mode-tree)
                                   (ngit--gitlink-head repo (aref e 0)))))
                    (unless (and (= wmode ngit-mode-tree)
                                 (or (null head) (equal head (aref e 1))))
                      (setq status "M"))))
                 ((/= wmode mode)
                  (setq status (if (eq (ngit--type-class mode) (ngit--type-class wmode))
                                   "M" "T")))
                 ((and pos (ngit--stat-match-p raw pos st)
                       (> ts (ngit--be32 raw (+ pos 8))))
                  (setq valid t))
                 ((and pos (/= (ngit--be32 raw (+ pos 36)) 0)
                       (/= (ngit--be32 raw (+ pos 36)) (logand (aref st 2) #xffffffff)))
                  (setq status "M"))
                 ((equal (ngit-hash-blob
                          (prog1 (ngit-wt-content repo (aref e 0) st)
                            (ngit-entry-lstat index e)))
                         (aref e 1))
                  (if (and pos (ngit--stat-match-p raw pos st))
                      (setq valid t)
                    (aset entries i (ngit-make-entry (aref e 0) (aref e 1) mode
                                                    (ngit-wt-stat-block mode) (aref e 5)))))
                 (t (setq status "M"))))))))
        (when (and valid pos) (puthash pos t checked))
        ;; A switch can reuse this scan when displaying local changes.  Flags
        ;; that bypassed refresh and submodules still need diff's full check.
        (when (and candidates (or skipped status (= mode ngit-mode-gitlink)))
          (push (aref e 0) (car candidates)))
        (when report
          (when (and (/= (aref e 3) 0) (not (equal unmerged (aref e 0))))
            (setq unmerged (aref e 0))
            (funcall report "U" unmerged))
          (when status (funcall report status (aref e 0))))
        (when (and ngit--reset-needs-merge (/= (aref e 3) 0)
                   (not (equal unmerged (aref e 0))))
          (setq unmerged (aref e 0))
          (ngit--emit unmerged ": needs merge\n"))
        (when (and (/= (aref e 3) 0) (not quiet) (not report)
                   (not (equal unmerged (aref e 0))))
          (setq unmerged (aref e 0) status "U"))
        (when (and status (not quiet) (not report))
          (when first
            (ngit--emit "Unstaged changes after reset:\n")
            (setq first nil))
          ;; refresh_index prints raw names, without diff's path quoting.
          (ngit--emit status "\t" (aref e 0) "\n")))
      (setq i (1+ i)))))

(defun ngit--reset-index (repo tree paths quiet &optional intent)
  "Reset the index to TREE, limited to PATHS when non-nil.
With INTENT, removed paths stay as intent-to-add entries."
  (let* ((index (ngit-read-index repo)) (old (aref index 0))
         (root (ngit-ct-root index))
         (items (ngit-command-path-items repo paths))
         (changes (ngit-diff-tree-index repo tree))
         (replaced (make-hash-table :test 'equal))
         (checked (make-hash-table :test 'eql))
         (entries nil) (i 0)
         (sparse (ngit-sparse-if-enabled repo)))
    ;; -N adds the intent entries again, in path order with the rest, so
    ;; that they win over an earlier path in their way.
    (when intent
      (let ((seen (make-hash-table :test 'equal)))
        (dolist (c changes) (puthash (aref c 0) t seen))
        (seq-doseq (e old)
          (when (and (memq 'ita (aref e 5)) (not (gethash (aref e 0) seen)))
            (push (vector (aref e 0) nil 0 nil) changes))))
      (setq changes (sort changes (lambda (x y) (string< (aref x 0) (aref y 0))))))
    (dolist (c changes)
      (let ((path (aref c 0)))
        (when (or (not paths) (ngit--reset-covered-p items path))
          (ngit--reset-invalidate root replaced path)
          (unless (and (= (aref c 2) 0) (not intent))
            (let* ((pos (ngit-index-find old path))
                   (e (and (< pos (length old)) (aref old pos)))
                   ;; One whose file is there does not get the bit.
                   (flags (and (if sparse (not (or (ngit-sparse-in-p sparse path)
                                                   (progn (ngit-wt-setup (ngit-repo-toplevel repo))
                                                          (ngit-wt-lstat path))))
                                 (and e (string= (aref e 0) path)
                                      (memq 'skip-worktree (aref e 5))))
                               '(skip-worktree))))
              ;; add_index_entry removes conflicting ancestors and descendants,
              ;; including entries outside the selected pathspec.
              (let ((start 0) (slash nil)
                    (j (ngit-index-find old (concat path "/")))
                    (end (ngit-index-find old (concat path "0"))))
                (while (setq slash (ngit--byte-pos path ?/ start))
                  (let* ((prefix (substring path 0 slash))
                         (p (ngit-index-find old prefix)))
                    (when (and (< p (length old)) (string= (aref (aref old p) 0) prefix))
                      (ngit--reset-invalidate root replaced prefix)))
                  (setq start (1+ slash)))
                (while (< j end)
                  (ngit--reset-invalidate root replaced (aref (aref old j) 0))
                  (setq j (1+ j))))
              ;; Intent-to-add entries go in path order with the others, so
              ;; a later path removes an ancestor added just before it.
              (when intent
                (setq entries (seq-remove
                               (lambda (e) (string-prefix-p (concat (aref e 0) "/") path))
                               entries)))
              (push (if (= (aref c 2) 0)
                        (progn (require 'ngit-add)
                               (ngit--intent-entry repo path #o100644 nil))
                      (ngit-make-entry path (aref c 3) (aref c 2)
                                       (concat (make-string 24 0) (ngit--be32-bytes (aref c 2))
                                               (make-string 12 0)) flags))
                    entries))))))
    (while (< i (length old))
      (let* ((e (aref old i)) (path (aref e 0)))
        (when (and (not intent) (not (gethash path replaced)) (memq 'ita (aref e 5))
                   (or (not paths) (ngit--reset-covered-p items path)))
          (puthash path t replaced)
          (when root (ngit-ct-invalidate root path))))
      (setq i (1+ i)))
    (setq entries (ngit-index-overlay old entries replaced))
    (ngit--reset-refresh repo index entries checked quiet)
    (ngit-write-index repo index entries root checked)))

(declare-function ngit-verify-filename "ngit-cli" (repo arg diagnose failure))
(declare-function ngit-verify-non-filename "ngit-cli" (repo arg))
(declare-function ngit--misspelt-revision "ngit-log" (repo rev))

(defun ngit--reset-hard (repo tree rev &optional force-paths)
  "Merge TREE onto the index and work tree, as oneway_merge does.
FORCE-PATHS identifies paths that a caller's temporary checkout would have changed."
  (let* ((index (ngit-read-index repo)) (old (aref index 0))
         (root (ngit-ct-root index))
         (changes (ngit-diff-tree-index repo tree))
         ;; Before the first write, so that a failure changes nothing.
         (_prefetch (ngit--prefetch-changes repo changes 2))
         (dropped (make-hash-table :test 'equal))
         (targets-by-path (make-hash-table :test 'equal))
         (removed-by-path (make-hash-table :test 'equal))
         (targets nil) (removed nil)
         (entries nil) (stats nil) (i 0)
         (stat-options (vector (ngit-config-bool repo "core.filemode" t)
                               (ngit-config-bool repo "core.symlinks" t)))
         (ngit--checkout-attr-direction 'index-first)
         (ngit--checkout-attr-cache (make-hash-table :test 'equal))
         (ngit--checkout-leading-cache (make-hash-table :test 'equal))
         (checked (make-hash-table :test 'eql))
         (moves nil)
         (sparse (ngit-sparse-if-enabled repo))
         (withheld nil)
         (_ (progn (ngit-win-validate-worktree-records old)
                   (ngit-win-validate-worktree-records changes)
                   (when (ngit-windows-p)
                     (ngit-win-validate-worktree-records (ngit-diff-trees repo nil tree)))))
         (lock (unless (ngit-windows-p) (ngit-repo-lock repo (ngit-index-file repo)))))
    (unwind-protect
        (progn
          (ngit-wt-setup (ngit-repo-toplevel repo))
          ;; ngit-diff-tree-index describes TARGET -> INDEX.  Its old side is
          ;; therefore the reset target.  Overlay only those paths so equal
          ;; cache-tree subtrees never need to be flattened.
          (dolist (c changes)
            (let* ((path (aref c 0))
                   (mode (aref c 2)) (bin (aref c 3))
                   (prev (ngit-index-lookup old path)))
              (puthash path t dropped)
              (when root (ngit-ct-invalidate root path))
              (when (/= mode 0)
                (let ((e (ngit-make-entry
                          path bin mode
                          (concat (make-string 24 0) (ngit--be32-bytes mode)
                                  (make-string 12 0))
                          (and (if sparse (not (or (ngit-sparse-in-p sparse path)
                                                   (and prev (/= (aref prev 3) 0))))
                                 (and prev (memq 'skip-worktree (aref prev 5))))
                               '(skip-worktree)))))
                  (when (and prev (memq 'skip-worktree (aref e 5))
                             (not (memq 'skip-worktree (aref prev 5))))
                    (push prev withheld))
                  (puthash path e targets-by-path)
                  (push e targets)))))
          ;; Tree/index diff deliberately ignores unmerged and intent-to-add
          ;; entries.  Hard reset removes them even when the target is empty.
          (while (< i (length old))
            (let ((e (aref old i)))
              (when (or (/= (aref e 3) 0) (memq 'ita (aref e 5)))
                (puthash (aref e 0) t dropped)
                (when root (ngit-ct-invalidate root (aref e 0)))))
            (setq i (1+ i)))
          (maphash
           (lambda (path _)
             (unless (or (gethash path targets-by-path)
                         (gethash path removed-by-path))
               (let ((e (ngit-index-lookup old path)))
                 (when e
                   (puthash path t removed-by-path)
                   (push e removed)))))
           dropped)
          (setq removed (sort removed #'ngit--entry-less)
                entries (ngit-index-overlay old targets dropped))
          (ngit-win-validate-worktree-records entries)
          (when (ngit-windows-p) (setq lock (ngit-repo-lock repo (ngit-index-file repo))))
          ;; Protected entries still undergo verify_uptodate when the
          ;; target changes them, even with UNPACK_RESET_OVERWRITE_UNTRACKED.
          (let ((raw (aref index 1)) (rejected nil))
            (setq i 0)
            (while (< i (length old))
              (let* ((e (aref old i)) (pos (aref e 4)))
                (when (and pos (gethash (aref e 0) dropped)
                           (/= (aref e 2) ngit-mode-gitlink)
                           (or (memq 'skip-worktree (aref e 5))
                               (/= 0 (logand (aref raw (+ pos 40 ngit-hash-raw)) #x80))))
                  (unless (or (ngit--checkout-stat-clean-p repo index e stat-options)
                              (= (ngit-wt-lstat-result (aref e 0))
                                 -2))
                      (ngit-native-write-stderr
                       (format "error: Entry '%s' not uptodate. Cannot merge.\n" (aref e 0)))
                      (setq rejected t))))
              (setq i (1+ i)))
            (when rejected
              (ngit--die "fatal: Could not reset index file to revision '%s'." rev)))
          (setq moves (ngit--submodule-plan
                       repo old (mapcar (lambda (e) (aref e 0)) removed) targets
                       t t 'reset rev))
          ;; Finish verifying carried entries against the old worktree.
          ;; The reset itself can replace or remove their attribute files.
          (setq i 0)
          (while (< i (length entries))
            (let* ((e (aref entries i)) (pos (aref e 4)))
              (when (and pos (not (memq 'skip-worktree (aref e 5)))
                         (not (and force-paths (gethash (aref e 0) force-paths)))
                         (ngit--checkout-stat-clean-p repo index e stat-options))
                (puthash pos t checked)
                (unless (ngit--checkout-stat-identical-p index e)
                  (push (cons pos (ngit-wt-stat-block (aref e 2))) stats))))
            (setq i (1+ i)))
          (ngit--submodule-remove moves)
          (clrhash ngit--checkout-leading-cache)
          ;; Remove tracked paths first, so file/directory replacements can be
          ;; materialized without removing unrelated untracked siblings.
          ;; As Git, name a changed file outside the checkout that goes away.
          (when sparse
            (dolist (e removed)
              (let ((path (aref e 0)))
                (when (and (= (aref e 3) 0) (not (memq 'skip-worktree (aref e 5)))
                           (not (ngit-sparse-in-p sparse path))
                           (ngit-wt-lstat path)
                           (not (ngit--checkout-stat-clean-p repo index e stat-options)))
                  (ngit-native-write-stderr
                   (format "error: Path '%s' not uptodate; will not remove from working tree.\n"
                           path))))))
          (dolist (e removed) (ngit--unlink-entry repo e t))
          (dolist (e withheld) (ngit--unlink-entry repo e t))
          (aset index 0 entries)
          (aset repo 7 nil)
          (setq i 0)
          (while (< i (length entries))
            (let* ((e (aref entries i)) (pos (aref e 4)))
              (unless (or (memq 'skip-worktree (aref e 5)) (gethash pos checked))
                (let ((fresh (ngit-checkout-entry repo e t)))
                  (if pos
                      (progn
                        ;; Keep the raw flags (including CE_VALID) of unchanged
                        ;; entries while refreshing their stat blocks below.
                        (push (cons pos (aref fresh 6)) stats)
                        (puthash pos t checked))
                    (aset entries i fresh)))))
            (setq i (1+ i)))
          (ngit--submodule-update moves)
          (when stats
            (let ((raw (aref index 1)) (parts nil) (start 0))
              (dolist (patch (nreverse stats))
                (push (substring raw start (car patch)) parts)
                (push (cdr patch) parts)
                (setq start (+ (car patch) 40)))
              (push (substring raw start) parts)
              (aset index 1 (apply #'concat (nreverse parts)))))
          ;; Preserve valid cache-tree subtrees and rebuild only invalidated
          ;; paths.  A missing or previously invalid tree still gets primed.
          (unless root (setq root (ngit-ct-new)))
          (if tree
              (unless (ngit-ct-fully-valid-p root)
                (ngit-ct-update repo root entries))
            (aset root 0 0)
            (aset root 1 (ngit-unhex ngit-hash-empty-tree))
            (aset root 2 nil))
          (aset index 8 nil)
          (aset index 9 nil)
          (ngit-commit-lock lock (ngit-index-bytes repo index entries root checked))
          (setq lock nil)
          (aset repo 6 nil)
          (when sparse (ngit-sparse-after repo)))
      (when lock (ngit-unlock lock)))))



(defun ngit--reset-original-cwd ()
  "Read the inherited process cwd, unaffected by the CLI's Lisp-only -C."
  (if (ngit-windows-p)
      (or (getenv "NGIT_ORIGINAL_CWD") (ngit-win-current-directory))
   (let* ((buffer (ngit-native--buffer 3 4096))
         (address (nl-ffi-memory-address buffer))
         ;; Linux getcwd includes the terminating NUL in its return value.
         (size (syscall-direct 79 address 4096 0 0 0 0)))
    (unless (> size 0)
      (ngit--die "fatal: Unable to read current working directory"))
    (directory-file-name
     (file-truename (decode-coding-string (ptr-read-bytes address (1- size)) 'utf-8))))))

(autoload 'ngit--reset-preserving "ngit-worktree-unpack")

(defun ngit-cmd-reset (repo args)
  (let* ((split (ngit--recurse-args repo args))
         (ngit-submodule-recursing (car split)))
    (catch 'ngit-reset-patch
      (ngit--reset-command repo (cdr split)))))

(defun ngit--reset-command (repo args)
  (let ((mode nil) (quiet nil) (rest nil) (rev "HEAD") (paths nil) (explicit nil) (oid nil)
        (refresh t) (ita nil) (spec (list nil nil)) (patch nil))
    (while args
      (setq args (ngit--short-options args "reset" "qNp" "" nil))
      (let ((a (pop args)))
        (cond
         ((ngit--end-of-options-p a)
          (setq rest (append (nreverse rest) args) explicit t args nil))
         ((string= a "--") (setq rest (append (nreverse rest) (cons a args)) args nil explicit t))
         ((member a '("-q" "--quiet")) (setq quiet t))
         ((member a '("--no-quiet")) (setq quiet nil))
         ((string= a "--refresh") (setq refresh t))
         ((string= a "--no-refresh") (setq refresh nil))
         ((member a '("-N" "--intent-to-add")) (setq ita t))
         ((string= a "--no-intent-to-add") (setq ita nil))
         ((member a '("--soft" "--mixed" "--hard" "--merge" "--keep")) (setq mode a))
         ((member a '("-p" "--patch")) (setq patch t))
         ((string= a "--no-patch") (setq patch nil))
         ((and (string-match-p "\\`--\\(?:no-\\)?pathspec-" a)
               (require 'ngit-cli-options)
               (let ((used (ngit-cli-options--pathspec-option "reset" (cons a args) spec)))
                 (when used (setq args (cdr used)))
                 used)))
         ((and (not (string= a "-")) (string-prefix-p "-" a))
          (require 'ngit-cli-options)
          (or (ngit-cli-options--option-error
               "reset" a "error: reset option '%s' is not supported" a)
              (ngit--die-with 129 "error: reset option '%s' is not supported" a)))
         (t (push a rest)))))
    (unless explicit (setq rest (nreverse rest)))
    (cond
     ((equal (car rest) "--") (setq paths (cdr rest)))
     ((equal (cadr rest) "--") (setq rev (car rest) paths (cddr rest)))
     (rest
      (let ((arg (car rest)))
        (if (setq oid (ngit-rev-try repo arg))
            (progn
              (ngit-verify-non-filename repo arg)
              (setq rev arg paths (cdr rest)))
          (ngit-verify-filename repo arg t
                                (lambda () (ngit--misspelt-revision repo arg)))
          (setq paths rest)))))
    (when (and patch (car spec))
      (ngit--die "fatal: options '--pathspec-from-file' and '--patch' cannot be used together"))
    (when (or (car spec) (cadr spec))
      (require 'ngit-cli-options)
      (setq paths (ngit-cli-options--pathspec-file spec paths)))
    (when (string= rev "@") (setq rev "HEAD"))
    (when (member "" paths)
      (ngit--die "fatal: empty string is not a valid pathspec. please use . instead if you meant to match all paths"))
    (let* ((head (ngit-resolve-ref repo "HEAD"))
           (unborn (and (string= rev "HEAD") (not head)))
           (hex
            (unless unborn
              (setq oid (or oid (ngit-rev-try repo rev)))
              (unless oid
                (ngit--die "fatal: Failed to resolve '%s' as a valid %s."
                           rev (if paths "tree" "revision")))
              (or (if paths (ngit-rev-lookup-tree repo oid)
                    (ngit-rev-lookup-commit repo oid))
                  (ngit--die "fatal: Could not parse object '%s'." rev)))))
      (when (and patch mode)
        (ngit--die "fatal: options '--patch' and '--{hard,mixed,soft}' cannot be used together"))
      (when (and paths (not patch))
        (cond ((equal mode "--soft") (ngit--die "fatal: Cannot do soft reset with paths."))
              ((equal mode "--hard") (ngit--die "fatal: Cannot do hard reset with paths."))
              ((member mode '("--merge" "--keep"))
               (ngit--die "fatal: Cannot do %s reset with paths." (substring mode 2)))
              ((equal mode "--mixed")
               (ngit-native-write-stderr
                "warning: --mixed with paths is deprecated; use 'git reset -- <paths>' instead.\n"))))
      (when patch
        (require 'ngit-patch-mode)
        (throw 'ngit-reset-patch
               (ngit-patch-mode-select repo 'reset rev paths)))
      (when (and ita (not (member mode '(nil "--mixed"))))
        (ngit--die "fatal: the option '-N' requires '--mixed'"))
      (if (equal mode "--soft")
          (when (or (file-exists-p (expand-file-name "MERGE_HEAD" (ngit-repo-gitdir repo)))
                    (seq-some (lambda (e) (/= (aref e 3) 0)) (aref (ngit-read-index repo) 0)))
            (ngit--die "fatal: Cannot do a soft reset in the middle of a merge."))
        (when (ngit-config-bool repo "core.bare" (null (ngit-repo-toplevel repo)))
          (ngit--die (if (equal mode "--hard")
                         "fatal: this operation must be run in a work tree"
                       "fatal: mixed reset is not allowed in a bare repository")))
        (let ((tree (and hex (ngit-unhex (if paths hex (ngit-peel repo hex 'tree)))))
              (ngit-convert-filter-revision (and hex (cons rev hex))))
          (cond ((equal mode "--hard") (ngit--reset-hard repo tree rev))
                ((member mode '("--merge" "--keep"))
                 (require 'ngit-switch)
                 (let ((ngit-sparse--per-path t))
                   (ngit--reset-preserving repo tree (and head (ngit-unhex (ngit-peel repo head 'tree))) rev (equal mode "--keep"))))
                (t (let ((ngit--reset-needs-merge (and quiet refresh)))
                     (ngit--reset-index repo tree paths (or quiet (not refresh)) ita))))))
      (unless (or paths unborn)
        (let* ((action (getenv "GIT_REFLOG_ACTION"))
               (orig (ngit-resolve-ref repo "ORIG_HEAD"))
               (msg (if action (concat action ": updating HEAD")
                      (concat "reset: moving to " rev))))
          (if head
              (ngit--write-ref repo "ORIG_HEAD" head orig
                               (unless (equal head orig)
                                 (concat (or action "reset") ": updating ORIG_HEAD")))
            (when orig (ngit-ref-delete-state repo "ORIG_HEAD")))
          (condition-case err
              (ngit-update-head repo hex head (ngit-ident repo "COMMITTER") msg)
            (ngit-fatal
             (if (string-prefix-p "fatal: Unable to create" (cadr err))
                 (ngit--die-with 1 "error: update_ref failed for ref 'HEAD': cannot lock ref 'HEAD': %s"
                                 (substring (cadr err) 7))
               (signal (car err) (cdr err)))))))
      (unless paths
        (dolist (name '("CHERRY_PICK_HEAD" "REVERT_HEAD"))
          (when (ngit-read-ref repo name) (ngit-ref-delete-state repo name)))
        (ngit-ref-delete-state repo "AUTO_MERGE")
        (dolist (name '("MERGE_HEAD" "MERGE_RR" "MERGE_MSG" "MERGE_MODE"
                        "SQUASH_MSG"))
          (let ((file (expand-file-name name (ngit-repo-gitdir repo))))
            (when (file-exists-p file) (ngit-delete-file file))))
        (ngit-ref-delete-state repo "AUTO_MERGE"))
      (when (and (equal mode "--hard") hex (not quiet))
        (let ((subject (ngit--subject-of repo hex)))
          (ngit--emit "HEAD is now at " (ngit-abbrev repo hex)
                      (if (string= subject "") "" (concat " " (decode-coding-string subject 'utf-8)))
                      "\n")))
      (when (and (not paths)
                 (file-exists-p (expand-file-name "MERGE_AUTOSTASH" (ngit-repo-gitdir repo))))
        (require 'ngit-autostash)
        (ngit-autostash-finish-merge repo t))
      0)))

(provide 'ngit-reset)

;;; ngit-reset.el ends here
