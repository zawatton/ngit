;;; ngit-restore.el --- restore index and work-tree paths -*- lexical-binding: t; -*-

;;; Commentary:

;; Restore is checkout_paths with restore's non-overlay defaults.  A source
;; tree patches only the selected index runs, while the index-to-work-tree
;; form writes refreshed stat data back to the index.

;;; Code:

(defvar ngit--submodule-failed)
(require 'ngit-checkout)

(defun ngit--restore-parse (repo args)
  "Return (TREE SOURCE STAGED WORKTREE QUIET PATHS) for restore ARGS."
  (let ((source nil) (staged nil) (worktree nil) (selected nil)
        (quiet nil) (paths nil) (unmerged-options nil) (overlay nil)
        (skip-bits nil) (ignore-unmerged nil) (spec (list nil nil))
        (patch nil))
    (while args
      (setq args (ngit--short-options args "restore" "qSWp" "s" nil))
      (let ((a (pop args)))
        (cond
         ((ngit--option-stop-p a) (setq paths (append (reverse args) paths) args nil))
         ((member a '("-q" "--quiet")) (setq quiet t))
         ((string= a "--no-quiet") (setq quiet nil))
         ((member a '("--progress" "--no-progress")) nil)
         ((member a '("-p" "--patch")) (setq patch t))
         ((string= a "--no-patch") (setq patch nil))
         ((string= a "--overlay") (setq overlay t))
         ((string= a "--no-overlay") (setq overlay nil))
         ((string= a "--ignore-unmerged") (setq ignore-unmerged t))
         ((string= a "--no-ignore-unmerged") (setq ignore-unmerged nil))
         ((string= a "--ignore-skip-worktree-bits") (setq skip-bits t))
         ((string= a "--no-ignore-skip-worktree-bits") (setq skip-bits nil))
         ((string= a "--no-source") (setq source nil))
         ((member a '("--no-staged" "--no-worktree"))
          (unless selected (setq staged nil worktree nil selected t))
          (if (string= a "--no-staged") (setq staged nil) (setq worktree nil)))
         ((and (string-match-p "\\`--\\(?:no-\\)?pathspec-" a)
               (require 'ngit-cli-options)
               (let ((used (ngit-cli-options--pathspec-option "restore" (cons a args) spec)))
                 (when used (setq args (cdr used)))
                 used)))
         ((member a '("-S" "--staged"))
          (unless selected (setq staged nil worktree nil selected t))
          (setq staged t))
         ((member a '("-W" "--worktree"))
          (unless selected (setq staged nil worktree nil selected t))
          (setq worktree t))
         ((member a '("-SW" "-WS"))
          (setq selected t staged t worktree t))
         ((member a '("-s" "--source"))
          (unless args
            (require 'ngit-cli-options)
            (ngit-cli-options--missing-option-value "restore" a))
          (setq source (pop args)))
         ((string-prefix-p "--source=" a) (setq source (substring a 9)))
         ((and (string-prefix-p "--conflict=" a)
               (not (member (substring a 11) '("merge" "diff3" "zdiff3"))))
          (ngit--die-with 129 "error: unknown conflict style '%s'" (substring a 11)))
         ((or (member a '("--ours" "--theirs" "-2" "-3" "-m" "--merge")) (string-prefix-p "--conflict=" a))
          (push a unmerged-options))
         ((string-prefix-p "-" a)
          (require 'ngit-cli-options)
          (or (ngit-cli-options--option-error "restore" a "error: unknown option `%s'" a)
              (ngit--die-with 129 "error: unknown option `%s'" a)))
         (t (push a paths)))))
    (setq paths (nreverse paths))
    (when (and patch overlay)
      (ngit--die "fatal: options '-p' and '--overlay' cannot be used together"))
    (when (and patch (car spec))
      (ngit--die "fatal: options '--pathspec-from-file' and '--patch' cannot be used together"))
    (when (and patch unmerged-options)
      (ngit--die "ngit: restore: --patch with %s is not supported" (car unmerged-options)))
    (when (or (car spec) (cadr spec))
      (require 'ngit-cli-options)
      (setq paths (ngit-cli-options--pathspec-file spec paths)))
    (unless selected (setq worktree t))
    (when (and staged (null source)) (setq source "HEAD"))
    (when (member "" paths)
      (ngit--die
       "fatal: empty string is not a valid pathspec. please use . instead if you meant to match all paths"))
    (let ((tree nil))
      (when source
        (let ((hex (or (ngit-rev-try-merge-base repo source)
                       (ngit--die "fatal: could not resolve %s" source))))
          (setq tree
                (ngit-unhex
                 (or (ngit-rev-lookup-tree repo hex)
                     (ngit--die "fatal: unable to read tree (%s)" hex))))))
      (unless (or paths patch)
        (ngit--die "fatal: you must specify path(s) to restore"))
      (when (and (seq-some (lambda (a) (member a '("--ours" "--theirs" "-2" "-3"))) unmerged-options)
                 (seq-some (lambda (a) (or (member a '("-m" "--merge"))
                                           (string-prefix-p "--conflict=" a)))
                           unmerged-options))
        (ngit--die "fatal: git checkout: --ours/--theirs, --force and --merge are incompatible when\nchecking out of the index."))
      (when (and ignore-unmerged
                 (seq-some (lambda (a) (or (member a '("-m" "--merge"))
                                           (string-prefix-p "--conflict=" a)))
                           unmerged-options))
        (ngit--die "fatal: options '--ignore-unmerged' and '-m' cannot be used together"))
      (unless (or staged worktree)
        (ngit--die "fatal: neither '--staged' or '--worktree' is specified"))
      (when (and unmerged-options staged)
        (ngit--die (if (seq-some (lambda (a) (member a '("--ours" "--theirs" "-2" "-3"))) unmerged-options)
                       "fatal: '--ours' or '--theirs' cannot be used with --staged"
                     "fatal: '--merge' or '--conflict' cannot be used with --staged")))
      (when (and unmerged-options source)
        (ngit--die "fatal: '--merge', '--ours', or '--theirs' cannot be used when checking out of a tree"))
      (list tree source staged worktree quiet paths (nreverse unmerged-options)
            overlay ignore-unmerged skip-bits patch))))

(defun ngit--restore-index-targets (entries items matched)
  "Return selected stage-zero ENTRIES, using direct ranges for literals."
  (let ((out nil) (seen (make-hash-table :test 'equal)))
    (let ((emit
           (lambda (e)
             (let ((path (aref e 0)))
               (when (and (= (aref e 3) 0)
                          (or ngit--checkout-skip-bits-ignored
                              (not (memq 'skip-worktree (aref e 5)))))
                 (ngit--checkout-item-matches items path matched)
                 (unless (gethash path seen)
                   (puthash path t seen)
                   (push e out)))))))
      (if (seq-some #'cdr items)
          (let ((i 0))
            (while (< i (length entries))
              (let ((e (aref entries i)))
                (when (ngit--checkout-match-p items (aref e 0))
                  (funcall emit e)))
              (setq i (1+ i))))
        (dolist (item items)
          (let* ((path (car item))
                 (lo (if (string= path "") 0 (ngit-index-find entries path)))
                 (hi (if (string= path "") (length entries)
                       (ngit-index-find entries (concat path "0"))))
                 (i lo))
            ;; The half-open [PATH, PATH0) range contains PATH and PATH/...
            ;; without examining unrelated index entries.
            (while (< i hi)
              (let ((e (aref entries i)))
                (when (ngit--item-covers-p path (aref e 0))
                  (funcall emit e)))
              (setq i (1+ i)))))))
    (sort out #'ngit--entry-less)))

(defun ngit--restore-preserve-same (old targets)
  "Use OLD entry vectors for TARGETS whose object and mode are unchanged."
  (let ((out nil))
    (dolist (target targets)
      (let ((e (ngit-index-lookup old (aref target 0))))
        (push (if (and e (= (aref e 3) 0) (not (memq 'ita (aref e 5)))
                       (= (aref e 2) (aref target 2))
                       (equal (aref e 1) (aref target 1)))
                  e target)
              out)))
    (nreverse out)))

(defun ngit--restore-report-misses (paths matched)
  "Report all unmatched PATHS like report_path_error."
  (let ((i 0) (miss nil))
    (dolist (path paths)
      (unless (aref matched i)
        (ngit-native-write-stderr
         (format "error: pathspec '%s' did not match any file(s) known to git\n" path))
        (setq miss t))
      (setq i (1+ i)))
    miss))

(defun ngit--restore-drop-set (selected targets)
  "Return selected index paths absent from TARGETS."
  (let ((keep (make-hash-table :test 'equal))
        (drop (make-hash-table :test 'equal)))
    (dolist (e targets) (puthash (aref e 0) t keep))
    (dolist (e selected)
      (unless (gethash (aref e 0) keep) (puthash (aref e 0) t drop)))
    drop))

(defun ngit--restore-add-removed (entry removed seen)
  (let ((path (aref entry 0)))
    (unless (gethash path seen)
      (puthash path t seen)
      (setcar removed (cons entry (car removed))))))

(defun ngit--restore-worktree (repo index old entries targets removed write-index root)
  "Install TARGETS and REMOVED in the work tree, optionally writing ENTRIES."
  (let* ((removed (ngit--keep-displaced removed targets))
        (checked (make-hash-table :test 'eql))
        (updates nil)
        (moves (ngit--submodule-plan
                repo old (mapcar (lambda (e) (aref e 0)) removed) targets
                nil t 'path))
        (ngit--checkout-attr-cache (make-hash-table :test 'equal)))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (ngit--submodule-remove moves)
    (let ((warn (lambda (path)
                  (not (seq-some (lambda (e)
                                   (let ((target (aref e 0)))
                                     (or (ngit--item-covers-p path target)
                                         (ngit--item-covers-p target path))))
                                 targets)))))
      (dolist (e (sort removed #'ngit--entry-less)) (ngit--unlink-entry repo e warn)))
    (when write-index
      (aset index 0 entries)
      (aset repo 7 nil))
    (dolist (target targets)
      (let* ((name (aref target 0))
             (old-pos (ngit-index-find old name))
             (old-e (and (< old-pos (length old)) (aref old old-pos)))
             (same (and old-e (= (aref old-e 3) 0)
                        (not (memq 'ita (aref old-e 5)))
                        (string= (aref old-e 0) name)
                        (= (aref old-e 2) (aref target 2))
                        (equal (aref old-e 1) (aref target 1))))
             (stat-clean (and same (ngit--checkout-stat-clean-p repo index old-e)))
             (fresh (if stat-clean
                        (ngit-make-entry name (aref target 1) (aref target 2)
                                         (ngit-wt-stat-block (aref target 2))
                                         (aref target 5))
                      (ngit-checkout-entry repo target t))))
        (when write-index
          (let ((pos (ngit-index-find entries name)))
            (if (and same (aref old-e 4))
                (progn
                  (push (cons (aref old-e 4) (aref fresh 6)) updates)
                  (puthash (aref old-e 4) t checked)
                  (aset entries pos old-e))
              (aset entries pos fresh))))))
    (when write-index (ngit--checkout-update-index-stat index updates))
    (ngit--submodule-update moves)
    checked))

(defun ngit-cmd-restore (repo args)
  (catch 'ngit-restore-done
  (let* ((split (ngit--recurse-args repo args))
         (ngit-submodule-recursing (car split))
         (parsed (ngit--restore-parse repo (cdr split)))
         (overlay (nth 7 parsed))
         (ignore-unmerged (nth 8 parsed))
         (ngit--checkout-skip-bits-ignored (nth 9 parsed))
         (tree (nth 0 parsed)) (staged (nth 2 parsed))
         (ngit-convert-filter-revision (and tree (cons (nth 1 parsed) nil)))
         (worktree (nth 3 parsed)) (paths (nth 5 parsed))
         (_ (when (nth 10 parsed)
              (require 'ngit-patch-mode)
              (throw 'ngit-restore-done
                     (ngit-patch-mode-select
                      repo
                      (cond ((and staged worktree) 'checkout)
                            (staged 'reset)
                            (t 'worktree))
                      (cond ((not tree) nil)
                            ((equal (nth 1 parsed) "HEAD") "HEAD")
                            (t (ngit-hex tree)))
                      paths))))
         (_ (when (and (not tree) (not staged)
                       (nth 6 parsed))
              (let ((ngit--checkout-as-restore t))
                (ngit--checkout-path-command
               repo (append '("-q") (nth 6 parsed)
                            (list (if overlay "--overlay" "--no-overlay"))
                            '("--") paths)))
              (throw 'ngit-restore-done 0)))
         (magic (ngit-pathspec-magic-p (ngit-pathspec-items repo paths)))
         (expanded (ngit-pathspec-write-items repo paths t tree))
         ;; The source is read by plain matching; the work tree is written, and
         ;; paths the source lacks are dropped, in one pass over the index.
         (ordered (and magic
                       (let ((table (make-hash-table :test 'equal)))
                         (dolist (path ngit-pathspec-ordered table) (puthash path t table)))))
         (_ (when (and magic (not tree)) (setq expanded ngit-pathspec-ordered)))
         (items (mapcar (lambda (path) (if magic (cons path nil) (ngit--ps-item path))) expanded))
         (paths (if magic expanded paths))
         (matched (make-vector (length items) nil))
         (lock (ngit-repo-lock repo (ngit-index-file repo))))
    (unwind-protect
        (let* ((index (ngit-read-index repo)) (old (aref index 0))
               ;; In overlay mode only the source's own paths match.
               (source-only (and tree overlay))
               (selected (ngit--restore-index-targets
                          old items (if source-only (make-vector (length items) nil) matched)))
               (targets (if tree
                            (ngit--checkout-source-entries repo tree items matched)
                          selected))
               (unmerged nil))
          ;; Reading a source tree replaces stages only for paths it contains.
          (dolist (entry (aref index 9))
            (let ((name (aref entry 0)))
              (when (and (not source-only) (not (memq 'skip-worktree (aref entry 5)))
                         (ngit--checkout-match-p items name)
                         (not (seq-find (lambda (target) (equal (aref target 0) name)) targets)))
                (ngit--checkout-item-matches items name matched)
                (push name unmerged))))
          (when ordered
            (setq selected (seq-filter (lambda (e) (gethash (aref e 0) ordered)) selected)))
          (when (ngit--restore-report-misses paths matched)
            (throw 'ngit-restore-done 1))
          (when unmerged
            (dolist (name (delete-dups (nreverse unmerged)))
              (ngit-native-write-stderr
               (format (if ignore-unmerged "warning: path '%s' is unmerged\n"
                         "error: path '%s' is unmerged\n")
                       name)))
            (unless ignore-unmerged (throw 'ngit-restore-done 1)))
          (progn
            (setq targets (ngit--restore-preserve-same old targets))
            ;; Tree entries have no index stat block.  Stage-only restores
            ;; still need their mode in the otherwise-zero stat template.
            (dolist (e targets)
              (unless (aref e 4)
                (aset e 6 (concat (make-string 24 0)
                                  (ngit--be32-bytes (aref e 2))
                                  (make-string 12 0)))))
            (let* ((drop (and tree (not overlay) (ngit--restore-drop-set selected targets)))
                   ;; Default index-to-work-tree restore also commits fresh
                   ;; stat data, and must retain the existing cache-tree.
                   (root (and (or staged (and worktree (null tree)))
                              (ngit-ct-root index)))
                   (removed-box (list nil))
                   (removed-seen (make-hash-table :test 'equal))
                   (entries
                    (if staged
                        (ngit-index-overlay
                         old targets drop
                         (lambda (e)
                           (ngit--restore-add-removed e removed-box removed-seen)))
                      old)))
              (when drop
                (dolist (e selected)
                  (when (gethash (aref e 0) drop)
                    (when root (ngit-ct-invalidate root (aref e 0)))
                    (when worktree
                      (ngit--restore-add-removed e removed-box removed-seen)))))
              (when staged
                (dolist (e targets)
                  (let ((old-e (ngit-index-lookup old (aref e 0))))
                    (unless (eq e old-e)
                      (when root (ngit-ct-invalidate root (aref e 0)))))))
              ;; Work-tree-only source restores still need topology removals,
              ;; but their temporary overlay must never reach the index.
              (when (and worktree tree (not staged))
                (ngit-index-overlay
                 old targets nil
                 (lambda (e)
                   (ngit--restore-add-removed e removed-box removed-seen))))
              (let ((checked
                     (and worktree
                          (ngit--restore-worktree
                           repo index old entries
                           (if ordered
                               (seq-filter (lambda (e) (gethash (aref e 0) ordered)) targets)
                             targets)
                           (car removed-box)
                           (or staged (null tree)) root))))
                (when (or staged (and worktree (null tree)))
                  (ngit-commit-lock lock
                                    (ngit-index-bytes repo index entries root checked))
                  (setq lock nil)
                  (aset repo 6 nil))
                (if ngit--submodule-failed 255 0)))))
      (when lock (ngit-unlock lock))))))

(provide 'ngit-restore)

;;; ngit-restore.el ends here
