;;; ngit-sparse.el --- sparse checkout matching and application -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded only when core.sparseCheckout is set.  A matcher answers whether a
;; path belongs in the work tree; `ngit-sparse-settle' brings an index and
;; its work tree in line with a matcher, as unpack-trees does.
;;
;; A matcher is [CONE FULL PARENTS RECURSIVE COMPILED].  In cone mode PARENTS
;; holds directories whose immediate files are included and RECURSIVE those
;; included with everything below.  Otherwise COMPILED is an ignore-style
;; pattern list.

;;; Code:

(require 'ngit-match)
(require 'ngit-reset) ; ngit--last-slash
(require 'ngit-checkout)
(require 'ngit-write)
(declare-function ngit--last-slash "ngit-paths")
(declare-function ngit-quote-path "ngit-cli")

(declare-function ngit--switch-worktree-clean-p "ngit-switch")
(autoload 'ngit--switch-worktree-clean-p "ngit-switch")

(defvar ngit-sparse--withheld nil
  "Paths that the running command kept out of the work tree.")

(defvar ngit-sparse--replaying nil
  "Non-nil while a refused merge puts the saved changes back.
Nothing the stash holds is kept against the patterns then, and a modified
file left there is not reported.")

(defvar ngit-sparse--per-path nil
  "Non-nil when modified files are reported one by one, as git does.
That is for reset --merge and --keep, read-tree and the abort of a merge.")

(defvar ngit-sparse--unmerged nil
  "Paths that were unmerged in an index this command read.
git does not take these out of the work tree when it resolves them.")

(defun ngit-sparse--was-unmerged-p (path)
  (and ngit-sparse--unmerged (gethash path ngit-sparse--unmerged)))

(defvar ngit-sparse--kept-out nil
  "What `ngit-sparse--withheld' held when the patterns were last applied.
git's report after a checkout does not look at those files.")

(defun ngit-sparse-file (repo)
  (expand-file-name "info/sparse-checkout" (ngit-repo-gitdir repo)))

(defun ngit-sparse-unescape (s)
  (if (not (string-search "\\" s)) s
    (let ((i 0) (n (length s)) (out nil))
      (while (< i n)
        (when (and (= (aref s i) ?\\) (< (1+ i) n)) (setq i (1+ i)))
        (push (substring s i (1+ i)) out)
        (setq i (1+ i)))
      (apply #'concat (nreverse out)))))

(defun ngit-sparse--glob-p (s)
  "Non-nil when S holds an unescaped wildcard."
  (let ((i 0) (n (length s)) (found nil))
    (while (and (< i n) (not found))
      (cond ((= (aref s i) ?\\) (setq i (+ i 2)))
            ((memq (aref s i) '(?* ?? ?\[)) (setq found t))
            (t (setq i (1+ i)))))
    found))

(defun ngit-sparse-lines (text)
  "Return the pattern lines of TEXT, without comments and blank lines."
  (let ((out nil))
    (dolist (line (split-string text "\n"))
      (when (string-suffix-p "\r" line) (setq line (substring line 0 -1)))
      (unless (or (string= line "") (= (aref line 0) ?#))
        (push (ngit--trim-trailing-spaces line) out)))
    (nreverse out)))

(defun ngit-sparse--cone (lines)
  "Return a cone matcher for LINES, or nil after warning when LINES are not one."
  (let ((full nil) (parents (make-hash-table :test 'equal))
        (recursive (make-hash-table :test 'equal)) (bad nil))
    (while (and lines (not bad))
      (let* ((line (car lines))
             (negative (string-prefix-p "!" line))
             (body (if negative (substring line 1) line)))
        (cond
         ((equal line "/*") (setq full t))
         ((equal line "!/*/") (setq full nil))
         ((and negative (string-prefix-p "/" body) (string-suffix-p "/*/" body)
               (not (ngit-sparse--glob-p (substring body 0 -3))))
          (let ((dir (ngit-sparse-unescape (substring body 1 -3))))
            (if (not (gethash dir recursive))
                (setq bad (cons "unrecognized negative pattern" line))
              (remhash dir recursive)
              (puthash dir t parents))))
         ((and (not negative) (> (length body) 2)
               (string-prefix-p "/" body) (string-suffix-p "/" body)
               (not (ngit-sparse--glob-p body)))
          (let ((dir (ngit-sparse-unescape (substring body 1 -1))))
            (if (gethash dir parents)
                (setq bad (cons "unrecognized pattern" line))
              (puthash dir t recursive))))
         (t (setq bad (cons (if negative "unrecognized negative pattern"
                              "unrecognized pattern")
                            line)))))
      (setq lines (cdr lines)))
    (if (not bad)
        (vector t full parents recursive nil)
      (ngit-native-write-stderr
       (format "warning: %s: '%s'\nwarning: disabling cone pattern matching\n"
               (car bad) (cdr bad)))
      nil)))

(defun ngit-sparse-compile (lines cone)
  "Return a matcher for pattern LINES, trying cone matching when CONE."
  (or (and cone (ngit-sparse--cone lines))
      (vector nil nil nil nil
              (ngit-compile-ignore
               (let ((pats nil))
                 (dolist (line lines pats)
                   (push (ngit-parse-pattern line "") pats)))))))

(defun ngit-sparse-load (repo)
  "Return the matcher of REPO's sparse-checkout file, or nil without one."
  (let ((file (ngit-sparse-file repo)))
    (and (file-exists-p file)
         (ngit-sparse-compile (ngit-sparse-lines (ngit--read-file file))
                              (ngit-config-bool repo "core.sparseCheckoutCone" nil)))))

(defun ngit-sparse-in-p (m path)
  "Non-nil when the file PATH belongs in the checkout described by M."
  (cond
   ((null m) t)
   ((aref m 0)
    (or (aref m 1)
        (let ((slash (ngit--last-slash path)))
          (or (not slash)
              (let ((dir (substring path 0 slash)))
                (or (gethash dir (aref m 2))
                    (ngit-sparse--below-p (aref m 3) dir)))))))
   (t
    (let ((end (length path)) (dir nil) (match nil) (more t))
      (while (and more (not match))
        (let* ((name (substring path 0 end))
               (slash (ngit--last-slash name)))
          (setq match (ngit--compiled-match (aref m 4) name (if slash (1+ slash) 0) dir)
                dir t more (and slash t) end slash)))
      (and match (not (memq 'negative (aref match 1))))))))

(defun ngit-sparse--below-p (set dir)
  "Non-nil when DIR or one of its ancestors is in SET."
  (let ((found nil))
    (while (and dir (not (setq found (gethash dir set))))
      (let ((slash (ngit--last-slash dir)))
        (setq dir (and slash (substring dir 0 slash)))))
    found))

(defun ngit-sparse-matcher (repo)
  "Return REPO's matcher when the checkout is sparse, else nil."
  (and (ngit-config-bool repo "core.sparseCheckout" nil)
       (ngit-sparse-load repo)))

;;;; Index entries

(defun ngit-sparse-flags (index entry)
  "Return ENTRY's flags, including assume-unchanged from the raw INDEX."
  (let ((pos (aref entry 4)) (flags (copy-sequence (aref entry 5))))
    (when (and pos (>= (aref (aref index 1) (+ pos 40 ngit-hash-raw)) 128))
      (push 'assume-unchanged flags))
    flags))

(defun ngit-sparse-mark-entry (index entry skip)
  "Return ENTRY with skip-worktree set according to SKIP."
  (if (eq (and (memq 'skip-worktree (aref entry 5)) t) (and skip t))
      entry
    (let* ((pos (aref entry 4))
           (flags (ngit-sparse-flags index entry)))
      (setq flags (if skip (cons 'skip-worktree flags) (delq 'skip-worktree flags)))
      (vector (aref entry 0) (aref entry 1) (aref entry 2) (aref entry 3) nil flags
              (if pos (substring (aref index 1) pos (+ pos 40)) (aref entry 6))))))

(defvar ngit-sparse-expanded-here nil
  "Non-nil once this command expanded a sparse index because a file was there.
Git keeps the index expanded for the rest of the command.")

(defun ngit-sparse-clear-present (repo index)
  "Drop skip-worktree from INDEX entries whose file exists, as git does."
  (let ((entries (aref index 0)) (copy nil) (cache nil))
    (dolist (e (aref index 9))
      (unless ngit-sparse--unmerged
        (setq ngit-sparse--unmerged (make-hash-table :test 'equal)))
      (puthash (aref e 0) t ngit-sparse--unmerged))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dotimes (i (length entries))
      (let ((e (aref entries i)))
        (when (memq 'skip-worktree (aref e 5))
          (let* ((path (aref e 0))
                 (slash (ngit--last-slash path))
                 (dir (and slash (substring path 0 slash)))
                 (seen (and dir (equal dir (car cache)))))
            ;; Sparse entries cluster in missing directories: test each once.
            (when (and dir (not seen))
              (setq cache (cons dir (ngit-wt-lstat dir))))
            (when (and (or (not dir) (cdr cache)) (ngit-wt-lstat path))
              (unless copy (setq copy (copy-sequence entries)))
              (aset copy i (ngit-sparse-mark-entry index e nil)))))))
    (when copy
      (aset index 0 copy)
      ;; Git expands a sparse index for good when such a file is there.
      (when (> (length index) 11)
        (ngit-index-put index :expanded t)
        (when (plist-get (ngit-index-extra index) :trees)
          (setq ngit-sparse-expanded-here t))))
    index))

;;;; Sparse index

(defun ngit-sparse-expand (repo index)
  "Replace the directory entries of a sparse INDEX by the files below them.
Every write of the result is a full index; the cache tree, whose counts
describe the sparse form, is dropped."
  (require 'ngit-changes)
  (let ((out nil)
        ;; Directory name to (TREE . ENTRIES), for writing it collapsed again.
        (trees (make-hash-table :test 'equal)))
    (dolist (e (append (aref index 0) nil))
      (if (/= (aref e 2) ngit-mode-tree)
          (push e out)
       (let ((before out))
        (ngit--flatten-tree
         repo (aref e 1) (aref e 0)
         (lambda (path mode bin)
           (push (vector path bin mode 0 nil (list 'skip-worktree)
                         (concat (make-string 24 0) (ngit--be32-bytes mode)
                                 (make-string 12 0)))
                 out)))
        (let ((files nil) (at out))
          (while (not (eq at before))
            (push (pop at) files))
          (puthash (aref e 0) (cons (aref e 1) files) trees)))))
    (ngit-index-put index :trees trees)
    (aset index 0 (vconcat (sort out #'ngit--entry-less)))
    (aset index 3 nil)
    (aset index 7 nil)))

;;;; Writing a sparse index

(declare-function ngit--ct-update "ngit-write"
                  (repo node entries lo hi base omit-paths))
(declare-function ngit--ct-sub "ngit-write" (node name create))
(declare-function ngit-ct-new "ngit-write" ())
(declare-function ngit-ct-update "ngit-write" (repo root entries &optional omit-paths))
(declare-function ngit-index-extra "ngit-index" (index))

(defun ngit-sparse--collapsible-p (entries lo hi)
  (let ((ok t))
    (while (and ok (< lo hi))
      (let ((e (aref entries lo)))
        (setq ok (and (= (aref e 3) 0) (/= (aref e 2) ngit-mode-gitlink)
                      (memq 'skip-worktree (aref e 5)))
              lo (1+ lo))))
    ok))

(defun ngit-sparse--tree (repo index entries lo hi dir)
  "Return the tree object of directory DIR, whose ENTRIES run from LO to HI."
  (let* ((trees (plist-get (ngit-index-extra index) :trees))
         (known (and trees (gethash dir trees)))
         (files (cdr known))
         (i lo))
    (while (and files (< i hi) (eq (car files) (aref entries i)))
      (setq files (cdr files) i (1+ i)))
    (if (and known (null files) (= i hi))
        (car known)
      (let ((node (ngit-ct-new)))
        (ngit--ct-update repo node entries lo (length entries) dir nil)
        (aref node 1)))))

(defun ngit-sparse-collapse (repo index entries)
  "Return (ENTRIES . CACHE-TREE) of the sparse form of ENTRIES, or nil.
CACHE-TREE is nil when no directory was collapsed.
Nil means the index stays full: the checkout is not a cone, there are
unmerged paths, or no directory lies wholly outside it."
  (let ((m (and (ngit-config-bool repo "core.sparseCheckout" nil)
                (ngit-config-bool repo "core.sparseCheckoutCone" nil)
                (ngit-sparse-load repo)))
        (n (length entries)) (i 0) (unmerged nil))
    (while (and (< i n) (not unmerged))
      (setq unmerged (> (aref (aref entries i) 3) 0) i (1+ i)))
    (when (and m (aref m 0) (not (aref m 1)) (not unmerged))
      (let ((out nil) (dirs nil) (seen (make-hash-table :test 'equal)))
        (setq i 0)
        (while (< i n)
          (let* ((e (aref entries i))
                 (name (aref e 0))
                 (start 0) (slash nil) (done nil))
            ;; Find the outermost directory of NAME to collapse.
            (while (and (not done) (setq slash (ngit--byte-pos name ?/ start)))
              (let ((dir (substring name 0 (1+ slash))))
                (unless (gethash dir seen)
                  (puthash dir t seen)
                  ;; NAME equal to DIR is a directory entry already.
                  (unless (or (string= name dir)
                              (ngit-sparse-in-p m (concat dir "x")))
                    (let ((end (ngit-index-find entries (concat (substring dir 0 -1) "0"))))
                      (when (ngit-sparse--collapsible-p entries i end)
                        (let ((tree (ngit-sparse--tree repo index entries i end dir)))
                          (push (vector dir tree ngit-mode-tree 0 nil (list 'skip-worktree)
                                        (concat (make-string 24 0)
                                                (ngit--be32-bytes ngit-mode-tree)
                                                (make-string 12 0)))
                                out)
                          (push (cons dir tree) dirs)
                          (setq done t i end)))))))
              (setq start (1+ slash)))
            (unless done
              (push e out)
              (setq i (1+ i)))))
        (if (not dirs)
            ;; Git marks the index sparse even with nothing to collapse.
            (list entries)
          (let ((root (ngit-ct-new))
                (new (vconcat (nreverse out))))
            (dolist (d dirs)
              (let ((node root))
                (dolist (part (split-string (car d) "/" t))
                  (setq node (ngit--ct-sub node part t)))
                (aset node 0 1)
                (aset node 1 (cdr d))))
            (ngit-ct-update repo root new)
            (cons new root)))))))

(defun ngit-sparse-expanded-p (repo index dirs)
  "Non-nil when git would expand INDEX, whose directory entries are DIRS:
one of them exists in the work tree, or a file of a skipped entry did."
  (or (plist-get (ngit-index-extra index) :expanded)
      ngit-sparse-expanded-here
      (progn
        (ngit-wt-setup (ngit-repo-toplevel repo))
        (seq-some (lambda (dir) (ngit-wt-lstat (substring dir 0 -1))) dirs))))

;;;; Updating the index outside the checkout

(defun ngit-sparse-blocked-p (m entry)
  "Non-nil when add, rm and mv must leave ENTRY alone without --sparse."
  (or (memq 'skip-worktree (aref entry 5))
      (not (ngit-sparse-in-p m (aref entry 0)))))

(defun ngit-sparse-advise (repo paths)
  "Say that PATHS lie outside the sparse checkout and were not updated."
  (ngit--flush)
  (ngit-native-write-stderr
   (concat "The following paths and/or pathspecs matched paths that exist\n"
           "outside of your sparse-checkout definition, so will not be\n"
           "updated in the index:\n"
           (mapconcat (lambda (p) (concat p "\n")) paths "")
           (if (ngit-config-bool repo "advice.updateSparsePath" t)
               (concat
                "hint: If you intend to update such entries, try one of the following:\n"
                "hint: * Use the --sparse option.\n"
                "hint: * Disable or modify the sparsity rules.\n"
                "hint: Disable this message with \"git config advice.updateSparsePath false\"\n")
             ""))))

;;;; Applying

(defun ngit-sparse-withhold (repo index m old new)
  "Return NEW marked skip-worktree when it must not reach the work tree.
M is the matcher, OLD the entry NEW replaces in INDEX.  A clean file of
OLD is removed.  Return nil when NEW is to be written as usual."
  (when (and m (= (aref new 3) 0) (not (ngit-sparse-in-p m (aref new 0)))
             (not (ngit-sparse--was-unmerged-p (aref new 0))))
    (unless ngit-sparse--withheld
      (setq ngit-sparse--withheld (make-hash-table :test 'equal)))
    (puthash (aref new 0) t ngit-sparse--withheld)
    (when (and old (not (memq 'skip-worktree (aref old 5)))
               (/= (aref old 2) ngit-mode-gitlink))
      (ngit-wt-setup (ngit-repo-toplevel repo))
      (when (ngit-wt-lstat (aref old 0))
        (ngit--unlink-entry repo old)))
    (ngit-sparse-mark-entry index new t)))

(defun ngit-sparse-warn (groups)
  "Print the warnings for GROUPS, a list of (WHAT . PATHS)."
  (let ((any nil))
    (dolist (group groups)
      (when (cdr group)
        (setq any t)
        (ngit-native-write-stderr
         (concat "warning: The following paths " (car group) ":\n"
                 (mapconcat (lambda (p) (concat "\t" (ngit-quote-path p) "\n"))
                            (cdr group) "")
                 "\n"))))
    (when any
      (ngit-native-write-stderr
       "After fixing the above paths, you may want to run `git sparse-checkout reapply`.\n"))))

(defun ngit-sparse--blocker (path)
  "Return the leading part of PATH that is not a directory."
  (let ((start 0) (found nil) slash)
    (while (and (not found) (setq slash (ngit--byte-pos path ?/ start)))
      (let ((st (ngit-wt-lstat (substring path 0 slash))))
        (when (and st (/= (ngit-wt-mode st) ngit-mode-tree))
          (setq found (substring path 0 slash))))
      (setq start (1+ slash)))
    (or found path)))

;; In a partial clone the files that enter the checkout may be missing.
(declare-function ngit-promisor-prefetch "ngit-promisor" (repo oids))
(defun ngit-sparse--prefetch (repo entries m)
  "Fetch at once the blobs of ENTRIES that matcher M brings into the work tree."
  (when (ngit--partial-p repo)
    (require 'ngit-promisor)
    (let (oids)
      (dotimes (i (length entries))
        (let ((e (aref entries i)))
          (when (and (= (aref e 3) 0) (memq 'skip-worktree (aref e 5))
                     (/= (aref e 2) ngit-mode-gitlink)
                     (ngit-sparse-in-p m (aref e 0)))
            (push (ngit-hex (aref e 1)) oids))))
      (ngit-promisor-prefetch repo (nreverse oids)))))

(defun ngit-sparse-settle (repo index m &optional stat-only merged)
  "Make INDEX's entries and the work tree follow matcher M.
Modified files stay, with a warning.  With STAT-ONLY a file whose stat
data changed counts as modified, as in git's sparse-checkout command, which
does not refresh the index.  MERGED says that a merge made the unmerged
entries, which git does not warn about then.
Return the new entry vector, or nil when
nothing changed."
  (let ((entries (aref index 0)) (copy nil)
        (dirty nil) (unmerged nil) (blocked nil))
    (ngit-sparse--prefetch repo entries m)
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dotimes (i (length entries))
      (let* ((e (aref entries i))
             (path (aref e 0))
             (skip (memq 'skip-worktree (aref e 5)))
             (in (ngit-sparse-in-p m path))
             (new nil))
        (cond
         ((/= (aref e 3) 0)
          (unless (or merged in (equal path (car unmerged))) (push path unmerged)))
         ((and in skip)
          (setq new (ngit-sparse-mark-entry index e nil))
          ;; An untracked file or symlink in the way of a leading directory
          ;; stays; the entry then shows as deleted, as in git.
          (when (not (ngit--checkout-leading-clear-p path))
            (push (ngit-sparse--blocker path) blocked))
          (unless (or (ngit-wt-lstat path)
                      (not (ngit--checkout-leading-clear-p path)))
            (let ((fresh (ngit-checkout-entry repo new t)))
              (setq new (vector path (aref new 1) (aref new 2) 0 nil (aref new 5)
                                (aref fresh 6))))))
         ;; An untracked file that the command left alone stays unreported.
         ((and (not in) (not skip)
               (not (ngit-sparse--was-unmerged-p path))
               (not (and ngit-sparse--withheld (gethash path ngit-sparse--withheld))))
          (cond
           ((= (aref e 2) ngit-mode-gitlink)
            (setq new (ngit-sparse-mark-entry index e t)))
           ((not (ngit-wt-lstat path))
            (setq new (ngit-sparse-mark-entry index e t)))
           ((and (not (memq 'ita (aref e 5)))
                 (if stat-only
                     (ngit--checkout-stat-clean-p repo index e)
                   (ngit--switch-worktree-clean-p repo index e)))
            (ngit--unlink-entry repo e)
            (setq new (ngit-sparse-mark-entry index e t)))
           (t (push path dirty)))))
        (when new
          (unless copy (setq copy (copy-sequence entries)))
          (aset copy i new))))
    (when ngit-sparse--per-path
      (dolist (path (nreverse dirty))
        (ngit-native-write-stderr
         (format "error: Path '%s' not uptodate; will not remove from working tree.\n" path)))
      (setq dirty nil))
    (when ngit-sparse--replaying (setq dirty nil))
    (ngit-sparse-warn
     (list (cons "are not up to date and were left despite sparse patterns" (nreverse dirty))
           (cons "are unmerged and were left despite sparse patterns" (nreverse unmerged))
           (cons "were already present and thus not updated despite sparse patterns"
                 (nreverse blocked))))
    copy))

(defun ngit-sparse-reapply (repo &optional matcher stat-only merged)
  "Apply MATCHER (default: REPO's own) to the index and work tree under a lock."
  (let ((m (or matcher (ngit-sparse-load repo))))
    (when m
      (let ((lock (ngit-repo-lock repo (ngit-index-file repo))))
        (unwind-protect
            (let* ((index (progn (aset repo 6 nil) (ngit-read-index repo)))
                   (root (ngit-ct-root index))
                   (entries (ngit-sparse-settle repo index m stat-only merged)))
              ;; The form of the index may have to change on its own.
              (unless entries
                (when (or (plist-get (ngit-index-extra index) :trees)
                          (ngit-config-bool repo "index.sparse" nil))
                  (setq entries (aref index 0))))
              (when entries
                (ngit-commit-lock
                 lock (ngit-index-bytes repo index entries root))
                (setq lock nil)
                (aset repo 6 nil)))
          (when lock (ngit-unlock lock)))))))

(defun ngit-sparse-mark-index (repo m)
  "Set skip-worktree on REPO's absent entries outside M, as read-tree -m does."
  (let* ((index (progn (aset repo 6 nil) (ngit-read-index repo)))
         (entries (copy-sequence (aref index 0)))
         (changed nil))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dotimes (i (length entries))
      (let ((e (aref entries i)))
        (when (and (= (aref e 3) 0) (not (memq 'skip-worktree (aref e 5)))
                   (not (ngit-sparse-in-p m (aref e 0)))
                   (not (ngit-wt-lstat (aref e 0))))
          (aset entries i (ngit-sparse-mark-entry index e t))
          (setq changed t))))
    (when changed
      (ngit-write-index repo index entries (ngit-ct-root index)))))

(defun ngit-sparse-leave (paths)
  "Let PATHS stay in the work tree against the patterns."
  (unless ngit-sparse--unmerged
    (setq ngit-sparse--unmerged (make-hash-table :test 'equal)))
  (dolist (path paths)
    (puthash path t ngit-sparse--unmerged)))

;;;###autoload
(defun ngit-sparse-restored (repo base &rest trees)
  "Apply REPO's patterns after a stash was applied.
git's checkout of the merge result takes clean files outside the patterns
away and reports modified ones; what the stash itself changed, from BASE
to TREES, stays where it was restored."
  ;; git applies a stash in its own process, so nothing this command saw
  ;; unmerged before counts.
  (setq ngit-sparse--unmerged (make-hash-table :test 'equal))
  (dolist (tree (and (not ngit-sparse--replaying) trees))
    (dolist (c (ngit-diff-trees repo base tree))
      (puthash (aref c 0) t ngit-sparse--unmerged)))
  (ngit-sparse-after repo t))

;;;###autoload
(defun ngit-sparse-after (repo &optional merged)
  "Apply REPO's sparse patterns after a command has updated the work tree.
MERGED is as in `ngit-sparse-settle'."
  (ngit-sparse-reapply repo nil nil merged)
  (setq ngit-sparse--kept-out ngit-sparse--withheld
        ngit-sparse--withheld nil))

(provide 'ngit-sparse)
;;; ngit-sparse.el ends here
