;;; ngit-merge-tree.el --- Three-tree merges with file renames -*- lexical-binding: t; -*-

;;; Commentary:

;; The tree result is separate from its installation, as in merge-ort.c.
;; Callers can reuse it for merge, stash, and later sequencer commands.
;; A result carries the conflicted index and a stage-zero work-tree image;
;; the latter is also the tree recorded by AUTO_MERGE.

(defvar ngit-merge-resolve-strategy nil)
(autoload 'ngit-octopus--temp-name "ngit-merge-octopus")

;;; Code:

(defvar ngit-merge-suppress-auto-merging nil)

(require 'ngit-switch)
(require 'ngit-merge-file)
(require 'ngit-merge-driver)
(require 'ngit-merge-rename)

(declare-function ngit-merge-submodule "ngit-merge-submodule" (repo path base ours theirs depth))

(defvar ngit-merge-ancestor-label "merged common ancestors")
(defvar ngit-merge-marker-extra 0)
(defvar ngit-merge-in-memory nil
  "Whether to merge using trees without consulting the index.")
(defvar ngit-merge-skip-conflict-tree nil
  "When non-nil, avoid materializing an unused conflicted merge tree.")
(defvar ngit-merge-index-only nil
  "Whether the caller needs an index but no final tree object.")
(defvar ngit-merge-favor nil
  "Side favored when content conflicts are resolved.")
(defvar ngit-merge-unique-worktree-root nil
  "When bound by checkout, avoid existing work-tree paths in conflict names.
Other merge callers retain their tree-only naming policy.")

(defun ngit-merge-tree-entries (repo tree)
  "Return sorted stage-zero entries of binary TREE, or an empty vector."
  (let ((out nil))
    (when tree
      (ngit--flatten-tree repo tree ""
                          (lambda (path mode bin)
                            (push (ngit--switch-entry path mode bin nil) out))))
    (vconcat (sort out #'ngit--entry-less))))

(defun ngit-merge--same (a b)
  (or (eq a b)
      (and a b (= (aref a 2) (aref b 2)) (equal (aref a 1) (aref b 1)))))

(defun ngit-merge--copy (entry path &optional stage)
  (when entry
    (let ((out (ngit--switch-entry path (aref entry 2) (aref entry 1) nil)))
      (aset out 3 (or stage 0))
      out)))

(defvar ngit-merge-renormalize 'config
  "Whether to renormalize content, or read the repository configuration.")
(defvar ngit-merge-verbosity 2)

(defun ngit-merge--blob (repo path entry)
  (let ((data (if entry (cdr (ngit-read-object repo (aref entry 1))) "")))
    (if (and (eq ngit-merge-renormalize t) entry)
        (progn
          (require 'ngit-convert)
          (ngit-convert-to-git repo path (ngit-convert-to-worktree repo path data) 'renormalize))
      data)))

(defun ngit-merge--binary (data)
  (and (ngit--byte-pos (if (> (length data) 8000) (substring data 0 8000) data)
                       0 0) t))

(defun ngit-merge--unique (path label names)
  (let* ((stem (concat path "~" (string-replace "/" "_" label)))
         (out stem) (n 0))
    (while (or (gethash out names)
               (and ngit-merge-unique-worktree-root
                    (let ((file (expand-file-name
                                 (decode-coding-string out 'utf-8)
                                 ngit-merge-unique-worktree-root)))
                      (or (file-exists-p file) (file-symlink-p file)))))
      (setq out (concat stem "_" (number-to-string n)) n (1+ n)))
    (puthash out t names)
    out))

(defvar ngit-merge-early-diagnostics nil
  "Ordered record groups emitted during recursive rename processing.")

(defvar ngit-merge-undo-records nil
  "Resolve-undo records collected while planning a legacy merge.")

(defvar ngit-merge-recursive-order nil
  "Non-nil lists path messages last path first, as merge-recursive.c
prints them while it walks the entries backwards (git am).")

(defun ngit-merge--content (repo path base ours theirs ours-label theirs-label depth)
  "Return (ENTRY CLEAN MESSAGES) for two present, equally typed sides."
  (let* ((bm (if base (aref base 2) 0))
         (om (aref ours 2)) (tm (aref theirs 2))
         (bb (and base (aref base 1))) (ob (aref ours 1)) (tb (aref theirs 1))
         (mode (if (or (= om tm) (= om bm)) tm om))
         (clean (or (= om tm) (= om bm) (= tm bm)))
         (bin nil) (messages nil) (kind (logand om #o170000)))
    (cond
     ((and (not ngit-merge-renormalize) (or (equal ob tb) (equal ob bb))) (setq bin tb))
     ((and (not ngit-merge-renormalize) (equal tb bb)) (setq bin ob))
     ((= kind #o100000)
      (let* ((base-data (if (= (logand bm #o170000) kind)
                            (ngit-merge--blob repo path base) ""))
             (ours-data (ngit-merge--blob repo path ours))
             (theirs-data (ngit-merge--blob repo path theirs))
             (labels (if ngit-merge-resolve-strategy
                         (list (ngit-octopus--temp-name) (ngit-octopus--temp-name)
                               (ngit-octopus--temp-name))
                       (list ngit-merge-ancestor-label ours-label theirs-label)))
             (merged (ngit-ll-merge
                      repo path base-data ours-data theirs-data labels
                      :favor ngit-merge-favor
                      :virtual (> depth 0)
                      :extra-marker (+ (* depth 2) ngit-merge-marker-extra))))
        (when (eq (car merged) 'binary)
          (if ngit-merge-resolve-strategy
              (ngit-native-write-stderr
               (format "error: Cannot merge binary files: %s\n" (nth 1 labels)))
            (push (concat "warning: Cannot merge binary files: " path " ("
                          ours-label " vs. " theirs-label ")") messages)))
        (when (or (eq (car merged) 'error) (null (cdr merged)))
          (signal 'ngit-merge-driver-failed (list path)))
        (setq bin (ngit-write-object repo "blob" (cdr merged)))
        (unless (eq (car merged) 'ok) (setq clean nil))
        (push (concat "Auto-merging " path) messages)
        (when (and ngit-merge-recursive-order (>= ngit-merge-verbosity 5)
                   (eq ngit-merge-favor 'ours)
                   (equal (cdr merged) ours-data))
          (push (concat "Skipped " path " (merged same as existing)") messages))))
     ;; Symlinks are opaque strings.  Recursive merges retain the base.
     (t (setq clean nil bin (if (> depth 0) bb ob))
        (when (> depth 0) (setq mode bm))))
    (list (and bin (/= mode 0) (ngit--switch-entry path mode bin nil))
          clean (nreverse messages))))

(defun ngit-merge--disjoint (repo base-tree ours-tree theirs-tree)
  "Reuse the index and cache tree for small, disjoint changes.
Tree diffs skip equal subtrees.  This avoids flattening an entire large
repository merely to replay a few unrelated paths."
  (let* ((left (ngit-diff-trees repo base-tree ours-tree))
         (right (ngit-diff-trees repo base-tree theirs-tree))
         (index (ngit-read-index repo))
         (root (ngit-ct-root index))
         ;; Filename nonoverlap does not prove independence: a deleted file
         ;; on either side can acquire its new name on an unrelated path.
         (overlap (and (ngit-merge-renames-p repo)
                       (seq-some (lambda (c) (= (aref c 1) ?D)) (append left right)))))
    (when (and root (not (aref index 9))
               (not (seq-some (lambda (e) (memq 'ita (aref e 5))) (aref index 0)))
               (<= (length left) 64) (<= (length right) 64)
               (not (ngit-diff-tree-index repo ours-tree)))
      (dolist (a left)
        (dolist (b right)
          (let ((ap (aref a 0)) (bp (aref b 0)))
            (when (or (equal ap bp) (string-prefix-p (concat ap "/") bp)
                      (string-prefix-p (concat bp "/") ap))
              (setq overlap t)))))
      (unless overlap
        (let ((targets nil) (dropped (make-hash-table :test 'equal)))
          (dolist (c right)
            (puthash (aref c 0) t dropped)
            (ngit-ct-invalidate root (aref c 0))
            (unless (= (aref c 4) 0)
              (push (ngit--switch-entry (aref c 0) (aref c 4) (aref c 5) nil) targets)))
          (let* ((entries (ngit-index-overlay (aref index 0) targets dropped))
                 (tree (ngit-ct-update repo root entries)))
            (list :entries entries :worktree entries :tree tree :cache-tree root
                  :sparse t :paths (mapcar (lambda (c) (aref c 0)) right))))))))

(defvar ngit-merge-subtree-shift nil
  "Subtree prefix for the merge, or the empty string for automatic alignment.")
(defvar ngit-merge-shift-empty-path nil
  "Explicit empty path introduced by grafting the incoming subtree.")
(autoload 'ngit-merge-shift "ngit-merge-shift")
(autoload 'ngit-merge-shift-retain-empty "ngit-merge-shift")

(defun ngit-merge-result-tree (result)
  "Return RESULT's tree, including explicit empty directories for plumbing."
  (or (plist-get result :auto-tree) (plist-get result :tree)))

(defun ngit-merge-trees (repo base-tree ours-tree theirs-tree ours-label theirs-label
                            &optional virtual)
  (let ((ngit-merge-shift-empty-path nil)
        (ngit-merge-renormalize
         (if (eq ngit-merge-renormalize 'config)
             (ngit-config-bool repo "merge.renormalize" nil)
           ngit-merge-renormalize)))
    (when ngit-merge-subtree-shift
      (let ((shifted (ngit-merge-shift repo base-tree ours-tree theirs-tree ngit-merge-subtree-shift)))
        (setq base-tree (car shifted) theirs-tree (cdr shifted))))
    (let ((result (or (and (not virtual) (not ngit-merge-in-memory)
                           (not ngit-merge-recursive-order)
                           (ngit-merge--disjoint repo base-tree ours-tree theirs-tree))
                      (ngit-merge--full repo base-tree ours-tree theirs-tree ours-label theirs-label virtual))))
      (when (and ngit-merge-shift-empty-path (not ngit-merge-recursive-order))
        (let ((tree (plist-get result :tree)))
          (when tree
            (setq result (plist-put result :auto-tree
                                    (ngit-merge-shift-retain-empty repo tree ngit-merge-shift-empty-path))))))
      result)))

(defun ngit-merge--attribute-overlay (repo paths table ours renamed renormalize)
  "Project the attribute files visible before content merging.
Legacy recursive exposes its already resolved updates. For ort with
RENORMALIZE, use the trivial merge of the attribute paths; unresolved
paths use their original base, or the incoming addition without a base."
  (let ((overlay (make-hash-table :test 'equal)))
    (dolist (path paths)
      (when (equal (file-name-nondirectory path) ".gitattributes")
        (let* ((rec (gethash path table))
               (original (ngit-index-lookup ours path))
               (base (aref rec 1))
               (current (aref rec 2))
               (incoming (aref rec 3))
               (entry (cond ((eq (aref rec 7) t) (aref rec 4))
                            (renormalize
                             ;; The preliminary index can still supply the
                             ;; base attribute file after a removal.
                             (cond ((ngit-merge--same base current) (or incoming base))
                                   ((ngit-merge--same current incoming) (or current base))
                                   ((ngit-merge--same base incoming) (and base (or current base)))
                                   (t (or base incoming))))
                            ((ngit-merge--same base current) incoming))))
          (cond
           ((and entry (= (logand (aref entry 2) #o170000) #o100000)
                 (or renormalize (not (ngit-merge--same entry original))))
            (puthash path (cdr (ngit-read-object repo (aref entry 1))) overlay))
           ;; Simple recursive deletions can still see the old index entry.
           ;; A rename removes its source from both the worktree and index.
           ((or (and renormalize (or base incoming))
                (and original (not entry) (eq (aref rec 7) t) (assoc path renamed)))
            (puthash path "" overlay))))))
    (and (> (hash-table-count overlay) 0) overlay)))

(defun ngit-merge--undo-deletion (path base ours theirs)
  "Remember the stages consumed by a recursive one-sided deletion."
  (push (cons path (ngit--resolve-undo-record path (vector nil base ours theirs)))
        ngit-merge-undo-records))

(defun ngit-merge--protect-dirty-renames (repo renames table names label)
  "Keep a dirty recursive rename destination and put the merged file beside it."
  (let* ((index (ngit-read-index repo))
         (old (aref index 0))
         (ngit-merge-unique-worktree-root (ngit-repo-toplevel repo))
         (ngit--attr-worktree-overlay nil)
         kept)
    (ngit-wt-setup ngit-merge-unique-worktree-root)
    (dolist (rename renames)
      (let* ((path (cdr rename))
             (record (gethash path table))
             (result (aref record 4))
             (previous (ngit-index-lookup old path)))
        (when (and result previous (not (aref record 5))
                   (not (ngit-merge--same result previous))
                   (not (ngit--switch-worktree-clean-p repo index previous)))
          (let ((alternate (ngit-merge--unique path label names)))
            (push previous kept)
            (aset record 1 nil)
            (aset record 2 result)
            (aset record 3 nil)
            (aset record 4 (ngit-merge--copy result alternate))
            (aset record 5 t)
            (aset record 6 (append (aref record 6)
                                   (list (concat "Refusing to lose dirty file at " path)
                                         (concat "Adding as " alternate " instead"))))
            (aset record 7 'dirty-rename)))))
    kept))

(defun ngit-merge--full (repo base-tree ours-tree theirs-tree ours-label theirs-label
                            &optional virtual)
  "Merge three binary trees with file renames, returning a result plist.
The :entries vector is a complete index, including stages 1-3 on conflicts.
The :worktree vector contains stage-zero entries with conflict marker blobs.
The :tree is the materialized tree, :conflicts is a sorted list of paths,
and :messages contains ordered diagnostic strings without newlines.
:conflicted also records conflicts which leave every index entry at stage zero.
VIRTUAL is a positive recursive-ancestor depth, or nil for the real merge."
  (let* ((base (ngit-merge-tree-entries repo base-tree))
         (ours (ngit-merge-tree-entries repo ours-tree))
         (theirs (ngit-merge-tree-entries repo theirs-tree))
         (table (make-hash-table :test 'equal))
         (names (make-hash-table :test 'equal))
         (paths nil) (records nil) (depth (if (numberp virtual) virtual (if virtual 1 0)))
         (entries nil) (worktree nil) (conflicts nil) (messages nil) (path-messages nil)
         (directory-metadata nil) (directory-conflict nil) ngit-merge-undo-records
         ngit-merge-early-diagnostics early-messages early-records
         (renames (ngit-merge-renames-p repo)) (renamed nil) renamed-ours preserved-paths
         (ngit--attr-worktree-overlay nil) (ngit--attr-worktree-overlay-cache nil))
    ;; Keep a side list: enumerating hash tables is expensive in NeLisp.
    (let ((side 1))
      (dolist (vector (list base ours theirs))
        (let ((i 0))
          (while (< i (length vector))
            (let* ((e (aref vector i)) (path (aref e 0)) (rec (gethash path table)))
              (unless rec
                ;; [PATH BASE OURS THEIRS RESULT CONFLICT MESSAGES DONE LABELS]
                (setq rec (vector path nil nil nil nil nil nil nil nil))
                (puthash path rec table)
                (puthash path t names)
                (let ((start 0) slash)
                  (while (setq slash (ngit--byte-pos path ?/ start))
                    (puthash (substring path 0 slash) t names)
                    (setq start (1+ slash))))
                (push path paths))
              (aset rec side e))
            (setq i (1+ i))))
        (setq side (1+ side))))
    (setq paths (sort paths #'string<))
    ;; With just one changed tree, ort has no opposite-side change for
    ;; file or directory rename processing to reconcile.
    (when (and renames (or ngit-merge-recursive-order
                           (not (or (equal base-tree ours-tree)
                                    (equal base-tree theirs-tree)
                                    (equal ours-tree theirs-tree)))))
      (let* ((left (ngit-merge-rename-map repo base-tree ours-tree theirs-tree))
             (right (ngit-merge-rename-map repo base-tree theirs-tree ours-tree))
             (ld (ngit-merge-directory-map left ours theirs right))
             (rd (ngit-merge-directory-map right theirs ours left))
             (config (downcase (or (ngit-config-get repo "merge.directoryRenames") "conflict")))
             (aligned (when (or ld rd)
                        (ngit-merge-directory-align-renames
                         table left right ld rd ours-label theirs-label config depth))))
        (when (and ngit-merge-recursive-order (zerop depth) ld rd)
          (setq early-messages
                (nreverse (ngit-merge-directory-split-messages ld rd ours-label theirs-label config aligned))))
        (dolist (move aligned)
          (when (nth 3 move) (push (car move) paths)))
        (when aligned (setq paths (sort paths #'string<)))
        (setq renamed right)
        (when (and ngit-merge-recursive-order (zerop depth) (not ngit-merge-in-memory))
          (setq renamed-ours left))
        (ngit-merge-rename-reconcile repo table left right ours-label theirs-label depth)
        (let ((dirs (ngit-merge-directory-reconcile
                     repo table paths ld rd ours theirs ours-label theirs-label depth config)))
          (setq paths (nth 0 dirs) directory-metadata (nth 1 dirs)
                directory-conflict (nth 2 dirs))
          (pcase-dolist (`(,path ,conflict ,message ,split-source) (reverse aligned))
            (if split-source
                (let ((record (gethash split-source table)))
                  (aset record 6 (cons message (aref record 6))))
              (puthash path (list conflict message) directory-metadata))
            (when conflict (setq directory-conflict t)))
          ;; Reserve implicit destinations before choosing conflict backups.
          (dolist (path paths)
            (unless (gethash path names)
              (puthash path t names)
              (let ((start 0) slash)
                (while (setq slash (ngit--byte-pos path ?/ start))
                  (puthash (substring path 0 slash) t names)
                  (setq start (1+ slash)))))))))
    (when (and (zerop depth) (or ngit-merge-recursive-order ngit-merge-renormalize))
      (setq ngit--attr-worktree-overlay
            (ngit-merge--attribute-overlay repo paths table ours renamed
                                           (and ngit-merge-renormalize
                                                (not ngit-merge-recursive-order))))
      (when ngit--attr-worktree-overlay
        (setq ngit--attr-worktree-overlay-cache (make-hash-table :test 'equal))))
    ;; merge-ort.c process_entries walks the sorted paths backwards, which
    ;; orders the user's merge drivers; messages are sorted afterwards.
    (dolist (path (reverse paths))
      (let* ((rec (gethash path table))
             (b (aref rec 1)) (o (aref rec 2)) (th (aref rec 3)))
        (cond
         ((eq (aref rec 7) t) nil)
         ((ngit-merge--same o th)
          (aset rec 4 o)
          (when (and ngit-merge-recursive-order (>= ngit-merge-verbosity 2)
                     o th (not (equal (aref o 0) (aref th 0)))
                     (not (ngit-merge--same b o)))
            (aset rec 6 (list (concat "Auto-merging " path)))))
         ((ngit-merge--same b o)
          (aset rec 4 th)
          (when (and ngit-merge-recursive-order b (not th))
            (when (and renames (zerop depth))
              (ngit-merge--undo-deletion path b o nil))
            (when (and renames (>= ngit-merge-verbosity 2))
              (aset rec 6 (list (concat "Removing " path))))))
         ((ngit-merge--same b th)
          (aset rec 4 o)
          (when (and renames ngit-merge-recursive-order (zerop depth) b (not o))
            (ngit-merge--undo-deletion path b nil th)))
         ((and o th
               (/= (logand (aref o 2) #o170000) (logand (aref th 2) #o170000)))
          (if (> depth 0)
              (progn (aset rec 4 b) (aset rec 5 t))
            ;; Git keeps a nonregular side at PATH and moves the regular side.
            (let* ((rename-o (= (logand (aref o 2) #o170000) #o100000))
                   (rename-th (= (logand (aref th 2) #o170000) #o100000))
                   (both (not (or rename-o rename-th)))
                   (op (if (or rename-o both) (ngit-merge--unique path ours-label names) path))
                   (tp (if (or rename-th both) (ngit-merge--unique path theirs-label names) path))
                   (ob (and b (= (logand (aref b 2) #o170000)
                                (logand (aref o 2) #o170000)) b))
                   (tb (and b (= (logand (aref b 2) #o170000)
                                (logand (aref th 2) #o170000)) b))
                   (other (vector tp (ngit-merge--copy tb tp) nil
                                  (ngit-merge--copy th tp) (ngit-merge--copy th tp) t nil nil nil)))
              (aset rec 0 op) (aset rec 1 (ngit-merge--copy ob op))
              (aset rec 2 (ngit-merge--copy o op)) (aset rec 3 nil)
              (aset rec 4 (ngit-merge--copy o op)) (aset rec 5 t)
              (aset rec 6 (list (concat "CONFLICT (distinct types): " path
                                       " had different types on each side; renamed "
                                       (if both "both of them" "one of them")
                                       " so each can be recorded somewhere.")))
              (push other records))))
         ((and o th (= (aref o 2) #o160000) (= (aref th 2) #o160000))
          (require 'ngit-merge-submodule)
          (let ((merged (ngit-merge-submodule repo path b o th depth)))
            (aset rec 4 (nth 0 merged))
            (aset rec 5 (or (eq (aref rec 7) 'path-conflict) (not (nth 1 merged))))
            (aset rec 6 (append (aref rec 6) (nth 2 merged)))))
         ((and o th)
          (let* ((labels (aref rec 8))
                 (ngit-merge-ancestor-label (if labels (car labels) ngit-merge-ancestor-label))
                 (content (ngit-merge--content repo path b o th
                                             (if labels (nth 1 labels) ours-label)
                                             (if labels (nth 2 labels) theirs-label) depth))
                 (clean (nth 1 content)))
            (aset rec 4 (car content))
            (aset rec 5 (or (eq (aref rec 7) 'path-conflict) (not clean)))
            ;; Recursive records the original add/add stages even if the
            ;; merge leaves the path unmerged. A base carried from a rename
            ;; source was never staged at this path.
            (when (and ngit-merge-recursive-order (zerop depth)
                       (or (not b) (and clean (not (aref rec 5)) (equal (aref b 0) path)))
                       (or (not (eq (aref rec 7) 'rename-add))
                           (not (assoc path ngit-merge-undo-records))))
              (push (cons path (ngit--resolve-undo-record path (vector nil b o th)))
                    ngit-merge-undo-records))
            (let* ((progress (nth 2 content))
                   (conflict (when (and (not (memq (aref rec 7) '(rename-add rename-rename)))
                                       (or (not clean)
                                           (and ngit-merge-recursive-order (not b) progress)))
                              (list (concat "CONFLICT (" (if b "content" "add/add")
                                            "): Merge conflict in " path)))))
              (aset rec 6
                    (if (and ngit-merge-recursive-order (not b))
                        (append (aref rec 6) conflict progress)
                      (append (aref rec 6) progress conflict))))))
         ;; A deletion wins over a change that disappears once both files
         ;; are normalized.
         ((and ngit-merge-renormalize b (not (and o th))
               (let ((remaining (or o th)))
                 (and remaining (= (aref b 2) (aref remaining 2))
                      (= (logand (aref b 2) #o170000) #o100000)
                      (equal (ngit-merge--blob repo path b)
                             (ngit-merge--blob repo path remaining)))))
          (aset rec 4 nil))
         ((or o th)
          (let* ((modified (if o ours-label theirs-label))
                 (deleted (if o theirs-label ours-label))
                 (root (and ngit-merge-recursive-order (zerop depth) (not o)
                            (ngit-repo-toplevel repo)))
                 (alternate
                  (when root
                    (ngit-wt-setup root)
                    (when (and (ngit--checkout-leading-clear-p path)
                               (ngit-wt-lstat path)
                               (not (ngit-index-lookup (ngit-index-entries repo) path)))
                      (let ((ngit-merge-unique-worktree-root root))
                        (ngit-merge--unique path modified names))))))
            (aset rec 4 (cond ((> depth 0) b)
                              (ngit-merge-resolve-strategy o)
                              (alternate (ngit-merge--copy th alternate))
                              (t (or o th))))
            ;; Recursive keeps the unmerged stages under PATH even when it
            ;; uses a sibling for the work-tree copy.
            (when alternate (aset rec 7 'untracked-modify-delete))
            (aset rec 5 t)
            (aset rec 6 (list (concat "CONFLICT (modify/delete): " path " deleted in "
                                     deleted " and modified in " modified
                                     (if ngit-merge-recursive-order ". Version " ".  Version ")
                                     modified " of " path " left in tree"
                                     (if alternate (concat " at " alternate ".") ".")))))))
        (let ((directory (and directory-metadata (gethash path directory-metadata))))
          (when (car directory) (aset rec 5 t))
          (when directory (aset rec 6 (append (cdr directory) (aref rec 6)))))
        (push rec records)))
    (when (and renamed-ours (ngit-repo-toplevel repo))
      (let ((kept (ngit-merge--protect-dirty-renames repo renamed-ours table names ours-label)))
        (setq preserved-paths (mapcar (lambda (entry) (aref entry 0)) kept)
              worktree (nconc kept worktree))))
    ;; A surviving directory wins the original pathname.  Its competing file
    ;; moves to the same unique branch-labelled path merge-ort would choose.
    (setq records (sort records (lambda (a b) (string< (aref a 0) (aref b 0)))))
    (let ((surviving (make-hash-table :test 'equal)) (original-messages nil))
      (dolist (rec records)
        (when (aref rec 4)
          (let ((path (aref rec 0)) (start 0) slash)
            (while (setq slash (ngit--byte-pos path ?/ start))
              (puthash (substring path 0 slash) t surviving)
              (setq start (1+ slash))))))
      (dolist (rec records)
        (when (and (gethash (aref rec 0) surviving) (aref rec 5)
                   (not (or (aref rec 2) (aref rec 3) (aref rec 4))))
          (aset rec 1 nil)
          (aset rec 5 nil))
        (when (and (aref rec 4) (gethash (aref rec 0) surviving))
          (let ((base (aref rec 1)) (ours (aref rec 2)) (theirs (aref rec 3))
                (path (aref rec 0)))
            (when (and base ours theirs (aref rec 8))
              (cond ((and (ngit-merge--same base ours) (not (equal (aref ours 0) path)))
                     (aset rec 1 nil) (aset rec 2 nil))
                    ((and (ngit-merge--same base theirs) (not (equal (aref theirs 0) path)))
                     (aset rec 1 nil) (aset rec 3 nil)))))
          (let* ((path (aref rec 0))
                 (label (if (aref rec 2) ours-label theirs-label))
                 (new (ngit-merge--unique path label names)))
            (aset rec 0 new)
            (let ((i 1))
              (while (<= i 4)
                (aset rec i (ngit-merge--copy (aref rec i) new))
                (setq i (1+ i))))
            (aset rec 5 t)
            (let* ((directory-messages
                    (and directory-metadata (cdr (gethash path directory-metadata))))
                   (earlier (nthcdr (length directory-messages) (aref rec 6)))
                   (renamed (and (car earlier) (string-prefix-p "CONFLICT (rename/delete): "
                                                               (car earlier)))))
             (when renamed
               (push (vector path nil nil nil nil nil earlier nil nil) original-messages)
               (setq earlier nil))
             (aset rec 6
                  (append directory-messages
                          (list (concat "CONFLICT (file/directory): directory in the way of "
                                        path " from " label "; moving it to " new " instead."))
                        (if (and (not renamed) (aref rec 1)
                                 (not (and (aref rec 2) (aref rec 3))))
                            (let ((modified (if (aref rec 2) ours-label theirs-label))
                                  (deleted (if (aref rec 2) theirs-label ours-label)))
                              (list (concat "CONFLICT (modify/delete): " new " deleted in "
                                            deleted " and modified in " modified
                                            (if ngit-merge-recursive-order ". Version " ".  Version ")
                                            modified " of " new " left in tree.")))
                          earlier)))))))
      (setq records (append original-messages records)))
    (setq records (sort records (lambda (a b) (string< (aref a 0) (aref b 0)))))
    (when ngit-merge-early-diagnostics
      (setq early-records (make-hash-table :test 'eq))
      (dolist (group (nreverse ngit-merge-early-diagnostics))
        (dolist (rec group)
          (unless (gethash rec early-records)
            (puthash rec t early-records)
            (dolist (message (aref rec 6)) (push message early-messages))))))
    (dolist (rec records)
      (let ((path (aref rec 0)) (result (aref rec 4)))
        (when result
          (push (if (memq (aref rec 7) '(untracked-modify-delete dirty-rename))
                    result
                  (ngit-merge--copy result path))
                worktree))
        (if (and (aref rec 5) (= depth 0))
            (progn
              (push path conflicts)
              (let ((stage 1))
                (while (<= stage 3)
                  (when (aref rec stage)
                    (push (ngit-merge--copy (aref rec stage) path stage) entries))
                  (setq stage (1+ stage)))))
          (when result (push (ngit-merge--copy result path) entries)))
        (when (= depth 0)
          (when (and ngit-merge-in-memory (aref rec 6))
            (push (cons path (aref rec 6)) path-messages))
          (unless (and early-records (gethash rec early-records))
            (setq messages (if ngit-merge-recursive-order
                               (append (aref rec 6) messages)
                             (append messages (aref rec 6))))))))
    (setq entries (vconcat (sort entries #'ngit--entry-less))
          worktree (vconcat (sort worktree #'ngit--entry-less)))
    (let* ((root (ngit-ct-new))
           (tree (unless (or (and ngit-merge-index-only (not virtual))
                             (and ngit-merge-skip-conflict-tree
                                  (or conflicts directory-conflict)))
                   (ngit-ct-update repo root worktree))))
      (list :entries entries :worktree worktree :conflicts (nreverse conflicts)
            :preserved-paths preserved-paths
            :conflicted (and (or conflicts directory-conflict) t)
            :messages (nconc (nreverse early-messages) messages)
            :path-messages (nreverse path-messages)
            :resolve-undo (when ngit-merge-undo-records
                            (mapconcat #'cdr
                                       (sort ngit-merge-undo-records
                                             (lambda (a b) (string< (car a) (car b))))
                                       ""))
            :tree tree :cache-tree root))))

(defun ngit-merge--base (repo one two depth &optional labelled)
  "Compute a recursive ancestor tree for parsed commit vectors ONE and TWO.
With LABELLED, return (TREE . ANCESTOR-LABEL) for an internal content merge."
  (let ((result (ngit-merge--collapse-bases
                 repo (reverse (ngit-merge-bases repo one (list two))) depth)))
    (if labelled result (car result))))

(defun ngit-merge--collapse-bases (repo bases depth)
  "Combine the parsed BASES into a single virtual ancestor tree and label."
  (let* ((merged (car bases))
         (label (cond ((null bases) "empty tree")
                      ((cdr bases) "merged common ancestors")
                      (t (ngit-abbrev repo (ngit--c-hex merged))))))
    (dolist (next (cdr bases))
      (let* ((ancestor (ngit-merge--base repo merged next (1+ depth) t))
             (ngit-merge-ancestor-label (cdr ancestor))
             (result (ngit-merge-trees repo (car ancestor)
                                       (ngit-unhex (ngit--c-tree merged))
                                       (ngit-unhex (ngit--c-tree next))
                                       "Temporary merge branch 1"
                                       "Temporary merge branch 2" (1+ depth)))
             ;; Virtual commits live only in memory; Git persists their trees.
             (parents (list merged next)))
        (setq merged (vector "virtual merge base" 0 parents 0
                             (ngit-hex (ngit-merge-result-tree result)) nil nil nil
                             "merged tree" nil t parents))))
    (let ((tree (when merged
                  (ngit-parse-commit-object repo merged)
                  (ngit-unhex (ngit--c-tree merged)))))
      (cons tree label))))

(defun ngit-merge-base-tree (repo ours theirs)
  "Return recursive binary merge-base tree for two hexadecimal commits."
  (let ((one (ngit-commit ours)) (two (ngit-commit theirs)))
    (ngit-parse-commit-object repo one)
    (ngit-parse-commit-object repo two)
    (ngit-merge--base repo one two 0)))

(defun ngit-merge--require-resolved-index (repo)
  "Refuse to start a merge with unmerged index entries."
  (when (aref (ngit-read-index repo) 9)
    (ngit--die
     (concat "error: Merging is not possible because you have unmerged files.\n"
             (if (ngit-config-bool repo "advice.resolveConflict" t)
                 "hint: Fix them up in the work tree, and then use 'git add/rm <file>'\nhint: as appropriate to mark resolution and make a commit.\n" "")
             "fatal: Exiting because of an unresolved conflict."))))

(defun ngit-merge--refuse (local untracked dirs &optional status suffix)
  (when local
    (ngit-native-write-stderr
     (concat "error: Your local changes to the following files would be overwritten by merge:\n"
             (mapconcat (lambda (p) (concat "\t" p "\n"))
                        (sort (delete-dups local) #'string<) "")
             "Please commit your changes or stash them before you merge.\n")))
  (when dirs
    (ngit-native-write-stderr
     (concat "error: Updating the following directories would lose untracked files in them:\n"
             (mapconcat (lambda (p) (concat "\t" p "\n"))
                        (sort (delete-dups dirs) #'string<) "") "\n")))
  (when untracked
    (ngit-native-write-stderr
     (concat "error: The following untracked working tree files would be overwritten by merge:\n"
             (mapconcat (lambda (p) (concat "\t" p "\n"))
                        (sort untracked #'string<) "")
             "Please move or remove them before you merge.\n")))
  (when (or local untracked dirs)
    (ngit--die-with (or status 1)
                    (concat "Aborting" (if suffix (concat "\n" suffix) "")))))

(defun ngit-merge--untracked-targets (repo writes old)
  "Find untracked paths that can overlap WRITES without walking unrelated dirs."
  (let ((items nil) (seen (make-hash-table :test 'equal)))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dolist (e writes)
      (let* ((path (aref e 0)) (target path) (start 0) (blocked nil) slash)
        (while (and (not blocked) (setq slash (ngit--byte-pos path ?/ start)))
          (let* ((prefix (substring path 0 slash)) (st (ngit-wt-lstat prefix)))
            ;; A file or symlink above the target also blocks checkout.
            ;; Never follow a symlink into content outside this target.
            (when (and st (/= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
              (setq target prefix blocked t)))
          (setq start (1+ slash)))
        (unless (gethash target seen) (puthash target t seen) (push target items))))
    (car (ngit-add-untracked repo items (ngit--tracked-set old)))))

(defvar ngit-merge--restoring-local) ; ngit-index.el

(defvar ngit-merge--capture-stat-attrs nil
  "When requested by rebase, retain the attribute cache used to verify index stats.")

(defun ngit-merge-apply (repo result ours-tree &optional quiet refusal-status)
  "Safely install RESULT relative to OURS-TREE and return RESULT.
Refuse dirty and untracked paths before changing any work-tree path or the
index.  QUIET does not hide ort diagnostics for merge -q.  The symbol
`rebase' hides clean replay messages, matching the sequencer backend."
  (let* ((index (ngit-read-index repo)) (old (aref index 0))
         (image (plist-get result :worktree))
         (merged (plist-get result :entries))
         (raw-checkout (plist-get result :raw-checkout))
         (sparse (plist-get result :sparse))
         (skipping (and (not ngit-merge--restoring-local)
                        (ngit-sparse-if-enabled repo)))
         (local nil) (collisions nil) (dirs nil) (writes nil) (deletes nil)
         (all-untracked nil) (blocked-dirs nil) (i 0))
    ;; merge-ort's wrappers require the index to match the supplied head tree.
    (dolist (c (ngit-diff-tree-index repo ours-tree)) (push (aref c 0) local))
    (if sparse
        (dolist (path (plist-get result :paths))
          (let ((e (ngit-index-lookup old path)) (next (ngit-index-lookup image path)))
            (unless (ngit-merge--same e next)
              (when e
                (push e deletes)
                (unless (ngit--switch-worktree-clean-p repo index e) (push path local)))
              (when next (push next writes)))))
     (while (< i (length old))
      (let* ((e (aref old i)) (path (aref e 0))
             (next (ngit-index-lookup image path)))
        (unless (= (aref e 3) 0)
          (ngit--die-with 1 "error: you need to resolve your current index first"))
        (unless (ngit-merge--same e next)
          (push e deletes)
          (unless (ngit--switch-worktree-clean-p repo index e) (push path local))))
      (setq i (1+ i)))
     (setq i 0)
     (while (< i (length image))
      (let* ((e (aref image i)) (path (aref e 0)) (prev (ngit-index-lookup old path)))
        (unless (ngit-merge--same e prev)
          (push e writes)))
      (setq i (1+ i))))
    ;; Recursive stages a modify/delete conflict even if its worktree image
    ;; keeps our blob. Refuse a local edit before installing any paths.
    (when ngit-merge-recursive-order
      (let ((preserved (plist-get result :preserved-paths)))
        (dolist (path (plist-get result :conflicts))
          (let ((entry (ngit-index-lookup old path)))
            (when (and (not (member path preserved)) entry
                     (ngit-merge--same entry (ngit-index-lookup image path))
                     (not (ngit--switch-worktree-clean-p repo index entry)))
              (push path local))))))
    ;; A conflicted path is written out even when it was outside the
    ;; checkout and the result keeps our version of it.  One that was
    ;; checked out there against the patterns goes away instead, as in git.
    (when skipping
      (let ((seen (make-hash-table :test 'equal)))
        (mapc (lambda (x)
                (let* ((path (aref x 0))
                       (prev (and (/= (aref x 3) 0) (not (gethash path seen))
                                  (ngit-index-lookup old path))))
                  (when prev
                    (puthash path t seen)
                    (ngit-wt-setup (ngit-repo-toplevel repo))
                    (cond
                     ((memq 'skip-worktree (aref prev 5))
                      (let ((next (ngit-index-lookup image path)))
                        (unless (or (not next) (memq next writes) (ngit-wt-lstat path))
                          (push next writes))))
                     ;; Never a modified one: its content may be nowhere else.
                     ((and (not (ngit-sparse-in-p skipping path))
                           (ngit--switch-worktree-clean-p repo index prev))
                      (setq writes (seq-remove (lambda (e) (equal (aref e 0) path)) writes))
                      (unless (or (memq prev deletes) (member path local))
                        (push prev deletes)))))))
              merged)))
    (when local
      (ngit-wt-setup (ngit-repo-toplevel repo))
      (dolist (path local)
        (when (and (not (ngit-index-lookup image path))
                   (ngit--checkout-leading-clear-p path)
                   (let ((st (ngit-wt-lstat path)))
                     (and st (= (ngit-wt-mode st) ngit-mode-tree))))
          (let ((tracked (ngit--tracked-set old)))
            (remhash path tracked)
            (when (car (ngit-add-untracked repo (list path) tracked))
              (push path dirs)
              (push (concat path "/") blocked-dirs)))))
      (setq local (seq-remove (lambda (p) (member p dirs)) local)))
    (when writes
      ;; Paths that stay out of the checkout cannot overwrite anything.
      (setq all-untracked
            (ngit-merge--untracked-targets
             repo (if (not skipping) writes
                    (seq-filter (lambda (e)
                                  (let ((x (ngit-index-lookup merged (aref e 0))))
                                    (or (not x) (/= (aref x 3) 0)
                                        (ngit-sparse-in-p skipping (aref e 0)))))
                                writes))
             old))
      (when all-untracked
        (dolist (path local)
          (let ((prefix (concat path "/")))
            (when (seq-some (lambda (u) (string-prefix-p prefix u)) all-untracked)
              (let ((st (and (ngit--checkout-leading-clear-p path) (ngit-wt-lstat path))))
                (when (and st (= (ngit-wt-mode st) ngit-mode-tree))
                  (push path dirs)
                  (push prefix blocked-dirs))))))
        (setq local (seq-remove (lambda (p) (member p dirs)) local)))
      (dolist (e writes)
        (let* ((path (aref e 0)) (prefix (concat path "/")))
          (dolist (u all-untracked)
            (unless (seq-some (lambda (dir) (string-prefix-p dir u)) blocked-dirs)
              (cond ((string-prefix-p prefix u) (push path dirs))
                    ((or (string= path u)
                         (string-prefix-p (concat (string-remove-suffix "/" u) "/") path))
                     (push u collisions))))))))
    (when (and local collisions)
      (setq collisions
            (seq-remove (lambda (p)
                          (and (seq-some (lambda (entry) (equal (aref entry 0) p)) writes)
                               (seq-some (lambda (path)
                                           (string-prefix-p (concat p "/") path))
                                         local)))
                        collisions)))
    (when (and local dirs)
      (setq dirs (seq-remove (lambda (dir)
                               (let ((prefix (concat dir "/")))
                                 (seq-some (lambda (path) (string-prefix-p prefix path)) local)))
                             dirs)))
    (ngit-merge--refuse local collisions dirs refusal-status)
    (let ((lock (ngit-repo-lock repo (ngit-index-file repo)))
          (fresh (make-hash-table :test 'equal))
          (checked (make-hash-table :test 'eql))
          (root (or (plist-get result :cache-tree) (ngit-ct-new)))
          (final nil)
          (ngit--checkout-attr-direction 'index-first)
          (ngit--checkout-attr-target image)
          ;; Recursive checkout can still use the old index for an
          ;; attribute file removed by this merge.
          (ngit--checkout-attr-fallback (and ngit-merge-recursive-order old))
          (ngit--checkout-attr-cache (make-hash-table :test 'equal)))
      (unwind-protect
          (progn
            ;; Attribute resolution during checkout sees the complete target.
            (aset index 0 merged)
            (aset index 8 (plist-get result :resolve-undo))
            (dolist (e deletes)
              ;; A submodule that stays one keeps its directory.
              (unless (and (= (aref e 2) #o160000)
                           (seq-some (lambda (n) (and (= (aref n 2) #o160000)
                                                      (equal (aref n 0) (aref e 0))))
                                     merged))
                (ngit--unlink-entry repo e)))
            (dolist (e writes)
              ;; Conflicted paths are written out wherever they are.
              (puthash (aref e 0)
                       (or (and skipping
                                (let ((x (ngit-index-lookup merged (aref e 0))))
                                  (and x (= (aref x 3) 0)
                                       (ngit-sparse-withhold repo index skipping nil e))))
                           (ngit-checkout-entry
                            repo e t
                            (and raw-checkout (cdr (gethash (aref e 0) raw-checkout)))))
                       fresh))
            (setq i 0)
            (while (< i (length merged))
              (let* ((e (aref merged i)) (path (aref e 0))
                     (prev (unless sparse (ngit-index-lookup old path))))
                (push (if (= (aref e 3) 0)
                          (or (gethash path fresh)
                              (and (not sparse) (ngit-merge--same e prev) prev) e)
                        e) final))
              (setq i (1+ i)))
            (setq final (vconcat (nreverse final)))
            (unless (plist-get result :cache-tree) (ngit-ct-update repo root image))
            (dolist (path (plist-get result :conflicts)) (ngit-ct-invalidate root path))
            (when (aref repo 7)
              ;; Stat verification while writing the index must use the
              ;; attributes of the installed worktree.
              (let ((attributes-p
                     (lambda (entry)
                       (equal (file-name-nondirectory (aref entry 0)) ".gitattributes"))))
                (when (or (seq-some attributes-p writes) (seq-some attributes-p deletes))
                  (aset repo 7 nil))))
            (ngit-commit-lock lock (ngit-index-bytes repo index final root checked))
            (when ngit-merge--capture-stat-attrs
              (setq ngit-merge--capture-stat-attrs
                    (or (aref repo 7) (make-hash-table :test 'equal))))
            (setq lock nil)
            (aset repo 6 nil) (aset repo 7 nil))
        (when lock (ngit-unlock lock))))
    (when skipping (ngit-sparse-after repo t))
    (unless (or ngit-merge-resolve-strategy
                (plist-get result :keep-auto-merge))
      (ngit-ref-write repo "AUTO_MERGE" (ngit-hex (ngit-merge-result-tree result))))
    (unless (and (eq quiet 'rebase) (not (or (plist-get result :conflicted)
                                          (plist-get result :conflicts))))
      (when (and ngit-merge-resolve-strategy
                 (or (plist-get result :conflicts)
                     (seq-some (lambda (msg) (string-prefix-p "Auto-merging " msg))
                               (plist-get result :messages))))
        (ngit--emit "Simple merge failed, trying Automatic merge.\n"))
      (dolist (msg (plist-get result :messages))
        (cond ((or (and ngit-merge-suppress-auto-merging
                        (string-prefix-p "Auto-merging " msg))
                   (and ngit-merge-resolve-strategy
                        (string-prefix-p "CONFLICT" msg))))
              ((string-prefix-p "warning: " msg)
               (if ngit-merge-recursive-order
                   (ngit-native-write-stderr (concat msg "\n"))
                 (ngit--emit msg "\n")))
              ((> ngit-merge-verbosity 0) (ngit--emit msg "\n")))))
    result))

(provide 'ngit-merge-tree)
;;; ngit-merge-tree.el ends here
