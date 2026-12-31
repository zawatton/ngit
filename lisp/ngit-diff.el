;;; ngit-diff.el --- the diff command -*- lexical-binding: t; -*-

;;; Commentary:

;; `diff' between the index and the work tree, a tree and the index
;; (--cached), a tree and the work tree, or two trees, printed as git's
;; default patch output (diff.c builtin_diff / fill_metainfo) or with
;; --name-only / --name-status.  Hunks come from the xdiff port; rename
;; detection uses the shared diffcore algorithm.

;;; Code:

(require 'ngit-status)
(require 'ngit-xdiff)
(declare-function ngit-commit "ngit-log" (hex))
(declare-function ngit--config-entry-int "ngit-config" (entry origin))
(declare-function ngit-parse-commit-object "ngit-log" (repo commit))
(declare-function ngit-merge-bases "ngit-log" (repo one twos))
(declare-function ngit-native-write-stderr "ngit-native" (string))
(declare-function ngit-verify-paths "ngit-cli" (repo arg rest dashdash failure))
(declare-function ngit-diff-stat--counts-separator-p "ngit-diff-stat" (repo formats))
(declare-function ngit-verify-non-filename "ngit-cli" (repo arg))
(declare-function ngit-cli-options--long-option-prefix-p "ngit-cli-options"
                  (command arg))

(defvar ngit-wt--items)
(defvar ngit-wt--strict-links)
(defvar ngit-dp--command)
(defvar ngit-dp--formats)
(defvar ngit-dp--context)
(defvar ngit-dp--reverse)
(defvar ngit-dp--quiet)
(defvar ngit-dp--changed)
(defvar ngit-dp--quick-hit)
(defvar ngit-dp--stage)
(defvar ngit-dp--merge)
(defvar ngit-dp--all-paths)
(defvar ngit-dp--recursive)
(defvar ngit-dp--trees)
(defvar ngit-dp--missing)
(defvar ngit-dp--cached)
(defvar ngit-dp--root)
(defvar ngit-dp--stdin)
(defvar ngit-dp--merge-base)
(defvar ngit-dp--commit-id)
(defvar ngit-dp--pretty)
(defvar ngit-dp--abbrev-commit)
(defvar ngit-dp--shown)
(defvar ngit-dp--renames)
(defvar ngit-dp--minimum)
(defvar ngit-dp--copies)
(defvar ngit-dp--harder)
(defvar ngit-dp--break)
(defvar ngit-dp--rename-limit)
(defvar ngit-dp--order)
(defvar ngit-dp--relative)
(defvar ngit-dp--items)
(defvar ngit-dp--prefix-cache)
(defvar ngit--rv-repo)
(defvar ngit--cg-count)
(defvar ngit-rename-limit-warning)
(defvar ngit-diff-format--src-prefix nil)
(defvar ngit-diff-format--dst-prefix nil)
(defvar ngit-diff-format--line-prefix nil)
(defvar ngit-diff-format--indicator-new nil)
(defvar ngit-diff-format--indicator-old nil)
(defvar ngit-diff-format--indicator-context nil)
(defvar ngit-diff-stat--width nil)
(defvar ngit-diff-stat--name-width nil)
(defvar ngit-diff-stat--graph-width nil)
(defvar ngit-diff-stat--count nil)
(defvar ngit-diff-stat--compact-summary nil)
(defvar ngit-diff-stat--dirstat nil)
(defvar ngit-diff-stat--dirstat-cumulative nil)
(defvar ngit-diff--irreversible-delete nil)
(defvar ngit-diff--force-text nil)
(defvar ngit-diff--filter nil)
(defvar ngit-diff--rotate-to nil)
(defvar ngit-diff--skip-to nil)
(defvar ngit-diff--function-context nil)
(defvar ngit-diff--inter-hunk-context 0)
(defvar ngit--config-entry-origins)
(defvar ngit-diff-helper--results nil)
(defvar ngit-diff--color-moved-mode)
(declare-function ngit-diff-helper-external "ngit-diff-helper" (repo path))
(declare-function ngit-diff-helper-conversion "ngit-diff-helper" (repo path mode))
(declare-function ngit-diff-helper-convert "ngit-diff-helper"
                  (repo conversion path mode data bin &optional worktree))
(declare-function ngit-diff-helper-run-external "ngit-diff-helper"
                  (repo external name other sides metainfo &optional quiet))
(declare-function ngit-diff-helper-run-change "ngit-diff-helper"
                  (repo external change &optional quiet))
(declare-function ngit-diff-helper-exit-changes-p "ngit-diff-helper"
                  (repo changes formats out context))
(declare-function ngit-diff-helper-expand "ngit-diff-helper" (text &optional divert))

(defvar ngit-diff--context-defaults nil
  "Cache of `ngit-diff-context-defaults': (ENTRIES CONTEXT . INTER-HUNK).")

(defun ngit-diff-context-defaults (repo)
  "Return (CONTEXT . INTER-HUNK) from diff.context and diff.interHunkContext.
As git_diff_ui_config, every occurrence is parsed in source order with
git_config_int, and a negative value is a bad config variable.  The
defaults are 3 and 0; -U and --inter-hunk-context override them."
  (let ((entries (ngit-config-entries repo)))
    (if (and ngit-diff--context-defaults
             (eq (car ngit-diff--context-defaults) entries))
        (cdr ngit-diff--context-defaults)
      (let ((context 3) (inter 0))
        (dolist (entry entries)
          (when (member (car entry) '("diff.context" "diff.interhunkcontext"))
            (let* ((origin (and ngit--config-entry-origins
                                (gethash entry ngit--config-entry-origins)))
                   (n (ngit--config-entry-int entry origin)))
              (when (< n 0)
                (let ((where (if (consp origin) (car origin) origin)))
                  (if (equal where "command line:")
                      (ngit--die "fatal: unable to parse '%s' from command-line config"
                                 (car entry))
                    (ngit--die "fatal: bad config variable '%s' in file '%s' at line %s"
                               (car entry)
                               (if (and where (string-prefix-p "file:" where))
                                   (substring where 5) where)
                               (or (and (consp origin) (cdr origin)) "?")))))
              (if (string= (car entry) "diff.context")
                  (setq context n)
                (setq inter n)))))
        (setq ngit-diff--context-defaults (cons entries (cons context inter)))
        (cons context inter)))))
(defvar ngit-diff--pickaxe nil)
(defvar ngit-convert-warning-observer nil)
(defvar ngit-diff--pickaxe-regex nil)
(defvar ngit-diff--pickaxe-all nil)
(defvar ngit-diff--ita-visible nil)
(defvar ngit-diff--check nil)
(defvar ngit-diff--check-lines nil)
(defvar ngit-diff--rename-empty t)
(defvar ngit-diff--ignore-submodules nil)
(defvar ngit-diff--ws-error-highlight nil)

(defun ngit-diff--prefix-config (repo)
  "Return (NOPREFIX MNEMONIC SRCPREFIX DSTPREFIX) from REPO's config."
  (let ((noprefix nil) (mnemonic nil) (src nil) (dst nil))
    (dolist (entry (ngit-config-entries repo))
      (pcase (car entry)
        ("diff.noprefix"
         (setq noprefix (ngit--config-boolean-value (cdr entry) "diff.noprefix")))
        ("diff.mnemonicprefix"
         (setq mnemonic (ngit--config-boolean-value (cdr entry) "diff.mnemonicPrefix")))
        ("diff.srcprefix" (setq src (cdr entry)))
        ("diff.dstprefix" (setq dst (cdr entry)))))
    (list noprefix mnemonic src dst)))

(defun ngit--commit-file-patch-key (repo change)
  "Return CHANGE's normalized patch-key contribution in REPO."
  (let* ((path (aref change 0))
         (old-mode (aref change 2))
         (old-bin (aref change 3))
         (new-mode (aref change 4))
         (new-bin (aref change 5))
         (old (ngit--diff-blob repo old-mode old-bin))
         (new (ngit--diff-blob repo new-mode new-bin))
         (diff (cdr (assoc "diff" (ngit-attrs repo path '("diff")))))
         ;; Match diff_filespec_load_driver: unknown names use the default,
         ;; while configured driver subsections select a real driver.
         (driver
          (if (and (stringp diff)
                   (or (member diff '("ada" "bash" "bibtex" "cpp" "csharp" "css"
                                      "dts" "elixir" "fortran" "fountain" "golang"
                                      "html" "java" "kotlin" "markdown" "matlab"
                                      "objc" "pascal" "perl" "php" "python"
                                      "ruby" "rust" "scheme" "tex" "default"))
                       (seq-some
                        (lambda (entry)
                          (let ((prefix (concat "diff." diff ".")))
                            (and (string-prefix-p prefix (car entry))
                                 (not (string-search "." (car entry) (length prefix))))))
                        (ngit-config-entries repo))))
              diff "default"))
         (binary-key (concat "diff." driver ".binary"))
         (driver-binary (ngit-config-get repo binary-key))
         (binary
          (cond ((eq diff 'unset) t)
                ((eq diff 'set) nil)
                ((and driver-binary
                      (not (and (stringp driver-binary)
                                (string= (downcase driver-binary) "auto"))))
                 (ngit--config-boolean-value driver-binary binary-key))
                (t (or (string-match-p "\0" (substring old 0 (min 8000 (length old))))
                       (string-match-p "\0" (substring new 0 (min 8000 (length new))))))))
         (parts nil))
    ;; File paths and mode changes are metadata in diff_get_patch_id.  Strip
    ;; the ASCII whitespace which patch_id_consume_line removes from headers.
    (push (concat "\0file\0"
                  (replace-regexp-in-string "[ \t\r\n\013\014]" "" path)
                  "\0") parts)
    (unless (= old-mode new-mode)
      (push (format "\0mode\0%d\0%d\0" old-mode new-mode) parts))
    (if binary
        (push (concat "\0binary\0"
                      (if old-bin (ngit-hex old-bin) ngit-hash-null) "\0"
                      (if new-bin (ngit-hex new-bin) ngit-hash-null)) parts)
      (dolist (line (split-string
                     (let ((ngit-xdiff--whitespace-options nil))
                       (ngit-xdiff-unified old new 3 t)) "\n"))
        (when (and (> (length line) 0) (memq (aref line 0) '(?+ ?- ?\s)))
          (push (replace-regexp-in-string "[ \t\r\n\013\014]" "" line) parts))))
    ;; Stable patch IDs sort normalized file keys, not raw tree paths.
    (apply #'concat (sort parts #'string<))))

(defun ngit-commit-patch-key (repo commit &optional path-match-predicate)
  "Return Git-style patch identity for single-parent COMMIT in REPO.
Return nil for merges, which patch_id_defined in patch-ids.c skips; return
the non-nil empty string for an empty patch.
PATH-MATCH-PREDICATE, when non-nil, receives each changed path and mode and
scopes the diff as cherry_pick_list does.  Root commits compare against the
empty tree.  The stable normalization follows commit_patch_id and
diff_get_patch_id: rename detection is not run, hunk coordinates are omitted,
and ASCII whitespace is removed from paths and text lines."
  (require 'ngit-log)
  (ngit-parse-commit-object repo commit)
  (let ((parents (aref commit 11)))
    (when (<= (length parents) 1)
      (let ((parent (car parents)) (parts nil))
        (when parent (ngit-parse-commit-object repo parent))
        (let* ((old-tree (and parent (ngit-unhex (aref parent 4))))
               (new-tree (ngit-unhex (aref commit 4)))
               (changes (sort (ngit-diff-trees repo old-tree new-tree)
                              (lambda (a b) (string< (aref a 0) (aref b 0))))))
          (dolist (change changes)
            (when (or (null path-match-predicate)
                      (funcall path-match-predicate
                               (aref change 0)
                               (if (= (aref change 4) 0)
                                   (aref change 2) (aref change 4))))
              (push (ngit--commit-file-patch-key repo change) parts)))
          (if parts (apply #'concat (sort parts #'string<)) ""))))))

(defvar ngit-diff--relative-prefix ""
  "Root-relative display prefix for the current diff command.")

(defvar ngit--attr-skip-index)
(defvar ngit-diff-stat--index-attributes)
(defvar ngit-attr-diagnostic-context)
(defvar ngit-diff--patch-whitespace-diagnostics nil
  "Separate attribute diagnostic context for text patch whitespace rules.")
(defvar ngit-diff--abbrev-length nil
  "Diff-local object name width, or nil to use core.abbrev.")
(defvar ngit-diff--full-index nil
  "Non-nil when the current diff command prints full object names.")
(defvar ngit-diff--raw-no-abbrev nil
  "Non-nil when raw output must print full object names.")
(defvar ngit-diff--zero nil
  "Non-nil when diff path records use unquoted NUL-terminated paths.")
(defvar ngit-diff--tag-machine-records nil
  "Non-nil when machine records are tagged for graph-aware log output.")
(defvar ngit-diff--suppress-machine-graph-prefix nil
  "Non-nil when a tagged record consumes but does not emit graph padding.")
(defconst ngit-diff--color-opaque-start 'ngit-diff--color-opaque-start)
(defconst ngit-diff--color-opaque-end 'ngit-diff--color-opaque-end)
(defvar ngit-diff--color-opaque-used nil)
(defun ngit-diff--color-opaque-mark (marker)
  "Mark an opaque -z output boundary (diff.c:diff_flush)."
  (when (and ngit--pp-color ngit-diff--zero)
    (setq ngit-diff--color-opaque-used t)
    (push marker ngit--out)))

(defun ngit-diff--output-path (path)
  "Return PATH as emitted by diff name formats (see diff.c:diff_flush)."
  (if ngit-diff--zero path (ngit-quote-path path)))

(defun ngit-diff--emit-machine-record (record)
  "Emit RECORD, tagging it when graph-aware log output is being built."
  (if ngit-diff--tag-machine-records
      (push (list 'ngit-diff-machine-record ngit-diff--suppress-machine-graph-prefix record)
            ngit--out)
    (ngit--emit record)))

(defun ngit--rewrite-percent (change)
  "Return CHANGE's stored dissimilarity as a Git percentage, or nil."
  (and (memq (aref change 1) '(?M ?T)) (> (length change) 9)
       (numberp (aref change 9)) (> (aref change 9) 0)
       (/ (* (aref change 9) 100) ngit-max-score)))

(defun ngit--diff-status-label (change)
  "Return the status field for CHANGE in a name-status format."
  (let ((status (aref change 1)))
    (cond ((memq status '(?R ?C))
           (format "%c%03d" status (ngit-similarity-percent change)))
          ((and (memq status '(?M ?T)) (ngit--rewrite-percent change))
           (format "%c%03d" status (ngit--rewrite-percent change)))
          (t (string (if (eq (aref change 6) 'ita) ?A status))))))

(defun ngit-diff--emit-name-record (status path &optional old-path)
  "Emit a name-only or name-status record for PATH.
STATUS is nil for name-only; OLD-PATH adds a rename or copy source."
  (let ((term (if ngit-diff--zero "\0" "\n"))
        (sep (if ngit-diff--zero "\0" "\t")))
    (let ((record
           (if (null status)
               (concat (ngit-diff--output-path path) term)
             (concat status sep
                     (if old-path (concat (ngit-diff--output-path old-path) sep) "")
                     (ngit-diff--output-path path) term))))
      (ngit-diff--emit-machine-record record))))

(defun ngit-diff--emit-raw (repo changes &optional new-zero hash-candidates old-zero reverse)
  "Lazily emit CHANGES in Git's raw format."
  (require 'ngit-diff-format)
  (ngit-diff-format--emit-raw repo changes new-zero hash-candidates old-zero reverse))

(defun ngit-diff--emit-combined-raw (repo change)
  "Lazily emit combined raw record CHANGE."
  (require 'ngit-diff-format)
  (ngit-diff-format--emit-combined-raw repo change))

(defun ngit-diff--display (path)
  (let ((n (length ngit-diff--relative-prefix)))
    (when (and (> n 0) (< n (length path)) (= (aref path n) ?/))
      (setq n (1+ n)))
    (substring path n)))

(defvar ngit-diff--blob-pair nil
  "Whether the diff queue compares a blob with another blob or file.")

(defun ngit-diff--blob-change (repo revs operands paths reverse formats)
  "Build a change for the blob operands, or a blob and work-tree path."
  (let* ((old-context (cdar operands))
         (new-context (cdadr operands))
         (old-mode (or (cdr old-context) #o100644))
         (old-path (or (car old-context) (caar operands) (car revs)))
         (old-bin (ngit-unhex (car revs)))
         (new-path (if paths (ngit--pathspec-item repo (car paths))
                     (or (car new-context) (caadr operands) (cadr revs))))
         (new-mode (or (cdr new-context) #o100644))
         (new-bin (and (cadr revs) (ngit-unhex (cadr revs))))
         (new-data nil))
    (when paths
      (ngit-wt-setup (ngit-repo-toplevel repo))
      (let ((st (and new-path (ngit-wt-lstat new-path))))
        (when (or (null st) (equal new-path ""))
          (ngit--die "fatal: failed to stat '%s': No such file or directory" new-path))
        (unless (memq (logand (aref st 0) ngit-s-ifmt) (list ngit-s-ifreg ngit-s-iflnk))
          (ngit--die "fatal: '%s': not a regular file or symlink" new-path))
        ;; Git swaps the filespecs before loading the work-tree side, whose
        ;; object name is null.  It then tries to read that name as a blob.
        (setq new-mode (ngit-wt-mode st))
        (when (and reverse
                   (or (= old-mode new-mode)
                       (seq-some (lambda (f) (memq f '(patch stat shortstat numstat dirstat))) formats)))
          (ngit--die "fatal: unable to read %s" ngit-hash-null))
        (setq new-data (ngit-wt-content repo new-path st 'diff)
              new-bin (ngit-hash-blob new-data))))
    (let ((change (ngit--pair new-path old-mode old-bin new-mode new-bin)))
      (when change
        (aset change 7 new-data)
        (unless (equal old-path new-path) (aset change 8 old-path))
        (list change)))))

(defun ngit-diff--reverse-change (repo change)
  "Return CHANGE with its old and new sides swapped (diff.c:diff_change)."
  (let* ((c (copy-sequence change))
         (path (aref c 0)) (status (aref c 1))
         (old-mode (aref c 2)) (old-bin (aref c 3))
         (new-mode (aref c 4)) (new-bin (aref c 5))
         (new-data (aref c 7))
         (old-data nil)
         (worktree-bin (or new-bin
                           (and new-data
                                (let ((bin (ngit-hash-blob new-data)))
                                  (puthash bin new-data ngit--diff-blob-cache)
                                  bin)))))
    (when (and new-data worktree-bin ngit--spec-data-table)
      (puthash worktree-bin new-data ngit--spec-data-table))
    ;; diff_change swaps filespecs before diffcore; preserve a work-tree
    ;; blob's data when it becomes the new side.
    (aset c 0 (or (aref c 8) path))
    (aset c 1 (cond ((= status ?A) ?D) ((= status ?D) ?A) (t status)))
    (while (< (length c) 11) (setq c (vconcat c (vector nil))))
    (aset c 10 new-data)
    (aset c 2 new-mode) (aset c 3 worktree-bin)
    (aset c 4 old-mode) (aset c 5 old-bin)
    (when (or (eq (aref c 6) 'ita)
              (and (listp (aref c 6)) (memq 'ita (aref c 6))))
      (aset c 6 (if (listp (aref c 6))
                    (delq 'ita (copy-sequence (aref c 6))) nil)))
    (aset c 7 old-data)
    (aset c 8 nil)
    ;; For a rename pair, the two display paths exchange roles.
    (when (and (or ngit-diff--blob-pair (= status ?R)) (aref change 8))
      (aset c 0 (aref change 8))
      (aset c 8 path))
    c))

(defvar ngit--diff-blob-cache (make-hash-table :test 'equal)
  "Object id -> content of recent blobs read by `ngit--diff-blob'.")

(defvar ngit--diff-blob-bytes 0)
(defvar ngit--spec-data-table nil)

(defconst ngit--diff-blob-limit (* 48 1024 1024)
  "Bytes of blob content `ngit--diff-blob' keeps before starting afresh.")

(defun ngit--diff-blob-split-p (bin)
  "Non-nil when blob BIN is cached with its split records."
  (let ((s (and bin (gethash bin ngit--diff-blob-cache))))
    (and s (gethash s ngit-xdiff--split-shared-cache) t)))

(defun ngit--diff-blob (repo mode bin)
  "Return the content of side (MODE BIN) as git diffs it.
The same blob comes back as the same string while it is cached (loose
objects are otherwise read afresh), so `ngit-xdiff--split-shared' finds
its records again; callers must not modify it."
  (cond ((null bin) "")
        ((= mode ngit-mode-gitlink) (concat "Subproject commit " (ngit-hex bin) "\n"))
        (t (or (and ngit--spec-data-table
                    (gethash bin ngit--spec-data-table))
               (gethash bin ngit--diff-blob-cache)
               (let ((data (cdr (ngit-read-object repo bin))))
                 (when (> (+ ngit--diff-blob-bytes (length data)) ngit--diff-blob-limit)
                   (clrhash ngit--diff-blob-cache)
                   (setq ngit--diff-blob-bytes 0)
                   ;; Re-read blobs come back as new strings: records keyed
                   ;; by the old ones would only pin memory.
                   (ngit-xdiff--split-shared-clear))
                 (setq ngit--diff-blob-bytes (+ ngit--diff-blob-bytes (length data)))
                 (puthash bin data ngit--diff-blob-cache))))))

(defvar ngit-diff--attr-memo nil
  "Alist (PATH . VALUE) of diff attributes already looked up for the file
pair being emitted, so that the pair costs one lookup per path.")

(defvar ngit-diff--driver-attrs nil
  "(ATTR-A ATTR-B): diff attributes of the old and new path of the pair being
emitted, which select the userdiff drivers; nil outside a pair.")

(defvar ngit--userdiff-default-memo nil
  "(ENTRIES . FOUND) of `ngit--userdiff-default-p'.")

(defun ngit--diff-attr (repo path)
  "The `diff' attribute of PATH: `set', `unset', a string or `unspecified'."
  (let ((hit (assoc path ngit-diff--attr-memo)))
    (if hit (cdr hit)
      (cdr (assoc "diff" (ngit-attrs repo path '("diff")))))))

(defun ngit--regular-mode-p (mode)
  "Whether MODE is a regular file's, the only kind userdiff drivers apply to."
  (and mode (= (logand mode #o170000) #o100000)))

(defun ngit--userdiff-default-p (repo)
  "Whether REPO's config sets up the built-in default driver (diff.default.*).
Files without a diff attribute then use that driver (userdiff.c
userdiff_find_by_name (\"default\")); the scan is repeated only when the
config changes."
  (let ((entries (ngit-config-entries repo)))
    (if (and ngit--userdiff-default-memo (eq (car ngit--userdiff-default-memo) entries))
        (cdr ngit--userdiff-default-memo)
      (let ((found (and (seq-some (lambda (e) (string-prefix-p "diff.default." (car e)))
                                  entries)
                        t)))
        (setq ngit--userdiff-default-memo (cons entries found))
        found))))

(defun ngit--userdiff-needed-p (repo attr)
  "Whether a file with diff attribute ATTR can use a non-default driver."
  (or (stringp attr) (ngit--userdiff-default-p repo)))

(defvar ngit-diff--ext-diff nil
  "Whether external diff programs may run.")
(defvar ngit-diff--textconv nil
  "Whether text conversions apply.")
(defvar ngit-diff--queue-total 0
  "File pairs in the queue being shown (GIT_DIFF_PATH_TOTAL).")
(defvar ngit-diff--difftool nil
  "Difftool invocation parameters, bound only while `difftool' dispatches diff.")
(declare-function ngit-difftool--run-changes "ngit-difftool"
                  (repo changes trust prompt tool dir-diff symlinks extcmd))
(defvar ngit-diff--helpers-memo nil
  "(ENTRIES . FOUND) of `ngit-diff--helpers-p'.")

(defun ngit-diff--helpers-p (repo)
  "Whether REPO's config or the environment names a textconv or external diff.
Nothing else loads ngit-diff-helper.el."
  (or (and (getenv "GIT_EXTERNAL_DIFF") t)
      (and repo
           (let ((entries (ngit-config-entries repo)))
             (unless (and ngit-diff--helpers-memo
                          (eq (car ngit-diff--helpers-memo) entries))
               (setq ngit-diff--helpers-memo
                     (cons entries
                           (and (seq-some
                                 (lambda (e)
                                   (and (string-prefix-p "diff." (car e))
                                        (string-match-p
                                         "\\`diff\\.\\(?:external\\|\\(?:.\\|\n\\)+\\.\\(?:command\\|textconv\\|ngittextconv\\)\\)\\'"
                                         (car e))))
                                 entries)
                                t))))
             (cdr ngit-diff--helpers-memo)))))

(defun ngit-diff--external (repo path)
  "The external diff, (COMMAND . TRUST), that shows PATH, or nil."
  (when (and ngit-diff--ext-diff (ngit-diff--helpers-p repo))
    (require 'ngit-diff-helper)
    (ngit-diff-helper-external repo path)))

(defun ngit-diff--conversion (repo path mode)
  "The text conversion of the MODE side of PATH, or nil."
  (when (and ngit-diff--textconv (ngit-diff--helpers-p repo))
    (require 'ngit-diff-helper)
    (ngit-diff-helper-conversion repo path mode)))

(defun ngit-diff--external-first (repo changes)
  "CHANGES in the order their patches are written.
With --color-moved Git holds its own text back until the end, so the output of
external diffs comes first."
  (if (not (and ngit-diff--color-moved-mode ngit-diff--ext-diff (ngit-diff--helpers-p repo)))
      changes
    (let ((external nil) (own nil))
      (dolist (c changes)
        (if (ngit-diff--external repo (or (aref c 8) (aref c 0)))
            (push c external)
          (push c own)))
      (nconc (nreverse external) (nreverse own)))))

(defun ngit-diff--emit-unmerged (repo path)
  "Report the unmerged PATH, through an external diff when it has one."
  (let ((external (ngit-diff--external repo path)))
    (if external
        (ngit-diff-helper-run-external repo external (ngit-diff--display path) nil nil nil)
      (ngit--emit "* Unmerged path " (ngit-diff--display path) "\n"))))

(defun ngit--pair-find-func (repo)
  "Hunk-header function for the pair in `ngit-diff--driver-attrs', or nil.
nil keeps the default matcher; the userdiff module loads only when a driver
can apply."
  (let ((a (car ngit-diff--driver-attrs)) (b (cadr ngit-diff--driver-attrs)))
    (when (and ngit-diff--driver-attrs
               (or (ngit--userdiff-needed-p repo a) (ngit--userdiff-needed-p repo b)))
      (require 'ngit-userdiff)
      (ngit-userdiff-find-func repo a b))))

(defun ngit--pair-word-regex (repo)
  "Word regex of the userdiff driver of the pair in `ngit-diff--driver-attrs', or nil."
  (let ((a (car ngit-diff--driver-attrs)) (b (cadr ngit-diff--driver-attrs)))
    (when (and ngit-diff--driver-attrs
               (or (ngit--userdiff-needed-p repo a) (ngit--userdiff-needed-p repo b)))
      (require 'ngit-userdiff)
      (ngit-userdiff-word-regex repo a b))))

(defun ngit--binary-p (repo path data &optional other-data)
  "Whether DATA (or optional OTHER-DATA) is binary for PATH in REPO."
  (let* ((diff (and repo (ngit--diff-attr repo path)))
         ;; diff.<driver>.binary: t or nil decides; `auto' checks for NULs.
         (setting (cond ((memq diff '(set unset)) 'auto)
                        ((and repo (ngit--userdiff-needed-p repo diff))
                         (require 'ngit-userdiff)
                         (ngit-userdiff-binary repo diff))
                        (t 'auto))))
    (cond ((eq diff 'unset) t)
          ((eq diff 'set) nil)
          ((not (eq setting 'auto)) setting)
          ;; git looks for a NUL in the first 8000 bytes.  A native search
          ;; of the whole string beats a regexp match on a copied head.
          ;; OTHER-DATA lets callers with one path but two sides share the
          ;; attribute lookup while checking each side independently.
          (t (or (let ((nul (string-search "\0" data)))
                   (and nul (< nul 8000)))
                 (and other-data
                      (let ((nul (string-search "\0" other-data)))
                        (and nul (< nul 8000)))))))))

(defun ngit--abbrev-bin (repo bin &optional full-index)
  "Format BIN for diff output, using FULL-INDEX when non-nil.
A nil BIN is Git's all-zero object ID.  Without FULL-INDEX, use the
command's configured abbreviation width."
  ;; diff.c's OPT__ABBREV feeds fill_metainfo, whose explicit widths use
  ;; find_unique_abbrev_r with MINIMUM_ABBREV (4).
  (let ((hex (if bin (ngit-hex bin) ngit-hash-null)))
    (if full-index hex
      (if repo (ngit-abbrev repo hex ngit-diff--abbrev-length)
        (substring hex 0 (min (length hex)
                             (or ngit-diff--abbrev-length
                                 (ngit-default-abbrev nil))))))))

(defun ngit-diff--parse-abbrev (arg)
  "Parse `--abbrev=ARG' as Git's minimum diff object name width."
  ;; handle_revision_opt in revision.c converts with strtoul, stores in
  ;; unsigned int, then applies MINIMUM_ABBREV (4).  Model 64-bit unsigned
  ;; saturation and the narrowing cast explicitly so large values wrap as C.
  (let* ((ulong-max (1- (ash 1 64)))
         (negative nil)
         (digits nil)
         parsed)
    (when (string-match "\\`[ \t\n\r\f\v]*\\([+-]?\\)\\([0-9]+\\)" arg)
      (setq negative (string= (match-string 1 arg) "-")
            digits (match-string 2 arg)
            parsed (ngit-diff--parse-c-magnitude digits ulong-max)))
    (let ((value (or (car parsed) 0)) (overflow (cdr parsed)))
      (unless overflow
        (when negative (setq value (logand (- value) ulong-max))))
      (let ((width (logand value #xffffffff)))
        (max 4 (min ngit-hash-hex width))))))

(defun ngit-diff--parse-c-magnitude (digits limit)
  "Parse decimal DIGITS, saturating at LIMIT.
Return (VALUE . OVERFLOW), where OVERFLOW marks a value above LIMIT."
  (let ((value 0) (overflow nil))
    (dolist (c (string-to-list digits))
      (let ((digit (- c ?0)))
        (if (> value (/ (- limit digit) 10))
            (setq overflow t value limit)
          (unless overflow (setq value (+ (* value 10) digit))))))
    (cons value overflow)))

(defun ngit--xdiff-script (old new)
  "Return xdiff's line vectors and edit script for OLD and NEW."
  (let* ((recs1 (ngit-xdiff--split old))
         (recs2 (ngit-xdiff--split new))
         (n1 (length recs1)) (n2 (length recs2))
         (table (make-hash-table :test 'equal :size (+ n1 n2 1)))
         (counts (vector (make-vector (+ n1 n2 1) 0)
                         (make-vector (+ n1 n2 1) 0)))
         ha1 ha2 rchg1 rchg2 dstart dend1 dend2 r1 r2 lim i)
    (puthash :count 0 table)
    (setq ha1 (ngit-xdiff--classify recs1 table counts 0))
    (setq ha2 (ngit-xdiff--classify recs2 table counts 1))
    (setq rchg1 (make-vector (+ n1 2) 0))
    (setq rchg2 (make-vector (+ n2 2) 0))
    (setq i 0 lim (min n1 n2))
    (while (and (< i lim) (eq (aref ha1 i) (aref ha2 i)))
      (setq i (1+ i)))
    (setq dstart i lim (- lim i) i 0)
    (while (and (< i lim)
                (eq (aref ha1 (- n1 1 i)) (aref ha2 (- n2 1 i))))
      (setq i (1+ i)))
    (setq dend1 (- n1 i 1) dend2 (- n2 i 1))
    (setq r1 (ngit-xdiff--cleanup ha1 n1 dstart dend1 (aref counts 1) rchg1))
    (setq r2 (ngit-xdiff--cleanup ha2 n2 dstart dend2 (aref counts 0) rchg2))
    (let* ((nreff1 (length (car r1))) (nreff2 (length (car r2)))
           (ndiags (+ nreff1 nreff2 3)))
      (setq ngit-xdiff--kvdf (make-vector (+ ndiags 1) 0))
      (setq ngit-xdiff--kvdb (make-vector (+ ndiags 1) 0))
      (setq ngit-xdiff--koff (1+ nreff2))
      (setq ngit-xdiff--mxcost (max (ngit-xdiff--bogosqrt ndiags)
                                    ngit-xdiff--max-cost-min))
      (ngit-xdiff--recs-cmp (cdr r1) (car r1) rchg1 0 nreff1
                            (cdr r2) (car r2) rchg2 0 nreff2 nil))
    (setq ngit-xdiff--kvdf nil ngit-xdiff--kvdb nil)
    (let ((xdf1 (vector n1 ha1 rchg1 recs1 (make-vector (max n1 1) -2)))
          (xdf2 (vector n2 ha2 rchg2 recs2 (make-vector (max n2 1) -2))))
      (ngit-xdiff--change-compact xdf1 xdf2)
      (ngit-xdiff--change-compact xdf2 xdf1))
    (vector recs1 recs2 (ngit-xdiff--build-script rchg1 n1 rchg2 n2))))

(defun ngit-diff--whitespace-visible-changes-p (repo changes &optional context)
  "Whether CHANGES contain patch-visible changes under xdiff whitespace flags.
This check is only needed for exit-code and quiet handling; diff.c's
diff_flush bases these results on content after whitespace matching."
  (seq-some
   (lambda (c)
     (let ((status (aref c 1)))
       (or (ngit--unmerged-stages c)
           ;; Additions, deletions, renames, and mode changes remain visible
           ;; even when their text lines compare equal.
           (not (and (= status ?M) (= (aref c 2) (aref c 4))))
           (let* ((old-path (or (aref c 8) (aref c 0)))
                  (old (or (and (> (length c) 10) (aref c 10))
                           (ngit--diff-blob repo (aref c 2) (aref c 3))))
                  (new (or (aref c 7) (ngit--diff-blob repo (aref c 4) (aref c 5))))
                  (binary (or (ngit--binary-p repo old-path old)
                              (ngit--binary-p repo (aref c 0) new))))
             (or binary
                 (not (string= (ngit-xdiff-unified old new (or context 3)) "")))))))
   changes))

(defun ngit-diff--exit-visible-changes-p (repo changes formats out &optional context)
  "Whether diff changes should set --exit-code for FORMATS and OUT."
  (cond ((memq out '(name-only name-status))
         (or changes nil))
        ((progn (require 'ngit-diff-stat)
                (ngit-diff-stat--counts-separator-p repo formats))
         (ngit-diff--whitespace-visible-changes-p repo changes context))
        ((memq 'raw formats) (or changes nil))
        ((or (memq 'patch formats)
             (memq 'none formats))
         (ngit-diff--whitespace-visible-changes-p repo changes context))
        ;; diff_flush does not use the content queue for summary-only output.
        (t nil)))

(defun ngit--unmerged-raw-mode (repo path)
  "Return PATH's raw work-tree mode, or zero when it is absent."
  (ngit-wt-setup (ngit-repo-toplevel repo))
  (let ((st (ngit-wt-lstat path)))
    (if st (ngit-wt-mode st) 0)))

(defun ngit--unmerged-gitlink-result (repo path)
  "Return combined-diff text for a gitlink work-tree PATH."
  (let* ((top (ngit-repo-toplevel repo))
         (dir (expand-file-name (decode-coding-string path 'utf-8) top))
         (populated (file-exists-p (expand-file-name ".git" dir)))
         (head (and populated
                    (ngit-with-other-repo
                      (ngit-resolve-ref (ngit-discover dir) "HEAD"))))
         (bin (and head (ngit-unhex head))))
    (concat "Subproject commit "
            (if bin (ngit-hex bin) ngit-hash-null) "\n")))

(defun ngit--emit-combined (repo c stage2 stage3 ctx)
  "Emit a two-parent combined work-tree diff for unmerged change C."
  (require 'ngit-diff-format)
  (ngit-wt-setup (ngit-repo-toplevel repo))
  ;; combine-diff.c's show_combined_header honors full-index, but ignores the
  ;; numeric --abbrev value and otherwise uses the configured width.
  (let* ((ngit-diff--abbrev-length nil)
         (path (aref c 0)) (st (ngit-wt-lstat path))
         (mode2 (aref stage2 2)) (mode3 (aref stage3 2))
         (bin2 (aref stage2 1)) (bin3 (aref stage3 1))
         (raw-mode (and st (ngit-wt-mode st)))
         (wt-mode (if (and raw-mode (/= raw-mode ngit-mode-tree)) raw-mode (aref c 4)))
         (result (if (= wt-mode ngit-mode-gitlink)
                     (ngit--unmerged-gitlink-result repo path)
                   (or (aref c 7) "")))
         (old2 (ngit--diff-blob repo mode2 bin2))
         (old3 (ngit--diff-blob repo mode3 bin3))
         ;; combine-diff.c looks the driver up by path, whatever the modes.
         (conversion (ngit-diff--conversion repo path #o100644))
         (result (if (and conversion st)
                     (ngit-diff-helper-convert repo conversion path wt-mode result nil t)
                   result))
         (old2 (if conversion (ngit-diff-helper-convert repo conversion path mode2 old2 bin2)
                 old2))
         (old3 (if conversion (ngit-diff-helper-convert repo conversion path mode3 old3 bin3)
                 old3))
         (quoted (ngit-quote-path path))
         (a-name (ngit-quote-path (concat "a/" path)))
         (b-name (ngit-quote-path (concat "b/" path)))
         (mode-diff (or (/= mode2 wt-mode) (/= mode3 wt-mode))))
    (ngit--emit "diff --cc " quoted "\nindex "
                (ngit--abbrev-bin repo bin2 ngit-diff--full-index) ","
                (ngit--abbrev-bin repo bin3 ngit-diff--full-index) ".."
                (ngit--abbrev-bin repo nil ngit-diff--full-index) "\n")
    (when mode-diff
      (if (= wt-mode 0)
          (ngit--emit "deleted file mode " (ngit--octal6 mode2) ","
                      (ngit--octal6 mode3) "\n")
        (ngit--emit "mode " (ngit--octal6 mode2) "," (ngit--octal6 mode3)
                    ".." (ngit--octal6 wt-mode) "\n")))
    (if (and (not conversion)
             (or (ngit--binary-p repo path old2) (ngit--binary-p repo path old3)
                 (ngit--binary-p repo path result)))
        (ngit--emit "Binary files differ\n")
      (ngit--emit "--- " a-name "\n+++ "
                  (if (= wt-mode 0) "/dev/null" b-name) "\n")
      (when st
        (ngit--emit (ngit--combined-hunks old2 old3 result ctx))))))

(defvar ngit-diff--binary-patch-function nil
  "Optional binary body emitter, dynamically bound by diff, stash, or mail patch output.")

(defun ngit-diff--emit-binary-patch (repo old new)
  "Emit an applicable binary patch for OLD and NEW in REPO."
  ;; In diff.c, fill_metainfo widens binary-pair IDs and builtin_diff
  ;; delegates the body to emit_binary_diff, which skips identical data.
  (unless (and (string-empty-p old) (string-empty-p new))
    (require 'ngit-binary-patch)
    (require 'ngit-write)
    (ngit-binary-patch-emit old new (ngit--loose-level repo))))

(defvar ngit-diff--mark-blank-eof nil
  "Non-nil while log colors its patches: each file's hunks are then
preceded by a line \"\\0E PRE POST\", the first old and new line
numbers of the blank lines git flags at the end of the new file
\(check_blank_at_eof) and other than default whitespace rules, for `ngit--color-log-diff' to read and drop.")

(defun ngit--rewrite-hunks (old new)
  "Return a complete deletion and insertion diff for OLD and NEW."
  (let* ((recs1 (ngit-xdiff--split-shared old))
         (recs2 (ngit-xdiff--split-shared new))
         (script (list (vector 0 0 (length recs1) (length recs2) nil))))
    (ngit-xdiff--emit recs1 recs2 script 0)))

(defvar ngit-diff--remerge-messages nil
  "Conflict diagnostics keyed by path for a remerge diff.")

(defvar ngit-diff--side-attribute-caches nil
  "Independent attribute caches when saving a stopped rebase patch.")

(defun ngit-diff--side-attribute (repo path side)
  (let ((ngit--attr-worktree-overlay-cache (aref ngit-diff--side-attribute-caches side)))
    (ngit--diff-attr repo path)))

(defvar ngit-diff--worktree-blob-reader nil
  "Optional reader for an unchanged worktree copy of a patch blob.")

(defun ngit--emit-patch-part (repo path-a path-b old-mode old-bin old-data new-mode new-bin
                                  new-data dirty rename ctx &optional reverse rewrite-score)
  "Emit one file pair; a nil BIN means that side is absent."
  (let* ((attr-a (cond ((not (ngit--regular-mode-p old-mode)) 'unspecified)
                       (ngit-diff--side-attribute-caches
                        (ngit-diff--side-attribute repo path-a 0))
                       (t (ngit--diff-attr repo path-a))))
         (attr-b (cond ((not (ngit--regular-mode-p new-mode)) 'unspecified)
                       (ngit-diff--side-attribute-caches
                        (ngit-diff--side-attribute repo path-b 1))
                       ((and (equal path-a path-b) (ngit--regular-mode-p old-mode)) attr-a)
                       (t (ngit--diff-attr repo path-b))))
         ;; Reused by `ngit--binary-p' and by the userdiff driver lookups.  An
         ;; absent side has the path of the other one, so it must not be listed.
         (ngit-diff--attr-memo (append (and (or old-bin old-data) (list (cons path-a attr-a)))
                                       (and (or new-bin new-data) (list (cons path-b attr-b)))))
         (ngit-diff--driver-attrs (list attr-a attr-b))
         (a-name (ngit-quote-path
                  (if (or ngit-diff-format--src-prefix ngit-diff-format--dst-prefix)
                      (ngit-diff-format--patch-path
                       (if reverse 'dst 'src) (ngit-diff--display path-a))
                    (concat (if reverse "b/" "a/") (ngit-diff--display path-a)))))
         (b-name (ngit-quote-path
                  (if (or ngit-diff-format--src-prefix ngit-diff-format--dst-prefix)
                      (ngit-diff-format--patch-path
                       (if reverse 'src 'dst) (ngit-diff--display path-b))
                    (concat (if reverse "a/" "b/") (ngit-diff--display path-b)))))
         (lbl-a (if old-bin a-name "/dev/null"))
         (lbl-b (if (or new-bin new-data) b-name "/dev/null"))
         (raw-old (or old-data
                      (and ngit-diff--worktree-blob-reader
                           (funcall ngit-diff--worktree-blob-reader repo path-a old-mode old-bin))
                      (ngit--diff-blob repo old-mode old-bin)))
         (raw-new (cond ((and new-bin (= new-mode ngit-mode-gitlink))
                     (concat "Subproject commit " (ngit-hex new-bin) (if dirty "-dirty" "") "\n"))
                    (new-data new-data)
                    (t (or (and ngit-diff--worktree-blob-reader
                                (funcall ngit-diff--worktree-blob-reader repo path-b new-mode new-bin))
                           (ngit--diff-blob repo new-mode new-bin)))))
         (conversion-a (and (or old-bin old-data) (ngit-diff--conversion repo path-a old-mode)))
         (conversion-b (and (or new-bin new-data) (ngit-diff--conversion repo path-b new-mode)))
         (old (if conversion-a
                  (ngit-diff-helper-convert repo conversion-a path-a old-mode raw-old old-bin
                                            (and old-data t))
                raw-old))
         (new (if conversion-b
                  (ngit-diff-helper-convert repo conversion-b path-b new-mode raw-new new-bin
                                            (and new-data t))
                raw-new))
         (binary (and (not ngit-diff--force-text)
                      (or (and old-bin (/= old-mode ngit-mode-gitlink))
                          (and new-bin (/= new-mode ngit-mode-gitlink)))
                      (or (and (not conversion-a) (ngit--binary-p repo path-a old))
                          (and (not conversion-b) (ngit--binary-p repo path-b new)))))
         (ngit-xdiff-find-func
          (and (not binary)
               (not (and ngit-diff--irreversible-delete old-bin
                         (null new-bin) (null new-data)))
               (ngit--pair-find-func repo)))
         (ngit-diff--pair-word-regex
          (and ngit-diff--word-diff-mode (not binary) (not ngit-diff--word-diff-regex)
               (ngit--pair-word-regex repo)))
         (hunks (and (not binary)
                     (not (and ngit-diff--irreversible-delete old-bin
                               (null new-bin) (null new-data)))
                     (progn
                       (when (and ngit-diff--patch-whitespace-diagnostics (not (equal old new)))
                         (let ((ngit-attr-diagnostic-context ngit-diff--patch-whitespace-diagnostics))
                           (ngit-attrs repo path-b nil)))
                       (if (or ngit-diff--function-context
                               (/= ngit-diff--inter-hunk-context 0))
                           (progn
                             (require 'ngit-diff-context)
                             (ngit-xdiff--emit-with-context
                              old new ctx ngit-diff--inter-hunk-context
                              ngit-diff--function-context))
                         (if rewrite-score
                             (ngit--rewrite-hunks old new)
                           (ngit-xdiff-unified old new ctx))))))
         (hunks (if (and hunks
                         (or ngit-diff--word-diff-mode ngit-diff--color-moved-mode))
                    (progn (require 'ngit-diff-options)
                           (ngit-diff--render-hunks hunks))
                  hunks))
         (whitespace-empty
          (and (or (and ngit-xdiff-ignore-regexes old new)
                   (and (or ngit-xdiff--whitespace-options conversion-a conversion-b)
                        old-bin (or new-bin new-data)))
               (= old-mode new-mode)
               (not rename) (not rewrite-score) (not binary) (string= hunks "")))
         (full-index (or ngit-diff--full-index
                         (and ngit-diff--binary-patch-function
                              (or binary
                                  ;; --text does not shorten the ids.
                                  (and ngit-diff--force-text
                                       (or (and old-bin (/= old-mode ngit-mode-gitlink)
                                                (ngit--binary-p repo path-a old))
                                           (and new-bin (/= new-mode ngit-mode-gitlink)
                                                (ngit--binary-p repo path-b new))))
                                  (and conversion-a (ngit--binary-p repo path-a raw-old))
                                  (and conversion-b (ngit--binary-p repo path-b raw-new))))))
         (header (list (concat "diff --git " a-name " " b-name "\n"))))
    (dolist (message (cdr (assoc path-a ngit-diff--remerge-messages)))
      (when (string-prefix-p "CONFLICT " message)
        (push (concat "remerge " message "\n") header)))
    (cond ((null old-bin)
           (push (concat "new file mode " (ngit--octal6 new-mode) "\n") header))
          ((not (or new-bin new-data))
           (push (concat "deleted file mode " (ngit--octal6 old-mode) "\n") header))
          ((/= old-mode new-mode)
           (push (concat "old mode " (ngit--octal6 old-mode) "\nnew mode "
                         (ngit--octal6 new-mode) "\n")
                 header)))
    (when rename
      (let ((copy (and (consp rename) (eq (car rename) 'copy)))
            (score (if (consp rename) (cdr rename) rename)))
        (push (concat "similarity index " (number-to-string (if (numberp score) score 100))
                      "%\n" (if copy "copy from " "rename from ")
                      (ngit-quote-path (ngit-diff--display path-a))
                      "\n" (if copy "copy to " "rename to ")
                      (ngit-quote-path (ngit-diff--display path-b)) "\n")
              header)))
    (when rewrite-score
      (push (format "dissimilarity index %d%%\n"
                    (/ (* rewrite-score 100) ngit-max-score)) header))
    (unless (equal old-bin new-bin)
      (push (concat "index " (ngit--abbrev-bin repo old-bin full-index) ".."
                    (ngit--abbrev-bin repo new-bin full-index)
                    (if (= old-mode new-mode) (concat " " (ngit--octal6 old-mode)) "")
                    "\n")
            header))
    (unless whitespace-empty
      (apply #'ngit--emit (nreverse header))
      (cond
       (binary
        ;; builtin_diff prints nothing but the header for -D.
        (unless (or (and (equal old-bin new-bin) (not dirty))
                    (and ngit-diff--irreversible-delete old-bin
                         (null new-bin) (null new-data)))
          (if ngit-diff--binary-patch-function
              (funcall ngit-diff--binary-patch-function old new)
            (ngit--emit "Binary files " lbl-a " and " lbl-b " differ\n"))))
       (t
        (when (and hunks (not (string= hunks "")))
            ;; diff.c appends a tab to a name containing a space.
            (ngit--emit "--- " lbl-a (if (and old-bin (string-search " " a-name)) "\t" "")
                        "\n+++ " lbl-b
                        (if (and (or new-bin new-data) (string-search " " b-name)) "\t" "")
                        "\n"
                        (if ngit-diff--mark-blank-eof
                            (progn (require 'ngit-diff-options)
                                   (ngit-diff--blank-eof-mark old new repo path-b))
                          "")
                        (if (and hunks
                                 (or ngit-diff-format--indicator-new
                                     ngit-diff-format--indicator-old
                                     ngit-diff-format--indicator-context))
                            (ngit-diff-format--indicators hunks)
                          hunks))))))))

;;;; Optional parallel patch worker

(defvar ngit-diff--parallel-off nil
  "Non-nil inside a worker: its own runs stay serial.")
(defvar ngit-diff--parallel-least nil
  "When set, the fewest items a run splits, in place of the module default.")
(defconst ngit-diff--parallel-min 8
  "Fewest files a patch run splits among workers.")

(defun ngit-diff--parallel-mode ()
  "NGIT_DIFF_PARALLEL: \"0\" never splits, \"force\" splits any run of two
or more files into three workers whatever the CPUs (for tests), anything
else splits large runs over the CPUs this process may use.  Inside a
worker (`ngit-diff--parallel-off') nothing splits."
  (if ngit-diff--parallel-off 'off
    (let ((v (getenv "NGIT_DIFF_PARALLEL")))
      (cond ((equal v "0") 'off) ((equal v "force") 'force) (t 'auto)))))


(defun ngit-diff--parallel-texts (fn items &optional prewarm own)
  "Return patch texts for ITEMS using the optional parallel worker module."
  (let* ((mode (if (or (getenv "GIT_EXTERNAL_DIFF")
                       ;; Helpers run in order, and their output is kept here.
                       (cdr ngit-diff--helpers-memo))
                   'off (ngit-diff--parallel-mode)))
         (eligible-count (- (length items)
                            (if (eq mode 'force) 0 (length own)))))
    (when (and (not (eq mode 'off))
               (eq system-type 'gnu/linux)
               (>= eligible-count
                   (if (eq mode 'force) 2
                     (or ngit-diff--parallel-least ngit-diff--parallel-min))))
      (require 'ngit-diff-parallel)
      (ngit-diff-parallel--texts fn items prewarm own))))

(defun ngit--emit-patch (repo c ctx &optional reverse)
  (let* ((path (aref c 0))
         (old-path (or (aref c 8) path))
         (old-mode (aref c 2)) (new-mode (aref c 4))
         (flags (aref c 6))
         (dirty (and (listp flags) (or (memq 'modified flags) (memq 'untracked flags))))
         (new-dirty (and dirty (not reverse)))
         (old-data (cond ((and reverse dirty (= old-mode ngit-mode-gitlink))
                          (concat "Subproject commit " (ngit-hex (aref c 3)) "-dirty\n"))
                         ((and (> (length c) 10) (aref c 10)) (aref c 10))))
         (new-bin (aref c 5))
         (external (ngit-diff--external repo old-path))
         (submodule (and (ngit-submodule-change-p c) (ngit-submodule-format repo))))
    (cond
     (external (ngit-diff-helper-run-change repo external c))
     ;; A work tree submodule back at the recorded commit has no patch.
     ((and (= old-mode ngit-mode-gitlink) (= new-mode ngit-mode-gitlink)
           (aref c 3) (equal (aref c 3) new-bin) (not dirty)
           (not (memq (aref c 1) '(?R ?C)))))
     ((and submodule (memq old-mode (list 0 ngit-mode-gitlink))
           (memq new-mode (list 0 ngit-mode-gitlink)))
      (ngit-submodule-format-emit repo submodule path
                                  (and (/= old-mode 0) (aref c 3))
                                  (and (/= new-mode 0) new-bin) flags reverse))
     ((and (aref c 3) (or new-bin (aref c 7))
           (/= (logand old-mode #o170000) (logand new-mode #o170000)))
          (if (and submodule (= old-mode ngit-mode-gitlink))
              (ngit-submodule-format-emit repo submodule path (aref c 3) nil nil reverse)
            (ngit--emit-patch-part repo old-path (if ngit-diff--blob-pair old-path path)
                                   old-mode (aref c 3) old-data 0 nil nil nil nil ctx reverse))
          (if (and submodule (= new-mode ngit-mode-gitlink))
              (ngit-submodule-format-emit repo submodule path nil new-bin flags reverse)
            (ngit--emit-patch-part repo (if ngit-diff--blob-pair path old-path) path
                                   0 nil nil new-mode new-bin (aref c 7) nil nil ctx reverse)))
     (t
      (ngit--emit-patch-part repo old-path path old-mode (aref c 3) old-data new-mode new-bin
                             (aref c 7) new-dirty
                             (and (memq (aref c 1) '(?R ?C))
                                  (let ((score (if (> (length c) 9)
                                                   (/ (* (aref c 9) 100) 60000) 100)))
                                    (if (= (aref c 1) ?C)
                                        (cons 'copy score)
                                      score)))
                             ctx reverse (and (= (aref c 1) ?M)
                                              (> (length c) 9) (aref c 9)))))))

(defun ngit--unmerged-stages (c)
  (let ((extra (aref c 6)))
    (and (vectorp extra) (= (length extra) 4) extra)))

(defun ngit--combined-change-p (c)
  (let ((stages (and (= (aref c 1) ?U) (ngit--unmerged-stages c))))
    (and stages (aref stages 2) (aref stages 3))))

(defun ngit--unmerged-wt-bin (repo c old-bin)
  (cond ((= (aref c 4) ngit-mode-gitlink)
         (car (ngit-submodule-state repo (aref c 0) old-bin)))
        ((and (/= (aref c 4) 0) (aref c 7)) (ngit-hash-blob (aref c 7)))))

(defun ngit--unmerged-normalized-mode (repo path old-mode fallback-mode)
  "Return PATH's work-tree mode normalized against OLD-MODE."
  (let ((mode (ngit--unmerged-raw-mode repo path)))
    (cond ((= mode ngit-mode-tree) fallback-mode)
          ((and (/= mode 0) (not (ngit-config-bool repo "core.filemode" t))
                (eq (ngit--type-class mode) 'file)
                (eq (ngit--type-class old-mode) 'file))
           old-mode)
          (t mode))))

(defun ngit--unmerged-stage2-change (repo c)
  "Return the ordinary stage-2 to work-tree change for C, or nil."
  (let* ((stages (ngit--unmerged-stages c))
         (stage2 (and stages (aref stages 2))))
    (when stage2
      (let* ((path (aref c 0)) (old-mode (aref stage2 2)) (old-bin (aref stage2 1))
             (new-mode (ngit--unmerged-normalized-mode repo path old-mode (aref c 4)))
             (state (and (= new-mode ngit-mode-gitlink)
                         (ngit-submodule-state repo path old-bin)))
             (new-bin (if state (car state) (ngit--unmerged-wt-bin repo c old-bin)))
             (flags (and state (delq 'untracked (copy-sequence (cdr state)))))
             (data (aref c 7)))
        (unless (and (= old-mode new-mode) (equal old-bin new-bin) (null flags))
          (ngit-change path
                       (cond ((= new-mode 0) ?D)
                             ((not (eq (ngit--type-class old-mode)
                                       (ngit--type-class new-mode))) ?T)
                             (t ?M))
                       old-mode old-bin new-mode new-bin flags data))))))

(defun ngit--tree-unmerged-wt (repo tree-change wt-change)
  "Compose TREE-CHANGE and unmerged WT-CHANGE directly tree to work tree."
  (let* ((path (aref tree-change 0))
         (old-mode (aref tree-change 2)) (old-bin (aref tree-change 3))
         (new-mode (ngit--unmerged-normalized-mode repo path old-mode (aref wt-change 4)))
         (data (aref wt-change 7))
         (state (and (= new-mode ngit-mode-gitlink)
                     (ngit-submodule-state repo path old-bin)))
         (new-bin (if state (car state)
                    (and (/= new-mode 0) data (ngit-hash-blob data))))
         (flags (and state (delq 'untracked (copy-sequence (cdr state))))))
    (unless (and (= old-mode new-mode) (equal old-bin new-bin) (null flags))
      (ngit-change path
                   (cond ((= old-mode 0) ?A)
                         ((= new-mode 0) ?D)
                         ((not (eq (ngit--type-class old-mode)
                                   (ngit--type-class new-mode))) ?T)
                         (t ?M))
                   old-mode old-bin new-mode new-bin flags data))))

(defun ngit--copy-harder-sources (repo tree changes &optional items index-sources)
  "Collect unchanged regular source triples from TREE or the index."
  (require 'ngit-rename)
  (let ((changed (make-hash-table :test 'equal)) (out nil))
    (dolist (c changes) (puthash (aref c 0) t changed))
    (let ((emit
           (lambda (path mode bin)
         (when (and (or (ngit--regular-p mode) (= mode ngit-mode-symlink))
                    (not (gethash path changed))
                             (or (string= ngit-diff--relative-prefix "")
                                 (string-prefix-p ngit-diff--relative-prefix path))
                             (or (null items)
                                 (ngit-paths-filter-changes
                                  items (list (vector path ?M mode bin mode bin nil nil nil)))))
                    (let ((spec (ngit--spec path mode bin))
                          (change (vector path ?M mode bin mode bin nil nil nil)))
                      (push (vector spec change 1) out))))))
      (if index-sources
          (let ((entries (ngit-index-entries repo)))
            (dotimes (i (length entries))
              (let ((entry (aref entries i)))
                (when (= (aref entry 3) 0)
                  (funcall emit (aref entry 0) (aref entry 2) (aref entry 1))))))
        (when tree (ngit--flatten-tree repo tree "" emit))))
    (nreverse out)))

(defun ngit--diffcore-apply-options (repo changes renames minimum copies copy-sources break-scores)
  "Apply optional copy and rewrite passes to CHANGES."
  (cond ((or copies break-scores)
         (require 'ngit-rewrite)
         (ngit-diffcore-apply repo changes renames minimum copies copy-sources break-scores))
        (renames
         (require 'ngit-rename)
         (ngit-diffcore-rename repo changes nil minimum))
        (t changes)))

(defun ngit--unmerged-name-queue (repo changes cached renames &optional minimum reverse copies copy-sources break-scores)
  "Expand unmerged CHANGES as Git's non-combined name queue."
  (let (queue)
    (dolist (c changes)
      (let ((stages (and (= (aref c 1) ?U) (ngit--unmerged-stages c))))
        (if (null stages)
            (push c queue)
          (let ((placeholder (copy-sequence c)))
            ;; diff_unmerge has an invalid old side and a work-tree new side.
            ;; Present work-tree paths therefore participate as rename targets.
            (when (/= (aref c 4) 0)
              (aset placeholder 1 ?A)
              (aset placeholder 5
                    (ngit--unmerged-wt-bin repo c
                                           (and (aref stages 2) (aref (aref stages 2) 1)))))
            (push placeholder queue))
          (unless cached
            (let ((ordinary (ngit--unmerged-stage2-change repo c)))
              (when ordinary (push (if reverse (ngit-diff--reverse-change repo ordinary) ordinary) queue)))))))
    (setq queue (nreverse queue))
    (when (or renames copies break-scores)
      (setq queue (ngit--diffcore-apply-options repo queue renames minimum copies copy-sources break-scores)))
    (dolist (c queue)
      (when (ngit--unmerged-stages c) (aset c 1 ?U)))
    queue))

(defun ngit--compose-tree-wt (repo tree-changes wt-changes &optional stat-only)
  "Combine tree->index and index->work tree changes into tree->work tree.
With STAT-ONLY, keep a path changed on both sides even if its content is
back to the tree's, as a diff-index without content checks does."
  (let ((wt (make-hash-table :test 'equal)) (out nil) (seen (make-hash-table :test 'equal)))
    (dolist (w wt-changes) (puthash (aref w 0) w wt))
    (dolist (c tree-changes)
      (let ((w (gethash (aref c 0) wt)))
        (puthash (aref c 0) t seen)
        (cond
         ((= (aref c 1) ?U)
          (when w
            (let ((n (ngit--tree-unmerged-wt repo c w)))
              (when n (push n out)))))
         ((null w) (push c out))
         ((= (aref w 1) ?D)
          (when (aref c 3)
            (push (ngit-change (aref c 0) ?D (aref c 2) (aref c 3) 0 nil) out)))
         ((null (aref c 3))
          (let ((n (copy-sequence w))) (aset n 1 ?A) (aset n 2 0) (aset n 3 nil) (push n out)))
         (t
          (unless (and (not stat-only) (equal (aref c 3) (aref w 5)) (= (aref c 2) (aref w 4)) (null (aref w 6)))
            (let ((n (copy-sequence w)))
              (aset n 2 (aref c 2)) (aset n 3 (aref c 3))
              (aset n 1 (if (= (logand (aref c 2) #o170000) (logand (aref w 4) #o170000)) ?M ?T))
              (push n out)))))))
    (dolist (w wt-changes)
      (unless (gethash (aref w 0) seen) (push w out)))
    (sort out (lambda (x y) (string< (aref x 0) (aref y 0))))))

(defconst ngit-diff--usage
  "usage: git diff [<options>] [<commit>] [--] [<path>...]
   or: git diff [<options>] --cached [--merge-base] [<commit>] [--] [<path>...]
   or: git diff [<options>] [--merge-base] <commit> [<commit>...] <commit> [--] [<path>...]
   or: git diff [<options>] <commit>...<commit> [--] [<path>...]
   or: git diff [<options>] <blob> <blob>
   or: git diff [<options>] --no-index [--] <path> <path>

common diff options:
  -z            output diff-raw with lines terminated with NUL.
  -p            output patch format.
  -u            synonym for -p.
  --patch-with-raw
                output both a patch and the diff-raw format.
  --stat        show diffstat instead of patch.
  --numstat     show numeric diffstat instead of patch.
  --patch-with-stat
                output a patch and prepend its diffstat.
  --name-only   show only names of changed files.
  --name-status show names and status of changed files.
  --full-index  show full object name on index lines.
  --abbrev=<n>  abbreviate object names in diff-tree header and diff-raw.
  -R            swap input file pairs.
  -B            detect complete rewrites.
  -M            detect renames.
  -C            detect copies.
  --find-copies-harder
                try unchanged files as candidate for copy detection.
  -l<n>         limit rename attempts up to <n> paths.
  -O<file>      reorder diffs according to the <file>.
  -S<string>    find filepair whose only one side contains the string.
  --pickaxe-all
                show all files diff when -S is used and hit is found.
  -a  --text    treat all files as text.
"
  "builtin/diff.c's usage text, for misused revisions.")

(defun ngit-diff--range (repo arg)
  "Read ARG as revision.c's handle_dotdot for diff, or return nil.
A..B is (A B); A...B is (BASE B) with BASE the first merge base, as
builtin/diff.c's symdiff_prepare (a warning names it when there are
several), returned as (symmetric LNAME RNAME A B).  An empty side is
HEAD; \"..\" alone is a path.  An unknown side makes ARG no revision,
returned as `unknown', and a side of A...B that is no commit an invalid
expression."
  (let ((dots (string-search ".." arg)))
    (when (and dots (not (string= arg "..")))
      (let* ((symmetric (and (< (+ dots 2) (length arg)) (= (aref arg (+ dots 2)) ?.)))
             (lname (substring arg 0 dots))
             (rname (substring arg (+ dots (if symmetric 3 2))))
             (lname (if (string= lname "") "HEAD" lname))
             (rname (if (string= rname "") "HEAD" rname))
             (resolve (lambda (name)
                        (condition-case err (ngit-rev-parse repo name)
                          (ngit-fatal (signal (car err) (cdr err)))
                          (error nil))))
             (a (funcall resolve lname))
             (b (and a (funcall resolve rname))))
        (cond
         ((not b) 'unknown)
         ((not symmetric) (list a b))
         (t
          ;; lookup_commit_reference reports each side that is no commit.
          (let ((bad nil))
            (dolist (hex (list a b))
              (let* ((peeled (ngit-peel repo hex nil))
                     (type (ngit--object-type repo peeled)))
                (unless (eq type 'commit)
                  (setq bad t)
                  (ngit-native-write-stderr
                   (format "error: object %s is a %s, not a commit\n" peeled type)))))
            (when bad (ngit--die "fatal: Invalid symmetric difference expression %s" arg)))
          (list 'symmetric lname rname (ngit-peel repo a 'commit) (ngit-peel repo b 'commit))))))))

(defun ngit-diff--merge-base (repo sym)
  "The base of SYM from `ngit-diff--range': the first merge base."
  (require 'ngit-log)
  (let ((bases (ngit-merge-bases repo (ngit-commit (nth 3 sym)) (list (ngit-commit (nth 4 sym))))))
    (unless bases (ngit--die "fatal: %s...%s: no merge base" (nth 1 sym) (nth 2 sym)))
    (when (cdr bases)
      (ngit-native-write-stderr
       (format "warning: %s...%s: multiple merge bases, using %s\n"
               (nth 1 sym) (nth 2 sym) (aref (car bases) 0))))
    (aref (car bases) 0)))

(defun ngit--tree-of (repo rev)
  (ngit-unhex (ngit-peel repo (ngit-rev-parse repo rev) 'tree)))

(defun ngit--parse-rename-score (value &optional error-text)
  "Parse Git's fractional or percent rename threshold VALUE.
The digit scaling and percent handling follow diff.c:parse_rename_score."
  (let ((num 0) (scale 1) (dot nil) (i 0))
    (while (< i (length value))
      (let ((c (aref value i)))
        (cond ((and (not dot) (= c ?.)) (setq scale 1 dot t))
              ((and (= c ?%) (= i (1- (length value))))
               (setq scale (if dot (* scale 100) 100)))
              ((and (>= c ?0) (<= c ?9))
               (when (< scale 100000)
                 (setq scale (* scale 10) num (+ (* num 10) (- c ?0)))))
              (t (ngit--die-with 129 "%s" (or error-text "error: invalid argument to find-renames")))))
      (setq i (1+ i)))
    (if (>= num scale) 60000 (/ (* num 60000) scale))))

(defun ngit--parse-break-scores (value)
  "Parse diffcore-break threshold VALUE as split and remerge scores."
  (let* ((parts (split-string value "/" nil))
         (count (length parts)))
    (when (> count 2)
      (ngit--die-with 129 "error: break-rewrites expects <n>/<m> form"))
    (let ((split (if (or (null parts) (string= (car parts) ""))
                     30000 (ngit--parse-rename-score (car parts)
                                                     "error: break-rewrites expects <n>/<m> form")))
          (merge (if (or (< count 2) (string= (cadr parts) ""))
                     36000 (ngit--parse-rename-score (cadr parts)
                                                     "error: break-rewrites expects <n>/<m> form"))))
      (cons (if (= split 0) 30000 split)
            (if (= merge 0) 36000 merge)))))

(defvar ngit--pp-color nil)

(declare-function ngit-cmd-diff-no-index "ngit-diff-no-index" (repo args kind))
(declare-function ngit-diff-no-index--run "ngit-diff-no-index" (repo args kind))

(defun ngit-diff-no-index--inside-p (repo path)
  "Non-nil if PATH lies in REPO's work tree, as setup.c's path_inside_repo."
  (let ((top (and repo (ngit-repo-toplevel repo))))
    (if (not top)
        (and repo (not (file-name-absolute-p path))
             (let ((depth 0) (ok t))
               (dolist (part (split-string path "/" t))
                 (cond ((string= part "."))
                       ((string= part "..") (setq depth (1- depth))
                        (when (< depth 0) (setq ok nil)))
                       (t (setq depth (1+ depth)))))
               ok))
      (let* ((top (file-name-as-directory (expand-file-name top)))
             (invocation (file-name-as-directory
                          (expand-file-name (or ngit--invocation-directory default-directory))))
             (base (if (string-prefix-p top invocation) invocation top))
             (abs (file-name-as-directory
                   (expand-file-name path
                                     (if (file-name-absolute-p path) "/" base))))
             (real-top (file-name-as-directory (file-truename top)))
             (real-abs (file-name-as-directory (file-truename abs))))
        (or (string-prefix-p top abs)
            (string-prefix-p real-top real-abs))))))

(defun ngit-diff-no-index-kind (repo args)
  "`explicit' or `implicit' when git diff runs ARGS as diff --no-index.
Classify options before the first non-option or after `--' as explicit;
otherwise exactly two paths trigger implicit mode when either is outside."
  (let ((rest args) (explicit nil) (done nil))
    (while (and rest (not done))
      (let ((a (car rest)))
        (cond ((ngit--option-stop-p a) (setq rest (cdr rest) done t))
              ((not (string-prefix-p "-" a)) (setq done t))
              ((member a '("--src-prefix" "--dst-prefix" "--line-prefix"
                           "--output-indicator-new" "--output-indicator-old"
                           "--output-indicator-context" "--stat-width"
                           "--stat-name-width" "--stat-graph-width" "--stat-count"))
               (setq rest (if (cdr rest) (cddr rest) nil)))
              ((member a '("--rotate-to" "--skip-to" "--diff-filter"))
               (setq rest (if (cdr rest) (cddr rest) nil)))
              ((member a '("-S" "-G" "--pickaxe-string" "--find-object"
                           "--inter-hunk-context"))
               (setq rest (if (cdr rest) (cddr rest) nil)))
              (t (when (string= a "--no-index") (setq explicit t))
                 (setq rest (cdr rest))))))
    (cond (explicit 'explicit)
          ((null repo) 'implicit)
          ((and (= (length rest) 2)
                (not (and (ngit-diff-no-index--inside-p repo (car rest))
                          (ngit-diff-no-index--inside-p repo (cadr rest)))))
           'implicit))))

(defun ngit-diff--reject-boolean-value (command arg)
  "Reject `=VALUE' on a Git-known no-value option in COMMAND.
parse-options.c's `do_get_value' rejects values on OPT_BOOL options."
  (let ((equal-pos (and (stringp arg) (string-match "=" arg))))
    (when equal-pos
      (require 'ngit-cli-options)
      (when (ngit-cli-options--known-option-p command arg)
        (let* ((option (substring arg 0 equal-pos))
               (description (ngit-cli-options--option-description command option))
               (head (and description (car (split-string description "[ \t]\\{2,\\}"))))
               (negated (string-prefix-p "--no-" option)))
          (unless (and (not negated) head (string-match-p "[=<]" head))
            (ngit--option-error command arg "error: option `%s' takes no value"
                                (substring option 2))))))))

(defun ngit-diff--cached-argument-p (args)
  "Whether ARGS contains --cached or --staged before its path separator."
  (catch 'found
    (while args
      (cond ((ngit--option-stop-p (car args)) (throw 'found nil))
            ((member (car args) '("--cached" "--staged"))
             (throw 'found t)))
      (setq args (cdr args)))
    nil))

(defvar ngit-diff--original-arguments nil)

(defun ngit-diff--short-options (args &optional no-index)
  "Expand a supported diff cluster in ARGS; NO-INDEX selects its diagnostics."
  (let ((arg (car args)))
      (when (and (stringp arg) (or (> (length arg) 2) (string= arg "-I"))
               (string-prefix-p "-" arg) (not (string-prefix-p "--" arg))
               (not (string-prefix-p "-z=" arg))
               (not (string-match-p "\\`-U[0-9]+\\'" arg)))
      (cond
       ((string-match "\\`-\\([zpsuRwbDaW]*\\)I\\(.*\\)\\'" arg)
        (let ((tail (match-string 2 arg)))
          (setq args
                (append (mapcar (lambda (ch) (concat "-" (char-to-string ch)))
                                (string-to-list (match-string 1 arg)))
                        (cons (if (string= tail "") "--ignore-matching-lines"
                                (concat "--ignore-matching-lines=" tail))
                              (cdr args))))))
       ((and (string-match "\\`-\\(?:[zpsuRwbDaW]*\\)U\\(.+\\)\\'" arg)
             (not (string-match-p "\\`[+-]?[0-9]+\\'" (match-string 1 arg))))
        (ngit--die-with 129 "error: --unified expects a numerical value"))
       ((string-match "\\`-\\([zpsuRwbDaW]+\\)U\\([0-9]+\\)\\'" arg)
        (setq args
              (append (mapcar (lambda (ch) (concat "-" (char-to-string ch)))
                              (string-to-list (match-string 1 arg)))
                      (cons (concat "-U" (match-string 2 arg)) (cdr args)))))
       ((string-match "\\`-\\([zpsuRwbDaW]*\\)\\([SG]\\)\\(.*\\)\\'" arg)
        (setq args
              (append (mapcar (lambda (ch) (concat "-" (char-to-string ch)))
                              (string-to-list (match-string 1 arg)))
                      (cons (concat "-" (match-string 2 arg) (match-string 3 arg))
                            (cdr args)))))
       ((string-match "\\`-\\([zpsuwb]*\\)M\\(.*\\)\\'" arg)
        (setq args
              (append (mapcar (lambda (ch) (concat "-" (char-to-string ch)))
                              (string-to-list (match-string 1 arg)))
                      (cons (concat "-M" (match-string 2 arg)) (cdr args)))))
       ((string-match "\\`-\\([zpsuwb]*\\)C\\(.*\\)\\'" arg)
        (let ((tail (match-string 2 arg)))
          (when (string-prefix-p "C" tail)
            (ngit--die-with 129 "error: invalid argument to find-copies"))
          (setq args
                (append (mapcar (lambda (ch) (concat "-" (char-to-string ch)))
                                (string-to-list (match-string 1 arg)))
                        (cons (concat "-C" tail) (cdr args))))))
       ((string-match "\\`-\\([zpsuwb]*\\)B\\(.*\\)\\'" arg)
        (let ((tail (match-string 2 arg)))
          (setq args
                (append (mapcar (lambda (ch) (concat "-" (char-to-string ch)))
                                (string-to-list (match-string 1 arg)))
                        (cons (concat "-B" tail) (cdr args))))))
       (t
        (let ((i 1) (supported "zpsuRwbDaW") (known-unsupported "lBCIOSXU"))
          (while (and (< i (length arg))
                      (memq (aref arg i) (string-to-list supported)))
            (setq i (1+ i)))
          (when (< i (length arg))
            (let ((letter (aref arg i)))
              (cond
               ((memq letter (string-to-list known-unsupported))
                (require 'ngit-cli-options)
                (let ((unknown
                       (ngit-cli-options--unknown-cluster-letter
                        (if no-index "diff --no-index" "diff") arg)))
                  (cond
                   ((and (not no-index)
                         (ngit-diff--cached-argument-p ngit-diff--original-arguments))
                    (ngit--option-error "diff" arg nil))
                   (unknown
                    (if no-index
                        (progn
                          (ngit-native-write-stderr
                           (format "error: unknown switch `%c'\n" unknown))
                          (ngit-diff-no-index--usage-die nil))
                      (ngit--option-error "diff" arg
                                          "error: invalid option: %s" arg)))
                   (t (ngit--die "unsupported diff option -%c" letter))))
               (no-index
                (ngit-native-write-stderr
                 (format "error: unknown switch `%c'\n" letter))
                (ngit-diff-no-index--usage-die nil))
               ((and (not no-index) (ngit-diff--cached-argument-p args))
                (ngit--option-error "diff" arg nil))
               (t
                (ngit--option-error "diff" arg "error: invalid option: %s" arg))))))))))
    (ngit--short-options args nil "zpsuRwbDaW" "" nil)))

(defun ngit-cmd-diff (repo args)
  "git diff; --color[=WHEN] and color.diff / color.ui colour the output
as log does.  Output is never a terminal here, so only \"always\"
colors.  REPO is nil outside a repository: then, and for --no-index or
a path outside the work tree, two paths are compared
\(`ngit-cmd-diff-no-index')."
  (let* ((ngit-diff-format--line-prefix nil)
         (ngit-diff--ws-error-highlight nil)
         (options (let ((end (cl-position-if #'ngit--option-stop-p args)))
                    (if end (seq-take args end) args)))
         (has-output (seq-some (lambda (arg)
                                 (or (equal arg "--output")
                                     (string-prefix-p "--output=" arg))) options))
         (has-line-prefix (seq-some (lambda (arg)
                                      (or (equal arg "--line-prefix")
                                          (string-prefix-p "--line-prefix=" arg))) options))
         (output-args (when has-output
                        (require 'ngit-diff-format)
                        (ngit-diff-format--extract-output args "diff")))
         (output (car-safe output-args))
         (args (or (cdr-safe output-args) args))
         (kind (ngit-diff-no-index-kind repo args)))
    (when (or (equal args '("-h"))
              (equal args '("--no-index" "-h"))
              (and repo (member args '(("--cached" "-h")
                                       ("--staged" "-h")))))
      (ngit--option-help
       (if (or (equal args '("--no-index" "-h"))
               (and (equal args '("-h")) kind))
           "diff --no-index" "diff")))
    (if (not (or output has-line-prefix))
        (if kind (progn (require 'ngit-diff-no-index)
                        (ngit-diff-no-index--run repo args kind))
          (ngit-cmd-diff--repo repo args))
      (require 'ngit-diff-format)
      (ngit-diff-format--capture-output repo args kind output))))

(declare-function ngit-rev--read-failed "ngit-rev-diagnostics" (err))

(defun ngit-cmd-diff--repo (repo args)
  "git diff within REPO (see `ngit-cmd-diff')."
  (let* ((_colors (ngit-diff-load-colors repo))
         (base-color (ngit--diff-color repo args))
         (advanced (seq-some #'ngit-diff--advanced-option-p args))
         (rest nil) (end nil))
    (dolist (a args)
      (cond (end (push a rest))
            ((string= a "--") (setq end t) (push a rest))
            ((ngit--color-option-p a))
            (t (push a rest))))
    (if (or base-color advanced)
        (progn
          (require 'ngit-diff-options)
          (ngit-diff-options--run-diff repo args (nreverse rest) base-color))
      (ngit--cmd-diff-1 repo (nreverse rest)))))

(defun ngit-diff--repeat-eol-warnings (changes warnings)
  "Replay file population WARNINGS in diff output order."
  (dolist (change changes)
    (let ((warning (assoc (aref change 0) warnings)))
      (when warning (ngit-native-write-stderr (cdr warning))))))

(autoload 'ngit-status--refresh-stat "ngit-status-refresh")
(autoload 'ngit-status--write-refresh "ngit-status-refresh")

(defun ngit--cmd-diff-1 (repo args)
  (let* ((config-entries (ngit-config-entries repo))
         (ngit-diff--parallel-off (or ngit-diff--parallel-off
                                    (ngit-convert-process-filter-configured-p repo)))
         (ngit-diff--original-arguments args) (cached nil)
         (context-defaults (ngit-diff-context-defaults repo))
         (ctx (car context-defaults)) (out nil)
         (changes-emitted nil) (formats nil)
         (rename-setting (ngit-config-get repo "diff.renames")) (renames nil)
        (dashdash (member "--" args)) (literal nil) (revs nil) (operands nil) (ngit-diff--blob-pair nil) (symmetric nil) (ranges 0) (others 0) (paths nil) (follow nil) (expanded-unmerged nil) (minimum nil)
        (copies nil) (copies-harder nil)
        (break-rewrites nil) (break-scores '(30000 . 36000))
        (exit-code nil) (quiet nil) (combined-output nil) (combined-style 'dense)
        (reverse-diff nil)
        (raw-zero-paths nil) (ngit-diff--zero nil) (invalid-zero-option nil)
        (ngit-diff--irreversible-delete nil)
        (ngit-diff--ext-diff t) (ngit-diff--textconv t)
        (ngit-diff-helper--results nil)
        (ngit-diff--function-context nil)
        (ngit-diff--inter-hunk-context (cdr context-defaults))
        (ngit-diff--force-text nil)
        (ngit-diff--pickaxe nil) (ngit-diff--pickaxe-regex nil)
        (ngit-diff--pickaxe-all nil)
        (ngit-diff--ita-visible nil)
        (ngit-diff--rename-empty t)
        (ngit-diff--check nil) (ngit-diff--check-lines nil)
        (ngit-submodule-ignore-argument nil)
        (ngit-diff--submodule-format nil)
        (ngit-diff--ignore-submodules
         (let ((value (ngit-config-get repo "diff.ignoreSubmodules")))
           (if value
               (unless (equal (downcase value) "none") (intern (downcase value)))
             'untracked)))
        (ngit-diff--filter nil) (ngit-diff--rotate-to nil) (ngit-diff--skip-to nil)
        (ngit-diff--abbrev-length nil)
        (ngit-diff--full-index nil)
        (ngit-diff--raw-no-abbrev nil)
        (ngit-diff-stat--width nil) (ngit-diff-stat--name-width nil)
        (ngit-diff-stat--graph-width nil) (ngit-diff-stat--count nil)
        (ngit-diff-stat--compact-summary nil)
        (ngit-diff-stat--dirstat
         (let ((value (ngit-config-get repo "diff.dirstat")))
           (when value
             (require 'ngit-diff-stat)
             (ngit-diff-stat--parse-dirstat-option value t))))
        (ngit-diff-stat--dirstat-cumulative nil)
        ;; Eager, as git_default_core_config() rejects a bad value up front.
        (ngit--quote-high-bytes (ngit-config-bool repo "core.quotepath" t))
        (ngit-diff--binary-patch-function nil)
        (ngit-xdiff--whitespace-options nil)
        (ngit-xdiff-ignore-regexes nil)
        (ngit-diff--word-diff-mode nil)
        (ngit-diff--word-diff-regex nil) (ngit-diff--word-diff-regex-cfg nil)
        (ngit-diff--color-moved-mode nil)
        (ngit-diff--color-moved-ws nil)
        (ngit-xdiff-algorithm nil)
        (ngit-xdiff-anchors nil)
        (ngit-xdiff-indent-heuristic t)
        (relative (ngit-config-bool repo "diff.relative" nil))
        (ngit-diff--relative-prefix
         (let ((prefix (if (ngit-repo-toplevel repo) (ngit-paths-prefix repo) "")))
           (if (string= prefix "") "" (concat prefix "/"))))
        (prefix-config (ngit-diff--prefix-config repo))
        (config-noprefix (nth 0 prefix-config))
        (config-mnemonic-prefix (nth 1 prefix-config))
        (config-src-prefix (nth 2 prefix-config))
        (config-dst-prefix (nth 3 prefix-config))
        (ngit-diff-format--src-prefix
         (cond (config-noprefix (require 'ngit-diff-format) "")
               (config-mnemonic-prefix
                (require 'ngit-diff-format) 'ngit-diff-format--mnemonic-src)
               ((and config-src-prefix (not (equal config-src-prefix "a/")))
                (require 'ngit-diff-format) config-src-prefix)))
        (ngit-diff-format--dst-prefix
         (cond (config-noprefix (require 'ngit-diff-format) "")
               (config-mnemonic-prefix
                (require 'ngit-diff-format) 'ngit-diff-format--mnemonic-dst)
               ((and config-dst-prefix (not (equal config-dst-prefix "b/")))
                (require 'ngit-diff-format) config-dst-prefix)))
        (ngit-diff-format--indicator-new nil)
        (ngit-diff-format--indicator-old nil)
        (ngit-diff-format--indicator-context nil)
        (ngit-rename-limit-warning nil)
        (ngit--spec-data-table nil))
    (when (and config-entries
               (seq-some (lambda (entry)
                      (member (car entry) '("diff.wordregex" "diff.colormoved"
                                            "diff.colormovedws" "diff.algorithm"
                                            "diff.indentheuristic")))
                          config-entries))
      (require 'ngit-diff-options)
      (ngit-diff-options--validate-algorithm-config repo)
      (ngit-diff-options--apply-config
       (ngit-diff-options--config-table config-entries)))
    (setq renames (or (and (stringp rename-setting)
                           (member (downcase rename-setting) '("copy" "copies")))
                      (if (null rename-setting) t
                        (ngit--config-boolean-value rename-setting "diff.renames"))))
    (when (and (stringp rename-setting)
               (member (downcase rename-setting) '("copy" "copies")))
      (setq copies 1))
    (while args
      (unless (or literal
                  (and (stringp (car args))
                       (or (string-prefix-p "-S" (car args))
                           (string-prefix-p "-G" (car args)))))
        (setq args (ngit-diff--short-options args)))
        (let* ((a (pop args))
               (option-result
                (and (not literal) (ngit-diff--advanced-option-p a)
                     (require 'ngit-diff-options)
                     (ngit-diff-options--parse a args "diff"))))
        (ngit--revision-option-case a literal (setq paths args args nil)
             (option-result (setq args (cdr option-result)))
              ((member a '("--cached" "--staged")) (setq cached t))
              ;; diff.c:diff_opt_parse treats -z as a boolean, not --null.
              ((string= a "-z") (setq ngit-diff--zero t))
              ((string= a "-R") (setq reverse-diff t))
              ((or (member a '("-W" "-D" "-a" "--text" "--no-text"
                               "--function-context" "--no-function-context"
                               "--irreversible-delete" "--ext-diff" "--no-ext-diff"
                               "--textconv" "--no-textconv" "--pickaxe-regex"
                               "--pickaxe-all" "--ita-visible-in-index"
                               "--ita-invisible-in-index" "--rename-empty" "--no-rename-empty"
                               "--ignore-submodules" "--submodule" "--check"
                               "--ws-error-highlight" "--diff-filter" "--rotate-to"
                               "--skip-to" "--inter-hunk-context" "-S" "-G"
                               "--pickaxe-string" "--find-object"))
                   (string-prefix-p "-S" a) (string-prefix-p "-G" a)
                   (string-prefix-p "--inter-hunk-context=" a)
                   (string-prefix-p "--ignore-submodules=" a)
                   (string-prefix-p "--submodule=" a)
                   (string-prefix-p "--ws-error-highlight=" a)
                   (string-prefix-p "--diff-filter=" a)
                   (string-prefix-p "--rotate-to=" a)
                   (string-prefix-p "--skip-to=" a)
                   (string-prefix-p "--pickaxe-string=" a)
                   (string-prefix-p "--find-object=" a))
               (require 'ngit-diff-format)
               (let ((result (ngit-diff-format--parse-shared-option
                              "diff" a args formats)))
                 (setq args (car result) formats (cdr result))))
              ((ngit-xdiff--whitespace-option a)
               (push (ngit-xdiff--whitespace-option a) ngit-xdiff--whitespace-options))
              ((or (string-prefix-p "-z=" a) (string= a "--null")
                   (string-prefix-p "--null=" a))
               (unless invalid-zero-option (setq invalid-zero-option a)))
              ((string= a "--binary")
               ;; diff.c:diff_opt_binary calls enable_patch_output, so a
               ;; later -s can reset it while a later --binary restores it.
               (setq ngit-diff--binary-patch-function
                     (lambda (old new) (ngit-diff--emit-binary-patch repo old new))
                     formats (cons 'patch (delq 'none formats))))
              ((string-prefix-p "--binary=" a)
               (ngit--die-with 129 "error: option `binary' takes no value"))
              ((string= a "--output")
               (if args (ngit--die "unsupported diff option --output")
                 (ngit--option-missing "diff" "--output")))
              ((or (member a '("--src-prefix" "--dst-prefix" "--line-prefix"
                               "--no-prefix" "--default-prefix"
                               "--output-indicator-new" "--output-indicator-old"
                               "--output-indicator-context"))
                   (string-prefix-p "--src-prefix=" a)
                   (string-prefix-p "--dst-prefix=" a)
                   (string-prefix-p "--line-prefix=" a)
                   (string-prefix-p "--output-indicator-new=" a)
                   (string-prefix-p "--output-indicator-old=" a)
                   (string-prefix-p "--output-indicator-context=" a))
               (require 'ngit-diff-format)
               (setq args (ngit-diff-format--parse-option "diff" a args)))
              ((or (string= a "--no-binary") (string-prefix-p "--no-binary=" a))
               (ngit--die-with 129 "error: invalid option: %s\n%s" a ngit-diff--usage))
              ((string= a "--raw") (setq formats (cons 'raw (delq 'none formats))))
              ((string= a "--patch-with-raw")
               (setq formats (append '(patch raw) (delq 'none formats))))
              ((string-prefix-p "--patch-with-raw=" a)
               (ngit--die-with 129 "error: option `patch-with-raw' takes no value"))
              ((string-prefix-p "--raw=" a)
               (ngit--die-with 129 "error: option `raw' takes no value"))
              ((or (string= a "--no-raw") (string-prefix-p "--no-raw=" a))
               (ngit--die "unsupported diff option %s" a))
              ((string= a "--full-index") (setq ngit-diff--full-index t))
              ((string= a "--no-full-index") (setq ngit-diff--full-index nil))
              ;; parse-options.c's do_get_value rejects values on OPT_BOOL.
              ((string-prefix-p "--full-index=" a)
               (ngit--die-with 129 "error: option `full-index' takes no value"))
              ((string-prefix-p "--no-full-index=" a)
               (ngit--die-with 129 "error: option `no-full-index' takes no value"))
              ((string= a "--abbrev")
               (setq ngit-diff--abbrev-length nil ngit-diff--raw-no-abbrev nil))
              ((string= a "--no-abbrev")
               (setq ngit-diff--abbrev-length nil ngit-diff--raw-no-abbrev t))
              ((string-prefix-p "--no-abbrev=" a)
               (ngit--die-with 129 "error: option `no-abbrev' takes no value"))
              ((string-prefix-p "--abbrev=" a)
               (setq ngit-diff--abbrev-length (ngit-diff--parse-abbrev (substring a 9))
                     ngit-diff--raw-no-abbrev nil))
              ((string= a "--exit-code") (setq exit-code t))
              ((string= a "--quiet") (setq quiet t exit-code t))
              ;; diff_opt_unified: without a value only the patch is enabled.
              ((member a '("-U" "--unified"))
               (setq formats (cons 'patch (delq 'none formats))))
              ((string-match "\\`\\(?:-U\\|--unified=\\)\\([0-9]+\\)\\'" a)
               (setq ctx (string-to-number (match-string 1 a))
                     formats (cons 'patch (delq 'none formats))))
              ((string= a "--follow") (setq follow t))
              ((string= a "--relative") (setq relative t))
              ((string-prefix-p "--relative=" a)
               (setq relative t ngit-diff--relative-prefix (substring a 11)))
              ((string= a "--no-relative") (setq relative nil))
              ((member a '("-p" "--patch" "-u"))
               (setq formats (cons 'patch (delq 'none formats))))
              ((member a '("-s" "--no-patch")) (setq formats '(none) ngit-diff--check nil))
              ((string= a "--patch-with-stat")
               (setq formats (append '(patch stat) (delq 'none formats))))
              ((string= a "--stat")
               (setq formats (cons 'stat (delq 'none formats))))
              ((member a '("--shortstat" "--numstat" "--summary"))
               (setq formats (cons (intern (substring a 2))
                                   (delq 'none formats))))
              ((or (member a '("--dirstat" "--dirstat-by-file" "--cumulative"
                               "--compact-summary" "--no-compact-summary"
                               "--stat-width" "--stat-name-width" "--stat-graph-width"
                               "--stat-count"))
                   (string-prefix-p "--stat=" a)
                   (string-prefix-p "--stat-width=" a)
                   (string-prefix-p "--stat-name-width=" a)
                   (string-prefix-p "--stat-graph-width=" a)
                   (string-prefix-p "--stat-count=" a)
                   (string-prefix-p "--dirstat=" a))
               (require 'ngit-diff-format)
               (let ((result (ngit-diff-format--parse-stat-option a args formats "diff")))
                 (setq args (car result) formats (cdr result))))
              ((string= a "--name-only") (push 'name-only formats))
              ((string= a "--name-status") (push 'name-status formats))
              ((string= a "--no-renames") (setq renames nil copies nil))
              ((member a '("-M" "--find-renames" "--find-renames=")) (setq renames t copies nil minimum nil))
              ((string-match "\\`\\(?:-M\\|--find-renames=\\)\\(.+\\)\\'" a)
               (setq renames t copies nil minimum (ngit--parse-rename-score (match-string 1 a))))
              ((member a '("-C" "--find-copies" "--find-copies="))
               (setq copies (1+ (or copies 0)) renames t)
               (when (> copies 1) (setq copies-harder t)))
              ((string-match "\\`--find-copies=\\(.+\\)\\'" a)
               (setq copies (1+ (or copies 0))
                     renames t
                     minimum (ngit--parse-rename-score
                              (match-string 1 a) "error: invalid argument to find-copies"))
               (when (> copies 1) (setq copies-harder t)))
              ((string-match "\\`-C\\(.+\\)\\'" a)
               (setq copies (1+ (or copies 0)) renames t
                     minimum (ngit--parse-rename-score
                              (match-string 1 a) "error: invalid argument to find-copies"))
               (when (> copies 1) (setq copies-harder t)))
              ((string= a "--find-copies-harder")
               (setq copies-harder t))
              ((string= a "--no-find-copies-harder") (setq copies-harder nil))
              ((string-prefix-p "--find-copies-harder=" a)
               (ngit--die-with 129 "error: option `find-copies-harder' takes no value"))
              ((member a '("-B" "--break-rewrites" "--break-rewrites="))
               (setq break-rewrites t break-scores '(30000 . 36000)))
              ((string-match "\\`--break-rewrites=\\(.*\\)\\'" a)
               (setq break-rewrites t break-scores (ngit--parse-break-scores (match-string 1 a))))
              ((string-match "\\`-B\\(.+\\)\\'" a)
               (setq break-rewrites t break-scores (ngit--parse-break-scores (match-string 1 a))))
              ((string-prefix-p ":(" a)
               (setq paths (ngit-verify-paths repo a args dashdash nil) args nil))
              ((and (string= a "-") (or revs cached))
               (ngit--die-with 129 "%s" ngit-diff--usage))
              ((member a '("-c" "--combined")) (setq combined-style 'combined))
              ((equal a "--cc") (setq combined-style 'dense))
              ((string-prefix-p "-" a)
               (unless invalid-zero-option
                 (require 'ngit-cli-options)
                 (ngit-diff--reject-boolean-value "diff" a)
                 (cond
                  ((and (string-prefix-p "--" a)
                        (ngit-cli-options--long-option-prefix-p "diff" a))
                   (unless invalid-zero-option
                     (setq invalid-zero-option a)))
                  ((or (string= a "--cc")
                       (ngit-cli-options--known-option-p "diff" a))
                   (ngit--die "unsupported diff option %s" a))
                  (ngit-diff--difftool
                   (setq invalid-zero-option a))
                  ((ngit-diff--cached-argument-p ngit-diff--original-arguments)
                   (ngit--option-error "diff" a nil))
                  (t (ngit--option-error "diff" a "error: invalid option: %s" a)))))
              (t
               (cond
                ((let ((range (ngit-diff--range repo a)))
                   (cond ((null range) nil)
                         ((eq range 'unknown)
                          (setq paths (ngit-verify-paths repo a args dashdash nil) args nil)
                          t)
                         ((progn (unless dashdash (ngit-verify-non-filename repo a)) nil))
                         ((eq (car range) 'symmetric) (push range symmetric) (setq ranges (1+ ranges)) t)
                         (t (push (cons (car range) t) revs) (push (cons (cadr range) nil) revs)
                            (setq ranges (1+ ranges)) t))))
                ((let* ((negated (and (> (length a) 1) (= (aref a 0) ?^)))
                        (sh (ngit-rev-parent-shorthand repo (if negated (substring a 1) a))))
                   ;; X^! and X^-N are X and its excluded parents, X^@ the
                   ;; parents; add_parents_only queues the parents before X,
                   ;; and a leading "^" flips every end's exclusion.
                   (when sh
                     ;; add_parents_only returns before X^@'s name is checked.
                     (unless (or dashdash (string-suffix-p "^@" a))
                       (ngit-verify-non-filename
                        repo (substring a (if negated 1 0) (string-match "\\^[!-][0-9]*\\'" a))))
                     (let ((entries (cdr sh)))
                       (unless (string-suffix-p "^@" a)
                         (setq entries (append (cdr entries) (list (car entries)))))
                       (dolist (e entries)
                         (push (cons (car e) (if negated (not (cdr e)) (cdr e))) revs)
                         (setq others (1+ others))))
                     t)))
                (t
                 ;; A name is a revision, ^X excluding X, unless it is
                 ;; unknown (X^-3 included): then it starts the paths.
                 (let* ((negated (string-prefix-p "^" a))
                        (name (if negated (substring a 1) a))
                        (failure nil)
                        (ngit-rev-record-path t)
                        (ngit-rev-path-context nil)
                        (hex (condition-case err (ngit-rev-parse repo name)
                               (ngit-fatal (signal (car err) (cdr err)))
                               (error (unless negated
                                        (setq failure (lambda () (ngit-rev-misspelt-error repo a err))))
                                      nil))))
                   (cond (hex
                          (unless dashdash (ngit-verify-non-filename repo name))
                          (push (cons hex negated) revs)
                          (push (cons (car revs) (cons name ngit-rev-path-context)) operands)
                          (setq others (1+ others)))
                         (t (setq paths (ngit-verify-paths repo a args dashdash failure)
                                  args nil))))))))))
    (when (and follow (/= (length paths) 1))
      (ngit--die "fatal: --follow requires exactly one pathspec"))
    (if copies-harder
        (setq copies (max 2 (or copies 0)))
      (when (> (or copies 0) 1) (setq copies 1)))
    (when invalid-zero-option
      (if (or cached revs)
          (ngit--die-with 129 "%s" ngit-diff--usage)
        (ngit--die-with 129 "error: invalid option: %s\n%s"
                        invalid-zero-option ngit-diff--usage)))
    ;; symdiff_prepare: a range, A..B or A...B, stands alone; A...B is
    ;; then its merge base and B.
    (when (or (> ranges 1) (and (> ranges 0) (> others 0)))
      (ngit--die-with 129 "%s" ngit-diff--usage))
    (when symmetric
      (setq revs (list (cons (nth 4 (car symmetric)) nil)
                       (cons (ngit-diff--merge-base repo (car symmetric)) t))))
    (setq revs (nreverse revs))
    ;; builtin_diff_tree and builtin_diff_combined take no --cached, and
    ;; the first diffs from an excluded second end.
    (when (and cached (cdr revs)) (ngit--die-with 129 "%s" ngit-diff--usage))
    (when (cdr (cadr revs)) (setq revs (nreverse revs)))
    (setq operands (mapcar (lambda (rev) (cdr (assq rev operands))) revs))
    (setq revs
          (cl-mapcar (lambda (rev name)
                    (condition-case err (ngit-peel repo (car rev) nil)
                      (error
                       (require 'ngit-rev-diagnostics)
                       (ngit-rev--read-failed err)
                       (ngit--die "fatal: bad object %s" (or (car name) (car rev))))))
                  revs operands))
    (let ((blob-count (seq-count (lambda (hex) (eq (ngit--object-type repo hex) 'blob))
                                 revs)))
      (when (> blob-count 0)
        (unless (and (not cached) (= blob-count (length revs))
                     (if (= blob-count 2) (null paths) (= (length paths) 1)))
          (ngit--die-with 129 "%s" ngit-diff--usage))
        (setq ngit-diff--blob-pair t)))
    ;; The work tree side needs one (setup_work_tree).
    (unless (or cached (cdr revs) (ngit-repo-toplevel repo))
      (ngit--die "fatal: this operation must be run in a work tree"))
    (when (or (eq ngit-diff-format--src-prefix 'ngit-diff-format--mnemonic-src)
              (eq ngit-diff-format--dst-prefix 'ngit-diff-format--mnemonic-dst))
      (require 'ngit-diff-format)
      ;; Git diff-lib.c selects run_diff_files/run_diff_index prefixes here;
      ;; builtin/diff.c's builtin_diff_tree uses a/b for tree comparisons.
      (ngit-diff-format--resolve-mnemonic-prefixes
       (cond (cached 'cached) ((= (length revs) 2) 'tree)
             ((= (length revs) 1) 'worktree) (t 'index))))
    (setq formats (delete-dups (or formats '(patch))))
    ;; diff_setup_done: name formats override every ordinary output bit,
    ;; independently of argument order.  -s resets the accumulated formats.
    (when (> (+ (if (memq 'name-only formats) 1 0)
                (if (memq 'name-status formats) 1 0)
                (if (memq 'none formats) 1 0)) 1)
      (ngit--die "fatal: options '--name-only', '--name-status', '--check', and '-s' cannot be used together"))
    (when (and ngit-diff--check (or (memq 'name-only formats)
                                    (memq 'name-status formats) (memq 'none formats)))
      (ngit--die "fatal: options '--name-only', '--name-status', '--check', and '-s' cannot be used together"))
    (setq out (cond ((memq 'name-status formats) 'name-status)
                    ((memq 'name-only formats) 'name-only)
                    ((memq 'patch formats) 'patch)
                    ((memq 'raw formats) 'raw)))
    (when (memq out '(name-only name-status)) (setq formats (list out)))
    (when (or (not relative) ngit-diff--blob-pair)
      (setq ngit-diff--relative-prefix ""))
    ;; Git loads the index only when one side is the index or work tree.
    (let* ((ngit--attr-skip-index (= (length revs) 2))
           (eol-warnings nil)
           (stats (seq-some (lambda (f) (memq f '(stat shortstat numstat dirstat))) formats))
           (pickaxe-reloads (and (memq (car ngit-diff--pickaxe) '(?S ?G))
                                 (not ngit-diff--pickaxe-all)
                                 (or stats (eq out 'patch))))
           (patch-reloads (and stats (eq out 'patch)))
           (ngit-convert-warning-observer
            (and (not quiet) (or pickaxe-reloads patch-reloads)
                 (lambda (path message) (push (cons path message) eol-warnings))))
           (items (unless ngit-diff--blob-pair (ngit-pathspec-items repo paths)))
           (refresh nil)
           (ngit-wt--refresh-clean
            (when (and (equal ngit-cli--option-dispatch-command "diff")
                       (not (or cached quiet ngit-diff--blob-pair
                                (= (length revs) 2)
                                (equal (getenv "GIT_OPTIONAL_LOCKS") "0"))))
              (lambda (source index entry position st)
                (when (and (eq source repo) (aref entry 4) (null (aref entry 5))
                           (ngit-paths-match-p items (aref entry 0))
                           (not (ngit-index-size-changed-p index entry st)))
                  (let ((replacement (ngit-status--refresh-stat index entry st)))
                    (when replacement (push (cons position replacement) refresh)))))))
           (changes
            (ngit-paths-filter-changes
             items
             (cond
            (ngit-diff--blob-pair
             (when paths (setq raw-zero-paths t))
             (ngit-diff--blob-change repo revs operands paths reverse-diff formats))
            ((cddr revs)
             (require 'ngit-diff-plumbing)
             (let* ((last (car revs))
                    (id (ngit-peel repo last 'commit t))
                    (commit (and id (ngit-commit id)))
                    (parents (cdr revs))
                    (ngit-dp--command "diff-tree")
                    (ngit-dp--formats formats)
                    (ngit-dp--context ctx)
                    (ngit-dp--reverse reverse-diff)
                    (ngit-dp--quiet quiet)
                    (ngit-dp--changed nil)
                    (ngit-dp--quick-hit nil)
                    (ngit-dp--stage nil)
                    (ngit-dp--merge combined-style)
                    (ngit-dp--all-paths nil)
                    (ngit-dp--recursive t)
                    (ngit-dp--trees nil) (ngit-dp--missing nil)
                    (ngit-dp--cached nil) (ngit-dp--root nil)
                    (ngit-dp--stdin nil) (ngit-dp--merge-base nil)
                    (ngit-dp--commit-id nil)
                    (ngit-dp--pretty nil) (ngit-dp--abbrev-commit nil)
                    (ngit-dp--shown nil)
                    (ngit-dp--renames t) (ngit-dp--minimum nil)
                    (ngit-dp--copies nil) (ngit-dp--harder nil)
                    (ngit-dp--break nil) (ngit-dp--rename-limit nil)
                    (ngit-dp--order nil) (ngit-dp--relative nil)
                    (ngit-dp--items items) (ngit-dp--prefix-cache nil))
               (let ((ngit--rv-repo repo) (ngit--cg-count 0))
               (unless commit (ngit--die "fatal: bad object %s" last))
               (ngit--parse commit)
               (ngit-dp--combined repo commit parents (ngit-dp--tree repo last)))
               (setq combined-output ngit-dp--changed)
               nil))
            ((= (length revs) 2)
             (ngit-diff-trees repo (ngit--tree-of repo (car revs)) (ngit--tree-of repo (cadr revs))))
            (cached
             (let ((head (ngit-resolve-ref repo "HEAD")))
               (ngit-diff-tree-index repo (cond (revs (ngit--tree-of repo (car revs)))
                                                (head (ngit--tree-of repo "HEAD"))))))
            (revs
             (let* ((index-changes (ngit-diff-tree-index repo (ngit--tree-of repo (car revs))))
                    (wt-changes (let ((ngit-wt--strict-links t))
                                   (ngit-wt-changes repo t nil nil nil (cons t items)))))
               (when (memq 'raw formats)
                 (setq raw-zero-paths (make-hash-table :test 'equal))
                 (dolist (c wt-changes) (puthash (aref c 0) t raw-zero-paths)))
               (ngit--compose-tree-wt repo index-changes wt-changes)))
              (t
               (let ((wt-changes (let ((ngit-wt--items items)
                                       (ngit-wt--strict-links t))
                                   (ngit-wt-changes repo t nil nil nil (cons t items)))))
                 (when (memq 'raw formats)
                   (setq raw-zero-paths t))
                 wt-changes)))
             (= (length revs) 2)))
           (copy-source-list
            (and copies-harder (not ngit-diff--blob-pair)
                 (ngit--copy-harder-sources
                  repo
                  (cond (revs (ngit--tree-of repo (car revs)))
                        ((or cached (null revs))
                         (and (ngit-resolve-ref repo "HEAD")
                              (ngit--tree-of repo "HEAD")))
                        (t nil))
                  changes items (and (null revs) (not cached))))))
      (unless (string= ngit-diff--relative-prefix "")
        (setq changes (seq-filter (lambda (c)
                                    (string-prefix-p ngit-diff--relative-prefix (aref c 0)))
                                  changes)))
      (setq changes (ngit-submodule-filter repo changes ngit-diff--ignore-submodules))
      (when (and ngit-diff--ita-visible (null revs))
        (if cached
            (let ((empty-bin (ngit-hash-blob "")) (ita nil))
              (dolist (change (ngit-wt-changes repo t))
                (when (or (eq (aref change 6) 'ita)
                          (and (listp (aref change 6)) (memq 'ita (aref change 6))))
                  (push (ngit-change (aref change 0) ?A 0 nil
                                     (aref change 4) empty-bin 'ita "") ita)))
              (setq changes (append changes (nreverse ita))))
          (dolist (change changes)
            (when (or (eq (aref change 6) 'ita)
                      (and (listp (aref change 6)) (memq 'ita (aref change 6))))
              (aset change 1 ?M)
              (aset change 2 (if (= (aref change 4) 0) #o100644 (aref change 4)))
              (aset change 3 (ngit-hash-blob ""))
              (aset change 6 nil)))))
      ;; diff_change/diff_addremove swap sides before diffcore.  Combined
      ;; unmerged records stay combined, matching Git's combined diff path.
      (when reverse-diff
        (setq ngit--spec-data-table (make-hash-table :test 'equal))
        (setq changes
              (mapcar (lambda (c)
                        (if (ngit--unmerged-stages c) c
                          (ngit-diff--reverse-change repo c))) changes)))
      (cond
       ((or (memq out '(name-only name-status))
            (and (not (eq out 'patch)) (not (memq 'none formats))))
        (setq changes (ngit--unmerged-name-queue repo changes cached renames
                                                 minimum reverse-diff copies copy-source-list
                                                 (and break-rewrites break-scores))
              expanded-unmerged t))
       ((and (eq out 'patch) (not cached) (null revs))
        (let (combined queued)
          (dolist (c changes)
            (if (ngit--combined-change-p c) (push c combined) (push c queued)))
          (setq changes
                (append (nreverse combined)
                        (ngit--unmerged-name-queue repo (nreverse queued) nil
                                                   renames
                                                   minimum reverse-diff copies copy-source-list
                                                   (and break-rewrites break-scores)))
                expanded-unmerged t)))
       ((or renames copies break-rewrites)
        (setq changes
              (ngit--diffcore-apply-options repo changes renames minimum copies copy-source-list
                                            (and break-rewrites break-scores)))))
      (when (or ngit-diff--filter ngit-diff--pickaxe
                ngit-diff--rotate-to ngit-diff--skip-to ngit-diff--check)
        (require 'ngit-diff-format)
        (setq changes (ngit-diff-format--prepare-changes repo changes)))
      ;; Pickaxe releases its filespec buffers before the output pass.
      (when (and eol-warnings pickaxe-reloads)
        (ngit-diff--repeat-eol-warnings changes eol-warnings))
      ;; Combined work-tree diffs flush immediately, before diff_flush emits
      ;; the ordinary queue's stats, summary and patch (combine-diff.c).
      (when (and (eq out 'patch) (not cached) (null revs))
        (setq changes
              (seq-filter
               (lambda (c)
                 (if (ngit--combined-change-p c)
                     (let ((stages (ngit--unmerged-stages c)))
                       (setq combined-output t)
                       (unless quiet
                         (if (memq 'raw formats)
                             (progn
                               (ngit-diff--color-opaque-mark ngit-diff--color-opaque-start)
                               (ngit-diff--emit-combined-raw repo c)
                               (ngit-diff--color-opaque-mark ngit-diff--color-opaque-end))
                           (ngit--emit-combined repo c (aref stages 2) (aref stages 3) ctx)))
                       nil)
                   t)) changes)))
      (setq ngit-diff--queue-total (length changes))
      (ngit-diff--helpers-p repo)
      (when (and ngit-diff--difftool (not quiet) ngit-diff--ext-diff
                 (or (nth 3 ngit-diff--difftool) (eq out 'patch))
                 (not ngit-diff--check))
        (when (and refresh (ngit-config-bool repo "diff.autorefreshindex" t))
          (ngit-status--write-refresh repo refresh))
        (when (and (nth 3 ngit-diff--difftool) exit-code changes)
          (ngit--die-with 1 ""))
        (let ((status (or (apply #'ngit-difftool--run-changes repo changes ngit-diff--difftool) 0)))
          (throw 'ngit-difftool-stop
                 (if (and (= status 0) exit-code changes) 1 status))))
      (let ((separator nil))
        ;; diff_flush_raw precedes numstat/stat/summary and patch output.
        (when (and (not quiet) (not ngit-diff--check) (memq 'raw formats))
          (ngit-diff--color-opaque-mark ngit-diff--color-opaque-start)
          (ngit-diff--emit-raw repo changes
                               (and (not reverse-diff) (not cached) raw-zero-paths)
                               (or (and reverse-diff copies
                                        (seq-some (lambda (c) (memq (aref c 1) '(?A ?R ?C))) changes)
                                        'copies)
                                   (and (or renames copies break-rewrites)
                                    (or (seq-some (lambda (c)
                                                    (or (memq (aref c 1) '(?R ?C))
                                                        (and (= (aref c 1) ?M) (ngit--rewrite-percent c))
                                                        (and (= (aref c 1) ?U) (aref c 8)))) changes)
                                        (and (seq-some (lambda (c) (= (aref c 1) ?A)) changes)
                                             (seq-some (lambda (c) (= (aref c 1) ?D)) changes)))))
                               (and reverse-diff (not cached) raw-zero-paths)
                               reverse-diff)
          (ngit-diff--color-opaque-mark ngit-diff--color-opaque-end)
          (setq separator (and changes t)))
        (when (and (not quiet) (not ngit-diff--check) stats)
          (require 'ngit-diff-stat)
          (let ((ngit-diff-stat--index-attributes
                 (and cached (not (eq out 'patch))
                      (seq-some (lambda (f) (memq f '(stat shortstat numstat))) formats))))
            (ngit-diff--emit-stats repo changes formats ctx))
          (when (ngit-diff-stat--counts-separator-p repo formats)
            (setq separator (and changes t))))
        (when (and (not quiet) (not ngit-diff--check) (memq 'summary formats))
          (require 'ngit-log)
          (let ((summary (seq-filter
                          (lambda (c)
                            (and (not (ngit--unmerged-stages c))
                                 (or (memq (aref c 1) '(?A ?D ?R ?C))
                                     (and (= (aref c 1) ?M) (ngit--rewrite-percent c))
                                     (/= (aref c 2) (aref c 4))))) changes)))
            (when summary
              ;; diff_summary() prints root-relative paths even under
              ;; --relative (diff.c).
              (ngit--emit-summary summary)
              (setq separator t))))
        ;; diff.c:diff_flush inserts the auxiliary-output separator.
        (when (and (not quiet) (not ngit-diff--check) separator (eq out 'patch))
          (ngit-diff--color-opaque-mark ngit-diff--color-opaque-start)
          (ngit--emit (if ngit-diff--zero "\0" "\n"))
          (ngit-diff--color-opaque-mark ngit-diff--color-opaque-end)))
      (when (and (not quiet) (or out ngit-diff--check) (not (memq 'none formats)))
       ;; Diffstat releases the filespec buffers before patch output.
       (when (and eol-warnings patch-reloads)
         (ngit-diff--repeat-eol-warnings changes eol-warnings))
       ;; Between two trees every change is an ordinary pair: compute the
       ;; patches in workers when there are enough of them.
       (let ((texts (and (not ngit-diff--check)
                         (eq out 'patch) (= (length revs) 2) (cdr changes)
                         (not (seq-some #'ngit--unmerged-stages changes))
                         (not (seq-some #'ngit-submodule-change-p changes))
                         (ngit-diff--parallel-texts
                          (lambda (c) (ngit--emit-patch repo c ctx reverse-diff)) changes
                          (lambda ()
                            (require 'ngit-log)
                            (ngit--prewarm-diff-attrs repo changes))))))
         (when texts
           (mapc #'ngit--emit texts)
           (setq changes-emitted t)))
       (when (memq out '(name-only name-status))
         (ngit-diff--color-opaque-mark ngit-diff--color-opaque-start))
       (when (and ngit-diff--check ngit-diff--check-lines)
         (dolist (line ngit-diff--check-lines)
           (if (string-suffix-p "\n" line) (ngit--emit line)
             (ngit--emit line "\n"))))
       (dolist (c (unless (or changes-emitted (eq out 'raw) ngit-diff--check)
                    (if (eq out 'patch) (ngit-diff--external-first repo changes) changes)))
        (if (null (ngit--unmerged-stages c))
            (pcase out
              ('name-only
               (if ngit-diff--zero
                   (ngit-diff--emit-name-record nil (ngit-diff--display (aref c 0)))
                 (ngit--emit (ngit-quote-path (ngit-diff--display (aref c 0))) "\n")))
              ('name-status
               (let* ((old-path (aref c 8))
                      (path (ngit-diff--display
                             (if ngit-diff--blob-pair (or old-path (aref c 0)) (aref c 0))))
                      (source (and old-path (not ngit-diff--blob-pair)
                                   (ngit-diff--display old-path))))
                 (if ngit-diff--zero
                     (ngit-diff--emit-name-record (ngit--diff-status-label c) path source)
                   (ngit--emit (ngit--diff-status-label c) "\t"
                               (if source (concat (ngit-quote-path source) "\t") "")
                               (ngit-quote-path path) "\n"))))
              ('raw nil)
              (_ (ngit--emit-patch repo c ctx reverse-diff)))
          (let* ((stages (ngit--unmerged-stages c))
                 (stage2 (and stages (aref stages 2)))
                 (stage3 (and stages (aref stages 3)))
                 (ordinary (and (not expanded-unmerged) (eq out 'patch) (not cached)
                                (ngit--unmerged-stage2-change repo c))))
            (pcase out
              ('name-only
               (if ngit-diff--zero
                   (ngit-diff--emit-name-record nil (ngit-diff--display (aref c 0)))
                 (ngit--emit (ngit-quote-path (ngit-diff--display (aref c 0))) "\n")))
              ('name-status
               (if ngit-diff--zero
                   (ngit-diff--emit-name-record (if (aref c 8) "U100" "U")
                                                 (ngit-diff--display (or (aref c 8) (aref c 0))))
                 (ngit--emit (if (aref c 8) "U100" "U") "\t"
                             (ngit-quote-path (ngit-diff--display (or (aref c 8) (aref c 0)))) "\n")))
              ('raw nil)
              (_
               (cond
                (cached
                 (ngit-diff--emit-unmerged repo (or (aref c 8) (aref c 0))))
                ((and stage2 stage3) (ngit--emit-combined repo c stage2 stage3 ctx))
                (t
                 (ngit-diff--emit-unmerged repo (or (aref c 8) (aref c 0)))
                 (when ordinary (ngit--emit-patch repo
                                                  (if reverse-diff
                                                      (ngit-diff--reverse-change repo ordinary)
                                                    ordinary)
                                                  ctx reverse-diff))))))))))
       (when (memq out '(name-only name-status))
         (ngit-diff--color-opaque-mark ngit-diff--color-opaque-end))
    (when ngit-rename-limit-warning
      (ngit-native-write-stderr
       (format "warning: exhaustive rename detection was skipped due to too many files.\nwarning: you may want to set your diff.renameLimit variable to at least %d and retry the command.\n"
               ngit-rename-limit-warning)))
    (when (and refresh (ngit-config-bool repo "diff.autorefreshindex" t))
      (ngit-status--write-refresh repo refresh))
    (+ (if (and ngit-diff--check ngit-diff--check-lines (not quiet)) 2 0)
       (if (and exit-code
                (if (ngit-diff--helpers-p repo)
                    ;; An external diff or a conversion can find no difference.
                    (or combined-output
                        (progn
                          (require 'ngit-diff-helper)
                          (ngit-diff-helper-exit-changes-p
                           repo changes (if quiet '(none) formats) (if quiet nil out) ctx)))
                 (if (or ngit-xdiff--whitespace-options ngit-xdiff-ignore-regexes)
                    (ngit-diff--exit-visible-changes-p
                     repo changes (if quiet '(none) formats) (if quiet nil out) ctx)
                  (or changes combined-output))))
           1 0)))))

(provide 'ngit-diff)

;;; ngit-diff.el ends here
