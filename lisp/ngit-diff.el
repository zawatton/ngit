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
(declare-function ngit-parse-commit-object "ngit-log" (repo commit))
(declare-function ngit-merge-bases "ngit-log" (repo one twos))
(declare-function ngit-native-write-stderr "ngit-native" (string))
(declare-function ngit-verify-filename "ngit-cli" (repo arg diagnose failure))
(declare-function ngit-verify-non-filename "ngit-cli" (repo arg))
(declare-function ngit-cli-options--long-option-prefix-p "ngit-cli-options"
                  (command arg))

(defvar ngit-rename-limit-warning)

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
                      (if old-bin (ngit-hex old-bin) (make-string 40 ?0)) "\0"
                      (if new-bin (ngit-hex new-bin) (make-string 40 ?0))) parts)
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

(defun ngit-diff--color-output (parts)
  "Color text segments in queued PARTS, preserving marked -z byte records."
  (let ((opaque nil) (chunk nil) out)
    (dolist (part parts)
      (if (or (eq part ngit-diff--color-opaque-start)
              (eq part ngit-diff--color-opaque-end))
          (progn
            (when chunk
              (push (let ((text (apply #'concat (nreverse chunk))))
                      (if opaque text (ngit--color-log-diff text))) out)
              (setq chunk nil))
            (setq opaque (eq part ngit-diff--color-opaque-start)))
        (push part chunk)))
    (when chunk
      (let ((text (apply #'concat (nreverse chunk))))
        (push (if opaque text (ngit--color-log-diff text)) out)))
    (apply #'concat (nreverse out))))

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
  "Emit CHANGES in Git's raw format, as diff_flush_raw in diff.c.
NEW-ZERO marks work-tree sides whose IDs stay zero; HASH-CANDIDATES records
whose IDs diffcore-rename.c:hash_filespec populated.  Raw records use mode
pairs, abbreviated object names, status and quoted paths."
  (dolist (c changes)
    (let* ((status (aref c 1))
           (old-mode (aref c 2)) (new-mode (aref c 4))
           ;; diff-lib.c:run_diff_files leaves work-tree object names zero;
           ;; gitlinks and diffcore rename candidates retain their IDs.
           (old-zero-p (or (eq old-zero t)
                           (and (hash-table-p old-zero)
                                (gethash (aref c 0) old-zero))))
           (new-zero-p (or (eq new-zero t)
                           (and (hash-table-p new-zero)
                                (gethash (aref c 0) new-zero))))
           (old-keep (or (and reverse hash-candidates
                              (memq status '(?A ?D ?R ?C)))
                         (and reverse (= old-mode ngit-mode-gitlink)
                              (not (and (listp (aref c 6))
                                        (memq 'new-commits (aref c 6)))))))
           (old-bin (if (and old-zero-p (not old-keep)) nil (aref c 3)))
           (new-bin (and (or (not new-zero-p)
                             (and (= new-mode ngit-mode-gitlink)
                                  (not (and (listp (aref c 6))
                                            (memq 'new-commits (aref c 6)))))
                             reverse
                             (and hash-candidates
                                  (or (memq status '(?A ?D ?R ?C ?U))
                                      (and (= status ?M) (ngit--rewrite-percent c)))))
                       (or (aref c 5)
                           (and (memq status '(?C ?M)) (aref c 7)
                                (ngit-hash-blob (aref c 7))))))
           (width ngit-diff--raw-no-abbrev))
      (ngit-diff--emit-machine-record
       (concat
        (format ":%06o %06o %s %s %s"
                old-mode new-mode
                (ngit--abbrev-bin repo old-bin width)
                (ngit--abbrev-bin repo new-bin width)
                (if (or (memq status '(?R ?C))
                        (ngit--rewrite-percent c)
                        (and (= status ?U) (aref c 8)))
                    (format "%c%03d" status
                            (or (ngit--rewrite-percent c) (ngit-similarity-percent c)))
                  (string (if (and (not reverse)
                                   (eq (aref c 6) 'ita)) ?A status))))
        (if ngit-diff--zero "\0" "\t")
        (if (and (memq status '(?R ?C)) (aref c 8))
            (concat (ngit-diff--output-path (ngit-diff--display (aref c 8)))
                    (if ngit-diff--zero "\0" "\t")
                    (ngit-diff--output-path (ngit-diff--display (aref c 0))))
          (ngit-diff--output-path (ngit-diff--display
                                   (if (and (= status ?U) (aref c 8)) (aref c 8) (aref c 0)))))
        (if ngit-diff--zero "\0" "\n"))))))

(defun ngit-diff--emit-combined-raw (repo c)
  "Emit combined raw record C, as combine-diff.c:show_raw_diff does."
  (let* ((stages (ngit--unmerged-stages c))
         (one (aref stages 2)) (two (aref stages 3))
         (width ngit-diff--raw-no-abbrev)
         (zeros (ngit--abbrev-bin repo nil width)))
    (ngit--emit
     (format "::%06o %06o %06o %s %s %s MM"
             (if one (aref one 2) 0) (if two (aref two 2) 0) (aref c 4)
             (ngit--abbrev-bin repo (and one (aref one 1)) width)
             (ngit--abbrev-bin repo (and two (aref two 1)) width)
             zeros)
     (if ngit-diff--zero "\0" "\t")
     (ngit-diff--output-path (aref c 0)) (if ngit-diff--zero "\0" "\n"))))

(defun ngit-diff--display (path)
  (let ((n (length ngit-diff--relative-prefix)))
    (when (and (> n 0) (< n (length path)) (= (aref path n) ?/))
      (setq n (1+ n)))
    (substring path n)))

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
    (when (and (= status ?R) (aref change 8))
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

(defun ngit--binary-p (repo path data)
  (let ((diff (and repo (cdr (assoc "diff" (ngit-attrs repo path '("diff")))))))
    (cond ((eq diff 'unset) t)
          ((equal diff "binary") t)
          ((eq diff 'set) nil)
          ;; git looks for a NUL in the first 8000 bytes.  A native search
          ;; of the whole string beats a regexp match on a copied head.
          (t (let ((nul (string-search "\0" data)))
               (and nul (< nul 8000) t))))))

(defun ngit--abbrev-bin (repo bin &optional full-index)
  "Format BIN for diff output, using FULL-INDEX when non-nil.
A nil BIN is Git's all-zero object ID.  Without FULL-INDEX, use the
command's configured abbreviation width."
  ;; diff.c's OPT__ABBREV feeds fill_metainfo, whose explicit widths use
  ;; find_unique_abbrev_r with MINIMUM_ABBREV (4).
  (let ((hex (if bin (ngit-hex bin) (make-string 40 ?0))))
    (if full-index hex
      (ngit-abbrev repo hex ngit-diff--abbrev-length))))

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
        (max 4 (min 40 width))))))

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

(defun ngit--combined-line (rec)
  "Return REC without its line feed, as combine-diff stores it."
  (if (and (> (length rec) 0) (= (aref rec (1- (length rec))) 10))
      (substring rec 0 (1- (length rec)))
    rec))

(defun ngit--combined-whitespace-key (line)
  "Normalize LINE as combine-diff.c:match_string_spaces does.
For combined coalescing, -b takes precedence over -w and any whitespace
flag trims trailing XDL whitespace before comparing the remaining bytes."
  (let* ((all (memq 'ignore-all-space ngit-xdiff--whitespace-options))
         (change (memq 'ignore-space-change ngit-xdiff--whitespace-options))
         (trim (or all change
                   (memq 'ignore-space-at-eol ngit-xdiff--whitespace-options)
                   (memq 'ignore-cr-at-eol ngit-xdiff--whitespace-options)))
         (equal-mode trim)
         (collapse (and change equal-mode))
         (end (length line)) (i 0) (j 0) (out (make-string (length line) 0))
         in-space ch)
    ;; combine-diff.c applies the trailing trim before its selected internal
    ;; comparison rule.  In particular --ignore-cr-at-eol trims all trailing
    ;; XDL whitespace here, and -b wins when both -b and -w are set.
    (when trim
      (while (and (> end 0) (memq (aref line (1- end)) '(32 9 13)))
        (setq end (1- end))))
    (if (not equal-mode)
        line
      (while (< i end)
        (setq ch (aref line i))
        (cond
         ((and collapse (memq ch '(32 9 13)))
          (unless in-space (aset out j 32) (setq j (1+ j)))
          (setq in-space t))
         ((and all (not collapse) (memq ch '(32 9 13))))
         (t (aset out j ch) (setq j (1+ j) in-space nil)))
        (setq i (1+ i)))
      ;; Raw-byte characters in a multibyte OUT become plain bytes again.
      (with-no-warnings (string-as-unibyte (substring out 0 j))))))

(defun ngit--combined-equality-keys-p ()
  "Whether current whitespace options alter combined lost-line equality."
  (or (memq 'ignore-all-space ngit-xdiff--whitespace-options)
      (memq 'ignore-space-change ngit-xdiff--whitespace-options)
      (memq 'ignore-space-at-eol ngit-xdiff--whitespace-options)
      (memq 'ignore-cr-at-eol ngit-xdiff--whitespace-options)))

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
        ((or (memq 'stat formats) (memq 'shortstat formats) (memq 'numstat formats))
         (ngit-diff--whitespace-visible-changes-p repo changes context))
        ((memq 'raw formats) (or changes nil))
        ((or (memq 'patch formats)
             (memq 'none formats))
         (ngit-diff--whitespace-visible-changes-p repo changes context))
        ;; diff_flush does not use the content queue for summary-only output.
        (t nil)))

(defun ngit--combined-coalesce (base new parent)
  "Coalesce lost lines NEW into BASE for PARENT using git's LCS ties."
  (cond
   ((null new) base)
   ((null base) new)
   (t
    (let* ((a (vconcat base)) (b (vconcat new))
           (na (length a)) (nb (length b))
           (compare-keys (ngit--combined-equality-keys-p))
           (keys-a (and compare-keys (make-vector na nil)))
           (keys-b (and compare-keys (make-vector nb nil)))
           (lcs (make-vector (1+ na) nil))
           (dir (make-vector (1+ na) nil))
           (i 0) j)
      (when compare-keys
        (while (< i na)
          (aset keys-a i (ngit--combined-whitespace-key (aref (aref a i) 0)))
          (setq i (1+ i)))
        (setq i 0)
        (while (< i nb)
          (aset keys-b i (ngit--combined-whitespace-key (aref (aref b i) 0)))
          (setq i (1+ i)))
        (setq i 0))
      (while (<= i na)
        (aset lcs i (make-vector (1+ nb) 0))
        (aset dir i (make-vector (1+ nb) 'base))
        (setq i (1+ i)))
      (setq j 1)
      (while (<= j nb)
        (aset (aref dir 0) j 'new)
        (setq j (1+ j)))
      (setq i 1)
      (while (<= i na)
        (setq j 1)
        (while (<= j nb)
          (cond
           ;; combine-diff.c:match_string_spaces uses these same whitespace
           ;; flags when it coalesces lines deleted by each parent.
           ((if compare-keys
                (equal (aref keys-a (1- i)) (aref keys-b (1- j)))
              (string= (aref (aref a (1- i)) 0) (aref (aref b (1- j)) 0)))
            (aset (aref lcs i) j (1+ (aref (aref lcs (1- i)) (1- j))))
            (aset (aref dir i) j 'match))
           ((>= (aref (aref lcs i) (1- j))
                (aref (aref lcs (1- i)) j))
            (aset (aref lcs i) j (aref (aref lcs i) (1- j)))
            (aset (aref dir i) j 'new))
           (t
            (aset (aref lcs i) j (aref (aref lcs (1- i)) j))
            (aset (aref dir i) j 'base)))
          (setq j (1+ j)))
        (setq i (1+ i)))
      (setq i na j nb)
      (let (actions out)
        (while (or (> i 0) (> j 0))
          (let ((d (aref (aref dir i) j)))
            (push d actions)
            (cond ((eq d 'match) (setq i (1- i) j (1- j)))
                  ((eq d 'new) (setq j (1- j)))
                  (t (setq i (1- i))))))
        (setq i 0 j 0)
        (dolist (d actions)
          (cond
           ((eq d 'match)
            (let ((line (copy-sequence (aref a i))))
              (aset line 1 (logior (aref line 1) (ash 1 parent)))
              (push line out))
            (setq i (1+ i) j (1+ j)))
           ((eq d 'new)
            (push (aref b j) out)
            (setq j (1+ j)))
           (t
            (push (aref a i) out)
            (setq i (1+ i)))))
        (nreverse out))))))

(defun ngit--combined-find (lines mark i cnt want-clear)
  (while (and (<= i cnt)
              (if want-clear
                  (/= 0 (logand (aref (aref lines i) 1) mark))
                (= 0 (logand (aref (aref lines i) 1) mark))))
    (setq i (1+ i)))
  i)

(defun ngit--combined-adjust-tail (lines all begin i)
  (if (and (<= (1+ begin) i)
           (= 0 (logand (aref (aref lines (1- i)) 1) all)))
      (1- i)
    i))

(defun ngit--combined-give-context (lines cnt ctx)
  (let* ((mark 4) (no-pre 8)
         (i (ngit--combined-find lines mark 0 cnt nil)))
    (if (> i cnt)
        nil
      (while (<= i cnt)
        (let ((j (max 0 (- i ctx))) k)
          (while (< j i)
            (when (= 0 (logand (aref (aref lines j) 1) mark))
              (aset (aref lines j) 1
                    (logior (aref (aref lines j) 1) no-pre)))
            (aset (aref lines j) 1 (logior (aref (aref lines j) 1) mark))
            (setq j (1+ j)))
          (let ((again t))
            (while again
              (setq again nil)
              (setq j (ngit--combined-find lines mark i cnt t))
              (if (> j cnt)
                  (setq i (1+ cnt))
                (setq k (ngit--combined-find lines mark j cnt nil))
                (setq j (ngit--combined-adjust-tail lines 3 i j))
                (if (< k (+ j ctx))
                    (progn
                      (while (< j k)
                        (aset (aref lines j) 1
                              (logior (aref (aref lines j) 1) mark))
                        (setq j (1+ j)))
                      (setq i k again t))
                  (setq i k k (min (1+ cnt) (+ j ctx)))
                  (while (< j k)
                    (aset (aref lines j) 1
                          (logior (aref (aref lines j) 1) mark))
                    (setq j (1+ j)))))))))
      t)))

(defun ngit--combined-make-hunks (lines cnt ctx)
  "Mark dense combined hunks in LINES and add CTX context."
  (let ((i 0) (mark 4) (all 3))
    (while (<= i cnt)
      (if (or (/= 0 (logand (aref (aref lines i) 1) all))
              (aref (aref lines i) 2))
          (aset (aref lines i) 1 (logior (aref (aref lines i) 1) mark))
        (aset (aref lines i) 1 (logand (aref (aref lines i) 1) (lognot mark))))
      (setq i (1+ i)))
    (setq i 0)
    (while (<= i cnt)
      (while (and (<= i cnt) (= 0 (logand (aref (aref lines i) 1) mark)))
        (setq i (1+ i)))
      (when (<= i cnt)
        (let ((begin i) (j (1+ i)) end (same 0) interesting)
          (catch 'end
            (while (<= j cnt)
              (when (= 0 (logand (aref (aref lines j) 1) mark))
                (let* ((la (ngit--combined-adjust-tail lines all begin j))
                       (limit (min (1+ cnt) (+ la ctx))) (found nil))
                  (setq la limit)
                  (while (and (> la 0) (<= j (1- la)) (not found))
                    (setq la (1- la))
                    (when (/= 0 (logand (aref (aref lines la) 1) mark))
                      (setq found t)))
                  (unless found (throw 'end nil))
                  (setq j la)))
              (setq j (1+ j))))
          (setq end j j begin)
          (while (and (< j end) (not interesting))
            (let ((d (logand (aref (aref lines j) 1) all)))
              (when (/= d 0)
                (if (= same 0) (setq same d)
                  (unless (= same d) (setq interesting t)))))
            (dolist (lost (aref (aref lines j) 2))
              (let ((d (aref lost 1)))
                (if (= same 0) (setq same d)
                  (unless (= same d) (setq interesting t)))))
            (setq j (1+ j)))
          (when (and (not interesting) (/= same all))
            (setq j begin)
            (while (< j end)
              (aset (aref lines j) 1
                    (logand (aref (aref lines j) 1) (lognot mark)))
              (setq j (1+ j))))
          (setq i end))))
    (ngit--combined-give-context lines cnt ctx)))

(defun ngit--combined-output-line (line)
  (if (and (> (length line) 0) (= (aref line (1- (length line))) 13))
      (concat (substring line 0 (1- (length line))) "\r\n")
    (concat line "\n")))

(defun ngit--combined-u64 (n)
  "Return N interpreted as an unsigned 64-bit counter."
  (if (< n 0) (+ n 18446744073709551616) n))

(defun ngit--combined-dump (lines cnt ctx)
  (let ((lno 0) (mark 4) (no-pre 8) (all 3) out comment)
    (while (<= lno cnt)
      (while (and (<= lno cnt) (= 0 (logand (aref (aref lines lno) 1) mark)))
        (let ((line (aref (aref lines lno) 0)))
          (when (and line (> (length line) 0)
                     (let ((c (aref line 0)))
                       (or (and (>= c ?a) (<= c ?z))
                           (and (>= c ?A) (<= c ?Z)) (memq c '(?_ ?$)))))
            (setq comment line)))
        (setq lno (1+ lno)))
      (when (<= lno cnt)
        (let ((end (1+ lno)) (null-context 0) rlines i)
          (while (and (<= end cnt)
                      (/= 0 (logand (aref (aref lines end) 1) mark)))
            (setq end (1+ end)))
          (setq rlines (- end lno))
          (when (< cnt end) (setq rlines (1- rlines)))
          (when (= ctx 0)
            (setq i lno)
            (while (< i end)
              (when (= 0 (logand (aref (aref lines i) 1) all))
                (setq null-context (1+ null-context)))
              (setq i (1+ i)))
            (setq rlines (- rlines null-context)))
          (let ((p0 (aref (aref (aref lines lno) 3) 0))
                (p1 (aref (aref (aref lines lno) 3) 1))
                (e0 (aref (aref (aref lines end) 3) 0))
                (e1 (aref (aref (aref lines end) 3) 1))
                (comment-limit (and comment (min 40 (length comment))))
                (comment-pos 0) (comment-end 0))
            (while (and comment-limit (< comment-pos comment-limit))
              (unless (memq (aref comment comment-pos) '(9 10 11 12 13 32))
                (setq comment-end comment-pos))
              (setq comment-pos (1+ comment-pos)))
            (push (concat "@@@ -" (number-to-string p0) ","
                          (number-to-string (ngit--combined-u64 (- e0 p0 null-context)))
                          " -" (number-to-string p1) ","
                          (number-to-string (ngit--combined-u64 (- e1 p1 null-context)))
                          " +" (number-to-string (1+ lno)) ","
                          (number-to-string (ngit--combined-u64 rlines)) " @@@"
                          (if (> comment-end 0)
                              (concat " " (substring comment 0 comment-end))
                            "")
                          "\n") out))
          (while (< lno end)
            (let* ((sl (aref lines lno))
                   (lost (if (/= 0 (logand (aref sl 1) no-pre)) nil (aref sl 2))))
              (dolist (ll lost)
                (push (concat (if (/= 0 (logand (aref ll 1) 1)) "-" " ")
                              (if (/= 0 (logand (aref ll 1) 2)) "-" " ")
                              (ngit--combined-output-line (aref ll 0))) out))
              (setq lno (1+ lno))
              (when (<= lno cnt)
                (unless (and (= ctx 0) (= 0 (logand (aref sl 1) all)))
                  (push (concat (if (/= 0 (logand (aref sl 1) 1)) "+" " ")
                                (if (/= 0 (logand (aref sl 1) 2)) "+" " ")
                                (ngit--combined-output-line (aref sl 0))) out)))))
          (setq comment nil))))
    (apply #'concat (nreverse out))))

(defun ngit--combined-hunks (parent0 parent1 result ctx)
  "Return dense combined hunks for two PARENT strings and RESULT."
  (let* ((d0 (ngit--xdiff-script parent0 result))
         (d1 (ngit--xdiff-script parent1 result))
         (result-lines (aref d0 1)) (cnt (length result-lines))
         (lines (make-vector (+ cnt 2) nil)) (i 0))
    (while (<= i (1+ cnt))
      (aset lines i (vector (and (< i cnt) (ngit--combined-line (aref result-lines i)))
                            0 nil (vector 0 0)))
      (setq i (1+ i)))
    (let ((parent 0))
      (dolist (d (list d0 d1))
        (let (per-bucket)
          (dolist (h (aref d 2))
            (let ((pi (aref h 0)) (ri (aref h 1))
                  (pn (aref h 2)) (rn (aref h 3)) lost)
              (while (< pi (+ (aref h 0) pn))
                (push (vector (ngit--combined-line (aref (aref d 0) pi))
                              (ash 1 parent)) lost)
                (setq pi (1+ pi)))
              (when lost
                (let ((cell (assoc ri per-bucket)))
                  (if cell (setcdr cell (append (cdr cell) (nreverse lost)))
                    (push (cons ri (nreverse lost)) per-bucket))))
              (while (< ri (+ (aref h 1) rn))
                (aset (aref lines ri) 1
                      (logior (aref (aref lines ri) 1) (ash 1 parent)))
                (setq ri (1+ ri)))))
          (dolist (bucket per-bucket)
            (let ((sl (aref lines (car bucket))))
              (aset sl 2 (ngit--combined-coalesce (aref sl 2) (cdr bucket) parent)))))
        (let ((p-line 1) (mask (ash 1 parent)))
          (setq i 0)
          (while (<= i cnt)
            (aset (aref (aref lines i) 3) parent p-line)
            (dolist (ll (aref (aref lines i) 2))
              (when (/= 0 (logand (aref ll 1) mask))
                (setq p-line (1+ p-line))))
            (when (and (< i cnt) (= 0 (logand (aref (aref lines i) 1) mask)))
              (setq p-line (1+ p-line)))
            (setq i (1+ i)))
          (aset (aref (aref lines (1+ cnt)) 3) parent p-line))
        (setq parent (1+ parent))))
    (ngit--combined-make-hunks lines cnt ctx)
    (ngit--combined-dump lines cnt ctx)))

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
         (sub (and populated (ngit-discover dir)))
         (head (and sub (ngit-resolve-ref sub "HEAD")))
         (bin (and head (ngit-unhex head))))
    (concat "Subproject commit "
            (if bin (ngit-hex bin) (make-string 40 ?0)) "\n")))

(defun ngit--emit-combined (repo c stage2 stage3 ctx)
  "Emit a two-parent combined work-tree diff for unmerged change C."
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
    (if (or (ngit--binary-p repo path old2) (ngit--binary-p repo path old3)
            (ngit--binary-p repo path result))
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
\(check_blank_at_eof), for `ngit--color-log-diff' to read and drop.")

(defun ngit-diff--count-trailing-blank (s)
  "Port of count_trailing_blank: blank lines at the end of S."
  (let ((size (length s)) (cnt 0))
    (if (= size 0) 0
      (let ((ptr (1- size)))
        (when (= (aref s ptr) ?\n) (setq ptr (1- ptr)))
        (catch 'done
          (while (< 0 ptr)
            (let ((prev ptr))
              (while (and (<= 0 prev) (/= (aref s prev) ?\n)) (setq prev (1- prev)))
              (unless (string-match-p "\\`[ \t\n\r]*\\'" (substring s (1+ prev) (1+ ptr)))
                (throw 'done nil))
              (setq cnt (1+ cnt) ptr (1- prev)))))
        cnt))))

(defun ngit-diff--blank-eof-mark (old new)
  "The \\0E marker line of `ngit-diff--mark-blank-eof' for OLD and NEW."
  (let ((l1 (ngit-diff--count-trailing-blank old))
        (l2 (ngit-diff--count-trailing-blank new)))
    (if (<= l2 l1) "\0E 0 0\n"
      (format "\0E %d %d\n" (1+ (- (ngit--count-lines old) l1))
              (1+ (- (ngit--count-lines new) l2))))))

(defun ngit--rewrite-hunks (old new)
  "Return a complete deletion and insertion diff for OLD and NEW."
  (let* ((recs1 (ngit-xdiff--split-shared old))
         (recs2 (ngit-xdiff--split-shared new))
         (script (list (vector 0 0 (length recs1) (length recs2) nil))))
    (ngit-xdiff--emit recs1 recs2 script 0)))

(defun ngit--emit-patch-part (repo path-a path-b old-mode old-bin old-data new-mode new-bin
                                  new-data dirty rename ctx &optional reverse rewrite-score)
  "Emit one file pair; a nil BIN means that side is absent."
  (let* ((a-name (ngit-quote-path (concat (if reverse "b/" "a/") (ngit-diff--display path-a))))
         (b-name (ngit-quote-path (concat (if reverse "a/" "b/") (ngit-diff--display path-b))))
         (lbl-a (if old-bin a-name "/dev/null"))
         (lbl-b (if (or new-bin new-data) b-name "/dev/null"))
         (old (or old-data (ngit--diff-blob repo old-mode old-bin)))
         (new (cond ((and new-bin (= new-mode ngit-mode-gitlink))
                     (concat "Subproject commit " (ngit-hex new-bin) (if dirty "-dirty" "") "\n"))
                    (new-data new-data)
                    (t (ngit--diff-blob repo new-mode new-bin))))
         (binary (and (or (and old-bin (/= old-mode ngit-mode-gitlink))
                          (and new-bin (/= new-mode ngit-mode-gitlink)))
                      (or (ngit--binary-p repo path-a old) (ngit--binary-p repo path-b new))))
         (hunks (and (not binary) (if rewrite-score
                                      (ngit--rewrite-hunks old new)
                                    (ngit-xdiff-unified old new ctx))))
         (whitespace-empty
          (and ngit-xdiff--whitespace-options
               old-bin (or new-bin new-data) (= old-mode new-mode)
               (not rename) (not rewrite-score) (not binary) (string= hunks "")))
         (full-index (or ngit-diff--full-index
                         (and binary ngit-diff--binary-patch-function)))
         (header (list (concat "diff --git " a-name " " b-name "\n"))))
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
        (unless (and (equal old-bin new-bin) (not dirty))
          (if ngit-diff--binary-patch-function
              (funcall ngit-diff--binary-patch-function old new)
            (ngit--emit "Binary files " lbl-a " and " lbl-b " differ\n"))))
       (t
        (unless (string= hunks "")
            ;; diff.c appends a tab to a name containing a space.
            (ngit--emit "--- " lbl-a (if (and old-bin (string-search " " path-a)) "\t" "")
                        "\n+++ " lbl-b
                        (if (and (or new-bin new-data) (string-search " " path-b)) "\t" "")
                        "\n"
                        (if ngit-diff--mark-blank-eof (ngit-diff--blank-eof-mark old new) "")
                        hunks)))))))

;;;; Patches in parallel

(defconst ngit-diff--parallel-min 8
  "Fewest files a patch run splits among workers (see
`ngit-diff--parallel-texts'); fewer cost more to fork than they save.")

(defconst ngit-diff--parallel-max 4
  "Most processes, the caller included, that compute one patch run.")

(defvar ngit-diff--parallel-off nil
  "Non-nil inside a worker: its own runs stay serial.")

(defvar ngit-diff--parallel-least nil
  "When set, the fewest items a run splits, in place of
`ngit-diff--parallel-min' (for items heavier than one file).")

(defun ngit-diff--parallel-mode ()
  "NGIT_DIFF_PARALLEL: \"0\" never splits, \"force\" splits any run of two
or more files into three workers whatever the CPUs (for tests), anything
else splits large runs over the CPUs this process may use.  Inside a
worker (`ngit-diff--parallel-off') nothing splits."
  (if ngit-diff--parallel-off 'off
    (let ((v (getenv "NGIT_DIFF_PARALLEL")))
      (cond ((equal v "0") 'off) ((equal v "force") 'force) (t 'auto)))))

(defun ngit-diff--cpus ()
  "The number of CPUs in this process's affinity mask (sched_getaffinity)."
  (let* ((owner (nl-ffi-memory-allocate 128))
         (mask (nl-ffi-memory-address owner))
         (n (syscall-direct 204 0 128 mask 0 0 0))
         (count 0) (i 0))
    (while (< i (max n 0))
      (let ((b (ptr-read-u8 mask i)))
        (while (> b 0) (setq count (+ count (% b 2)) b (/ b 2))))
      (setq i (1+ i)))
    (nl-ffi-memory-release owner)
    (max count 1)))

(defvar ngit-diff--cpu-count nil "Cached `ngit-diff--cpus'.")

(defun ngit-diff--parallel-shares (n)
  "How many processes should compute N patches, or nil to stay serial.
The cheap tests come first: a run pinned to one CPU pays one syscall."
  (let ((mode (ngit-diff--parallel-mode)))
    (and (not (eq mode 'off))
         (eq system-type 'gnu/linux)
         (>= n (if (eq mode 'force) 2 (or ngit-diff--parallel-least ngit-diff--parallel-min)))
         (or (eq mode 'force)
             (>= (or ngit-diff--cpu-count (setq ngit-diff--cpu-count (ngit-diff--cpus))) 2))
         (file-directory-p "/proc/self/fd")
         ;; fork is safe only while this process has one thread.
         (= (length (directory-files (concat "/proc/" (number-to-string (emacs-pid)) "/task")
                                     nil "\\`[0-9]"))
            1)
         (let ((shares (if (eq mode 'force) 3
                         (require 'ngit-transport-memory)
                         (min ngit-diff--parallel-max ngit-diff--cpu-count (/ n 2)
                              (1+ (ngit-transport-memory-workers ngit-diff--parallel-max))))))
           (and (>= shares 2) (min shares n))))))

(defun ngit-diff--item-text (fn item)
  "The output FN emits for ITEM, as one string."
  (let ((ngit--out nil))
    (funcall fn item)
    (apply #'concat (nreverse ngit--out))))

(defun ngit-diff--take (queue buf)
  "The next item index from pipe QUEUE (read through the 4-byte native
BUF), or nil once it is empty.  All indexes are written before any
reader starts, so each 4-byte read returns one whole index."
  (let ((n -4))
    (while (= n -4) (setq n (syscall-direct 0 queue buf 4 0 0 0)))
    (and (= n 4) (ptr-read-u32 buf 0))))

(defun ngit-diff--work (fn items queue)
  "Compute the texts of FN for the ITEMS (a vector) taken from QUEUE.
Return a list of (INDEX . TEXT)."
  (let* ((owner (nl-ffi-memory-allocate 4)) (buf (nl-ffi-memory-address owner))
         (done nil) k)
    (while (setq k (ngit-diff--take queue buf))
      (push (cons k (ngit-diff--item-text fn (aref items k))) done))
    (nl-ffi-memory-release owner)
    done))

(defun ngit-diff--parallel-child (fn items queue fd)
  "A worker: write the texts of the ITEMS it takes from QUEUE to memfd FD
as INDEX, a space, the length in bytes, a newline and the bytes; exit."
  (let ((code 1))
    (unwind-protect
        (condition-case nil
            (let ((out nil))
              ;; PR_SET_PDEATHSIG SIGKILL: die with an interrupted parent.
              (syscall-direct 157 1 9 0 0 0 0)
              (dolist (r (ngit-diff--work fn items queue))
                (when (multibyte-string-p (cdr r)) (error "multibyte patch text"))
                ;; OUT ends up in reverse order, each header before its text.
                (push (cdr r) out)
                (push (concat (number-to-string (car r)) " "
                              (number-to-string (length (cdr r))) "\n")
                      out))
              (let ((coding-system-for-write 'no-conversion))
                (write-region (apply #'concat out) nil
                              (concat "/proc/self/fd/" (number-to-string fd)) nil 'silent))
              (setq code 0))
          (error nil))
      (syscall-direct 60 code 0 0 0 0 0))))

(defun ngit-diff--parallel-read (fd texts)
  "Store the texts a worker wrote to memfd FD into the vector TEXTS."
  (let ((data (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally
                 (concat "/proc/self/fd/" (number-to-string fd)))
                (buffer-string)))
        (pos 0))
    (while (< pos (length data))
      (let* ((sp (string-search " " data pos))
             (nl (string-search "\n" data sp))
             (k (string-to-number (substring data pos sp)))
             (len (string-to-number (substring data (1+ sp) nl))))
        (aset texts k (substring data (1+ nl) (+ nl 1 len)))
        (setq pos (+ nl 1 len))))))

(defun ngit-diff--parallel-texts (fn items &optional prewarm own)
  "Return the outputs of FN (which emits with `ngit--emit') for ITEMS, as a
vector in ITEMS order, computed by forked workers; nil to run serially.
PREWARM, when given, runs before the fork: what it caches the workers
share, and its diagnostics come out once.  OWN lists indexes of ITEMS
the caller computes itself, first, keeping what it caches: work whose
inputs are in its caches, or will be wanted again (except under
NGIT_DIFF_PARALLEL=force, which shares everything).
Every process, the caller included, takes the next item from a pipe
holding all item indexes, so one large file does not hold back a fixed
share.  Workers fork without exec and return their texts through a memfd
each, so nothing is left behind when a pager quits early.  Any worker
failure returns nil, and the caller redoes everything serially, so errors
and exit codes are those of a serial run.  FN must only emit output:
whatever else a worker changes is lost."
  (when (eq (ngit-diff--parallel-mode) 'force) (setq own nil))
  (let ((shares (ngit-diff--parallel-shares (- (length items) (length own)))))
    (when shares
      (when prewarm (funcall prewarm))
      (let* ((items (vconcat items)) (n (length items))
             (mine (make-vector n nil))
             (fds nil) (pids nil) (texts (make-vector n nil)) (ok nil)
             (status-owner (nl-ffi-memory-allocate 8))
             (sa (nl-ffi-memory-address status-owner))
             (queue nil))
        (unwind-protect
            (catch 'ngit-diff--serial
              ;; A non-blocking pipe (pipe2 O_NONBLOCK) holding every index;
              ;; keep only its read end.  Once the write end is closed an
              ;; empty pipe reads as end of file.  A pipe too small for all
              ;; indexes (pipe-user-pages-soft) falls back to serial.
              (when (< (syscall-direct 293 sa #o4000 0 0 0 0) 0)
                (throw 'ngit-diff--serial nil))
              (setq queue (ptr-read-u32 sa 0))
              (let* ((w (ptr-read-u32 sa 4))
                     (owner (nl-ffi-memory-allocate (* 4 n)))
                     (a (nl-ffi-memory-address owner)) (i 0) (done 0) (full nil))
                (dolist (k own) (aset mine k t))
                (let ((m 0))
                  (while (< i n)
                    (unless (aref mine i) (ptr-write-u32 a (* 4 m) i) (setq m (1+ m)))
                    (setq i (1+ i)))
                  (setq n m))
                (while (and (not full) (< done (* 4 n)))
                  (let ((r (syscall-direct 1 w (+ a done) (- (* 4 n) done) 0 0 0)))
                    (cond ((> r 0) (setq done (+ done r)))
                          ((/= r -4) (setq full t)))))
                (syscall-direct ngit-native--sys-close w 0 0 0 0 0)
                (nl-ffi-memory-release owner)
                (setq n (length items))
                (when full (throw 'ngit-diff--serial nil)))
              (let ((share 1))
                (while (< share shares)
                  (let* ((name (ngit-native--buffer-address 3 16))
                         (fd (progn (ptr-write-bytes name "ngit-diff\0")
                                    (syscall-direct ngit-native--sys-memfd-create name 1 0 0 0 0))))
                    (when (< fd 0) (throw 'ngit-diff--serial nil))
                    (push fd fds)
                    (let ((pid (syscall-direct 57 0 0 0 0 0 0)))
                      (cond ((= pid 0) (ngit-diff--parallel-child fn items queue fd))
                            ((< pid 0) (throw 'ngit-diff--serial nil))
                            (t (push pid pids)))))
                  (setq share (1+ share))))
              (dolist (k own)
                (aset texts k (ngit-diff--item-text fn (aref items k))))
              (dolist (r (ngit-diff--work fn items queue))
                (aset texts (car r) (cdr r)))
              (setq ok t)
              (while pids
                (let ((w -4))
                  (while (= w -4) (setq w (syscall-direct 61 (car pids) sa 0 0 0 0)))
                  (unless (and (= w (car pids)) (= (ptr-read-u32 sa 0) 0)) (setq ok nil)))
                (setq pids (cdr pids)))
              (when ok
                (condition-case nil
                    (dolist (fd fds) (ngit-diff--parallel-read fd texts))
                  (error (setq ok nil)))
                (let ((i 0))
                  (while (< i n)
                    (unless (aref texts i) (setq ok nil))
                    (setq i (1+ i))))))
          ;; Interrupted: no worker may outlive the call.
          (dolist (pid pids)
            (syscall-direct 62 pid 9 0 0 0 0)
            (let ((w -4))
              (while (= w -4) (setq w (syscall-direct 61 pid sa 0 0 0 0)))))
          (when queue (syscall-direct ngit-native--sys-close queue 0 0 0 0 0))
          (dolist (fd fds) (syscall-direct ngit-native--sys-close fd 0 0 0 0 0))
          (nl-ffi-memory-release status-owner))
        (let ((log (getenv "NGIT_DIFF_PARALLEL_LOG")))
          ;; Lets tests see whether the workers ran and succeeded: a
          ;; fallback still prints the right output, only slower.
          (when log
            (let ((coding-system-for-write 'no-conversion))
              (write-region (format "%s %d %d\n" (if ok "ok" "fallback") shares n)
                            nil log t 'silent))))
        (and ok texts)))))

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
         (new-bin (aref c 5)))
    (if (and (aref c 3) (or new-bin (aref c 7))
             (/= (logand old-mode #o170000) (logand new-mode #o170000)))
        (progn
          (ngit--emit-patch-part repo old-path path old-mode (aref c 3) old-data 0 nil nil nil nil ctx reverse)
          (ngit--emit-patch-part repo old-path path 0 nil nil new-mode new-bin (aref c 7) nil nil ctx reverse))
      (ngit--emit-patch-part repo old-path path old-mode (aref c 3) old-data new-mode new-bin
                             (aref c 7) new-dirty
                             (and (memq (aref c 1) '(?R ?C))
                                  (let ((score (if (> (length c) 9)
                                                   (/ (* (aref c 9) 100) 60000) 100)))
                                    (if (= (aref c 1) ?C)
                                        (cons 'copy score)
                                      score)))
                             ctx reverse (and (= (aref c 1) ?M)
                                              (> (length c) 9) (aref c 9))))))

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

(defun ngit--compose-tree-wt (repo tree-changes wt-changes)
  "Combine tree->index and index->work tree changes into tree->work tree."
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
          (unless (and (equal (aref c 3) (aref w 5)) (= (aref c 2) (aref w 4)) (null (aref w 6)))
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

(defun ngit-diff--paths (repo arg rest dashdash failure)
  "ARG names no revision: return it and REST as paths, as setup_revisions.
With \"--\" among the arguments (DASHDASH) or a leading \"^\" it is a bad
revision.  Otherwise ARG and every later argument must name a path
\(`ngit-verify-filename'; FAILURE diagnoses a misspelt ARG)."
  (when (or dashdash (string-prefix-p "^" arg))
    (ngit--die "fatal: bad revision '%s'" arg))
  (ngit-verify-filename repo arg t failure)
  (dolist (r rest) (ngit-verify-filename repo r nil nil))
  (cons arg rest))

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
        (cond ((string= a "--") (setq rest (cdr rest) done t))
              ((not (string-prefix-p "-" a)) (setq done t))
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
      (cond ((string= (car args) "--") (throw 'found nil))
            ((member (car args) '("--cached" "--staged"))
             (throw 'found t)))
      (setq args (cdr args)))
    nil))

(defvar ngit-diff--original-arguments nil)

(defun ngit-diff--short-options (args &optional no-index)
  "Expand a supported diff cluster in ARGS; NO-INDEX selects its diagnostics."
  (let ((arg (car args)))
    (when (and (stringp arg) (> (length arg) 2)
               (string-prefix-p "-" arg) (not (string-prefix-p "--" arg))
               (not (string-prefix-p "-z=" arg))
               (not (string-match-p "\\`-U[0-9]+\\'" arg)))
      (cond
       ((and (string-match "\\`-\\(?:[zpsuRwb]*\\)U\\(.+\\)\\'" arg)
             (not (string-match-p "\\`[+-]?[0-9]+\\'" (match-string 1 arg))))
        (ngit--die-with 129 "error: --unified expects a numerical value"))
       ((string-match "\\`-\\([zpsuRwb]+\\)U\\([0-9]+\\)\\'" arg)
        (setq args
              (append (mapcar (lambda (ch) (concat "-" (char-to-string ch)))
                              (string-to-list (match-string 1 arg)))
                      (cons (concat "-U" (match-string 2 arg)) (cdr args)))))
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
        (let ((i 1) (supported "zpsuRwb") (known-unsupported "alBCDGIOSWXU"))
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
    (ngit--short-options args nil "zpsuRwb" "" nil)))

(defun ngit-cmd-diff (repo args)
  "git diff; --color[=WHEN] and color.diff / color.ui colour the output
as log does.  Output is never a terminal here, so only \"always\"
colors.  REPO is nil outside a repository: then, and for --no-index or
a path outside the work tree, two paths are compared
\(`ngit-cmd-diff-no-index')."
  (let ((kind (ngit-diff-no-index-kind repo args)))
    (when (or (equal args '("-h"))
              (equal args '("--no-index" "-h"))
              (and repo (member args '(("--cached" "-h")
                                       ("--staged" "-h")))))
      (ngit--option-help
       (if (or (equal args '("--no-index" "-h"))
               (and (equal args '("-h")) kind))
           "diff --no-index" "diff")))
    (if kind (progn (require 'ngit-diff-no-index)
                    (ngit-cmd-diff-no-index repo args kind))
      (ngit-cmd-diff--repo repo args))))

(defun ngit-cmd-diff--repo (repo args)
  "git diff within REPO (see `ngit-cmd-diff')."
  (let ((color (ngit--diff-color repo args)) (rest nil) (end nil))
    (dolist (a args)
      (cond (end (push a rest))
            ((string= a "--") (setq end t) (push a rest))
            ((ngit--color-option-p a))
            (t (push a rest))))
    (if (not color)
        (ngit--cmd-diff-1 repo (nreverse rest))
      (require 'ngit-log)
      (let* ((ngit--pp-color t) (ngit-diff--mark-blank-eof t)
             (ngit-diff--color-opaque-used nil) (status nil)
             (text (let ((ngit--out nil))
                     (setq status (ngit--cmd-diff-1 repo (nreverse rest)))
                     (if ngit-diff--color-opaque-used
                         (ngit-diff--color-output (nreverse ngit--out))
                       (ngit--color-log-diff (apply #'concat (nreverse ngit--out)))))))
        (ngit--emit text)
        status))))

(defun ngit--cmd-diff-1 (repo args)
  (let* ((ngit-diff--original-arguments args) (cached nil) (ctx 3) (out nil)
         (changes-emitted nil) (formats nil)
         (rename-setting (ngit-config-get repo "diff.renames")) (renames nil)
        (dashdash (member "--" args)) (revs nil) (symmetric nil) (ranges 0) (others 0) (paths nil) (expanded-unmerged nil) (minimum nil)
        (copies nil) (copies-harder nil)
        (break-rewrites nil) (break-scores '(30000 . 36000))
        (exit-code nil) (quiet nil) (combined-output nil) (reverse-diff nil)
        (raw-zero-paths nil) (ngit-diff--zero nil) (invalid-zero-option nil)
        (ngit-diff--abbrev-length nil)
        (ngit-diff--full-index nil)
        (ngit-diff--raw-no-abbrev nil)
        ;; Eager, as git_default_core_config() rejects a bad value up front.
        (ngit--quote-high-bytes (ngit-config-bool repo "core.quotepath" t))
        (ngit-diff--binary-patch-function nil)
        (ngit-xdiff--whitespace-options nil)
        (relative (ngit-config-bool repo "diff.relative" nil))
        (ngit-diff--relative-prefix
         (let ((prefix (if (ngit-repo-toplevel repo) (ngit-paths-prefix repo) "")))
           (if (string= prefix "") "" (concat prefix "/"))))
        (ngit-rename-limit-warning nil)
        (ngit--spec-data-table nil))
    (setq renames (or (and (stringp rename-setting)
                           (member (downcase rename-setting) '("copy" "copies")))
                      (if (null rename-setting) t
                        (ngit--config-boolean-value rename-setting "diff.renames"))))
    (when (and (stringp rename-setting)
               (member (downcase rename-setting) '("copy" "copies")))
      (setq copies 1))
    (while args
      (setq args (ngit-diff--short-options args))
      (let ((a (pop args)))
        (cond ((member a '("--cached" "--staged")) (setq cached t))
              ;; diff.c:diff_opt_parse treats -z as a boolean, not --null.
              ((string= a "-z") (setq ngit-diff--zero t))
              ((string= a "-R") (setq reverse-diff t))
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
              ((string-match "\\`\\(?:-U\\|--unified=\\)\\([0-9]+\\)\\'" a)
               (setq ctx (string-to-number (match-string 1 a))
                     formats (cons 'patch (delq 'none formats))))
              ((string= a "--relative") (setq relative t))
              ((string-prefix-p "--relative=" a)
               (setq relative t ngit-diff--relative-prefix (substring a 11)))
              ((string= a "--no-relative") (setq relative nil))
              ((member a '("-p" "--patch" "-u"))
               (setq formats (cons 'patch (delq 'none formats))))
              ((member a '("-s" "--no-patch")) (setq formats '(none)))
              ((string= a "--patch-with-stat")
               (setq formats (append '(patch stat) (delq 'none formats))))
              ((member a '("--stat" "--shortstat" "--numstat" "--summary"))
               (setq formats (cons (intern (substring a 2)) (delq 'none formats))))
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
              ((string= a "--") (setq paths args args nil))
              ((string-prefix-p ":(" a)
               (setq paths (ngit-diff--paths repo a args dashdash nil) args nil))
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
                  ((ngit-diff--cached-argument-p ngit-diff--original-arguments)
                   (ngit--option-error "diff" a nil))
                  (t (ngit--option-error "diff" a "error: invalid option: %s" a)))))
              ((let ((range (ngit-diff--range repo a)))
                 (cond ((null range) nil)
                       ((eq range 'unknown)
                        (setq paths (ngit-diff--paths repo a args dashdash nil) args nil)
                        t)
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
                      (hex (condition-case err (ngit-rev-parse repo name)
                             (ngit-fatal (signal (car err) (cdr err)))
                             (error (unless negated
                                      (setq failure (ngit-rev-misspelt-error repo a err)))
                                    nil))))
                 (cond (hex
                        (unless dashdash (ngit-verify-non-filename repo name))
                        (push (cons hex negated) revs)
                        (setq others (1+ others)))
                       (t (setq paths (ngit-diff--paths repo a args dashdash failure)
                                args nil))))))))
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
    (when (cddr revs) (ngit--die "unsupported combined diff of %d revisions" (length revs)))
    ;; The work tree side needs one (setup_work_tree).
    (unless (or cached (cdr revs) (ngit-repo-toplevel repo))
      (ngit--die "fatal: this operation must be run in a work tree"))
    (setq revs (if (cdr (cadr revs))
                   (list (car (cadr revs)) (car (car revs)))
                 (mapcar #'car revs)))
    (setq formats (delete-dups (or formats '(patch))))
    ;; diff_setup_done: name formats override every ordinary output bit,
    ;; independently of argument order.  -s resets the accumulated formats.
    (when (> (+ (if (memq 'name-only formats) 1 0)
                (if (memq 'name-status formats) 1 0)
                (if (memq 'none formats) 1 0)) 1)
      (ngit--die "fatal: options '--name-only', '--name-status', '--check', and '-s' cannot be used together"))
    (setq out (cond ((memq 'name-status formats) 'name-status)
                    ((memq 'name-only formats) 'name-only)
                    ((memq 'patch formats) 'patch)
                    ((memq 'raw formats) 'raw)))
    (when (memq out '(name-only name-status)) (setq formats (list out)))
    (unless relative (setq ngit-diff--relative-prefix ""))
    ;; Git loads the index only when one side is the index or work tree.
    (let* ((ngit--attr-skip-index (= (length revs) 2))
           (items (ngit-pathspec-items repo paths))
           (changes
            (ngit-paths-filter-changes
             items
             (cond
            ((= (length revs) 2)
             (ngit-diff-trees repo (ngit--tree-of repo (car revs)) (ngit--tree-of repo (cadr revs))))
            (cached
             (let ((head (ngit-resolve-ref repo "HEAD")))
               (ngit-diff-tree-index repo (cond (revs (ngit--tree-of repo (car revs)))
                                                (head (ngit--tree-of repo "HEAD"))))))
            (revs
             (let* ((index-changes (ngit-diff-tree-index repo (ngit--tree-of repo (car revs))))
                    (wt-changes (ngit-wt-changes repo t)))
               (when (memq 'raw formats)
                 (setq raw-zero-paths (make-hash-table :test 'equal))
                 (dolist (c wt-changes) (puthash (aref c 0) t raw-zero-paths)))
               (ngit--compose-tree-wt repo index-changes wt-changes)))
              (t
               (let ((wt-changes (ngit-wt-changes repo t)))
                 (when (memq 'raw formats)
                   (setq raw-zero-paths t))
                 wt-changes)))))
           (copy-source-list
            (and copies-harder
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
      (let ((separator nil))
        ;; diff_flush_raw precedes numstat/stat/summary and patch output.
        (when (and (not quiet) (memq 'raw formats))
          (ngit-diff--color-opaque-mark ngit-diff--color-opaque-start)
          (ngit-diff--emit-raw repo changes
                               (and (not reverse-diff) (not cached) raw-zero-paths)
                               (and (or renames copies break-rewrites)
                                    (or (seq-some (lambda (c)
                                                    (or (memq (aref c 1) '(?R ?C))
                                                        (and (= (aref c 1) ?M) (ngit--rewrite-percent c))
                                                        (and (= (aref c 1) ?U) (aref c 8)))) changes)
                                        (and (seq-some (lambda (c) (= (aref c 1) ?A)) changes)
                                             (seq-some (lambda (c) (= (aref c 1) ?D)) changes))))
                               (and reverse-diff (not cached) raw-zero-paths)
                               reverse-diff)
          (ngit-diff--color-opaque-mark ngit-diff--color-opaque-end)
          (setq separator (and changes t)))
        (when (and (not quiet)
                   (seq-some (lambda (format) (memq format '(stat shortstat numstat))) formats))
          (require 'ngit-diff-stat)
          (ngit-diff--emit-stats repo changes formats ctx)
          (setq separator (and changes t)))
        (when (and (not quiet) (memq 'summary formats))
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
        (when (and (not quiet) separator (eq out 'patch))
          (ngit-diff--color-opaque-mark ngit-diff--color-opaque-start)
          (ngit--emit (if ngit-diff--zero "\0" "\n"))
          (ngit-diff--color-opaque-mark ngit-diff--color-opaque-end)))
      (when (and (not quiet) out (not (memq 'none formats)))
       ;; Between two trees every change is an ordinary pair: compute the
       ;; patches in workers when there are enough of them.
       (let ((texts (and (eq out 'patch) (= (length revs) 2) (cdr changes)
                         (not (seq-some #'ngit--unmerged-stages changes))
                         (progn
                           (require 'ngit-log)
                           (ngit-diff--parallel-texts
                            (lambda (c) (ngit--emit-patch repo c ctx reverse-diff)) changes
                            (lambda () (ngit--prewarm-diff-attrs repo changes)))))))
         (when texts
           (mapc #'ngit--emit texts)
           (setq changes-emitted t)))
       (when (memq out '(name-only name-status))
         (ngit-diff--color-opaque-mark ngit-diff--color-opaque-start))
       (dolist (c (unless (or changes-emitted (eq out 'raw)) changes))
        (if (null (ngit--unmerged-stages c))
            (pcase out
              ('name-only
               (if ngit-diff--zero
                   (ngit-diff--emit-name-record nil (ngit-diff--display (aref c 0)))
                 (ngit--emit (ngit-quote-path (ngit-diff--display (aref c 0))) "\n")))
              ('name-status
               (if ngit-diff--zero
                   (ngit-diff--emit-name-record
                    (ngit--diff-status-label c)
                    (ngit-diff--display (aref c 0))
                    (and (aref c 8) (ngit-diff--display (aref c 8))))
                 (ngit--emit (ngit--diff-status-label c)
                             "\t"
                             (if (aref c 8)
                                 (concat (ngit-quote-path (ngit-diff--display (aref c 8))) "\t") "")
                             (ngit-quote-path (ngit-diff--display (aref c 0))) "\n")))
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
                 (ngit--emit "* Unmerged path " (ngit-diff--display (or (aref c 8) (aref c 0))) "\n"))
                ((and stage2 stage3) (ngit--emit-combined repo c stage2 stage3 ctx))
                (t
                 (ngit--emit "* Unmerged path " (ngit-diff--display (or (aref c 8) (aref c 0))) "\n")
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
    (if (and exit-code
             (if ngit-xdiff--whitespace-options
                 (ngit-diff--exit-visible-changes-p
                  repo changes (if quiet '(none) formats) (if quiet nil out) ctx)
               (or changes combined-output)))
        1 0))))

(provide 'ngit-diff)

;;; ngit-diff.el ends here
