;;; ngit-add.el --- git add -*- lexical-binding: t; -*-

;;; Commentary:

;; git add with literal pathspecs (files, directories, ".").  As in git
;; 2.x, a pathspec stages new, modified and deleted paths below it; -u
;; limits that to tracked paths and -A/-u without pathspecs cover the
;; whole tree.  Tracked entries whose stat data no longer match (or that
;; are racily clean) are rehashed and replaced, which invalidates their
;; cache-tree path even when the content is unchanged, as in git.
;;
;; The walk over tracked entries is shared with commit -a through
;; `ngit-add-tracked'.

;;; Code:

(autoload 'ngit-sparse-blocked-p "ngit-sparse")
(autoload 'ngit-sparse-advise "ngit-sparse")
(declare-function ngit-index-extra "ngit-index" (index))
(declare-function ngit-sparse-expanded-p "ngit-sparse" (repo index dirs))
(declare-function ngit-command-path-class "ngit-command-paths")
(declare-function ngit-command-path-items "ngit-command-paths")
(require 'ngit-write)

(defun ngit--pathspec-item (repo arg)
  "Return ARG as a unibyte path relative to the top (\"\" for the top)."
  (let* ((top (file-name-as-directory
               ;; Without a work tree paths start at the tree's root.
               (or (ngit-repo-toplevel repo) (expand-file-name default-directory))))
         (base (if (ngit-repo-invocation-inside-worktree-p repo)
                   default-directory top))
         (abs (directory-file-name (expand-file-name arg base)))
         ;; NeLisp has no `file-relative-name'.
         (rel (cond ((string= (file-name-as-directory abs) top) "")
                    ((string-prefix-p top abs) (substring abs (length top)))
                    (t "../"))))
    (when (string-prefix-p "../" rel)
      (ngit--die "fatal: %s: '%s' is outside repository at '%s'"
                 arg arg
                 (if (ngit-repo-toplevel repo) (directory-file-name top) (concat top "."))))
    (encode-coding-string rel 'utf-8)))

(defun ngit--item-covers-p (item path)
  (or (string= item "") (string= item path)
      (and (> (length path) (length item))
           (= (aref path (length item)) ?/)
           (string-prefix-p item path))))

(defun ngit--matching-items (items path)
  (let ((found nil))
    (dolist (item items)
      (when (ngit--item-covers-p item path) (push item found)))
    found))

(defun ngit--covered-entries (entries items)
  "Return a vector marking the ENTRIES (sorted) that some item covers.
Each item covers at most two runs, its own name and the names under
\"ITEM/\", found by binary search: testing every entry against every
item costs ~3 us an entry in NeLisp."
  (let ((wanted (make-vector (length entries) nil)) (n (length entries)))
    (dolist (item items)
      (let ((i (ngit-index-find entries item)))
        (while (and (< i n) (string= (aref (aref entries i) 0) item))
          (aset wanted i t) (setq i (1+ i))))
      (let* ((dir (concat item "/")) (i (ngit-index-find entries dir)))
        (while (and (< i n) (string-prefix-p dir (aref (aref entries i) 0)))
          (aset wanted i t) (setq i (1+ i)))))
    wanted))

(defun ngit--gitlink-head (repo path)
  "Return the HEAD commit of the repository checked out at PATH, or nil."
  (let ((dir (concat (file-name-as-directory (ngit-repo-toplevel repo))
                     (decode-coding-string path 'utf-8))))
    (and (file-exists-p (concat dir "/.git"))
         (let* ((ours ngit-hash-name)
                (found (ngit-with-other-repo
                         (cons (ngit-resolve-ref (ngit-discover dir) "HEAD")
                               ngit-hash-name))))
           (when (and (car found) (not (equal (cdr found) ours)))
             (ngit--die "error: cannot add a submodule of a different hash algorithm"))
           (and (car found) (ngit-unhex (car found)))))))

(defun ngit--new-entry (repo path st filemode old-mode dry-run &optional flags)
  "Hash work tree PATH (lstat ST) and return a new entry for it."
  (let ((mode (ngit-wt-mode st)))
    (when (and (not filemode) old-mode (= (logand mode #o170000) #o100000)
               (= (logand old-mode #o170000) #o100000))
      (setq mode old-mode))
    (let* ((block (ngit-wt-stat-block mode))
           (bin (ngit-write-object repo "blob" (ngit-wt-content repo path st (or flags (unless dry-run 'write)))
                                   dry-run)))
      (ngit-make-entry path bin mode block))))

(defun ngit--intent-entry (repo path mode dry-run)
  "Return an intent-to-add entry, creating the empty blob as git does."
  (ngit-make-entry path (ngit-write-object repo "blob" "" dry-run) mode
                   (concat (make-string 24 0) (ngit--be32-bytes mode) (make-string 12 0))
                   '(ita)))

(defun ngit--chmod-mode (mode chmod)
  "Apply add's CHMOD setting to regular-file MODE, leaving other types alone.
Git 2.47.3's `chmod_pathspec' in builtin/add.c flips only the executable
bit of regular index entries."
  (if (and chmod (= (logand mode #o170000) #o100000))
      (if (= chmod ?+) (logior mode #o111) (logand mode (lognot #o111)))
    mode))

(defvar ngit-add--keep-removed nil
  "Non-nil under --no-all: leave the entries of removed files.")

(defvar ngit-add--allow-sparse nil
  "Non-nil under --sparse: update entries outside the sparse checkout too.")

(defvar ngit-add--outside nil
  "Items that matched only paths outside the sparse checkout, so far.")

(defun ngit-add--outside-arguments (repo paths entries m)
  "Return the PATHS that match ENTRIES only outside the checkout of M."
  (let ((out nil))
    (dolist (arg paths (nreverse out))
      (let ((items (ngit-command-path-items repo (list arg) t))
            (inside nil) (outside nil) (i 0))
        (while (and (not inside) (< i (length entries)))
          (let ((e (aref entries i)))
            (when (and e (ngit-command-path-class items (aref e 0) nil))
              (if (if m (ngit-sparse-blocked-p m e) (memq 'skip-worktree (aref e 5)))
                  (setq outside t)
                (setq inside t))))
          (setq i (1+ i)))
        (when (and outside (not inside)) (push arg out))))))

(defvar ngit-add--directories nil
  "Tracked files which `ngit-add-tracked' found replaced by directories.")

(defun ngit-add-tracked (repo index entries items root checked log dry-run &optional intent errors)
  "Stage changes to the tracked ENTRIES (a vector, updated in place)
covered by ITEMS: removed paths become nil, changed ones new entries.
Invalidate ROOT along changed paths and put clean entries in CHECKED.
Call LOG with \"add\" or \"remove\" and the path for each visible change.
Return the list of items that matched an entry."
  (let* ((filemode (ngit-config-bool repo "core.filemode" t))
         (all (member "" items))
         (matched nil) (k 0) (n (length entries))
         (sparse (and (not ngit-add--allow-sparse) (ngit-sparse-if-enabled repo)))
         (wanted (and (not all) (ngit--covered-entries entries items))))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (while (< k n)
      (let* ((e (aref entries k))
             (name (aref e 0))
             (covering (or all (and (aref wanted k) (ngit--matching-items items name)))))
        (when (and covering (not all)
                   (if sparse (ngit-sparse-blocked-p sparse e)
                     (and (not ngit-add--allow-sparse) (memq 'skip-worktree (aref e 5)))))
          (dolist (item covering)
            (unless (member item ngit-add--outside) (push item ngit-add--outside))))
        ;; An entry outside the checkout still counts as matched.
        (when (and covering (not all) ngit-add--allow-sparse
                   (memq 'skip-worktree (aref e 5)))
          (dolist (item covering)
            (unless (member item matched) (push item matched))))
        (when (and covering
                   (not (if sparse (ngit-sparse-blocked-p sparse e)
                          (memq 'skip-worktree (aref e 5)))))
          (when (and (> (aref e 3) 0)
                     (not (and ngit-add--keep-removed (null (ngit-entry-lstat index e)))))
            (let* ((group (ngit-index-group entries k)) (j (1+ k))
                   (ours (aref (cdr group) 2)))
              ;; Git prefers stage 2's mode, then 1, then 3.
              (when ours (setq e ours))
              (while (< j (car group))
                (aset entries j nil)
                (setq j (1+ j)))))
          (unless all
            (dolist (item covering)
              (unless (member item matched) (push item matched))))
          (let* ((mode (aref e 2))
                 (st (ngit-entry-lstat index e))
                 (fmt (and st (logand (aref st 0) ngit-s-ifmt))))
            (cond
             ;; Fast path for the common clean entry: no flags, stage 0,
             ;; same mode, matching stat data.
             ((and st (null (aref e 5)) (= (aref e 3) 0) filemode
                   (= mode (ngit-wt-mode st)) (ngit--stat-clean-p index e st))
              (puthash (aref e 4) t checked))
             ;; Assume-unchanged: whatever the work tree holds, keep it.
             ((and (= (aref e 3) 0) (ngit-index-assume-p index e)))
             ((or (null st)
                  (and (= fmt ngit-s-ifdir) (/= mode ngit-mode-gitlink)))
              (when st (push name ngit-add--directories))
              (when (and ngit-add--keep-removed (> (aref e 3) 0) (null st))
                ;; Git reads the file of an unmerged entry even here.
                (ngit--die "fatal: unable to stat '%s': %s" name
                           (pcase (ngit-wt-lstat-result name)
                             (-20 "Not a directory")
                             (-40 "Too many levels of symbolic links")
                             (_ "No such file or directory"))))
              (unless ngit-add--keep-removed
                (aset entries k nil)
                (when root (ngit-ct-invalidate root name))
                (funcall log "remove" name)))
             ((and (> (aref e 3) 0) (= mode ngit-mode-gitlink)
                   (= fmt ngit-s-ifdir) (null (ngit--gitlink-head repo name)))
              (ngit--die "error: '%s' does not have a commit checked out\nfatal: updating files failed"
                         name))
             ((and intent (> (aref e 3) 0))
              (let ((wmode (if (= fmt ngit-s-ifdir) ngit-mode-gitlink (ngit-wt-mode st))))
                (when (and (not filemode) (= (logand wmode #o170000) #o100000)
                           (= (logand mode #o170000) #o100000))
                  (setq wmode mode))
                (aset entries k (ngit--intent-entry repo name wmode dry-run)))
              (when root (ngit-ct-invalidate root name))
              (funcall log "add" name))
             ((and (= mode ngit-mode-gitlink) (= fmt ngit-s-ifdir))
              (let ((head (ngit--gitlink-head repo name)))
                (if (and (= (aref e 3) 0) (or (null head) (equal head (aref e 1))))
                    (puthash (aref e 4) t checked)
                  (aset entries k (ngit-make-entry name (or head (aref e 1)) mode
                                                 (ngit-wt-stat-block mode)))
                  (when root (ngit-ct-invalidate root name))
                  (funcall log "add" name))))
             ((and (not (memq 'ita (aref e 5))) (= (aref e 3) 0)
                   (let ((wmode (ngit-wt-mode st)))
                     (when (and (not filemode) (= (logand wmode #o170000) #o100000)
                                (= (logand mode #o170000) #o100000))
                       (setq wmode mode))
                     (= wmode mode))
                   (ngit--stat-clean-p index e st))
              (puthash (aref e 4) t checked))
             (t
              (let ((new (if errors
                             (ngit-add--try-entry repo name st filemode mode (or dry-run intent) nil errors)
                           (ngit--new-entry repo name st filemode mode (or dry-run intent)))))
                (when new
                  ;; add -N reports a modified tracked path but records nothing.
                  (unless intent
                    (aset entries k new)
                    (when root (ngit-ct-invalidate root name)))
                  (unless (if intent (memq 'ita (aref e 5))
                            (and (equal (aref new 1) (aref e 1)) (= (aref new 2) mode)
                                 (= (aref e 3) 0) (not (memq 'ita (aref e 5)))))
                    (funcall log "add" name)))))))))
      (setq k (1+ k))
      (while (and (< k n) (null (aref entries k))) (setq k (1+ k))))
    (if (and all (> n 0)) '("") matched)))

(defun ngit--ignore-context (repo dir)
  "Return (STACK . IGNORED) for paths in DIR (\"\" or \"a/b/\"): the
ignore lists of the top and of every directory down to DIR inclusive,
and the first of those directories that is itself ignored, if any."
  (let* ((top (file-name-as-directory (ngit-repo-toplevel repo)))
         (stack (ngit-ignore-global-patterns repo))
         (own (ngit-read-ignore-file (concat top ".gitignore") "" t))
         (start 0) (ignored nil))
    (when own (push (ngit-compile-ignore own) stack))
    (while (and (not ignored) (< start (length dir)))
      (let* ((slash (ngit--byte-pos dir ?/ start))
             (sub (substring dir 0 slash)))
        (if (and (not ngit--no-excludes) (ngit-excluded-p stack sub start t))
            (setq ignored sub)
          (setq own (ngit-read-ignore-file
                     (concat top (decode-coding-string sub 'utf-8) "/.gitignore")
                     (concat sub "/") t))
          (when own (push (ngit-compile-ignore own) stack)))
        (setq start (1+ slash))))
    (cons stack ignored)))

(defun ngit-add-untracked (repo items tracked)
  "Return (NEW . IGNORED): the untracked paths below ITEMS, files and
nested repositories (as \"dir/\"), and the ignored paths that ITEMS
name.  Items that matched something are pushed onto the third element."
  (let* ((top (file-name-as-directory (ngit-repo-toplevel repo)))
         (entries (ngit-index-entries repo))
         (new nil) (ignored nil) (matched nil))
    (ngit-wt-setup top)
    (dolist (item items)
      (let ((emit (lambda (p) (push p new) (push item matched))))
        (if (string= item "")
            (ngit--walk-untracked repo top tracked "" (ngit-ignore-global-patterns repo)
                                  emit nil t)
          (let* ((st (ngit-wt-lstat item))
                 (isdir (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)))
                 (slash (let ((i (1- (length item))))
                          (while (and (>= i 0) (/= (aref item i) ?/)) (setq i (1- i)))
                          i))
                 (ctx (ngit--ignore-context repo (substring item 0 (1+ slash)))))
            (cond
             ((or (null st) (eq (gethash item tracked) t)))
             ((cdr ctx) (push (cdr ctx) ignored) (push item matched))
             ((and (not ngit--no-excludes)
                   (ngit-excluded-p (car ctx) item (1+ slash) isdir))
              (push item ignored) (push item matched))
             ((not isdir) (funcall emit item))
             ((and (not (ngit-index-dir-p entries (concat item "/")))
                   (ngit-wt-gitdir-lstat item))
              (funcall emit (concat item "/")))
             (t
              (ngit--walk-untracked repo top tracked (concat item "/") (car ctx)
                                    emit nil t)))))))
    (list (sort (delete-dups new) #'string<) (delete-dups (nreverse ignored)) matched)))

(defun ngit-add--absent (repo items entries)
  "Return (MISSING . IGNORED) among ITEMS for add --ignore-missing.
MISSING names neither a file nor one of ENTRIES; IGNORED are the missing
items which the exclude rules would skip."
  (ngit-wt-setup (ngit-repo-toplevel repo))
  (let ((missing nil) (ignored nil))
    (dolist (item items)
      (when (and (stringp item) (not (string= item "")) (not (ngit-wt-lstat item))
                 (not (ngit-index-lookup entries item))
                 (not (ngit-index-dir-p entries (concat item "/"))))
        (push item missing)
        (let* ((start (length (or (file-name-directory item) "")))
               (ctx (ngit--ignore-context repo (substring item 0 start))))
          (when (or (cdr ctx)
                    (and (not ngit--no-excludes)
                         (ngit-excluded-p (car ctx) item start nil)))
            (push item ignored)))))
    (cons missing (nreverse ignored))))

(defun ngit-add--unmatched-wildcards (repo paths update)
  "Return the arguments among PATHS which are wildcards matching nothing."
  (seq-filter (lambda (path)
                (and (string-match-p "[*?[]" path)
                     (not (string-prefix-p ":" path))
                     (condition-case nil
                         (progn (ngit-pathspec-write-items repo (list path) nil nil update) nil)
                       (ngit-fatal t))))
              paths))

(defun ngit-add--also-matched (item items entries update)
  "Non-nil when ITEM is not recorded as matched but names something.
The whole-tree item hides the others in ITEMS; without UPDATE an empty
directory also matches.  ENTRIES are the index entries."
  (or (and (member "" items)
           (or (ngit-index-lookup entries item)
               (ngit-index-dir-p entries (concat item "/"))))
      (and (not update)
           (let ((st (ngit-wt-lstat item)))
             (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))))))

(defun ngit-add--spelling (names item)
  "Return the argument that NAMES records for ITEM, for a diagnostic."
  (or (cdr (assoc item names)) (decode-coding-string item 'utf-8)))

(defun ngit-add--pathspecs (repo paths update)
  "Check PATHS as git add does before its work tree walk, without UPDATE."
  (when (seq-some (lambda (path) (string-search "/" path)) paths)
    (let* ((items (ngit-pathspec-items repo paths)) (rest items))
      ;; An implicit positive item precedes the arguments' own.
      (when (> (length items) (length paths)) (setq rest (cdr items)))
      (ngit-wt-setup (ngit-repo-toplevel repo))
      (dolist (path paths)
        (let* ((item (pop rest)) (text (if (vectorp item) (aref item 0) item)) (start 0) slash)
          (while (setq slash (string-search "/" text start))
            (let ((st (ngit-wt-lstat (substring text 0 slash))))
              (when (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-iflnk))
                (ngit--die "fatal: pathspec '%s' is beyond a symbolic link" path)))
            (let ((entry (and (< (1+ slash) (length text))
                              (ngit-index-lookup (ngit-index-entries repo)
                                                 (substring text 0 slash)))))
              (when (and entry (= (aref entry 2) ngit-mode-gitlink))
                (ngit--die "fatal: Pathspec '%s' is in submodule '%s'"
                           path (substring text 0 slash))))
            (setq start (1+ slash)))))
      (unless update (ngit-pathspec-directory-warning repo items t)))))

(defun ngit-add--buried (repo items)
  "Return the literal ITEMS lying inside a directory a sparse index keeps whole.
Git does not look inside such a directory to match a path, so they match
nothing while the directory stays out of the work tree."
  (let* ((index (ngit-read-index repo))
         (trees (plist-get (ngit-index-extra index) :trees))
         (dirs nil))
    (when trees
      (require 'ngit-sparse)
      (maphash (lambda (dir _) (push dir dirs)) trees)
      (unless (ngit-sparse-expanded-p repo index dirs)
        (seq-filter (lambda (item)
                      (and (stringp item)
                           (seq-some (lambda (dir)
                                       (and (> (length item) (length dir))
                                            (string-prefix-p dir item)))
                                     dirs)))
                    items)))))

(defun ngit--check-pathspecs (repo items names)
  "Die before any object is written when an item names neither a work
tree path nor an index entry, as git does.  NAMES maps items to arguments."
  (let ((entries (ngit-index-entries repo)))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dolist (item items)
      (unless (or (string= item "") (ngit-wt-lstat item)
                  (ngit-index-lookup entries item)
                  (ngit-index-dir-p entries (concat item "/")))
        (ngit--die "fatal: pathspec '%s' did not match any files"
                   (ngit-add--spelling names item))))))

(defun ngit--merge-entries (old new)
  "Merge vector OLD (nil slots dropped) with sorted list NEW."
  (let ((out nil) (i 0) (n (length old)))
    (while (or (< i n) new)
      (let ((a (and (< i n) (aref old i))))
        (cond ((and (< i n) (null a)) (setq i (1+ i)))
              ((and a (or (null new) (not (ngit--entry-less (car new) a))))
               (push a out) (setq i (1+ i)))
              (t (push (pop new) out)))))
    (vconcat (nreverse out))))

(defun ngit-add-chmod-index (entries items chmod root index &optional show-only)
  "Apply CHMOD to matching regular-file entries, returning bad path names.
This mirrors builtin/add.c's `chmod_pathspec' pass, which runs after
`add_files_to_cache' and `add_files' and does not rehash file contents."
  (let ((bad nil))
    (when chmod
      (dotimes (i (length entries))
        (let* ((e (aref entries i)) (name (aref e 0)))
          (when (and e (not (memq 'skip-worktree (aref e 5)))
                     (ngit--matching-items items name))
            (if (= (logand (aref e 2) #o170000) #o100000)
                (unless show-only
                  (let ((mode (ngit--chmod-mode (aref e 2) chmod)))
                    (unless (= mode (aref e 2))
                      (aset e 2 mode)
                      ;; In an index entry the mode lives at byte 24 in
                      ;; the stat block.  Drop its raw-position shortcut so
                      ;; ngit-index-bytes serializes both changes.
                      (let* ((pos (aref e 4))
                             (raw (aref index 1))
                             (stat (if pos (substring raw pos (+ pos 40))
                                     (aref e 6)))
                             (flags (copy-sequence (aref e 5))))
                        (when (and pos (/= 0 (logand (aref raw (+ pos 40 ngit-hash-raw)) #x80))
                                   (not (memq 'assume-unchanged flags)))
                          (push 'assume-unchanged flags))
                        (aset entries i
                              (vector name (aref e 1) mode (aref e 3) nil flags
                                      (concat (substring stat 0 24)
                                              (ngit--be32-bytes mode)
                                              (substring stat 28)))))
                      (when root (ngit-ct-invalidate root name)))))
              (push name bad))))))
    (nreverse bad)))

(defun ngit-add--hold-index-lock (repo)
  "Hold REPO's index lock with add's pre-pathspec failure behavior."
  (ngit-repo-lock repo (ngit-index-file repo)))

(defun ngit-add--embedded-hint (repo name)
  "Explain once per command that NAME is a repository nested in REPO."
  (when (and (not ngit--no-advice) (ngit-config-bool repo "advice.addEmbeddedRepo" t))
    (ngit-native-write-stderr
     (mapconcat
      (lambda (line) (concat (if (string= line "") "hint:" "hint: ") line "\n"))
      (list "You've added another git repository inside your current repository."
            "Clones of the outer repository will not contain the contents of"
            "the embedded repository and will not know how to obtain it."
            "If you meant to add a submodule, use:"
            ""
            (concat "\tgit submodule add <url> " name)
            ""
            "If you added this path by mistake, you can remove it from the"
            "index with:"
            ""
            (concat "\tgit rm --cached " name)
            ""
            "See \"git help submodule\" for more information."
            "Disable this message with \"git config advice.addEmbeddedRepo false\"")
      ""))))

(autoload 'ngit-add-renormalize "ngit-add-formats")
(autoload 'ngit-add--try-entry "ngit-add-formats")

(defun ngit-add--patch (repo paths dry-run spec &optional menu)
  "Run `add -p' on PATHS; DRY-RUN and the pathspec file of SPEC are refused.
With MENU, run the menu of `add -i' instead."
  (when dry-run
    (ngit--die "fatal: options '--dry-run' and '--interactive/--patch' cannot be used together"))
  (when (car spec)
    (ngit--die "fatal: options '--pathspec-from-file' and '--interactive/--patch' cannot be used together"))
  (if (not menu)
      (progn (require 'ngit-patch-mode)
             (ngit-patch-mode-run repo 'add nil paths))
    (require 'ngit-interactive-menu)
    (ngit-interactive-menu-run repo paths)))

(defun ngit-add--edit (repo paths spec)
  "Let the user edit the diff of PATHS, then apply it to the index of REPO.
SPEC, the file of a pathspec, is refused."
  (when (car spec)
    (ngit--die "fatal: options '--pathspec-from-file' and '--edit' cannot be used together"))
  (require 'ngit-editor)
  (require 'ngit-diff)
  (require 'ngit-patch)
  (require 'ngit-commit)
  (let* ((file (expand-file-name "ADD_EDIT.patch" (ngit-repo-gitdir repo)))
         (shown (ngit-hook-path-arg repo file)))
    (ngit-write-file file (ngit--collect-output
                           (lambda ()
                             (ngit-cmd-diff repo (append '("--no-color" "--no-ext-diff" "--ignore-submodules=dirty" "--")
                                                         paths)))
                           (lambda (parts) (apply #'concat parts))))
    (unless (= 0 (ngit-editor-run repo file)) (ngit--die "fatal: editing patch failed"))
    (when (= 0 (nth 7 (file-attributes file))) (ngit--die "fatal: empty patch. aborted"))
    (unless (= 0 (condition-case err
                     (let ((default-directory (file-name-as-directory (ngit-repo-toplevel repo))))
                       (ngit-cmd-apply repo (list "--recount" "--cached" shown)))
                   (ngit-fatal (ngit-native-write-stderr (concat (cadr err) "\n")) 1)))
      (ngit--die "fatal: could not apply '%s'" (file-relative-name file (or (ngit-repo-toplevel repo) default-directory))))
    (delete-file file)
    0))

(defun ngit-cmd-add (repo args)
  (when (equal (car args) "-h") (ngit--option-help "add"))
  (unless (ngit-repo-toplevel repo)
    (ngit--die "fatal: this operation must be run in a work tree"))
  (let ((all nil) (update nil) (verbose nil) (dry-run nil) (force nil) (ita nil)
        (chmod nil) (renormalize nil) (ignore-errors nil)
        (warn-embedded t) (paths nil) (allow-sparse nil)
        (removal t) (refresh nil) (ignore-missing nil) (spec (list nil nil))
        (patch nil) (interactive nil) (edit nil))
    (while args
      (setq args (ngit--short-options args "add" "AuvnfNpie" "" nil))
      (let ((a (pop args)))
        (cond ((member a '("-p" "--patch")) (setq patch t))
              ((string= a "--no-patch") (setq patch nil))
              ((member a '("-e" "--edit")) (setq edit t))
              ((string= a "--no-edit") (setq edit nil))
              ((member a '("-i" "--interactive")) (setq interactive t))
              ((string= a "--no-interactive") (setq interactive nil))
              ((member a '("-A" "--all" "--no-ignore-removal")) (setq all t removal t))
              ((member a '("--no-all" "--ignore-removal")) (setq all nil removal nil))
              ((member a '("-u" "--update")) (setq update t))
              ((string= a "--renormalize") (setq renormalize t))
              ((string= a "--no-renormalize") (setq renormalize nil))
              ((string= a "--ignore-errors") (setq ignore-errors 'yes))
              ((string= a "--no-ignore-errors") (setq ignore-errors 'no))
              ((string= a "--sparse") (setq allow-sparse t))
              ((string= a "--no-sparse") (setq allow-sparse nil))
              ((member a '("-v" "--verbose")) (setq verbose t))
              ((member a '("-n" "--dry-run")) (setq dry-run t))
              ((member a '("-f" "--force" "--no-force"))
               (setq force (not (equal a "--no-force"))))
              ((member a '("-N" "--intent-to-add" "--no-intent-to-add"))
               (setq ita (not (equal a "--no-intent-to-add"))))
              ((string= a "--warn-embedded-repo") (setq warn-embedded t))
              ((string= a "--no-warn-embedded-repo") (setq warn-embedded nil))
              ((ngit--option-stop-p a) (setq paths (append (reverse args) paths) args nil))
              ((string= a "--refresh") (setq refresh t))
              ((string= a "--no-refresh") (setq refresh nil))
              ((string= a "--ignore-missing") (setq ignore-missing t))
              ((string= a "--no-ignore-missing") (setq ignore-missing nil))
              ((and (string-match-p "\\`--\\(?:no-\\)?pathspec-" a)
                    (require 'ngit-cli-options)
                    (let ((used (ngit-cli-options--pathspec-option "add" (cons a args) spec)))
                      (when used (setq args (cdr used)))
                      used)))
              ((and (string= a "--chmod") (null args))
               (require 'ngit-cli-options)
               (ngit-cli-options--missing-option-value "add" a))
              ((string= a "--chmod")
               (setq chmod (pop args)))
              ((string-prefix-p "--chmod=" a)
               (setq chmod (substring a 8)))
              ((string-prefix-p "-" a)
               (require 'ngit-cli-options)
               (or (ngit-cli-options--option-error
                    "add" a "ngit: add: unsupported option %s" a)
                   (ngit--die "ngit: add: unsupported option %s" a)))
              (t (push a paths)))))
    (if (or patch interactive edit)
        (if (or patch interactive)
            (ngit-add--patch repo (nreverse paths) dry-run spec (not patch))
          (ngit-add--edit repo (nreverse paths) spec))
    (let ((configured nil))
      (dolist (entry (ngit-config-entries repo))
        (when (member (car entry) '("add.ignoreerrors" "add.ignore-errors"))
          (setq configured (ngit--config-boolean-value (cdr entry) (car entry)))))
      (setq ignore-errors (if ignore-errors (eq ignore-errors 'yes) configured)))
    (when (and chmod (not (member chmod '("+x" "-x"))))
      (ngit--die "fatal: --chmod param '%s' must be either -x or +x" chmod))
    (when chmod (setq chmod (aref chmod 0)))
    (setq paths (nreverse paths))
    (when (or (car spec) (cadr spec))
      (require 'ngit-cli-options)
      (setq paths (ngit-cli-options--pathspec-file spec paths)))
    (when (and all update)
      (ngit--die "fatal: options '-A' and '-u' cannot be used together"))
    (when (and ignore-missing (not dry-run))
      (ngit--die "fatal: the option '--ignore-missing' requires '--dry-run'"))
    ;; builtin/add.c invokes chmod_pathspec only for a non-empty pathspec.
    (let ((chmod-lock nil)
          (ngit-add--keep-removed (not (or update removal))))
      (unwind-protect
          (progn
            ;; Git 2.47.3's cmd_add calls repo_hold_locked_index before
            ;; pathspec resolution; this keeps --chmod failures from writing
            ;; blobs before a lock error.
            (when chmod (setq chmod-lock (ngit-add--hold-index-lock repo)))
            (if (and refresh (or paths all update))
                (progn
                  (require 'ngit-add-formats)
                  (ngit-add-refresh repo paths verbose))
              (if (and (null paths) (not all) (not update))
                (progn
          (ngit-native-write-stderr
           (if ngit--no-advice
               "Nothing specified, nothing added.\n"
             "Nothing specified, nothing added.\nhint: Maybe you wanted to say 'git add .'?\nhint: Disable this message with \"git config advice.addEmptyPathspec false\"\n"))
          0)
              (let* ((ngit--no-excludes force)
             ;; Renormalizing walks the index only, as -u does.
             (_ (when renormalize (setq update t)))
             (_ (ngit-add--pathspecs repo paths update))
             ;; A wildcard matching nothing is no error with --ignore-missing;
             ;; git then only asks whether it is ignored as a name.
             (unmatched (and ignore-missing (ngit-add--unmatched-wildcards repo paths update)))
             (items (cond (unmatched
                           (let ((rest (seq-filter (lambda (p) (not (member p unmatched))) paths)))
                             (and rest (ngit-pathspec-write-items repo rest nil nil update))))
                          (paths (ngit-pathspec-write-items repo paths nil nil update))
                          (t '(""))))
             ;; Expanded wildcards name existing paths; only literal
             ;; arguments, which keep their order, can still miss.
             (names (and (= (length items) (length paths))
                         (let ((rest items))
                           (mapcar (lambda (path) (cons (pop rest) path)) paths))))
             (index (ngit-read-index repo))
             (entries (copy-sequence (aref index 0)))
             (root (ngit-ct-root index))
             (checked (make-hash-table :test 'eql))
             (filemode (ngit-config-bool repo "core.filemode" t))
             (log (lambda (what path)
                    (when (or verbose dry-run)
                      ;; Git's add_to_index() and update_callback() print raw paths.
                      (ngit--emit what " '" path "'\n"))))
             (ngit-add--allow-sparse allow-sparse)
             (ngit-add--outside nil)
             (held nil)
             (skipping (and (not allow-sparse) (ngit-sparse-if-enabled repo)))
             (absent (and ignore-missing
                          (ngit-add--absent repo items (aref index 0))))
             (_ (when absent
                  (dolist (item (car absent)) (setq items (delete item items)))))
             (_ (ngit--check-pathspecs repo items names))
             ;; Only arguments as typed: what a wildcard expanded to is kept.
             (_ (dolist (item (ngit-add--buried repo items))
                  (let ((arg (cdr (assoc item names))))
                    (when (and arg (not (string-match-p "[*?\\[]" arg)))
                      (unless ignore-missing
                        (ngit--die "fatal: pathspec '%s' did not match any files" arg))
                      (setq items (delete item items) paths (remove arg paths))))))
             (errors (and ignore-errors (list nil)))
             (ngit-add--directories nil)
             (matched (if renormalize
                          (ngit-add-renormalize repo index entries items root log dry-run ita errors)
                        (ngit-add-tracked repo index entries items root checked log dry-run ita errors)))
             (new-entries nil) (ignored nil) (hinted nil))
        (unless update
          (let ((r (ngit-add-untracked
                    repo items
                    (let ((set (ngit--tracked-set (aref index 0))))
                      (dolist (name ngit-add--directories set)
                        (remhash name set))))))
            ;; Git does not report a folder whose name the index holds as a file.
            (setq ignored (seq-remove (lambda (p)
                                        (ngit-index-lookup (aref index 0)
                                                           (string-remove-suffix "/" p)))
                                      (nth 1 r))
                  matched (append (nth 2 r) matched))
            (dolist (p (car r))
             (if (and skipping (not (ngit-sparse-in-p skipping p)))
                 (progn
                   (push p held)
                   (dolist (item items)
                     (unless (member item ngit-add--outside)
                       (push item ngit-add--outside))))
              (let* ((nested (= (aref p (1- (length p))) ?/))
                     (name (if nested (substring p 0 -1) p))
                     (st (ngit-wt-lstat name)))
                (if nested
                    (let ((head (ngit--gitlink-head repo name)))
                      (unless head
                        (ngit-native-write-stderr
                         (format "error: '%s' does not have a commit checked out\n" p))
                        (if errors (setcar errors t)
                          (ngit--die "fatal: adding files failed")))
                     (when head
                      (when warn-embedded
                        (ngit-native-write-stderr
                         (format "warning: adding embedded git repository: %s\n" name)))
                      (unless (or hinted (not warn-embedded))
                        (setq hinted t)
                        (ngit-add--embedded-hint repo name))
                      (push (if ita
                                (ngit--intent-entry repo name ngit-mode-gitlink dry-run)
                              (ngit-make-entry name head ngit-mode-gitlink
                                               (ngit-wt-stat-block ngit-mode-gitlink)))
                            new-entries)))
                  ;; Intent-to-add entries carry no stat data but the mode.
                  (let ((new (cond
                              (ita (ngit--intent-entry repo name (ngit-wt-mode st) dry-run))
                              (errors (ngit-add--try-entry repo name st filemode nil dry-run nil errors))
                              (t (ngit--new-entry repo name st filemode nil dry-run)))))
                    (when new (push new new-entries))))
                (when root (ngit-ct-invalidate root name))
                (unless (and nested errors (not (ngit--gitlink-head repo name)))
                  (funcall log "add" p)))))))
        (when (cdr absent)
          (setq ignored (sort (append (cdr absent) ignored) #'string<)))
        (when unmatched
          (setq ignored (append ignored
                                (cdr (ngit-add--absent
                                      repo (mapcar (lambda (p) (ngit--pathspec-item repo p)) unmatched)
                                      (aref index 0))))))
        (dolist (item items)
          (unless (or renormalize (member item matched) (member item ngit-add--outside)
                      ;; --ignore-errors passes over a path which only exists.
                      (and update errors (ngit-wt-lstat item))
                      (ngit-add--also-matched item items (aref index 0) update))
            (let ((display (ngit-add--spelling names item)))
              (if (and update (ngit-wt-lstat item))
                  (ngit--die "error: pathspec '%s' did not match any file(s) known to git" display)
                (ngit--die "fatal: pathspec '%s' did not match any files" display)))))
        (when ngit-add--keep-removed
          ;; A new entry still replaces the file or directory in its way.
          (dolist (new new-entries)
            (dotimes (i (length entries))
              (let ((e (aref entries i)))
                (when (and e (or (string-prefix-p (concat (aref new 0) "/") (aref e 0))
                                 (string-prefix-p (concat (aref e 0) "/") (aref new 0))))
                  (aset entries i nil)
                  (when root (ngit-ct-invalidate root (aref e 0))))))))
        (let* ((result-entries (if dry-run (aref index 0)
                                 (ngit--merge-entries entries (sort new-entries #'ngit--entry-less))))
               (chmod-errors (ngit-add-chmod-index result-entries items
                                                    (and paths chmod) root index dry-run)))
        (unless dry-run
          (ngit-write-index repo index
                            result-entries
                            root checked
                            (prog1 chmod-lock (setq chmod-lock nil))))
        (when (consp ignored)
          (ngit--flush)
          (ngit-native-write-stderr
           (concat "The following paths are ignored by one of your .gitignore files:\n"
                   (mapconcat (lambda (p) (concat (decode-coding-string p 'utf-8) "\n")) ignored "")
                   "hint: Use -f if you really want to add them.\n"
                   "hint: Disable this message with \"git config advice.addIgnoredFile false\"\n")))
        (when (or skipping ngit-add--outside)
          ;; Arguments that match only tracked paths outside the checkout are
          ;; listed, then every untracked path that was left out.
          (let ((only (ngit-add--outside-arguments repo paths result-entries skipping)))
            (when only
              (ngit-sparse-advise repo only)
              (setq ignored (or ignored 'outside))))
          (when held
            (ngit-sparse-advise repo (sort held #'string<))
            (setq ignored (or ignored 'outside))))
        (when chmod-errors
          (dolist (path chmod-errors)
            (ngit-native-write-stderr
             (format "error: cannot chmod %cx '%s'\n" chmod path))))
        (cond (chmod-errors 255) ((or ignored (car errors)) 1) (t 0)))))))
        (when chmod-lock (ngit-unlock chmod-lock)))))))

(provide 'ngit-add)

;;; ngit-add.el ends here
