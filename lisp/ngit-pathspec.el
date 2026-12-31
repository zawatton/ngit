;;; ngit-pathspec.el --- shared Git pathspec magic -*- lexical-binding: t; -*-

;;; Commentary:
;; Ordinary path APIs retain their string representation.  Magic items use
;; [PATH LITERAL GLOB ICASE EXCLUDE DIRECTORY ORIGINAL PREFIX-LENGTH ATTR FIXED], with root-relative
;; unibyte PATH.  Compilation completes before selection or mutation.
;; ATTR holds the repository and compiled requirements, so matching callers
;; need no extra repository argument.  Its implementation is loaded on demand.

;;; Code:

(defvar ngit--invocation-directory)
(defvar ngit-s-ifdir)
(defvar ngit-s-iflnk)
(defvar ngit-s-ifmt)
(declare-function ngit--dir-names "ngit-changes" (abs))
(declare-function ngit-native-write-stderr "ngit-native" (text))

(defun ngit-pathspec-magic-p (items)
  "Whether ITEMS contains a compiled wildcard or magic selector."
  (seq-some #'vectorp items))

(defun ngit-pathspec-mixed-items (repo paths items)
  "Compile ordinary PATHS when sharing the magic matcher with ITEMS."
  (let ((originals paths))
    (when (> (length items) (length paths))
      ;; Keep the implicit positive last to align original arguments.
      (setq items (append (cdr items) (list (car items)))))
    (mapcar (lambda (item)
              (let ((arg (pop originals)))
                (if (and arg (not (vectorp item)))
                    (let ((compiled (ngit-pathspec-compile repo (concat ":()" arg))))
                      (aset compiled 6 arg)
                      compiled)
                  item))) items)))

(defun ngit-pathspec-plain-item (repo arg item)
  "Compile ARG, which has no magic, when it has a wildcard; else return ITEM.
Wildcards in the invocation directory's own name are literal."
  (let ((compiled (ngit-pathspec-compile repo (concat ":()" arg))))
    (if (and compiled (< (length (aref compiled 9)) (length (aref compiled 0))))
        (progn (aset compiled 6 arg) compiled)
      item)))

(defun ngit-pathspec-global-literal-item (repo arg)
  "Compile ARG as a literal item when Git global literal mode is active."
  (let* ((default-directory (or ngit--invocation-directory default-directory))
         (path (ngit--pathspec-item repo arg))
         (prefix (ngit-pathspec-prefix-length repo arg path nil)))
    (vector path t nil nil nil (string-suffix-p "/" arg) arg prefix nil path)))

(defun ngit-pathspec-compile (repo arg)
  "Compile explicit or global pathspec magic in ARG, or return nil.
Git's setup.c global pathspec flags apply the same defaults to every item."
  (let* ((original arg)
	  (global-literal (equal (getenv "GIT_LITERAL_PATHSPECS") "1"))
	  (global-glob (equal (getenv "GIT_GLOB_PATHSPECS") "1"))
	  (global-noglob (equal (getenv "GIT_NOGLOB_PATHSPECS") "1"))
	  (global-icase (equal (getenv "GIT_ICASE_PATHSPECS") "1")))
    ;; Git pathspec.c:get_global_magic checks these conflicts at evaluation
    ;; time. Keep the ordinary path case allocation-free when globals are off.
    (when (and global-glob global-noglob)
      (ngit--die "fatal: global 'glob' and 'noglob' pathspec settings are incompatible"))
    (when (and global-literal (or global-glob global-icase))
      (ngit--die "fatal: global 'literal' pathspec setting is incompatible with all other global pathspec settings"))
    (if global-literal
        (ngit-pathspec-global-literal-item repo original)
      (progn
    ;; Git pathspec.c:parse_element_magic ignores even a colon-leading item
    ;; under GIT_LITERAL_PATHSPECS; callers retain the original literal string.
    (when (and (> (length arg) 0) (not (string-prefix-p ":" arg)))
      (let ((magic nil))
	(when global-glob (push "glob" magic))
	(when global-icase (push "icase" magic))
	(when global-noglob (push "literal" magic))
	(when magic
	  (setq arg (concat ":(" (mapconcat #'identity (nreverse magic) ",") ")" arg)))))
    (when (and (string-prefix-p ":" arg) (not (string= arg ":")))
      (let ((rest (substring arg 1)) (flags nil) (names nil) (attrs nil)
	     (attr-seen nil) (attr-flag nil) (missing-end nil) (origin nil))
	(if (string-prefix-p "(" rest)
	  (let* ((closing (ngit-pathspec-magic-delimiter rest 1 ")"))
		  (end (or closing (length rest))))
	    (setq missing-end (null closing))
	    (let ((start 1) next)
	      (while (< start end)
		(setq next (or (ngit-pathspec-magic-delimiter rest start ",)") end))
		(when (> next start) (push (substring rest start next) names))
		(setq start (1+ next)))
	      (setq names (nreverse names)
		rest (if closing (substring rest (1+ end)) ""))))
	  (while (and (> (length rest) 0) (memq (aref rest 0) '(?/ ?! ?^)))
	    (push (if (= (aref rest 0) ?/) "top" "exclude") names)
	    (setq rest (substring rest 1)))
	  (when (string-prefix-p ":" rest) (setq rest (substring rest 1))))
	;; Git pathspec.c:get_global_magic: explicit literal suppresses global
	;; glob, explicit glob suppresses global noglob, and icase composes.
	(when (and global-glob (not (member "literal" names))
		(not (member "glob" names)))
	  (push "glob" names))
	(when (and global-noglob (not (member "glob" names))
		(not (member "literal" names)))
	  (push "literal" names))
	(when (and global-icase
		(not (member "icase" names)))
	  (push "icase" names))
	(dolist (name names)
	  (cond ((string= name "attr") (setq attr-flag t))
	    ((string-prefix-p "attr:" name)
	      (progn
		(when attr-seen (ngit--die "fatal: Only one 'attr:' specification is allowed."))
		(setq attr-seen t)
		(unless (featurep 'ngit-pathspec-attr) (require 'ngit-pathspec-attr))
		(setq attrs (ngit-pathspec-attr-compile repo (substring name 5)))))
	    ((string-prefix-p "prefix:" name)
	      (setq origin (ngit-pathspec--origin-length repo (substring name 7) original)))
	    (t
	      (unless (member name '("top" "literal" "glob" "icase" "exclude"))
		(ngit--die "fatal: Invalid pathspec magic '%s' in '%s'" name original))
	      (push name flags))))
	(when missing-end
	  (ngit--die "fatal: Missing ')' at the end of pathspec magic in '%s'" original))
	(when (and attr-flag (not attrs))
	  (unless (featurep 'ngit-pathspec-attr) (require 'ngit-pathspec-attr))
	  (setq attrs (ngit-pathspec-attr-compile repo " ")))
	(when (and (member "glob" flags) (member "literal" flags))
	  (ngit--die "fatal: %s: 'literal' and 'glob' are incompatible" original))
	(let* ((default-directory
		 (if (member "top" flags)
		   (file-name-as-directory
		    (or (ngit-repo-toplevel repo) ngit--invocation-directory default-directory))
		   (or ngit--invocation-directory default-directory)))
		(path (ngit--pathspec-item repo (if (string= rest "") "." rest)))
		(prefix (if origin (min origin (length path))
			  (ngit-pathspec-prefix-length repo rest path (member "top" flags))))
		(wild (and (not (member "literal" flags))
			(string-match "[*?\\\\[]" path prefix))))
	  (vector path (and (member "literal" flags) t)
	    (and (member "glob" flags) t) (and (member "icase" flags) t)
	    (and (member "exclude" flags) t) (string-suffix-p "/" rest) original
	    prefix attrs
                (if wild (substring path 0 wild) path)))))))))

(defun ngit-pathspec--origin-length (repo value original)
  "Parse VALUE of the prefix magic in ORIGINAL, which Git passes to its children.
The magic is only valid at REPO's work tree root, where Git runs them."
  (unless (string-match "\\`[0-9]+\\'" value)
    (ngit--die "fatal: invalid parameter for pathspec magic 'prefix'"))
  (unless (string= (let ((default-directory (or ngit--invocation-directory default-directory)))
                     (ngit--pathspec-item repo "."))
                   "")
    ;; Git 2.47 hits BUG() here, so preserve its stderr and SIGABRT status.
    (ngit-native-write-stderr
     "BUG: pathspec.c:477: 'prefix' magic is supposed to be used at worktree's root\n")
    (unless (ngit-windows-p)
      (let ((pid (syscall-direct 39 0 0 0 0 0 0)))
        (syscall-direct 157 4 0 0 0 0 0)
        (syscall-direct 62 pid 6 0 0 0 0)))
    (ngit--die-with 134 ""))
  (string-to-number value))

(defun ngit-pathspec-magic-delimiter (text start delimiters)
  "Find the first unescaped DELIMITERS character in TEXT after START."
  (let ((pattern (concat "\\\\.\\|[" delimiters "]")) found)
    (while (and (not found) (string-match pattern text start))
      (setq start (match-end 0))
      (unless (= (aref text (match-beginning 0)) ?\\)
        (setq found (match-beginning 0))))
    found))

(defun ngit-pathspec-prefix-length (repo rest path top)
  "Count the invocation prefix surviving lexical REST normalization in PATH."
  (if (or top (file-name-absolute-p rest)) 0
    (let ((prefix (split-string (ngit--pathspec-item repo ".") "/" t)) (depth 0))
      (dolist (part (split-string rest "/" t))
        (cond ((string= part "."))
              ((string= part "..")
               (if (> depth 0) (setq depth (1- depth))
                 (setq prefix (butlast prefix))))
              (t (setq depth (1+ depth)))))
      (min (length path) (if prefix (1+ (length (mapconcat #'identity prefix "/"))) 0)))))

(defvar ngit-pathspec-tree-walk nil
  "Non-nil while the paths matched come from tree objects, not the index.")

(defun ngit-pathspec-tree-match-p (pattern path &optional pathname icase)
  "Whether PATTERN matches PATH by tree_entry_interesting's extra rule.
A directory spelled as in the pattern, `app/[id]/' for `app/[id]/*', counts as
that text, and the rest of the pattern has to match the name in it."
  (and ngit-pathspec-tree-walk
       (let ((directory (file-name-directory path)))
         (and directory (> (length pattern) (length directory))
              (if icase (string-prefix-p (downcase directory) (downcase pattern))
                (string-prefix-p directory pattern))
              (ngit--glob-special-p pattern (length directory))
              (ngit-wildmatch (substring pattern (length directory))
                              (substring path (length directory)) pathname icase)))))

(defvar ngit-pathspec--gitlink nil
  "Non-nil when the path to match, given with a slash, is a submodule.")

(defun ngit-pathspec-gitlink-match-p (items path)
  "Match the submodule PATH, which literal ITEMS may name with a slash."
  (let ((ngit-pathspec--gitlink t))
    (ngit-pathspec-match-p items (concat path "/"))))

(defun ngit-pathspec-item-match-p (item path)
  "Whether root-relative PATH is selected by ITEM, ignoring exclusion."
  (if (not (vectorp item))
      (ngit-paths-covers-p item path)
    (let* ((pattern (aref item 0))
           (directory (aref item 5))
           (trailing (string-suffix-p "/" path))
           (path (if trailing (substring path 0 -1) path))
           (attr-path path)
           (prefix (aref item 7))
           (fixed (substring pattern 0 prefix)))
      ;; The invocation directory is always literal, even when its name
      ;; contains wildmatch syntax.  Case folding also starts after it.
      (and (string-prefix-p fixed (if trailing (concat path "/") path))
           ;; A normalized . may consume the entire pattern without a
           ;; trailing slash; its descendants still need a component boundary.
           (or (< prefix (length pattern)) (= prefix 0)
               (= prefix (length path))
               (and (> (length path) prefix) (= (aref path prefix) ?/)))
           (or (<= (length item) 8) (null (aref item 8))
               (ngit-pathspec-attr-match-p (aref item 8) attr-path))
           (let ((suffix-trailing (and trailing (>= (length path) prefix)))
                 (pattern (substring pattern prefix))
                 (path (if (< (length path) prefix) "" (substring path prefix))))
             (or (string= pattern "")
                 (and (or (not directory) trailing
                          (not (string= (if (aref item 3) (downcase pattern) pattern)
                                        (if (aref item 3) (downcase path) path))))
                      ;; Git checks a literal exact/recursive match before
                      ;; wildcard matching, including explicit glob items.
                      (or (if (aref item 3)
                              (ngit-paths-covers-p (downcase pattern) (downcase path))
                            (ngit-paths-covers-p pattern path))
                          (and (not (aref item 1)) (not directory)
                               (ngit-pathspec-tree-match-p
                                (aref item 0) attr-path (aref item 2) (aref item 3)))
                          (and (not (aref item 1)) (ngit--glob-special-p pattern 0)
                               (ngit-wildmatch (if directory (concat pattern "/") pattern)
                                               ;; Wildcards see a submodule without its slash.
                                               (if (and suffix-trailing
                                                        (not ngit-pathspec--gitlink))
                                                   (concat path "/") path)
                                               (aref item 2) (aref item 3)))))))))))

(defun ngit-pathspec-directory-p (item path)
  "Whether ITEM names the directory PATH itself, not only what is in it."
  (or (ngit-pathspec-item-match-p item path)
      (and (aref item 5) (ngit-pathspec-item-match-p item (concat path "/")))))

(defun ngit-pathspec-match-p (items path)
  "Match the union of positive ITEMS, then subtract all exclusions."
  (let ((positive nil) (selected nil) (excluded nil))
    (dolist (item items)
      (if (and (vectorp item) (aref item 4))
          (when (ngit-pathspec-item-match-p item path) (setq excluded t))
        (setq positive t)
        (when (ngit-pathspec-item-match-p item path) (setq selected t))))
    (and (or selected (not positive)) (not excluded))))

(defun ngit-pathspec--exact-p (item path)
  "Whether ITEM, which selects PATH, names it rather than matching a wildcard."
  (if (not (vectorp item)) (string= item path)
    (let ((pattern (aref item 0)) (prefix (aref item 7)))
      (and (not (aref item 5)) (= (length pattern) (length path))
           (if (aref item 3)
               (and (string= (substring pattern 0 prefix) (substring path 0 prefix))
                    (string= (downcase pattern) (downcase path)))
             (string= pattern path))))))

(defun ngit-pathspec-select (items paths)
  "The PATHS, distinct and in index order, that ITEMS select in one pass.
Commands that report unmatched arguments follow do_match_pathspec with its SEEN
array: an item, or exclusion, that has matched a path exactly is not tried on
later ones.  So `[z].c' leaves z.c alone when a file is really named [z].c."
  (let ((positive nil) (negative nil) (done (make-hash-table :test 'eq)) (out nil))
    (dolist (item items)
      (if (and (vectorp item) (aref item 4)) (push item negative) (push item positive)))
    ;; No ITEMS at all select nothing: commit --only --amend.
    (dolist (path (and items paths))
      (let* ((try (lambda (group)
                    (let ((hit nil))
                      (dolist (item group)
                        (when (and (not (gethash item done)) (ngit-pathspec-item-match-p item path))
                          (setq hit t)
                          (when (ngit-pathspec--exact-p item path) (puthash item t done))))
                      hit))))
        (when (and (or (null positive) (funcall try positive))
                   (not (and negative (funcall try negative))))
          (push path out))))
    (nreverse out)))

(defvar ngit-pathspec-ordered nil
  "Set by `ngit-pathspec-write-items' for restore: the one-pass selection.")

(defun ngit-pathspec-file-below-p (items top directory)
  "Whether ITEMS select a file below DIRECTORY, given with its slash from TOP."
  (seq-some (lambda (name)
              (let* ((path (concat directory name)) (st (ngit-wt-lstat path)))
                (and st (if (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)
                            (ngit-pathspec-file-below-p items top (concat path "/"))
                          (ngit-pathspec-match-p items path)))))
            (ngit--dir-names (concat top (decode-coding-string directory 'utf-8)))))

(defun ngit-pathspec-class (items path dirp)
  "Classify PATH for scoped magic tree walks; directories descend conservatively."
  (if dirp
      (let ((directory (concat path "/")) (positive nil) (reachable nil))
        (dolist (item items)
          (unless (and (vectorp item) (aref item 4))
            (setq positive t)
            (unless reachable
              ;; Only the text before the first wildcard can rule a directory out.
              (let ((fixed (cond ((stringp item) item)
                                 ((aref item 3) (substring (aref item 0) 0 (aref item 7)))
                                 (t (aref item 9)))))
                (setq reachable (or (string-prefix-p fixed directory)
                                    (string-prefix-p directory fixed)))))))
        (and (or reachable (not positive)) 'partial))
    (and (ngit-pathspec-match-p items path) 'full)))

(defun ngit-pathspec--walk-prefix (items)
  "Return the literal directory common to the positive ITEMS, or \"\"."
  (let ((common nil))
    (dolist (item items)
      (unless (and (vectorp item) (aref item 4))
        (let ((text (cond ((stringp item) item)
                          ((aref item 3) (substring (aref item 0) 0 (aref item 7)))
                          ((and (aref item 5) (> (length (aref item 0)) 0)
                               (string= (aref item 9) (aref item 0)))
                           (concat (aref item 0) "/"))
                          (t (aref item 9))))
              (n 0))
          (if (null common) (setq common text)
            (while (and (< n (length common)) (< n (length text))
                        (= (aref common n) (aref text n)))
              (setq n (1+ n)))
            (setq common (substring common 0 n))))))
    (or (file-name-directory (or common "")) "")))

(defun ngit-pathspec-directory-warning (repo items standard &optional entries)
  "Warn as Git's untracked walk does when the directory ITEMS share is missing.
Git is silent when the first component is missing, when a component is a
symbolic link and, with STANDARD excludes, below an ignored directory, unless
ENTRIES, when given, has something tracked there."
  (let ((prefix (ngit-pathspec--walk-prefix items)) (parent "") (reason nil))
    (unless (string= prefix "")
      (ngit-wt-setup (ngit-repo-toplevel repo))
      (catch 'done
        (dolist (part (split-string prefix "/" t))
          (let* ((st (ngit-wt-lstat (concat parent part)))
                 (mode (and st (logand (aref st 0) ngit-s-ifmt))))
            (unless (eq mode ngit-s-ifdir)
              (unless (or (string= parent "") (eq mode ngit-s-iflnk))
                (setq reason (if st "Not a directory" "No such file or directory")))
              (throw 'done nil))
            (setq parent (concat parent part "/")))))
      (when (and reason
                 (not (and standard (cdr (ngit--ignore-context repo parent))
                           (not (and entries (ngit-index-dir-p entries parent))))))
        (ngit-native-write-stderr
         (format "warning: could not open directory '%s': %s\n"
                 (decode-coding-string prefix 'utf-8) reason))))))

(defun ngit-pathspec-attr-p (items)
  "Whether any of ITEMS carries attribute requirements."
  (seq-some (lambda (item) (and (vectorp item) (aref item 8))) items))

(defun ngit-pathspec-untracked-class (items path)
  "Classify an untracked directory PATH, including leading pathspec matches.
Unlike tracked tree walks, Git tests attributes on the directory itself
before descending into an untracked directory."
  (let ((directory (concat path "/")) (selected nil) (excluded nil))
    (dolist (item items)
      (if (and (vectorp item) (aref item 4))
          (when (ngit-pathspec-item-match-p item directory) (setq excluded t))
        (if (ngit-pathspec-item-match-p item directory)
            (setq selected 'full)
          (when (and (not (eq selected 'full))
                     (or (not (vectorp item)) (not (aref item 8))
                         (ngit-pathspec-attr-match-p (aref item 8) path)))
            (let* ((pattern (if (vectorp item) (aref item 0) item))
                   (name path)
                   (prefix (if (vectorp item) (aref item 9) item))
                   (fixed (and (vectorp item)
                               (substring pattern 0 (aref item 7)))))
              (when (and fixed (aref item 3)
                         (string-prefix-p fixed (concat name "/")))
                (setq pattern (downcase pattern) name (downcase name) prefix (downcase prefix)))
              (let ((leading (concat name "/")))
                (when (and (or (not fixed) (string-prefix-p fixed directory)
                               (string-prefix-p directory fixed))
                           (or (string-prefix-p leading pattern)
                               (and (< (length prefix) (length pattern))
                                    (or (string-prefix-p prefix leading)
                                        (string-prefix-p leading prefix)))))
                  (setq selected 'partial))))))))
    (and (not excluded) selected)))

(defun ngit-pathspec-restore-expand (items candidates)
  "Select CANDIDATES and report all unmatched original ITEMS like checkout.
Once any positive matches, checkout considers all exclusions satisfied."
  (let ((seen (make-vector (length items) nil)) selected misses matched-positive)
    (dolist (path candidates)
      (let ((i 0) positives negatives)
        (dolist (item items)
          (when (ngit-pathspec-item-match-p item path)
            (if (and (vectorp item) (aref item 4))
                (push i negatives)
              (push i positives)))
          (setq i (1+ i)))
        (when positives
          (setq matched-positive t)
          (dolist (position positives) (aset seen position t))
          (unless negatives (push path selected)))))
    (let ((i 0))
      (dolist (item items)
        (unless (or (aref seen i) (and (stringp item) (string= item ""))
                    (and matched-positive (vectorp item) (aref item 4)))
          (push (concat "error: pathspec '"
                        (if (vectorp item) (aref item 6) (decode-coding-string item 'utf-8))
                        "' did not match any file(s) known to git") misses))
        (setq i (1+ i))))
    (when misses (ngit--die-with 1 "%s" (mapconcat #'identity (nreverse misses) "\n")))
    (nreverse selected)))

(defun ngit-pathspec-expand (repo items candidates &optional restore)
  "Return literal CANDIDATES selected by compiled ITEMS, validating positives."
  (if restore (ngit-pathspec-restore-expand items candidates)
  (dolist (item items)
    (unless (or (and (stringp item) (string= item ""))
                (and (vectorp item)
                     (or (aref item 4)
                         (and (not restore) (string= (aref item 0) ""))
                         ;; Add's exact-path existence fallback ignores attr
                         ;; requirements; restore validates actual matches.
                         (and (not restore) (not (aref item 2)) (not (aref item 3))
                              (ngit-wt-lstat (aref item 0)))))
                (seq-some (lambda (path) (ngit-pathspec-item-match-p item path)) candidates))
      (let ((name (if (vectorp item) (aref item 6) (decode-coding-string item 'utf-8))))
        (ngit--die "fatal: pathspec '%s' did not match any files" name))))
  (seq-filter (lambda (path) (ngit-pathspec-match-p items path)) candidates)))

(defun ngit-pathspec-write-items (repo paths &optional restore tree tracked)
  "Expand magic PATHS before add/restore writes; ordinary contracts stay literal.
TRACKED limits the expansion to index entries, as add -u does."
  (let ((items (ngit-pathspec-items repo paths)))
    (if (not (ngit-pathspec-magic-p items))
        (mapcar (lambda (path) (ngit--pathspec-item repo path)) paths)
      ;; Ordinary items need their wildcard and literal invocation prefix
      ;; information too when they enter the shared magic matcher.
      (setq items (ngit-pathspec-mixed-items repo paths items))
      (let ((candidates nil) (entries (ngit-index-entries repo)) (advised nil)
            (ngit--untracked-pathspecs (and (ngit-pathspec-attr-p items) items)))
        (dotimes (i (length entries))
          (let ((entry (aref entries i)))
            (push (if (= (aref entry 2) #o160000)
                      (concat (aref entry 0) "/") (aref entry 0)) candidates)))
        (if restore
            (when tree
              (ngit--flatten-tree repo tree ""
                                  (lambda (path mode _bin)
                                    (push (if (= mode #o160000) (concat path "/") path) candidates))))
          (ngit-wt-setup (ngit-repo-toplevel repo))
          (unless tracked
           (let ((top (file-name-as-directory (ngit-repo-toplevel repo))))
            (ngit--walk-untracked repo top (ngit--tracked-set entries) ""
                                  (ngit-ignore-global-patterns repo)
                                  (lambda (path) (push path candidates)) nil t)
            ;; Explicit existing literals must reach add's ignored-path
            ;; advisory; wildcard discovery continues to skip ignored paths.
            (dolist (item items)
              (when (and (vectorp item) (not (aref item 4))
                         (or (aref item 1) (not (ngit--glob-special-p (aref item 0) 0)))
                         (let* ((path (aref item 0)) (st (ngit-wt-lstat path))
                                (dir (or (file-name-directory path) ""))
                                (ctx (ngit--ignore-context repo dir)))
                           (and st
                                (or (cdr ctx)
                                    (ngit-excluded-p (car ctx) path (length dir)
                                                     (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)))
                                ;; Attribute requirements select leaves.  A
                                ;; directory placeholder must not turn the
                                ;; expanded result back into a recursive add.
                                (not (and (aref item 8)
                                          (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))))))
                (push (aref item 0) candidates)
                (push (aref item 0) advised))))))
        (setq candidates (sort (delete-dups candidates) #'string<))
        (let ((selected (let ((ngit-pathspec-tree-walk tree))
                          (ngit-pathspec-expand repo items candidates restore))))
          ;; An ignored path named literally does not satisfy a wildcard.
          (when advised
            (let ((others (seq-filter (lambda (path) (not (member path advised))) candidates)))
              (dolist (item items)
                (when (and (vectorp item) (not (aref item 1)) (not (aref item 4))
                           (ngit--glob-special-p (aref item 0) 0)
                           (not (seq-some (lambda (path) (ngit-pathspec-item-match-p item path))
                                          others))
                           (not (ngit-wt-lstat (aref item 0))))
                  (ngit--die "fatal: pathspec '%s' did not match any files" (aref item 6))))))
          ;; Expansion accepts an existing literal, but -u needs it tracked.
          (when tracked
            (dolist (item items)
              (unless (or (and (stringp item) (string= item ""))
                          (and (vectorp item)
                               (or (aref item 4) (string= (aref item 0) "")))
                          (seq-some (lambda (path) (ngit-pathspec-item-match-p item path)) candidates))
                (ngit--die "error: pathspec '%s' did not match any file(s) known to git"
                           (if (vectorp item) (aref item 6)
                             (decode-coding-string item 'utf-8))))))
          (let ((strip (lambda (path)
                         (if (string-suffix-p "/" path) (substring path 0 -1) path))))
            (if restore
                (setq ngit-pathspec-ordered
                      (mapcar strip (ngit-pathspec-select items candidates)))
              ;; Add matches index entries and untracked files in separate passes.
              (let ((known (make-hash-table :test 'equal)) (old nil) (new nil))
                (dotimes (i (length entries)) (puthash (aref (aref entries i) 0) t known))
                (dolist (path candidates)
                  (if (gethash (funcall strip path) known) (push path old) (push path new)))
                (setq selected
                      (sort (nconc (ngit-pathspec-select items (nreverse old))
                                   ;; The directory scan has matched these before.
                                   (ngit-pathspec-select
                                    items (seq-filter
                                           (lambda (path) (ngit-pathspec-match-p items path))
                                           (nreverse new))))
                            #'string<))))
            (mapcar strip selected)))))))

(defun ngit-pathspec-ls-tree-item (item)
  "Convert supported ls-tree magic ITEM to its literal API representation."
  (if (not (vectorp item)) item
    (let ((unsupported nil))
      (when (aref item 2) (push "'glob'" unsupported))
      (when (aref item 3) (push "'icase'" unsupported))
      (when (aref item 4) (push "'exclude' (mnemonic: '!')" unsupported))
      (when (and (> (length item) 8) (aref item 8)) (push "'attr'" unsupported))
      (when unsupported
        (ngit--die "fatal: %s: pathspec magic not supported by this command: %s"
                   (aref item 6) (mapconcat #'identity (nreverse unsupported) ", ")))
      (concat (aref item 0) (if (and (aref item 5) (not (string= (aref item 0) ""))) "/" "")))))

(provide 'ngit-pathspec)
;;; ngit-pathspec.el ends here
