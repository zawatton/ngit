;;; ngit-ls-files.el --- tree, index and work-tree listings -*- lexical-binding: t; -*-

;;; Commentary:

;; Selection uses root paths; output follows the invocation directory.

;;; Code:

(require 'ngit-status)
(require 'ngit-add)

(defvar ngit-ls-files--cmdline nil
  "Compiled -x patterns, which are checked before every ignore file.")

(defun ngit-ls-files--excluded (stack path start dirp)
  "`ngit-excluded-p' with the command line patterns put first."
  (let ((m (and ngit-ls-files--cmdline
                (ngit--compiled-match ngit-ls-files--cmdline path start dirp))))
    (if m (not (memq 'negative (aref m 1)))
      (ngit-excluded-p stack path start dirp))))

(defun ngit-ls-files--context (repo dir per-directory global)
  "Like `ngit--ignore-context' for the exclude options of ls-files.
PER-DIRECTORY names the ignore file of each directory, or is nil;
GLOBAL lists the other compiled patterns in check order."
  (let* ((top (file-name-as-directory (ngit-repo-toplevel repo)))
         (stack global)
         (start 0) (ignored nil) (sub "") own)
    (while sub
      (setq own (and per-directory
                     (ngit-read-ignore-file (concat top (decode-coding-string sub 'utf-8)
                                                    (and (> (length sub) 0) "/") per-directory)
                                            (if (string= sub "") "" (concat sub "/"))
                                            (string= per-directory ".gitignore"))))
      (when own (push (ngit-compile-ignore own) stack))
      (setq sub nil)
      (when (and (not ignored) (< start (length dir)))
        (let ((slash (ngit--byte-pos dir ?/ start)))
          (if (ngit-ls-files--excluded stack (substring dir 0 slash) start t)
              (setq ignored (substring dir 0 slash))
            (setq sub (substring dir 0 slash)))
          (setq start (1+ slash)))))
    (cons stack ignored)))

(defun ngit-ls-files--with-tree (repo entries name)
  "ENTRIES plus the paths of the tree-ish NAME that they lack."
  (require 'ngit-diff)
  (let ((hex (ngit-rev-try repo (encode-coding-string name 'utf-8))) tree add)
    (unless hex (ngit--die "fatal: tree-ish %s not found." name))
    (setq tree (ignore-errors (ngit--tree-of repo name)))
    (unless tree (ngit--die "fatal: bad tree-ish %s" name))
    (ngit--flatten-tree repo tree ""
                        (lambda (path mode bin)
                          ;; As git, only a merged entry hides the tree's.
                          (let ((old (ngit-index-lookup entries path)))
                            (unless (and old (= (aref old 3) 0))
                              (let ((entry (ngit-make-entry path bin mode (make-string 40 0))))
                                (aset entry 3 1)
                                (push entry add))))))
    (if (not add) entries
      (let ((all (append entries add nil)))
        (vconcat (sort all (lambda (a b)
                             (if (string= (aref a 0) (aref b 0)) (< (aref a 3) (aref b 3))
                               (string< (aref a 0) (aref b 0))))))))))

(defun ngit-ls-files--file-patterns (file)
  "The compiled patterns of FILE, an argument of --exclude-from."
  (unless (file-readable-p file)
    (ngit--die "fatal: cannot use %s as an exclude file" file))
  (let ((pats (ngit-read-ignore-file file "")))
    (and pats (ngit-compile-ignore pats))))

(defun ngit-ls-files--killed-p (entries path)
  "Non-nil when checking out ENTRIES would have to remove the untracked PATH."
  (let* ((path (string-remove-suffix "/" path))
         (start 0) slash (found (ngit-index-dir-p entries (concat path "/"))))
    (while (and (not found) (setq slash (string-search "/" path start)))
      (setq found (ngit-index-lookup entries (substring path 0 slash))
            start (1+ slash)))
    (and found t)))

(defun ngit-ls-files--killed-alone-p (entries path)
  "Whether --killed without --others reaches the killed PATH.
It passes over nested repositories and over directories that are
neither in the index nor in place of an index file."
  (and (not (string-suffix-p "/" path))
       (let ((parent (file-name-directory path)))
         (or (null parent)
             (ngit-index-dir-p entries parent)
             (ngit-index-lookup entries (substring parent 0 -1))))))

(defun ngit-ls-files--killed-directories (entries directory paths)
  "PATHS, where DIRECTORY names once each directory standing on a tracked file."
  (if (not directory) paths
    (let (out)
      (dolist (path paths)
        (let ((start 0) slash found)
          (while (and (not found) (setq slash (string-search "/" path start))
                      (< (1+ slash) (length path)))
            (when (ngit-index-lookup entries (substring path 0 slash))
              (setq found (substring path 0 (1+ slash))))
            (setq start (1+ slash)))
          (unless (and found (equal found (car out)))
            (push (or found path) out))))
      (nreverse out))))

(defun ngit-ls-files--resolve-undo (undo)
  "The records (PATH STAGE MODE OID) of the raw resolve-undo data UNDO."
  (let ((pos 0) (limit (length (or undo ""))) (out nil))
    (while (< pos limit)
      (let* ((nul (ngit--byte-pos undo 0 pos))
             (name (substring undo pos nul))
             (modes (make-vector 3 0)))
        (setq pos (1+ nul))
        (dotimes (i 3)
          (setq nul (ngit--byte-pos undo 0 pos))
          (aset modes i (string-to-number (substring undo pos nul) 8))
          (setq pos (1+ nul)))
        (dotimes (i 3)
          (unless (= (aref modes i) 0)
            (push (list name (1+ i) (aref modes i) (substring undo pos (+ pos ngit-hash-raw))) out)
            (setq pos (+ pos ngit-hash-raw))))))
    (nreverse out)))

(defun ngit-ls-files--debug (index entry)
  "Print the cached stat data of ENTRY, as git ls-files --debug does."
  (let ((raw (aref index 1)) (pos (aref entry 4)))
    (when pos
      (let* ((u32 (lambda (i)
                    (let ((p (+ pos i)))
                      (+ (ash (aref raw p) 24) (ash (aref raw (+ p 1)) 16)
                         (ash (aref raw (+ p 2)) 8) (aref raw (+ p 3))))))
             (at (+ pos 40 ngit-hash-raw))
             (flags (logand (+ (ash (aref raw at) 8) (aref raw (1+ at))) #xf000)))
        (when (/= (logand flags #x4000) 0)
          (setq flags (logior flags (ash (+ (ash (aref raw (+ at 2)) 8) (aref raw (+ at 3))) 16))))
        (ngit--emit (format "  ctime: %d:%d\n  mtime: %d:%d\n  dev: %d\tino: %d\n  uid: %d\tgid: %d\n  size: %d\tflags: %x\n"
                            (funcall u32 0) (funcall u32 4) (funcall u32 8) (funcall u32 12)
                            (funcall u32 16) (funcall u32 20) (funcall u32 28) (funcall u32 32)
                            (funcall u32 36) flags))))))

(defun ngit-ls-files--unmatched (items paths names)
  "Report each of the pathspecs PATHS (parsed as ITEMS) that no NAMES matched.
Return 1 when there is one, else 0."
  (let ((bad nil) (rest items))
    (dolist (path paths)
      (let ((item (car rest)))
        (setq rest (cdr rest))
        (unless (or (string-match-p "\\`:\\((?[^)]*exclude\\|[!^]\\)" path)
                    (seq-some (lambda (name) (ngit-paths-match-p (list item) name)) names))
          (ngit-native-write-stderr
           (concat "error: pathspec '" path "' did not match any file(s) known to git\n"))
          (setq bad t))))
    (if (not bad) 0
      (ngit-native-write-stderr "Did you forget to 'git add'?\n")
      1)))

(declare-function ngit-submodule-walk-index "ngit-submodule-walk" (repo path prefix))

(defun ngit-ls-files--walk (repo top entries dir stack standard ignored inherited
                                     &optional items directory noempty matching)
  "List other paths, preserving inherited exclusions and directory boundaries."
  (let* ((abs (concat top (decode-coding-string dir 'utf-8)))
         (per (if (stringp standard) standard ".gitignore"))
         (own (and standard (not inherited)
                   (ngit-read-ignore-file (concat abs per) dir (string= per ".gitignore"))))
         (stack (if own (cons (ngit-compile-ignore own) stack) stack))
         (out nil))
    (dolist (name (ngit--dir-names abs))
      (let* ((path (concat dir name)) (st (ngit-wt-lstat path))
             (dirp (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)))
             (excluded (or inherited (and (or standard stack ngit-ls-files--cmdline)
                                          (ngit-ls-files--excluded stack path (length dir) dirp))))
             (entry (and st (ngit-index-lookup entries path))))
        ;; A directory where the index has a file holds untracked paths.
        (when (and st (or (not entry) (and dirp (not directory) (/= (aref entry 2) ngit-mode-gitlink))))
          (if (not dirp)
              (when (eq (and excluded t) (and ignored t)) (push path out))
            (unless (or (and (not ignored) excluded)
                        (and items (not excluded) (not (ngit-index-dir-p entries (concat path "/")))
                             (not (ngit-pathspec-untracked-class items path))))
              (let* ((tracked (ngit-index-dir-p entries (concat path "/")))
                     (nested (ngit-wt-gitdir-lstat path))
                     (children (unless nested
                                 (ngit-ls-files--walk repo top entries (concat path "/")
                                                      stack standard ignored excluded items
                                                      directory noempty matching))))
                (cond
                 ((and (not tracked) (eq (and excluded t) (and ignored t))
                       (or nested
                           (and directory (or (not items)
                                              (eq (ngit-pathspec-untracked-class items path) 'full)))
                           (and (eq matching t) excluded)))
                  (when (or nested children (not noempty)) (push (concat path "/") out)))
                 ((and directory ignored (eq matching 'traditional) (not tracked) children
                       (not (ngit-ls-files--walk repo top entries (concat path "/") stack
                                                standard nil excluded items nil t nil)))
                  (push (concat path "/") out))
                 ((and ignored directory noempty (not matching) (not tracked) (not excluded)) nil)
                 (t (setq out (append children out))))))))))
    out))

(declare-function ngit-convert-eol-info "ngit-convert" (data))
(declare-function ngit-convert-attr-info "ngit-convert" (repo path))

(defun ngit-ls-files--eol (repo top entries path entry)
  "Emit Git's index, work-tree and attribute EOL columns for PATH."
  (let* ((st (and top (ngit-wt-lstat path)))
         (work (if (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifreg))
                   (ngit-convert-eol-info (ngit-wt-read path (aref st 2))) ""))
         (regular (and entry (= (logand (aref entry 2) #o170000) #o100000)))
         ;; Git reads the cached content by path, falling back to stage 2.
         (cached (and regular (if (= (aref entry 3) 0) entry
                                (aref (cdr (ngit-index-group
                                            entries (ngit-index-find entries path))) 2))))
         (object (and cached (ngit-read-object repo (aref cached 1))))
         (index (cond ((eq (car object) 'blob) (ngit-convert-eol-info (cdr object)))
                      (regular "none")
                      (t ""))))
    (ngit--emit (format "i/%-5s w/%-5s attr/%-17s	"
                        index work (ngit-convert-attr-info repo path)))))

(defun ngit-ls-files--stage-modified-p (repo entry filemode)
  "Compare an unmerged ENTRY independently with its work-tree path."
  (let* ((path (aref entry 0))
         (st (ngit-wt-lstat path))
         (mode (aref entry 2)))
    (or (null st)
        (let ((work-mode (ngit-wt-mode st)))
          (if (= mode ngit-mode-gitlink)
              (or (/= work-mode ngit-mode-tree)
                  (not (equal (car (ngit-submodule-state repo path (aref entry 1)))
                              (aref entry 1))))
            (or (/= (logand work-mode #o170000) (logand mode #o170000))
                (and filemode (/= work-mode mode))
                (not (equal (ngit-hash-blob (ngit-wt-content repo path st))
                            (aref entry 1)))))))))

;;;###autoload
(defun ngit-ls-files--tagged (tags entry tag index)
  "Return ENTRY, with the -t or -v letter TAG added in slot 7 when TAGS.
Under -v the letter is lower case for an assume-unchanged entry of INDEX."
  (if (not tags) entry
    (let ((pos (aref entry 4)))
      (when (and (eq tags 'valid)
                 (or (memq 'assume-unchanged (aref entry 5))
                     (and pos (>= (aref (aref index 1) (+ pos 40 ngit-hash-raw)) 128))))
        (setq tag (downcase tag))))
    (vector (aref entry 0) (aref entry 1) (aref entry 2) (aref entry 3)
            (aref entry 4) (aref entry 5) (and (> (length entry) 6) (aref entry 6))
            tag)))

(defun ngit-ls-files--name (repo entry abbrev)
  "The object name of ENTRY, cut as ABBREV, a length, t or nil, asks."
  (let ((hex (ngit-hex (aref entry 1))))
    (if (null abbrev) hex
      (ngit-abbrev repo hex (if (eq abbrev t) (ngit-default-abbrev repo) abbrev)))))

(defun ngit-ls-files--format-entry (repo spec path entry &optional abbrev)
  "Expand supported ls-files SPEC atoms for PATH and ENTRY."
  (let ((open (string-match "%(" spec)))
    (when (and open (not (string-match ")" spec (+ open 2))))
      (ngit--die-with 129 "fatal: bad ls-files format: element '%s' does not end in ')'"
                      (substring spec (1+ open)))))
  (let ((start 0) (out "") match atom value)
    (while (string-match "%\\(?:%\\|n\\|x[0-9A-Fa-f][0-9A-Fa-f]\\|([^)]+)\\|\\)" spec start)
      (setq out (concat out (substring spec start (match-beginning 0)))
            match (match-string 0 spec)
            atom (and (string-prefix-p "%(" match) (substring match 2 -1))
            start (match-end 0)
            value
            (cond ((equal match "%")
                   (ngit--die "fatal: bad ls-files format: element '%s' does not start with '('"
                              (substring spec start)))
                  ((equal match "%%") "%")
                  ((equal match "%n") "\n")
                  ((null atom) (unibyte-string (string-to-number (substring match 2) 16)))
                  ((string= atom "path") path)
                  ((string= atom "stage") (number-to-string (if entry (aref entry 3) 0)))
                  ((string= atom "objectmode") (if entry (ngit--octal6 (aref entry 2)) "000000"))
                  ((string= atom "objectname") (if (and entry (aref entry 1))
                                                     (ngit-ls-files--name repo entry abbrev)
                                                   (make-string (* 2 ngit-hash-raw) ?0)))
                  ((string= atom "objecttype") (if entry (if (= (aref entry 2) ngit-mode-gitlink) "commit" "blob") "missing"))
                  ((member atom '("objectsize" "objectsize:padded"))
                   (let* ((padded (string= atom "objectsize:padded"))
                          (mode (and entry (aref entry 2)))
                          (size (and entry (aref entry 1)
                                     (/= mode ngit-mode-gitlink)
                                     (length (cdr (ngit-read-object repo (aref entry 1)))))))
                     (if size
                         (if padded (format "%7d" size) (number-to-string size))
                       (if padded (format "%7s" "-") "-"))))
                  ((string= atom "eolinfo:index")
                   (require 'ngit-convert)
                   (let* ((regular (and entry (= (logand (aref entry 2) #o170000) #o100000)))
                          (object (and regular (ngit-read-object repo (aref entry 1)))))
                     (cond ((eq (car object) 'blob) (ngit-convert-eol-info (cdr object)))
                           (regular "none")
                           (t ""))))
                  ((string= atom "eolinfo:worktree")
                   (require 'ngit-convert)
                   (let ((st (ngit-wt-lstat path)))
                     (if (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifreg))
                         (ngit-convert-eol-info (ngit-wt-read path (aref st 2))) "")))
                  ((string= atom "eolattr")
                   (require 'ngit-convert)
                   (ngit-convert-attr-info repo path))
                  (t (ngit--die "fatal: bad ls-files format: %%(%s)" atom))))
      (setq out (concat out value)))
    (concat out (substring spec start))))

(declare-function ngit-sparse-collapse "ngit-sparse" (repo index entries))
(declare-function ngit-sparse-expanded-p "ngit-sparse" (repo index dirs))

(defun ngit-ls-files--entries (repo sparse)
  "Return the index entries to list.
Under --sparse, an index that may be sparse is collapsed in memory, as git
does on reading it, unless the work tree makes git expand it again."
  (let* ((entries (ngit-index-entries repo))
         (short (and sparse
                     (ngit-config-bool repo "index.sparse" nil)
                     (not (ngit-config-get repo "core.splitindex"))
                     (not (plist-get (ngit-index-extra (ngit-read-index repo)) :split))
                     (progn (require 'ngit-sparse)
                            (car (ngit-sparse-collapse
                                  repo (ngit-read-index repo) entries))))))
    (if (and short
             (not (ngit-sparse-expanded-p
                   repo (ngit-read-index repo)
                   (delq nil (mapcar (lambda (e)
                                       (and (= (aref e 2) ngit-mode-tree) (aref e 0)))
                                     (append short nil))))))
        short
      entries)))

(defun ngit-cmd-list-files (repo args)
  "Implement ls-files selection and invocation-relative display."
  (let ((stage nil) (unmerged nil) (modified nil) (deleted nil) (others nil)
        (eol nil) (directory nil) (noempty nil) (cached nil) (standard nil) (ignored nil) (full nil) (nul nil) (paths nil)
        (recurse nil) (tags nil) (killed nil) (undo nil) (dedup nil) (debug nil)
        (abbrev nil) (with-tree nil) (asked-cached nil) (error-unmatch nil) (cmdline nil) (sparse nil) (per-directory nil)
        (global nil) (format-spec nil))
    (when (and (member "--recurse-submodules" args) (member "--error-unmatch" args))
      (ngit--die "fatal: ls-files --recurse-submodules does not support --error-unmatch"))
    (while args
      (setq args (ngit--short-options args "ls-files""sumdociztvk" "xX" nil))
      (let ((arg (pop args)))
        (cond ((ngit--option-stop-p arg) (setq paths (append (reverse args) paths) args nil))
              ((member arg '("-s" "--stage")) (setq stage t cached t))
              ((member arg '("-u" "--unmerged")) (setq unmerged t stage t cached t))
              ((member arg '("-m" "--modified")) (setq modified t))
              ((member arg '("-d" "--deleted")) (setq deleted t))
              ((member arg '("-o" "--others")) (setq others t))
              ((member arg '("-c" "--cached")) (setq cached t asked-cached t))
              ((member arg '("-i" "--ignored")) (setq ignored t))
              ((string= arg "-t") (setq tags 'status cached (or cached stage)))
              ((string= arg "-v") (setq tags 'valid cached (or cached stage)))
              ((member arg '("--sparse" "--no-sparse"))
               (setq sparse (equal arg "--sparse")))
              ((string= arg "--eol") (setq eol t))
              ((string= arg "--no-eol") (setq eol nil))
              ((string= arg "--directory") (setq directory t))
              ((string= arg "--no-empty-directory") (setq noempty t))
              ((string= arg "--exclude-standard")
               (setq standard t per-directory ".gitignore")
               ;; Later files take precedence over earlier ones.
               (setq global (append (ngit-ignore-global-patterns repo) global)))
              ((member arg '("-k" "--killed")) (setq killed t))
              ((string= arg "--no-killed") (setq killed nil))
              ((string= arg "--no-stage") (setq stage nil))
              ((string= arg "--no-cached") (setq cached nil asked-cached nil))
              ((string= arg "--no-deleted") (setq deleted nil))
              ((string= arg "--no-modified") (setq modified nil))
              ((string= arg "--no-others") (setq others nil))
              ((string= arg "--no-ignored") (setq ignored nil))
              ((string= arg "--no-directory") (setq directory nil))
              ((string= arg "--no-unmerged") (setq unmerged nil))
              ((string= arg "--empty-directory") (setq noempty nil))
              ((string= arg "--resolve-undo") (setq undo t))
              ((string= arg "--no-resolve-undo") (setq undo nil))
              ((string= arg "--error-unmatch") (setq error-unmatch t))
              ((string= arg "--no-error-unmatch") (setq error-unmatch nil))
              ((string= arg "--deduplicate") (setq dedup t))
              ((string= arg "--no-deduplicate") (setq dedup nil))
              ((string= arg "--debug") (setq debug t))
              ((string= arg "--no-debug") (setq debug nil))
              ((string= arg "--abbrev") (setq abbrev t))
              ((string= arg "--no-abbrev") (setq abbrev nil))
              ((string-prefix-p "--abbrev=" arg)
               (setq abbrev (ngit--ls-tree-parse-abbrev (substring arg 9))))
              ((string= arg "--no-with-tree") (setq with-tree nil))
              ((string= arg "--no-exclude-per-directory") (setq per-directory nil))
              ((string-match "\\`\\(?:-\\([xX]\\)\\|--\\(exclude\\|exclude-from\\|exclude-per-directory\\|with-tree\\)\\(?:=\\|\\'\\)\\)" arg)
               (let* ((name (or (match-string 1 arg) (match-string 2 arg)))
                      (value (cond ((> (length arg) (match-end 0)) (substring arg (match-end 0)))
                                   ((string-suffix-p "=" (match-string 0 arg)) "")
                                   (args (pop args))
                                   (t (ngit--die-with
                                       129 (if (match-string 1 arg) "error: switch `%s' requires a value"
                                             "error: option `%s' requires a value")
                                       name)))))
                 (cond ((member name '("x" "exclude"))
                        (push (if (string-prefix-p "#" value) (concat "\\" value) value) cmdline))
                       ((member name '("X" "exclude-from"))
                        (let ((pats (ngit-ls-files--file-patterns value)))
                          (when pats (push pats global)))
                        (setq standard (or standard 'files)))
                       ((equal name "with-tree") (setq with-tree value))
                       (t (setq per-directory value)))))
              ((string= arg "--full-name") (setq full t))
              ((string= arg "--format")
               (unless args (ngit--die-with 129 "error: option `format' requires a value"))
               (setq format-spec (pop args)))
              ((string-prefix-p "--format=" arg) (setq format-spec (substring arg 9)))
              ((string= arg "-z") (setq nul t))
              ((string= arg "--recurse-submodules") (setq recurse t))
              ((string= arg "--no-recurse-submodules") (setq recurse nil))
              ((string-prefix-p "-" arg)
               (require 'ngit-cli-options)
               (when (and (string= arg "-x") (null args))
                 (ngit-cli-options--missing-option-value "ls-files" arg))
               (ngit-cli-options--missing-if-required "ls-files" arg args)
               (or (ngit-cli-options--option-error
                    "ls-files" arg "unsupported ls-files option %s" arg)
                   (ngit--die "unsupported ls-files option %s" arg)))
              (t (push arg paths)))))
    (when (and recurse (or others modified deleted unmerged))
      (ngit--die "fatal: ls-files --recurse-submodules unsupported mode"))
    (when (and recurse ignored)
      (ngit--die "fatal: ls-files --recurse-submodules -i is not supported"))
    ;; Git reads the wrong index for the i/ column here; do not guess.
    (when (and recurse eol)
      (ngit--die "fatal: ls-files --recurse-submodules --eol is not supported"))
    (when eol (require 'ngit-convert))
    (when (and ignored (not (or others asked-cached)))
      (ngit--die "fatal: ls-files -i must be used with either -o or -c"))
    (when (and ignored (not (or standard cmdline per-directory)))
      (ngit--die "fatal: ls-files --ignored needs some exclude pattern"))
    (when (and with-tree (or stage unmerged))
      (ngit--die "fatal: options 'ls-files --with-tree' and '-s/-u' cannot be used together"))
    (when (and recurse (or killed undo with-tree))
      (ngit--die "fatal: ls-files --recurse-submodules unsupported mode"))
    (when (and format-spec (or stage others killed tags undo dedup eol))
      (require 'ngit-cli-usage)
      (ngit--die-with 129
                      (concat "fatal: --format cannot be used with -s, -o, -k, -t, --resolve-undo, --deduplicate, --eol\n\n%s")
                      (let ((usage (ngit-cli--usage-text "ls-files")))
                        (substring usage 0 (1- (length usage))))))
    (unless (or others modified deleted unmerged killed undo) (setq cached t))
    (let* ((prefix (if (ngit-repo-toplevel repo) (ngit-paths-prefix repo) ""))
           (items (ngit-pathspec-items repo
                    (mapcar (lambda (path)
                              (when (string= path "")
                                (ngit--die "fatal: empty string is not a valid pathspec. please use . instead if you meant to match all paths"))
                              (if (or (string-prefix-p ":" path)
                                      (equal (getenv "GIT_LITERAL_PATHSPECS") "1"))
                                  path (concat ":()" path))) paths)))
           (entries (ngit-ls-files--entries repo sparse))
           (index (and tags (ngit-read-index repo)))
           (changes (and modified (ngit-wt-changes repo nil t)))
           (filemode (and modified (ngit-config-bool repo "core.filemode" t)))
           (changed (make-hash-table :test 'equal))
           (top (and (ngit-repo-toplevel repo) (file-name-as-directory (ngit-repo-toplevel repo))))
           (names nil)
           (ngit-ls-files--cmdline
            (and cmdline (ngit-compile-ignore
                          (ngit-ignore--parse
                           (concat (mapconcat #'identity (nreverse cmdline) "\n") "\n") "")))))
      (when with-tree
        (setq entries (ngit-ls-files--with-tree repo entries with-tree)))
      (when (> (length items) (length paths))
        (setq items (cons prefix (cdr items))))
      (dolist (c changes) (puthash (aref c 0) t changed))
      (when top (ngit-wt-setup top))
      (when (or others killed)
        (ngit-config-entries repo)
        (when top
          (ngit-pathspec-directory-warning repo items (and standard (not ignored))))
        (let* ((dir (if (or paths (string= prefix "")) "" (concat prefix "/")))
               (ctx (cond ((string= dir "") nil)
                          ((or per-directory global ngit-ls-files--cmdline)
                           (ngit-ls-files--context repo dir per-directory global))))
               (stack (if ctx (car ctx) global)))
          (when others
            (dolist (path (sort (ngit-ls-files--walk repo top entries dir stack per-directory ignored
                                                   (and ctx (cdr ctx))
                                                   items directory noempty) #'string<))
              (push (cons path nil) names)))
          (when killed
            (dolist (path (ngit-ls-files--killed-directories
                           entries directory
                           (seq-filter
                            (lambda (path)
                              (and (ngit-ls-files--killed-p entries path)
                                   (or others (ngit-ls-files--killed-alone-p entries path))))
                            (sort (ngit-ls-files--walk repo top entries dir stack per-directory nil
                                                       (and ctx (cdr ctx)) items)
                                  #'string<))))
              (push (cons path (and tags (vector path nil 0 0 nil nil nil ?K))) names)))))
      (let ((i 0))
        (while (< i (length entries))
          (let* ((entry (aref entries i)) (path (aref entry 0))
                 (skipped (memq 'skip-worktree (aref entry 5)))
                 (missing (and deleted (not skipped) (not (ngit-wt-lstat path))))
                 (excluded (and ignored
                                (let* ((dir (or (file-name-directory path) ""))
                                       (ctx (ngit-ls-files--context repo dir per-directory global)))
                                  (or (cdr ctx)
                                      (ngit-ls-files--excluded (car ctx) path (length dir) nil))))))
            (when (or (not ignored) excluded)
              ;; --unmerged narrows the index listing, not -m and -d.
              (when (and (or cached unmerged)
                         (or (not unmerged) (/= (aref entry 3) 0)))
                (push (cons path (ngit-ls-files--tagged
                                  tags entry (cond ((/= (aref entry 3) 0) ?M)
                                                   (skipped ?S) (t ?H))
                                  index))
                      names))
              (when missing
                (push (cons path (ngit-ls-files--tagged tags entry ?R index)) names))
              (when (and modified (not skipped)
                         (or (gethash path changed) (and with-tree (/= (aref entry 3) 0)))
                         (or (= (aref entry 3) 0)
                             (ngit-ls-files--stage-modified-p repo entry filemode)))
                (push (cons path (ngit-ls-files--tagged tags entry ?C index)) names))))
          (setq i (1+ i))))
      (when undo
        (dolist (record (ngit-ls-files--resolve-undo (aref (or index (setq index (ngit-read-index repo))) 8)))
          (push (cons (car record)
                      (vector (car record) (nth 3 record) (nth 2 record) (nth 1 record)
                              nil nil nil (and tags ?U) t))
                names)))
      (setq names (nreverse names))
      (when (and recurse
                 (seq-some (lambda (pair) (= (aref (cdr pair) 2) ngit-mode-gitlink)) names))
        (require 'ngit-submodule-walk)
        (let (expanded)
          (dolist (pair names)
            (let ((found (if (= (aref (cdr pair) 2) ngit-mode-gitlink)
                             (ngit-submodule-walk-index repo (car pair) (car pair))
                           'skip)))
              (if (eq found 'skip)
                  (push pair expanded)
                (dolist (file found)
                  (push (cons (car file) (nth 1 file)) expanded)))))
          (setq names (nreverse expanded))))
      (let (selected)
        (dolist (pair names)
          (let ((path (car pair)))
            (when (and (or items (string= prefix "") (ngit-paths-covers-p prefix path))
                       (if (and items (cdr pair) (= (aref (cdr pair) 2) ngit-mode-gitlink))
                           (ngit-pathspec-gitlink-match-p items path)
                         (ngit-paths-match-p items path)))
              (push pair selected))))
        (setq selected (nreverse selected))
        ;; As git's match_pathspec, a pathspec that has matched its path
        ;; exactly, which --error-unmatch records, shows it only once.
        (when error-unmatch
          (let* ((exact (mapcar (lambda (p) (if (string= prefix "") p (concat prefix "/" p))) paths))
                 ;; A path matched exactly is still shown again when another
                 ;; pathspec matches it too.
                 (others (make-hash-table :test 'equal))
                 (again (lambda (path)
                          (let ((rest (gethash path others 'unset)))
                            (when (eq rest 'unset)
                              (setq rest (seq-remove
                                          (lambda (p)
                                            (string= (if (string= prefix "") p (concat prefix "/" p)) path))
                                          paths))
                              (setq rest (and rest (ngit-pathspec-items repo rest)))
                              (puthash path rest others))
                            (and rest (ngit-paths-match-p rest path)))))
                 (last nil))
            (setq selected (seq-remove (lambda (pair)
                                         (prog1 (and (equal (car pair) last) (member (car pair) exact)
                                                      (not (funcall again (car pair)))
                                                      ;; Not the resolve-undo records.
                                                      (not (nthcdr 8 (append (cdr pair) nil))))
                                           (setq last (car pair))))
                                       selected))))
        ;; Git looks at -t and -s for this, not at -v.
        (when (and dedup (not (or stage (eq tags 'status))))
          (let ((last nil))
            (setq selected (seq-remove (lambda (pair)
                                         (prog1 (and (equal (car pair) last)
                                                     ;; Not the resolve-undo records.
                                                     (not (nthcdr 8 (append (cdr pair) nil))))
                                           (setq last (car pair))))
                                       selected))))
        (when (and (or debug (integerp abbrev) abbrev) (not index))
          (setq index (ngit-read-index repo)))
        (let* ((display (vconcat (mapcar (lambda (pair)
                                         (if full (car pair)
                                           (ngit-paths-relative prefix (car pair)))) selected)))
               (quoted (if nul display (ngit-quote-paths display)))
               (modes nil) (i 0))
          (dolist (pair selected)
            (let ((entry (cdr pair)))
              (when tags
                (ngit--emit (if (and entry (> (length entry) 7)) (string (aref entry 7)) "?") " "))
              (when (and entry (or (and stage (aref entry 1)) (nthcdr 8 (append entry nil))))
                (let* ((mode (aref entry 2))
                       (octal (or (cdr (assq mode modes))
                                  (let ((value (ngit--octal6 mode)))
                                    (push (cons mode value) modes) value))))
                  (ngit--emit octal " "
                              (ngit-ls-files--name repo entry abbrev)
                              (format " %d\t" (aref entry 3)))))
              (when eol (ngit-ls-files--eol repo top entries (car pair) entry))
              (if format-spec
                  (ngit--emit (ngit-ls-files--format-entry repo format-spec
                                                           (aref display i) entry abbrev)
                              (if nul (string 0) "\n"))
                (ngit--emit (aref quoted i) (if nul (string 0) "\n")))
              (when (and debug entry (aref entry 1) (not (nthcdr 8 (append entry nil))))
                (ngit-ls-files--debug index entry)))
            (setq i (1+ i))))
        (if (not error-unmatch) 0
          (ngit-ls-files--unmatched (reverse items) (reverse paths) (mapcar #'car selected)))))))

(defun ngit--ls-tree-object-size (repo mode hex)
  ;; `expand_objectsize' in builtin/ls-tree.c resolves the stored object size.
  "Return the object payload size for MODE and HEX, or nil for a gitlink."
  (unless (string= mode "160000")
    (length (cdr (ngit-read-object repo (ngit-unhex hex))))))

(defun ngit--ls-tree-format-size (repo type hex padded)
  ;; `expand_objectsize' uses '-' for non-blobs; `show_tree_long' uses BAD
  ;; when a blob's object data cannot be read.
  "Return generic ls-tree size text for TYPE and HEX, padded when PADDED."
  (if (not (string= type "blob"))
      (if padded (format "%7s" "-") "-")
    (let ((size (condition-case nil
                    (ngit--ls-tree-object-size repo "100644" hex)
                  (error (ngit--die "fatal: could not get object info about '%s'" hex)))))
      (if padded (format "%7d" size) (number-to-string size)))))

(defun ngit--ls-tree-format-value (repo format atom mode type hex full-hex path zero)
  "Return the formatted value of ls-tree ATOM for one entry."
  (cond
   ((string= atom "objectmode") (concat (make-string (max 0 (- 6 (length mode))) ?0) mode))
   ((string= atom "objecttype") type)
   ((string= atom "objectname") hex)
   ((string= atom "objectsize") (ngit--ls-tree-format-size repo type full-hex nil))
   ((string= atom "objectsize:padded")
    (if (and (string= format "%(objectmode) %(objecttype) %(objectname) %(objectsize:padded)%x09%(path)")
             (not (string= type "blob")))
        (format "%7s" "-")
      (condition-case nil
          (ngit--ls-tree-format-size repo type full-hex t)
        (ngit-fatal
         (if (string= format "%(objectmode) %(objecttype) %(objectname) %(objectsize:padded)%x09%(path)")
             (format "%7s" "BAD")
           (signal 'ngit-fatal (list (format "fatal: could not get object info about '%s'" full-hex))))))))
   ((string= atom "path")
    (if (and zero (member format '("%(path)"
                                   "%(objectmode) %(objecttype) %(objectname)%x09%(path)"
                                   "%(objectmode) %(objecttype) %(objectname) %(objectsize:padded)%x09%(path)")))
        path
      (ngit-quote-path path)))
   (t (ngit--die "fatal: bad ls-tree format: %%(%s)" atom))))

(defun ngit--ls-tree-format (repo format mode type hex full-hex path zero)
  ;; `strbuf_expand_literal' and `strbuf_expand_bad_format' define these escapes
  ;; and diagnostics; `cmd_ls_tree' dispatches canonical formats specially.
  "Expand ls-tree FORMAT for one entry, following builtin/ls-tree.c.
PATH is raw; generic format paths use Git quoting, except recognized -z
fast paths, which use raw bytes."
  (let ((i 0) (n (length format)) (pieces nil))
    (while (< i n)
      (let ((percent (string-match "%" format i)))
        (if (null percent)
            (progn (push (substring format i) pieces) (setq i n))
          (when (> percent i) (push (substring format i percent) pieces))
          (setq i (1+ percent))
          (when (>= i n) (ngit--die "fatal: bad ls-tree format: element '%s' does not start with '('" ""))
          (let ((c (aref format i)))
            (cond
             ((= c ?%) (push "%" pieces) (setq i (1+ i)))
             ((= c ?n) (push "\n" pieces) (setq i (1+ i)))
             ((= c ?x)
              (if (and (<= (+ i 2) (1- n))
                       (string-match-p "\\`[[:xdigit:]][[:xdigit:]]\\'" (substring format (1+ i) (+ i 3))))
                  (progn
                    (push (unibyte-string (string-to-number (substring format (1+ i) (+ i 3)) 16)) pieces)
                    (setq i (+ i 3)))
                (ngit--die "fatal: bad ls-tree format: element '%s' does not start with '('" (substring format i))))
             ((= c ?\()
              (let ((end (string-match ")" format i)))
                (unless end
                  (ngit--die "fatal: bad ls-tree format: element '%s' does not end in ')'" (substring format i)))
                (push (ngit--ls-tree-format-value repo format (substring format (1+ i) end)
                                                 mode type hex full-hex path zero)
                      pieces)
                (setq i (1+ end))))
             (t (ngit--die "fatal: bad ls-tree format: element '%s' does not start with '('" (substring format i))))))))
    (apply #'concat (nreverse pieces))))

(defun ngit--ls-tree-emit (repo hex prefix items display-prefix recursive show-trees name-only zero
                                directories long abbrev object-only format)
  ;; `show_tree_common' filters blobs for -d; `cmd_ls_tree' implies -t for -dr.
  "Emit literal ITEMS from HEX, following builtin/ls-tree.c's tree printers.
The -z name-only path follows show_tree_name_only; paths stay raw bytes."
  (dolist (entry (ngit-parse-tree (cdr (ngit-read-object repo (ngit-unhex hex)))))
    (let* ((mode (nth 0 entry))
           (type (ngit-mode-type mode))
           (path (concat prefix (nth 1 entry)))
           (ehex (ngit-hex (nth 2 entry)))
           (display-hex (if (< abbrev ngit-hash-hex) (ngit-abbrev repo ehex abbrev) ehex))
           (selected (ngit-paths-match-p items (if (string= mode "160000") (concat path "/") path)))
           (ancestor (seq-some (lambda (item) (string-prefix-p (concat path "/") item)) items))
           (tree (string= type "tree"))
           (descend (and tree (or ancestor (and recursive selected)))))
      (when (and (or (and selected (not descend))
                     (and tree show-trees (or selected ancestor)))
                 (or (not directories) (not (string= type "blob"))))
        (let ((display (ngit-paths-relative display-prefix path)))
          (cond
           (object-only
            (ngit--emit display-hex (if zero "\0" "\n")))
           (format
            (ngit--emit (ngit--ls-tree-format repo format mode type display-hex ehex display zero)
                        (if zero "\0" "\n")))
           (long
            (let ((size (and (string= type "blob")
                             (condition-case nil
                                 (ngit--ls-tree-object-size repo mode ehex)
                               (error 'bad))))
                  (size-text nil))
              (setq size-text (if (eq size 'bad) "    BAD"
                                (if size (format "%7d" size) "      -")))
              (ngit--emit (concat (make-string (max 0 (- 6 (length mode))) ?0) mode " " type " "
                                  display-hex " "
                                  size-text "\t"
                                  (if zero display (ngit-quote-path display)) (if zero "\0" "\n")))))
           (zero
            (ngit--emit (if name-only (concat display "\0")
                          (ngit--tree-line-zero mode type
                                                display-hex display))))
           (t
            (ngit--emit (if name-only (concat (ngit-quote-path display) "\n")
                          (ngit--tree-line mode type
                                          display-hex display)))))))
      (when descend
        (ngit--ls-tree-emit repo ehex (concat path "/") items display-prefix
                            recursive show-trees name-only zero directories long abbrev object-only format)))))

(defconst ngit--ls-tree-format-usage
  (concat "usage: git ls-tree [<options>] <tree-ish> [<path>...]\n\n"
          "    -d                    only show trees\n"
          "    -r                    recurse into subtrees\n"
          "    -t                    show trees when recursing\n"
          "    -z                    terminate entries with NUL byte\n"
          "    -l, --long            include object size\n"
          "    --name-only           list only filenames\n"
          "    --name-status         list only filenames\n"
          "    --object-only         list only objects\n"
          "    --[no-]full-name      use full path names\n"
          "    --[no-]full-tree      list entire tree; not just current directory (implies --full-name)\n"
          "    --format <format>     format to use for the output\n"
          "    --[no-]abbrev[=<n>]   use <n> digits to display object names\n"))

(defun ngit--ls-tree-record-output-mode (seen mode spelling)
  "Record MODE with SPELLING in output-mode order, rejecting conflicts.
Git's `cmd_ls_tree' checks conflicts as options are parsed; retain the spelling
that caused each mode so diagnostics match the user's option order."
  (let ((prior
         (seq-find (lambda (entry)
                     (not (eq mode (car entry))))
                   seen)))
    (when (and prior (not (eq mode 'format)) (not (eq (car prior) 'format)))
      (ngit--die-with 129 "error: options '%s' and '%s' cannot be used together"
                      spelling (cdr prior)))
    (if (seq-find (lambda (entry) (and (eq mode (car entry))
                                        (string= spelling (cdr entry)))) seen)
        seen
      (append seen (list (cons mode spelling))))))

;; `parse_opt_abbrev_cb' in parse-options-cb.c clamps explicit lengths to
;; Git's full hash width and minimum abbreviation size.
(defun ngit--ls-tree-parse-abbrev (value)
  "Parse an explicit --abbrev VALUE as parse-options-cb.c does."
  (unless (string-match-p "\\`[ \t\n\r\f\v]*[+-]?[0-9]+\\'" value)
    (ngit--die-with 129 "error: option `abbrev' expects a numerical value"))
  (let ((number (string-to-number value)))
    (cond ((= number 0) ngit-hash-hex) ((> number ngit-hash-hex) ngit-hash-hex) ((< number 4) 4) (t number))))

(defun ngit--ls-tree-object-candidate (repo oid)
  "Format Git's ambiguous-name hint for OID in REPO, as show_ambiguous_object."
  (let* ((object (ngit-read-object repo (ngit-unhex oid)))
         (type (car object))
         (parsed (and (memq type '(commit tag)) (ngit-parse-commit (cdr object))))
         (detail
          (pcase type
            ('commit
             (require 'ngit-log)
             (let ((author (ngit--split-ident (ngit-header parsed "author"))))
               (format "%s - %s"
                       (ngit-show-date (nth 1 author) (nth 2 author) '(short))
                       (ngit--subject (or (plist-get parsed :message) "")))))
            ('tag
             (require 'ngit-log)
             (let ((tagger (ngit--split-ident (ngit-header parsed "tagger"))))
               (format "%s - %s"
                       (ngit-show-date (nth 1 tagger) "+0000" '(short))
                       (or (ngit-header parsed "tag") ""))))
            (_ nil))))
    (format "hint:   %s %s%s"
            (ngit-abbrev repo oid) type
            (if detail (concat " " detail) ""))))

(defun ngit-ls-tree-run (repo args)
  "Parse Git-compatible `ls-tree' options and emit the selected tree entries."
  (let ((recursive nil) (show-trees nil) (name-only nil) (zero nil) (rev nil)
        (full-name nil) (full-tree nil) (paths nil) (literal nil)
        (directories nil) (long nil) (abbrev nil) (object-only nil) (format nil)
        (output-modes nil))
    (while args
      (unless literal
        (setq args (ngit--short-options args "ls-tree" "rtzdl" "" nil)))
      (let ((a (pop args)))
        (cond (literal (if rev (push a paths) (setq rev a)))
              ((ngit--option-stop-p a) (setq literal t))
              ((string= a "-z") (setq zero t))
              ((string= a "-r") (setq recursive t))
              ((string= a "-t") (setq show-trees t))
              ((string= a "-d") (setq directories t))
              ((string= a "-l")
               (setq output-modes (ngit--ls-tree-record-output-mode output-modes 'long "-l")
                     long t))
              ((string= a "--long")
               (setq output-modes (ngit--ls-tree-record-output-mode output-modes 'long "--long")
                     long t))
              ((string= a "--object-only")
               (setq output-modes (ngit--ls-tree-record-output-mode output-modes 'object-only "--object-only")
                     object-only t))
              ((string= a "--abbrev") (setq abbrev (ngit-default-abbrev repo)))
              ((string-prefix-p "--abbrev=" a)
               (setq abbrev (ngit--ls-tree-parse-abbrev (substring a 9))))
              ((string-prefix-p "--format=" a)
               (setq format (substring a 9)))
              ((string= a "--format")
               (setq format (or (pop args) (ngit--die-with 129 "error: option `format' requires a value"))))
              ((member a '("--name-only" "--name-status"))
               (setq output-modes (ngit--ls-tree-record-output-mode
                                   output-modes (if (string= a "--name-only") 'name-only 'name-status) a)
                     name-only t))
              ((string= a "--full-name") (setq full-name t))
              ((string= a "--full-tree") (setq full-tree t full-name t))
              ((and (not (string= a "-")) (string-prefix-p "-" a))
               (require 'ngit-cli-options)
               (cond
                ((and (string-match-p "=" a)
                      (ngit-cli-options--known-option-p "ls-tree" a))
                 (ngit--option-error "ls-tree" a "unsupported ls-tree option %s" a))
                ((ngit-cli-options--known-option-p "ls-tree" a)
                 (ngit--die "unsupported ls-tree option %s" a))
                ((and (= (length a) 2) (= (aref a 0) ?-))
                 (ngit--option-error "ls-tree" a "error: unknown switch `%c'" (aref a 1)))
                (t
                 (ngit--option-error "ls-tree" a "error: unknown option `%s'"
                                     (if (string-prefix-p "--" a) (substring a 2) a)))))
              ((null rev) (setq rev a))
              (t (push a paths)))))
    (when (and format (or long object-only name-only))
      (ngit--die-with 129 "fatal: --format can't be combined with other format-altering options\n\n%s"
                      ngit--ls-tree-format-usage))
    (unless rev (ngit--die "usage: git ls-tree [<options>] <tree-ish>"))
    (unless abbrev (setq abbrev ngit-hash-hex))
    (when (and directories recursive) (setq show-trees t))
    (let* ((invocation-prefix (ngit-paths-prefix repo))
           ;; `cmd_ls_tree' resolves the argument before pathspecs, then
           ;; `parse_tree_indirect' rejects non-tree objects after parsing.
           (hex (condition-case err
                    (ngit-rev-parse repo rev)
                  (ngit-rev-unknown-name
                   (ngit--die-with 128 "fatal: Not a valid object name %s" rev))
                  (error
                   (let ((message (error-message-string err)))
                     (cond
                      ((string-match "\\`error: short object ID \\(.*\\) is ambiguous\\'" message)
                       (let* ((prefix (match-string 1 message))
                              ;; sort_ambiguous in object-name.c groups tag, commit, tree, blob.
                              (type-order '((tag . 0) (commit . 1) (tree . 2) (blob . 3)))
                              (hits (sort
                                     (ngit-find-prefix repo prefix)
                                     (lambda (left right)
                                       (let* ((left-type (ngit--object-type repo left))
                                              (right-type (ngit--object-type repo right))
                                              (left-order (or (cdr (assq left-type type-order)) 9))
                                              (right-order (or (cdr (assq right-type type-order)) 9)))
                                         (if (= left-order right-order)
                                             (string< left right)
                                           (< left-order right-order))))))
                              (candidates
                               (mapconcat (lambda (oid)
                                            (ngit--ls-tree-object-candidate repo oid))
                                          hits "\n")))
                         (ngit--die-with
                          128 "error: short object ID %s is ambiguous\nhint: The candidates are:\n%s\nfatal: Not a valid object name %s"
                          prefix candidates rev)))
                      ((or (string-match-p "\\`fatal: ambiguous argument .*unknown revision or path" message)
                           (string-prefix-p "fatal: path " message))
                       (ngit--die-with 128 "fatal: Not a valid object name %s" rev))
                      (t (signal (car err) (cdr err))))))))
           (ngit--invocation-directory
            (if full-tree (file-name-as-directory (ngit-repo-toplevel repo))
              ngit--invocation-directory))
           (items (if paths
                      (mapcar (lambda (path)
                                (let ((item (ngit-pathspec-ls-tree-item
                                             (or (ngit-pathspec-compile repo path)
                                                 (car (ngit-paths-items repo (list path)))))))
                                  ;; Dot components request directory contents, like a trailing slash.
                                  (if (and (not (string= item ""))
                                           (not (string-suffix-p "/" item))
                                           (member (car (last (split-string path "/" t))) '("." "..")))
                                      (concat item "/") item)))
                              (nreverse paths))
                    (list (if (or full-tree (string= invocation-prefix "")) ""
                            (concat invocation-prefix "/"))))))
      (let ((tree (condition-case nil
                       (ngit-peel repo hex 'tree)
                     (error (ngit--die-with 128 "fatal: not a tree object")))))
        (ngit--ls-tree-emit repo tree "" items
                          (if full-name "" invocation-prefix) recursive show-trees name-only zero
                          directories long abbrev object-only format)))
    0))

(provide 'ngit-ls-files)
;;; ngit-ls-files.el ends here
