;;; ngit-store.el --- repository discovery and object store -*- lexical-binding: t; -*-

;;; Commentary:

;; Read-only access to a git repository: locating the git directory
;; (including linked worktrees), loose objects, pack index v2 lookup,
;; pack entries with OFS_DELTA/REF_DELTA resolution, and parsing of
;; commit/tree/tag objects.  Object names are passed around as 20-byte
;; unibyte strings ("bin") internally and 40-char hex at the edges.

;;; Code:

(require 'ngit-native)

(defvar ngit--bare-option nil
  "Non-nil while `--bare' setup defaults are active for this invocation.")
(defvar ngit--exec-path-option nil
  "The resolved explicit `--exec-path=DIR' value for this invocation.")

;;;; Byte helpers

(defconst ngit--hex-table
  (let ((v (make-vector 256 nil)) (i 0))
    (while (< i 256)
      (aset v i (string (aref "0123456789abcdef" (ash i -4))
                        (aref "0123456789abcdef" (logand i 15))))
      (setq i (1+ i)))
    v))

(defun ngit-hex (bin)
  "Return the lowercase hex form of unibyte string BIN.
Per-call overhead dominates in NeLisp, so 20-byte names are unrolled."
  (let ((tb ngit--hex-table))
    (if (= (length bin) 20)
        (concat (aref tb (aref bin 0)) (aref tb (aref bin 1)) (aref tb (aref bin 2))
                (aref tb (aref bin 3)) (aref tb (aref bin 4)) (aref tb (aref bin 5))
                (aref tb (aref bin 6)) (aref tb (aref bin 7)) (aref tb (aref bin 8))
                (aref tb (aref bin 9)) (aref tb (aref bin 10)) (aref tb (aref bin 11))
                (aref tb (aref bin 12)) (aref tb (aref bin 13)) (aref tb (aref bin 14))
                (aref tb (aref bin 15)) (aref tb (aref bin 16)) (aref tb (aref bin 17))
                (aref tb (aref bin 18)) (aref tb (aref bin 19)))
      (mapconcat (lambda (b) (aref tb b)) bin ""))))

(defconst ngit--ascii-needles
  (let ((v (make-vector 128 nil)) (i 0))
    (while (< i 128) (aset v i (unibyte-string i)) (setq i (1+ i)))
    v)
  "One-byte search strings for `ngit--byte-pos', indexed by byte.")

(defun ngit--byte-pos (s byte start)
  "Return the first index >= START of BYTE in S, or nil.
ASCII bytes use the native `string-search'; other bytes keep an `aref'
loop, which also matches raw-byte characters of multibyte strings."
  (if (< byte 128)
      (and (< start (length s))
           (string-search (aref ngit--ascii-needles byte) s start))
    (let ((n (length s)) (i start))
      (while (and (< i n) (/= (aref s i) byte))
        (setq i (1+ i)))
      (and (< i n) i))))

(defconst ngit--nibbles
  (let ((v (make-vector 128 0)) (i 0))
    (while (< i 10) (aset v (+ ?0 i) i) (setq i (1+ i)))
    (setq i 0)
    (while (< i 6) (aset v (+ ?a i) (+ 10 i)) (aset v (+ ?A i) (+ 10 i)) (setq i (1+ i)))
    v)
  "Value of each hex digit character.")

(defmacro ngit--unhex-40 (hex tb)
  "Unrolled conversion of the 40-character HEX using nibble table TB."
  `(unibyte-string
    ,@(let (forms (i 0))
        (while (< i 40)
          (push `(+ (* 16 (aref ,tb (aref ,hex ,i))) (aref ,tb (aref ,hex ,(1+ i)))) forms)
          (setq i (+ i 2)))
        (nreverse forms))))

(defun ngit-unhex (hex)
  "Return the unibyte string for the even-length HEX string.
Per-call overhead dominates in NeLisp, so 40-digit names are unrolled.
The result is a `concat' copy: NeLisp byte code reads a string made by
`unibyte-string' about three times slower with `aref' and
`compare-strings' (like a `ptr-read-bytes' string), and names are
compared against pack tables many times.  The copy costs 0.2 us; it
takes `log --format=%h' on 49 packs from 1.8 to 1.1 s."
  (let ((tb ngit--nibbles))
    (concat
     (if (= (length hex) 40)
         (ngit--unhex-40 hex tb)
       (let ((bytes nil) (i 0) (n (length hex)))
         (while (< i n)
           (push (+ (* 16 (aref tb (aref hex i))) (aref tb (aref hex (1+ i)))) bytes)
           (setq i (+ i 2)))
         (apply #'unibyte-string (nreverse bytes)))))))

(defun ngit-hex-p (s &optional len)
  "Non-nil when S is a lowercase/uppercase hex string (of LEN chars)."
  (and (stringp s)
       (or (null len) (= (length s) len))
       (> (length s) 0)
       (let ((case-fold-search nil))
         (string-match-p "\\`[0-9a-fA-F]+\\'" s))))

;; NeLisp runs `+' and `*' as byte-code operations but `ash', `logior' and
;; `logand' as ordinary function calls, about 0.3 and 0.1 us each against
;; 0.05 us, so hot decoding avoids the bit operations.
(defun ngit--be32 (s pos)
  (+ (* (aref s pos) 16777216) (* (aref s (+ pos 1)) 65536)
     (* (aref s (+ pos 2)) 256) (aref s (+ pos 3))))

(defun ngit--read-file (path)
  "Return the contents of PATH as a unibyte string."
  ;; A regular non-empty file is read with pread(2): ~15 us against
  ;; ~150 us for a temporary buffer in NeLisp.  Everything else (missing
  ;; files, directories, symbolic links, empty or special files) takes the
  ;; buffer path, which also signals the usual errors.
  (let* ((attrs (and (fboundp 'ngit-native-read-file) (file-attributes path)))
         (size (and attrs (null (file-attribute-type attrs)) (file-attribute-size attrs))))
    (if (and size (> size 0))
        (ngit-native-read-file path size)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally path)
        (buffer-string)))))

(defun ngit--trim-eol (s)
  (if (string-match "[\r\n]+\\'" s) (substring s 0 (match-beginning 0)) s))

;;;; Repository

;; A repo is a vector [GITDIR COMMONDIR TOPLEVEL PACKS PACKED-REFS - INDEX
;; ATTR-CACHE].

(defun ngit-repo-gitdir (repo) (aref repo 0))
(defun ngit-repo-commondir (repo) (aref repo 1))
(defun ngit-repo-toplevel (repo) (aref repo 2))

(defun ngit-repo-invocation-inside-worktree-p (repo)
  "Whether the invocation directory is inside REPO's selected work tree."
  (let ((top (ngit-repo-toplevel repo))
        (cwd (file-name-as-directory
              (expand-file-name (or (and (boundp 'ngit--invocation-directory)
                                         ngit--invocation-directory)
                                    default-directory)))))
    (and top
         (string-prefix-p
          (file-name-as-directory (file-truename top))
          (file-name-as-directory (file-truename cwd))))))

(defun ngit--gitdir-from-file (file dir)
  (let ((line (ngit--trim-eol (ngit--read-file file))))
    (unless (string-prefix-p "gitdir: " line)
      (error "ngit: invalid gitfile format: %s" file))
    (ngit--discovery-expand
     ;; Decode, or the bytes would not mix with a non-ASCII DIR.
     (decode-coding-string (substring line 8) 'utf-8) dir)))

(autoload 'ngit--other-repo-environment "ngit-setup-cold")

(defmacro ngit-with-other-repo (&rest body)
  "Evaluate BODY without the invocation repository's environment."
  (declare (indent 0) (debug t))
  `(ngit-hash-preserve
     (let ((process-environment (ngit--other-repo-environment t))
           (ngit--bare-option nil))
       ,@body)))

(defvar ngit-command-name nil
  "The command being run, to refuse those not ready for SHA-256.")

(defconst ngit-sha256-commands
  '("init" "init-db" "hash-object" "cat-file" "rev-parse" "add" "stage" "commit" "status" "log"
    "show" "diff" "ls-files" "ls-tree" "write-tree" "commit-tree" "update-ref"
    "symbolic-ref" "show-ref" "for-each-ref" "rev-list" "fast-export" "fast-import" "branch" "tag" "config"
    "checkout" "switch" "restore" "reset" "rm" "mv" "clean" "merge" "merge-base"
    "cherry-pick" "revert" "rebase" "stash" "notes" "describe" "blame" "annotate" "grep"
    "mktag" "mktree" "update-index" "read-tree" "apply" "diff-tree" "diff-index"
    "diff-files" "reflog" "name-rev" "shortlog" "format-patch" "am"
    "gc" "repack" "pack-refs" "pack-objects" "index-pack" "verify-pack" "fsck" "fsck-objects"
    "count-objects" "prune" "worktree" "submodule" "clone" "fetch" "push" "pull"
    "credential" "ls-remote" "remote" "daemon" "upload-pack" "upload-archive" "receive-pack" "send-pack" "fetch-pack"
    "http-backend" "http-fetch" "bundle" "archive" "bisect"
    "rerere" "check-attr" "check-ignore" "checkout-index" "check-ref-format" "var"
    "stripspace" "interpret-trailers" "merge-file" "merge-tree" "merge-resolve"
    "fmt-merge-msg" "merge-index" "merge-ours" "merge-recursive" "merge-octopus" "merge-subtree"
    "merge-recursive-ours" "merge-recursive-theirs" "merge-one-file" "unpack-file"
    "version" "sparse-checkout" "test-cat-all" "whatchanged" "cherry"
    "verify-commit" "verify-tag"
    "show-branch" "column" "check-mailmap" "for-each-repo" "hook"
    "request-pull" "help" "refs" "bugreport" "diagnose" "replace" "replay"
    "difftool" "mergetool" "subtree" "filter-branch" "instaweb"
    "quiltimport" "patch-id" "get-tar-commit-id" "range-diff"
    "show-index" "unpack-objects" "prune-packed"
    "pack-redundant" "update-server-info" "commit-graph"
    "multi-pack-index" "maintenance")
  "Commands that handle every file format of a SHA-256 repository.")

(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-init--repository-format "ngit-init" (dir &optional repo))

(defun ngit--discovery-format (repo format &optional storage)
  "Select the object format of REPO, whose config names FORMAT or nil.
STORAGE is the configured ref storage format or nil."
  (if (and (null format) (member storage '(nil "files")))
      (ngit-hash-use "sha1")
    (require 'ngit-init)
    (let ((problem (ngit-init--repository-format (ngit-repo-commondir repo) repo)))
      (when problem (ngit--die "fatal: %s" problem)))
    (ngit-hash-use (or format "sha1"))
    (when (and (= ngit-hash-raw 32)
               (not (member ngit-command-name ngit-sha256-commands)))
      (ngit--die "ngit: %s is not supported in a SHA-256 repository"
                 (or ngit-command-name "this operation")))))

(autoload 'ngit--setup-path "ngit-setup-cold")

(defun ngit--common-directory (gitdir &optional cwd)
  (let ((override (and cwd (getenv "GIT_COMMON_DIR")))
        (file (expand-file-name "commondir" gitdir)))
    (cond
     (override (file-name-as-directory (ngit--setup-path override cwd)))
     ((file-exists-p file)
      (file-name-as-directory (expand-file-name (ngit--trim-eol (ngit--read-file file)) gitdir)))
     (t gitdir))))

(defun ngit--make-repo (gitdir toplevel)
  (vector gitdir (ngit--common-directory gitdir) toplevel nil nil nil nil nil))

(declare-function ngit-setup--read-worktree-config "ngit-setup-cold" (repo bare worktree))

(defun ngit--discovery-settings (repo)
  "Read core.bare and core.worktree from REPO's repository format."
  (require 'ngit-config)
  (ngit--config-startup repo)
  (let (version worktree-config bare worktree format storage)
    (dolist (entry ngit--config-startup-entries)
      (let ((key (car entry)))
        (cond
         ((string= key "core.bare") (setq bare (cdr entry)))
         ((string= key "core.worktree") (setq worktree (cdr entry)))
         ((string= key "core.repositoryformatversion") (setq version (cdr entry)))
         ((string= key "extensions.objectformat") (setq format (cdr entry)))
         ((string= key "extensions.refstorage") (setq storage (cdr entry)))
         ((string= key "extensions.worktreeconfig")
          (setq worktree-config (ngit--config-boolean-value
                                 (cdr entry) "extensions.worktreeconfig"))))))
    (ngit--discovery-format repo format storage)
    (cond
     ((or (null version) (< (string-to-number version) 0))
      (setq bare nil worktree nil))
     (worktree-config
      (require 'ngit-setup-cold)
      (let ((settings (ngit-setup--read-worktree-config repo bare worktree)))
        (setq bare (car settings) worktree (cdr settings))))
     ((or (getenv "GIT_COMMON_DIR")
          (not (equal (ngit-repo-gitdir repo) (ngit-repo-commondir repo))))
      (setq bare nil worktree nil)))
    (cons (if bare (if (ngit--config-boolean-value bare "core.bare") t 'non-bare)
            (and ngit--bare-option t))
          worktree)))

(declare-function ngit-setup--warn-bogus-worktree "ngit-setup-cold" ())
(declare-function ngit-setup--die-worktree "ngit-setup-cold" (bogus))

(defun ngit-require-worktree (repo)
  (unless (ngit-repo-toplevel repo)
    (require 'ngit-setup-cold)
    (ngit-setup--die-worktree (> (length repo) 8))))

(defun ngit--discovery-expand (path base)
  "Expand PATH relative to BASE without interpreting a leading tilde."
  (file-name-as-directory
   (expand-file-name (if (file-name-absolute-p path) path (concat "./" path)) base)))

(autoload 'ngit--discovery-worktree-path "ngit-setup-cold")

(defun ngit--discovery-bool (repo _key default)
  (let ((bare (car (ngit--discovery-settings repo))))
    (if bare (eq bare t) default)))

(defun ngit--select-worktree (repo cwd default-tree implicit)
  "Apply setup.c's work-tree selection to REPO."
  (let* ((environment (getenv "GIT_WORK_TREE"))
         (settings (ngit--discovery-settings repo))
         (bare (eq (car settings) t))
         (configured (cdr settings)))
    (cond
     (environment
      (when (string= environment "")
        (error "fatal: The empty string is not a valid path"))
      (aset repo 2 (ngit--discovery-worktree-path environment cwd)))
     (bare
      (when configured
        (require 'ngit-setup-cold)
        (ngit-setup--warn-bogus-worktree)
        (setq repo (vconcat repo [t])))
      (aset repo 2 nil))
     ((stringp configured)
      (aset repo 2 (ngit--discovery-worktree-path configured (ngit-repo-gitdir repo))))
     ((and implicit
           (let ((value (getenv "GIT_IMPLICIT_WORK_TREE")))
             (or (null value)
                 (ngit--config-boolean-value value "GIT_IMPLICIT_WORK_TREE" t))))
      (aset repo 2 cwd))
     (t (aset repo 2 default-tree)))
    repo))

(declare-function ngit-setup--check-ownership "ngit-setup-cold"
                  (test uid gitfile worktree gitdir))

(declare-function syscall-direct nil (number a b c d e f))

(defun ngit--path-owner-p (path uid)
  (let ((owner (nth 2 (file-attributes (directory-file-name path) 'integer))))
    (or (eql owner uid)
        (and (eql uid 0) owner
             (let ((sudo (getenv "SUDO_UID")))
               (and sudo (string-match-p "\\`[0-9]+\\'" sudo)
                    (= owner (string-to-number sudo))))))))

(defun ngit--setup-repo (gitdir cwd tree implicit)
  (let* ((repo (vector gitdir (ngit--common-directory gitdir cwd) tree nil nil nil nil nil))
         (repo (ngit--select-worktree repo cwd tree implicit))
         (objects (getenv "GIT_OBJECT_DIRECTORY")))
    (when objects
      (aset repo 5 (file-name-as-directory
                    (ngit--setup-path objects (or (and (ngit-repo-invocation-inside-worktree-p repo)
                                                       (ngit-repo-toplevel repo))
                                                  cwd)))))
    repo))

(defun ngit--discovered-repo (gitdir cwd &optional default-tree gitfile)
  (let ((test (getenv "GIT_TEST_ASSUME_DIFFERENT_OWNER"))
        ;; Linux x86-64 geteuid(2).
        (uid (unless (ngit-windows-p) (syscall-direct 107 0 0 0 0 0 0))))
    (unless (or (and (not uid) (not test))
                (and (not test)
                     (or (null gitfile) (ngit--path-owner-p gitfile uid))
                     (or (null default-tree) (ngit--path-owner-p default-tree uid))
                     (ngit--path-owner-p gitdir uid)))
      (require 'ngit-setup-cold)
      (ngit-setup--check-ownership test uid gitfile default-tree gitdir)))
  (ngit--setup-repo gitdir cwd default-tree nil))

(defun ngit--git-directory-p (dir &optional cwd)
  "Check for HEAD, objects and refs as in setup.c's is_git_directory."
  (let ((common (ngit--common-directory dir cwd))
        (objects (and cwd (getenv "GIT_OBJECT_DIRECTORY"))))
    (and (or (file-exists-p (expand-file-name "HEAD" dir))
             (file-symlink-p (expand-file-name "HEAD" dir)))
         (file-directory-p (if (and objects (not (string= objects "")))
                               (ngit--setup-path objects cwd)
                             (expand-file-name "objects" common)))
         (file-directory-p (expand-file-name "refs" common)))))

(declare-function ngit-setup--explicit "ngit-setup-cold" (env cwd))
(declare-function ngit-setup--ceiling "ngit-setup-cold" (value cwd))
(declare-function ngit-setup--across-filesystems-p "ngit-setup-cold" (value))
(declare-function ngit-setup--mount-boundary "ngit-setup-cold" (parent))

(defun ngit-discover (&optional dir)
  "Return the repository containing DIR (default `default-directory').
Honors GIT_DIR.  Signals an error outside a repository."
  (let* ((cwd (file-name-as-directory (expand-file-name (or dir default-directory))))
         (env (getenv "GIT_DIR")))
    (if env
        (progn
          (require 'ngit-setup-cold)
          (ngit-setup--explicit env cwd))
      (let* ((d cwd) (found nil) (device nil)
             (ceiling (getenv "GIT_CEILING_DIRECTORIES"))
             (ceiling (when ceiling
                        (require 'ngit-setup-cold)
                        (ngit-setup--ceiling ceiling cwd)))
             (across (getenv "GIT_DISCOVERY_ACROSS_FILESYSTEM"))
             (across (when across
                       (require 'ngit-setup-cold)
                       (ngit-setup--across-filesystems-p across))))

        (while (and d (not found))
          (let ((dotgit (expand-file-name ".git" d)))
            (cond
             ((and (file-directory-p dotgit) (ngit--git-directory-p dotgit cwd))
              (setq found (ngit--discovered-repo (file-name-as-directory dotgit) cwd d)))
             ((file-regular-p dotgit)
              (setq found (ngit--discovered-repo
                           (ngit--gitdir-from-file dotgit d) cwd d dotgit)))
             ((and (file-regular-p (expand-file-name "HEAD" d))
                   (ngit--git-directory-p d cwd))
              (setq found (ngit--discovered-repo d cwd)))
             (t
              (let ((parent (file-name-directory (directory-file-name d))))
                (setq d (and parent (not (equal parent d))
                             (not (equal parent ceiling)) parent))
                (when (and d (not across))
                  (unless device (setq device (nth 11 (file-attributes cwd 'integer))))
                  (unless (equal device (nth 11 (file-attributes d 'integer)))
                    (require 'ngit-setup-cold)
                    (ngit-setup--mount-boundary d))))))))
        (or found
            (error "fatal: not a git repository (or any of the parent directories): .git"))))))

;;;; Pack index

;; A pack is a vector [PACK-PATH IDX-PATH COUNT FANOUT-BYTES SLICE-CACHE
;; ENTRY-CACHE OFFSET-TABLE FANOUT MAP]; FANOUT-BYTES is the raw 1032-byte
;; index header, FANOUT its 256 counts as integers (each decoded on first
;; use: decoding all of them costs 4 ms over 49 packs), MAP the address of
;; the mapped index (see `ngit--pack-map'; `unset' before first use).

(defun ngit--open-pack (idx-path)
  (let ((head (ngit-native-read-bytes idx-path 0 1032)))
    (unless (and (>= (length head) 1032)
                 (equal (substring head 0 8) (unibyte-string 255 116 79 99 0 0 0 2)))
      (error "ngit: unsupported pack index (only v2): %s" idx-path))
    (vector (concat (substring idx-path 0 -4) ".pack") idx-path
            (ngit--be32 head (+ 8 (* 4 255))) head
            (make-hash-table :test 'eql) (make-hash-table :test 'eql) nil
            (make-vector 256 nil) 'unset)))

(defun ngit-repo-packs (repo)
  "Return the list of packs of REPO, loading the indexes on first use."
  (or (aref repo 3)
      (aset repo 3
            (let ((dir (expand-file-name "pack" (ngit--objects-dir repo))))
              (and (file-directory-p dir)
                   (mapcar #'ngit--open-pack
                           (sort (directory-files dir t "\\.idx\\'") #'string<)))))))

(defvar ngit--midx-cache (make-hash-table :test 'equal)
  "Validated multi-pack-index tables by (PATH SIZE MTIME).")

(defvar ngit--midx-last nil
  "(REPO . TABLE) of the last lookup: object reads ask once per object.")

(defun ngit--midx-forget (_repo)
  "Look at the multi-pack-index files again after a pack or MIDX change."
  (setq ngit--midx-last nil)
  (clrhash ngit--midx-cache))

(defun ngit--midx-check-fanout (data offset)
  "Report a decreasing OID fanout in a bounded MIDX chunk."
  (when (and offset (<= 0 offset) (<= (+ offset 1024) (length data)))
    (let ((previous 0))
      (dotimes (i 256)
        (let ((current (ngit--be32 data (+ offset (* i 4)))))
          (when (> previous current)
            (ngit--die (concat "error: oid fanout out of order: fanout[%d] = %x > %x = fanout[%d]\n"
                               "fatal: multi-pack-index required OID fanout chunk missing or corrupted")
                       (1- i) previous current i))
          (setq previous current))))))

(defun ngit--midx-read (path size diagnostic)
  "Return the MIDX PATH as [NAMES OIDL OOFF COUNT DATA PACKS OIDF], or nil.
`ngit--midx-packs' fills PACKS.  With DIAGNOSTIC, do not check the checksum."
  (condition-case failure
    (let* ((data (ngit-native-read-file path size))
           (payload (and size (- size ngit-hash-raw)))
           (chunks (and data (>= size 12) (aref data 6)))
           (table-end (and chunks (+ 12 (* 12 (1+ chunks)))))
           entries)
      (when (and data (= (length data) size) (>= size (+ 24 ngit-hash-raw))
                 (equal (substring data 0 4) "MIDX")
                 (= (aref data 4) 1)
                 (= (aref data 5) (if (= ngit-hash-raw 32) 2 1))
                 (<= table-end payload))
        (dotimes (i chunks)
          (let* ((at (+ 12 (* i 12)))
                 (id (substring data at (+ at 4))))
            (when (equal id "\0\0\0\0")
              (ngit-native-write-stderr
               "error: terminating chunk id appears earlier than expected\n")
              (error "Invalid multi-pack-index chunk table"))
            (push (cons id
                        (+ (* (ngit--be32 data (+ at 4)) #x100000000)
                           (ngit--be32 data (+ at 8)))) entries)))
        (setq entries (nreverse entries))
        (ngit--midx-check-fanout data (cdr (assoc "OIDF" entries)))
        (let* ((names (mapcar #'car entries))
               (pnam (cdar entries)) (fanout (cdr (nth 1 entries)))
               (oidl (cdr (nth 2 entries))) (ooff (cdr (nth 3 entries)))
               (pack-count (ngit--be32 data 8))
               (count (and (member names
                                  '(("PNAM" "OIDF" "OIDL" "OOFF")
                                    ("PNAM" "OIDF" "OIDL" "OOFF" "RIDX" "BTMP")))
                           (ngit--be32 data (+ fanout 1020))))
               (ridx (and (= chunks 6) (cdr (nth 4 entries))))
               (btmp (and (= chunks 6) (cdr (nth 5 entries))))
               (payload-ok
                (if (= chunks 4)
                    (= (- payload ooff) (* count 8))
                  (and (= (- ridx ooff) (* count 8))
                       (= (- btmp ridx) (* count 4))
                       (= (- payload btmp) (* pack-count 8))))))
          (when (and (= pnam table-end) (< pnam fanout) (< fanout oidl)
                     (< oidl ooff) (<= ooff payload)
                     (= (- oidl fanout) 1024)
                     (= (- ooff oidl) (* count ngit-hash-raw))
                     payload-ok
                     (or diagnostic
                         (equal (ngit-native-hash (substring data 0 payload))
                                (substring data payload))))
            (let ((pack-names (split-string (substring data pnam fanout) "\0" t)))
              (and (= (length pack-names) pack-count)
                   (vector pack-names oidl ooff count data nil fanout)))))))
    (ngit-fatal (signal (car failure) (cdr failure)))
    (error nil)))

(defun ngit--midx-table (repo &optional diagnostic)
  "Return REPO's checked MIDX table, or nil when it is absent or unsafe.
DIAGNOSTIC can inspect a structurally valid table without trusting its checksum."
  (if (and (not diagnostic) (eq repo (car ngit--midx-last)))
      (cdr ngit--midx-last)
    (let* ((path (expand-file-name "pack/multi-pack-index" (ngit--objects-dir repo)))
           (attrs (file-attributes path))
           (size (and attrs (file-attribute-size attrs)))
           (key (and attrs (list path size (file-attribute-modification-time attrs))))
           (cached (if (and key (not diagnostic)) (gethash key ngit--midx-cache 'unread) 'unread))
           (table (cond ((not key) nil)
                        ((not (eq cached 'unread)) cached)
                        (t (ngit--midx-read path size diagnostic)))))
      (unless diagnostic
        (when key (puthash key table ngit--midx-cache))
        (setq ngit--midx-last (cons repo table)))
      table)))

(defsubst ngit--pack-fanout (pack byte)
  "The number of PACK's names whose first byte is at most BYTE."
  (let ((fanout (aref pack 7)))
    (or (aref fanout byte)
        (aset fanout byte (ngit--be32 (aref pack 3) (+ 8 (* 4 byte)))))))

(defun ngit--pack-range (pack byte)
  "Return (LO . HI) of index positions whose name starts with BYTE."
  (cons (if (= byte 0) 0 (ngit--pack-fanout pack (1- byte)))
        (ngit--pack-fanout pack byte)))

(defconst ngit--pack-small-table 4096
  "Packs with at most this many objects have their name table read whole.")

(defun ngit--pack-slice (pack byte)
  "Return the name table bytes for first byte BYTE of PACK (cached).
Once a small pack has served 16 slices, its whole table (at most 80 KB)
is read and later slices are cut from memory: abbreviating 138 names
against 49 packs otherwise reads up to 49 slices per name, at ~8 us
each, while a command naming a few objects reads only those slices."
  (let ((cache (aref pack 4)))
    (or (gethash byte cache)
        (puthash byte
                 (let* ((r (ngit--pack-range pack byte))
                        (lo (* ngit-hash-raw (car r))) (hi (* ngit-hash-raw (cdr r))))
                   (cond
                    ((= lo hi) "")
                    ((and (<= (aref pack 2) ngit--pack-small-table)
                          (or (gethash 'table cache)
                              (> (hash-table-count cache) 16)))
                     (substring (or (gethash 'table cache)
                                    (puthash 'table
                                             (ngit-native-read-bytes
                                              (aref pack 1) 1032 (* ngit-hash-raw (aref pack 2)))
                                             cache))
                                lo hi))
                    (t (ngit-native-read-bytes (aref pack 1) (+ 1032 lo) (- hi lo)))))
                 cache))))

(defsubst ngit--slice-less-p (slice at key k)
  "Non-nil when the K bytes of SLICE at AT sort before KEY.
`compare-strings' avoids the substring: 0.56 against 2.1 us in NeLisp."
  (let ((r (compare-strings slice at (+ at k) key 0 k)))
    (and (integerp r) (< r 0))))

(defun ngit--slice-lower-bound (slice key)
  "First position in SLICE whose name prefix is not less than KEY.
Names in a slice share their first byte, so the second byte usually
decides a probe without building a substring."
  (let* ((width ngit-hash-raw) (lo 0) (hi (/ (length slice) width)) (k (length key)))
    (if (< k 2)
        (while (< lo hi)
          (let ((mid (/ (+ lo hi) 2)))
            (if (ngit--slice-less-p slice (* width mid) key k)
                (setq lo (1+ mid))
              (setq hi mid))))
      (let ((k1 (aref key 1)))
        (while (< lo hi)
          (let* ((mid (/ (+ lo hi) 2))
                 (at (* width mid))
                 (b (aref slice (1+ at))))
            (if (or (< b k1)
                    (and (= b k1) (ngit--slice-less-p slice at key k)))
                (setq lo (1+ mid))
              (setq hi mid))))))
    lo))

(defvar ngit--pack-maps (make-hash-table :test 'equal)
  "Mapped index files: (PATH . SIZE) to address.")

(defun ngit--pack-map (pack)
  "Address of PACK's mapped index file, or nil when it is not mapped.
Mapped name tables are searched in place with `ptr-read-u8' (0.1 us a
byte): reading a slice into a string costs about 11 us, and a command
that names objects spread over many first bytes reads one per pack.
The file must hold every table its object count implies, so a short
file falls back to the slice reads (which signal instead of faulting);
searches clamp fanout bounds to that count for the same reason.
Mappings are shared by path and size and never removed, so a resident
session that reopens packs maps each file once.  As with the descriptors
the slice reads keep open, a pack deleted by gc keeps its disk space
until the process exits."
  (let ((m (aref pack 8)))
    (if (not (eq m 'unset))
        m
      (aset pack 8
            (let* ((n (aref pack 2))
                   (path (aref pack 1))
                   (size (file-attribute-size (file-attributes path)))
                   (key (and size (cons path size))))
              (and size (>= size (+ 1032 (* (+ ngit-hash-raw 8) n)
                                    (* 2 ngit-hash-raw)))
                   (or (gethash key ngit--pack-maps)
                       (let ((addr (ngit-native-map-file path size)))
                         (when addr (puthash key addr ngit--pack-maps))
                         addr))))))))

(defun ngit--map-compare (addr bin k)
  "Compare the K-byte prefix of the name at ADDR with BIN from byte 1
(names searched share byte 0): negative, zero or positive."
  (let ((i 1) (r 0))
    (while (and (= r 0) (< i k))
      (setq r (- (ptr-read-u8 addr i) (aref bin i)) i (1+ i)))
    r))

(defun ngit--map-lower-bound (names lo hi bin k)
  "First index in [LO, HI) of the mapped name table NAMES whose K-byte
prefix is not less than BIN's; all names there share BIN's first byte."
  (let ((b1 (aref bin 1)) (width ngit-hash-raw))
    ;; The second byte decides most probes without a call.
    (while (< lo hi)
      (let* ((mid (/ (+ lo hi) 2))
             (at (+ names (* width mid)))
             (b (ptr-read-u8 at 1)))
        (if (or (< b b1) (and (= b b1) (< (ngit--map-compare at bin k) 0)))
            (setq lo (1+ mid))
          (setq hi mid)))))
  lo)

(defun ngit--map-common-hex-digits (bin addr)
  "Number of leading hex digits shared by BIN and the name at ADDR."
  (let ((i 0) (width ngit-hash-raw))
    (while (and (< i width) (= (aref bin i) (ptr-read-u8 addr i))) (setq i (1+ i)))
    (if (= i width)
        (* 2 width)
      (+ (* 2 i) (if (= (/ (aref bin i) 16) (/ (ptr-read-u8 addr i) 16)) 1 0)))))

(defun ngit--pack-find (pack bin)
  "Return the index position of BIN in PACK, or nil."
  (let ((map (ngit--pack-map pack)))
    (if map
        ;; The bounds of `ngit--pack-range' without consing them.
        (let* ((byte (aref bin 0))
               (names (+ map 1032))
               (hi (min (ngit--pack-fanout pack byte) (aref pack 2)))
               (lo (if (= byte 0) 0 (ngit--pack-fanout pack (1- byte))))
               (width ngit-hash-raw)
               (pos (ngit--map-lower-bound names (min lo hi) hi bin width)))
          (and (< pos hi)
               (= 0 (ngit--map-compare (+ names (* width pos)) bin width))
               pos))
      (ngit--pack-find-slice pack bin))))

(defun ngit--pack-find-slice (pack bin)
  "`ngit--pack-find' through the name table slice of BIN's first byte."
  (let* ((width ngit-hash-raw)
         (slice (ngit--pack-slice pack (aref bin 0)))
         (pos (ngit--slice-lower-bound slice bin))
         (at (* width pos)))
    (and (< at (length slice))
         (eq t (compare-strings slice at (+ width at) bin 0 width))
         (+ pos (car (ngit--pack-range pack (aref bin 0)))))))

(defun ngit--pack-offset (pack index)
  "Offset of the INDEXth entry of PACK; the 4-byte table is read once
unless the index is mapped."
  (let* ((n (aref pack 2))
         (width ngit-hash-raw)
         (map (ngit--pack-map pack))
         (off (if map
                  (let ((at (+ map 1032 (* (+ width 4) n) (* 4 index))))
                    (+ (* (ptr-read-u8 at 0) 16777216) (* (ptr-read-u8 at 1) 65536)
                       (* (ptr-read-u8 at 2) 256) (ptr-read-u8 at 3)))
                (ngit--be32 (or (aref pack 6)
                                (aset pack 6 (ngit-native-read-bytes
                                              (aref pack 1) (+ 1032 (* (+ width 4) n)) (* 4 n))))
                            (* 4 index)))))
    (if (zerop (logand off #x80000000))
        off
      (let ((s (ngit-native-read-bytes
                (aref pack 1) (+ 1032 (* (+ width 8) n)
                                   (* 8 (logand off #x7fffffff)))
                8)))
        (logior (ash (ngit--be32 s 0) 32) (ngit--be32 s 4))))))

;;;; Pack entries

(defconst ngit--type-names [nil commit tree blob tag nil ofs-delta ref-delta])

(defun ngit--delta-varint (d pos)
  (let ((val 0) (shift 0) (c 128))
    (while (/= 0 (logand c 128))
      (setq c (aref d pos)
            val (logior val (ash (logand c 127) shift))
            shift (+ shift 7)
            pos (1+ pos)))
    (cons val pos)))

(defun ngit--apply-delta (base delta)
  "Return BASE with Git binary DELTA applied."
  (if (and (boundp 'ngit-transport-kernel--ready)
           ngit-transport-kernel--ready (> (length delta) 1024))
      (ngit-transport-delta-apply-string base delta)
    (ngit--apply-delta-lisp base delta)))

(defun ngit--apply-delta-lisp (base delta)
  "Return BASE with git binary DELTA applied."
  (let* ((r1 (ngit--delta-varint delta 0))
         (r2 (ngit--delta-varint delta (cdr r1)))
         (dst-size (car r2))
         (p (cdr r2))
         (n (length delta))
         (pieces nil))
    (unless (= (car r1) (length base))
      (error "ngit: delta base size mismatch"))
    (while (< p n)
      (let ((cmd (aref delta p)))
        (setq p (1+ p))
        (cond
         ((>= cmd 128)
          ;; Bits 0-6 of CMD select the offset and size bytes present.
          ;; Arithmetic instead of bit operations: see `ngit--be32'.
          (let ((off 0) (size 0) (bits cmd))
            (when (= (% bits 2) 1)
              (setq off (aref delta p) p (1+ p)))
            (setq bits (/ bits 2))
            (when (= (% bits 2) 1)
              (setq off (+ off (* (aref delta p) 256)) p (1+ p)))
            (setq bits (/ bits 2))
            (when (= (% bits 2) 1)
              (setq off (+ off (* (aref delta p) 65536)) p (1+ p)))
            (setq bits (/ bits 2))
            (when (= (% bits 2) 1)
              (setq off (+ off (* (aref delta p) 16777216)) p (1+ p)))
            (setq bits (/ bits 2))
            (when (= (% bits 2) 1)
              (setq size (aref delta p) p (1+ p)))
            (setq bits (/ bits 2))
            (when (= (% bits 2) 1)
              (setq size (+ size (* (aref delta p) 256)) p (1+ p)))
            (setq bits (/ bits 2))
            (when (= (% bits 2) 1)
              (setq size (+ size (* (aref delta p) 65536)) p (1+ p)))
            (when (= size 0) (setq size #x10000))
            (push (substring base off (+ off size)) pieces)))
         ((> cmd 0)
          (push (substring delta p (+ p cmd)) pieces)
          (setq p (+ p cmd)))
         (t (error "ngit: invalid delta opcode 0")))))
    (let ((out (apply #'concat (nreverse pieces))))
      (unless (= (length out) dst-size)
        (error "ngit: delta result size mismatch"))
      out)))

(declare-function ngit-read-object "ngit-store")
(declare-function ngit-codec-cache-ready-address "ngit-codec-cache")
(declare-function nl-ffi-memory-allocate "ext:nelisp")
(declare-function nl-ffi-memory-address "ext:nelisp")
(declare-function nl-ffi-memory-release "ext:nelisp")
(declare-function ptr-call "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")

(defconst ngit--pack-head-size 4096
  "Bytes read at an entry's offset; most commits and trees fit.")

(defun ngit--pack-inflate (path offset skip size head-len)
  "Inflate the SIZE-byte zlib stream at OFFSET+SKIP of PATH.
HEAD-LEN bytes from OFFSET are already in the read buffer; use them when
they hold the whole stream, otherwise read the file again.
The result indexes fast (see `ngit-native--read-out'): objects are
parsed (trees, commits), split into lines or used as delta bases."
  (or (and (or (< head-len ngit--pack-head-size)
               (<= (+ skip size (/ size 8) 64) head-len))
           (ngit-native-inflate-head skip (- head-len skip) size))
      (car (ngit-native-inflate-file path (+ offset skip) size))))

(defvar ngit--pack-cache-limit 1024
  "Maximum materialized entries per pack before dropping the cache.
Object graph walks bind a larger limit to retain shared delta bases.")

(defconst ngit--delta-chain-min-bytes (* 256 1024)
  "Smallest amount of intermediate results, in bytes, worth the delta kernel.")

(defconst ngit--delta-chain-max-bytes (* 256 1024 1024)
  "Largest declared object size given to the delta kernel.")

(defun ngit--delta-kernel ()
  "Address of the delta kernel, or nil when it is not built or is turned off."
  (and (not (equal (getenv "NGIT_DELTA_KERNEL") "0"))
       (require 'ngit-codec-cache)
       (ngit-codec-cache-ready-address 'ngitDeltaKernel 'ngit-transport-kernel-source)))

(defun ngit--delta-sizes (delta)
  "Return (BASE-SIZE . RESULT-SIZE) declared by DELTA, or nil when unreadable."
  (condition-case nil
      (let* ((r1 (ngit--delta-varint delta 0))
             (r2 (ngit--delta-varint delta (cdr r1))))
        (cons (car r1) (car r2)))
    (error nil)))

(defun ngit--apply-delta-native (kernel base deltas)
  "Apply DELTAS, the first one first, to BASE with KERNEL in native memory.
Return (RESULT . BELOW), where BELOW is the result without the last delta,
or nil when the sizes do not allow it or the kernel rejects a delta; the
caller then applies them in Lisp, which reports the error of a corrupt
pack."
  (let ((size (length base)) (largest (length base)) (delta-largest 1)
        (between 0) (rest deltas) (ok t))
    (while (and ok rest)
      (let ((sizes (ngit--delta-sizes (car rest))))
        (if (not (and sizes (= (car sizes) size)
                      (>= (cdr sizes) 0)
                      (<= (cdr sizes) ngit--delta-chain-max-bytes)))
            (setq ok nil)
          (setq size (cdr sizes)
                largest (max largest size)
                delta-largest (max delta-largest (length (car rest))))
          (when (cdr rest) (setq between (+ between size)))))
      (setq rest (cdr rest)))
    (and ok
         (>= between ngit--delta-chain-min-bytes)
         (let ((buffers nil) (below nil))
           (unwind-protect
               (let* ((a (car (push (nl-ffi-memory-allocate (max 1 largest)) buffers)))
                      (b (car (push (nl-ffi-memory-allocate (max 1 largest)) buffers)))
                      (d (car (push (nl-ffi-memory-allocate delta-largest) buffers)))
                      (from (nl-ffi-memory-address a))
                      (to (nl-ffi-memory-address b))
                      (at (nl-ffi-memory-address d))
                      (from-length (length base)))
                 (ptr-write-bytes from base)
                 (while (and ok deltas)
                   (let ((delta (car deltas))
                         (to-length (cdr (ngit--delta-sizes (car deltas)))))
                     (ptr-write-bytes at delta)
                     (if (/= 0 (ptr-call kernel from from-length at (length delta)
                                         to to-length))
                         (setq ok nil)
                       (setq from-length to-length)
                       (let ((swap from)) (setq from to to swap))))
                   (setq deltas (cdr deltas))
                   (when (and ok deltas (not (cdr deltas)))
                     (setq below (ngit-native--read-out from from-length))))
                 (and ok (cons (ngit-native--read-out from from-length) below)))
             (mapc #'nl-ffi-memory-release buffers))))))

(defun ngit--pack-remember (cache offset entry)
  "Keep ENTRY at OFFSET in CACHE, dropping everything when it is full."
  (when (> (hash-table-count cache) ngit--pack-cache-limit)
    (clrhash cache))
  (puthash offset entry cache))

(defun ngit--pack-delta-chain (repo pack base-offset delta)
  "Return (TYPE . DATA) for DELTA against the entry at BASE-OFFSET of PACK.
Follow further offset deltas down to a cached or other entry, then apply
the chain at once.  The Lisp path caches every intermediate result.  The
kernel path caches only the entry at BASE-OFFSET: it is often the next
version a log asks for, and each string made from native memory costs
about as much as the kernel saves."
  (let ((cache (aref pack 5))
        (path (aref pack 0))
        (deltas (list delta))
        ;; The entries the deltas below the top belong to, lowest first.
        (offsets nil)
        (offset base-offset)
        (base nil))
    (while (not base)
      (or (setq base (gethash offset cache))
          (let* ((got (ngit-native-read-head path offset ngit--pack-head-size))
                 (h (ngit-native-head-bytes (min got 48)))
                 (c (aref h 0))
                 (type (logand (ash c -4) 7))
                 (size (logand c 15))
                 (shift 4) (p 1) (rel 0))
            (while (/= 0 (logand c 128))
              (setq c (aref h p)
                    size (+ size (ash (logand c 127) shift))
                    shift (+ shift 7)
                    p (1+ p)))
            (when (= type 6)
              (setq c (aref h p) p (1+ p) rel (logand c 127))
              (while (/= 0 (logand c 128))
                (setq c (aref h p) p (1+ p)
                      rel (+ (ash (1+ rel) 7) (logand c 127)))))
            (if (and (= type 6) (> rel 0) (<= rel offset))
                (progn
                  (push (ngit--pack-inflate path offset p size got) deltas)
                  (push offset offsets)
                  (setq offset (- offset rel)))
              (setq base (ngit--pack-entry repo pack offset))))))
    (let* ((type (car base))
           (kernel (and (cdr deltas) (ngit--delta-kernel)))
           (native (and kernel (ngit--apply-delta-native kernel (cdr base) deltas)))
           (data (car native)))
      (if native
          (ngit--pack-remember cache base-offset (cons type (cdr native)))
        (setq data (cdr base))
        (dolist (d deltas)
          (setq data (ngit--apply-delta data d))
          (when offsets
            (ngit--pack-remember cache (pop offsets) (cons type data)))))
      (cons type data))))

(defun ngit--pack-entry (repo pack offset)
  "Return (TYPE . DATA) for the entry at OFFSET in PACK."
  (let ((cache (aref pack 5)))
    (or (gethash offset cache)
        (let* ((path (aref pack 0))
               (got (ngit-native-read-head path offset ngit--pack-head-size))
               (h (ngit-native-head-bytes (min got 48)))
               (c (aref h 0))
               (type (aref ngit--type-names (logand (ash c -4) 7)))
               (size (logand c 15))
               (shift 4)
               (p 1)
               (result nil))
          (while (/= 0 (logand c 128))
            (setq c (aref h p)
                  size (+ size (ash (logand c 127) shift))
                  shift (+ shift 7)
                  p (1+ p)))
          (setq result
                (pcase type
                  ('ofs-delta
                   (setq c (aref h p) p (1+ p))
                   (let ((rel (logand c 127)))
                     (while (/= 0 (logand c 128))
                       (setq c (aref h p) p (1+ p)
                             rel (+ (ash (1+ rel) 7) (logand c 127))))
                     ;; Inflate before resolving the base: that reuses the
                     ;; read buffer.
                     (ngit--pack-delta-chain
                      repo pack (- offset rel)
                      (ngit--pack-inflate path offset p size got))))
                  ('ref-delta
                   (let* ((width ngit-hash-raw)
                          (delta (ngit--pack-inflate path offset (+ p width)
                                                     size got))
                          (base (ngit-read-object repo (substring h p (+ p width)))))
                     (cons (car base) (ngit--apply-delta (cdr base) delta))))
                  ((or 'commit 'tree 'blob 'tag)
                   (cons type (ngit--pack-inflate path offset p size got)))
                  (_ (error "ngit: bad pack entry type at %s:%d" path offset))))
          (ngit--pack-remember cache offset result)))))

;;;; Objects

(defun ngit--objects-dir (repo)
  "REPO's objects directory with a trailing slash (cached)."
  (or (aref repo 5)
      (aset repo 5 (expand-file-name "objects/" (ngit-repo-commondir repo)))))

(defun ngit--alternate-paths (objects)
  "Read the immediate alternate object directories listed under OBJECTS."
  (let ((file (expand-file-name "info/alternates" objects)) paths)
    (when (file-exists-p file)
      (dolist (line (split-string (ngit--read-file file) "\n" t))
        (setq line (string-remove-suffix "\r" line))
        (unless (or (string-empty-p line) (string-prefix-p "#" line))
          (push (expand-file-name
                 (decode-coding-string line (or (bound-and-true-p file-name-coding-system) 'utf-8))
                 objects)
                paths))))
    (nreverse paths)))

(defvar ngit--alternate-stores (make-hash-table :test 'equal)
  "Cache the alternate object stores visited during this command.")

(defun ngit--forget-alternates (repo)
  (remhash (ngit--objects-dir repo) ngit--alternate-stores))

(defun ngit--repo-alternates (repo)
  "Return read-only object-store views of REPO's transitive alternates."
  (let* ((objects (ngit--objects-dir repo))
         (cached (gethash objects ngit--alternate-stores 'unknown)))
    (if (not (eq cached 'unknown)) cached
      (puthash
       objects
       (when (file-exists-p (expand-file-name "info/alternates" objects))
         (let ((seen (make-hash-table :test 'equal)) views)
           (puthash (file-truename objects) t seen)
           (let ((pending (ngit--alternate-paths objects)))
             (while pending
               (let* ((path (pop pending))
                      (absolute (file-name-as-directory (file-truename path))))
                 (unless (gethash absolute seen)
                   (puthash absolute t seen)
                   (if (file-directory-p absolute)
                       (progn
                         (push (vector nil nil nil nil nil absolute nil nil) views)
                         (setq pending (append (ngit--alternate-paths absolute) pending)))
                     (ngit-native-write-stderr
                      (format "error: object directory %s does not exist; check .git/objects/info/alternates\n"
                              (directory-file-name absolute))))))))
           (nreverse views)))
       ngit--alternate-stores))))

(defun ngit--all-packs (repo)
  "Return packs readable from REPO, including packs in alternate stores."
  (append (ngit-repo-packs repo)
          (apply #'append (mapcar #'ngit-repo-packs (ngit--repo-alternates repo)))))

(defun ngit--loose-path (repo hex)
  (concat (ngit--objects-dir repo) (substring hex 0 2) "/" (substring hex 2)))

(defconst ngit--loose-head-size 65536
  "Loose objects up to this compressed size are read with one pread.")

(defun ngit--read-loose (repo hex &optional path)
  (let ((path (or path (ngit--loose-path repo hex))))
    (when (ngit-native-try-open path)
      (let* ((got (ngit-native-read-head path 0 ngit--loose-head-size))
             (raw (prog1 (or (and (< got ngit--loose-head-size)
                                  (ngit-native-inflate-whole-head got))
                             (car (ngit-native-inflate-file path 0)))
                    (ngit-native-close path)))
             (nul (ngit--byte-pos raw 0 0))
             (sp (ngit--byte-pos raw ?\s 0))
             (data (substring raw (1+ nul))))
        (unless (= (string-to-number (substring raw (1+ sp) nul)) (length data))
          (error "ngit: loose object %s has a bad length" hex))
        (cons (intern (substring raw 0 sp)) data)))))

(defvar ngit--loose-names (make-hash-table :test 'equal)
  "Per objects/XX directory: its loose object names, keyed by name.")

(defun ngit-loose-names (repo sub)
  "Loose object names (the digits after the first two) in objects/SUB.
The value is a hash table of the names, plus under each two-digit prefix
string the list of names that
start with it (`maphash' costs tens of milliseconds even on a small
table in NeLisp, so callers look lists up instead of iterating)."
  (let ((key (concat (ngit--objects-dir repo) sub)))
    (or (gethash key ngit--loose-names)
      (puthash key
               (let ((dir key) (table (make-hash-table :test 'equal)))
                 (when (file-directory-p dir)
                   (dolist (f (directory-files dir nil nil t))
                     (when (= (length f) (- ngit-hash-hex 2))
                       (puthash f t table)
                       (let ((k (substring f 0 2)))
                         (puthash k (cons f (gethash k table)) table)))))
                 table)
               ngit--loose-names))))

(defun ngit-forget-loose-names ()
  "Drop the cached loose object listings (after writing objects)."
  (clrhash ngit--loose-names))

(defvar ngit--pack-order nil
  "REPO's packs, most recently hit first (git's MRU pack list).")

(defun ngit--midx-packs (table repo)
  "Return the packs of REPO that the MIDX TABLE names, as a vector by pack number."
  (let ((packs (ngit-repo-packs repo)) (known (aref table 5)))
    (if (and known (eq (car known) packs))
        (cdr known)
      (let ((by-name (make-hash-table :test 'equal)))
        (dolist (pack packs)
          (puthash (file-name-nondirectory (aref pack 1)) pack by-name))
        (cdr (aset table 5 (cons packs (vconcat (mapcar (lambda (name) (gethash name by-name))
                                                        (aref table 0))))))))))

(defun ngit--midx-find-local-packed (repo bin &optional checked-table)
  "Return (PACK . INDEX-POS) for BIN via REPO's MIDX, or nil.
Confirm the selected location against the pack's ordinary index."
  (let ((table (or checked-table (ngit--midx-table repo))))
    (when table
      (let* ((oidl (aref table 1)) (count (aref table 3)) (data (aref table 4))
             (width ngit-hash-raw) (byte (aref bin 0))
             (fanout (+ (aref table 6) (* 4 byte)))
             (lo (if (= byte 0) 0 (ngit--be32 data (- fanout 4))))
             (hi (ngit--be32 data fanout)) (end hi) (k1 (aref bin 1)))
        (while (< lo hi)
          (let* ((mid (/ (+ lo hi) 2)) (at (+ oidl (* mid width))) (b (aref data (1+ at))))
            (if (or (< b k1) (and (= b k1) (ngit--slice-less-p data at bin width)))
                (setq lo (1+ mid))
              (setq hi mid))))
        (when (and (< lo end) (<= end count)
                   (eq t (let ((at (+ oidl (* lo width))))
                           (compare-strings data at (+ at width) bin 0 width))))
          (let* ((entry (+ (aref table 2) (* lo 8)))
                 (packs (ngit--midx-packs table repo))
                 (id (ngit--be32 data entry))
                 (pack (and (< id (length packs)) (aref packs id)))
                 (index-pos (and pack (ngit--pack-find pack bin))))
            (and index-pos (eql (ngit--be32 data (+ entry 4)) (ngit--pack-offset pack index-pos))
                 (cons pack index-pos))))))))

(defun ngit--find-local-packed (repo bin)
  "Return (PACK . POSITION) of BIN in REPO's packs, or nil."
  (or (ngit--midx-find-local-packed repo bin)
      (progn
        (unless (and ngit--pack-order
                     (= (length ngit--pack-order) (length (ngit-repo-packs repo)))
                     (memq (car ngit--pack-order) (ngit-repo-packs repo)))
          (setq ngit--pack-order (copy-sequence (ngit-repo-packs repo))))
        (let ((packs ngit--pack-order) (found nil) (first t))
          (while (and packs (not found))
            (let* ((pack (car packs)) (pos (ngit--pack-find pack bin)))
              (when pos
                (setq found (cons pack pos))
                (unless first
                  (setq ngit--pack-order (cons pack (delq pack ngit--pack-order))))))
            (setq packs (cdr packs) first nil))
          found))))

(defun ngit--find-packed (repo bin)
  (or (ngit--find-local-packed repo bin)
      (let ((ngit--pack-order nil))
        (seq-some (lambda (store) (ngit--find-local-packed store bin))
                  (ngit--repo-alternates repo)))))

(defun ngit--find-loose-path (repo hex)
  "Return the path of loose HEX in REPO or one of its alternates."
  (let ((path (ngit--loose-path repo hex)))
    (if (file-exists-p path) path
      (seq-some (lambda (store)
                  (let ((candidate (ngit--loose-path store hex)))
                    (and (file-exists-p candidate) candidate)))
                (ngit--repo-alternates repo)))))

(defvar ngit--replace-disabled nil
  "Non-nil when objects are read as they are stored.")

(defvar ngit--replace-map nil
  "The replacements of the repository read last, as (COMMONDIR . TABLE).
TABLE maps object names to the names of their replacements; it is nil when
there are none.")

(defun ngit--replace-read-map (repo)
  "Read the replacements of REPO into `ngit--replace-map'."
  (let* ((common (ngit-repo-commondir repo))
         (base (file-name-as-directory (or (getenv "GIT_REPLACE_REF_BASE") "refs/replace")))
         (packed (expand-file-name "packed-refs" common))
         (table nil))
    ;; Most repositories have none, and looking for the refs costs more.
    (when (and (not (getenv "GIT_NO_REPLACE_OBJECTS"))
               (or (file-directory-p (expand-file-name base common))
                   (and (file-exists-p packed)
                        (string-search (concat " " base) (ngit--read-file packed))))
               (ngit-config-bool repo "core.useReplaceRefs" t))
      (dolist (entry (ngit-list-refs repo base))
        (when (string-prefix-p base (car entry))
          (unless table (setq table (make-hash-table :test 'equal)))
          (puthash (substring (car entry) (length base)) (cadr entry) table))))
    (setq ngit--replace-map (cons common table))))

(defun ngit--replace-cache-invalidate (_repo ref)
  "Forget the replacements when REF is one."
  (when (string-prefix-p (file-name-as-directory (or (getenv "GIT_REPLACE_REF_BASE") "refs/replace")) ref)
    (setq ngit--replace-map nil)))

(defun ngit-replace-any-p (repo)
  "Whether REPO has replacement objects."
  (let ((table (cdr (let ((ngit--replace-disabled t)) (ngit--replace-read-map repo)))))
    (and table (> (hash-table-count table) 0))))

(defun ngit--replacement (repo hex)
  "The name of the object that stands in for HEX in REPO, or nil."
  (let* ((map (if (and ngit--replace-map (equal (car ngit--replace-map) (ngit-repo-commondir repo)))
                  ngit--replace-map
                ;; Reading the refs may read objects.
                (let ((ngit--replace-disabled t)) (ngit--replace-read-map repo))))
         (table (cdr map)) (next (and table (gethash hex table))) (found nil) (depth 0))
    (while next
      (setq depth (1+ depth) found next)
      (when (> depth 5) (ngit--die "fatal: replace depth too high for object %s" hex))
      (setq next (gethash next table)))
    found))

(defun ngit-read-object (repo bin)
  "Return (TYPE . DATA) for object BIN in REPO, or signal an error.
Packs are searched before loose objects, as in git; the order only
affects speed, since an object's content is fixed."
  (let* ((hex (ngit-hex bin))
         (memory (and (boundp 'ngit--dry-object-data) ngit--dry-object-data
                      (gethash bin ngit--dry-object-data)))
         ;; A listed loose object skips probing every pack.
         (loose (and (gethash (substring hex 2) (ngit-loose-names repo (substring hex 0 2)))
                     (ngit--read-loose repo hex))))
    (or (and (not ngit--replace-disabled)
             (let ((by (ngit--replacement repo hex)))
               (and by (let ((ngit--replace-disabled t)) (ngit-read-object repo (ngit-unhex by))))))
        memory loose
        (let ((hit (ngit--find-packed repo bin)))
          (and hit (ngit--pack-entry repo (car hit) (ngit--pack-offset (car hit) (cdr hit)))))
        (ngit--read-loose repo hex)
        (seq-some (lambda (store) (ngit--read-loose store hex))
                  (ngit--repo-alternates repo))
        ;; Git knows the empty tree without its being stored.
        (and (equal hex ngit-hash-empty-tree) (cons 'tree ""))
        ;; Only a missing object can reach here; a partial clone fetches it.
        (and (ngit--lazy-fetch repo hex) (ngit-read-object repo bin))
        (error "fatal: Not a valid object name %s" hex))))

(declare-function ngit-promisor-fetch "ngit-promisor")

(defvar ngit--fetch-candidates nil
  "Changes of the latest tree comparison.
When one of their blobs turns out to be missing, the others will be read
next, so they are asked for in the same request, as Git does.  Recording
them costs nothing until then.")

(defun ngit--candidate-oids (hex)
  "Return the blobs compared together with HEX, or just HEX."
  (let (oids found)
    (dolist (change ngit--fetch-candidates)
      (dolist (slot '(2 4))
        (let ((mode (aref change slot)) (bin (aref change (1+ slot))))
          (when (and bin mode (/= mode 0) (/= mode #o160000))
            (let ((oid (ngit-hex bin)))
              (when (equal oid hex) (setq found t))
              (push oid oids))))))
    (if found (nreverse oids) (list hex))))

(defun ngit--lazy-fetch (repo hex)
  "Ask a promisor remote of REPO for HEX; nil when there is none."
  (and (ngit--partial-p repo)
       (require 'ngit-promisor)
       (let ((oids (ngit--candidate-oids hex)))
         (if (cdr oids) (ngit-promisor-prefetch repo oids)
           (ngit-promisor-fetch repo oids)))))

(declare-function ngit-config-entries "ngit-config")
(declare-function ngit-promisor-prefetch "ngit-promisor")

(defun ngit--partial-p (repo)
  "Non-nil when REPO's configuration names a promisor remote.
This is the cheap test that keeps other repositories from loading the
lazy fetching code."
  ;; Alternate object stores are bare vectors without a git directory.
  (and (aref repo 0)
       (seq-some (lambda (entry)
                   (let ((key (car entry)))
                     (or (equal key "extensions.partialclone")
                         (and (string-prefix-p "remote." key)
                              (or (string-suffix-p ".partialclonefilter" key)
                                  (string-suffix-p ".promisor" key))))))
                 (ngit-config-entries repo))))

(declare-function ngit-sparse-if-enabled "ngit-index")
(declare-function ngit-sparse-in-p "ngit-sparse")

(defun ngit--prefetch-changes (repo changes mode-slot)
  "Fetch at once the blobs that writing CHANGES would miss.
MODE-SLOT selects the side to write: 2 for the old one, 4 for the new.
Files outside a sparse checkout are not written, so not fetched."
  (when (and changes (ngit--partial-p repo))
    (require 'ngit-promisor)
    (let ((sparse (ngit-sparse-if-enabled repo)))
      (ngit-promisor-prefetch
       repo (mapcar (lambda (change)
                      (let ((mode (aref change mode-slot)))
                        (and (/= mode 0) (/= mode #o160000)
                             (or (not sparse) (ngit-sparse-in-p sparse (aref change 0)))
                             (ngit-hex (aref change (1+ mode-slot))))))
                    changes)))))

(defun ngit-object-exists-p (repo bin)
  (or (ngit--find-packed repo bin)
      (ngit--find-loose-path repo (ngit-hex bin))))

(defun ngit--find-local-prefix (repo hex)
  "Return the list of distinct hex names in REPO starting with HEX."
  (let* ((hex (downcase hex))
         (nbytes (/ (length hex) 2))
         (key (ngit-unhex (substring hex 0 (* 2 nbytes))))
         ;; The odd trailing nibble, compared against the next byte.
         (nibble (and (= (% (length hex) 2) 1)
                      (string-to-number (substring hex -1) 16)))
         (found nil))
    (dolist (pack (ngit-repo-packs repo))
      (let* ((slice (ngit--pack-slice pack (aref key 0)))
             (pos (ngit--slice-lower-bound slice key))
             (width ngit-hash-raw)
             (n (/ (length slice) width))
             (more t))
        (while (and more (< pos n))
          (let ((at (* width pos)))
            (if (not (string= (substring slice at (+ at nbytes)) key))
                (setq more nil)
              (when (or (null nibble) (= (ash (aref slice (+ at nbytes)) -4) nibble))
                (let ((h (ngit-hex (substring slice at (+ at width)))))
                  (unless (member h found) (push h found))))))
          (setq pos (1+ pos)))))
    (let ((dir (expand-file-name (substring hex 0 2) (ngit--objects-dir repo)))
          (rest (substring hex 2)))
      (when (file-directory-p dir)
        (dolist (f (directory-files dir nil nil t))
          (when (and (= (length f) (- ngit-hash-hex 2))
                     (string-prefix-p rest f))
            (let ((h (concat (substring hex 0 2) f)))
              (unless (member h found) (push h found)))))))
    found))

(defun ngit-find-prefix (repo hex)
  "Return distinct object names matching HEX, including alternates."
  (let ((found (ngit--find-local-prefix repo hex)))
    (dolist (store (ngit--repo-alternates repo))
      (dolist (name (ngit--find-local-prefix store hex))
        (unless (member name found) (push name found))))
    found))

;;;; Object parsing

(defun ngit--header-end (data)
  "Return the index of the blank line ending the headers of DATA."
  (let ((pos 0) (end nil))
    (while (not end)
      (let ((eol (ngit--byte-pos data ?\n pos)))
        (cond ((null eol) (setq end (length data)))
              ((= eol pos) (setq end (max 0 (1- pos))))
              (t (setq pos (1+ eol))))))
    end))

(defun ngit--parse-headers (data pos end headers)
  "Parse the header lines of DATA from POS to END onto HEADERS (reversed)."
  (while (< pos end)
    (let* ((eol (or (ngit--byte-pos data ?\n pos) (length data)))
           (line (substring data pos eol)))
      (if (and headers (string-prefix-p " " line))
          ;; Continuation line (e.g. gpgsig).
          (setcdr (car headers) (concat (cdar headers) "\n" (substring line 1)))
        (let ((sp (or (ngit--byte-pos line ?\s 0) (length line))))
          (push (cons (substring line 0 sp)
                      (if (< sp (length line)) (substring line (1+ sp)) ""))
                headers)))
      (setq pos (1+ eol))))
  headers)

(defun ngit--scan-eol (data pos)
  "Index of the first newline at or after POS in DATA (which has one)."
  (string-search "\n" data pos))

(defun ngit--fast-commit-headers (data)
  "Return (HEADERS-REVERSED . POS) for the usual commit header layout.
Tree and parent lines have fixed lengths and the committer ident often
repeats the author's, so only the ident lines are scanned.  POS is where
any further headers start.  Return nil for other layouts."
  (let* ((n (length data))
         (tree-end (+ 5 ngit-hash-hex))
         (parent-end (+ 7 ngit-hash-hex)))
    (when (and (> n (+ tree-end 7)) (eq (aref data 0) ?t)
               (eq (aref data tree-end) ?\n) (eq (aref data 4) ?\s))
      (let ((headers (list (cons "tree" (substring data 5 tree-end))))
            (pos (1+ tree-end)))
        (while (and (< (+ pos parent-end 1) n) (eq (aref data pos) ?p)
                    (eq (aref data (+ pos parent-end)) ?\n)
                    (eq (aref data (+ pos 6)) ?\s))
          (push (cons "parent" (substring data (+ pos 7) (+ pos parent-end)))
                headers)
          (setq pos (+ pos parent-end 1)))
        (when (and (< (+ pos 7) n) (eq (aref data pos) ?a) (eq (aref data (+ pos 6)) ?\s)
                   (string= (substring data pos (+ pos 7)) "author "))
          (let* ((aeol (ngit--scan-eol data (+ pos 7)))
                 (author (substring data (+ pos 7) aeol))
                 (cpos (1+ aeol)))
            (push (cons "author" author) headers)
            (when (and (< (+ cpos 10) n) (eq (aref data cpos) ?c)
                       (string= (substring data cpos (+ cpos 10)) "committer "))
              (let* ((start (+ cpos 10))
                     (guess (+ start (length author)))
                     (ceol (if (and (< guess n) (eq (aref data guess) ?\n)
                                    (string= (substring data start guess) author))
                               guess
                             (ngit--scan-eol data start))))
                (push (cons "committer" (substring data start ceol)) headers)
                (cons headers (1+ ceol))))))))))

(defun ngit-parse-commit (data)
  "Parse commit or tag DATA into a plist.
Keys: :headers (list of (NAME . VALUE) in order) and :message."
  (let* ((fast (ngit--fast-commit-headers data))
         (n (length data)))
    (if (and fast (< (cdr fast) n) (eq (aref data (cdr fast)) ?\n))
        (list :headers (nreverse (car fast))
              :message (substring data (1+ (cdr fast))))
      (let* ((end (ngit--header-end data))
             (headers (if fast
                          (ngit--parse-headers data (cdr fast) end (car fast))
                        (ngit--parse-headers data 0 end nil))))
        (list :headers (nreverse headers)
              :message (if (< (+ end 2) n) (substring data (+ end 2)) ""))))))

(defun ngit-header (parsed name)
  (cdr (assoc name (plist-get parsed :headers))))

(defun ngit-header-all (parsed name)
  (let (vals)
    (dolist (h (plist-get parsed :headers))
      (when (string= (car h) name) (push (cdr h) vals)))
    (nreverse vals)))

;;;; Commit encodings

(defvar ngit-i18n-option nil "The --encoding given, \"\" for none, or nil.")
(defvar ngit-i18n-writing nil
  "Non-nil in commands that copy commits: read them in the commit encoding.")
(defvar ngit-i18n-target nil "The charset commits are read in, when forced.")
(defvar ngit-i18n--cache nil
  "The charset found before, as (REPO NAME . FOREIGN).")

(defun ngit-i18n-utf8-p (name)
  (or (null name) (and (member (downcase name) '("utf-8" "utf8")) t)))

(defun ngit-i18n-same-p (a b)
  (if (ngit-i18n-utf8-p a) (ngit-i18n-utf8-p b)
    (and b (string= (downcase a) (downcase b)))))

(defun ngit-i18n-commit-encoding (repo)
  (let ((value (ngit-config-get repo "i18n.commitencoding")))
    (if (stringp value) value "UTF-8")))

(defun ngit-i18n-output-encoding (repo)
  "The charset of log output; \"\" leaves commits as they are."
  (or ngit-i18n-option
      (let ((value (ngit-config-get repo "i18n.logoutputencoding")))
        (and (stringp value) value))
      (ngit-i18n-commit-encoding repo)))

(defun ngit-i18n-target (repo)
  "The charset to read commits of REPO in."
  (or ngit-i18n-target
      (if (eq (car ngit-i18n--cache) repo) (cadr ngit-i18n--cache)
        (let ((name (if ngit-i18n-writing (ngit-i18n-commit-encoding repo)
                      (ngit-i18n-output-encoding repo))))
          (setq ngit-i18n--cache
                (cons repo (cons name (not (ngit-i18n-utf8-p name)))))
          name))))

(defun ngit-i18n-charset ()
  "The charset name mail headers give for the commits read."
  (or ngit-i18n-target (cadr ngit-i18n--cache) "UTF-8"))

(autoload 'ngit-reencode-commit "ngit-reencode")
(autoload 'ngit-reencode-commit-body "ngit-reencode")

(defun ngit-i18n-recode (repo data)
  "Commit DATA as a commit copying from it reads it."
  (let ((from (ngit-header (ngit-parse-commit data) "encoding"))
        (to (ngit-i18n-commit-encoding repo)))
    (if (or from (not (ngit-i18n-utf8-p to)))
        (ngit-reencode-commit data from to)
      data)))

(defun ngit-i18n-commit-object (repo body)
  "The commit object to write for BODY."
  (if (and (ngit-i18n-utf8-p (ngit-i18n-commit-encoding repo))
           (or (multibyte-string-p body) (not (string-match-p "[^\000-\177]" body))))
      body
    (ngit-reencode-commit-body repo body)))

(defun ngit-i18n-shown (body)
  "What the summary of a new commit shows of its object BODY.
Return (MESSAGE . PARSED): the message in UTF-8, the headers as written."
  (let* ((body (if (multibyte-string-p body) (encode-coding-string body 'utf-8) body))
         (parsed (ngit-parse-commit body))
         (from (ngit-header parsed "encoding")))
    (cons (plist-get (if from
                         (ngit-parse-commit (ngit-reencode-commit body from "UTF-8"))
                       parsed)
                     :message)
          parsed)))

(defun ngit-i18n-summary (repo subject author)
  "SUBJECT of a commit summary, AUTHOR being named after it or nil.
Git converts both as one string, so neither is converted when one cannot be."
  (let ((to (ngit-i18n-output-encoding repo)))
    (if (or (ngit-i18n-utf8-p to) (equal to ""))
        subject
      (require 'ngit-reencode)
      (let ((all (ngit-reencode-string (concat subject "\n" author) "UTF-8" to)))
        (if all (substring all 0 (ngit--byte-pos all ?\n 0)) subject)))))

(defun ngit-i18n-raw-message (repo hex)
  "The unconverted message of commit HEX."
  (plist-get (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex hex)))) :message))


(defun ngit-parse-tree (data)
  "Parse tree DATA into a list of (MODE NAME BIN)."
  (let ((pos 0) (n (length data)) (entries nil))
    (while (< pos n)
      (let* ((sp (ngit--byte-pos data ?\s pos))
             (nul (ngit--byte-pos data 0 sp)))
        (push (list (substring data pos sp)
                    (substring data (1+ sp) nul)
                    (substring data (1+ nul) (+ nul 1 ngit-hash-raw)))
              entries)
        (setq pos (+ nul 1 ngit-hash-raw))))
    (nreverse entries)))

(defun ngit-mode-type (mode)
  (cond ((string= mode "40000") "tree")
        ((string= mode "160000") "commit")
        (t "blob")))

(provide 'ngit-store)

;;; ngit-store.el ends here
