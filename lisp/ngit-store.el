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
    (ngit--discovery-expand (substring line 8) dir)))

(defun ngit--make-repo (gitdir toplevel)
  (let* ((cfile (expand-file-name "commondir" gitdir))
         (common (if (file-exists-p cfile)
                     (file-name-as-directory
                      (expand-file-name (ngit--trim-eol (ngit--read-file cfile))
                                        gitdir))
                   gitdir)))
    (vector gitdir common toplevel nil nil nil nil nil)))

(defun ngit--discovery-config (repo key)
  "Return the final repository-local value for KEY in REPO.
Ignore global and command-line config while selecting a work tree."
  (require 'ngit-config)
  (ngit--config-startup repo)
  (let* ((entries ngit--config-startup-entries)
         (linked (not (equal (directory-file-name (ngit-repo-gitdir repo))
                             (directory-file-name (ngit-repo-commondir repo)))))
         (worktree-config
          (let ((enabled nil))
            (dolist (entry entries)
              (when (string= (car entry) "extensions.worktreeconfig")
                (setq enabled (ngit--config-boolean-value
                               (cdr entry) "extensions.worktreeconfig"))))
            enabled))
         (value nil))
    (when (and linked (not worktree-config)
               (member key '("core.bare" "core.worktree")))
      (setq entries nil))
    (when worktree-config
      (setq entries
            (append entries
                    (ngit--config-read
                     (expand-file-name "config.worktree" (ngit-repo-gitdir repo))
                     repo nil))))
    (dolist (entry entries)
      (when (string= (car entry) key) (setq value (cdr entry))))
    value))

(defun ngit--discovery-expand (path base)
  "Expand PATH relative to BASE without interpreting a leading tilde."
  (file-name-as-directory
   (expand-file-name (if (file-name-absolute-p path) path (concat "./" path)) base)))

(defconst ngit--discovery-sys-chdir-number 80 "Linux x86-64 chdir(2).")
(defconst ngit--discovery-sys-getcwd-number 79 "Linux x86-64 getcwd(2).")

(defun ngit--discovery-sys-chdir (path)
  "Call the kernel chdir syscall with PATH exactly as supplied."
  (let ((owner (nl-ffi-memory-cstring (encode-coding-string path 'utf-8))))
    (unwind-protect
        (syscall-direct ngit--discovery-sys-chdir-number (nl-ffi-memory-address owner) 0 0 0 0 0)
      (nl-ffi-memory-release owner))))

(defun ngit--discovery-current-directory ()
  "Return the process cwd as reported by the kernel, without Lisp path cleanup."
  (let* ((buffer (ngit-native--buffer 3 4096))
         (address (nl-ffi-memory-address buffer))
         (size (syscall-direct ngit--discovery-sys-getcwd-number address 4096 0 0 0 0)))
    (unless (> size 0)
      (error "Unable to read current working directory"))
    (directory-file-name
     (decode-coding-string (ptr-read-bytes address (1- size)) 'utf-8))))

(defun ngit--discovery-chdir (path base)
  "Validate PATH by asking the kernel to chdir to it, relative to BASE.
Return [T ABSOLUTE-CWD 0] on success or [NIL ERRNO] on failure.
Unlike Lisp path predicates, this preserves missing and `..' components."
  (if (ngit-windows-p)
      (let ((target (if (file-name-absolute-p path) path (concat base path))))
        (if (file-directory-p target)
            (vector t (directory-file-name (file-truename target)) 0)
          (vector nil (if (file-exists-p target) 20 2))))
    (let* ((old (ngit--discovery-current-directory))
           (target (if (file-name-absolute-p path) path (concat base path)))
           (rc (ngit--discovery-sys-chdir target))
           (entered (= rc 0))
           (result (if (< rc 0) (vector nil (- rc))
                     (condition-case nil
                         (vector t (ngit--discovery-current-directory) 0)
                       (error (vector nil 2)))))
           (restore (and entered (ngit--discovery-sys-chdir old))))
      (when (and restore (< restore 0))
        (error "Unable to restore current working directory"))
      result)))

(defun ngit--discovery-raw-file-p (path)
  "Return non-nil if PATH names a regular file after raw kernel traversal."
  (if (ngit-windows-p)
      (file-regular-p path)
    (let ((fd (ngit-native-fd-open path
                                   (logior ngit-native--o-rdonly-cloexec #o4000))))
      (when (>= fd 0)
        (unwind-protect
            (file-regular-p path)
          (ngit-native-fd-close fd))))))

(defun ngit--discovery-errno-string (errno)
  "Return the strerror text for common directory setup ERRNO values."
  (or (cdr (assq errno '((1 . "Operation not permitted")
                         (2 . "No such file or directory")
                         (5 . "Input/output error")
                         (13 . "Permission denied")
                         (20 . "Not a directory")
                         (40 . "Too many levels of symbolic links"))))
      "Input/output error"))

(defun ngit--discovery-posix-truename (path)
  "Resolve symlink and `..' components in absolute POSIX PATH."
  (let ((parts (split-string path "/" t)) (resolved nil) (links 0))
    (while parts
      (let* ((part (pop parts))
             (candidate (concat "/" (mapconcat #'identity (append resolved (list part)) "/")))
             (target (unless (member part '("." "..")) (file-symlink-p candidate))))
        (cond
         ((string= part "."))
         ((string= part "..") (setq resolved (butlast resolved)))
         (target
          (setq links (1+ links))
          (when (> links 40) (error "ngit: too many symbolic links in work tree path"))
          (when (file-name-absolute-p target) (setq resolved nil))
          (setq parts (append (split-string target "/" t) parts)))
         (t (setq resolved (append resolved (list part)))))))
    (concat "/" (mapconcat #'identity resolved "/"))))

(defun ngit--discovery-worktree-path (path base)
  "Select work-tree PATH relative to BASE, resolving symlinks as Git does."
  (let* ((absolute (and (not (string-prefix-p "~" path))
                        (file-name-absolute-p path)))
         (raw (if absolute path
                (concat (file-name-as-directory base) path)))
         (expanded (if absolute path
                     (expand-file-name (concat "./" path) base))))
    (file-name-as-directory
     (cond
      ((and (file-directory-p raw) (string-prefix-p "/" raw)
            (not (and (fboundp 'ngit-windows-p) (ngit-windows-p))))
       (ngit--discovery-posix-truename raw))
      ((file-directory-p raw) (file-truename raw))
      (t expanded)))))

(defun ngit--discovery-bool (repo key default)
  "Read repository-local boolean KEY, using DEFAULT when it is unset."
  (let ((value (ngit--discovery-config repo key)))
    (if (null value)
        (if (and ngit--bare-option (string= key "core.bare")) t default)
      (ngit--config-boolean-value value key))))

(defun ngit--discovery-worktree (repo cwd &optional implicit)
  "Select REPO's work tree from CWD using explicit setup rules.
When IMPLICIT is non-nil, a non-bare repository without a configured
work tree uses CWD unless GIT_IMPLICIT_WORK_TREE disables that fallback.
This follows setup_explicit_git_dir in setup.c."
  (let ((environment (getenv "GIT_WORK_TREE"))
        (bare (ngit--discovery-bool repo "core.bare" nil))
        (configured (ngit--discovery-config repo "core.worktree")))
    (cond
     ((and environment (string= environment ""))
      (error "fatal: The empty string is not a valid path"))
     ((and environment (not (string= environment "")))
      (ngit--discovery-worktree-path environment cwd))
     (bare nil)
     ((stringp configured)
      (ngit--discovery-worktree-path configured (ngit-repo-gitdir repo)))
     ((and implicit
           (let ((value (getenv "GIT_IMPLICIT_WORK_TREE")))
             (or (null value)
                 (ngit--config-boolean-value value "GIT_IMPLICIT_WORK_TREE" t))))
      (file-name-as-directory cwd))
     (t nil))))

(defun ngit--discovered-repo (gitdir cwd &optional default-tree)
  "Build a discovered repository at GITDIR from invocation CWD.
DEFAULT-TREE is the containing work tree for an ordinary .git entry.
This follows setup_discovered_git_dir and setup_bare_git_dir in setup.c."
  (let* ((repo (ngit--make-repo gitdir default-tree))
         (environment (getenv "GIT_WORK_TREE"))
         (configured (ngit--discovery-config repo "core.worktree"))
         (override (or environment configured)))
    (when (and default-tree (ngit--discovery-bool repo "core.bare" nil))
      (aset repo 2 nil))
    (when override
      (aset repo 2 (ngit--discovery-worktree repo cwd)))
    repo))

(defun ngit--git-directory-p (dir)
  "Non-nil if DIR holds a repository, as setup.c's is_git_directory:
HEAD, and objects and refs in the common directory.  An empty or partial
.git directory does not stop the search for a repository."
  (let* ((cfile (expand-file-name "commondir" dir))
         (common (if (file-exists-p cfile)
                     (expand-file-name (ngit--trim-eol (ngit--read-file cfile)) dir)
                   dir)))
    (and (or (file-exists-p (expand-file-name "HEAD" dir))
             (file-symlink-p (expand-file-name "HEAD" dir)))
         (file-directory-p (expand-file-name "objects" common))
         (file-directory-p (expand-file-name "refs" common)))))

(defun ngit-discover (&optional dir)
  "Return the repository containing DIR (default `default-directory').
Honors GIT_DIR.  Signals an error outside a repository."
  (let* ((cwd (file-name-as-directory (expand-file-name (or dir default-directory))))
         (env (getenv "GIT_DIR")))
    (when (and ngit--bare-option (equal env ""))
      (error "%s" "fatal: not a git repository: ''"))
    (if (and env (not (string= env "")))
        (let* ((raw-path (if (file-name-absolute-p env) env (concat cwd env)))
               (path (if ngit--bare-option
                         (let ((checked (ngit--discovery-chdir env cwd)))
                           (cond
                            ((aref checked 0)
                             (file-name-as-directory (aref checked 1)))
                            ((ngit--discovery-raw-file-p raw-path)
                             (file-name-as-directory raw-path))
                            (t (error "%s" (format "fatal: not a git repository: '%s'" env)))))
                       (ngit--discovery-expand env cwd)))
               (gitfile (directory-file-name path))
               (gitdir (if (file-regular-p gitfile)
                           (ngit--gitdir-from-file gitfile
                                                   (file-name-directory gitfile))
                         path))
               (repo (ngit--make-repo gitdir nil)))
          (when (and ngit--bare-option (not (ngit--git-directory-p gitdir)))
            (error "%s" (format "fatal: not a git repository: '%s'" env)))
          (aset repo 2 (ngit--discovery-worktree repo cwd t))
          repo)
      (let ((d cwd) (found nil))
        (while (and d (not found))
          (let ((dotgit (expand-file-name ".git" d)))
            (cond
             ((and (file-directory-p dotgit) (ngit--git-directory-p dotgit))
              (setq found (ngit--discovered-repo (file-name-as-directory dotgit) cwd d)))
             ((file-regular-p dotgit)
              (setq found (ngit--discovered-repo
                           (ngit--gitdir-from-file dotgit d) cwd d)))
             ((and (file-regular-p (expand-file-name "HEAD" d))
                   (file-directory-p (expand-file-name "objects" d))
                   (file-directory-p (expand-file-name "refs" d)))
              (setq found (ngit--discovered-repo d cwd)))
             (t
              (let ((parent (file-name-directory (directory-file-name d))))
                (setq d (and parent (not (string= parent d)) parent)))))))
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
            (let ((dir (expand-file-name "objects/pack" (ngit-repo-commondir repo))))
              (and (file-directory-p dir)
                   (mapcar #'ngit--open-pack
                           (sort (directory-files dir t "\\.idx\\'") #'string<)))))))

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
                        (lo (* 20 (car r))) (hi (* 20 (cdr r))))
                   (cond
                    ((= lo hi) "")
                    ((and (<= (aref pack 2) ngit--pack-small-table)
                          (or (gethash 'table cache)
                              (> (hash-table-count cache) 16)))
                     (substring (or (gethash 'table cache)
                                    (puthash 'table
                                             (ngit-native-read-bytes
                                              (aref pack 1) 1032 (* 20 (aref pack 2)))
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
  (let ((lo 0) (hi (/ (length slice) 20)) (k (length key)))
    (if (< k 2)
        (while (< lo hi)
          (let ((mid (/ (+ lo hi) 2)))
            (if (ngit--slice-less-p slice (* 20 mid) key k)
                (setq lo (1+ mid))
              (setq hi mid))))
      (let ((k1 (aref key 1)))
        (while (< lo hi)
          (let* ((mid (/ (+ lo hi) 2))
                 (at (* 20 mid))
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
              (and size (>= size (+ 1032 (* 28 n) 40))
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
  (let ((b1 (aref bin 1)))
    ;; The second byte decides most probes without a call.
    (while (< lo hi)
      (let* ((mid (/ (+ lo hi) 2))
             (at (+ names (* 20 mid)))
             (b (ptr-read-u8 at 1)))
        (if (or (< b b1) (and (= b b1) (< (ngit--map-compare at bin k) 0)))
            (setq lo (1+ mid))
          (setq hi mid)))))
  lo)

(defun ngit--map-common-hex-digits (bin addr)
  "Number of leading hex digits shared by BIN and the name at ADDR."
  (let ((i 0))
    (while (and (< i 20) (= (aref bin i) (ptr-read-u8 addr i))) (setq i (1+ i)))
    (if (= i 20)
        40
      (+ (* 2 i) (if (= (/ (aref bin i) 16) (/ (ptr-read-u8 addr i) 16)) 1 0)))))

(defun ngit--pack-find (pack bin)
  "Return the index position of BIN in PACK, or nil."
  (let ((map (ngit--pack-map pack)))
    (if map
        (let* ((r (ngit--pack-range pack (aref bin 0)))
               (names (+ map 1032))
               (hi (min (cdr r) (aref pack 2)))
               (pos (ngit--map-lower-bound names (min (car r) hi) hi bin 20)))
          (and (< pos hi)
               (= 0 (ngit--map-compare (+ names (* 20 pos)) bin 20))
               pos))
      (ngit--pack-find-slice pack bin))))

(defun ngit--pack-find-slice (pack bin)
  "`ngit--pack-find' through the name table slice of BIN's first byte."
  (let* ((slice (ngit--pack-slice pack (aref bin 0)))
         (pos (ngit--slice-lower-bound slice bin))
         (at (* 20 pos)))
    (and (< at (length slice))
         (eq t (compare-strings slice at (+ 20 at) bin 0 20))
         (+ pos (car (ngit--pack-range pack (aref bin 0)))))))

(defun ngit--pack-offset (pack index)
  "Offset of the INDEXth entry of PACK; the 4-byte table is read once
unless the index is mapped."
  (let* ((n (aref pack 2))
         (map (ngit--pack-map pack))
         (off (if map
                  (let ((at (+ map 1032 (* 24 n) (* 4 index))))
                    (+ (* (ptr-read-u8 at 0) 16777216) (* (ptr-read-u8 at 1) 65536)
                       (* (ptr-read-u8 at 2) 256) (ptr-read-u8 at 3)))
                (ngit--be32 (or (aref pack 6)
                                (aset pack 6 (ngit-native-read-bytes
                                              (aref pack 1) (+ 1032 (* 24 n)) (* 4 n))))
                            (* 4 index)))))
    (if (zerop (logand off #x80000000))
        off
      (let ((s (ngit-native-read-bytes
                (aref pack 1) (+ 1032 (* 28 n) (* 8 (logand off #x7fffffff))) 8)))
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

(defun ngit--pack-entry (repo pack offset)
  "Return (TYPE . DATA) for the entry at OFFSET in PACK."
  (let ((cache (aref pack 5)))
    (or (gethash offset cache)
        (let* ((path (aref pack 0))
               (got (ngit-native-read-head path offset ngit--pack-head-size))
               (h (ngit-native-head-bytes (min got 32)))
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
                     (let* ((delta (ngit--pack-inflate path offset p size got))
                            (base (ngit--pack-entry repo pack (- offset rel))))
                       (cons (car base) (ngit--apply-delta (cdr base) delta)))))
                  ('ref-delta
                   (let* ((delta (ngit--pack-inflate path offset (+ p 20) size got))
                          (base (ngit-read-object repo (substring h p (+ p 20)))))
                     (cons (car base) (ngit--apply-delta (cdr base) delta))))
                  ((or 'commit 'tree 'blob 'tag)
                   (cons type (ngit--pack-inflate path offset p size got)))
                  (_ (error "ngit: bad pack entry type at %s:%d" path offset))))
          (when (> (hash-table-count cache) ngit--pack-cache-limit)
            (clrhash cache))
          (puthash offset result cache)))))

;;;; Objects

(defun ngit--objects-dir (repo)
  "REPO's objects directory with a trailing slash (cached)."
  (or (aref repo 5)
      (aset repo 5 (expand-file-name "objects/" (ngit-repo-commondir repo)))))

(defun ngit--loose-path (repo hex)
  (concat (ngit--objects-dir repo) (substring hex 0 2) "/" (substring hex 2)))

(defconst ngit--loose-head-size 65536
  "Loose objects up to this compressed size are read with one pread.")

(defun ngit--read-loose (repo hex)
  (let ((path (ngit--loose-path repo hex)))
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
  "Loose object names (38 digits) in objects/SUB: a hash table of the
names, plus under each two-digit prefix string the list of names that
start with it (`maphash' costs tens of milliseconds even on a small
table in NeLisp, so callers look lists up instead of iterating)."
  (let ((key (concat (ngit--objects-dir repo) sub)))
    (or (gethash key ngit--loose-names)
      (puthash key
               (let ((dir key) (table (make-hash-table :test 'equal)))
                 (when (file-directory-p dir)
                   (dolist (f (directory-files dir nil nil t))
                     (when (= (length f) 38)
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

(defun ngit--find-packed (repo bin)
  "Return (PACK . POSITION) of BIN in REPO's packs, or nil."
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
    (or memory loose
        (let ((hit (ngit--find-packed repo bin)))
          (and hit (ngit--pack-entry repo (car hit) (ngit--pack-offset (car hit) (cdr hit)))))
        (ngit--read-loose repo hex)
        (error "fatal: Not a valid object name %s" hex))))

(defun ngit-object-exists-p (repo bin)
  (or (ngit--find-packed repo bin)
      (file-exists-p (ngit--loose-path repo (ngit-hex bin)))))

(defun ngit-find-prefix (repo hex)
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
             (n (/ (length slice) 20))
             (more t))
        (while (and more (< pos n))
          (let ((at (* 20 pos)))
            (if (not (string= (substring slice at (+ at nbytes)) key))
                (setq more nil)
              (when (or (null nibble) (= (ash (aref slice (+ at nbytes)) -4) nibble))
                (let ((h (ngit-hex (substring slice at (+ at 20)))))
                  (unless (member h found) (push h found))))))
          (setq pos (1+ pos)))))
    (let ((dir (expand-file-name (concat "objects/" (substring hex 0 2))
                                 (ngit-repo-commondir repo)))
          (rest (substring hex 2)))
      (when (file-directory-p dir)
        (dolist (f (directory-files dir nil nil t))
          (when (and (= (length f) 38) (string-prefix-p rest f))
            (let ((h (concat (substring hex 0 2) f)))
              (unless (member h found) (push h found)))))))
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
  (let ((n (length data)))
    (when (and (> n 52) (eq (aref data 0) ?t) (eq (aref data 45) ?\n)
               (eq (aref data 4) ?\s))
      (let ((headers (list (cons "tree" (substring data 5 45))))
            (pos 46))
        (while (and (< (+ pos 48) n) (eq (aref data pos) ?p) (eq (aref data (+ pos 47)) ?\n)
                    (eq (aref data (+ pos 6)) ?\s))
          (push (cons "parent" (substring data (+ pos 7) (+ pos 47))) headers)
          (setq pos (+ pos 48)))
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

(defun ngit-parse-tree (data)
  "Parse tree DATA into a list of (MODE NAME BIN)."
  (let ((pos 0) (n (length data)) (entries nil))
    (while (< pos n)
      (let* ((sp (ngit--byte-pos data ?\s pos))
             (nul (ngit--byte-pos data 0 sp)))
        (push (list (substring data pos sp)
                    (substring data (1+ sp) nul)
                    (substring data (1+ nul) (+ nul 21)))
              entries)
        (setq pos (+ nul 21))))
    (nreverse entries)))

(defun ngit-mode-type (mode)
  (cond ((string= mode "40000") "tree")
        ((string= mode "160000") "commit")
        (t "blob")))

(provide 'ngit-store)

;;; ngit-store.el ends here
