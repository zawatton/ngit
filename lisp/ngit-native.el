;;; ngit-native.el --- native I/O and zlib for ngit -*- lexical-binding: t; -*-

;;; Commentary:

;; Native I/O works directly with mmap-backed buffers. Linux can use
;; NeLisp codec kernels or symbols from system libraries.

;;; Code:

(defvar ngit-native--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defvar ngit-nelisp-root
  (let ((env (getenv "NGIT_NELISP_ROOT"))
        (bundle (expand-file-name "../" ngit-native--dir)))
    (cond ((and env (not (equal env ""))) (file-name-as-directory env))
          ((file-exists-p (expand-file-name "packages/nl-ffi/src/nl-ffi.el" bundle)) bundle)
          (t (expand-file-name "../../nelisp/" ngit-native--dir))))
  "Root of the NeLisp checkout or bundle that provides packages/nl-ffi.")

(require 'ngit-windows (expand-file-name "ngit-windows.el" ngit-native--dir))

;; The object format of the repository in use.  Discovery sets these with
;; `ngit-hash-use' for every repository it opens; the defaults are SHA-1.
;; Loops over index or pack entries read a width into a local variable once.
(defvar ngit-hash-raw 20 "Bytes in a binary object name.")
(defvar ngit-hash-hex 40 "Digits in a hexadecimal object name.")
(defvar ngit-hash-name "sha1" "Object format name, as in extensions.objectFormat.")
(defvar ngit-hash-null "0000000000000000000000000000000000000000"
  "The all-zero object name in hex.")
(defvar ngit-hash-empty-tree "4b825dc642cb6eb9a060e54bf8d69288fbee4904")
(defvar ngit-hash-empty-blob "e69de29bb2d1d6434b8b29ae775ad8c2e48c5391")

(defmacro ngit-hash-preserve (&rest body)
  "Evaluate BODY, which may open another repository, keeping the format."
  (declare (indent 0) (debug t))
  `(let ((ngit-hash-name ngit-hash-name) (ngit-hash-raw ngit-hash-raw)
         (ngit-hash-hex ngit-hash-hex) (ngit-hash-null ngit-hash-null)
         (ngit-hash-empty-tree ngit-hash-empty-tree)
         (ngit-hash-empty-blob ngit-hash-empty-blob))
     ,@body))

(defun ngit-hash-use (name)
  "Select the object format NAME, \"sha1\" or \"sha256\"."
  (unless (equal name ngit-hash-name)
    (let ((long (equal name "sha256")))
      (setq ngit-hash-name (if long "sha256" "sha1")
            ngit-hash-raw (if long 32 20)
            ngit-hash-hex (if long 64 40)
            ngit-hash-null (make-string (if long 64 40) ?0)
            ngit-hash-empty-tree
            (if long "6ef19b41225c5369f1c104d45d8d85efa9b057b53b14b4b9b939dd74decc5321"
              "4b825dc642cb6eb9a060e54bf8d69288fbee4904")
            ngit-hash-empty-blob
            (if long "473a0f4c3be8a93681a267e3b1e9a7dcda1185436fe141f7749120a303721813"
              "e69de29bb2d1d6434b8b29ae775ad8c2e48c5391")))))

(defun ngit-native--defer-elf-loader (src)
  "Make nl-ffi load its ELF loader from SRC only when it is first used.
nl-ffi.el loads nl-ffi-loader.el (2400 lines, about a tenth of ngit's
startup) unless the feature is present, yet only a static runtime without
dlopen calls into it.  Autoload its entry points, provide the feature,
and answer `nl-ffi-loader-handle-p' with nil until the real loader
replaces it: no loader handle can exist before the loader is loaded."
  (unless (featurep 'nl-ffi-loader)
    (let ((file (expand-file-name "nl-ffi-loader.el" src)))
      (dolist (function '(nl-ffi-loader-open nl-ffi-loader-symbol
                          nl-ffi-loader--resolve-soname))
        (unless (fboundp function) (autoload function file)))
      (unless (fboundp 'nl-ffi-loader-handle-p)
        (defalias 'nl-ffi-loader-handle-p #'ignore))
      (provide 'nl-ffi-loader))))

(defun ngit-native--load-nl-ffi (src name &optional bundle-elc)
  "Load nl-ffi's file NAME from directory SRC.
tools/build-elc.sh compiles it into lisp/nl-ffi-cache/ under a name
carrying the source's size and modification time; load that byte code
when it matches, since NeLisp reads nl-ffi.el in 9 ms against 4 ms."
  (let* ((source (expand-file-name (concat name ".el") src))
         (attributes (file-attributes source))
         (compiled
          (cond (bundle-elc (concat source "c"))
                ((and attributes (not (getenv "NGIT_NO_ELC"))
                      (not (file-exists-p (expand-file-name ".bundle-elc" src))))
                 (expand-file-name
                  (format "nl-ffi-cache/%s-%d-%d.elc" name
                          (file-attribute-size attributes)
                          (truncate (float-time
                                     (file-attribute-modification-time attributes))))
                  ngit-native--dir)))))
    (load (if (and compiled (file-exists-p compiled)) compiled source) nil t)))

(defvar ngit-native--compiled-codecs nil
  "Whether to use the raw NeLisp codec kernels.")

(autoload 'ngit-codec-checksum-sha1 "ngit-codec-checksum")
(autoload 'ngit-codec-checksum-crc32 "ngit-codec-checksum")
(autoload 'ngit-codec-inflate "ngit-codec-inflate")
(autoload 'ngit-codec-deflate "ngit-codec-deflate")

(autoload 'ngit-native-object-id "ngit-native-codec-stream")
(autoload 'ngit-native-object-id-pointer "ngit-native-codec-stream")
(autoload 'ngit-native-sha1-stream-open "ngit-native-codec-stream")
(autoload 'ngit-native-sha1-stream-update "ngit-native-codec-stream")
(autoload 'ngit-native-sha1-stream-final "ngit-native-codec-stream")
(autoload 'ngit-native-sha1-stream-close "ngit-native-codec-stream")
(autoload 'ngit-native--inflate-raw-library "ngit-native-codec-stream")

(declare-function ngit-main--bundle-elc-p "ngit-main" (dir))

(unless (ngit-windows-p)
  (let* ((src (expand-file-name "packages/nl-ffi/src/" ngit-nelisp-root))
         (bundle-elc (and (not (getenv "NGIT_NO_ELC"))
                          (fboundp 'ngit-main--bundle-elc-p)
                          (ngit-main--bundle-elc-p src))))
    (ngit-native--defer-elf-loader src)
    ;; Load memory first so nl-ffi.el can also load from its byte-code cache.
    (unless (featurep 'nl-ffi-memory) (ngit-native--load-nl-ffi src "nl-ffi-memory" bundle-elc))
    (unless (featurep 'nl-ffi) (ngit-native--load-nl-ffi src "nl-ffi" bundle-elc))))

(defvar ngit-native--direct (make-hash-table :test 'equal))
(defvar ngit-native--lookup-unavailable nil)
(defvar ngit-native--library-handles (make-hash-table :test 'equal))

(declare-function nl-ffi--dlopen "ext:nelisp" (soname))
(declare-function ptr-write-u32 "ext:nelisp" (address offset value))

(defun ngit-native--library-symbol (soname symbol)
  "Resolve SYMBOL in the running process or open SONAME on first use."
  (if (or ngit-native--lookup-unavailable (not (fboundp 'nl-ffi--dlsym)))
      0
    (condition-case err
        (let ((address (nl-ffi--dlsym 0 symbol)))
          (if (/= address 0) address
            (let ((handle (gethash soname ngit-native--library-handles)))
              (unless handle
                (setq handle
                      (puthash soname
                               (condition-case nil
                                   (nl-ffi--dlopen soname)
                                 (nl-ffi-library-open-failed 0))
                               ngit-native--library-handles)))
              (if (zerop handle) 0 (nl-ffi--dlsym handle symbol)))))
      (nl-ffi-unavailable
       (setq ngit-native--lookup-unavailable err)
       0))))

(defvar ngit-native--skip-zlib nil)
(defvar ngit-native--skip-gnutls nil)

(defun ngit-native-read-environment ()
  "Read the codec settings; a startup image calls this in the new process."
  (setq ngit-native--compiled-codecs
        (and (eq system-type 'gnu/linux) (equal (getenv "NGIT_NATIVE_CODECS") "1"))
        ngit-native--skip-zlib (getenv "NGIT_TEST_MISSING_LIBZ")
        ngit-native--skip-gnutls (getenv "NGIT_TEST_MISSING_GNUTLS")))
(ngit-native-read-environment)

(defun ngit-native--resolve (symbol)
  "Resolve codec SYMBOL from the current process or a system library."
  (if (ngit-windows-p)
      (let* ((name (if (string-prefix-p "SHA1" symbol) "libcrypto-3-x64.dll" "zlib1.dll"))
             (directory (getenv "NGIT_WINDOWS_DLL_DIR")))
        (ngit-win-symbol (if (and directory (not (equal directory "")))
                             (expand-file-name name directory) name) symbol))
    (cond (ngit-native--compiled-codecs 0)
          ((string-prefix-p "gnutls_" symbol)
           (if ngit-native--skip-gnutls 0
             (ngit-native--library-symbol "libgnutls.so.30" symbol)))
          ((member symbol '("adler32" "compress2" "crc32" "deflate" "deflateEnd"
                            "deflateInit2_" "inflate" "inflateEnd" "inflateInit2_"
                            "uncompress" "uncompress2" "zlibVersion"))
           (if ngit-native--skip-zlib 0
             (ngit-native--library-symbol "libz.so.1" symbol)))
          (t 0))))

(defun ngit-native--codec-address (symbol)
  (or (gethash symbol ngit-native--direct)
      (puthash symbol (ngit-native--resolve symbol) ngit-native--direct)))

(defconst ngit-native--sys-close 3)
(defconst ngit-native--sys-open 2)
(defconst ngit-native--sys-pread64 17)
(defconst ngit-native--sys-pwrite64 18)
(defconst ngit-native--sys-memfd-create 319)
(defconst ngit-native--sys-getpid 39)
(defconst ngit-native--sys-umask 95)
(defconst ngit-native--sys-utimensat 280)
(defconst ngit-native--o-rdonly-cloexec #o2000000)

(defun ngit-native-set-file-times (path seconds)
  "Set PATH's access and modification times to SECONDS since the epoch.
Return nil if setting timestamps is unsupported or fails."
  (cond
   ((fboundp 'set-file-times)
    (condition-case nil
        (progn (set-file-times path seconds) t)
      (file-error nil)))
   ((eq system-type 'gnu/linux)
    (let ((name (nl-ffi-memory-cstring (encode-coding-string path 'utf-8)))
          (times (ngit-native--buffer 0 32)))
      (unwind-protect
          (let ((address (nl-ffi-memory-address times)))
            (ptr-write-u64 address 0 seconds)
            (ptr-write-u64 address 8 0)
            (ptr-write-u64 address 16 seconds)
            (ptr-write-u64 address 24 0)
            (zerop (syscall-direct ngit-native--sys-utimensat
                                   -100 (nl-ffi-memory-address name) address 0 0 0)))
        (nl-ffi-memory-release name))))))

(defun ngit-native--windows-errno-result (result)
  "Convert a failed CRT RESULT into Linux-style negative errno."
  (if (< result 0) (- (ngit-win-errno)) result))

(defun ngit-native-fd-open (path flags &optional mode)
  "Open PATH using Linux flag vocabulary and return a descriptor."
  (if (ngit-windows-p)
      (progn
       (unless (= 0 (logand flags (lognot #o2003303)))
         (error "ngit: unsupported Windows open flags %o" flags))
       (ngit-native--windows-errno-result
        (ngit-win-open path
                     (logior (logand flags 3)
                             (if (/= 0 (logand flags #o100)) #x100 0)
                             (if (/= 0 (logand flags #o200)) #x400 0)
                             (if (/= 0 (logand flags #o1000)) #x200 0)
                             (if (/= 0 (logand flags #o2000)) #x8 0))
                     (or mode #o666))))
    (let ((owner (nl-ffi-memory-cstring (encode-coding-string path 'utf-8))))
      (unwind-protect
          (syscall-direct 2 (nl-ffi-memory-address owner) flags (or mode 0) 0 0 0)
        (nl-ffi-memory-release owner)))))

(defun ngit-native-fd-read (fd address count)
  (if (ngit-windows-p)
      (ngit-native--windows-errno-result
       (ngit-win-signed32 (ngit-win-call "ucrtbase.dll" "_read" fd address count)))
    (syscall-direct 0 fd address count 0 0 0)))

(defun ngit-native-fd-write (fd address count)
  (if (ngit-windows-p)
      (ngit-native--windows-errno-result
       (ngit-win-signed32 (ngit-win-call "ucrtbase.dll" "_write" fd address count)))
    (syscall-direct 1 fd address count 0 0 0)))

(defun ngit-native-fd-close (fd)
  (if (ngit-windows-p)
      (ngit-native--windows-errno-result
       (ngit-win-signed32 (ngit-win-call "ucrtbase.dll" "_close" fd)))
    (syscall-direct 3 fd 0 0 0 0 0)))

(defun ngit-native-fd-pread (fd address count offset)
  (if (ngit-windows-p)
      (ngit-native--windows-errno-result (ngit-win-pread fd address count offset))
    (syscall-direct 17 fd address count offset 0 0)))

(defvar ngit-native--umask nil
  "Process umask, read and restored once on first use.")

(defun ngit-native-creation-mode (mode)
  "Return creation MODE masked by the cached process umask."
  (unless (or (ngit-windows-p) ngit-native--umask)
    (let ((mask (syscall-direct ngit-native--sys-umask 0 0 0 0 0 0)))
      (syscall-direct ngit-native--sys-umask mask 0 0 0 0 0)
      (setq ngit-native--umask mask)))
  (logand mode (lognot (or ngit-native--umask 0))))

(defconst ngit-native--z-ok 0)
(defconst ngit-native--z-data-error -3)
(defconst ngit-native--z-buf-error -5)

(defmacro ngit-native--with-memory (spec &rest body)
  "Bind (VAR SIZE) to an external memory owner around BODY, then release it."
  (declare (indent 1))
  (let ((var (car spec)))
    `(let ((,var (nl-ffi-memory-allocate (max 1 ,(cadr spec)))))
       (unwind-protect (progn ,@body)
         (nl-ffi-memory-release ,var)))))

(defvar ngit-native--sizes (make-hash-table :test 'equal))

(defun ngit-native-file-size (path)
  "Return the size in bytes of PATH (cached; git object files are immutable)."
  (or (gethash path ngit-native--sizes)
      (puthash path (file-attribute-size (file-attributes path)) ngit-native--sizes)))

(defvar ngit-native--fds (make-hash-table :test 'equal)
  "Open read-only descriptors keyed by path; kept for the process lifetime.")

(defvar ngit-native--buffers (make-vector 5 nil)
  "Reusable external buffers: 0 read/source, 1 inflate destination,
2 length words, 3 C strings, 4 loose object input.")

(defvar ngit-native--addresses (make-vector 5 0)
  "The address of each owner in `ngit-native--buffers'.
`nl-ffi-memory-address' costs about 1.2 us, and reading one commit used
to ask for four addresses.")

(defun ngit-native--buffer (slot size)
  "Return the owner in SLOT, regrown to hold at least SIZE bytes."
  (let ((owner (aref ngit-native--buffers slot)))
    (if (and owner (>= (aref owner 3) size))
        owner
      (when owner (nl-ffi-memory-release owner))
      (let ((new (nl-ffi-memory-allocate (max size 4096 (if owner (* 2 (aref owner 3)) 0)))))
        (aset ngit-native--addresses slot (nl-ffi-memory-address new))
        (aset ngit-native--buffers slot new)))))

(defun ngit-native--buffer-address (slot size)
  "Address of the owner in SLOT, regrown to hold at least SIZE bytes."
  (ngit-native--buffer slot size)
  (aref ngit-native--addresses slot))

(defun ngit-native-read-stdin ()
  "Read standard input to its end; return the bytes as a unibyte string."
  (let ((addr (ngit-native--buffer-address 0 65536)) parts done)
    (while (not done)
      (let ((n (ngit-native-fd-read 0 addr 65536)))
        (cond ((< n 0) (error "ngit: stdin read failed (errno %d)" (- n)))
              ((= n 0) (setq done t))
              (t (push (ptr-read-bytes addr n) parts)))))
    (apply #'concat (nreverse parts))))

(defvar ngit-native-interrupt-fd nil
  "Signal descriptor used by a command that must unwind on interruption.")

(defvar ngit-native-interrupt-mask nil
  "Original signal mask address to restore in a forked child.")

(define-error 'ngit-native-interrupt "Interrupted")

(defvar ngit-native-interrupt-ignored nil
  "Signal numbers that are read and dropped, as while an editor runs.")

(defun ngit-native-call-with-interrupts (function)
  "Call FUNCTION with Linux signals deferred until its locks can be released.
`ngit-native-check-interrupt' then turns a pending signal into an error."
  (if (ngit-windows-p) (funcall function)
    (ngit-native--with-memory (memory 16)
      (let* ((mask (nl-ffi-memory-address memory))
             (saved (+ mask 8))
             (ngit-native-interrupt-mask saved)
             ngit-native-interrupt-fd)
        ;; HUP, INT, QUIT, PIPE and TERM.
        (ptr-write-u64 mask 0 #x5007)
        (unless (= 0 (syscall-direct 14 0 mask saved 8 0 0))
          (error "ngit: cannot defer signals"))
        (unwind-protect
            (progn
              (setq ngit-native-interrupt-fd
                    (syscall-direct 289 -1 mask 8 #o2004000 0 0))
              (when (< ngit-native-interrupt-fd 0)
                (error "ngit: cannot open signal descriptor"))
              (funcall function))
          (when (and ngit-native-interrupt-fd (>= ngit-native-interrupt-fd 0))
            (ngit-native-fd-close ngit-native-interrupt-fd))
          (syscall-direct 14 2 saved 0 8 0 0))))))

(defun ngit-native-check-interrupt (&optional fd events timeout)
  "Check for a pending signal while polling FD for EVENTS.
When FD is nil, poll only the signal descriptor for TIMEOUT milliseconds."
  (when ngit-native-interrupt-fd
    (ngit-native--with-memory (memory 128)
      (let ((address (nl-ffi-memory-address memory)) (result -4))
        (ptr-write-u32 address 0 ngit-native-interrupt-fd)
        (ptr-write-u32 address 4 1)
        (when fd
          (ptr-write-u32 address 8 fd)
          (ptr-write-u32 address 12 events))
        (while (= result -4)
          (setq result (syscall-direct 7 address (if fd 2 1) (or timeout 0) 0 0 0)))
        (when (< result 0)
          (error "ngit: signal poll failed (errno %d)" (- result)))
        (when (/= 0 (ash (ptr-read-u32 address 4) -16))
          (unless (= 128 (ngit-native-fd-read ngit-native-interrupt-fd address 128))
            (error "ngit: cannot read pending signal"))
          (let ((number (ptr-read-u32 address 0)))
            (unless (memq number ngit-native-interrupt-ignored)
              (signal 'ngit-native-interrupt (list number)))))))))

(defun ngit-native-map-stdin-records (separator function &optional partial)
  "Call FUNCTION with each unibyte stdin record delimited by SEPARATOR.
Use PARTIAL instead for a final record without a separator, when supplied."
  (let ((pattern (regexp-quote separator)) parts)
    (ngit-native--with-memory (owner 65536)
      (let ((address (nl-ffi-memory-address owner)) count)
        (while (> (setq count (progn (ngit-native-check-interrupt 0 1 -1)
                                    (ngit-native-fd-read 0 address 65536))) 0)
          (let ((chunk (ptr-read-bytes address count)) (start 0) end)
            (while (setq end (string-match pattern chunk start))
              (push (substring chunk start end) parts)
              (setq start (1+ end))
              (funcall function (apply #'concat (nreverse parts)))
              (setq parts nil))
            (when (< start count)
              (push (substring chunk start) parts))))
        (when (< count 0)
          (error "ngit: stdin read failed (errno %d)" (- count)))
        (when parts
          (funcall (or partial function) (apply #'concat (nreverse parts))))))))

(defun ngit-native--write-bytes (addr bytes)
  "Copy unibyte BYTES to ADDR."
  (ptr-write-bytes addr bytes))

(defun ngit-native-hash-pointer (source length)
  "Return the repository's hash of LENGTH bytes at SOURCE."
  (let* ((windows (ngit-windows-p))
         (long (= ngit-hash-raw 32))
         (width ngit-hash-raw)
         (fn (ngit-native--codec-address (if windows "SHA1" "gnutls_hash_fast")))
         (out (ngit-native--buffer-address 2 32)))
    (cond
     (windows
      (when long (error "ngit: SHA-256 repositories are not supported on Windows"))
      (unless (and (> fn 0) (= out (ptr-call fn source length out 0 0 0)))
        (error "ngit: SHA-1 crypto failure"))
      (ptr-read-bytes out width))
     ;; GnuTLS numbers SHA-1 3 and SHA-256 6.
     ((and (> fn 0) (= 0 (ptr-call fn (if long 6 3) source length out 0 0)))
      (ptr-read-bytes out width))
     (long (concat (secure-hash 'sha256 (ptr-read-bytes source length) nil nil t)))
     (t (ngit-codec-checksum-sha1 source length)))))

(defun ngit-native-hash (bytes)
  "Return the repository's binary hash of BYTES."
  (let* ((length (length bytes))
         (source (ngit-native--buffer-address 0 length)))
    (ptr-write-bytes source bytes)
    (ngit-native-hash-pointer source length)))

(defun ngit-native-try-open (path)
  "Open PATH read-only and cache the descriptor; return nil when that fails."
  (or (gethash path ngit-native--fds)
      (if (ngit-windows-p)
          (let ((fd (ngit-win-open path 0 0)))
            (if (>= fd 0) (puthash path fd ngit-native--fds)
              (unless (memq (ngit-win-errno) '(2 3))
                (error "ngit: cannot open %s (errno %d)" path (ngit-win-errno)))))
       (let* ((bytes (encode-coding-string path 'utf-8))
             (addr (nl-ffi-memory-address
                    (ngit-native--buffer 3 (1+ (length bytes))))))
        (ngit-native--write-bytes addr bytes)
        (ptr-write-u8 addr (length bytes) 0)
        (let ((fd (syscall-direct ngit-native--sys-open addr
                                  ngit-native--o-rdonly-cloexec 0 0 0 0)))
          (and (>= fd 0) (puthash path fd ngit-native--fds)))))))

(defun ngit-native--open (path)
  (or (ngit-native-try-open path)
      (error "ngit: cannot open %s" path)))

(defun ngit-native--pread (path owner offset len)
  "Read up to LEN bytes of PATH at OFFSET into OWNER; return the count."
  (ngit-native--pread-at path (nl-ffi-memory-address owner) offset len))

(defun ngit-native--pread-at (path addr offset len)
  "Read up to LEN bytes of PATH at OFFSET to address ADDR; return the count."
  (let ((fd (ngit-native--open path))
        (done 0)
        (eof nil))
    (while (and (< done len) (not eof))
      (let ((n (if (ngit-windows-p)
                   (ngit-win-pread fd (+ addr done) (- len done) (+ offset done))
                 (syscall-direct ngit-native--sys-pread64 fd (+ addr done)
                                 (- len done) (+ offset done) 0 0))))
        (cond ((< n 0) (error "ngit: read %s failed (errno %d)" path (- n)))
              ((= n 0) (setq eof t))
              (t (setq done (+ done n))))))
    done))

(defconst ngit-native--sys-mmap 9)

(defun ngit-native-map-file (path size)
  "Map the first SIZE bytes of PATH read-only and return the address, or
nil where mapping is not used (only Linux) or fails.  The mapping lasts
for the process: callers map files Git never changes in place (pack
indexes are written to a new name and renamed), and must check SIZE
against the file so that no read falls past its end."
  (when (and (eq system-type 'gnu/linux) (> size 0))
    (let* ((fd (ngit-native--open path))
           ;; PROT_READ, MAP_PRIVATE.
           (addr (syscall-direct ngit-native--sys-mmap 0 size 1 2 fd 0)))
      (and (> addr 0) addr))))

(defun ngit-native-close (path)
  "Close the cached descriptor of PATH, if any (for files read once)."
  (let ((fd (gethash path ngit-native--fds)))
    (when fd
      (if (ngit-windows-p) (ngit-win-call "ucrtbase.dll" "_close" fd)
        (syscall-direct ngit-native--sys-close fd 0 0 0 0 0))
      (remhash path ngit-native--fds))))

(defun ngit-native-indexable (s)
  "Return a copy of S, a `ptr-read-bytes' string, that indexes fast.
NeLisp: in byte code, `aref' and `substring' on a string straight from
`ptr-read-bytes' run about 20 times slower than on a copy, while
`string-search' and `compare-strings' are unaffected (1 MiB, 9,500
`substring' calls: 20.7 ms against 0.8 ms).  From 256 bytes up,
`(substring S 0)' copies far faster than `concat': 1.1 against 14 ms
for 2.3 MB, 7 against 11 us for 1.5 KB; below that `concat' wins."
  (if (< (length s) 256) (concat s) (substring s 0)))

(defconst ngit-native--memfd-min 131072
  "Results from this size up come back through a memfd; see
`ngit-native--read-out'.  Below about 70 KB `ptr-read-bytes' is faster.")

(defvar ngit-native--memfd nil
  "nil before first use, else (PID . FD), FD being the memfd or `none'.
The pack indexer and checkout workers fork without exec and read objects
in parallel.  A child that kept its parent's memfd would write into the
same file at offset 0 as its siblings, so each process makes its own.")

(defun ngit-native--memfd ()
  "This process's memfd (close-on-exec), or `none' where there is none."
  (let ((pid (syscall-direct ngit-native--sys-getpid 0 0 0 0 0 0)))
    (unless (eql (car ngit-native--memfd) pid)
      (setq ngit-native--memfd (cons pid (ngit-native--memfd-create))))
    (cdr ngit-native--memfd)))

(defun ngit-native--memfd-create ()
  "Create a close-on-exec memfd; return it, or `none' where there is none."
  (or (and (eq system-type 'gnu/linux)
           (file-directory-p "/proc/self/fd")
           (let ((name (ngit-native--buffer-address 3 16)))
             (ptr-write-bytes name "ngit\0")
             (let ((fd (syscall-direct ngit-native--sys-memfd-create name 1 0 0 0 0)))
               (and (>= fd 0) fd))))
      'none))

(defun ngit-native--read-via-memfd (fd address n)
  "Copy the N bytes at ADDRESS to memfd FD and read them into a string.
Return nil, and stop using the memfd, when either step fails."
  (let ((done 0) (ok t))
    (while (and ok (< done n))
      (let ((w (syscall-direct ngit-native--sys-pwrite64 fd (+ address done) (- n done) done 0 0)))
        (if (> w 0) (setq done (+ done w)) (setq ok nil))))
    (or (and ok
             (condition-case nil
                 (with-temp-buffer
                   (set-buffer-multibyte nil)
                   (insert-file-contents-literally
                    (concat "/proc/self/fd/" (number-to-string fd)) nil 0 n)
                   (and (= (buffer-size) n) (buffer-string)))
               (error nil)))
        (progn (setcdr ngit-native--memfd 'none) nil))))

(defun ngit-native--read-out (address n)
  "Return the N bytes at ADDRESS as a string that indexes fast.
NeLisp's `ptr-read-bytes' copies about 180 MB/s, while writing the bytes
to a memfd and reading them back with `insert-file-contents-literally'
takes 4 against 14 ms for 2.3 MB, and its string needs no further copy."
  (let ((fd (and (>= n ngit-native--memfd-min) (ngit-native--memfd))))
    (or (and (integerp fd) (ngit-native--read-via-memfd fd address n))
        (ngit-native-indexable (ptr-read-bytes address n)))))

(defun ngit-native-lisp-copy (address n)
  "Return the N bytes at ADDRESS as a unibyte string meant for heavy indexing.
See `ngit-native-indexable'."
  (ngit-native-indexable (ptr-read-bytes address n)))

(defun ngit-native-read-bytes (path offset len)
  "Return up to LEN bytes of PATH starting at OFFSET as a unibyte string.
The string is an indexable copy (see `ngit-native-lisp-copy'): callers
search pack name tables and parse headers byte by byte."
  (if (<= len 0)
      ""
    (let* ((buf (ngit-native--buffer 0 len))
           (n (ngit-native--pread path buf offset len)))
      (ngit-native-lisp-copy (nl-ffi-memory-address buf) n))))

(defun ngit-native-read-file (path size)
  "Return up to SIZE bytes from the start of PATH as an indexable string.
See `ngit-native-lisp-copy': callers parse these files byte by byte."
  ;; A descriptor cached earlier may name a file since replaced by rename.
  (ngit-native-close path)
  (let* ((buf (ngit-native--buffer 0 size))
         (n (unwind-protect (ngit-native--pread path buf 0 size)
              (ngit-native-close path))))
    (ngit-native-lisp-copy (nl-ffi-memory-address buf) n)))

(defun ngit-native-write-stderr (string)
  "Write STRING to file descriptor 2 (`message' is silent in standalone)."
  (let ((bytes (encode-coding-string string 'utf-8)))
    (ngit-native--with-memory (buf (length bytes))
      (let ((addr (nl-ffi-memory-address buf)))
        (ngit-native--write-bytes addr bytes)
        (if (ngit-windows-p)
            (ngit-win-call "ucrtbase.dll" "_write" 2 addr (length bytes))
          (syscall-direct 1 2 addr (length bytes) 0 0 0))))))

(defun ngit-native-inflate-pointer (source length destination capacity &optional raw)
  "Inflate native buffers and return (STATUS CONSUMED PRODUCED)."
  (let ((fn (if raw 0 (ngit-native--codec-address "uncompress2"))))
    (if (= fn 0)
        (or (and raw (ngit-native--inflate-raw-library source length destination capacity))
            (ngit-codec-inflate source length destination capacity raw))
      (let* ((probe (and (= capacity 0) (not (ngit-windows-p))))
             (lens (ngit-native--buffer-address 2 (if probe 17 16))))
        (ptr-write-u64 lens 0 (if probe 1 capacity))
        (ptr-write-u64 lens 8 length)
        (let* ((rc (ptr-call fn (if probe (+ lens 16) destination) lens source (+ lens 8) 0 0))
               (windows (ngit-windows-p))
               (produced (if windows (ptr-read-u32 lens 0) (ptr-read-u64 lens 0)))
               (consumed (if windows (ptr-read-u32 lens 8) (ptr-read-u64 lens 8))))
          (list (if (and probe (> produced 0)) -5 (ngit-native--signed-status rc))
                consumed (if probe 0 produced)))))))

(defun ngit-native--signed-status (rc)
  (setq rc (logand rc #xffffffff))
  (if (>= rc #x80000000) (- rc #x100000000) rc))

(defvar ngit-native--last-inflate-message nil
  "Last diagnostic returned by zlib for a failed inflate operation.")

(defvar ngit-native--last-inflate-consumed nil)
(defvar ngit-native--last-inflate-end nil)
(defvar ngit-native--last-inflate-at-eof nil)

(defun ngit-native--inflate-error-message (source length destination capacity)
  "Return zlib's diagnostic for SOURCE inflated into DESTINATION.
The addresses point to the existing native buffers and are valid for this
call.  This path is used only after `uncompress2' reports malformed input."
  (let ((init (ngit-native--codec-address "inflateInit2_"))
        (inflate (ngit-native--codec-address "inflate"))
        (end (ngit-native--codec-address "inflateEnd"))
        (version (ngit-native--codec-address "zlibVersion")))
    (when (and (> init 0) (> inflate 0) (> end 0) (> version 0))
      (let ((stream (ngit-native--buffer-address 2 112)))
        (dotimes (i 14) (ptr-write-u64 stream (* 8 i) 0))
        (ptr-write-u64 stream 0 source)
        (ptr-write-u32 stream 8 length)
        (ptr-write-u64 stream 24 destination)
        (ptr-write-u32 stream 32 capacity)
        (let ((rc (ngit-native--signed-status
                   (ptr-call init stream 15 (ptr-call version 0 0 0 0 0 0)
                             112 0 0))))
          (when (= rc 0)
            (unwind-protect
                (progn
                  (ptr-call inflate stream 4 0 0 0 0)
                  (let ((message (ptr-read-u64 stream 48)))
                    (when (> message 0)
                      (let* ((bytes (ptr-read-bytes message 128))
                             (end (string-search (string 0) bytes)))
                        (decode-coding-string
                         (substring bytes 0 (or end (length bytes))) 'us-ascii)))))
              (ptr-call end stream 0 0 0 0 0))))))))

(defun ngit-native--inflate-once (src-len dst-cap &optional skip)
  "Inflate the read buffer and return (STATUS DATA . CONSUMED) on success."
  (let* ((da (ngit-native--buffer-address 1 dst-cap))
         (sa (+ (aref ngit-native--addresses 0) (or skip 0)))
         (fn (ngit-native--codec-address "uncompress2")))
    (if (and (> dst-cap 0) (> fn 0) (not (ngit-windows-p)))
        (let ((lens (ngit-native--buffer-address 2 16)))
          (ptr-write-u64 lens 0 dst-cap)
          (ptr-write-u64 lens 8 src-len)
          (let ((rc (ptr-call fn da lens sa (+ lens 8) 0 0)))
            (if (= rc 0)
                (cons 0 (cons (ngit-native--read-out da (ptr-read-u64 lens 0))
                              (ptr-read-u64 lens 8)))
              (setq ngit-native--last-inflate-consumed (ptr-read-u64 lens 8)
                    ngit-native--last-inflate-message
                    (ngit-native--inflate-error-message
                     sa src-len da dst-cap))
              (list (ngit-native--signed-status rc)))))
      (let ((r (ngit-native-inflate-pointer sa src-len da dst-cap)))
        (unless (= (car r) ngit-native--z-ok)
          (setq ngit-native--last-inflate-consumed (nth 1 r)
                ngit-native--last-inflate-message nil))
        (cons (car r)
              (and (= (car r) ngit-native--z-ok)
                   (cons (ngit-native--read-out da (nth 2 r)) (nth 1 r))))))))

(defun ngit-native-inflate-file (path offset &optional size)
  "Inflate the zlib stream of PATH that starts at OFFSET.
SIZE is the known inflated size (pack entries) or nil (loose objects).
Return (DATA . CONSUMED-COMPRESSED-BYTES)."
  (let* ((avail (- (ngit-native-file-size path) offset))
         (src-len (if size (min avail (+ size (/ size 8) 64)) avail))
         (dst-cap (or size (+ (* 4 avail) 1024)))
         (result nil))
    (while (not result)
      (let ((src (ngit-native--buffer-address 0 src-len)))
        (let* ((n (ngit-native--pread-at path src offset src-len))
               (r (ngit-native--inflate-once n dst-cap))
               (rc (car r)))
          (cond
           ((= rc ngit-native--z-ok) (setq result (cdr r)))
           ((and (= rc ngit-native--z-buf-error) (null size))
            (setq dst-cap (* 2 dst-cap)))
           ;; A truncated input reports Z_DATA_ERROR, or Z_BUF_ERROR when
           ;; the output is already full but the trailer is still missing.
           ((and (or (= rc ngit-native--z-data-error)
                     (and size (= rc ngit-native--z-buf-error)))
                 (< src-len avail))
            (setq src-len (min avail (* 2 src-len))))
           (t
            (setq ngit-native--last-inflate-end (+ offset (or ngit-native--last-inflate-consumed 0))
                  ngit-native--last-inflate-at-eof (>= ngit-native--last-inflate-end (+ offset avail)))
            (error "ngit: inflate of %s at %d failed (zlib %d)"
                   path offset rc))))))
    (when (and size (/= (length (car result)) size))
      (error "ngit: inflated %d bytes, expected %d (%s at %d)"
             (length (car result)) size path offset))
    result))

(defun ngit-native-read-head (path offset len)
  "Read up to LEN bytes of PATH at OFFSET into the read buffer.
Return the number of bytes read; see `ngit-native-head-bytes' and
`ngit-native-inflate-head'."
  (ngit-native--pread-at path (ngit-native--buffer-address 0 len) offset len))

(defun ngit-native-head-byte (i)
  "Return byte I of the read buffer without copying it."
  (ptr-read-u8 (aref ngit-native--addresses 0) i))

(defun ngit-native-head-bytes (n)
  "Return the first N bytes of the read buffer as a unibyte string."
  (ngit-native-lisp-copy (aref ngit-native--addresses 0) n))

(defun ngit-native-inflate-head (skip avail size)
  "Inflate the SIZE-byte stream at byte SKIP of the read buffer.
AVAIL bytes are available from SKIP.  Return the data, or nil when the
stream does not inflate from those bytes."
  (let ((r (ngit-native--inflate-once avail size skip)))
    (and (= (car r) ngit-native--z-ok)
         (= (length (cadr r)) size)
         (cadr r))))

(defun ngit-native-inflate-whole-head (n)
  "Inflate the N bytes in the read buffer, a whole zlib stream of unknown
inflated size.  Return the data, or nil when it does not inflate."
  (let ((cap (+ (* 4 n) 1024)) (result nil) (done nil))
    (while (not done)
      (let* ((r (ngit-native--inflate-once n cap))
             (rc (car r)))
        (cond ((= rc ngit-native--z-ok) (setq result (cadr r) done t))
              ((and (= rc ngit-native--z-buf-error) (< cap (* 64 1024 1024)))
               (setq cap (* 2 cap)))
              (t (setq done t)))))
    result))

(defun ngit-native-deflate-pointer (source length destination capacity level)
  "Deflate native buffers and return the number of bytes written."
  (let* ((fn (ngit-native--codec-address "compress2"))
         (result
          (if (= fn 0)
              (ngit-codec-deflate source length destination capacity level)
            (let ((lens (ngit-native--buffer-address 2 16)))
              (ptr-write-u64 lens 0 capacity)
              (cons (ngit-native--signed-status
                     (ptr-call fn destination lens source length level 0))
                    (if (ngit-windows-p) (ptr-read-u32 lens 0) (ptr-read-u64 lens 0)))))))
    (unless (= (car result) ngit-native--z-ok)
      (error "ngit: deflate failed (zlib %d)" (car result)))
    (cdr result)))

(defun ngit-native-deflate-file (path len level)
  "Return the first LEN bytes of PATH compressed as one zlib stream.
The data goes through a file because copying a Lisp string into
native memory costs a primitive call per four bytes."
  (let* ((src (ngit-native--buffer 0 len))
         (n (prog1 (ngit-native--pread path src 0 len)
              (ngit-native-close path)))
         (cap (+ n (ash n -12) (ash n -14) 64))
         (da (ngit-native--buffer-address 1 cap)))
    (unless (= n len) (error "ngit: short read from %s" path))
    (ptr-read-bytes da (ngit-native-deflate-pointer
                       (nl-ffi-memory-address src) n da cap level))))

(provide 'ngit-native)

;;; ngit-native.el ends here
