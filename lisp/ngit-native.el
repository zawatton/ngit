;;; ngit-native.el --- native I/O and zlib for ngit -*- lexical-binding: t; -*-

;;; Commentary:

;; NeLisp standalone has no zlib primitive and its interpreter is too slow
;; for a pure Lisp inflate, so ngit reads file ranges with raw syscalls into
;; mmap-backed external memory and inflates them with libz's `uncompress2'
;; through the nl-ffi dlsym path.  Lisp only ever sees the final unibyte
;; result via `ptr-read-bytes'.
;;
;; Linux uses direct syscalls; Windows uses the application's owned OS
;; adapter and native external compression/crypto DLLs.

;;; Code:

(defvar ngit-native--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defvar ngit-nelisp-root
  (let ((env (getenv "NGIT_NELISP_ROOT")))
    (if (and env (not (string= env "")))
        (file-name-as-directory env)
      (expand-file-name "../../nelisp/" ngit-native--dir)))
  "Root of the NeLisp checkout that provides packages/nl-ffi.")

(require 'ngit-windows (expand-file-name "ngit-windows.el" ngit-native--dir))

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

(defun ngit-native--load-nl-ffi (src name)
  "Load nl-ffi's file NAME from directory SRC.
tools/build-elc.sh compiles it into lisp/nl-ffi-cache/ under a name
carrying the source's size and modification time; load that byte code
when it matches, since NeLisp reads nl-ffi.el in 9 ms against 4 ms."
  (let* ((source (expand-file-name (concat name ".el") src))
         (attributes (file-attributes source))
         (compiled
          (and attributes (not (getenv "NGIT_NO_ELC"))
               (expand-file-name
                (format "nl-ffi-cache/%s-%d-%d.elc" name
                        (file-attribute-size attributes)
                        (truncate (float-time
                                   (file-attribute-modification-time attributes))))
                ngit-native--dir))))
    (load (if (and compiled (file-exists-p compiled)) compiled source) nil t)))

(unless (ngit-windows-p)
 (let ((src (expand-file-name "packages/nl-ffi/src/" ngit-nelisp-root)))
  (ngit-native--defer-elf-loader src)
  ;; Memory first: nl-ffi.el would load it from its own directory, which
  ;; is the cache when nl-ffi.el loads as byte code.
  (unless (featurep 'nl-ffi-memory) (ngit-native--load-nl-ffi src "nl-ffi-memory"))
  (unless (featurep 'nl-ffi) (ngit-native--load-nl-ffi src "nl-ffi")))

(ffi:library "libz.so.1")
;; `ffi:defun' is a macro of nl-ffi, which the host Emacs that compiles
;; this file does not load, so expand the definitions when they load.
(eval '(progn
         (ffi:defun ngit-native--sha1 "SHA1"
           [:pointer :pointer :uint64 :pointer]
           "SHA1(data, length, output).")
         (ffi:defun ngit-native--uncompress2 "uncompress2"
           [:sint32 :pointer :pointer :pointer :pointer]
           "uncompress2(dest, &destLen, source, &sourceLen).")
         (ffi:defun ngit-native--compress2 "compress2"
           [:sint32 :pointer :pointer :pointer :uint64 :sint32]
           "compress2(dest, &destLen, source, sourceLen, level)."))
      t))

(defvar ngit-native--sha1-context nil)
(defvar ngit-native--sha1-functions nil)

(defvar ngit-native--crypto nil
  "Non-nil once libcrypto has been declared to nl-ffi.")

(defun ngit-native--declare-crypto ()
  "Declare libcrypto to nl-ffi unless that was done already."
  (unless (or ngit-native--crypto (ngit-windows-p))
    (ffi:library "libcrypto.so.3")
    (setq ngit-native--crypto t)))

(defun ngit-native--resolve (symbol)
  "Resolve a compression or crypto entry for the current platform.
libcrypto is opened on the first SHA-1 lookup: commands that only read
refs or objects never hash, and opening it costs 1.6 ms."
  (if (ngit-windows-p)
      (let* ((crypto (string-prefix-p "SHA1" symbol))
             (name (if crypto "libcrypto-3-x64.dll" "zlib1.dll"))
             (directory (getenv "NGIT_WINDOWS_DLL_DIR")))
        (ngit-win-symbol (if (and directory (not (equal directory "")))
                             (expand-file-name name directory) name) symbol))
    (when (string-prefix-p "SHA1" symbol) (ngit-native--declare-crypto))
    (nl-ffi--resolve-via-dlsym symbol)))

(defvar ngit-native--direct (make-hash-table :test 'equal)
  "Resolved addresses of the zlib functions, for direct `ptr-call's.")

(defun ngit-native--zlib-call (symbol fallback &rest args)
  "Call zlib SYMBOL with ARGS (at most six integers) through `ptr-call'.
`ffi:defun' wrappers convert arguments, miss the build-time table and
re-resolve the symbol on every call, which costs most of a millisecond;
the address resolved once by nl-ffi's own lookup is equivalent.  Falls
back to FALLBACK, the `ffi:defun' wrapper, when that lookup is missing."
  (let ((addr (ngit-native--zlib-address symbol)))
    (if (zerop addr)
        (apply fallback args)
      (let ((padded (append args (make-list (- 6 (length args)) 0))))
        (apply #'ptr-call addr padded)))))

(defun ngit-native--zlib-address (symbol)
  "The resolved address of zlib SYMBOL, or 0 when it cannot be called directly."
  (or (gethash symbol ngit-native--direct)
      (puthash symbol
               (if (and (or (ngit-windows-p) (fboundp 'nl-ffi--resolve-via-dlsym)) (fboundp 'ptr-call))
                   (ngit-native--resolve symbol)
                 0)
               ngit-native--direct)))

(defconst ngit-native--sys-close 3)
(defconst ngit-native--sys-open 2)
(defconst ngit-native--sys-pread64 17)
(defconst ngit-native--sys-pwrite64 18)
(defconst ngit-native--sys-memfd-create 319)
(defconst ngit-native--sys-getpid 39)
(defconst ngit-native--sys-umask 95)
(defconst ngit-native--o-rdonly-cloexec #o2000000)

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

(defvar ngit-native--buffers (make-vector 4 nil)
  "Reusable external buffers: 0 read/source, 1 inflate destination,
2 length words, 3 C strings.  Allocation costs milliseconds here.")

(defvar ngit-native--addresses (make-vector 4 0)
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

(defun ngit-native-map-stdin-records (separator function)
  "Call FUNCTION with each unibyte stdin record delimited by SEPARATOR."
  (let ((pattern (regexp-quote separator)) parts)
    (ngit-native--with-memory (owner 65536)
      (let ((address (nl-ffi-memory-address owner)) count)
        (while (> (setq count (ngit-native-fd-read 0 address 65536)) 0)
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
          (funcall function (apply #'concat (nreverse parts))))))))

(defun ngit-native--write-bytes (addr bytes)
  "Copy unibyte BYTES to ADDR."
  (ptr-write-bytes addr bytes))

(defun ngit-native--sha1-fallback (&rest args)
  "Call the `ffi:defun' wrapper of SHA1 with ARGS, declaring libcrypto."
  (ngit-native--declare-crypto)
  (apply #'ngit-native--sha1 args))

(defun ngit-native-sha1 (bytes)
  "Return the twenty-byte SHA-1 of BYTES through the crypto library.
Standalone secure-hash is interpreted Lisp; hashing a received pack's
100,000 objects there dominates transport time.  Crypto, like zlib, is
an external library boundary rather than a delegated Git operation."
  (let* ((length (length bytes))
         (source (nl-ffi-memory-address (ngit-native--buffer 0 length)))
         (output (nl-ffi-memory-address (ngit-native--buffer 2 32))))
    (ptr-write-bytes source bytes)
    (ngit-native--zlib-call "SHA1" #'ngit-native--sha1-fallback source length output)
    (ptr-read-bytes output 20)))

(defun ngit-native-object-id (type data)
  "Return the binary Git object name of TYPE and unibyte DATA."
  (let ((address (nl-ffi-memory-address (ngit-native--buffer 0 (length data)))))
    (ptr-write-bytes address data)
    (ngit-native-object-id-pointer type address (length data))))

(defun ngit-native-object-id-pointer (type address length)
  "Hash a Git object already held at ADDRESS without copying its payload.
Use an independent SHA_CTX, header and digest allocation: inflate's source,
destination and length buffers remain live throughout this call."
  (unless ngit-native--sha1-context
    ;; OpenSSL's public SHA_CTX occupies 96 bytes.  Reserve 128 for the
    ;; context, then 32 for the digest and 96 for the small object header.
    (setq ngit-native--sha1-context (nl-ffi-memory-allocate 256)
          ngit-native--sha1-functions
          (vector (ngit-native--resolve "SHA1_Init")
                  (ngit-native--resolve "SHA1_Update")
                  (ngit-native--resolve "SHA1_Final")))
    (dotimes (i 3)
      (when (zerop (aref ngit-native--sha1-functions i))
        (error "ngit: missing SHA-1 crypto function"))))
  (let* ((context (nl-ffi-memory-address ngit-native--sha1-context))
         (digest (+ context 128)) (header-address (+ context 160))
         (header (concat (if (symbolp type) (symbol-name type) type) " "
                         (number-to-string length) "\0"))
         (functions ngit-native--sha1-functions))
    (when (> (length header) 96) (error "ngit: invalid object type"))
    (ptr-write-bytes header-address header)
    (unless (and (= 1 (ptr-call (aref functions 0) context 0 0 0 0 0))
                 (= 1 (ptr-call (aref functions 1) context header-address (length header) 0 0 0))
                 (= 1 (ptr-call (aref functions 1) context address length 0 0 0))
                 (= 1 (ptr-call (aref functions 2) digest context 0 0 0 0)))
      (error "ngit: SHA-1 crypto failure"))
    (ptr-read-bytes digest 20)))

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

(defun ngit-native--inflate-once (src-len dst-cap &optional skip)
  "Inflate SRC-LEN bytes of the read buffer (from byte SKIP) into a DST-CAP
buffer.  Return (RC . (DATA . CONSUMED)); DATA is nil unless RC is Z_OK.
DATA indexes fast (`ngit-native--read-out')."
  (let* ((da (ngit-native--buffer-address 1 dst-cap))
         (la (ngit-native--buffer-address 2 16))
         (sa (+ (aref ngit-native--addresses 0) (or skip 0)))
         (zlib (ngit-native--zlib-address "uncompress2")))
    (ptr-write-u64 la 0 dst-cap)
    (ptr-write-u64 la 8 src-len)
    (let ((rc (if (zerop zlib)
                  (ngit-native--uncompress2 da la sa (+ la 8))
                (ptr-call zlib da la sa (+ la 8) 0 0))))
      ;; The dlsym path returns :sint32 zero-extended; sign-extend it.
      (setq rc (logand rc #xffffffff))
      (when (>= rc #x80000000) (setq rc (- rc #x100000000)))
      (cons rc
            (and (= rc ngit-native--z-ok)
                 (cons (ngit-native--read-out da (if (ngit-windows-p) (ptr-read-u32 la 0) (ptr-read-u64 la 0)))
                       (if (ngit-windows-p) (ptr-read-u32 la 8) (ptr-read-u64 la 8))))))))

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
           (t (error "ngit: inflate of %s at %d failed (zlib %d)"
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

(defun ngit-native-deflate-file (path len level)
  "Return the first LEN bytes of PATH compressed as one zlib stream.
The data goes through a file because copying a Lisp string into
native memory costs a primitive call per four bytes."
  (let* ((src (ngit-native--buffer 0 len))
         (n (prog1 (ngit-native--pread path src 0 len)
              (ngit-native-close path)))
         (cap (+ n (ash n -12) (ash n -14) 64))
         (da (nl-ffi-memory-address (ngit-native--buffer 1 cap)))
         (la (nl-ffi-memory-address (ngit-native--buffer 2 16))))
    (ptr-write-u64 la 0 cap)
    (let ((rc (logand (ngit-native--zlib-call "compress2" #'ngit-native--compress2 da la (nl-ffi-memory-address src) n level)
                      #xffffffff)))
      (unless (= rc ngit-native--z-ok)
        (error "ngit: deflate of %s failed (zlib %d)" path rc))
      (ptr-read-bytes da (if (ngit-windows-p) (ptr-read-u32 la 0) (ptr-read-u64 la 0))))))

(provide 'ngit-native)

;;; ngit-native.el ends here
