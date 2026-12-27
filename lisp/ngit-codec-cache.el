;;; ngit-codec-cache.el --- publish cached codec machine code -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-native-fd-open "ngit-native")
(declare-function ngit-native-fd-close "ngit-native")
(declare-function ngit-native-fd-read "ngit-native")
(declare-function nl-ffi-memory-allocate "ext:nelisp")
(declare-function nl-ffi-memory-address "ext:nelisp")
(declare-function nl-ffi-memory-release "ext:nelisp")
(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-read-u32 "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function syscall-direct "ext:nelisp")

(defvar read-eval)

(defconst ngit-codec-cache--root
  (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name))))

(defvar ngit-codec-cache--directory
  (file-name-as-directory
   (expand-file-name (or (getenv "NGIT_NATIVE_CODEC_CACHE_DIR") "target/native-codecs")
                     ngit-codec-cache--root)))

(defconst ngit-codec-cache--max-size (* 1024 1024))
(defvar ngit-codec-cache--addresses nil)
(defvar ngit-codec-cache--pid nil)

(defun ngit-codec-cache--fingerprint (path)
  "Return filesystem identity of PATH for the build and runtime lookup."
  (let ((a (file-attributes path 'integer)))
    (unless a (error "ngit: cannot identify %s" path))
    (list (file-attribute-device-number a)
          (file-attribute-inode-number a)
          (file-attribute-size a)
          (file-attribute-modification-time a)
          (file-attribute-status-change-time a))))

(defun ngit-codec-cache--bundled-p ()
  (file-directory-p (expand-file-name "kernels" ngit-codec-cache--root)))

(defun ngit-codec-cache--bundle-path (feature)
  "Locate a portable raw x86-64 kernel for FEATURE's current source."
  (let ((source (expand-file-name (concat "lisp/" (symbol-name feature) ".el")
                                  ngit-codec-cache--root)))
    (expand-file-name
     (concat "kernels/" (symbol-name feature) "-"
             (with-temp-buffer
               (set-buffer-multibyte nil)
               (insert-file-contents-literally source)
               (secure-hash 'sha256 (current-buffer))))
     ngit-codec-cache--root)))

(defun ngit-codec-cache--path (feature binary)
  "Locate FEATURE's cache for BINARY and the current source file."
  (if (ngit-codec-cache--bundled-p)
      (ngit-codec-cache--bundle-path feature)
    (let* ((source (expand-file-name (concat (symbol-name feature) ".el")
                                     (expand-file-name "lisp/" ngit-codec-cache--root)))
           (key (prin1-to-string
                 (list 2 (ngit-codec-cache--fingerprint source)
                       (ngit-codec-cache--fingerprint binary)))))
      (expand-file-name (concat (symbol-name feature) "-" (secure-hash 'sha256 key))
                        ngit-codec-cache--directory))))

(defun ngit-codec-cache--kernel-hash (address size)
  "Try Linux SHA-256 for cache verification, returning nil if unavailable."
  (let ((socket (syscall-direct 41 38 #x80005 0 0 0 0)))
    (when (>= socket 0)
      (unwind-protect
          (let* ((owner (nl-ffi-memory-allocate 88))
                 (work (nl-ffi-memory-address owner)))
            (unwind-protect
                (progn
                  (ptr-write-bytes work
                                   (concat (unibyte-string 38 0) "hash"
                                           (make-string 18 0) "sha256" (make-string 58 0)))
                  (when (= 0 (syscall-direct 49 socket work 88 0 0 0))
                    (let ((op (syscall-direct 288 socket 0 0 #x80000 0 0)))
                      (when (>= op 0)
                        (unwind-protect
                            (when (and (= size (syscall-direct 44 op address size 0 0 0))
                                       (= 32 (syscall-direct 0 op work 32 0 0 0)))
                              (ptr-read-bytes work 32))
                          (syscall-direct 3 op 0 0 0 0 0))))))
              (nl-ffi-memory-release owner)))
        (syscall-direct 3 socket 0 0 0 0 0)))))

(defun ngit-codec-cache--verify (address size file)
  "Validate the digest, layout and export offsets in ADDRESS."
  (let ((payload (+ address 32))
        (length (- size 32)))
    (unless (equal (ptr-read-bytes address 32)
                   (or (ngit-codec-cache--kernel-hash payload length)
                       (secure-hash 'sha256 (ptr-read-bytes payload length) nil nil t)))
      (error "ngit: damaged codec cache %s" file))
    (let ((metadata-size (ptr-read-u32 payload 0)))
      (unless (< 0 metadata-size (- length 4))
        (error "ngit: invalid codec metadata size in %s" file))
      (let* ((code (+ payload 4 metadata-size))
             (code-size (- length 4 metadata-size))
             (read-eval nil)
             (record (car (read-from-string (ptr-read-bytes (+ payload 4) metadata-size))))
             (exports (cadr record)))
        (unless (and (= code-size (car record)) (consp exports)
                     (seq-every-p (lambda (entry)
                                    (and (symbolp (car entry))
                                         (integerp (cdr entry))
                                         (<= 0 (cdr entry)) (< (cdr entry) code-size)))
                                  exports))
          (error "ngit: invalid codec exports in %s" file))
        (mapcar (lambda (entry) (cons (car entry) (+ code (cdr entry)))) exports)))))

(defun ngit-codec-cache--ensure (feature binary file)
  "Build FEATURE's missing cache FILE for the running BINARY."
  (unless (or (file-exists-p file) (ngit-codec-cache--bundled-p))
    (let* ((builder (expand-file-name "tools/build-native-codecs.sh" ngit-codec-cache--root))
           (status (call-process "sh" nil nil nil builder "--missing" binary file
                                 (symbol-name feature))))
      (unless (and (eql status 0) (file-exists-p file))
        (error "ngit: could not build codec cache %s: %s"
               file
               (cond ((eql status 10) "set NGIT_NELISP_COMPILER_ROOT to the NeLisp compiler checkout")
                     ((eql status 11) "GNU Emacs is required, check EMACS and PATH")
                     ((eql status 12) "cannot create or lock the cache directory")
                     ((eql status 13) "flock is required")
                     (t (format "builder status %s, run %s for compiler diagnostics"
                                status builder))))))))

(defun ngit-codec-cache--publish (file)
  "Publish self-contained code from FILE, returning its export addresses."
  (let* ((attributes (file-attributes file))
         (size (and attributes (file-attribute-size attributes))))
    (unless size
      (error "ngit: codec cache missing after build (%s)" file))
    (unless (and (null (file-attribute-type attributes))
                 (<= 37 size ngit-codec-cache--max-size))
      (error "ngit: invalid codec cache %s" file))
    (let ((address (syscall-direct 9 0 size 3 #x22 -1 0)) exports)
      (unless (> address 0)
        (error "ngit: codec mmap failed (errno %d)" (- address)))
      (unwind-protect
          (let ((fd (ngit-native-fd-open file #o2400000))
                (read 0))
            (when (< fd 0) (error "ngit: cannot open codec cache %s (errno %d)" file (- fd)))
            (unwind-protect
                (while (< read size)
                  (let ((n (ngit-native-fd-read fd (+ address read) (- size read))))
                    (unless (> n 0) (error "ngit: cannot read codec cache %s" file))
                    (setq read (+ read n))))
              (ngit-native-fd-close fd))
            (let* ((verified (ngit-codec-cache--verify address size file))
                   (rc (syscall-direct 10 address size 5 0 0 0)))
              (unless (= rc 0) (error "ngit: codec mprotect failed (errno %d)" (- rc)))
              (setq exports verified)))
        (unless exports (syscall-direct 11 address size 0 0 0 0)))
      exports)))

(defun ngit-codec-cache-address (name feature _program)
  "Return the current process address of NAME, publishing FEATURE on demand."
  (let ((pid (emacs-pid)))
    (unless (eql pid ngit-codec-cache--pid)
      (setq ngit-codec-cache--addresses nil ngit-codec-cache--pid pid)))
  (or (cdr (assq name ngit-codec-cache--addresses))
      (let* ((binary (or (file-symlink-p "/proc/self/exe")
                         (error "ngit: cannot locate the running NeLisp binary")))
             (file (ngit-codec-cache--path feature binary))
             (exports (progn
                        (ngit-codec-cache--ensure feature binary file)
                        (ngit-codec-cache--publish file)))
             (address (cdr (assq name exports))))
        (unless address (error "ngit: missing codec export %s" name))
        (setq ngit-codec-cache--addresses (append exports ngit-codec-cache--addresses))
        address)))

;;;; Kernels which are used only when already built

(defvar ngit-codec-cache--ready nil
  "(PID . ALIST) of (NAME . ADDRESS or nil) looked up in this process.")

(defun ngit-codec-cache--ready-load (name feature)
  "Publish NAME of FEATURE if its cache file is there; never build it."
  (condition-case nil
      (and (fboundp 'ptr-call)
           (let ((binary (file-symlink-p "/proc/self/exe")))
             (and binary (file-exists-p (ngit-codec-cache--path feature binary))))
           (ngit-codec-cache-address name feature nil))
    (error nil)))

(defun ngit-codec-cache-ready-address (name feature)
  "Return the address of NAME of FEATURE, or nil when it is not built."
  (unless (eql (car ngit-codec-cache--ready) (emacs-pid))
    (setq ngit-codec-cache--ready (list (emacs-pid))))
  (let ((entry (assq name (cdr ngit-codec-cache--ready))))
    (unless entry
      (setq entry (cons name (ngit-codec-cache--ready-load name feature)))
      (setcdr ngit-codec-cache--ready (cons entry (cdr ngit-codec-cache--ready))))
    (cdr entry)))

(provide 'ngit-codec-cache)
;;; ngit-codec-cache.el ends here
