;;; ngit-transport-http.el --- native smart HTTP -*- lexical-binding: t; -*-

;;; Commentary:
;; The wire backend streams binary data through temporary FILEs.  No pack
;; is accumulated in Lisp.  A v0 connection has one discovery and at most one
;; RPC: the first read after writes commits the complete request, including
;; raw PACK bytes after the command flush.  A v2 connection sends each
;; command as a separate RPC.  Cleanup never sends a request.

;;; Code:
(require 'ngit-native)
(require 'ngit-config)
(require 'ngit-credential)
(require 'ngit-codec-checksum)
(require 'ngit-codec-deflate)
(require 'ngit-codec-inflate)
(unless (ngit-windows-p) (require 'ngit-http-wire))
(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(defvar ngit-tr--receiving)
(declare-function ngit-tr--adopt-format "ngit-transport" (name version))
(declare-function ngit-tr--unused-offer-p "ngit-transport" (line))
(declare-function ngit-tr--display-url "ngit-transport" (url))
(declare-function ngit-http-wire-request "ngit-http-wire" (cache url method headers payload options))
(declare-function ngit-http-wire-close "ngit-http-wire" (cache))
(declare-function ptr-call "ext:nelisp")
(declare-function ptr-read-u8 "ext:nelisp" (address offset))
(declare-function ptr-read-u32 "ext:nelisp" (address offset))
(declare-function ptr-read-u64 "ext:nelisp" (address offset))
(declare-function ptr-read-bytes "ext:nelisp" (address size))
(declare-function ptr-write-bytes "ext:nelisp" (address bytes))
(declare-function ptr-write-u8 "ext:nelisp" (address offset value))
(declare-function ptr-write-u32 "ext:nelisp" (address offset value))
(declare-function ptr-write-u64 "ext:nelisp" (address offset value))
(declare-function syscall-direct "ext:nelisp")

(defvar ngit-http--functions (make-hash-table :test 'equal))

(defun ngit-http--tls-symbol (name)
  (let ((address (if ngit-native--skip-gnutls 0
                   (ngit-native--library-symbol "libgnutls.so.30" name))))
    (when (zerop address)
      (ngit-transport--fail "fatal: HTTPS requires libgnutls.so.30 (%s unavailable)" name))
    address))

(defun ngit-http--call (name &rest args)
  "Call an external-library NAME with integer or pointer ARGS."
  (let ((fn (or (gethash name ngit-http--functions)
                (let ((p (if (ngit-windows-p)
                             (ngit-http--windows-symbol name)
                           (if (string-prefix-p "gnutls_" name)
                               (ngit-http--tls-symbol name)
                             (let ((address (nl-ffi--dlsym 0 name)))
                               (if (zerop address) (nl-ffi--resolve-via-dlsym name) address))))))
                  (when (zerop p) (ngit-transport--fail "fatal: missing HTTP library function %s" name))
                  (puthash name p ngit-http--functions)))))
    (apply #'ptr-call fn (append args (make-list (- 6 (length args)) 0)))))

(defun ngit-http--windows-symbol (name)
  "Resolve external HTTP functions with explicit CRT ownership."
  (let* ((curl (string-prefix-p "curl_" name))
         (dll (if curl "libcurl-4.dll" "ucrtbase.dll"))
         (directory (getenv "NGIT_WINDOWS_DLL_DIR"))
         (symbol (or (cdr (assoc name '(("fileno" . "_fileno") ("dup" . "_dup")
                                      ("close" . "_close") ("lseek" . "_lseeki64")
                                      ("fseek" . "_fseeki64") ("ftell" . "_ftelli64"))))
                     name)))
    (ngit-win-symbol (if (and curl directory (not (string= directory "")))
                         (expand-file-name dll directory) dll) symbol)))

(defun ngit-http--check (code operation)
  (unless (= code 0)
    ;; Never include libcurl's error buffer: it can contain a credential URL.
    (ngit-transport--fail "fatal: HTTP %s failed (code %d)" operation code)))

(defun ngit-http--set (handle option value)
  (ngit-http--check (ngit-http--call "curl_easy_setopt" handle option value) "option"))

(defun ngit-http--string (text)
  (let* ((bytes (encode-coding-string text 'utf-8))
         (owner (nl-ffi-memory-allocate (1+ (length bytes))))
         (p (nl-ffi-memory-address owner)))
    (ptr-write-bytes p bytes)
    (ptr-write-u8 p (length bytes) 0)
    owner))

(defun ngit-http--file ()
  (let ((p (ngit-http--call "tmpfile")))
    (when (zerop p) (ngit-transport--fail "fatal: cannot create HTTP spool"))
    p))

(defun ngit-http--fd (file)
  (let ((fd (ngit-http--call "fileno" file)))
    (when (> fd #x7fffffff) (ngit-transport--fail "fatal: invalid HTTP spool descriptor"))
    fd))

(defun ngit-http--seek (file offset)
  (ngit-http--check (ngit-http--call "fseek" file offset 0) "spool seek"))

(defun ngit-http--url (url)
  "Return (CLEAN-URL ORIGIN USERPWD SCHEME AUTHORITY PATH) for URL."
  (unless (and (not (string-match-p "[\0-\x20\x7f#]" url))
               (string-match "\\`\\(https?\\)://\\([^/?]+\\)\\([/?].*\\)?\\'" url))
    (ngit-transport--fail "fatal: invalid HTTP URL"))
  (let* ((scheme (match-string 1 url)) (authority (match-string 2 url))
         (path (or (match-string 3 url) "/"))
         (at (string-search "@" authority)) credentials)
    (when at
      (setq credentials (substring authority 0 at)
            authority (substring authority (1+ at))))
    (unless (string-match "\\`\\(\\[[0-9A-Fa-f:]+\\]\\|[A-Za-z0-9.-]+\\)\\(?::\\([0-9]+\\)\\)?\\'" authority)
      (ngit-transport--fail "fatal: invalid HTTP authority"))
    (let* ((host (downcase (match-string 1 authority)))
           (port-text (match-string 2 authority))
           (port (if port-text (string-to-number port-text) (if (equal scheme "https") 443 80))))
      (unless (<= 1 port 65535) (ngit-transport--fail "fatal: invalid HTTP port"))
      (when (string-prefix-p "?" path) (setq path (concat "/" path)))
      (list (concat scheme "://" authority path) (format "%s://%s:%d" scheme host port)
            credentials scheme authority path))))

(defun ngit-http--redirect (url location)
  (let* ((parts (ngit-http--url url))
         (origin (concat (nth 3 parts) "://" (nth 4 parts))))
    (cond ((string-match-p "\\`[A-Za-z][A-Za-z0-9+.-]*:" location) location)
          ((string-prefix-p "//" location) (concat (nth 3 parts) ":" location))
          ((string-prefix-p "/" location) (concat origin location))
          ((string-prefix-p "?" location)
           (concat origin (car (split-string (nth 5 parts) (regexp-quote "?"))) location))
          (t (let ((file-name-handler-alist nil))
               (concat origin (expand-file-name location (file-name-directory (nth 5 parts)))))))))

(defun ngit-http--specificity (pattern)
  (if pattern
      (let ((parts (ngit-credential--config-pattern pattern)))
        (list (length (or (nth 1 parts) ""))
              (length (string-trim-right (nth 2 parts) "/"))
              (if (nth 3 parts) 1 0)))
    '(-1 -1 -1)))

(defun ngit-http--compare-specificity (rank previous)
  (catch 'comparison
    (while rank
      (when (/= (car rank) (car previous))
        (throw 'comparison (if (> (car rank) (car previous)) 'higher 'lower)))
      (pop rank) (pop previous))
    'equal))

(defun ngit-http--config (repo url)
  "Return the best matching http configuration for URL."
  (let ((parts (ngit-credential--url url))
        (selected (make-hash-table :test 'equal)))
    (dolist (entry (ngit-config-entries repo))
      (when (string-match "\\`http\\(?:\\.\\(.*\\)\\)?\\.\\([^.]+\\)\\'" (car entry))
        (let* ((pattern (match-string 1 (car entry)))
               (key (match-string 2 (car entry)))
               (old (gethash key selected)))
          (when (or (null pattern) (ngit-credential--match pattern parts))
            (let* ((rank (ngit-http--specificity pattern))
                   (better (if old (ngit-http--compare-specificity rank (car old)) 'higher)))
              (unless (eq better 'lower)
                (puthash key (cons rank (if (equal key "extraheader")
                                           (cons (cdr entry) (cdr old))
                                         (cdr entry)))
                         selected)))))))
    selected))

(defun ngit-http--setting (config key &optional env)
  (or (and env (getenv env)) (cdr (gethash key config))))

(defun ngit-http--text (config key &optional env)
  (let ((value (ngit-http--setting config key env)))
    (unless (or (null value) (and (stringp value) (not (string-match-p "[\0\r\n]" value))))
      (ngit-transport--fail "fatal: invalid http.%s" key))
    value))

(defun ngit-http--int (config key default &optional env)
  (let* ((value (ngit-http--text config key env))
         (parsed (and value (ngit--config-parse-integer value))))
    (when (and parsed (cdr parsed))
      (ngit-transport--fail "fatal: invalid numeric value for http.%s" key))
    (if parsed (car parsed) default)))

(defun ngit-http--extra (config)
  (let (headers)
    (dolist (line (reverse (ngit-http--setting config "extraheader")))
      (unless (and (stringp line) (not (string-match-p "[\0\r\n]" line)))
        (ngit-transport--fail "fatal: invalid http.extraHeader"))
      (if (equal line "") (setq headers nil) (push line headers)))
    (nreverse headers)))

(defun ngit-http--header-name (line)
  (when (string-match "\\`\\([!#$%&'*+.^_`|~0-9A-Za-z-]+\\)[:;]" line)
    (downcase (match-string 1 line))))

(defun ngit-http--request-headers (extra defaults)
  "Apply curl-style EXTRA header overrides to DEFAULTS."
  (let (custom names)
    (dolist (line extra)
      (let ((name (ngit-http--header-name line)))
        (unless name (ngit-transport--fail "fatal: invalid http.extraHeader"))
        (push name names)
        (cond ((string-match-p "\\`[^:;]+:[ \t]*\\'" line)
               (when (equal name "expect") (push "Expect:" custom)))
              ((string-match-p "\\`[^:;]+;\\'" line) (push (concat (substring line 0 -1) ":") custom))
              (t (push line custom)))))
    (append (nreverse custom)
            (seq-remove (lambda (line) (member (ngit-http--header-name line) names)) defaults))))

(defun ngit-http--ipv4 (host)
  (let ((parts (split-string host "\\.")) (address 0))
    (when (and (= (length parts) 4)
               (seq-every-p (lambda (part) (and (string-match-p "\\`[0-9]\\{1,3\\}\\'" part)
                                              (<= (string-to-number part) 255))) parts))
      (dolist (part parts)
        (setq address (+ (* address 256) (string-to-number part))))
      address)))

(defun ngit-http--no-proxy-p (authority)
  (let ((host (downcase authority)))
    (when (string-match "\\`\\(\\[[^]]+\\]\\|[^:]+\\):[0-9]+\\'" host)
      (setq host (match-string 1 host)))
    (setq host (string-trim-right (string-trim-left host "\\[") "[].]+"))
    (seq-some
     (lambda (item)
       (let ((item (string-trim-right (string-trim-left (downcase item) "[.[]+") "[].]+")))
         (cond
          ((equal item "*") t)
          ((string-match "\\`\\([^/]+\\)/\\([0-9]+\\)\\'" item)
           (let ((bits (string-to-number (match-string 2 item)))
                 (network (ngit-http--ipv4 (match-string 1 item)))
                 (address (ngit-http--ipv4 host)))
             (and address network (<= bits 32)
                  (= (ash address (- bits 32)) (ash network (- bits 32))))))
          (t (or (equal item host) (string-suffix-p (concat "." item) host))))))
     (split-string (or (getenv "no_proxy") (getenv "NO_PROXY") "") "[ \t,]+" t))))

(defun ngit-http--proxy (config url)
  "Resolve HTTP proxy and return (URL . BASIC-AUTHORIZATION)."
  (let* ((parts (ngit-http--url url))
         (scheme (nth 3 parts))
         (configured (ngit-http--text config "proxy"))
         (value (or configured
                    (if (equal scheme "https") (or (getenv "https_proxy") (getenv "HTTPS_PROXY"))
                      (getenv "http_proxy"))
                    (getenv "all_proxy") (getenv "ALL_PROXY"))))
    (when (and value (not (equal value "")) (not (ngit-http--no-proxy-p (nth 4 parts))))
      (unless (string-search "://" value) (setq value (concat "http://" value)))
      (let* ((parsed (ngit-http--url value))
             (userinfo (and (nth 2 parsed) (ngit-credential--url value))))
        (unless (and (equal (nth 3 parsed) "http") (equal (nth 5 parsed) "/"))
          (ngit-transport--fail "fatal: unsupported HTTP proxy URL"))
        (cons (car parsed)
              (and userinfo (concat "Basic " (base64-encode-string
                                             (encode-coding-string
                                              (concat (nth 3 userinfo) ":" (nth 4 userinfo)) 'utf-8) t))))))))

(defun ngit-http--wire-options (config url)
  (let ((proxy (ngit-http--proxy config url))
        (version (ngit-http--text config "version")))
    (when (and version (not (member version '("HTTP/1.1" "HTTP/2"))))
      (ngit-native-write-stderr "warning: unknown value given to http.version\n"))
    (list :proxy (car proxy) :proxy-authorization (cdr proxy)
          :ssl-verify (and (not (getenv "GIT_SSL_NO_VERIFY"))
                           (let ((value (ngit-http--setting config "sslverify")))
                             (or (null value) (ngit--config-boolean-value value "http.sslVerify"))))
          :ca-file (ngit-http--text config "sslcainfo" "GIT_SSL_CAINFO")
          :ca-path (ngit-http--text config "sslcapath" "GIT_SSL_CAPATH")
          :cert (ngit-http--text config "sslcert" "GIT_SSL_CERT")
          :key (ngit-http--text config "sslkey" "GIT_SSL_KEY")
          :low-speed-limit (ngit-http--int config "lowspeedlimit" 0 "GIT_HTTP_LOW_SPEED_LIMIT")
          :low-speed-time (ngit-http--int config "lowspeedtime" 0 "GIT_HTTP_LOW_SPEED_TIME")
          :connect-timeout 10 :timeout 120)))

(defun ngit-http--follow (config)
  (let ((value (ngit-http--setting config "followredirects")))
    (if (or (null value) (equal value "initial")) 'initial
      (ngit--config-boolean-value value "http.followRedirects"))))

(defun ngit-http--authorization (context)
  (let* ((fields (aref context 1)) (type (cdr (assoc "authtype" fields)))
         (value (cdr (assoc "credential" fields))))
    (when (ngit-credential--complete context)
      (cond
       ((and type value (member (downcase type) '("bearer" "basic")))
        (unless (string-match-p "\\`[A-Za-z0-9._~+/-]+=*\\'" value)
          (ngit-transport--fail "fatal: invalid HTTP credential"))
        (concat (if (equal (downcase type) "bearer") "Bearer " "Basic ") value))
       ((and (assoc "username" fields) (assoc "password" fields))
        (concat "Basic " (base64-encode-string
                          (encode-coding-string
                           (concat (cdr (assoc "username" fields)) ":" (cdr (assoc "password" fields)))
                           'utf-8) t)))))))
(defun ngit-http--header-values (file)
  "Parse bounded response headers; return lowercase field/value pairs."
  (ngit-http--check (ngit-http--call "fflush" file) "header flush")
  (let ((size (ngit-http--call "ftell" file)))
    (unless (<= 0 size 65536) (ngit-transport--fail "fatal: excessive HTTP response headers"))
    (ngit-http--seek file 0)
    (let* ((owner (nl-ffi-memory-allocate (max size 1)))
           (p (nl-ffi-memory-address owner)) values)
      (unwind-protect
          (progn
            (unless (= size (ngit-http--call "fread" p 1 size file))
              (ngit-transport--fail "fatal: cannot read HTTP headers"))
            (dolist (line (split-string (ptr-read-bytes p size) "\n"))
              (setq line (string-trim-right line "\r"))
              (cond ((string-prefix-p "HTTP/" line) (setq values nil))
                    ((string-match "\\`\\([^:]+\\):[ \t]*\\(.*\\)\\'" line)
                     (push (cons (downcase (match-string 1 line)) (match-string 2 line)) values))))
            (nreverse values))
        (nl-ffi-memory-release owner)))))

(defun ngit-http--write-bytes (file buffer bytes)
  (ptr-write-bytes buffer bytes)
  (unless (= (length bytes) (ngit-http--call "fwrite" buffer 1 (length bytes) file))
    (ngit-transport--fail "fatal: cannot write HTTP gzip spool")))

(defvar ngit-http--gzip-backend 'unknown)

(defun ngit-http--gzip-cache-ready-p ()
  "Publish existing gzip kernels without invoking the cache builder."
  (let* ((pid (emacs-pid))
         (binary (file-symlink-p "/proc/self/exe"))
         (features '((ngit-codec-checksum-source ngitCrc32)
                     (ngit-codec-inflate-source ngitInflateStream)
                     (ngit-codec-deflate-source ngitDeflateInitTables ngitDeflateKernel)))
         files)
    (unless (eql pid ngit-codec-cache--pid)
      (setq ngit-codec-cache--addresses nil ngit-codec-cache--pid pid))
    (when binary
      (dolist (entry features)
        (unless (seq-every-p (lambda (name) (assq name ngit-codec-cache--addresses)) (cdr entry))
          (push (cons (ngit-codec-cache--path (car entry) binary) (cdr entry)) files)))
      (when (seq-every-p (lambda (entry) (file-exists-p (car entry))) files)
        (dolist (entry files)
          (let ((exports (ngit-codec-cache--publish (car entry))))
            (dolist (name (cdr entry))
              (unless (assq name exports)
                (error "ngit: missing codec export %s" name)))
            (setq ngit-codec-cache--addresses (append exports ngit-codec-cache--addresses))))
        t))))

(defun ngit-http--gzip-backend ()
  "Select the available gzip backend for this process."
  (when (eq ngit-http--gzip-backend 'unknown)
    (let ((symbols (mapcar #'ngit-native--codec-address
                           '("zlibVersion" "inflateInit2_" "inflate" "inflateEnd"
                             "deflateInit2_" "deflate" "deflateEnd"))))
      (setq ngit-http--gzip-backend
            (cond ((seq-every-p (lambda (address) (> address 0)) symbols)
                   (vconcat symbols))
                  ((ngit-http--gzip-cache-ready-p) 'raw)))))
  ngit-http--gzip-backend)

(defun ngit-http--gzip-deflate-init (stream init version)
  "Call the eight-argument libz INIT via a Linux x86-64 SysV adapter."
  ;; ptr-call supplies six registers. Place version and sizeof(z_stream)
  ;; on the stack, and pass level=9, method=8, windowBits=31, memLevel=8,
  ;; strategy=0. Incoming registers are stream, init and version.
  (let ((code (unibyte-string
               #xf3 #x0f #x1e #xfa     ; endbr64
               #x48 #x83 #xec #x08     ; sub rsp, 8
               #x6a #x70               ; push 112
               #x52                    ; push rdx
               #x48 #x89 #xf0          ; mov rax, rsi
               #xbe 9 0 0 0            ; mov esi, 9
               #xba 8 0 0 0            ; mov edx, 8
               #xb9 31 0 0 0           ; mov ecx, 31
               #x41 #xb8 8 0 0 0       ; mov r8d, 8
               #x45 #x31 #xc9          ; xor r9d, r9d
               #xff #xd0               ; call rax
               #x48 #x83 #xc4 #x18     ; add rsp, 24
               #xc3))                  ; ret
        (address (syscall-direct 9 0 4096 3 #x22 -1 0)))
    (unless (> address 0)
      (ngit-transport--fail "fatal: cannot allocate HTTP gzip call adapter"))
    (unwind-protect
        (progn
          (ptr-write-bytes address code)
          (unless (= 0 (syscall-direct 10 address 4096 5 0 0 0))
            (ngit-transport--fail "fatal: cannot protect HTTP gzip call adapter"))
          (ptr-call address stream init version 0 0 0))
      (unless (= 0 (syscall-direct 11 address 4096 0 0 0 0))
        (ngit-transport--fail "fatal: cannot release HTTP gzip call adapter")))))

(defun ngit-http--gzip-check-deadline (clock deadline)
  (when (>= (ngit-credential--clock clock) deadline)
    (ngit-transport--fail "fatal: HTTP gzip processing timed out")))

(defun ngit-http--gzip-libz-member (file output source dest clock deadline backend size)
  "Process one gzip member; SIZE selects compression when non-nil."
  (let ((owner (nl-ffi-memory-allocate 112)) initialized done
        (base (if size 4 1))
        (remaining size) (available 0) (read-offset 0)
        offset)
    (unwind-protect
        (let* ((stream (nl-ffi-memory-address owner))
               (version (ptr-call (aref backend 0) 0 0 0 0 0 0))
               (init (aref backend base))
               (step (aref backend (1+ base))))
          (setq offset (ngit-http--call "ftell" file))
          (unless (>= offset 0)
            (ngit-transport--fail "fatal: cannot position HTTP gzip spool"))
          ;; Linux x86-64 z_stream, with default zalloc/zfree.
          (dotimes (i 14) (ptr-write-u64 stream (* 8 i) 0))
          (unless (= 0 (ngit-native--signed-status
                        (if size (ngit-http--gzip-deflate-init stream init version)
                          (ptr-call init stream 31 version 112 0 0))))
            (ngit-transport--fail "fatal: cannot initialize HTTP gzip stream"))
          (setq initialized t)
          (while (not done)
            (ngit-http--gzip-check-deadline clock deadline)
            (when (and (= available 0) (or (null size) (> remaining 0)))
              (let ((count (if size (min remaining 65536) 65536)))
                (setq available (ngit-http--call "fread" source 1 count file)
                      read-offset 0)
                (when (/= 0 (ngit-http--call "ferror" file))
                  (ngit-transport--fail "fatal: cannot read HTTP gzip spool"))
                (when size
                  (unless (= available count)
                    (ngit-transport--fail "fatal: cannot read HTTP gzip request"))
                  (setq remaining (- remaining available)))))
            (ptr-write-u64 stream 0 (+ source read-offset))
            (ptr-write-u32 stream 8 available)
            (ptr-write-u64 stream 24 dest)
            (ptr-write-u32 stream 32 65536)
            (let* ((finish (and size (= remaining 0)))
                   (status (ngit-native--signed-status
                            (ptr-call step stream (if finish 4 0) 0 0 0 0)))
                   (left (ptr-read-u32 stream 8))
                   (used (- available left))
                   (produced (- 65536 (ptr-read-u32 stream 32))))
              (setq available left read-offset (+ read-offset used)
                    offset (+ offset used) done (= status 1))
              (unless (or done (and (= status 0) (> (+ used produced) 0)))
                (ngit-transport--fail "fatal: invalid or truncated HTTP gzip stream (zlib %d)" status))
              (unless (= produced (ngit-http--call "fwrite" dest 1 produced output))
                (ngit-transport--fail "fatal: cannot write HTTP gzip spool"))))
          (unless size (ngit-http--seek file offset)))
      (unwind-protect
          (when initialized
            (let ((status (ngit-native--signed-status
                           (ptr-call (aref backend (+ base 2)) (nl-ffi-memory-address owner)
                                     0 0 0 0 0))))
              (when (and done (/= status 0))
                (ngit-transport--fail "fatal: cannot close HTTP gzip stream (zlib %d)" status))))
        (nl-ffi-memory-release owner)))))

(defun ngit-http--gzip-raw (file size)
  "Write a gzip member for the SIZE request bytes in FILE."
  (let ((output (ngit-http--file)) input work clock result
        (compress (<= size (* 1024 1024))))
    (unwind-protect
        (let ((crc 0))
          (setq input (nl-ffi-memory-allocate (if compress size 65535))
                work (nl-ffi-memory-allocate (if compress (+ size (/ size 4) 64) 16))
                clock (nl-ffi-memory-allocate 16))
          (let ((source (nl-ffi-memory-address input))
                (dest (nl-ffi-memory-address work))
                (deadline (+ (ngit-credential--clock clock) 120000)))
            (ngit-http--seek file 0)
            (ngit-http--write-bytes output dest (unibyte-string 31 139 8 0 0 0 0 0 2 255))
            (if compress
                (progn
                  (unless (= size (ngit-http--call "fread" source 1 size file))
                    (ngit-transport--fail "fatal: cannot read HTTP gzip request"))
                  (setq crc (ngit-codec-checksum-crc32 source size))
                  (let* ((encoded (ngit-codec-deflate source size dest (+ size (/ size 4) 64) 9))
                         (length (- (cdr encoded) 6)))
                    ;; Replace the two-byte zlib header and the four-byte Adler trailer.
                    (unless (and (= 0 (car encoded)) (> length 0)
                                 (= length (ngit-http--call "fwrite" (+ dest 2) 1 length output)))
                      (ngit-transport--fail "fatal: cannot compress HTTP request"))))
              ;; A custom postBuffer can exceed the compressor's bounded workspace.
              (let ((left size))
                (while (> left 0)
                  (ngit-http--gzip-check-deadline clock deadline)
                  (let* ((count (min left 65535)) (inverse (logxor count #xffff)))
                    (setq left (- left count))
                    (ngit-http--write-bytes
                     output dest (unibyte-string (if (= left 0) 1 0)
                                                 (logand count 255) (ash count -8)
                                                 (logand inverse 255) (ash inverse -8)))
                    (unless (and (= count (ngit-http--call "fread" source 1 count file))
                                 (= count (ngit-http--call "fwrite" source 1 count output)))
                      (ngit-transport--fail "fatal: cannot write HTTP gzip block"))
                    (setq crc (ngit-codec-checksum-crc32 source count crc))))))
            (ngit-http--gzip-check-deadline clock deadline)
            (ptr-write-u32 dest 0 crc)
            (ptr-write-u32 dest 4 (logand size #xffffffff))
            (unless (= 8 (ngit-http--call "fwrite" dest 1 8 output))
              (ngit-transport--fail "fatal: cannot write HTTP gzip trailer"))
            (let ((length (ngit-http--call "ftell" output)))
              (ngit-http--seek output 0)
              (setq result (cons output length)))))
      (when input (nl-ffi-memory-release input))
      (when work (nl-ffi-memory-release work))
      (when clock (nl-ffi-memory-release clock))
      (unless result (ngit-http--call "fclose" output)))
    result))

(defun ngit-http--gzip-header (file buffer)
  "Read a bounded gzip header from FILE into BUFFER and validate it."
  (unless (and (= 10 (ngit-http--call "fread" buffer 1 10 file))
               (= (ptr-read-u8 buffer 0) 31) (= (ptr-read-u8 buffer 1) 139)
               (= (ptr-read-u8 buffer 2) 8) (= (logand (ptr-read-u8 buffer 3) #xe0) 0))
    (ngit-transport--fail "fatal: malformed HTTP gzip header"))
  (let ((flags (ptr-read-u8 buffer 3)) (length 10))
    (when (/= (logand flags 4) 0)
      (unless (= 2 (ngit-http--call "fread" (+ buffer length) 1 2 file))
        (ngit-transport--fail "fatal: truncated HTTP gzip extra length"))
      (let ((extra (+ (ptr-read-u8 buffer 10) (ash (ptr-read-u8 buffer 11) 8))))
        (setq length (+ length 2))
        (unless (and (<= (+ length extra) 65536)
                     (= extra (ngit-http--call "fread" (+ buffer length) 1 extra file)))
          (ngit-transport--fail "fatal: invalid HTTP gzip extra field"))
        (setq length (+ length extra))))
    (dolist (bit '(8 16))
      (when (/= (logand flags bit) 0)
        (let (done)
          (while (not done)
            (unless (and (< length 65536)
                         (= 1 (ngit-http--call "fread" (+ buffer length) 1 1 file)))
              (ngit-transport--fail "fatal: invalid HTTP gzip string field"))
            (setq done (= 0 (ptr-read-u8 buffer length))
                  length (1+ length))))))
    (when (/= (logand flags 2) 0)
      (let ((crc (logand (ngit-codec-checksum-crc32 buffer length) #xffff)))
        (unless (and (= 2 (ngit-http--call "fread" buffer 1 2 file))
                     (= crc (+ (ptr-read-u8 buffer 0) (ash (ptr-read-u8 buffer 1) 8))))
          (ngit-transport--fail "fatal: invalid HTTP gzip header checksum"))))))

(defun ngit-http--gunzip-raw-member (file output source dest clock deadline)
  "Decode a member from FILE to OUTPUT with bounded native buffers."
  (ngit-http--gzip-header file source)
  (let ((stream (ngit-codec-inflate-stream-open t))
        (offset (ngit-http--call "ftell" file)) (crc 0) (length 0)
        (status 1) (available 0) (consumed 0))
    (unwind-protect
        (progn
          (while (/= status 0)
            (ngit-http--gzip-check-deadline clock deadline)
            (when (= status 1)
              (ngit-http--seek file offset)
              (setq available (ngit-http--call "fread" source 1 65536 file)
                    consumed 0)
              (unless (> available 0)
                (ngit-transport--fail "fatal: truncated HTTP gzip body")))
            (let* ((result (ngit-codec-inflate-stream-feed
                            stream (+ source consumed) (- available consumed) dest 65536))
                   (used (nth 1 result)) (produced (nth 2 result)))
              (setq status (car result)
                    offset (+ offset used) consumed (+ consumed used)
                    length (+ length produced))
              (unless (and (memq status '(0 1 -5)) (or (= status 0) (> (+ used produced) 0)))
                (ngit-transport--fail "fatal: invalid HTTP gzip body"))
              (unless (= produced (ngit-http--call "fwrite" dest 1 produced output))
                (ngit-transport--fail "fatal: cannot write decompressed HTTP body"))
              (setq crc (ngit-codec-checksum-crc32 dest produced crc))))
          (ngit-http--seek file offset)
          (unless (and (= 8 (ngit-http--call "fread" source 1 8 file))
                       (= (ptr-read-u32 source 0) crc)
                       (= (ptr-read-u32 source 4) (logand length #xffffffff)))
            (ngit-transport--fail "fatal: invalid HTTP gzip trailer")))
      (ngit-codec-inflate-stream-close stream))))

(defun ngit-http--gzip-libz (file backend size)
  "Return the output spool and encoded length when SIZE selects compression."
  (let ((output (ngit-http--file)) input scratch clock result)
    (unwind-protect
        (progn
          (setq input (nl-ffi-memory-allocate 65536)
                scratch (nl-ffi-memory-allocate 65536)
                clock (nl-ffi-memory-allocate 16))
          (ngit-http--seek file 0)
          (ngit-http--gzip-libz-member file output
                                      (nl-ffi-memory-address input)
                                      (nl-ffi-memory-address scratch)
                                      clock (+ (ngit-credential--clock clock) 120000)
                                      backend size)
          (let ((length (ngit-http--call "ftell" output)))
            (ngit-http--seek output 0)
            (setq result (cons output length))))
      (when input (nl-ffi-memory-release input))
      (when scratch (nl-ffi-memory-release scratch))
      (when clock (nl-ffi-memory-release clock))
      (unless result (ngit-http--call "fclose" output)))
    result))

(defun ngit-http--gzip (file size)
  (let ((backend (ngit-http--gzip-backend)))
    (cond ((vectorp backend) (ngit-http--gzip-libz file backend size))
          ((eq backend 'raw) (ngit-http--gzip-raw file size))
          (t (ngit-transport--fail "fatal: HTTP gzip codec unavailable")))))

(defun ngit-http--gunzip (file)
  "Return a rewound spool for the gzip members in FILE."
  (let ((backend (ngit-http--gzip-backend)) output input scratch clock result)
    (unless backend
      (ngit-transport--fail "fatal: received HTTP gzip with no available decoder"))
    (setq output (ngit-http--file))
    (unwind-protect
        (progn
          (setq input (nl-ffi-memory-allocate 65536)
                scratch (nl-ffi-memory-allocate 65536)
                clock (nl-ffi-memory-allocate 16))
          (let ((source (nl-ffi-memory-address input))
                (dest (nl-ffi-memory-address scratch))
                (deadline (+ (ngit-credential--clock clock) 120000))
                more)
            (ngit-http--seek file 0)
            (setq more t)
            (while more
              (if (vectorp backend)
                  (ngit-http--gzip-libz-member file output source dest clock deadline backend nil)
                (ngit-http--gunzip-raw-member file output source dest clock deadline))
              (let ((offset (ngit-http--call "ftell" file)))
                (setq more (= 1 (ngit-http--call "fread" source 1 1 file)))
                (unless (= 0 (ngit-http--call "ferror" file))
                  (ngit-transport--fail "fatal: cannot read HTTP gzip spool"))
                (when more (ngit-http--seek file offset)))))
          (ngit-http--seek output 0)
          (setq result output))
      (when input (nl-ffi-memory-release input))
      (when scratch (nl-ffi-memory-release scratch))
      (when clock (nl-ffi-memory-release clock))
      (unless result (ngit-http--call "fclose" output)))
    result))
(defun ngit-http--payload (state &optional push)
  "Return (FILE SIZE CHUNKED GZIP) using remote-curl's buffer rules."
  (let* ((file (aref state 3)) (size (aref state 8))
         (limit (max 65520 (ngit-http--int (aref state 11) "postbuffer" (* 16 65520))))
         ;; v0 wraps the whole request in outer packets and needs room to
         ;; read their final flush even after all payload bytes are buffered.
         (chunked (> size (if (= (aref state 9) 2) limit (- limit 65520)))))
    ;; remote-curl reserves a complete maximum packet before each read,
    ;; including the final flush; a nearly full buffer also streams.
    (when (and (= (aref state 9) 2) (not chunked) (> size (- limit 65524)))
      (let ((owner (nl-ffi-memory-allocate 4)) (offset 0) done)
        (unwind-protect
            (while (not done)
              (if (< (- limit offset 4) 65520)
                  (setq chunked t done t)
                (ngit-http--seek file offset)
                (unless (= 4 (ngit-http--call "fread" (nl-ffi-memory-address owner) 1 4 file))
                  (ngit-transport--fail "fatal: malformed HTTP request packet"))
                (let* ((header (ptr-read-bytes (nl-ffi-memory-address owner) 4))
                       (n (string-to-number header 16)))
                  (unless (and (ngit-hex-p header 4) (or (memq n '(0 1)) (<= 4 n 65520)))
                    (ngit-transport--fail "fatal: malformed HTTP request packet"))
                  (setq offset (+ offset (max n 4)) done (= n 0)))))
          (nl-ffi-memory-release owner))))
    ;; The Windows backend retains its previous uncompressed request behavior.
    (if (and (not push) (not (ngit-windows-p)) (not chunked) (> size 1024)
             (ngit-http--gzip-backend))
        (let ((compressed (ngit-http--gzip file size)))
          (list (car compressed) (cdr compressed) nil t))
      (list file size chunked nil))))

(declare-function ngit-http-cookie-open "ngit-http-cookie" (path save url))
(declare-function ngit-http-cookie-header "ngit-http-cookie" (jar url))
(declare-function ngit-http-cookie-receive "ngit-http-cookie" (jar url headers))
(declare-function ngit-http-cookie-close "ngit-http-cookie" (jar))

(defun ngit-http--cookie-jar (state url)
  (and (aref state 16) (equal (aref state 12) (nth 1 (ngit-http--url url)))
       (aref state 16)))

(defun ngit-http--download-p (resource)
  "Return non-nil when RESOURCE is a file named by a server or the user.
Files of a dumb repository have the RESOURCE t instead."
  (memq resource '(packfile download)))

(defun ngit-http--windows-request (state url post &optional payload resource)
  "Perform one request, with bounded manual redirects only for discovery."
  (let ((redirects 0) (done nil) (challenged nil) retried result)
    (while (not done)
      (let ((context (aref state 7))
            (jar (ngit-http--cookie-jar state url))
            (config (aref state 11))
            (custom-auth (seq-some (lambda (header) (string-prefix-p "authorization:" (downcase header))) (aref state 6)))
            handle body head info owners slist used)
        (unwind-protect
            (progn
              (setq handle (ngit-http--call "curl_easy_init"))
              (when (zerop handle) (ngit-transport--fail "fatal: cannot initialize HTTP"))
              (setq body (ngit-http--file) head (ngit-http--file)
                    info (nl-ffi-memory-allocate 8))
              (dolist (option '((99 . 1) (52 . 0) (78 . 10) (13 . 120) (181 . 3)))
                (ngit-http--set handle (car option) (cdr option)))
              (let ((opts (ngit-http--wire-options config url)))
                (ngit-http--set handle 64 (if (plist-get opts :ssl-verify) 1 0))
                (ngit-http--set handle 81 (if (plist-get opts :ssl-verify) 2 0))
                (ngit-http--set handle 19 (plist-get opts :low-speed-limit))
                (ngit-http--set handle 20 (plist-get opts :low-speed-time)))
              (dolist (entry (list (cons 10002 url)
                                  (cons 10018 (or (ngit-http--text config "useragent" "GIT_HTTP_USER_AGENT")
                                                  "git/2.47.3"))
                                  (cons 10065 (ngit-http--text config "sslcainfo" "GIT_SSL_CAINFO"))
                                  (cons 10004 (ngit-http--text config "proxy"))))
                (when (cdr entry)
                  (let ((owner (ngit-http--string (cdr entry))))
                    (push owner owners)
                    (ngit-http--set handle (car entry) (nl-ffi-memory-address owner)))))
              (setq used (and (not custom-auth) (aref state 18) (ngit-http--authorization context)))
              (ngit-http--set handle 10001 body)
              (ngit-http--set handle 10029 head)
              (when (ngit-windows-p)
                ;; Both callbacks match fread/fwrite's four-argument ABI.
                ;; FILE pointers and callbacks must belong to the same CRT.
                (ngit-http--set handle 20011 (ngit-win-symbol "ucrtbase.dll" "fwrite"))
                (ngit-http--set handle 20079 (ngit-win-symbol "ucrtbase.dll" "fwrite"))
                (ngit-http--set handle 20012 (ngit-win-symbol "ucrtbase.dll" "fread")))
              (dolist (value (append (aref state 6)
                                    (when used (list (concat "Authorization: " used)))
                                    (let ((cookie (and jar (ngit-http-cookie-header jar url))))
                                      (and cookie (list cookie)))
                                    (if post
                                        (list (concat "Content-Type: application/x-" (aref state 2) "-request")
                                              (concat "Accept: application/x-" (aref state 2) "-result")
                                              "Expect:" "Pragma:")
                                      (list "Accept: */*" "Pragma: no-cache"))
                                    (when (and (not resource) (not (eq post 'probe)) (> (aref state 9) 0))
                                      (list (format "Git-Protocol: version=%d" (aref state 9))))
                                    (when (nth 3 payload) (list "Content-Encoding: gzip"))))
                (let* ((owner (ngit-http--string value))
                       (next (ngit-http--call "curl_slist_append" (or slist 0) (nl-ffi-memory-address owner))))
                  (push owner owners)
                  (when (zerop next) (ngit-transport--fail "fatal: cannot allocate HTTP header"))
                  (setq slist next)))
              (ngit-http--set handle 10023 slist)
              (when post
                (ngit-http--seek (or (car payload) (aref state 3)) 0)
                (ngit-http--set handle 47 1)
                (ngit-http--set handle 10015 0)
                (ngit-http--set handle 10009 (or (car payload) (aref state 3)))
                (ngit-http--set handle 30120 (if (nth 2 payload) -1 (or (nth 1 payload) (aref state 8)))))
              (ngit-http--check (ngit-http--call "curl_easy_perform" handle) "transfer")
              (ngit-http--check (ngit-http--call "fflush" body) "body flush")
              (unless (= 0 (ngit-http--call "ferror" body))
                (ngit-transport--fail "fatal: HTTP spool write failed"))
              (ngit-http--check (ngit-http--call "curl_easy_getinfo" handle #x200002 (nl-ffi-memory-address info)) "status")
              (let* ((status (ptr-read-u64 (nl-ffi-memory-address info) 0))
                     (headers (ngit-http--header-values head))
                     (location (cdr (assoc "location" headers)))
                     (redirect (memq status '(301 302 303 307 308)))
                     (read-redirect-body
                      (and redirect (eq resource 'packfile)
                           (not (eq t (ngit-http--follow config))))))
                (when jar (ngit-http-cookie-receive jar url headers))
                (cond
                 ((and redirect (not read-redirect-body))
                  (let ((follow (ngit-http--follow config)))
                    (unless (and follow (or (and (not post) (not (eq resource t))) (eq follow t)))
                      (ngit-http--status-error state status post resource)))
                  (when post (ngit-transport--fail "fatal: HTTP RPC redirect refused"))
                  (unless (and location (< redirects 5))
                    (ngit-transport--fail "fatal: HTTP redirect limit or missing location"))
                  (let* ((next (ngit-http--url (ngit-http--redirect url location)))
                         (old (ngit-http--url url))
                         (suffix (unless resource (concat "/info/refs?service=" (aref state 2)))))
                    (when (nth 2 next) (ngit-transport--fail "fatal: HTTP redirect userinfo refused"))
                    (when (and (not resource) (equal (nth 1 next) (nth 1 old)))
                      (ngit-http--remember-discovery-redirect state location (and used (not challenged))))
                    (unless (equal (nth 1 next) (nth 1 old))
                      (aset state 19 nil)
                      (aset state 6 nil)
                      (when resource (aset state 15 t)))
                    (unless (or resource (string-suffix-p suffix (car next)))
                      (ngit-transport--fail "fatal: unsupported HTTP discovery redirect"))
                    (when (or (not (equal (nth 1 next) (nth 1 old)))
                              (not (ngit-credential--complete context))
                              (and (or challenged resource) (aref context 3)
                                   (not (equal (nth 5 next) (nth 5 old)))))
                      (aset state 18 nil)
                      (aset state 7 (ngit-http--credential (aref state 0)
                                     (if resource (car next)
                                       (substring (car next) 0 (- (length (car next)) (length suffix))))))
                      (setq challenged nil))
                    (when suffix
                      (aset state 1 (substring (car next) 0 (- (length (car next)) (length suffix)))))
                    (setq url (car next) redirects (1+ redirects))))
                 ((= status 401)
                  (when (eq (aref state 19) 'absolute) (aset state 19 nil))
                  (when used
                    (ngit-credential-clear-challenges context)
                    (ngit-credential-set-challenges context headers)
                    (ngit-credential-reject context))
                  (when (or used custom-auth post challenged (aref state 15))
                    (unless custom-auth (ngit-http--show-error-body state body headers used))
                    (ngit-http--status-error state status post))
                  (setq challenged t)
                  (unless (or post resource retried)
                    (unless (ngit-credential--complete context)
                      (aset state 17 (aref state 1)))
                    (setq retried t))
                  (when (zerop redirects)
                    (ngit-credential-set-challenges context headers))
                  (ngit-credential-fill context t)
                  (aset state 18 t))
                 ((and (eq resource t) (= status 404)) (setq result (cons nil url) done t))
                 ((and (/= status 200) (not read-redirect-body))
                  (unless (or custom-auth (ngit-http--download-p resource)) (ngit-http--show-error-body state body headers used))
                  (ngit-http--status-error state status post resource))
                 (t
                  (when used
                    (ngit-credential-clear-challenges context)
                    (ngit-credential-approve context))
                  (ngit-http--content-type state post resource headers)
                  (unless (equal (downcase (car (split-string (or (cdr (assoc "content-type" headers)) "") ";")))
                                 (concat "application/x-" (aref state 2) (if post "-result" "-advertisement")))
                    (ngit-transport--fail "fatal: unsupported smart HTTP response type"))
                  (ngit-http--seek body 0)
                  (setq done t result (cons body url) body nil)))))
          (when (and handle (/= handle 0)) (ngit-http--call "curl_easy_cleanup" handle))
          (when slist (ngit-http--call "curl_slist_free_all" slist))
          (dolist (owner owners) (nl-ffi-memory-release owner))
          (when info (nl-ffi-memory-release info))
          (when head (ngit-http--check (ngit-http--call "fclose" head) "header close"))
          (when body (ngit-http--check (ngit-http--call "fclose" body) "body close")))))
    result))

(defun ngit-http--trace (line)
  "Write a trace event whose contents are already safe for diagnostics."
  (let ((verbose (getenv "GIT_CURL_VERBOSE")) (trace (getenv "GIT_TRACE_CURL")))
    (when (or (and verbose (not (member verbose '("" "0" "false"))))
              (and trace (not (member trace '("" "0" "false")))))
      (ngit-native-write-stderr (concat line "\n")))))

(defun ngit-http--trace-request (url method headers)
  (ngit-http--trace (format "=> Send header: %s [redacted] HTTP/1.1" method))
  (ngit-http--trace (concat "=> Send header: Host: " (nth 4 (ngit-http--url url))))
  (dolist (header headers)
    (when (string-match "\\`\\([A-Za-z0-9-]+\\):" header)
      (ngit-http--trace (concat "=> Send header: " (match-string 1 header) ": [redacted]")))))

(defun ngit-http--diagnostic-url (state &optional original)
  (let ((base (aref state (if original 17 1))))
    (concat (substring base 0 (string-match "[?#]" base)) "/")))

(define-error 'ngit-http-download-failed "HTTP download was refused")

(defun ngit-http--show-error-body (state body headers sent-auth)
  (when (string-prefix-p "text/plain" (downcase (or (cdr (assoc "content-type" headers)) "")))
    (let* ((owner (nl-ffi-memory-allocate 65536))
           (address (nl-ffi-memory-address owner))
           (fields (aref (aref state 7) 1))
           (secrets (delq nil (list sent-auth (cadr (split-string (or sent-auth "") " " t))
                                    (cdr (assoc "password" fields))
                                    (cdr (assoc "credential" fields))
                                    (cdr (assoc "oauth_refresh_token" fields))))))
      (unwind-protect
          (progn
            (ngit-http--seek body 0)
            (let ((text (ptr-read-bytes address (ngit-http--call "fread" address 1 65536 body))))
              (dolist (line (split-string (string-trim-right text "[\r\n]+") "\n" t))
                (let ((visible (replace-regexp-in-string "[[:cntrl:]]" "" line)))
                  (ngit-native-write-stderr
                   (concat "remote: "
                           (if (seq-some (lambda (secret)
                                          (and (> (length secret) 0)
                                               (string-match-p
                                                (regexp-quote (encode-coding-string secret 'utf-8))
                                                visible)))
                                        secrets)
                               "[redacted]"
                             visible)
                           "\n"))))))
        (nl-ffi-memory-release owner)))))

(defun ngit-http--status-error (state status post &optional resource)
  (when (ngit-http--download-p resource)
    (signal 'ngit-http-download-failed (list status)))
  (let ((base (ngit-http--diagnostic-url state t)))
    (cond
     (post
      (ngit-native-write-stderr
       (format "error: RPC failed; HTTP %d curl 22 The requested URL returned error: %d\n" status status))
      (ngit-transport--fail "fatal: the remote end hung up unexpectedly"))
     ((= status 401) (ngit-transport--fail "fatal: Authentication failed for '%s'" base))
     ((= status 404) (ngit-transport--fail "fatal: repository '%s' not found" base))
     (t (ngit-transport--fail "fatal: unable to access '%s': The requested URL returned error: %d" base status)))))

(defun ngit-http--content-type (state post resource headers)
  (unless resource
    (let* ((service (aref state 2))
           (expected (concat "application/x-" service (if post "-result" "-advertisement")))
           (value (cdr (assoc "content-type" headers)))
           (actual (and value (downcase (string-trim (car (split-string value ";")))))))
      (unless (or (eq post 'probe) (equal actual expected))
        (if (and (not post) (equal service "git-upload-pack"))
            (aset state 14 t)
          (ngit-transport--fail "fatal: invalid smart HTTP response content type"))))))

(defun ngit-http--request (state url post &optional payload resource)
  "Perform an HTTP request, keeping credential state bound to its origin.
With RESOURCE, download a file outside the smart HTTP discovery endpoints."
  (if (ngit-windows-p)
      (ngit-http--windows-request state url post payload resource)
    (let ((redirects 0) challenged retried response)
      (while (null response)
        (let* ((config (aref state 11))
               (context (aref state 7))
               (gzip (ngit-http--gzip-backend))
               (extra (if gzip (aref state 6)
                        (seq-remove (lambda (header)
                                      (and (equal (ngit-http--header-name header) "accept-encoding")
                                           (string-match-p "gzip\\|\\*" (downcase header))))
                                    (aref state 6))))
               (custom-auth (seq-some (lambda (header)
                                        (equal (ngit-http--header-name header) "authorization"))
                                      extra))
               (auth (and (not custom-auth) (aref state 18) (ngit-http--authorization context)))
               (jar (ngit-http--cookie-jar state url))
               (cookie (and jar (ngit-http-cookie-header jar url)))
               (method (if post "POST" "GET"))
               (opts (ngit-http--wire-options config url))
               (headers
                (ngit-http--request-headers
                 extra (append (when auth (list (concat "Authorization: " auth)))
                        (when cookie (list cookie))
                        (when gzip (list "Accept-Encoding: gzip"))
                        (list (concat "User-Agent: "
                                      (or (ngit-http--text config "useragent" "GIT_HTTP_USER_AGENT")
                                          "git/2.47.3")))
                        (if post
                            (list (concat "Content-Type: application/x-" (aref state 2) "-request")
                                  (concat "Accept: application/x-" (aref state 2) "-result")
                                  (if (and (nth 2 payload)
                                           (or (aref state 13) (assoc "authtype" (aref context 1))))
                                      "Expect: 100-continue" "Expect:"))
                          (list "Accept: */*" "Pragma: no-cache"))
                        (when (and (not resource) (not (eq post 'probe)) (> (aref state 9) 0))
                          (list (format "Git-Protocol: version=%d" (aref state 9))))
                        (when (nth 3 payload) (list "Content-Encoding: gzip")))))
               body)
          (unless (equal (aref state 12) (nth 1 (ngit-http--url url)))
            (setq opts (plist-put (plist-put opts :cert nil) :key nil)))
          (setq opts (plist-put opts :diagnostic-url (ngit-http--diagnostic-url state)))
          (ngit-http--trace-request url method headers)
          (unwind-protect
              (let* ((result (ngit-http-wire-request (aref state 10) url method headers payload opts))
                     (status (nth 0 result))
                     (received (nth 1 result))
                     (redirect (memq status '(301 302 303 307 308)))
                     (read-redirect-body
                      (and redirect (eq resource 'packfile)
                           (not (eq t (ngit-http--follow config))))))
                (setq body (nth 2 result))
                (when jar (ngit-http-cookie-receive jar url received))
                (ngit-http--trace (format "<= Recv header: HTTP/1.1 %d" status))
                (dolist (entry received)
                  (ngit-http--trace (concat "<= Recv header: " (car entry) ": [redacted]")))
                (cond
                 ((and redirect (not read-redirect-body))
                  (let ((follow (ngit-http--follow config))
                        (location (cdr (assoc "location" received))))
                    (unless (and follow location (or (and (not post) (not (eq resource t))) (eq follow t)))
                      (ngit-http--status-error state status post resource))
                    (when (>= redirects 20)
                      (ngit-transport--fail "fatal: maximum HTTP redirects followed"))
                    (let* ((old (ngit-http--url url))
                           (next (ngit-http--url (ngit-http--redirect url location)))
                           (same-origin (equal (nth 1 old) (nth 1 next)))
                           (suffix (unless resource
                                     (if post (concat "/" (aref state 2))
                                       (concat "/info/refs?service=" (aref state 2))))))
                      (when (and (equal (nth 3 old) "https") (equal (nth 3 next) "http"))
                        (ngit-transport--fail "fatal: HTTPS redirect to HTTP refused"))
                      (when (or (nth 2 next)
                                (and post (or (not same-origin) (not (memq status '(307 308))))))
                        (ngit-transport--fail "fatal: unsupported HTTP redirect"))
                      (unless (or resource (string-suffix-p suffix (car next)))
                        (ngit-transport--fail "fatal: unable to update url base from redirection"))
                      (when (and (not resource) (not post) same-origin)
                        (ngit-http--remember-discovery-redirect state location (and auth (not challenged))))
                      (let ((base (if resource (car next)
                                    (substring (car next) 0 (- (length (car next)) (length suffix))))))
                        (unless same-origin
                          (aset state 19 nil)
                          (aset state 6 nil)
                          (when resource (aset state 15 t))
                          (aset state 11 (ngit-http--config (aref state 0) base)))
                        (when (or (not same-origin)
                                  (not (ngit-credential--complete context))
                                  (and (or challenged resource post) (aref context 3)
                                       (not (equal (nth 5 next) (nth 5 old)))))
                          (aset state 18 nil)
                          (aset state 7 (ngit-http--credential (aref state 0) base))
                          (setq challenged nil))
                        (unless resource (aset state 1 base)))
                      (setq url (car next) redirects (1+ redirects)))))
                 ((= status 401)
                  (when (eq (aref state 19) 'absolute) (aset state 19 nil))
                  (when auth
                    (ngit-credential-clear-challenges context)
                    (ngit-credential-set-challenges context received)
                    (ngit-credential-reject context))
                  (when (or auth custom-auth challenged (aref state 15) (and post (nth 2 payload)))
                    (unless (or custom-auth (ngit-http--download-p resource))
                      (ngit-http--show-error-body state body received auth))
                    (ngit-http--status-error state status post resource))
                  (setq challenged t)
                  (unless (or post resource retried)
                    (unless (ngit-credential--complete context)
                      (aset state 17 (aref state 1)))
                    (setq retried t))
                  (when (zerop redirects)
                    (ngit-credential-set-challenges context received))
                  (ngit-credential-fill context t)
                  (aset state 18 t))
                 ((and (eq resource t) (= status 404)) (setq response (cons nil url)))
                 ((and (/= status 200) (not read-redirect-body))
                  (unless (or custom-auth (ngit-http--download-p resource))
                    (ngit-http--show-error-body state body received auth))
                  (ngit-http--status-error state status post resource))
                 (t
                  (when auth
                    (ngit-credential-clear-challenges context)
                    (ngit-credential-approve context))
                  (when (eq post 'probe)
                    (aset state 13
                          (seq-some
                           (lambda (entry) (and (equal (car entry) "www-authenticate")
                                                (string-prefix-p "negotiate" (downcase (cdr entry)))))
                           received)))
                  (ngit-http--content-type state post resource received)
                  (let* ((encodings (seq-filter (lambda (entry) (equal (car entry) "content-encoding"))
                                                received))
                         (encoding (cdar encodings)))
                    (when (cdr encodings)
                      (ngit-transport--fail "fatal: multiple HTTP response encodings"))
                    (cond
                     ((or (null encoding) (equal (downcase encoding) "identity")))
                     ((equal (downcase encoding) "gzip")
                      (let ((decoded (ngit-http--gunzip body))
                            (original body))
                        (setq body decoded)
                        (ngit-http--check (ngit-http--call "fclose" original) "compressed response close")))
                     (t (ngit-transport--fail "fatal: unsupported HTTP response encoding"))))
                  (setq response (cons body url) body nil))))
            (when body (ngit-http--check (ngit-http--call "fclose" body) "response close")))))
      response)))
(defun ngit-http--packet (conn)
  (let ((header (ngit-transport-read conn 4)))
    (unless (and header (= (length header) 4) (ngit-hex-p header 4))
      (ngit-transport--fail "fatal: malformed smart HTTP advertisement"))
    (let ((size (string-to-number header 16)))
      (cond ((= size 0) 'flush)
            ((or (< size 4) (> size 65520)) (ngit-transport--fail "fatal: unsupported HTTP packet"))
            (t (or (ngit-transport-read conn (- size 4))
                   (ngit-transport--fail "fatal: truncated HTTP packet")))))))

(defun ngit-http--fill-proactive (context)
  (condition-case err
      (ngit-credential-fill context)
    (ngit-fatal
     (let ((message (cadr err)))
       (if (and (stringp message) (string-prefix-p "fatal: could not read " message))
           (ngit--die "%s\nfatal: remote helper '%s' aborted session"
                      message (cdr (assoc "protocol" (aref context 1))))
         (signal (car err) (cdr err)))))))

(defun ngit-http--remember-discovery-redirect (state location proactive)
  (if (string-match-p "\\`\\(?:https?:\\)?//" location)
      (aset state 19 (and proactive 'absolute))
    (unless (aref state 19)
      (aset state 19 'relative))))

(defun ngit-http--credential (repo url)
  (let ((context (ngit-credential-create repo url)))
    (aset context 9 '("authtype" "state"))
    context))

(defun ngit-http--state (repo url service &optional anonymous)
  "Create HTTP request state for URL and SERVICE.
ANONYMOUS is used for a separate origin that supplied no credentials."
  (let* ((parts (ngit-http--url url))
         (base (replace-regexp-in-string "/+\\'" "" (car parts)))
         ;; The final fields track dumb mode, anonymity, cookies,
         ;; the discovery retry URL, whether Authorization is enabled, and
         ;; the kind of redirect that changes how static resources authenticate.
         (state (vector repo base service nil nil nil nil (ngit-http--credential repo url) 0
                        (ngit-transport-protocol-version repo service)
                        (vector nil) (ngit-http--config repo url)
                        (unless anonymous (nth 1 parts)) nil nil anonymous nil base nil nil)))
    (unless anonymous
      (aset state 6 (ngit-http--extra (aref state 11)))
      (let ((file (ngit-http--text (aref state 11) "cookiefile"))
            (save (ngit-http--setting (aref state 11) "savecookies")))
        (when file
          (require 'ngit-http-cookie)
          (aset state 16 (ngit-http-cookie-open
                          file (and save (ngit--config-boolean-value save "http.saveCookies")) url))))
      (let ((mode (ngit-http--text (aref state 11) "proactiveauth")))
        (cond
         ((member mode '("auto" "basic"))
          (aset state 18 t)
          (unless (seq-some (lambda (header)
                              (equal (ngit-http--header-name header) "authorization"))
                            (aref state 6))
            (let ((context (aref state 7)))
              (when (and (equal mode "basic") (not (nth 2 parts)))
                (ngit-credential-set-challenges context '(("www-authenticate" . "Basic"))))
              (ngit-http--fill-proactive context))))
         ((and mode (not (equal mode "none")))
          (ngit-native-write-stderr "warning: Unknown value for http.proactiveauth\n")))))
    state))

(defun ngit-http--dumb-redirect-credentials (state)
  (let ((previous (aref state 7))
        (url (aref state 1)))
    (pcase (aref state 19)
      ('absolute
       ;; A proactive discovery request can succeed before the absolute
       ;; redirect drops URL userinfo for subsequent static requests.
       (let ((context (ngit-http--credential (aref state 0) url)))
         (ngit-credential-fill context)
         (aset state 7 context)))
      ('relative
       (when (and (aref previous 3) (ngit-credential--complete previous)
                  (not (equal (nth 2 (aref previous 0)) (nth 2 (ngit-credential--url url)))))
         (let ((context (ngit-http--credential (aref state 0) url)))
           ;; Keep the authenticated identity, and use the target helper
           ;; configuration to approve it after a successful static request.
           (aset context 1
                 (append (seq-filter (lambda (item) (member (car item) '("protocol" "host" "path")))
                                     (aref context 1))
                         (seq-remove (lambda (item) (member (car item) '("protocol" "host" "path" "wwwauth[]")))
                                     (aref previous 1))))
           (aset state 7 context)))))))

(declare-function ngit-pack--write-pointer "ngit-pack" (fd addr len))

(defun ngit-http-download (repo url path &optional kind)
  "Download URL into PATH using REPO's HTTP and credential settings.
A KIND of packfile uses the redirect rules for pack URI downloads."
  (let* ((parts (ngit-http--url url))
         (state (ngit-http--state repo url "git-upload-pack"))
         (body (car (ngit-http--request state (car parts) nil nil (or kind 'download)))) fd)
    (unwind-protect
        (progn
          (setq fd (ngit-native-fd-open path #o1101 #o600))
          (when (< fd 0)
            (ngit-transport--fail "fatal: could not write HTTP download: %s"
                                  (ngit-transport--errno-string (- fd))))
          (ngit-native--with-memory (buffer 65536)
            (let ((address (nl-ffi-memory-address buffer)) count)
              (while (> (setq count (ngit-http--call "fread" address 1 65536 body)) 0)
                (ngit-pack--write-pointer fd address count)))))
      (when (and fd (>= fd 0)) (ngit-native-fd-close fd))
      (ngit-http--check (ngit-http--call "fclose" body) "response close"))))

(defun ngit-http-open (repo url service)
  "Open HTTP SERVICE and retain its discovery advertisement."
  (let* ((state (ngit-http--state repo url service))
         (base (aref state 1))
         (conn (vector ngit-transport--tag 0 -1 -1 nil nil state)) success)
    (unwind-protect
        (progn
          (let* ((suffix (concat "/info/refs?service=" service))
                 (response (ngit-http--request state (concat base suffix) nil))
                 (effective (cdr response)))
            (aset state 4 (car response))
            (unless (string-suffix-p suffix effective)
              (ngit-transport--fail "fatal: unsupported HTTP discovery redirect"))
            (aset state 1 (substring effective 0 (- (length effective) (length suffix))))
            (unless (or ngit-transport--quiet (equal base (aref state 1)))
              (ngit-native-write-stderr (format "warning: redirecting to %s\n"
                                                (ngit-http--diagnostic-url state))))
            (when (aref state 14)
              (ngit-http--dumb-redirect-credentials state))
            (aset conn 3 (ngit-http--fd (car response))))
          (unless (aref state 14)
            (let ((preamble (ngit-http--packet conn)) (offset 0) (version 0)
                (ngit-tr--receiving (equal service "git-receive-pack"))
                unused)
            (cond
             ((member preamble (list (concat "# service=" service)
                                     (concat "# service=" service "\n")))
              (unless (eq (ngit-http--packet conn) 'flush)
                (ngit-transport--fail "fatal: invalid smart HTTP service preamble"))
              (setq offset (+ 8 (length preamble))))
             ((member preamble '("version 2" "version 2\n")) (setq version 2))
             (t (ngit-transport--fail "fatal: invalid smart HTTP service preamble")))
            (let ((packet (ngit-http--packet conn)) (first t)
                  (seen (make-hash-table :test 'equal)))
              (when (= version 0)
                (cond ((member packet '("version 1" "version 1\n"))
                       (setq version 1 packet (ngit-http--packet conn)))
                      ((member packet '("version 2" "version 2\n"))
                       (setq version 2 packet (ngit-http--packet conn)))))
              (while (stringp packet)
                (unless (= version 2)
                  (when first
                    ;; The first line names the format of all of them.
                    (let ((at (string-match "object-format=\\([a-z0-9]+\\)" packet)))
                      (setq unused (ngit-tr--unused-offer-p packet))
                      (unless unused
                        (let ((name (and at (match-string 1 packet))))
                          ;; Git's push adds its own last line when the
                          ;; helper gives up.
                          (when (and ngit-tr--receiving
                                     (not (equal (or name "sha1") ngit-hash-name)))
                            (ngit--die-with 1 "fatal: the receiving end does not support this repository's hash algorithm\nfatal: the remote end hung up unexpectedly\nerror: failed to push some refs to '%s'"
                                            (ngit-tr--display-url url)))
                          (ngit-tr--adopt-format name 0)))))
                  ;; An unused offer is followed by nothing but its own line,
                  ;; whose object name has the server's width.
                  (unless unused
                    (unless (and (>= (length packet) (+ 2 ngit-hash-hex))
                                 (ngit-hex-p (substring packet 0 ngit-hash-hex) ngit-hash-hex)
                                 (= (aref packet ngit-hash-hex) ?\s)
                                 (or first (not (string-search "\0" packet))))
                      (ngit-transport--fail "fatal: invalid HTTP advertised ref"))
                    (let* ((end (if (string-suffix-p "\n" packet) (1- (length packet)) (length packet)))
                           (nul (string-search "\0" packet))
                           (name (substring packet (1+ ngit-hash-hex) (or nul end)))
                           (plain (if (string-suffix-p "^{}" name) (substring name 0 -3) name))
                           (zero (equal (substring packet 0 ngit-hash-hex) ngit-hash-null)))
                      (unless (and (not (gethash name seen))
                                   (if zero (and first (equal name "capabilities^{}"))
                                     (or (equal name "HEAD")
                                         (and (string-prefix-p "refs/" plain)
                                              (ngit--valid-branch-name-p plain)))))
                        (ngit-transport--fail "fatal: invalid HTTP advertised ref name"))
                      (puthash name t seen))))
                (setq first nil packet (ngit-http--packet conn)))
              (unless (and (eq packet 'flush) (null (ngit-transport-read conn 1)))
                (ngit-transport--fail "fatal: invalid HTTP advertisement termination")))
            (aset state 9 version)
            (ngit-http--seek (aref state 4) offset)
            (aset conn 5 nil))
          (aset state 3 (ngit-http--file))
            (aset conn 2 (ngit-http--fd (aref state 3))))
          (setq success t) conn)
      (unless success (ngit-http-close conn)))))

(defun ngit-http-p (conn)
  (and (> (length conn) 6) (vectorp (aref conn 6)) (= (length (aref conn 6)) 20)))

(defun ngit-http-resource (state url)
  "Fetch a dumb HTTP resource, returning a FILE spool or nil for status 404."
  (car (ngit-http--request (copy-sequence state) url nil nil t)))

(defun ngit-http-dumb-p (conn)
  (and (ngit-http-p conn) (aref (aref conn 6) 14)))

(defun ngit-http-before-write (conn bytes)
  "Account for BYTES and start the next upload-pack RPC after a drained response."
  (let ((state (aref conn 6)))
    (when (aref state 5)
      (unless (equal (aref state 2) "git-upload-pack")
        (ngit-transport--fail "fatal: HTTP RPC already sent"))
      ;; Packet readers normally stop at the final flush, without an EOF
      ;; read.  Check the spool position instead of relying on CONN's EOF.
      (let* ((fd (aref conn 3))
             (position (ngit-http--call "lseek" fd 0 1))
             (end (ngit-http--call "lseek" fd 0 2)))
        (unless (= position (ngit-http--call "lseek" fd position 0))
          (ngit-transport--fail "fatal: cannot seek HTTP response"))
        (unless (and (>= position 0) (= position end))
          (ngit-transport--fail "fatal: HTTP response not fully read")))
      (let ((file (aref state 3)))
        (aset state 3 nil)
        (aset conn 2 -1)
        (ngit-http--check (ngit-http--call "fclose" file) "request close"))
      (aset state 3 (ngit-http--file))
      (aset conn 2 (ngit-http--fd (aref state 3)))
      (aset state 8 0)
      (aset state 5 nil))
    (aset state 8 (+ (aref state 8) (string-bytes bytes)))))

(defun ngit-http-response-end (conn command)
  "Require the end of a stateless COMMAND response after its final flush."
  (let ((header (ngit-transport-read conn 4)))
    (when header
      (unless (and (= (length header) 4) (ngit-hex-p header 4))
        (ngit--die "fatal: protocol error: bad line length character: %.4s" header))
      (let ((size (string-to-number header 16)))
        (when (or (= size 3) (> size 65520))
          (ngit--die "fatal: protocol error: bad line length %d" size))
        (when (> size 4)
          (let ((line (ngit-transport-read conn (- size 4))))
            (when (and line (string-prefix-p "ERR " line))
              (ngit--die "fatal: remote error: %s" (string-trim-right (substring line 4)))))))
      (ngit-transport--fail
       (if (eq command 'ls-refs)
           "fatal: expected response end packet after ref listing"
         "fatal: git fetch-pack: expected response end packet")))))

(defun ngit-http--check-v2-response (file request)
  "Check every RPC packet, including bytes after a flush, as remote-curl does."
  (let ((owner (nl-ffi-memory-allocate 24)) (offset 0) size lsrefs)
    (unwind-protect
        (progn
          (ngit-http--seek request 0)
          (let ((count (ngit-http--call "fread" (nl-ffi-memory-address owner) 1 24 request)))
            (setq lsrefs (string-search "command=ls-refs"
                                        (ptr-read-bytes (nl-ffi-memory-address owner) count))))
          (ngit-http--seek request 0)
          (ngit-http--check (ngit-http--call "fseek" file 0 2) "response seek")
          (setq size (ngit-http--call "ftell" file))
          (while (< offset size)
            (let ((available (- size offset)))
              (when (< available 4)
                (ngit-native-write-stderr
                 (format "error: %d bytes of length header were received\n" available))
                (ngit-transport--fail
                 (if lsrefs "fatal: expected response end packet after ref listing"
                   "fatal: the remote end hung up unexpectedly")))
              (ngit-http--seek file offset)
              (unless (= 4 (ngit-http--call "fread" (nl-ffi-memory-address owner) 1 4 file))
                (ngit-transport--fail "fatal: cannot read HTTP response"))
              (let ((header (ptr-read-bytes (nl-ffi-memory-address owner) 4)))
                (unless (ngit-hex-p header 4)
                  (ngit-native-write-stderr
                   (format "fatal: remote-curl: bad line length character: %.4s\n" header))
                  (ngit-transport--fail
                   (if lsrefs "fatal: expected flush after ref listing"
                     "fatal: the remote end hung up unexpectedly")))
                (let ((length (string-to-number header 16)))
                  (when (= length 2)
                    (ngit-native-write-stderr "fatal: remote-curl: unexpected response end packet\n")
                    (ngit-transport--fail "fatal: the remote end hung up unexpectedly"))
                  (when (> length available)
                    (ngit-native-write-stderr
                     (format "error: %d bytes of body are still expected\n" (- length available)))
                    (ngit-transport--fail
                     (if lsrefs "fatal: expected response end packet after ref listing"
                       "fatal: git fetch-pack: expected response end packet")))
                  (setq offset (+ offset (max length 4))))))))
      (ngit-http--seek file 0)
      ;; fread may retain lookahead; transport reads use the raw descriptor.
      (unless (= 0 (ngit-http--call "lseek" (ngit-http--fd file) 0 0))
        (ngit-transport--fail "fatal: cannot seek HTTP response"))
      (nl-ffi-memory-release owner))))

(defun ngit-http-ready (conn)
  "Send a pending complete RPC once, before its first response read."
  (let ((state (aref conn 6)))
    (when (and (> (aref state 8) 0) (not (aref state 5)))
      ;; Mark before performing: errors and unwind cleanup must never retry push.
      (aset state 5 t)
      (let* ((url (concat (aref state 1) "/" (aref state 2)))
             (payload (if (equal (aref state 2) "git-upload-pack")
                          (ngit-http--payload state)
                        (unless (ngit-windows-p) (ngit-http--payload state t))))
             response)
        (unwind-protect
            (progn
              (when (nth 2 payload)
                ;; Git probes large RPCs with a four-byte flush before
                ;; committing to a non-replayable chunked upload.
                (let ((file (ngit-http--file)) (owner (ngit-http--string "0000")))
                  (unwind-protect
                      (progn
                        (unless (= 4 (ngit-http--call "fwrite" (nl-ffi-memory-address owner) 1 4 file))
                          (ngit-transport--fail "fatal: cannot write HTTP probe"))
                        (let ((probe (ngit-http--request state url 'probe (list file 4))))
                          (ngit-http--check (ngit-http--call "fclose" (car probe)) "probe close")))
                    (ngit-http--call "fclose" file)
                    (nl-ffi-memory-release owner))))
              (when ngit-transport--verbose
                (ngit-native-write-stderr
                 (format "POST %s (%s)\n" (aref state 2)
                         (cond ((nth 2 payload) "chunked")
                               ((nth 3 payload) (format "gzip %d to %d bytes" (aref state 8) (nth 1 payload)))
                               (t (format "%d bytes" (aref state 8)))))))
              (setq response (ngit-http--request state url t payload)))
          (when (and payload (not (equal (car payload) (aref state 3))))
            (ngit-http--check (ngit-http--call "fclose" (car payload)) "gzip spool close")))
        (when (aref state 4)
          (ngit-http--check (ngit-http--call "fclose" (aref state 4)) "discovery close"))
        (aset state 4 (car response))
        (aset conn 3 (ngit-http--fd (car response)))
        (aset conn 5 nil)
        (when (= (aref state 9) 2)
          (ngit-http--check-v2-response (car response) (aref state 3)))))))

(defun ngit-http-release-state (state)
  (unless (ngit-windows-p) (ngit-http-wire-close (aref state 10)))
  (when (aref state 16)
    (let ((jar (aref state 16)))
      (aset state 16 nil)
      (ngit-http-cookie-close jar))))

(defun ngit-http-close (conn)
  "Release FILE spools idempotently without ever sending an RPC."
  (let ((state (aref conn 6)) failed)
    (ngit-http-release-state state)
    (dolist (slot '(3 4))
      (when (aref state slot)
        (let ((file (aref state slot)))
          (aset state slot nil)
          (unless (= 0 (ngit-http--call "fclose" file)) (setq failed t)))))
    (aset conn 2 -1) (aset conn 3 -1) (aset conn 4 0)
    (when failed (ngit-transport--fail "fatal: cannot close HTTP spool"))
    0))

(provide 'ngit-transport-http)
;;; ngit-transport-http.el ends here
