;;; ngit-http-wire.el --- Linux HTTP/1.1 transport -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'ngit-native)

(declare-function ngit-http--call "ngit-transport-http" (name &rest args))
(declare-function ngit-http--file "ngit-transport-http" ())
(declare-function ngit-http--seek "ngit-transport-http" (file offset))
(declare-function ngit-http--string "ngit-transport-http" (text))
(declare-function ngit-http--url "ngit-transport-http" (url))
(declare-function ngit-transport--fail "ngit-transport-process" (format-string &rest args))
(declare-function ngit-http--tls-symbol "ngit-transport-http" (name))
(declare-function ptr-read-bytes "ext:nelisp" (address size))
(declare-function ptr-read-u32 "ext:nelisp" (address offset))
(declare-function ptr-read-u64 "ext:nelisp" (address offset))
(declare-function ptr-write-bytes "ext:nelisp" (address bytes))
(declare-function ptr-write-u32 "ext:nelisp" (address offset value))
(declare-function ptr-write-u64 "ext:nelisp" (address offset value))
(declare-function syscall-direct "ext:nelisp" (number a b c d e f))

(cl-defstruct (ngit-http-wire--conn (:constructor ngit-http-wire--make))
  key fd tls credentials verify-name (input ""))

(defvar ngit-http-wire--scratch)
(defvar ngit-http-wire--buffer)
(defvar ngit-http-wire--read-buffer)
(defvar ngit-http-wire--uploading nil)
(defvar ngit-http-wire--retry-stale nil)
(defvar ngit-http-wire--diagnostic-url nil)
(defvar ngit-http-wire--deadline)
(defvar ngit-http-wire--start)
(defvar ngit-http-wire--speed-end)
(defvar ngit-http-wire--speed-window)
(defvar ngit-http-wire--speed-limit)
(defvar ngit-http-wire--speed-bytes)
(defvar ngit-http-wire--dns-pending nil)
(defvar ngit-http-wire--tls-initialized nil)

(defun ngit-http-wire--fail (reason)
  (ngit-transport--fail "fatal: HTTP %s" reason))

(defun ngit-http-wire--transfer-error (reason)
  (if ngit-http-wire--diagnostic-url
      (ngit-transport--fail "fatal: unable to access '%s': %s" ngit-http-wire--diagnostic-url reason)
    (ngit-http-wire--fail reason)))

(defun ngit-http-wire--address (owner)
  (nl-ffi-memory-address owner))

(defun ngit-http-wire--i32 (code)
  (let ((low (logand code #xffffffff)))
    (if (>= low #x80000000) (- low #x100000000) low)))

(defun ngit-http-wire--clock ()
  (let ((p (+ ngit-http-wire--scratch 16)))
    (unless (= 0 (syscall-direct 228 1 p 0 0 0 0))
      (ngit-http-wire--fail "monotonic clock failed"))
    (+ (* 1000 (ptr-read-u64 p 0)) (/ (ptr-read-u64 p 8) 1000000))))

(defun ngit-http-wire--progress (bytes)
  (let ((now (ngit-http-wire--clock)))
    (when (>= now ngit-http-wire--deadline)
      (ngit-http-wire--transfer-error
       (format "Operation timed out after %d milliseconds" (- now ngit-http-wire--start))))
    (when ngit-http-wire--speed-end
      (when (>= now ngit-http-wire--speed-end)
        (when (< (* 1000 ngit-http-wire--speed-bytes)
                 (* ngit-http-wire--speed-limit ngit-http-wire--speed-window))
          (ngit-http-wire--transfer-error
           (format "Operation too slow. Less than %d bytes/sec transferred the last %d seconds"
                   ngit-http-wire--speed-limit (/ ngit-http-wire--speed-window 1000))))
        (setq ngit-http-wire--speed-end (+ now ngit-http-wire--speed-window)
              ngit-http-wire--speed-bytes 0))
      (setq ngit-http-wire--speed-bytes (+ ngit-http-wire--speed-bytes bytes)))))

(defun ngit-http-wire--poll (fd events deadline)
  "Return poll events or zero when DEADLINE expires."
  (let ((p ngit-http-wire--scratch) result)
    (ptr-write-u32 p 0 fd)
    (ptr-write-u32 p 4 events)
    (while (null result)
      (let* ((left (max 0 (- deadline (ngit-http-wire--clock))))
             (n (syscall-direct 7 p 1 (min left #x7fffffff) 0 0 0)))
        (cond ((> n 0) (setq result (ash (ptr-read-u32 p 4) -16)))
              ((= n 0) (setq result 0))
              ((/= n -4) (ngit-http-wire--fail "socket poll failed")))))
    result))

(defun ngit-http-wire--wait (fd event)
  (while (= 0 (ngit-http-wire--poll
                fd event (min ngit-http-wire--deadline
                              (or ngit-http-wire--speed-end ngit-http-wire--deadline))))
    (ngit-http-wire--progress 0)))

(defun ngit-http-wire--release-dns (owners)
  (let ((addresses (ptr-read-u64 (ngit-http-wire--address (car owners)) 24)))
    (unless (= 0 addresses) (ngit-http--call "freeaddrinfo" addresses)))
  (mapc #'nl-ffi-memory-release owners))

(defun ngit-http-wire--dns-error (block)
  (ngit-http-wire--i32 (ngit-http--call "gai_error" block)))

(defun ngit-http-wire--resolve (host port deadline proxy)
  ;; glibc can continue an uncancellable NSS lookup after the deadline.
  (when ngit-http-wire--dns-pending
    (when (= -100 (ngit-http-wire--dns-error
                   (ngit-http-wire--address (car ngit-http-wire--dns-pending))))
      (ngit-http-wire--fail "previous DNS lookup still pending"))
    (ngit-http-wire--release-dns ngit-http-wire--dns-pending)
    (setq ngit-http-wire--dns-pending nil))
  (let* ((block (nl-ffi-memory-allocate 120))
         (name (ngit-http--string host))
         (service (ngit-http--string port))
         (owners (list block name service))
         (p (ngit-http-wire--address block))
         ;; x86-64 glibc gaicb, pointer array, then addrinfo hints.
         (list-p (+ p 56))
         (hints (+ p 64))
         (time (+ ngit-http-wire--scratch 32))
         submitted success)
    (unwind-protect
        (progn
          ;; Anonymous mapped memory starts zeroed.
          (ptr-write-u64 p 0 (ngit-http-wire--address name))
          (ptr-write-u64 p 8 (ngit-http-wire--address service))
          (ptr-write-u64 p 16 hints)
          (ptr-write-u64 list-p 0 p)
          (ptr-write-u32 hints 0 #x400)
          (ptr-write-u32 hints 8 1)
          (unless (= 0 (ngit-http--call "getaddrinfo_a" 1 list-p 1 0))
            (ngit-http-wire--fail "cannot start DNS lookup"))
          (setq submitted t)
          (while (= -100 (ngit-http-wire--dns-error p))
            (let ((left (- deadline (ngit-http-wire--clock))))
              (when (<= left 0)
                (ngit-http-wire--transfer-error
                 (format "Resolving timed out after %d milliseconds"
                         (- (ngit-http-wire--clock) ngit-http-wire--start))))
              (ptr-write-u64 time 0 (/ left 1000))
              (ptr-write-u64 time 8 (* (% left 1000) 1000000))
              (ngit-http--call "gai_suspend" list-p 1 time)))
          (unless (= 0 (ngit-http-wire--dns-error p))
            (ngit-http-wire--transfer-error
             (format "Could not resolve %s: %s" (if proxy "proxy" "host") host)))
          (setq success t)
          owners)
      (unless success
        (when (and submitted (= -100 (ngit-http-wire--dns-error p)))
          (ngit-http--call "gai_cancel" p))
        (if (and submitted (= -100 (ngit-http-wire--dns-error p)))
            (setq ngit-http-wire--dns-pending owners)
          (ngit-http-wire--release-dns owners))))))

(defun ngit-http-wire--tcp (host port deadline proxy)
  (let* ((owners (ngit-http-wire--resolve host port deadline proxy))
         (info (ptr-read-u64 (ngit-http-wire--address (car owners)) 24))
         connected)
    (unwind-protect
        (while (and (/= 0 info) (not connected) (< (ngit-http-wire--clock) deadline))
          (let* ((family (ptr-read-u32 info 4))
                 (protocol (ptr-read-u32 info 12))
                 (next (ptr-read-u64 info 40))
                 (fd (syscall-direct 41 family #x80801 protocol 0 0 0)))
            (when (>= fd 0)
              (unwind-protect
                  (let ((rc (syscall-direct 42 fd (ptr-read-u64 info 24)
                                            (ptr-read-u32 info 16) 0 0 0))
                        (probe (+ ngit-http-wire--scratch 32)))
                    (when (and (memq rc '(-115 -4))
                               (/= 0 (ngit-http-wire--poll
                                      fd 4 (if (= next 0) deadline
                                             (min deadline (+ (ngit-http-wire--clock) 1500))))))
                      (ptr-write-u32 probe 4 4)
                      (setq rc (syscall-direct 55 fd 1 4 probe (+ probe 4) 0))
                      (when (= rc 0) (setq rc (ptr-read-u32 probe 0))))
                    (when (= rc 0) (setq connected fd)))
                (unless connected (syscall-direct 3 fd 0 0 0 0 0))))
            (setq info next)))
      (ngit-http-wire--release-dns owners))
    (or connected
        (let* ((now (ngit-http-wire--clock))
               (elapsed (- now ngit-http-wire--start)))
          (ngit-http-wire--transfer-error
           (if (>= now deadline)
               (format "Connection timed out after %d milliseconds" elapsed)
             (format "Failed to connect to %s port %s after %d ms: Could not connect to server"
                     host port elapsed)))))))

(defun ngit-http-wire--dispose (conn)
  (when (ngit-http-wire--conn-tls conn)
    (ngit-http--call "gnutls_deinit" (ngit-http-wire--conn-tls conn)))
  (when (ngit-http-wire--conn-credentials conn)
    (ngit-http--call "gnutls_certificate_free_credentials"
                    (ngit-http-wire--conn-credentials conn)))
  (when (ngit-http-wire--conn-verify-name conn)
    (nl-ffi-memory-release (ngit-http-wire--conn-verify-name conn)))
  (when (ngit-http-wire--conn-fd conn)
    (syscall-direct 3 (ngit-http-wire--conn-fd conn) 0 0 0 0 0)))

(defun ngit-http-wire-close (cache)
  "Close the persistent connection in CACHE."
  (let ((conn (aref cache 0)))
    (aset cache 0 nil)
    (when conn (ngit-http-wire--dispose conn))))

(defun ngit-http-wire--tls-check (code reason)
  (when (< (ngit-http-wire--i32 code) 0)
    (ngit-http-wire--fail reason)))

(defun ngit-http-wire--tls-path (credentials function path)
  (when path
    (let ((owner (ngit-http--string path)))
      (unwind-protect
          (ngit-http-wire--tls-check
           (ngit-http--call function credentials (ngit-http-wire--address owner) 1)
           "cannot load TLS trust store")
        (nl-ffi-memory-release owner)))))

(defun ngit-http-wire--library-error (function code)
  (let ((text (ngit-http--call function code)))
    (ptr-read-bytes text (ngit-http--call "strlen" text))))

(defun ngit-http-wire--certificate-error (session host options)
  (let ((status (ngit-http--call "gnutls_session_get_verify_cert_status" session)))
    (ngit-http-wire--transfer-error
     (if (= status (logior #x4000 #x2))
         (format "SSL: certificate subject name does not match target hostname '%s'" host)
       (format "server verification failed: %s (CAfile: %s CRLfile: none)"
               (cond ((/= 0 (logand status #x40)) "certificate signer not trusted.")
                     ((/= 0 (logand status #x400)) "certificate has expired.")
                     ((/= 0 (logand status #x200)) "certificate is not yet activated.")
                     (t "certificate verification failed."))
               (or (plist-get options :ca-file)
                   (and (not (plist-get options :ca-path)) "/etc/ssl/certs/ca-certificates.crt")
                   "none"))))))

(defun ngit-http-wire--enable-tls (conn host options)
  (unless ngit-http-wire--tls-initialized
    (ngit-http-wire--tls-check (ngit-http--call "gnutls_global_init") "TLS initialization failed")
    (setq ngit-http-wire--tls-initialized t))
  (let* ((p (+ ngit-http-wire--scratch 32))
         (priority (ngit-http--string "NORMAL:-VERS-ALL:+VERS-TLS1.3:+VERS-TLS1.2"))
         (name (ngit-http--string host))
         (cert-path (plist-get options :cert))
         (key-path (or (plist-get options :key) cert-path))
         cert key credentials session)
    (setf (ngit-http-wire--conn-verify-name conn) name)
    (unwind-protect
        (progn
          (ngit-http-wire--tls-check (ngit-http--call "gnutls_certificate_allocate_credentials" p)
                                    "cannot allocate TLS credentials")
          (setq credentials (ptr-read-u64 p 0))
          (setf (ngit-http-wire--conn-credentials conn) credentials)
          (when (or (not (plist-member options :ssl-verify)) (plist-get options :ssl-verify))
            (let ((ca-file (plist-get options :ca-file))
                  (ca-path (plist-get options :ca-path)))
              (if (or ca-file ca-path)
                  (progn
                    (ngit-http-wire--tls-path credentials "gnutls_certificate_set_x509_trust_file" ca-file)
                    (ngit-http-wire--tls-path credentials "gnutls_certificate_set_x509_trust_dir" ca-path))
                (ngit-http-wire--tls-check
                 (ngit-http--call "gnutls_certificate_set_x509_system_trust" credentials)
                 "cannot load system TLS trust"))))
          (when cert-path
            (setq cert (ngit-http--string cert-path)
                  key (ngit-http--string key-path))
            (ngit-http-wire--tls-check
             (ngit-http--call "gnutls_certificate_set_x509_key_file" credentials
                              (ngit-http-wire--address cert) (ngit-http-wire--address key) 1)
             "cannot load TLS client identity"))
          ;; GNUTLS_CLIENT | GNUTLS_NONBLOCK | GNUTLS_NO_SIGNAL.
          (ngit-http-wire--tls-check (ngit-http--call "gnutls_init" p #x4a)
                                    "cannot create TLS session")
          (setq session (ptr-read-u64 p 0))
          (setf (ngit-http-wire--conn-tls conn) session)
          (ngit-http-wire--tls-check
           (ngit-http--call "gnutls_priority_set_direct" session (ngit-http-wire--address priority) 0)
           "cannot configure TLS protocol versions")
          (ngit-http-wire--tls-check (ngit-http--call "gnutls_credentials_set" session 1 credentials)
                                    "cannot configure TLS credentials")
          (unless (or (string-search ":" host) (string-match-p "\\`[0-9.]+\\'" host))
            (ngit-http-wire--tls-check
             (ngit-http--call "gnutls_server_name_set" session 1 (ngit-http-wire--address name)
                              (length host))
             "cannot configure TLS server name"))
          (when (or (not (plist-member options :ssl-verify)) (plist-get options :ssl-verify))
            (ngit-http--call "gnutls_session_set_verify_cert" session (ngit-http-wire--address name) 0))
          (ngit-http--call "gnutls_transport_set_int2" session
                           (ngit-http-wire--conn-fd conn) (ngit-http-wire--conn-fd conn))
          (let (rc)
            (while (memq (setq rc (ngit-http-wire--i32 (ngit-http--call "gnutls_handshake" session)))
                         '(-28 -52))
              (ngit-http-wire--wait (ngit-http-wire--conn-fd conn)
                                    (if (= 0 (ngit-http--call "gnutls_record_get_direction" session)) 1 4)))
            (cond
             ((= rc -348) (ngit-http-wire--certificate-error session host options))
             ((< rc 0)
              (ngit-http-wire--transfer-error
               (format "gnutls_handshake() failed: %s"
                       (ngit-http-wire--library-error "gnutls_strerror" rc)))))))
      (mapc #'nl-ffi-memory-release (delq nil (list priority cert key))))))

(defun ngit-http-wire--io (conn outgoing address size)
  (let ((session (ngit-http-wire--conn-tls conn))
        (fd (ngit-http-wire--conn-fd conn))
        result)
    (while (null result)
      (ngit-http-wire--progress 0)
      (let ((n (if session
                   (ngit-http-wire--i32
                    (ngit-http--call (if outgoing "gnutls_record_send" "gnutls_record_recv")
                                     session address size))
                 (syscall-direct (if outgoing 44 45) fd address size
                                 (if outgoing #x4000 0) 0 0))))
        (cond
         ((>= n 0)
          (when (and ngit-http-wire--retry-stale (not outgoing))
            (if (= n 0) (throw 'ngit-http-wire-stale t)
              (setq ngit-http-wire--retry-stale nil)))
          (when (and ngit-http-wire--retry-stale outgoing (= n 0))
            (throw 'ngit-http-wire-stale t))
          (setq result n)
          (ngit-http-wire--progress n))
         ((= n (if session -52 -4)) nil)
         ((= n (if session -28 -11))
          (let ((event (if session
                           (if (= 0 (ngit-http--call "gnutls_record_get_direction" session)) 1 4)
                         (if outgoing 4 1))))
            (if (and outgoing ngit-http-wire--uploading (= event 4))
                (let ((ready (ngit-http-wire--poll
                              fd 5 (min ngit-http-wire--deadline
                                        (or ngit-http-wire--speed-end ngit-http-wire--deadline)))))
                  (when (/= 0 (logand ready 1)) (ngit-http-wire--upload-response conn)))
              (ngit-http-wire--wait fd event))))
         (t
          (when (and ngit-http-wire--retry-stale
                     (memq n (if session '(-53 -54 -110) '(-32 -104))))
            (throw 'ngit-http-wire-stale t))
          (when (and outgoing ngit-http-wire--uploading)
            (ngit-http-wire--upload-response conn))
          (ngit-http-wire--transfer-error
           (if session
               (format "GnuTLS %s error (%d): %s" (if outgoing "send" "recv") n
                       (ngit-http-wire--library-error "gnutls_strerror" n))
             (format "%s failure: %s" (if outgoing "Send" "Recv")
                     (ngit-http-wire--library-error "strerror" (- n)))))))))
    result))

(defun ngit-http-wire--send (conn address length)
  (let ((offset 0))
    (while (< offset length)
      (let ((count (ngit-http-wire--io conn t (+ address offset) (- length offset))))
        (when (= count 0) (ngit-http-wire--fail "socket write made no progress"))
        (setq offset (+ offset count))))))

(defun ngit-http-wire--send-text (conn string)
  (let* ((bytes (encode-coding-string string 'utf-8))
         (owner (nl-ffi-memory-allocate (max 1 (length bytes))))
         (p (ngit-http-wire--address owner)))
    (unwind-protect
        (progn
          (ptr-write-bytes p bytes)
          (ngit-http-wire--send conn p (length bytes)))
      (nl-ffi-memory-release owner))))

(defun ngit-http-wire--fill (conn)
  (let ((count (ngit-http-wire--io conn nil ngit-http-wire--read-buffer 16384)))
    (when (> count 0)
      (setf (ngit-http-wire--conn-input conn)
            (concat (ngit-http-wire--conn-input conn)
                    (ptr-read-bytes ngit-http-wire--read-buffer count)))
      t)))

(defun ngit-http-wire--line (conn limit &optional status-line)
  (let (end)
    (while (null (setq end (string-search "\r\n" (ngit-http-wire--conn-input conn))))
      (when (> (length (ngit-http-wire--conn-input conn)) limit)
        (ngit-http-wire--fail "excessive response line"))
      (unless (ngit-http-wire--fill conn)
        (if status-line (ngit-http-wire--transfer-error "Empty reply from server")
          (ngit-http-wire--fail "truncated response line"))))
    (when (> end limit) (ngit-http-wire--fail "excessive response line"))
    (let ((input (ngit-http-wire--conn-input conn)))
      (setf (ngit-http-wire--conn-input conn) (substring input (+ end 2)))
      (substring input 0 end))))

(defun ngit-http-wire--field (line)
  (unless (and (not (string-match-p "[\0-\x08\x0a-\x1f\x7f]" line))
               (string-match "\\`\\([!#$%&'*+.^_`|~0-9A-Za-z-]+\\):[ \t]*\\(.*\\)\\'" line))
    (ngit-http-wire--fail "malformed header field"))
  (cons (downcase (match-string 1 line)) (string-trim-right (match-string 2 line) "[ \t]+")))

(defun ngit-http-wire--fields (conn budget)
  (let (headers line)
    (while (not (equal (setq line (ngit-http-wire--line conn budget)) ""))
      (setq budget (- budget (length line) 2))
      (when (< budget 2) (ngit-http-wire--fail "excessive response headers"))
      (push (ngit-http-wire--field line) headers))
    (nreverse headers)))

(defun ngit-http-wire--head (conn)
  (let ((status (ngit-http-wire--line conn 8192 t)))
    (unless (and (not (string-match-p "[\0-\x08\x0a-\x1f\x7f]" status))
                 (string-match "\\`HTTP/1\\.\\([01]\\) \\([1-5][0-9][0-9]\\)\\(?: .*\\)?\\'" status))
      (ngit-http-wire--fail "malformed response status"))
    (list (string-to-number (match-string 2 status)) (match-string 1 status)
          (ngit-http-wire--fields conn (- 65536 (length status) 2)))))

(defun ngit-http-wire--terminal-head (conn)
  (let ((response (ngit-http-wire--head conn)) (count 0))
    (while (< (car response) 200)
      (when (or (= (car response) 101) (>= count 16))
        (ngit-http-wire--fail "unsupported informational response"))
      (setq response (ngit-http-wire--head conn) count (1+ count)))
    response))

(defun ngit-http-wire--host-port (parts)
  (let ((authority (nth 4 parts))
        (default (if (equal (nth 3 parts) "https") "443" "80")))
    (unless (string-match "\\`\\(?:\\[\\([^]]+\\)\\]\\|\\([^:]+\\)\\)\\(?::\\([0-9]+\\)\\)?\\'" authority)
      (ngit-http-wire--fail "malformed authority"))
    (let ((host (or (match-string 1 authority) (match-string 2 authority)))
          (port (or (match-string 3 authority) default)))
      (unless (<= 1 (string-to-number port) 65535) (ngit-http-wire--fail "invalid port"))
      (list host port (concat (if (string-search ":" host) (concat "[" host "]") host) ":" port)))))

(defun ngit-http-wire--connect (key parts proxy options)
  (let* ((endpoint (ngit-http-wire--host-port (or proxy parts)))
         (target (ngit-http-wire--host-port parts))
         (ngit-http-wire--deadline
          (min ngit-http-wire--deadline
               (+ (ngit-http-wire--clock) (* 1000 (or (plist-get options :connect-timeout) 10)))))
         (ngit-http-wire--speed-end nil)
         (tls (equal (nth 3 parts) "https"))
         (conn (progn
                 (when tls (ngit-http--tls-symbol "gnutls_global_init"))
                 (ngit-http-wire--make
                  :key key :fd (ngit-http-wire--tcp (car endpoint) (cadr endpoint)
                                                   ngit-http-wire--deadline proxy))))
         success)
    (unwind-protect
        (progn
          (when (and tls proxy)
            (let ((authority (nth 2 target))
                  (auth (plist-get options :proxy-authorization)))
              (ngit-http-wire--send-text
               conn (concat "CONNECT " authority " HTTP/1.1\r\nHost: " authority "\r\n"
                            (if auth (concat "Proxy-Authorization: " auth "\r\n") "") "\r\n"))
              (let ((code (car (ngit-http-wire--terminal-head conn))))
                (unless (<= 200 code 299)
                  (ngit-http-wire--transfer-error (format "CONNECT tunnel failed, response %d" code)))
                (unless (string-empty-p (ngit-http-wire--conn-input conn))
                  (ngit-http-wire--fail "unexpected proxy CONNECT response data")))))
          (when tls (ngit-http-wire--enable-tls conn (car target) options))
          (setq success t)
          conn)
      (unless success (ngit-http-wire--dispose conn)))))

(defun ngit-http-wire--values (headers name)
  (let (values)
    (dolist (header headers)
      (when (equal name (car header))
        (dolist (value (split-string (cdr header) ","))
          (push (string-trim value "[ \t]+" "[ \t]+") values))))
    (nreverse values)))

(defun ngit-http-wire--length (text radix limit)
  (unless (and (<= 1 (length text) limit)
               (string-match-p (if (= radix 16) "\\`[0-9a-fA-F]+\\'" "\\`[0-9]+\\'") text))
    (ngit-http-wire--fail "invalid response body length"))
  (let ((size (string-to-number text radix)))
    (unless (<= 0 size #x7fffffffffffffff)
      (ngit-http-wire--fail "excessive response body length"))
    size))

(defun ngit-http-wire--spool (conn file size)
  "Write SIZE bytes from CONN to FILE, or stream to EOF when SIZE is nil."
  (while (or (null size) (> size 0))
    (let* ((input (ngit-http-wire--conn-input conn))
           (limit (min 16384 (or size 16384)))
           (buffer ngit-http-wire--read-buffer)
           (count (if (string-empty-p input)
                      (ngit-http-wire--io conn nil buffer limit)
                    (let ((n (min limit (length input))))
                      (ptr-write-bytes buffer (substring input 0 n))
                      (setf (ngit-http-wire--conn-input conn) (substring input n))
                      n))))
      (cond ((= count 0)
             (when size
               (ngit-http-wire--transfer-error (format "end of response with %d bytes missing" size)))
             (setq size 0))
            (t
             (unless (= count (ngit-http--call "fwrite" buffer 1 count file))
               (ngit-http-wire--fail "cannot write response spool"))
             (when size (setq size (- size count))))))))

(defun ngit-http-wire--chunked-body (conn file)
  (let ((done nil))
    (while (not done)
      (let* ((line (ngit-http-wire--line conn 8192))
             (extension (string-search ";" line))
             (size (if extension (string-trim-right (substring line 0 extension) "[ \t]+") line))
             (n (ngit-http-wire--length size 16 16)))
        (when (string-match-p "[\0-\x08\x0a-\x1f\x7f]" line)
          (ngit-http-wire--fail "invalid chunk extension"))
        (if (= n 0)
            (setq done t)
          (ngit-http-wire--spool conn file n)
          (unless (string-empty-p (ngit-http-wire--line conn 0))
            (ngit-http-wire--fail "missing chunk delimiter")))))
    (dolist (field (ngit-http-wire--fields conn 65536))
      (when (member (car field) '("content-length" "transfer-encoding" "connection" "trailer"))
        (ngit-http-wire--fail "invalid framing trailer")))))

(defun ngit-http-wire--read-body (conn response file)
  "Read RESPONSE into FILE and return whether CONN can be reused."
  (let* ((status (car response))
         (headers (nth 2 response))
         (lengths (ngit-http-wire--values headers "content-length"))
         (encodings (mapcar #'downcase (ngit-http-wire--values headers "transfer-encoding")))
         (connection (mapcar #'downcase (ngit-http-wire--values headers "connection")))
         (keep (and (not (member "close" connection))
                    (or (equal (nth 1 response) "1") (member "keep-alive" connection))))
         length)
    (when (and encodings (or lengths (not (equal encodings '("chunked")))))
      (ngit-http-wire--fail "ambiguous or unsupported response framing"))
    (when lengths
      (setq length (ngit-http-wire--length (car lengths) 10 19))
      (dolist (item (cdr lengths))
        (unless (= length (ngit-http-wire--length item 10 19))
          (ngit-http-wire--fail "conflicting response lengths"))))
    (cond
     ((= status 204)
      (when (or encodings lengths) (ngit-http-wire--fail "unexpected framing on empty response")))
     ((= status 304) nil)
     (encodings (ngit-http-wire--chunked-body conn file))
     (length (ngit-http-wire--spool conn file length))
     (t (ngit-http-wire--spool conn file nil) (setq keep nil)))
    (unless (string-empty-p (ngit-http-wire--conn-input conn))
      (ngit-http-wire--fail "unexpected bytes after response body"))
    keep))

(defun ngit-http-wire--upload (conn payload)
  (let ((file (car payload)) (left (nth 1 payload)) (chunked (nth 2 payload)))
    (ngit-http--seek file 0)
    (while (> left 0)
      (let ((count (min left 16384)))
        (unless (= count (ngit-http--call "fread" ngit-http-wire--buffer 1 count file))
          (ngit-http-wire--fail "cannot read request spool"))
        (when chunked (ngit-http-wire--send-text conn (format "%x\r\n" count)))
        (ngit-http-wire--send conn ngit-http-wire--buffer count)
        (when chunked (ngit-http-wire--send-text conn "\r\n"))
        (setq left (- left count))))
    (when chunked (ngit-http-wire--send-text conn "0\r\n\r\n"))))

(defun ngit-http-wire--readable (conn deadline)
  (or (not (string-empty-p (ngit-http-wire--conn-input conn)))
      (and (ngit-http-wire--conn-tls conn)
           (> (ngit-http--call "gnutls_record_check_pending" (ngit-http-wire--conn-tls conn)) 0))
      (/= 0 (ngit-http-wire--poll (ngit-http-wire--conn-fd conn) 1 deadline))))

(defun ngit-http-wire--upload-response (conn)
  (let ((count 0))
    (while (ngit-http-wire--readable conn (ngit-http-wire--clock))
      (let* ((head (ngit-http-wire--head conn)) (status (car head)))
        (when (>= status 200) (throw 'ngit-http-wire-early-response head))
        (when (or (= status 101) (>= count 16))
          (ngit-http-wire--fail "unsupported informational response"))
        (setq count (1+ count))))))

(defun ngit-http-wire--expect (conn)
  (let ((deadline (min ngit-http-wire--deadline (+ (ngit-http-wire--clock) 1000)))
        (count 0) response done)
    (while (and (not done) (ngit-http-wire--readable conn deadline))
      (let* ((head (ngit-http-wire--head conn)) (status (car head)))
        (cond ((= status 100) (setq done t))
              ((>= status 200) (setq response head done t))
              ((or (= status 101) (>= count 16))
               (ngit-http-wire--fail "unsupported informational response"))
              (t (setq count (1+ count))))))
    response))

(defun ngit-http-wire--request-head (parts method headers payload proxy auth)
  (let* ((absolute (and proxy (equal (nth 3 parts) "http")))
         (target (if absolute (car parts) (nth 5 parts)))
         (expect (and (nth 2 payload) "100-continue"))
         (seen-expect nil) lines)
    (unless (and (member method '("GET" "POST"))
                 (not (string-match-p "[\0-\x20\x7f]" target))
                 (not (nth 2 parts)))
      (ngit-http-wire--fail "invalid request target"))
    (when auth (ngit-http-wire--field (concat "Proxy-Authorization: " auth)))
    (dolist (line headers)
      (let ((field (ngit-http-wire--field line)))
        (cond
         ((member (car field) '("host" "content-length" "transfer-encoding" "connection"
                                "proxy-authorization" "proxy-connection")) nil)
         ((equal (car field) "expect")
          (when seen-expect (ngit-http-wire--fail "duplicate Expect header"))
          (setq seen-expect t expect (cdr field)))
         (t (push line lines)))))
    (let ((head (concat method " " target " HTTP/1.1\r\nHost: " (nth 4 parts) "\r\n"
                        (when (and absolute auth) (concat "Proxy-Authorization: " auth "\r\n"))
                        (when payload
                          (if (nth 2 payload) "Transfer-Encoding: chunked\r\n"
                            (format "Content-Length: %d\r\n" (nth 1 payload))))
                        (when (and expect (not (string-empty-p expect))) (concat "Expect: " expect "\r\n"))
                        (when lines (concat (mapconcat #'identity (nreverse lines) "\r\n") "\r\n")) "\r\n")))
      (when (> (string-bytes head) 65536) (ngit-http-wire--fail "excessive request headers"))
      (cons head (and payload expect (equal (downcase expect) "100-continue"))))))

(defun ngit-http-wire-request (cache url method headers payload options)
  "Perform one HTTP request and return (STATUS HEADERS BODY-FILE).
CACHE retains a reusable socket.  The caller owns BODY-FILE on success."
  (let* ((parts (ngit-http--url url))
         (proxy-url (plist-get options :proxy))
         (proxy (and proxy-url (ngit-http--url proxy-url)))
         (auth (and proxy (plist-get options :proxy-authorization)))
         (request (ngit-http-wire--request-head parts method headers payload proxy auth))
         (key (list (nth 1 parts) proxy-url options))
         (ngit-http-wire--diagnostic-url (plist-get options :diagnostic-url))
         (scratch (nl-ffi-memory-allocate 64))
         (buffer (nl-ffi-memory-allocate 32768))
         (ngit-http-wire--scratch (ngit-http-wire--address scratch))
         (ngit-http-wire--buffer (ngit-http-wire--address buffer))
         (ngit-http-wire--read-buffer (+ ngit-http-wire--buffer 16384))
         (ngit-http-wire--start (ngit-http-wire--clock))
         (ngit-http-wire--deadline (+ ngit-http-wire--start (* 1000 (or (plist-get options :timeout) 120))))
         (ngit-http-wire--speed-limit (or (plist-get options :low-speed-limit) 0))
         (ngit-http-wire--speed-window (* 1000 (or (plist-get options :low-speed-time) 0)))
         (ngit-http-wire--speed-end nil)
         (ngit-http-wire--speed-bytes 0)
         (conn (aref cache 0)) reused body success)
    (unwind-protect
        (progn
          (when (and proxy (or (not (equal (nth 3 proxy) "http")) (nth 2 proxy)))
            (ngit-http-wire--fail "unsupported proxy URL"))
          (when (and conn (or (not (equal key (ngit-http-wire--conn-key conn)))
                              (if (ngit-http-wire--conn-tls conn)
                                  (/= 0 (ngit-http-wire--poll (ngit-http-wire--conn-fd conn)
                                                               #x2000 (ngit-http-wire--clock)))
                                (ngit-http-wire--readable conn (ngit-http-wire--clock)))))
            (ngit-http-wire-close cache)
            (setq conn nil))
          (setq reused (and conn (equal method "GET") (null payload)))
          (unless conn
            (setq conn (ngit-http-wire--connect key parts proxy options))
            (aset cache 0 conn))
          (when (and (> ngit-http-wire--speed-limit 0) (> ngit-http-wire--speed-window 0))
            (setq ngit-http-wire--speed-end (+ (ngit-http-wire--clock) ngit-http-wire--speed-window)))
          (let (response early)
            (when (let ((ngit-http-wire--retry-stale reused))
                    (catch 'ngit-http-wire-stale
                      (ngit-http-wire--send-text conn (car request))
                      (setq early (and (cdr request) (ngit-http-wire--expect conn)))
                      (when (and payload (not early))
                        (let ((ngit-http-wire--uploading t))
                          (setq early (catch 'ngit-http-wire-early-response
                                        (ngit-http-wire--upload conn payload)
                                        nil))))
                      (setq response (or early (ngit-http-wire--terminal-head conn)))
                      nil))
              (ngit-http-wire-close cache)
              (setq conn (ngit-http-wire--connect key parts proxy options))
              (aset cache 0 conn)
              (ngit-http-wire--send-text conn (car request))
              (setq response (ngit-http-wire--terminal-head conn)))
            (setq body (ngit-http--file))
            (unless (and (ngit-http-wire--read-body conn response body) (not early))
              (ngit-http-wire-close cache))
            (ngit-http--seek body 0)
            (setq success t)
            (list (car response) (nth 2 response) body)))
      (unless success
        (ngit-http-wire-close cache)
        (when body (ngit-http--call "fclose" body)))
      (nl-ffi-memory-release buffer)
      (nl-ffi-memory-release scratch))))

(provide 'ngit-http-wire)
;;; ngit-http-wire.el ends here
