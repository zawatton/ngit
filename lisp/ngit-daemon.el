;;; ngit-daemon.el --- Git daemon inetd service -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport)

(defconst ngit-daemon--usage
  (concat "usage: git daemon [--verbose] [--syslog] [--export-all]\n"
          "           [--timeout=<n>] [--init-timeout=<n>] [--max-connections=<n>]\n"
          "           [--strict-paths] [--base-path=<path>] [--base-path-relaxed]\n"
          "           [--user-path | --user-path=<path>]\n"
          "           [--interpolated-path=<path>]\n"
          "           [--reuseaddr] [--pid-file=<file>]\n"
          "           [--(enable|disable|allow-override|forbid-override)=<service>]\n"
          "           [--access-hook=<path>]\n"
          "           [--inetd | [--listen=<host_or_ipaddr>] [--port=<n>]\n"
          "                      [--detach] [--user=<user> [--group=<group>]]\n"
          "           [--log-destination=(stderr|syslog|none)]\n"
          "           [<directory>...]\n"))

(declare-function ngit-git--address "ngit-transport-git" (host port &optional family))
(declare-function ngit-git--socket-address "ngit-transport-git" (address port))
(declare-function ngit-git--ipv6-text "ngit-transport-git" (address))

(defvar ngit-daemon--inetd nil)
(defvar ngit-daemon--overrides nil)
(defvar ngit-daemon--interpolated-path nil)
(defvar ngit-daemon--user-path nil)
(defvar ngit-daemon--base-path nil)
(define-error 'ngit-daemon-packet-error "Invalid daemon packet")
(define-error 'ngit-daemon-unreachable-path "Daemon path is unreachable")
(defvar ngit-daemon--verbose nil)
(defvar ngit-daemon--log-destination "stderr")

(defun ngit-daemon--reset-connection (fd)
  "Reset the socket FD when it is closed."
  (let ((owner (nl-ffi-memory-allocate 8)))
    (unwind-protect
        (let ((address (nl-ffi-memory-address owner)))
          (ptr-write-u32 address 0 1)
          (ptr-write-u32 address 4 0)
          (syscall-direct 54 fd 1 13 address 8 0))
      (nl-ffi-memory-release owner))))

(defun ngit-daemon--read-request (conn)
  "Read one bounded Git daemon request from CONN."
  (let ((header (ngit-transport-read conn 4 t)))
    (unless header
      (signal 'ngit-daemon-packet-error '("the remote end hung up unexpectedly")))
    (unless (ngit-hex-p header 4)
      (signal 'ngit-daemon-packet-error
              (list (format "protocol error: bad line length character: %s" header))))
    (let* ((length (string-to-number header 16))
           (body-size (- length 4)))
      (cond
       ((memq length '(0 1 2 4)) "")
       ((or (< body-size 0) (>= body-size 65520))
        (signal 'ngit-daemon-packet-error
                (list (format "protocol error: bad line length %d"
                              (if (< body-size 0) length body-size)))))
       (t
        (let ((body (ngit-transport-read conn body-size t)))
          (unless body
            (signal 'ngit-daemon-packet-error '("the remote end hung up unexpectedly")))
          (string-remove-suffix "\n" body)))))))

(defun ngit-daemon--reply-error (conn message)
  (ngit-transport-write conn (ngit-tr--pkt (concat "ERR " message))))

(defun ngit-daemon--set-timeout (fd seconds)
  "Set socket read and write timeout SECONDS on FD when it is a socket."
  (when (>= fd 0)
    (let ((owner (nl-ffi-memory-allocate 16)))
      (unwind-protect
          (let ((address (nl-ffi-memory-address owner)))
            (ptr-write-u64 address 0 seconds)
            (ptr-write-u64 address 8 0)
            (syscall-direct 54 fd 1 20 address 16 0)
            (syscall-direct 54 fd 1 21 address 16 0))
        (nl-ffi-memory-release owner)))))

(defun ngit-daemon--inside-p (base path)
  (or (equal base path)
      (string-prefix-p (file-name-as-directory base) (file-name-as-directory path))))

(defun ngit-daemon--lookup (database value)
  "Read one local system directory entry for VALUE."
  (let ((program (executable-find "getent")))
    (when program
      (let ((conn (ngit-transport--spawn (list program "--" database value) process-environment))
            bytes byte)
        (unwind-protect
            (while (and (setq byte (ngit-transport-read conn 1)) (not (equal byte "\n")))
              (push byte bytes))
          (ngit-transport-close conn))
        (and bytes (apply #'concat (nreverse bytes)))))))

(defun ngit-daemon--sanitize-host-field (value)
  "Remove directory separators and normalize the dots in VALUE."
  (string-trim (replace-regexp-in-string "\\.+" "." (string-replace "/" "" value))
               "\\." "\\."))

(defun ngit-daemon--interpolate (format path metadata)
  "Expand the daemon path FORMAT for PATH and the request's METADATA."
  (let* ((end (string-search "\0" metadata))
         (hostfield (substring metadata 5 end))
         (colon (cl-position ?: hostfield :from-end t))
         (close (and (string-prefix-p "[" hostfield) (string-search "]" hostfield)))
         (host (cond (close (substring hostfield 1 close))
                     (colon (substring hostfield 0 colon))
                     (t hostfield)))
         (port (if (and colon (or (null close) (> colon close)))
                   (substring hostfield (1+ colon))
                 ""))
         (host (downcase (ngit-daemon--sanitize-host-field host)))
         (port (ngit-daemon--sanitize-host-field port))
         address canonical)
    (when (string-match-p "%\\(?:IP\\|CH\\)" format)
      (cond
       ((string-match-p "^[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+$" host)
        (setq address host canonical host))
       ((string-search ":" host) (setq address "0.0.0.0" canonical host))
       ((not (string-empty-p host))
        (let ((entry (split-string (or (ngit-daemon--lookup "hosts" host) "") nil t)))
          (when entry
            (setq address (if (string-search ":" (car entry)) "0.0.0.0" (car entry))
                  canonical (cadr entry)))))))
    (replace-regexp-in-string
     "%\\(?:CH\\|IP\\|[HPD%]\\)"
     (lambda (code)
       (pcase code
         ("%H" host)
         ("%CH" (or canonical host))
         ("%IP" (or address ""))
         ("%P" port)
         ("%D" path)
         (_ "%")))
     format t t)))

(defun ngit-daemon--user-directory (request)
  "Return the expanded and displayed paths for a tilde REQUEST."
  (let* ((slash (string-search "/" request))
         (account (substring request 0 slash))
         (suffix (if slash (substring request slash) ""))
         (name (substring account 1))
         (user-area (if (string-empty-p ngit-daemon--user-path)
                        "" (concat "/" ngit-daemon--user-path)))
         (fields (and (not (string-empty-p name))
                      (split-string (or (ngit-daemon--lookup "passwd" name) "") ":")))
         (home (nth 5 fields)))
    (cons (and home (file-name-absolute-p home) (concat home user-area suffix))
          (concat account user-area suffix))))

(defun ngit-daemon--open-path (candidate request base strict folders)
  "Open CANDIDATE within BASE and enforce the lexical directory list FOLDERS."
  (require 'ngit-pack-server)
  (let* (entered
         (repository
          (condition-case nil
              (ngit-pack-server-repo candidate base strict
                                    (when folders (lambda (path) (setq entered path))))
            (error nil))))
    (when (and repository folders
               (not (seq-some (lambda (folder)
                                (if strict
                                    (equal (directory-file-name folder) entered)
                                  (or (equal folder entered)
                                      (string-prefix-p (concat folder "/") entered))))
                              folders)))
      (ngit-daemon--log (format "'%s': not in directory list" entered))
      (error "access denied or repository not exported: %s" request))
    repository))

(defun ngit-daemon--resolve-path (base request strict folders relaxed metadata)
  "Open REQUEST using the daemon's base, interpolation and whitelist rules."
  (let* ((raw (decode-coding-string request 'utf-8))
         (user-path (string-prefix-p "~" raw)))
    (when (or (not (or (string-prefix-p "/" raw) user-path))
              (string-prefix-p "~/" raw) (string-search "//" raw)
              (seq-some (lambda (part) (member part '("." ".."))) (split-string raw "/")))
      (ngit-daemon--log (format "'%s': aliased" raw))
      (error "access denied or repository not exported: %s" raw))
    (when (and user-path (null ngit-daemon--user-path))
      (ngit-daemon--log (format "'%s': User-path not allowed" raw))
      (error "access denied or repository not exported: %s" raw))
    (let* ((user-directory (and user-path (ngit-daemon--user-directory raw)))
           (candidate
            (cond (user-path (car user-directory))
                  ((and ngit-daemon--interpolated-path (string-prefix-p "host=" metadata t))
                   (ngit-daemon--interpolate ngit-daemon--interpolated-path raw metadata))
                  (base (concat ngit-daemon--base-path raw))
                  (t raw)))
           (display (if user-directory (cdr user-directory) candidate)))
      (when (and strict (not relaxed) candidate (not (file-exists-p candidate)))
        (signal 'ngit-daemon-unreachable-path nil))
      (or (and candidate (ngit-daemon--open-path candidate raw base strict folders))
          (and relaxed base (not user-path)
               (ngit-daemon--open-path raw raw base strict folders))
          (if (and base (not user-path) (file-exists-p raw)
                   (not (ngit-daemon--inside-p base (file-truename raw))))
              (signal 'ngit-daemon-unreachable-path nil)
            (when display
              (ngit-daemon--log (format "'%s' does not appear to be a git repository" display)))
            (error "access denied or repository not exported: %s" raw))))))

(defun ngit-daemon--log (message)
  "Log MESSAGE to the daemon's configured destination."
  (pcase ngit-daemon--log-destination
    ("stderr" (ngit-native-write-stderr (format "[%d] %s\n" (emacs-pid) message)))
    ("syslog"
     (let ((logger (executable-find "logger")))
       (when logger
         (ngit-transport-run-command (list logger "-t" "git-daemon" "--" message)
                                     process-environment nil nil))))))

(defun ngit-daemon--packet-failure (message)
  "Report a fatal request failure and return the daemon exit status."
  (pcase ngit-daemon--log-destination
    ("stderr" (ngit-native-write-stderr (concat "fatal: " message "\n")) 128)
    ("syslog" (ngit-daemon--log (concat "fatal: " message)) 1)
    (_ 128)))

(defun ngit-daemon--request-protocol (metadata)
  "Validate the host field in METADATA and return its optional Git protocol."
  (unless (string-empty-p metadata)
    (let* ((end (string-search "\0" metadata))
           (host (if end (substring metadata 0 end) metadata))
           (extra (if end (substring metadata (1+ end)) "")))
      (unless (string-prefix-p "host=" host t)
        (signal 'ngit-daemon-packet-error '("Invalid request")))
      (when ngit-daemon--verbose
        (ngit-daemon--log (format "Extended attribute \"host\": %s" (substring host 5))))
      (unless (string-empty-p extra)
        (unless (string-prefix-p "\0" extra)
          (signal 'ngit-daemon-packet-error '("Invalid request")))
        (let ((entries (split-string (substring extra 1) "\0" t)))
          (when ngit-daemon--verbose
            (dolist (entry entries)
              (ngit-daemon--log (format "Extended attribute \"protocol\": %s" entry))))
          (string-join entries ":"))))))

(defun ngit-daemon--peer-name (fd)
  "Return the numeric address and port of the peer connected to FD."
  (ngit-native--with-memory (peer 32)
    (let ((address (nl-ffi-memory-address peer)))
      (ptr-write-u32 address 28 28)
      (when (= 0 (syscall-direct 52 fd address (+ address 28) 0 0 0))
        (let ((port (+ (ash (ptr-read-u8 address 2) 8) (ptr-read-u8 address 3))))
          (pcase (ptr-read-u8 address 0)
            (2
             (let (octets)
               (dotimes (i 4) (push (ptr-read-u8 address (+ 4 i)) octets))
               (format "%s:%d" (mapconcat #'number-to-string (nreverse octets) ".") port)))
            (10
             (require 'ngit-transport-git)
             (let ((host (ngit-git--ipv6-text (+ address 8))))
               (when host (format "[%s]:%d" host port))))))))))

(defun ngit-daemon--serve (service repo conn enabled export-all request-path)
  (unless (and (member service '("git-upload-pack" "git-receive-pack" "git-upload-archive"))
               (or export-all
                   (file-exists-p
                    (expand-file-name "git-daemon-export-ok" (ngit-repo-gitdir repo)))))
    (error "access denied or repository not exported: %s" request-path))
  (let* ((setting (replace-regexp-in-string "-" "" (substring service 4)))
         (default (and (member service enabled) t)))
    (unless (if (member service ngit-daemon--overrides)
                (ngit-config-bool repo (concat "daemon." setting) default)
              default)
      (error "access denied or repository not exported: %s" request-path))
    (pcase service
      ("git-upload-pack"
       (require 'ngit-upload-pack)
       (ngit-upload-pack--serve repo t))
      ("git-upload-archive"
       (require 'ngit-upload-archive)
       (ngit-upload-archive-serve conn (lambda () repo)))
      (_
       (require 'ngit-receive-pack)
       (ngit-receive-pack--serve repo)))))

(defun ngit-daemon--service-name (name)
  "Return the protocol name of the service NAME, or nil."
  (when (member name '("upload-pack" "upload-archive" "receive-pack"))
    (concat "git-" name)))

(defun ngit-daemon--stdio (conn function)
  "Run FUNCTION with CONN connected to the service's standard descriptors."
  (unless ngit-daemon--inetd
    (when (or (< (syscall-direct 33 (aref conn 3) 0 0 0 0 0) 0)
              (< (syscall-direct 33 (aref conn 2) 1 0 0 0 0) 0))
      (error "cannot connect daemon service descriptors")))
  (funcall function))

(defun ngit-daemon--handle (conn base strict folders enabled export-all relaxed
                                &optional init-timeout timeout)
  "Handle one request on CONN with the configured export policy."
  (let ((ngit-transport-read-timeout (> init-timeout 0)) request-parsed)
    (when ngit-daemon--verbose
      (let ((peer (ngit-daemon--peer-name (aref conn 3))))
        (when peer (ngit-daemon--log (concat "Connection from " peer)))))
    (condition-case err
        (progn
          (ngit-daemon--set-timeout (aref conn 3) init-timeout)
          (let* ((request (ngit-daemon--read-request conn))
                 (nul (string-search "\0" request))
                 (command (if nul (substring request 0 nul) request))
                 (space (string-search " " command))
                 (service (and space (substring command 0 space)))
                 (metadata (if nul (substring request (1+ nul)) ""))
                 (protocol (ngit-daemon--request-protocol metadata))
                 (version (and protocol (string-match "\\(?:\\`\\|:\\)version=\\([0-9]+\\)" protocol)
                               (match-string 1 protocol))))
            (if (not (member service '("git-upload-pack" "git-receive-pack" "git-upload-archive")))
                (progn (ngit-daemon--log (format "Protocol error: '%s'" command)) 255)
              (setq request-parsed t)
              (let* ((requested (substring command (1+ space)))
                     (repository
                      (progn
                        (when ngit-daemon--verbose
                          (ngit-daemon--log
                           (format "Request %s for '%s'" (substring service 4)
                                   (replace-regexp-in-string "[\r\n]" "?" requested))))
                        (ngit-daemon--resolve-path base requested strict folders relaxed metadata)))
                     (old-protocol (getenv "GIT_PROTOCOL"))
                     (service-timeout (if (and (equal service "git-upload-pack")
                                               (not (equal version "2")))
                                          timeout 0)))
                (ngit-daemon--set-timeout (aref conn 3) service-timeout)
                (let ((ngit-transport-read-timeout (> service-timeout 0)))
                  (unwind-protect
                      (progn
                        (setenv "GIT_PROTOCOL" (and version (concat "version=" version)))
                        (ngit-daemon--stdio
                         conn (lambda ()
                                (ngit-daemon--serve
                                 service repository conn enabled export-all requested))))
                    (setenv "GIT_PROTOCOL" old-protocol)))
                0))))
      (ngit-daemon-packet-error (ngit-daemon--packet-failure (cadr err)))
      ((ngit-daemon-unreachable-path ngit-transport-read-timed-out) 1)
      (ngit-upload-shallow-invalid-exclusion
       (ngit-daemon--reset-connection (aref conn 3))
       1)
      (error
       (when request-parsed
         (condition-case nil
             (ngit-daemon--reply-error conn (error-message-string err))
           (error nil)))
       (if request-parsed 255 1)))))


(defun ngit-daemon--sockaddr (host port)
  "Return allocated socket address storage for HOST and PORT."
  (require 'ngit-transport-git)
  (ngit-git--socket-address (ngit-git--address host port) port))

(defun ngit-daemon--accept-loop (listeners max-connections serve)
  "Accept connections from LISTENERS, running SERVE once per child."
  (let ((count (length listeners)))
    (ngit-native--with-memory (poll (+ (* count 8) 4))
      (let* ((address (nl-ffi-memory-address poll))
             (status (+ address (* count 8)))
             children (offset 0))
        (dolist (listener listeners)
          (ptr-write-u32 address offset listener)
          (ptr-write-u32 address (+ offset 4) 1)
          (setq offset (+ offset 8)))
        (while t
          (let ((ready (syscall-direct 7 address count (if children 1000 -1) 0 0 0))
                pid)
            (while (> (setq pid (syscall-direct 61 -1 status 1 0 0 0)) 0)
              (setq children (delq pid children))
              (when ngit-daemon--verbose
                (ngit-daemon--log
                 (format "[%d] Disconnected%s" pid
                         (if (zerop (ptr-read-u32 status 0)) "" " (with error)")))))
            (unless (memq ready '(0 -4))
              (when (< ready 0)
                (ngit--die "fatal: daemon poll failed (errno %d)" (- ready)))
              (setq offset 0)
              (dolist (listener listeners)
                (when (not (zerop (logand (ptr-read-u8 address (+ offset 6)) 1)))
                  (let ((client (syscall-direct 288 listener 0 0 524288 0 0)))
                    (unless (= client -4)
                      (when (< client 0)
                        (ngit--die "fatal: daemon accept failed (errno %d)" (- client)))
                      (unwind-protect
                          (if (and (> max-connections 0) (>= (length children) max-connections))
                              (ngit-daemon--reset-connection client)
                            (let ((pid (syscall-direct 57 0 0 0 0 0 0)))
                              (cond ((= pid 0)
                                     (dolist (fd listeners) (ngit-native-fd-close fd))
                                     (kill-emacs (funcall serve client)))
                                    ((> pid 0) (push pid children)))))
                        (ngit-native-fd-close client)))))
                (setq offset (+ offset 8))))))))))


(defun ngit-daemon--write-pid-file (path)
  "Write the daemon process ID to PATH."
  (let ((fd (ngit-native-fd-open (if (string-empty-p path) path (expand-file-name path))
                                 #o1101 #o666))
        (bytes (format "%d\n" (emacs-pid))))
    (when (< fd 0)
      (ngit--die "fatal: could not open '%s' for writing: %s"
                 path (ngit-transport--errno-string (- fd))))
    (unwind-protect
        (ngit-native--with-memory (buffer (length bytes))
          (let ((address (nl-ffi-memory-address buffer)))
            (ngit-native--write-bytes address bytes)
            (let ((written (ngit-native-fd-write fd address (length bytes))))
              (when (/= written (length bytes))
                (ngit--die "fatal: could not write to '%s': %s"
                           path (ngit-transport--errno-string (if (< written 0) (- written) 5)))))))
      (ngit-native-fd-close fd))))

(cl-defun ngit-daemon--open-listener (host port reuse)
  "Return a listening socket, or nil when HOST could not be bound."
  (let* ((address (ngit-daemon--sockaddr host port))
         (pointer (nl-ffi-memory-address address))
         (family (ptr-read-u8 pointer 0))
         (ipv6 (= family 10))
         (fd (syscall-direct 41 family 524289 0 0 0 0))
         ready)
    (unwind-protect
        (progn
          (when (and ipv6 (= fd -97))
            (cl-return-from ngit-daemon--open-listener nil))
          (when (< fd 0) (ngit--die "fatal: daemon socket failed (errno %d)" (- fd)))
          (when reuse
            (ngit-native--with-memory (option 4)
              (let ((pointer (nl-ffi-memory-address option)))
                (ptr-write-u32 pointer 0 1)
                (let ((rc (syscall-direct 54 fd 1 2 pointer 4 0)))
                  (when (< rc 0) (ngit--die "fatal: daemon reuseaddr failed (errno %d)" (- rc)))))))
          (when ipv6
            (ngit-native--with-memory (option 4)
              (let ((value (nl-ffi-memory-address option)))
                (ptr-write-u32 value 0 1)
                (syscall-direct 54 fd 41 26 value 4 0))))
          (let ((rc (syscall-direct 49 fd pointer (if ipv6 28 16) 0 0 0)))
            (if (< rc 0)
                (progn
                  (ngit-daemon--log
                   (format "Could not bind to %s: %s" host (ngit-transport--errno-string (- rc))))
                  (ngit-daemon--log
                   (format "unable to allocate any listen sockets for host %s on port %d" host port))
                  nil)
              (let ((rc (syscall-direct 50 fd 16 0 0 0 0)))
                (when (< rc 0) (ngit--die "fatal: daemon listen failed (errno %d)" (- rc))))
              (setq ready t)
              fd)))
      (nl-ffi-memory-release address)
      (when (and (>= fd 0) (not ready)) (ngit-native-fd-close fd)))))

(defun ngit-daemon--listen (hosts port reuse pid-file base strict folders enabled export-all relaxed
                                 init-timeout timeout max-connections)
  "Listen on HOSTS at PORT and isolate each request in a child."
  (let (listeners)
    (unwind-protect
        (progn
          (dolist (host hosts)
            (let ((fd (ngit-daemon--open-listener host port reuse)))
              (when fd (push fd listeners))))
          (if listeners
              (progn
                (when pid-file (ngit-daemon--write-pid-file pid-file))
                (when ngit-daemon--verbose (ngit-daemon--log "Ready to rumble"))
                (ngit-daemon--accept-loop
                 (setq listeners (nreverse listeners)) max-connections
                 (lambda (client)
                   (ngit-daemon--handle (vector 'ngit-transport 0 client client nil nil nil nil nil)
                                        base strict folders enabled export-all relaxed init-timeout timeout))))
            (pcase ngit-daemon--log-destination
              ("none" 128)
              ("syslog"
               (ngit-daemon--log (format "fatal: unable to allocate any listen sockets on port %d" port))
               1)
              (_ (ngit--die "fatal: unable to allocate any listen sockets on port %d" port)))))
      (dolist (fd listeners) (ngit-native-fd-close fd)))))


(defun ngit-cmd-daemon (_repo args)
  "Serve Git daemon requests in inetd or loopback listener mode."
  (let (base (inetd nil) (strict nil) (export-all nil)
        (ngit-daemon--interpolated-path nil) (ngit-daemon--user-path nil)
        (ngit-daemon--base-path nil)
        (ngit-daemon--verbose nil) (ngit-daemon--log-destination nil)
        (enabled '("git-upload-pack"))
        (ngit-daemon--overrides (list "git-upload-pack" "git-receive-pack" "git-upload-archive"))
        (folders nil) listen (port 9418) reuse pid-file relaxed
        (init-timeout 0) (timeout 0) (max-connections 32))
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help"))
          (require 'ngit-cli-usage)
          (ngit-cli-usage--exit "daemon"))
         ((equal arg "--inetd") (setq inetd t))
         ((equal arg "--export-all") (setq export-all t))
         ((equal arg "--strict-paths") (setq strict t))
         ((equal arg "--reuseaddr") (setq reuse t))
         ((string-prefix-p "--pid-file=" arg)
          (setq pid-file (substring arg (length "--pid-file="))))
         ((equal arg "--base-path-relaxed") (setq relaxed t))
         ((equal arg "--user-path") (setq ngit-daemon--user-path ""))
         ((string-prefix-p "--user-path=" arg)
          (setq ngit-daemon--user-path (substring arg (length "--user-path="))))
         ((string-prefix-p "--interpolated-path=" arg)
          (setq ngit-daemon--interpolated-path (substring arg (length "--interpolated-path="))))
         ((string-prefix-p "--base-path=" arg)
          (setq base (substring arg (length "--base-path="))))
         ((string-prefix-p "--listen=" arg)
          (push (substring arg (length "--listen=")) listen))
         ((string-prefix-p "--port=" arg)
          (let ((value (substring arg (length "--port="))))
            (unless (string-match-p "\\`[[:space:]]*[+-]?[0-9]+\\'" value)
              (require 'ngit-cli-usage)
              (ngit-cli-usage--exit "daemon"))
            (setq port (logand (string-to-number value) 65535))
            (when (= port 0) (setq port 9418))))
         ((string-prefix-p "--timeout=" arg)
          (setq timeout (logand (truncate (string-to-number (substring arg 10))) #xffffffff)))
         ((string-prefix-p "--init-timeout=" arg)
          (setq init-timeout (logand (truncate (string-to-number (substring arg 15))) #xffffffff)))
         ((string-prefix-p "--max-connections=" arg)
          (setq max-connections (truncate (string-to-number (substring arg 18)))))
         ((string-match "\\`--\\(enable\\|disable\\|allow-override\\|forbid-override\\)=\\(.*\\)\\'" arg)
          (let* ((option (match-string 1 arg))
                 (value (match-string 2 arg))
                 (service (ngit-daemon--service-name value)))
            (unless service (ngit--die "fatal: No such service %s" value))
            (pcase option
              ("enable" (cl-pushnew service enabled :test #'equal))
              ("disable" (setq enabled (delete service enabled)))
              ("allow-override" (cl-pushnew service ngit-daemon--overrides :test #'equal))
              ("forbid-override"
               (setq ngit-daemon--overrides (delete service ngit-daemon--overrides))))))
         ((string-prefix-p "--log-destination=" arg)
          (let ((destination (substring arg (length "--log-destination="))))
            (unless (member destination '("stderr" "syslog" "none"))
              (ngit--die "fatal: unknown log destination '%s'" destination))
            (setq ngit-daemon--log-destination destination)))
         ((equal arg "--verbose") (setq ngit-daemon--verbose t))
         ((equal arg "--syslog") (setq ngit-daemon--log-destination "syslog"))
         ((equal arg "--")
          (setq folders (nconc (nreverse args) folders) args nil))
         ((string-prefix-p "-" arg)
          (require 'ngit-cli-usage)
          (ngit-cli-usage--exit "daemon"))
         (t (push arg folders)))))
    (unless ngit-daemon--log-destination
      (setq ngit-daemon--log-destination (if inetd "syslog" "stderr")))
    (when (= init-timeout 0)
      (setq init-timeout timeout))
    (let ((problem
           (cond ((and strict (null folders))
                  "option --strict-paths requires '<directory>' arguments")
                 ((and base (or (string-empty-p base) (not (file-directory-p base))))
                  (format "base-path '%s' does not exist or is not a directory" base)))))
      (if problem
          (pcase ngit-daemon--log-destination
            ("syslog" (ngit-daemon--log (concat "fatal: " problem)) 1)
            (_ (ngit--die "fatal: %s" problem)))
        (when base
          (setq ngit-daemon--base-path base
                base (file-name-as-directory (file-truename base))))
        (if inetd
            (let ((ngit-daemon--inetd t)
                  (conn (vector 'ngit-transport 0 1 0 nil nil nil nil nil)))
              (ngit-daemon--handle conn base strict folders enabled export-all
                                   relaxed init-timeout timeout))
          (ngit-daemon--listen (or (nreverse listen) '("0.0.0.0" "::"))
                               port reuse pid-file base strict folders enabled export-all
                               relaxed init-timeout timeout max-connections))))))

(provide 'ngit-daemon)
;;; ngit-daemon.el ends here
