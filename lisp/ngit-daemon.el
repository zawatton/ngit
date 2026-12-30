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

(defvar ngit-daemon--inetd nil)
(defvar ngit-daemon--overrides nil)

(defun ngit-daemon--reset-connection (conn)
  "Reset the socket in CONN when it is closed."
  (let ((owner (nl-ffi-memory-allocate 8)))
    (unwind-protect
        (let ((address (nl-ffi-memory-address owner)))
          (ptr-write-u32 address 0 1)
          (ptr-write-u32 address 4 0)
          (syscall-direct 54 (aref conn 3) 1 13 address 8 0))
      (nl-ffi-memory-release owner))))

(defun ngit-daemon--read-request (conn)
  "Read one bounded Git daemon request from CONN."
  (let ((header (ngit-transport-read conn 4)))
    (unless (and header (ngit-hex-p header 4))
      (error "fatal: invalid daemon request"))
    (let ((length (string-to-number header 16)))
      (unless (and (>= length 4) (<= length 65520))
        (error "fatal: invalid daemon request length"))
      (or (ngit-transport-read conn (- length 4))
          (error "fatal: truncated daemon request")))))

(defun ngit-daemon--reply-error (conn message)
  (ngit-transport-write conn (ngit-tr--pkt (concat "ERR " message))))

(defun ngit-daemon--set-timeout (fd seconds)
  "Set socket read and write timeout SECONDS on FD when it is a socket."
  (when (and (> seconds 0) (>= fd 0))
    (let ((owner (nl-ffi-memory-allocate 16)))
      (unwind-protect
          (let ((address (nl-ffi-memory-address owner)))
            (ptr-write-u64 address 0 seconds)
            (ptr-write-u64 address 8 0)
            (syscall-direct 54 fd 1 20 address 16 0)
            (syscall-direct 54 fd 1 21 address 16 0))
        (nl-ffi-memory-release owner)))))

(defun ngit-daemon--seconds (value option)
  "Parse VALUE as the nonnegative number of seconds for OPTION."
  (unless (and (stringp value) (string-match-p "\\`[0-9]+\\'" value))
    (ngit--die-with 129 "fatal: invalid %s value '%s'" option (or value "")))
  (string-to-number value))

(defun ngit-daemon--inside-p (base path)
  (or (equal base path)
      (string-prefix-p (file-name-as-directory base) (file-name-as-directory path))))

(defun ngit-daemon--resolve-path (base request strict folders relaxed)
  "Resolve REQUEST under BASE and enforce STRICT and FOLDERS."
  (let* ((raw (decode-coding-string request 'utf-8))
         (_absolute (when (and (string-prefix-p "/" raw) (file-exists-p raw)
                       (not (ngit-daemon--inside-p base (file-truename raw))))
              (error "absolute path denied")))
         (_bad (when (or (string-empty-p raw) (string-prefix-p "//" raw)
                         (not (string-prefix-p "/" raw))
                      (member ".." (split-string raw "/")))
              (error "access denied or repository not exported: %s" raw)))
         (relative (if (string-prefix-p "/" raw) (substring raw 1) raw))
         (candidate (expand-file-name relative base))
         (resolved (condition-case nil (file-truename candidate)
                     (file-error (error "access denied or repository not exported: %s" raw))))
         (allowed (or (null folders)
                      (seq-some (lambda (folder)
                                  (let ((root (directory-file-name
                                               (file-truename (expand-file-name folder base)))))
                                    (if strict (equal root (directory-file-name resolved))
                                      (ngit-daemon--inside-p root resolved))))
                                folders))))
    (unless (and (ngit-daemon--inside-p base resolved)
                 (file-directory-p resolved)
                 allowed)
      (error "access denied or repository not exported: %s" raw))
    resolved))

(defun ngit-daemon--exported-p (path export-all)
  (or export-all
      (file-exists-p (expand-file-name "git-daemon-export-ok" path))
      (file-exists-p (expand-file-name ".git/git-daemon-export-ok" path))))

(defun ngit-daemon--serve (service path conn enabled export-all request-path)
  (unless (member service '("git-upload-pack" "git-receive-pack" "git-upload-archive"))
    (error "access denied or repository not exported: %s" request-path))
  (unless (ngit-daemon--exported-p path export-all)
    (error "access denied or repository not exported: %s" request-path))
  (require 'ngit-pack-server)
  (let* ((repo (ngit-pack-server-repo path))
         (setting (replace-regexp-in-string "-" "" (substring service 4)))
         (default (and (member service enabled) t)))
    (unless (if (member service ngit-daemon--overrides)
                (ngit-config-bool repo (concat "daemon." setting) default)
              default)
      (error "access denied or repository not exported: %s" request-path)))
  (cond
   ((equal service "git-upload-pack")
    (require 'ngit-upload-pack)
    (ngit-upload-pack (list path)))
   ((equal service "git-upload-archive")
    (require 'ngit-archive-remote)
    (ngit-upload-archive path conn))
   (t
    (require 'ngit-receive-pack)
    (ngit-receive-pack (list path)))) )

(defun ngit-daemon--service-name (name)
  "Return the daemon service symbol for NAME, or nil."
  (pcase name
    ((or "upload-pack" "uploadpack" "git-upload-pack") "git-upload-pack")
    ((or "upload-archive" "uploadarchive" "git-upload-archive") "git-upload-archive")
    ((or "receive-pack" "receivepack" "git-receive-pack") "git-receive-pack")
    (_ nil)))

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
  (let (request-parsed)
    (condition-case err
        (progn
          (ngit-daemon--set-timeout (aref conn 3) init-timeout)
          (let* ((request (ngit-daemon--read-request conn))
               (space (and request (string-search " " request)))
               (nul (and request (string-search "\0" request)))
               (version (and nul (string-match "version=\\([0-9]+\\)" request)
                             (match-string 1 request))))
          (unless (and space nul (> nul space)) (error "invalid daemon request"))
          (setq request-parsed t)
          (ngit-daemon--set-timeout (aref conn 3) timeout)
          (ngit-daemon--set-timeout (aref conn 2) timeout)
          (let ((service (substring request 0 space))
                (path (ngit-daemon--resolve-path base (substring request (1+ space) nul)
                                                 strict folders relaxed))
                (old-protocol (getenv "GIT_PROTOCOL")))
            (unwind-protect
                (progn
                  (setenv "GIT_PROTOCOL" (and version (concat "version=" version)))
                  (ngit-daemon--stdio
                   conn (lambda ()
                          (ngit-daemon--serve
                           service path conn enabled export-all
                           (substring request (1+ space) nul)))))
              (setenv "GIT_PROTOCOL" old-protocol)))
          0))
      (error
       (when (string-match-p "ambiguous deepen-not" (error-message-string err))
         (when ngit-daemon--inetd (ngit-daemon--reset-connection conn)))
       (when (and request-parsed
                  (not (equal (error-message-string err) "absolute path denied"))
                  (not (string-match-p "ambiguous deepen-not" (error-message-string err))))
         (condition-case nil
             (ngit-daemon--reply-error conn (error-message-string err))
           (error nil)))
       (if (and request-parsed
                (not (equal (error-message-string err) "absolute path denied"))
                (not (string-match-p "ambiguous deepen-not" (error-message-string err))))
           255
         1)))))

(defun ngit-daemon--sockaddr (host port)
  "Return allocated sockaddr storage for IPv4 HOST and PORT."
  (require 'ngit-transport-git)
  (let* ((address (ngit-git--ipv4 host))
         (parts (mapcar #'string-to-number (split-string address "\\.")))
         (owner (nl-ffi-memory-allocate 16))
         (addr (nl-ffi-memory-address owner)))
    (unless (and (= (length parts) 4)
                 (seq-every-p (lambda (n) (and (>= n 0) (<= n 255))) parts)
                 (<= 1 port 65535))
      (nl-ffi-memory-release owner)
      (ngit--die "fatal: invalid daemon listen address"))
    (ptr-write-u8 addr 0 2)
    (ptr-write-u8 addr 1 0)
    (ptr-write-u8 addr 2 (logand (ash port -8) 255))
    (ptr-write-u8 addr 3 (logand port 255))
    (dotimes (i 4) (ptr-write-u8 addr (+ 4 i) (nth i parts)))
    owner))

(defun ngit-daemon--accept-loop (listener max-connections serve)
  "Accept connections on LISTENER, running SERVE in a child for each one."
  (ngit-native--with-memory (poll 8)
    (let ((address (nl-ffi-memory-address poll))
          children)
      (ptr-write-u32 address 0 listener)
      (ptr-write-u32 address 4 1)
      (while t
        (let (pid)
          (while (> (setq pid (syscall-direct 61 -1 0 1 0 0 0)) 0)
            (setq children (delq pid children))))
        (let ((ready (syscall-direct 7 address 1 (if children 1000 -1) 0 0 0)))
          (unless (memq ready '(0 -4))
            (when (< ready 0)
              (ngit--die "fatal: daemon poll failed (errno %d)" (- ready)))
            (let ((client (syscall-direct 43 listener 0 0 0 0 0)))
              (unless (= client -4)
                (when (< client 0)
                  (ngit--die "fatal: daemon accept failed (errno %d)" (- client)))
                (unwind-protect
                    (unless (and (> max-connections 0) (>= (length children) max-connections))
                      (let ((pid (syscall-direct 57 0 0 0 0 0 0)))
                        (cond ((= pid 0)
                               (ngit-native-fd-close listener)
                               (kill-emacs (funcall serve client)))
                              ((> pid 0) (push pid children)))))
                  (ngit-native-fd-close client))))))))))

(defun ngit-daemon--listen (host port reuse pid-file base strict folders enabled export-all relaxed
                                 init-timeout timeout max-connections)
  "Listen on HOST and PORT and isolate each request in a child."
  (let* ((address (ngit-daemon--sockaddr host port))
         (fd (syscall-direct 41 2 524289 0 0 0 0))
         (option (nl-ffi-memory-allocate 4)))
    (unwind-protect
        (progn
          (when (< fd 0) (ngit--die "fatal: daemon socket failed (errno %d)" (- fd)))
          (when reuse
            (ptr-write-u32 (nl-ffi-memory-address option) 0 1)
            (let ((rc (syscall-direct 54 fd 1 2 (nl-ffi-memory-address option) 4 0)))
              (when (< rc 0) (ngit--die "fatal: daemon reuseaddr failed (errno %d)" (- rc)))))
          (let ((rc (syscall-direct 49 fd (nl-ffi-memory-address address) 16 0 0 0)))
            (when (< rc 0) (ngit--die "fatal: daemon bind failed (errno %d)" (- rc))))
          (let ((rc (syscall-direct 50 fd 16 0 0 0 0)))
            (when (< rc 0) (ngit--die "fatal: daemon listen failed (errno %d)" (- rc))))
          (when pid-file
            (with-temp-file pid-file (insert (number-to-string (emacs-pid)) "\n")))
          (unwind-protect
              (ngit-daemon--accept-loop
               fd max-connections
               (lambda (client)
                 (ngit-daemon--handle
                  (vector 'ngit-transport 0 client client nil nil nil nil nil)
                  base strict folders enabled export-all relaxed init-timeout timeout)))
            (when (and pid-file (file-exists-p pid-file)) (delete-file pid-file))))
      (nl-ffi-memory-release address)
      (nl-ffi-memory-release option)
      (when (>= fd 0) (ngit-native-fd-close fd)))))

(defun ngit-cmd-daemon (_repo args)
  "Serve Git daemon requests in inetd or loopback listener mode."
  (let ((base default-directory) (inetd nil) (strict nil) (export-all nil)
        (enabled '("git-upload-pack"))
        (ngit-daemon--overrides (list "git-upload-pack" "git-receive-pack" "git-upload-archive"))
        (folders nil) (listen "0.0.0.0") (port 9418) reuse pid-file relaxed
        (init-timeout 30) (timeout 0) (max-connections 32))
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
         ((equal arg "--pid-file")
          (setq pid-file (or (pop args) (ngit--option-missing "daemon" arg))))
         ((string-prefix-p "--pid-file=" arg)
          (setq pid-file (substring arg (length "--pid-file="))))
         ((equal arg "--base-path-relaxed") (setq relaxed t))
         ((equal arg "--base-path")
          (setq base (or (pop args) (ngit--option-missing "daemon" arg))))
         ((string-prefix-p "--base-path=" arg)
          (setq base (substring arg (length "--base-path="))))
         ((equal arg "--listen")
          (setq listen (or (pop args) (ngit--option-missing "daemon" arg))))
         ((string-prefix-p "--listen=" arg)
          (setq listen (substring arg (length "--listen="))))
         ((equal arg "--port")
          (setq port (string-to-number (or (pop args) (ngit--option-missing "daemon" arg)))))
         ((string-prefix-p "--port=" arg)
          (setq port (string-to-number (substring arg (length "--port=")))))
         ((member arg '("--timeout" "--init-timeout"))
          (let ((value (or (pop args) (ngit--option-missing "daemon" arg))))
            (if (equal arg "--timeout")
                (setq timeout (ngit-daemon--seconds value arg))
              (setq init-timeout (ngit-daemon--seconds value arg)))))
         ((string-prefix-p "--timeout=" arg)
          (setq timeout (ngit-daemon--seconds (substring arg 10) "--timeout")))
         ((string-prefix-p "--init-timeout=" arg)
          (setq init-timeout (ngit-daemon--seconds (substring arg 15) "--init-timeout")))
         ((equal arg "--max-connections")
          (setq max-connections
                (ngit-daemon--seconds (or (pop args) (ngit--option-missing "daemon" arg)) arg)))
         ((string-prefix-p "--max-connections=" arg)
          (setq max-connections
                (ngit-daemon--seconds (substring arg 18) "--max-connections")))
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
              (ngit--die "fatal: unknown log destination '%s'" destination))))
         ((member arg '("--verbose" "--syslog")) nil)
         ((string-prefix-p "-" arg)
          (require 'ngit-cli-usage)
          (ngit-cli-usage--exit "daemon"))
         (t (push arg folders)))))
    (when (and strict (null folders))
      (ngit--die "fatal: option --strict-paths requires '<directory>' arguments"))
    (unless (file-directory-p base)
      (ngit--die "fatal: base-path '%s' does not exist or is not a directory" base))
    (setq base (file-name-as-directory (file-truename base)))
    (if inetd
        (let ((ngit-daemon--inetd t)
              (conn (vector 'ngit-transport 0 1 0 nil nil nil nil nil)))
          (ngit-daemon--handle conn base strict folders enabled export-all
                               relaxed init-timeout timeout))
      (ngit-daemon--listen listen port reuse pid-file base strict folders enabled export-all
                           relaxed init-timeout timeout max-connections))))

(provide 'ngit-daemon)
;;; ngit-daemon.el ends here
