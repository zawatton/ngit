;;; ngit-transport-git.el --- native git:// connections -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport-process)

(defconst ngit-git--socket-syscall 41)
(defconst ngit-git--connect-syscall 42)
(defconst ngit-git--shutdown-syscall 48)
(defvar ngit-tr--transport-verbose nil)

(defun ngit-git--lookup-address (host database ipv6)
  "Return the first address for HOST in DATABASE of the requested family."
  (let ((conn (ngit-transport--spawn
               (list (ngit-transport--executable "getent") "--" database host)
               process-environment nil)))
    (unwind-protect
        (let (address byte (line ""))
          (while (and (not address) (setq byte (ngit-transport-read conn 1)))
            (if (= (aref byte 0) ?\n)
                (let ((candidate (car (split-string line nil t))))
                  (when (and candidate (eq (not (null (string-search ":" candidate))) ipv6))
                    (setq address candidate))
                  (setq line ""))
              (setq line (concat line byte))))
          address)
      (ngit-transport-close conn))))

(defun ngit-git--address (host port &optional family)
  "Resolve HOST for PORT according to address FAMILY 4, 6, or nil."
  (let ((address
         (cond
          ((string-search ":" host)
           (if (eq family 4)
               (let ((ipv6 (ngit-git--ipv6-bytes host)))
                 (when (and ipv6 (equal (substring ipv6 0 12)
                                        (concat (make-string 10 0) (unibyte-string 255 255))))
                   (mapconcat #'number-to-string (append (substring ipv6 12) nil) ".")))
             host))
          ((string-match-p "\\`[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+\\'" host)
           (unless (eq family 6) host))
          (t (or (unless (eq family 6) (ngit-git--lookup-address host "ahostsv4" nil))
                 (unless (eq family 4)
                   (or (ngit-git--lookup-address host "ahostsv6" t)
                       (ngit-git--lookup-address host "hosts" t))))))))
    (unless address
      (ngit-transport--fail
       "fatal: unable to look up %s (port %s) (%s)"
       host port
       (if (or (string-search ":" host)
               (string-match-p "\\`[0-9.]+\\'" host))
           "Address family for hostname not supported"
         "Name or service not known")))
    (when ngit-tr--transport-verbose
      (ngit-native-write-stderr (format "Looking up %s ... done.\n" host)))
    address))

(defun ngit-git--ipv6-bytes (host)
  "Return HOST's 16 address bytes, or nil for an invalid IPv6 literal."
  (let ((inet-pton (ngit-native--library-symbol "libc.so.6" "inet_pton")))
    (when (zerop inet-pton)
      (ngit-transport--fail "fatal: IPv6 address parsing requires inet_pton"))
    (let ((name (nl-ffi-memory-cstring host)))
      (unwind-protect
          (ngit-native--with-memory (buffer 16)
            (let ((address (nl-ffi-memory-address buffer)))
              (when (= 1 (ptr-call inet-pton 10 (nl-ffi-memory-address name) address 0 0 0))
                (ptr-read-bytes address 16))))
        (nl-ffi-memory-release name)))))

(defun ngit-git--ipv6-text (address)
  "Format the IPv6 bytes at ADDRESS."
  (let ((inet-ntop (ngit-native--library-symbol "libc.so.6" "inet_ntop")))
    (unless (zerop inet-ntop)
      (ngit-native--with-memory (buffer 46)
        (let ((pointer (nl-ffi-memory-address buffer)))
          (unless (zerop (ptr-call inet-ntop 10 address pointer 46 0 0))
            (let ((bytes (ptr-read-bytes pointer 46)))
              (substring bytes 0 (string-search (string 0) bytes)))))))))

(defun ngit-git--socket-address (address port)
  "Build an IPv4 or IPv6 socket address for a numeric ADDRESS and PORT."
  (let* ((ipv6 (string-search ":" address))
         (bytes (if ipv6 (ngit-git--ipv6-bytes address)
                  (let ((parts (split-string address "\\.")))
                    (when (and (= (length parts) 4)
                               (seq-every-p (lambda (part)
                                              (and (string-match-p "\\`[0-9]+\\'" part)
                                                   (< (string-to-number part) 256)))
                                            parts))
                      (apply #'unibyte-string (mapcar #'string-to-number parts))))))
         (size (if ipv6 28 16)))
    (unless (and bytes (<= 1 port 65535))
      (ngit-transport--fail "fatal: invalid git URL address: %s" address))
    (let* ((owner (nl-ffi-memory-allocate size))
           (ptr (nl-ffi-memory-address owner)))
      (ptr-write-bytes ptr (make-string size 0))
      (ptr-write-u8 ptr 0 (if ipv6 10 2))
      (ptr-write-u8 ptr 2 (logand (ash port -8) 255))
      (ptr-write-u8 ptr 3 (logand port 255))
      (ptr-write-bytes (+ ptr (if ipv6 8 4)) bytes)
      owner)))

(defun ngit-git-transport-open (parsed service &optional version)
  "Open the git:// endpoint PARSED for SERVICE and request its service."
  (let* ((host-field (nth 0 (cdr parsed)))
         (host (if (string-prefix-p "[" host-field)
                   (substring host-field 1 -1) host-field))
         (port (or (nth 1 (cdr parsed)) "9418"))
         (path (nth 2 (cdr parsed)))
         (address (ngit-git--address host port ngit-transport--address-family))
         (ipv6 (string-search ":" address))
         (sockaddr (ngit-git--socket-address address (string-to-number port)))
         (fd -1) (conn nil))
    (unwind-protect
        (progn
          (let ((addr (nl-ffi-memory-address sockaddr)))
            (when ngit-tr--transport-verbose
              (ngit-native-write-stderr
               (format "Connecting to %s (port %s) ... " host port)))
            (let ((attempt 0) rc)
              (while (and (< attempt 5) (or (null rc) (= rc -111)))
                (when (>= fd 0) (ngit-native-fd-close fd))
                (setq fd (syscall-direct ngit-git--socket-syscall (if ipv6 10 2) 524289 0 0 0 0))
                (when (< fd 0)
                  (ngit-transport--fail "fatal: git socket failed (errno %d)" (- fd)))
                (setq rc (syscall-direct ngit-git--connect-syscall fd addr (if ipv6 28 16) 0 0 0)
                      attempt (1+ attempt))
                (when (and (= rc -111) (< attempt 5) (fboundp 'sleep-for))
                  (sleep-for 0.05)))
              (when (< rc 0)
                (ngit-transport--fail "fatal: unable to connect to %s:\n%s[0: %s]: errno=%s\n"
                                      host host address (ngit-transport--errno-string (- rc)))))
            (when ngit-tr--transport-verbose
              (ngit-native-write-stderr (format "%s done.\n" address)))
            (setq conn (vector ngit-transport--tag 0 fd fd nil nil nil nil nil nil 'socket))
            (let* ((request (concat service " " path "\0host=" host-field ":" port "\0"
                                    (if (and version (> version 0))
                                        (concat "\0version=" (number-to-string version) "\0") "")))
                   (packet (format "%04x%s" (+ 4 (string-bytes request)) request)))
              (ngit-transport-write conn packet))
            conn))
      (nl-ffi-memory-release sockaddr)
      (when (and (>= fd 0) (null conn)) (ngit-native-fd-close fd)))))

(provide 'ngit-transport-git)
;;; ngit-transport-git.el ends here
