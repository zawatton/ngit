;;; ngit-transport-git.el --- native git:// connections -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport-process)

(defconst ngit-git--socket-syscall 41)
(defconst ngit-git--connect-syscall 42)
(defconst ngit-git--shutdown-syscall 48)
(defvar ngit-tr--transport-verbose nil)

(defun ngit-git--ipv4 (host)
  "Resolve HOST to an IPv4 address string."
  (let ((address
         (if (string-match-p "\\`[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+\\'" host)
             host
           (let ((conn (ngit-transport--spawn
                        (list (ngit-transport--executable "getent") "ahostsv4" host)
                        process-environment nil)))
             (unwind-protect
                 (let (line byte)
                   (while (and (setq byte (ngit-transport-read conn 1))
                               (not (= (aref byte 0) ?\n)))
                     (setq line (concat line byte)))
                   (car (split-string (or line ""))))
               (ngit-transport-close conn))))))
    (unless address
      (ngit-transport--fail "fatal: unable to resolve host '%s'" host))
    (when ngit-tr--transport-verbose
      (ngit-native-write-stderr (format "Looking up %s ... done.\n" host)))
    address))

(defun ngit-git-transport-open (parsed service &optional version)
  "Open the git:// endpoint PARSED for SERVICE and request its service."
  (let* ((host-field (nth 0 (cdr parsed)))
         (host (if (string-prefix-p "[" host-field)
                   (substring host-field 1 -1) host-field))
         (port (or (nth 1 (cdr parsed)) "9418"))
         (path (nth 2 (cdr parsed)))
         (address
          (if (eq ngit-transport--address-family 6)
              (if (string-match-p "\\`[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+\\'" host)
                  (ngit-transport--fail
                   "fatal: unable to look up %s (port %s) (Address family for hostname not supported)"
                   host port)
                (ngit-transport--fail "fatal: IPv6 git transport is unsupported"))
            (ngit-git--ipv4 host)))
         (parts (mapcar #'string-to-number (split-string address "\\.")))
         (sockaddr (nl-ffi-memory-allocate 16))
         (fd -1) (conn nil))
    (unless (and (= (length parts) 4)
                 (seq-every-p (lambda (n) (and (>= n 0) (<= n 255))) parts)
                 (string-match-p "\\`[0-9]+\\'" port)
                 (<= 1 (string-to-number port) 65535))
      (ngit-transport--fail "fatal: invalid git URL address: %s" host-field))
    (unwind-protect
        (progn
          (let* ((addr (nl-ffi-memory-address sockaddr))
                 (number (string-to-number port)))
            (when ngit-tr--transport-verbose
              (ngit-native-write-stderr
               (format "Connecting to %s (port %s) ... " host port)))
            (ptr-write-u8 addr 0 2)
            (ptr-write-u8 addr 1 0)
            (ptr-write-u8 addr 2 (logand (ash number -8) 255))
            (ptr-write-u8 addr 3 (logand number 255))
            (dotimes (i 4) (ptr-write-u8 addr (+ 4 i) (nth i parts)))
            (let ((attempt 0) rc)
              (while (and (< attempt 5) (or (null rc) (= rc -111)))
                (when (>= fd 0) (ngit-native-fd-close fd))
                (setq fd (syscall-direct ngit-git--socket-syscall 2 524289 0 0 0 0))
                (when (< fd 0)
                  (ngit-transport--fail "fatal: git socket failed (errno %d)" (- fd)))
                (setq rc (syscall-direct ngit-git--connect-syscall fd addr 16 0 0 0)
                      attempt (1+ attempt))
                (when (and (= rc -111) (< attempt 5) (fboundp 'sleep-for))
                  (sleep-for 0.05)))
              (when (< rc 0)
                (ngit-transport--fail "fatal: unable to connect to %s:\n%s[0: %s]: errno=%s\n"
                                      host host address (ngit-transport--errno-string (- rc)))))
            (when ngit-tr--transport-verbose
              (ngit-native-write-stderr (format "%s done.\n" address)))
            (setq conn (vector ngit-transport--tag 0 fd fd nil nil nil nil nil nil 'socket))
            (let* ((request (concat service " " path "\0host=" host ":" port "\0"
                                    (if (and version (> version 0))
                                        (concat "\0version=" (number-to-string version) "\0") "")))
                   (packet (format "%04x%s" (+ 4 (string-bytes request)) request)))
              (ngit-transport-write conn packet))
            conn))
      (nl-ffi-memory-release sockaddr)
      (when (and (>= fd 0) (null conn)) (ngit-native-fd-close fd)))))

(provide 'ngit-transport-git)
;;; ngit-transport-git.el ends here
