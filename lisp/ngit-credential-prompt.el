;;; ngit-credential-prompt.el --- interactive credential acquisition -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-credential)

(defun ngit-credential-prompt--escape (value &optional path)
  (mapconcat
   (lambda (byte)
     (if (or (<= ?a byte ?z) (<= ?A byte ?Z) (<= ?0 byte ?9)
             (memq byte '(?- ?_ ?. ?~)) (and path (= byte ?/)))
         (char-to-string byte)
       (format "%%%02X" byte)))
   (encode-coding-string value 'utf-8) ""))

(defun ngit-credential-prompt--description (context)
  (let* ((fields (aref context 1))
         (scheme (cdr (assoc "protocol" fields)))
         (host (cdr (assoc "host" fields)))
         (user (cdr (assoc "username" fields)))
         (path (cdr (assoc "path" fields))))
    (when (aref context 8)
      (when user (setq user (ngit-credential-prompt--escape user)))
      (when path (setq path (ngit-credential-prompt--escape path t))))
    (concat scheme "://" (unless (equal user "") (and user (concat user "@")))
            host (and path (not (equal path "")) (concat "/" path)))))

(defun ngit-credential-prompt--askpass (program prompt context)
  (require 'ngit-exec-path)
  (ngit-exec-path-setup)
  (let ((path (if (string-search "/" program)
                  (and (file-executable-p program) (expand-file-name program))
                (executable-find program))))
    (condition-case err
        (progn
          (unless path (ngit-credential--askpass-error 'missing))
          (ngit-credential--deadline context)
          (let* ((output (ngit-credential--exchange (list path (concat prompt ": ")) ""
                                                    (aref context 5) t))
                 (end (string-match "\n" output)))
            (ngit-credential--safe
             (decode-coding-string (substring output 0 end) 'utf-8))))
      (ngit-credential-askpass-error
       (if (eq (cadr err) 'missing)
           (ngit-native-write-stderr (format "error: cannot run %s: No such file or directory\n" program))
         (ngit-native-write-stderr (format "error: unable to read askpass response from '%s'\n" program)))
       nil))))

(defun ngit-credential-prompt--tty-read (fd buffer)
  (let (bytes done)
    (while (not done)
      (let ((n (syscall-direct 0 fd buffer 1 0 0 0)))
        (cond
         ((= n -4) nil)
         ((= n 0) (setq done t))
         ((< n 0) (ngit-credential--fail))
         ((equal (ptr-read-bytes buffer 1) "\n") (setq done t))
         (t
          (push (aref (ptr-read-bytes buffer 1) 0) bytes)
          (when (or (= (car bytes) 0) (> (length bytes) 65535))
            (ngit-credential--fail))))))
    (ngit-credential--safe (decode-coding-string (apply #'unibyte-string (nreverse bytes)) 'utf-8))))

(defun ngit-credential-prompt--tty (prompt secret)
  ;; Linux x86-64 open, ioctl(TCGETS/TCSETS), and termios.c_lflag.
  (when (and (fboundp 'ngit-windows-p) (ngit-windows-p))
    (ngit-transport--fail "fatal: could not read %s: No such device or address" prompt))
  (let* ((device (ngit-transport--cstring-vector '("/dev/tty")))
         (termios (nl-ffi-memory-allocate 64))
         (message (encode-coding-string (concat prompt ": ") 'utf-8))
         (io (nl-ffi-memory-allocate (max 1 (length message))))
         (address (nl-ffi-memory-address termios))
         (buffer (nl-ffi-memory-address io))
         (fd (syscall-direct 2 (ptr-read-u64 (cdr device) 0) 524290 0 0 0 0))
         original)
    (unwind-protect
        (progn
          (when (< fd 0)
            (ngit-transport--fail "fatal: could not read %s: %s" prompt
                                  (cond ((= fd -2) "No such file or directory")
                                        ((= fd -13) "Permission denied")
                                        (t "No such device or address"))))
          (when secret
            (unless (= 0 (syscall-direct 16 fd #x5401 address 0 0 0))
              (ngit-transport--fail "fatal: could not read %s: Inappropriate ioctl for device" prompt))
            (setq original (ptr-read-u32 address 12))
            (ptr-write-u32 address 12 (logand original (lognot #x48)))
            (unless (= 0 (syscall-direct 16 fd #x5402 address 0 0 0))
              (ngit-transport--fail "fatal: could not read %s: Inappropriate ioctl for device" prompt)))
          (ptr-write-bytes buffer message)
          (unless (= (syscall-direct 1 fd buffer (length message) 0 0 0) (length message))
            (ngit-credential--fail))
          (ngit-credential-prompt--tty-read fd buffer))
      (when original
        (ptr-write-u32 address 12 original)
        (syscall-direct 16 fd #x5402 address 0 0 0)
        (ptr-write-bytes buffer (unibyte-string 10))
        (syscall-direct 1 fd buffer 1 0 0 0))
      (when (>= fd 0) (syscall-direct 3 fd 0 0 0 0 0))
      (nl-ffi-memory-release io)
      (nl-ffi-memory-release termios)
      (nl-ffi-memory-release (car device)))))

(defun ngit-credential-prompt-fill (context)
  "Fill missing username and password fields in CONTEXT."
  (unless (aref context 7)
    (ngit-transport--fail "fatal: unable to get password from user"))
  (let ((askpass (or (getenv "GIT_ASKPASS") (aref context 6) (getenv "SSH_ASKPASS"))))
    (dolist (key '("username" "password"))
      (unless (assoc key (aref context 1))
        (let* ((secret (equal key "password"))
               (description (ngit-credential-prompt--description context))
               (prompt (format "%s for '%s'" (if secret "Password" "Username") description))
               (value (or (and (stringp askpass) (not (equal askpass ""))
                               (ngit-credential-prompt--askpass askpass prompt context))
                          (if (ngit-credential--false-p (getenv "GIT_TERMINAL_PROMPT"))
                              (ngit-transport--fail "fatal: could not read %s: terminal prompts disabled" prompt)
                            (ngit-credential-prompt--tty prompt secret)))))
          (aset context 1 (cons (cons key value) (aref context 1)))))))
  context)

(provide 'ngit-credential-prompt)
;;; ngit-credential-prompt.el ends here
