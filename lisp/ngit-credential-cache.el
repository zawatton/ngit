;;; ngit-credential-cache.el --- credential-cache command surface -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-cli-usage)
(require 'ngit-cred)
(require 'ngit-credential-store)

(defvar ngit-credential-cache--memory nil)
(defvar ngit-credential-cache--socket nil)

(defmacro ngit-credential-cache--sys (number &rest args)
  `(syscall-direct ,number ,@args ,@(make-list (- 6 (length args)) 0)))

(defun ngit-credential-cache--default-socket ()
  (let* ((home (or (getenv "HOME") "~"))
         (legacy (expand-file-name ".git-credential-cache" home))
         (xdg (getenv "XDG_CACHE_HOME")))
    (if (file-directory-p legacy) (expand-file-name "socket" legacy)
      (expand-file-name "git/credential/socket"
                        (if (and xdg (not (equal xdg ""))) xdg (expand-file-name ".cache" home))))))

(defun ngit-credential-cache--socket-call (operation fd name)
  (let ((address ngit-credential-cache--memory)
        (bytes (encode-coding-string name 'utf-8)))
    (if (> (length bytes) 107)
        -36
      (ptr-write-u8 address 0 1)
      (ptr-write-u8 address 1 0)
      (ptr-write-bytes (+ address 2) (concat bytes "\0"))
      (ngit-credential-cache--sys operation fd address (+ 3 (length bytes))))))

(defun ngit-credential-cache--at-socket (operation fd)
  (let ((path ngit-credential-cache--socket))
    (if (<= (string-bytes (encode-coding-string path 'utf-8)) 107)
        (ngit-credential-cache--socket-call operation fd path)
      ;; Linux accepts a relative sockaddr_un even when its full pathname
      ;; exceeds sun_path. Use directory descriptors to restore cwd reliably.
      (let* ((flags (logior ngit-native--o-rdonly-cloexec #x10000))
             (original (ngit-native-fd-open "." flags))
             (directory (ngit-native-fd-open (or (file-name-directory path) ".") flags)))
        (unwind-protect
            (cond ((< original 0) original)
                  ((< directory 0) directory)
                  (t
                   (let ((changed (ngit-credential-cache--sys 81 directory)))
                     (if (< changed 0) changed
                       (unwind-protect
                           (ngit-credential-cache--socket-call operation fd
                                                               (file-name-nondirectory path))
                         (unless (zerop (ngit-credential-cache--sys 81 original))
                           (ngit-credential--fail)))))))
          (when (>= directory 0) (ngit-native-fd-close directory))
          (when (>= original 0) (ngit-native-fd-close original)))))))

(defun ngit-credential-cache--connect ()
  (let ((fd (ngit-credential-cache--sys 41 1 #x80001)))
    (when (>= fd 0)
      (if (zerop (ngit-credential-cache--at-socket 42 fd))
          fd
        (ngit-credential-cache--sys 3 fd)
        nil))))

(defun ngit-credential-cache--write-all (fd text)
  (let ((bytes (encode-coding-string text 'utf-8)) (offset 0)
        (address (+ ngit-credential-cache--memory 1024)))
    (when (> (length bytes) 262144) (ngit-credential--fail))
    (ptr-write-bytes address bytes)
    (while (< offset (length bytes))
      (let ((count (ngit-credential-cache--sys 44 fd (+ address offset)
                                               (- (length bytes) offset) #x4000)))
        (cond ((> count 0) (setq offset (+ offset count)))
              ((/= count -4) (ngit-credential--fail)))))
    t))

(defun ngit-credential-cache--read-all (fd)
  (let ((address (+ ngit-credential-cache--memory 1024)) (total 0) chunks done)
    (while (not done)
      (let ((count (ngit-credential-cache--sys 0 fd address 8192)))
        (cond ((> count 0)
               (setq total (+ total count))
               (when (> total 262144) (ngit-credential--fail))
               (push (ptr-read-bytes address count) chunks))
              ((zerop count) (setq done t))
              ((/= count -4) (ngit-credential--fail)))))
    (decode-coding-string (apply #'concat (nreverse chunks)) 'utf-8)))

(defun ngit-credential-cache--request-fields (text)
  (let ((fields (ngit-cred--read-request text)))
    (unless (and (equal (caar fields) "action") (equal (caadr fields) "timeout"))
      (ngit-credential--fail))
    (list (cdar fields) (string-to-number (cdadr fields)) (ngit-cred--helper-fields (cddr fields)))))

(defun ngit-credential-cache--response (fields)
  (mapconcat (lambda (entry)
               (concat (car entry) "=" (ngit-credential--safe (cdr entry)) "\n"))
             fields ""))

(defun ngit-credential-cache--result (fields)
  (let* ((token (and (assoc "authtype" fields) (assoc "credential" fields)))
         (order (append '("username" "password") (when token '("authtype" "credential"))
                        '("password_expiry_utc" "oauth_refresh_token"))))
    (concat "capability[]=authtype\n"
            (ngit-credential-cache--response
             (delq nil (mapcar (lambda (key) (assoc key fields)) order))))))

(defun ngit-credential-cache--daemon (listener)
  (let ((last-use (floor (float-time))) (entries nil) (stop nil)
        (poll-address (+ ngit-credential-cache--memory 280000)))
    (while (not stop)
      (let ((now (floor (float-time))))
        (setq entries (seq-filter (lambda (entry) (> (car entry) now)) entries)))
      (if (and (not entries) (>= (- (floor (float-time)) last-use) 30))
          (setq stop t)
        (ptr-write-u32 poll-address 0 listener)
        (ptr-write-u32 poll-address 4 1)
        (when (> (ngit-credential-cache--sys 7 poll-address 1 1000) 0)
          (let ((client (ngit-credential-cache--sys 288 listener 0 0 #x80000)))
            (when (>= client 0)
              (setq last-use (floor (float-time)))
              (condition-case nil
                  (let* ((message (ngit-credential-cache--read-all client))
                         (request (ngit-credential-cache--request-fields message))
                         (action (car request))
                         (client-timeout (cadr request))
                         (fields (nth 2 request))
                         (now (floor (float-time)))
                         (current (seq-filter (lambda (entry) (> (car entry) now)) entries))
                         (found (seq-find (lambda (entry)
                                            (ngit-credential-store--matches-p (cdr entry) fields))
                                          current))
                         (output ""))
                    (cond
                     ((and (equal action "store")
                           (not (member (downcase (or (cdr (assoc "ephemeral" fields)) ""))
                                        '("1" "true" "yes" "on")))
                           (or (and (assoc "username" fields) (assoc "password" fields))
                               (and (assoc "authtype" fields) (assoc "credential" fields))))
                      (setq current (seq-remove
                                     (lambda (entry)
                                       (ngit-credential-store--matches-p (cdr entry) fields)) current))
                      (when (> client-timeout 0)
                        (push (cons (+ now client-timeout) fields) current))
                      (setq entries current))
                     ((equal action "get")
                      (when found (setq output (ngit-credential-cache--result (cdr found)))))
                     ((equal action "erase")
                      (setq entries (seq-remove
                                     (lambda (entry)
                                       (ngit-credential-store--matches-p (cdr entry) fields t)) current)))
                     ((equal action "exit") (setq stop t)))
                    (unless (equal action "exit")
                      (ngit-credential-cache--write-all client output)))
                (error nil))
              (ngit-credential-cache--sys 3 client))))))
    (ngit-credential-cache--sys 3 listener)
    (let ((path (+ ngit-credential-cache--memory 290000)))
      (ptr-write-bytes path (concat (encode-coding-string ngit-credential-cache--socket 'utf-8) "\0"))
      (ngit-credential-cache--sys 87 path))))

(defun ngit-credential-cache--prepare-directory ()
  (unless (file-name-absolute-p ngit-credential-cache--socket)
    (ngit--die "fatal: socket directory must be an absolute path"))
  (let ((parent (directory-file-name (file-name-directory ngit-credential-cache--socket))))
    (unless (file-directory-p parent)
      (make-directory parent t)
      (set-file-modes parent #o700))
    (unless (= (logand (file-modes parent) #o077) 0)
      (ngit--die (concat "fatal: The permissions on your socket directory are too loose; other\n"
                         "users may be able to read your cached credentials. Consider running:\n\n"
                         "\tchmod 0700 %s") parent))
    parent))

(defun ngit-credential-cache--listen ()
  (let* ((parent (ngit-credential-cache--prepare-directory))
         (fd (ngit-native-fd-open parent (logior ngit-native--o-rdonly-cloexec #x10000))))
    (unless (>= fd 0) (ngit-credential--fail))
    (unwind-protect
        (progn
          (unless (= 0 (ngit-credential-cache--sys 73 fd 2)) (ngit-credential--fail))
          (catch 'ngit-credential-cache-in-use
            (ngit-credential-cache--bind)))
      (ngit-native-fd-close fd))))

(defun ngit-credential-cache--bind ()
  (let (listener existing)
    (let ((attrs (and (file-exists-p ngit-credential-cache--socket)
                      (file-attributes ngit-credential-cache--socket 'integer))))
      (when attrs
        (when (setq existing (ngit-credential-cache--connect))
          (ngit-credential-cache--sys 3 existing)
          (throw 'ngit-credential-cache-in-use nil))
        (let ((modes (if (fboundp 'file-attribute-modes)
                         (file-attribute-modes attrs) (nth 8 attrs))))
          (unless (and (stringp modes) (string-prefix-p "s" modes))
            (ngit-credential--fail))
          (when (and (integerp (nth 2 attrs))
                     (/= (nth 2 attrs) (ngit-credential-cache--sys 102)))
            (ngit-credential--fail))
          (let ((path (+ ngit-credential-cache--memory 290000)))
            (ptr-write-bytes path (concat (encode-coding-string ngit-credential-cache--socket 'utf-8) "\0"))
            (ngit-credential-cache--sys 87 path)))))
    (setq listener (ngit-credential-cache--sys 41 1 #x80001))
    (when (< listener 0) (ngit-credential--fail))
    (let ((bound (ngit-credential-cache--at-socket 49 listener)))
      (when (< bound 0)
        (ngit-credential-cache--sys 3 listener)
        (ngit-credential--fail)))
    (let ((path (+ ngit-credential-cache--memory 290000)))
      (ptr-write-bytes path (concat (encode-coding-string ngit-credential-cache--socket 'utf-8) "\0"))
      (when (< (ngit-credential-cache--sys 90 path #o600) 0)
        (ngit-credential-cache--sys 3 listener)
        (ngit-credential-cache--sys 87 path)
        (ngit-credential--fail)))
    (when (< (ngit-credential-cache--sys 50 listener 64) 0)
      (ngit-credential-cache--sys 3 listener)
      (ngit-credential-cache--sys 87 (+ ngit-credential-cache--memory 290000))
      (ngit-credential--fail))
    listener))

(defun ngit-credential-cache--start ()
  (let ((listener (ngit-credential-cache--listen)))
    (when listener
    (let ((pid (ngit-credential-cache--sys 57)))
      (cond
       ((= pid 0)
        (ngit-credential-cache--sys 112)
        (ngit-credential-cache--sys 95 #o077)
        ;; Retain only the listening socket. The cache may start inside HTTP.
        (unless (= listener 3)
          (ngit-credential-cache--sys 33 listener 3)
          (setq listener 3))
        (ngit-credential-cache--sys 436 4 #xffffffff 0)
        (dotimes (fd 3) (ngit-credential-cache--sys 3 fd))
        (ngit-credential-cache--daemon listener)
        (ngit-credential-cache--sys 60 0))
       ((> pid 0) (ngit-credential-cache--sys 3 listener))
       (t (ngit-credential-cache--sys 3 listener) (ngit-credential--fail)))))))

(defun ngit-credential-cache--exchange (action fields timeout &optional start)
  (let ((connection (ngit-credential-cache--connect))
        (message (concat "action=" action "\ntimeout=" (number-to-string timeout) "\n"
                         (ngit-credential-cache--response fields) "\n")))
    (when (and (not connection) start)
      (ngit-credential-cache--start)
      (setq connection (ngit-credential-cache--connect)))
    (when connection
      (unwind-protect
          (progn
            (ngit-credential-cache--write-all connection message)
            (ngit-credential-cache--sys 48 connection 1)
            (ngit-credential-cache--read-all connection))
        (ngit-credential-cache--sys 3 connection)))))

(defun ngit-cmd-credential-cache (_repo args &optional input)
  "Run the credential-cache helper's usage and option checks."
  (let ((rest args) (timeout 900) socket done)
    (while (and rest (not done))
      (let* ((arg (car rest))
             (equals (string-search "=" arg))
             (option (substring arg 0 equals))
             (long (and (string-prefix-p "--" option) (> (length option) 2)
                        (substring option 2))))
        (cond
         ((equal arg "--") (pop rest) (setq done t))
         ((member arg '("-h" "--help"))
          (setq done t)
          (princ (concat "usage: git credential-cache [<options>] <action>\n\n"
                         "    --[no-]timeout <n>    number of seconds to cache credentials\n"
                         "    --[no-]socket <path>  path of cache-daemon socket\n\n"))
          (ngit--die-with 129 ""))
         ((and long (or (string-prefix-p long "timeout") (string-prefix-p long "socket")))
          (let* ((name (if (string-prefix-p "--t" option) "timeout" "socket"))
                 (value (if equals (substring arg (1+ equals)) (progn (pop rest) (car rest)))))
            (unless value
              (ngit--die-with 129 "error: option `%s' requires a value" name))
            (if (equal name "timeout")
                (if (string-match-p "\\`[+-]?[0-9]+\\'" value)
                    (setq timeout (string-to-number value))
                  (ngit--die-with 129 "error: option `timeout' expects a numerical value"))
              (setq socket value))
            (pop rest)))
         ((member long '("n" "no" "no-"))
          (ngit-native-write-stderr
           (format "error: ambiguous option: %s (could be --no-%s or --no-socket)\n"
                   (substring arg 2) (if (equal arg "--no-") "socket" "timeout")))
          (princ (ngit-cli--usage-text "credential-cache"))
          (ngit--die-with 129 ""))
         ((and long (> (length long) 3)
               (or (string-prefix-p long "no-timeout") (string-prefix-p long "no-socket")))
          (let ((timeout-p (string-prefix-p long "no-timeout")))
            (when equals
              (ngit--die-with 129 "error: option `no-%s' takes no value"
                              (if timeout-p "timeout" "socket")))
            (if timeout-p (setq timeout 0) (setq socket nil))
            (pop rest)))
         ((string-prefix-p "-" arg)
          (ngit-native-write-stderr
           (format "error: unknown option `%s'\n"
                   (replace-regexp-in-string "\\`-+" "" arg)))
          (ngit-cli-usage--exit "credential-cache"))
         (t (setq done t)))))
    (unless rest (ngit-cli-usage--exit "credential-cache"))
    (if (not (member (car rest) '("get" "store" "erase" "exit")))
        (if input "" 0)
      (let* ((ngit-credential-cache--socket
            (or socket (ngit-credential-cache--default-socket)))
           (owner (nl-ffi-memory-allocate 300000))
           (ngit-credential-cache--memory (nl-ffi-memory-address owner))
           (action (car rest))
           (result
            (unwind-protect
                (let* ((fields (if (equal action "exit") nil
                                 (ngit-cred--helper-fields (ngit-cred--read-request input))))
                       (response (ngit-credential-cache--exchange
                                  action fields timeout (equal action "store"))))
                  (if input (if (and (equal action "get") response) response "")
                    (when (and (equal action "get") response) (princ response))
                    0))
              (nl-ffi-memory-release owner))))
        result))))

(provide 'ngit-credential-cache)
;;; ngit-credential-cache.el ends here
