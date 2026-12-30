;;; ngit-transport-process.el --- binary-safe Git transport subprocesses -*- lexical-binding: t; -*-

;;; Commentary:

;; NeLisp's Emacs-compatible process bridge currently recodes bytes above
;; ASCII even with binary process coding.  Git protocol and pack data cannot
;; tolerate that, so this module uses the smallest working substrate instead:
;; Linux x86_64 pipe/fork/dup2/execve/read/write/wait4 syscalls.  The child
;; performs no Lisp allocation after fork; argv and envp are prepared first.

;;; Code:

(require 'ngit-native)
(require 'ngit-config)
(when (and (fboundp 'ngit-windows-p) (ngit-windows-p))
  (require 'ngit-windows-process))

(defvar ngit-transport--address-family nil
  "The selected explicit SSH or Git transport address family, 4 or 6.")

(defconst ngit-transport--sys-read 0)
(defconst ngit-transport--sys-write 1)
(defconst ngit-transport--sys-open 2)
(defconst ngit-transport--sys-close 3)
(defconst ngit-transport--sys-pipe 22)
(defconst ngit-transport--sys-dup2 33)
(defconst ngit-transport--sys-fork 57)
(defconst ngit-transport--sys-execve 59)
(defconst ngit-transport--sys-exit 60)
(defconst ngit-transport--sys-wait4 61)
(defconst ngit-transport--sys-kill 62)
(defconst ngit-transport--sys-fcntl 72)
(defconst ngit-transport--sys-chdir 80)
(defconst ngit-transport--sigterm 15)
(defconst ngit-transport--wnohang 1)
(defconst ngit-transport--f-setfd 2)
(defconst ngit-transport--fd-cloexec 1)

;; A connection is [ngit-transport PID WRITE-FD READ-FD STATUS EOF].
(defconst ngit-transport--tag 'ngit-transport)

(defvar ngit-transport--quiet nil
  "Suppress transport notices when the calling command requested quiet mode.")

(defvar ngit-transport--verbose nil
  "Report HTTP request sizes when requested by the calling command.")

(defun ngit-transport--conn-p (conn)
  (and (vectorp conn) (>= (length conn) 6)
       (eq (aref conn 0) ngit-transport--tag)))

(defun ngit-transport--fail (format &rest args)
  (let ((message (apply #'format format args)))
    (if (fboundp 'ngit--die) (ngit--die "%s" message) (error "%s" message))))

(defun ngit-transport--parse-protocol-version (value)
  (cdr (assoc value '(("0" . 0) ("1" . 1) ("2" . 2)))))

(defun ngit-transport-protocol-version (repo service)
  "Return the protocol version (0, 1 or 2) to request for SERVICE.
Like protocol.c and connect.c: protocol.version, else
GIT_TEST_PROTOCOL_VERSION, else 2; receive-pack never uses version 2."
  (let* ((value (and (fboundp 'ngit-config-get) (ngit-config-get repo "protocol.version")))
         (test (getenv "GIT_TEST_PROTOCOL_VERSION"))
         (version
          (cond (value
                 (or (ngit-transport--parse-protocol-version value)
                     (ngit-transport--fail
                      "fatal: unknown value for config 'protocol.version': %s" value)))
                ((and test (not (string= test "")))
                 (or (ngit-transport--parse-protocol-version test)
                     (ngit-transport--fail
                      "fatal: unknown value for GIT_TEST_PROTOCOL_VERSION: %s" test)))
                (t 2))))
    (if (and (= version 2) (string= service "git-receive-pack")) 0 version)))

(defun ngit-transport--hex (c)
  (cond ((and (>= c ?0) (<= c ?9)) (- c ?0))
        ((and (>= c ?a) (<= c ?f)) (+ 10 (- c ?a)))
        ((and (>= c ?A) (<= c ?F)) (+ 10 (- c ?A)))
        (t nil)))

(defun ngit-transport--percent-decode (string)
  "Decode percent escapes in STRING as path bytes."
  (let ((i 0) (n (length string)) (parts nil))
    (while (< i n)
      (if (and (= (aref string i) ?%) (< (+ i 2) n))
          (let ((a (ngit-transport--hex (aref string (1+ i))))
                (b (ngit-transport--hex (aref string (+ i 2)))))
            (unless (and a b)
              (ngit-transport--fail "fatal: invalid URL escape in '%s'" string))
            (push (string (+ (* a 16) b)) parts)
            (setq i (+ i 3)))
        (push (string (aref string i)) parts)
        (setq i (1+ i))))
    (decode-coding-string (apply #'concat (nreverse parts)) 'utf-8)))

(defun ngit-transport--parse-url (url)
  "Return (KIND . FIELDS) for supported URL."
  (cond
   ((string-prefix-p "ext::" url)
    (list 'ext (substring url 5)))
   ((string-prefix-p "fd::" url)
    (list 'fd (substring url 4)))
   ((and (fboundp 'ngit-windows-p) (ngit-windows-p)
         (or (string-match-p "\\`[A-Za-z]:[/\\\\]" url)
             (string-prefix-p "\\\\" url)))
    (cons 'local (list url)))
   ((string-prefix-p "file://" url)
    (let ((rest (substring url 7)))
      ;; Git's file transport ignores the authority and uses the local path.
      (unless (string-prefix-p "/" rest)
        (let ((slash (string-search "/" rest)))
          (unless slash (ngit-transport--fail "fatal: no path specified; see 'git help pull' for valid url syntax"))
          (setq rest (substring rest slash))))
      (cons 'local (list (ngit-transport--percent-decode rest)))))
   ((string-prefix-p "ssh://" url)
    (unless (string-match
             "\\`ssh://\\(?:\\([^/@]+\\)@\\)?\\(\\[[^]]+\\]\\|[^/:]+\\)\\(?::\\([0-9]+\\)\\)?\\(/.*\\)\\'"
             url)
      (ngit-transport--fail "fatal: invalid ssh URL: %s" url))
    (cons 'ssh (list (match-string 1 url) (match-string 2 url)
                     (match-string 3 url)
                     (ngit-transport--percent-decode (match-string 4 url)))))
   ((string-prefix-p "git://" url)
    (unless (string-match
             "\\`git://\\(\\[[^]]+\\]\\|[^/:]+\\)\\(?::\\([0-9]+\\)\\)?\\(/.*\\)\\'"
             url)
      (ngit-transport--fail "fatal: invalid git URL: %s" url))
    (cons 'git (list (match-string 1 url) (match-string 2 url)
                     (ngit-transport--percent-decode (match-string 3 url)))))
   ((string-match "\\`[A-Za-z][A-Za-z0-9+.-]*://" url)
    (ngit-transport--fail
     "fatal: unable to find remote helper for '%s'"
     (substring url 0 (string-search ":" url))))
   ((string-match "\\`\\(?:\\([^/@:]+\\)@\\)?\\(\\[[^]]+\\]\\|[^/:]+\\):\\(.+\\)\\'" url)
    (cons 'ssh (list (match-string 1 url) (match-string 2 url) nil
                     (match-string 3 url))))
   (t (cons 'local (list url)))))

(defun ngit-transport--shell-quote (string)
  "Quote STRING as one POSIX shell word."
  (let ((i 0) (start 0) (n (length string)) (parts (list "'")))
    (while (< i n)
      (when (= (aref string i) ?')
        (push (substring string start i) parts)
        (push "'\"'\"'" parts)
        (setq start (1+ i)))
      (setq i (1+ i)))
    (push (substring string start) parts)
    (push "'" parts)
    (apply #'concat (nreverse parts))))

(defun ngit-transport--executable (name)
  (when (featurep 'ngit-config)
    (require 'ngit-exec-path)
    (ngit-exec-path-setup))
  (or (and (fboundp 'ngit-windows-p) (ngit-windows-p)
           (ngit-win-process-executable name))
      (and (file-name-absolute-p name) (file-executable-p name) name)
      (and (featurep 'ngit-config) (ngit-exec-path-find-command name))
      (executable-find name)
      (ngit-transport--fail "fatal: cannot run %s: No such file or directory" name)))

(defun ngit-transport--ssh-command (repo fields service version)
  (let* ((user (nth 0 fields)) (host (nth 1 fields))
         (host (if (string-prefix-p "[" host) (substring host 1 -1) host))
         (port (nth 2 fields)) (path (nth 3 fields))
         (path (if (string-prefix-p "/~" path) (substring path 1) path))
         (configured (and (fboundp 'ngit-config-get)
                          (ngit-config-get repo "core.sshCommand")))
         (shell-command (or (getenv "GIT_SSH_COMMAND") configured))
         (git-ssh (getenv "GIT_SSH"))
         (dest (if user (concat user "@" host) host))
         (remote (concat service " " (ngit-transport--shell-quote path)))
         (args (append (and ngit-transport--address-family
                            (list (format "-%d" ngit-transport--address-family)))
                       (and port (list "-p" port))
                       (and (> version 0)
                            (list "-o" "SendEnv=GIT_PROTOCOL"))
                       (list dest remote))))
    (when (string-prefix-p "-" dest)
      (ngit-transport--fail "fatal: strange hostname '%s' blocked" dest))
    (if shell-command
        (list "/bin/sh" "-c"
              (concat "exec " shell-command " "
                      (mapconcat #'ngit-transport--shell-quote args " ")))
      (cons (ngit-transport--executable (or git-ssh "ssh")) args))))

(defun ngit-transport--env (version)
  ;; Match connect.c: preserve identities, dates and SSH configuration while
  ;; removing variables that would make the server use the client's repository.
  (let ((local '("GIT_ALTERNATE_OBJECT_DIRECTORIES" "GIT_CONFIG" "GIT_CONFIG_PARAMETERS"
                 "GIT_CONFIG_COUNT" "GIT_OBJECT_DIRECTORY" "GIT_DIR" "GIT_WORK_TREE"
                 "GIT_IMPLICIT_WORK_TREE" "GIT_GRAFT_FILE" "GIT_INDEX_FILE"
                 "GIT_NO_REPLACE_OBJECTS" "GIT_REPLACE_REF_BASE" "GIT_PREFIX"
                 "GIT_INTERNAL_SUPER_PREFIX" "GIT_SHALLOW_FILE" "GIT_COMMON_DIR"
                 "GIT_PROTOCOL")) env)
    (dolist (entry process-environment)
      (let ((equal (string-search "=" entry)))
        (when (and equal (not (member (substring entry 0 equal) local)))
          (push entry env))))
    (when (> version 0) (push (format "GIT_PROTOCOL=version=%d" version) env))
    (nreverse env)))

(defun ngit-transport--cstring-vector (strings)
  "Return (OWNER . ADDRESS) holding a C string pointer vector."
  (let ((bytes 0))
    (dolist (s strings)
      (setq bytes (+ bytes 1 (length (encode-coding-string s 'utf-8)))))
    (let* ((slots (1+ (length strings)))
           (owner (nl-ffi-memory-allocate (+ (* 8 slots) bytes)))
           (base (nl-ffi-memory-address owner))
           (pos (* 8 slots)) (i 0))
      (dolist (s strings)
        (let ((encoded (encode-coding-string s 'utf-8)))
          (ptr-write-u64 base (* 8 i) (+ base pos))
          (ptr-write-bytes (+ base pos) encoded)
          (ptr-write-u8 base (+ pos (length encoded)) 0)
          (setq pos (+ pos (length encoded) 1) i (1+ i))))
      (ptr-write-u64 base (* 8 i) 0)
      (cons owner base))))

(defun ngit-transport--pipe ()
  (let* ((owner (nl-ffi-memory-allocate 8))
         (addr (nl-ffi-memory-address owner))
         (rc (syscall-direct ngit-transport--sys-pipe addr 0 0 0 0 0)))
    (if (< rc 0)
        (progn (nl-ffi-memory-release owner)
               (ngit-transport--fail "fatal: pipe failed (errno %d)" (- rc)))
      (prog1 (cons (ptr-read-u32 addr 0) (ptr-read-u32 addr 4))
        (nl-ffi-memory-release owner)))))

(defun ngit-transport--spawn (argv env &optional cwd stdout-mode no-stdin fallback report-exec stderr-fd)
  "Spawn ARGV with ENV and return a transport connection.
When CWD is non-nil, change to it before exec.  STDOUT-MODE t makes file
descriptors 1 and 2 identical; `inherit' leaves fd 1 inherited. Numeric
STDOUT-MODE and STDERR-FD redirect the corresponding output descriptors.
NO-STDIN connects standard input to /dev/null, or keeps the inherited one
when it is `inherit'.  FALLBACK, when non-nil,
is exec'd after an ENOEXEC from ARGV (the hook shell-script fallback).
REPORT-EXEC adds a close-on-exec pipe used for exact hook diagnostics."
  (if (and (fboundp 'ngit-windows-p) (ngit-windows-p))
      (ngit-win-process-spawn argv env cwd stdout-mode no-stdin fallback)
  (let* ((input (and (not no-stdin) (ngit-transport--pipe)))
         (output (and (not stdout-mode) (ngit-transport--pipe)))
         (exec-error (and report-exec (ngit-transport--pipe)))
         (error-owner (and report-exec (nl-ffi-memory-allocate 4)))
         (error-address (and error-owner (nl-ffi-memory-address error-owner)))
         (av (ngit-transport--cstring-vector argv))
         (ev (ngit-transport--cstring-vector env))
         (cv (and cwd (ngit-transport--cstring-vector (list cwd))))
         (dv (and no-stdin (ngit-transport--cstring-vector '("/dev/null"))))
         (fv (and fallback (ngit-transport--cstring-vector fallback)))
         ;; Children spawned later must not inherit our ends of the pipes.
         ;; The child's ends are left alone: dup2 onto itself keeps the flag.
         (_ (dolist (fd (list (and input (cdr input)) (and output (car output))
                              (and exec-error (car exec-error))))
              (when fd
                (syscall-direct ngit-transport--sys-fcntl fd
                                ngit-transport--f-setfd
                                ngit-transport--fd-cloexec 0 0 0))))
         (pid (syscall-direct ngit-transport--sys-fork 0 0 0 0 0 0)))
    (when exec-error
      (syscall-direct ngit-transport--sys-fcntl (cdr exec-error)
                      ngit-transport--f-setfd ngit-transport--fd-cloexec 0 0 0))
    (cond
     ((= pid 0)
      (when ngit-native-interrupt-mask
        (syscall-direct 14 2 ngit-native-interrupt-mask 0 8 0 0))
      (when exec-error
        (syscall-direct ngit-transport--sys-close (car exec-error) 0 0 0 0 0))
      (when cv
        (let ((rc (syscall-direct ngit-transport--sys-chdir
                                  (ptr-read-u64 (cdr cv) 0) 0 0 0 0 0)))
          (when (< rc 0)
            (when exec-error
              (ptr-write-u32 error-address 0 (+ #x10000 (- rc)))
              (syscall-direct ngit-transport--sys-write (cdr exec-error)
                              error-address 4 0 0 0))
            (syscall-direct ngit-transport--sys-exit 127 0 0 0 0 0))))
      (cond
       ((eq no-stdin 'inherit))
       (no-stdin
          (let ((fd (syscall-direct ngit-transport--sys-open
                                    (ptr-read-u64 (cdr dv) 0) 0 0 0 0 0)))
            (when (< fd 0)
              (syscall-direct ngit-transport--sys-exit 127 0 0 0 0 0))
            (syscall-direct ngit-transport--sys-dup2 fd 0 0 0 0 0)
            (syscall-direct ngit-transport--sys-close fd 0 0 0 0 0)))
       (t (syscall-direct ngit-transport--sys-dup2 (car input) 0 0 0 0 0)))
      (when stderr-fd
        (syscall-direct ngit-transport--sys-dup2 stderr-fd 2 0 0 0 0))
      (cond
       ((integerp stdout-mode)
        (syscall-direct ngit-transport--sys-dup2 stdout-mode 1 0 0 0 0))
       ((eq stdout-mode t)
        (syscall-direct ngit-transport--sys-dup2 2 1 0 0 0 0))
       ((null stdout-mode)
        (syscall-direct ngit-transport--sys-dup2 (cdr output) 1 0 0 0 0)))
      (when input
        (syscall-direct ngit-transport--sys-close (cdr input) 0 0 0 0 0)
        (syscall-direct ngit-transport--sys-close (car input) 0 0 0 0 0))
      (when output
        (syscall-direct ngit-transport--sys-close (car output) 0 0 0 0 0)
        (syscall-direct ngit-transport--sys-close (cdr output) 0 0 0 0 0))
      (let ((rc (syscall-direct ngit-transport--sys-execve
                                (ptr-read-u64 (cdr av) 0) (cdr av) (cdr ev) 0 0 0)))
        (when (and (= rc -8) fv)
          (setq rc (syscall-direct ngit-transport--sys-execve
                                   (ptr-read-u64 (cdr fv) 0) (cdr fv) (cdr ev) 0 0 0)))
        (when exec-error
          (ptr-write-u32 error-address 0 (- rc))
          (syscall-direct ngit-transport--sys-write (cdr exec-error)
                          error-address 4 0 0 0)))
      (syscall-direct ngit-transport--sys-exit 127 0 0 0 0 0))
     ((< pid 0)
      (dolist (fd (append (and input (list (car input) (cdr input)))
                          (and output (list (car output) (cdr output)))
                          (and exec-error (list (car exec-error) (cdr exec-error)))))
        (syscall-direct ngit-transport--sys-close fd 0 0 0 0 0))
      (nl-ffi-memory-release (car av))
      (nl-ffi-memory-release (car ev))
      (when cv (nl-ffi-memory-release (car cv)))
      (when dv (nl-ffi-memory-release (car dv)))
      (when fv (nl-ffi-memory-release (car fv)))
      (when error-owner (nl-ffi-memory-release error-owner))
      (ngit-transport--fail "fatal: fork failed (errno %d)" (- pid)))
     (t
      (when input
        (syscall-direct ngit-transport--sys-close (car input) 0 0 0 0 0))
      (when output
        (syscall-direct ngit-transport--sys-close (cdr output) 0 0 0 0 0))
      (when exec-error
        (syscall-direct ngit-transport--sys-close (cdr exec-error) 0 0 0 0 0))
      (nl-ffi-memory-release (car av))
      (nl-ffi-memory-release (car ev))
      (when cv (nl-ffi-memory-release (car cv)))
      (when dv (nl-ffi-memory-release (car dv)))
      (when fv (nl-ffi-memory-release (car fv)))
      (when error-owner (nl-ffi-memory-release error-owner))
      (if exec-error
          (vector ngit-transport--tag pid (if input (cdr input) -1)
                  (if output (car output) -1) nil nil (car exec-error) nil)
        (vector ngit-transport--tag pid (if input (cdr input) -1)
                (if output (car output) -1) nil nil)))))))

(defun ngit-transport--exec-error (conn)
  "Read and close CONN's close-on-exec error pipe."
  (when (and (not (and (fboundp 'ngit-win-process-p) (ngit-win-process-p conn)))
             (> (length conn) 6))
    (let* ((fd (aref conn 6))
           (owner (nl-ffi-memory-allocate 4))
           (address (nl-ffi-memory-address owner))
           (got -4))
      (while (= got -4)
        (setq got (syscall-direct ngit-transport--sys-read fd address 4 0 0 0)))
      (syscall-direct ngit-transport--sys-close fd 0 0 0 0 0)
      (aset conn 6 -1)
      (prog1 (and (= got 4) (ptr-read-u32 address 0))
        (nl-ffi-memory-release owner)))))

(defun ngit-transport--spawn-log (argv env cwd log)
  "Run ARGV in CWD with ENV and redirect both outputs to LOG."
  (ngit-transport--spawn
   (append (list "/bin/sh" "-c" "out=$1; shift; exec \"$@\" >\"$out\" 2>&1"
                 "ngit-child" log)
           argv)
   env cwd 'inherit t))

(defun ngit-transport--errno-string (number)
  (or (cdr (assq number '((2 . "No such file or directory")
                           (5 . "Input/output error")
                           (8 . "Exec format error")
                           (13 . "Permission denied")
                           (20 . "Not a directory")
                           (21 . "Is a directory")
                           (22 . "Invalid argument")
                           (98 . "Address already in use")
                           (99 . "Cannot assign requested address")
                           (101 . "Network is unreachable")
                           (110 . "Connection timed out")
                           (111 . "Connection refused")
                           (113 . "No route to host"))))
      (format "errno %d" number)))

(defun ngit-transport-run-command (argv env cwd input &optional fallback inherit-stdout redirects)
  "Run ARGV synchronously for a hook and return its numeric exit status.
ENV is a complete exec environment, CWD is the hook working directory,
and INPUT is a string or nil.  Nil uses /dev/null; a string, including an
empty one, is written to a pipe.  Hook stdout normally uses fd 2; when
INHERIT-STDOUT is non-nil it retains fd 1, as Git's pre-push runner does.
REDIRECTS optionally supplies (STDOUT-FD STDERR-FD PROGRAM-NAME). In
that mode an exec failure returns nil after reporting its diagnostic."
  (let* ((conn (ngit-transport--spawn argv env cwd
                                      (if redirects (car redirects)
                                        (if inherit-stdout 'inherit t))
                                      (null input) fallback t (nth 1 redirects)))
         (exec-error (ngit-transport--exec-error conn)))
    (unwind-protect
        (condition-case err
            (if exec-error
            (progn
              (ngit-native-write-stderr
               (if (>= exec-error #x10000)
                   (format "fatal: cannot chdir to '%s': %s\n" cwd
                           (ngit-transport--errno-string (- exec-error #x10000)))
                 (format "fatal: cannot exec '%s': %s\n" (or (nth 2 redirects) (car argv))
                         (ngit-transport--errno-string exec-error))))
              (ngit-transport-finish-write conn)
              (ngit-transport-close conn)
              (unless redirects 1))
          (progn
          (when input
            (condition-case err
                (ngit-transport-write conn input)
              ;; A hook is allowed to exit without consuming all pre-push
              ;; input.  Linux reports that as EPIPE after SIGPIPE is ignored
              ;; by the host runtime.
              (ngit-native-interrupt (signal (car err) (cdr err)))
              (error
               (unless (string-search "errno 32" (error-message-string err))
                 (signal (car err) (cdr err))))))
          (ngit-transport-finish-write conn)
          (let ((status (ngit-transport-close conn)))
            (when (and (> (length conn) 7) (aref conn 7)
                       (not (memq (aref conn 7) '(2 3 13))))
              (ngit-native-write-stderr
               (format "error: %s died of signal %d\n" (car argv) (aref conn 7))))
            status)))
          (ngit-native-interrupt
           (let ((ngit-native-interrupt-fd nil))
             (ngit-transport-abort conn))
           (signal (car err) (cdr err))))
      (ngit-transport-finish-write conn)
      (if (and (fboundp 'ngit-win-process-p) (ngit-win-process-p conn))
          (unless (aref conn 4) (ngit-win-process-close conn t))
        (when (>= (aref conn 3) 0)
          (ngit-native-fd-close (aref conn 3))
          (aset conn 3 -1))))))

(defun ngit-transport-check-allowed (repo type)
  "Refuse the protocol TYPE when the settings do, as transport_check_allowed."
  (let ((allowed (getenv "GIT_ALLOW_PROTOCOL")))
    (unless
        (if allowed
            (member type (split-string allowed ":"))
          (let ((value (or (ngit-config-get repo (concat "protocol." type ".allow"))
                           (ngit-config-get repo "protocol.allow")
                           (cond ((member type '("http" "https" "git" "ssh")) "always")
                                 ((equal type "ext") "never")
                                 (t "user")))))
            (pcase (and (stringp value) (downcase value))
              ("always" t)
              ("never" nil)
              ("user" (let ((from (getenv "GIT_PROTOCOL_FROM_USER")))
                        (or (null from) (ngit--config-boolean-value from "GIT_PROTOCOL_FROM_USER"))))
              (_ (ngit-transport--fail "fatal: unknown value for config 'protocol.%s.allow': %s"
                                       type value)))))
      (ngit-transport--fail "fatal: transport '%s' not allowed" type))))

(defun ngit-transport--protocol (url)
  "Return the protocol name that URL is checked under."
  (cond ((string-match "\\`\\([A-Za-z][A-Za-z0-9+.-]*\\)://" url) (match-string 1 url))
        ((memq (car (ngit-transport--parse-url url)) '(ssh ext fd))
         (symbol-name (car (ngit-transport--parse-url url))))
        (t "file")))

(declare-function ngit-remote-ext-open "ngit-remote-ext" (template service environment &optional on-failure))
(declare-function ngit-tr--connection-failed "ngit-transport" ())
(declare-function ngit-remote-fd-open "ngit-remote-fd" (url))

(defun ngit-transport-open (repo url service)
  "Open URL for SERVICE and return a binary transport connection."
  (unless (member service '("git-upload-pack" "git-receive-pack"))
    (ngit-transport--fail "fatal: unsupported Git service: %s" service))
  (let ((conn
         (if (string-match-p "\\`https?://" url)
             (progn
               (when (eq ngit-transport--address-family 6)
                 (ngit-transport--fail "fatal: IPv6 HTTP transport is unsupported"))
               (require 'ngit-transport-http)
               (ngit-http-open repo url service))
           (let ((parsed (ngit-transport--parse-url url))
                 (version (ngit-transport-protocol-version repo service)))
             (pcase (car parsed)
               ('git
                (require 'ngit-transport-git)
                (ngit-git-transport-open parsed service version))
               ('ext
                (require 'ngit-remote-ext)
                (let ((protocol (getenv "GIT_PROTOCOL"))
                      (process-environment (ngit-transport--env 0)))
                  (setenv "GIT_PROTOCOL" protocol)
                  (ngit-remote-ext-open (cadr parsed) service process-environment
                                        #'ngit-tr--connection-failed)))
               ('fd
                (require 'ngit-remote-fd)
                (ngit-remote-fd-open (cadr parsed)))
               (_
                (let ((argv
                       (if (eq (car parsed) 'ssh)
                           (ngit-transport--ssh-command repo (cdr parsed) service version)
                         (let* ((environment (getenv "GIT_WORK_TREE"))
                                (worktree
                                 (and repo
                                      (or (and environment (not (string= environment ""))
                                               (expand-file-name environment))
                                          (ngit--hook-worktree repo))))
                                (root (and worktree (file-name-as-directory (file-truename worktree))))
                                (cwd (file-name-as-directory (file-truename default-directory))))
                           ;; setup.c changes to the worktree only from inside it.
                           ;; Keep that URL base local to this transport connection.
                           (list service (expand-file-name (cadr parsed)
                                                           (if (and root (string-prefix-p root cwd))
                                                               root default-directory)))))))
                  (setcar argv (ngit-transport--executable (car argv)))
                  (ngit-transport--spawn argv (ngit-transport--env version)))))))))
    ;; Slots 6 and 7 belong to HTTP / subprocess status; 8 holds v2 caps.
    (vconcat conn (make-vector (max 0 (- 9 (length conn))) nil))))

(defun ngit-transport-write (conn bytes)
  "Write all of unibyte string BYTES to CONN."
  (unless (and (ngit-transport--conn-p conn) (stringp bytes))
    (signal 'wrong-type-argument (list 'ngit-transport-write conn bytes)))
  (when (and (fboundp 'ngit-http-p) (ngit-http-p conn))
    (ngit-http-before-write conn bytes))
  (if (and (fboundp 'ngit-win-process-p) (ngit-win-process-p conn))
      (ngit-win-process-write conn bytes)
  (let* ((n (string-bytes bytes))
         (owner (nl-ffi-memory-allocate (max 1 n)))
         (addr (nl-ffi-memory-address owner)) (done 0))
    (unwind-protect
        (progn
          (ptr-write-bytes addr bytes)
          (while (< done n)
            (ngit-native-check-interrupt (aref conn 2) 4 -1)
            (let ((rc (ngit-native-fd-write (aref conn 2) (+ addr done)
                                            (if ngit-native-interrupt-fd (min 4096 (- n done))
                                              (- n done)))))
              (cond ((= rc -4))
                    ((< rc 0)
                (ngit-transport--fail "fatal: transport write failed (errno %d)" (- rc)))
                    (t (setq done (+ done rc))))))
          done)
      (nl-ffi-memory-release owner)))))

(defvar ngit-transport-read-timeout nil)
(define-error 'ngit-transport-read-timed-out "Transport read timed out")

(defun ngit-transport-read (conn count &optional allow-truncated-eof)
  "Read exactly COUNT bytes from CONN, or nil at clean EOF.
An EOF after a partial result signals an error unless ALLOW-TRUNCATED-EOF."
  (unless (and (ngit-transport--conn-p conn) (integerp count) (>= count 0))
    (signal 'wrong-type-argument (list 'ngit-transport-read conn count)))
  (when (and (fboundp 'ngit-http-p) (ngit-http-p conn)) (ngit-http-ready conn))
  (if (and (fboundp 'ngit-win-process-p) (ngit-win-process-p conn))
      (ngit-win-process-read conn count)
  (if (= count 0) ""
    (if (aref conn 5) nil
      (let* ((owner (nl-ffi-memory-allocate count))
             (addr (nl-ffi-memory-address owner)) (done 0) (eof nil))
        (unwind-protect
            (progn
              (while (and (< done count) (not eof))
                (let ((rc (ngit-native-fd-read (aref conn 3) (+ addr done) (- count done))))
                  (cond ((< rc 0)
                         (cond
                          ((= rc -4) nil)
                          ((and (= rc -11) ngit-transport-read-timeout)
                           (signal 'ngit-transport-read-timed-out nil))
                          ((and (= rc -104) (boundp 'ngit-tr--shallow-exclude)
                                ngit-tr--shallow-exclude)
                           (ngit-transport--fail "fatal: read error: Connection reset by peer"))
                          (t (ngit-transport--fail "fatal: transport read failed (errno %d)" (- rc)))))
                        ((= rc 0) (setq eof t) (aset conn 5 t))
                        (t (setq done (+ done rc))))))
              (cond ((= done count) (ptr-read-bytes addr count))
                    ((or (= done 0) allow-truncated-eof) nil)
                    (t (ngit-transport--fail
                        "fatal: unexpected EOF in Git transport (%d of %d bytes)"
                        done count))))
          (nl-ffi-memory-release owner)))))))

(defun ngit-transport-send-file (conn path &optional wrap chunk-size)
  "Stream PATH to CONN in chunks of at most CHUNK-SIZE bytes.
If WRAP is supplied, apply it to each chunk before writing."
  (let ((size (ngit-native-file-size path)) (offset 0) (chunk (or chunk-size (* 64 1024))))
    (while (< offset size)
      (let ((bytes (ngit-native-read-bytes path offset (min chunk (- size offset)))))
        (ngit-transport-write conn (if wrap (funcall wrap bytes) bytes))
        (setq offset (+ offset (length bytes)))))
    offset))

(defun ngit-transport-copy (conn fd count)
  "Copy exactly COUNT bytes from CONN to FD without Lisp payload strings."
  (when (and (fboundp 'ngit-http-p) (ngit-http-p conn)) (ngit-http-ready conn))
  (if (and (fboundp 'ngit-win-process-p) (ngit-win-process-p conn))
      (let ((left count) (memory (ngit-map-anon 65536)))
        (unwind-protect
            (progn
              (while (> left 0)
                (let* ((size (min left 65536))
                       (bytes (ngit-win-process-read conn size)) (done 0))
                  (unless bytes (ngit-transport--fail "fatal: early EOF in pack stream"))
                  (ptr-write-bytes memory bytes)
                  (while (< done size)
                    (let ((written (ngit-native-fd-write fd (+ memory done) (- size done))))
                      (when (<= written 0) (ngit-transport--fail "fatal: cannot write received pack"))
                      (setq done (+ done written))))
                  (setq left (- left size))))
              count)
          (ngit-win-free memory)))
  (let* ((owner (ngit-native--buffer 0 (max 1 (min count 65536))))
         (address (nl-ffi-memory-address owner)) (left count))
    (while (> left 0)
      (let ((got -4))
        (while (= got -4)
          (setq got (ngit-native-fd-read (aref conn 3) address (min left 65536))))
        (when (<= got 0) (ngit-transport--fail "fatal: early EOF in pack stream"))
        (let ((done 0))
          (while (< done got)
            (let ((written (ngit-native-fd-write fd (+ address done) (- got done))))
              (cond ((= written -4))
                    ((<= written 0) (ngit-transport--fail "fatal: cannot write received pack"))
                    (t (setq done (+ done written)))))))
        (setq left (- left got))))
    count)))

(defun ngit-transport-finish-write (conn)
  "Close CONN's input side."
  (unless (ngit-transport--conn-p conn)
    (signal 'wrong-type-argument (list 'ngit-transport-finish-write conn)))
  (if (and (> (length conn) 10) (eq (aref conn 10) 'socket))
      (when (>= (aref conn 2) 0)
        (syscall-direct 48 (aref conn 2) 1 0 0 0 0)
        (aset conn 2 -1))
  (if (and (fboundp 'ngit-win-process-p) (ngit-win-process-p conn))
      (ngit-win-process-finish-write conn)
  (when (and (not (and (fboundp 'ngit-http-p) (ngit-http-p conn)))
             (>= (aref conn 2) 0))
    (ngit-native-fd-close (aref conn 2))
    (aset conn 2 -1)))
  nil))

(defun ngit-transport--wait (conn options)
  (ngit-native--with-memory (owner 4)
    (let* ((addr (nl-ffi-memory-address owner))
           (interruptible (and ngit-native-interrupt-fd (= options 0)))
           (options (if interruptible 1 options))
           (rc -4))
      (while (or (= rc -4) (and interruptible (= rc 0)))
        (when (= rc 0) (ngit-native-check-interrupt nil nil 25))
        (setq rc (syscall-direct ngit-transport--sys-wait4
                                (aref conn 1) addr options 0 0 0)))
      (and (> rc 0) (ptr-read-u32 addr 0)))))

(defun ngit-transport--status (raw)
  (if (= (logand raw #x7f) 0)
      (logand (ash raw -8) #xff)
    (+ 128 (logand raw #x7f))))

(defun ngit-transport-close (conn)
  "Close CONN, let the server finish its work, reap it and return status."
  (unless (ngit-transport--conn-p conn)
    (signal 'wrong-type-argument (list 'ngit-transport-close conn)))
  (if (and (> (length conn) 10) (memq (aref conn 10) '(socket fd)))
      (or (aref conn 4)
          (progn
            (ngit-transport-finish-write conn)
            (when (>= (aref conn 3) 0)
              (ngit-native-fd-close (aref conn 3))
              (aset conn 3 -1))
            (aset conn 4 0)))
  (if (and (fboundp 'ngit-win-process-p) (ngit-win-process-p conn))
      (ngit-win-process-close conn)
  (if (and (fboundp 'ngit-http-p) (ngit-http-p conn)) (ngit-http-close conn)
    (or (aref conn 4)
      (progn
        (ngit-transport-finish-write conn)
        (when (>= (aref conn 3) 0)
          (ngit-native-fd-close (aref conn 3))
          (aset conn 3 -1))
        (let ((raw (ngit-transport--wait conn 0)))
          (when (and (> (length conn) 7) (/= (logand raw #x7f) 0))
            (aset conn 7 (logand raw #x7f)))
          (aset conn 4 (ngit-transport--status raw)))))))))

(defun ngit-transport--parallel-clients (tasks jobs start finish)
  "Run at most JOBS logged clients. Call FINISH with status and log in task order.
START receives a task and a log path and returns a pipe-free connection or status."
  (let ((directory (make-temp-file "ngit-fetch-" t))
        (serial 0) active ordered)
    (unwind-protect
        (while (or tasks ordered)
          (while (and tasks (< (length active) jobs))
            (let* ((task (pop tasks))
                   (log (expand-file-name (number-to-string serial) directory))
                   (conn (funcall start task log))
                   (entry (vector task log (and (vectorp conn) conn)
                                  (and (integerp conn) conn))))
              (setq serial (1+ serial))
              (when (vectorp conn) (push entry active))
              (setq ordered (nconc ordered (list entry)))))
          (dolist (entry active)
            (let* ((conn (aref entry 2)) (raw (ngit-transport--wait conn 1)))
              (when raw
                (aset entry 3 (ngit-transport--status raw))
                (setq active (delq entry active)))))
          (while (and ordered (aref (car ordered) 3))
            (let ((entry (pop ordered)))
              (funcall finish (aref entry 0) (aref entry 3)
                       (and (file-exists-p (aref entry 1)) (ngit--read-file (aref entry 1))))))
          (when (and active (or (null tasks) (>= (length active) jobs)))
            (ngit-native-check-interrupt nil nil 10)))
      (dolist (entry active)
        (ngit-transport-abort (aref entry 2)))
      (ngit-delete-directory directory t))))

(defun ngit-transport-tty-p ()
  "Return non-nil when stderr is attached to a terminal."
  (and (fboundp 'file-tty-p) (file-tty-p "/dev/stderr")))

(defun ngit-transport-abort (conn)
  "Terminate a rejected transport before closing its pipes, as Git does."
  (if (and (> (length conn) 10) (eq (aref conn 10) 'socket))
      (ngit-transport-close conn)
  (if (and (fboundp 'ngit-win-process-p) (ngit-win-process-p conn))
      (ngit-win-process-close conn t)
    (progn
  (unless (aref conn 4)
    (syscall-direct ngit-transport--sys-kill (aref conn 1)
                    ngit-transport--sigterm 0 0 0 0))
  (ngit-transport-close conn)))))

(defvar ngit-transport-junk-fd nil
  "Pipe that tells the supervising process what an interrupted clone leaves.")

(defun ngit-transport-junk (state &rest directories)
  "Record STATE for the case that this process is killed.
STATE `remove' names DIRECTORIES, a list of (PATH . EXISTED), before they are
created; `checkout' says that only the checkout is missing; `none' ends it."
  (when ngit-transport-junk-fd
    (let ((bytes (encode-coding-string
                  (concat (symbol-name state) "\0"
                          (mapconcat (lambda (entry)
                                       (concat (if (cdr entry) "1" "0") (car entry) "\0"))
                                     directories "")
                          "\0")
                  'utf-8)))
      (ngit-native--with-memory (buffer (length bytes))
        (let ((address (nl-ffi-memory-address buffer)))
          (ngit-native--write-bytes address bytes)
          (unless (= (length bytes)
                     (ngit-native-fd-write ngit-transport-junk-fd address (length bytes)))
            (error "fatal: cannot report the clone state")))))))

;; `push' to a local repository runs our own receive-pack.  Starting it costs
;; another startup, so the process forks right after loading, before it has
;; read any configuration or repository: the child is then as fresh as a new
;; process.  It waits for the directory, the path and the environment that the
;; exec would have given it, followed by the Git protocol on the same pipe.

(declare-function ngit-main "ngit-cli" (args))

(defvar ngit-transport--forked nil
  "Connection to the waiting receive-pack child, or nil.")

(defun ngit-transport-fork-prepare (args)
  "Fork the waiting child when ARGS name a push that may use it."
  (while (and args (string-prefix-p "-" (car args)))
    (when (member (car args) '("-C" "-c" "--git-dir" "--work-tree" "--namespace"))
      (setq args (cdr args)))
    (setq args (cdr args)))
  (when (and (equal (car args) "push")
             (eq system-type 'gnu/linux)
             ;; The memory guard supervises a new process.
             (not (getenv "NGIT_MEMORY_BUDGET_MIB")))
    (let ((input (ngit-transport--pipe))
          (output (ngit-transport--pipe)))
      (if (< (min (car input) (cdr input) (car output) (cdr output)) 3)
          (dolist (fd (list (car input) (cdr input) (car output) (cdr output)))
            (syscall-direct ngit-transport--sys-close fd 0 0 0 0 0))
        (dolist (fd (list (cdr input) (car output)))
          (syscall-direct ngit-transport--sys-fcntl fd ngit-transport--f-setfd
                          ngit-transport--fd-cloexec 0 0 0))
        (let ((pid (syscall-direct ngit-transport--sys-fork 0 0 0 0 0 0)))
          (when (= pid 0)
            (syscall-direct ngit-transport--sys-close (cdr input) 0 0 0 0 0)
            (syscall-direct ngit-transport--sys-close (car output) 0 0 0 0 0)
            (ngit-transport--fork-child (car input) (cdr output)))
          (syscall-direct ngit-transport--sys-close (car input) 0 0 0 0 0)
          (syscall-direct ngit-transport--sys-close (cdr output) 0 0 0 0 0)
          (if (< pid 0)
              (progn
                (syscall-direct ngit-transport--sys-close (cdr input) 0 0 0 0 0)
                (syscall-direct ngit-transport--sys-close (car output) 0 0 0 0 0))
            (setq ngit-transport--forked
                  (vector ngit-transport--tag pid (cdr input) (car output)
                          nil nil))))))))

(defun ngit-transport--fork-read (fd count)
  "Read exactly COUNT bytes from FD, or end this child quietly."
  (ngit-native--with-memory (owner (max 1 count))
    (let ((address (nl-ffi-memory-address owner)) (done 0))
      (while (< done count)
        (let ((rc (syscall-direct ngit-transport--sys-read fd (+ address done)
                                  (- count done) 0 0 0)))
          (cond ((> rc 0) (setq done (+ done rc)))
                ((/= rc -4) (syscall-direct 231 0 0 0 0 0 0)))))
      (ptr-read-bytes address count))))

(defun ngit-transport--fork-string (bytes)
  "Decode the file name BYTES as an argument: one that is not UTF-8 stays."
  (let ((string (decode-coding-string bytes 'utf-8)))
    (if (seq-some (lambda (char) (>= char #x3fff80)) string) bytes string)))

(defun ngit-transport--fork-child (in out)
  "Become receive-pack on descriptors IN and OUT once asked to."
  ;; Only definitions are loaded here, while the parent goes on.
  (require 'ngit-receive-pack)
  (require 'ngit-pack-server)
  (require 'ngit-native-codec-stream)
  (require 'ngit-transport-fetch-atomic)
  (let* ((size (string-to-number (ngit-transport--fork-read in 10)))
         (fields (split-string (ngit-transport--fork-read in size) "\0"))
         (directory (ngit-transport--fork-string (car fields)))
         (path (ngit-transport--fork-string (cadr fields)))
         (cv (ngit-transport--cstring-vector (list directory))))
    (syscall-direct ngit-transport--sys-dup2 in 0 0 0 0 0)
    (syscall-direct ngit-transport--sys-dup2 out 1 0 0 0 0)
    (syscall-direct ngit-transport--sys-close in 0 0 0 0 0)
    (syscall-direct ngit-transport--sys-close out 0 0 0 0 0)
    (when (< (syscall-direct ngit-transport--sys-chdir
                             (ptr-read-u64 (cdr cv) 0) 0 0 0 0 0)
             0)
      (syscall-direct 231 127 0 0 0 0 0))
    (setq process-environment
          (mapcar (lambda (entry) (decode-coding-string entry 'utf-8)) (cddr fields))
          default-directory (file-name-as-directory (file-truename directory)))
    (set-default 'default-directory default-directory)
    (setcdr command-line-args
            (list "--" "--@" "@receive-pack" (concat "@" path)))
    (random t)
    (ngit-native-read-environment)
    (kill-emacs (ngit-main (list "receive-pack" path)))))

(defun ngit-transport-fork-connect (directory path env)
  "Start the waiting child in DIRECTORY on PATH with ENV; return it, or nil."
  (let ((conn ngit-transport--forked))
    (when conn
      (setq ngit-transport--forked nil)
      ;; Encode each string alone, as an exec does: joining first would turn
      ;; the raw bytes of a name that is not UTF-8 into characters.
      (let ((bytes (mapconcat (lambda (string) (encode-coding-string string 'utf-8))
                              (cons directory (cons path env)) "\0")))
        (ngit-transport-write conn (format "%010d" (length bytes)))
        (ngit-transport-write conn bytes))
      conn)))

(defun ngit-transport-fork-discard ()
  "End the child that no connection used."
  (when ngit-transport--forked
    ;; It has only loaded definitions, so there is nothing to wait for.
    (syscall-direct ngit-transport--sys-kill (aref ngit-transport--forked 1)
                    9 0 0 0 0)
    (ngit-transport-close ngit-transport--forked)
    (setq ngit-transport--forked nil)))

(provide 'ngit-transport-process)

;;; ngit-transport-process.el ends here
