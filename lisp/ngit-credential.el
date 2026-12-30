;;; ngit-credential.el --- bounded credential exchange -*- lexical-binding: t; -*-

;;; Commentary:
;; Configured helpers are trusted executable code, not a sandbox.  Secrets
;; travel only on a private pipe; helper diagnostics are deliberately discarded.
;; Linux x86_64 syscall numbers match the existing transport substrate.

;;; Code:
(require 'ngit-transport-process)
(declare-function ngit-credential-prompt-fill "ngit-credential-prompt" (context))

(define-error 'ngit-credential-askpass-error "Askpass exited unsuccessfully")
(define-error 'ngit-credential-error "fatal: credential helper failed safely")

(defun ngit-credential--fail ()
  (signal 'ngit-credential-error nil))

(defun ngit-credential--askpass-error (reason)
  (signal 'ngit-credential-askpass-error (list reason)))

(defun ngit-credential--safe (value)
  (unless (and (stringp value) (<= (length value) 65535)
               (not (string-match-p "[\r\n\0]" value)))
    (ngit-credential--fail))
  value)

(defun ngit-credential--clock (memory)
  (if (and (fboundp 'ngit-windows-p) (ngit-windows-p))
      (ngit-win-call "kernel32.dll" "GetTickCount64")
  (let ((p (nl-ffi-memory-address memory)))
    (unless (= 0 (syscall-direct 228 1 p 0 0 0 0))
      (ngit-credential--fail))
    (+ (* 1000 (ptr-read-u64 p 0)) (/ (ptr-read-u64 p 8) 1000000)))))

(defun ngit-credential--windows-exchange (command input deadline &optional require-success)
  "Exchange bounded secret bytes with an owned native Windows process job."
  (let ((conn nil) (complete nil) (environment nil)
        (controls '("GIT_TERMINAL_PROMPT" "GIT_ASKPASS" "SSH_ASKPASS" "GCM_INTERACTIVE"))
        (bytes (encode-coding-string input 'utf-8)))
    (unwind-protect
        (progn
          (when (> (length bytes) 262144) (ngit-credential--fail))
          (let ((now (ngit-win-call "kernel32.dll" "GetTickCount64")))
            (when (>= now deadline) (ngit-credential--fail))
            (setq deadline (min deadline (+ now 10000))))
          (dolist (entry process-environment)
            (unless (member (upcase (car (split-string entry "="))) controls)
              (push entry environment)))
          (setq environment (append '("GIT_TERMINAL_PROMPT=0" "GIT_ASKPASS="
                                      "SSH_ASKPASS=" "GCM_INTERACTIVE=never") environment)
                conn (vconcat (ngit-win-process-spawn
                               (if (stringp command) (ngit-win-process-shell command) command) environment nil nil nil nil t t)
                              (vector 262144)))
          (ngit-win-process-write conn bytes deadline)
          (ngit-win-process-finish-write conn)
          (while (not complete)
            (when (>= (ngit-win-call "kernel32.dll" "GetTickCount64") deadline)
              (ngit-credential--fail))
            (ngit-win-process--drain conn)
            (let ((wait (ngit-win-call "kernel32.dll" "WaitForSingleObject" (aref conn 1) 0)))
              (cond ((= wait 0)
                     (ngit-win-process--drain conn)
                     (setq complete t))
                    ((/= wait 258) (ngit-credential--fail))))
            (unless complete (ngit-win-call "kernel32.dll" "Sleep" 10)))
          (when require-success
            (let ((status (nl-ffi-memory-allocate 4)))
              (unwind-protect
                  (unless (and (/= 0 (ngit-win-call "kernel32.dll" "GetExitCodeProcess"
                                                    (aref conn 1) (nl-ffi-memory-address status)))
                               (= 0 (ptr-read-u32 (nl-ffi-memory-address status) 0)))
                    (ngit-credential--fail))
                (nl-ffi-memory-release status))))
          (or (aref conn 11) ""))
      (when conn (ngit-win-process-close conn (not complete))))))

(defun ngit-credential--exchange (command input deadline &optional require-success)
  "Exchange bounded INPUT with COMMAND and return stdout, irrespective of status.
Kill only this invocation's owned process group, including pipe descendants."
  (require 'ngit-exec-path)
  (ngit-exec-path-setup)
  (if (and (fboundp 'ngit-windows-p) (ngit-windows-p))
      (condition-case nil
          (ngit-credential--windows-exchange command input deadline require-success)
        (error (ngit-credential--fail)))
  (let* ((in (ngit-transport--pipe)) (out (ngit-transport--pipe))
         (shell-command (stringp command))
         ;; A trusted !helper may itself contain a literal credential. Put the
         ;; shell source in its private environment rather than its argv.
         (av (ngit-transport--cstring-vector
              (if shell-command
                  '("/bin/sh" "-c"
                    "ngit_helper_source=$NGIT_HELPER_SOURCE; unset NGIT_HELPER_SOURCE; eval \"$ngit_helper_source\"")
                command)))
         (environment nil)
         (controls '("GIT_TERMINAL_PROMPT" "GIT_ASKPASS" "SSH_ASKPASS" "GCM_INTERACTIVE"
                     "NGIT_HELPER_SOURCE"))
         (ev nil) (dv (ngit-transport--cstring-vector '("/dev/null")))
         (clock (nl-ffi-memory-allocate 16))
         (pause (nl-ffi-memory-allocate 16))
         (status (nl-ffi-memory-allocate 4))
         (buffer (nl-ffi-memory-allocate 8192))
         (bytes (encode-coding-string input 'utf-8))
         (data (nl-ffi-memory-allocate (max 1 (length bytes))))
         (written 0) (total 0) chunks pid reaped eof)
    (unwind-protect
        (progn
          (when (> (length bytes) 262144) (ngit-credential--fail))
          (dolist (entry process-environment)
            (unless (member (car (split-string entry "=")) controls)
              (push entry environment)))
          (when shell-command (push (concat "NGIT_HELPER_SOURCE=" command) environment))
          (setq ev (ngit-transport--cstring-vector
                    (append '("GIT_TERMINAL_PROMPT=0" "GIT_ASKPASS=/bin/false"
                              "SSH_ASKPASS=/bin/false" "GCM_INTERACTIVE=never") environment)))
          (ptr-write-bytes (nl-ffi-memory-address data) bytes)
          (ptr-write-u64 (nl-ffi-memory-address pause) 0 0)
          (ptr-write-u64 (nl-ffi-memory-address pause) 8 10000000)
          (let ((now (ngit-credential--clock clock)))
            (when (>= now deadline) (ngit-credential--fail))
            (setq deadline (min deadline (+ 10000 now))))
          (setq pid (syscall-direct 57 0 0 0 0 0 0))
          (cond
           ((= pid 0)
            (syscall-direct 109 0 0 0 0 0 0)
            (syscall-direct 33 (car in) 0 0 0 0 0)
            (syscall-direct 33 (cdr out) 1 0 0 0 0)
            (let ((fd (syscall-direct 2 (ptr-read-u64 (cdr dv) 0) 1 0 0 0 0)))
              (when (< fd 0) (syscall-direct 60 127 0 0 0 0 0))
              (syscall-direct 33 fd 2 0 0 0 0))
            ;; Do not inherit a parent network connection or HTTP spool.
            (unless (= 0 (syscall-direct 436 3 #xffffffff 0 0 0 0))
              (syscall-direct 60 127 0 0 0 0 0))
            (syscall-direct 59 (ptr-read-u64 (cdr av) 0) (cdr av) (cdr ev) 0 0 0)
            (syscall-direct 60 127 0 0 0 0 0))
           ((< pid 0) (ngit-credential--fail)))
          (syscall-direct 109 pid pid 0 0 0 0)
          (syscall-direct 3 (car in) 0 0 0 0 0) (setcar in -1)
          (syscall-direct 3 (cdr out) 0 0 0 0 0) (setcdr out -1)
          (dolist (fd (list (cdr in) (car out)))
            (unless (= 0 (syscall-direct 72 fd 4 2048 0 0 0))
              (ngit-credential--fail)))
          (while (not (and eof reaped))
            (when (>= (ngit-credential--clock clock) deadline) (ngit-credential--fail))
            (when (>= (cdr in) 0)
              (if (= written (length bytes))
                  (progn (syscall-direct 3 (cdr in) 0 0 0 0 0) (setcdr in -1))
                (let ((n (syscall-direct 1 (cdr in) (+ (nl-ffi-memory-address data) written)
                                         (min 8192 (- (length bytes) written)) 0 0 0)))
                  (cond ((> n 0) (setq written (+ written n)))
                        ((= n -32) (syscall-direct 3 (cdr in) 0 0 0 0 0) (setcdr in -1))
                        ((not (memq n '(0 -4 -11))) (ngit-credential--fail))))))
            (unless eof
              (let ((n (syscall-direct 0 (car out) (nl-ffi-memory-address buffer) 8192 0 0 0)))
                (cond ((> n 0)
                       (setq total (+ total n))
                       (when (> total 262144) (ngit-credential--fail))
                       (push (ptr-read-bytes (nl-ffi-memory-address buffer) n) chunks))
                      ((= n 0) (setq eof t))
                      ((not (memq n '(-4 -11))) (ngit-credential--fail)))))
            (unless reaped
              (let ((n (syscall-direct 61 pid (nl-ffi-memory-address status) 1 0 0 0)))
                (cond ((= n pid) (setq reaped t))
                      ((not (memq n '(0 -4))) (ngit-credential--fail)))))
            (unless (and eof reaped)
              (syscall-direct 35 (nl-ffi-memory-address pause) 0 0 0 0 0)))
          (when (and require-success (/= 0 (ptr-read-u32 (nl-ffi-memory-address status) 0)))
            (ngit-credential--askpass-error
             (if (= (ptr-read-u32 (nl-ffi-memory-address status) 0) (* 127 256))
                 'missing 'failed)))
          (apply #'concat (nreverse chunks)))
      (when (and pid (> pid 0))
        (syscall-direct 62 (- pid) 9 0 0 0 0)
        (unless reaped
          (syscall-direct 62 pid 9 0 0 0 0)
          (syscall-direct 61 pid (nl-ffi-memory-address status) 0 0 0 0)))
      (dolist (fd (list (car in) (cdr in) (car out) (cdr out)))
        (when (>= fd 0) (syscall-direct 3 fd 0 0 0 0 0)))
      (dolist (owner (list (car av) (car ev) (car dv) clock pause status buffer data))
        (when owner (nl-ffi-memory-release owner)))))))

(defun ngit-credential--decode (value)
  (let ((pos 0) (parts nil))
    (while (< pos (length value))
      (if (= (aref value pos) ?%)
          (if (and (< (+ pos 2) (length value))
                   (ngit-transport--hex (aref value (1+ pos)))
                   (ngit-transport--hex (aref value (+ pos 2))))
              (progn
                (push (unibyte-string
                       (+ (* 16 (ngit-transport--hex (aref value (1+ pos))))
                          (ngit-transport--hex (aref value (+ pos 2))))) parts)
                (setq pos (+ pos 3)))
            (ngit-credential--fail))
        (push (encode-coding-string (char-to-string (aref value pos)) 'utf-8) parts)
        (setq pos (1+ pos))))
    (ngit-credential--safe
     (decode-coding-string (apply #'concat (nreverse parts)) 'utf-8))))

(defun ngit-credential--url (url)
  "Parse URL without exposing secret text in a diagnostic."
  (ngit-credential--safe url)
  (unless (string-match "\\`\\([A-Za-z][A-Za-z0-9+.-]*\\)://\\([^/]*\\)\\(/[^?#]*\\)?\\(?:[?#].*\\)?\\'" url)
    (ngit-credential--fail))
  (let* ((scheme (downcase (match-string 1 url)))
         (authority (match-string 2 url))
         (path (ngit-credential--decode (or (match-string 3 url) "")))
         (at (string-search "@" authority)) user password)
    (when at
      (let* ((info (substring authority 0 at)) (colon (string-search ":" info)))
        (setq user (ngit-credential--decode (if colon (substring info 0 colon) info))
              password (and colon (ngit-credential--decode (substring info (1+ colon))))
              authority (substring authority (1+ at)))))
    (when (string-search "@" authority) (ngit-credential--fail))
    (list scheme (ngit-credential--decode authority) (string-trim-right (string-trim-left path "/+") "/+") user password)))

(defun ngit-credential--host (host scheme)
  (setq host (downcase host))
  (if (or (and (equal scheme "http") (string-suffix-p ":80" host))
          (and (equal scheme "https") (string-suffix-p ":443" host)))
      (substring host 0 (if (equal scheme "https") -4 -3)) host))

(defun ngit-credential--config-pattern (pattern)
  "Normalize a possibly partial CONFIG PATTERN without relaxing request URLs.
A missing scheme or host leaves that component unconstrained.  The strict
destination parser remains the only entry point for actual request URLs."
  (ngit-credential--safe pattern)
  (let* ((full (string-match-p "\\`[A-Za-z][A-Za-z0-9+.-]*://" pattern))
         (parts (ngit-credential--url (if full pattern (concat "http://" pattern)))))
    (unless full (setcar parts nil))
    (when (equal (nth 1 parts) "") (setcar (cdr parts) nil))
    parts))

(defun ngit-credential--match (pattern parts)
  (let* ((wanted (ngit-credential--config-pattern pattern))
         (scheme (or (nth 0 wanted) (nth 0 parts)))
         (host (and (nth 1 wanted) (ngit-credential--host (nth 1 wanted) scheme)))
         (actual (ngit-credential--host (nth 1 parts) (nth 0 parts)))
         (path (nth 2 wanted))
         (regexp (and host (mapconcat (lambda (part) (if (equal part "*") "[^.]+" (regexp-quote part)))
                                      (split-string host "\\.") "\\."))))
    (and (or (null (nth 0 wanted)) (equal scheme (nth 0 parts)))
         (or (null host) (string-match-p (concat "\\`" regexp "\\'") actual))
         (or (equal path "") (equal path (nth 2 parts))
             (string-prefix-p (concat (string-trim-right path "/") "/") (nth 2 parts)))
         (or (null (nth 3 wanted)) (equal (nth 3 wanted) (nth 3 parts))))))

(defun ngit-credential-create (repo url &optional parts)
  "Snapshot ordered matching helper configuration for immutable destination URL.
PARTS, when given, are already parsed credential protocol fields.
The final context slots hold caller capabilities, helper capabilities and
state read from helpers."
  (let* ((parts (or parts (ngit-credential--url url))) (helpers nil) (config-bytes 0) username path askpass (interactive t) (sanitize t))
    (dolist (entry (ngit-config-entries repo))
      (when (equal (car entry) "core.askpass")
        (setq askpass (cdr entry)))
      (when (string-match "\\`credential\\(?:\\.\\(.*\\)\\)?\\.\\([^.]+\\)\\'" (car entry))
        (let ((sub (match-string 1 (car entry))) (key (match-string 2 (car entry))) (value (cdr entry)))
          (when (or (null sub) (ngit-credential--match sub parts))
            (setq config-bytes (+ config-bytes (length (car entry))
                                  (if (stringp value) (length (encode-coding-string value 'utf-8)) 1)))
            (when (> config-bytes 262144) (ngit-credential--fail))
            (cond ((equal key "helper")
                   (ngit-credential--safe value)
                   (if (equal value "") (setq helpers nil) (push value helpers)))
                  ((equal key "username") (setq username (ngit-credential--safe value)))
                  ((equal key "interactive")
                   (setq interactive (not (or (ngit-credential--false-p value)
                                              (equal value "never")))))
                  ((equal key "sanitizeprompt")
                   (setq sanitize (not (ngit-credential--false-p value))))
                  ((equal key "usehttppath") (setq path (or (eq value t) (member (downcase value) '("true" "yes" "1" "on"))))))))))
    (unless (member (nth 0 parts) '("http" "https")) (setq path t))
    (vector (list (nth 0 parts) (nth 1 parts) (nth 2 parts))
            (append (list (cons "protocol" (nth 0 parts)) (cons "host" (nth 1 parts)))
                    (and path (nth 2 parts) (not (equal (nth 2 parts) ""))
                         (list (cons "path" (nth 2 parts))))
                    (and (or (nth 3 parts) username) (list (cons "username" (or (nth 3 parts) username))))
                    (and (nth 4 parts) (list (cons "password" (nth 4 parts)))))
            (nreverse helpers) path nil nil askpass interactive sanitize nil nil nil)))

(defun ngit-credential--false-p (value)
  (and (stringp value) (member (downcase value) '("" "0" "false" "no" "off"))))

(defun ngit-credential--has-secret (fields)
  (or (assoc "credential" fields)
      (and (assoc "username" fields) (assoc "password" fields))))

(defun ngit-credential--expired-p (fields)
  (let* ((value (cdr (assoc "password_expiry_utc" fields)))
         (expiry (and value (string-to-number value))))
    (and expiry (> expiry 0) (<= expiry (float-time)))))

(defun ngit-credential--complete (context)
  (let ((fields (aref context 1)))
    (and (ngit-credential--has-secret fields) (not (ngit-credential--expired-p fields)))))

(defun ngit-credential-set-challenges (context headers)
  "Pass HTTP authentication challenges from HEADERS to the configured helpers."
  (let ((challenges (seq-filter (lambda (entry) (equal (car entry) "www-authenticate"))
                                headers)))
    (when (seq-some (lambda (entry)
                      (string-match-p "\\(?:\\`\\|,[ \t]*\\)[Bb][Ee][Aa][Rr][Ee][Rr]\\(?:[ \t]\\|\\'\\)"
                                      (cdr entry)))
                    challenges)
      (unless (member "authtype" (aref context 9)) (aset context 9 (cons "authtype" (aref context 9)))))
    (aset context 1
          (append (aref context 1)
                  (mapcar (lambda (entry) (cons "wwwauth[]" (cdr entry))) challenges)))))

(defun ngit-credential--command (helper operation)
  (concat
   (cond ((string-prefix-p "!" helper) (substring helper 1))
         ((string-prefix-p "/" helper) helper)
         (t
          (let* ((space (string-match "[ \t]" helper))
                 (name (concat "git-credential-" (if space (substring helper 0 space) helper)))
                 (exec (getenv "GIT_EXEC_PATH"))
                 (candidate (and exec (expand-file-name name exec))))
            (concat (if (and candidate (file-executable-p candidate))
                        (ngit-transport--shell-quote candidate)
                      (ngit-transport--shell-quote name))
                    (if space (substring helper space) "")))))
   " " operation))

(declare-function ngit-cmd-credential-store "ngit-credential-store" (repo args &optional input))
(declare-function ngit-cmd-credential-cache "ngit-credential-cache" (repo args &optional input))

(defun ngit-credential--invoke (context helper action)
  (let ((input (ngit-credential--input context action)))
    (if (string-match "\\`\\(store\\|cache\\)\\(?:[ \t]\\|\\'\\)" helper)
        (let* ((name (match-string 1 helper))
               (args (append (cdr (ngit-cli--split-alias "credential.helper" helper)) (list action))))
          (condition-case nil
              (if (equal name "store")
                  (progn (require 'ngit-credential-store) (ngit-cmd-credential-store nil args input))
                (require 'ngit-credential-cache) (ngit-cmd-credential-cache nil args input))
            (ngit-fatal "")))
      (ngit-credential--exchange (ngit-credential--command helper action) input (aref context 5)))))

(defun ngit-credential--entries (context reply &optional confirmed)
  (let* ((fields (aref context 1))
         (capabilities (seq-filter (lambda (capability)
                                     (and (member capability (aref context 9))
                                          (or (not (or reply confirmed)) (member capability (aref context 10)))))
                                   '("authtype" "state")))
         (base (append (when (member "authtype" capabilities) '("authtype" "credential" "ephemeral"))
                       '("protocol" "host" "path" "username" "password"
                         "password_expiry_utc" "oauth_refresh_token" "wwwauth[]")))
         entries)
    (dolist (capability capabilities) (push (cons "capability[]" capability) entries))
    (dolist (key base)
      (dolist (entry fields)
        (when (equal (car entry) key) (push entry entries))))
    (when (member "state" capabilities)
      (let ((continue (assoc "continue" fields)))
        (when continue (push continue entries)))
      (dolist (state (if reply (aref context 11)
                      (seq-filter (lambda (entry) (equal "state[]" (car entry))) fields)))
        (push state entries)))
    (nreverse entries)))

(defun ngit-credential--input (context action)
  (concat (mapconcat (lambda (entry)
                       (let ((line (concat (car entry) "=" (ngit-credential--safe (cdr entry)))))
                         (when (> (length (encode-coding-string line 'utf-8)) 65535)
                           (ngit-credential--fail))
                         line))
                     (ngit-credential--entries context nil (not (equal action "get"))) "\n") "\n"))

(defun ngit-credential--parse (context output &optional helper)
  "Apply complete lines, retaining fields before a malformed line like Git."
  (let (done quit)
    (dolist (line (split-string output "\n"))
      (unless done
        (when (> (length line) 65535) (ngit-credential--fail))
        (when (string-suffix-p "\r" line) (setq line (substring line 0 -1)))
        (when (string-match-p "[\r\0]" line) (ngit-credential--fail))
        (let ((equal (string-search "=" line)))
          (cond ((or (equal line "") (null equal)) (setq done t))
                (t
                 (let ((key (substring line 0 equal)) (value (ngit-credential--safe (substring line (1+ equal)))))
                   (cond
                    ((member key '("protocol" "host" "path"))
                     (unless (equal value (cdr (assoc key (aref context 1))))
                       (ngit-credential--fail)))
                    ((equal key "quit") (setq quit (member (downcase value) '("1" "true" "yes" "on"))))
                    ((equal key "capability[]")
                     (when (and helper (member value '("authtype" "state")))
                       (unless (member value (aref context 10))
                         (aset context 10 (cons value (aref context 10))))))
                    ((member key '("ephemeral" "continue"))
                     (let ((enabled (ngit--config-boolean-value value key))
                           (other (seq-remove (lambda (field) (equal (car field) key)) (aref context 1))))
                       (aset context 1 (if enabled (cons (cons key "1") other) other))))
                    ((and (equal key "password_expiry_utc") (<= (string-to-number value) 0))
                     (aset context 1 (seq-remove (lambda (field) (equal (car field) key)) (aref context 1))))
                    ((and (equal key "state[]") helper)
                     (aset context 11 (append (aref context 11) (list (cons key value))))
                     (aset context 1 (append (aref context 1) (list (cons key value)))))
                    ((member key '("username" "password" "password_expiry_utc"
                                   "oauth_refresh_token" "authtype" "credential"
                                   "ephemeral" "continue" "capability[]" "state[]"
                                   "wwwauth[]"))
                     (if (member key '("capability[]" "state[]" "wwwauth[]"))
                         (aset context 1 (append (aref context 1) (list (cons key value))))
                       (let ((entry (assoc key (aref context 1))))
                         (if entry (setcdr entry value)
                           (aset context 1 (append (aref context 1) (list (cons key value)))))))))))))))
    quit))

(defun ngit-credential--deadline (context)
  (let ((clock (nl-ffi-memory-allocate 16)))
    (unwind-protect (aset context 5 (+ 30000 (ngit-credential--clock clock)))
      (nl-ffi-memory-release clock))))

(defun ngit-credential--discard-expired (context)
  (when (ngit-credential--expired-p (aref context 1))
    (aset context 1
          (seq-remove (lambda (entry)
                        (member (car entry) '("password" "password_expiry_utc"
                                              "authtype" "credential" "ephemeral")))
                      (aref context 1)))))

(defun ngit-credential-fill (context &optional keep-challenges)
  (unless (ngit-credential--complete context)
    (ngit-credential--deadline context)
    (ngit-credential--discard-expired context)
    (let ((helpers (aref context 2)) quit)
      (while (and helpers (not (ngit-credential--complete context)) (not quit))
        (setq quit (ngit-credential--parse
                    context (ngit-credential--invoke context (pop helpers) "get") t))
        (ngit-credential--discard-expired context))
      (when (and quit (not (ngit-credential--complete context)))
        (ngit-credential--fail))
      (unless (ngit-credential--complete context)
        (require 'ngit-credential-prompt)
        (ngit-credential-prompt-fill context)))
    (unless keep-challenges (ngit-credential-clear-challenges context)))
  context)

(defun ngit-credential-clear-challenges (context)
  (aset context 1 (seq-remove (lambda (entry) (equal (car entry) "wwwauth[]"))
                              (aref context 1))))

(defun ngit-credential--notify (context operation)
  (ngit-credential--deadline context)
  (let ((helpers (aref context 2)) (clock (nl-ffi-memory-allocate 16)))
    (unwind-protect
        (while (and helpers (< (ngit-credential--clock clock) (aref context 5)))
          (condition-case nil
              (ngit-credential--invoke context (pop helpers) operation)
            (ngit-credential-error nil)))
      (nl-ffi-memory-release clock))))

(defun ngit-credential-approve (context)
  (when (and (ngit-credential--complete context)
             (not (member (downcase (or (cdr (assoc "ephemeral" (aref context 1))) ""))
                          '("1" "true" "yes" "on")))
             (not (equal (aref context 4) (aref context 1))))
    (ngit-credential--notify context "store")
    (aset context 4 (copy-tree (aref context 1)))))

(defun ngit-credential-reject (context)
  (ngit-credential--notify context "erase")
  (aset context 4 nil))

(provide 'ngit-credential)
;;; ngit-credential.el ends here
