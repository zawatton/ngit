;;; ngit-credential-store.el --- credential-store plumbing -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-credential)
(require 'ngit-write)
(require 'ngit-cred)
(require 'ngit-cli-usage)

(defun ngit-credential-store--encode (value &optional path)
  "Percent-encode VALUE for a credential URL, preserving slash in PATH."
  (let ((bytes (encode-coding-string (ngit-credential--safe value) 'utf-8))
        (i 0) out)
    (while (< i (length bytes))
      (let ((c (aref bytes i)))
        (push (if (or (and (>= c ?a) (<= c ?z))
                      (and (>= c ?A) (<= c ?Z))
                      (and (>= c ?0) (<= c ?9))
                      (memq c '(?- ?. ?_ ?~))
                      (and path (= c ?/)))
                  (char-to-string c) (format "%%%02x" c)) out))
      (setq i (1+ i)))
    (mapconcat #'identity (nreverse out) "")))

(defun ngit-credential-store--url (fields)
  "Return the canonical safe URL represented by credential FIELDS."
  (let ((protocol (cdr (assoc "protocol" fields)))
        (host (cdr (assoc "host" fields)))
        (path (cdr (assoc "path" fields)))
        (username (cdr (assoc "username" fields)))
        (password (cdr (assoc "password" fields))))
    (unless (and protocol host username password)
      (ngit-credential--fail))
    (concat protocol "://" (ngit-credential-store--encode username) ":"
            (ngit-credential-store--encode password) "@" host
            (if (and path (not (equal path "")))
                (concat "/" (ngit-credential-store--encode path t)) ""))))

(defun ngit-credential-store--default-files ()
  (let* ((home (or (getenv "HOME") "~"))
         (xdg (getenv "XDG_CONFIG_HOME"))
         (base (if (and xdg (not (equal xdg ""))) xdg (expand-file-name ".config" home))))
    (list (expand-file-name ".git-credentials" home)
          (expand-file-name "git/credentials" base))))

(defun ngit-credential-store--parse-url (line)
  "Parse one stored LINE, returning nil for malformed entries."
  (condition-case nil
      (let ((parts (ngit-credential--url line)))
        (list (cons "protocol" (nth 0 parts)) (cons "host" (nth 1 parts))
              (cons "path" (nth 2 parts))
              (and (nth 3 parts) (cons "username" (nth 3 parts)))
              (and (nth 4 parts) (cons "password" (nth 4 parts)))))
    (error nil)))

(defun ngit-credential-store--matches-p (stored request)
  "Return non-nil when STORED matches requested credential fields REQUEST."
  (seq-every-p (lambda (key)
                 (let ((value (assoc key request)))
                   (or (not value) (equal (cdr value) (cdr (assoc key stored))))))
               '("protocol" "host" "path" "username")))

(defun ngit-credential-store--read-lines (file)
  (if (and (not (equal file "")) (file-exists-p file))
      (split-string (decode-coding-string (ngit--read-file file) 'utf-8) "\n" t)
    nil))

(defun ngit-credential-store--pause ()
  "Pause briefly while waiting for a store lock."
  (if (fboundp 'sleep-for)
      (sleep-for 0.05)
    (if (and (fboundp 'ngit-windows-p) (ngit-windows-p))
        (ngit-win-call "kernel32.dll" "Sleep" 50)
      (let ((pause (nl-ffi-memory-allocate 16)))
      (unwind-protect
          (progn
            (ptr-write-u64 pause 0 0)
            (ptr-write-u64 pause 8 50000000)
            (syscall-direct 35 (nl-ffi-memory-address pause) 0 0 0 0 0))
        (nl-ffi-memory-release pause))))))

(defun ngit-credential-store--write (file update)
  "Read FILE under its lock and write the lines returned by UPDATE."
  (when (equal file "") (ngit--die "fatal: unable to write credential store: Not a directory"))
  (let* ((lock (concat file ".lock"))
         (start (float-time))
         (fd (ngit-native-fd-open lock
                                  (logior ngit-native--o-rdonly-cloexec #o301)
                                  #o600)))
    (while (and (= fd -17) (< (- (float-time) start) 1.0))
      (ngit-credential-store--pause)
      (setq fd (ngit-native-fd-open lock
                                    (logior ngit-native--o-rdonly-cloexec #o301)
                                    #o600)))
    (when (< fd 0)
      (ngit--die-with 128
                      "fatal: unable to get credential storage lock in 1000 ms: %s"
                      (pcase fd (-17 "File exists") (-2 "No such file or directory")
                        (-20 "Not a directory") (_ "Permission denied"))))
    (ngit-native-fd-close fd)
    (unwind-protect
        (let* ((lines (funcall update (ngit-credential-store--read-lines file)))
               (text (if lines (concat (mapconcat #'identity lines "\n") "\n") "")))
          (ngit-commit-lock lock (encode-coding-string text 'utf-8) #o600))
      (ngit-unlock lock))))

(defun ngit-credential-store--run (files operation request)
  "Run credential store OPERATION over FILES for REQUEST."
  (cond
   ((equal operation "get")
    (catch 'found
      (dolist (file files)
        (dolist (line (ngit-credential-store--read-lines file))
          (let ((stored (ngit-credential-store--parse-url line)))
            (when (and stored (ngit-credential-store--matches-p stored request))
              (throw 'found
                     (mapconcat (lambda (key)
                                  (let ((entry (assoc key stored)))
                                    (if entry (concat key "=" (cdr entry) "\n") "")))
                                '("username" "password") ""))))))))
   ((and (equal operation "store")
         (assoc "protocol" request) (assoc "host" request)
         (assoc "username" request) (assoc "password" request))
    (let ((url (ngit-credential-store--url request)))
      (dolist (file files)
        (ngit-credential-store--write
         file (lambda (lines) (cons url (ngit-credential-store--erase-lines lines request)))))))
   ((and (equal operation "erase")
         (or (assoc "protocol" request) (assoc "host" request) (assoc "username" request)))
    (dolist (file files)
      (when (and (not (equal file "")) (file-exists-p file))
        (ngit-credential-store--write
         file (lambda (lines) (ngit-credential-store--erase-lines lines request))))))))

(defun ngit-credential-store--erase-lines (lines request)
  (seq-remove (lambda (line)
                (let ((stored (ngit-credential-store--parse-url line)))
                  (and stored (ngit-credential-store--matches-p stored request))))
              lines))

(defun ngit-cmd-credential-store (_repo args &optional input)
  "Run the credential-store helper with OPTIONS and ACTION ARGS."
  (let ((files nil) (rest args) done)
    (while (and rest (not done))
      (let* ((arg (car rest))
             (equals (string-search "=" arg))
             (option (substring arg 0 equals))
             (long (and (string-prefix-p "--" option) (> (length option) 2)
                        (substring option 2))))
        (cond
         ((equal arg "--") (pop rest) (setq done t))
         ((or (equal arg "-h") (equal arg "--help"))
          (setq rest nil done t)
          (princ (concat "usage: git credential-store [<options>] <action>\n\n"
                         "    --[no-]file <path>    fetch and store credentials in <path>\n\n"))
          (ngit--die-with 129 ""))
         ((and long (string-prefix-p long "file"))
          (let ((value (if equals (substring arg (1+ equals)) (progn (pop rest) (car rest)))))
            (unless value
              (ngit--die-with 129 "error: option `file' requires a value"))
            (setq files (list (if (equal value "") value (expand-file-name value))))
            (pop rest)))
         ((and long (> (length long) 3) (string-prefix-p long "no-file"))
          (when equals
            (ngit--die-with 129 "error: option `no-file' takes no value"))
          (setq files nil)
          (pop rest))
         ((string-prefix-p "-" arg)
          (ngit-native-write-stderr
           (if (string-prefix-p "--" arg)
               (format "error: unknown option `%s'\n" (substring arg 2))
             (format "error: unknown switch `%s'\n" (substring arg 1 2))))
          (ngit-cli-usage--exit "credential-store"))
         (t (setq done t)))))
    (setq files (nreverse files))
    (unless files
      (setq files (ngit-credential-store--default-files))
      (when (equal (car rest) "store")
        (setq files (list (or (seq-find #'file-exists-p files) (car files))))))
    (unless (and (= (length rest) 1) (member (car rest) '("get" "store" "erase")))
      (if (and (= (length rest) 1) (not (string-prefix-p "-" (car rest))))
          (setq done t)
        (ngit-cli-usage--exit "credential-store")))
    (let ((result (when (member (car rest) '("get" "store" "erase"))
                    (ngit-credential-store--run
                     files (car rest) (ngit-cred--helper-fields (ngit-cred--read-request input))))))
      (if input (if (stringp result) result "")
        (when (stringp result) (princ result))
        0))))

(provide 'ngit-credential-store)
;;; ngit-credential-store.el ends here
