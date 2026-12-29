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

(defun ngit-credential-store--default-file ()
  "Return the first default credential file path."
  (let ((xdg (getenv "XDG_CONFIG_HOME")) (home (getenv "HOME")))
    (let ((home-file (expand-file-name ".git-credentials" home))
          (xdg-file (and xdg (not (equal xdg ""))
                         (expand-file-name "git/credentials" xdg))))
      (cond ((file-exists-p home-file) home-file)
            ((and xdg-file (file-exists-p xdg-file)) xdg-file)
            (t home-file)))))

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
  (and (equal (cdr (assoc "protocol" stored)) (cdr (assoc "protocol" request)))
       (equal (cdr (assoc "host" stored)) (downcase (cdr (assoc "host" request))))
       (or (not (assoc "path" request))
           (equal (cdr (assoc "path" stored)) (cdr (assoc "path" request))))
       (or (not (assoc "username" request))
           (equal (cdr (assoc "username" stored)) (cdr (assoc "username" request))))))

(defun ngit-credential-store--read-lines (file)
  (if (file-exists-p file)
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

(defun ngit-credential-store--write (file lines)
  "Atomically write LINES to FILE with owner-only access and a lock."
  (let* ((lock (concat file ".lock"))
         (start (float-time))
         (fd (ngit-native-fd-open lock
                                  (logior ngit-native--o-rdonly-cloexec #o301)
                                  #o600))
         (text (if lines (concat (mapconcat #'identity lines "\n") "\n") "")))
    (while (and (= fd -17) (< (- (float-time) start) 1.0))
      (ngit-credential-store--pause)
      (setq fd (ngit-native-fd-open lock
                                    (logior ngit-native--o-rdonly-cloexec #o301)
                                    #o600)))
    (when (< fd 0)
      (ngit--die-with 128
                      "fatal: unable to get credential storage lock in 1000 ms: %s"
                      (if (= fd -17) "File exists" "Permission denied")))
    (ngit-native-fd-close fd)
    (unwind-protect
        (ngit-commit-lock lock (encode-coding-string text 'utf-8) #o600)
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
              (dolist (key '("username" "password"))
                (let ((entry (assoc key stored)))
                  (when entry (princ (concat key "=" (cdr entry) "\n")))))
              (throw 'found t)))))))
   ((equal operation "store")
    (let ((url (ngit-credential-store--url request)))
      (dolist (file files)
        (let* ((lines (ngit-credential-store--read-lines file))
               (matches (seq-some (lambda (line)
                                    (let ((stored (ngit-credential-store--parse-url line)))
                                      (and stored (ngit-credential-store--matches-p stored request))))
                                  lines)))
          (unless matches (ngit-credential-store--write file (append lines (list url))))))))
   ((equal operation "erase")
    (dolist (file files)
      (when (file-exists-p file)
        (let ((lines (ngit-credential-store--read-lines file)))
          (ngit-credential-store--write
           file (seq-remove (lambda (line)
                              (let ((stored (ngit-credential-store--parse-url line)))
                                (and stored (ngit-credential-store--matches-p stored request))))
                            lines))))))))

(defun ngit-cmd-credential-store (_repo args)
  "Run the credential-store helper with OPTIONS and ACTION ARGS."
  (let ((files nil) (rest args) (done nil) disabled)
    (while (and rest (not done))
      (let ((arg (car rest)))
        (cond
         ((or (equal arg "-h") (equal arg "--help"))
          (setq rest nil done t)
          (princ (concat "usage: git credential-store [<options>] <action>\n\n"
                         "    --[no-]file <path>    fetch and store credentials in <path>\n\n"))
          (ngit--die-with 129 ""))
         ((or (equal arg "--file") (string-prefix-p "--file=" arg)
              (string-prefix-p "--fil" arg))
          (let ((value (if (string-match "\\`--file=\\(.*\\)\\'" arg)
                           (match-string 1 arg)
                         (progn (setq rest (cdr rest)) (car rest)))))
            (unless (and value (not (equal value "")))
              (ngit--die-with 129 "error: option `file' requires a value"))
            (setq files (list (expand-file-name value)) disabled nil)
            (setq rest (cdr rest))))
         ((or (equal arg "--no-file") (string-prefix-p "--no-fi" arg))
          (setq files nil disabled nil rest (cdr rest)))
         ((string-prefix-p "-" arg)
          (ngit-native-write-stderr
           (format "error: unknown option `%s'\n"
                   (replace-regexp-in-string "\\`-+" "" arg)))
          (ngit-cli-usage--exit "credential-store"))
         (t (setq done t)))))
    (setq files (nreverse files))
    (unless (or files disabled)
      (setq files (list (ngit-credential-store--default-file))))
    (unless (and (= (length rest) 1) (member (car rest) '("get" "store" "erase")))
      (if (and (= (length rest) 1) (not (string-prefix-p "-" (car rest))))
          (setq done t)
        (ngit-cli-usage--exit "credential-store")))
    (when (member (car rest) '("get" "store" "erase"))
      (let ((context (ngit-cred--context (ngit-cred--read-request))))
        (ngit-credential-store--run files (car rest) (aref context 1))))
    0))

(provide 'ngit-credential-store)
;;; ngit-credential-store.el ends here
