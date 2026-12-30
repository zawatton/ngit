;;; ngit-cred.el --- credential command line interface -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-credential)
(require 'ngit-cli-usage)

(defun ngit-cred--read-request ()
  "Read a bounded credential request from stdin and return its fields."
  (let ((text (decode-coding-string (ngit-native-read-stdin) 'utf-8))
        (fields nil) (bytes 0) done)
    (dolist (line (split-string text "\n"))
      (unless done
        (setq bytes (+ bytes (length (encode-coding-string line 'utf-8))))
        (when (> bytes 262144) (ngit-credential--fail))
        (when (string-suffix-p "\r" line) (setq line (substring line 0 -1)))
        (if (or (equal line "") (not (string-match "\\`\\([^=]+\\)=\\(.*\\)\\'" line)))
            (setq done t)
          (let ((key (match-string 1 line)) (value (match-string 2 line)))
            (ngit-credential--safe key)
            (ngit-credential--safe value)
            (setq fields (append fields (list (cons key value))))))))
    fields))

(defun ngit-cred--context (fields)
  "Create the configured credential context for input FIELDS."
  (let* ((url (cdr (assoc "url" fields)))
         (protocol (cdr (assoc "protocol" fields)))
         (host (cdr (assoc "host" fields)))
         (path (cdr (assoc "path" fields)))
         (repo (condition-case nil (ngit-discover) (error nil)))
         (context (if (and (not url) (not host))
                      (ngit--die-with 128 "fatal: refusing to work with credential missing host field")
                    (if (and (not url) (not protocol))
                        (ngit--die-with 128 "fatal: refusing to work with credential missing protocol field")
                      (ngit-credential-create
                       repo (or url (concat protocol "://" host
                                            (if path (concat "/" path) "")))))))
         (rest (seq-remove (lambda (entry)
                             (member (car entry) '("url" "protocol" "host" "path")))
                           fields)))
    (unless context (ngit-credential--fail))
    (ngit-credential--parse context
                            (concat (mapconcat (lambda (entry)
                                                (concat (car entry) "=" (cdr entry)))
                                              rest "\n") "\n\n"))
    context))

(defun ngit-cred--print-context (context)
  "Print fields from credential CONTEXT in protocol order."
  (dolist (key '("capability[]" "authtype" "credential" "ephemeral"
                 "protocol" "host" "path" "username" "password"
                 "password_expiry_utc" "oauth_refresh_token"))
    (let ((seen nil))
    (dolist (entry (aref context 1))
      (when (and (equal (car entry) key)
                 (not (and (equal key "capability[]")
                           (member (cdr entry) seen))))
        (push (cdr entry) seen)
        (princ (concat key "=" (ngit-credential--safe (cdr entry)) "\n"))))))
  nil)

(defun ngit-cred--prompt-disabled (context)
  "Report Git's terminal-disabled prompt error for credential CONTEXT."
  (when (or (equal (getenv "GIT_TERMINAL_PROMPT") "0")
            (ngit-credential--interactive-disabled-p context))
    (if (ngit-credential--interactive-disabled-p context)
        (ngit--die-with 128 "fatal: unable to get password from user")
      (let* ((parts (aref context 0))
             (fields (aref context 1))
             (prompt (if (assoc "username" fields) "Password" "Username"))
             (url (concat (car parts) "://" (cadr parts))))
        (ngit--die-with 128 "fatal: could not read %s for '%s': terminal prompts disabled"
                        prompt url)))))

(defun ngit-cmd-credential (_repo args)
  "Run credential plumbing ARGS."
  (cond
   ((equal args '("capability"))
    (princ "version 0\ncapability authtype\ncapability state\n") 0)
   ((and (= (length args) 1) (member (car args) '("fill" "approve" "reject")))
    (let* ((operation (car args)) (fields (ngit-cred--read-request))
           (context (ngit-cred--context fields)))
      (cond ((equal operation "fill")
             (condition-case err
                 (ngit-credential-fill context)
               (ngit-credential-error
                (ngit-cred--prompt-disabled context)
                (signal (car err) (cdr err))))
             (ngit-cred--print-context context))
            ((equal operation "approve") (ngit-credential-approve context))
            ((equal operation "reject") (ngit-credential-reject context)))
      0))
   (t (ngit-cli-usage--exit "credential"))))

(provide 'ngit-cred)
;;; ngit-cred.el ends here
