;;; ngit-cred.el --- credential command line interface -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-credential)
(require 'ngit-cli-usage)

(defun ngit-cred--read-request (&optional input strict)
  "Read a bounded credential request from stdin and return its fields."
  (let ((text (or input (decode-coding-string (ngit-native-read-stdin) 'utf-8)))
        (fields nil) (bytes 0) done)
    (dolist (line (split-string text "\n"))
      (unless done
        (setq bytes (+ bytes (length (encode-coding-string line 'utf-8))))
        (when (> bytes 262144) (ngit-credential--fail))
        (when (string-suffix-p "\r" line) (setq line (substring line 0 -1)))
        (cond
         ((equal line "") (setq done t))
         ((not (string-match "\\`\\([^=]+\\)=\\(.*\\)\\'" line))
          (setq done t)
          (when strict
            (let ((secret-keys '("password" "credential" "oauth_refresh_token")))
              (ngit-native-write-stderr
               (format "warning: invalid credential line: %s\n"
                       (if (or (string-match-p "[[:cntrl:]]" line)
                               (member (caar (last fields)) secret-keys)
                               (seq-some (lambda (entry)
                                           (and (member (car entry) secret-keys)
                                                (not (equal (cdr entry) ""))
                                                (string-search (cdr entry) line)))
                                         fields))
                           "[redacted]" line))))
            (ngit--die "fatal: unable to read credential from stdin")))
         (t
          (let ((key (match-string 1 line)) (value (match-string 2 line)))
            (ngit-credential--safe key)
            (ngit-credential--safe value)
            (setq fields (append fields (list (cons key value)))))))))
    fields))

(defun ngit-cred--helper-fields (fields)
  "Read raw helper FIELDS without applying repository credential policy."
  (let (result)
    (dolist (entry fields)
      (cond
       ((equal (car entry) "url")
        (let ((parts (ngit-credential--url (cdr entry))))
          (dolist (key '("protocol" "host" "path" "username" "password"))
            (setq result (seq-remove (lambda (field) (equal (car field) key)) result))
            (let ((value (pop parts)))
              (when (and value (not (and (equal key "path") (equal value ""))))
                (push (cons key value) result))))))
       ((string-suffix-p "[]" (car entry)) (push entry result))
       (t
        (setq result (seq-remove (lambda (field) (equal (car field) (car entry))) result))
        (push entry result))))
    (nreverse result)))

(defun ngit-cred--context (fields &optional complete)
  "Create the configured credential context for parsed FIELDS."
  (let* ((protocol (cdr (assoc "protocol" fields)))
         (host (cdr (assoc "host" fields)))
         (path (cdr (assoc "path" fields)))
         (user (cdr (assoc "username" fields)))
         (password (cdr (assoc "password" fields)))
         (repo (condition-case nil (ngit-discover) (error nil))))
    (unless (or host complete)
      (ngit--die-with 128 "fatal: refusing to work with credential missing host field"))
    (unless (or protocol complete)
      (ngit--die-with 128 "fatal: refusing to work with credential missing protocol field"))
    (let* ((context (if complete (vector nil nil nil nil nil nil nil t t nil nil nil)
                      (ngit-credential-create repo nil (list protocol host (or path "") user password))))
           (rest (seq-remove (lambda (entry)
                               (member (car entry) '("protocol" "host" "path" "capability[]")))
                             fields)))
      (when complete
        ;; Git prints a complete request verbatim without applying helper policy.
        (aset context 1 (seq-filter (lambda (entry)
                                      (member (car entry) '("protocol" "host" "path" "username" "password")))
                                    fields)))
      (aset context 9 (mapcar #'cdr (seq-filter (lambda (entry) (equal (car entry) "capability[]"))
                                                fields)))
      (ngit-credential--parse context
                              (concat (mapconcat (lambda (entry) (concat (car entry) "=" (cdr entry)))
                                                rest "\n") "\n\n"))
      context)))

(defun ngit-cred--print-context (context)
  "Print fields from credential CONTEXT in protocol order."
  (dolist (entry (ngit-credential--entries context t))
    (princ (concat (car entry) "=" (ngit-credential--safe (cdr entry)) "\n"))))

(defun ngit-cmd-credential (_repo args)
  "Run credential plumbing ARGS."
  (cond
   ((equal args '("--help"))
    (if (executable-find "man")
        (with-temp-buffer
          (let ((status (call-process "man" nil t nil "git-credential")))
            (ngit--emit (buffer-string))
            status))
      (ngit-native-write-stderr "warning: failed to exec 'man': No such file or directory\n")
      (ngit--die "fatal: no man viewer handled the request")))
   ((equal args '("capability"))
    (princ "version 0\ncapability authtype\ncapability state\n") 0)
   ((and (= (length args) 1) (member (car args) '("fill" "approve" "reject")))
    (let* ((operation (car args))
           (fields (ngit-cred--helper-fields (ngit-cred--read-request nil t)))
           (has-secret (ngit-credential--has-secret fields))
           (complete (and (equal operation "fill") has-secret)))
      (unless (and (equal operation "approve") (not has-secret))
        (let ((context (ngit-cred--context fields complete)))
          (cond ((equal operation "fill")
                 (unless complete (ngit-credential-fill context))
                 (ngit-cred--print-context context))
                ((equal operation "approve") (ngit-credential-approve context))
                ((equal operation "reject") (ngit-credential-reject context)))))
      0))
   (t (ngit-cli-usage--exit "credential"))))

(provide 'ngit-cred)
;;; ngit-cred.el ends here
