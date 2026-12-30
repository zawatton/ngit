;;; ngit-http-cookie.el --- private HTTP cookie files -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-write)

(declare-function ngit--parse-approxidate "ngit-date" (value &optional careful))
(declare-function ngit-http--url "ngit-transport-http" (url))

(defun ngit-http-cookie--safe-p (value)
  (and value (not (string-match-p "[[:cntrl:];]" value))))

(defun ngit-http-cookie--valid (entry)
  (and (seq-every-p #'ngit-http-cookie--safe-p
                    (list (nth 0 entry) (nth 2 entry) (nth 5 entry) (nth 6 entry)))
       (not (equal (nth 5 entry) ""))
       (not (string-match-p "[ =]" (nth 5 entry)))
       (string-prefix-p "/" (nth 2 entry))))

(defun ngit-http-cookie--load (file url)
  (let* ((parts (ngit-http--url url))
         (host (ngit-http-cookie--host parts))
         (secure (equal (nth 3 parts) "https"))
         (now (truncate (float-time)))
         jar)
    (when (and file (file-regular-p file) (<= (nth 7 (file-attributes file)) 4194304))
      (dolist (line (split-string (ngit--read-file file) "\n" t))
        (let ((http-only (string-prefix-p "#HttpOnly_" line)))
          (cond
           ((string-prefix-p "set-cookie:" (downcase line))
            (let ((entry (ngit-http-cookie--parse (ngit--trim-eol (substring line 11))
                                                host "/" secure now)))
              (when entry
                ;; Domainless imported headers are valid for this session only.
                (push (append entry (list (not (nth 1 entry)))) jar))))
           ((or http-only (not (string-prefix-p "#" line)))
            (let ((fields (split-string (ngit--trim-eol (if http-only (substring line 10) line)) "\t")))
              (when (= (length fields) 7)
                (let ((entry (list (downcase (nth 0 fields)) (equal (nth 1 fields) "TRUE")
                                   (nth 2 fields) (equal (nth 3 fields) "TRUE")
                                   (string-to-number (nth 4 fields))
                                   (nth 5 fields) (nth 6 fields) http-only)))
                  (when (ngit-http-cookie--valid entry) (push entry jar))))))))))
    jar))

(defun ngit-http-cookie-open (path save url)
  "Read the HTTP headers or Netscape jar at PATH.  A blank path uses memory only."
  (let ((file (unless (equal path "") (expand-file-name path))))
    (vector file save (ngit-http-cookie--load file url))))

(defun ngit-http-cookie--host (parts)
  (let ((authority (downcase (nth 4 parts))))
    (if (string-prefix-p "[" authority)
        (substring authority 0 (1+ (string-search "]" authority)))
      (car (split-string authority ":")))))

(defun ngit-http-cookie--domain-p (host domain tail)
  (let ((name (string-remove-prefix "." domain)))
    (or (equal host name)
        (and tail (string-suffix-p (concat "." name) host)))))

(defun ngit-http-cookie--path-p (path prefix)
  (or (equal prefix path)
      (string-prefix-p (if (string-suffix-p "/" prefix) prefix (concat prefix "/")) path)))

(defun ngit-http-cookie--expired-p (entry now)
  (let ((expires (nth 4 entry)))
    (and (/= expires 0) (<= expires now))))

(defun ngit-http-cookie--priority (a b)
  (let ((path-a (length (nth 2 a))) (path-b (length (nth 2 b))))
    (if (= path-a path-b)
        (> (if (nth 8 a) 0 (length (car a)))
           (if (nth 8 b) 0 (length (car b))))
      (> path-a path-b))))

(defun ngit-http-cookie-header (jar url)
  "Return the Cookie header for URL, or nil when JAR has no matching cookies."
  (let* ((parts (ngit-http--url url))
         (host (ngit-http-cookie--host parts))
         (path (car (split-string (nth 5 parts) "[?]")))
         (secure (equal (nth 3 parts) "https"))
         (now (float-time))
         matches)
    (dolist (entry (aref jar 2))
      (when (and (not (ngit-http-cookie--expired-p entry now))
                 (or (not (nth 3 entry)) secure (member host '("localhost" "127.0.0.1" "[::1]")))
                 (ngit-http-cookie--domain-p host (car entry) (nth 1 entry))
                 (ngit-http-cookie--path-p path (nth 2 entry)))
        (push entry matches)))
    (when matches
      (concat "Cookie: "
              (mapconcat (lambda (entry) (concat (nth 5 entry) "=" (nth 6 entry)))
                         (sort matches #'ngit-http-cookie--priority)
                         "; ")))))

(defun ngit-http-cookie--parse (value host default-path secure now)
  (let* ((fields (split-string value ";"))
         (pair (string-trim (pop fields)))
         (equals (string-search "=" pair))
         attrs)
    (when equals
      (dolist (field fields)
        (let* ((text (string-trim field))
               (at (string-search "=" text)))
          (push (cons (downcase (substring text 0 at)) (and at (string-trim (substring text (1+ at)))))
                attrs)))
      (let* ((domain (cdr (assoc "domain" attrs)))
             (domain (and domain (not (equal domain "")) (downcase (string-remove-prefix "." domain))))
             (path (or (cdr (assoc "path" attrs)) ""))
             (secure-cookie (assoc "secure" attrs))
             (max-age (cdr (assoc "max-age" attrs)))
             (expires (cdr (assoc "expires" attrs)))
             (expiry (cond ((and max-age (string-match-p "\\`-?[0-9]+\\'" max-age))
                            (let ((seconds (string-to-number max-age)))
                              (if (> seconds 0) (+ now seconds) 1)))
                           (expires
                            (require 'ngit-date)
                            (or (ngit--parse-approxidate expires t) 0))
                           (t 0)))
             (entry (list (if domain (concat "." domain) host) (and domain t)
                          (if (string-prefix-p "/" path) path default-path)
                          (and secure-cookie t) expiry
                          (substring pair 0 equals) (substring pair (1+ equals))
                          (and (assoc "httponly" attrs) t))))
        (when (and (ngit-http-cookie--valid entry)
                   (or (not secure-cookie) secure (member host '("localhost" "127.0.0.1" "[::1]")))
                   (or (not domain) (ngit-http-cookie--domain-p host domain t)))
          entry)))))

(defun ngit-http-cookie-receive (jar url headers)
  (let* ((parts (ngit-http--url url))
         (host (ngit-http-cookie--host parts))
         (path (car (split-string (nth 5 parts) "[?]")))
         (directory (directory-file-name (or (file-name-directory path) "/")))
         (now (truncate (float-time)))
         (secure (equal (nth 3 parts) "https")))
    (dolist (header headers)
      (when (equal (car header) "set-cookie")
        (let ((entry (ngit-http-cookie--parse (cdr header) host directory secure now)))
          (when entry
            (aset jar 2
                  (seq-remove (lambda (old)
                                (and (equal (car old) (car entry))
                                     (equal (nth 2 old) (nth 2 entry))
                                     (equal (nth 5 old) (nth 5 entry))))
                              (aref jar 2)))
            (unless (or (ngit-http-cookie--expired-p entry now) (>= (length (aref jar 2)) 1024))
              (aset jar 2 (cons entry (aref jar 2))))))))))

(defun ngit-http-cookie-close (jar)
  "Save JAR with permissions that keep cookie credentials private."
  (let ((file (aref jar 0)) (now (float-time)) temp)
    (when (and file (aref jar 1))
      (condition-case nil
          (unwind-protect
              (let ((mode (or (file-modes file) #o600)))
                (setq temp (make-temp-file (expand-file-name ".ngit-cookie-" (file-name-directory file))))
                (ngit-write-file
                 temp
                 (concat "# Netscape HTTP Cookie File\n# https://curl.se/docs/http-cookies.html\n"
                         "# This file was generated by libcurl! Edit at your own risk.\n\n"
                         (mapconcat
                          (lambda (entry)
                            (format "%s%s\t%s\t%s\t%s\t%d\t%s\t%s\n"
                                    (if (nth 7 entry) "#HttpOnly_" "") (nth 0 entry)
                                    (if (nth 1 entry) "TRUE" "FALSE") (nth 2 entry)
                                    (if (nth 3 entry) "TRUE" "FALSE") (nth 4 entry)
                                    (nth 5 entry) (nth 6 entry)))
                          (seq-remove (lambda (entry)
                                        (or (nth 8 entry) (ngit-http-cookie--expired-p entry now)))
                                      (aref jar 2)) ""))
                 nil nil #o600)
                (unless (ngit-windows-p)
                  (set-file-modes temp mode))
                (ngit-rename-file temp file t))
            (when (and temp (file-exists-p temp)) (delete-file temp)))
        (error (ngit-native-write-stderr "warning: unable to save HTTP cookies\n"))))))

(provide 'ngit-http-cookie)
;;; ngit-http-cookie.el ends here
