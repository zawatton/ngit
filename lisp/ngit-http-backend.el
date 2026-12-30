;;; ngit-http-backend.el --- CGI Git service -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-pack-server)
(require 'ngit-transport-process)
(require 'ngit-upload-pack)
(require 'ngit-receive-pack)

(declare-function ngit-http--call "ngit-transport-http" (name &rest args))
(declare-function ngit-http--file "ngit-transport-http" ())
(declare-function ngit-http--seek "ngit-transport-http" (file offset))
(declare-function ngit-http--gunzip "ngit-transport-http" (file))

(defconst ngit-http-backend--nocache
  '("Expires: Fri, 01 Jan 1980 00:00:00 GMT" "Pragma: no-cache"
    "Cache-Control: no-cache, max-age=0, must-revalidate"))

(defvar ngit-http-backend--output nil)

(defun ngit-http-backend--send (headers &optional body)
  (ngit-transport-write ngit-http-backend--output
                        (encode-coding-string (concat (mapconcat #'identity headers "\r\n")
                                                      "\r\n\r\n") 'utf-8))
  (when body (ngit-transport-write ngit-http-backend--output body)))

(defun ngit-http-backend--status (status &optional reason headers cache)
  (when reason (ngit-native-write-stderr reason))
  (ngit-http-backend--send
   (append headers (list (concat "Status: " status)) (unless cache ngit-http-backend--nocache)))
  (throw 'ngit-http-backend-done 0))

(defun ngit-http-backend--path ()
  (let ((root (getenv "GIT_PROJECT_ROOT"))
        (info (getenv "PATH_INFO"))
        (translated (getenv "PATH_TRANSLATED")))
    (if (and root (not (equal root "")))
        (progn
          (unless (and info (not (equal info "")))
            (ngit-http-backend--status "500 Internal Server Error"
                                       "fatal: GIT_PROJECT_ROOT is set but PATH_INFO is not\n"))
          (when (or (not (string-prefix-p "/" info))
                    (string-search "//" info)
                    (string-search "\\" info)
                    (string-match-p "\\(?:\\`\\|/\\)\\.\\.?\\(?:/\\|\\'\\)" info))
            (ngit-http-backend--status "500 Internal Server Error"
                                       (format "fatal: '%s': aliased\n" info)))
          (concat (directory-file-name root) info))
      (or translated
          (ngit-http-backend--status
           "500 Internal Server Error"
           "fatal: No GIT_PROJECT_ROOT or PATH_TRANSLATED from server\n")))))

(defun ngit-http-backend--route (path)
  (let ((pattern
         (concat "/\\(HEAD\\|info/refs\\|git-\\(?:upload\\|receive\\)-pack"
                 "\\|objects/info/\\(?:packs\\|alternates\\|http-alternates\\)"
                 "\\|objects/[0-9a-f]\\{2\\}/[0-9a-f]\\{38,62\\}"
                 "\\|objects/pack/pack-[0-9a-f]\\{40,64\\}\\.\\(?:pack\\|idx\\)\\)\\'")))
    (unless (string-match pattern path)
      (ngit-http-backend--status "404 Not Found" (format "Request not supported: '%s'" path)))
    (let ((suffix (match-string 1 path))
          (repo (substring path 0 (match-beginning 0))))
      (when (and (string-prefix-p "objects/" suffix)
                 (not (string-prefix-p "objects/info/" suffix))
                 (not (string-match-p
                       "\\(?:/[0-9a-f]\\{38\\}\\|/[0-9a-f]\\{62\\}\\|-\\(?:[0-9a-f]\\{40\\}\\|[0-9a-f]\\{64\\}\\)\\.\\(?:pack\\|idx\\)\\)\\'"
                       suffix)))
        (ngit-http-backend--status "404 Not Found" (format "Request not supported: '%s'" path)))
      (cons repo suffix))))

(defun ngit-http-backend--method (method rpc)
  (unless (if rpc (equal method "POST") (member method '("GET" "HEAD")))
    (if (equal (getenv "SERVER_PROTOCOL") "HTTP/1.1")
        (progn
          (ngit-http-backend--send (append (list "Status: 405 Method Not Allowed"
                                                (if rpc "Allow: POST" "Allow: GET, HEAD"))
                                          ngit-http-backend--nocache))
          (throw 'ngit-http-backend-done 0))
      (ngit-http-backend--status "400 Bad Request"))))

(defun ngit-http-backend--service (repo service rpc)
  (let ((upload (equal service "git-upload-pack")))
    (unless (or upload (equal service "git-receive-pack"))
      (ngit-http-backend--status "403 Forbidden" (format "Unsupported service: '%s'" service)
                                 (unless rpc ngit-http-backend--nocache)))
    (unless (if upload
                (ngit-config-bool repo "http.uploadpack" t)
              (ngit-config-bool repo "http.receivepack"
                                (let ((user (getenv "REMOTE_USER")))
                                  (and user (not (equal user ""))))))
      (ngit-http-backend--status "403 Forbidden"
                                 (format "Service not enabled: '%s'" (substring service 4))
                                 (unless rpc ngit-http-backend--nocache)))
    (if upload #'ngit-upload-pack #'ngit-receive-pack)))

(defun ngit-http-backend--file-data (type bytes &optional headers)
  (ngit-http-backend--send
   (append headers (list (format "Content-Length: %d" (string-bytes bytes))
                         (concat "Content-Type: " type)))
   bytes))

(defun ngit-http-backend--info-refs (repo)
  (let (lines)
    (dolist (ref (ngit-list-refs repo))
      (let ((peeled (ngit-upload--peeled repo ref)))
        (push (concat (nth 1 ref) "\t" (car ref) "\n") lines)
        (when peeled (push (concat peeled "\t" (car ref) "^{}\n") lines))))
    (ngit-http-backend--file-data "text/plain" (apply #'concat (nreverse lines))
                                  ngit-http-backend--nocache)))

(defun ngit-http-backend--packs (repo)
  (let* ((directory (expand-file-name "objects/pack" (ngit-repo-commondir repo)))
         (names (and (file-directory-p directory)
                     (directory-files directory nil "\\`pack-[0-9a-f]+\\.pack\\'")))
         lines)
    (dolist (name names)
      (when (and (= (length name) (+ 10 ngit-hash-hex))
                 (file-regular-p (expand-file-name (concat (substring name 0 -5) ".idx") directory)))
        (push (concat "P " name "\n") lines)))
    (ngit-http-backend--file-data "text/plain; charset=utf-8"
                                  (concat (apply #'concat (nreverse lines)) "\n")
                                  ngit-http-backend--nocache)))

(defun ngit-http-backend--date (time)
  (format-time-string "%a, %d %b %Y %H:%M:%S +0000" time t))

(defun ngit-http-backend--write-file (repo name)
  (let* ((file (expand-file-name name (ngit-repo-commondir repo)))
         (attrs (and (file-regular-p file) (file-attributes file)))
         (fresh (string-prefix-p "objects/info/" name))
         (type (cond (fresh "text/plain")
                     ((string-suffix-p ".pack" name) "application/x-git-packed-objects")
                     ((string-suffix-p ".idx" name) "application/x-git-packed-objects-toc")
                     (t "application/x-git-loose-object")))
         (now (current-time))
         (headers (if fresh ngit-http-backend--nocache
                    (list (concat "Date: " (ngit-http-backend--date now)))))
         (fd (if attrs (ngit-native-fd-open file 0) -2)))
    (when (< fd 0)
      (ngit-http-backend--status "404 Not Found"
                                 (format "Cannot open '%s': %s" name
                                         (if (= fd -13) "Permission denied" "No such file or directory"))
                                 headers (not fresh)))
    (unwind-protect
        (ngit-native--with-memory (memory 65536)
          (let ((address (nl-ffi-memory-address memory))
                (remaining (nth 7 attrs)))
            (unless fresh
              (setq headers (append headers
                                    (list (concat "Expires: "
                                                  (ngit-http-backend--date (+ (float-time now) 31536000)))
                                          "Cache-Control: public, max-age=31536000"))))
            (ngit-http-backend--send
             (append headers
                     (list (format "Content-Length: %d" remaining)
                           (concat "Content-Type: " type)
                           (concat "Last-Modified: " (ngit-http-backend--date (nth 5 attrs))))))
            (while (> remaining 0)
              (let ((n (ngit-native-fd-read fd address (min remaining 65536))))
                (cond ((= n -4) nil)
                      ((<= n 0) (ngit-transport--fail "fatal: cannot read '%s'" name))
                      (t (ngit-transport-write ngit-http-backend--output (ptr-read-bytes address n))
                         (setq remaining (- remaining n))))))))
      (ngit-native-fd-close fd))))

(defun ngit-http-backend--request-file (file)
  (let* ((length (getenv "CONTENT_LENGTH"))
         (remaining (and length (string-match-p "\\`[0-9]+\\'" length) (string-to-number length))))
    (ngit-native--with-memory (memory 65536)
      (let ((address (nl-ffi-memory-address memory)) done)
        (while (and (not done) (or (null remaining) (> remaining 0)))
          (let ((n (ngit-native-fd-read 0 address (if remaining (min remaining 65536) 65536))))
            (cond ((= n -4) nil)
                  ((or (< n 0) (and (= n 0) remaining))
                   (ngit-transport--fail "fatal: request body read failed"))
                  ((= n 0) (setq done t))
                  (t (unless (= n (ngit-http--call "fwrite" address 1 n file))
                       (ngit-transport--fail "fatal: request body spool failed"))
                     (when remaining (setq remaining (- remaining n)))))))))
    (ngit-http--seek file 0)))

(defun ngit-http-backend--rpc (repo name service handler)
  (let* ((type (concat "application/x-" service "-request"))
         (received (or (getenv "CONTENT_TYPE") ""))
         (encoding (getenv "HTTP_CONTENT_ENCODING"))
         (length (getenv "CONTENT_LENGTH"))
         spool decoded)
    (unless (equal type received)
      (ngit-http-backend--send (append '("Status: 415 Unsupported Media Type") ngit-http-backend--nocache)
                              (encode-coding-string
                               (format "Expected POST with Content-Type '%s', but received '%s' instead.\n"
                                       type received) 'utf-8))
      (throw 'ngit-http-backend-done 0))
    (let ((user (or (getenv "REMOTE_USER") "anonymous"))
          (process-environment (copy-sequence process-environment)))
      (unless (getenv "GIT_COMMITTER_NAME") (setenv "GIT_COMMITTER_NAME" user))
      (unless (getenv "GIT_COMMITTER_EMAIL")
        (setenv "GIT_COMMITTER_EMAIL" (concat user "@http." (or (getenv "REMOTE_ADDR") "(none)"))))
      (unwind-protect
          (progn
            (ngit-http-backend--send (append ngit-http-backend--nocache
                                            (list (concat "Content-Type: application/x-" service "-result"))))
            (if (or length (member encoding '("gzip" "x-gzip")))
                (progn
                  (require 'ngit-transport-http)
                  (setq spool (ngit-http--file))
                  (ngit-http-backend--request-file spool)
                  (when (member encoding '("gzip" "x-gzip"))
                    (setq decoded (ngit-http--gunzip spool)))
                  (funcall handler (list name) 'rpc
                           (ngit-http--call "fileno" (or decoded spool))
                           repo))
              (funcall handler (list name) 'rpc 0 repo)))
        (when decoded (ngit-http--call "fclose" decoded))
        (when spool (ngit-http--call "fclose" spool))))))

(defun ngit-cmd-http-backend (_repo _args)
  "Run the CGI dispatcher using the web server's environment."
  (catch 'ngit-http-backend-done
    (let* ((ngit-http-backend--output (vector ngit-transport--tag nil 1 0 nil nil))
           (method (or (getenv "REQUEST_METHOD")
                       (ngit-http-backend--status "500 Internal Server Error"
                                                  "fatal: No REQUEST_METHOD from server\n")))
           (route (ngit-http-backend--route (ngit-http-backend--path)))
           (name (car route))
           (path (cdr route))
           (rpc (string-prefix-p "git-" path)))
      (ngit-http-backend--method method rpc)
      (let* ((repo (condition-case nil (ngit-pack-server-repo name)
                     (error (ngit-http-backend--status "404 Not Found"
                                                       (format "Not a git repository: '%s'" name)))))
             (process-environment (copy-sequence process-environment))
             (query (and (equal path "info/refs") (getenv "QUERY_STRING")))
             (service (or (and rpc path)
                          (and query
                               (string-match "\\(?:\\`\\|&\\)service=\\([^&]*\\)" query)
                               (match-string 1 query))))
             (protocol (or (getenv "GIT_PROTOCOL") (getenv "HTTP_GIT_PROTOCOL"))))
        (unless (or (getenv "GIT_HTTP_EXPORT_ALL")
                    (file-exists-p (expand-file-name "git-daemon-export-ok" (ngit-repo-gitdir repo))))
          (ngit-http-backend--status "404 Not Found" (format "Repository not exported: '%s'" name)))
        (setenv "GIT_PROTOCOL" protocol)
        (cond
         (service
          (let ((handler (ngit-http-backend--service repo service rpc)))
            (if rpc
                (ngit-http-backend--rpc repo name service handler)
              (ngit-http-backend--send
               (append ngit-http-backend--nocache
                       (list (concat "Content-Type: application/x-" service "-advertisement"))))
              (unless (and (equal service "git-upload-pack")
                           (member "version=2" (split-string (or protocol "") ":" t)))
                (let ((line (concat "# service=" service "\n")))
                  (ngit-transport-write ngit-http-backend--output
                                        (concat (format "%04x" (+ 4 (length line))) line "0000"))))
              (funcall handler (list name) 'advertise nil repo))))
         ((not (ngit-config-bool repo "http.getanyfile" t))
          (ngit-http-backend--status "403 Forbidden" "Unsupported service: getanyfile"
                                     (when (equal path "info/refs") ngit-http-backend--nocache)))
         ((equal path "HEAD")
          (ngit-http-backend--file-data
           "text/plain" (if (ngit-resolve-ref repo "HEAD")
                            (concat (ngit-read-ref repo "HEAD") "\n") "")))
         ((equal path "info/refs") (ngit-http-backend--info-refs repo))
         ((equal path "objects/info/packs") (ngit-http-backend--packs repo))
         (t (ngit-http-backend--write-file repo path)))))
    0))

(provide 'ngit-http-backend)
;;; ngit-http-backend.el ends here
