;;; ngit-daemon.el --- Git daemon inetd service -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport)

(defconst ngit-daemon--usage
  (concat "usage: git daemon [--verbose] [--syslog] [--export-all]\n"
          "           [--timeout=<n>] [--init-timeout=<n>] [--max-connections=<n>]\n"
          "           [--strict-paths] [--base-path=<path>] [--base-path-relaxed]\n"
          "           [--user-path | --user-path=<path>]\n"
          "           [--interpolated-path=<path>]\n"
          "           [--reuseaddr] [--pid-file=<file>]\n"
          "           [--(enable|disable|allow-override|forbid-override)=<service>]\n"
          "           [--access-hook=<path>]\n"
          "           [--inetd | [--listen=<host_or_ipaddr>] [--port=<n>]\n"
          "                      [--detach] [--user=<user> [--group=<group>]]\n"
          "           [--log-destination=(stderr|syslog|none)]\n"
          "           [<directory>...]\n"))

(defun ngit-daemon--read-request (conn)
  "Read one bounded Git daemon request from CONN."
  (let ((header (ngit-transport-read conn 4)))
    (unless (and header (ngit-hex-p header 4))
      (error "fatal: invalid daemon request"))
    (let ((length (string-to-number header 16)))
      (unless (and (>= length 4) (<= length 65520))
        (error "fatal: invalid daemon request length"))
      (or (ngit-transport-read conn (- length 4))
          (error "fatal: truncated daemon request")))))

(defun ngit-daemon--reply-error (conn message)
  (ngit-transport-write conn (ngit-tr--pkt (concat "ERR " message "\n"))))

(defun ngit-daemon--inside-p (base path)
  (or (equal base path)
      (string-prefix-p (file-name-as-directory base) (file-name-as-directory path))))

(defun ngit-daemon--resolve-path (base request strict folders)
  "Resolve REQUEST under BASE and enforce STRICT and FOLDERS."
  (let* ((raw (decode-coding-string request 'utf-8))
         (_ (when (or (string-empty-p raw) (string-prefix-p "//" raw)
                      (member ".." (split-string raw "/")))
              (error "access denied")))
         (relative (if (string-prefix-p "/" raw) (substring raw 1) raw))
         (candidate (expand-file-name relative base))
         (resolved (condition-case nil (file-truename candidate)
                     (file-error (error "repository does not exist"))))
         (allowed (or (null folders)
                      (seq-some (lambda (folder)
                                  (ngit-daemon--inside-p
                                   (file-truename (expand-file-name folder base)) resolved))
                                folders))))
    (unless (and (ngit-daemon--inside-p base resolved)
                 (file-directory-p resolved)
                 (or (not strict) allowed))
      (error "access denied"))
    resolved))

(defun ngit-daemon--exported-p (path export-all)
  (or export-all
      (file-exists-p (expand-file-name "git-daemon-export-ok" path))
      (file-exists-p (expand-file-name ".git/git-daemon-export-ok" path))))

(defun ngit-daemon--serve (service path conn enabled export-all)
  (unless (member service '("git-upload-pack" "git-receive-pack"))
    (error "service not supported"))
  (unless (member service enabled)
    (error "service not enabled"))
  (unless (ngit-daemon--exported-p path export-all)
    (error "repository not exported"))
  (if (equal service "git-upload-pack")
      (progn (require 'ngit-upload-pack) (ngit-upload-pack (list path)))
    (require 'ngit-receive-pack)
    (ngit-receive-pack (list path))))

(defun ngit-cmd-daemon (_repo args)
  "Serve a single Git daemon request in inetd mode."
  (let ((base default-directory) (inetd nil) (strict nil) (export-all nil)
        (enabled '("git-upload-pack")) (folders nil) (literal nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help"))
          (require 'ngit-cli-usage)
          (ngit-cli-usage--exit "daemon"))
         ((equal arg "--inetd") (setq inetd t))
         ((equal arg "--export-all") (setq export-all t))
         ((equal arg "--strict-paths") (setq strict t))
         ((equal arg "--base-path-relaxed") nil)
         ((equal arg "--base-path")
          (setq base (or (pop args) (ngit--option-missing "daemon" arg))))
         ((string-prefix-p "--base-path=" arg)
          (setq base (substring arg (length "--base-path="))))
         ((equal arg "--enable=receive-pack")
          (cl-pushnew "git-receive-pack" enabled :test #'equal))
         ((equal arg "--enable=upload-pack")
          (cl-pushnew "git-upload-pack" enabled :test #'equal))
         ((equal arg "--disable=upload-pack")
          (setq enabled (delete "git-upload-pack" enabled)))
         ((equal arg "--disable=receive-pack")
          (setq enabled (delete "git-receive-pack" enabled)))
         ((string-prefix-p "--allow-override=" arg)
          (unless (member (substring arg 17) '("uploadpack" "receivepack"))
            (ngit--die "fatal: invalid daemon service '%s'" (substring arg 17))))
         ((string-prefix-p "--forbid-override=" arg)
          (unless (member (substring arg 18) '("uploadpack" "receivepack"))
            (ngit--die "fatal: invalid daemon service '%s'" (substring arg 18))))
         ((string-prefix-p "--" arg)
          (ngit--die-with 129 "error: unknown option `%s'" arg))
         (t (push arg folders)))))
    (unless inetd (ngit--die "fatal: only --inetd mode is available"))
    (setq base (file-name-as-directory (file-truename base)))
    (let* ((conn (vector 'ngit-transport 0 1 0 nil nil nil nil nil))
           (request (ngit-daemon--read-request conn))
           (space (string-search " " request))
           (nul (string-search "\0" request))
           service path)
      (unless (and space nul (> nul space)) (error "fatal: invalid daemon request"))
      (setq service (substring request 0 space)
            path (ngit-daemon--resolve-path base (substring request (1+ space) nul)
                                            strict folders))
      (condition-case err
          (ngit-daemon--serve service path conn enabled export-all)
        (error
         (let ((message (error-message-string err)))
           (ngit-daemon--reply-error conn message)
           (ngit--die "fatal: %s" message)))))))

(provide 'ngit-daemon)
;;; ngit-daemon.el ends here
