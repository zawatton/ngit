;;; ngit-archive-remote.el --- Archive transport and configured filters -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-config)
(require 'ngit-store)
(require 'ngit-transport)
(require 'ngit-transport-process)
(require 'ngit-paths)

(declare-function ngit--die "ngit-cli" (fmt &rest args))

(defun ngit-archive-filter (command level output produce)
  "Feed a tar stream to configured COMMAND, optionally redirected to OUTPUT."
  (let* ((command (if (>= level 0) (format "%s -%d" command level) command))
         (argv (if output
                   (list "/bin/sh" "-c" (concat "( " command " ) > \"$1\"")
                         "ngit archive filter" output)
                 (list "/bin/sh" "-c" command)))
         (conn (ngit-transport--spawn argv process-environment default-directory 'inherit))
         (done nil))
    (unwind-protect
        (progn
          (funcall produce (lambda (bytes) (ngit-transport-write conn bytes)))
          (let ((status (ngit-transport-close conn)))
            (setq done t)
            (unless (= status 0)
              (ngit--die "fatal: '%s' filter reported error" command))))
      (unless done (ngit-transport-abort conn)))))

(defun ngit-archive-remote--exchange-conn (conn args write)
  (let ((done nil))
    (unwind-protect
        (progn
          (dolist (arg args)
            (let ((packet (ngit-tr--pkt (concat "argument " arg "\n"))))
              (when (> (length packet) 65520)
                (ngit--die "fatal: archive argument exceeds packet limit"))
              (ngit-transport-write conn packet)))
          (ngit-transport-write conn "0000")
          (ngit-transport-finish-write conn)
          (let ((reply (ngit-tr--read conn)))
            (unless (equal reply "ACK\n")
              (if (and (stringp reply) (string-prefix-p "NACK " reply))
                  (ngit--die "fatal: git archive: NACK %s" (string-trim-right (substring reply 5)))
                (ngit--die "fatal: git archive: protocol error"))))
          (unless (eq (ngit-tr--read conn) 'flush)
            (ngit--die "fatal: git archive: expected a flush"))
          (let (packet)
            (while (not (eq (setq packet (ngit-tr--read conn)) 'flush))
              (unless (and (stringp packet) (> (length packet) 0))
                (ngit--die "fatal: git archive: invalid sideband packet"))
              (let ((payload (substring packet 1)))
                (pcase (aref packet 0)
                  (1 (funcall write payload))
                  (2 (ngit-native-write-stderr (concat "remote: " payload)))
                  (3 (ngit--die "fatal: sent error to the client: %s" (string-trim-right payload)))
                  (_ (ngit--die "fatal: git archive: unknown sideband channel"))))))
          (prog1 (ngit-transport-close conn) (setq done t)))
      (unless done (ngit-transport-abort conn)))))

(defun ngit-archive-remote--exchange (argv args write)
  (ngit-archive-remote--exchange-conn
   (ngit-transport--spawn argv (ngit-transport--env 0) default-directory) args write))

(defun ngit-upload-archive (path conn)
  "Serve one upload-archive request for repository PATH on CONN."
  (require 'ngit-archive)
  (require 'ngit-pack-server)
  (let (args packet)
    (condition-case err
        (progn
          (while (stringp (setq packet (ngit-tr--read conn)))
            (unless (string-prefix-p "argument " packet)
              (error "fatal: invalid upload-archive argument"))
            (push (string-trim-right (substring packet 9) "\n") args))
          (unless (eq packet 'flush) (error "fatal: missing upload-archive flush"))
          (let* ((repo (ngit-pack-server-repo path))
                 (options (ngit-archive--options (nreverse args))))
            (ngit-transport-write conn (ngit-tr--pkt "ACK\n"))
            (ngit-transport-write conn "0000")
            (condition-case err
                (progn
                  (ngit-archive--write
                   repo options
                   (lambda (bytes)
                     (let ((offset 0) (length (string-bytes bytes)))
                       (while (< offset length)
                         (let ((end (min length (+ offset 65515))))
                           (ngit-transport-write
                            conn (ngit-tr--pkt
                                  (concat (unibyte-string 1)
                                          (substring bytes offset end))))
                           (setq offset end))))))
                  (ngit-transport-write conn "0000")
                  0)
              (error
               (ngit-transport-write
                conn (ngit-tr--pkt
                      (concat (unibyte-string 3) (error-message-string err))))
               (ngit-transport-write conn "0000")
               1))))
      (error
       (ngit-transport-write conn
                             (ngit-tr--pkt (concat "NACK " (error-message-string err) "\n")))
       1))))

(defun ngit-archive-remote--local-repo (path run)
  "Run RUN in local remote PATH using the remote's Git environment."
  (let* ((base (directory-file-name
                (expand-file-name path (or ngit--invocation-directory default-directory))))
         (process-environment (ngit-transport--env 0))
         (remote
          (seq-some
           (lambda (candidate)
             (let ((default-directory (file-name-as-directory candidate)))
               (when (and (file-directory-p candidate)
                          (or (file-exists-p (expand-file-name ".git" candidate))
                              (ngit--git-directory-p default-directory default-directory)))
                 (let* ((repo (ngit-discover default-directory))
                        (actual (directory-file-name (file-truename candidate)))
                        (top (ngit-repo-toplevel repo)))
                   (when (or (equal actual (directory-file-name (file-truename (ngit-repo-gitdir repo))))
                             (and top (equal actual (directory-file-name (file-truename top)))))
                     (cons default-directory repo))))))
           (list base (concat base ".git")))))
    (if remote
        (let* ((default-directory (car remote))
               (ngit--invocation-directory default-directory))
          (funcall run (cdr remote)))
      (ngit-native-write-stderr
       (format "remote: fatal: '%s' does not appear to be a git repository        \n" path))
      (ngit-native-write-stderr
       (concat "fatal: sent error to the client: git upload-archive: archiver died with error\n"
               "remote: git upload-archive: archiver died with error\n"))
      1)))

(defun ngit-archive-remote (repo url exec args write run)
  "Archive a local remote, or request the archive over SSH."
  (let* ((url (or (ngit-config-get repo (concat "remote." url ".url")) url))
         (parsed (ngit-transport--parse-url url)))
    (pcase (car parsed)
      ('local
       (if exec
           (ngit-archive-remote--local-exec (cadr parsed) exec args write)
         (ngit-archive-remote--local-repo (cadr parsed) run)))
      ('git
       (ngit-transport-check-allowed repo "git")
       (require 'ngit-transport-git)
       (ngit-archive-remote--exchange-conn
        (ngit-git-transport-open parsed "git-upload-archive" 0) args write))
      ('ssh (ngit-archive-remote--exchange
             (ngit-transport--ssh-command repo (cdr parsed) (or exec "git-upload-archive") 0)
             args write)))))

(defun ngit-archive-remote--local-exec (path exec args write)
  "Run the explicitly selected local upload-archive executable."
  (ngit-archive-remote--exchange
   (list (ngit-transport--executable exec) path) args write))

(provide 'ngit-archive-remote)
;;; ngit-archive-remote.el ends here
