;;; ngit-upload-archive.el --- upload-archive server -*- lexical-binding: t; -*-

(require 'ngit-archive)
(require 'ngit-pack-server)
(require 'ngit-transport)

(defconst ngit-upload-archive--usage "usage: git upload-archive <repository>")

(defun ngit-upload-archive--band (conn channel bytes)
  "Send BYTES on CHANNEL in bounded sideband packets."
  (let ((offset 0) (length (string-bytes bytes)))
    (while (< offset length)
      (let ((end (min length (+ offset 16384))))
        (ngit-transport-write
         conn (ngit-tr--pkt (concat (unibyte-string channel) (substring bytes offset end))))
        (setq offset end)))))

(defun ngit-upload-archive--arguments (conn)
  "Read the remote archive arguments from CONN."
  (let (args packet)
    (while (stringp (setq packet
                          (condition-case failure
                              (ngit-tr--read conn)
                            (ngit-fatal
                             (if (string-prefix-p "fatal: unexpected EOF in Git transport" (cadr failure))
                                 (ngit--die "fatal: the remote end hung up unexpectedly")
                               (signal (car failure) (cdr failure)))))))
      (unless (string-prefix-p "argument " packet)
        (ngit--die "fatal: invalid argument '%s'" (ngit-tr--chomp packet)))
      (push (ngit-tr--chomp (substring packet 9)) args))
    (unless (eq packet 'flush)
      (ngit--die "fatal: the remote end hung up unexpectedly"))
    (nreverse args)))

(defun ngit-upload-archive-serve (conn open-repository)
  "Serve one upload-archive request on CONN."
  (let ((ngit-archive--remote t)
        (ngit-archive--diagnostic
         (lambda (message) (ngit-upload-archive--band conn 2 (ngit-refname-bytes message))))
        (data "") status)
    (ngit-transport-write conn "0008ACK\n0000")
    (condition-case err
        (let* ((repo (funcall open-repository))
               (default-directory (or (ngit-repo-toplevel repo) (ngit-repo-gitdir repo)))
               (ngit--invocation-directory default-directory)
               (options (ngit-archive--options
                         (ngit-upload-archive--arguments conn)
                         (lambda (usage) (ngit-upload-archive--band conn 1 usage)))))
          (when (plist-get options :remote) (ngit--die "fatal: Unexpected option --remote"))
          (when (plist-get options :output) (ngit--die "fatal: Unexpected option --output"))
          (when (plist-get options :exec)
            (ngit--die "fatal: the option '--exec' requires '--remote'"))
          (setq status
                (if (plist-get options :help)
                    129
                  (ngit-archive--write
                   repo options
                   (lambda (bytes)
                     (setq data (concat data (ngit-refname-bytes bytes)))
                     (let ((end (* (/ (length data) 16384) 16384)))
                       (when (> end 0)
                         (ngit-upload-archive--band conn 1 (substring data 0 end))
                         (setq data (substring data end)))))))))
      (error
       (let ((message (if (memq (car err) '(ngit-fatal ngit-dubious-ownership))
                          (cadr err)
                        (error-message-string err))))
         (unless (string-empty-p message)
           (funcall ngit-archive--diagnostic
                    (if (string-suffix-p "\n" message) message (concat message "\n")))))
       (setq status 128)))
    (ngit-upload-archive--band conn 1 data)
    (if (zerop status)
        (ngit-transport-write conn "0000")
      (ngit-upload-archive--band conn 3 "git upload-archive: archiver died with error")
      (ngit-native-write-stderr
       "fatal: sent error to the client: git upload-archive: archiver died with error\n"))
    (if (zerop status) 0 128)))

(defun ngit-cmd-upload-archive (_repo args)
  "Serve an archive for the repository in ARGS on standard descriptors."
  (when (equal args '("-h"))
    (ngit--die-with 129 "%s" ngit-upload-archive--usage))
  (setenv "GIT_NO_LAZY_FETCH" "1")
  (ngit-upload-archive-serve
   (vector 'ngit-transport 0 1 0 nil nil nil nil nil)
   (lambda ()
     (unless (= (length args) 1) (ngit--die "%s" ngit-upload-archive--usage))
     (let ((path (if (equal (car args) "") "." (car args))))
       (condition-case failure
           (ngit-pack-server-repo path)
         (ngit-fatal
          (if (string-suffix-p "does not appear to be a git repository" (cadr failure))
              (ngit--die "fatal: '%s' does not appear to be a git repository" (car args))
            (signal (car failure) (cdr failure)))))))))

(provide 'ngit-upload-archive)
;;; ngit-upload-archive.el ends here
