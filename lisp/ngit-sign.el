;;; ngit-sign.el --- commit and tag signing helpers -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport-process)
(require 'ngit-hook)
(require 'ngit-write)

(defvar ngit-sign--rebase-line nil)
(defvar ngit-sign--hint-emitted nil)
(defvar ngit-hash-name)
(defvar ngit-sign--config-error nil)

(defun ngit-sign--invalid-config (entry kind)
  "Report a missing or invalid signing configuration ENTRY for KIND."
  (let* ((key (car entry))
         (value (cdr entry))
         (origin (and ngit--config-entry-origins
                      (gethash entry ngit--config-entry-origins)))
         (location (if (consp origin) (car origin) origin))
         (line (and (consp origin) (cdr origin))))
    (setq ngit-sign--config-error t)
    (ngit--die-with
     128 "%s\n%s%s"
     (if (eq value t)
         (format "error: missing value for '%s'" key)
       (format "error: invalid value for '%s': '%s'" key value))
     (cond ((equal location "command line:")
            (format "fatal: unable to parse '%s' from command-line config" key))
           ((and location (string-prefix-p "file:" location))
            (format "fatal: bad config variable '%s' in file '%s' at line %d"
                    key (substring location 5) (or line 1)))
           (t (format "fatal: bad config variable '%s'" key)))
     (if (eq kind 'push) "\nfatal: the remote end hung up unexpectedly" ""))))

(defun ngit-sign--validate-config (repo &optional kind)
  "Check signing configuration entries in Git's reading order."
  (dolist (entry (ngit-config-entries repo))
    (let ((key (car entry))
          (value (cdr entry)))
      (when (cond
             ((equal key "gpg.format")
              (not (member value '("openpgp" "x509" "ssh"))))
             ((equal key "gpg.mintrustlevel")
              (not (and (stringp value)
                        (member (downcase value)
                                '("undefined" "never" "marginal" "fully" "ultimate")))))
             ((member key '("user.signingkey" "gpg.program" "gpg.openpgp.program"
                            "gpg.x509.program" "gpg.ssh.program" "gpg.ssh.defaultkeycommand"
                            "gpg.ssh.allowedsignersfile" "gpg.ssh.revocationfile"))
              (eq value t)))
        (ngit-sign--invalid-config entry kind)))))

(defun ngit-sign--format (repo)
  "Return REPO's validated signing format."
  (or (ngit-config-get repo "gpg.format") "openpgp"))

(declare-function ngit-tag--message-location "ngit-tag" (repo))

(defun ngit-sign--failure (repo status-text kind ssh)
  "Report signing failure for KIND using STATUS-TEXT from the signing program."
  (if ssh
      (ngit-native-write-stderr
       (concat "error: " (replace-regexp-in-string "\r" "?" status-text t t) "\n"))
    (ngit-native-write-stderr
     (concat "error: gpg failed to sign the data:\n"
             (if (string-empty-p status-text)
                 "(no gpg output)\n"
               (concat (string-trim-right status-text "\n") "\n\n")))))
  (ngit-sign--abort repo kind))

(defun ngit-sign--abort (repo kind)
  "Abort KIND after a signing failure has been reported."
    (cond ((eq kind 'commit-tree) (ngit--die-with 1 ""))
            ((eq kind 'tag)
             (ngit-native-write-stderr
              (format "error: unable to sign the tag\nThe tag message has been left in %s\n"
                      (ngit-tag--message-location repo)))
             (ngit--die-with 128 ""))
            ((eq kind 'push)
             (ngit-native-write-stderr
              "fatal: failed to sign the push certificate\nfatal: the remote end hung up unexpectedly\n")
             (ngit--die-with 128 ""))
            ((memq kind '(cherry-pick revert))
             (ngit--die-with 128 "error: failed to write commit object\nfatal: %s failed"
                             (symbol-name kind)))
            ((eq kind 'rebase)
             (ngit-native-write-stderr "error: failed to write commit object\n")
             (when (and ngit-sign--rebase-line
                        (fboundp 'ngit-rebase-reschedule-hint))
               (ngit-rebase-reschedule-hint ngit-sign--rebase-line)
               (setq ngit-sign--hint-emitted t))
             (ngit--die-with 1 ""))
          (t (ngit--die-with 128 "fatal: failed to write commit object"))))

(defun ngit-sign--run-program (argv env cwd input stdout stderr)
  "Run a signer or verifier with STDOUT and STDERR captured in files.
Return nil when the program could not be launched."
  (if (and (fboundp 'ngit-windows-p) (ngit-windows-p))
      (ngit-transport-run-command
       (append (list "/bin/sh" "-c"
                     "out=$1; err=$2; shift 2; exec \"$@\" >\"$out\" 2>\"$err\""
                     "ngit-signature" stdout stderr)
               argv)
       env cwd input)
    (let* ((program (car argv))
           (process-environment env)
           (default-directory cwd)
           (executable (if (string-search "/" program) program
                         (require 'ngit-exec-path)
                         (ngit-exec-path-find-command program)))
           (fds nil))
      (if (not executable)
          (progn
            (ngit-native-write-stderr
             (format "error: cannot run %s: No such file or directory\n" program))
            nil)
        (unwind-protect
            (progn
              (dolist (path (list stdout stderr))
                (let ((fd (ngit-native-fd-open path #o2001001)))
                  (when (< fd 0)
                    (ngit--die "fatal: cannot open '%s': %s"
                               path (ngit-transport--errno-string (- fd))))
                  (push fd fds)))
              (let ((command (cons executable (cdr argv))))
                (ngit-transport-run-command command env cwd input (cons "/bin/sh" command) nil
                                            (list (cadr fds) (car fds) program))))
          (dolist (fd fds) (ngit-native-fd-close fd)))))))

(defun ngit-sign--program (repo format)
  "Return REPO's signing program for FORMAT."
  (let ((program nil))
    (if (equal format "openpgp")
        (progn
          (dolist (entry (ngit-config-entries repo))
            (when (member (car entry) '("gpg.program" "gpg.openpgp.program"))
              (setq program (cdr entry))))
          (or program "gpg"))
      (or (ngit-config-get repo (concat "gpg." format ".program"))
          (if (equal format "ssh") "ssh-keygen" "gpgsm")))))

(declare-function ngit-cli--split-command-line "ngit-cli" (value description))

(defun ngit-sign--ssh-default-key (repo kind)
  "Return the first public key from REPO's SSH default key command."
  (let ((command (ngit-config-get repo "gpg.ssh.defaultKeyCommand")))
    (unless command
      (ngit--die
       (concat "fatal: either user.signingkey or gpg.ssh.defaultKeyCommand needs to be configured"
               (if (eq kind 'push) "\nfatal: the remote end hung up unexpectedly" ""))))
    (let* ((argv (ngit-cli--split-command-line command "malformed build-time gpg.ssh.defaultKeyCommand"))
           (output (make-temp-file "ngit-ssh-key-command-"))
           (errors (make-temp-file "ngit-ssh-key-command-err-"))
           (env (ngit-hook--env-apply process-environment
                                      (ngit-hook--repository-env repo))))
      (unwind-protect
          (let* ((status (ngit-sign--run-program argv env (ngit--hook-cwd repo) nil output errors))
                 (text (ngit-native-read-bytes output 0 (ngit-native-file-size output))))
            (if (and status (zerop status) (string-prefix-p "key::" text))
                (substring text 0 (string-search "\n" text))
              (ngit-native-write-stderr
               (format "warning: gpg.ssh.defaultKeyCommand %s: %s %s\n"
                       (if (and status (zerop status)) "succeeded but returned no keys" "failed")
                       (ngit-native-read-bytes errors 0 (ngit-native-file-size errors))
                       text))
              nil))
        (dolist (path (list output errors))
          (ngit-native-close path)
          (remhash path ngit-native--sizes)
          (ngit-delete-file path))))))

(defun ngit-sign--key (repo format override kind)
  "Return the signing key selected by OVERRIDE and REPO for FORMAT and KIND."
  (or override (ngit-config-get repo "user.signingKey")
      (if (equal format "ssh")
          (ngit-sign--ssh-default-key repo kind)
        (require 'ngit-commit)
        (let ((ident (ngit-ident repo "COMMITTER")))
          (substring ident 0 (string-match " [0-9]+ [+-][0-9]+\\'" ident))))))

(defun ngit-sign--ssh-literal-key (key)
  "Return public key text if KEY is inline."
  (cond ((string-prefix-p "key::" key) (substring key 5))
        ((string-prefix-p "ssh-" key) key)))

(defun ngit-sign--push-identity (repo)
  "Return the pusher identity and signing key for REPO."
  (ngit-sign--validate-config repo 'push)
  (let* ((format (ngit-sign--format repo))
         (key (ngit-sign--key repo format nil 'push)))
    (if (not (equal format "ssh"))
        (list key key)
      (let* ((key (or key ""))
             (literal (ngit-sign--ssh-literal-key key))
             (output (make-temp-file "ngit-ssh-fingerprint-"))
             (key-file (and literal (make-temp-file "ngit-ssh-push-key-")))
             (env (ngit-hook--env-apply process-environment
                                        (ngit-hook--repository-env repo))))
        (unwind-protect
            (progn
              (when key-file (ngit-write-file key-file literal))
              (let* ((status (ngit-transport-run-command
                              (list "/bin/sh" "-c"
                                    "out=$1; shift; exec ssh-keygen -lf \"$1\" >\"$out\""
                                    "ngit-ssh-fingerprint" output (or key-file key))
                              env (ngit--hook-cwd repo) nil))
                     (text (ngit-native-read-bytes output 0 (ngit-native-file-size output))))
                (unless (and (zerop status) (string-match "\\`[0-9]+ \\([^ ]+\\)" text))
                  (ngit--die "fatal: failed to get the ssh fingerprint for key '%s': Success\nfatal: the remote end hung up unexpectedly"
                             key))
                (list (concat (match-string 1 text) " ") key)))
          (dolist (path (delq nil (list output key-file)))
            (ngit-native-close path)
            (remhash path ngit-native--sizes)
            (ngit-delete-file path)))))))

(defun ngit-sign--gpg (repo payload &optional key kind)
  "Return a detached signature of PAYLOAD, or signal on failure.
KEY overrides user.signingKey in REPO."
  (ngit-sign--validate-config repo kind)
  (let* ((format (ngit-sign--format repo))
         (program (ngit-sign--program repo format))
         (ssh (equal format "ssh"))
         (key (ngit-sign--key repo format key kind)))
    (when (and ssh (or (not key) (string-empty-p key)))
      (ngit-native-write-stderr "error: user.signingKey needs to be set for ssh signing\n")
      (ngit-sign--abort repo kind))
    (let* ((env (ngit-hook--env-apply process-environment
                                      (ngit-hook--repository-env repo)))
           (literal (and ssh (ngit-sign--ssh-literal-key key)))
           (path (make-temp-file "ngit-sign-"))
           (status-path (make-temp-file "ngit-sign-status-"))
           (payload-path (and ssh (make-temp-file ".git_signing_buffer_tmp")))
           (signature-path (and ssh (concat payload-path ".sig")))
           (key-file (and literal (make-temp-file ".git_signing_key_tmp")))
           (argv (if ssh
                     (append (list program "-Y" "sign" "-n" "git" "-f"
                                   (or key-file (if (string-prefix-p "~/" key)
                                                    (expand-file-name key) key)))
                             (and literal (list "-U")) (list payload-path))
                   (list program "--status-fd=2" "-bsau" key))))
      (unwind-protect
          (progn
            (when key-file (ngit-write-file key-file literal))
            (when ssh (ngit-write-file payload-path payload))
            (let* ((status (ngit-sign--run-program
                            argv env (ngit--hook-cwd repo) (unless ssh payload)
                            path status-path))
                   (status-text (ngit-native-read-bytes
                                 status-path 0 (ngit-native-file-size status-path))))
              (when ssh
                (ngit--emit (ngit-native-read-bytes path 0 (ngit-native-file-size path))))
              (unless (and status (zerop status)
                           (or ssh (string-match-p "\\[GNUPG:\\] SIG_CREATED " status-text)))
                (ngit-sign--failure repo status-text kind ssh))
              (let ((signed-path (or signature-path path)))
                (when (and ssh (not (file-exists-p signed-path)))
                  (ngit-native-write-stderr
                   (format "error: failed reading ssh signing data buffer from '%s': No such file or directory\n"
                           signed-path))
                  (ngit-sign--abort repo kind))
                (ngit-native-read-bytes signed-path 0 (ngit-native-file-size signed-path)))))
        (dolist (file (delq nil (list path status-path payload-path signature-path key-file)))
          (ngit-native-close file)
          (remhash file ngit-native--sizes)
          (ngit-delete-file file))))))

(defun ngit-sign--commit-data (repo data &optional key kind)
  "Add a Git gpgsig header signing commit DATA in REPO."
  (let* ((split (string-match "\n\n" data))
         (signature (ngit-sign--gpg repo data (and key (not (string-empty-p key)) key)
                                    (or kind 'commit)))
         (signature (string-trim-right signature "\n"))
         (folded (replace-regexp-in-string "\n" "\n " signature t t)))
    (unless split (ngit--die "fatal: invalid commit data"))
    (concat (substring data 0 split) "\n"
            (if (equal ngit-hash-name "sha256") "gpgsig-sha256 " "gpgsig ") folded
            (substring data split))))

(provide 'ngit-sign)

;;; ngit-sign.el ends here
