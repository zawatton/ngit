;;; ngit-sign.el --- commit and tag signing helpers -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport-process)
(require 'ngit-hook)
(require 'ngit-write)

(defvar ngit-sign--rebase-line nil)
(defvar ngit-sign--hint-emitted nil)
(defvar ngit-hash-name)
(defvar ngit-sign--config-error nil)

(defun ngit-sign--validate-min-trust (repo)
  "Reject an invalid `gpg.minTrustLevel' value in REPO."
  (let ((minimum (ngit-config-get repo "gpg.minTrustLevel")))
    (when (and minimum
               (not (member (downcase minimum)
                            '("never" "marginal" "fully" "ultimate"))))
      (let* ((file (expand-file-name "config" (ngit-repo-commondir repo)))
             (text (and (file-exists-p file)
                        (ngit-native-read-bytes file 0 (ngit-native-file-size file))))
             (line 1))
        (when text
          (catch 'found
            (dolist (entry (split-string text "\n"))
              (when (string-match-p "^[ \t]*mintrustlevel[ \t]*="
                                    (downcase entry))
                (throw 'found line))
              (setq line (1+ line)))))
        (setq ngit-sign--config-error t)
        (ngit--die-with
         128 (format "error: invalid value for 'gpg.mintrustlevel': '%s'\nfatal: bad config variable 'gpg.mintrustlevel' in file '.git/config' at line %d"
                     minimum line))))))

(defun ngit-sign--validate-format (repo)
  "Reject an unsupported signature format configured in REPO."
  (let ((format (ngit-config-get repo "gpg.format")))
    (when (and format (not (member (downcase format) '("openpgp" "x509" "ssh"))))
      (let* ((file (expand-file-name "config" (ngit-repo-commondir repo)))
             (text (and (file-exists-p file)
                        (ngit-native-read-bytes file 0 (ngit-native-file-size file))))
             (line 1))
        (when text
          (catch 'found
            (dolist (entry (split-string text "\n"))
              (when (string-match-p "^[ \t]*format[ \t]*=" (downcase entry))
                (throw 'found line))
              (setq line (1+ line)))))
        (setq ngit-sign--config-error t)
        (ngit--die-with
         128 (format "error: invalid value for 'gpg.format': '%s'\nfatal: bad config variable 'gpg.format' in file '.git/config' at line %d"
                     format line))))))

(defun ngit-sign--failure (status-text &optional kind)
  "Report a signing failure using the captured signer STATUS-TEXT."
  (let ((missing (and (string-match
                       "ngit-sign: 1: exec: \\(.*\\): not found" status-text)
                      (match-string 1 status-text)))
        (agent-missing (string-match-p
                        "Couldn't load public key \\(?:key::\\)?ssh-" status-text))
        (key-missing (and (string-match
                           "Couldn't load public key \\(.*\\): No such file or directory"
                           status-text)
                          (match-string 1 status-text))))
    (cond
     (missing
        (ngit-native-write-stderr
         (format "fatal: cannot exec '%s': No such file or directory\nerror: \n" missing)))
     (agent-missing (ngit-native-write-stderr "error: Couldn't get agent socket?\n\n"))
     (key-missing
      (ngit-native-write-stderr
       (format "error: Couldn't load public key %s: No such file or directory?\n\n"
               key-missing)))
     (t
      (ngit-native-write-stderr "error: gpg failed to sign the data:\n")
      (ngit-native-write-stderr (if (string-empty-p status-text)
                                    "(no gpg output)\n"
                                  (concat (string-trim-right status-text "\n") "\n")))
      (ngit-native-write-stderr "\n")))
    (cond ((eq kind 'commit-tree) (ngit--die-with 1 ""))
            ((eq kind 'tag)
             (ngit-native-write-stderr
              "error: unable to sign the tag\nThe tag message has been left in .git/TAG_EDITMSG\n")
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
          (t (ngit--die-with 128 "fatal: failed to write commit object")))))

(defun ngit-sign--ssh-default-key (repo)
  "Run REPO's SSH default key command and return a temporary key path."
  (let ((command (ngit-config-get repo "gpg.ssh.defaultKeyCommand")))
    (when command
      (let* ((output (make-temp-file "ngit-ssh-key-command-"))
             (env (ngit-hook--env-apply process-environment
                                        (ngit-hook--repository-env repo)))
             (status (ngit-transport-run-command
                      (list "/bin/sh" "-c"
                            "out=$1; cmd=$2; exec /bin/sh -c \"$cmd\" >\"$out\""
                            "ngit-ssh-default-key" output command)
                      env (ngit--hook-cwd repo) nil))
             (text (ngit-native-read-bytes output 0 (ngit-native-file-size output)))
             (path nil))
        (unwind-protect
            (progn
              (unless (and (zerop status) (string-prefix-p "key::" text))
                (ngit--die "error: gpg.ssh.defaultKeyCommand did not return a key"))
              (setq path (make-temp-file "ngit-ssh-signing-key-"))
              (ngit-write-file path (substring text 5))
              path)
          (ngit-native-close output)
          (remhash output ngit-native--sizes)
          (ngit-delete-file output))))))

(defun ngit-sign--gpg (repo payload &optional key kind)
  "Return an OpenPGP detached signature of PAYLOAD, or signal on failure.
KEY overrides user.signingKey in REPO."
  (ngit-sign--validate-format repo)
  (ngit-sign--validate-min-trust repo)
  (let* ((format (or (ngit-config-get repo "gpg.format") "openpgp"))
         (program (or (ngit-config-get repo (concat "gpg." format ".program"))
                      (and (equal format "openpgp")
                           (ngit-config-get repo "gpg.program"))
                      (if (equal format "ssh") "ssh-keygen"
                        (if (equal format "x509") "gpgsm" "gpg"))))
         (key (or key (ngit-config-get repo "user.signingKey")
                  (unless (equal format "ssh")
                    (format "%s <%s>"
                            (or (getenv "GIT_COMMITTER_NAME")
                                (ngit-config-get repo "user.name") "")
                            (or (getenv "GIT_COMMITTER_EMAIL")
                                (ngit-config-get repo "user.email") "")))))
         (key (and key (not (string-empty-p key)) key))
         (ssh (equal format "ssh"))
         (default-key (and ssh (null key) (ngit-sign--ssh-default-key repo)))
         (key (or key default-key))
         (key (and key (if (and ssh (string-prefix-p "ssh-" key))
                           (concat "key::" key) key)))
         (env (ngit-hook--env-apply process-environment
                                    (ngit-hook--repository-env repo)))
         (path (make-temp-file "ngit-sign-"))
         (status-path (make-temp-file "ngit-sign-status-"))
         (payload-path (and ssh (make-temp-file "ngit-sign-payload-")))
         (signature-path (and ssh (concat payload-path ".sig")))
         (argv (if ssh
                   (progn
                     (when (and (eq kind 'push) key
                                (not (string-prefix-p "key::" key))
                                (not (string-prefix-p "ssh-" key))
                                (not (file-exists-p key)))
                       (ngit-native-write-stderr
                        (format "ssh-keygen: %s No such file or directory\r\nfatal: failed to get the ssh fingerprint for key %s Success\nfatal: the remote end hung up unexpectedly\n"
                                key key))
                       (ngit--die-with 128 ""))
                     (unless key
                       (cond
                        ((eq kind 'tag)
                         (ngit-native-write-stderr
                          "error: user.signingKey needs to be set for ssh signing\nerror: unable to sign the tag\nThe tag message has been left in .git/TAG_EDITMSG\n")
                         (ngit--die-with 128 ""))
                        ((eq kind 'push)
                         (ngit-native-write-stderr
                          "ssh-keygen: : No such file or directory\r\nfatal: failed to get the ssh fingerprint for key '': Success\nfatal: the remote end hung up unexpectedly\n")
                         (ngit--die-with 128 ""))
                        ((memq kind '(cherry-pick revert))
                         (ngit-native-write-stderr
                          (format "error: user.signingKey needs to be set for ssh signing\nerror: failed to write commit object\nfatal: %s failed\n"
                                  (symbol-name kind)))
                         (ngit--die-with 128 ""))
                        ((eq kind 'rebase)
                         (ngit-native-write-stderr
                          "error: user.signingKey needs to be set for ssh signing\nerror: failed to write commit object\n")
                         (when (and ngit-sign--rebase-line
                                    (fboundp 'ngit-rebase-reschedule-hint))
                           (ngit-rebase-reschedule-hint ngit-sign--rebase-line)
                           (setq ngit-sign--hint-emitted t))
                         (ngit--die-with 1 ""))
                        ((eq kind 'commit)
                         (ngit-native-write-stderr
                          "error: user.signingKey needs to be set for ssh signing\nfatal: failed to write commit object\n")
                         (ngit--die-with 128 ""))
                        (t (ngit--die-with 1
                                           "error: user.signingKey needs to be set for ssh signing"))))
                     (ngit-write-file payload-path payload)
                     (list program "-Y" "sign" "-n" "git" "-f" key payload-path))
                 (append (list program "--status-fd=2" "-bsau")
                         (and key (list key)))))
         (command (append
                   (list "/bin/sh" "-c"
                         "out=$1; err=$2; shift 2; exec \"$@\" >\"$out\" 2>\"$err\""
                         "ngit-sign" path status-path)
                   argv)))
    (unwind-protect
        (let* ((status (ngit-transport-run-command
                        command env (ngit--hook-cwd repo) payload))
               (status-text
                (ngit-native-read-bytes status-path 0
                                        (ngit-native-file-size status-path))))
          (unless (and (zerop status)
                       (or ssh (string-match-p "\\[GNUPG:\\] SIG_CREATED " status-text)))
            (ngit-sign--failure status-text kind))
          (if ssh
              (ngit-native-read-bytes signature-path 0
                                      (ngit-native-file-size signature-path))
            (ngit-native-read-bytes path 0 (ngit-native-file-size path))))
      (dolist (file (delq nil (list path status-path payload-path signature-path default-key)))
        (ngit-native-close file)
        (remhash file ngit-native--sizes)
        (ngit-delete-file file)))))

(defun ngit-sign--commit-data (repo data &optional key kind)
  "Add a Git gpgsig header signing commit DATA in REPO."
  (let* ((split (string-match "\n\n" data))
         (signature (ngit-sign--gpg repo data key (or kind 'commit)))
         (signature (string-trim-right signature "\n"))
         (folded (replace-regexp-in-string "\n" "\n " signature t t)))
    (unless split (ngit--die "fatal: invalid commit data"))
    (concat (substring data 0 split) "\n"
            (if (equal ngit-hash-name "sha256") "gpgsig-sha256 " "gpgsig ") folded
            (substring data split))))

(provide 'ngit-sign)

;;; ngit-sign.el ends here
