;;; ngit-sign.el --- commit and tag signing helpers -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport-process)
(require 'ngit-hook)

(defvar ngit-sign--rebase-line nil)
(defvar ngit-hash-name)

(defun ngit-sign--failure (status-text &optional kind)
  "Report a signing failure using the captured signer STATUS-TEXT."
  (let (lines diagnostic)
    (dolist (line (split-string status-text "\n" t))
      (unless (string-prefix-p "[GNUPG:] " line) (push line lines)))
    (setq diagnostic (mapconcat #'identity (nreverse lines) "\n"))
    (ngit-native-write-stderr "error: gpg failed to sign the data:\n")
    (ngit-native-write-stderr (if (string-empty-p diagnostic)
                                  "(no gpg output)\n"
                                (concat diagnostic "\n")))
      (ngit-native-write-stderr "\n")
      (cond ((eq kind 'commit-tree) (ngit--die-with 1 ""))
            ((eq kind 'tag)
             (ngit-native-write-stderr
              "error: unable to sign the tag\nThe tag message has been left in .git/TAG_EDITMSG\n")
             (ngit--die-with 128 ""))
            ((memq kind '(cherry-pick revert))
             (ngit--die-with 128 "error: failed to write commit object\nfatal: %s failed"
                             (symbol-name kind)))
            ((eq kind 'rebase)
             (ngit-native-write-stderr "error: failed to write commit object\n")
             (when (and ngit-sign--rebase-line
                        (fboundp 'ngit-rebase-reschedule-hint))
               (ngit-rebase-reschedule-hint ngit-sign--rebase-line))
             (ngit--die-with 1 ""))
            (t (ngit--die-with 128 "fatal: failed to write commit object")))))

(defun ngit-sign--gpg (repo payload &optional key kind)
  "Return an OpenPGP detached signature of PAYLOAD, or signal on failure.
KEY overrides user.signingKey in REPO."
  (let* ((format (or (ngit-config-get repo "gpg.format") "openpgp"))
         (program (or (ngit-config-get repo
                                       (if (equal format "openpgp") "gpg.program"
                                         (concat "gpg." format ".program")))
                      (if (equal format "ssh") "ssh-keygen"
                        (if (equal format "x509") "gpgsm" "gpg"))))
         (key (or key (ngit-config-get repo "user.signingKey")))
         (ssh (equal format "ssh"))
         (env (ngit-hook--env-apply process-environment
                                    (ngit-hook--repository-env repo)))
         (path (make-temp-file "ngit-sign-"))
         (status-path (make-temp-file "ngit-sign-status-"))
         (payload-path (and ssh (make-temp-file "ngit-sign-payload-")))
         (signature-path (and ssh (concat payload-path ".sig")))
         (argv (if ssh
                   (progn
                     (unless key (ngit--die "error: user.signingKey is required for ssh signing"))
                     (ngit-write-file payload-path payload)
                     (list program "-Y" "sign" "-n" "git" "-f" key payload-path))
                 (append (list program "--status-fd=2" (if key "-bsau" "-bs"))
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
      (dolist (file (delq nil (list path status-path payload-path signature-path)))
        (ngit-native-close file)
        (remhash file ngit-native--sizes)
        (ngit-delete-file file)))))

(defun ngit-sign--commit-data (repo data &optional key kind)
  "Add a Git gpgsig header signing commit DATA in REPO."
  (let* ((split (string-match "\n\n" data))
         (signature (ngit-sign--gpg repo data key kind))
         (signature (string-trim-right signature "\n"))
         (folded (replace-regexp-in-string "\n" "\n " signature t t)))
    (unless split (ngit--die "fatal: invalid commit data"))
    (concat (substring data 0 split) "\n"
            (if (equal ngit-hash-name "sha256") "gpgsig-sha256 " "gpgsig ") folded
            (substring data split))))

(provide 'ngit-sign)

;;; ngit-sign.el ends here
