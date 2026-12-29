;;; ngit-sign.el --- commit and tag signing helpers -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport-process)
(require 'ngit-hook)

(defun ngit-sign--failure (status-text &optional tree-plumbing)
  "Report a signing failure using the captured signer STATUS-TEXT."
  (let (lines)
    (dolist (line (split-string status-text "\n" t))
      (unless (string-prefix-p "[GNUPG:] " line) (push line lines)))
    (let ((diagnostic (mapconcat #'identity (nreverse lines) "\n")))
    (ngit-native-write-stderr "error: gpg failed to sign the data:\n")
    (ngit-native-write-stderr (if (string-empty-p diagnostic)
                                  "(no gpg output)\n"
                                (concat diagnostic "\n")))
      (ngit-native-write-stderr "\n")
      (if tree-plumbing
          (ngit--die-with 1 "")
        (ngit--die-with 128 "fatal: failed to write commit object")))))

(defun ngit-sign--gpg (repo payload &optional key tree-plumbing)
  "Return an OpenPGP detached signature of PAYLOAD, or signal on failure.
KEY overrides user.signingKey in REPO."
  (let* ((program (or (ngit-config-get repo "gpg.program") "gpg"))
         (key (or key (ngit-config-get repo "user.signingKey")))
         (argv (append (list program "--status-fd=2" (if key "-bsau" "-bs"))
                       (and key (list key))))
         (env (ngit-hook--env-apply process-environment
                                    (ngit-hook--repository-env repo)))
         (path (make-temp-file "ngit-sign-"))
         (status-path (make-temp-file "ngit-sign-status-"))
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
                       (string-match-p "\\[GNUPG:\\] SIG_CREATED " status-text))
            (ngit-sign--failure status-text tree-plumbing))
          (ngit-native-read-bytes path 0 (ngit-native-file-size path)))
      (ngit-native-close path)
      (remhash path ngit-native--sizes)
      (ngit-delete-file path)
      (ngit-native-close status-path)
      (remhash status-path ngit-native--sizes)
      (ngit-delete-file status-path))))

(defun ngit-sign--commit-data (repo data &optional key tree-plumbing)
  "Add a Git gpgsig header signing commit DATA in REPO."
  (let* ((split (string-match "\n\n" data))
         (signature (ngit-sign--gpg repo data key tree-plumbing))
         (signature (string-trim-right signature "\n"))
         (folded (replace-regexp-in-string "\n" "\n " signature t t)))
    (unless split (ngit--die "fatal: invalid commit data"))
    (concat (substring data 0 split) "\ngpgsig " folded
            (substring data split))))

(provide 'ngit-sign)

;;; ngit-sign.el ends here
