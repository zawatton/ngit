;;; ngit-sign.el --- commit and tag signing helpers -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport-process)
(require 'ngit-hook)

(defun ngit-sign--gpg (repo payload &optional key)
  "Return an OpenPGP detached signature of PAYLOAD, or signal on failure.
KEY overrides user.signingKey in REPO."
  (let* ((program (or (ngit-config-get repo "gpg.program") "gpg"))
         (key (or key (ngit-config-get repo "user.signingKey")))
         (argv (append (list program "--status-fd=2" (if key "-bsau" "-bs"))
                       (and key (list key))))
         (env (ngit-hook--env-apply process-environment
                                    (ngit-hook--repository-env repo)))
         (path (make-temp-file "ngit-sign-"))
         (command (append
                   (list "/bin/sh" "-c"
                         "out=$1; shift; exec \"$@\" >\"$out\""
                         "ngit-sign" path)
                   argv)))
    (unwind-protect
        (let ((status (ngit-transport-run-command
                       command env (ngit--hook-cwd repo) payload)))
          (unless (zerop status)
            (ngit--die "error: gpg failed to sign the data"))
          (ngit-native-read-bytes path 0 (ngit-native-file-size path)))
      (ngit-native-close path)
      (remhash path ngit-native--sizes)
      (ngit-delete-file path))))

(defun ngit-sign--commit-data (repo data &optional key)
  "Add a Git gpgsig header signing commit DATA in REPO."
  (let* ((split (string-match "\n\n" data))
         (signature (ngit-sign--gpg repo data key))
         (signature (string-trim-right signature "\n"))
         (folded (replace-regexp-in-string "\n" "\n " signature t t)))
    (unless split (ngit--die "fatal: invalid commit data"))
    (concat (substring data 0 split) "\ngpgsig " folded
            (substring data split))))

(provide 'ngit-sign)

;;; ngit-sign.el ends here
