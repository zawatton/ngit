;;; ngit-push-certificate.el --- Signed push requests -*- lexical-binding: t; -*-

(require 'ngit-transport-process)
(require 'ngit-config)

(declare-function ngit-ident "ngit-commit" (repo who &optional allow-default))
(declare-function ngit--split-ident "ngit-cli" (ident))
(declare-function ngit-tr--pkt "ngit-transport" (text))

(defun ngit-push-certificate--signature (repo body key)
  (let* ((format (or (ngit-config-get repo "gpg.format") "openpgp"))
         (program (pcase format
                    ("openpgp" (or (ngit-config-get repo "gpg.openpgp.program")
                                   (ngit-config-get repo "gpg.program") "gpg"))
                    ("x509" (or (ngit-config-get repo "gpg.x509.program") "gpgsm"))
                    (_ (ngit--die "fatal: unsupported push signing format '%s'" format))))
         (executable (ngit-transport--executable program))
         (directory (make-temp-file "ngit-push-sign-" t))
         (input (expand-file-name "certificate" directory))
         (output (expand-file-name "signature" directory))
         (diagnostics (expand-file-name "diagnostics" directory)))
    (unwind-protect
        (progn
          (ngit-write-file input body)
          (let* ((command (list "/bin/sh" "-c"
                                "in=$1; out=$2; err=$3; shift 3; exec \"$@\" <\"$in\" >\"$out\" 2>\"$err\""
                                "ngit-sign" input output diagnostics executable "--status-fd=2" "-bsau" key))
                 (status (ngit-transport-run-command command process-environment default-directory nil))
                 (report (when (file-exists-p diagnostics) (ngit--read-file diagnostics)))
                 (signature (when (file-exists-p output) (ngit--read-file output))))
            (unless (and (= status 0) report (string-match-p "^\\[GNUPG:\\] SIG_CREATED " report)
                         signature (not (string-empty-p signature)))
              (ngit-native-write-stderr
               (concat "error: gpg failed to sign the data:\n" report "\n"))
              (ngit-native-write-stderr "fatal: failed to sign the push certificate\n")
              (ngit--die-with 128 ""))
            (replace-regexp-in-string "\r\n" "\n" signature t t)))
      (ngit-delete-directory directory t))))

(defun ngit-push-certificate-packets (repo url nonce options updates capabilities)
  "Sign UPDATES and return the packet lines for a push to URL."
  (require 'ngit-commit)
  (let* ((ident (let ((process-environment (copy-sequence process-environment)))
                  (setenv "GIT_COMMITTER_DATE" nil)
                  (ngit-ident repo "COMMITTER")))
         (key (or (ngit-config-get repo "user.signingKey") (car (ngit--split-ident ident))))
         (body (concat "certificate version 0.1\npusher " ident "\n"
                       "pushee " url "\n"
                       (unless (string-empty-p nonce) (concat "nonce " nonce "\n"))
                       (mapconcat (lambda (option) (concat "push-option " option "\n")) options "")
                       "\n" (mapconcat (lambda (update) (concat update "\n")) updates "")))
         (signature (ngit-push-certificate--signature repo body key)))
    (append
     (list (ngit-tr--pkt (concat "push-cert\0 " capabilities)))
     (mapcar (lambda (line) (ngit-tr--pkt (concat line "\n")))
             (split-string (string-remove-suffix "\n" (concat body signature)) "\n" nil))
     (list (ngit-tr--pkt "push-cert-end\n")))))

(provide 'ngit-push-certificate)
;;; ngit-push-certificate.el ends here
