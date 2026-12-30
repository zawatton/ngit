;;; ngit-push-certificate.el --- Signed push requests -*- lexical-binding: t; -*-

(require 'ngit-transport-process)
(require 'ngit-config)
(require 'ngit-write)

(declare-function ngit-ident "ngit-commit" (repo who &optional allow-default))
(declare-function ngit--split-ident "ngit-cli" (ident))
(declare-function ngit-tr--pkt "ngit-transport" (text))

(defun ngit-push-certificate--program (repo format)
  (pcase format
    ("openpgp" (or (ngit-config-get repo "gpg.openpgp.program")
                   (ngit-config-get repo "gpg.program") "gpg"))
    ("x509" (or (ngit-config-get repo "gpg.x509.program") "gpgsm"))
    ("ssh" (or (ngit-config-get repo "gpg.ssh.program") "ssh-keygen"))
    (_ (ngit--die "fatal: unsupported push signing format '%s'" format))))

(defun ngit-push-certificate--ssh-command (command input output &optional diagnostics)
  "Run COMMAND with INPUT and capture its standard output."
  (ngit-transport-run-command
   (append (list "/bin/sh" "-c"
                 "in=$1; out=$2; err=$3; shift 3; exec \"$@\" <\"$in\" >\"$out\" 2>\"$err\""
                 "ngit-ssh-signature" input output (or diagnostics "/dev/null"))
           command)
   process-environment default-directory nil))

(defun ngit-push-certificate--ssh-signature (repo program body key directory)
  "Sign BODY under the Git namespace using the configured SSH KEY."
  (let ((input (expand-file-name "certificate" directory))
        (output (expand-file-name "output" directory))
        (diagnostics (expand-file-name "diagnostics" directory))
        (public-key (expand-file-name "signing.pub" directory)))
    (unless (and key (not (string-empty-p key)))
      (let ((command (ngit-config-get repo "gpg.ssh.defaultkeycommand")))
        (unless command
          (ngit--die "fatal: either user.signingkey or gpg.ssh.defaultKeyCommand needs to be configured"))
        (when (= 0 (ngit-push-certificate--ssh-command
                    (list "/bin/sh" "-c" command) "/dev/null" output diagnostics))
          (setq key (car (split-string (ngit--read-file output) "\n" t))))
        (unless (and key (not (string-empty-p key)))
          (ngit--die "fatal: gpg.ssh.defaultKeyCommand failed to return a key"))))
    (let* ((inline (or (string-prefix-p "key::" key) (string-prefix-p "ssh-" key)))
           (key-file (if inline public-key (expand-file-name key))))
      (when inline
        (ngit-write-file key-file (concat (string-remove-prefix "key::" key) "\n")))
      (ngit-write-file input body)
      (let ((status (ngit-push-certificate--ssh-command
                     (list program "-Y" "sign" "-n" "git" "-f" key-file input)
                     "/dev/null" output diagnostics))
            (signature (concat input ".sig")))
        (unless (and (= status 0) (file-readable-p signature))
          (when (file-readable-p diagnostics)
            (let ((report (ngit--read-file diagnostics)))
              (unless (string-empty-p report)
                (ngit-native-write-stderr (concat "error: " report "\n")))))
          (ngit--die "fatal: failed to sign the push certificate"))
        (ngit--read-file signature)))))

(defun ngit-push-certificate--signature (repo body key)
  (let* ((format (or (ngit-config-get repo "gpg.format") "openpgp"))
         (executable (ngit-transport--executable (ngit-push-certificate--program repo format)))
         (directory (make-temp-file "ngit-push-sign-" t))
         (input (expand-file-name "certificate" directory))
         (output (expand-file-name "signature" directory))
         (diagnostics (expand-file-name "diagnostics" directory)))
    (unwind-protect
        (if (equal format "ssh")
            (ngit-push-certificate--ssh-signature repo executable body key directory)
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
         (key (or (ngit-config-get repo "user.signingKey")
                  (unless (equal (ngit-config-get repo "gpg.format") "ssh")
                    (car (ngit--split-ident ident)))))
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

(defun ngit-push-certificate-nonce (repo seed)
  "Return a timestamped nonce scoped to the repository and configured SEED."
  (let* ((stamp (number-to-string (floor (float-time))))
         (input (ngit-refname-bytes (concat (ngit-repo-gitdir repo) ":" stamp)))
         (key (ngit-refname-bytes seed))
         (inner (make-string 64 #x36))
         (outer (make-string 64 #x5c)))
    (when (> (length key) 64)
      (setq key (secure-hash 'sha1 key nil nil t)))
    (dotimes (i (length key))
      (aset inner i (logxor (aref inner i) (aref key i)))
      (aset outer i (logxor (aref outer i) (aref key i))))
    (concat stamp "-"
            (secure-hash 'sha1 (concat outer (secure-hash 'sha1 (concat inner input) nil nil t))))))

(defun ngit-push-certificate-decode (lines)
  "Separate an incoming certificate's headers, updates and detached signature."
  (let* ((separator (cl-position "" lines :test #'equal))
         (signature (cl-position-if
                     (lambda (line)
                       (member line '("-----BEGIN PGP SIGNATURE-----" "-----BEGIN SIGNED MESSAGE-----" "-----BEGIN SSH SIGNATURE-----")))
                     lines))
         (headers (and separator (cl-subseq lines 1 separator)))
         (nonce (seq-find (lambda (line) (string-prefix-p "nonce " line)) headers)))
    (unless (and (equal (car lines) "certificate version 0.1")
                 separator signature (> signature separator)
                 (seq-some (lambda (line) (string-prefix-p "pusher " line)) headers))
      (ngit--die "fatal: invalid push certificate"))
    (list :signed-data (mapconcat (lambda (line) (concat line "\n"))
                                  (cl-subseq lines 0 signature) "")
          :signature (mapconcat (lambda (line) (concat line "\n")) (nthcdr signature lines) "")
          :commands (cl-subseq lines (1+ separator) signature)
          :options (delq nil (mapcar (lambda (line)
                                      (when (string-prefix-p "push-option " line) (substring line 12)))
                                    headers))
          :nonce (and nonce (substring nonce 6)))))

(defun ngit-push-certificate--verify-ssh (repo data signature)
  "Verify an SSH signature and return its hook status, key and signer."
  (let* ((configured (ngit-config-get repo "gpg.ssh.allowedsignersfile"))
         (allowed (and configured (expand-file-name configured)))
         (revocation (ngit-config-get repo "gpg.ssh.revocationfile"))
         (revoked (and revocation (expand-file-name revocation))))
    (when (and revoked (not (file-regular-p revoked)))
      (ngit-native-write-stderr
       (format "warning: ssh signing revocation file configured but not found: %s\n" revoked))
      (setq revoked nil))
    (if (not (and allowed (file-regular-p allowed)))
        (progn
          (ngit-native-write-stderr
           "error: gpg.ssh.allowedSignersFile needs to be configured and exist for ssh signature verification\n")
          '("N" "" ""))
      (let* ((program (ngit-transport--executable (ngit-push-certificate--program repo "ssh")))
             (directory (make-temp-file "ngit-push-ssh-verify-" t))
             (input (expand-file-name "certificate" directory))
             (signature-file (expand-file-name "signature" directory))
             (output (expand-file-name "output" directory)))
        (unwind-protect
            (progn
              (ngit-write-file input data)
              (ngit-write-file signature-file signature)
              (let ((found (ngit-push-certificate--ssh-command
                            (list program "-Y" "find-principals" "-f" allowed "-s" signature-file "")
                            input output))
                    signer status)
                (when (= found 0)
                  (let ((principals (split-string (ngit--read-file output) "\n" t)))
                    (while (and principals (not signer))
                      (let* ((principal (pop principals))
                             (command (append (list program "-Y" "verify" "-n" "git" "-f" allowed
                                                    "-I" principal "-s" signature-file)
                                              (when revoked (list "-r" revoked))
                                              (list ""))))
                        (when (= 0 (ngit-push-certificate--ssh-command command input output))
                          (setq signer principal status (ngit--read-file output)))))))
                (unless (or signer revoked)
                  (when (= 0 (ngit-push-certificate--ssh-command
                              (list program "-Y" "check-novalidate" "-n" "git" "-s" signature-file "")
                              input output))
                    (setq status (ngit--read-file output))))
                (if (and status (string-match " key \\([^ \n]+\\)" status))
                    (list "G" (match-string 1 status) (or signer ""))
                  '("B" "" ""))))
          (ngit-delete-directory directory t))))))

(defun ngit-push-certificate--verify (repo data signature)
  "Return the signature status, key and signer reported by GPG."
  (let* ((format (if (string-prefix-p "-----BEGIN PGP" signature) "openpgp" "x509"))
         (program (ngit-push-certificate--program repo format))
         (directory (make-temp-file "ngit-push-verify-" t))
         (input (expand-file-name "certificate" directory))
         (signature-file (expand-file-name "signature" directory))
         (status-file (expand-file-name "status" directory))
         status)
    (unwind-protect
        (progn
          (ngit-write-file input data)
          (ngit-write-file signature-file signature)
          (condition-case nil
              (ngit-transport-run-command
               (list "/bin/sh" "-c" "out=$1; shift; exec \"$@\" >\"$out\" 2>/dev/null"
                     "ngit-verify" status-file (ngit-transport--executable program)
                     "--status-fd=1" "--verify" signature-file input)
               process-environment default-directory nil)
            (ngit-fatal nil))
          (setq status (if (file-exists-p status-file) (ngit--read-file status-file) "")))
      (ngit-delete-directory directory t))
    (let (key signer)
      (when (string-match "^\\[GNUPG:\\] \\(GOODSIG\\|BADSIG\\|EXPSIG\\|EXPKEYSIG\\|REVKEYSIG\\) \\([^ ]+\\) \\(.*\\)$" status)
        (setq key (match-string 2 status) signer (match-string 3 status)))
      (list
       (cond ((string-match-p "^\\[GNUPG:\\] BADSIG " status) "B")
             ((string-match-p "^\\[GNUPG:\\] REVKEYSIG " status) "R")
             ((string-match-p "^\\[GNUPG:\\] EXPKEYSIG " status) "Y")
             ((string-match-p "^\\[GNUPG:\\] EXPSIG " status) "X")
             ((string-match-p "^\\[GNUPG:\\] VALIDSIG " status)
              (if (string-match-p "^\\[GNUPG:\\] TRUST_\\(ULTIMATE\\|FULLY\\) " status) "G" "U"))
             (t "E"))
       key signer))))

(defun ngit-push-certificate-hook-env (repo certificate quarantine expected-nonce)
  "Verify CERTIFICATE and expose its blob and status to receive-pack hooks."
  (let* ((signed-data (plist-get certificate :signed-data))
         (signature (plist-get certificate :signature))
         (nonce (plist-get certificate :nonce))
         (nonce-status (cond ((not nonce) "MISSING")
                             ((not expected-nonce) "UNSOLICITED")
                             ((equal nonce expected-nonce) "OK")
                             (t "BAD")))
         (verified (if (string-prefix-p "-----BEGIN SSH SIGNATURE-----" signature)
                       (ngit-push-certificate--verify-ssh repo signed-data signature)
                     (ngit-push-certificate--verify repo signed-data signature)))
         (store (file-name-as-directory quarantine))
         (loose (copy-sequence repo))
         (ngit--alternate-stores (make-hash-table :test 'equal)))
    (aset loose 3 nil)
    (aset loose 5 store)
    (puthash store nil ngit--alternate-stores)
    (list (concat "GIT_PUSH_CERT=" (ngit-hex (ngit-write-object loose "blob"
                                                               (concat signed-data signature))))
          (concat "GIT_PUSH_CERT_STATUS=" (car verified))
          (concat "GIT_PUSH_CERT_KEY=" (nth 1 verified))
          (concat "GIT_PUSH_CERT_SIGNER=" (nth 2 verified))
          (concat "GIT_PUSH_CERT_NONCE=" expected-nonce)
          (concat "GIT_PUSH_CERT_NONCE_STATUS=" nonce-status))))

(provide 'ngit-push-certificate)
;;; ngit-push-certificate.el ends here
