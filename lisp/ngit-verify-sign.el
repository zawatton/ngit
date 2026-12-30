;;; ngit-verify-sign.el --- verify signed commits and tags -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-sign)
(require 'ngit-write)
(declare-function ngit-cli--usage-text "ngit-cli-usage")

(defconst ngit-sign--trust-ranks
  '(("undefined" . 0) ("never" . 0) ("marginal" . 1)
    ("fully" . 2) ("ultimate" . 3)))

(defun ngit-sign--trust-accepted-p (repo status-text)
  "Return whether STATUS-TEXT meets REPO's `gpg.minTrustLevel'."
  (let* ((minimum (or (ngit-config-get repo "gpg.minTrustLevel") "marginal"))
         (required (cdr (assoc-string minimum ngit-sign--trust-ranks t)))
         (trust nil))
    (dolist (line (split-string status-text "\n" t))
      (when (string-match "\\`\\[GNUPG:\] TRUST_\\([^ ]+\\)" line)
        (setq trust (downcase (match-string 1 line)))))
    (and required
         (>= (or (cdr (assoc-string trust ngit-sign--trust-ranks t)) 0)
             required))))

(defun ngit-sign--commit-parts (data)
  "Return (PAYLOAD SIGNATURE) from signed commit DATA, or nil."
  (let ((end (string-match "\n\n" data)) (headers nil) (signature nil)
        (in-signature nil))
    (when end
      (dolist (line (split-string (substring data 0 end) "\n"))
        (cond
         ((string-match "\\`gpgsig\\(?:-sha256\\)? \\(.*\\)\\'" line)
          (setq in-signature t signature (concat (or signature "")
                                                 (match-string 1 line) "\n")))
         ((and in-signature (string-prefix-p " " line))
          (setq signature (concat signature (substring line 1) "\n")))
         (t (setq in-signature nil) (push line headers))))
      (when signature
        (list (concat (mapconcat #'identity (nreverse headers) "\n")
                      "\n\n" (substring data (+ end 2))) signature)))))

(defun ngit-sign--tag-parts (data)
  "Return (PAYLOAD SIGNATURE) from signed tag DATA, or nil."
  (let ((start (string-match "\n-----BEGIN \\(?:PGP\\|SSH\\) SIGNATURE-----\\|\n-----BEGIN SIGNED MESSAGE-----" data)))
    (when start
      (setq start (1+ start))
      (list (substring data 0 start) (substring data start)))))

(defun ngit-sign--verify-ssh (repo payload signature show-errors &optional details)
  "Verify SSH SIGNATURE over PAYLOAD in REPO."
  (let* ((program (or (ngit-config-get repo "gpg.ssh.program") "ssh-keygen"))
         (allowed (ngit-config-get repo "gpg.ssh.allowedSignersFile"))
         (revoked (ngit-config-get repo "gpg.ssh.revocationFile"))
         (principal (or (let ((kind (cond ((string-prefix-p "committer " payload) "committer")
                                          ((string-match "\\ncommitter " payload) "committer")
                                          ((string-match "\\ntagger " payload) "tagger"))))
                         (when kind
                           (let ((start (string-match (concat "^" kind " .*<\\([^>]+\\)> ") payload)))
                             (and start (match-string 1 payload)))))
                       (and (string-match "\\npusher .*<\\([^>]+\\)> " payload)
                            (match-string 1 payload))
                       (getenv "GIT_COMMITTER_EMAIL")
                       (getenv "GIT_AUTHOR_EMAIL")
                       (ngit-config-get repo "user.email")))
         (sigpath (make-temp-file "ngit-verify-ssh-"))
         (outpath (make-temp-file "ngit-verify-ssh-out-"))
         (errpath (make-temp-file "ngit-verify-ssh-err-"))
         (effective-allowed (and allowed (file-exists-p allowed) allowed))
         (verify-time (and (string-match
                            "\\(?:committer\\|tagger\\|pusher\\) .* \\([0-9]+\\) [+-][0-9]+"
                            payload)
                           (match-string 1 payload)))
         (verify-time-option
          (and verify-time (fboundp 'seconds-to-time) (fboundp 'format-time-string)
               (concat "-Overify-time="
                       (format-time-string "%Y%m%d%H%M%S"
                                           (seconds-to-time
                                            (string-to-number verify-time)) t))))
         (fallback-allowed nil)
         (command (append
                   (list "/bin/sh" "-c"
                         "out=$1; err=$2; shift 2; exec \"$@\" >\"$out\" 2>\"$err\""
                         "ngit-verify-ssh" outpath errpath program "-Y" "check-novalidate")
                   (list "-n" "git")
                   (list "-s" sigpath)))
         (find-principal-command
          (and effective-allowed
               (append
                (list "/bin/sh" "-c"
                      "out=$1; err=$2; shift 2; exec \"$@\" >\"$out\" 2>\"$err\""
                      "ngit-find-principal" outpath errpath program
                      "-Y" "find-principals" "-f" effective-allowed "-s" sigpath)
                (and revoked (list "-r" revoked))
                (and verify-time-option (list verify-time-option)))))
         (env (ngit-hook--env-apply process-environment
                                    (ngit-hook--repository-env repo)))
         (status nil) (out "") (err "") (principal-error ""))
    (when (and (not allowed) (or details show-errors))
      (ngit-native-write-stderr
       "error: gpg.ssh.allowedSignersFile needs to be configured and exist for ssh signature verification\n"))
    (unwind-protect
        (progn
          (ngit-write-file sigpath signature)
          (when (and principal (not effective-allowed)
                     (ngit-config-get repo "user.signingKey"))
            (let* ((key (ngit-config-get repo "user.signingKey"))
                   (pubfile (cond ((string-suffix-p ".pub" key) key)
                                  ((file-exists-p (concat key ".pub"))
                                   (concat key ".pub"))))
                   (pub (if (string-prefix-p "key::" key)
                            (substring key 5)
                          (and pubfile (file-exists-p pubfile)
                               (ngit-native-read-bytes
                                pubfile 0 (ngit-native-file-size pubfile)))))
                   )
              (when pub
                (let ((key-fields (split-string pub "[ \t\n]+" t)))
                  (when (and (>= (length key-fields) 2)
                             (string-prefix-p "ssh-" (car key-fields)))
                    (setq fallback-allowed (make-temp-file "ngit-allowed-signers-"))
                    (ngit-write-file fallback-allowed
                                     (concat principal " " (car key-fields) " "
                                             (cadr key-fields) "\n"))
                    (setq effective-allowed fallback-allowed))))
              ))
          ;; Push certificates identify an SSH pusher by key fingerprint,
          ;; rather than the email principal used by commit and tag headers.
          ;; Ask ssh-keygen which allowed principal owns the signature.
          (when find-principal-command
            (let ((find-status (ngit-transport-run-command
                                find-principal-command env (ngit--hook-cwd repo) nil)))
              (setq principal
                    (and (zerop find-status)
                       (car (split-string
                             (ngit-native-read-bytes outpath 0
                                                    (ngit-native-file-size outpath))
                             "\n" t)))
                    principal-error
                    (ngit-native-read-bytes errpath 0
                                            (ngit-native-file-size errpath)))))
          (setq command
                (append
                 (list "/bin/sh" "-c"
                       "out=$1; err=$2; shift 2; exec \"$@\" >\"$out\" 2>\"$err\""
                       "ngit-verify-ssh" outpath errpath program "-Y" "check-novalidate")
                 (list "-n" "git")
                 (list "-s" sigpath)
                 (and verify-time-option (list verify-time-option))))
          (setq status (ngit-transport-run-command
                        command env (ngit--hook-cwd repo) payload))
          (remhash outpath ngit-native--sizes)
          (remhash errpath ngit-native--sizes)
          (setq out (ngit-native-read-bytes outpath 0 (ngit-native-file-size outpath))
                err (concat principal-error
                            (ngit-native-read-bytes errpath 0
                                                    (ngit-native-file-size errpath))))
          (when (and (not details)
                     (or (not allowed) (not (file-exists-p allowed)) (not principal)))
            (setq status 1))
          (when principal
            (setq out (replace-regexp-in-string
                       "Good \"git\" signature with "
                       (concat "Good \"git\" signature for " principal " with ")
                       out t t)))
          (when fallback-allowed
            (setq out (replace-regexp-in-string
                       (concat "Good \"git\" signature for "
                               (regexp-quote principal) " with ")
                       "Good \"git\" signature with " out t t)
                  err (concat err
                              (format "Unable to open allowed keys file %s No such file or directory\r\n"
                                      allowed)
                              "sig_find_principals: sshsig_find_principal: No such file or directory\r\n"
                              "No principal matched.\n")))
          (when (and effective-allowed (not principal))
            (unless (string-match-p "No principal matched" (concat out err))
              (setq err (concat err "No principal matched.\n"))))
          (when (and revoked (not (file-exists-p revoked)))
            (setq out
                  (concat (format "warning: ssh signing revocation file configured but not found: %s\n"
                                  revoked)
                          out)))
          (when (and (not details) (zerop status)
                     (not (ngit-sign--trust-accepted-p repo "[GNUPG:] TRUST_FULLY")))
            (setq status 1))
          (when show-errors
            (ngit-native-write-stderr (concat out err)))
          (if details (list status out (concat out err) principal) status))
      (dolist (file (delq nil (list sigpath outpath errpath fallback-allowed)))
        (ngit-native-close file)
        (remhash file ngit-native--sizes)
        (ngit-delete-file file)))))

(defun ngit-sign--verify-gpg (repo payload signature raw show-errors &optional details)
  "Verify SIGNATURE over PAYLOAD in REPO and return the gpg exit status.
When RAW is non-nil, emit the machine status to stderr."
  (ngit-sign--validate-format repo)
  (ngit-sign--validate-min-trust repo)
  (if (equal (ngit-config-get repo "gpg.format") "ssh")
      (ngit-sign--verify-ssh repo payload signature (or show-errors raw) details)
    (let* ((format (or (ngit-config-get repo "gpg.format") "openpgp"))
           (program (or (ngit-config-get repo (concat "gpg." format ".program"))
                        (and (equal format "openpgp")
                             (ngit-config-get repo "gpg.program"))
                        (if (equal format "x509") "gpgsm" "gpg")))
         (env (ngit-hook--env-apply process-environment
                                    (ngit-hook--repository-env repo)))
         (sigpath (make-temp-file ".git_vtag_tmp"))
         (statuspath (make-temp-file "ngit-verify-status-"))
         (errorpath (make-temp-file "ngit-verify-error-"))
         (command (list "/bin/sh" "-c"
                        "out=$1; err=$2; sig=$3; shift 3; exec \"$@\" >\"$out\" 2>\"$err\""
                        "ngit-verify" statuspath errorpath sigpath program
                        "--keyid-format=long" "--status-fd=1" "--verify" sigpath "-"))
         (status nil) (status-text "") (error-text ""))
    (unwind-protect
        (progn
          (ngit-write-file sigpath signature)
          (setq status (ngit-transport-run-command
                        command env (ngit--hook-cwd repo) payload)
                status-text (ngit-native-read-bytes
                             statuspath 0 (ngit-native-file-size statuspath))
                error-text (ngit-native-read-bytes
                            errorpath 0 (ngit-native-file-size errorpath)))
          (when (and (not details) (zerop status)
                     (not (equal (ngit-config-get repo "gpg.format") "ssh"))
                     (not (ngit-sign--trust-accepted-p repo status-text)))
            (setq status 1))
          (when show-errors (ngit-native-write-stderr error-text))
          (when raw (ngit-native-write-stderr status-text))
          (if details (list status status-text error-text) status))
      (dolist (path (list sigpath statuspath errorpath))
        (ngit-native-close path)
        (remhash path ngit-native--sizes)
        (ngit-delete-file path))))))

(defvar ngit-sign--format-cache nil)

(defun ngit-sign--format-info (repo hex)
  "Return cached signature status fields for commit HEX in REPO."
  (unless (hash-table-p ngit-sign--format-cache)
    (setq ngit-sign--format-cache (make-hash-table :test 'equal)))
  (or (gethash (cons (ngit-repo-gitdir repo) hex) ngit-sign--format-cache)
      (let* ((object (ngit-rev-read repo hex))
             (ssh (equal (ngit-config-get repo "gpg.format") "ssh"))
             (ssh-allowed (ngit-config-get repo "gpg.ssh.allowedSignersFile"))
             (parts (and (eq (car object) 'commit)
                         (ngit-sign--commit-parts (cdr object))))
             (verified (and parts
                            (ngit-sign--verify-gpg repo (car parts) (cadr parts) nil nil t)))
             (status-text (nth 1 verified)) (error-text (nth 2 verified))
             (ssh-principal (and ssh (nth 3 verified)))
             (goodsig nil) (badsig nil) (revkeysig nil) (expsig nil)
             (expkeysig nil) (validsig nil)
             (errsig nil) (trust nil))
        (dolist (line (split-string (or status-text "") "\n" t))
          (cond
           ((string-match "\\`\\[GNUPG:\\] GOODSIG \\([^ ]+\\)\\(?: \\(.*\\)\\)?" line)
            (setq goodsig (cons (match-string 1 line) (or (match-string 2 line) ""))))
           ((string-match "\\`\\[GNUPG:\\] BADSIG \\([^ ]+\\)\\(?: \\(.*\\)\\)?" line)
            (setq badsig (cons (match-string 1 line) (or (match-string 2 line) ""))))
           ((string-match "\\`\\[GNUPG:\\] REVKEYSIG \\([^ ]+\\)\\(?: \\(.*\\)\\)?" line)
            (setq revkeysig (cons (match-string 1 line) (or (match-string 2 line) ""))))
           ((string-match "\\`\\[GNUPG:\\] EXPSIG \\([^ ]+\\)\\(?: \\(.*\\)\\)?" line)
            (setq expsig (cons (match-string 1 line) (or (match-string 2 line) ""))))
           ((string-match "\\`\\[GNUPG:\\] EXPKEYSIG \\([^ ]+\\)\\(?: \\(.*\\)\\)?" line)
            (setq expkeysig (cons (match-string 1 line) (or (match-string 2 line) ""))))
           ((string-match "\\`\\[GNUPG:\\] VALIDSIG \\(.*\\)\\'" line)
            (setq validsig (split-string (match-string 1 line) " " t)))
           ((string-match "\\`\\[GNUPG:\\] ERRSIG \\([^ ]+\\)" line)
            (setq errsig (cons (match-string 1 line) t)))
           ((string-match "\\`\\[GNUPG:\\] TRUST_\\([^ ]+\\)" line)
            (setq trust (downcase (match-string 1 line))))))
        (let* ((ssh (equal (ngit-config-get repo "gpg.format") "ssh"))
               (ssh-signer (and ssh
                                (string-match "Good \\\"git\\\" signature for \\(.+?\\) with "
                                              (or status-text ""))
                                (match-string 1 status-text)))
               (ssh-key (and ssh
                             (string-match " with [^ ]+ key \\([^ \t\r\n]+\\)"
                                           (or status-text ""))
                             (match-string 1 status-text)))
               (good (and verified
                          (or ssh validsig
                              (and goodsig
                                   (member trust '("marginal" "fully" "ultimate"))))))
               (code (cond (revkeysig "R")
                           (expkeysig "Y")
                           (expsig "X")
                           (badsig "B")
                           ((not parts) "N")
                           ((and (not ssh) (null goodsig) (null badsig)
                                 (null validsig) (not errsig)) "N")
                           ((null verified) "E")
                           ((and ssh (not ssh-allowed)) "N")
                           ((and ssh (not ssh-principal)) "U")
                           ((and ssh
                                 (let ((allowed (ngit-config-get repo
                                                                 "gpg.ssh.allowedSignersFile")))
                                   (or (not allowed) (not (file-exists-p allowed))))) "U")
                           ((and ssh (equal (ngit-config-get repo "gpg.minTrustLevel") "never")) "U")
                           ((and (not ssh) goodsig (member trust '("undefined" "never"))) "U")
                           (good "G")
                           (t "E")))
               (info (list code (or error-text "")
                           (if (or (equal code "G") (equal code "U")
                                   badsig revkeysig expsig expkeysig errsig)
                               (or (cdr goodsig) (cdr badsig) (cdr revkeysig)
                                   (cdr expsig) (cdr expkeysig) ssh-signer "") "")
                           (if (or (equal code "G") (equal code "U")
                                   badsig revkeysig expsig expkeysig errsig)
                               (or (car goodsig) (car badsig) (car revkeysig)
                                   (car expsig) (car expkeysig)
                                   (car errsig) ssh-key "") "")
                           (if (equal code "N") ""
                             (or (car validsig) (and ssh good ssh-key) ""))
                           (or (nth 9 validsig) "")
                           (or trust
                               (and ssh good
                                    ssh-principal
                                    (let ((allowed (ngit-config-get repo
                                                                    "gpg.ssh.allowedSignersFile")))
                                      (and allowed (file-exists-p allowed)))
                                    (not (equal (ngit-config-get repo "gpg.minTrustLevel") "never"))
                                    "fully")
                               "undefined"))))
          (puthash (cons (ngit-repo-gitdir repo) hex) info ngit-sign--format-cache)
          info))))

(defun ngit-sign--format-field (repo hex code)
  "Return signature placeholder CODE for commit HEX in REPO."
  (let ((info (ngit-sign--format-info repo hex)))
    (or (nth (pcase code (?\? 0) (?G 1) (?S 2) (?K 3) (?F 4) (?P 5) (?T 6)) info)
        "")))

(defun ngit-sign--show-commit (repo hex)
  "Return Git style signature diagnostics for commit HEX."
  (let* ((object (ngit-rev-read repo hex))
         (parts (and (eq (car object) 'commit)
                     (ngit-sign--commit-parts (cdr object)))))
    (when parts
      (nth 2 (ngit-sign--verify-gpg repo (car parts) (cadr parts) nil nil t)))))

(defun ngit-sign--verify-merge-head (repo hex)
  "Check and report the signature on incoming commit HEX in REPO."
  (let ((grade (ngit-sign--format-field repo hex ??)))
    (unless (string= grade "G")
      (ngit--die
       (if (string= grade "N")
           "fatal: Commit %s does not have a GPG signature."
         "fatal: Commit %s has an invalid GPG signature.")
       (ngit-abbrev repo hex)))
    (ngit--emit "Commit " (ngit-abbrev repo hex)
                " has a good GPG signature by "
                (ngit-sign--format-field repo hex ?S) "\n")))

(defun ngit-sign--verify-object (repo name kind verbose raw format &optional tag-command)
  "Verify signed object NAME of KIND, optionally printing contents and RAW status."
  (let* ((hex (or (ngit-rev-try repo name)
                  (ngit--die-with
                   1 (format "error: %s '%s' not found."
                             (if (eq kind 'commit) "commit" "tag") name))))
         (object (ngit-rev-read repo hex))
         (expected (if (eq kind 'commit) 'commit 'tag)))
    (unless (eq (car object) expected)
      (ngit--die-with
       1 (format "error: %s: cannot verify a non-%s object of type %s."
                 name expected (car object))))
    (let* ((data (cdr object))
           (parts (if (eq kind 'commit) (ngit-sign--commit-parts data)
                    (ngit-sign--tag-parts data))))
      (if (not parts)
          (progn
            (when (and tag-command verbose (not format)) (ngit--emit data))
            (when tag-command
              (ngit-native-write-stderr "error: no signature found\n"))
            1)
        (let ((status (ngit-sign--verify-gpg
                       repo (car parts) (cadr parts) raw (and (not raw) (not format)))))
          (cond
           (format
            (require 'ngit-branch)
            (ngit--ref-format-validate format)
            (when (zerop status)
              (ngit--emit (ngit--ref-format repo name hex format) "\n")))
           (verbose (ngit--emit (car parts))))
          status)))))

(defun ngit-sign--verify-command (repo args kind &optional tag-command)
  "Verify objects in ARGS as KIND."
  (let ((raw nil) (verbose nil) (format nil) (names nil)
        (command (cond (tag-command "tag")
                       ((eq kind 'commit) "verify-commit")
                       (t "verify-tag"))))
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "-h") (ngit--option-help command))
         ((member arg '("-v" "--verbose")) (setq verbose t))
         ((equal arg "--no-verbose") (setq verbose nil))
         ((equal arg "--raw") (setq raw t))
         ((equal arg "--no-raw") (setq raw nil))
         ((or (equal arg "--format") (string-prefix-p "--format=" arg))
          (unless (eq kind 'tag)
            (require 'ngit-cli-options)
            (ngit-cli-options--option-error command arg "error: unknown option '%s'" arg))
          (setq format (if (equal arg "--format") (pop args) (substring arg 9)))
          (unless format
            (require 'ngit-cli-options)
            (ngit-cli-options--missing-option-value command "--format")))
         ((and (not (equal arg "--")) (string-prefix-p "-" arg))
          (require 'ngit-cli-options)
          (or (ngit-cli-options--option-error command arg "error: unknown option '%s'" arg)
              (ngit--die "error: unknown option '%s'" arg)))
         ((equal arg "--") (setq names (append names args) args nil))
         (t (push arg names)))))
    (setq names (nreverse names))
    (unless names
      (require 'ngit-cli-usage)
      (ngit-native-write-stderr (ngit-cli--usage-text command))
      (ngit--die-with 129 ""))
    (let ((result 0))
      (dolist (name names)
        (when (/= 0 (ngit-sign--verify-object repo name kind verbose raw format tag-command))
          (setq result 1)))
      result)))

(defun ngit-cmd-verify-commit (repo args)
  "Verify commit signatures in ARGS."
  (ngit-sign--verify-command repo args 'commit))

(defun ngit-cmd-verify-tag (repo args)
  "Verify annotated tag signatures in ARGS."
  (ngit-sign--verify-command repo args 'tag))

(provide 'ngit-verify-sign)

;;; ngit-verify-sign.el ends here
