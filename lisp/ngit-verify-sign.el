;;; ngit-verify-sign.el --- verify signed commits and tags -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-sign)
(require 'ngit-write)
(declare-function ngit-cli--usage-text "ngit-cli-usage")

(defconst ngit-sign--trust-ranks
  '(("undefined" . -1) ("never" . 0) ("marginal" . 1)
    ("fully" . 2) ("ultimate" . 3)))

(defun ngit-sign--trust-accepted-p (repo trust)
  "Return whether TRUST meets REPO's `gpg.minTrustLevel'."
  (let* ((minimum (or (ngit-config-get repo "gpg.minTrustLevel") "marginal"))
         (required (cdr (assoc-string minimum ngit-sign--trust-ranks t)))
         (rank (cdr (assoc-string (or trust "undefined") ngit-sign--trust-ranks t))))
    (and rank required (>= rank required))))

(defun ngit-sign--commit-parts (data)
  "Return (PAYLOAD SIGNATURE) for DATA in the current repository hash format."
  (let ((end (string-match "\n\n" data))
        (wanted (if (equal ngit-hash-name "sha256") "gpgsig-sha256 " "gpgsig "))
        headers signature signature-header)
    (when end
      (dolist (line (split-string (substring data 0 end) "\n"))
        (cond
         ((string-prefix-p wanted line)
          (setq signature-header 'wanted)
          (push (substring line (length wanted)) signature))
         ((or (string-prefix-p "gpgsig " line) (string-prefix-p "gpgsig-sha256 " line))
          (setq signature-header 'other))
         ((and signature-header (string-prefix-p " " line))
          (when (eq signature-header 'wanted) (push (substring line 1) signature)))
         (t (setq signature-header nil) (push line headers))))
      (when signature
        (list (concat (mapconcat #'identity (nreverse headers) "\n")
                      "\n\n" (substring data (+ end 2)))
              (concat (mapconcat #'identity (nreverse signature) "\n") "\n"))))))

(defun ngit-sign--tag-parts (data)
  "Return (PAYLOAD SIGNATURE) from signed tag DATA, or nil."
  (let ((start (string-match "\n-----BEGIN \\(?:PGP SIGNATURE\\|PGP MESSAGE\\|SSH SIGNATURE\\|SIGNED MESSAGE\\)-----" data)))
    (when start
      (setq start (1+ start))
      (list (substring data 0 start) (substring data start)))))

(defun ngit-sign--fold-mergetag (tag)
  "Fold the text of TAG as an extra commit header."
  (concat "\nmergetag "
          (replace-regexp-in-string "\n" "\n " (string-remove-suffix "\n" tag) t t)))

(defun ngit-sign--mergetag-headers (repo tags parents)
  "Return mergetag headers for signed objects in TAGS that name PARENTS."
  (let (headers)
    (dolist (hex tags)
      (let* ((object (ngit-read-object repo (ngit-unhex hex)))
             (data (and (eq (car object) 'tag) (cdr object))))
        (when (and data (ngit-sign--tag-parts data)
                   (member (ngit-peel repo hex 'commit t) parents))
          (push (ngit-sign--fold-mergetag data) headers))))
    (apply #'concat (nreverse headers))))

(defun ngit-sign--ssh-verify-time (payload)
  "Return the ssh-keygen verification time option for PAYLOAD."
  (let* ((header-end (or (string-match "\n\n" payload) (length payload)))
         (headers (substring payload 0 header-end))
         (stamp (and (string-match
                      "^\\(?:committer\\|tagger\\) .* \\([0-9]+\\) [+-][0-9]+$"
                      headers)
                     (string-to-number (match-string 1 headers)))))
    (when (and stamp (fboundp 'seconds-to-time) (fboundp 'format-time-string))
      (require 'ngit-commit)
      (concat "-Overify-time="
              (format-time-string "%Y%m%d%H%M%S"
                                  (seconds-to-time (+ stamp (ngit-local-offset stamp))) t)))))

(defun ngit-sign--verify-ssh (repo payload signature show-errors &optional details)
  "Verify SSH SIGNATURE over PAYLOAD in REPO."
  (let* ((allowed (ngit-config-get repo "gpg.ssh.allowedSignersFile"))
         (program (or (ngit-config-get repo "gpg.ssh.program") "ssh-keygen"))
         (cwd (ngit--hook-cwd repo)))
    (if (not allowed)
        (progn
          (when (or details show-errors)
            (ngit-native-write-stderr
             "error: gpg.ssh.allowedSignersFile needs to be configured and exist for ssh signature verification\n"))
          (if details '(1 "" "" nil "N") 1))
      (let* ((revoked (ngit-config-get repo "gpg.ssh.revocationFile"))
             (allowed (if (string-prefix-p "~/" allowed)
                          (expand-file-name allowed) allowed))
             (revoked (if (and revoked (string-prefix-p "~/" revoked))
                          (expand-file-name revoked) revoked))
             (time-option (ngit-sign--ssh-verify-time payload))
             (time-args (and time-option (list time-option)))
             (env (ngit-hook--env-apply process-environment
                                        (ngit-hook--repository-env repo)))
             (sigpath (make-temp-file "ngit-verify-ssh-"))
             (outpath (make-temp-file "ngit-verify-ssh-out-"))
             (errpath (make-temp-file "ngit-verify-ssh-err-"))
             (launcher (list "/bin/sh" "-c"
                             "out=$1; err=$2; shift 2; exec \"$@\" >\"$out\" 2>\"$err\""
                             "ngit-verify-ssh" outpath errpath program "-Y"))
             (status 1) (grade "B") principal (out "") (err ""))
        (unwind-protect
            (cl-labels
                ((run-ssh-verifier
                  (args input)
                  (let ((code (ngit-transport-run-command
                               (append launcher args) env cwd input)))
                    (dolist (path (list outpath errpath))
                      (remhash path ngit-native--sizes))
                    (list code
                          (ngit-native-read-bytes outpath 0 (ngit-native-file-size outpath))
                          (ngit-native-read-bytes errpath 0 (ngit-native-file-size errpath))))))
              (ngit-write-file sigpath signature)
              (let* ((found (run-ssh-verifier
                             (append (list "find-principals" "-f" allowed "-s" sigpath)
                                     time-args)
                             nil))
                     (principals (and (zerop (car found))
                                      (split-string (nth 1 found) "\n" t)))
                     (find-error (nth 2 found)))
                (when (and principals revoked (not (file-exists-p (expand-file-name revoked cwd))))
                  (ngit-native-write-stderr
                   (format "warning: ssh signing revocation file configured but not found: %s\n"
                           revoked))
                  (setq revoked nil))
                (if principals
                    (while (and principals (not principal))
                      (let* ((candidate (pop principals))
                             (checked (run-ssh-verifier
                                       (append (list "verify" "-n" "git" "-f" allowed
                                                     "-I" candidate "-s" sigpath)
                                               time-args (and revoked (list "-r" revoked)))
                                       payload)))
                        (setq out (nth 1 checked) err (nth 2 checked))
                        (when (zerop (car checked))
                          (setq principal candidate grade "G"))))
                  (let ((checked (run-ssh-verifier
                                  (append (list "check-novalidate" "-n" "git" "-s" sigpath)
                                          time-args)
                                  payload)))
                    (setq out (nth 1 checked) err (nth 2 checked))
                    (when (zerop (car checked))
                      (setq grade "U"))))
                (when (and principal
                           (ngit-sign--trust-accepted-p repo "fully"))
                  (setq status 0))
                (let ((diagnostics (concat out find-error err)))
                  (when show-errors (ngit-native-write-stderr diagnostics))
                  (if details (list status out diagnostics principal grade) status))))
          (dolist (file (list sigpath outpath errpath))
            (ngit-native-close file)
            (remhash file ngit-native--sizes)
            (ngit-delete-file file)))))))

(defun ngit-sign--signature-format (signature)
  "Identify the signing format of armored SIGNATURE."
  (cond ((or (string-prefix-p "-----BEGIN PGP SIGNATURE-----" signature)
             (string-prefix-p "-----BEGIN PGP MESSAGE-----" signature)) "openpgp")
        ((string-prefix-p "-----BEGIN SIGNED MESSAGE-----" signature) "x509")
        ((string-prefix-p "-----BEGIN SSH SIGNATURE-----" signature) "ssh")
        (t (ngit--die "fatal: bad/incompatible signature '%s'" signature))))

(defun ngit-sign--verify-gpg (repo payload signature raw show-errors &optional details)
  "Verify SIGNATURE over PAYLOAD in REPO and return the verification exit status.
When RAW is non-nil, emit the machine status to stderr."
  (ngit-sign--format repo)
  (ngit-sign--validate-min-trust repo)
  (let ((format (ngit-sign--signature-format signature)))
    (if (equal format "ssh")
        (ngit-sign--verify-ssh repo payload signature (or show-errors raw) details)
      (let* ((pgp (equal format "openpgp"))
             (program (ngit-sign--program repo format))
             (env (ngit-hook--env-apply process-environment
                                        (ngit-hook--repository-env repo)))
             (sigpath (make-temp-file ".git_vtag_tmp"))
             (statuspath (make-temp-file "ngit-verify-status-"))
             (errorpath (make-temp-file "ngit-verify-error-"))
             (command (append
                       (list "/bin/sh" "-c"
                             "out=$1; err=$2; shift 2; exec \"$@\" >\"$out\" 2>\"$err\""
                             "ngit-verify" statuspath errorpath program)
                       (and pgp (list "--keyid-format=long"))
                       (list "--status-fd=1" "--verify" sigpath "-"))))
        (unwind-protect
            (progn
              (ngit-write-file sigpath signature)
              (let* ((process-status (ngit-transport-run-command
                                      command env (ngit--hook-cwd repo) payload))
                     (status-text (ngit-native-read-bytes
                                   statuspath 0 (ngit-native-file-size statuspath)))
                     (error-text (ngit-native-read-bytes
                                   errorpath 0 (ngit-native-file-size errorpath)))
                     (fields (ngit-sign--gpg-fields status-text))
                     (status (if (and (zerop process-status)
                                      (member (car fields) '("G" "U"))
                                      (string-search "\n[GNUPG:] GOODSIG " status-text)
                                      (ngit-sign--trust-accepted-p repo (nth 5 fields)))
                                 0 1)))
                (when show-errors (ngit-native-write-stderr error-text))
                (when raw (ngit-native-write-stderr status-text))
                (if details (list status status-text error-text nil nil fields) status)))
          (dolist (path (list sigpath statuspath errorpath))
            (ngit-native-close path)
            (remhash path ngit-native--sizes)
            (ngit-delete-file path)))))))

(defun ngit-sign--gpg-fields (status-text)
  "Return grade, signer, key, fingerprints and trust from STATUS-TEXT."
  (let ((grade "N") signer key fingerprint primary trust duplicate)
    (dolist (line (split-string status-text "\n" t))
      (cond
       ((string-match
         "\\`\\[GNUPG:\\] \\(GOODSIG\\|BADSIG\\|REVKEYSIG\\|EXPSIG\\|EXPKEYSIG\\|ERRSIG\\) \\([^ ]+\\)\\(?: \\(.*\\)\\)?"
         line)
        (if (not (equal grade "N"))
            (setq duplicate t)
          (setq grade (pcase (match-string 1 line)
                        ("GOODSIG" "G") ("BADSIG" "B") ("REVKEYSIG" "R")
                        ("EXPSIG" "X") ("EXPKEYSIG" "Y") ("ERRSIG" "E"))
                key (match-string 2 line)
                signer (unless (equal grade "E") (match-string 3 line)))))
       ((string-match "\\`\\[GNUPG:\\] VALIDSIG \\(.*\\)\\'" line)
        (let ((fields (split-string (match-string 1 line) " " t)))
          (setq fingerprint (car fields) primary (nth 9 fields))))
       ((string-match "\\`\\[GNUPG:\\] TRUST_\\([^ ]+\\)" line)
        (setq trust (downcase (match-string 1 line))))))
    (if duplicate
        '("E" "" "" "" "" "undefined")
      (list (if (and (equal grade "G") (member (or trust "undefined") '("undefined" "never")))
                "U" grade)
            (or signer "") (or key "") (or fingerprint "") (or primary "")
            (or trust "undefined")))))

(defun ngit-sign--verification-info (verified)
  "Return grade, diagnostics, signature fields and exit status from VERIFIED."
  (pcase-let ((`(,status ,status-text ,error-text ,principal ,ssh-grade ,gpg-fields) verified))
    (let* ((fields
            (if ssh-grade
                (let ((fingerprint (and (member ssh-grade '("G" "U"))
                                        (string-match " with [^ ]+ key \\([^ \t\r\n]+\\)"
                                                      status-text)
                                        (match-string 1 status-text))))
                  (list ssh-grade (or principal "") (or fingerprint "")
                        (or fingerprint "") ""
                        (pcase ssh-grade ("G" "fully") ("B" "never") (_ "undefined"))))
              (or gpg-fields '("N" "" "" "" "" "undefined")))))
      (append (list (car fields) (or error-text "")) (cdr fields) (list status)))))

(defvar ngit-sign--format-cache nil)

(defun ngit-sign--format-info (repo hex)
  "Return cached signature status fields for commit HEX in REPO."
  (unless (hash-table-p ngit-sign--format-cache)
    (setq ngit-sign--format-cache (make-hash-table :test 'equal)))
  (let ((cache-key (cons (ngit-repo-gitdir repo) hex)))
    (or (gethash cache-key ngit-sign--format-cache)
        (let* ((object (ngit-rev-read repo hex))
               (parts (and (eq (car object) 'commit)
                           (ngit-sign--commit-parts (cdr object))))
               (verified (and parts
                              (ngit-sign--verify-gpg repo (car parts) (cadr parts) nil nil t))))
          (puthash cache-key (ngit-sign--verification-info verified) ngit-sign--format-cache)))))

(defun ngit-sign--format-field (repo hex code)
  "Return signature placeholder CODE for commit HEX in REPO."
  (let ((info (ngit-sign--format-info repo hex)))
    (or (nth (pcase code (?\? 0) (?G 1) (?S 2) (?K 3) (?F 4) (?P 5) (?T 6)) info)
        "")))

(defun ngit-sign--show-mergetags (repo data)
  "Return the diagnostics for each mergetag header in commit DATA."
  (when (string-search "\nmergetag " data)
    (let* ((parsed (ngit-parse-commit data))
           (parents (ngit-header-all parsed "parent"))
           (tags (ngit-header-all parsed "mergetag"))
           (output nil))
      (dolist (tag tags)
        (let* ((payload (concat tag "\n"))
               (parsed-tag (ngit-parse-commit payload))
               (name (ngit-header parsed-tag "tag"))
               (target (ngit-header parsed-tag "object"))
               (parent (cl-position target parents :test #'equal))
               (parts (ngit-sign--tag-parts payload)))
          (when name
            (push (cond
                   ((and (equal parent 1) (= (length parents) 2))
                    (format "merged tag '%s'\n" name))
                   (parent (format "parent #%d, tagged '%s'\n" (1+ parent) name))
                   (t (format "tag '%s' names a non-parent %s\n" name target)))
                  output)
            (when parts
              (let ((verified (ngit-sign--verify-gpg repo (car parts) (cadr parts) nil nil t)))
                (push (nth 2 verified) output))))))
      (and output (apply #'concat (nreverse output))))))

(defun ngit-sign--show-commit (repo hex)
  "Return Git-style signature diagnostics for commit HEX."
  (let* ((object (ngit-rev-read repo hex))
         (data (and (eq (car object) 'commit) (cdr object)))
         (parts (and data (ngit-sign--commit-parts data)))
         (output (when parts
                   (let ((diagnostics (nth 2 (ngit-sign--verify-gpg
                                              repo (car parts) (cadr parts) nil nil t))))
                     (if (string-empty-p diagnostics) "No signature\n" diagnostics))))
         (mergetags (and data (ngit-sign--show-mergetags repo data))))
    (and (or output mergetags) (concat output mergetags))))

(defun ngit-sign--verify-merge-head (repo hex)
  "Check and report the signature on incoming commit HEX in REPO."
  (let* ((info (ngit-sign--format-info repo hex))
         (grade (car info))
         (signer (nth 2 info))
         (abbrev (ngit-abbrev repo hex)))
    (cond
     ((equal grade "B")
      (ngit--die "fatal: Commit %s has a bad GPG signature allegedly by %s."
                 abbrev (if (string-empty-p signer) "(null)" signer)))
     ((not (member grade '("G" "U")))
      (ngit--die "fatal: Commit %s does not have a GPG signature." abbrev))
     ((or (equal grade "U") (not (zerop (nth 7 info))))
      (ngit--die "fatal: Commit %s has an untrusted GPG signature, allegedly by %s."
                 abbrev (if (string-empty-p signer) "(null)" signer))))
    (ngit--emit "Commit " abbrev " has a good GPG signature by " signer "\n")))

(defun ngit-sign--verify-object (repo name kind verbose raw format tag-command)
  "Return verification status and optional verbose output for NAME in REPO."
  (let* ((hex (if tag-command
                  (ngit-resolve-ref repo (concat "refs/tags/" name))
                (ngit-rev-try repo name)))
         (object (and hex (ngit-rev-read repo hex)))
         (expected (if (eq kind 'commit) "commit" "tag")))
    (cond
     ((not hex)
      (ngit-native-write-stderr (format "error: %s '%s' not found.\n" expected name))
      '(1))
     ((not (eq (car object) kind))
      (ngit-native-write-stderr
       (format "error: %s: cannot verify a non-%s object of type %s.\n"
               name expected (car object)))
      '(1))
     (t
      (let* ((data (cdr object))
             (parts (if (eq kind 'commit) (ngit-sign--commit-parts data)
                      (ngit-sign--tag-parts data))))
        (if (not parts)
            (progn
              (when (eq kind 'tag)
                (when (and verbose (not format)) (ngit--emit data))
                (ngit-native-write-stderr "error: no signature found\n"))
              '(1))
          (let ((status (ngit-sign--verify-gpg
                         repo (car parts) (cadr parts) (and raw (not format))
                         (and (not raw) (not format)))))
            (when (and format (zerop status))
              (ngit--emit (ngit--ref-format repo name hex format) "\n"))
            (list status (and verbose (not format) (car parts))))))))))

(defun ngit-sign--verify-names (repo names kind verbose raw format &optional tag-command)
  "Verify NAMES in order and report failures without skipping later objects."
  (when format
    (require 'ngit-branch)
    (ngit--ref-format-validate format))
  (let ((result 0) (tag-output nil))
    (unwind-protect
        (dolist (name names)
          (let* ((verification (ngit-sign--verify-object repo name kind verbose raw format tag-command))
                 (contents (cadr verification)))
            (unless (zerop (car verification)) (setq result 1))
            (when contents
              (if (eq kind 'tag)
                  ;; Signed tag payloads use Git's buffered output stream.
                  (push contents tag-output)
                (ngit--emit contents)))))
      (dolist (contents (nreverse tag-output))
        (ngit--emit contents)))
    result))

(defun ngit-sign--verify-command (repo args kind)
  "Verify objects in ARGS as KIND."
  (require 'ngit-cli-options)
  (let ((raw nil) (verbose nil) (format nil) (names nil)
        (command (if (eq kind 'commit) "verify-commit" "verify-tag")))
    (setq args (ngit-cli-options--normalize-long-prefixes command args))
    (while args
      (setq args (ngit--short-options args command "v" "" nil))
      (let ((arg (pop args)))
        (cond
         ((equal arg "-h") (ngit--option-help command))
         ((member arg '("-v" "--verbose")) (setq verbose t))
         ((equal arg "--no-verbose") (setq verbose nil))
         ((equal arg "--raw") (setq raw t))
         ((equal arg "--no-raw") (setq raw nil))
         ((and (eq kind 'tag) (equal arg "--no-format")) (setq format nil))
         ((and (eq kind 'tag) (or (equal arg "--format") (string-prefix-p "--format=" arg)))
          (setq format (if (equal arg "--format") (pop args) (substring arg 9)))
          (unless format
            (ngit-cli-options--missing-option-value command "--format")))
         ((ngit--option-stop-p arg) (setq names (append (reverse args) names) args nil))
         ((and (string-prefix-p "-" arg) (not (equal arg "-")))
          (or (ngit-cli-options--option-error command arg "error: unknown option '%s'" arg)
              (ngit--die "error: unknown option '%s'" arg)))
         (t (push arg names)))))
    (unless names
      (ngit-native-write-stderr (ngit-cli--usage-text command))
      (ngit--die-with 129 ""))
    (ngit-sign--verify-names repo (nreverse names) kind verbose raw format)))

(defun ngit-cmd-verify-commit (repo args)
  "Verify commit signatures in ARGS."
  (ngit-sign--verify-command repo args 'commit))

(defun ngit-cmd-verify-tag (repo args)
  "Verify annotated tag signatures in ARGS."
  (ngit-sign--verify-command repo args 'tag))

(provide 'ngit-verify-sign)

;;; ngit-verify-sign.el ends here
