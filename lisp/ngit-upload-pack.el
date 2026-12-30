;;; ngit-upload-pack.el --- Git upload-pack server -*- lexical-binding: t; -*-

(require 'ngit-pack-server)
(require 'ngit-pack)
(require 'ngit-transport)
(require 'ngit-upload-shallow)
(declare-function ngit-filter-spec-parse "ngit-filter-spec" (text))
(declare-function ngit-filter-spec-depth "ngit-filter-spec" (spec))
(declare-function ngit-filter-spec-kinds "ngit-filter-spec" (spec))
(declare-function ngit-filter-spec-apply "ngit-filter-spec")

(defvar ngit-upload--timeout nil)
(define-error 'ngit-upload-command-error "Invalid upload-pack request")

(declare-function ngit-setup--check-ownership "ngit-setup-cold"
                  (test uid gitfile worktree gitdir))

(defun ngit-upload--read (conn &optional eof-ok)
  (when (and ngit-upload--timeout (> ngit-upload--timeout 0) (not (ngit-windows-p)))
    (syscall-direct 37 ngit-upload--timeout 0 0 0 0 0))
  (let ((header (ngit-transport-read conn 4 eof-ok)))
    (cond
     ((null header) (unless eof-ok (error "fatal: early EOF")))
     ((not (ngit-hex-p header 4))
      (signal 'ngit-upload-command-error
              (list (format "fatal: protocol error: bad line length character: %s" header))))
     (t
      (let ((size (string-to-number header 16)))
        (cond
         ((= size 0) 'flush)
         ((= size 1) 'delim)
         ((or (< size 4) (> size 65520))
          (signal 'ngit-upload-command-error
                  (list (format "fatal: protocol error: bad line length %d" (- size 4)))))
         (t
          (let ((body (ngit-transport-read conn (- size 4) eof-ok)))
            (when body (ngit-tr--chomp body))))))))))

(defun ngit-upload--send (conn line &optional band)
  (ngit-transport-write conn (ngit-tr--pkt (if band (concat (unibyte-string 1) line) line))))

(defun ngit-upload--ls-refs (conn repo refs args unborn)
  (let (peel symrefs want-unborn prefixes)
    (dolist (arg args)
      (cond ((equal arg "peel") (setq peel t))
            ((equal arg "symrefs") (setq symrefs t))
            ((and unborn (equal arg "unborn")) (setq want-unborn t))
            ((string-prefix-p "ref-prefix " arg) (push (substring arg 11) prefixes))
            (t (error "%s" (format "fatal: unexpected ls-refs argument '%s'" arg)))))
    (dolist (ref refs)
      (let ((name (car ref)) (oid (nth 1 ref)) (sym (nth 2 ref)))
        (when (and (not (ngit-upload--hidden-ref-p repo name))
                   (or oid (and want-unborn symrefs sym (equal name "HEAD")))
                   (or (null prefixes)
                       (seq-some (lambda (prefix) (string-prefix-p prefix name)) prefixes)))
          (let ((peeled (and peel (ngit-upload--peeled repo ref))))
            (ngit-upload--send
             conn (concat (or oid "unborn") " " name
                          (when (and symrefs sym) (concat " symref-target:" sym))
                          (when peeled (concat " peeled:" peeled))
                          "\n"))))))
    (ngit-transport-write conn "0000")))

(defun ngit-upload--hidden-ref-p (repo name)
  "Whether REPO config hides reference NAME from upload-pack clients."
  (let ((hidden nil))
    (dolist (entry (ngit-config-entries repo))
      (when (member (car entry) '("uploadpack.hiderefs" "transfer.hiderefs"))
        (let* ((raw (cdr entry))
               (unhide (and (stringp raw) (string-prefix-p "!" raw)))
               (prefix (and (stringp raw) (string-remove-prefix "!" raw))))
          (when (and prefix (string-prefix-p prefix name))
            (setq hidden (not unhide))))))
    hidden))

(defun ngit-upload--oid (oid)
  (unless (ngit-hex-p oid ngit-hash-hex) (error "%s" (format "fatal: invalid object name '%s'" oid)))
  (downcase oid))

(defun ngit-upload--pack-progress (conn path records reused)
  "Describe the written pack at PATH on CONN's progress channel."
  (ngit-tr--pack-progress path records reused
                          (lambda (line)
                            (ngit-transport-write
                             conn (ngit-tr--pkt (concat (unibyte-string 2) line))))))

(defun ngit-upload--pack (conn repo wants haves band ofs &optional tags filter shallow progress)
  (let* ((objects (cond
                   (shallow
                    (let ((known (when haves
                                   (cdr (ngit-upload-shallow--objects repo haves
                                                                     (nth 2 shallow))))))
                      (car (ngit-upload-shallow--objects
                            repo (append wants (nth 3 shallow)) (nth 1 shallow) known))))
                   (haves (ngit-tr--push-objects repo wants haves))
                   (t (ngit-pack-reachable repo wants))))
         (dir (make-temp-file "ngit-upload-" t))
         (base (expand-file-name "objects" dir))
         (ngit-pack--loose-only (not ofs))
         (ngit-pack--observe-output
          (and band progress (lambda (path records reused)
                               (ngit-upload--pack-progress conn path records reused)))))
    (unwind-protect
        (let* ((objects (if filter (ngit-upload--filter repo objects wants filter) objects))
               (objects (if tags (ngit-upload--include-tags repo objects tags) objects))
               (sha (ngit-pack-write repo objects base (unless ofs 0) nil
                                     (eq objects (car ngit-object--closure))))
               (file (concat base "-" sha ".pack"))
               (size (ngit-native-file-size file))
               (offset 0))
          (while (< offset size)
            (let* ((count (min (- size offset) (if (eq band 'small) 995 65515)))
                   (chunk (ngit-native-read-bytes file offset count)))
              (unless (= count (length chunk)) (error "fatal: short read of generated pack"))
              (if band (ngit-upload--send conn chunk t) (ngit-transport-write conn chunk))
              (setq offset (+ offset count))))
          (when band (ngit-transport-write conn "0000")))
      (ngit-delete-directory dir t))))

(defun ngit-upload--filter-spec (repo filter)
  "Parse the client's FILTER and refuse what REPO does not allow."
  (require 'ngit-filter-spec)
  (let* ((spec (ngit-filter-spec-parse filter))
         (default (ngit-config-bool repo "uploadpackfilter.allow" t))
         (maximum (ngit-config-int repo "uploadpackfilter.tree.maxdepth" nil))
         (depth (ngit-filter-spec-depth spec)))
    (dolist (kind (ngit-filter-spec-kinds spec))
      (unless (ngit-config-bool repo (concat "uploadpackfilter." kind ".allow") default)
        (ngit-upload--refuse (format "filter '%s' not supported" kind))))
    (when (and depth maximum (> depth maximum))
      (ngit-upload--refuse (format "tree filter allows max depth %d, but got %d" maximum depth)))
    spec))

(defun ngit-upload--refuse (reason)
  (ngit-native-write-stderr (concat "fatal: " reason "\n"))
  (signal 'ngit-upload-refused (list reason)))

(defun ngit-upload--filter (repo objects wants filter)
  (car (ngit-filter-spec-apply repo objects wants filter)))

(cl-defun ngit-upload--fetch (conn repo refs args ref-in-want sideband-all allow-filter)
  (let ((server (ngit-upload-shallow--server repo))
        wants haves wanted have-request wait-for-done done ofs band tags filter shallow (progress t))
    (dolist (arg args)
      (cond ((string-prefix-p "want " arg)
             ;; Protocol v2 serves any object it has; lazy fetches rely on it.
             (let ((oid (ngit-upload--oid (substring arg 5))))
               (push (if (ngit-object-exists-p repo (ngit-unhex oid)) oid
                       (ngit-upload--want repo refs oid))
                     wants)))
            ((and ref-in-want (string-prefix-p "want-ref " arg))
             (let* ((name (substring arg 9)) (oid (nth 1 (assoc name refs))))
               (unless (and oid (string-prefix-p "refs/" name) (not (assoc name wanted)))
                 (error "%s" (format "fatal: invalid want-ref '%s'" name)))
               (push oid wants)
               (push (cons name oid) wanted)))
            ((string-prefix-p "have " arg)
             (setq have-request t)
             (let ((oid (ngit-upload--oid (substring arg 5))))
               (when (ngit-upload--have repo oid) (push oid haves))))
            ((or (string-prefix-p "shallow " arg) (string-prefix-p "deepen" arg))
             (setq shallow (ngit-upload-shallow--arg repo arg shallow)))
            ((equal arg "done") (setq done t))
            ((equal arg "ofs-delta") (setq ofs t))
            ((equal arg "include-tag") (setq tags refs))
            ((and allow-filter (string-prefix-p "filter " arg) (not filter))
             (setq filter (ngit-upload--filter-spec repo (substring arg 7))))
            ((and sideband-all (equal arg "sideband-all")) (setq band t))
            ((equal arg "no-progress") (setq progress nil))
            ((equal arg "wait-for-done") (setq wait-for-done t))
            ((equal arg "thin-pack"))
            (t (error "%s" (format "fatal: unsupported fetch argument '%s'" arg)))))
    (unless (or wants wait-for-done)
      (cl-return-from ngit-upload--fetch))
    (let ((ready (and (not done) (not wait-for-done)
                      (ngit-upload--common-for-wants-p repo wants haves t))))
      (when (and (not done) have-request)
        (ngit-upload--send conn "acknowledgments\n" band)
        (if haves
            (let ((common (make-hash-table :test 'equal)))
              (dolist (oid (delete-dups (reverse haves)))
                (unless (gethash oid common)
                  (ngit-upload--send conn (concat "ACK " oid "\n") band))
                (dolist (parent (ngit-commit-parents repo oid))
                  (puthash parent t common))))
          (ngit-upload--send conn "NAK\n" band))
        (when ready (ngit-upload--send conn "ready\n" band))
        (ngit-transport-write conn (if ready "0001" "0000")))
      (when (or done ready (not have-request))
        (let ((plan (when (or shallow server)
                      (ngit-upload-shallow--plan repo wants shallow server refs))))
          (when wanted
            (ngit-upload--send conn "wanted-refs\n" band)
            (dolist (ref (nreverse wanted))
              (ngit-upload--send conn (concat (cdr ref) " " (car ref) "\n") band))
            (ngit-transport-write conn "0001"))
          (when plan
            (ngit-upload--send conn "shallow-info\n" band)
            (ngit-upload--send-shallows conn plan band)
            (ngit-transport-write conn "0001"))
          (ngit-upload--send conn "packfile\n" band)
          (ngit-upload--pack conn repo wants haves t ofs tags filter plan progress))))))

(defun ngit-upload--object-info (conn repo args)
  (let (sizes oids)
    (dolist (arg args)
      (cond ((equal arg "size") (setq sizes t))
            ((string-prefix-p "oid " arg) (push (ngit-upload--oid (substring arg 4)) oids))
            (t (error "%s" (format "fatal: unexpected object-info argument '%s'" arg)))))
    (when oids
      (when sizes (ngit-upload--send conn "size"))
      (dolist (oid (nreverse oids))
        (let ((object (and sizes (ngit-object-exists-p repo (ngit-unhex oid))
                           (ngit-read-object repo (ngit-unhex oid)))))
          (ngit-upload--send conn (concat oid (when sizes " ")
                                         (when object (number-to-string (length (cdr object)))))))))
    (ngit-transport-write conn "0000")))

(defun ngit-upload--bundle-uri (conn repo)
  "Send the configured bundle URI entries for REPO on CONN."
  (dolist (entry (ngit-config-entries repo))
    (when (string-prefix-p "bundle." (car entry))
      (ngit-upload--send conn (concat (car entry) "=" (or (cdr entry) "")))))
  (ngit-transport-write conn "0000"))

(defvar ngit-upload--agent "ngit/2.47.3" "Agent that this server names.")

(defun ngit-upload--agent-capability ()
  "Return the protocol agent with any configured override sanitized."
  (concat "agent="
          (replace-regexp-in-string
           "[^!-~]" "."
           (ngit-refname-bytes (string-trim (or (getenv "GIT_USER_AGENT") ngit-upload--agent))))))

(defun ngit-upload--v2 (conn repo &optional stateless advertise-only)
  (let ((unborn (or (ngit-config-get repo "lsrefs.unborn") "advertise"))
        (ref-in-want (ngit-config-bool repo "uploadpack.allowrefinwant" nil))
        (sideband-all (ngit-config-bool repo "uploadpack.allowsidebandall" nil))
        (allow-filter (ngit-config-bool repo "uploadpack.allowfilter" nil))
        (bundle-uri (ngit-config-bool repo "uploadpack.advertisebundleuris" nil))
        (object-info (ngit-config-bool repo "transfer.advertiseobjectinfo" nil))
        (refs 'unread) line finished)
    (when (or advertise-only (not stateless))
      (dolist (cap (append
                    (list "version 2"
                          (let ((agent (ngit-upload--agent-capability)))
                            (if (equal agent "agent=") "agent" agent))
                          (if (equal unborn "advertise") "ls-refs=unborn" "ls-refs")
                          (concat "fetch=shallow wait-for-done" (when ref-in-want " ref-in-want")
                                  (when sideband-all " sideband-all") (when allow-filter " filter"))
                          "server-option" (concat "object-format=" ngit-hash-name))
                    (and object-info '("object-info"))
                    (and bundle-uri '("bundle-uri"))))
        (ngit-upload--send conn (concat cap "\n")))
      (ngit-transport-write conn "0000"))
    (while (and (not advertise-only) (not finished) (setq line (ngit-upload--read conn t))
                (not (eq line 'flush)))
      (unless (and (stringp line) (string-prefix-p "command=" line))
        (error "fatal: expected protocol v2 command"))
      (let ((command (substring line 8)) (client-format "sha1") args)
        (while (stringp (setq line (ngit-upload--read conn)))
          (cond
           ((string-prefix-p "object-format=" line) (setq client-format (substring line 14)))
           ((or (string-prefix-p "agent=" line) (string-prefix-p "server-option=" line)))
           (t (error "%s" (format "fatal: unsupported protocol capability '%s'" line)))))
        (unless (equal client-format ngit-hash-name)
          (signal 'ngit-upload-command-error
                  (list (format "fatal: mismatched object format: server %s; client %s"
                                ngit-hash-name client-format))))
        (when (eq line 'delim)
          (while (stringp (setq line (ngit-upload--read conn))) (push line args)))
        (unless (eq line 'flush) (error "fatal: invalid protocol request"))
        (when (and (eq refs 'unread) (member command '("ls-refs" "fetch")))
          (setq refs (ngit-upload--refs repo)))
        (cond ((equal command "ls-refs")
               (ngit-upload--ls-refs conn repo refs (nreverse args) (not (equal unborn "ignore"))))
              ((equal command "fetch")
               (ngit-upload--fetch conn repo refs (nreverse args) ref-in-want sideband-all allow-filter))
              ((and object-info (equal command "object-info"))
               (ngit-upload--object-info conn repo (nreverse args)))
              ((and bundle-uri (equal command "bundle-uri"))
               (ngit-upload--bundle-uri conn repo))
              (t (error "%s" (format "fatal: invalid command '%s'" command)))))
      (setq finished stateless))))

(defun ngit-upload--send-shallows (conn plan &optional band)
  (dolist (line (car plan))
    (ngit-upload--send conn line band)))

(defun ngit-upload--common-for-wants-p (repo wants haves &optional noncommits-ready)
  "Return whether each wanted commit has a common commit in HAVES.
NONCOMMITS-READY allows non-commit wants without a reachability check."
  (and haves
       (seq-every-p
        (lambda (want)
          (let ((tip (ngit-peel repo want 'commit noncommits-ready)))
            (if tip
                (let ((commit (ngit-commit tip)))
                  (seq-some (lambda (have)
                              (ngit--in-merge-bases repo (ngit-commit have) commit))
                            haves))
              noncommits-ready)))
        wants)))

(cl-defun ngit-upload--legacy-haves (conn repo wants multi stateless no-done)
  "Acknowledge the client's common commits and return its pack exclusions."
  (let (haves last-common round-common round-other ready checked ready-sent line)
    (cl-labels ((can-send-pack ()
                  (unless checked
                    (setq ready (ngit-upload--common-for-wants-p repo wants haves)
                          checked t))
                  ready))
      (while (not (equal (setq line (ngit-upload--read conn stateless)) "done"))
        (cond
         ;; A stateless client that asked for a depth reads the boundaries first.
         ((null line) (cl-return-from ngit-upload--legacy-haves nil))
         ((eq line 'flush)
          (when (and (eq multi 'detailed) round-common (not round-other) (can-send-pack))
            (ngit-upload--send conn (concat "ACK " last-common " ready\n"))
            (setq ready-sent t))
          (when (or multi (not haves)) (ngit-upload--send conn "NAK\n"))
          (when stateless
            (when (and no-done ready-sent)
              (ngit-upload--send conn (concat "ACK " last-common "\n"))
              (cl-return-from ngit-upload--legacy-haves (cons t haves)))
            (cl-return-from ngit-upload--legacy-haves nil))
          (setq round-common nil round-other nil))
         ((and (stringp line) (string-prefix-p "have " line))
          (let ((oid (ngit-upload--oid (substring line 5))))
            (if (ngit-upload--have repo oid)
                (progn
                  (setq last-common oid round-common t)
                  (unless (member oid haves)
                    (push oid haves)
                    (unless ready (setq checked nil)))
                  (ngit-upload--send
                   conn (concat "ACK " oid (pcase multi
                                            ('detailed " common")
                                            ('basic " continue"))
                                "\n")))
              (setq round-other t)
              (when (and multi (can-send-pack))
                (ngit-upload--send
                 conn (concat "ACK " oid (if (eq multi 'detailed) " ready\n" " continue\n")))
                (when (eq multi 'detailed) (setq ready-sent t))))))
         (t (error "fatal: expected have or done")))))
    (cond ((null haves) (ngit-upload--send conn "NAK\n"))
          (multi (ngit-upload--send conn (concat "ACK " last-common "\n"))))
    (cons t haves)))

(cl-defun ngit-upload--v0 (conn repo refs version &optional stateless advertise-only)
  (let* ((head (assoc "HEAD" refs)) (sym (nth 2 head))
         (allow-filter (ngit-config-bool repo "uploadpack.allowfilter" nil))
         (server (ngit-upload-shallow--server repo))
         (allow-any (ngit-config-bool repo "uploadpack.allowanysha1inwant" nil))
         (caps (concat (unibyte-string 0)
                       "multi_ack thin-pack side-band side-band-64k ofs-delta shallow"
                       " deepen-since deepen-not deepen-relative no-progress include-tag multi_ack_detailed"
                       (when (or allow-any (ngit-config-bool repo "uploadpack.allowtipsha1inwant" nil))
                         " allow-tip-sha1-in-want")
                       (when (or allow-any (ngit-config-bool repo "uploadpack.allowreachablesha1inwant" nil))
                         " allow-reachable-sha1-in-want")
                       (when advertise-only " no-done")
                       (when (and sym (nth 1 head)) (concat " symref=HEAD:" sym))
                       (when allow-filter " filter")
                       " object-format=" ngit-hash-name " " (ngit-upload--agent-capability) "\n"))
         (first t) progress wants multi no-done band ofs tags filter shallow plan line)
    (when (or advertise-only (not stateless))
      (when (= version 1) (ngit-upload--send conn "version 1\n"))
      (dolist (ref refs)
        (let ((oid (nth 1 ref)) (name (car ref)))
          (when (and oid (not (ngit-upload--hidden-ref-p repo name)))
            (ngit-upload--send conn (concat oid " " name (if first caps "\n")))
            (setq first nil)
            (let ((peeled (ngit-upload--peeled repo ref)))
              (when peeled
                (ngit-upload--send conn (concat peeled " " name "^{}\n")))))))
      (when first
        (ngit-upload--send conn (concat ngit-hash-null " capabilities^{}" caps)))
      (dolist (oid server) (ngit-upload--send conn (concat "shallow " oid "\n")))
      (ngit-transport-write conn "0000"))
    (when advertise-only (cl-return-from ngit-upload--v0))
    (setq line (ngit-upload--read conn t) first t)
    (unless line
      (ngit-native-write-stderr "fatal: the remote end hung up unexpectedly\n")
      (kill-emacs 128))
    (while (stringp line)
      (cond
       ((string-prefix-p "want " line)
        (let ((fields (split-string (substring line 5) " " t)))
          (push (ngit-upload--want repo refs (ngit-upload--oid (pop fields))) wants)
          (when first
            (setq multi (cond ((member "multi_ack_detailed" fields) 'detailed)
                              ((member "multi_ack" fields) 'basic))
                  no-done (and (eq multi 'detailed) (member "no-done" fields))
                  band (cond ((member "side-band-64k" fields) t)
                             ((member "side-band" fields) 'small))
                  progress (not (member "no-progress" fields))
                  ofs (member "ofs-delta" fields)
                  tags (and (member "include-tag" fields) refs) first nil)
            (when (member "deepen-relative" fields)
              (setq shallow (plist-put shallow :relative t))))))
       ((or (string-prefix-p "shallow " line) (string-prefix-p "deepen" line))
        (setq shallow (ngit-upload-shallow--arg repo line shallow)))
       ((and allow-filter (not first) (not filter) (string-prefix-p "filter " line))
        (setq filter (ngit-upload--filter-spec repo (substring line 7))))
       (t (error "fatal: expected want")))
      (setq line (ngit-upload--read conn)))
    (when wants
      (unless (eq line 'flush) (error "fatal: expected flush after wants"))
      (when (or shallow server)
        (setq plan (ngit-upload-shallow--plan repo wants shallow server refs)))
      (when (ngit-upload-shallow--request-p shallow)
        (ngit-upload--send-shallows conn plan)
        (ngit-transport-write conn "0000"))
      (let ((result (ngit-upload--legacy-haves conn repo wants multi stateless no-done)))
        (when result
          (ngit-upload--pack conn repo wants (cdr result) band ofs tags filter plan progress))))))

(defun ngit-upload--usage-error (message &optional stdout full)
  (let ((usage (concat
                "usage: git-upload-pack [--[no-]strict] [--timeout=<n>] [--stateless-rpc]\n"
                "                       [--advertise-refs] <directory>\n\n"
                "    --[no-]stateless-rpc  quit after a single request/response exchange\n"
                (when full
                  (concat "    --[no-]advertise-refs ...\n"
                          "                          alias of --http-backend-info-refs\n"))
                "    --[no-]strict         do not try <directory>/.git/ if <directory> is no Git directory\n"
                "    --[no-]timeout <n>    interrupt transfer after <n> seconds of inactivity\n\n")))
    (when message (ngit-native-write-stderr (concat message "\n")))
    (if stdout (princ usage) (ngit-native-write-stderr usage)))
  (ngit--die-with 129 ""))

(defun ngit-upload-pack (args &optional http-mode input-fd opened-repo)
  "Serve a Git upload-pack session on stdin and stdout."
  (if opened-repo
      (let ((ngit-upload--agent "git/2.47.3"))
        (setenv "GIT_NO_LAZY_FETCH" "1")
        (ngit-upload-pack--serve opened-repo nil (eq http-mode 'rpc) (eq http-mode 'advertise) input-fd))
    (ngit-upload-pack--command args)))

(defun ngit-upload-pack--command (args)
  "Run upload-pack with the command line ARGS."
  (let (operands stateless advertise-only strict timeout literal)
    (while args
      (let ((arg (pop args)))
        (cond
         ((or literal (equal arg "-") (not (string-prefix-p "-" arg))) (push arg operands))
         ((equal arg "--") (setq literal t))
         ((member arg '("-h" "-h-all"))
          (ngit-upload--usage-error nil t (equal arg "-h-all")))
         ((string-prefix-p "--" arg)
          (let* ((separator (string-search "=" arg))
                 (name (substring arg 2 separator))
                 (positive (string-remove-prefix "no-" name))
                 (enabled (equal name positive))
                 (options '("stateless-rpc" "advertise-refs" "http-backend-info-refs"
                            "strict" "timeout"))
                 (matching (if (member positive options) (list positive)
                             (seq-filter (lambda (option) (string-prefix-p positive option))
                                         options)))
                 (option (car matching)))
            (unless matching
              (ngit-upload--usage-error (format "error: unknown option `%s'" name)))
            (when (cdr matching)
              (let ((choices (last matching 2)) (prefix (if enabled "--" "--no-")))
                (ngit-upload--usage-error
                 (format "error: ambiguous option: %s (could be %s%s or %s%s)"
                         name prefix (car choices) prefix (cadr choices))
                 t)))
            (when (and separator (or (not enabled) (not (equal option "timeout"))))
              (ngit--die-with 129 "error: option `%s' takes no value" name))
            (pcase option
              ("stateless-rpc" (setq stateless enabled))
              ("strict" (setq strict enabled))
              ((or "advertise-refs" "http-backend-info-refs") (setq advertise-only enabled))
              ("timeout"
               (setq timeout
                     (when enabled
                       (let ((value (if separator (substring arg (1+ separator)) (pop args))))
                         (unless value
                           (ngit--die-with 129 "error: option `timeout' requires a value"))
                         (unless (string-match-p "\\`[+-]?[0-9]+\\'" value)
                           (ngit--die-with 129 "error: option `timeout' expects a numerical value"))
                         (string-to-number value))))))))
         (t (ngit-upload--usage-error
             (format "error: unknown switch `%c'" (aref arg 1)))))))
    (unless (= (length operands) 1) (ngit-upload--usage-error nil nil t))
    ;; Serving must not make this repository fetch.
    (setenv "GIT_NO_LAZY_FETCH" "1")
    (let ((ngit-upload--timeout timeout)
          (path (if (equal (car operands) "") "." (car operands))))
      (when (and strict (not (ngit-windows-p)) (not (file-exists-p path)))
        (require 'ngit-setup-cold)
        (ngit-setup--check-ownership (getenv "GIT_TEST_ASSUME_DIFFERENT_OWNER")
                                    (syscall-direct 107 0 0 0 0 0 0) nil nil path))
      (unwind-protect
          (ngit-upload-pack--serve (ngit-pack-server-repo path nil strict)
                                   nil stateless advertise-only)
        (when (and timeout (> timeout 0) (not (ngit-windows-p)))
          (syscall-direct 37 0 0 0 0 0 0))))))

(defun ngit-upload-pack--serve (repo &optional daemon stateless advertise-only input-fd)
  "Serve upload-pack for the already opened REPO.
INPUT-FD replaces standard input."
  (let* ((version (split-string (or (getenv "GIT_PROTOCOL") "") ":" t))
         (conn (vector 'ngit-transport 0 1 (or input-fd 0) nil nil nil nil nil)))
    (condition-case err
        (if (member "version=2" version)
            (ngit-upload--v2 conn repo stateless advertise-only)
          (ngit-upload--v0 conn repo (ngit-upload--refs repo)
                           (if (member "version=1" version) 1 0)
                           stateless advertise-only))
      (ngit-transport-read-timed-out (signal (car err) (cdr err)))
      (ngit-upload-command-error
       (ngit-native-write-stderr (concat (cadr err) "\n"))
       (kill-emacs 128))
      (ngit-upload-shallow-no-commits
       (ngit-native-write-stderr "fatal: no commits selected for shallow requests\n")
       (kill-emacs 128))
      (ngit-upload-refused
       ;; The reason is on standard error already.
       (ngit-upload--send conn (concat "ERR " (cadr err)))
       (kill-emacs 128))
      (ngit-upload-shallow-invalid-exclusion
       (ngit-native-write-stderr (format "fatal: git upload-pack: ambiguous deepen-not: %s\n" (cadr err)))
       (if daemon (signal (car err) (cdr err)) (kill-emacs 128)))
      (error
       (when (ngit-pack-server-hangup-p err) (kill-emacs 141))
       (ngit-upload--send conn (concat "ERR " (error-message-string err) "\n"))
       (signal (car err) (cdr err)))))
  0)

(provide 'ngit-upload-pack)
;;; ngit-upload-pack.el ends here
