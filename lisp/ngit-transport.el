;;; ngit-transport.el --- smart Git transport client -*- lexical-binding: t; -*-

;;; Commentary:
;; Requests, negotiation, object installation and ref transactions belong
;; to this client.

;;; Code:

(require 'ngit-pack)
(require 'ngit-transport-index)
(require 'ngit-transport-checkout)
(require 'ngit-branch)
(require 'ngit-switch)
(require 'ngit-transport-process)
(require 'ngit-negotiate)
(require 'ngit-remote)
(require 'ngit-shallow)
(eval-when-compile (require 'subr-x))

(declare-function ngit-http-dumb-advertise "ngit-http-dumb" (conn))
(declare-function ngit-http-dumb-receive "ngit-http-dumb" (repo conn wants check))
(declare-function ngit-tr--fetch-parallel "ngit-transport-fetch-parallel" (remotes jobs quiet porcelain options))
(declare-function ngit-tr--atomic-fetch-refs "ngit-transport-fetch-atomic"
                  (repo updates deletes &optional receive))
(declare-function ngit-rev-try "ngit-rev" (repo rev))
(declare-function ngit-diff-options--config-fatal "ngit-diff-options" (key where line))
(declare-function ngit-tr--push-unqualified "ngit-push-diagnostics" (repo src oid dst))
(declare-function ngit-clone-local-copy "ngit-clone-local" (source destination no-hardlinks &optional shared))
(declare-function ngit-clone-local-reference "ngit-clone-local" (repo path &optional if-able))
(declare-function ngit-clone-local-dissociate "ngit-clone-local" (repo roots))
(declare-function ngit--parse-approxidate "ngit-date" (s &optional careful))
(declare-function ngit-tr--inline-open "ngit-transport-inline" (path))
(declare-function ngit-tr--inline-adv "ngit-transport-inline" (conn prefixes))
(declare-function ngit-tr--inline-receive "ngit-transport-inline" (repo conn wants))

(declare-function ngit-sparse-clone "ngit-sparse-cmd")

(defvar ngit-tr--action "fetch")
(defvar ngit-tr--stdin-only nil)
(defvar ngit-cli--unexpanded-option-args)
(defvar ngit-tr--upload-program nil)
(defvar ngit-tr--pulling nil)
(defvar ngit-tr--pull-rebasing nil "Whether the fetch belongs to a rebasing pull.")
(defvar ngit-tr--pull-fork nil "Where a rebasing pull's branch forked from its upstream.")
(defvar ngit-tr--pull-names nil
  "While pulling, (REMOTE . REFSPECS) as the command line named them.")
(defconst ngit-tr--main-file
  (expand-file-name "ngit-main.el" (file-name-directory load-file-name)))

(defun ngit-tr--local-directory (repo)
  (let* ((environment (getenv "GIT_WORK_TREE"))
         (root (and repo (if (and environment (not (equal environment "")))
                             (expand-file-name environment)
                           (ngit--hook-worktree repo))))
         (root (and root (file-name-as-directory (file-truename root))))
         (cwd (file-name-as-directory (file-truename default-directory))))
    (if (and root (string-prefix-p root cwd)) root default-directory)))

(defun ngit-tr--service-command (native path)
  "Return the command that runs our own service NATIVE on PATH."
  (let* ((directory (file-name-directory ngit-tr--main-file))
         (launcher (expand-file-name "../bin/ngit" directory))
         (runtime (or (getenv "NGIT_NELISP") "")))
    (if (and (file-executable-p launcher)
             ;; -C may have moved us away from the base of a relative name.
             (seq-every-p (lambda (value)
                            (or (not (string-search "/" value))
                                (file-name-absolute-p value)))
                          (list runtime (or (getenv "NGIT_NELISP_ROOT") "")))
             (or (not (equal runtime ""))
                 (file-executable-p (expand-file-name "../runtime/nelisp" directory))
                 (executable-find "nelisp")))
        ;; The launcher uses the startup image, and runs a `nelisp' that is
        ;; a script as it was run for us.
        (list launcher native path)
      (list (file-truename "/proc/self/exe") "--load" ngit-tr--main-file
            "--" "--@" (concat "@" native) (concat "@" path)))))

(defun ngit-tr--open-service (repo url service program native)
  "Open SERVICE for URL using PROGRAM or the native service."
  (ngit-transport-check-allowed repo (ngit-transport--protocol url))
  (let* ((parsed (and (not (string-match-p "\\`https?://" url))
                      (ngit-transport--parse-url url)))
         (version (ngit-transport-protocol-version repo service))
         (conn
          (cond
           ((or (ngit-windows-p) (null parsed) (memq (car parsed) '(git ext fd))
                (and (not program) (not native)))
            (ngit-transport-open repo url service))
           ((eq (car parsed) 'ssh)
            (if program
                (ngit-transport--spawn
                 (ngit-transport--ssh-command repo (cdr parsed) program version)
                 (ngit-transport--env version))
              (ngit-transport-open repo url service)))
           (t
            (let* ((path (cadr parsed))
                   (argv (if program
                             (let ((command (concat program " " (ngit-transport--shell-quote path))))
                               (list "/bin/sh" "-c" command command))
                           (ngit-tr--service-command native path))))
              (let ((env (ngit-transport--env version))
                    (directory (ngit-tr--local-directory repo)))
                (or (and (not program) (equal native "receive-pack")
                         (ngit-transport-fork-connect directory path env))
                    (ngit-transport--spawn argv env directory))))))))
    (setq conn (vconcat conn (make-vector (max 0 (- 10 (length conn))) nil)))
    ;; Git gives a separate diagnostic if the local service never advertises.
    (when (eq (car parsed) 'local) (aset conn 9 t))
    conn))

(defun ngit-tr--connection-failed ()
  (ngit--die-with (if ngit-tr--pulling 1 128)
                  (concat "fatal: Could not read from remote repository.\n\n"
                          "Please make sure you have the correct access rights\n"
                          "and the repository exists.")))

(defvar ngit-tr--merge-heads nil)
(defvar ngit-tr--fetch-tips nil
  "New commits of the running fetch, as (OID) or (OID REF . OLD).")
(declare-function ngit-submodule-fetch "ngit-submodule-fetch" (repo tips options))
(declare-function ngit-submodule-fetch-collect "ngit-submodule-fetch" (repo new befores))
(declare-function ngit-submodule-self-command "ngit-submodule-common" (args))
(declare-function ngit-submodule-spawn "ngit-submodule-common" (directory command &optional output environment stdin))
(declare-function ngit-submodule-push "ngit-submodule-push"
                  (repo mode configured remote specs oids options))
(declare-function ngit-submodule-push-mode "ngit-submodule-push" (repo value))
(defvar ngit-tr--include-tag nil)
(defvar ngit-init--branch-hint)
(defvar ngit-tr--clone nil)
(defvar ngit-tr--fetch-progress nil)
(defvar ngit-tr--fetch-pack-rpc nil)
(defvar ngit-tr--fetch-pack-trace nil)
(defvar ngit-tr--thin-pack t)
(defvar ngit-tr--keep-received-pack nil)
(defvar ngit-tr--fetch-keep nil)
(defvar ngit-tr--uri-protocols nil)
(declare-function ngit-pack-uris-install "ngit-pack-uris" (repo entries))
(defvar ngit-tr--receive-pack-installer nil)
(defvar ngit-tr--kept-pack nil)
(defvar ngit-tr--server-options nil)
(defvar ngit-tr--depth nil)
(defvar ngit-tr--depth-relative nil)
(defvar ngit-tr--shallow-since nil)
(defvar ngit-tr--shallow-exclude nil)
(defvar ngit-tr--shallow-oids nil)
(defvar ngit-tr--update-shallow nil)
(defvar ngit-tr--negotiation-tips nil)
(defvar ngit-tr--negotiate-only nil)
(defvar ngit-tr--filter nil "Object filter to request, or nil.")
(defvar ngit-tr--filter-option nil
  "What fetch was told about filtering: a spec, `none' or nil.")
(defvar ngit-tr--refetch nil "Non-nil to fetch everything again.")
(defvar ngit-tr--promisor nil
  "When a string, mark received packs as promisor packs with this content.")

(defun ngit-tr--inline-p (conn)
  (memq (aref conn 0) '(ngit-inline-upload ngit-bundle)))

(defun ngit-tr--close (conn)
  (if (ngit-tr--inline-p conn) 0 (ngit-transport-close conn)))

(defun ngit-tr--finish-write (conn)
  (unless (ngit-tr--inline-p conn) (ngit-transport-finish-write conn)))

(declare-function ngit-clone-bundle-open "ngit-clone-bundle" (path url))
(declare-function ngit-clone-bundle-advertise "ngit-clone-bundle" (conn))
(declare-function ngit-clone-bundle-receive "ngit-clone-bundle" (repo conn wants &optional check))
(declare-function ngit-clone-bundle-bootstrap "ngit-clone-bundle" (repo uri &optional refresh))

(defun ngit-tr--open-bundle (repo url)
  "Return a connection when URL is a local bundle file, else nil."
  ;; As in transport.c, a "file://" URL is never taken for a bundle.
  (unless (string-match-p "\\`[A-Za-z][A-Za-z0-9+.-]*://\\|\\`[^/]*:" url)
    (let ((path (expand-file-name url (ngit-tr--local-directory repo))))
      (when (file-regular-p path)
        (require 'ngit-clone-bundle)
        (ngit-clone-bundle-open path url)))))

(defun ngit-tr--open-upload (repo url)
  (ngit-transport-check-allowed repo (ngit-transport--protocol url))
  (let ((parsed (and (not (ngit-windows-p))
                     (not ngit-tr--upload-program)
                     (not ngit-tr--server-options)
                     (not ngit-tr--negotiate-only)
                     (not ngit-tr--receive-pack-installer)
                     (not ngit-tr--pull-rebase-mode)
                     (>= (ngit-transport-memory-budget) 8192)
                     (not (eq ngit-tr--fetch-progress t))
                     (not (ngit-tr--deepening-p))
                     (not ngit-tr--filter) (not ngit-tr--promisor) (not ngit-tr--refetch)
                     (not (and repo (ngit-shallow-oids repo)))
                     (not (equal (getenv "NGIT_INLINE_UPLOAD") "0"))
                     (= 2 (ngit-transport-protocol-version repo "git-upload-pack"))
                     (not (string-match-p "\\`https?://" url))
                     (ngit-transport--parse-url url))))
    (or (ngit-tr--open-bundle repo url)
        (and (eq (car parsed) 'local)
             (let ((default-directory (ngit-tr--local-directory repo)))
               (require 'ngit-transport-inline)
               (condition-case err
                   (ngit-tr--inline-open (cadr parsed))
                 ((ngit-fatal ngit-dubious-ownership)
                  (ngit-native-write-stderr (concat (cadr err) "\n"))
                  (ngit-tr--connection-failed))
                 (error
                  (ngit-native-write-stderr (concat (error-message-string err) "\n"))
                  (ngit-tr--connection-failed)))))
        (ngit-tr--open-service repo url "git-upload-pack" ngit-tr--upload-program "upload-pack"))))

(defun ngit-tr--deepening-p ()
  (or ngit-tr--depth ngit-tr--shallow-since ngit-tr--shallow-exclude))

(defun ngit-tr--shallow-option-p (arg)
  (member (car (split-string arg "=")) '("--depth" "--deepen" "--unshallow" "--shallow-since" "--shallow-exclude")))

(defun ngit-tr--shallow-option (repo cmd arg args)
  (let* ((equals (string-search "=" arg))
         (option (if equals (substring arg 0 equals) arg))
         (value (unless (equal option "--unshallow")
                  (or (if equals (substring arg (1+ equals)) (pop args))
                      (ngit--option-missing cmd option)))))
    (cond
     ((equal option "--unshallow")
      (unless (and repo (ngit-shallow-oids repo))
        (ngit--die "fatal: --unshallow on a complete repository does not make sense"))
      (setq ngit-tr--depth #x7fffffff ngit-tr--depth-relative nil))
     ((equal option "--shallow-since")
      (require 'ngit-date)
      (setq ngit-tr--shallow-since (ngit--parse-approxidate value)))
     ((equal option "--shallow-exclude") (push value ngit-tr--shallow-exclude))
     (t
      (unless (and (string-match-p "\\`[0-9]+\\'" value) (> (string-to-number value) 0))
        (ngit--die "fatal: depth %s is not a positive number" value))
      (setq ngit-tr--depth (string-to-number value)
            ngit-tr--depth-relative (equal option "--deepen"))))
    args))
(defvar ngit-tr--agent "git/ngit")
(defconst ngit-tr--http-agent "git/2.47.3")
(defvar ngit-tr--pull-rebase-mode nil
  "Special pull mode whose ancestry must be checked before publishing fetch.")

(defun ngit-tr--stdin-ref-lines (&optional strip-cr)
  "Read ref names or refspecs from standard input.
With STRIP-CR, strip the CR in CRLF line endings."
  (let ((input (ngit-native-read-stdin)))
    (unless (string-empty-p input)
      (let ((lines (split-string (string-remove-suffix "\n" input) "\n" nil)))
        (mapcar (lambda (line)
                  (let ((name (substring line 0 (string-search "\0" line))))
                    (if strip-cr (string-remove-suffix "\r" name) name)))
                lines)))))

(defun ngit-tr--pkt (text)
  (let ((bytes (if (multibyte-string-p text) (encode-coding-string text 'utf-8) text)))
    (concat (format "%04x" (+ 4 (length bytes))) bytes)))

(defun ngit-tr--read (conn &optional pack-fd allow-eof)
  "Read one packet, returning a payload, flush, delim or response-end.
With ALLOW-EOF, return nil for EOF immediately before a header."
  (let ((header (ngit-transport-read conn 4)))
    (when (and (> (length conn) 9) (eq (aref conn 9) t))
      (aset conn 9 (if header nil 'failed))
      (unless header (ngit-tr--connection-failed)))
    (unless (or header allow-eof)
      (ngit--die "fatal: the remote end hung up unexpectedly"))
    (when header
      (unless (and (= (length header) 4) (ngit-hex-p header 4))
        (ngit--die "fatal: protocol error: bad line length character: %.4s" header))
      (let ((n (string-to-number header 16)))
        (cond ((= n 0) 'flush) ((= n 1) 'delim) ((= n 2) 'response-end)
              ((< n 4) (ngit--die "fatal: protocol error: bad line length %d" n))
              ((> n 65520) (ngit--die "fatal: protocol error: bad line length %d" (- n 4)))
              (t (let ((line
                        (if (and pack-fd (> n 4))
                            (let ((channel (ngit-transport-read conn 1)))
                              (unless channel (ngit--die "fatal: early EOF"))
                              (if (= (aref channel 0) 1)
                                  (progn (ngit-transport-copy conn pack-fd (- n 5)) 'pack-data)
                                (concat channel (or (ngit-transport-read conn (- n 5))
                                                    (ngit--die "fatal: early EOF")))))
                          (ngit-transport-read conn (- n 4)))))
                   (unless line (ngit--die "fatal: early EOF"))
                   (when (and (stringp line) (string-prefix-p "ERR " line))
                     (let ((message (string-trim-right (substring line 4))))
                       (if (string-prefix-p "fatal: git upload-pack:" message)
                           (progn
                             (ngit-tr--close conn)
                             (ngit-native-write-stderr
                              "fatal: the remote end hung up unexpectedly\n")
                             (ngit--die ""))
                         (ngit--die "fatal: remote error: %s" message))))
                   line)))))))

(defun ngit-tr--chomp (packet)
  "Strip one trailing LF from a text PACKET, preserving control packets."
  (if (and (stringp packet) (string-suffix-p "\n" packet))
      (substring packet 0 -1) packet))

(defun ngit-tr--lines (conn)
  (let (packet lines)
    (while (stringp (setq packet (ngit-tr--read conn)))
      (push (ngit-tr--chomp packet) lines))
    (nreverse lines)))

(defun ngit-tr--progress-meter (title count output &optional start-at-zero suffix)
  "Print progress for COUNT objects using OUTPUT and TITLE."
  (when (> count 0)
    (let ((position (if start-at-zero 0 1)))
      (while (<= position count)
        (let ((percent (/ (* 100 position) count)))
          (funcall output (format "%s: %3d%% (%d/%d)\r" title percent position count))
          (setq position (max (1+ position) (/ (+ (* (1+ percent) count) 99) 100))))))
    (funcall output (format "%s: 100%% (%d/%d)%s, done.\n" title count count (or suffix "")))))

(defun ngit-tr--pack-progress (path records reused output &optional writing)
  "Report pack RECORDS at PATH to OUTPUT. WRITING is an optional final size."
  (let* ((total (length records)) (candidates 0) (deltas 0) (reused-deltas 0)
         (remaining-reused reused))
    (ngit-native--with-memory (header ngit-pack--header-window)
      (let ((cache (vector header (nl-ffi-memory-address header) 0 0 (ngit-native-file-size path))))
        (dolist (record (reverse records))
          (let* ((entry (ngit-pack--parse-header-windowed path (aref record 2) cache))
                 (delta (memq (aref entry 0) '(ofs-delta ref-delta))))
            (when delta (setq deltas (1+ deltas)))
            (if (> remaining-reused 0)
                (progn
                  (setq remaining-reused (1- remaining-reused))
                  (when delta (setq reused-deltas (1+ reused-deltas))))
              (when (or delta (>= (aref entry 1) ngit-pack--delta-min-size))
                (setq candidates (1+ candidates))))))))
    (when (> total 0)
      (funcall output (format "Enumerating objects: %d, done.\n" total))
      (ngit-tr--progress-meter "Counting objects" total output))
    (when (> candidates 1)
      (ngit-tr--progress-meter "Compressing objects" candidates output))
    (when writing
      (ngit-tr--progress-meter "Writing objects" total output nil writing))
    (funcall output
             (format "Total %d (delta %d), reused %d (delta %d), pack-reused 0 (from 0)\n"
                     total deltas reused reused-deltas))))

(defun ngit-tr--push-pack-progress (path records reused started)
  (let* ((size (ngit-native-file-size path))
         (rate (/ size (max (/ 1.0 1024) (- (float-time) started))))
         (suffix (format ", %s | %s/s" (ngit-pack--format-bytes size)
                         (ngit-pack--format-bytes (truncate rate)))))
    (ngit-tr--pack-progress path records reused #'ngit-native-write-stderr suffix)))

(defun ngit-tr--remote-output-fragment (tail fragment)
  "Print complete progress lines from TAIL and FRAGMENT and return the remainder."
  (let* ((text (concat tail fragment))
         (last (cl-position-if (lambda (byte) (memq byte '(?\n ?\r))) text :from-end t)))
    (cond
     (last
      (ngit-tr--display-remote-output (substring text 0 (1+ last)))
      (substring text (1+ last)))
     ((>= (length text) 65536) (ngit-tr--display-remote-output text) "")
     (t text))))

(defun ngit-tr--display-remote-output (data)
  "Write receive-pack sideband DATA with Git's `remote: ' prefix."
  (let ((suffix (if (and (ngit-transport-tty-p)
                         (getenv "TERM") (not (equal (getenv "TERM") "dumb")))
                    "\33[K" "        "))
        (pos 0) (size (length data)) end)
    (while (< pos size)
      (let ((lf (string-search "\n" data pos))
            (cr (string-search "\r" data pos)))
        (setq end (if lf (if cr (min lf cr) lf) cr)))
      (ngit-native-write-stderr
       (concat "remote: " (substring data pos end)
               (if (and end (> end pos)) suffix "")
               (if end (substring data end (1+ end)) "\n")))
      (setq pos (if end (1+ end) size)))))

(defun ngit-tr--packet-lines-string (data)
  "Decode nested pkt-lines from receive-pack primary sideband DATA."
  (let ((pos 0) (n (length data)) lines done)
    (while (and (not done) (<= (+ pos 4) n))
      (let* ((header (substring data pos (+ pos 4)))
             (size (and (ngit-hex-p header 4) (string-to-number header 16))))
        (unless size (ngit--die "fatal: protocol error: bad line length character: %.4s" header))
        (cond
         ((= size 0) (setq done t pos (+ pos 4)))
         ((or (< size 4) (> (+ pos size) n))
          (ngit--die "fatal: protocol error: bad receive-pack status"))
         (t
          (push (ngit--trim-eol (substring data (+ pos 4) (+ pos size))) lines)
          (setq pos (+ pos size))))))
    (unless (or done (= pos n))
      (ngit--die "fatal: protocol error: truncated receive-pack status"))
    (nreverse lines)))

(defun ngit-tr--push-report (conn sideband &optional stateless)
  "Read a push status report, forwarding receive-pack SIDEBAND output.
STATELESS selects send-pack's RPC diagnostic wording."
  (if (not sideband) (ngit-tr--lines conn)
    (let ((remote "") packet primary done)
      (while (not done)
        (setq packet
              (condition-case failure
                  (ngit-tr--read conn)
                (ngit-fatal
                 (unless (string-empty-p remote)
                   (ngit-tr--display-remote-output remote))
                 (when (or (equal (cadr failure) "fatal: the remote end hung up unexpectedly")
                           (and stateless (aref conn 5)))
                   (ngit-native-write-stderr
                    "send-pack: unexpected disconnect while reading sideband packet\n"))
                 (signal (car failure) (cdr failure)))))
        (cond
         ((memq packet '(flush response-end)) (setq done t))
         ((eq packet 'delim) nil)
         ((stringp packet)
          (let ((channel (aref packet 0)) (payload (substring packet 1)))
            (cond ((= channel 1) (push payload primary))
                  ((= channel 2) (setq remote (ngit-tr--remote-output-fragment remote payload)))
                  ((= channel 3) (ngit--die "fatal: %s" (ngit--trim-eol payload)))
                  (stateless
                   (ngit-native-write-stderr (format "send-pack: protocol error: bad band #%d\n" channel))
                   (ngit--die "fatal: the remote end hung up unexpectedly"))
                  (t (ngit--die "fatal: protocol error: bad sideband channel")))))))
      (unless (string-empty-p remote)
        (ngit-tr--display-remote-output remote))
      (ngit-tr--packet-lines-string (apply #'concat (nreverse primary))))))

(defvar ngit-tr--any-format nil
  "Non-nil when the command may use a remote of another object format.")
(defvar ngit-tr--receiving nil
  "Non-nil while reading the advertisement of a receiving end.")

(defun ngit-tr--adopt-format (name version)
  "Check the object format NAME that a server of protocol VERSION offers.
NAME nil means SHA-1.  Clone and ls-remote take the server's format;
otherwise it must be ours, with the message Git gives."
  (setq name (or name "sha1"))
  (unless (member name '("sha1" "sha256"))
    (ngit--die "fatal: unknown object format '%s' specified by server" name))
  (unless (equal name ngit-hash-name)
    (cond
     ((or ngit-tr--clone ngit-tr--any-format) (ngit-hash-use name))
     (ngit-tr--receiving
      (ngit--die "fatal: the receiving end does not support this repository's hash algorithm\nfatal: the remote end hung up unexpectedly"))
     ((= version 2)
      (ngit--die "fatal: mismatched algorithms: client %s; server %s" ngit-hash-name name))
     (t (ngit--die "fatal: Server does not support this repository's object format\nfatal: the remote end hung up unexpectedly")))))

(defun ngit-tr--unused-offer-p (line)
  "Non-nil when the first advertised LINE leaves its object format unused.
An upload-pack with no references sends nothing that depends on it, and Git
then lets a repository of another format go on."
  (and (not (or ngit-tr--clone ngit-tr--receiving))
       (string-match-p "\\`0+ capabilities\\^{}\0" line)))

(defun ngit-tr--v0-refs (lines)
  (let (refs caps)
    (dolist (line lines)
      (let ((nul (string-search "\0" line)))
        (when nul (setq caps (split-string (substring line (1+ nul)) " " t)
                        line (substring line 0 nul))
          (let ((format (seq-find (lambda (cap) (string-prefix-p "object-format=" cap))
                                  caps)))
            (unless (ngit-tr--unused-offer-p (concat line "\0"))
              (ngit-tr--adopt-format (and format (substring format 14)) 0))))
        (when (and (> (length line) (1+ ngit-hash-hex))
                   (ngit-hex-p (substring line 0 ngit-hash-hex) ngit-hash-hex)
                   (not (string= (substring line 0 ngit-hash-hex) ngit-hash-null)))
          (push (list (substring line (1+ ngit-hash-hex))
                      (substring line 0 ngit-hash-hex)) refs))))
    (setq refs (nreverse refs))
    (dolist (ref refs)
      (when (string-suffix-p "^{}" (car ref))
        (let ((base (assoc (substring (car ref) 0 -3) refs)))
          (when base (setcdr (cdr base) (list nil (nth 1 ref)))))))
    (setq refs (seq-remove (lambda (ref) (string-suffix-p "^{}" (car ref))) refs))
    (dolist (cap caps)
      (when (string-prefix-p "symref=HEAD:" cap)
        (let ((head (assoc "HEAD" refs)))
          (when head (setcdr (cdr head) (list (substring cap 12)))))))
    (list refs caps)))

(defun ngit-tr--capabilities (lines)
  "Parse advertised capability names and optional values once."
  (mapcar (lambda (line)
            (let ((equal (string-search "=" line)))
              (cons (if equal (substring line 0 equal) line)
                    (and equal (substring line (1+ equal)))))) lines))

(defun ngit-tr--parse-server-option (arg args)
  "Accumulate ARG in command-local server options and return remaining ARGS."
  (cond ((equal arg "--no-server-option") (setq ngit-tr--server-options nil))
        ((member arg '("-o" "--server-option"))
         (unless args
           (if (equal arg "-o")
               (ngit--option-missing "fetch" "-o")
             (ngit--option-missing "fetch" "--server-option")))
         (push (pop args) ngit-tr--server-options))
        (t (push (substring arg (if (string-prefix-p "--" arg) 16 2))
                 ngit-tr--server-options)))
  args)

(defun ngit-tr--v2-server-options (conn)
  "Encode server options for a v2 command, as in Git 2.47.3."
  (when ngit-tr--server-options
    (unless (and (> (length conn) 8) (assoc "server-option" (aref conn 8)))
      (ngit-native-write-stderr "fatal: server doesn't support 'server-option'\n")
      (ngit--die ""))
    (mapconcat (lambda (value) (ngit-tr--pkt (concat "server-option=" value)))
               ngit-tr--server-options "")))

(defun ngit-tr--v2-capabilities (conn &optional fetch)
  "Encode Git's command capabilities, without trailing newlines."
  (let* ((caps (and (> (length conn) 8) (aref conn 8)))
         (format (assoc "object-format" caps)))
    (concat (when (assoc "agent" caps) (ngit-tr--pkt (concat "agent=" (if (and (fboundp 'ngit-http-p) (ngit-http-p conn))
                                                                           ngit-tr--http-agent ngit-tr--agent))))
            (when fetch (ngit-tr--v2-server-options conn))
            (when (cdr format)
              (unless (member (cdr format) '("sha1" "sha256"))
                (ngit--die "fatal: unknown object format '%s' specified by server" (cdr format)))
              (ngit-tr--pkt (concat "object-format=" (cdr format))))
            (unless fetch (ngit-tr--v2-server-options conn)))))

(defun ngit-tr--ref-prefixes (specs)
  "Return refspec.c's prefixes, retaining order and duplicates."
  (let (prefixes)
    (dolist (spec specs)
      (unless (string-prefix-p "^" spec)
        (let* ((src (car (ngit-tr--refspec spec)))
               (src (if (equal src "") "HEAD" src))
               (star (string-search "*" src)))
          (unless (ngit-hex-p src ngit-hash-hex)
            (setq prefixes
                  (append prefixes
                          (if star (list (substring src 0 star))
                            (mapcar (lambda (rule) (format rule src)) ngit--ref-rules))))))))
    prefixes))

(defun ngit-tr--advertise (conn &optional receive prefixes)
  (cond ((eq (aref conn 0) 'ngit-bundle) (ngit-clone-bundle-advertise conn))
        ((ngit-tr--inline-p conn) (ngit-tr--inline-adv conn prefixes))
        ((and (fboundp 'ngit-http-dumb-p) (ngit-http-dumb-p conn))
         (require 'ngit-http-dumb)
         (ngit-http-dumb-advertise conn))
        (t (ngit-tr--advertise-wire conn receive prefixes))))

(defun ngit-tr--advertise-wire (conn &optional receive prefixes)
  "Return (REFS CAPABILITIES VERSION); refs are (NAME OID SYMREF PEELED)."
  (let* ((ngit-tr--receiving receive)
         (lines
         (if (and (not receive) ngit-tr--server-options
                  (not (and (fboundp 'ngit-http-p) (ngit-http-p conn))))
             (let ((first (ngit-tr--read conn)))
               (when (stringp first) (setq first (ngit--trim-eol first)))
               ;; Git rejects options as soon as it discovers v0/v1,
               ;; before consuming the rest of the advertisement.
               (unless (equal first "version 2")
                 (when (and (equal first "version 1") (not ngit-tr--clone))
                   (ngit-transport-abort conn))
                 (ngit-native-write-stderr
                  (concat "hint: see protocol.version in 'git help config' for more details\n"
                          "fatal: server options require protocol version 2 or later\n"))
                 (ngit--die ""))
               (cons first (ngit-tr--lines conn)))
           (ngit-tr--lines conn))))
    (if (and (not receive) (equal (car lines) "version 2"))
        (let* ((caps (ngit-tr--capabilities (cdr lines))) refs
               (offer (cdr (assoc "object-format" caps)))
               ;; Git compares the formats when it asks for objects, which
               ;; it never does of a server without references.
               (adopt (or ngit-tr--clone ngit-tr--any-format)))
          (aset conn 8 caps)
          (when adopt (ngit-tr--adopt-format offer 2))
          (if ngit-tr--negotiate-only
              (progn
                (ngit-tr--adopt-format offer 2)
                (list nil caps 2))
            (unless (assoc "ls-refs" caps)
              (ngit--die "fatal: server doesn't support 'ls-refs'"))
            ;; ls-refs writes its command capabilities before rejecting an
            ;; unsupported server option; fetch buffers its whole request.
            (when (and ngit-tr--server-options (not (assoc "server-option" caps)))
              (let ((ngit-tr--server-options nil))
                (ngit-transport-write
                 conn (concat (ngit-tr--pkt "command=ls-refs\n")
                              (ngit-tr--v2-capabilities conn)))))
            (ngit-transport-write
             conn (concat (ngit-tr--pkt "command=ls-refs\n")
                          (ngit-tr--v2-capabilities conn) "0001"
                          (ngit-tr--pkt "peel\n") (ngit-tr--pkt "symrefs\n")
                          (if (member "unborn" (split-string (or (cdr (assoc "ls-refs" caps)) "") " " t))
                              (ngit-tr--pkt "unborn\n") "")
                          (mapconcat (lambda (prefix) (ngit-tr--pkt (concat "ref-prefix " prefix "\n")))
                                     prefixes "") "0000"))
            (let ((hexsz (if (equal offer "sha256") 64 40)) packet)
              (while (stringp (setq packet (ngit-tr--chomp
                                           (ngit-tr--read conn nil ngit-tr--fetch-pack-rpc))))
                (let* ((fields (split-string packet " " nil))
                       (oid (pop fields)) (name (pop fields)) sym peeled)
                  (unless (and name (or (equal oid "unborn") (ngit-hex-p oid hexsz)))
                    (ngit--die "fatal: invalid ls-refs response: %s" packet))
                  (dolist (field fields)
                    (cond ((string-prefix-p "symref-target:" field) (setq sym (substring field 14)))
                          ((and (not (equal oid "unborn")) (string-prefix-p "peeled:" field))
                           (setq peeled (substring field 7))
                           (unless (ngit-hex-p peeled hexsz)
                             (ngit--die "fatal: invalid ls-refs response: %s" packet)))))
                  (when (or (not (equal oid "unborn")) (equal name "HEAD"))
                    (push (list name (unless (equal oid "unborn") (downcase oid))
                                sym (and peeled (downcase peeled))) refs))))
              (unless (eq packet 'flush)
                (ngit--die "fatal: expected flush after ref listing"))
              (when (and ngit-tr--fetch-pack-rpc
                         (not (eq (ngit-tr--read conn nil t) 'response-end)))
                (ngit--die "fatal: expected response end packet after ref listing"))
              (when (and (fboundp 'ngit-http-p) (ngit-http-p conn))
                (ngit-http-response-end conn 'ls-refs)))
            (when (and (not adopt) (seq-some #'cadr refs))
              (ngit-tr--adopt-format offer 2))
            (list (nreverse refs) caps 2)))
      (when (equal (car lines) "version 1") (setq lines (cdr lines)))
      (append (condition-case err
                  (ngit-tr--v0-refs lines)
                (ngit-fatal
                 ;; The message already holds the line of a server that
                 ;; loses its client while it waits for wants.
                 (unless (or receive (and (fboundp 'ngit-http-p) (ngit-http-p conn)))
                   (ngit-transport-abort conn))
                 (signal (car err) (cdr err))))
              (list 0 (seq-filter (lambda (line) (string-prefix-p "shallow " line)) lines))))))

(defun ngit-tr--short (ref)
  (setq ref (ngit-refname-text ref))
  (cond ((string-prefix-p "refs/heads/" ref) (substring ref 11))
        ((string-prefix-p "refs/tags/" ref) (substring ref 10))
        ((string-prefix-p "refs/remotes/" ref) (substring ref 13)) (t ref)))

(defun ngit-tr--rewrite-url (repo url kind)
  (let (best replacement)
    (dolist (entry (ngit-config-entries repo))
      (let ((key (car entry)) (prefix (cdr entry)) (suffix (concat "." kind)))
        (when (and (string-prefix-p "url." key) (string-suffix-p suffix key)
                   (stringp prefix) (string-prefix-p prefix url)
                   (> (length prefix) (length best)))
          (setq best prefix replacement (substring key 4 (- (length suffix)))))))
    (and best (concat replacement (substring url (length best))))))

(defun ngit-tr--url (repo remote &optional push)
  (let ((pushurls (and push (ngit-tr--config-all repo (concat "remote." remote ".pushurl"))))
        (url (ngit-config-get repo (concat "remote." remote ".url"))))
    (or (car pushurls)
        (and url (or (ngit-tr--rewrite-url repo url
                                           (if push "pushinsteadof" "insteadof"))
                     url))
        remote)))

(defun ngit-tr--display-url (url)
  "Remove HTTP credentials before writing URL to a diagnostic."
  (replace-regexp-in-string "\\`\\(https?://\\)[^/@]+@" "\\1" url))

(defun ngit-tr--branch (repo)
  (let ((head (ngit-read-ref repo "HEAD")))
    (and head (string-prefix-p "ref: refs/heads/" head) (substring head 16))))

(defun ngit-tr--branch-merge (repo branch)
  (let ((merge (and branch (ngit-config-get
                            repo (concat "branch." (ngit-refname-text branch) ".merge")))))
    (and merge (ngit-refname-bytes merge))))

(defun ngit-tr--tag-refspecs (specs fetch)
  "Expand command-line tag shorthand in SPECS."
  (let (out)
    (while specs
      (let ((spec (pop specs)))
        (if (equal spec "tag")
            (let ((name (pop specs)))
              (unless name
                (unless fetch
                  (dolist (earlier (reverse out))
                    (ngit-tr--validate-refspec earlier nil)))
                (ngit--die (if fetch "fatal: you need to specify a tag name"
                             "fatal: tag shorthand without <tag>")))
              (let ((ref (concat "refs/tags/" name)))
                (push (if fetch (concat ref ":" ref) ref) out)))
          (push spec out))))
    (nreverse out)))

(autoload 'ngit-remote--names "ngit-remote")
(autoload 'ngit-pull-fork-point "ngit-pull-fork")
(autoload 'ngit-pull-fork-upstream "ngit-pull-fork")

(defun ngit-tr--branch-remote (repo)
  "The remote configured for the current branch, or nil."
  (and (ngit-tr--branch repo)
       (ngit-config-get repo (concat "branch." (ngit-refname-text (ngit-tr--branch repo)) ".remote"))))

(defun ngit-tr--no-remote-p (repo)
  "Non-nil when nothing says which remote a command without one means."
  (not (or (ngit-tr--branch-remote repo)
           (let ((names (ngit-remote--names repo)))
             (or (member "origin" names) (and names (null (cdr names))))))))

(defun ngit-tr--default-remote (repo)
  "The remote of the current branch, the only remote there is, or origin."
  (or (ngit-tr--branch-remote repo)
      (let ((names (ngit-remote--names repo)))
        (and names (null (cdr names)) (car names)))
      "origin"))

(defun ngit-tr--config-all (repo key)
  (let (values)
    (dolist (entry (ngit-config-entries repo))
      (when (equal (car entry) key) (push (cdr entry) values)))
    (nreverse values)))

(defun ngit-tr--local-refs (repo)
  "List local refs using the wire representation for their names."
  (mapcar (lambda (ref) (cons (ngit-refname-bytes (car ref)) (cdr ref)))
          (ngit-list-refs repo)))

(defun ngit-tr--match (pattern name)
  "Return the wildcard capture, t for an exact match, or nil."
  (let ((star (string-search "*" pattern)))
    (if star
        (let ((prefix (substring pattern 0 star)) (suffix (substring pattern (1+ star))))
          (and (>= (length name) (+ (length prefix) (length suffix)))
               (string-prefix-p prefix name) (string-suffix-p suffix name)
               (substring name (length prefix) (- (length name) (length suffix)))))
      (and (equal pattern name) t))))

(defun ngit-tr--expand (pattern capture)
  (let ((star (string-search "*" pattern)))
    (if star (concat (substring pattern 0 star) capture (substring pattern (1+ star))) pattern)))

(defun ngit-tr--refspec (spec)
  (setq spec (ngit-refname-bytes spec))
  (let* ((force (string-prefix-p "+" spec))
         (negative (string-prefix-p "^" spec))
         (body (if (or force negative) (substring spec 1) spec))
         (colon (cl-position ?: body :from-end t))
         (src (if colon (substring body 0 colon) body)))
    (list (if (equal src "@") "HEAD" src)
          (and colon (substring body (1+ colon))) force negative)))

(defun ngit-tr--refname-p (name pattern)
  ;; The synthetic component permits one-level refnames and leading dashes.
  (and (not (equal name "@"))
       (let ((star (and pattern (string-search "*" name))))
         (ngit--valid-branch-name-p
          (concat "x/" (if star (concat (substring name 0 star) "x"
                                        (substring name (1+ star))) name))))))

(defun ngit-tr--validate-refspec (spec fetch)
  (let* ((parsed (ngit-tr--refspec spec))
         (src (car parsed)) (dst (nth 1 parsed)) (negative (nth 3 parsed))
         (src-wild (and (string-search "*" src) t))
         (dst-wild (and dst (string-search "*" dst) t)))
    (unless
        (cond
         (negative (and (null dst) (not (ngit-hex-p src ngit-hash-hex))
                        (ngit-tr--refname-p src src-wild)))
         ((and (not fetch) (member spec '(":" "+:"))) t)
         ((and dst (not (eq src-wild dst-wild))) nil)
         (fetch
          (and (or (not src-wild) dst)
               (or (equal src "") (ngit-tr--refname-p src src-wild))
               (or (null dst) (equal dst "") (ngit-tr--refname-p dst dst-wild))))
         (t
          (and (or (not src-wild) (ngit-tr--refname-p src src-wild))
               (if dst (ngit-tr--refname-p dst dst-wild)
                 (ngit-tr--refname-p src src-wild)))))
      (ngit--die "fatal: invalid refspec '%s'"
                 (replace-regexp-in-string "[\x01-\x08\x0b-\x1f\x7f]" "?" spec)))))

(defun ngit-tr--fetch-dst (dst)
  (when (and dst (not (equal dst "")))
    (cond ((string-prefix-p "refs/" dst) dst)
          ((or (string-prefix-p "heads/" dst) (string-prefix-p "tags/" dst)
               (string-prefix-p "remotes/" dst))
           (concat "refs/" dst))
          (t (concat "refs/heads/" dst)))))

(defun ngit-tr--find (refs name)
  (seq-some (lambda (rule) (assoc (format rule name) refs)) ngit--ref-rules))

(defun ngit-tr--safe-ref (ref)
  (unless (and (string-prefix-p "refs/" ref) (ngit-tr--refname-p ref nil))
    (ngit--die "fatal: invalid refspec destination '%s'" ref))
  ref)

(defun ngit-tr--append-pack-base (repo path oid)
  "Complete a thin pack with an external base, retaining all entry offsets."
  (let* ((size (ngit-native-file-size path))
         (head (ngit-native-read-bytes path 0 12))
         (object (ngit-read-object repo (ngit-unhex oid)))
         (tmp (make-temp-file (concat path "-complete-")))
         (fd (ngit-pack--open-output tmp)))
    (unwind-protect
        (progn
          (ngit-pack--write-bytes fd (concat (substring head 0 8)
                                           (ngit-pack--u32 (1+ (ngit--be32 head 8)))))
          (ngit-pack--copy-range path fd 12 (- size 12 ngit-hash-raw))
          (let* ((entry (ngit-pack--compress-entry
                         fd (cdr object) -1
                         (ngit-pack--entry-header (car object) (length (cdr object)))))
                 (end (+ (- size ngit-hash-raw) (cdr entry))))
            (ngit-pack--write-bytes fd (ngit-pack--sha1-file tmp end)))
          (ngit-native-fd-close fd) (setq fd nil)
          (ngit-native-close path)
          (ngit-native-close tmp)
          (ngit-rename-file tmp path t)
          (remhash path ngit-native--sizes))
      (when fd (ngit-native-fd-close fd))
      (ngit-native-close tmp)
      (remhash tmp ngit-native--sizes)
      (when (file-exists-p tmp) (ngit-delete-file tmp)))))

(defun ngit-tr--index-received-pack (repo path idx)
  "Index PATH, completing only missing REF bases available in REPO."
  (let (indexed added)
    (while (not indexed)
      (condition-case err
          (setq indexed (ngit-transport-index-pack path idx))
        (error
         (let* ((message (error-message-string err))
                (oid (and (string-match "\\`fatal: unresolved ref-delta base \\([0-9a-f]\\{40,64\\}\\)\\'" message)
                          (match-string 1 message))))
           (unless (and oid (not (member oid added))
                        (ngit-object-exists-p repo (ngit-unhex oid)))
             (signal (car err) (cdr err)))
           (push oid added)
           (ngit-tr--append-pack-base repo path oid)))))
    indexed))

(defun ngit-tr--pack-keep-message ()
  "Return the lock file message for a retained fetch pack."
  (let ((host (cond ((file-readable-p "/proc/sys/kernel/hostname")
                     (string-trim (ngit--read-file "/proc/sys/kernel/hostname")))
                    ((fboundp 'system-name) (system-name))
                    (t "localhost"))))
    (format "fetch-pack %d on %s\n" (emacs-pid) host)))

(defun ngit-tr--unpack-limit (repo)
  (let* ((limit (ngit-config-int repo "fetch.unpackLimit" -1))
         (limit (if (< limit 0) (ngit-config-int repo "transfer.unpackLimit" 100) limit)))
    (if (< limit 0) 100 limit)))

(defun ngit-tr--pack-count (path)
  (let ((header (and (>= (ngit-native-file-size path) 12)
                     (ngit-native-read-bytes path 0 12))))
    (when (and header (string-prefix-p "PACK" header)) (ngit--be32 header 8))))

(defun ngit-tr--unpack-received (repo path)
  (let ((ngit-pack--thin-bases nil))
    (dolist (record (ngit-pack--scan path nil repo))
      (ngit-write-object repo (symbol-name (aref record 6)) (aref record 7)))))

(defun ngit-tr--fetch-unpack-limit (repo)
  (unless (or ngit-tr--clone ngit-tr--promisor ngit-tr--filter
              ngit-tr--keep-received-pack ngit-tr--fetch-keep)
    (ngit-tr--unpack-limit repo)))

(defun ngit-tr--small-fetch-p (repo path)
  (let ((limit (ngit-tr--fetch-unpack-limit repo)))
    (when limit
      (let ((count (ngit-tr--pack-count path)))
        (and count (or (zerop limit) (< count limit)))))))

(defun ngit-tr--install-pack (repo path &optional check)
  (let* ((dir (expand-file-name "objects/pack/" (ngit-repo-commondir repo)))
         (idx (concat path ".idx"))
         (indexed (ngit-tr--index-received-pack repo path idx))
         (base (concat dir "pack-" (car indexed)))
         (shared (ngit-repo-shared-mode repo)))
    (when check
      ;; Read the received objects alongside the original store without
      ;; installing anything until pull knows that no replay is required.
      (let ((checked (copy-sequence repo)) (pack (ngit--open-pack idx))
            (ngit--pack-order nil) (ngit--rv-repo ngit--rv-repo))
        (aset pack 0 path)
        (aset checked 3 (cons pack (ngit-repo-packs repo)))
        (unwind-protect (funcall check checked)
          (ngit-native-close idx))))
    (if shared (ngit-repo-make-directory repo dir) (ngit-create-directory dir t))
    (ngit-native-close path)
    ;; The mark must exist before the pack it protects does.
    (when ngit-tr--promisor
      (ngit-write-file (concat base ".promisor") ngit-tr--promisor))
    (when (or shared ngit-tr--keep-received-pack)
      (dolist (file (list path idx))
        (set-file-modes file (ngit-native-creation-mode #o444))
        (when shared (ngit--adjust-shared-permissions file shared))))
    (let* ((keep-path (and ngit-tr--keep-received-pack (concat base ".keep")))
           (locked (and ngit-tr--keep-received-pack
                        (condition-case nil
                            (progn (ngit-write-file keep-path ngit-tr--keep-received-pack t)
                                   (set-file-modes keep-path #o600) t)
                          (file-already-exists nil))))
           (final-index (concat base ".idx"))
           installed)
      (unwind-protect
          (progn
            (condition-case nil
                (ngit-rename-file path (concat base ".pack"))
              (file-already-exists nil))
            (condition-case nil
                (ngit-rename-file idx final-index)
              (file-already-exists (ngit-delete-file idx)))
            (ngit-pack--write-reverse-index repo final-index nil
                                            (ngit-native-creation-mode #o444))
            (setq installed t)
            (when locked (setq ngit-tr--kept-pack (car indexed))))
        (when (and locked (not installed))
          (ngit-delete-file keep-path))))
    (aset repo 3 nil)
    (clrhash ngit-native--sizes)))

(defun ngit-tr--fetch-header (conn adv wants progress stateless &optional defer-filter-warning)
  "Build the wants and capabilities replayed by stateless fetch rounds."
  (let ((v2 (= (nth 2 adv) 2)) (first t) parts)
    (when v2
      (push (ngit-tr--pkt "command=fetch") parts)
      (push (ngit-tr--v2-capabilities conn t) parts)
      (push "0001" parts)
      (when ngit-tr--thin-pack (push (ngit-tr--pkt "thin-pack") parts))
      (unless progress (push (ngit-tr--pkt "no-progress") parts))
      (when (eq ngit-tr--include-tag t) (push (ngit-tr--pkt "include-tag") parts))
      (push (ngit-tr--pkt "ofs-delta") parts)
      (when ngit-tr--uri-protocols
        (push (ngit-tr--pkt (concat "packfile-uris " ngit-tr--uri-protocols)) parts)))
    (when (and ngit-tr--filter
               (not (if v2
                        (member "filter" (split-string (or (cdr (assoc "fetch" (nth 1 adv))) "") " " t))
                      (assoc "filter" (ngit-tr--capabilities (nth 1 adv))))))
      ;; Legacy negotiation checks the capability both before and while
      ;; constructing its request.
      (unless defer-filter-warning
        (dotimes (_ (if v2 1 2))
          (ngit-native-write-stderr "warning: filtering not recognized by server, ignoring\n")))
      (setq ngit-tr--filter nil))
    (when (and ngit-tr--filter v2)
      (push (ngit-tr--pkt (concat "filter " ngit-tr--filter "\n")) parts))
    (when (and v2 stateless)
      (dolist (oid ngit-tr--shallow-oids)
        (push (ngit-tr--pkt (concat "shallow " oid)) parts)))
    (dolist (oid wants)
      (push (ngit-tr--pkt
             (concat "want " oid
                     (if (or v2 (not first)) ""
                       (let ((caps (ngit-tr--capabilities (nth 1 adv))))
                         (concat
                          (cond ((assoc "multi_ack_detailed" caps) " multi_ack_detailed")
                                ((assoc "multi_ack" caps) " multi_ack") (t ""))
                          (when (and stateless (assoc "multi_ack_detailed" caps)
                                     (assoc "no-done" caps)) " no-done")
                          (when (assoc "side-band-64k" caps) " side-band-64k")
                          (when (and ngit-tr--thin-pack (assoc "thin-pack" caps)) " thin-pack")
                          (unless progress " no-progress")
                          (when (and (eq ngit-tr--include-tag t) (assoc "include-tag" caps)) " include-tag")
                          (when (assoc "ofs-delta" caps) " ofs-delta")
                          (when ngit-tr--filter " filter")
                          (when (assoc "deepen-since" caps) " deepen-since")
                          (when (assoc "deepen-not" caps) " deepen-not")
                          (when (and ngit-tr--depth-relative (assoc "deepen-relative" caps))
                            " deepen-relative")
                          (when (and (not stateless) (= ngit-hash-raw 32))
                            " object-format=sha256")
                          (when (assoc "agent" caps)
                            (concat " agent=" (if stateless (or (getenv "GIT_USER_AGENT") ngit-tr--http-agent)
                                         ngit-tr--agent))))))
                     "\n")) parts)
      (setq first nil))
    (when (or ngit-tr--shallow-oids (ngit-tr--deepening-p))
      (let ((caps (nth 1 adv)))
        (unless (if v2 (member "shallow" (split-string (or (cdr (assoc "fetch" caps)) "") " " t))
                  (member "shallow" caps))
          (ngit--die "fatal: the receiving end does not support shallow requests"))
        (when (and (not v2) ngit-tr--depth-relative (not (member "deepen-relative" caps)))
          (ngit--die "fatal: the receiving end does not support --deepen")))
      (unless (and v2 stateless)
        (dolist (oid ngit-tr--shallow-oids)
          (push (ngit-tr--pkt (concat "shallow " oid "\n")) parts)))
      (when ngit-tr--depth
        (push (ngit-tr--pkt (format "deepen %d\n" ngit-tr--depth)) parts))
      (when (and v2 ngit-tr--depth-relative) (push (ngit-tr--pkt "deepen-relative\n") parts))
      (when ngit-tr--shallow-since
        (push (ngit-tr--pkt (format "deepen-since %d\n" ngit-tr--shallow-since)) parts))
      (dolist (ref (reverse ngit-tr--shallow-exclude))
        (push (ngit-tr--pkt (concat "deepen-not " ref "\n")) parts)))
    (unless v2
      (when ngit-tr--filter
        (push (ngit-tr--pkt (concat "filter " ngit-tr--filter "\n")) parts))
      (push "0000" parts))
    (apply #'concat (nreverse parts))))

(defun ngit-tr--negotiate-v2 (conn state header &optional ignored-filter)
  "Send fetch rounds until done or ready; leave CONN at pack sections."
  (let ((batch ngit-neg--initial-flush) (in-vain 0) seen-ack
        (common (vector [] 0)) sent finished)
    (catch 'ngit-tr--negotiated
      (while (not finished)
        (let ((count 0) parts oid done packet ready)
          (let ((slots (aref common 0)))
            (dotimes (i (length slots))
              (when (aref slots i)
                (push (ngit-tr--pkt (concat "have " (aref slots i) "\n")) parts))))
          (while (and (< count batch) (setq oid (ngit-neg-next state)))
            (push (ngit-tr--pkt (concat "have " oid "\n")) parts)
            (setq count (1+ count)))
          (setq batch (ngit-neg-next-flush t batch) in-vain (+ in-vain count)
                done (or (= count 0) (and seen-ack (>= in-vain ngit-neg--max-in-vain))))
          (when (and done (not ngit-tr--negotiate-only))
            (push (ngit-tr--pkt "done\n") parts))
          (when (and ngit-tr--negotiate-only done sent)
            (throw 'ngit-tr--negotiated nil))
          (setq sent t)
          (when ignored-filter
            (ngit-native-write-stderr "warning: filtering not recognized by server, ignoring\n"))
          (ngit-transport-write conn (concat header (apply #'concat (nreverse parts)) "0000"))
          (if (and done (not ngit-tr--negotiate-only)) (setq finished t)
            (setq packet (ngit-tr--chomp (ngit-tr--read conn)))
            (ngit-tr--section-header packet "acknowledgments")
            (while (stringp (setq packet (ngit-tr--read conn)))
              (let ((line (ngit-tr--chomp packet)))
                (cond
                 ((equal line "NAK") nil)
                 ((string-prefix-p "ACK " line)
                  ;; get_oid_hex accepts an OID prefix and ignores bad ACKs.
                  (when (and (>= (length line) (+ 4 ngit-hash-hex))
                             (ngit-hex-p (substring line 4 (+ 4 ngit-hash-hex))
                                         ngit-hash-hex))
                    (setq oid (downcase (substring line 4 (+ 4 ngit-hash-hex))))
                    (ngit-neg-ack state oid)
                    (ngit-neg-common-add common oid)
                    (setq seen-ack t in-vain 0)))
                 ((equal line "ready") (setq ready t))
                 (t (ngit--die "fatal: unexpected acknowledgment line: '%s'" line)))))
            (unless (memq packet '(flush delim))
              (ngit--die "fatal: error processing acks: %d" (ngit-tr--packet-status packet)))
            (cond
             (ready
              (unless (eq packet 'delim)
                (ngit--die "fatal: expected packfile to be sent after 'ready'"))
              (setq finished t))
             (t
              (unless (eq packet 'flush)
                (ngit--die "fatal: expected no other sections to be sent after no 'ready'"))))))))
    (aref common 0)))

(defun ngit-tr--read-ack (conn)
  "Return (KIND . OID) for a v0 ACK or NAK."
  (let* ((packet (ngit-tr--read conn))
         (line (and (stringp packet) (ngit-tr--chomp packet))))
    (cond
     ((equal line "NAK") '(nak))
     ((and line (string-prefix-p "ACK " line) (>= (length line) (+ 4 ngit-hash-hex))
           (ngit-hex-p (substring line 4 (+ 4 ngit-hash-hex)) ngit-hash-hex))
      (let ((kind (cond ((string-suffix-p " common" line) 'common)
                        ((string-suffix-p " ready" line) 'ready)
                        ((string-suffix-p " continue" line) 'continue)
                        (t 'ack)))
            (oid (substring line 4 (+ 4 ngit-hash-hex))))
        (when ngit-tr--fetch-pack-trace (funcall ngit-tr--fetch-pack-trace 'ack kind oid))
        (cons kind oid)))
     (t (ngit--die "fatal: git fetch-pack: expected ACK/NAK, got '%s'" (or line ""))))))

(defun ngit-tr--read-v0-shallows (conn)
  (when (ngit-tr--deepening-p)
    (let (packet)
      (while (stringp (setq packet (ngit-tr--chomp (ngit-tr--read conn))))
        (ngit-tr--receive-shallow-line packet))
      (unless (eq packet 'flush) (ngit--die "fatal: invalid shallow response")))))

(defun ngit-tr--negotiate-v0 (conn state adv header stateless)
  "Port find_common's pipelined or stateless multi_ack negotiation."
  (let* ((caps (nth 1 adv))
         (multi (cond ((member "multi_ack_detailed" caps) 2)
                      ((member "multi_ack" caps) 1) (t 0)))
         (no-done (and stateless (= multi 2) (member "no-done" caps)))
         (send (if ngit-tr--fetch-pack-rpc #'ngit-tr--rpc-write #'ngit-transport-write))
         (count 0) (flushes 0) (flush-at ngit-neg--initial-flush)
         (in-vain 0) got-continue got-ready got-ack
         (replay (if stateless header ""))
         (request (if stateless header "")) oid)
    (unless stateless
      (ngit-transport-write conn header)
      (ngit-tr--read-v0-shallows conn))
    (catch 'negotiated
      (while (setq oid (ngit-neg-next state))
        (when ngit-tr--fetch-pack-trace (funcall ngit-tr--fetch-pack-trace 'have oid))
        (setq request (concat request (ngit-tr--pkt (concat "have " oid "\n")))
              count (1+ count) in-vain (1+ in-vain))
        (when (>= count flush-at)
          (funcall send conn (concat request "0000"))
          (when ngit-tr--fetch-pack-rpc (ngit-transport-write conn "0000"))
          (when stateless (ngit-tr--read-v0-shallows conn))
          (setq request replay flushes (1+ flushes)
                flush-at (ngit-neg-next-flush stateless count))
          ;; Keep one window in flight on stateful pipes.
          (unless (and (not stateless) (= count ngit-neg--initial-flush))
            (let (ack)
              (while (not (eq (car (setq ack (ngit-tr--read-ack conn))) 'nak))
                (let ((kind (car ack)) (hex (cdr ack)))
                  (when (eq kind 'ack)
                    (setq flushes 0 multi 0 got-ack t)
                    (throw 'negotiated t))
                  (let ((was-common (ngit-neg-ack state hex)))
                    (cond
                     ((and stateless (eq kind 'common) (not was-common))
                      (setq replay (concat replay (ngit-tr--pkt (concat "have " hex "\n")))
                            request replay in-vain 0))
                     ((or (not stateless) (not (eq kind 'common))) (setq in-vain 0))))
                (setq got-ack t got-continue t)
                (when (eq (car ack) 'ready) (setq got-ready t))))
            (setq flushes (1- flushes))
            (when (or got-ready (and got-continue (> in-vain ngit-neg--max-in-vain)))
              (throw 'negotiated t)))))))
    (unless (and got-ready no-done)
      (when ngit-tr--fetch-pack-trace (funcall ngit-tr--fetch-pack-trace 'done))
      (funcall send conn (concat request (ngit-tr--pkt "done\n")))
      (when ngit-tr--fetch-pack-rpc (ngit-transport-write conn "0000"))
      (when stateless (ngit-tr--read-v0-shallows conn)))
    (unless got-ack (setq multi 0 flushes (1+ flushes)))
    (catch 'acked
      (while (or (> flushes 0) (> multi 0))
        (let ((ack (ngit-tr--read-ack conn)))
          (cond ((eq (car ack) 'ack) (throw 'acked t))
                ((eq (car ack) 'nak) (setq flushes (1- flushes)))
                (t (setq multi 1))))))))

(defun ngit-tr--packet-status (packet)
  "Return Git's packet_read_status number for a control PACKET."
  (cond ((eq packet 'flush) 2) ((eq packet 'delim) 3)
        ((eq packet 'response-end) 4) (t 0)))

(defun ngit-tr--section-header (packet section)
  "Require SECTION after PACKET_READ_CHOMP_NEWLINE, as fetch-pack does."
  (unless (equal packet section)
    (if (stringp packet)
        (ngit--die "fatal: expected '%s', received '%s'" section packet)
      (ngit--die "fatal: expected '%s'" section))))

(defun ngit-tr--receive-shallow-line (line)
  (let* ((remove (string-prefix-p "unshallow " line))
         (start (cond (remove 10) ((string-prefix-p "shallow " line) 8)
                      (t (ngit--die "fatal: expected shallow/unshallow, got %s" line))))
         (oid (and (>= (length line) (+ start ngit-hash-hex))
                   (substring line start (+ start ngit-hash-hex)))))
    (unless (and oid (ngit-hex-p oid ngit-hash-hex))
      (ngit--die "fatal: invalid %s line: %s" (if remove "unshallow" "shallow") line))
    (setq oid (downcase oid))
    (if remove
        (progn
          (unless (member oid ngit-tr--shallow-oids)
            (ngit--die (if (gethash oid ngit--commit-table)
                           "fatal: no shallow found: %s" "fatal: object not found: %s")
                       line))
          (setq ngit-tr--shallow-oids (delete oid ngit-tr--shallow-oids)))
      (unless (member oid ngit-tr--shallow-oids) (push oid ngit-tr--shallow-oids)))))

(defun ngit-tr--write-shallow (repo before after)
  (unless (equal before after)
    (let* ((path (ngit-shallow-file repo)) (lock (ngit-repo-lock repo path)))
      (unwind-protect
          (progn
            (unless (equal before (ngit-shallow-read repo))
              (ngit--die "fatal: shallow file changed during fetch"))
            (if after
                (progn
                  (dolist (oid after)
                    (unless (eq (ngit--object-type repo oid) 'commit)
                      (ngit--die "fatal: shallow object %s is not a commit" oid)))
                  (ngit-commit-lock lock (concat (mapconcat #'identity (sort after #'string<) "\n") "\n"))
                  (setq lock nil))
              (when (file-exists-p path) (ngit-delete-file path)))
            (ngit-shallow-forget repo))
        (when lock (ngit-unlock lock))))))

(defun ngit-tr--pack-sections (conn refs)
  "Consume v2 sections, require the packfile header and return any URI entries."
  (let ((packet (ngit-tr--chomp (ngit-tr--read conn))) uris)
    (dolist (section '("shallow-info" "wanted-refs"))
      (when (equal packet section)
        (while (stringp (setq packet (ngit-tr--chomp (ngit-tr--read conn))))
          (if (equal section "shallow-info")
              (ngit-tr--receive-shallow-line packet)
            (unless (and (> (length packet) ngit-hash-hex)
                         (ngit-hex-p (substring packet 0 ngit-hash-hex) ngit-hash-hex)
                         (= (aref packet ngit-hash-hex) ?\s))
              (ngit--die "fatal: expected wanted-ref, got '%s'" packet))
            (let ((ref (assoc (substring packet (1+ ngit-hash-hex)) refs)))
              (unless ref (ngit--die "fatal: unexpected wanted-ref: '%s'" packet))
              (setcar (cdr ref) (downcase (substring packet 0 ngit-hash-hex))))))
        (unless (if (equal section "shallow-info") (memq packet '(flush delim)) (eq packet 'delim))
          (ngit--die "fatal: error processing %s: %d"
                     (if (equal section "shallow-info") "shallow info" "wanted refs")
                     (ngit-tr--packet-status packet)))
        (setq packet (ngit-tr--chomp (ngit-tr--read conn)))))
    (when (and ngit-tr--uri-protocols (equal packet "packfile-uris"))
      (while (stringp (setq packet (ngit-tr--chomp (ngit-tr--read conn))))
        (unless (and (> (length packet) (1+ ngit-hash-hex))
                     (ngit-hex-p (substring packet 0 ngit-hash-hex) ngit-hash-hex)
                     (= (aref packet ngit-hash-hex) ?\s))
          (ngit--die "fatal: malformed packfile URI: %s" packet))
        (push (cons (substring packet 0 ngit-hash-hex)
                    (substring packet (1+ ngit-hash-hex))) uris))
      (unless (eq packet 'delim)
        (ngit--die "fatal: expected delimiter after packfile URIs"))
      (setq packet (ngit-tr--chomp (ngit-tr--read conn))))
    (ngit-tr--section-header packet "packfile")
    (nreverse uris)))

(defun ngit-tr--receive (repo conn adv wants &optional check sought)
  (cond ((eq (aref conn 0) 'ngit-bundle) (ngit-clone-bundle-receive repo conn wants check))
        ((ngit-tr--inline-p conn) (ngit-tr--inline-receive repo conn wants))
        ((and (fboundp 'ngit-http-dumb-p) (ngit-http-dumb-p conn))
         (require 'ngit-http-dumb)
         (ngit-http-dumb-receive repo conn wants check))
        (t (ngit-tr--receive-wire repo conn adv wants check sought))))

(defun ngit-tr--known-wants-p (repo wants)
  (let ((tips (cons (ngit-resolve-ref repo "HEAD") (mapcar #'cadr (ngit-list-refs repo)))))
    (seq-every-p (lambda (oid)
                   (or (null oid)
                       (and (member oid tips) (ngit-object-exists-p repo (ngit-unhex oid)))))
                 wants)))

(defun ngit-tr--receive-wire (repo conn adv wants &optional check sought)
  "Negotiate WANTS and feed the resulting sideband pack to the installer."
  (let* ((ngit-neg--trace-complete
          (and ngit-tr--fetch-pack-trace
               (lambda (oid) (funcall ngit-tr--fetch-pack-trace 'complete oid))))
         (ngit--commit-table (make-hash-table :test 'equal))
         (before (ngit-shallow-oids repo))
         (state (unless (or (and (null wants) (not ngit-tr--fetch-pack-trace))
                            (and (not ngit-tr--clone) (not ngit-tr--refetch)
                                 ;; Legacy advertisements reveal whether the server is shallow.
                                 (or (not before) (and (/= (nth 2 adv) 2) (not (nth 3 adv))))
                                 (not ngit-tr--fetch-pack-trace)
                                 (not (ngit-tr--deepening-p)) (ngit-tr--known-wants-p repo wants)))
                  ;; A refetch offers no haves, so the server sends everything.
                  (if ngit-tr--refetch (vector repo (ngit--pq-new t) 0 nil)
                    (ngit-neg-init repo (car adv) ngit-tr--negotiation-tips))))
         (ngit-tr--shallow-oids (copy-sequence before))
         (seen (make-hash-table :test 'equal)) needed)
    (dolist (oid wants)
      (when (and state oid (or ngit-tr--clone ngit-tr--fetch-pack-rpc (not (gethash oid seen)))
                 (or ngit-tr--refetch
                     (ngit-tr--deepening-p) (not (ngit-neg-complete-p oid))))
        (puthash oid t seen) (push oid needed)))
    (when ngit-tr--fetch-pack-trace (funcall ngit-tr--fetch-pack-trace 'wants needed))
    (if (null needed)
        (progn
          (when (and (/= (nth 2 adv) 2)
                     (not (and (fboundp 'ngit-http-p) (ngit-http-p conn))))
            (ngit-transport-write conn "0000"))
          (when check (funcall check repo)))
      (let* ((v2 (= (nth 2 adv) 2))
             (http (and (fboundp 'ngit-http-p) (ngit-http-p conn)))
             (stateless (or http (and (not v2) ngit-tr--fetch-pack-rpc)))
             (progress (if ngit-tr--fetch-progress (eq ngit-tr--fetch-progress t)
                         (ngit-transport-tty-p)))
             (uri-config
              (and v2 (member "packfile-uris"
                              (split-string (or (cdr (assoc "fetch" (nth 1 adv))) "") " " t))
                   (ngit-config-get repo "fetch.uriprotocols")))
             (ngit-tr--uri-protocols (and uri-config (not (string-empty-p uri-config)) uri-config))
             (requested-filter ngit-tr--filter)
             (header (ngit-tr--fetch-header conn adv (nreverse needed) progress stateless v2))
             (tmp (if check (make-temp-file "ngit-pull-")
                    (expand-file-name (concat "objects/pack/incoming-" (number-to-string (emacs-pid)))
                                      (ngit-repo-commondir repo)))) fd uris)
        (if v2
            (ngit-tr--negotiate-v2 conn state header (and requested-filter (not ngit-tr--filter)))
          (ngit-tr--negotiate-v0 conn state adv header stateless))
        (when v2
          (setq uris (ngit-tr--pack-sections
                      conn (or sought (seq-filter (lambda (ref) (member (nth 1 ref) wants)) (car adv))))))
        (ngit-create-directory (file-name-directory tmp) t)
        (setq fd (ngit-pack--open-output tmp))
        (unwind-protect
            (let (packet finished (progress-tail ""))
              (while (not finished)
                (setq packet (ngit-tr--read conn fd))
                (cond
                 ((eq packet 'pack-data) nil)
                 ((memq packet '(flush response-end)) (setq finished t))
                 ((eq packet 'delim) nil)
                 ((stringp packet)
                  (let ((channel (aref packet 0)))
                    (cond ((= channel 1) (ngit-pack--write-bytes fd (substring packet 1)))
                          ((= channel 2)
                           (when progress
                             (setq progress-tail
                                   (ngit-tr--remote-output-fragment progress-tail (substring packet 1)))))
                          ((= channel 3) (ngit--die "fatal: %s" (substring packet 1)))
                          (t (ngit--die "fatal: protocol error in pack stream")))))))
              (unless (string-empty-p progress-tail) (ngit-tr--display-remote-output progress-tail))
              (when v2
                (cond (http (ngit-http-response-end conn 'fetch))
                      (ngit-tr--fetch-pack-rpc
                       (unless (eq (ngit-tr--read conn nil t) 'response-end)
                         (ngit--die "fatal: expected response end packet after packfile")))))
              (ngit-native-fd-close fd) (setq fd nil)
              (if uris
                  (let ((ngit-tr--keep-received-pack (ngit-tr--pack-keep-message)))
                    (ngit-tr--install-pack repo tmp)
                    (require 'ngit-pack-uris)
                    (ngit-pack-uris-install repo uris)
                    (when check (funcall check repo)))
                (cond
                 (ngit-tr--receive-pack-installer
                  (funcall ngit-tr--receive-pack-installer repo tmp check))
                 ((and (not check) (ngit-tr--small-fetch-p repo tmp))
                  (ngit-tr--unpack-received repo tmp))
                 (t (ngit-tr--install-pack repo tmp check))))
              (dolist (line (nth 3 adv))
                (let ((oid (substring line 8)))
                  (unless (ngit-hex-p oid ngit-hash-hex)
                    (ngit--die "fatal: invalid shallow advertisement"))
                  (when (ngit-object-exists-p repo (ngit-unhex oid))
                    (ngit-tr--receive-shallow-line line))))
              (unless (or ngit-tr--update-shallow ngit-tr--clone
                          ngit-tr--depth ngit-tr--shallow-since ngit-tr--shallow-exclude
                          (equal (sort (copy-sequence before) #'string<)
                                 (sort (copy-sequence ngit-tr--shallow-oids) #'string<)))
                (ngit--die "fatal: refusing to update .git/shallow"))
              (ngit-tr--write-shallow repo before ngit-tr--shallow-oids))
          (when fd (ngit-native-fd-close fd))
          (ngit-native-close tmp)
          (remhash tmp ngit-native--sizes)
          (when (file-exists-p (concat tmp ".idx"))
            (ngit-delete-file (concat tmp ".idx")))
          (when (file-exists-p tmp) (ngit-delete-file tmp)))))))

(declare-function ngit-for-each-ref--sort "ngit-for-each-ref" (repo rows keys &optional ignore-case))
(declare-function ngit-for-each-ref--sort-spec "ngit-for-each-ref" (spec))
(declare-function ngit--ref-format-validate "ngit-branch" (fmt &optional for-each-ref))

(defun ngit-cmd-ls-remote (repo args)
  (when (equal args '("-h")) (ngit--option-help "ls-remote"))
  (let (heads tags symrefs refs-only quiet exit-code get-url names remote sort-key literal sort-descending
        (ngit-tr--upload-program nil)
        (ngit-tr--any-format t)
        (ngit-tr--server-options nil))
    (while args
      (unless literal (setq args (ngit--short-options args "ls-remote" "qtbh" "o" nil)))
      (let ((a (pop args)))
        (when (and (not literal) (string-prefix-p "--" a) (not (equal a "--")))
          (let* ((separator (string-search "=" a))
                 (name (substring a 2 separator))
                 (positive (string-remove-prefix "no-" name))
                 (negated (not (equal positive name)))
                 (options '("quiet" "upload-pack" "tags" "branches" "heads" "refs"
                            "get-url" "sort" "exit-code" "symref" "server-option"))
                 (matches (unless (member positive options)
                            (seq-filter (lambda (option) (string-prefix-p positive option)) options))))
            (when (cdr matches)
              (let ((choices (last matches 2))
                    (prefix (if negated "--no-" "--")))
                (ngit-native-write-stderr
                 (format "error: ambiguous option: %s (could be %s%s or %s%s)\n"
                         name prefix (car choices) prefix (cadr choices)))
                (ngit--option-help "ls-remote")))
            (when matches
              (setq a (concat (if negated "--no-" "--") (car matches)
                              (and separator (substring a separator)))))))
        (cond (literal (if remote (push (ngit-refname-bytes a) names) (setq remote a)))
              ((ngit--option-stop-p a) (setq literal t))
              ((member a '("--heads" "-h" "-b" "--branches")) (setq heads t))
              ((member a '("--tags" "-t")) (setq tags t))
              ((equal a "--refs") (setq refs-only t))
              ((equal a "--symref") (setq symrefs t))
              ((equal a "--exit-code") (setq exit-code t))
              ((member a '("-q" "--quiet")) (setq quiet t))
              ((equal a "--get-url") (setq get-url t))
              ((member a '("--no-heads" "--no-branches")) (setq heads nil))
              ((equal a "--no-tags") (setq tags nil))
              ((equal a "--no-symref") (setq symrefs nil))
              ((equal a "--no-refs") (setq refs-only nil))
              ((equal a "--no-quiet") (setq quiet nil))
              ((equal a "--no-exit-code") (setq exit-code nil))
              ((equal a "--no-get-url") (setq get-url nil))
              ((equal a "--no-sort") (setq sort-key nil))
              ((equal a "--no-upload-pack") (setq ngit-tr--upload-program nil))
              ((equal a "--upload-pack")
               (setq ngit-tr--upload-program (or (pop args) (ngit--option-missing "ls-remote" a))))
              ((string-prefix-p "--upload-pack=" a)
               (setq ngit-tr--upload-program (substring a 14)))
              ((or (equal a "--sort") (string-prefix-p "--sort=" a))
               (let ((key (if (equal a "--sort")
                              (or (pop args) (ngit--option-missing "ls-remote" a))
                            (substring a 7))))
                 (setq sort-descending (string-prefix-p "-" key)
                       sort-key (string-remove-prefix "-" key))))
              ((or (member a '("-o" "--server-option" "--no-server-option"))
                   (string-prefix-p "--server-option=" a) (string-prefix-p "-o" a))
               (setq args (ngit-tr--parse-server-option a args)))
              ((string-prefix-p "-" a)
               (ngit--option-error "ls-remote" a "error: unknown option `%s'" a))
              ((null remote) (setq remote a)) (t (push (ngit-refname-bytes a) names)))))
    (setq ngit-tr--server-options (nreverse ngit-tr--server-options))
    (when (and (stringp sort-key) (not (equal sort-key "refname")))
      (require 'ngit-for-each-ref)
      (require 'ngit-branch)
      (ngit--ref-format-validate
       (concat "%(" (aref (ngit-for-each-ref--sort-spec sort-key) 2) ")") t))
    (when (and repo (null remote) (ngit-tr--no-remote-p repo))
      (ngit--die "fatal: No remote configured to list refs from."))
    (let* ((implicit (null remote)) (remote (or remote (if repo (ngit-tr--default-remote repo) "origin")))
           (url (ngit-tr--url repo remote)))
      (when (and (not get-url) (string-empty-p url))
        (ngit--die "fatal: bad repository ''"))
      (if get-url (progn (ngit--emit url "\n") 0)
        (let* ((ngit-tr--upload-program
                (or ngit-tr--upload-program
                    (and repo (ngit-config-get repo (concat "remote." remote ".uploadpack")))))
               (conn (ngit-tr--open-upload repo url)) (count 0))
          (unwind-protect
              (let* ((adv (ngit-tr--advertise
                           conn nil (append (and tags '("refs/tags/"))
                                            (and heads '("refs/heads/")))))
                     (refs (car adv))
                     (sort-by-name (and sort-key (not get-url)))
                     (separate-peeled (and (not refs-only) (or sort-by-name names))))
                (when separate-peeled
                  (setq refs
                        (cl-mapcan (lambda (ref)
                                     (cons ref (when (nth 3 ref)
                                                 (list (list (concat (car ref) "^{}") (nth 3 ref))))))
                                   refs)))
                (when sort-by-name
                  (setq refs
                        (if (equal sort-key "refname")
                            (sort refs (lambda (left right)
                                         (if sort-descending (string> (car left) (car right))
                                           (string< (car left) (car right)))))
                          (condition-case failure
                              (ngit-for-each-ref--sort
                               repo refs (list (if sort-descending (concat "-" sort-key) sort-key)))
                            (error
                             (let ((missing
                                    (seq-find (lambda (ref)
                                                (and (cadr ref)
                                                     (or (not repo)
                                                         (not (ngit-object-exists-p repo (ngit-unhex (cadr ref)))))))
                                              (append (cdr refs) (list (car refs))))))
                               (if missing
                                   (ngit--die "fatal: missing object %s for %s" (cadr missing) (car missing))
                                 (signal (car failure) (cdr failure)))))))))
                (unless (or (ngit-tr--inline-p conn)
                            (and (fboundp 'ngit-http-dumb-p) (ngit-http-dumb-p conn)))
                  (ngit-transport-write conn "0000"))
                (when (and implicit (not quiet)) (ngit-native-write-stderr (concat "From " (ngit-tr--display-url url) "\n")))
                (dolist (ref refs)
                  (let ((name (car ref)) (oid (nth 1 ref)))
                    (when (and oid (or (not (or heads tags))
                                       (and heads (string-prefix-p "refs/heads/" name))
                                       (and tags (string-prefix-p "refs/tags/" name)))
                               (or (not refs-only) (string-prefix-p "refs/" name))
                               (or (null names)
                                   (seq-some (lambda (pattern)
                                               (or (ngit-wildmatch pattern name)
                                                   (ngit-wildmatch (concat "*/" pattern) name))) names)))
                      (setq count (1+ count))
                      (when (and symrefs (nth 2 ref)) (ngit--emit "ref: " (nth 2 ref) "\t" name "\n"))
                      (ngit--emit oid "\t" name "\n")
                      (when (and (nth 3 ref) (not refs-only) (not separate-peeled))
                        (ngit--emit (nth 3 ref) "\t" name "^{}\n")))))
                (if (and exit-code (= count 0)) 2 0))
            (ngit-tr--finish-write conn)
            (ngit-tr--close conn)))))))

(declare-function ngit-submodule-clone-parameters "ngit-submodule-update" (specs references))
(declare-function ngit-submodule-clone-recurse "ngit-submodule-update" (repo options))
(declare-function ngit-clone-bundle-read "ngit-clone-bundle" (repo path &optional branch))
(declare-function ngit-clone-bundle-default-head "ngit-clone-bundle" (repo))
(declare-function ngit-bundle-header "ngit-bundle" (path &optional quiet name))
(declare-function ngit-clone-local-finalize-packs "ngit-clone-local" (repo))
(declare-function ngit-remote-inspect--rewrite "ngit-remote-inspect" (repo url kind))
(declare-function ngit-cli--option-error-usage "ngit-cli-usage" (command))

(defun ngit-clone--usage-error (message)
  (require 'ngit-cli-usage)
  (let ((usage (replace-regexp-in-string
                (regexp-quote "    --[no-]recursive[=<pathspec>]\n                          alias of --recurse-submodules")
                "    --[no-]recursive ...  alias of --recurse-submodules"
                (ngit-cli--option-error-usage "clone") t t)))
    (ngit--die-with 129 "%s\n\n%s" message (string-remove-suffix "\n" usage))))

(defun ngit-clone--source (source)
  (unless (string-empty-p source)
    (let ((path (ngit--setup-path source default-directory)))
      (catch 'found
        (dolist (candidate (list (expand-file-name ".git" path) path
                                 (concat (directory-file-name path) ".git/.git")
                                 (concat (directory-file-name path) ".git")))
          (cond
           ((ngit--git-directory-p candidate default-directory)
            (throw 'found candidate))
           ((and (file-regular-p candidate)
                 (string-prefix-p "gitdir: " (ngit-native-read-file candidate 8)))
            (let ((dir (ngit--gitdir-from-file candidate (file-name-directory candidate))))
              (when (ngit--git-directory-p dir default-directory)
                (throw 'found dir))))))
        (dolist (candidate (list path (concat (directory-file-name path) ".bundle")))
          (when (and (file-regular-p candidate)
                     (progn (require 'ngit-bundle)
                            (ngit-bundle-header candidate t)))
            (throw 'found (cons 'bundle candidate))))
        (when (file-regular-p path) (cons 'file path))))))

(defun ngit-clone--basename (source bare bundle)
  (let* ((scheme (string-search "://" source))
         (name (if scheme (substring source (+ scheme 3)) source)))
    (setq name (replace-regexp-in-string "[/[:space:]]+$" "" name))
    (setq name (string-remove-suffix "/.git" name))
    (when (and scheme (not (string-search "/" name)))
      (setq name (replace-regexp-in-string "^.*@" "" name)
            name (replace-regexp-in-string ":[0-9]+$" "" name)))
    (setq name (string-remove-suffix (if bundle ".bundle" ".git")
                                     (replace-regexp-in-string "^.*[/:]" "" name)))
    (setq name (string-trim (replace-regexp-in-string "[[:cntrl:][:space:]]+" " " name)))
    (when (string-empty-p name)
      (ngit--die "fatal: No directory name could be guessed.\nPlease specify a directory on the command line"))
    (if bare (concat name ".git") name)))

(defun ngit-clone--nonempty-p (path)
  (and (or (file-exists-p path) (file-symlink-p path))
       (or (not (file-directory-p path)) (> (length (directory-files path)) 2))))

(defun ngit-clone--checkout-warning ()
  "warning: Clone succeeded, but checkout failed.\nYou can inspect what was checked out with 'git status'\nand retry with 'git restore --source=HEAD :/'\n")

(defun ngit-clone--remove (path existed)
  (when (file-directory-p path)
    (if existed
        (dolist (name (directory-files path t directory-files-no-dot-files-regexp t))
          (if (and (file-directory-p name) (not (file-symlink-p name)))
              (ngit-delete-directory name t)
            (ngit-delete-file name)))
      (ngit-delete-directory path t))))

(defun ngit-clone--init (dest bare template gitdir separate ref-format)
  (let ((ngit-ref-inhibit-hooks t))
    (ngit-init-repository dest bare nil template gitdir
                          (append '(:quiet t :object-format "sha1")
                                  (when separate '(:separate t))
                                  (when ref-format (list :ref-format ref-format))))))

(defun ngit-clone--write-parameters (repo parameters)
  "Append the -c PARAMETERS to REPO's configuration; die at a bad one."
  (require 'ngit-config-edit)
  (let (writes)
    (dolist (parameter parameters)
      (let* ((equals (string-search "=" parameter))
             (key (if equals (substring parameter 0 equals) parameter))
             (first (string-search "." key))
             (last (and first (string-match "\\.[^.]*$" key)))
             (error-message
              (cond
               ((not first) "error: key does not contain a section: %s\n")
               ((and (not equals) (equal (downcase key) "clone.defaultremotename"))
                (setq key (downcase key))
                "error: missing value for '%s'\n")
               ((not (and (string-match-p "\\`[a-zA-Z0-9-]+\\'" (substring key 0 first))
                          (string-match-p "\\`[a-zA-Z][a-zA-Z0-9-]*\\'" (substring key (1+ last)))))
                "error: invalid key: %s\n"))))
        (when error-message
          ;; The parameters before the bad one stay written.
          (ngit-config-set-batch repo (nreverse writes))
          (ngit-native-write-stderr (format error-message key))
          (ngit--die "fatal: unable to write parameters to config file"))
        ;; Git lowers the case of everything but the subsection.
        (setq key (concat (downcase (substring key 0 first)) (substring key first last)
                          (downcase (substring key last))))
        (push (cons :add (cons key (if equals (substring parameter (1+ equals)) "true")))
              writes)))
    (ngit-config-set-batch repo (nreverse writes))))

(defun ngit-cmd-clone (repo args)
  ;; By `require', which takes the byte code; an autoload reads the source.
  (require 'ngit-setup-cold)
  (let ((index (getenv "GIT_INDEX_FILE"))
        (worktree (getenv "GIT_WORK_TREE"))
        (common (getenv "GIT_COMMON_DIR"))
        (objects (getenv "GIT_OBJECT_DIRECTORY"))
        (process-environment (ngit--other-repo-environment t)))
    (ngit-clone--run repo args index worktree common objects)))

(defun ngit-clone--run (_repo args index worktree common objects)
  (when (equal args '("-h")) (ngit--option-help "clone"))
  (let (bare branch no-checkout no-local no-hardlinks quiet source dest template no-tags single
        (ngit--shared-mode-fixed 'unset)
        shared references dissociate mirror origin separate ref-format parameters reject-shallow
        unsupported literal local sparse bundle-uri bundle-settings
        (ngit-transport--address-family nil)
        recurse shallow-submodules remote-submodules also-filter jobs
        (ngit-tr--fetch-progress nil)
        (ngit-tr--clone t)
        (ngit-transport--verbose nil)
        (ngit-tr--depth nil) (ngit-tr--depth-relative nil)
        (ngit-tr--shallow-since nil) (ngit-tr--shallow-exclude nil)
        (ngit-tr--upload-program nil)
        (ngit-tr--server-options nil)
        (ngit-tr--filter nil) (ngit-tr--promisor nil) filters filter)
    (while args
      (unless literal (setq args (ngit--short-options args "clone" "qnvsl46" "boucj" nil)))
      (let* ((a (pop args))
             (equals (string-search "=" a))
             (option (if equals (substring a 0 equals) a)))
        (cond (literal
               (cond ((null source) (setq source a)) ((null dest) (setq dest a))
                     (t (ngit-clone--usage-error "fatal: Too many arguments."))))
              ((member a '("--" "--end-of-options")) (setq literal t))
              ((member a '("--bare" "--naked")) (setq bare t))
              ((member a '("--no-bare" "--no-naked")) (setq bare nil))
              ((equal a "--mirror") (setq mirror t))
              ((equal a "--no-mirror") (setq mirror nil))
              ((member a '("-v" "--verbose")) (setq quiet nil ngit-transport--verbose t))
              ((equal a "--no-verbose") (setq quiet nil ngit-transport--verbose nil))
              ((equal a "--no-quiet") (setq quiet nil))
              ((equal a "--progress") (setq ngit-tr--fetch-progress t))
              ((equal a "--no-progress") (setq ngit-tr--fetch-progress 'off))
              ((equal a "--checkout") (setq no-checkout nil))
              ((equal a "--reject-shallow") (setq reject-shallow t))
              ((equal a "--no-reject-shallow") (setq reject-shallow 'off))
              ((equal a "--no-template") (setq template nil))
              ((equal a "--no-origin") (setq origin nil))
              ((equal a "--no-branch") (setq branch nil))
              ((equal a "--no-upload-pack") (setq ngit-tr--upload-program nil))
              ((equal a "--no-depth") (setq ngit-tr--depth nil))
              ((equal a "--no-shallow-since") (setq ngit-tr--shallow-since nil))
              ((equal a "--no-shallow-exclude") (setq ngit-tr--shallow-exclude nil))
              ((equal a "--no-separate-git-dir") (setq separate nil))
              ((equal a "--no-ref-format") (setq ref-format nil))
              ((equal a "--no-config") (setq parameters nil))
              ((equal a "--no-jobs") (setq jobs nil))
              ((member a '("-4" "--ipv4" "-6" "--ipv6"))
               (setq ngit-transport--address-family (if (member a '("-4" "--ipv4")) 4 6)))
              ((member option '("-c" "--config" "--separate-git-dir" "--ref-format" "-j" "--jobs"))
               (let ((value (or (and equals (substring a (1+ equals))) (pop args)
                                (ngit--option-missing "clone" option))))
                 (cond ((member option '("-c" "--config")) (push value parameters))
                       ((equal option "--separate-git-dir") (setq separate value))
                       ((equal option "--ref-format") (setq ref-format value))
                       ((not (string-match-p "^[+-]?[0-9]+$" value))
                        (ngit--die-with 129 (if (equal option "-j")
                                              "error: switch `j' expects a numerical value"
                                            "error: option `jobs' expects a numerical value")))
                       ((member option '("-j" "--jobs")) (setq jobs value)))))
              ((member option '("--recurse-submodules" "--recursive"))
               (push (if equals (substring a (1+ equals)) ".") recurse))
              ((member a '("--no-recurse-submodules" "--no-recursive")) (setq recurse nil))
              ((equal a "--shallow-submodules") (setq shallow-submodules t))
              ((equal a "--no-shallow-submodules") (setq shallow-submodules nil))
              ((equal a "--remote-submodules") (setq remote-submodules t))
              ((equal a "--no-remote-submodules") (setq remote-submodules nil))
              ((equal a "--also-filter-submodules") (setq also-filter t))
              ((equal a "--no-also-filter-submodules") (setq also-filter nil))
              ((equal a "--sparse") (setq sparse t))
              ((equal a "--no-sparse") (setq sparse nil))
              ((equal option "--filter")
               (push (if equals (substring a (1+ equals))
                       (or (pop args) (ngit--option-missing "clone" option)))
                     filters))
              ((equal a "--no-filter") (setq filters nil))
              ((equal option "--bundle-uri")
               (setq bundle-uri (if equals (substring a (1+ equals))
                                  (or (pop args) (ngit--option-missing "clone" option)))))
              ((equal a "--no-bundle-uri") (setq bundle-uri nil))
              ((equal a "--no-tags") (setq no-tags t))
              ((equal a "--tags") (setq no-tags nil))
              ((equal a "--single-branch") (setq single t))
              ((equal a "--no-single-branch") (setq single 'off))
              ((member option '("--depth" "--shallow-since" "--shallow-exclude"))
               (setq args (ngit-tr--shallow-option nil "clone" a args)))
              ((member a '("-b" "--branch")) (setq branch (or (pop args) (ngit--option-missing "clone" a))))
              ((string-prefix-p "--branch=" a) (setq branch (substring a 9)))
              ((member a '("-o" "--origin")) (setq origin (or (pop args) (ngit--option-missing "clone" a))))
              ((string-prefix-p "--origin=" a) (setq origin (substring a 9)))
              ((or (member a '("--server-option" "--no-server-option"))
                   (string-prefix-p "--server-option=" a))
               (setq args (ngit-tr--parse-server-option a args)))
              ((member a '("-n" "--no-checkout")) (setq no-checkout t))
              ((member a '("-q" "--quiet")) (setq quiet t ngit-transport--verbose nil))
              ((equal a "--template")
               (unless args (ngit--option-missing "clone" "--template"))
               (setq template (pop args)))
              ((string-prefix-p "--template=" a) (setq template (substring a 11)))
              ((equal a "--no-local") (setq no-local t local nil))
              ((member a '("-l" "--local")) (setq no-local nil local t))
              ((member a '("-s" "--shared")) (setq shared t))
              ((equal a "--no-shared") (setq shared nil))
              ((equal a "--dissociate") (setq dissociate t))
              ((equal a "--no-dissociate") (setq dissociate nil))
              ((member a '("--no-reference" "--no-reference-if-able")) (setq references nil))
              ((member a '("--reference" "--reference-if-able"))
               (push (cons (or (pop args) (ngit--option-missing "clone" a))
                           (equal a "--reference-if-able")) references))
              ((string-prefix-p "--reference=" a) (push (cons (substring a 12) nil) references))
              ((string-prefix-p "--reference-if-able=" a) (push (cons (substring a 20) t) references))
              ((member a '("-u" "--upload-pack"))
               (setq ngit-tr--upload-program (or (pop args) (ngit--option-missing "clone" a))))
              ((string-prefix-p "--upload-pack=" a)
               (setq ngit-tr--upload-program (substring a 14)))
              ((equal a "--no-hardlinks") (setq no-hardlinks t))
              ((equal a "--hardlinks") (setq no-hardlinks nil))
              ((and (string-prefix-p "-" a) (not (equal a "-")))
               (or (ngit--option-error "clone" a "error: unknown option '%s'"
                                       (string-remove-prefix "--" (string-remove-prefix "-" a)))
                   (ngit--die-with 129 "error: unknown option `%s'" a)))
              ((null source) (setq source a)) ((null dest) (setq dest a))
              (t (ngit-clone--usage-error "fatal: Too many arguments.")))))
    (setq ngit-tr--server-options (nreverse ngit-tr--server-options)
          branch (and branch (ngit-refname-bytes branch)))
    (when recurse
      (require 'ngit-submodule-update)
      (setq parameters
            (append (ngit-submodule-clone-parameters (nreverse recurse) references)
                    parameters)))
    (unless source (ngit-clone--usage-error "fatal: You must specify a repository to clone."))
    (setq bare (or bare mirror))
    (when (and bare separate)
      (ngit--die "fatal: options '--bare' and '--separate-git-dir' cannot be used together"))
    (when (and ref-format (not (equal ref-format "files")))
      (ngit--die "fatal: unknown ref storage format '%s'" ref-format))
    (when (and bundle-uri (ngit-tr--deepening-p))
      (ngit--die "fatal: options '--bundle-uri' and '--depth/--shallow-since/--shallow-exclude' cannot be used together"))
    (when unsupported (ngit--die "fatal: clone option '%s' is not supported" (car (last unsupported))))
    (when filters
      (require 'ngit-filter-spec)
      (dolist (text (reverse filters))
        (setq filter (ngit-filter-spec-add filter text))))
    ;; Set before connecting: a filtered request needs a real upload-pack.
    (setq ngit-tr--filter filter)
    (when (and also-filter filter)
      (unless recurse
        (ngit--die "fatal: the option '--also-filter-submodules' requires '--recurse-submodules'")))
    (let* ((resolved (let ((process-environment (copy-sequence process-environment)))
                       (when common (setenv "GIT_COMMON_DIR" common))
                       (when objects (setenv "GIT_OBJECT_DIRECTORY" objects))
                       (ngit-clone--source source)))
           (bundle (and (eq (car-safe resolved) 'bundle) (cdr resolved)))
           (invalid-file (and (eq (car-safe resolved) 'file) (cdr resolved)))
           (using-local (and (stringp resolved) (not no-local)))
           (url (if (and resolved (not (file-name-absolute-p source)))
                    (concat default-directory source) source))
           (transport-url (or (and (stringp resolved) resolved) invalid-file url))
           (dest (progn
                   (unless (or resolved (string-search ":" source))
                     (ngit--die "fatal: repository '%s' does not exist" source))
                   (let ((name (or dest (ngit-clone--basename source bare bundle))))
                     (or (and (string-match-p "^/+$" name) "/")
                         (replace-regexp-in-string "/+$" "" name)))))
           (existed (file-directory-p dest))
           (separate-existed (and separate (file-directory-p separate)))
           (external (and worktree (not bare) (file-name-as-directory (expand-file-name worktree))))
           (gitdir (file-name-as-directory
                    (expand-file-name (or separate (if (or bare external) dest (concat dest "/.git"))))))
           (ngit-ref-hook-env (list (concat "GIT_DIR=" (directory-file-name gitdir)) "GIT_PREFIX"))
           (ngit-ref-hook-cwd default-directory)
           (created-external nil)
           ;; As git, one committer identity and time for every reflog entry.
           repo conn success (hook-status 0)
           cached-ident
           (ident (lambda () (or cached-ident (setq cached-ident (ngit--branch-ident repo))))))
      (when (string-empty-p dest)
        (ngit--die "fatal: could not create work tree dir '': No such file or directory"))
      (when (ngit-clone--nonempty-p dest)
        (ngit--die "fatal: destination path '%s' already exists and is not an empty directory." dest))
      (when (and separate (ngit-clone--nonempty-p separate))
        (ngit--die "fatal: repository path '%s' already exists and is not an empty directory." separate))
      (when (and external (file-exists-p worktree))
        (ngit--die "fatal: working tree '%s' already exists." worktree))
      (setq single (and (not (eq single 'off)) (or single (ngit-tr--deepening-p))))
      (apply #'ngit-transport-junk 'remove
             (delq nil (list (and external (list (directory-file-name external)))
                             (and separate (cons (directory-file-name gitdir) separate-existed))
                             (cons (expand-file-name dest) existed))))
      (unwind-protect
          (progn
            (let ((tree (or external (and (not bare) dest))))
              (when (and tree (not (file-directory-p tree)))
                (condition-case nil
                    (progn (ngit-make-directory tree t)
                           (when external (setq created-external t)))
                  (file-error
                   (ngit--die "fatal: could not create work tree dir '%s': %s"
                              (or worktree dest)
                              (if (string-empty-p dest) "No such file or directory" "Permission denied"))))))
            (unless quiet
              (ngit-native-write-stderr
               (concat "Cloning into " (if bare "bare repository " "") "'" dest "'...\n")))
            (when (and also-filter (not filter))
              (ngit--die "fatal: the option '--also-filter-submodules' requires '--filter'"))
            (when (and (not separate) (not (file-directory-p gitdir))
                       (file-directory-p (file-name-directory (directory-file-name gitdir)))
                       (not (file-writable-p (file-name-directory (directory-file-name gitdir)))))
              (ngit--die-with 1 "%s: Permission denied" (directory-file-name gitdir)))
            (when (and separate (not (file-directory-p (file-name-directory (directory-file-name gitdir)))))
              (ngit--die "fatal: Invalid path '%s': No such file or directory"
                         (directory-file-name (file-name-directory (directory-file-name gitdir)))))
            (setq repo (ngit-clone--init (or external dest) bare template gitdir separate ref-format))
            ;; Git reads the shared mode before it writes the -c values.
            (setq ngit--shared-mode-fixed (ngit-repo-shared-mode repo))
            (ngit-clone--write-parameters repo (nreverse parameters))
            (setq origin (or origin (ngit-config-get repo "clone.defaultremotename") "origin"))
            (unless (ngit-remote--valid-name-p origin)
              (ngit--die "fatal: '%s' is not a valid remote name" origin))
            (setq reject-shallow (if reject-shallow (eq reject-shallow t)
                                   (ngit-config-bool repo "clone.rejectshallow" nil)))
            (unless resolved
              (when (seq-some (lambda (entry) (string-prefix-p "url." (car entry)))
                              (ngit-config-entries repo))
                (require 'ngit-remote-inspect)
                (let ((rewritten (ngit-remote-inspect--rewrite repo url "insteadof")))
                  (when rewritten
                    (let ((path (ngit-clone--source rewritten)))
                      (setq transport-url (if (stringp path) path rewritten)
                            resolved path using-local (and (stringp path) (not no-local))))))))
            (when bundle
              (ngit-transport-check-allowed repo "file"))
            (when invalid-file
              (ngit-native-write-stderr
               (format "error: '%s' does not look like a v2 or v3 bundle file\n" invalid-file))
              (ngit-native-write-stderr (format "fatal: invalid gitfile format: %s\n" invalid-file))
              (ngit-tr--connection-failed))
            (when (and local (not using-local))
              (ngit-native-write-stderr "warning: --local is ignored\n"))
            (when using-local
              (dolist (pair (list (cons ngit-tr--depth "--depth")
                                  (cons ngit-tr--shallow-since "--shallow-since")
                                  (cons ngit-tr--shallow-exclude "--shallow-exclude")))
                (when (car pair)
                  (ngit-native-write-stderr
                   (format "warning: %s is ignored in local clones; use file:// instead.\n" (cdr pair)))))
              (when filter
                (ngit-native-write-stderr
                 "warning: --filter is ignored in local clones; use file:// instead.\n")
                (setq ngit-tr--filter nil))
              (setq ngit-tr--depth nil ngit-tr--shallow-since nil ngit-tr--shallow-exclude nil))
            (when (and (stringp resolved)
                       (file-exists-p (expand-file-name "shallow" (ngit--common-directory resolved))))
              (when reject-shallow
                (ngit--die "fatal: source repository is shallow, reject to clone."))
              (when local
                (ngit-native-write-stderr
                 "warning: source repository is shallow, ignoring --local\nwarning: --local is ignored\n"))
              (setq using-local nil))
            (when references
              (require 'ngit-clone-local)
              (dolist (reference (nreverse references))
                (ngit-clone-local-reference repo (car reference) (cdr reference))))
            (unless bundle
              (when (and (not (stringp resolved))
                         (string-match "^\\([A-Za-z][A-Za-z0-9+.-]*\\)\\(?:://\\|::\\)" transport-url))
                (let ((helper (match-string 1 transport-url)))
                  (unless (member helper '("file" "ssh" "http" "https" "git" "ext" "fd"))
                    (ngit-native-write-stderr
                     (format "git: 'remote-%s' is not a git command. See 'git --help'.\n" helper))
                    (when (member helper '("foo" "fp" "ft"))
                      (ngit-native-write-stderr "\nThe most similar command is\n\tremote-ftp\n"))
                    (ngit--die "fatal: remote helper '%s' aborted session" helper))))
              (let ((ngit-transport--quiet quiet))
                (setq conn (ngit-tr--open-upload repo transport-url))))
            (let* ((specs (ngit-config-get-all repo (concat "remote." origin ".fetch")))
                   (adv (if bundle
                            (progn
                              (require 'ngit-clone-bundle)
                              (list (ngit-clone-bundle-read repo bundle branch) nil 2))
                          (ngit-tr--advertise
                         conn nil (append '("HEAD" "refs/heads/")
                                          (if mirror '("refs/")
                                            (and branch (ngit-tr--ref-prefixes (list branch))))
                                          (unless no-tags '("refs/tags/"))
                                          (ngit-tr--ref-prefixes specs)))))
                 (_bootstrap
                  (when bundle-uri
                    (require 'ngit-clone-bundle)
                    (setq bundle-settings (ngit-clone-bundle-bootstrap repo bundle-uri))))
                 (refs (car adv))
                 ;; The repository was made before the server told its
                 ;; object format; record it now, as Git orders the config.
                 (_format (when (= ngit-hash-raw 32)
                            (ngit-config-set-batch
                             repo '(("core.repositoryformatversion" . "1")
                                    ("extensions.objectformat" . "sha256")))))
                 (head (assoc "HEAD" refs))
                 (remote-head (or (nth 2 head)
                                  (and (nth 1 head)
                                       (let* ((default (or (ngit-config-get repo "init.defaultbranch")
                                                           (getenv "GIT_TEST_DEFAULT_INITIAL_BRANCH_NAME")
                                                           "master"))
                                              (match (lambda (ref)
                                                       (and (string-prefix-p "refs/heads/" (car ref))
                                                            (equal (nth 1 ref) (nth 1 head))))))
                                         (or (car (seq-find match
                                                            (delq nil (mapcar (lambda (name) (assoc name refs))
                                                                              (list (concat "refs/heads/" default)
                                                                                    "refs/heads/master")))))
                                             (car (seq-find match refs)))))))
                 (target (if branch (ngit-tr--find refs branch) (assoc remote-head refs)))
                 (oid (or (nth 1 target) (nth 1 head)))
                 (head-ref (and target (string-prefix-p "refs/heads/" (car target)) (car target)))
                 (http-clone (and conn (fboundp 'ngit-http-p) (ngit-http-p conn)))
                 (dumb-http-clone (and http-clone (fboundp 'ngit-http-dumb-p) (ngit-http-dumb-p conn)))
                 (msg (concat "clone: from " (ngit-tr--display-url url)))
                 (ngit-tr--clone t)
                 (ngit-tr--include-tag (and single (not no-tags) t))
                 wants packed loose-tags copied)
            (when (and head (nth 1 head) (null (nth 2 head))
                       (not (getenv "GIT_TEST_DEFAULT_INITIAL_BRANCH_NAME"))
                       (not (ngit-config-get repo "init.defaultbranch"))
                       (ngit-config-bool repo "advice.defaultBranchName" t))
              (ngit-native-write-stderr
               "hint: Using 'master' as the name for the initial branch. This default branch name\nhint: is subject to change. To configure the initial branch name to use in all\nhint: of your new repositories, which will suppress this warning, call:\nhint:\nhint: \tgit config --global init.defaultBranch <name>\nhint:\nhint: Names commonly chosen instead of 'master' are 'main', 'trunk' and\nhint: 'development'. The just-created branch can be renamed via this command:\nhint:\nhint: \tgit branch -m <name>\n"))
            (when (and single branch (null target))
              (ngit-native-write-stderr
               (format "warning: Could not find remote branch %s to clone.\n" branch)))
            (when (and branch (null target)) (ngit--die "fatal: Remote branch %s not found in upstream %s" branch origin))
            ;; The v0 HTTP helper fetches selected named refs.  Direct
            ;; fetch-pack --all also retains their symbolic HEAD alias.
            (when (and (nth 1 head) (or (not single) (not branch))
                       (not (and (/= (nth 2 adv) 2)
                                 (fboundp 'ngit-http-p) (ngit-http-p conn)
                                 (nth 2 head) (assoc (nth 2 head) refs))))
              (push (nth 1 head) wants))
            (dolist (ref refs)
              (when (and (nth 1 ref) (string-prefix-p "refs/" (car ref))
                         (if single (equal ref target)
                           (or mirror (not no-tags) (not (string-prefix-p "refs/tags/" (car ref))))))
                (push (nth 1 ref) wants)
                (let ((name (car ref)))
                  (when (or mirror (string-prefix-p "refs/heads/" name) (string-prefix-p "refs/tags/" name))
                    (setq name (if (and (not bare) (string-prefix-p "refs/heads/" name))
                                   (concat "refs/remotes/" origin "/" (substring name 11)) name))
                    (ngit-tr--safe-ref name)
                    (push (cons name (concat (nth 1 ref) " " name "\n" (if (nth 3 ref) (concat "^" (nth 3 ref) "\n") ""))) packed)))))
            (dolist (spec specs) (ngit-tr--validate-refspec spec t))
            (dolist (entry (ngit-tr--fetch-map refs specs nil nil nil))
              (let* ((ref (assoc (car entry) refs)) (name (nth 2 entry)))
                (when (and name (not (assoc name packed)))
                  (ngit-tr--safe-ref name)
                  (push (nth 1 ref) wants)
                  (push (cons name (concat (nth 1 ref) " " name "\n"
                                           (if (nth 3 ref) (concat "^" (nth 3 ref) "\n") "")))
                        packed))))
            (cond
             (bundle)
             ((and (not (ngit-windows-p)) using-local
                     (progn
                       (require 'ngit-clone-local)
                       (ngit-clone-local-copy transport-url repo no-hardlinks shared)))
                (setq copied t)
                (dolist (want wants)
                  (unless (ngit-object-exists-p repo (ngit-unhex want))
                    (ngit--die "fatal: local source changed during clone: missing %s" want))))
             (t (when filter
                  (require 'ngit-promisor)
                  (setq ngit-tr--promisor
                        (ngit-promisor-sought
                         (delq nil (mapcar (lambda (ref)
                                             (and (nth 1 ref) (member (nth 1 ref) wants)
                                                  (or (equal (car ref) "HEAD")
                                                      (string-prefix-p "refs/" (car ref)))
                                                  (cons (car ref) (nth 1 ref))))
                                           refs)))))
                (ngit-tr--receive repo conn adv (nreverse wants))
                (setq ngit-tr--filter nil ngit-tr--promisor nil)))
            (when (and (not copied) wants)
              (require 'ngit-clone-local)
              (ngit-clone-local-finalize-packs repo))
            (when (and reject-shallow (ngit-shallow-oids repo))
              (ngit--die "fatal: source repository is shallow, reject to clone."))
            (when (and single (not no-tags))
              (dolist (ref refs)
                (when (and (string-prefix-p "refs/tags/" (car ref)) (nth 1 ref)
                           (not (assoc (car ref) packed))
                           (ngit-object-exists-p repo (ngit-unhex (nth 1 ref))))
                  (push ref loose-tags))))
            ;; Check only on the normal path; cleanup must preserve an
            ;; earlier protocol error.  Do not publish refs or run checkout
            ;; hooks after a failed transport.
            (when conn
              ;; A legacy server waits for wants after its advertisement.
              ;; HTTP has no open request there.
              (when (and (/= (nth 2 adv) 2) (or copied (null wants))
                         (not (ngit-tr--inline-p conn))
                         (not (and (fboundp 'ngit-http-p) (ngit-http-p conn))))
                (ngit-transport-write conn "0000"))
              (ngit-tr--finish-write conn)
              (let ((status (ngit-tr--close conn)))
                (setq conn nil)
                (unless (= 0 status)
                  (ngit--die "fatal: remote transport failed"))))
            (when (and oid (null head-ref)) (setq oid (ngit-peel repo oid 'commit)))
            (when (and oid copied (not quiet))
              (ngit-native-write-stderr "done.\n"))
            (let* ((section (concat "remote." origin "."))
                   (writes (list (cons (concat section "url") url)))
                   (add (lambda (value)
                          (push (cons :add (cons (concat section "fetch") value)) writes))))
              (when no-tags (push (cons (concat section "tagOpt") "--no-tags") writes))
              (when mirror
                (funcall add "+refs/*:refs/*")
                (push (cons (concat section "mirror") "true") writes))
              (unless (or bare (and http-clone single (not target)))
                (funcall add (cond
                              ((and single head-ref)
                               (concat "+" (ngit-refname-text head-ref) ":refs/remotes/" origin "/"
                                       (ngit-refname-text (substring head-ref 11))))
                              ((and single target (string-prefix-p "refs/tags/" (car target)))
                               (let ((tag (ngit-refname-text (car target))))
                                 (concat "+" tag ":" tag)))
                              (t (concat "+refs/heads/*:refs/remotes/" origin "/*")))))
              (when filter
                (require 'ngit-promisor)
                (ngit-config-set repo "core.repositoryformatversion" "1")
                (dolist (setting (ngit-promisor-config origin filter))
                  (push setting writes)))
              ;; Git's order has [extensions] after the remote: move it.
              (when (= ngit-hash-raw 32)
                (ngit-config-set repo "extensions.objectformat" nil))
              (when (and (not (ngit-windows-p))
                         (string-match-p "\\`https?://[^/@]*:[^/@]*@" url))
                (set-file-modes (ngit--config-file repo) #o600))
              (ngit-config-set-batch repo (nreverse writes))
              (when (= ngit-hash-raw 32)
                (ngit-config-set repo "extensions.objectformat" "sha256"))
              (when bundle-settings (ngit-config-set-batch repo bundle-settings)))
            (dolist (ref (nreverse loose-tags))
              (ngit-ref-write repo (car ref) (nth 1 ref)))
            (when packed
              (setq packed (sort packed (lambda (a b) (string< (car a) (car b)))))
              (let ((lock (ngit-repo-lock repo (expand-file-name "packed-refs" (ngit-repo-commondir repo)))) input)
                (unwind-protect
                    (progn
                      (setq input
                            (ngit-ref-prepare
                             repo (mapcar (lambda (ref)
                                            (list nil (substring (cdr ref) 0 ngit-hash-hex) (car ref)))
                                          packed)
                             nil (list lock)))
                      (ngit-commit-lock lock
                                        (concat "# pack-refs with: peeled fully-peeled sorted \n"
                                                (mapconcat #'cdr packed "")))
                      (setq lock nil)
                      (ngit-ref-finish repo input))
                  (when lock (ngit-unlock lock)))))
            (aset repo 4 nil)
            (when (and (not bare) remote-head (nth 1 head)
                       (or (not single) (equal head-ref remote-head)))
              (let ((name (concat "refs/remotes/" origin "/HEAD"))
                    (target-name (concat "refs/remotes/" origin "/" (substring remote-head 11))))
                (ngit-ref-write repo name (concat "ref: " target-name))
                (ngit--append-reflog repo name nil (nth 1 head) (funcall ident) msg)))
            (cond
             ((null oid)
              (when (nth 2 head)
                (ngit-ref-write repo "HEAD" (concat "ref: " (nth 2 head)))
                (unless bare
                  (ngit--install-tracking repo (ngit-refname-text (substring (nth 2 head) 11))
                                            origin (ngit-refname-text (nth 2 head)) t)))
              (when (and http-clone (not bare) (not (nth 2 head))
                         (or (null refs) dumb-http-clone))
                (let ((branch (ngit-tr--branch repo)))
                  (when branch
                    (let ((name (ngit-refname-text branch)))
                      (ngit--install-tracking repo name origin (concat "refs/heads/" name) t)))))
              (if http-clone
                  (progn
                    (unless wants
                      (ngit-native-write-stderr "warning: You appear to have cloned an empty repository.\n"))
                    (when (and (null (nth 2 head))
                               (not (getenv "GIT_TEST_DEFAULT_INITIAL_BRANCH_NAME"))
                               (not (ngit-config-get repo "init.defaultbranch"))
                               (ngit-config-bool repo "advice.defaultBranchName" t))
                      (require 'ngit-init)
                      (ngit-native-write-stderr ngit-init--branch-hint))
                    (when (and wants (not bare) (not no-checkout))
                      (ngit-native-write-stderr "warning: remote HEAD refers to nonexistent ref, unable to checkout\n")))
                (unless quiet
                  (ngit-native-write-stderr
                   (if wants "warning: remote HEAD refers to nonexistent ref, unable to checkout\n"
                     "warning: You appear to have cloned an empty repository.\n"))))
              (when (and bundle (null refs))
                (let ((name (ngit-clone-bundle-default-head repo)))
                  (unless bare
                    (ngit--install-tracking repo (ngit-refname-text (substring name 11))
                                            origin (ngit-refname-text name) t)))))
             (head-ref
              (ngit-ref-write repo "HEAD" (concat "ref: " head-ref))
              (unless bare
                (ngit-update-head repo oid nil (funcall ident) msg)
                (ngit--install-tracking repo (ngit-refname-text (substring head-ref 11))
                                        origin (ngit-refname-text head-ref) t)))
             (t (ngit-ref-write repo "HEAD" oid)
                (when (and (not bare) (not quiet) (ngit-config-bool repo "advice.detachedHead" t))
                  (ngit--switch-detach-advice oid))
                (unless bare (ngit--append-reflog repo "HEAD" nil oid (funcall ident) msg))))
            (when dissociate
              (require 'ngit-clone-local)
              (ngit-clone-local-dissociate repo (delq nil (list oid))))
            (setq success t)
            (ngit-transport-junk 'checkout)
            (when (and sparse (not bare))
              (require 'ngit-sparse-cmd)
              (ngit-sparse-clone repo))
            (let ((checkout-oid (and oid (ngit-peel repo oid 'commit))))
              (when (and (not bare) (not no-checkout) checkout-oid)
                (let ((default-directory (ngit-repo-toplevel repo))
                      (process-environment process-environment)
                      (ngit-convert-filter-environment
                       (list (concat "GIT_DIR=" (directory-file-name (ngit-repo-gitdir repo)))
                             "GIT_PREFIX" "GIT_WORK_TREE"))
                      (ngit-convert-filter-metadata
                       (ngit-convert-filter-context head-ref checkout-oid)))
                  ;; By `require', which takes the byte code.
                  (require 'ngit-convert)
                  ;; clone enters the destination before opening its index.
                  (when index (setenv "GIT_INDEX_FILE" index))
                  (condition-case err
                      (ngit-transport-checkout repo (ngit--switch-tree repo checkout-oid))
                    (error
                     (ngit-native-write-stderr (concat (error-message-string err) "\n"))
                     (ngit-transport-junk 'none)
                     (ngit--die-with 128 "%s" (ngit-clone--checkout-warning)))))
                (ngit-transport-junk 'none)
                (setq hook-status
                      (ngit-hook-run
                       repo "post-checkout" (list ngit-hash-null checkout-oid "1") nil
                       (list (concat "GIT_DIR="
                                     (directory-file-name
                                      (expand-file-name (ngit-repo-gitdir repo))))
                             "GIT_PREFIX" "GIT_INDEX_FILE")))
                (when (and recurse (= hook-status 0))
                  (ngit--config-invalidate)
                  (setq hook-status
                        (ngit-submodule-clone-recurse
                         repo (list :quiet quiet :progress (eq ngit-tr--fetch-progress t)
                                    :shallow shallow-submodules :remote remote-submodules :jobs jobs
                                    :single-branch single
                                    :filter (and also-filter filter)))))))
            (ngit-transport-junk 'none)
            (when (and (null oid) copied (not quiet))
              (ngit-native-write-stderr "done.\n"))
            hook-status))
        (unwind-protect
            (when conn
              (condition-case err
                  (unwind-protect
                      (ngit-tr--finish-write conn)
                    (ngit-tr--close conn))
                (error
                 (ngit-native-write-stderr
                  (format "warning: transport cleanup failed: %s\n" (error-message-string err))))))
          (unless success
            (when created-external (ngit-clone--remove external nil))
            (when separate (ngit-clone--remove separate separate-existed))
            (ngit-clone--remove dest existed)
            (ngit-transport-junk 'none)))))))

(defun ngit-tr--fetch-destinations (mapping)
  "Return a hash table of the local refs that the items of MAPPING write.
A tag that is only the source of a refspec is still followed, as in git."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (item mapping)
      (when (nth 2 item) (puthash (nth 2 item) t table)))
    table))

(defun ngit-tr--prefetch-refspec (spec)
  "Move SPEC below refs/prefetch/, or drop it when it has no ref to update."
  (ngit-tr--validate-refspec spec t)
  (pcase-let ((`(,src ,dst ,_force ,negative) (ngit-tr--refspec spec)))
    (cond (negative spec)
          ((and dst (not (string-prefix-p "refs/tags/" src)))
           (concat "+" src ":refs/prefetch/" (string-remove-prefix "refs/" dst))))))

(defun ngit-tr--fetch-map (refs specs tracking explicit tags)
  "Return (SOURCE OID DEST FORCE MERGE IGNORE-HEAD) entries in fetch order."
  (let (out seen)
    (dolist (spec (seq-remove (lambda (spec) (string-prefix-p "^" spec)) specs))
      (let* ((parsed (ngit-tr--refspec spec))
             (src (if (equal (car parsed) "") "HEAD" (car parsed)))
             (dst (ngit-tr--fetch-dst (nth 1 parsed)))
             (force (nth 2 parsed)) (wild (string-search "*" src)) (found nil))
        (dolist (ref (cond ((ngit-hex-p src ngit-hash-hex) (list (list src (downcase src))))
                           (wild refs)
                           (t (let ((match (ngit-tr--find refs src)))
                                (when match (list match))))))
          (let* ((name (car ref))
                 (capture (if wild (ngit-tr--match src name) t)))
            (when (and capture (nth 1 ref) (not (string-suffix-p "^{}" name)))
              (setq found t)
              (unless (member name seen) (push name seen))
              (let ((dest (and dst (ngit-tr--expand dst capture))))
                (when dest (ngit-tr--safe-ref dest))
                (push (list name (nth 1 ref) dest force explicit) out)))))
        (unless (or found wild)
          (ngit--die "fatal: couldn't find remote ref %s" src))))
    (when tags
      (dolist (ref refs)
        (when (and (string-prefix-p "refs/tags/" (car ref))
                   (not (string-suffix-p "^{}" (car ref))))
          (push (list (car ref) (nth 1 ref) (car ref) nil nil) out))))
    ;; Explicit refspecs still update matching configured remote-tracking
    ;; refs.  Git appends these after explicit and tag mappings, displays and
    ;; stores them, but excludes them from FETCH_HEAD and merge candidates.
    (when explicit
      (dolist (name (nreverse (copy-sequence seen)))
        (let ((ref (assoc name refs)))
          (dolist (track tracking)
            (let* ((p (ngit-tr--refspec track))
                   (src (if (equal (car p) "") "HEAD" (car p)))
                   (capture
                    (unless (nth 3 p)
                      (if (string-search "*" src) (ngit-tr--match src name)
                        (equal name (car (ngit-tr--find refs src))))))
                   (dest (and capture (nth 1 p)
                              (ngit-tr--fetch-dst (ngit-tr--expand (nth 1 p) capture)))))
              (when (and capture
                         (or (not dest)
                             (not (seq-some
                                   (lambda (item)
                                     (and (equal (car item) name)
                                          (equal (nth 2 item) dest)))
                                   out))))
                (when dest (ngit-tr--safe-ref dest))
                (push (list name (nth 1 ref) dest (nth 2 p) nil t) out)))))))
    (setq out (seq-remove
               (lambda (item)
                 (seq-some (lambda (spec)
                             (and (string-prefix-p "^" spec)
                                  (ngit-tr--match (substring spec 1) (car item)))) specs))
               (nreverse out)))
    (let ((destinations (make-hash-table :test 'equal)) result)
      (dolist (item out)
        (let* ((src (car item)) (dest (nth 2 item))
               (prior (and dest (gethash dest destinations))))
          (cond
           ((null dest) (push item result))
           ((null prior)
            (puthash dest item destinations)
            (push item result))
           ((equal src (car prior)) nil)
           ((and (nth 5 item) (not (nth 5 prior)))
            (ngit-native-write-stderr
             (format "warning: %s usually tracks %s, not %s\n"
                     dest src (car prior))))
           ((and (nth 5 item) (nth 5 prior))
            (ngit--die "fatal: %s tracks both %s and %s"
                       dest (car prior) src))
           (t
            (ngit--die "fatal: Cannot fetch both %s and %s to %s"
                       (car prior) src dest)))))
      (nreverse result))))

(defun ngit-tr--ff-p (repo old new)
  (and old new
       (condition-case nil
           (ngit--in-merge-bases repo (ngit-commit (ngit-peel repo old 'commit))
                                 (ngit-commit (ngit-peel repo new 'commit)))
         (error nil))))

(defun ngit-tr--merge-candidates (mapping explicit merge &optional duplicates)
  "Select fetch merge candidates, deduplicating sources unless DUPLICATES."
  (let ((seen (make-hash-table :test 'equal)) incoming)
    (dolist (item mapping)
      (when (and (not (nth 5 item))
                 (or (nth 4 item) (and (not explicit) (equal (car item) merge))
                     (and (not explicit) (equal (car item) "HEAD")))
                 (or duplicates (not (gethash (car item) seen))))
        (puthash (car item) t seen)
        (push (nth 1 item) incoming)))
    (nreverse incoming)))

(defun ngit-tr--fetch-compact-destination (source destination)
  "Return Git's compact display form of SOURCE and DESTINATION."
  (cond
   ((equal source destination) "*")
   ((and (string-suffix-p (concat "/" source) destination)
         (> (length destination) (length source)))
    (concat (substring destination 0 (- (length destination) (length source))) "*"))
   (t destination)))

(defun ngit-tr--display-fetch (url rows &optional width compact header-shown)
  (when rows
    (setq url (replace-regexp-in-string "/+\\'" "" url))
    (unless header-shown
      (ngit-native-write-stderr
       (concat "From " (ngit-tr--display-url (if (string-suffix-p ".git" url) (substring url 0 -4) url))
               "\n")))
    (let ((source-width (or width 10)) (summary-width 17))
      (dolist (row rows)
        (unless width (setq source-width (max source-width (ngit--display-width (nth 2 row)))))
        (setq summary-width (max summary-width (length (nth 1 row)))))
      (dolist (row rows)
        ;; Git measures the ref column in display cells, then uses printf's
        ;; byte-based padding to render each field.
        (let* ((source (nth 2 row))
               (padding (make-string (max 0 (- source-width (string-bytes source))) ?\s)))
          (ngit-native-write-stderr
           (concat " " (car row) " " (ngit--pad-to (nth 1 row) summary-width) " "
                   source padding " -> " (if compact
                                            (ngit-tr--fetch-compact-destination source (nth 3 row))
                                          (nth 3 row))
                   (if (nth 4 row) (concat "  (" (nth 4 row) ")") "") "\n")))))))

(defun ngit-tr--report-fetch (repo url rows width quiet porcelain &optional header-shown)
  (unless quiet
    (if porcelain
        (dolist (row rows)
          (ngit--emit (format "%s %s %s %s\n" (car row)
                              (or (nth 5 row) ngit-hash-null)
                              (or (nth 6 row) ngit-hash-null)
                              (nth 7 row))))
      (ngit-tr--display-fetch
       url rows width (equal (ngit-config-get repo "fetch.output") "compact") header-shown))))

(defun ngit-tr--warn-forced-updates ()
  (ngit-native-write-stderr
   (concat "warning: fetch normally indicates which branches had a forced update,\n"
           "but that check has been disabled; to re-enable, use '--show-forced-updates'\n"
           "flag or run 'git config fetch.showForcedUpdates true'\n")))

(defun ngit-tr--fetch-remotes (repo all multiple remote specs)
  (let (names)
    ;; Git visits remotes in the order in which configuration introduced them.
    (dolist (entry (ngit-config-entries repo))
      (when (string-match "\\`remote\\.\\(.+\\)\\.[^.]+\\'" (car entry))
        (push (match-string 1 (car entry)) names)))
    (setq names (delete-dups (nreverse names)))
    (if all
        (progn
          (when remote
            (ngit--die (if specs "fatal: fetch --all does not make sense with refspecs"
                         "fatal: fetch --all does not take a repository argument")))
          (dolist (name (copy-sequence names))
            (let ((skip nil) (prefix (concat "remote." name ".")))
              (dolist (entry (ngit-config-entries repo))
                (when (member (car entry) (list (concat prefix "skipdefaultupdate")
                                                (concat prefix "skipfetchall")))
                  (setq skip (ngit--config-boolean-value (cdr entry) (car entry)))))
              (when skip (setq names (delete name names)))))
          names)
      (when remote
        (let (selected)
          (dolist (name (if multiple (cons remote specs) (list remote)))
            (let ((group (apply #'append
                                (mapcar #'split-string
                                        (ngit-tr--config-all repo (concat "remotes." (downcase name)))))))
              (cond (group (setq selected (append selected group)))
                    ((member name names) (setq selected (append selected (list name))))
                    (multiple
                     (ngit--die "fatal: no such remote or remote group: %s" name)))))
          (when (and (not multiple) specs (> (length selected) 1))
            (ngit--die "fatal: fetching a group and specifying refspecs does not make sense"))
          (delete-dups selected))))))

(defun ngit-tr--fetch-multiple (repo remotes jobs append no-write quiet porcelain options)
  (let ((parallel (and (/= jobs 1) (cdr remotes)))
        (argv (append '("--append" "--no-auto-gc" "--no-write-commit-graph") options)))
    (when (and parallel (ngit-windows-p))
      (ngit--die "fatal: parallel fetch is not supported on Windows"))
    (unless (or append no-write)
      (ngit-write-file (expand-file-name "FETCH_HEAD" (ngit-repo-gitdir repo)) ""))
    (prog1
        (if parallel
            (progn
              (require 'ngit-transport-fetch-parallel)
              (unwind-protect
                  (ngit-tr--fetch-parallel repo remotes jobs quiet porcelain argv)
                (aset repo 3 nil)
                (aset repo 4 nil)))
          (ngit-tr--fetch-sequential repo remotes quiet porcelain argv))
      (when ngit-tr--pulling
        (setq ngit-tr--merge-heads (ngit-tr--fetched-merge-heads repo))))))

(defun ngit-tr--fetch-sequential (repo remotes quiet porcelain argv)
  (let ((result 0))
    (dolist (remote remotes)
      ;; Refresh the repository view after each remote may have published updates.
      (aset repo 3 nil)
      (aset repo 4 nil)
      (unless (or quiet porcelain) (ngit--emit (format "Fetching %s\n" remote))
        (ngit--flush))
      (let* ((ngit-tr--action (if ngit-tr--pulling ngit-tr--action "fetch"))
             (ngit-tr--merge-heads nil)
             (ngit-tr--pull-names nil)
             (ngit-tr--pull-rebasing nil)
             (ngit--pack-order nil)
             (ngit--commit-table (make-hash-table :test 'equal))
             (ngit-object--hex-cache (make-hash-table :test 'equal))
             (ngit-native--sizes (make-hash-table :test 'equal))
             (argv (append argv (list remote)))
             (status (condition-case err
                         (ngit-cmd-fetch repo argv)
                       (ngit-fatal
                        (ngit-native-write-stderr (concat (cadr err) "\n"))
                        (or (caddr err) 128)))))
        (unless (= status 0)
          (setq result 1)
          (ngit-native-write-stderr
           (format "error: could not fetch %s\n" remote)))))
    result))

(defun ngit-tr--fetch-upstream (repo remote branch mapping)
  (let* ((sources (seq-filter (lambda (item) (not (nth 2 item))) mapping))
         (ref (caar sources))
         (warning
          (cond
           ((cdr sources) "multiple branches detected, incompatible with --set-upstream")
           ((null sources) "no source branch found;\nyou need to specify exactly one branch with the --set-upstream option")
           ((null branch)
            (format "could not set upstream of HEAD to '%s' from '%s' when it does not point to any branch."
                    (ngit-tr--short ref) remote))
           ((or (equal ref "HEAD") (string-prefix-p "refs/heads/" ref)) nil)
           ((string-prefix-p "refs/remotes/" ref) "not setting upstream for a remote remote-tracking branch")
           ((string-prefix-p "refs/tags/" ref) "not setting upstream for a remote tag")
           (t "unknown branch type"))))
    (if warning (ngit-native-write-stderr (concat "warning: " warning "\n"))
      ;; Git records the upstream in a dry run too.
      (require 'ngit-config-edit)
      (let ((key (concat "branch." (ngit-refname-text branch) ".")))
        (ngit-config-set repo (concat key "remote") remote)
        (ngit-config-set repo (concat key "merge") (ngit-refname-text ref))))))

(defun ngit-tr--open-fetch (repo url)
  (ngit-tr--open-upload repo url))

(defun ngit-tr--recurse-value (value name)
  "Parse a --recurse-submodules VALUE of the option or variable NAME."
  (cond ((member (downcase value) '("yes" "true" "on" "1")) 'yes)
        ((member (downcase value) '("no" "false" "off" "0")) 'no)
        ((equal value "on-demand") 'on-demand)
        (t (ngit--die "fatal: bad %s argument: %s" name value))))

(defun ngit-tr--fetch-recurse-config (repo)
  "Return what the configuration says about fetching submodules, or nil."
  (let (mode)
    (dolist (entry (ngit-config-entries repo) mode)
      (cond
       ((equal (car entry) "fetch.recursesubmodules")
        (setq mode (if (stringp (cdr entry))
                       (ngit-tr--recurse-value (cdr entry) (car entry)) 'yes)))
       ((equal (car entry) "submodule.recurse")
        (setq mode (if (ngit--config-boolean-value (cdr entry) (car entry)) 'yes 'no)))
       ((and (equal (car entry) "submodule.fetchjobs") (stringp (cdr entry))
             (string-prefix-p "-" (cdr entry)))
        (ngit--die "fatal: negative values not allowed for submodule.fetchJobs"))))))

(defun ngit-tr--recurse-arguments (mode)
  (pcase mode
    ('yes '("--recurse-submodules"))
    ('no '("--no-recurse-submodules"))
    ('on-demand '("--recurse-submodules=on-demand"))))

(defvar ngit-tr--parser-command "fetch"
  "Whose usage text a bad fetch option shows: `pull' runs the fetch parser.")

(declare-function ngit-maint-after-refetch "ngit-maint" (repo quiet))

(defun ngit-tr--maintain-refetch (repo quiet)
  "Run post-refetch maintenance, reporting a task failure without masking fetch."
  (require 'ngit-maint)
  (condition-case failure
      (ngit-maint-after-refetch repo quiet)
    (ngit-fatal
     (ngit-native-write-stderr (concat (cadr failure) "\nerror: task 'gc' failed\n")))))

(defun ngit-cmd-fetch (repo args)
  (when (equal args '("-h")) (ngit--option-help "fetch"))
  (let ((ngit-neg--algorithm (ngit-neg-algorithm repo))
        (ngit-tr--action
         (if (equal ngit-tr--action "fetch")
             (or (getenv "GIT_REFLOG_ACTION")
                 (let ((entered (or ngit-cli--unexpanded-option-args args)))
                   (concat "fetch" (when entered
                                     (concat " " (mapconcat #'ngit-refname-bytes entered " "))))))
           ngit-tr--action))
        remote specs prune tags no-tags quiet force append verbose
        all multiple dry-run prune-tags porcelain upstream no-write refmap stdin-refspecs prefetch
        (ngit-tr--stdin-only nil)
        atomic jobs keep update-head-ok progress negotiate-only show-forced-updates unshallow
        (auto-maintenance t)
        (ngit-transport--address-family nil)
        submodules submodules-default submodule-prefix (ngit-tr--fetch-tips nil)
        (ngit-tr--depth nil) (ngit-tr--depth-relative nil)
        (ngit-tr--shallow-since nil) (ngit-tr--shallow-exclude nil)
        (ngit-tr--upload-program nil)
        (ngit-tr--server-options nil)
        (ngit-tr--filter-option nil) (ngit-tr--refetch nil)
        (ngit-tr--update-shallow nil)
        (ngit-tr--negotiation-tips nil))
    (while args
      (setq args (ngit--short-options args "fetch" "pPtqvfamknu46" "oj" nil))
      (let ((a (pop args)))
        (cond ((ngit--option-stop-p a)
               (unless remote (setq remote (pop args)))
               (setq specs (nconc (reverse args) specs) args nil))
              ((member a '("-4" "--ipv4" "-6" "--ipv6"))
               (setq ngit-transport--address-family (if (member a '("-4" "--ipv4")) 4 6)))
              ((member a '("--prune" "-p")) (setq prune t))
              ((equal a "--no-prune") (setq prune 'off))
              ((equal a "--unshallow") (setq unshallow t))
              ((ngit-tr--shallow-option-p a)
               (let ((was-depth ngit-tr--depth)
                     (was-relative ngit-tr--depth-relative))
                 (setq args (ngit-tr--shallow-option repo "fetch" a args))
                 (when (and was-depth (not (eq was-relative ngit-tr--depth-relative)))
                   (ngit--die "fatal: options '--deepen' and '--depth' cannot be used together"))))
              ((equal a "--upload-pack")
               (setq ngit-tr--upload-program (or (pop args) (ngit--option-missing "fetch" a))))
              ((or (equal a "--filter") (string-prefix-p "--filter=" a))
               (require 'ngit-filter-spec)
               (setq ngit-tr--filter-option
                     (ngit-filter-spec-add
                      (and (stringp ngit-tr--filter-option) ngit-tr--filter-option)
                      (cond ((string-search "=" a) (substring a 9))
                            ((pop args))
                            (t (ngit--option-missing "fetch" a))))))
              ((equal a "--no-filter") (setq ngit-tr--filter-option 'none))
              ((equal a "--refetch") (setq ngit-tr--refetch t))
              ((string-prefix-p "--upload-pack=" a)
               (setq ngit-tr--upload-program (substring a 14)))
              ((member a '("--prune-tags" "-P")) (setq prune-tags t))
              ((equal a "--no-prune-tags") (setq prune-tags 'off))
              ((equal a "--all") (setq all t))
              ((equal a "--no-all") (setq all 'off))
              ((member a '("--multiple" "-m")) (setq multiple t))
              ((equal a "--no-multiple") (setq multiple nil))
              ((equal a "--dry-run") (setq dry-run t))
              ((equal a "--no-dry-run") (setq dry-run nil))
              ((equal a "--porcelain") (setq porcelain t))
              ((equal a "--no-porcelain") (setq porcelain nil))
              ((equal a "--set-upstream") (setq upstream t))
              ((equal a "--no-set-upstream") (setq upstream nil))
              ((equal a "--stdin") (setq stdin-refspecs t))
              ((equal a "--prefetch") (setq prefetch t))
              ((equal a "--no-prefetch") (setq prefetch nil))
              ((equal a "--no-write-fetch-head") (setq no-write t))
              ((equal a "--write-fetch-head") (setq no-write nil))
              ((equal a "--atomic") (setq atomic t))
              ((equal a "--no-atomic") (setq atomic nil))
              ((equal a "--update-shallow") (setq ngit-tr--update-shallow t))
              ((equal a "--no-update-shallow") (setq ngit-tr--update-shallow nil))
              ((equal a "--negotiate-only") (setq negotiate-only t))
              ((equal a "--no-negotiate-only") (setq negotiate-only nil))
              ((equal a "--show-forced-updates") (setq show-forced-updates t))
              ((equal a "--no-show-forced-updates") (setq show-forced-updates 'off))
              ((equal a "--negotiation-tip")
               (push (or (pop args) (ngit--option-missing "fetch" a))
                     ngit-tr--negotiation-tips))
              ((string-prefix-p "--negotiation-tip=" a)
               (push (substring a 18) ngit-tr--negotiation-tips))
              ((equal a "--no-negotiation-tip") (setq ngit-tr--negotiation-tips nil))
              ;; Received objects are already stored as a pack.
              ((member a '("--keep" "-k")) (setq keep t))
              ((equal a "--no-keep") (setq keep nil))
              ((member a '("--update-head-ok" "-u")) (setq update-head-ok t))
              ((equal a "--no-update-head-ok") (setq update-head-ok nil))
              ((equal a "--progress") (setq progress t))
              ((equal a "--no-progress") (setq progress 'off))
              ((equal a "--no-force") (setq force nil))
              ((equal a "--no-append") (setq append nil))
              ((equal a "--no-recurse-submodules") (setq submodules 'no))
              ((equal a "--recurse-submodules") (setq submodules 'yes))
              ((string-prefix-p "--recurse-submodules=" a)
               (setq submodules (ngit-tr--recurse-value (substring a 21) "recurse-submodules")))
              ((or (equal a "--recurse-submodules-default") (equal a "--submodule-prefix")
                   (string-prefix-p "--recurse-submodules-default=" a)
                   (string-prefix-p "--submodule-prefix=" a))
               (let* ((end (string-search "=" a))
                      (value (cond (end (substring a (1+ end))) ((pop args))
                                   (t (ngit--option-missing "fetch" a)))))
                 (if (string-prefix-p "--submodule-prefix" a) (setq submodule-prefix value)
                   (setq submodules-default
                         (ngit-tr--recurse-value value "recurse-submodules-default")))))
              ((equal a "--no-jobs") (setq jobs 0))
              ((or (member a '("--jobs" "-j" "--refmap"))
                   (string-prefix-p "--jobs=" a) (string-prefix-p "--refmap=" a))
               (let* ((eq-pos (string-search "=" a))
                      (value (if eq-pos (substring a (1+ eq-pos)) (pop args))))
                 (unless value (ngit--option-missing "fetch" a))
                 (if (string-prefix-p "--refmap" a)
                     (if (string-empty-p value)
                         (setq refmap '(""))
                       (push (ngit-refname-bytes value) refmap))
                   (unless (string-match-p "\\`[+-]?[0-9]+\\'" value)
                     (ngit--die-with 129 "error: option `jobs' expects a numerical value"))
                   (let ((count (string-to-number value)))
                     (setq jobs (and (>= count 0) count))))))
              ((member a '("--tags" "-t")) (setq tags t no-tags nil))
              ((member a '("--no-tags" "-n")) (setq tags nil no-tags t))
              ((member a '("-q" "--quiet")) (setq quiet t verbose nil))
              ((member a '("-v" "--verbose")) (setq verbose (1+ (or verbose 0)) quiet nil))
              ((member a '("--no-quiet" "--no-verbose")) (setq quiet nil verbose nil))
              ((member a '("-f" "--force")) (setq force t))
              ((member a '("-a" "--append")) (setq append t))
              ((member a '("--no-auto-maintenance" "--no-auto-gc")) (setq auto-maintenance nil))
              ((member a '("--auto-maintenance" "--auto-gc")) (setq auto-maintenance t))
              ((equal a "--no-write-commit-graph") nil)
              ((or (member a '("-o" "--server-option" "--no-server-option"))
                   (string-prefix-p "--server-option=" a) (string-prefix-p "-o" a))
               (setq args (ngit-tr--parse-server-option a args)))
              ((and (not (equal a "-")) (string-prefix-p "-" a))
               (when (and (null args) (equal a "--depth"))
                 (ngit--option-missing "fetch" a))
               (or (ngit--option-error ngit-tr--parser-command a "error: unknown option '%s'"
                                       (string-remove-prefix "--" (string-remove-prefix "-" a)))
                   (ngit--die-with 129 "error: unknown option `%s'" a)))
              ((null remote) (setq remote a)) (t (push a specs)))))
    (when (and negotiate-only (null ngit-tr--negotiation-tips))
      (ngit--die "fatal: --negotiate-only needs one or more --negotiation-tip=*"))
    (when unshallow
      (when ngit-tr--depth
        (ngit--die "fatal: options '--depth' and '--unshallow' cannot be used together"))
      (ngit-tr--shallow-option repo "fetch" "--unshallow" nil))
    (setq specs (nreverse specs))
    (when stdin-refspecs
      (setq ngit-tr--stdin-only (null specs)
            specs (nconc specs (ngit-tr--stdin-ref-lines))))
    ;; The fork point comes from the reflog as it is before the fetch.
    (when ngit-tr--pull-rebasing
      (setq ngit-tr--pull-fork (ngit-pull-fork-point repo remote specs)))
    (setq ngit-tr--pull-names (cons remote specs)
          no-write (or dry-run no-write)
          ngit-tr--server-options (nreverse ngit-tr--server-options))
    (when (and stdin-refspecs
               (or multiple
                   (and remote (ngit-tr--config-all repo (concat "remotes." remote)))))
      (ngit--die "fatal: --stdin can only be used when fetching from one remote"))
    (let* ((configured-jobs (ngit-config-int repo "fetch.parallel" 1))
           (check-forced (if (eq show-forced-updates 'off) nil
                           (if show-forced-updates t
                             (ngit-config-bool repo "fetch.showForcedUpdates" t))))
           (all (or (eq all t) (and (null all) (null remote)
                                     (ngit-config-bool repo "fetch.all" nil))))
           (remotes (ngit-tr--fetch-remotes repo all multiple remote specs))
           (batch (or (and all (/= (length remotes) 1))
                      (and multiple remote)
                      (and (not all) (> (length remotes) 1)))))
      (when (< configured-jobs 0)
        (ngit--die "fatal: fetch.parallel cannot be negative"))
      (when (and porcelain (memq submodules '(yes on-demand)))
        (ngit--die "fatal: options '--porcelain' and '--recurse-submodules' cannot be used together"))
      (when (and stdin-refspecs batch)
        (ngit--die "fatal: --stdin can only be used when fetching from one remote"))
      (setq submodules (if porcelain 'no (or submodules (ngit-tr--fetch-recurse-config repo))))
      (when (and negotiate-only
                 (or batch multiple
                     (and remote (ngit-tr--config-all repo (concat "remotes." remote)))
                     (and (null remote) (ngit-tr--no-remote-p repo))))
        (ngit--die "fatal: must supply remote when using --negotiate-only"))
      (when (and (or batch all multiple) (stringp ngit-tr--filter-option))
        (ngit--die "fatal: --filter can only be used with the remote configured in extensions.partialclone"))
      (when (and ngit-tr--negotiation-tips
                 (or negotiate-only (and (not (or batch all remote)) (ngit-tr--no-remote-p repo))))
        (setq ngit-tr--negotiation-tips
              (ngit-neg-resolve-tips repo (nreverse ngit-tr--negotiation-tips))))
      (unless negotiate-only
        (let ((bundle-uri (ngit-config-get repo "fetch.bundleuri")))
          (when (and bundle-uri (not (string-empty-p bundle-uri)))
            (require 'ngit-clone-bundle)
            (ngit-clone-bundle-bootstrap repo bundle-uri t))))
      (cond
       (negotiate-only
        (ngit-tr--fetch-negotiate-only
         repo (or remote (and all (car remotes)) (ngit-tr--default-remote repo)) verbose))
       ;; Without a default remote, or with an empty repository argument, there
       ;; is nothing to do, which is no error.
       ((and (not (or batch all))
             (or (equal remote "") (and (null remote) (ngit-tr--no-remote-p repo))))
        (unless (or append no-write)
          (ngit-write-file (expand-file-name "FETCH_HEAD" (ngit-repo-gitdir repo)) ""))
        0)
       (batch
            (when atomic
              (ngit--die "fatal: --atomic can only be used when fetching from one remote"))
            (let ((status
                   (ngit-tr--fetch-multiple
                    repo remotes (or jobs configured-jobs)
                    append no-write quiet porcelain
                    (append (when dry-run '("--dry-run"))
                            (when prune (list (if (eq prune t) "--prune" "--no-prune")))
                            (when prune-tags (list (if (eq prune-tags t) "--prune-tags" "--no-prune-tags")))
                            (when update-head-ok '("--update-head-ok"))
                            (when force '("--force"))
                            (when ngit-transport--address-family
                              (list (format "-%d" ngit-transport--address-family)))
                            (when keep '("--keep"))
                            (ngit-tr--recurse-arguments submodules)
                            (when submodules-default
                              (list "--recurse-submodules-default" (symbol-name submodules-default)))
                            (when submodule-prefix (list "--submodule-prefix" submodule-prefix))
                            (cond (tags '("--tags")) (no-tags '("--no-tags")))
                            (cond (quiet '("-q")) (verbose (make-list (min 2 verbose) "-v")))
                            (when no-write '("--no-write-fetch-head"))
                            (when porcelain '("--porcelain"))))))
              (when (and ngit-tr--refetch auto-maintenance)
                (ngit-tr--maintain-refetch repo quiet))
              status))
       (t
        (let* ((ngit-tr--fetch-keep keep)
               (status
                (ngit-tr--fetch-one
                 repo (or (and all (car remotes)) remote (ngit-tr--default-remote repo))
                 (ngit-tr--tag-refspecs specs t)
                 prune prune-tags tags no-tags quiet force append verbose dry-run
                 porcelain upstream no-write (nreverse refmap) atomic update-head-ok progress prefetch
                 check-forced))
               (top (ngit-repo-toplevel repo)))
          (when (and (= status 0) ngit-tr--refetch auto-maintenance)
            (ngit-tr--maintain-refetch repo quiet))
          ;; Nothing is loaded for a repository that shows no sign of submodules.
          (if (and (= status 0) (not (eq submodules 'no)) top
                   (or ngit-tr--fetch-tips (eq submodules 'yes)
                       (file-exists-p (expand-file-name ".gitmodules" top))))
              (progn
                (require 'ngit-submodule-fetch)
                (ngit-submodule-fetch
                 repo (nreverse ngit-tr--fetch-tips)
                 (list :mode submodules :default submodules-default
                       :jobs (or jobs (ngit-config-int repo "submodule.fetchJobs" configured-jobs))
                       :prefix (if submodule-prefix (ngit-refname-bytes submodule-prefix) "")
                       :quiet quiet
                       :args (append
                              (when jobs (list (format "--jobs=%d" jobs)))
                              (when dry-run '("--dry-run"))
                              (when prune (list (if (eq prune t) "--prune" "--no-prune")))
                              (when prune-tags
                                (list (if (eq prune-tags t) "--prune-tags" "--no-prune-tags")))
                              (when update-head-ok '("--update-head-ok"))
                              (when force '("--force"))
                              (when ngit-transport--address-family
                                (list (format "-%d" ngit-transport--address-family)))
                              (when keep '("--keep"))
                              (ngit-tr--recurse-arguments submodules)
                              (cond (tags '("--tags")) (no-tags '("--no-tags")))
                              (cond (quiet '("-q")) (verbose (make-list (min 2 verbose) "-v")))
                              (when (and no-write (not dry-run)) '("--no-write-fetch-head"))))))
            status)))))))

(defun ngit-tr--negotiate-commits (repo url tips)
  (let* ((ngit-neg--algorithm (or ngit-neg--algorithm (ngit-neg-algorithm repo)))
         (ngit-tr--negotiate-only t)
         (conn (ngit-tr--open-upload repo url)))
    (unwind-protect
        (let ((adv (ngit-tr--advertise conn)))
          (unless (= (nth 2 adv) 2)
            (ngit-native-write-stderr "warning: --negotiate-only requires protocol v2\n")
            (ngit--die-with 255 ""))
          (let ((header (concat (ngit-tr--pkt "command=fetch")
                                (ngit-tr--v2-capabilities conn t)
                                "0001" (ngit-tr--pkt "wait-for-done")))
                (state (ngit-neg-init repo nil tips)))
            (delq nil (append (ngit-tr--negotiate-v2 conn state header) nil))))
      (ngit-tr--finish-write conn)
      (ngit-tr--close conn))))

(defun ngit-tr--fetch-negotiate-only (repo remote verbose)
  (let ((ngit-tr--upload-program
         (or ngit-tr--upload-program
             (ngit-config-get repo (concat "remote." remote ".uploadpack"))))
        (ngit-transport--verbose verbose))
    (dolist (oid (ngit-tr--negotiate-commits
                  repo (ngit-tr--url repo remote) ngit-tr--negotiation-tips))
      (ngit--emit oid "\n"))
    0))

(defun ngit-tr--push-negotiate (repo url updates)
  "Return common commits for the non-deletion UPDATES on URL."
  (let (tips)
    (dolist (update updates)
      (unless (equal (aref update 2) ngit-hash-null)
        (push (list nil (aref update 2)) tips)))
    (when tips
      (let ((ngit--commit-table (make-hash-table :test 'equal)))
        (condition-case failure
            (ngit-tr--negotiate-commits repo url tips)
          (ngit-fatal
           (unless (string-empty-p (cadr failure))
             (ngit-native-write-stderr (concat (cadr failure) "\n")))
           (ngit-native-write-stderr
            "warning: push negotiation failed; proceeding anyway with push\n")
           nil))))))

(declare-function ngit-remote-ext--warn-bad-command "ngit-remote-ext" ())

(defun ngit-tr--fetch-one
    (repo remote specs prune prune-tags tags no-tags quiet force append verbose
          dry-run porcelain upstream no-write refmap atomic update-head-ok progress prefetch
          check-forced)
    (let* ((ngit-transport--verbose verbose)
           (remote-key (concat "remote." remote "."))
           (url (let (first)
                  (dolist (value (ngit-config-get-all repo (concat remote-key "url")))
                    (if (equal value "") (setq first nil)
                      (unless first (setq first value))))
                  (or first remote)))
           (prune (if prune (eq prune t)
                    (ngit-config-bool repo (concat remote-key "prune")
                                      (ngit-config-bool repo "fetch.prune" nil))))
           ;; The implicit prune refspec is chosen before stdin is read.
           (prune-tags (and (or (null specs) ngit-tr--stdin-only)
                            (if prune-tags (eq prune-tags t)
                              (ngit-config-bool repo (concat remote-key "pruneTags")
                                                (ngit-config-bool repo "fetch.pruneTags" nil)))))
           (tag-refspec (when prune-tags '("refs/tags/*:refs/tags/*")))
           (tracking (append (ngit-tr--config-all repo (concat remote-key "fetch")) tag-refspec))
           (cli-specs specs)
           (specs (if ngit-tr--stdin-only (append tag-refspec specs) specs))
           (tracking (if prefetch (delq nil (mapcar #'ngit-tr--prefetch-refspec tracking)) tracking))
           (requested (if prefetch (delq nil (mapcar #'ngit-tr--prefetch-refspec specs)) specs))
           (explicit (not (null requested)))
           (conn nil) (updates nil) (deletions nil) (auto-tags nil)
           (promisor (and (ngit--partial-p repo)
                          (progn (require 'ngit-promisor)
                                 (member remote (ngit-promisor-remotes repo)))))
           (ngit-tr--filter
            (cond ((eq ngit-tr--filter-option 'none) nil)
                  (ngit-tr--filter-option)
                  (promisor (ngit-config-get repo (concat remote-key "partialclonefilter")))))
           (new-filter (and (not promisor) ngit-tr--filter))
           ;; Set before connecting: marking packs needs a real upload-pack.
           (ngit-tr--promisor (and (or promisor ngit-tr--filter) ""))
           (ngit-tr--fetch-progress progress)
           (ngit-tr--upload-program
            (or ngit-tr--upload-program
                (ngit-config-get repo (concat "remote." remote ".uploadpack"))))
           (branch (ngit-tr--branch repo))
           (merge (and branch
                       (equal remote (ngit-config-get repo
                                                     (concat "branch." (ngit-refname-text branch) ".remote")))
                       (ngit-tr--branch-merge repo branch)))
           (merge-only (and (not explicit) (not tracking) merge
                            (string-match-p "\\`https?://" url)))
           (specs (or requested tracking
                      (unless (or merge-only (and prefetch cli-specs)) '("HEAD"))))
           (fetch-head nil) (rows nil) (failed nil) (missing-tags nil)
           backfill backfill-rows unreceived written atomic-error header-shown
           (source-width 10))
      (when new-filter
        (require 'ngit-promisor)
        (ngit-config-set repo "core.repositoryformatversion" "1")
        (ngit-config-set-batch repo (ngit-promisor-config remote new-filter))
        (ngit-promisor-warn-invalid-name repo remote))
      (when ngit-tr--negotiation-tips
        (setq ngit-tr--negotiation-tips
              (ngit-neg-resolve-tips repo (nreverse ngit-tr--negotiation-tips))))
      (unless (or tags no-tags)
        (let ((tagopt (ngit-config-get repo (concat "remote." remote ".tagOpt"))))
          (setq no-tags (equal tagopt "--no-tags") tags (equal tagopt "--tags"))))
      (dolist (spec specs) (ngit-tr--validate-refspec spec t))
      (when explicit
        (dolist (spec (if refmap (remove "" refmap) tracking))
          (ngit-tr--validate-refspec spec t)))
      (setq ngit-tr--merge-heads nil)
      (unwind-protect
          (let* ((adv (progn
                        ;; Git clears FETCH_HEAD before reading advertisements
                        ;; or matching refs, even when fetch fails.
                        (unless (or append no-write ngit-tr--pull-rebase-mode)
                          (ngit-write-file
                           (expand-file-name "FETCH_HEAD" (ngit-repo-gitdir repo)) ""))
                        (let ((ngit-transport--quiet quiet))
                          (setq conn (ngit-tr--open-upload repo url)))
                        (let ((prefixes (ngit-tr--ref-prefixes (or cli-specs tracking))))
                          (when (and (not cli-specs) merge)
                            (setq prefixes (append prefixes (list merge))))
                          (when (and prefixes (or tags (not no-tags)))
                            (setq prefixes (append prefixes '("refs/tags/"))))
                          (ngit-tr--advertise conn nil prefixes))))
                 (refs (car adv))
                 ;; Git follows tags in name order; a bundle lists them
                 ;; in the reverse of its header.
                 (tag-refs (if (eq (aref conn 0) 'ngit-bundle)
                               (sort (copy-sequence refs)
                                     (lambda (a b) (string< (car a) (car b))))
                             refs))
                 (selected-specs (if merge-only (when (assoc merge refs) (list merge)) specs))
                 (mapping
                  (condition-case err
                      (progn
                        (when (and refmap (not explicit))
                          (ngit--die "fatal: --refmap option is only meaningful with command-line refspec(s)"))
                        (let ((mapping (ngit-tr--fetch-map refs selected-specs
                                                          (or refmap tracking) explicit tags)))
                          (unless (or update-head-ok (ngit-config-bool repo "core.bare" nil))
                            (dolist (item mapping)
                              (let* ((dest (nth 2 item))
                                     (where (and dest (string-prefix-p "refs/heads/" dest)
                                                 (ngit--branch-checked-out repo dest))))
                                (when where
                                  (ngit--die "fatal: refusing to fetch into branch '%s' checked out at '%s'"
                                             dest (directory-file-name where))))))
                          mapping))
                    (ngit-fatal
                     ;; An upload-pack still waiting for wants can report an
                     ;; EOF of its own while we close the connection.
                     (ngit-native-write-stderr (concat (cadr err) "\n"))
                     ;; Without a status, pull still reports a failed fetch.
                     (signal 'ngit-fatal (cons "" (cddr err))))))
                 (ngit-tr--include-tag
                  (and (not (or tags no-tags))
                       (seq-some (lambda (item) (and (nth 2 item) (not (nth 5 item)))) mapping)))
                 wants)
            ;; A dumb advertisement can be read even when no object from it
            ;; could be stored in this repository. Check only selected refs.
            (when (and mapping refs (fboundp 'ngit-http-dumb-p) (ngit-http-dumb-p conn)
                       (/= (length (nth 1 (car refs))) ngit-hash-hex))
              (ngit--die-with 1 "fatal: bad revision '%s'\nerror: %s did not send all necessary objects"
                             (nth 1 (car mapping)) (ngit-tr--display-url url)))
            (when (and append (not no-write))
              (let ((fetch-file (expand-file-name "FETCH_HEAD" (ngit-repo-gitdir repo))))
                (unless (file-exists-p fetch-file)
                  (condition-case nil
                      (ngit-write-file fetch-file "" t)
                    (file-already-exists nil)))))
            (setq wants (nreverse (mapcar #'cadr mapping)))
            ;; Follow tags whose advertised targets are already wanted or
            ;; present.  Other tags are discovered after receiving the pack.
            (when ngit-tr--include-tag
              (setq written (ngit-tr--fetch-destinations mapping))
              (dolist (ref tag-refs)
                (when (and (string-prefix-p "refs/tags/" (car ref)) (nth 1 ref)
                           (not (gethash (car ref) written))
                           (not (ngit-resolve-ref repo (car ref)))
                           (seq-some
                            (lambda (oid)
                              (and oid
                                   (or (member oid wants)
                                       (ngit-object-exists-p repo (ngit-unhex oid)))))
                            ;; The peeled target, or the tag object itself.
                            (list (nth 3 ref) (nth 1 ref))))
                  (push (list (car ref) (nth 1 ref) (car ref) nil nil) auto-tags)))
              (setq mapping (append mapping (nreverse auto-tags))))
            (setq mapping
                  (append (seq-remove (lambda (item) (nth 5 item)) mapping)
                          (seq-filter (lambda (item) (nth 5 item)) mapping)))
            (let ((changed
                   (when (and (ngit-tr--deepening-p) (not ngit-tr--refetch))
                     (seq-remove
                      (lambda (item)
                        (let ((dest (nth 2 item)))
                          (and dest (equal (ngit-resolve-ref repo dest) (nth 1 item)))))
                      mapping))))
              ;; During an update, a depth applies to the refs actually being
              ;; fetched. With no changes, send all the tips to deepen them.
              (setq wants
                    (mapcar #'cadr
                            (sort (copy-sequence (or changed mapping))
                                  (lambda (a b) (string< (car a) (car b)))))))
            (dolist (item mapping)
              (when (and (nth 2 item) (not (equal (car item) "HEAD"))
                         (or verbose (not (equal (ngit-resolve-ref repo (nth 2 item)) (nth 1 item)))))
                (setq source-width (max source-width (ngit--display-width (ngit-tr--short (car item)))))))
            ;; Report prune candidates before negotiating the incoming pack.
            (when prune
              (let ((locals (ngit-tr--local-refs repo))
                    (prune-specs (if explicit specs tracking))
                    (mapped (ngit-tr--fetch-destinations mapping)))
                (dolist (local locals)
                  (let ((ref (car local)) sources)
                    (unless (gethash ref mapped)
                      (dolist (spec prune-specs)
                        (unless (string-prefix-p "^" spec)
                          (let* ((p (ngit-tr--refspec spec))
                                 (dst (ngit-tr--fetch-dst (nth 1 p)))
                                 (capture (and dst (ngit-tr--match dst ref))))
                            (when capture (push (ngit-tr--expand (car p) capture) sources))))))
                    (when (and sources
                               (not (string-prefix-p "ref: " (or (ngit-read-ref repo ref) "")))
                               (not (seq-some (lambda (source) (assoc source refs)) sources))
                               (not (seq-some
                                     (lambda (spec)
                                       (and (string-prefix-p "^" spec)
                                            (seq-some (lambda (source)
                                                        (ngit-tr--match (substring spec 1) source))
                                                      sources)))
                                     prune-specs)))
                      (cond (dry-run nil)
                            (atomic (push (list ref (cadr local)) deletions))
                            (t (ngit--delete-ref repo ref)))
                      (push (list "-" "[deleted]" "(none)" (ngit-tr--short ref)
                                  nil (cadr local) nil ref) rows))))))
            (when rows
              (ngit-tr--report-fetch repo url (nreverse rows) source-width quiet porcelain)
              (when porcelain (ngit--flush))
              (setq header-shown (not quiet) rows nil))
            (let ((needed (seq-some
                           (lambda (oid)
                             (and oid (or ngit-tr--refetch
                                          (not (ngit-object-exists-p repo (ngit-unhex oid))))))
                           wants)))
              (ngit-tr--receive repo conn adv wants nil mapping)
              (when (and (null wants) (ngit-tr--deepening-p))
                (ngit--die-with 1 ""))
              ;; Git checks upload-pack's status when it requested a pack,
              ;; but accepts a complete advertisement for a no-op fetch.
              (when needed
                (ngit-tr--finish-write conn)
                (unless (= 0 (ngit-tr--close conn))
                  (ngit--die-with 1 "error: remote transport failed"))))
            (when (and new-filter (string-prefix-p "/" remote) mapping (not dry-run))
              (let ((missing (ngit-object-missing-edge repo wants)))
                (when missing
                  (ngit-promisor-warn-invalid-name repo remote)
                  (ngit--die-with 1 "fatal: missing %s object '%s'\nerror: %s did not send all necessary objects"
                                  (or (car missing) 'blob) (cdr missing) (ngit-tr--display-url url)))))
            ;; git walks every ref to check what it received, and stops at
            ;; one that names nothing, before any ref is updated.
            (when (and mapping (not dry-run))
              (ngit-ref-check-all
               repo (concat "fatal: bad object %s\nerror: "
                            (string-replace "%" "%%" (ngit-tr--display-url url))
                            " did not send all necessary objects")
               1))
            (when (and ngit-tr--pull-rebase-mode (not (or append no-write)))
              (ngit-write-file (expand-file-name "FETCH_HEAD" (ngit-repo-gitdir repo)) ""))
            ;; Auto-follow only tags whose peeled targets arrived with this fetch.
            (when ngit-tr--include-tag
              (setq written (ngit-tr--fetch-destinations mapping))
              (dolist (ref tag-refs)
                (when (and (string-prefix-p "refs/tags/" (car ref))
                           (not (string-suffix-p "^{}" (car ref)))
                           ;; A dry run left the refs of the first step absent,
                           ;; so git finds and shows those tags again.
                           (or dry-run (not (gethash (car ref) written)))
                           (not (ngit-resolve-ref repo (car ref)))
                           (nth 1 ref)
                           (ngit-object-exists-p repo (ngit-unhex (or (nth 3 ref) (nth 1 ref)))))
                  (unless (ngit-object-exists-p repo (ngit-unhex (nth 1 ref)))
                    (push (nth 1 ref) missing-tags))
                  (push (list (car ref) (nth 1 ref) (car ref) nil nil) backfill)))
              (setq backfill (nreverse backfill)))
            ;; A protocol-v0 upload-pack connection is complete after one
            ;; request.  Fetch all omitted auto-follow tag objects together
            ;; from a fresh session; this is also valid for protocol v2.
            (when missing-tags
              (ngit-tr--finish-write conn)
              (ngit-tr--close conn)
              (setq conn nil)
              (let ((ngit-transport--quiet quiet))
                (setq conn (ngit-tr--open-upload repo url)))
              (let ((backfill-adv (ngit-tr--advertise conn)))
                (ngit-tr--receive repo conn backfill-adv (nreverse missing-tags))
                (ngit-tr--finish-write conn)
                (unless (= 0 (ngit-tr--close conn))
                  (ngit--die-with 1 "error: remote transport failed"))))
            ;; Classify merge candidates after the pack is available, even in a dry run.
            (setq mapping
                  (mapcar (lambda (item)
                            (if (and (nth 4 item)
                                     (not dry-run)
                                     (not (string-prefix-p "refs/heads/" (car item)))
                                     (not (and (ngit-object-exists-p repo (ngit-unhex (nth 1 item)))
                                               (ngit-peel repo (nth 1 item) 'commit t))))
                                (append (seq-take item 4) (list nil) (nthcdr 5 item))
                              item))
                          mapping))
            (setq ngit-tr--merge-heads (ngit-tr--merge-candidates mapping explicit merge))
            ;; store_updated_refs visits merge entries before not-for-merge
            ;; entries, both for FETCH_HEAD and for the displayed updates.
            (let ((for-merge
                   (lambda (item)
                     (and (not (nth 5 item))
                          (or (nth 4 item)
                              (and (not explicit) (member (car item) (list merge "HEAD"))))))))
              (setq mapping
                    (append (seq-filter for-merge mapping)
                            (seq-remove for-merge mapping) backfill)))
            (dolist (item mapping)
              ;; Git does not look for more tags after a failed update.
              (unless (and (or failed atomic-error) (memq item backfill))
                (let* ((src (car item)) (oid (nth 1 item)) (dest (nth 2 item))
                       (old (and dest (ngit-resolve-ref repo dest)))
                       (mergep (or (nth 4 item)
                                   (and (not explicit) (equal src merge))
                                   (and (not explicit) (equal src "HEAD"))))
                       (tag (string-prefix-p "refs/tags/" src))
                       (dest-tag (and dest (string-prefix-p "refs/tags/" dest)))
                       (ignore-head (nth 5 item))
                       (kind (cond (tag "tag")
                                   ((string-prefix-p "refs/heads/" src) "branch")
                                   ((string-prefix-p "refs/remotes/" src) "remote-tracking branch")))
                       (short (ngit-tr--short src)) code summary message reason)
                  (when (and (or dest (not ignore-head)) (not (and dest (equal old oid))))
                    (push (cons oid (and dest (cons dest old))) ngit-tr--fetch-tips))
                  (unless ignore-head
                    (push (cons mergep (concat oid "\t" (if mergep "" "not-for-merge") "\t"
                                               (cond ((equal src "HEAD") "")
                                                     (kind (concat kind " '" short "' of "))
                                                     (t (concat "'" src "' of ")))
                                               (ngit-refname-bytes (ngit-tr--display-url (if (string-suffix-p ".git" url) (substring url 0 -4) url))) "\n")) fetch-head))
                  (cond
                   ((null dest)
                    (when (or (not no-write) dry-run)
                      (setq code "*" summary (or kind "branch"))))
                   ((equal old oid) (when verbose (setq code "=" summary "[up to date]")))
                   ((and old dest-tag (not (or force (nth 3 item))))
                    (setq code "!" summary "[rejected]" reason "would clobber existing tag" failed t))
                   ((null old) (setq code "*" summary (cond (tag "[new tag]")
                                                               ((string-prefix-p "refs/heads/" src) "[new branch]")
                                                               (t "[new ref]"))
                                    message (cond (tag "storing tag")
                                                  ((string-prefix-p "refs/heads/" src) "storing head")
                                                  (t "storing ref"))))
                   (dest-tag (setq code "t" summary "[tag update]" message "updating tag"))
                   ((or (not check-forced) (ngit-tr--ff-p repo old oid))
                    (setq code " " summary (concat (ngit-abbrev repo old) ".." (ngit-abbrev repo oid)) message "fast-forward"))
                   ((or force (nth 3 item))
                    (setq code "+" summary (concat (ngit-abbrev repo old) "..." (ngit-abbrev repo oid))
                          reason "forced update" message "forced-update"))
                   (t (setq code "!" summary "[rejected]" reason "non-fast-forward" failed t)))
                  (when (and message (not dry-run) (string-prefix-p "refs/heads/" dest)
                             (not (eq (car (ngit-read-object repo (ngit-unhex oid))) 'commit)))
                    (let ((error-message
                           (format "error: cannot update ref '%s': trying to write non-commit object %s to branch '%s'\n"
                                   dest oid dest)))
                      (if atomic
                          (unless atomic-error (setq atomic-error error-message))
                        (ngit-native-write-stderr error-message)
                        (setq code "!" reason "unable to update local ref" message nil failed t))))
                  (when (and message (not dry-run))
                    (let ((message (concat (ngit-refname-bytes ngit-tr--action) ": " message)))
                      (if atomic (push (list dest oid old message) updates)
                        (ngit--write-ref repo dest oid old message))))
                  (when code
                    (let ((row (list code summary short
                                     (if dest (ngit-tr--short dest) "FETCH_HEAD")
                                     reason old oid (or dest "FETCH_HEAD"))))
                      (if (and (not check-forced) (memq item backfill))
                          (push row backfill-rows)
                        (push row rows)))))))
            (setq rows (nreverse rows))
            (ngit-tr--report-fetch repo url rows source-width quiet porcelain header-shown)
            (unless check-forced
              (ngit-tr--warn-forced-updates)
              (when backfill
                (ngit-tr--report-fetch repo url (nreverse backfill-rows) source-width
                                       quiet porcelain (or header-shown rows))
                (ngit-tr--warn-forced-updates)))
            (setq fetch-head (nreverse fetch-head))
            (when (and atomic-error (not failed))
              (ngit-native-write-stderr atomic-error)
              (setq failed t))
            (when (and atomic (not failed) (not dry-run))
              (require 'ngit-transport-fetch-atomic)
              (ngit-tr--atomic-fetch-refs repo (nreverse updates) (nreverse deletions)))
            (when (and upstream (not failed))
              (ngit-tr--fetch-upstream repo remote branch mapping))
            (unless (or no-write (and atomic failed))
              (ngit-write-file
             (expand-file-name "FETCH_HEAD" (ngit-repo-gitdir repo))
             (apply #'concat (mapcar #'cdr
                                     (append (seq-filter #'car fetch-head)
                                             (seq-remove #'car fetch-head)))) nil append))
            ;; A tag backfill with every object already present disconnects
            ;; the second helper before it has entered its transport mode.
            (when (and backfill (not missing-tags) (not failed)
                       (not (ngit-tr--deepening-p)) (string-prefix-p "ext::" url))
              (require 'ngit-remote-ext)
              (ngit-remote-ext--warn-bad-command))
            (if failed 1 0))
        (when conn
          (ngit-tr--finish-write conn)
          (ngit-tr--close conn)))))

(defun ngit-tr--config-rebase (repo key)
  "Read KEY as a rebase mode, retaining Git's special-value diagnostics."
  (let ((value (ngit-config-get repo key)))
    (cond ((member value '("merges" "m")) 'merges)
          ((member value '("interactive" "i")) 'interactive)
          (t (condition-case nil
                 (ngit--config-boolean-value value key)
               (ngit-fatal
                (when (member value '("preserve" "p"))
                  (ngit-native-write-stderr
                   (concat "error: " value ": 'preserve' superseded by 'merges'\n")))
                (ngit--die "fatal: invalid value for '%s': '%s'" key value)))))))

(defun ngit-tr--fetched-merge-heads (repo)
  "Return the object names that FETCH_HEAD of REPO marks for merging."
  (let ((file (expand-file-name "FETCH_HEAD" (ngit-repo-gitdir repo))) (heads nil))
    (when (file-exists-p file)
      (dolist (line (split-string (ngit--read-file file) "\n" t))
        (when (string-match "\\`\\([0-9a-f]+\\)\t\t" line)
          (push (match-string 1 line) heads))))
    (delete-dups (nreverse heads))))

(defun ngit-tr--pull-up-to-date (repo quiet)
  "Finish a merges pull whose existing linear commits need no replay."
  (unless quiet
    (let ((branch (ngit-tr--branch repo)))
      (ngit--emit (if branch (concat "Current branch " branch " is up to date.\n")
                    "HEAD is up to date.\n"))))
  0)

(autoload 'ngit-autostash-changes "ngit-autostash")

(defun ngit-tr--check-pull-worktree (repo autostash)
  "Check the requested rebase before fetch or ff-only mode selection."
  (when (and (not (ngit-resolve-ref repo "HEAD"))
             (> (length (ngit-index-entries repo)) 0))
    (ngit--die "fatal: Updating an unborn branch with changes added to the index."))
  (unless autostash
    (let* ((changes (ngit-autostash-changes repo))
           (unstaged (car changes)) (staged (cadr changes)))
      (when (or unstaged staged)
        (ngit--die-with
         128 "%s%s%s"
         (if unstaged "error: cannot pull with rebase: You have unstaged changes.\n" "")
         (if staged (if unstaged "error: additionally, your index contains uncommitted changes.\n"
                      "error: cannot pull with rebase: Your index contains uncommitted changes.\n") "")
         "error: Please commit or stash them.")))))

(defun ngit-tr--pull-merge (repo args autostash)
  "Run merge with ARGS and the autostash choice AUTOSTASH."
  ;; merge.c refuses a resolved cherry-pick before creating its autostash.
  ;; Unlike pull.c's index/MERGE_HEAD checks, this check follows fetch.
  (when (ngit-resolve-ref repo "CHERRY_PICK_HEAD")
    (ngit--die
     (concat "fatal: You have not concluded your cherry-pick (CHERRY_PICK_HEAD exists)."
             (if (ngit-config-bool repo "advice.resolveConflict" t)
                 "\nPlease, commit your changes before you merge." ""))))
  (ngit-cmd-merge repo (cons (if autostash "--autostash" "--no-autostash") args)))

(defun ngit-tr--pull-submodules (repo mode quiet status)
  "After a pull that ended with STATUS, update the submodules if MODE is set."
  (if (or (not mode) (not (equal status 0))
          (not (file-exists-p (expand-file-name ".gitmodules" (ngit-repo-toplevel repo)))))
      status
    (require 'ngit-submodule-common)
    (ngit-submodule-spawn
     (ngit-repo-toplevel repo)
     (ngit-submodule-self-command
      (append (list "submodule" "update" "--recursive" mode) (and quiet '("--quiet")))))))

(defun ngit-cmd-pull (repo args)
  (let ((fetch-args nil) (merge-args nil) (rebase nil) (rebase-set nil) ff-option
        (rebase-args nil) (verbosity 0) autostash submodules
        (action (or (getenv "GIT_REFLOG_ACTION")
                    (concat "pull" (if args (concat " " (mapconcat #'ngit-refname-bytes args " ")) "")))))
    (require 'ngit-cli-options)
    (setq args (ngit-cli-options--normalize-long-prefixes "pull" args))
    (while args
      (setq args (ngit--short-options args "pull" "qnvaftpk46" "osXj" '((?r) (?S . "--gpg-sign"))))
      (let ((a (pop args)))
        (cond ((equal a "-h") (ngit--option-help "pull"))
              ((ngit--option-stop-p a)
               (setq fetch-args (append (reverse args) (cons a fetch-args)) args nil))
              ((member a '("-q" "--quiet")) (setq verbosity (if (> verbosity 0) -1 (1- verbosity))))
              ((member a '("-v" "--verbose")) (setq verbosity (if (< verbosity 0) 1 (1+ verbosity))))
              ;; Options of the merge or rebase that follows the fetch.
              ((member a '("--squash" "--no-squash" "--commit" "--no-commit" "--edit"
                           "--no-edit" "--log" "--no-log" "--summary" "--no-summary"
                           "--allow-unrelated-histories" "--no-allow-unrelated-histories"
                           "--no-strategy-option"))
               (push a merge-args))
              ((member a '("--verify-signatures" "--no-verify-signatures"))
               (push a merge-args))
              ((or (member a '("-S" "--gpg-sign" "--no-gpg-sign"))
                   (string-prefix-p "--gpg-sign=" a))
               (push a merge-args)
               (push a rebase-args))
              ((string-prefix-p "--log=" a) (push a merge-args))
              ((member a '("--stat" "--no-stat" "-n" "--verify" "--no-verify"
                           "--signoff" "--no-signoff"))
               (push a merge-args)
               (push a rebase-args))
              ((or (equal a "--cleanup") (string-prefix-p "--cleanup=" a))
               (push a merge-args)
               (when (equal a "--cleanup")
                 (push (or (pop args) (ngit--option-missing "merge" a)) merge-args)))
              ((or (member a '("-s" "--strategy" "-X" "--strategy-option"))
                   (string-prefix-p "--strategy=" a)
                   (string-prefix-p "--strategy-option=" a))
               (let ((value (unless (string-search "=" a)
                              (or (pop args) (ngit--option-missing "merge" a)))))
                 (push a merge-args)
                 (push a rebase-args)
                 (when value
                   (push value merge-args)
                   (push value rebase-args))))
              ((member a '("-o" "--server-option"))
               (unless args
                 (if (equal a "-o")
                     (ngit--option-missing "fetch" "-o")
                   (ngit--option-missing "fetch" "--server-option")))
               (push a fetch-args) (push (pop args) fetch-args))
              ((or (equal a "--rebase") (equal a "--rebase=true") (equal a "-r")) (setq rebase t rebase-set t))
              ((member a '("--rebase=merges" "--rebase=m")) (setq rebase 'merges rebase-set t))
              ((member a '("--rebase=interactive" "--rebase=i")) (setq rebase 'interactive rebase-set t))
              ((or (equal a "--no-rebase") (equal a "--rebase=false")) (setq rebase nil rebase-set t))
              ((and (string-prefix-p "-r" a) (> (length a) 2))
               (push (concat "--rebase=" (substring a 2)) args))
              ((string-prefix-p "--rebase=" a)
               (let ((value (substring a 9)))
                 (setq rebase-set t
                       rebase
                       (cond ((equal value "merges") 'merges)
                             ((equal value "interactive") 'interactive)
                             (t (condition-case nil
                                    (and (ngit--config-boolean-value value "--rebase") t)
                                  (ngit-fatal
                                   (when (member value '("preserve" "p"))
                                     (ngit-native-write-stderr
                                      (concat "error: " value ": 'preserve' superseded by 'merges'\n")))
                                   (ngit--die-with 129 "error: invalid value for '%s': '%s'"
                                                   "--rebase" value))))))))
              ((equal a "--autostash") (setq autostash 'yes))
              ((equal a "--no-autostash") (setq autostash 'no))
              ((member a '("--ff-only" "--ff" "--no-ff")) (setq ff-option a))
              ((or (member a '("--recurse-submodules" "--no-recurse-submodules"))
                   (string-prefix-p "--recurse-submodules=" a))
               (setq submodules
                     (cond ((equal a "--recurse-submodules") 'yes)
                           ((equal a "--no-recurse-submodules") 'no)
                           (t (ngit-tr--recurse-value (substring a 21) "recurse-submodules"))))
               (push a fetch-args))
              ;; Fetch takes these; pull's own option list does not.
              ((member a '("-m" "--multiple"))
               (ngit--option-error "pull" a "error: unknown option '%s'"))
              (t (push a fetch-args)))))
    (dotimes (_ (abs verbosity))
      (let ((flag (if (< verbosity 0) "-q" "-v")))
        (push flag merge-args)
        (push flag rebase-args)
        (push flag fetch-args)))
    (unless submodules
      (let ((value (ngit-config-get repo "submodule.recurse")))
        (when value
          (setq submodules (if (ngit--config-boolean-value value "submodule.recurse") 'yes 'no)))))
    (unless rebase-set
      (let ((key (concat "branch." (ngit-refname-text (or (ngit-tr--branch repo) "")) ".rebase")))
        (setq rebase (ngit-tr--config-rebase
                      repo (if (ngit-config-get repo key) key "pull.rebase")))))
    (unless ff-option
      (let ((ff (ngit-config-get repo "pull.ff")))
        ;; pull.c lets any explicit rebase option override configured only,
        ;; before reading the branch/pull rebase configuration.
        (setq ff-option (cond ((equal ff "only") (if rebase-set "--ff" "--ff-only"))
                              ((equal ff "false") "--no-ff")
                              ((equal ff "true") "--ff")))))
    (when ff-option (push ff-option merge-args))
    (setq autostash (if autostash (eq autostash 'yes)
                      (ngit-config-bool repo (if rebase "rebase.autostash" "merge.autostash") nil)))
    ;; pull.c checks these before require_clean_work_tree and run_fetch,
    ;; including when ff-only will select merge instead of rebase.
    (when (aref (ngit-read-index repo) 9)
      (ngit--die
       (concat "error: Pulling is not possible because you have unmerged files.\n"
               (if (ngit-config-bool repo "advice.resolveConflict" t)
                   "hint: Fix them up in the work tree, and then use 'git add/rm <file>'\nhint: as appropriate to mark resolution and make a commit.\n" "")
               "fatal: Exiting because of an unresolved conflict.")))
    (when (file-exists-p (expand-file-name "MERGE_HEAD" (ngit-repo-gitdir repo)))
      (ngit--die
       (concat "error: You have not concluded your merge (MERGE_HEAD exists).\n"
               (if (ngit-config-bool repo "advice.resolveConflict" t)
                   "hint: Please, commit your changes before merging.\n" "")
               "fatal: Exiting because of unfinished merge.")))
    (when rebase (ngit-tr--check-pull-worktree repo autostash))
    (let ((ngit-tr--action action) (ngit-tr--merge-heads nil)
          (ngit-tr--pulling t) (ngit-tr--pull-names nil)
          (ngit-tr--pull-rebasing rebase) (ngit-tr--pull-fork nil)
          (ngit-tr--pull-rebase-mode (and (memq rebase '(merges interactive))
                                         (not (equal ff-option "--ff-only")) rebase)))
      (let ((dry-run (equal (seq-find (lambda (arg) (member arg '("--dry-run" "--no-dry-run")))
                                      fetch-args)
                            "--dry-run"))
            (status
             (condition-case err
                 (let ((ngit-tr--parser-command "pull"))
                   (ngit-cmd-fetch repo (nreverse fetch-args)))
               ;; Git runs fetch as a command and only sees that it failed.
               (ngit-fatal
                (ngit--die-with (or (nth 2 err) 1)
                                "%s" (cadr err))))))
        (if (or dry-run (/= status 0)
                (and ngit-tr--merge-heads (not (ngit-resolve-ref repo "HEAD"))))
            (if (or dry-run (/= status 0)) status
              (when (cdr ngit-tr--merge-heads)
                (ngit--die "fatal: Cannot merge multiple branches into empty head."))
              (require 'ngit-pull-unborn)
              (ngit-tr--pull-into-void repo ngit-tr--merge-heads))
          (unless ngit-tr--merge-heads
            (require 'ngit-pull-unborn)
            (ngit-tr--die-no-candidates repo rebase))
          (let ((heads (split-string
                        (ngit--read-file (expand-file-name "FETCH_HEAD" (ngit-repo-gitdir repo))) "\n" t)))
            (when (and rebase (> (length (seq-filter
                                        (lambda (line) (string-search "\t\t" line)) heads)) 1))
              (ngit--die "fatal: Cannot rebase onto multiple branches.")))
          (let* ((old-action (getenv "GIT_REFLOG_ACTION"))
                 (head (ngit-resolve-ref repo "HEAD")) (incoming (car ngit-tr--merge-heads))
                 (several (cdr ngit-tr--merge-heads))
                 ;; Several heads can never fast-forward; only containing
                 ;; them all means there is nothing to reconcile.
                 (diverged
                  (and head
                       (if several
                           (not (seq-every-p (lambda (h) (ngit-tr--ff-p repo h head))
                                             ngit-tr--merge-heads))
                         (and (not (equal head incoming))
                              (not (ngit-tr--ff-p repo head incoming))
                              (not (ngit-tr--ff-p repo incoming head)))))))
            ;; pull.c refuses a divergent --ff-only before invoking merge,
            ;; so this failure must not publish merge's ORIG_HEAD either.
            (when (and several (equal ff-option "--ff-only"))
              (ngit--die "fatal: Cannot fast-forward to multiple branches."))
            (when (and diverged (equal ff-option "--ff-only"))
              (ngit--die
               (concat
                (if (ngit-config-bool repo "advice.diverging" t)
                    "hint: Diverging branches can't be fast-forwarded, you need to either:\nhint:\nhint: \tgit merge --no-ff\nhint:\nhint: or:\nhint:\nhint: \tgit rebase\nhint:\nhint: Disable this message with \"git config advice.diverging false\"\n" "")
                "fatal: Not possible to fast-forward, aborting.")))
            (when (and (not rebase-set)
                       (not (ngit-config-get repo "pull.rebase"))
                       (not (ngit-config-get repo (concat "branch." (ngit-refname-text (or (ngit-tr--branch repo) "")) ".rebase")))
                       (not (ngit-config-get repo "pull.ff"))
                       (not (seq-some (lambda (arg) (member arg '("--ff" "--no-ff" "--ff-only"))) merge-args))
                       diverged)
              (ngit--die
               "hint: You have divergent branches and need to specify how to reconcile them.\nhint: You can do so by running one of the following commands sometime before\nhint: your next pull:\nhint:\nhint:   git config pull.rebase false  # merge\nhint:   git config pull.rebase true   # rebase\nhint:   git config pull.ff only       # fast-forward only\nhint:\nhint: You can replace \"git config\" with \"git config --global\" to set a default\nhint: preference for all repositories. You can also pass --rebase, --no-rebase,\nhint: or --ff-only on the command line to override the configured default per\nhint: invocation.\nfatal: Need to specify how to reconcile divergent branches."))
            (unwind-protect
                (progn
                  (setenv "GIT_REFLOG_ACTION" (ngit-refname-bytes action))
                  (when (and ngit-tr--pull-rebase-mode (ngit-tr--ff-p repo head incoming))
                    ;; builtin/pull.c uses merge --ff-only even with pull.ff=false.
                    (setq merge-args (cons "--ff-only" (seq-remove
                                                       (lambda (arg) (member arg '("--ff" "--no-ff" "--ff-only")))
                                                       merge-args))))
                  (when (and rebase head (eq submodules 'yes))
                    (require 'ngit-submodule-fetch)
                    (when (ngit-submodule-fetch-collect repo (list head) (list incoming))
                      (ngit--die "fatal: cannot rebase with locally recorded submodule modifications")))
                  (ngit-tr--pull-submodules
                   repo (and (eq submodules 'yes) (if rebase "--rebase" "--checkout"))
                   (member "-q" merge-args)
                  (if (and rebase (not (member "--ff-only" merge-args))
                           (not (ngit-tr--ff-p repo head incoming)))
                      (if (and (eq ngit-tr--pull-rebase-mode 'merges)
                               (equal incoming (ngit-pull-fork-upstream
                                                repo ngit-tr--pull-fork head incoming))
                               (ngit-tr--ff-p repo incoming head))
                          (ngit-tr--pull-up-to-date repo (or (member "-q" merge-args) (member "--quiet" merge-args)))
                        (ngit-cmd-rebase repo (append (reverse rebase-args)
                                                      (cond ((eq rebase 'merges) '("--rebase-merges"))
                                                            ((eq rebase 'interactive) '("--interactive")))
                                                      (list "--onto" incoming
                                                            (if autostash "--autostash" "--no-autostash")
                                                            (ngit-pull-fork-upstream
                                                             repo ngit-tr--pull-fork head incoming)))))
                    (ngit-tr--pull-merge repo (append (nreverse merge-args) (list "FETCH_HEAD"))
                                         autostash))))
              (setenv "GIT_REFLOG_ACTION" old-action))))))))

(defun ngit-tr--push-pattern (specs name mirror reverse)
  "Select the first wildcard match, or the preferred matching refspec."
  (let (matching)
    (catch 'pattern
      (dolist (spec specs)
        (let* ((src (car spec)) (dst (or (nth 1 spec) src))
               (from (if reverse dst src)) (to (if reverse src dst)))
          (unless (nth 3 spec)
            (cond
             ((and (equal src "") (equal dst ""))
              (when (or (null matching) (nth 2 spec)) (setq matching spec)))
             ((string-search "*" src)
              (let ((capture (ngit-tr--match from name)))
                (when capture
                  (throw 'pattern (list (ngit-tr--expand to capture) (nth 2 spec))))))))))
      (when (and matching (or mirror (string-prefix-p "refs/heads/" name)))
        (list name (nth 2 matching) t)))))

(defun ngit-tr--push-ref-match (name refs)
  "Return the matching ref, nil, or the symbol `ambiguous'."
  (let (strong weak)
    (dolist (rule ngit--ref-rules)
      (let ((ref (assoc (format rule name) refs)))
        (when ref
          (let ((full (car ref)))
            (if (or (<= (- (length full) (length name)) 5)
                    (string-prefix-p "refs/heads/" full)
                    (string-prefix-p "refs/tags/" full))
                (cl-pushnew ref strong :test #'eq)
              (cl-pushnew ref weak :test #'eq))))))
    (let ((matches (or strong weak)))
      (if (cdr matches) 'ambiguous (car matches)))))

(defun ngit-tr--push-explicit-p (item)
  (not (or (nth 3 item) (string-search "*" (car item))
           (and (equal (car item) "") (equal (nth 1 item) "")))))

(defun ngit-tr--push-source (repo src refs)
  "Resolve SRC to (NAME . OID), ambiguity, or nil."
  (let ((match (ngit-tr--push-ref-match src refs)))
    (cond ((eq match 'ambiguous) match)
          (match (cons (car match) (nth 1 match)))
          ((equal src "") (cons "" ngit-hash-null))
          (t (let ((oid (ngit-rev-try repo src)))
               (and oid (cons src oid)))))))

(defvar ngit-tr--send-pack-mode nil
  "Non-nil while adapting push transport for the send-pack command.")
(defvar ngit-tr--send-pack-remote nil
  "Remote used for send-pack tracking updates, when explicitly named.")
(defvar ngit-tr--send-pack-rpc nil
  "Standard input and output connection for a stateless send-pack request.")

(defun ngit-tr--rpc-write (conn bytes)
  "Send request BYTES to CONN as outer stateless RPC packets."
  (let ((position 0) (size (length bytes)))
    (while (< position size)
      (let ((end (min size (+ position 65516))))
        (ngit-transport-write conn (ngit-tr--pkt (substring bytes position end)))
        (setq position end)))))

(defvar ngit-tr--send-pack-status nil
  "Optional send-pack handler for the receive-pack refs and status records.")

(declare-function ngit-remote-ext--bad-command "ngit-remote-ext" (command))
(declare-function ngit-remote-fd--parse "ngit-remote-fd" (url))

(defun ngit-tr--unconnected-helper (repo url)
  "Check the remote helper transport for URL before local ref validation."
  (cond
   ((string-prefix-p "ext::" url)
    (ngit-transport-check-allowed repo "ext")
    'ext)
   ((string-prefix-p "fd::" url)
    (ngit-transport-check-allowed repo "fd")
    (require 'ngit-remote-fd)
    (condition-case err
        (ngit-remote-fd--parse (substring url 4))
      (ngit-fatal (ngit--die "%s\nfatal: remote helper 'fd' aborted session" (cadr err))))
    'fd)))

(defun ngit-tr--push-errors (errors url &optional helper)
  (when errors
    (let ((message (mapconcat #'identity (nreverse errors) "\n")))
      (if ngit-tr--send-pack-mode
          (progn
            (ngit-native-write-stderr (concat message "\n"))
            (ngit--die-with 255 ""))
        (let ((text (format "%s\nerror: failed to push some refs to '%s'"
                            message (ngit-tr--display-url url))))
          (unless helper (ngit--die-with 1 "%s" text))
          (ngit-native-write-stderr (concat text "\n"))
          (pcase helper
            ('ext (require 'ngit-remote-ext) (ngit-remote-ext--bad-command ""))
            ('fd (ngit--die-with 1 "fatal: Bad command: "))))))))

(defun ngit-tr--push-check-sources (repo specs refs url &optional helper)
  (let (errors)
    (dolist (spec specs)
      (when (ngit-tr--push-explicit-p spec)
        (let* ((src (car spec)) (match (ngit-tr--push-source repo src refs)))
          (cond ((eq match 'ambiguous)
                 (push (format "error: src refspec %s matches more than one" src) errors))
                ((null match)
                 (push (format "error: src refspec %s does not match any" src) errors))))))
    (ngit-tr--push-errors errors url helper)))

(defun ngit-tr--push-map (repo refs parsed local-refs all url mirror prune follow)
  "Build updates as [SOURCE DEST NEW OLD FORCE REASON]."
  (let* ((seen (make-hash-table :test 'equal))
         (negative (mapcar #'car (seq-filter (lambda (p) (nth 3 p)) parsed)))
         out errors added)
    ;; Explicit destinations take precedence over patterns.
    (dolist (spec parsed)
      (when (ngit-tr--push-explicit-p spec)
        (let* ((src (car spec))
               (local (ngit-tr--push-source repo src local-refs))
               (name (car local))
               (oid (cdr local))
               (raw (and (or (string-prefix-p "refs/" name)
                             (string-match-p "\\`[A-Z_]+\\'" name))
                         (ngit-read-ref repo name)))
               (symref (and raw (string-prefix-p "ref: " raw)))
               (resolved (if symref (substring raw 5) (and raw name)))
               (dst (or (nth 1 spec)
                        (and resolved
                             (or (not symref) (string-prefix-p "refs/heads/" resolved))
                             resolved)
                        (ngit--die "fatal: %s cannot be resolved to branch\nfatal: the remote end hung up unexpectedly" name)))
               (remote (ngit-tr--push-ref-match dst (if added (append refs added) refs))))
          (cond
           ((eq remote 'ambiguous)
            (push (format "error: dst refspec %s matches more than one" dst) errors))
           (t
            (cond
             (remote (setq dst (car remote)))
             ((string-prefix-p "refs/" dst))
             ((equal oid ngit-hash-null)
              (push (format "error: unable to delete '%s': remote ref does not exist" dst) errors)
              (setq dst nil))
             ((and resolved (string-prefix-p "refs/tags/" resolved))
              (setq dst (concat "refs/tags/" dst)))
             ((and resolved (string-prefix-p "refs/heads/" resolved))
              (setq dst (concat "refs/heads/" dst)))
             (t (require 'ngit-push-diagnostics)
                (push (ngit-tr--push-unqualified repo name oid dst) errors)
                (setq dst nil)))
            (when dst
              (ngit-tr--safe-ref dst)
              (if (gethash dst seen)
                  (push (format "error: dst ref %s receives from more than one src" dst) errors)
                (let ((update (vector name dst oid (or (nth 1 remote) ngit-hash-null) (nth 2 spec) nil)))
                  (unless (or remote (null refs)) (push (list dst ngit-hash-null) added))
                  (puthash dst update seen)
                  (push update out)))))))))
    (ngit-tr--push-errors errors url)
    (dolist (ref local-refs)
      (let* ((name (car ref))
             (match (ngit-tr--push-pattern parsed name mirror nil))
             (dst (car match))
             (remote (and dst (assoc dst refs))))
        (when (and dst (not (gethash dst seen))
                   (or remote all mirror (not (nth 2 match))))
          (ngit-tr--safe-ref dst)
          (let ((update (vector name dst (nth 1 ref) (or (nth 1 remote) ngit-hash-null)
                                (nth 1 match) nil)))
            (puthash dst update seen)
            (push update out)))))
    (when follow
      (let ((tips (delete-dups
                   (append (mapcar (lambda (ref)
                                     (let ((update (gethash (car ref) seen)))
                                       (if (and update (not (equal (aref update 2) ngit-hash-null)))
                                           (aref update 2)
                                         (nth 1 ref)))) refs)
                           (mapcar (lambda (u) (aref u 2)) out)))))
        (dolist (ref local-refs)
          (let ((name (car ref)) (oid (nth 1 ref)))
            (when (and (string-prefix-p "refs/tags/" name)
                       (not (or (assoc name refs) (gethash name seen)))
                       (eq (car (ngit-read-object repo (ngit-unhex oid))) 'tag)
                       (seq-some (lambda (tip) (ngit-tr--ff-p repo oid tip)) tips))
              (let ((update (vector name name oid ngit-hash-null nil nil)))
                (puthash name update seen)
                (push update out)))))))
    (when (or prune mirror)
      (dolist (ref refs)
        (let* ((dst (car ref))
               (src (car (ngit-tr--push-pattern parsed dst mirror t))))
          (when (and (string-prefix-p "refs/" dst) (not (gethash dst seen))
                     (or mirror (and src (not (assoc src local-refs)))))
            (ngit-tr--safe-ref dst)
            (puthash dst (vector "" dst ngit-hash-null (nth 1 ref) nil nil) seen)))))
    ;; Advertised refs precede newly created destinations.
    (seq-remove
     (lambda (u) (seq-some (lambda (pattern) (ngit-tr--match pattern (aref u 1))) negative))
     (append (delq nil (mapcar (lambda (r) (gethash (car r) seen)) refs))
             (seq-remove (lambda (u) (assoc (aref u 1) refs)) (nreverse out))))))

(defun ngit-tr--push-hint (reason)
  (concat
   (cond ((equal reason "fetch first")
          "hint: Updates were rejected because the remote contains work that you do not\nhint: have locally. This is usually caused by another repository pushing to\nhint: the same ref. If you want to integrate the remote changes, use\nhint: 'git pull' before pushing again.\n")
         ((equal reason "already exists") "hint: Updates were rejected because the tag already exists in the remote.\n")
         ((equal reason "needs force")
          "hint: You cannot update a remote ref that points at a non-commit object,\nhint: or update a remote ref to make it point at a non-commit object,\nhint: without using the '--force' option.\nhint:\n")
         ((equal reason "non-fast-forward-other")
          "hint: Updates were rejected because a pushed branch tip is behind its remote\nhint: counterpart. If you want to integrate the remote changes, use 'git pull'\nhint: before pushing again.\n")
         (t "hint: Updates were rejected because the tip of your current branch is behind\nhint: its remote counterpart. If you want to integrate the remote changes,\nhint: use 'git pull' before pushing again.\n"))
   (if (member reason '("already exists" "needs force")) ""
     "hint: See the 'Note about fast-forwards' in 'git push --help' for details.\n")))

(defun ngit-tr--push-advice (repo updates branch)
  (when (and (ngit-config-bool repo "advice.pushUpdateRejected" t)
             (not (equal (getenv "GIT_ADVICE") "0")))
    (let* ((head (and branch (concat "refs/heads/" branch)))
           (reasons (mapcar (lambda (update)
                              (let ((reason (aref update 5)))
                                (if (and (equal reason "non-fast-forward")
                                         (not (equal head (aref update 1))))
                                    "non-fast-forward-other"
                                  reason)))
                            updates))
           (options '(("non-fast-forward" . "advice.pushNonFFCurrent")
                      ("non-fast-forward-other" . "advice.pushNonFFMatching")
                      ("already exists" . "advice.pushAlreadyExists")
                      ("fetch first" . "advice.pushFetchFirst")
                      ("needs force" . "advice.pushNeedsForce")
                      ("remote ref updated since checkout" . "advice.pushRefNeedsUpdate")))
           (advice (seq-find (lambda (choice) (member (car choice) reasons)) options)))
      (when (and advice (ngit-config-bool repo (cdr advice) t))
        (ngit-native-write-stderr
         (if (equal (car advice) "remote ref updated since checkout")
             (concat "hint: Updates were rejected because the tip of the remote-tracking branch has\n"
                     "hint: been updated since the last checkout. If you want to integrate the\n"
                     "hint: remote changes, use 'git pull' before pushing again.\n"
                     "hint: See the 'Note about fast-forwards' in 'git push --help' for details.\n")
           (ngit-tr--push-hint (car advice))))))))

(defun ngit-tr--push-tree-edges (repo data bases known)
  "Collect DATA's edges using only corresponding trees in BASES."
  (let ((subtrees (and bases (make-hash-table :test 'equal))) out)
    (dolist (base (delete-dups bases))
      (let ((object (ngit-read-object repo (ngit-unhex base))))
        (unless (eq (car object) 'tree)
          (ngit--die "fatal: object %s is not a tree" base))
        (dolist (entry (ngit-parse-tree (cdr object)))
          (unless (equal (car entry) "160000")
            (let ((oid (ngit-object--hex (nth 2 entry))))
              (puthash oid t known)
              (when (equal (car entry) "40000")
                (let ((name (nth 1 entry)))
                  (puthash name (cons oid (gethash name subtrees)) subtrees))))))))
    (dolist (entry (ngit-parse-tree data))
      (unless (equal (car entry) "160000")
        (let ((oid (ngit-object--hex (nth 2 entry))))
          (unless (gethash oid known)
            (push (if (equal (car entry) "40000")
                      (list 'tree oid (and subtrees (gethash (nth 1 entry) subtrees)))
                    (list 'blob oid))
                  out)))))
    (nreverse out)))

(defun ngit-tr--push-object-oid (oid)
  (unless (ngit-hex-p oid ngit-hash-hex) (ngit--die "fatal: bad object %s" oid))
  (downcase oid))

(defun ngit-tr--push-commit (repo oid)
  "Return (OID DATE . PARENTS) of the commit that OID names, or nil.
An object that cannot be read counts as absent; whoever needs it complains."
  (condition-case nil
      (let ((object (ngit-read-object repo (ngit-unhex oid))))
        (while (eq (car object) 'tag)
          (setq oid (downcase (cdar (ngit-object-links object)))
                object (ngit-read-object repo (ngit-unhex oid))))
        (when (eq (car object) 'commit)
          (let* ((parsed (ngit-parse-commit (cdr object)))
                 (who (or (ngit-header parsed "committer") "")))
            (cons oid
                  (cons (if (string-match "> \\([0-9]+\\)" who)
                            (string-to-number (match-string 1 who))
                          0)
                        (unless (ngit-shallow-p repo oid)
                          (mapcar #'downcase (ngit-header-all parsed "parent"))))))))
    (error nil)))

(defconst ngit-tr--push-near 64
  "New commits to read before the dates of many common tips are looked at.")

(defconst ngit-tr--push-many-tips 256
  "Above this number of common tips, reading them all first does not pay.")

(defun ngit-tr--push-near-p (repo wants common)
  "Return non-nil when a few commits lead from WANTS to COMMON only.
Some of them may still be older than another common tip; sending those few
again is cheaper than reading very many tips."
  (let ((seen (make-hash-table :test 'equal)) (left ngit-tr--push-near)
        (stack (copy-sequence wants)))
    (while (and stack (> left 0))
      (let ((oid (pop stack)))
        (unless (or (gethash oid common) (gethash oid seen))
          (puthash oid t seen)
          (setq left (1- left))
          (let ((commit (ngit-tr--push-commit repo oid)))
            (unless (or (null commit) (gethash (car commit) common))
              ;; The end of history: it may all be older than the tips.
              (unless (cddr commit) (setq left -1))
              (setq stack (append (cddr commit) stack)))))))
    (and (null stack) (>= left 0))))

(defun ngit-tr--push-ancestors (repo wants haves common)
  "Add to COMMON the ancestors of HAVES where the history of WANTS meets them.
Like git's revision walk this goes by commit dates, newest first, until only
history of HAVES is left.  Wrong dates can only make it miss some."
  (let ((flags (make-hash-table :test 'equal)) ; 1 wanted, 2 common
        (queued (make-hash-table :test 'equal))
        (known (make-hash-table :test 'equal))
        (open 0) queue mark)
    (setq mark
          (lambda (oid bits initial)
            (let* ((commit (or (gethash oid known)
                               (puthash oid (or (ngit-tr--push-commit repo oid) 'none)
                                        known)))
                   (oid (if (consp commit) (car commit) oid))
                   (old (gethash oid flags 0)) (new (logior old bits)))
              (when (and (consp commit) (/= new old))
                (puthash oid commit known)
                (puthash oid new flags)
                (when (and (= old 1) (gethash oid queued)) (setq open (1- open)))
                (unless (gethash oid queued)
                  (puthash oid t queued)
                  (when (= new 1) (setq open (1+ open)))
                  (if (or initial (null queue) (>= (cadr commit) (cadr (car queue))))
                      (push commit queue)
                    (let ((at queue))
                      (while (and (cdr at) (< (cadr commit) (cadr (cadr at))))
                        (setq at (cdr at)))
                      (setcdr at (cons commit (cdr at))))))))))
    (dolist (oid haves) (funcall mark oid 2 t))
    (dolist (oid wants) (funcall mark oid 1 t))
    (setq queue (sort queue (lambda (a b) (> (cadr a) (cadr b)))))
    (while (and queue (> open 0))
      (let* ((commit (pop queue)) (bits (gethash (car commit) flags)))
        (remhash (car commit) queued)
        (when (= bits 1) (setq open (1- open)))
        (dolist (parent (cddr commit)) (funcall mark parent bits nil))))
    (maphash (lambda (oid bits) (when (>= bits 2) (puthash oid t common))) flags)))

(defun ngit-tr--push-objects (repo wants haves &optional tips)
  "Collect wanted objects, cutting off common commits and shared subtrees.
The other side has everything below HAVES, unless TIPS says that its history
is cut: then only HAVES themselves are taken to be there."
  (if haves
      (ngit-tr--push-objects-since repo wants haves tips)
    ;; With nothing to cut off this is the plain closure.
    (let ((ngit-object--strict t))
      (ngit-pack-reachable repo (mapcar #'ngit-tr--push-object-oid wants)))))

(defun ngit-tr--push-objects-since (repo wants haves tips)
  "`ngit-tr--push-objects' with common commits HAVES."
  (let ((known (make-hash-table :test 'equal))
        (common (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        pending out)
    (dolist (oid haves) (puthash oid t common))
    (unless (or tips
                (and (> (hash-table-count common) ngit-tr--push-many-tips)
                     (ngit-tr--push-near-p repo wants common)))
      (ngit-tr--push-ancestors repo wants haves common))
    (maphash (lambda (oid _) (puthash oid t known)) common)
    (setq pending (mapcar (lambda (oid) (list nil (ngit-tr--push-object-oid oid))) wants))
    (while pending
      (pcase-let ((`(,type ,oid . ,tail) (pop pending)))
        (unless (or (gethash oid known) (gethash oid seen))
          (puthash oid t seen)
          (push oid out)
          (unless (eq type 'blob)
            (let ((object (ngit-read-object repo (ngit-unhex oid))))
              (pcase (car object)
                ('tree
                 (setq pending (nconc (ngit-tr--push-tree-edges repo (cdr object) (car tail) known)
                                      pending)))
                ('commit
                 (let* ((parsed (ngit-parse-commit (cdr object)))
                        (tree (ngit-tr--push-object-oid (ngit-header parsed "tree")))
                        (parents (unless (ngit-shallow-p repo oid)
                                   (mapcar #'ngit-tr--push-object-oid
                                           (ngit-header-all parsed "parent"))))
                        trees)
                   (dolist (parent parents)
                     (when (gethash parent common)
                       (let ((base (ngit-peel repo parent 'tree)))
                         (puthash base t known)
                         (push base trees))))
                   (push (list 'tree tree trees) pending)
                   (dolist (parent parents) (push (list 'commit parent) pending))))
                ('tag
                 (dolist (link (ngit-object-links object))
                   (push (list (car link) (ngit-tr--push-object-oid (cdr link))) pending)))))))))
    (nreverse out)))

(defun ngit-tr--lease-ref-p (name ref)
  "Match a lease NAME using Git's refname disambiguation rules."
  (or (equal name ref) (equal (concat "refs/" name) ref)
      (equal (concat "refs/tags/" name) ref)
      (equal (concat "refs/heads/" name) ref)
      (equal (concat "refs/remotes/" name) ref)
      (equal (concat "refs/remotes/" name "/HEAD") ref)))

(defun ngit-tr--lease-tracking (repo remote ref)
  "Resolve REF through REMOTE's fetch mappings as (TRACKING . OID)."
  (let (tracking excluded)
    (dolist (spec (ngit-tr--config-all repo (concat "remote." remote ".fetch")))
      (let* ((p (ngit-tr--refspec spec)) (capture (ngit-tr--match (car p) ref)))
        (when capture
          (cond ((nth 3 p) (setq excluded t))
                ((and (not tracking) (nth 1 p))
                 (setq tracking (ngit-tr--expand (nth 1 p) capture)))))))
    (let ((oid (and tracking (not excluded) (ngit-resolve-ref repo tracking))))
      (and oid (cons tracking oid)))))

(declare-function ngit-tr--push-includes-p "ngit-transport-push-includes"
                  (repo destination tracking old))

(defun ngit-tr--push-validate (repo remote updates force leases lease-all includes)
  "Validate UPDATES and record whether each update needed force."
  (dolist (update updates)
    (let* ((new (aref update 2)) (old (aref update 3)) (dst (aref update 1))
           (forced (or force (aref update 4)))
           (lease (seq-find (lambda (entry) (ngit-tr--lease-ref-p (car entry) dst)) leases))
           (expect (if lease (cdr lease) 'tracking))
           reason)
      (cond
       ((and (equal old new) (not (equal new ngit-hash-null))) (aset update 5 'uptodate))
       (t
        (when (or lease lease-all)
          (let ((tracking (and (eq expect 'tracking) (ngit-tr--lease-tracking repo remote dst))))
            (when (eq expect 'tracking) (setq expect (or (cdr tracking) ngit-hash-null)))
            (cond
             ((not (equal old expect)) (setq reason "stale info"))
             ((and includes tracking
                   (progn (require 'ngit-transport-push-includes)
                          (not (ngit-tr--push-includes-p repo dst (car tracking) old))))
              (setq reason "remote ref updated since checkout"))
             (t (setq forced t)))))
        (unless (or reason (equal old ngit-hash-null) (equal new ngit-hash-null))
          (setq reason
                (cond ((string-prefix-p "refs/tags/" dst) "already exists")
                      ((not (ngit-object-exists-p repo (ngit-unhex old))) "fetch first")
                      ((not (and (ngit-peel repo old 'commit t) (ngit-peel repo new 'commit t))) "needs force")
                      ((not (ngit-tr--ff-p repo old new)) "non-fast-forward"))))
        (aset update 4 (and forced reason))
        (unless forced (aset update 5 reason)))))))

(defun ngit-tr--push-status (report updates)
  "Apply receive-pack REPORT to UPDATES; return (FAILED REPORTS).
REPORTS maps each update to its ordered report-status-v2 option records."
  (let ((expected (make-hash-table :test 'equal))
        (reported (make-hash-table :test 'equal))
        (reports (make-hash-table :test 'eq))
        hint current new-report failed option-error)
    (dolist (u updates)
      (unless (aref u 5) (puthash (aref u 1) u expected)))
    (unless (equal (car report) "unpack ok")
      (setq failed t)
      (ngit-native-write-stderr
       (format "error: remote unpack failed: %s\n"
               (if (string-prefix-p "unpack " (car report)) (substring (car report) 7)
                 (car report)))))
    (catch 'invalid-status
      (dolist (line (cdr report))
        (let ((space (string-search " " line)))
          (unless space
            (ngit-native-write-stderr (format "error: invalid status line from remote: %s\n" line))
            (setq failed t)
            (throw 'invalid-status nil))
          (let ((head (substring line 0 space)) (tail (substring line (1+ space))))
            (if (equal head "option")
                (if (not (and hint (or current new-report)))
                    (progn
                      (unless option-error
                        (ngit-native-write-stderr "error: 'option' without a matching 'ok/ng' directive\n"))
                      (setq failed t option-error t))
                  (when new-report
                    (setq current (vector nil nil nil nil) new-report nil)
                    (puthash hint (append (gethash hint reports) (list current)) reports))
                  (let* ((split (string-search " " tail))
                         (key (if split (substring tail 0 split) tail))
                         (val (and split (substring tail (1+ split)))))
                    (cond
                     ((and (equal key "refname") val)
                       (aset current 0 val))
                     ((and (member key '("old-oid" "new-oid")) val
                           (>= (length val) ngit-hash-hex)
                           (ngit-hex-p (substring val 0 ngit-hash-hex) ngit-hash-hex))
                      (aset current (if (equal key "old-oid") 1 2) (downcase (substring val 0 ngit-hash-hex))))
                     ((equal key "forced-update") (aset current 3 t)))))
              (setq current nil new-report nil)
              (unless (member head '("ok" "ng"))
                (ngit-native-write-stderr (format "error: invalid ref status from remote: %s\n" head))
                (setq failed t)
                (throw 'invalid-status nil))
              (let* ((split (string-search " " tail))
                     (dst (if split (substring tail 0 split) tail)))
                (setq hint (gethash dst expected))
                (if (not hint)
                    (ngit-native-write-stderr
                     (format "warning: remote reported status on unknown ref: %s\n" dst))
                  (puthash dst t reported)
                  (if (equal head "ok")
                      (progn (aset hint 5 nil) (setq new-report t))
                    (aset hint 5 (cons 'remote (if split (substring tail (1+ split)) "failed")))))))))))
    (maphash (lambda (dst _update)
               (unless (gethash dst reported)
                 (ngit--die-with 1 "error: remote failed to report status for %s" dst))) expected)
    (list (or failed (seq-some (lambda (u) (consp (aref u 5))) updates)) reports)))

(defun ngit-tr--push-default-remote (repo)
  (let (names)
    (dolist (entry (ngit-config-entries repo))
      (when (string-match "\\`remote\\.\\(.+\\)\\.[^.]+\\'" (car entry))
        (cl-pushnew (match-string 1 (car entry)) names :test #'equal)))
    (when names (if (cdr names) "origin" (car names)))))

(defun ngit-tr--push-cert-packets (repo url nonce options lines capabilities)
  "Return the packet lines of a certificate for the update LINES pushed to URL.
NONCE comes from the receiving end, OPTIONS are the push options, and
CAPABILITIES are those of the first packet of the push."
  (require 'ngit-sign)
  (require 'ngit-commit)
  (let* ((identity (ngit-sign--push-identity repo))
         (body (concat "certificate version 0.1\n"
                       "pusher " (car identity) " " (ngit--now-date) "\n"
                       "pushee " url "\n"
                       (unless (string-empty-p nonce) (concat "nonce " nonce "\n"))
                       (mapconcat (lambda (option) (concat "push-option " option "\n")) options "")
                       "\n" (mapconcat (lambda (line) (concat line "\n")) lines "")))
         (signature (ngit-sign--gpg repo body (cadr identity) 'push)))
    (append
     (list (ngit-tr--pkt (concat "push-cert\0 " capabilities)))
     (mapcar (lambda (line) (ngit-tr--pkt (concat line "\n")))
             (split-string (string-trim-right (concat body signature) "\n") "\n"))
     (list (ngit-tr--pkt "push-cert-end\n")))))

(defun ngit-tr--push-configured-src (repo refs spec configured upstream-mode)
  "Apply configured destinations to an explicit source-only SPEC."
  (let* ((src (and (not (string-match-p "[:*]" spec))
                   (not (string-prefix-p "+" spec))
                   (not (string-prefix-p "^" spec))
                   (let ((match (ngit-tr--push-ref-match (ngit-refname-bytes spec) refs)))
                     (and (consp match) (car match)))))
         (excluded (and src
                        (seq-some (lambda (p) (and (nth 3 p) (ngit-tr--match (car p) src)))
                                  configured))))
    (or (and src (not excluded)
             (seq-some (lambda (p)
                         (let ((capture (and (nth 1 p) (not (nth 3 p))
                                             (ngit-tr--match (car p) src))))
                           (when capture
                             (concat (if (nth 2 p) "+" "") src ":"
                                     (ngit-tr--expand (nth 1 p) capture)))))
                       configured))
        (and upstream-mode src (string-prefix-p "refs/heads/" src)
             (let ((merge (ngit-tr--branch-merge repo (substring src 11))))
               (and merge (concat spec ":" merge))))
        spec)))

(defvar ngit-tr--push-url-override nil)
(defvar ngit-tr--last-push-remote nil)
(defun ngit-cmd-push (repo args)
  "Push to every configured push URL for the selected remote."
  (let* ((ngit-tr--last-push-remote nil)
         (status (ngit-tr--push-single repo args))
         (urls (and (not ngit-tr--send-pack-mode) ngit-tr--last-push-remote
                    (ngit-tr--config-all
                     repo (concat "remote." ngit-tr--last-push-remote ".pushurl"))))
         (result status))
    (dolist (url (cdr urls))
      (let ((ngit-tr--push-url-override url))
        (when (/= (ngit-tr--push-single repo args) 0) (setq result 1))))
    result))

(defun ngit-tr--signed-argument (value)
  "Return the signed push mode selected by VALUE."
  (if (and (stringp value) (equal (downcase value) "if-asked"))
      'if-asked
    (condition-case nil
        (if (ngit--config-boolean-value value "push.gpgSign") t 'off)
      (error (ngit--die "fatal: bad signed argument: %s" value)))))

(defun ngit-tr--push-capabilities (caps sideband quiet atomic options)
  (concat (if (member "report-status-v2" caps) "report-status-v2" "report-status")
          (when sideband " side-band-64k")
          (when (and (member "quiet" caps) (or quiet (not (ngit-transport-tty-p)))) " quiet")
          (when atomic " atomic")
          (when options " push-options")
          (when (seq-some (lambda (cap) (string-prefix-p "object-format=" cap)) caps)
            (concat " object-format=" ngit-hash-name))
          (when (seq-some (lambda (cap) (string-prefix-p "agent=" cap)) caps)
            (concat " agent=" ngit-tr--agent))))

(defun ngit-tr--push-single (repo args)
  (when (equal args '("-h")) (ngit--option-help "push"))
  (let (remote specs force tags all delete upstream quiet verbose no-verify push-options push-options-set
                atomic leases lease-all repo-option mirror prune dry-run porcelain
                signed recurse progress receive-program
                (ngit-transport--verbose nil)
                (ngit-tr--agent ngit-tr--agent)
                (ngit-transport--address-family nil)
                (includes (ngit-config-bool repo "push.useforceifincludes" nil))
                (follow (and (not ngit-tr--send-pack-mode)
                             (ngit-config-bool repo "push.followtags" nil))))
    (while args
      (setq args (ngit--short-options args "push" "fduqvn46" "o" nil))
      (let ((a (pop args)))
        (cond ((ngit--option-stop-p a)
               (unless remote (setq remote (pop args)))
               (setq specs (nconc (reverse args) specs) args nil))
              ((member a '("-f" "--force")) (setq force t))
              ((member a '("--receive-pack" "--exec"))
               (setq receive-program (or (pop args) (ngit--option-missing "push" a))))
              ((string-prefix-p "--receive-pack=" a) (setq receive-program (substring a 15)))
              ((string-prefix-p "--exec=" a) (setq receive-program (substring a 7)))
              ((member a '("--no-receive-pack" "--no-exec")) (setq receive-program nil))
              ((equal a "--no-force") (setq force nil))
              ((equal a "--atomic") (setq atomic t))
              ((equal a "--no-atomic") (setq atomic nil))
              ((equal a "--force-with-lease") (setq lease-all t))
              ((equal a "--no-force-with-lease") (setq leases nil lease-all nil))
              ((string-prefix-p "--force-with-lease=" a)
               (let* ((value (substring a 19)) (colon (string-search ":" value))
                      (name (ngit-refname-bytes (if colon (substring value 0 colon) value)))
                      (expect (if colon (substring value (1+ colon)) 'tracking)))
                 (when (stringp expect)
                   (setq expect (if (equal expect "") ngit-hash-null
                                  (condition-case nil (ngit-rev-parse repo (ngit-refname-bytes expect))
                                    (error (ngit--die-with 129 "error: cannot parse expected object name '%s'" expect))))))
                 (push (cons name expect) leases)))
              ((member a '("--tags" "--no-tags")) (setq tags (equal a "--tags")))
              ((member a '("--all" "--branches" "--no-all" "--no-branches"))
               (setq all (not (string-prefix-p "--no-" a))))
              ((member a '("--mirror" "--no-mirror")) (setq mirror (equal a "--mirror")))
              ((member a '("--prune" "--no-prune")) (setq prune (equal a "--prune")))
              ((member a '("--follow-tags" "--no-follow-tags"))
               (setq follow (equal a "--follow-tags")))
              ((member a '("-n" "--dry-run" "--no-dry-run"))
               (setq dry-run (not (equal a "--no-dry-run"))))
              ((member a '("--porcelain" "--no-porcelain")) (setq porcelain (equal a "--porcelain")))
              ((member a '("--force-if-includes" "--no-force-if-includes"))
               (setq includes (equal a "--force-if-includes")))
              ((equal a "--repo")
               (unless args (ngit--option-missing "push" a))
               (setq repo-option (pop args)))
              ((string-prefix-p "--repo=" a) (setq repo-option (substring a 7)))
              ((equal a "--no-repo") (setq repo-option nil))
              ;; The pack writer always sends a self-contained pack.
              ((member a '("--thin" "--no-thin")) nil)
              ((member a '("--progress" "--no-progress"))
               (setq progress (if (equal a "--progress") t 'off)))
              ((member a '("--ipv4" "-4" "--ipv6" "-6"))
               (setq ngit-transport--address-family (if (member a '("-4" "--ipv4")) 4 6)))
              ((member a '("--no-ipv4" "--no-ipv6")) (setq ngit-transport--address-family nil))
              ((equal a "--signed") (setq signed t))
              ((equal a "--no-signed") (setq signed 'off))
              ((string-prefix-p "--signed=" a)
               (setq signed (ngit-tr--signed-argument (substring a 9))))
              ((equal a "--recurse-submodules")
               (unless args (ngit--option-missing "push" a))
               (setq recurse (pop args)))
              ((string-prefix-p "--recurse-submodules=" a) (setq recurse (substring a 21)))
              ((equal a "--no-recurse-submodules") (setq recurse "no"))
              ((equal a "--no-delete") (setq delete nil))
              ((equal a "--no-set-upstream") (setq upstream nil))
              ((equal a "--no-verbose") (setq verbose nil))
              ((equal a "--no-quiet") (setq quiet nil))
              ((equal a "--no-push-option") (setq push-options nil push-options-set t))
              ((member a '("--delete" "-d")) (setq delete t))
              ((member a '("--set-upstream" "-u")) (setq upstream t))
              ((member a '("--quiet" "-q")) (setq quiet t verbose nil))
              ((member a '("--verbose" "-v")) (setq verbose t quiet nil))
              ((equal a "--no-verify") (setq no-verify t))
              ((equal a "--verify") (setq no-verify nil))
              ((member a '("-o" "--push-option"))
               (unless args (ngit--option-missing "push" a))
               (setq push-options-set t)
               (push (pop args) push-options))
              ((string-prefix-p "--push-option=" a)
               (setq push-options-set t)
               (push (substring a 14) push-options))
              ((and (not (equal a "-")) (string-prefix-p "-" a))
               (when (and (null args) (equal a "--repo"))
                 (ngit--option-missing "push" a))
               (or (ngit--option-error "push" a "error: unknown option '%s'"
                                       (string-remove-prefix "--" (string-remove-prefix "-" a)))
                   (ngit--die-with 129 "error: unknown option `%s'" a)))
              ((null remote) (setq remote a)) (t (push a specs)))))
    (let* ((branch (ngit-tr--branch repo))
           (branch-key (and (not ngit-tr--send-pack-mode) branch
                            (concat "branch." (ngit-refname-text branch) ".")))
           (branch-remote (and branch-key (ngit-config-get repo (concat branch-key "remote"))))
           (default-remote (unless ngit-tr--send-pack-mode
                             (or branch-remote (ngit-tr--push-default-remote repo))))
           (selected-remote (or remote repo-option
                                (and branch-key (ngit-config-get repo (concat branch-key "pushremote")))
                                (ngit-config-get repo "remote.pushdefault") branch-remote))
           (remote (or selected-remote default-remote "origin"))
           (url (if ngit-tr--send-pack-mode remote
                  (or ngit-tr--push-url-override (ngit-tr--url repo remote t))))
           (tracking-remote (if ngit-tr--send-pack-mode ngit-tr--send-pack-remote remote))
           (specs (if ngit-tr--send-pack-mode (nreverse specs)
                    (ngit-tr--tag-refspecs (nreverse specs) nil)))
           (mirror-option mirror)
           (mirror (or mirror-option
                       (and (not ngit-tr--send-pack-mode)
                            (ngit-config-bool repo (concat "remote." remote ".mirror") nil))))
           (mode (ngit-config-get repo "push.default"))
           (configured (unless ngit-tr--send-pack-mode
                         (mapcar #'ngit-refname-bytes
                                 (ngit-tr--config-all repo (concat "remote." remote ".push")))))
           (auto (ngit-config-bool repo "push.autosetupremote" nil))
           (conn nil) failed sent transport-failed unpacked updates parsed-specs local-refs rows started abort-request reports
           tracking-messages upstream-updates atomic-rejected)
      (setq ngit-tr--last-push-remote remote)
      (when (and mode (not (member mode '("nothing" "matching" "simple" "upstream" "tracking" "current"))))
        (let* ((entry (car (last (seq-filter (lambda (e) (equal (car e) "push.default"))
                                             (ngit-config-entries repo)))))
               (origin (gethash entry ngit--config-entry-origins)))
          (ngit-native-write-stderr
           (format "error: malformed value for push.default: %s\nerror: must be one of nothing, matching, simple, upstream or current\n" mode))
          (require 'ngit-diff-options)
          (ngit-diff-options--config-fatal "push.default" (if (consp origin) (car origin) origin) (cdr-safe origin))))
      (let ((options (delq nil (list (and delete "'--delete'") (and tags "'--tags'")
                                     (and all "'--all/--branches'") (and mirror-option "'--mirror'")))))
        (when (cdr options)
          (ngit--die "fatal: options %s%s and %s cannot be used together"
                     (mapconcat #'identity (butlast options) ", ")
                     (if (cddr options) "," "") (car (last options)))))
      (when (and delete (null specs))
        (ngit--die "fatal: --delete doesn't make sense without any refs"))
      (when (and (not ngit-tr--send-pack-mode) (equal remote ""))
        (ngit--die "fatal: bad repository ''"))
      (unless (or selected-remote (equal remote ".")
                  (ngit-config-get repo (concat "remote." remote ".pushurl"))
                  (ngit-config-get repo (concat "remote." remote ".url")))
        (ngit--die "fatal: No configured push destination.\nEither specify the URL from the command-line or configure a remote repository using\n\n    git remote add <name> <url>\n\nand then push using the remote name\n\n    git push <name>\n"))
      (unless ngit-tr--send-pack-mode
        (dolist (spec specs) (ngit-tr--validate-refspec spec nil)))
      (when (and specs (or all mirror))
        (ngit--die "fatal: %s can't be combined with refspecs" (if all "--all" "--mirror")))
      (unless signed
        (setq signed (ngit-tr--signed-argument (ngit-config-get repo "push.gpgsign"))))
      (setq recurse (and (or recurse (ngit-config-get repo "push.recursesubmodules")
                             (ngit-config-get repo "submodule.recurse"))
                         (progn (require 'ngit-submodule-push)
                                (ngit-submodule-push-mode repo recurse))))
      (if specs
          (when (and (not delete) (or configured (member mode '("upstream" "tracking"))))
            (let ((parsed (mapcar #'ngit-tr--refspec configured)))
              (setq specs
                    (mapcar (lambda (spec)
                              (ngit-tr--push-configured-src
                               repo (or local-refs (setq local-refs (ngit-tr--local-refs repo)))
                               spec parsed (member mode '("upstream" "tracking"))))
                            specs))))
        (unless (or all tags) (setq specs configured)))
      (unless (or specs tags all mirror)
        (cond
         ((equal mode "matching") (setq specs '(":")))
         ((equal mode "nothing")
          (ngit--die "fatal: You didn't specify any refspecs to push, and push.default is \"nothing\"."))
         (t
          (unless branch
            (ngit--die "fatal: You are not currently on a branch.\nTo push the history leading to the current (detached HEAD)\nstate now, use\n\n    git push %s HEAD:<name-of-remote-branch>\n" remote))
          (let* ((merges (ngit-config-get-all repo (concat "branch." (ngit-refname-text branch) ".merge")))
                 (merge (and merges (ngit-refname-bytes (car merges))))
                 (same (or (not default-remote) (equal remote default-remote)))
                 (upstream-mode (member mode '("upstream" "tracking")))
                 (check-upstream (or upstream-mode (and same (member mode '(nil "simple")))))
                 (head (concat "refs/heads/" branch)))
            (when (and upstream-mode (not same))
              (ngit--die "fatal: You are pushing to remote '%s', which is not the upstream of\nyour current branch '%s', without telling me what to push\nto update which remote branch." remote branch))
            (when (and check-upstream (cdr merges))
              (ngit--die "fatal: The current branch %s has multiple upstream branches, refusing to push." branch))
            (when (and check-upstream (not auto) (null merge))
              (ngit--die "fatal: The current branch %s has no upstream branch.\nTo push the current branch and set the remote as upstream, use\n\n    git push --set-upstream %s %s\n\nTo have this happen automatically for branches without a tracking\nupstream, see 'push.autoSetupRemote' in 'git help config'.\n" branch remote branch))
            (when (and same (member mode '(nil "simple")) merge (not (equal merge head)))
              (ngit--die "fatal: The upstream branch of your current branch does not match\nthe name of your current branch.  To push to the upstream branch\non the remote, use\n\n    git push %s HEAD:%s\n\nTo push to the branch of the same name on the remote, use\n\n    git push %s HEAD\n\n%sTo avoid automatically configuring an upstream branch when its name\nwon't match the local branch, see option 'simple' of branch.autoSetupMerge\nin 'git help config'.\n"
                         remote (ngit-tr--short merge) remote
                         (if mode "" "To choose either option permanently, see push.default in 'git help config'.\n\n")))
            (when (and auto (null merge)) (setq upstream t))
            (setq specs (list (concat head ":" (if (and merge upstream-mode) merge head))))))))
      (when delete
        (setq specs (mapcar (lambda (spec)
                              (when (or (equal spec "") (string-search ":" spec))
                                (ngit--die "fatal: --delete only accepts plain target ref names"))
                              (let ((refspec (concat ":" spec)))
                                (ngit-tr--validate-refspec refspec nil)
                                refspec))
                            specs)))
      (setq ngit-transport--verbose verbose)
      (when (and verbose (not ngit-tr--send-pack-mode))
        (ngit-native-write-stderr (concat "Pushing to " (ngit-tr--display-url url) "\n")))
      (setq local-refs (or local-refs (ngit-tr--local-refs repo))
            parsed-specs (mapcar #'ngit-tr--refspec
                                 (or (if tags (cons "refs/tags/*" specs) specs) '(":"))))
      (unless ngit-tr--send-pack-mode
        (ngit-tr--push-check-sources repo parsed-specs local-refs url
                                     (ngit-tr--unconnected-helper repo url)))
      (let ((ngit-transport--quiet quiet))
        (setq conn (or ngit-tr--send-pack-rpc
                       (ngit-tr--open-service
                        repo url "git-receive-pack"
                        (or receive-program
                            (unless ngit-tr--send-pack-mode
                              (ngit-config-get repo (concat "remote." remote ".receivepack"))))
                        "receive-pack"))))
      (when (and (fboundp 'ngit-http-p) (ngit-http-p conn))
        (setq ngit-tr--agent ngit-tr--http-agent))
      (unwind-protect
          (let* ((adv (ngit-tr--advertise conn t)) (refs (car adv))
                 (caps (nth 1 adv))
                 (sideband (member "side-band-64k" caps))
                 (nonce (unless (eq signed 'off)
                          (seq-some
                           (lambda (cap)
                             (cond ((equal cap "push-cert") "")
                                   ((string-prefix-p "push-cert=" cap) (substring cap 10))))
                           caps)))
                 (first t) wants haves parts certificate-lines certificate-capabilities)
            (unless push-options-set
              (setq push-options (reverse (ngit-tr--config-all repo "push.pushoption"))))
            (setq push-options (nreverse push-options))
            (when nonce
              (require 'ngit-sign)
              (ngit-sign--validate-config repo 'push))
            (when ngit-tr--send-pack-mode
              (setq abort-request t)
              (ngit-tr--push-check-sources repo parsed-specs local-refs url))
            (setq updates (ngit-tr--push-map repo refs parsed-specs local-refs all url mirror prune follow)
                  abort-request nil)
            (when (and (null refs) (null updates)
                       (or (not ngit-tr--send-pack-mode)
                           (seq-some (lambda (spec) (member spec '(":" "+:"))) specs)))
              (ngit-native-write-stderr
               "No refs in common and none specified; doing nothing.\nPerhaps you should specify a branch.\n")
              (cond
               ((and (fboundp 'ngit-http-p) (ngit-http-p conn)))
               ((not ngit-tr--send-pack-mode)
                (setq abort-request t)
                (ngit-tr--finish-write conn)
                (ngit-tr--close conn)
                (ngit--die-with 1 "error: failed to push some refs to '%s'" (ngit-tr--display-url url)))
               ((and (not ngit-tr--send-pack-rpc)
                     (equal (ngit-transport--protocol url) "file"))
                (ngit--die "fatal: the remote end hung up unexpectedly"))))
            (when (and (not (eq signed 'off)) (not nonce))
              (if (eq signed t)
                  (progn
                    (setq abort-request t)
                    (ngit-native-write-stderr "fatal: the receiving end does not support --signed push\n")
                    (ngit--die-with 128 ""))
                (ngit-native-write-stderr
                 "warning: not sending a push certificate since the receiving end does not support --signed push\n")))
            (ngit-tr--push-validate repo remote updates
                                    (or force (and mirror (not ngit-tr--send-pack-mode)))
                                    (nreverse leases) lease-all includes)
            (dolist (update updates)
              (when (stringp (aref update 5)) (setq failed (or failed (aref update 5)))))
            (when (and (not ngit-tr--send-pack-mode) (not no-verify)
                       (ngit-hook-exists-p repo "pre-push"))
              (let (hook-lines)
                (dolist (update updates)
                  (unless (or (eq (aref update 5) 'uptodate)
                              (member (aref update 5) '("non-fast-forward" "stale info" "remote ref updated since checkout")))
                    (push (concat (if (equal (aref update 2) ngit-hash-null)
                                      "(delete)" (aref update 0))
                                  " " (aref update 2) " " (aref update 1)
                                  " " (aref update 3) "\n")
                          hook-lines)))
                (when (/= (ngit-hook--run repo "pre-push" (list remote url)
                                          (apply #'concat (nreverse hook-lines)) nil)
                           0)
                  (ngit--die-with 1 "error: failed to push some refs to '%s'" url))))
            (when (and recurse (ngit-repo-toplevel repo))
              (ngit-submodule-push
               repo recurse (and (ngit-config-get repo (concat "remote." remote ".url")) remote)
               remote specs (mapcar (lambda (update) (aref update 2)) updates)
               (list :dry-run dry-run :options push-options
                     :hung (not (string-match-p "\\`https?://" url))))
              (when (eq recurse 'only)
                (dolist (update updates)
                  (unless (aref update 5) (aset update 5 'skipped)))))
            (when (ngit-config-bool repo "push.negotiate" nil)
              (setq haves (ngit-tr--push-negotiate repo url updates)))
            (let ((unsupported
                   (cond ((and atomic (not (member "atomic" caps))) "--atomic push")
                         ((and push-options (not (member "push-options" caps))) "push options"))))
              (when unsupported
                (setq abort-request t)
                (ngit-native-write-stderr
                 (format "fatal: the receiving end does not support %s\n" unsupported))
                (ngit--die "")))
            (when (and atomic failed)
              (setq atomic-rejected t)
              (let* ((rejected (seq-find (lambda (u) (stringp (aref u 5))) updates))
                     (status (cdr (assoc (aref rejected 5)
                                         '(("non-fast-forward" . 2) ("already exists" . 3)
                                           ("fetch first" . 5) ("needs force" . 6) ("stale info" . 7)
                                           ("remote ref updated since checkout" . 9))))))
                (ngit-native-write-stderr
                 (format "error: atomic push failed for ref %s. status: %d\n"
                         (aref rejected 1) status)))
              (dolist (update updates)
                (unless (aref update 5) (aset update 5 "atomic push failed"))))
            (dolist (update updates)
              (unless (or dry-run (aref update 5))
                (setq sent t)
                (let* ((line (concat (aref update 3) " " (aref update 2) " " (aref update 1)))
                       (features (when first
                                   (ngit-tr--push-capabilities caps sideband quiet atomic push-options))))
                  (if nonce
                      (progn
                        (when first (setq certificate-capabilities features))
                        (push line certificate-lines))
                    (push (ngit-tr--pkt (if first (concat line "\0 " features) line)) parts)))
                (setq first nil)
                (unless (equal (aref update 2) ngit-hash-null) (push (aref update 2) wants))))
            (when sent
              (dolist (option push-options)
                (when (or (string-search "\n" option) (string-search "\0" option))
                  (ngit--die "fatal: push options must not have new line characters"))))
            (when certificate-lines
              (setq parts
                    (nreverse
                     (ngit-tr--push-cert-packets
                      repo (ngit-tr--display-url url) nonce push-options
                      (nreverse certificate-lines) certificate-capabilities))
                    abort-request nil))
            (push "0000" parts)
            (when (and sent push-options)
              (dolist (option push-options)
                (push (ngit-tr--pkt option) parts))
              (push "0000" parts))
            ;; Atomic preflight rejection closes the connection before any
            ;; request is sent, including the flush packet.
            (unless atomic-rejected
              (let ((commands
                     (concat (when sent
                               (mapconcat (lambda (oid) (ngit-tr--pkt (concat "shallow " oid)))
                                          (ngit-shallow-oids repo) ""))
                             (apply #'concat (nreverse parts)))))
                (if ngit-tr--send-pack-rpc
                    (when sent (ngit-tr--rpc-write conn commands))
                  (ngit-transport-write conn commands))))
            (setq started t)
            (when wants
              ;; Git's pack includes the local tips of rejected ref updates
              ;; when another update still needs an object transfer.
              (when failed
                (dolist (update updates)
                  (when (and (stringp (aref update 5))
                             (not (equal (aref update 2) ngit-hash-null)))
                    (push (aref update 2) wants))))
              ;; An autoload would read the source file.
              (require 'ngit-native-codec-stream)
              ;; Exclude only advertised histories actually present locally.
              (dolist (ref refs)
                (when (ngit-object-exists-p repo (ngit-unhex (nth 1 ref))) (push (nth 1 ref) haves)))
              (let ((missing (seq-find (lambda (oid) (not (ngit-object-exists-p repo (ngit-unhex oid))))
                                       wants)))
                (if missing
                    (ngit-native-write-stderr (format "fatal: bad object %s\n" missing))
                  (let* ((reachable (ngit-tr--push-objects repo wants haves (nth 3 adv)))
                         (ngit-pack--loose-only
                          (seq-every-p (lambda (oid)
                                         (file-regular-p (ngit--loose-path repo oid)))
                                       reachable))
                         (base (expand-file-name (concat "objects/pack/push-" (number-to-string (emacs-pid))) (ngit-repo-commondir repo)))
                         (sha nil) path)
                    (let* ((show-progress (or (eq progress t)
                                              (and (not progress) (not quiet) (ngit-transport-tty-p))))
                           (started (and show-progress (float-time)))
                           (ngit-pack--observe-output
                            (when show-progress
                              (lambda (pack-path records reused)
                                (ngit-tr--push-pack-progress pack-path records reused started)))))
                      (setq sha (ngit-pack-write repo reachable base 0 0 t 'stream)
                            path (concat base "-" sha ".pack")))
                    (unwind-protect (ngit-transport-send-file conn path (and ngit-tr--send-pack-rpc #'ngit-tr--pkt)
                                                    (and ngit-tr--send-pack-rpc 65516))
                      (ngit-native-close path)
                      (ngit-delete-file path))))))
            (if ngit-tr--send-pack-rpc
                (ngit-transport-write conn "0000")
              (ngit-tr--finish-write conn))
            (when sent
              (let* ((complete nil)
                     (report
                      (unwind-protect
                          (prog1 (ngit-tr--push-report conn sideband ngit-tr--send-pack-rpc)
                            (setq complete t))
                        (when (and ngit-tr--send-pack-rpc (or complete ngit-tr--send-pack-status))
                          (ngit-transport-write conn "0000"))))
                     (status (ngit-tr--push-status report updates)))
                (setq transport-failed (car status) failed (or failed transport-failed)
                      unpacked (equal (car report) "unpack ok")
                      reports (nth 1 status))))
            (unless ngit-tr--send-pack-rpc
              (let ((status (ngit-tr--close conn)))
                (unless (or atomic-rejected (= status 0))
                  (ngit--die-with 1 "error: remote transport failed"))))
            (dolist (u updates)
              (dolist (report (or (and reports (gethash u reports)) '(nil)))
                (let* ((ref (or (and report (aref report 0)) (aref u 1)))
                       (src (ngit-tr--short (aref u 0))) (dst (ngit-tr--short ref))
                       (new (or (and report (aref report 2)) (aref u 2)))
                       (old (or (and report (aref report 1)) (aref u 3))) (reason (aref u 5))
                       (forced (or (and report (aref report 3)) (aref u 4)))
                       code summary suffix)
                  (cond
                   ((eq reason 'uptodate) (when (or verbose porcelain) (setq code "=" summary "[up to date]")))
                   ((eq reason 'skipped) nil)
                   ((consp reason)
                    (setq code "!" summary "[remote rejected]" suffix (cdr reason)))
                   (reason (setq code "!" summary "[rejected]" suffix reason)
                           (when (equal new ngit-hash-null) (setq src "(delete)")))
                   ((equal (aref u 2) ngit-hash-null) (setq code "-" summary "[deleted]" src ""))
                   ((equal old ngit-hash-null)
                    (setq code "*" summary (cond ((string-prefix-p "refs/tags/" ref) "[new tag]")
                                                 ((string-prefix-p "refs/heads/" ref) "[new branch]")
                                                 (t "[new reference]"))))
                   (forced (setq code "+" summary (concat (ngit-abbrev repo old) "..." (ngit-abbrev repo new)) suffix "forced update"))
                   (t (setq code " " summary (concat (ngit-abbrev repo old) ".." (ngit-abbrev repo new)))))
                  (when code
                    (push (list code summary (if (and porcelain (not (member src '("" "(delete)")))) (aref u 0) src)
                                (if porcelain ref dst) suffix) rows))
                  (when (and tracking-remote (not dry-run) (or (null reason) (eq reason 'uptodate)))
                    (dolist (spec (ngit-tr--config-all repo (concat "remote." tracking-remote ".fetch")))
                      (let* ((p (ngit-tr--refspec spec)) (capture (ngit-tr--match (car p) ref)))
                        (when (and capture (nth 1 p) (not (nth 3 p)))
                          (let ((tracking (ngit-tr--expand (nth 1 p) capture)))
                            (when verbose (push tracking tracking-messages))
                            (if (equal new ngit-hash-null) (ngit--delete-ref repo tracking)
                              (unless (equal (ngit-resolve-ref repo tracking) new)
                                (ngit--write-ref repo tracking new (ngit-resolve-ref repo tracking) "update by push" t))))))))))
              (when (and upstream (or (null (aref u 5)) (eq (aref u 5) 'uptodate))
                         (not (equal (aref u 2) ngit-hash-null))
                         (string-prefix-p "refs/heads/" (aref u 1)))
                (let ((source (if (and branch (equal (aref u 0) "HEAD"))
                                  (concat "refs/heads/" branch)
                                (aref u 0))))
                  (when (string-prefix-p "refs/heads/" source)
                    (push (cons (substring source 11) (aref u 1)) upstream-updates)))))
            (when ngit-tr--send-pack-status
              (funcall ngit-tr--send-pack-status refs updates))
            (when (and (not ngit-tr--send-pack-status)
                       (or ngit-tr--send-pack-mode (not quiet) failed))
              (when rows
                    (funcall (if porcelain #'ngit--emit #'ngit-native-write-stderr) (concat "To " (ngit-tr--display-url url) "\n"))
                    (let ((abbrev 7) width)
                      (dolist (ref refs)
                        (setq abbrev (max abbrev (length (ngit-abbrev repo (nth 1 ref))))))
                      (dolist (update updates)
                        (setq abbrev (max abbrev
                                          (length (ngit-abbrev repo (aref update 2)))
                                          (length (ngit-abbrev repo (aref update 3))))))
                      (setq width (+ (* 2 abbrev) 3))
                      ;; Git prints up-to-date refs, successful updates, then
                      ;; rejected updates, preserving ref order within each.
                      (setq rows (nreverse rows))
                      (dolist (row (append
                                    (seq-filter (lambda (r) (equal (car r) "=")) rows)
                                    (seq-filter (lambda (r) (not (member (car r) '("=" "!")))) rows)
                                    (seq-filter (lambda (r) (equal (car r) "!")) rows)))
                        (if porcelain
                            (ngit--emit (concat (car row) "\t" (nth 2 row) ":" (nth 3 row) "\t"
                                                (nth 1 row)
                                                (if (nth 4 row) (concat " (" (nth 4 row) ")") "") "\n"))
                          (ngit-native-write-stderr
                           (concat " " (car row) " " (ngit--pad-to (nth 1 row) width) " "
                                 (if (or (equal (car row) "-") (equal (nth 2 row) "")) (nth 3 row)
                                   (concat (nth 2 row) " -> " (nth 3 row)))
                                 (if (nth 4 row) (concat " (" (nth 4 row) ")") "") "\n")))))))
            (let ((tracking-output
                   (let (ngit--out)
                     (dolist (update (nreverse upstream-updates))
                       (if dry-run
                           (unless quiet
                             (ngit--emit (format "Would set upstream of '%s' to '%s' of '%s'\n"
                                                 (car update) (ngit-tr--short (cdr update)) remote)))
                         (ngit--install-tracking repo (ngit-refname-text (car update)) remote
                                                 (ngit-refname-text (cdr update)) quiet)))
                     (mapcar #'ngit-refname-bytes ngit--out))))
              (setq ngit--out (append tracking-output ngit--out)))
            (dolist (tracking (nreverse tracking-messages))
              (ngit-native-write-stderr (format "updating local tracking ref '%s'\n" tracking)))
            (cond
             ((and porcelain (or unpacked (not transport-failed))) (ngit--emit "Done\n"))
             ((and (not porcelain) (or ngit-tr--send-pack-mode (not quiet)) (not failed)
                   (seq-every-p (lambda (u) (memq (aref u 5) '(uptodate skipped))) updates))
              (ngit-native-write-stderr "Everything up-to-date\n")))
            (when failed
              (unless ngit-tr--send-pack-mode
                (ngit-native-write-stderr (concat "error: failed to push some refs to '" (ngit-tr--display-url url) "'\n"))
                (ngit-tr--push-advice repo updates branch)))
            (if failed 1 0))
        (unless ngit-tr--send-pack-rpc
          (unless (or started abort-request (eq (aref conn 9) 'failed))
            (ngit-transport-write conn "0000"))
          (ngit-tr--finish-write conn)
          (ngit-tr--close conn))))))

(provide 'ngit-transport)
;;; ngit-transport.el ends here
