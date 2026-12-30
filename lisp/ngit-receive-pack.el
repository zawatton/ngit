;;; ngit-receive-pack.el --- local receive-pack protocol -*- lexical-binding: t; -*-

(require 'ngit-transport)
(require 'ngit-objects)
(declare-function ngit-pack-server-repo "ngit-pack-server" (path))
(declare-function ngit-pack-server-hangup-p "ngit-pack-server" (err))
(declare-function ngit-tr--atomic-fetch-refs "ngit-transport-fetch-atomic"
                  (repo updates deletes &optional receive))

(defvar ngit-hook-output-function)
(defvar ngit-transport-index-types)
(defvar ngit-receive--sideband-conn nil)
(defvar ngit-receive--push-cert-env nil)

(defun ngit-receive--output (bytes)
  (if ngit-receive--sideband-conn
      (ngit-transport-write ngit-receive--sideband-conn
                            (ngit-tr--pkt (concat (unibyte-string 2) bytes)))
    (ngit-native-write-stderr bytes)))

(defun ngit-receive--diagnose (text)
  (ngit-receive--output
   (concat "error: " (string-remove-prefix "fatal: " text) "\n")))

(defun ngit-receive--refuse-current-deletion (repo ref)
  "Explain why receive-pack is refusing to delete the current REF."
  (unless (ngit-config-get repo "receive.denyDeleteCurrent")
    (ngit-receive--output
     (concat "error: By default, deleting the current branch is denied, because the next\n"
             "'git clone' won't result in any file checked out, causing confusion.\n"
             "\n"
             "You can set 'receive.denyDeleteCurrent' configuration variable to\n"
             "'warn' or 'ignore' in the remote repository to allow deleting the\n"
             "current branch, with or without a warning message.\n"
             "\n"
             "To squelch this message, you can set it to 'refuse'.\n")))
  (ngit-receive--diagnose (concat "refusing to delete the current branch: " ref)))

(defun ngit-receive--hidden-p (ref rules)
  (catch 'match
    (dolist (rule rules)
      (let* ((visible (string-prefix-p "!" rule))
             (prefix (if visible (substring rule 1) rule))
             (prefix (if (string-prefix-p "^" prefix) (substring prefix 1) prefix)))
        (when (or (equal prefix ref)
                  (string-prefix-p (concat prefix "/") ref))
          (throw 'match (not visible)))))))

(defun ngit-receive--advertise (conn repo rules capabilities)
  (let ((suffix (concat "\0" (mapconcat #'identity capabilities " "))))
    (dolist (entry (ngit-list-refs repo))
      (unless (ngit-receive--hidden-p (car entry) rules)
        (ngit-transport-write
         conn (ngit-tr--pkt (concat (nth 1 entry) " " (car entry) suffix "\n")))
        (setq suffix "")))
    (unless (equal suffix "")
      (ngit-transport-write conn
                            (ngit-tr--pkt (concat ngit-hash-null
                                                 " capabilities^{}" suffix "\n"))))
    ;; A sender must not count on what lies below a cut.
    (dolist (oid (ngit-shallow-oids repo))
      (ngit-transport-write conn (ngit-tr--pkt (concat "shallow " oid "\n"))))
    (ngit-transport-write conn "0000")))

(defun ngit-receive--read-lines (conn &optional verbatim)
  (let (packet lines)
    (while (stringp (setq packet (ngit-tr--read conn)))
      (push (if verbatim packet (ngit-tr--chomp packet)) lines))
    (unless (eq packet 'flush)
      (ngit--die "fatal: expected receive-pack flush packet"))
    (nreverse lines)))

(defun ngit-receive--commands (repo conn nonce &optional seed path)
  "Read a push from CONN: (CAPS COMMANDS SHALLOW CERTIFICATE).
NONCE, SEED and PATH judge the nonce of a push certificate for REPO."
  (setq ngit-receive--push-cert-env nil)
  (let ((first t) caps commands shallow certificate
        (packets (ngit-receive--read-lines conn))
        (seen (make-hash-table :test 'equal)) shallow-lines)
    (while (and packets (string-prefix-p "shallow " (car packets)))
      (push (pop packets) shallow-lines))
    (when (and packets (string-prefix-p "push-cert\0" (car packets)))
      (setq caps (split-string (substring (pop packets) 10) " " t))
      (let* ((cert-lines packets)
             (end (cl-position "push-cert-end" cert-lines :test #'equal))
             (sig (cl-position-if (lambda (line) (string-prefix-p "-----BEGIN " line)) cert-lines))
             (body-lines (and sig (seq-subseq cert-lines 0 sig)))
             (signature-lines (and sig end (seq-subseq cert-lines sig end)))
             (command-start (and body-lines (member "" body-lines)))
             (command-lines (and command-start (cdr command-start)))
             (payload (and body-lines (concat (mapconcat #'identity body-lines "\n") "\n")))
             (signature (and signature-lines (concat (mapconcat #'identity signature-lines "\n") "\n")))
             (cert (and payload signature (concat payload signature)))
             (cert-nonce (and body-lines
                              (seq-some (lambda (line)
                                          (and (string-prefix-p "nonce " line)
                                               (substring line 6))) body-lines))))
        (unless (and end sig payload signature command-lines)
          (ngit--die "fatal: malformed push certificate"))
        (require 'ngit-verify-sign)
        (let* ((info (ngit-sign--verification-info
                      (ngit-sign--verify-gpg repo payload signature nil nil t)))
               (grade (car info))
               (cert-oid (ngit-hex (ngit-write-object repo "blob" cert))))
          (setq ngit-receive--push-cert-env
                (append (list (concat "GIT_PUSH_CERT=" cert-oid)
                              (concat "GIT_PUSH_CERT_SIGNER=" (nth 2 info))
                              (concat "GIT_PUSH_CERT_KEY=" (nth 3 info))
                              (concat "GIT_PUSH_CERT_STATUS=" (if (equal grade "U") "G" grade)))
                        (ngit-receive--nonce-env repo nonce cert-nonce seed path))))
        (setq packets command-lines
              certificate
              (list :options
                    (delq nil (mapcar (lambda (line)
                                        (and (string-prefix-p "push-option " line) (substring line 12)))
                                      body-lines))))))
    (dolist (packet (nconc (nreverse shallow-lines) packets))
      (if (and first (string-prefix-p "shallow " packet))
          (let ((oid (substring packet 8)))
            (unless (ngit-hex-p oid ngit-hash-hex)
              (ngit--die "fatal: invalid shallow line: %s" packet))
            (push (downcase oid) shallow))
        (let* ((nul (string-search "\0" packet))
               (line (if nul (substring packet 0 nul) packet)))
          (when nul
            (unless first (ngit--die "fatal: unexpected push capabilities"))
            (setq caps (split-string (substring packet (1+ nul)) " " t)))
          (unless (and (> (length line) (+ 2 (* 2 ngit-hash-hex)))
                       (= (aref line ngit-hash-hex) ?\s)
                       (= (aref line (+ 1 (* 2 ngit-hash-hex))) ?\s)
                       (ngit-hex-p (substring line 0 ngit-hash-hex) ngit-hash-hex)
                       (ngit-hex-p (substring line (1+ ngit-hash-hex)
                                              (+ 1 (* 2 ngit-hash-hex)))
                                   ngit-hash-hex))
            (ngit--die "fatal: invalid push command"))
          (let ((ref (substring line (+ 2 (* 2 ngit-hash-hex)))))
            (unless (and (string-prefix-p "refs/" ref)
                         (ngit-tr--refname-p ref nil)
                         (not (gethash ref seen)))
              (ngit--die "fatal: invalid or repeated push ref"))
            (puthash ref t seen)
            (push (list (substring line 0 ngit-hash-hex)
                        (substring line (1+ ngit-hash-hex) (+ 1 (* 2 ngit-hash-hex)))
                        ref)
                  commands))
          (setq first nil))))
    (list caps (nreverse commands) (delete-dups (nreverse shallow)) certificate)))

(define-error 'ngit-receive-early-eof "eof before pack header was fully read")

(defun ngit-receive--pack-complete-p (path)
  "Whether PATH currently contains one complete, verified pack stream."
  (condition-case nil
      (progn (ngit-pack--scan path ngit-hash-name nil nil nil nil t) t)
    (error nil)))

(defun ngit-receive--poll-pack-input (fd timeout)
  "Poll FD for pack input, waiting TIMEOUT milliseconds."
  (let* ((memory (nl-ffi-memory-allocate 8))
         (address (nl-ffi-memory-address memory))
         (result -4))
    (unwind-protect
        (progn
          (ptr-write-u32 address 0 fd)
          ;; pollfd.events = POLLIN; revents starts clear.
          (ptr-write-u32 address 4 1)
          (while (= result -4)
            (setq result (syscall-direct 7 address 1 timeout 0 0 0)))
          (when (< result 0)
            (ngit--die "fatal: cannot wait for received pack (errno %d)" (- result)))
          result)
      (nl-ffi-memory-release memory))))

(defun ngit-receive--wait-pack-input (fd)
  "Wait until FD has pack bytes available or reaches EOF."
  (ngit-receive--poll-pack-input fd -1))

(define-error 'ngit-receive-oversized-pack "pack exceeds maximum allowed size")

(defun ngit-receive--copy-pack (path limit input-fd)
  "Write the pack from INPUT-FD to PATH and return its size."
  (let* ((owner (nl-ffi-memory-allocate 65536))
         (address (nl-ffi-memory-address owner))
         (fd nil) (total 0) (count -4) (header ""))
    (unwind-protect
        (progn
          (setq fd (ngit-pack--open-output path))
          (puthash path 0 ngit-native--sizes)
          (while (/= count 0)
            (setq count (ngit-native-fd-read input-fd address 65536))
            (cond
             ((memq count '(-4 -11))
              (when (and (= count -11) (ngit-receive--pack-complete-p path))
                (setq count 0))
              (when (= count -11)
                (unless (= 0 (ngit-receive--wait-pack-input input-fd))
                  (setq count -4))))
             ((< count 0) (ngit--die "fatal: cannot read received pack (errno %d)" (- count)))
             ((> count 0)
              (when (and (> limit 0) (< total 12))
                (setq header (concat header (ptr-read-bytes address (min count (- 12 total))))))
              (setq total (+ total count))
              (when (and (> limit 0) (> total limit))
                (signal 'ngit-receive-oversized-pack
                        (list (when (and (= (length header) 12) (string-prefix-p "PACK" header))
                                (ngit--be32 header 8))
                              limit)))
              (ngit-pack--write-pointer fd address count)
              ;; The completeness probe scans this file while it grows.
              (puthash path total ngit-native--sizes)
              (when (and (= (ngit-receive--poll-pack-input input-fd 0) 0)
                         (ngit-receive--pack-complete-p path))
                (setq count 0)))))
          total)
      (when fd (ngit-native-fd-close fd))
      (nl-ffi-memory-release owner))))

(defun ngit-receive--fsck-object (hex object)
  (let ((type (car object)) (data (cdr object)))
    (pcase type
      ('commit
       (let ((headers (plist-get (ngit-parse-commit data) :headers)))
         (unless (equal (caar headers) "tree")
           (ngit--die "fatal: commit %s does not start with a tree" hex))
         (setq headers (cdr headers))
         (while (equal (caar headers) "parent") (setq headers (cdr headers)))
         (unless (and (equal (caar headers) "author")
                      (or (equal (car (nth 1 headers)) "committer")
                          (assoc "committer" (cdr headers))))
           (ngit--die "fatal: commit %s has missing author or committer" hex))))
      ('tag
       (let ((parsed (ngit-parse-commit data)))
         (unless (and (string-prefix-p "object " data)
                      (member (ngit-header parsed "type") '("commit" "tree" "blob" "tag"))
                      (ngit-header parsed "tag"))
           (ngit--die "fatal: malformed tag %s" hex))))
      ('tree
       (let ((seen (make-hash-table :test 'equal)) previous)
         (dolist (entry (ngit-parse-tree data))
           (pcase-let* ((`(,mode ,name ,bin) entry)
                        (key (if (equal mode "40000") (concat name "/") name)))
             (unless (and (member mode '("40000" "100644" "100664" "100755" "120000" "160000"))
                          (not (member (downcase name) '("" "." ".." ".git")))
                          (not (string-search "/" name))
                          (not (gethash name seen))
                          (not (equal bin (make-string ngit-hash-raw 0)))
                          (or (null previous) (string< previous key)))
               (ngit--die "fatal: malformed tree %s" hex))
             (puthash name t seen)
             (setq previous key))))))))

(defun ngit-receive--alternate-tips (repo store)
  (let* ((directory (file-name-directory (directory-file-name (ngit--objects-dir store))))
         (command (ngit-config-get repo "core.alternateRefsCommand"))
         (prefixes (ngit-config-get repo "core.alternateRefsPrefixes")))
    (when (and (equal (file-name-nondirectory
                       (directory-file-name (ngit--objects-dir store))) "objects")
               (ngit--git-directory-p directory))
      (if command
          (with-temp-buffer
            (let ((status (call-process "/bin/sh" nil t nil "-c"
                                        (concat command " \"$1\"") command
                                        (directory-file-name directory))))
              (unless (equal status 0)
                (ngit--die "fatal: alternate refs command failed: %s"
                           (string-trim (buffer-string))))
              (let ((oids (split-string (buffer-string) "\n" t)))
                (dolist (oid oids)
                  (unless (ngit-hex-p oid ngit-hash-hex)
                    (ngit--die "fatal: invalid alternate ref object %s" oid)))
                oids)))
        (let ((alternate (vector directory directory nil nil nil
                                 (ngit--objects-dir store) nil nil))
              (patterns (and prefixes (split-string prefixes nil t)))
              tips)
          (dolist (entry (ngit-list-refs alternate))
            (when (or (not patterns)
                      (seq-some (lambda (prefix)
                                  (string-prefix-p prefix (car entry)))
                                patterns))
              (push (nth 1 entry) tips)))
          tips)))))

(defun ngit-receive--frontier (repo rules)
  (let ((head (ngit-resolve-ref repo "HEAD"))
        tips)
    (dolist (entry (ngit-list-refs repo))
      (unless (ngit-receive--hidden-p (car entry) rules)
        (push (nth 1 entry) tips)))
    (dolist (store (ngit--repo-alternates repo))
      (setq tips (nconc (ngit-receive--alternate-tips repo store) tips)))
    (when (and head (not (ngit-receive--hidden-p "HEAD" rules)))
      (push head tips))
    (vector (mapcar (lambda (oid) (cons nil oid)) (delete-dups tips))
            nil (make-hash-table :test 'equal) (make-hash-table :test 'equal)
            (make-hash-table :test 'equal) nil)))

(defun ngit-receive--links (repo hex object)
  (let ((edges (ngit-object-links object)))
    (if (and (eq (car object) 'commit) (ngit-shallow-p repo hex))
        (assq-delete-all 'commit edges)
      edges)))

(defun ngit-receive--packed-base (repo hit)
  "Return (TYPE . SIZE) of the undeltified entry below the packed object HIT.
Nothing is inflated.  SIZE is about that of the object itself."
  (when (and (consp hit) (vectorp (car hit)))
    (let* ((pack (car hit))
           (offset (ngit--pack-offset pack (cdr hit)))
           (left 64) type size)
      (while (and offset (> left 0))
        (let* ((path (aref pack 0))
               (header (and (<= 12 offset) (< offset (- (ngit-native-file-size path) ngit-hash-raw))
                            (ngit-pack--parse-header path offset)))
               (base (and header (aref header 3))))
          (setq type (and header (aref header 0))
                size (and header (aref header 1))
                left (1- left))
          (pcase type
            ('ofs-delta (setq offset (and (< base offset) base)))
            ('ref-delta
             (let ((parent (ngit--find-packed repo base)))
               (setq pack (car parent)
                     offset (and parent (ngit--pack-offset pack (cdr parent))))))
            (_ (setq offset nil)))))
      (cons type size))))

(defun ngit-receive--packed-blob-p (repo hit)
  "Read an existing packed object's type without inflating its contents."
  (eq (car (ngit-receive--packed-base repo hit)) 'blob))

(defconst ngit-receive--walk-reads '((blob . 8) (tree . 64))
  "Reads after which looking for an old object of a type is given up.
The object is then checked by itself, with everything below it.  Later
lookups go on from there, so all of them together read history only once.")

(defconst ngit-receive--direct-blob-size (* 1024 1024)
  "Larger blobs are looked for without a limit rather than read.")

(defun ngit-receive--reachable-commit (repo frontier hex)
  "Look for commit HEX in FRONTIER, reading only commits and tags."
  (let ((known (aref frontier 2)) (attempted (aref frontier 3))
        queue next rest)
    (dolist (edge (append (aref frontier 0) (reverse (aref frontier 1))))
      (if (memq (if (stringp (car edge)) (cadr edge) (car edge)) '(nil commit tag))
          (push edge queue)
        (push edge rest)))
    (setq queue (nreverse queue))
    (while (and (not (gethash hex known)) (or queue next))
      (unless queue (setq queue (nreverse next) next nil))
      (let* ((edge (pop queue)) (expected (car edge)) (oid (cdr edge)))
        (cond
         ((stringp expected)
          (dolist (link (ngit-receive--links repo expected oid))
            (if (memq (car link) '(commit tag)) (push link next) (push link rest))))
         ((and (not (gethash oid known)) (not (gethash edge attempted))
               (ngit-hex-p oid ngit-hash-hex))
          (puthash edge t attempted)
          (let* ((key (ngit-unhex oid))
                 (object (and (ngit-object-exists-p repo key) (ngit-read-object repo key)))
                 (type (car object)))
            (when (and object (or (not expected) (eq expected type)))
              (puthash oid type known)
              (cond ((memq type '(commit tag)) (push (cons oid object) queue))
                    ((eq type 'tree) (push (cons oid object) rest)))))))))
    ;; Trees come first: they are what is looked for next.
    (aset frontier 0 (nconc (nreverse rest) queue (nreverse next)))
    (aset frontier 1 nil)
    (unless (gethash hex known) (aset frontier 5 t))
    (gethash hex known)))

(defun ngit-receive--walk-limit (repo hex hit expected)
  "Return how many reads the search for HEX of type EXPECTED may take, or nil.
HIT is where the object is stored."
  (if (and (eq expected 'blob)
           (> (or (if (and (consp hit) (vectorp (car hit)))
                      (cdr (ngit-receive--packed-base repo hit))
                    (let ((path (ngit--find-loose-path repo hex)))
                      (and path (ngit-native-file-size path))))
                  0)
              ngit-receive--direct-blob-size))
      nil
    (or (cdr (assq expected ngit-receive--walk-reads)) 64)))

(defun ngit-receive--reachable-type (repo frontier hex bin &optional expected)
  "Return the type of the old object HEX when FRONTIER leads to it.
EXPECTED is the type that it should have.  Nil means that it was not found
with reasonable effort, or is not there; the caller then has to read it."
  (let ((known (aref frontier 2))
        (attempted (aref frontier 3))
        (blobs (aref frontier 4))
        (limit nil) (reads 0) found)
    (when (and (not (gethash hex known))
               (or (gethash hex blobs) (aref frontier 0) (aref frontier 1))
               (setq found (ngit-object-exists-p repo bin)))
      (when (gethash hex blobs)
        (remhash hex blobs)
        (aset frontier 0 (cons (cons 'blob hex) (aref frontier 0))))
      (when (and (memq expected '(nil commit tag)) (not (aref frontier 5)))
        (ngit-receive--reachable-commit repo frontier hex))
      ;; Only commits and tags lead to commits.
      (setq limit (if (eq expected 'commit) 0
                    (or (gethash hex known)
                        (ngit-receive--walk-limit repo hex found expected))))
      (while (and (not (gethash hex known)) (or (not limit) (< reads limit))
                  (or (aref frontier 0) (aref frontier 1)))
        (unless (aref frontier 0)
          (aset frontier 0 (nreverse (aref frontier 1)))
          (aset frontier 1 nil))
        (let* ((edge (car (aref frontier 0)))
               (expected (car edge))
               (oid (cdr edge)))
          (aset frontier 0 (cdr (aref frontier 0)))
          (cond
           ;; Defer reading descendants until a later lookup requires them.
           ((stringp expected)
            (dolist (link (ngit-receive--links repo expected oid))
              (aset frontier 1 (cons link (aref frontier 1)))))
           ((and (eq expected 'blob) (not (equal oid hex)))
            ;; A blob has no descendants. Read it only if a new edge needs it.
            (unless (gethash oid known) (puthash oid t blobs)))
           ((and (not (gethash oid known)) (not (gethash edge attempted))
                 (ngit-hex-p oid ngit-hash-hex))
            (puthash edge t attempted)
            (setq reads (1+ reads))
            (let* ((key (ngit-unhex oid)) (hit (ngit-object-exists-p repo key)))
              (when hit
                (let* ((object (if (and (eq expected 'blob)
                                        (ngit-receive--packed-blob-p repo hit))
                                   '(blob)
                                 (ngit-read-object repo key)))
                       (type (car object)))
                  (when (or (not expected) (eq expected type))
                    (puthash oid type known)
                    (unless (eq type 'blob)
                      (aset frontier 0 (cons (cons oid object) (aref frontier 0)))))))))))))
    (gethash hex known)))

(defun ngit-receive--verify (repo commands &optional extra base frontier types)
  "Check that everything COMMANDS and the EXTRA edges need is in REPO.
TYPES maps the binary name of each received object to its type."
  (let ((seen (make-hash-table :test 'equal))
        (binary (make-hash-table :test 'equal))
        (chunks (make-hash-table :test 'equal))
        (strict (make-hash-table :test 'equal))
        (ngit-object--chunk-cache-clears 0)
        ;; Trees of a history are deltas of each other; keep the bases.
        (ngit--pack-cache-limit 32768)
        (pending extra))
    (dolist (edge extra) (puthash (cdr edge) t strict))
    (dolist (cmd commands)
      (unless (equal (nth 1 cmd) ngit-hash-null)
        ;; A wrong type for a branch is refused later, for that ref alone.
        (push (cons nil (nth 1 cmd)) pending)))
    (while pending
      (let* ((edge (pop pending))
             (expected (car edge)) (hex (cdr edge))
             (type (gethash hex seen)))
        (unless type
          (unless (ngit-hex-p hex ngit-hash-hex) (ngit--die "fatal: invalid object link"))
          (let* ((bin (ngit-unhex hex))
                 (check (gethash hex strict)))
            (cond
             ;; The indexer has hashed a received blob, and it links nowhere.
             ((and types (eq (gethash bin types) 'blob)) (setq type 'blob))
             ((and frontier (not check))
              (setq type (ngit-receive--reachable-type base frontier hex bin
                                                       expected))))
            (unless type
              (let ((object (ngit-read-object repo bin)))
                (unless object (ngit--die "fatal: missing object %s" hex))
                (setq type (car object))
                (when check (ngit-receive--fsck-object hex object))
                (when (and (eq type 'commit)
                           (not (ngit-header (ngit-parse-commit (cdr object)) "tree")))
                  (ngit--die "fatal: commit %s has no tree" hex))
                (when (and (eq type 'tag)
                           (not (ngit-header (ngit-parse-commit (cdr object)) "object")))
                  (ngit--die "fatal: tag %s has no target" hex))
                (setq pending
                      (nconc
                       (if (eq type 'tree)
                           (ngit-receive--tree-edges (cdr object) binary types chunks)
                         (ngit-receive--links repo hex object))
                       pending))))
            (puthash bin type binary)
            (puthash hex type seen)))
        (when (and expected (not (eq expected type)))
          (ngit--die "fatal: object %s is %s, expected %s" hex type expected))))))

(defun ngit-receive--tree-edges (data binary types chunks)
  "Return the edges of tree DATA that still need to be checked.
An entry is left out when BINARY says that its object was checked and has
the type of the entry's mode, or when it is a received blob of TYPES."
  (let (edges)
    (ngit-object-tree-each
     data
     (lambda (tree bin)
       (let ((expected (if tree 'tree 'blob)))
         (unless (eq (gethash bin binary) expected)
           (if (and types (not tree) (eq (gethash bin types) 'blob))
               (puthash bin 'blob binary)
             (push (cons expected (ngit-object--hex bin)) edges)))))
     chunks)
    (nreverse edges)))

(defun ngit-receive--non-fast-forwards (repo commands)
  (when (ngit-config-bool repo "receive.denyNonFastForwards" nil)
    (let (refs)
      (dolist (command commands)
        (let ((old (nth 0 command)) (new (nth 1 command)) (ref (nth 2 command)))
          (when (and (string-prefix-p "refs/heads/" ref)
                     (not (equal old ngit-hash-null))
                     (not (equal new ngit-hash-null))
                     (equal old (ngit-resolve-ref repo ref))
                     (not (ngit-tr--ff-p repo old new)))
            (push ref refs))))
      refs)))

(defun ngit-receive--unpack-limit (repo)
  (let* ((limit (ngit-config-int repo "receive.unpackLimit" -1))
         (limit (if (< limit 0) (ngit-config-int repo "transfer.unpackLimit" 100) limit)))
    (if (< limit 0) 100 limit)))

(defun ngit-receive--stage-loose (repo checked quarantine types)
  "Write the verified, new objects to QUARANTINE as loose objects."
  (let ((loose (copy-sequence repo))
        (store (file-name-as-directory quarantine)))
    (aset loose 5 store)
    (aset loose 3 nil)
    ;; REPO handles existing objects. The writer needs only quarantine files.
    (puthash store nil ngit--alternate-stores)
    (unwind-protect
        (maphash (lambda (oid _type)
                   (unless (ngit-object-exists-p repo oid)
                     (let ((object (ngit-read-object checked oid)))
                       (ngit-write-object loose (symbol-name (car object)) (cdr object)))))
                 types)
      (ngit--forget-alternates loose))))

(defvar ngit--rv-repo)
(defvar ngit--commit-table)
(declare-function ngit--in-merge-bases "ngit-branch" (repo commit reference))
(defvar ngit-receive--incoming-shallow nil)
(defvar ngit-receive--shallow-by-ref nil)
(defvar ngit-receive--blocked-shallow nil)

(defun ngit-receive--reachable-p (repo oid)
  "Return non-nil when a ref of REPO reaches the commit OID."
  (require 'ngit-branch)
  (let* ((ngit--rv-repo repo)
         (ngit--commit-table (make-hash-table :test 'equal))
         (commit (ngit-commit oid)))
    (seq-some
     (lambda (tip)
       (let ((peeled (ignore-error ngit-fatal (ngit-peel repo tip 'commit))))
         (and peeled (ngit--in-merge-bases repo commit (ngit-commit peeled)))))
     (delete-dups (mapcar (lambda (entry) (nth 1 entry)) (ngit-list-refs repo))))))

(defun ngit-receive--find-shallow (repo original commands)
  "Associate destinations with received boundaries that ORIGINAL cannot reach.
An object of ORIGINAL that no ref reaches may lack its history."
  (let ((candidates
         (seq-filter
          (lambda (oid)
            (let ((bin (ngit-unhex oid)))
              (and (or (not (ngit-object-exists-p original bin))
                       (not (or (ngit-shallow-p original oid)
                                (ngit-receive--reachable-p original oid))))
                   (ngit-object-exists-p repo bin)
                   (eq (car (ngit-read-object repo bin)) 'commit))))
          ngit-receive--incoming-shallow))
        result)
    (when candidates
      (dolist (command commands)
        (let ((pending (list (nth 1 command)))
              (seen (make-hash-table :test 'equal))
              boundaries)
          (while pending
            (let ((oid (pop pending)))
              (unless (gethash oid seen)
                (puthash oid t seen)
                (cond
                 ((member oid candidates) (push oid boundaries))
                 ((and (not (ngit-shallow-p repo oid))
                       (ngit-object-exists-p repo (ngit-unhex oid)))
                  (let ((object (ngit-read-object repo (ngit-unhex oid))))
                    (when (memq (car object) '(tag commit))
                      (dolist (edge (ngit-object-links object))
                        (when (memq (car edge) '(tag commit)) (push (cdr edge) pending))))))))))
          (when boundaries (push (cons (nth 2 command) boundaries) result)))))
    result))

(defun ngit-receive--stage (repo commands quarantine rules input-fd)
  (when (seq-some (lambda (cmd) (not (equal (nth 1 cmd) ngit-hash-null)))
                  commands)
    (let* ((path (expand-file-name "incoming.pack" quarantine))
           (idx (expand-file-name "incoming.idx" quarantine))
           (frontier (ngit-receive--frontier repo rules)))
      (unwind-protect
          (progn
            (when (< (ngit-receive--copy-pack path (ngit-config-int repo "receive.maxInputSize" 0) input-fd) 12)
              (signal 'ngit-receive-early-eof nil))
            (let* ((count (ngit-tr--pack-count path))
                   (limit (ngit-receive--unpack-limit repo))
                   (types (make-hash-table :test 'equal))
                   (indexed (let ((ngit-transport-index-types types))
                              (ngit-tr--index-received-pack repo path idx)))
                   (checked (copy-sequence repo))
                   (pack (ngit--open-pack idx))
                   (ngit--pack-order nil)
                   (base (expand-file-name (concat "pack/pack-" (car indexed)) quarantine)))
              (aset pack 0 path)
              (aset checked 3 (cons pack (ngit-repo-packs repo)))
              (when ngit-receive--incoming-shallow
                (setq ngit-receive--shallow-by-ref (ngit-receive--find-shallow checked repo commands)))
              (let ((ngit-shallow--cache
                     (if ngit-receive--shallow-by-ref
                         (cons (cons checked
                                     (append (ngit-shallow-oids checked)
                                             (apply #'append (mapcar #'cdr ngit-receive--shallow-by-ref))))
                               ngit-shallow--cache)
                       ngit-shallow--cache)))
                (ngit-receive--verify
                 checked commands
                 (when (ngit-config-bool repo "receive.fsckObjects"
                                        (ngit-config-bool repo "transfer.fsckObjects" nil))
                   (let (objects)
                     (dotimes (i (aref pack 2))
                       (push (cons nil (ngit-hex
                                        (ngit-native-read-bytes idx (+ 1032 (* ngit-hash-raw i))
                                                                ngit-hash-raw)))
                             objects))
                     objects))
                 repo frontier types))
              (let ((non-fast-forwards (ngit-receive--non-fast-forwards checked commands)))
                (if (and count (< count limit))
                    (ngit-receive--stage-loose repo checked quarantine types)
                  (ngit-native-close path)
                  (ngit-native-close idx)
                  (ngit-repo-make-directory repo (file-name-directory base))
                  (let ((shared (ngit-repo-shared-mode repo))
                        (mode (ngit-native-creation-mode #o444))
                        (final-index (concat base ".idx")))
                    (dolist (file (list path idx))
                      (set-file-modes file mode)
                      (when shared (ngit--adjust-shared-permissions file shared)))
                    (ngit-rename-file path (concat base ".pack") t)
                    (ngit-rename-file idx final-index t)
                    (ngit-pack--write-reverse-index repo final-index nil mode)))
                non-fast-forwards)))
        (ngit-native-close path)
        (ngit-native-close idx)
        (remhash path ngit-native--sizes)
        (remhash idx ngit-native--sizes)))))

(defvar ngit-receive--pack-keeps nil
  "Pack keep files owned by the current receive session.")

(defun ngit-receive--keep-pack (repo pack)
  (let* ((keep (concat (substring pack 0 -5) ".keep"))
         (fd (ngit-native-fd-open keep (logior ngit-pack--o-wronly ngit-pack--o-creat
                                             ngit-pack--o-cloexec #o200) #o644)))
    (cond ((>= fd 0)
           (push keep ngit-receive--pack-keeps)
           (unwind-protect
               (ngit-pack--write-bytes fd (format "receive-pack %d\n" (emacs-pid)))
             (ngit-native-fd-close fd))
           (ngit-repo-adjust-shared-permissions repo keep))
          ((/= fd -17)
           (ngit--die "fatal: cannot create pack keep '%s' (errno %d)" keep (- fd))))))

(defun ngit-receive--migrate (repo quarantine objects)
  ;; Move pack data into view before publishing any index or reference.
  (let ((target (expand-file-name "pack/" objects)))
    (dolist (suffix '(".pack" ".rev" ".idx"))
      (let ((packdir (expand-file-name "pack/" quarantine)))
        (when (file-directory-p packdir)
          (dolist (file (directory-files packdir t (concat (regexp-quote suffix) "\\'")))
            (let ((destination (expand-file-name (file-name-nondirectory file) target)))
              (ngit-repo-make-directory repo target)
              (when (equal suffix ".pack") (ngit-receive--keep-pack repo destination))
              (condition-case nil
                  (ngit-rename-file file destination)
                (file-already-exists nil))))))))
  (dolist (dir (directory-files quarantine nil "\\`[0-9a-f][0-9a-f]\\'"))
    (let ((dest (expand-file-name dir objects)))
      (ngit-repo-make-directory repo dest)
      (dolist (file (directory-files (expand-file-name dir quarantine) t "\\`[0-9a-f]+\\'"))
        (condition-case nil
            (ngit-rename-file file (expand-file-name (file-name-nondirectory file) dest))
          (file-already-exists nil))))))

(defun ngit-receive--publish (repo commands)
  (require 'ngit-transport-fetch-atomic)
  (let (updates deletes)
    (dolist (cmd commands)
      (pcase-let ((`(,old ,new ,ref) cmd))
        (when (equal old ngit-hash-null) (setq old nil))
        (unless (or (equal new ngit-hash-null)
                    (not (string-prefix-p "refs/heads/" ref))
                    (eq (ngit--object-type repo new) 'commit))
          (ngit--die "fatal: cannot update ref '%s': trying to write non-commit object %s to branch '%s'"
                     ref new ref))
        (if (equal new ngit-hash-null)
            (push (list ref old) deletes)
          (push (list ref new old (or (getenv "GIT_REFLOG_ACTION") "push")) updates))))
    (ngit-tr--atomic-fetch-refs repo (nreverse updates) (nreverse deletes) commands)))

(defun ngit-receive--hook-input (commands)
  (mapconcat (lambda (cmd) (concat (mapconcat #'identity cmd " ") "\n")) commands ""))

(defun ngit-receive--hook-env ()
  '("GIT_DIR=." "GIT_PREFIX"))

(defun ngit-receive--hook (repo name args input &optional env)
  (let ((ngit-hook-working-directory (ngit-repo-gitdir repo)))
    (ngit-hook-run repo name args input
                   (append (ngit-receive--hook-env) ngit-receive--push-cert-env env))))

(defun ngit-receive--transaction (repo commands &optional atomic)
  (condition-case err
      (let ((new-shallow
             (when ngit-receive--shallow-by-ref
               (apply #'append
                      (mapcar (lambda (command)
                                (cdr (assoc (nth 2 command) ngit-receive--shallow-by-ref)))
                              commands)))))
        (if (null new-shallow)
            (ngit-receive--publish repo commands)
          (let* ((before (ngit-shallow-oids repo))
                 (after (delete-dups (append before new-shallow nil)))
                 (lock (ngit-repo-lock repo (ngit-shallow-file repo))))
            (unwind-protect
                (progn
                  (unless (equal before (ngit-shallow-read repo))
                    (ngit--die "fatal: shallow file changed during push"))
                  (ngit-receive--publish repo commands)
                  (ngit-commit-lock lock (concat (mapconcat #'identity (sort after #'string<) "\n") "\n"))
                  (setq lock nil)
                  (ngit-shallow-forget repo))
              (when lock (ngit-unlock lock)))))
        nil)
    (error
     (ngit-receive--diagnose (if (eq (car err) 'ngit-fatal) (cadr err)
                              (error-message-string err)))
     (if atomic "atomic transaction failed" "failed to update ref"))))

(defun ngit-receive--apply-commands (repo commands rules non-fast-forwards atomic)
  (let ((ngit--pack-order nil) reasons failed)
    (dolist (command commands)
      (let ((reason
             (unless (and atomic failed)
               (or (and (assoc (nth 2 command) ngit-receive--blocked-shallow)
                        "shallow update not allowed")
                   (ngit-receive--refusal repo command rules non-fast-forwards)
                   (ngit-receive--update repo command)
                   (unless atomic
                     (ngit-receive--transaction repo (list command)))))))
        (when reason (setq failed t))
        (push reason reasons)))
    (setq reasons (nreverse reasons))
    (cond
     ((not atomic) reasons)
     (failed (mapcar (lambda (reason) (or reason "atomic push failure")) reasons))
     (t (let ((failure (ngit-receive--transaction repo commands t)))
          (mapcar (lambda (_reason) failure) reasons))))))

(defun ngit-receive--apply (repo commands caps rules options input-fd)
  (let* ((ngit-receive--shallow-by-ref nil)
         (ngit-receive--blocked-shallow nil)
         (objects (file-name-as-directory (ngit--objects-dir repo)))
         (quarantine (make-temp-file (expand-file-name "tmp_objdir-incoming-" objects) t))
         (ngit-ref-hook-env (ngit-receive--hook-env))
         (env (list (format "GIT_PUSH_OPTION_COUNT=%d" (length options))))
         (alternate (getenv "GIT_ALTERNATE_OBJECT_DIRECTORIES"))
         (quarantine-env
          (list (concat "GIT_OBJECT_DIRECTORY=" quarantine)
                (concat "GIT_QUARANTINE_PATH=" quarantine)
                (concat "GIT_ALTERNATE_OBJECT_DIRECTORIES=" (directory-file-name objects)
                        (when alternate (concat ":" alternate)))))
         (atomic (member "atomic" caps))
         (ngit-ref-hook-cwd (ngit-repo-gitdir repo))
         (ngit-receive--pack-keeps nil)
         non-fast-forwards reasons unpack)
    (cl-loop for option in options for i from 0
             do (push (format "GIT_PUSH_OPTION_%d=%s" i option) env))
    (unwind-protect
        (progn
          (let ((info (expand-file-name "info/" quarantine)))
            (ngit-make-directory info t)
            (ngit-write-file (expand-file-name "alternates" info)
                             (concat (directory-file-name objects) "\n")))
          (setq unpack
                (condition-case err
                    (progn
                      (setq non-fast-forwards (ngit-receive--stage repo commands quarantine rules input-fd))
                      "ok")
                  (ngit-receive-early-eof "eof before pack header was fully read")
                  (ngit-receive-oversized-pack
                   (let* ((count (nth 1 err))
                          (indexed (and count (>= count (ngit-receive--unpack-limit repo)))))
                     (ngit-receive--output
                      (concat "fatal: pack exceeds maximum allowed size"
                              (when indexed (format " (%s)" (ngit-pack--format-bytes (nth 2 err))))
                              "\n"))
                     (if indexed "index-pack abnormal exit" "unpack-objects abnormal exit")))
                  (error
                   (ngit-native-write-stderr (concat (error-message-string err) "\n"))
                   "object verification failed")))
          (when (and ngit-receive--shallow-by-ref
                     (not (ngit-config-bool repo "receive.shallowUpdate" nil)))
            (setq ngit-receive--blocked-shallow ngit-receive--shallow-by-ref
                  ngit-receive--shallow-by-ref nil))
          (setq reasons
                (cond
                 ((not (equal unpack "ok"))
                  (mapcar (lambda (_) "unpacker error") commands))
                 ((and ngit-receive--blocked-shallow
                       (or atomic (seq-every-p
                                   (lambda (command) (assoc (nth 2 command) ngit-receive--blocked-shallow))
                                   commands)))
                  (mapcar (lambda (command)
                            (if (assoc (nth 2 command) ngit-receive--blocked-shallow)
                                "shallow update not allowed" "atomic push failure"))
                          commands))
                 ((/= 0 (ngit-receive--hook repo "pre-receive" nil
                                            (ngit-receive--hook-input commands)
                                            (append env quarantine-env)))
                  (mapcar (lambda (_) "pre-receive hook declined") commands))
                 ((condition-case err
                      (progn (ngit-receive--migrate repo quarantine objects) nil)
                    (error
                     (ngit-native-write-stderr (concat (error-message-string err) "\n"))
                     t))
                  (mapcar (lambda (_) "unable to migrate objects to permanent storage") commands))
                 (t
                  (aset repo 3 nil)
                  (ngit-receive--apply-commands repo commands rules non-fast-forwards atomic))))
          (list unpack reasons env))
      (dolist (keep ngit-receive--pack-keeps) (ngit-unlock keep))
      (delete-directory quarantine t))))

(defun ngit-receive--checked-out (repo ref)
  (let* ((common (ngit-repo-commondir repo))
         (root (expand-file-name "worktrees" common))
         (target (concat "ref: " ref))
         (self (ngit-repo-gitdir repo)))
    (cond
     ((and (ngit-repo-toplevel repo) (equal (ngit-read-ref repo "HEAD") target)) repo)
     ((and (not (equal self common)) (not (ngit-config-bool repo "core.bare" nil))
           (file-readable-p (expand-file-name "HEAD" common))
           (equal (string-trim-right (ngit--read-file (expand-file-name "HEAD" common))) target))
      (ngit--make-repo common (file-name-directory (directory-file-name common))))
     ((file-directory-p root)
      (seq-some (lambda (dir)
                  (let ((head (expand-file-name "HEAD" dir))
                        (gitdir (expand-file-name "gitdir" dir)))
                    (when (and (file-readable-p head) (file-readable-p gitdir)
                               (equal (string-trim-right (ngit--read-file head)) target))
                      (ngit--make-repo
                       (file-name-as-directory dir)
                       (file-name-directory (string-trim-right (ngit--read-file gitdir)))))))
                (directory-files root t "\\`[^.]"))))))

(defun ngit-receive--deny-action (repo key)
  (let ((value (ngit-config-get repo key)))
    (cond
     ((member (and (stringp value) (downcase value)) '("warn" "ignore" "refuse" "updateinstead"))
      (intern (downcase value)))
     ((ngit-config-bool repo key t) 'refuse)
     (t 'ignore))))

(defvar ngit-receive--missing nil
  "Deletions of refs that did not exist; the post hooks do not see them.")

(defun ngit-receive--update (repo cmd)
  (pcase-let* ((`(,old ,new ,ref) cmd)
               (worktree (ngit-receive--checked-out repo ref)))
    (cond
     ((/= 0 (ngit-receive--hook repo "update" (list ref old new) nil))
      (ngit-receive--diagnose (concat "hook declined to update " ref))
      "hook declined")
     ((and worktree (not (equal new ngit-hash-null))
           (eq (ngit-receive--deny-action repo "receive.denyCurrentBranch") 'updateinstead))
      (aset worktree 4 nil)
      (if (equal old (or (ngit-resolve-ref worktree ref) ngit-hash-null))
          (ngit-receive--deploy worktree old new)
        "failed to update ref"))
     ((and (equal new ngit-hash-null)
           (or (equal old ngit-hash-null) (not (ngit-object-exists-p repo (ngit-unhex old)))))
      (if (ngit-resolve-ref repo ref)
          (ngit-receive--output "warning: allowing deletion of corrupt ref\n")
        (ngit-receive--output "warning: deleting a non-existent ref\n")
        (push cmd ngit-receive--missing))
      nil))))

(defun ngit-receive--deploy (repo old new)
  (let* ((top (ngit-repo-toplevel repo))
         (default-directory top)
         (ngit-hook-working-directory (ngit-repo-gitdir repo)))
    (if (ngit-hook-exists-p repo "push-to-checkout")
        (unless (= 0 (ngit-hook-run repo "push-to-checkout" (list new) nil
                                    (list (concat "GIT_DIR=" (directory-file-name (ngit-repo-gitdir repo)))
                                          (concat "GIT_WORK_TREE=" top))))
          "push-to-checkout hook declined")
      (require 'ngit-reset)
      (require 'ngit-checkout)
      (condition-case err
          (let* ((index (ngit-read-index repo))
                 (old-tree (unless (equal old ngit-hash-null)
                             (ngit-unhex (ngit-peel repo old 'tree))))
                 (new-tree (ngit-unhex (ngit-peel repo new 'tree))))
            (ngit-wt-setup top)
            (cond
             ((seq-some (lambda (entry)
                          (and (= (aref entry 3) 0)
                               (not (ngit--checkout-content-clean-p repo index entry))))
                        (aref index 0))
              "Working directory has unstaged changes")
             ((or (seq-some (lambda (entry) (or (/= (aref entry 3) 0) (memq 'ita (aref entry 5))))
                            (aref index 0))
                  (ngit-diff-tree-index repo old-tree))
              "Working directory has staged changes")
             (t
              (ngit--reset-preserving repo new-tree old-tree new nil)
              nil)))
        (error
         (ngit-native-write-stderr (concat (error-message-string err) "\n"))
         "Could not update working tree to new HEAD")))))

(defun ngit-receive--proc-matches (repo old new ref)
  (let ((action (cond ((equal old ngit-hash-null) ?a)
                      ((equal new ngit-hash-null) ?d)
                      (t ?m))))
    (seq-some (lambda (rule)
                (let* ((colon (string-search ":" rule))
                       (flags (and colon (substring rule 0 colon)))
                       (prefix (string-trim-right (if colon (substring rule (1+ colon)) rule) "/+"))
                       (match (or (equal prefix ref) (string-prefix-p (concat prefix "/") ref))))
                  (and (or (null flags)
                           (string-search (char-to-string action) flags))
                       (if (and flags (string-search "!" flags)) (not match) match))))
              (ngit-config-get-all repo "receive.procReceiveRefs"))))

(defun ngit-receive--refusal (repo command rules non-fast-forwards)
  (pcase-let* ((`(,old ,new ,ref) command)
               (delete (equal new ngit-hash-null))
               (worktree (ngit-receive--checked-out repo ref)))
    (cond
     ((ngit-receive--hidden-p ref rules)
      (if delete "deny deleting a hidden ref" "deny updating a hidden ref"))
     ((ngit-receive--proc-matches repo old new ref) "proc-receive is unsupported")
     ((and worktree (eq (ngit-receive--deny-action repo "receive.denyCurrentBranch") 'refuse))
      "branch is currently checked out")
     ((and (not delete) (not (ngit-object-exists-p repo (ngit-unhex new))))
      "bad pack")
     ((and delete (string-prefix-p "refs/heads/" ref)
           (ngit-config-bool repo "receive.denyDeletes" nil))
      (ngit-receive--diagnose (format "denying ref deletion for %s" ref))
      "deletion prohibited")
     ((and delete (or worktree (equal (ngit-read-ref repo "HEAD") (concat "ref: " ref)))
           (memq (ngit-receive--deny-action repo "receive.denyDeleteCurrent") '(refuse updateinstead)))
      (ngit-receive--refuse-current-deletion repo ref)
      "deletion of the current branch prohibited")
     ((member ref non-fast-forwards)
      (ngit-receive--diagnose (format "denying non-fast-forward %s (you should pull first)" ref))
      "non-fast-forward")
     (t
      (when (and worktree (eq (ngit-receive--deny-action repo "receive.denyCurrentBranch") 'warn))
        (ngit-native-write-stderr "warning: updating the current branch\n"))
      (when (and delete (or worktree (equal (ngit-read-ref repo "HEAD") (concat "ref: " ref)))
                 (eq (ngit-receive--deny-action repo "receive.denyDeleteCurrent") 'warn))
        (ngit-receive--output "warning: deleting the current branch\n"))
      nil))))

(defun ngit-receive--report (conn caps commands unpack reasons)
  (let ((sideband (member "side-band-64k" caps)))
    (cl-labels ((send (data)
                  (ngit-transport-write conn
                                        (if sideband (ngit-tr--pkt (concat "\1" data)) data))))
      (when (or (member "report-status" caps) (member "report-status-v2" caps))
        (send (ngit-tr--pkt (concat "unpack " unpack "\n")))
        (cl-mapc (lambda (command reason)
                   (send (ngit-tr--pkt (if reason
                                          (format "ng %s %s\n" (nth 2 command) reason)
                                        (format "ok %s\n" (nth 2 command))))))
                 commands reasons)
        (send "0000")))))

(defun ngit-receive--nonce-hmac (key text)
  "Return a lowercase SHA-1 HMAC for TEXT with KEY."
  (let* ((key-bytes (string-as-unibyte (encode-coding-string key 'utf-8)))
         (key-bytes (if (> (length key-bytes) 64)
                        (string-as-unibyte (secure-hash 'sha1 key-bytes nil nil t))
                      key-bytes))
         (inner-pad (make-string 64 0)) (outer-pad (make-string 64 0))
         (message (string-as-unibyte (encode-coding-string text 'utf-8))))
    (dotimes (i 64)
      (let ((byte (if (< i (length key-bytes)) (aref key-bytes i) 0)))
        (aset inner-pad i (logxor byte #x36))
        (aset outer-pad i (logxor byte #x5c))))
    (secure-hash 'sha1
                 (concat outer-pad
                         (string-as-unibyte
                          (secure-hash 'sha1 (concat inner-pad message) nil nil t))))))

(defun ngit-receive--push-cert-nonce (seed path &optional stamp)
  "Return the nonce for repository PATH in second STAMP, using SEED."
  (let ((stamp (or stamp (number-to-string (floor (float-time))))))
    (concat stamp "-" (ngit-receive--nonce-hmac (concat path ":" stamp) seed))))

(defun ngit-receive--nonce-env (repo nonce received seed path)
  "Return push-certificate nonce variables for NONCE and RECEIVED.
SEED and PATH are supplied for a stateless RPC request."
  (let* ((received-stamp (and seed received
                              (string-match "\\`\\([0-9]+\\)-[0-9a-f]+\\'" received)
                              (match-string 1 received)))
         (status
          (cond ((not received) "MISSING")
                ((not nonce) "UNSOLICITED")
                ((equal received nonce) "OK")
                ((and received-stamp
                      (equal received (ngit-receive--push-cert-nonce seed path received-stamp)))
                 "SLOP")
                (t "BAD")))
         (slop (and (equal status "SLOP")
                    (- (string-to-number nonce) (string-to-number received-stamp))))
         (limit (and slop (ngit-config-int repo "receive.certNonceSlop" 0))))
    (when (and limit (> limit 0) (<= (abs slop) limit))
      (setq status "OK" nonce received slop nil))
    (append (list (concat "GIT_PUSH_CERT_NONCE=" (or nonce ""))
                  (concat "GIT_PUSH_CERT_NONCE_STATUS=" status))
            (and slop (list (format "GIT_PUSH_CERT_NONCE_SLOP=%d" slop))))))

(defconst ngit-receive--usage
  "usage: git receive-pack <git-dir>\n\n    -q, --[no-]quiet      quiet\n\n")

(defun ngit-receive--options (args)
  "Return (PATH STATELESS ADVERTISE) parsed from receive-pack ARGS."
  (let ((stateless nil) (advertise nil) paths)
    (while args
      (let* ((arg (pop args))
             (negated (string-prefix-p "--no-" arg))
             (option (if negated (concat "--" (substring arg 5)) arg)))
        (cond
         ((equal arg "-h")
          (ngit--emit ngit-receive--usage)
          (ngit--die-with 129 ""))
         ((equal arg "--") (setq paths (append (nreverse paths) args) args nil))
         ((or (equal arg "-q") (and (> (length option) 2) (string-prefix-p option "--quiet"))))
         ((and (> (length option) 2)
               (or (string-prefix-p option "--advertise-refs")
                   (string-prefix-p option "--http-backend-info-refs")))
          (setq advertise (not negated)))
         ((and (> (length option) 2) (string-prefix-p option "--stateless-rpc"))
          (setq stateless (not negated)))
         ((string-prefix-p "--" arg)
          (ngit--die-with 129 "error: unknown option `%s'\n%s" (substring arg 2)
                          (string-remove-suffix "\n" ngit-receive--usage)))
         ((and (> (length arg) 1) (string-prefix-p "-" arg))
          (ngit--die-with 129 "error: unknown switch `%s'\n%s" (substring arg 1 2)
                          (string-remove-suffix "\n" ngit-receive--usage)))
         (t (push arg paths)))))
    (unless (= (length paths) 1)
      (ngit--die-with 129 "fatal: %s\n\n%s"
                      (if paths "too many arguments" "you must specify a directory")
                      (concat (string-remove-suffix "\n" ngit-receive--usage)
                              "    --[no-]advertise-refs ...\n"
                              "                          alias of --http-backend-info-refs\n")))
    (list (car paths) stateless advertise)))

(defun ngit-receive-pack (args &optional http-mode input-fd opened-repo)
  "Serve receive-pack on standard input and output.
HTTP-MODE is `advertise' or `rpc' for an HTTP front end.  INPUT-FD and
OPENED-REPO replace standard input and the repository named by ARGS.
Verify incoming objects before publishing reference transactions."
  (require 'ngit-pack-server)
  (let* ((options (ngit-receive--options args))
         (path (car options)))
    (ngit-receive-pack--serve
     (or opened-repo (ngit-pack-server-repo path))
     (or http-mode (cond ((nth 2 options) 'advertise) ((nth 1 options) 'rpc)))
     input-fd path)))

(defun ngit-receive-pack--serve (repo &optional http-mode input-fd path)
  "Serve receive-pack for the already opened REPO.
HTTP-MODE and INPUT-FD are those of `ngit-receive-pack'.  PATH names the
repository in the nonce of a push certificate."
  (let* ((path (or path (directory-file-name (ngit-repo-gitdir repo))))
         (nonce-seed (ngit-config-get repo "receive.certNonceSeed"))
         (nonce (and nonce-seed (not (string-empty-p nonce-seed))
                     (ngit-receive--push-cert-nonce nonce-seed path)))
         (rules (reverse (delq nil (mapcar (lambda (entry)
                                           (and (member (car entry)
                                                        '("transfer.hiderefs" "receive.hiderefs"))
                                                (let ((value (cdr entry)))
                                                  (unless (stringp value)
                                                    (ngit--die "fatal: hideRefs requires a value"))
                                                  (string-trim-right value "/+"))))
                                         (ngit-config-entries repo)))))
         (capabilities (list "report-status" "report-status-v2" "delete-refs" "ofs-delta"
                         "side-band-64k" (concat "object-format=" ngit-hash-name)
                         "agent=git/ngit"))
         (conn (vector ngit-transport--tag nil 1 (or input-fd 0) nil nil)))
    (when http-mode
      (setq capabilities (list "report-status" "report-status-v2" "delete-refs" "side-band-64k" "quiet")))
    (when (ngit-config-bool repo "receive.advertiseAtomic" t)
      (setq capabilities (append capabilities '("atomic"))))
    (when http-mode (setq capabilities (append capabilities '("ofs-delta"))))
    (when nonce (setq capabilities (append capabilities (list (concat "push-cert=" nonce)))))
    (when (ngit-config-bool repo "receive.advertisePushOptions" nil)
      (setq capabilities (append capabilities '("push-options"))))
    (when http-mode
      (setq capabilities (append capabilities (list (concat "object-format=" ngit-hash-name)
                                                    "agent=git/2.47.3"))))
    (unless (eq http-mode 'rpc)
      (condition-case err
          (progn
            (when (and (eq http-mode 'advertise)
                       (member "version=1" (split-string (or (getenv "GIT_PROTOCOL") "") ":" t)))
              (ngit-transport-write conn (ngit-tr--pkt "version 1\n")))
            (ngit-receive--advertise conn repo rules capabilities))
        (error (if (ngit-pack-server-hangup-p err) (kill-emacs 141)
                 (signal (car err) (cdr err))))))
    (pcase-let ((`(,caps ,commands ,ngit-receive--incoming-shallow ,certificate)
                 (unless (eq http-mode 'advertise)
                                       (ngit-receive--commands repo conn nonce (and (eq http-mode 'rpc) nonce-seed) path))))
      (when commands
        (when (and (member "atomic" caps) (not (member "atomic" capabilities)))
          (ngit--die "fatal: atomic push was not advertised"))
        (dolist (cap caps)
          (when (and (string-prefix-p "object-format=" cap)
                     (not (equal cap (concat "object-format=" ngit-hash-name))))
            (ngit--die "fatal: unsupported push object format")))
        (let* ((ngit-receive--sideband-conn (when (member "side-band-64k" caps) conn))
               (ngit-hook-output-function (when ngit-receive--sideband-conn #'ngit-receive--output))
               options)
          (when (member "push-options" caps)
            (unless (member "push-options" capabilities)
              (ngit--die "fatal: push options were not advertised"))
            (setq options (ngit-receive--read-lines conn t))
            (dolist (option options)
              (when (or (string-search "\0" option) (string-search "\n" option))
                (ngit--die "fatal: invalid push option"))))
          (when (and certificate (not (equal options (plist-get certificate :options))))
            (ngit--die "fatal: push options in certificate do not match push options"))
          (pcase-let ((`(,unpack ,reasons ,env)
                       (ngit-receive--apply repo commands caps rules options (aref conn 3))))
            (ngit-receive--report conn caps commands unpack reasons)
            (let (accepted)
              (cl-mapc (lambda (cmd reason)
                         (unless (or reason (memq cmd ngit-receive--missing))
                           (push cmd accepted)))
                       commands reasons)
              (when accepted
                (setq accepted (nreverse accepted))
                (ngit-receive--hook repo "post-receive" nil
                                    (ngit-receive--hook-input accepted) env)
                (ngit-receive--hook repo "post-update" (mapcar (lambda (cmd) (nth 2 cmd)) accepted)
                                    nil))
              (when (member "side-band-64k" caps)
                (ngit-transport-write conn "0000")))))))
    0))

(provide 'ngit-receive-pack)
;;; ngit-receive-pack.el ends here
