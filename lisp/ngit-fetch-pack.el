;;; ngit-fetch-pack.el --- fetch-pack command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport)

(defvar ngit-fetch-pack--quiet nil)
(defvar ngit-fetch-pack--check-connected nil)
(defvar ngit-fetch-pack--connectivity-ok nil)

(defun ngit-fetch-pack--usage ()
  (ngit--die-with 129 "usage: git fetch-pack [--all] [--stdin] [--quiet | -q] [--keep | -k] [--thin] [--include-tag] [--upload-pack=<git-upload-pack>] [--depth=<n>] [--no-progress] [--diag-url] [-v] [<host>:]<directory> [<refs>...]"))

(defun ngit-fetch-pack--index-progress (records count)
  "Report indexing the COUNT received objects and resolving deltas in RECORDS."
  (when count (ngit-tr--progress-meter "Receiving objects" count #'ngit-native-write-stderr))
  (ngit-tr--progress-meter
   "Resolving deltas"
   (seq-count (lambda (record) (memq (aref record 2) '(ofs-delta ref-delta))) records)
   #'ngit-native-write-stderr t))

(defun ngit-fetch-pack--self-contained-p (repo path)
  "Return non-nil if the received pack at PATH contains its own object links."
  (condition-case nil
      (let* ((ngit-pack--thin-bases nil)
             (records (ngit-pack--scan path nil repo))
             (oids (make-hash-table :test 'equal)))
        (dolist (record records) (puthash (ngit-hex (aref record 8)) t oids))
        (seq-every-p
         (lambda (record)
           (let ((shallow (member (ngit-hex (aref record 8)) ngit-tr--shallow-oids)))
             (seq-every-p
              (lambda (edge) (or (gethash (cdr edge) oids) (and shallow (eq (car edge) 'commit))))
              (ngit-object-links (cons (aref record 6) (aref record 7))))))
         records))
    (error nil)))

(defun ngit-fetch-pack--install (repo path check)
  "Unpack small transfers into REPO or retain the received pack at PATH."
  (let* ((limit (ngit-tr--unpack-limit repo))
         (count (and (or (not ngit-tr--keep-received-pack) (eq ngit-tr--fetch-progress t))
                     (ngit-tr--pack-count path))))
    (if (and count (not ngit-tr--keep-received-pack) (or (zerop limit) (< count limit))
             (not ngit-tr--filter))
        (ngit-tr--unpack-received repo path)
      (let ((ngit-tr--keep-received-pack (or ngit-tr--keep-received-pack
                                           (ngit-tr--pack-keep-message)))
            (ngit-transport-index--observe
             (and (eq ngit-tr--fetch-progress t) (not ngit-fetch-pack--quiet)
                  (lambda (records) (ngit-fetch-pack--index-progress records count)))))
        (when ngit-fetch-pack--check-connected
          (setq ngit-fetch-pack--connectivity-ok (ngit-fetch-pack--self-contained-p repo path)))
        (ngit-tr--install-pack repo path check)))))

(defun ngit-fetch-pack--diag-decode (url)
  "Decode the nonzero percent escapes in URL for display."
  (replace-regexp-in-string
   "%[[:xdigit:]][[:xdigit:]]"
   (lambda (escape)
     (let ((byte (string-to-number (substring escape 1) 16)))
       (if (zerop byte) escape (unibyte-string byte))))
   (ngit-refname-bytes url) t t))

(defun ngit-fetch-pack--diag-url (url)
  "Print the transport components of URL without making a connection."
  (let ((scheme (string-search "://" url)) (protocol "file") (host "") (path url) port)
    (cond
     (scheme
      (setq protocol (substring url 0 scheme))
      (unless (member protocol '("file" "git" "ssh"))
        (ngit--die "fatal: protocol '%s' is not supported" protocol))
      (let* ((rest (ngit-fetch-pack--diag-decode (substring url (+ scheme 3))))
             (slash (string-search "/" rest)))
        (unless slash
          (ngit--die "fatal: no path specified; see 'git help pull' for valid url syntax"))
        (setq host (substring rest 0 slash)
              path (substring rest (if (and (not (equal protocol "file"))
                                             (string-prefix-p "/~" (substring rest slash)))
                                        (1+ slash) slash)))))
     ((and (not (ngit-windows-p))
           (string-match "\\`\\([^/]+?\\):\\(.*\\)\\'" url))
      (let ((authority (match-string 1 url)))
        (setq protocol "ssh" path (match-string 2 url))
        (when (string-match "\\[[^]]*\\]" url)
          (let* ((start (match-beginning 0))
                 (end (match-end 0)))
            (when (and (< start (length authority)) (< end (length url))
                       (= (aref url end) ?:))
              (setq authority (substring url 0 end)
                    path (substring url (1+ end))))))
        (setq host authority)))
     ((string-empty-p url)
      (ngit--die "fatal: no path specified; see 'git help pull' for valid url syntax")))
    (when (equal protocol "ssh")
      (let* ((at (cl-position ?@ host :from-end t))
             (start (if at (1+ at) 0))
             (close (and (< start (length host)) (= (aref host start) ?\[)
                         (string-search "]" host start)))
             (colon (if close (string-search ":" host close)
                      (and scheme (cl-position ?: host :from-end t))))
             (value (and colon (substring host (1+ colon)))))
        (when (and value (string-match-p "\\`[0-9]+\\'" value)
                   (<= (string-to-number value) 65535))
          (setq port value))
        (cond
         (close (setq host (concat (substring host 0 start)
                                   (substring host (1+ start) close))))
         ((or port (equal value "")) (setq host (substring host 0 colon))))))
    (ngit--emit "Diag: url=" (ngit-refname-bytes url) "\nDiag: protocol=" protocol "\n"
                (if (equal protocol "ssh") "Diag: userandhost=" "Diag: hostandport=") host "\n")
    (when (equal protocol "ssh") (ngit--emit "Diag: port=" (or port "NONE") "\n"))
    (ngit--emit "Diag: path=" path "\n")
    0))

(defun ngit-fetch-pack--trace-caps (adv)
  (unless (= (nth 2 adv) 2)
    (let* ((caps (ngit-tr--capabilities (nth 1 adv)))
           (agent (cdr (assoc "agent" caps))))
      (when agent
        (ngit-native-write-stderr (format "Server version is %s\n" agent)))
      (dolist (cap (list "shallow" "multi_ack_detailed" "multi_ack"
                         "side-band-64k" "side-band" "thin-pack" "no-progress"
                         "include-tag" "ofs-delta" "deepen-since" "deepen-not"
                         "deepen-relative" "filter"))
        (when (and (assoc cap caps)
                   (not (and (equal cap "multi_ack") (assoc "multi_ack_detailed" caps)))
                   (not (and (equal cap "side-band") (assoc "side-band-64k" caps))))
          (ngit-native-write-stderr (format "Server supports %s\n" cap)))))))

(defun ngit-fetch-pack--trace (refs event &rest args)
  (pcase event
    ('complete (ngit-native-write-stderr (format "Marking %s as complete\n" (car args))))
    ('wants
     (dolist (ref refs)
       (ngit-native-write-stderr
        (format "%s %s (%s)\n" (if (member (cadr ref) (car args)) "want" "already have")
                (cadr ref) (car ref)))))
    ('have (ngit-native-write-stderr (format "have %s\n" (car args))))
    ('done (ngit-native-write-stderr "done\n"))
    ('ack
     (ngit-native-write-stderr
      (format "got ack (%d) %s\n" (cdr (assq (car args) '((ack . 1) (continue . 2)
                                                          (common . 3) (ready . 4))))
              (cadr args))))))

(defun ngit-cmd-fetch-pack (repo args)
  "Fetch objects and print requested refs using the options in ARGS."
  (let (remote refs all stdin no-progress keep diagnostic
        (ngit-neg--algorithm (ngit-neg-algorithm repo))
        (ngit-tr--fetch-pack-rpc nil)
        (ngit-tr--agent (or (getenv "GIT_USER_AGENT") ngit-tr--agent))
        (ngit-fetch-pack--quiet nil)
        (ngit-fetch-pack--check-connected nil)
        (ngit-fetch-pack--connectivity-ok nil)
        (ngit-tr--clone nil)
        (ngit-tr--upload-program nil)
        (ngit-tr--transport-verbose nil)
        (ngit-tr--include-tag nil)
        (ngit-tr--fetch-progress nil)
        (ngit-tr--thin-pack nil)
        (ngit-tr--keep-received-pack nil)
        (ngit-tr--receive-pack-installer #'ngit-fetch-pack--install)
        (ngit-tr--kept-pack nil)
        (ngit-tr--depth nil)
        (ngit-tr--depth-relative nil)
        (ngit-tr--shallow-since nil)
        (ngit-tr--shallow-exclude nil)
        (ngit-tr--server-options nil)
        (ngit-tr--filter nil)
        (ngit-tr--update-shallow nil))
    (while (and args (null remote))
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help")) (ngit-fetch-pack--usage))
         ((equal arg "--all") (setq all t))
         ((equal arg "--stdin") (setq stdin t))
         ((equal arg "--stateless-rpc") (setq ngit-tr--fetch-pack-rpc t))
         ((equal arg "--diag-url") (setq diagnostic t))
         ((member arg '("-q" "--quiet")) (setq ngit-fetch-pack--quiet t))
         ((equal arg "-v") (setq ngit-tr--transport-verbose t))
         ((member arg '("-k" "--keep")) (setq keep t))
         ((equal arg "--thin") (setq ngit-tr--thin-pack t))
         ((equal arg "--include-tag") (setq ngit-tr--include-tag t))
         ((equal arg "--update-shallow") (setq ngit-tr--update-shallow t))
         ((equal arg "--no-progress") (setq no-progress t))
         ((equal arg "--cloning") (setq ngit-tr--clone t))
         ((equal arg "--lock-pack"))
         ((equal arg "--check-self-contained-and-connected")
          (setq ngit-fetch-pack--check-connected t))
         ((equal arg "--deepen-relative") (setq ngit-tr--depth-relative t))
         ((string-prefix-p "--depth=" arg)
          (let* ((text (substring arg 8))
                 (depth (if (string-match "\\`[ \t]*\\([+-]?[0-9]+\\)" text)
                            (string-to-number (match-string 1 text))
                          0)))
            (setq ngit-tr--depth (and (> depth 0) depth))))
         ((or (string-prefix-p "--shallow-since=" arg) (string-prefix-p "--shallow-exclude=" arg))
          (setq args (ngit-tr--shallow-option repo "fetch-pack" arg args)))
         ((equal arg "--no-filter") (setq ngit-tr--filter nil))
         ((string-prefix-p "--filter=" arg)
          (require 'ngit-filter-spec)
          (setq ngit-tr--filter (ngit-filter-spec-add ngit-tr--filter (substring arg 9))))
         ((string-prefix-p "--upload-pack=" arg)
          (setq ngit-tr--upload-program (substring arg 14)))
         ((string-prefix-p "-" arg) (ngit-fetch-pack--usage))
         (t (setq remote arg)))))
    (unless remote (ngit-fetch-pack--usage))
    (when (and (string-empty-p remote) (not diagnostic) (not ngit-tr--fetch-pack-rpc))
      (ngit--die "fatal: no path specified; see 'git help pull' for valid url syntax"))
    (if (and diagnostic (not ngit-tr--fetch-pack-rpc))
        (ngit-fetch-pack--diag-url remote)
      (when keep (setq ngit-tr--keep-received-pack (ngit-tr--pack-keep-message)))
      (let* ((rpc (and ngit-tr--fetch-pack-rpc (vector 'ngit-transport 0 1 0 nil nil nil nil nil nil)))
             (names (when stdin (if rpc (ngit-tr--lines rpc) (ngit-tr--stdin-ref-lines))))
             (url (unless rpc (ngit-tr--url repo remote)))
             (conn (or rpc
                       (let ((ngit-tr--upload-program
                              (or ngit-tr--upload-program
                                  (ngit-config-get repo (concat "remote." remote ".uploadpack")))))
                         (ngit-tr--open-upload repo url)))))
        (setq refs (mapcar #'ngit-refname-bytes (append args names))
              ngit-tr--server-options (nreverse ngit-tr--server-options)
              ngit-tr--fetch-progress (if no-progress 'no t))
        (when rpc (aset rpc 9 t))
        (unwind-protect
            (let* ((adv (ngit-tr--advertise conn))
                   (available (seq-filter (lambda (ref) (nth 1 ref)) (car adv)))
                   (selected (seq-filter
                              (lambda (ref)
                                (and (not (string-suffix-p "^{}" (car ref)))
                                     (or all (member (car ref) refs))))
                              available))
                   (sought (seq-remove (lambda (name) (assoc name available))
                                       (sort (delete-dups refs) #'string<)))
                   (caps (and (/= (nth 2 adv) 2) (ngit-tr--capabilities (nth 1 adv))))
                   (allow-oid (or (= (nth 2 adv) 2)
                                  (assoc "allow-tip-sha1-in-want" caps)
                                  (assoc "allow-reachable-sha1-in-want" caps)))
                   (advertised-oids (mapcar #'cadr available))
                   requested-oids missing)
              (dolist (name sought)
                (cond
                 ((not (ngit-hex-p name ngit-hash-hex))
                  (push (cons name nil) missing))
                 ((or allow-oid (member (downcase name) advertised-oids))
                  (push (list name (downcase name)) requested-oids))
                 (t (push (cons name t) missing))))
              (setq selected (append selected (nreverse requested-oids)))
              (let ((ngit-tr--fetch-pack-trace
                     (when ngit-tr--transport-verbose
                       (ngit-fetch-pack--trace-caps adv)
                       (apply-partially #'ngit-fetch-pack--trace selected))))
                (ngit-tr--receive repo conn adv (mapcar #'cadr selected)))
              (when (and rpc (/= (nth 2 adv) 2)) (ngit-transport-write conn "0000"))
              (unless (and rpc (= (nth 2 adv) 2))
                (when ngit-tr--kept-pack
                  (ngit--emit "keep\t" ngit-tr--kept-pack "\n"))
                (when ngit-fetch-pack--connectivity-ok (ngit--emit "connectivity-ok\n")))
              (dolist (failure (nreverse missing))
                (ngit-native-write-stderr
                 (if (cdr failure)
                     (format "error: Server does not allow request for unadvertised object %s\n"
                             (downcase (car failure)))
                   (format "error: no such remote ref %s\n"
                           (replace-regexp-in-string "[\x01-\x08\x0b-\x1f\x7f]" "?" (car failure))))))
              (unless rpc
                (dolist (ref selected)
                  (ngit--emit (nth 1 ref) " " (car ref) "\n")))
              (if (and selected (null missing)) 0 1))
          (unless rpc
            (ngit-tr--finish-write conn)
            (ngit-tr--close conn)))))))

(provide 'ngit-fetch-pack)
;;; ngit-fetch-pack.el ends here
