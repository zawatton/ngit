;;; ngit-clone-bundle.el --- bundle files as a transport -*- lexical-binding: t; -*-

;;; Commentary:

;; transport.c's bundle transport for clone, fetch, pull and ls-remote.
;; The connection is [ngit-bundle PATH HEADER URL].

;;; Code:

(require 'ngit-bundle)
(defvar ngit-tr--depth)

(defun ngit-clone-bundle-open (path url)
  "Return a connection for the bundle file PATH named URL, or nil."
  (let ((header (ngit-bundle-header path t)))
    (and header (vector 'ngit-bundle path header url nil nil nil nil nil nil))))

(defun ngit-clone-bundle-advertise (conn)
  "Return (REFS CAPABILITIES VERSION) for the bundle connection CONN.
Git lists the refs of a bundle last first, without symrefs."
  (let (refs)
    (dolist (ref (ngit-bundle-refs (aref conn 2)))
      (push (list (car ref) (cadr ref) nil nil) refs))
    (list refs nil 2)))

(defun ngit-clone-bundle-receive (repo conn wants &optional check)
  "Unbundle CONN into REPO unless every object in WANTS is already there."
  (when ngit-tr--depth
    (ngit-native-write-stderr
     (format "warning: option \"depth\" is ignored for %s\n" (aref conn 3))))
  (if (seq-every-p (lambda (oid) (or (null oid) (ngit-object-exists-p repo (ngit-unhex oid))))
                   wants)
      (when check (funcall check repo))
    (let ((header (aref conn 2)))
      (unless (and (ngit-bundle-check-prerequisites repo header)
                   (ngit-bundle-install repo (aref conn 1) header check))
        (ngit--die-with 1 ""))
      (when (ngit-bundle-filter header)
        (let ((missing (ngit-object-missing-edge repo wants)))
          (when missing
            (ngit--die-with 1 "fatal: missing %s object '%s'\nerror: %s did not send all necessary objects\n"
                            (or (car missing) 'blob) (cdr missing) (aref conn 3))))))))

(defun ngit-clone-bundle-default-head (repo)
  "Return the branch a clone of a bundle without HEAD starts on, with git's hint."
  (let ((name (or (ngit-config-get repo "init.defaultbranch")
                  (getenv "GIT_TEST_DEFAULT_INITIAL_BRANCH_NAME"))))
    (unless (or name (not (ngit-config-bool repo "advice.defaultBranchName" t)))
      (ngit-native-write-stderr
       "hint: Using 'master' as the name for the initial branch. This default branch name\nhint: is subject to change. To configure the initial branch name to use in all\nhint: of your new repositories, which will suppress this warning, call:\nhint:\nhint: \tgit config --global init.defaultBranch <name>\nhint:\nhint: Names commonly chosen instead of 'master' are 'main', 'trunk' and\nhint: 'development'. The just-created branch can be renamed via this command:\nhint:\nhint: \tgit branch -m <name>\n"))
    (concat "refs/heads/" (or name "master"))))

(defun ngit-clone-bundle-read (repo path &optional branch)
  "Install the pack in PATH in REPO for a clone and return its advertised refs.
Without a HEAD in the bundle and no BRANCH requested, the list gets the
unborn HEAD on the default branch which git assumes."
  (let ((header (or (ngit-bundle-header path t)
                    (ngit--die "fatal: invalid bundle header")))
        refs)
    (when (ngit-bundle-filter header)
      (ngit--die "fatal: cannot clone from filtered bundle"))
    (setq refs (car (ngit-clone-bundle-advertise (vector nil path header))))
    (when (and refs (not branch) (not (assoc "HEAD" refs)))
      (setq refs (append refs (list (list "HEAD" nil (ngit-clone-bundle-default-head repo) nil)))))
    (when (seq-some (lambda (ref) (or (and (equal (car ref) "HEAD") (cadr ref)) (string-prefix-p "refs/" (car ref))))
                    refs)
      ;; The clone takes the format of the bundle, as from a server.
      (ngit-hash-use (ngit-bundle-algorithm header))
      (unless (and (ngit-bundle-check-prerequisites repo header)
                   (ngit-bundle-install repo path header))
        (ngit--die "fatal: remote transport reported error"))
      (dolist (ref refs)
        (when (string-prefix-p "refs/tags/" (car ref))
          (let ((oid (ngit-peel repo (cadr ref) nil)))
            (when (and oid (not (equal oid (cadr ref))))
              (setcar (nthcdr 3 ref) oid))))))
    refs))

(declare-function ngit-http-download "ngit-transport-http" (repo url path &optional kind))

(defun ngit-clone-bundle--download (repo uri path)
  "Fetch HTTP bundle URI into PATH, returning nil on a transfer failure."
  (condition-case nil
      (progn
        (ngit-transport-check-allowed repo (ngit-transport--protocol uri))
        (require 'ngit-transport-http)
        (ngit-http-download repo uri path)
        t)
    (error nil)))

(defun ngit-clone-bundle--bootstrap-file (repo path &optional header)
  "Import PATH and record the bundle's branch tips in REPO."
  (let ((header (or header (ngit-bundle-header path t))))
    (when (and header (equal (ngit-bundle-algorithm header) ngit-hash-name)
               (ngit-bundle-check-prerequisites repo header t)
               (ngit-bundle-install repo path header))
      (dolist (ref (ngit-bundle-refs header))
        (when (string-prefix-p "refs/heads/" (car ref))
          (let* ((name (concat "refs/bundles/" (substring (car ref) 11)))
                 (oid (cadr ref))
                 (old (ngit-resolve-ref repo name)))
            (ngit-tr--safe-ref name)
            (unless (or (equal oid old) (and old (ngit-tr--ff-p repo oid old)))
              (ngit--write-ref repo name oid old "fetch bundle")))))
      t)))

(defun ngit-clone-bundle--path (uri)
  "Resolve local bundle URI against the command's working directory."
  (cond ((string-prefix-p "file://" uri) (cadr (ngit-transport--parse-url uri)))
        ((not (string-match-p "\\`[A-Za-z][A-Za-z0-9+.-]*://" uri))
         (expand-file-name uri (or ngit--invocation-directory default-directory)))))

(defun ngit-clone-bundle--open-uri (repo uri)
  "Return the readable bundle path and whether it needs removal."
  (if (or (string-prefix-p "http://" uri) (string-prefix-p "https://" uri))
      (let ((path (make-temp-file "ngit-bundle-uri-")) ready)
        (unwind-protect
            (when (setq ready (ngit-clone-bundle--download repo uri path))
              (cons path t))
          (unless ready (ngit-delete-file path))))
    (let ((path (ngit-clone-bundle--path uri)))
      (when (and path (file-regular-p path) (file-readable-p path)) (cons path nil)))))

(defun ngit-clone-bundle--close-uri (resource)
  (when (cdr resource)
    (ngit-native-close (car resource))
    (ngit-delete-file (car resource))))

(declare-function ngit-http--redirect "ngit-transport-http" (url location))

(defun ngit-clone-bundle--relative-uri (base uri)
  "Resolve a bundle-list URI relative to BASE."
  (cond
   ((string-match-p "\\`[A-Za-z][A-Za-z0-9+.-]*://" uri) uri)
   ((or (string-prefix-p "http://" base) (string-prefix-p "https://" base))
    (require 'ngit-transport-http)
    (ngit-http--redirect base uri))
   (t (expand-file-name uri (file-name-directory (ngit-clone-bundle--path base))))))

(defun ngit-clone-bundle--open-child (repo base uri)
  "Open a bundle-list entry without granting a remote list local file access."
  (let ((resolved (ngit-clone-bundle--relative-uri base uri)))
    (if (and (or (string-prefix-p "http://" base) (string-prefix-p "https://" base))
             (ngit-clone-bundle--path resolved))
        (let ((process-environment (copy-sequence process-environment)))
          (setenv "GIT_PROTOCOL_FROM_USER" "0")
          (condition-case nil
              (progn
                (ngit-transport-check-allowed repo "file")
                (ngit-clone-bundle--open-uri repo resolved))
            (ngit-fatal nil)))
      (ngit-clone-bundle--open-uri repo resolved))))

(defun ngit-clone-bundle--bootstrap-list (repo uri path &optional since)
  "Import the bundles listed in PATH and resolve their URIs against URI.
When SINCE is set, skip entries already covered by that creation token."
  (let* ((config (condition-case nil (ngit--config-parse (ngit--read-file path)) (error nil)))
         (mode (cdr (assoc "bundle.mode" config)))
         (token (equal (cdr (assoc "bundle.heuristic" config)) "creationToken"))
         entries)
    (when (and (equal (cdr (assoc "bundle.version" config)) "1") (member mode '("all" "any")))
      (dolist (entry config)
        (let ((key (car entry)))
          (when (and (string-prefix-p "bundle." key) (string-suffix-p ".uri" key) (stringp (cdr entry)))
            (let* ((prefix (substring key 0 -4))
                   (creation (cdr (assoc (concat prefix ".creationtoken") config))))
              (push (cons (if (stringp creation) (string-to-number creation) 0) (cdr entry))
                    entries)))))
      (setq entries (nreverse entries))
      (when token
        (when since
          (setq entries (seq-filter (lambda (entry) (> (car entry) since)) entries)))
        (setq entries (sort entries (lambda (left right) (< (car left) (car right))))))
      (cond
       ((and token since (null entries)) t)
       ((equal mode "any")
          (seq-some (lambda (entry)
                      (let ((resource (ngit-clone-bundle--open-child repo uri (cdr entry))))
                        (when resource
                          (unwind-protect
                              (ngit-clone-bundle--bootstrap-file repo (car resource))
                            (ngit-clone-bundle--close-uri resource)))))
                    entries))
       (t
        (let (resources pending complete)
          (setq complete (and entries t))
          (unwind-protect
              (progn
                (dolist (entry entries)
                  (let ((resource (ngit-clone-bundle--open-child repo uri (cdr entry))))
                    (if (not resource) (setq complete nil)
                      (push resource resources)
                      (let ((header (ngit-bundle-header (car resource) t)))
                        (if header (push (cons resource header) pending)
                          (setq complete nil))))))
                (setq pending (nreverse pending))
                (let ((advanced t))
                  (while (and pending advanced)
                    (setq advanced nil
                          pending
                          (seq-remove
                           (lambda (entry)
                             (when (ngit-clone-bundle--bootstrap-file
                                    repo (caar entry) (cdr entry))
                               (setq advanced t)))
                           pending))))
                (when (and complete (null pending))
                  (if token
                      (list (cons "fetch.bundleCreationToken"
                                  (number-to-string (caar (last entries))))
                            (cons "fetch.bundleuri" uri))
                    t)))
            (dolist (resource resources) (ngit-clone-bundle--close-uri resource)))))))))

(defun ngit-clone-bundle-bootstrap (repo uri &optional refresh)
  "Import the objects and hidden branch tips from bundle URI into REPO.
Return any creation-token settings for clone to write.
With REFRESH, import only newer entries and write their settings now."
  (let ((resource (ngit-clone-bundle--open-uri repo uri)))
    (unwind-protect
        (let ((imported
               (when resource
                 (let* ((path (car resource)) (header (ngit-bundle-header path t)))
                   (if header (ngit-clone-bundle--bootstrap-file repo path header)
                     (ngit-clone-bundle--bootstrap-list
                      repo uri path
                      (when refresh (ngit-config-int repo "fetch.bundleCreationToken" 0))))))))
          (unless resource
            (ngit-native-write-stderr (format "warning: failed to download bundle from URI '%s'\n" uri)))
          (unless imported
            (ngit-native-write-stderr
             (format "warning: failed to fetch objects from bundle URI '%s'\n" uri)))
          (when (consp imported)
            (if refresh (ngit-config-set-batch repo imported) imported)))
      (when resource (ngit-clone-bundle--close-uri resource)))))

(provide 'ngit-clone-bundle)
;;; ngit-clone-bundle.el ends here
