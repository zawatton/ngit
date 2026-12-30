;;; ngit-promisor.el --- promisor remotes and lazy fetching -*- lexical-binding: t; -*-

;; A partial clone lacks objects that a "promisor" remote has promised to
;; send later.  `ngit-read-object' calls in here only when an object is
;; missing, so repositories without a promisor remote pay nothing.

(require 'ngit-transport)

(declare-function ngit-http-response-end "ngit-transport-http" (conn kind))

(defvar ngit-promisor--fetching nil
  "Non-nil inside a lazy fetch, which must not start another one.")

(defvar ngit-promisor--warned nil)

(defun ngit-promisor-remotes (repo)
  "Return the names of REPO's promisor remotes, in configuration order."
  (let (names)
    (dolist (entry (ngit-config-entries repo))
      (let ((key (car entry)))
        (when (and (string-prefix-p "remote." key)
                   (string-match "\\`remote\\.\\(.+\\)\\.\\(promisor\\|partialclonefilter\\)\\'" key))
          (let ((name (match-string 1 key)))
            (when (and (not (string-prefix-p "/" name)) (not (member name names))
                       (or (equal (match-string 2 key) "partialclonefilter")
                           (ngit-config-bool repo key nil)))
              (push name names))))))
    (let ((extension (ngit-config-get repo "extensions.partialclone")))
      (when (and extension (not (member extension names))) (push extension names)))
    (nreverse names)))

(defun ngit-promisor-p (repo)
  (and (ngit-promisor-remotes repo) t))

(defun ngit-promisor--disabled-p (repo)
  (let ((value (getenv "GIT_NO_LAZY_FETCH")))
    (and value (not (member (downcase value) '("" "0" "false" "no" "off")))
         (progn (when (and (not ngit-promisor--warned) (ngit-promisor-p repo))
                  (setq ngit-promisor--warned t)
                  (ngit-native-write-stderr
                   "warning: lazy fetching disabled; some objects may not be available\n"))
                t))))

(defun ngit-promisor--receive (repo conn adv oids)
  "Ask CONN for OIDS without negotiating and install the pack."
  (let* ((v2 (= (nth 2 adv) 2))
         (stateless (and (fboundp 'ngit-http-p) (ngit-http-p conn)))
         (header (ngit-tr--fetch-header conn adv oids nil stateless))
         (done (ngit-tr--pkt "done\n"))
         (tmp (expand-file-name (format "objects/pack/incoming-%d" (emacs-pid))
                                (ngit-repo-commondir repo)))
         fd finished)
    (ngit-transport-write conn (concat header done (if v2 "0000" "")))
    (if v2 (ngit-tr--pack-sections conn nil)
      (ngit-tr--read-ack conn))
    (ngit-create-directory (file-name-directory tmp) t)
    (setq fd (ngit-pack--open-output tmp))
    (unwind-protect
        (progn
          (while (not finished)
            (let ((packet (ngit-tr--read conn fd)))
              (cond ((memq packet '(flush response-end)) (setq finished t))
                    ((stringp packet)
                     (pcase (aref packet 0)
                       (1 (ngit-pack--write-bytes fd (substring packet 1)))
                       (2 nil)
                       (3 (ngit--die "fatal: %s" (substring packet 1)))
                       (_ (ngit--die "fatal: protocol error in pack stream")))))))
          (when (and v2 stateless) (ngit-http-response-end conn 'fetch))
          (ngit-native-fd-close fd) (setq fd nil)
          (ngit-tr--install-pack repo tmp))
      (when fd (ngit-native-fd-close fd))
      (when (file-exists-p tmp) (ngit-delete-file tmp)))))

(defun ngit-promisor--fetch-from (repo remote oids)
  (let* ((url (ngit-tr--url repo remote))
         (ngit-tr--filter "blob:none")
         (ngit-tr--promisor "")
         (ngit-tr--include-tag nil) (ngit-tr--shallow-oids nil) (ngit-tr--depth nil)
         (ngit-tr--depth-relative nil) (ngit-tr--shallow-since nil) (ngit-tr--shallow-exclude nil)
         (ngit-tr--upload-program (ngit-config-get repo (concat "remote." remote ".uploadpack")))
         (ngit-tr--fetch-progress 'off)
         (conn (ngit-tr--open-upload repo url)))
    (unwind-protect
        (let ((adv (ngit-tr--advertise conn nil '("refs/ngit-none/"))))
          (ngit-promisor--receive repo conn adv oids)
          (ngit-tr--finish-write conn))
      (ngit-tr--close conn))))

(defun ngit-promisor-fetch (repo oids)
  "Fetch the missing objects OIDS (hex names) in one request per remote.
Return non-nil when a remote delivered them; stop with Git's messages
when none could."
  (let ((remotes (ngit-promisor-remotes repo)))
    (when (and remotes oids (not ngit-promisor--fetching) (not (ngit-promisor--disabled-p repo)))
      (let ((ngit-promisor--fetching t) done)
        (dolist (remote remotes)
          (unless done
            (condition-case err
                (progn (ngit-promisor--fetch-from repo remote oids)
                       (setq done t))
              ((ngit-fatal error)
               (let ((message (if (eq (car err) 'ngit-fatal) (cadr err)
                                (error-message-string err))))
                 (when (and (stringp message) (not (string-empty-p message)))
                   (ngit-native-write-stderr (concat message "\n"))))))))
        (unless (and done (ngit-object-exists-p repo (ngit-unhex (car oids))))
          (ngit--die "fatal: could not fetch %s from promisor remote" (car oids)))
        t))))

(defun ngit-promisor-prefetch (repo oids)
  "Fetch those of OIDS that REPO lacks, all at once."
  (when (ngit-promisor-p repo)
    (let ((seen (make-hash-table :test 'equal)) missing)
      (dolist (oid oids)
        (unless (or (null oid) (gethash oid seen)
                    (ngit-object-exists-p repo (ngit-unhex oid)))
          (push oid missing))
        (when oid (puthash oid t seen)))
      (ngit-promisor-fetch repo (nreverse missing)))))

;;;###autoload
(defun ngit-promisor-prefetch-tree (repo tree)
  "Fetch at once every blob that TREE (hex) of REPO lacks."
  (let (pending oids)
    (push tree pending)
    (while pending
      (dolist (link (ngit-object-links (ngit-read-object repo (ngit-unhex (pop pending)))))
        (pcase (car link)
          ('tree (push (cdr link) pending))
          ('blob (push (cdr link) oids)))))
    (ngit-promisor-prefetch repo (nreverse oids))))

;;;; Promised objects

(defun ngit-promisor-promised (repo)
  "Return a table of the objects that REPO's promisor packs hold or name.
One of these may be missing: the promisor remote can send it again."
  (let ((promised (make-hash-table :test 'equal)))
    (dolist (pack (ngit-repo-packs repo) promised)
      (when (file-exists-p (concat (file-name-sans-extension (aref pack 1)) ".promisor"))
        (let ((names (ngit-native-read-bytes (aref pack 1) 1032 (* ngit-hash-raw (aref pack 2)))))
          (dotimes (i (aref pack 2))
            (let ((bin (substring names (* ngit-hash-raw i) (* ngit-hash-raw (1+ i)))))
              (puthash (ngit-hex bin) t promised)
              (dolist (link (ngit-object-links (ngit-read-object repo bin)))
                (puthash (cdr link) t promised)))))))))

;;;; Recording a partial clone or fetch

(defun ngit-promisor-config (remote spec)
  "Return the settings that make REMOTE a promisor remote filtered by SPEC."
  (list (cons (concat "remote." remote ".promisor") "true")
        (cons (concat "remote." remote ".partialclonefilter") spec)))

(defun ngit-promisor-warn-invalid-name (repo remote)
  "Warn about configured promisor REMOTE if its name is an absolute path."
  (when (string-prefix-p "/" remote)
    (dolist (key '("promisor" "partialclonefilter"))
      (when (ngit-config-get repo (concat "remote." remote "." key))
        (ngit-native-write-stderr
         (format "warning: promisor remote name cannot begin with '/': %s\n" remote))))))

(defun ngit-promisor-sought (refs)
  "Return the text of a .promisor file for the sought REFS, (NAME . OID)."
  (mapconcat (lambda (ref) (concat (cdr ref) " " (car ref) "\n")) refs ""))

(provide 'ngit-promisor)
;;; ngit-promisor.el ends here
