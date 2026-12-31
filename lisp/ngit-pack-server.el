;;; ngit-pack-server.el --- pack service setup -*- lexical-binding: t; -*-

(require 'ngit-config)
(require 'ngit-objects)

(declare-function ngit--die "ngit-cli" (fmt &rest args))

(define-error 'ngit-upload-refused "upload-pack refused the request")

(defun ngit-pack-server-hangup-p (err)
  "Whether ERR says that the client is gone; Git dies of SIGPIPE silently."
  (string-search "transport write failed (errno 32)"
                 (if (stringp (cadr err)) (cadr err) (error-message-string err))))

(defun ngit-pack-server--check-root (root path)
  "Refuse repository directories outside ROOT when it is configured."
  (when (and root
             (not (string-prefix-p root (file-name-as-directory (file-truename path)))))
    (error "repository path leaves daemon base")))

(defun ngit-pack-server--gitfile (file display root)
  (let ((line (ngit--trim-eol (ngit--read-file file))))
    (unless (string-prefix-p "gitdir: " line)
      (ngit--die "fatal: invalid gitfile format: %s" display))
    (when (= (length line) 8)
      (ngit--die "fatal: no path in gitfile: %s" display))
    (let* ((target (substring line 8))
           (parent (file-name-directory file))
           (gitdir (file-name-as-directory (expand-file-name target parent))))
      (when root
        (ngit-pack-server--check-root root gitdir)
        (ngit-pack-server--check-root root (ngit--common-directory gitdir parent)))
      (unless (ngit--git-directory-p gitdir parent)
        (ngit--die "fatal: not a git repository: %s"
                   (if (file-name-absolute-p target) target
                     (concat (file-name-directory display) target))))
      gitdir)))

(defun ngit-pack-server-repo (path &optional root exact check-path)
  "Open PATH within ROOT. With EXACT, use the supplied repository directory.
Call CHECK-PATH with the lexical entry path when supplied."
  (let* ((process-environment (copy-sequence process-environment))
         (name (replace-regexp-in-string "/+\\'" "" path))
         (name (if (string-empty-p name) "/" name)))
    (setenv "GIT_DIR" nil)
    (or (catch 'repo
          (dolist (suffix (if exact '("") '("/.git" "" ".git/.git" ".git")))
            (let* ((display (concat (if (equal name "/") "" name) suffix))
                   (display (if (string-empty-p display) "/" display))
                   (entry (expand-file-name display))
                   (directory (file-name-as-directory entry))
                   (worktree (and (string-suffix-p "/.git" suffix)
                                  (file-name-directory entry))))
              (when root
                (ngit-pack-server--check-root root entry)
                (when (file-directory-p directory)
                  (ngit-pack-server--check-root root (ngit--common-directory directory directory))))
              (cond
               ((ngit--git-directory-p directory directory)
                (when check-path (funcall check-path display))
                (throw 'repo
                       (ngit--discovered-repo directory directory worktree)))
               ((file-regular-p entry)
                (let ((gitdir (ngit-pack-server--gitfile entry display root))
                      (parent (file-name-directory entry)))
                  (when check-path (funcall check-path display))
                  (throw 'repo
                         (ngit--discovered-repo gitdir parent worktree entry))))))))
        (ngit--die "fatal: '%s' does not appear to be a git repository" path))))

(defun ngit-pack-server-hidden-p (name patterns)
  "Apply Git's ordered hideRefs PATTERNS to NAME."
  (let (hidden)
    (dolist (pattern patterns)
      (let* ((negate (string-prefix-p "!" pattern))
             (pattern (if negate (substring pattern 1) pattern))
             (pattern (string-remove-prefix "^" pattern))
             (pattern (replace-regexp-in-string "/+\\'" "" pattern)))
        (when (or (equal name pattern)
                  (string-prefix-p (concat pattern "/") name))
          (setq hidden (not negate)))))
    hidden))

(defun ngit-upload--refs (repo)
  (let* ((raw (ngit-read-ref repo "HEAD"))
         (target (and raw (string-prefix-p "ref: " raw) (substring raw 5)))
         (namespace-head
          (when (and ngit-ref-namespace (not (string= ngit-ref-namespace "")))
            (let* ((name (concat "refs/namespaces/" ngit-ref-namespace "/HEAD"))
                   (physical (let ((ngit-ref-namespace nil)) (ngit-read-ref repo name)))
                   (physical-target
                    (and physical (string-prefix-p "ref: " physical)
                         (substring physical 5)))
                   (oid (let ((ngit-ref-namespace nil))
                          (if physical-target (ngit-resolve-ref repo physical-target)
                            (and physical (ngit-hex-p physical ngit-hash-hex) physical)))))
              (and oid (list "HEAD" oid physical-target)))))
         (refs (append (list (list "HEAD" (ngit-resolve-ref repo "HEAD") target))
                       (and namespace-head (list namespace-head))
                       (ngit-list-refs repo)))
         rules)
    (dolist (entry (ngit-config-entries repo))
      (when (member (car entry) '("transfer.hiderefs" "uploadpack.hiderefs"))
        (push (ngit-refname-bytes (cdr entry)) rules)))
    (setq rules (nreverse rules))
    (seq-remove (lambda (ref) (ngit-pack-server-hidden-p (car ref) rules)) refs)))

(defvar ngit-upload--peel-cache nil)

(defun ngit-upload--packed-peels (repo)
  (unless (eq repo (car ngit-upload--peel-cache))
    (let ((packed (expand-file-name "packed-refs" (ngit-repo-commondir repo)))
          (peels (make-hash-table :test 'equal))
          name oid fully)
      (when (file-regular-p packed)
        (dolist (line (split-string (ngit--read-file packed) "\n" t))
          (cond
           ((string-prefix-p "# pack-refs with:" line)
            (setq fully (member "fully-peeled" (split-string line " " t))))
           ((and name (string-prefix-p "^" line) (ngit-hex-p (substring line 1) ngit-hash-hex))
            (puthash name (cons oid (downcase (substring line 1))) peels)
            (setq name nil))
           ((and (> (length line) (1+ ngit-hash-hex))
                 (= (aref line ngit-hash-hex) 32)
                 (ngit-hex-p (substring line 0 ngit-hash-hex) ngit-hash-hex))
            (setq name (substring line (1+ ngit-hash-hex))
                  oid (downcase (substring line 0 ngit-hash-hex)))
            (when fully (puthash name (cons oid nil) peels)))
           (t (setq name nil)))))
      (setq ngit-upload--peel-cache (cons repo peels))))
  (cdr ngit-upload--peel-cache))

(defun ngit-upload--peeled (repo ref)
  "Return the peeled object name for REF when it points to an annotated tag."
  (let ((oid (nth 1 ref))
        (name (or (nth 2 ref) (car ref))))
    ;; Branch refs and detached HEAD hold commits.
    (when (and oid (not (equal name "HEAD"))
               (not (string-prefix-p "refs/heads/" name)))
      (let ((packed (unless (file-regular-p (ngit--ref-file repo name))
                      (gethash name (ngit-upload--packed-peels repo)))))
        (if (equal (car packed) oid) (cdr packed)
          (let ((target (ngit-peel repo oid nil)))
            (unless (equal target oid) target)))))))

(defun ngit-upload--include-tags (repo objects refs)
  (let (included)
    (dolist (ref refs)
      (let ((target (and (string-prefix-p "refs/tags/" (car ref))
                         (ngit-upload--peeled repo ref))))
        (when target
          (unless included
            (setq included (make-hash-table :test 'equal))
            (dolist (oid objects) (puthash oid t included)))
          (when (gethash target included)
            (let ((oid (nth 1 ref)))
              (while (and (not (equal oid target)) (not (gethash oid included)))
                (puthash oid t included)
                (push oid objects)
                (setq oid (cdr (car (ngit-object-links
                                     (ngit-read-object repo (ngit-unhex oid))))))))))))
    objects))

(defun ngit-upload--have (repo oid)
  (and (ngit-object-exists-p repo (ngit-unhex oid))
       (eq (ngit--object-type repo oid) 'commit)))

(defun ngit-upload--want (repo refs oid)
  (unless (or (seq-some (lambda (ref) (equal oid (nth 1 ref))) refs)
              (and (ngit-config-bool repo "uploadpack.allowanysha1inwant" nil)
                   (ngit-object-exists-p repo (ngit-unhex oid)))
              (and (ngit-config-bool repo "uploadpack.allowtipsha1inwant" nil)
                   (seq-some (lambda (ref) (equal oid (nth 1 ref))) (ngit-list-refs repo)))
              (and (ngit-config-bool repo "uploadpack.allowreachablesha1inwant" nil)
                   (member oid (ngit-pack-reachable repo (mapcar #'cadr (ngit-list-refs repo))))))
    (ngit-native-write-stderr (format "fatal: git upload-pack: not our ref %s\n" oid))
    (signal 'ngit-upload-refused (list (concat "upload-pack: not our ref " oid))))
  oid)

(provide 'ngit-pack-server)
;;; ngit-pack-server.el ends here
