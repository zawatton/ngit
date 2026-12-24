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

(defun ngit-clone-bundle--missing-object (repo wants)
  "Report the first object a filtered bundle left out below WANTS."
  (let ((seen (make-hash-table :test 'equal)) missing)
    (while (and wants (not missing))
      (let ((oid (pop wants)))
        (unless (gethash oid seen)
          (puthash oid t seen)
          (if (not (ngit-object-exists-p repo (ngit-unhex oid)))
              (setq missing oid)
            (let ((object (ngit-read-object repo (ngit-unhex oid))))
              (unless (eq (car object) 'blob)
                (setq wants (append (mapcar #'cdr (ngit-object-links object)) wants))))))))
    missing))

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
        (let ((missing (ngit-clone-bundle--missing-object repo (delq nil (copy-sequence wants)))))
          (when missing
            (ngit--die-with 1 "fatal: missing blob object '%s'\nerror: %s did not send all necessary objects\n"
                            missing (aref conn 3))))))))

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
      (unless (equal (ngit-bundle-algorithm header) "sha1")
        (ngit--die "fatal: ngit cannot clone a %s bundle" (ngit-bundle-algorithm header)))
      (unless (and (ngit-bundle-check-prerequisites repo header)
                   (ngit-bundle-install repo path header))
        (ngit--die "fatal: remote transport reported error"))
      (dolist (ref refs)
        (when (string-prefix-p "refs/tags/" (car ref))
          (let ((oid (ngit-peel repo (cadr ref) nil)))
            (when (and oid (not (equal oid (cadr ref))))
              (setcar (nthcdr 3 ref) oid))))))
    refs))

(provide 'ngit-clone-bundle)
;;; ngit-clone-bundle.el ends here
