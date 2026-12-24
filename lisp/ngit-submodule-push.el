;;; ngit-submodule-push.el --- push --recurse-submodules -*- lexical-binding: t; -*-

;;; Commentary:

;; Check or push the submodule commits that the pushed history records,
;; before the superproject itself is sent.

;;; Code:

(require 'subr-x)
(require 'ngit-submodule-fetch)

(declare-function ngit-read-ref "ngit-rev" (repo name))
(declare-function ngit--flush "ngit-cli" ())
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-tr--local-refs "ngit-transport" (repo))

(defun ngit-submodule-push--value (value name)
  (cond ((or (eq value t) (member (downcase value) '("yes" "true" "on" "1")))
         (ngit--die "fatal: bad %s argument: %s" name (if (eq value t) "true" value)))
        ((member (downcase value) '("no" "false" "off" "0" "")) 'no)
        ((equal value "check") 'check)
        ((equal value "on-demand") 'on-demand)
        ((equal value "only") 'only)
        (t (ngit--die "fatal: bad %s argument: %s" name value))))

(defun ngit-submodule-push-mode (repo value)
  "Return `check', `on-demand', `only' or nil for the option VALUE of REPO."
  (let (configured)
    (dolist (entry (ngit-config-entries repo))
      (cond
       ((equal (car entry) "push.recursesubmodules")
        (setq configured (ngit-submodule-push--value (cdr entry) (car entry))))
       ((equal (car entry) "submodule.recurse")
        (setq configured (if (ngit--config-boolean-value (cdr entry) (car entry))
                             'on-demand 'no)))))
    (let ((mode (cond ((equal value "only-is-on-demand")
                       (if (not (eq configured 'only)) configured
                         (ngit-native-write-stderr
                          "warning: recursing into submodule with push.recurseSubmodules=only; using on-demand instead\n")
                         'on-demand))
                      (value (ngit-submodule-push--value value "recurse-submodules"))
                      (t configured))))
      (and (not (eq mode 'no)) mode))))

(defun ngit-submodule-push--unpushed (repo remote oids)
  "Return (NAME PATH COMMITS) for the submodules that need a push.
The history of OIDS that no tracking ref of REMOTE holds is searched."
  (let (new befores result
        (prefix (concat "refs/remotes/" (ngit-submodule--bytes remote) "/")))
    (dolist (oid oids)
      (let ((commit (and (not (string-match-p "\\`0+\\'" oid))
                         (ngit-submodule-fetch--commit repo oid))))
        (when commit (push commit new))))
    (dolist (local (ngit-tr--local-refs repo))
      (when (string-prefix-p prefix (car local))
        (let ((commit (ngit-submodule-fetch--commit repo (cadr local))))
          (when commit (push commit befores)))))
    (when new
      (let ((modules (ngit-submodule-modules repo)))
        (dolist (item (sort (ngit-submodule-fetch-collect repo (nreverse new) befores)
                            (lambda (a b) (string< (aref a 0) (aref b 0)))))
          (let* ((module (ngit-submodule-by-name modules (aref item 0)))
                 (path (or (plist-get module :path) (aref item 0)))
                 (gitdir (ngit-submodule-fetch--gitdir repo (aref item 0) path))
                 (commits (aref item 3)))
            (when (and gitdir (ngit-submodule-fetch--has-p gitdir commits))
              (let ((out (ngit-submodule-fetch--git
                          gitdir (append '("rev-list" "-n" "1") commits
                                         '("--not" "--remotes")))))
                (cond
                 ((not (and (= (car out) 0) (equal (cdr out) "")))
                  (push (list (aref item 0) path commits) result))
                 ;; Git cannot look into a submodule that is not checked
                 ;; out and says so; here its git directory was examined.
                 ((not (ngit-submodule-fetch--populated repo path))
                  (ngit--flush)
                  (ngit-native-write-stderr
                   "fatal: not a git repository: '.git'\n")))))))))
    (nreverse result)))

(defun ngit-submodule-push--die (options message)
  "End the push with MESSAGE, as Git does while the connection is open."
  (ngit--die "%s" (if (plist-get options :hung)
                      (concat message "\nfatal: the remote end hung up unexpectedly")
                    message)))

(defun ngit-submodule-push--check-refspecs (directory remote head specs options path)
  "Refuse SPECS that the submodule in DIRECTORY cannot push to REMOTE."
  (let* ((result (ngit-submodule-run directory '("for-each-ref" "--format=%(refname)") 'capture))
         (refs (cons "HEAD" (split-string (cdr result) "\n" t)))
         (inner (ngit-submodule-run directory '("rev-parse" "--symbolic-full-name" "HEAD") 'capture))
         (remotes (ngit-submodule-run directory '("remote") 'capture))
         (message
          (if (not (member (ngit-submodule--bytes remote)
                           (split-string (cdr remotes) "\n" t)))
              (format "fatal: remote '%s' not configured" remote)
            (seq-some
             (lambda (spec)
               (let* ((spec (string-remove-prefix "+" (ngit-submodule--bytes spec)))
                      (colon (string-search ":" spec))
                      (source (if colon (substring spec 0 colon) spec)))
                 (unless (or (equal spec ":") (string-search "*" spec)
                             (string-prefix-p "^" spec)
                             (= 1 (seq-count
                                   (lambda (format) (member (format format source) refs))
                                   '("%s" "refs/%s" "refs/tags/%s" "refs/heads/%s"
                                     "refs/remotes/%s" "refs/remotes/%s/HEAD")))
                             (and (equal source "HEAD")
                                  (equal (string-trim-right (cdr inner)) head)))
                   (format "fatal: src refspec '%s' must name a ref" source))))
             specs))))
    (when message
      (ngit--flush)
      (ngit-native-write-stderr (concat message "\n"))
      (ngit-submodule-push--die
       options (format "fatal: process for submodule '%s' failed"
                       (ngit-submodule-file-name path))))))

(defun ngit-submodule-push (repo mode configured remote specs oids options)
  "Handle the submodules before the objects OIDS of REPO go to REMOTE.
MODE is `check', `on-demand' or `only'.  CONFIGURED is REMOTE when it is
a configured remote, SPECS are the refspecs of the push.  OPTIONS is a
plist of :dry-run, :options and :hung.  Return only when the push may go on."
  (let ((dry-run (plist-get options :dry-run)))
    (when (memq mode '(on-demand only))
      (let ((needed (ngit-submodule-push--unpushed repo remote oids))
            (head (let ((value (ngit-read-ref repo "HEAD")))
                    (if (and value (string-prefix-p "ref: " value))
                        (substring value 5) "HEAD")))
            (failed nil))
        (when configured
          (dolist (item needed)
            (let ((directory (ngit-submodule-fetch--top repo (nth 1 item))))
              (when (ngit-submodule-fetch--populated repo (nth 1 item))
                (ngit-submodule-push--check-refspecs
                 directory configured head specs options (nth 1 item))))))
        (dolist (item needed)
          (let ((path (nth 1 item)))
            ;; One that is not checked out is reported by the check below.
            (when (ngit-submodule-fetch--populated repo path)
              (ngit--flush)
              (ngit-native-write-stderr (concat "Pushing submodule '" path "'\n"))
              (unless (= 0 (ngit-submodule-run
                            (ngit-submodule-fetch--top repo path)
                            (append
                             '("push" "--recurse-submodules=only-is-on-demand")
                             (when dry-run '("--dry-run"))
                             (mapcar (lambda (o) (concat "--push-option=" o))
                                     (plist-get options :options))
                             (when configured
                               (cons configured
                                     (mapcar (lambda (spec)
                                               (decode-coding-string
                                                (ngit-submodule--bytes spec) 'utf-8))
                                             specs))))))
                (ngit-native-write-stderr
                 (concat "Unable to push submodule '" path "'\n"))
                (setq failed t)))))
        (when failed
          (ngit-submodule-push--die options "fatal: failed to push all needed submodules"))))
    (when (or (eq mode 'check) (not dry-run))
      (let ((needed (ngit-submodule-push--unpushed repo remote oids)))
        (when needed
          (ngit--flush)
          (ngit-native-write-stderr
           (concat "The following submodule paths contain changes that can\n"
                   "not be found on any remote:\n"
                   (mapconcat (lambda (item) (concat "  " (nth 1 item) "\n")) needed "")
                   "\nPlease try\n\n\tgit push --recurse-submodules=on-demand\n\n"
                   "or cd to the path and use\n\n\tgit push\n\nto push them to a remote.\n\n"))
          (ngit-submodule-push--die options "fatal: Aborting."))))))

(provide 'ngit-submodule-push)
;;; ngit-submodule-push.el ends here
