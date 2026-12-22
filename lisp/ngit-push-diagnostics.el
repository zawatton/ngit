;;; ngit-push-diagnostics.el --- Cold push diagnostics -*- lexical-binding: t; -*-

(require 'ngit-pack)

(defun ngit-tr--push-unqualified (repo src oid dst url)
  (let* ((type (and (ngit-object-exists-p repo (ngit-unhex oid))
                    (car (ngit-read-object repo (ngit-unhex oid)))))
         (advice (and type (ngit-config-bool repo "advice.pushUnqualifiedRefName" t)
                      (not (equal (getenv "GIT_ADVICE") "0")))))
    (ngit--die-with
     1 "%s%s\nerror: failed to push some refs to '%s'"
     (format (concat "error: The destination you provided is not a full refname (i.e.,\n"
                     "starting with \"refs/\"). We tried to guess what you meant by:\n\n"
                     "- Looking for a ref that matches '%s' on the remote side.\n"
                     "- Checking if the <src> being pushed ('%s')\n"
                     "  is a ref in \"refs/{heads,tags}/\". If so we add a corresponding\n"
                     "  refs/{heads,tags}/ prefix on the remote side.\n\n"
                     "Neither worked, so we gave up. You must fully qualify the ref.")
             dst src)
     (if advice
         (format "\nhint: The <src> part of the refspec is a %s object.\nhint: Did you mean to %s by pushing to\nhint: '%s:refs/%s/%s'?"
                 type (cond ((eq type 'commit) "create a new branch")
                            ((eq type 'tag) "create a new tag")
                            (t (format "tag a new %s" type)))
                 src (if (eq type 'commit) "heads" "tags") dst)
       "")
     url)))

(provide 'ngit-push-diagnostics)
;;; ngit-push-diagnostics.el ends here
