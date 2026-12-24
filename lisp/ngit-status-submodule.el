;;; ngit-status-submodule.el --- status.submoduleSummary -*- lexical-binding: t; -*-

;;; Commentary:

;; The long status appends the output of `submodule summary' (wt-status.c).

;;; Code:

(require 'ngit-status)
(require 'ngit-submodule-common)

(defun ngit-status-submodule--limit (repo)
  "Return the summary limit of status.submoduleSummary in REPO, or nil."
  (let ((value (ngit-config-get repo "status.submodulesummary")))
    (cond ((null value) nil)
          ;; git_config_bool_or_int: a boolean word first, else a number.
          ((or (eq value t) (member (downcase value) '("true" "yes" "on"))) -1)
          ((member (downcase value) '("false" "no" "off" "")) nil)
          (t (let ((number (ngit-config-int repo "status.submodulesummary" 0)))
               (and (/= number 0) number))))))

(defun ngit-status-submodule--section (repo title args)
  (let* ((top (ngit-repo-toplevel repo))
         (result (let ((ngit--out nil))
                   (ngit-submodule-spawn
                    top (ngit-submodule-self-command args) 'capture
                    (list (concat "GIT_DIR=" (ngit-repo-gitdir repo))
                          (concat "GIT_WORK_TREE=" top))))))
    (unless (equal (cdr result) "")
      (ngit--emit title "\n\n" (cdr result)))))

(defun ngit-status-submodule-summary (repo)
  "Emit the staged and unstaged submodule summaries of REPO."
  (let ((limit (ngit-status-submodule--limit repo)))
    (when (and limit (not (equal ngit-submodule-ignore-argument "all")))
      (let ((count (number-to-string limit)))
        (ngit-status-submodule--section
         repo "Submodule changes to be committed:"
         (list "submodule" "summary" "--cached" "--for-status" "--summary-limit" count
               (if ngit--status-amend-p "HEAD^" "HEAD")))
        (ngit-status-submodule--section
         repo "Submodules changed but not updated:"
         (list "submodule" "summary" "--files" "--for-status" "--summary-limit" count))))))

(provide 'ngit-status-submodule)
;;; ngit-status-submodule.el ends here
