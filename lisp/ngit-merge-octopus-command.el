;;; ngit-merge-octopus-command.el --- Octopus strategy helper entry -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(eval-when-compile (require 'ngit-merge-octopus))

(defun ngit-cmd-merge-octopus (repo args)
  "Run the octopus strategy on HEAD and at least two supplied remote heads."
  (if (member "-h" args)
      (progn
        (ngit--emit "usage: git merge-octopus \n")
        0)
    (require 'ngit-merge-octopus)
    (ngit-octopus--require-toplevel repo)
    (let* ((separator (cl-position "--" args :test #'equal))
           (heads (and separator (nthcdr (1+ separator) args))))
      (unless (cddr heads) (ngit--die-with 2 ""))
      (let ((head (ngit-merge-octopus-command--commit repo (car heads)))
            (remotes (mapcar (lambda (name) (ngit-merge-octopus-command--commit repo name))
                             (cdr heads)))
            (ngit-octopus-standalone t)
            (ngit-octopus--written nil)
            (ngit-octopus-no-conflict-object t)
            (ngit-octopus-conflict-texts nil))
        (unless head
          (require 'ngit-cli-usage)
          (ngit-native-write-stderr (ngit-cli--usage-text "merge-base"))
          (ngit-native-write-stderr (concat "Unable to find common commit with " (cadr heads) "\n"))
          (ngit--die-with 1 ""))
        (car (ngit-octopus-merge repo head remotes (cdr heads)))))))

(defun ngit-merge-octopus-command--commit (repo name)
  (let ((hex (ngit-rev-try repo name)))
    (and hex (ngit-rev-lookup-commit repo hex t))))

(provide 'ngit-merge-octopus-command)
;;; ngit-merge-octopus-command.el ends here
