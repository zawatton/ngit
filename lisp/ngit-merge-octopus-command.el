;;; ngit-merge-octopus-command.el --- Octopus strategy helper entry -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-cmd-merge-octopus (_repo args)
  "Handle direct invocation of the octopus strategy helper."
  (if (member "-h" args)
      (progn
        (ngit-native-write-stderr "usage: git merge-octopus \n")
        0)
    (ngit--die-with 2 "")))

(provide 'ngit-merge-octopus-command)
;;; ngit-merge-octopus-command.el ends here
