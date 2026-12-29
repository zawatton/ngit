;;; ngit-merge-resolve.el --- Resolve strategy helper -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-octopus)
(require 'ngit-merge-tree-cmd)
(require 'cl-lib)

(defvar ngit-octopus-resolve-helper)

(defun ngit-merge-resolve--usage ()
  (ngit-native-write-stderr "usage: git merge-resolve \n")
  (ngit--die-with 0 ""))

(defun ngit-cmd-merge-resolve (repo args)
  "Run the resolve strategy helper for one head and one remote."
  (when (member "-h" args) (ngit-merge-resolve--usage))
  (unless (>= (length args) 3)
    (if args
        (ngit--die-with 2 "fatal: Not a valid object name %s" (car args))
      (ngit--die-with 2 "")))
  (let* ((base-names (butlast args 2))
           (head-name (nth (- (length args) 2) args))
           (remote-name (car (last args)))
           (head (ngit-merge-tree-cmd--commit repo head-name))
           (remote (ngit-merge-tree-cmd--commit repo remote-name))
           (ngit-octopus-resolve-helper t)
           (result nil))
      (dolist (name base-names) (ngit-merge-tree-cmd--commit repo name))
      (setq result
            (ngit-octopus-merge repo (ngit--c-hex head)
                                (list (ngit--c-hex remote)) (list remote-name)))
      (car result)))

(provide 'ngit-merge-resolve)
;;; ngit-merge-resolve.el ends here
