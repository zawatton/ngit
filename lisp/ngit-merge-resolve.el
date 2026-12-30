;;; ngit-merge-resolve.el --- Resolve strategy helper -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-octopus)
(require 'ngit-merge-tree-cmd)
(require 'cl-lib)

(defvar ngit-octopus-resolve-helper)

(defun ngit-merge-resolve--usage ()
  (ngit--emit "usage: git merge-resolve \n")
  (ngit--die-with 0 ""))

(defun ngit-cmd-merge-resolve (repo args)
  "Run the resolve strategy helper for one head and one remote."
  (when (member "-h" args) (ngit-merge-resolve--usage))
  (let ((top (ngit-repo-toplevel repo)))
    (when (and top
               (not (equal (file-name-as-directory (file-truename top))
                           (file-name-as-directory (file-truename default-directory)))))
      (ngit-native-write-stderr
       "You need to run this command from the toplevel of the working tree.\n")
      (ngit--die-with 1 "")))
  (let ((separator (cl-position "--" args :test #'equal)))
  (when (and separator (= separator 0)) (ngit--die-with 2 ""))
  (unless (if separator
              (and (> separator 0) (memq (- (length args) separator) '(2 3)))
            (>= (length args) 3))
    (if args
        (ngit--die-with 2 "fatal: Not a valid object name %s" (car args))
      (ngit--die-with 2 "")))
  (let* ((base-names (if separator (cl-subseq args 0 separator) (butlast args 2)))
         (head-name (if separator (nth (1+ separator) args) (nth (- (length args) 2) args)))
         (remote-name (if separator (or (nth (+ separator 2) args)
                                        (nth (1+ separator) args))
                        (car (last args))))
         (names (append base-names (list head-name remote-name)))
         (checked (mapcar (lambda (name)
                            (or (ngit-rev-try repo name)
                                (ngit--die-with 2 "fatal: Not a valid object name %s" name)))
                          names))
           (head (ngit-merge-tree-cmd--commit repo head-name))
           (remote (ngit-merge-tree-cmd--commit repo remote-name))
           (ngit-octopus-resolve-helper t)
           (ngit-octopus-no-conflict-object t)
           (ngit-octopus-conflict-texts nil)
           (result nil))
      (ignore checked)
      (let ((local (mapcar (lambda (change) (aref change 0))
                           (ngit-diff-tree-index
                            repo (ngit-unhex (ngit--c-tree head))))))
        (when local
          (ngit--emit "Error: Your local changes to the following files would be overwritten by merge\n"
                      (mapconcat (lambda (path) (concat "    " (ngit-quote-path path) "\n"))
                                 (sort local #'string<) ""))
          (ngit--die-with 2 "")))
      (setq result
            (if (equal (ngit--c-hex head) (ngit--c-hex remote))
                (progn (ngit--emit "Trying simple merge.\n") (list 0))
              (ngit-octopus-merge repo (ngit--c-hex head)
                                  (list (ngit--c-hex remote)) (list remote-name))))
      (car result))))

(provide 'ngit-merge-resolve)
;;; ngit-merge-resolve.el ends here
