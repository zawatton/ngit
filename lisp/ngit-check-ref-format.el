;;; ngit-check-ref-format.el --- Validate reference names -*- lexical-binding: t; -*-

(require 'ngit-cli)
(require 'ngit-branch)
(declare-function ngit-shorten-ref "ngit-status" (repo ref))

(defconst ngit-check-ref-format--usage
  "usage: git check-ref-format [--normalize] [<options>] <refname>
   or: git check-ref-format --branch <branchname-shorthand>")

(defun ngit-check-ref-format--valid-p (name onelevel pattern)
  (let ((star (string-search "*" name)))
    (and (or onelevel (string-search "/" name))
         (not (equal name "@"))
         (or (not star)
             (and pattern (not (string-search "*" name (1+ star)))))
         ;; The branch validator applies the component and character rules.
         (ngit--valid-branch-name-p
          (concat "ref/" (if star (concat (substring name 0 star) "x"
                                           (substring name (1+ star)))
                           name))))))

(defun ngit-cmd-check-ref-format (repo args)
  (if (and (equal (car args) "--branch") (= (length args) 2))
      (let* ((argument (cadr args))
             (case-fold-search nil)
             (name argument)
             (prior-end (and repo (string-match "\\`@{-\\([0-9]+\\)}" name)
                             (match-end 0))))
        (when prior-end
          (let ((previous (ngit-rev-nth-prior repo (string-to-number (match-string 1 name)))))
            (when previous (setq name (concat previous (substring name prior-end))))))
        (when (and repo (string-match "@{\\(?:u\\|upstream\\|push\\)}" name))
          (let* ((end (match-end 0))
                 (ref (ngit-rev-interpret-branch repo (substring name 0 end))))
            (when (cdr ref)
              (setq name (concat (ngit-shorten-ref repo (car ref)) (substring name end))))))
        (unless (or (equal name "@") (ngit--valid-branch-name-p name))
          (ngit--die "fatal: '%s' is not a valid branch name" argument))
        (ngit--emit name "\n")
        0)
    (let (normalize onelevel pattern)
      (while (and args (string-prefix-p "-" (car args)))
        (pcase (pop args)
          ((or "--normalize" "--print") (setq normalize t))
          ("--allow-onelevel" (setq onelevel t))
          ("--no-allow-onelevel" (setq onelevel nil))
          ("--refspec-pattern" (setq pattern t))
          (_ (ngit--die-with 129 "%s" ngit-check-ref-format--usage))))
      (unless (= (length args) 1)
        (ngit--die-with 129 "%s" ngit-check-ref-format--usage))
      (let ((name (car args)))
        (when normalize
          (setq name (replace-regexp-in-string "/+" "/" name))
          (when (string-prefix-p "/" name) (setq name (substring name 1))))
        (if (ngit-check-ref-format--valid-p name onelevel pattern)
            (progn (when normalize (ngit--emit name "\n")) 0)
          1)))))

(provide 'ngit-check-ref-format)
;;; ngit-check-ref-format.el ends here
