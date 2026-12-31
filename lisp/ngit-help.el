;;; ngit-help.el --- git help command -*- lexical-binding: t; -*-

;;; Code:

(defconst ngit-help--guides
  '("core-tutorial" "credentials" "cvs-migration" "diffcore" "everyday"
    "faq" "glossary" "namespaces" "remote-helpers" "submodules"
    "tutorial" "tutorial-2" "workflows"))

(declare-function ngit-config-get "ngit-config" (repo key))

(defun ngit-help-overview ()
  "Print how to call ngit and the names of its commands."
  (require 'ngit-branch)
  (ngit--emit
   "usage: ngit [-v | --version] [-h | --help] [-C <path>] [-c <name>=<value>]\n"
   "            [-p | --paginate | -P | --no-pager] [--git-dir=<path>]\n"
   "            [--work-tree=<path>] <command> [<args>]\n\n"
   "The commands are:\n\n")
  (ngit--print-columns (sort (mapcar #'car ngit--commands) #'string<) '(nil t) 2 "   ")
  (ngit--emit "\n'ngit <command> -h' lists the options of a command.\n")
  (ngit--flush))

(defun ngit-cmd-help (repo args)
  "List ngit commands or name the installed manual page for ARGS."
  (cond
   ((member "-h" args) (ngit--option-help "help"))
   ((member "--help" args) (ngit--option-help "help"))
   ((or (member "-g" args) (member "--guides" args))
    (ngit--emit
     "Git concept guides (manual pages):\n"
     (mapconcat (lambda (name) (concat "   " name "\n"))
                ngit-help--guides "")
     "Read a guide with: man git<guide>\n")
    0)
   ((member "--config" args)
    (ngit--emit "Read the installed configuration variable manual with: man git-config\n")
    0)
   ((or (member "-a" args) (member "--all" args))
    (ngit--emit "ngit command names:\n"
                (mapconcat (lambda (entry) (concat "   " (car entry) "\n"))
                           (sort (copy-sequence ngit--commands)
                                 (lambda (a b) (string< (car a) (car b)))) "")
                "Read a command manual with: man git-<command>\n")
    0)
   ((null args)
    (ngit-help-overview)
    0)
   ((string-prefix-p "-" (car args))
    (ngit--option-error "help" (car args) "error: unknown option `%s'"
                        (substring (car args) 1)))
   (t
    (let ((alias (and repo (ngit-config-get repo (concat "alias." (car args))))))
      (if alias
          (ngit--emit (format "'%s' is aliased to '%s'\n" (car args) alias))
        (ngit--emit (format "Read the installed manual page with: man git-%s\n"
                            (car args)))))
    0)))

(provide 'ngit-help)
;;; ngit-help.el ends here
