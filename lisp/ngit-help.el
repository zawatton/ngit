;;; ngit-help.el --- git help command -*- lexical-binding: t; -*-

;;; Code:

(defconst ngit-help--guides
  '(("core-tutorial" . "A Git core tutorial for developers")
    ("credentials" . "Providing usernames and passwords to Git")
    ("cvs-migration" . "Git for CVS users")
    ("diffcore" . "Tweaking diff output")
    ("everyday" . "A useful minimum set of commands for Everyday Git")
    ("faq" . "Frequently asked questions about using Git")
    ("glossary" . "A Git Glossary")
    ("namespaces" . "Git namespaces")
    ("remote-helpers" . "Helper programs to interact with remote repositories")
    ("submodules" . "Mounting one repository inside another")
    ("tutorial" . "A tutorial introduction to Git")
    ("tutorial-2" . "A tutorial introduction to Git: part two")
    ("workflows" . "An overview of recommended workflows with Git")))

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
     "The Git concept guides are:\n"
     (mapconcat (lambda (entry)
                 (format "   %-16s %s\n" (car entry) (cdr entry)))
                ngit-help--guides "")
     "\n\x27git help -a\x27 and \x27git help -g\x27 list available subcommands and some\nconcept guides. See \x27git help <command>\x27 or \x27git help <concept>\x27\nto read about a specific subcommand or concept.\nSee \x27git help git\x27 for an overview of the system.\n")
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
        (ngit-native-write-stderr "warning: failed to exec 'man': No such file or directory\n")
        (ngit--die "fatal: no man viewer handled the request")))
    0)))

(provide 'ngit-help)
;;; ngit-help.el ends here
