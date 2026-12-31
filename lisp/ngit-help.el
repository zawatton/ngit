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
  "Print Git\x27s common command overview."
  (ngit--emit
   "usage: git [-v | --version] [-h | --help] [-C <path>] [-c <name>=<value>]\n"
   "           [--exec-path[=<path>]] [--html-path] [--man-path] [--info-path]\n"
   "           [-p | --paginate | -P | --no-pager] [--no-replace-objects] [--no-lazy-fetch]\n"
   "           [--no-optional-locks] [--no-advice] [--bare] [--git-dir=<path>]\n"
   "           [--work-tree=<path>] [--namespace=<name>] [--config-env=<name>=<envvar>]\n"
   "           <command> [<args>]\n\n"
   "These are common Git commands used in various situations:\n\n"
   "start a working area (see also: git help tutorial)\n"
   "   clone     Clone a repository into a new directory\n"
   "   init      Create an empty Git repository or reinitialize an existing one\n\n"
   "work on the current change (see also: git help everyday)\n"
   "   add       Add file contents to the index\n"
   "   mv        Move or rename a file, a directory, or a symlink\n"
   "   restore   Restore working tree files\n"
   "   rm        Remove files from the working tree and from the index\n\n"
   "examine the history and state (see also: git help revisions)\n"
   "   bisect    Use binary search to find the commit that introduced a bug\n"
   "   diff      Show changes between commits, commit and working tree, etc\n"
   "   grep      Print lines matching a pattern\n"
   "   log       Show commit logs\n"
   "   show      Show various types of objects\n"
   "   status    Show the working tree status\n\n"
   "grow, mark and tweak your common history\n"
   "   branch    List, create, or delete branches\n"
   "   commit    Record changes to the repository\n"
   "   merge     Join two or more development histories together\n"
   "   rebase    Reapply commits on top of another base tip\n"
   "   reset     Reset current HEAD to the specified state\n"
   "   switch    Switch branches\n"
   "   tag       Create, list, delete or verify a tag object signed with GPG\n\n"
   "collaborate (see also: git help workflows)\n"
   "   fetch     Download objects and refs from another repository\n"
   "   pull      Fetch from and integrate with another repository or a local branch\n"
   "   push      Update remote refs along with associated objects\n\n"
   "\x27git help -a\x27 and \x27git help -g\x27 list available subcommands and some\n"
   "concept guides. See \x27git help <command>\x27 or \x27git help <concept>\x27\n"
   "to read about a specific subcommand or concept.\n"
   "See \x27git help git\x27 for an overview of the system.\n")
  (ngit--flush))

(defun ngit-help--man (name)
  "Show git's manual page for the command or guide NAME with man."
  (unless (executable-find "man")
    (ngit-native-write-stderr "warning: failed to exec 'man': No such file or directory\n")
    (ngit--die "fatal: no man viewer handled the request"))
  (require 'ngit-external-command)
  (ngit--flush)
  (ngit-cli--spawn-inherited
   (list (executable-find "man")
         (cond ((assoc name ngit--commands) (concat "git-" name))
               ((or (string= name "scalar") (string-prefix-p "git" name)) name)
               (t (concat "git" name))))))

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
   ((member "--user-interfaces" args)
    (ngit--emit
     "User-facing repository, command and file interfaces:\n"
     "   attributes          Defining attributes per path\n"
     "   cli                 Git command-line interface and conventions\n"
     "   hooks               Hooks used by Git\n"
     "   ignore              Specifies intentionally untracked files to ignore\n"
     "   mailmap             Map author/committer names and/or E-Mail addresses\n"
     "   modules             Defining submodule properties\n"
     "   repository-layout   Git Repository Layout\n"
     "   revisions           Specifying revisions and ranges for Git\n"
     "\n")
    0)
   ((member "--developer-interfaces" args)
    (ngit--emit
     "File formats, protocols and other developer interfaces:\n"
     "   format-bundle           The bundle file format\n"
     "   format-chunk            Chunk-based file formats\n"
     "   format-commit-graph     Git commit-graph format\n"
     "   format-index            Git index format\n"
     "   format-pack             Git pack format\n"
     "   format-signature        Git cryptographic signature formats\n"
     "   protocol-capabilities   Protocol v0 and v1 capabilities\n"
     "   protocol-common         Things common to various protocols\n"
     "   protocol-http           Git HTTP-based protocols\n"
     "   protocol-pack           How packs are transferred over-the-wire\n"
     "   protocol-v2             Git Wire Protocol, Version 2\n"
     "\n")
    0)
   ((or (member "-c" args) (member "--config" args))
    (require 'ngit-help-config)
    (ngit-help-config-print)
    0)
   ((or (member "-a" args) (member "--all" args))
    (require 'ngit-help-all)
    (ngit-help-all-print repo))
   ((null args)
    (ngit-help-overview)
    0)
   ((string-prefix-p "-" (car args))
    (ngit--option-error "help" (car args) "error: unknown option `%s'"
                        (substring (car args) 1)))
   (t
    (let ((alias (and repo (ngit-config-get repo (concat "alias." (car args))))))
      (if alias
          (progn (ngit--emit (format "'%s' is aliased to '%s'\n" (car args) alias)) 0)
        (ngit-help--man (car args)))))))

(provide 'ngit-help)
;;; ngit-help.el ends here
