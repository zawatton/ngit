;;; ngit-var.el --- Report Git logical variables -*- lexical-binding: t; -*-

(require 'ngit-cli)
(require 'ngit-config)
(require 'ngit-editor)
(require 'ngit-commit)
(require 'ngit-plumbing-config)

(declare-function ngit-init--valid-branch-p "ngit-init" (name))

(defconst ngit-var--names
  '("GIT_COMMITTER_IDENT" "GIT_AUTHOR_IDENT" "GIT_EDITOR" "GIT_SEQUENCE_EDITOR"
    "GIT_PAGER" "GIT_DEFAULT_BRANCH" "GIT_SHELL_PATH" "GIT_ATTR_SYSTEM"
    "GIT_ATTR_GLOBAL" "GIT_CONFIG_SYSTEM" "GIT_CONFIG_GLOBAL"))

(defun ngit-var--user-file (name)
  (let ((xdg (getenv "XDG_CONFIG_HOME"))
        (home (getenv "HOME")))
    (cond ((and xdg (not (equal xdg ""))) (concat (file-name-as-directory xdg) "git/" name))
          (home (concat (file-name-as-directory home) ".config/git/" name)))))

(defun ngit-var--editor (repo)
  (when (or (getenv "GIT_EDITOR") (ngit-config-get repo "core.editor") (getenv "EDITOR")
            (and (getenv "TERM") (not (equal (getenv "TERM") "dumb"))))
    (ngit-editor-command repo)))

(defun ngit-var--value (repo name &optional listing)
  (pcase name
    ("GIT_AUTHOR_IDENT" (ngit-ident repo "AUTHOR" listing))
    ("GIT_COMMITTER_IDENT" (ngit-ident repo "COMMITTER" listing))
    ("GIT_EDITOR" (ngit-var--editor repo))
    ("GIT_SEQUENCE_EDITOR" (or (getenv name) (ngit-plumbing-config--get repo "sequence.editor")
                               (ngit-var--editor repo)))
    ("GIT_PAGER"
     (let* ((configured (ngit-config-get repo "core.pager"))
            (pager (or (getenv name) (and (stringp configured) configured) (getenv "PAGER") (ngit-config-default-pager))))
       (if (equal pager "") "cat" pager)))
    ("GIT_DEFAULT_BRANCH"
     (require 'ngit-init)
     (let* ((environment (getenv "GIT_TEST_DEFAULT_INITIAL_BRANCH_NAME"))
            (branch (or (and environment (not (equal environment "")) environment)
                        (ngit-plumbing-config--get repo "init.defaultbranch") "master")))
       (unless (ngit-init--valid-branch-p branch)
         (ngit--die "fatal: invalid branch name: init.defaultBranch = %s" branch))
       branch))
    ("GIT_SHELL_PATH" "/bin/sh")
    ("GIT_ATTR_SYSTEM"
     (unless (ngit--config-boolean-value (getenv "GIT_ATTR_NOSYSTEM") "GIT_ATTR_NOSYSTEM" t)
       "/etc/gitattributes"))
    ("GIT_ATTR_GLOBAL"
     (let ((file (ngit-config-get repo "core.attributesfile")))
       (or (and file (if (string-prefix-p "~" file) (expand-file-name file) file))
           (ngit-var--user-file "attributes"))))
    ("GIT_CONFIG_SYSTEM"
     (unless (ngit--config-boolean-value (getenv "GIT_CONFIG_NOSYSTEM") "GIT_CONFIG_NOSYSTEM" t)
       (or (getenv name) "/etc/gitconfig")))
    ("GIT_CONFIG_GLOBAL"
     (let ((override (getenv name)) (home (getenv "HOME")))
       (if override (unless (equal override "") override)
         (delq nil (list (ngit-var--user-file "config")
                         (and home (concat (file-name-as-directory home) ".gitconfig")))))))))

(defun ngit-cmd-var (repo args)
  (let ((name (car args)))
    (unless (and (= (length args) 1) (or (equal name "-l") (member name ngit-var--names)))
      (ngit--die-with 129 "usage: git var (-l | <variable>)"))
    (dolist (entry (ngit-config-entries repo))
      (when (equal name "-l")
        (ngit--emit (car entry) (if (stringp (cdr entry)) (concat "=" (cdr entry)) "") "\n"))
      (ngit-plumbing-config--entry entry "var"))
    (if (equal name "-l")
        (progn
          (dolist (key ngit-var--names)
            (dolist (value (let ((value (ngit-var--value repo key t)))
                             (if (listp value) value (list value))))
              (ngit--emit key "=" value "\n")))
          0)
      (let ((value (ngit-var--value repo name)))
        (dolist (line (if (listp value) value (list value)))
          (ngit--emit line "\n"))
        (if value 0 1)))))

(provide 'ngit-var)
;;; ngit-var.el ends here
