;;; ngit-checkout-errors.el --- cold checkout diagnostics -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-checkout--unreadable-tree (hex)
  (ngit--die "fatal: unable to read tree (%s)" hex))

(defun ngit-checkout--noncommit (name)
  (ngit--die "fatal: Cannot switch branch to a non-commit '%s'" name))

(defun ngit-checkout--track-name (arg flag)
  "Return the branch name which --track takes from ARG, or die."
  (when (null arg)
    (ngit--die "fatal: --track needs a branch name"))
  (let* ((name (string-remove-prefix "remotes/" (string-remove-prefix "refs/" arg)))
         (slash (string-search "/" name)))
    (unless (and slash (< (1+ slash) (length name)))
      (ngit--die "fatal: missing branch name; try %s" flag))
    (substring name (1+ slash))))

(defun ngit-checkout--early-paths (repo paths detach create)
  "Refuse PATHS given with DETACH or CREATE, as git does before anything.
Only an invalid pathspec is refused earlier."
  (ngit-command-path-items repo paths)
  (when (and create (null (cdr paths)))
    (ngit--die "fatal: '%s' is not a commit and a branch '%s' cannot be created from it"
               (car paths) create))
  (when detach
    (ngit--die "fatal: git checkout: --detach does not take a path argument '%s'" (car paths))))

(defun ngit-checkout--branch-paths (repo paths detach create new track create-log args)
  "Die when checking out PATHS goes with a branch option among ARGS.
CREATE is the branch to create and NEW is it when it must not exist."
  (ngit-command-path-items repo paths)
  (let ((stage 0) (force 0) (merge 0))
    (dolist (a args)
      (cond ((member a '("-2" "-3" "--ours" "--theirs")) (setq stage 1))
            ((member a '("-f" "--force")) (setq force 1))
            ((equal a "--no-force") (setq force 0))
            ((or (member a '("-m" "--merge")) (string-prefix-p "--conflict=" a)) (setq merge 1))
            ((equal a "--no-merge") (setq merge 0))))
    (when (< 1 (+ stage force merge))
      (ngit--die "fatal: git checkout: --ours/--theirs, --force and --merge are incompatible when\nchecking out of the index.")))
  (when create (ngit--check-branch-name create))
  (when (and new (ngit-resolve-ref repo (concat "refs/heads/" new)))
    (ngit--die "fatal: a branch named '%s' already exists" new))
  (when (and track (not (eq track 'default)))
    (ngit--die "fatal: '--track' cannot be used with updating paths"))
  (when create-log
    (ngit--die "fatal: '-l' cannot be used with updating paths"))
  (when detach
    (ngit--die "fatal: '--detach' cannot be used with updating paths"))
  (when create
    (ngit--die "fatal: Cannot update paths and switch to branch '%s' at the same time." create)))

(declare-function ngit-command-path-items "ngit-command-paths" (repo paths &optional scoped))
(declare-function ngit--die "ngit-cli" (fmt &rest args))

(provide 'ngit-checkout-errors)

;;; ngit-checkout-errors.el ends here
