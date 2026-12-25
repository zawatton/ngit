;;; ngit-symbolic-ref.el --- ngit symbolic-ref -*- lexical-binding: t; -*-

;;; Commentary:

;; Read, set and delete symbolic refs.  A ref is changed only after every
;; check passed; a failed lock leaves it as it was.

;;; Code:

(require 'ngit-cli)
(require 'ngit-rev)
(require 'subr-x)

(autoload 'ngit--delete-ref "ngit-branch")
(autoload 'ngit--branch-ident "ngit-branch")
(autoload 'ngit-shorten-ref "ngit-status")
(autoload 'ngit--append-reflog "ngit-commit")
(autoload 'ngit-check-ref-format--valid-p "ngit-check-ref-format")

(defun ngit-symbolic-ref--obstacle (repo name)
  "Return a ref of REPO that keeps NAME from being a file, or nil."
  (let ((at (string-search "/" name 5)) (found nil))
    (while (and at (not found))
      (let ((part (substring name 0 at)))
        (when (ngit-read-ref repo part) (setq found part)))
      (setq at (string-search "/" name (1+ at))))
    (or found (car (car (ngit-list-refs repo (concat name "/")))))))

(defun ngit-symbolic-ref--clear-empty (dir)
  "Remove DIR if it holds nothing but empty directories."
  (when (and (file-directory-p dir) (not (file-symlink-p dir)))
    (dolist (f (directory-files dir t))
      (unless (member (file-name-nondirectory f) '("." ".."))
        (ngit-symbolic-ref--clear-empty f)))
    (unless (nthcdr 2 (directory-files dir)) (ngit-delete-directory dir))))

(defun ngit-symbolic-ref--set (repo name target message)
  "Make NAME a symbolic ref to TARGET, logging MESSAGE, which may be nil."
  (when (and (equal name "HEAD") (not (string-prefix-p "refs/" target)))
    (ngit--die "fatal: Refusing to point HEAD outside of refs/"))
  (unless (ngit-check-ref-format--valid-p target t nil)
    (ngit--die "fatal: Refusing to set '%s' to invalid ref '%s'" name target))
  (let ((old (ngit-resolve-ref repo name))
        (other (and (string-prefix-p "refs/" name) (ngit-symbolic-ref--obstacle repo name))))
    (when other
      (ngit--die-with 1 "error: cannot lock ref '%s': '%s' exists; cannot create '%s'"
                      name other name))
    (ngit-symbolic-ref--clear-empty (ngit--ref-file repo name))
    (condition-case err
        (ngit-ref-write repo name (concat "ref: " (ngit-refname-bytes target)))
      (ngit-fatal
       (ngit--die-with 1 "error: cannot lock ref '%s': %s" name
                       (string-remove-prefix "fatal: " (cadr err)))))
    (let ((new (ngit-resolve-ref repo target)))
      (when new
        (ngit--append-reflog repo name old new (ngit--branch-ident repo) message))))
  0)

(defun ngit-symbolic-ref--delete (repo name)
  "Delete the symbolic ref NAME, not the ref it points to."
  (unless (string-prefix-p "ref: " (or (ngit-read-ref repo name) ""))
    (ngit--die "fatal: Cannot delete %s, not a symbolic ref" name))
  (when (equal name "HEAD") (ngit--die "fatal: deleting 'HEAD' is not allowed"))
  (if (string-prefix-p "refs/" name)
      (ngit--delete-ref repo name)
    (ngit-ref-delete-state repo name))
  0)

(defun ngit-symbolic-ref--show (repo name quiet short recurse)
  "Print what the symbolic ref NAME points to."
  (let ((value (ngit-read-ref repo name)) (depth 0))
    (when (and value (ngit-ref-broken-value-p value))
      (ngit--die "fatal: No such ref: %s" name))
    (if (not (string-prefix-p "ref: " (or value "")))
        (if quiet 1 (ngit--die "fatal: ref %s is not a symbolic ref" name))
      (let ((target (substring value 5)) next)
        (while (and recurse (< depth 5)
                    (setq next (ngit-read-ref repo target))
                    (string-prefix-p "ref: " next))
          (setq target (substring next 5) depth (1+ depth)))
        (when (= depth 5) (ngit--die "fatal: No such ref: %s" name))
        (when short (setq target (ngit-shorten-ref repo target)))
        (ngit--emit target "\n")
        0))))

;;;###autoload
(defun ngit-cmd-symbolic-ref (repo args)
  (when (equal args '("-h")) (ngit--option-help "symbolic-ref"))
  (let (names delete quiet short message (recurse t))
    (while args
      (setq args (ngit--short-options args "symbolic-ref" "qd" "m" nil))
      (let ((a (pop args)))
        (cond
         ((ngit--option-stop-p a) (setq names (append (reverse args) names) args nil))
         ((member a '("-q" "--quiet")) (setq quiet t))
         ((equal a "--no-quiet") (setq quiet nil))
         ((member a '("-d" "--delete")) (setq delete t))
         ((equal a "--no-delete") (setq delete nil))
         ((equal a "--short") (setq short t))
         ((equal a "--no-short") (setq short nil))
         ((equal a "--recurse") (setq recurse t))
         ((equal a "--no-recurse") (setq recurse nil))
         ((equal a "-m") (setq message (or (pop args) (ngit--option-missing "symbolic-ref" a))))
         ((and (string-prefix-p "-m" a) (> (length a) 2)) (setq message (substring a 2)))
         ((and (string-prefix-p "-" a) (> (length a) 1))
          (or (ngit--option-error "symbolic-ref" a "error: unknown option `%s'"
                                  (string-remove-prefix "--" a))
              (ngit--die-with 129 "error: unknown option `%s'" a)))
         (t (push a names)))))
    (setq names (nreverse names))
    (when (equal message "")
      (ngit--die "fatal: Refusing to perform update with empty message"))
    (cond
     ((or (null names) (nthcdr (if delete 1 2) names)) (ngit--option-help "symbolic-ref"))
     (delete (ngit-symbolic-ref--delete repo (car names)))
     ((cdr names) (ngit-symbolic-ref--set repo (car names) (cadr names) message))
     (t (ngit-symbolic-ref--show repo (car names) quiet short recurse)))))

(provide 'ngit-symbolic-ref)
;;; ngit-symbolic-ref.el ends here
