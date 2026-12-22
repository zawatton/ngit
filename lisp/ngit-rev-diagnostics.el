;;; ngit-rev-diagnostics.el --- Revision lookup errors -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-native-write-stderr "ngit-native" (text))

(defun ngit-rev--read-failed (err)
  "Return nil for a missing object, or re-signal ERR."
  (unless (and (stringp (cadr err))
               (string-prefix-p "fatal: Not a valid object name " (cadr err)))
    (signal (car err) (cdr err))))

(defun ngit-rev--name-failed (err)
  "Handle ERR from get_oid."
  (unless (and (stringp (cadr err))
               (string-prefix-p "error: short object ID " (cadr err)))
    (ngit-rev--read-failed err)))

(defvar ngit-rev-only-to-die)
(defvar ngit-rev-diagnose-prefix)
(declare-function ngit-rev-parse "ngit-rev" (repo rev))
(declare-function ngit-rev-specific-error "ngit-rev" (err))

(defun ngit-rev--diagnose-name (repo arg err)
  (let ((ngit-rev-only-to-die t)
        (ngit-rev-diagnose-prefix t))
    (condition-case diagnostic
        (progn (ngit-rev-parse repo arg) nil)
      (ngit-fatal (cadr diagnostic))
      (ngit-rev-unknown-name nil)
      (error (or (ngit-rev-specific-error err)
                 (ngit-rev--name-failed diagnostic))))))

(defun ngit-rev--type-error (hex actual want)
  (ngit-native-write-stderr
   (format "error: object %s is a %s, not a %s\n" hex actual want)))

(defun ngit-rev--onion-error (name actual want)
  (ngit-native-write-stderr
   (format "error: %s: expected %s type, but the object dereferences to %s type\n"
           name want actual)))

(declare-function ngit-config-bool "ngit-config" (repo key default))
(declare-function ngit-refname-text "ngit-rev" (name))

(defun ngit-rev--hex-ref-advice ()
  (ngit-native-write-stderr
   "Git normally never creates a ref that ends with 40 hex characters
because it will be ignored when you just specify 40-hex. These refs
may be created by mistake. For example,

  git switch -c $br $(git rev-parse ...)

where \"$br\" is somehow empty and a 40-hex ref is created. Please
examine these refs and maybe delete them. Turn this message off by
running \"git config advice.objectNameWarning false\"\n"))

(defun ngit-rev--warn-ambiguous (name)
  (ngit-native-write-stderr (format "warning: refname '%s' is ambiguous.\n"
                                    (ngit-refname-text name))))

(defun ngit-rev--hex-ref-warning (repo name)
  (when (ngit-config-bool repo "core.warnambiguousrefs" t)
    (ngit-rev--warn-ambiguous name)
    (when (ngit-config-bool repo "advice.objectnamewarning" t)
      (ngit-rev--hex-ref-advice))))

(provide 'ngit-rev-diagnostics)
;;; ngit-rev-diagnostics.el ends here
