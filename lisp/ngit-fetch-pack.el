;;; ngit-fetch-pack.el --- fetch-pack command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport)

(defvar ngit-tr--fetch-pack-mode nil)

(defun ngit-fetch-pack--usage ()
  (ngit-native-write-stderr "usage: git fetch-pack [--all] [--stdin] [--quiet | -q] [--keep | -k] [--thin] [--include-tag] [--upload-pack=<git-upload-pack>] [--depth=<n>] [--no-progress] [--diag-url] [-v] [<host>:]<directory> [<refs>...]\n")
  (ngit--die-with 129 ""))

(defun ngit-fetch-pack--selected (refs wanted all)
  "Select advertised REFS matching WANTED, or all refs when ALL is non-nil."
  (if (or all (null wanted)) refs
    (seq-filter
     (lambda (ref)
       (or (member (car ref) wanted)
           (and (string-prefix-p "refs/heads/" (car ref))
                (member (substring (car ref) 11) wanted))
           (and (string-prefix-p "refs/tags/" (car ref))
                (member (substring (car ref) 10) wanted))))
     refs)))

(defun ngit-cmd-fetch-pack (repo args)
  "Fetch objects and print requested refs using the options in ARGS."
  (let (remote refs fetch-options all upload-program no-progress)
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help")) (ngit-fetch-pack--usage))
         ((equal arg "--all") (setq all t))
         ((member arg '("-q" "--quiet")) (push "--quiet" fetch-options))
         ((member arg '("-v" "--verbose")) (push "--verbose" fetch-options))
         ((member arg '("-k" "--keep")) nil)
         ((member arg '("--thin" "--no-thin" "--include-tag")) nil)
         ((equal arg "--no-progress") (setq no-progress t))
         ((equal arg "--progress") (setq no-progress nil))
         ((or (string-prefix-p "--depth=" arg)
              (string-prefix-p "--deepen=" arg)
              (string-prefix-p "--shallow-since=" arg)
              (string-prefix-p "--shallow-exclude=" arg)
              (string-prefix-p "--filter=" arg)
              (string-prefix-p "--server-option=" arg))
          (push arg fetch-options))
         ((member arg '("--depth" "--deepen" "--shallow-since" "--shallow-exclude"
                        "--filter" "--server-option"))
          (push (concat arg "=" (or (pop args) (ngit--option-missing "fetch-pack" arg)))
                fetch-options))
         ((equal arg "--upload-pack")
          (setq upload-program (or (pop args) (ngit--option-missing "fetch-pack" arg))))
         ((string-prefix-p "--upload-pack=" arg)
          (setq upload-program (substring arg 14)))
         ((and (string-prefix-p "-" arg) (not (equal arg "-")))
          (ngit--die-with 129 "error: unknown option `%s'" arg))
         ((null remote) (setq remote arg))
         (t (push arg refs)))))
    (unless remote (ngit-fetch-pack--usage))
    (when (and all refs)
      (ngit--die-with 129 "error: --all does not take any ref names"))
    (let* ((url (ngit-tr--url repo remote))
           (ngit-tr--upload-program
            (or upload-program (and repo (ngit-config-get repo (concat "remote." remote ".uploadpack")))))
           (conn (ngit-tr--open-upload repo url))
           (advertised (unwind-protect
                           (car (ngit-tr--advertise conn))
                         (ngit-tr--finish-write conn)
                         (ngit-tr--close conn)))
           (selected (ngit-fetch-pack--selected advertised (nreverse refs) all))
           (wanted (mapcar (lambda (ref) (concat (car ref) ":")) selected))
           (fetch-args (append (nreverse fetch-options)
                               (unless (or no-progress (member "--quiet" fetch-options))
                                 '("--progress"))
                               (when upload-program (list (concat "--upload-pack=" upload-program)))
                               '("--no-write-fetch-head" "--no-auto-gc")
                               (list remote) wanted))
           (ngit-tr--fetch-pack-mode t)
           (status (let ((ngit--out nil)
                         (process-environment (copy-sequence process-environment)))
                     (setenv "NGIT_INLINE_UPLOAD" "0")
                     (if (and (null selected) refs)
                         (progn
                           (ngit-native-write-stderr
                            (format "error: no such remote ref %s\n" (car (nreverse refs))))
                           1)
                       (ngit-cmd-fetch repo fetch-args)))))
      (when (= status 0)
        (dolist (ref selected)
          (when (nth 1 ref)
            (ngit--emit (nth 1 ref) " " (car ref) "\n")
            (when (nth 3 ref)
              (ngit--emit (nth 3 ref) " " (car ref) "^{}\n")))))
      status)))

(provide 'ngit-fetch-pack)
;;; ngit-fetch-pack.el ends here
