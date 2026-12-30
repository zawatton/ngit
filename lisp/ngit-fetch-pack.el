;;; ngit-fetch-pack.el --- fetch-pack command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport)

(defun ngit-fetch-pack--usage ()
  (ngit--die-with 129 "usage: git fetch-pack [--all] [--stdin] [--quiet | -q] [--keep | -k] [--thin] [--include-tag] [--upload-pack=<git-upload-pack>] [--depth=<n>] [--no-progress] [--diag-url] [-v] [<host>:]<directory> [<refs>...]"))

(defun ngit-fetch-pack--keep-message ()
  "Return the lock file message for a pack retained by fetch-pack."
  (let ((host (cond ((file-readable-p "/proc/sys/kernel/hostname")
                     (string-trim (ngit--read-file "/proc/sys/kernel/hostname")))
                    ((fboundp 'system-name) (system-name))
                    (t "localhost"))))
    (format "fetch-pack %d on %s\n" (emacs-pid) host)))

(defun ngit-cmd-fetch-pack (repo args)
  "Fetch objects and print requested refs using the options in ARGS."
  (let (remote refs all stdin quiet no-progress keep
        (ngit-tr--upload-program nil)
        (ngit-tr--transport-verbose nil)
        (ngit-tr--include-tag nil)
        (ngit-tr--fetch-progress nil)
        (ngit-tr--thin-pack nil)
        (ngit-tr--keep-received-pack nil)
        (ngit-tr--kept-pack nil)
        (ngit-tr--depth nil)
        (ngit-tr--depth-relative nil)
        (ngit-tr--shallow-since nil)
        (ngit-tr--shallow-exclude nil)
        (ngit-tr--server-options nil)
        (ngit-tr--filter nil)
        (ngit-tr--update-shallow nil))
    (while (and args (null remote))
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help")) (ngit-fetch-pack--usage))
         ((equal arg "--all") (setq all t))
         ((equal arg "--stdin") (setq stdin t))
         ((member arg '("-q" "--quiet")) (setq quiet t))
         ((member arg '("-v" "--verbose")) (setq ngit-tr--transport-verbose t))
         ((member arg '("-k" "--keep")) (setq keep t))
         ((equal arg "--thin") (setq ngit-tr--thin-pack t))
         ((equal arg "--include-tag") (setq ngit-tr--include-tag t))
         ((equal arg "--update-shallow") (setq ngit-tr--update-shallow t))
         ((equal arg "--no-progress") (setq no-progress t))
         ((equal arg "--progress") (setq no-progress nil))
         ((ngit-tr--shallow-option-p arg)
          (setq args (ngit-tr--shallow-option repo "fetch-pack" arg args)))
         ((or (equal arg "--server-option") (string-prefix-p "--server-option=" arg))
          (setq args (ngit-tr--parse-server-option arg args)))
         ((or (equal arg "--filter") (string-prefix-p "--filter=" arg))
          (require 'ngit-filter-spec)
          (let ((spec (if (equal arg "--filter") (pop args) (substring arg 9))))
            (unless spec (ngit--option-missing "fetch-pack" "--filter"))
            (setq ngit-tr--filter (ngit-filter-spec-add ngit-tr--filter spec))))
         ((equal arg "--upload-pack")
          (setq ngit-tr--upload-program
                (or (pop args) (ngit--option-missing "fetch-pack" arg))))
         ((string-prefix-p "--upload-pack=" arg)
          (setq ngit-tr--upload-program (substring arg 14)))
         ((equal arg "--") (setq remote (pop args)))
         ((string-prefix-p "-" arg) (ngit-fetch-pack--usage))
         (t (setq remote arg)))))
    (unless remote (ngit-fetch-pack--usage))
    (when keep (setq ngit-tr--keep-received-pack (ngit-fetch-pack--keep-message)))
    (setq refs (mapcar #'ngit-refname-bytes
                       (append args
                               (when stdin
                                 (split-string (ngit-native-read-stdin) "[\r\n]+" t))))
          ngit-tr--server-options (nreverse ngit-tr--server-options)
          ngit-tr--fetch-progress (if (or quiet no-progress) 'no t)
          ngit-tr--upload-program
          (or ngit-tr--upload-program
              (ngit-config-get repo (concat "remote." remote ".uploadpack"))))
    (let* ((url (ngit-tr--url repo remote))
           (conn (ngit-tr--open-upload repo url)))
      (unwind-protect
          (let* ((adv (ngit-tr--advertise conn))
                 (available (seq-filter (lambda (ref) (nth 1 ref)) (car adv)))
                 (selected (seq-filter
                            (lambda (ref)
                              (and (not (string-suffix-p "^{}" (car ref)))
                                   (or all (member (car ref) refs))))
                            available))
                 (missing (seq-remove (lambda (name) (assoc name available))
                                      (sort (delete-dups refs) #'string<))))
            (ngit-tr--receive repo conn adv (mapcar #'cadr selected))
            (when ngit-tr--kept-pack
              (ngit--emit "keep\t" ngit-tr--kept-pack "\n"))
            (dolist (name missing)
              (ngit-native-write-stderr (format "error: no such remote ref %s\n" name)))
            (dolist (ref selected)
              (ngit--emit (nth 1 ref) " " (car ref) "\n"))
            (if (and selected (null missing)) 0 1))
        (ngit-tr--finish-write conn)
        (ngit-tr--close conn)))))

(provide 'ngit-fetch-pack)
;;; ngit-fetch-pack.el ends here
