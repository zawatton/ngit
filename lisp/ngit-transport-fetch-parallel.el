;;; ngit-transport-fetch-parallel.el --- multi-remote fetch workers -*- lexical-binding: t; -*-

(require 'ngit-transport-process)

(declare-function ngit-transport-kernel--executable "ngit-transport-kernel" ())
(declare-function ngit--emit "ngit-cli" (&rest strings))
(defvar ngit-tr--pulling nil)
(defvar ngit-tr--action)

(defconst ngit-tr--fetch-main
  (expand-file-name "ngit-main.el" (file-name-directory load-file-name)))

(defun ngit-tr--fetch-parallel-url (repo remote)
  "Return the display URL for REMOTE in REPO."
  (let ((url (if (member remote (ngit-remote--names repo))
                 (let (first)
                   (dolist (value (ngit-config-get-all repo (concat "remote." remote ".url")))
                     (if (equal value "") (setq first nil)
                       (unless first (setq first value))))
                   (or first remote))
               remote)))
    (ngit-tr--display-url
     (if (string-suffix-p ".git" url) (substring url 0 -4) url))))

(defun ngit-tr--fetch-parallel-order-head (repo remotes old)
  "Put parallel fetch entries in REMOTES order after OLD content."
  (let* ((file (expand-file-name "FETCH_HEAD" (ngit-repo-gitdir repo)))
         (lines (if (file-exists-p file)
                    (split-string (ngit--read-file file) "\n" t) nil))
         (ordered nil))
    (dolist (remote remotes)
      (let ((needle (concat " of " (ngit-tr--fetch-parallel-url repo remote)))
            (matched nil))
        (dolist (line lines)
          (when (string-match-p (regexp-quote needle) line)
            (push line matched)))
        (setq matched (nreverse matched)
              ordered (nconc ordered matched)
              lines (seq-remove (lambda (line) (string-match-p (regexp-quote needle) line)) lines))))
    (ngit-write-file file
                     (concat (or old "")
                             (mapconcat #'identity (append ordered lines) "\n")
                             (if (or ordered lines) "\n" "")))))

(defun ngit-tr--fetch-parallel (repo remotes jobs quiet porcelain options)
  "Fetch REMOTES with at most JOBS independent client processes."
  (require 'ngit-transport-kernel)
  (let* ((runtime (ngit-transport-kernel--executable))
         (max-jobs (if (= jobs 0) (max 1 (num-processors)) jobs))
         (fetch-head (expand-file-name "FETCH_HEAD" (ngit-repo-gitdir repo)))
         (write-head (not (or (member "--no-write-fetch-head" options)
                              (member "--dry-run" options))))
         (old-fetch-head (and write-head (file-exists-p fetch-head)
                              (ngit--read-file fetch-head)))
         (result 0))
    (ngit-transport--parallel-clients
     remotes max-jobs
     (lambda (remote log)
       (let* ((tagopt (and (member remote (ngit-remote--names repo))
                           (ngit-config-get repo (concat "remote." remote ".tagOpt"))))
              (args (append '("-c" "fetch.bundleURI=")
                            (when tagopt
                              (list "-c" (concat "remote." remote ".tagOpt=" tagopt)))
                            '("fetch") options '("--end-of-options") (list remote)))
              (command (append (list runtime "--load" ngit-tr--fetch-main "--" "--@")
                               (mapcar (lambda (arg) (concat "@" arg)) args)))
              (process-environment (copy-sequence process-environment)))
         (unless (or quiet porcelain)
           (ngit--emit (format "Fetching %s\n" remote))
           (ngit--flush))
         (when ngit-tr--pulling
           (setenv "GIT_REFLOG_ACTION" (ngit-refname-bytes ngit-tr--action)))
         (condition-case failure
             (ngit-transport--spawn-log command process-environment default-directory log)
           (ngit-fatal
            (ngit-write-file log (concat (cadr failure) "\n"))
            1))))
     (lambda (remote status log)
       (when log (ngit-native-write-stderr log))
       (unless (= status 0)
         (setq result 1)
         (ngit-native-write-stderr (format "could not fetch '%s' (exit code: %d)\n" remote status)))))
    (when write-head (ngit-tr--fetch-parallel-order-head repo remotes old-fetch-head))
    result))


(provide 'ngit-transport-fetch-parallel)
;;; ngit-transport-fetch-parallel.el ends here
