;;; ngit-transport-fetch-parallel.el --- multi-remote fetch workers -*- lexical-binding: t; -*-

(require 'ngit-transport-process)

(declare-function ngit-transport-kernel--executable "ngit-transport-kernel" ())
(declare-function ngit--emit "ngit-cli" (&rest strings))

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
         (directory (make-temp-file "ngit-fetch-" t))
         (fetch-head (expand-file-name "FETCH_HEAD" (ngit-repo-gitdir repo)))
         (old-fetch-head (and (file-exists-p fetch-head)
                              (ngit--read-file fetch-head)))
         (remote-order (copy-sequence remotes))
         (base (append '("-c" "fetch.bundleURI=" "fetch") options '("--end-of-options")))
         (serial 0) (result 0) pending)
    (unwind-protect
        (while (or remotes pending)
          (while (and remotes (< (length pending) max-jobs))
            (let* ((remote (pop remotes))
                   (log (expand-file-name (number-to-string serial) directory))
                   (command
                    (append
                     (list "/bin/sh" "-c" "out=$1; shift; exec \"$@\" >\"$out\" 2>&1"
                           "ngit-fetch" log runtime "--load" ngit-tr--fetch-main "--" "--@")
                     (mapcar (lambda (arg) (concat "@" arg)) (append base (list remote))))))
              (setq serial (1+ serial))
              (unless (or quiet porcelain) (ngit--emit (format "Fetching %s\n" remote)))
              ;; A file per child keeps stdout and stderr grouped without
              ;; filling a pipe while another child's output is being printed.
              (condition-case err
                  (let ((conn (ngit-transport--spawn command process-environment
                                                    default-directory 'inherit t)))
                    (setq pending (nconc pending (list (list remote log conn)))))
                (ngit-fatal
                 (setq result 1)
                 (ngit-native-write-stderr
                  (format "%s\nerror: could not fetch %s\n" (cadr err) remote))))))
          (when pending
            (let* ((task (car pending))
                   (remote (nth 0 task))
                   (log (nth 1 task))
                   (status (ngit-transport-close (nth 2 task))))
              (pop pending)
              (when (file-exists-p log)
                (ngit-native-write-stderr (ngit--read-file log)))
              (unless (= status 0)
                (setq result 1)
                (ngit-native-write-stderr
                 (format "could not fetch '%s' (exit code: %d)\n" remote status))))))
      (unless (or (member "--no-write-fetch-head" options)
                  (member "--dry-run" options))
        (ngit-tr--fetch-parallel-order-head repo remote-order old-fetch-head))
      (dolist (task pending) (ngit-transport-close (nth 2 task)))
      (delete-directory directory t))
    result))

(provide 'ngit-transport-fetch-parallel)
;;; ngit-transport-fetch-parallel.el ends here
