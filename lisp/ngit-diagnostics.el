;;; ngit-diagnostics.el --- bugreport and diagnose commands -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-version)

(defun ngit-diagnostics--loose-count (repo)
  "Return the number of loose objects currently in REPO."
  (let ((objects (expand-file-name "objects" (ngit-repo-commondir repo)))
        (count 0))
    (dolist (fanout (directory-files objects nil "\\`[0-9a-f][0-9a-f]\\'"))
      (setq count (+ count (hash-table-count (ngit-loose-names repo fanout)))))
    count))

(defun ngit-diagnostics--parse (command args)
  "Parse COMMAND's output options from ARGS."
  (let ((directory ".") (suffix (format-time-string "%Y-%m-%d-%H%M"))
        (mode "stats") (diagnose nil))
    (when (equal command "bugreport") (setq diagnose nil))
    (while args
      (let* ((arg (pop args))
             (eqpos (and (string-prefix-p "--" arg) (string-search "=" arg)))
             (name (if eqpos (substring arg 0 eqpos) arg))
             (value (and eqpos (substring arg (1+ eqpos)))))
        (cond
         ((equal arg "-h") (ngit--option-help command))
         ((member name '("-o" "--output-directory"))
          (setq directory (or value (pop args)
                              (ngit--option-missing command arg))))
         ((member name '("-s" "--suffix"))
          (setq suffix (or value (pop args) (ngit--option-missing command arg))))
         ((equal name "--no-suffix") (setq suffix nil))
         ((and (equal command "bugreport") (equal name "--diagnose"))
          (setq diagnose t mode (or value "stats")))
         ((and (equal command "bugreport") (equal name "--no-diagnose"))
          (setq diagnose nil))
         ((and (equal command "diagnose") (equal name "--mode"))
          (setq mode (or value (pop args) (ngit--option-missing command arg))))
         ((string-prefix-p "-" arg)
          (ngit--option-error command arg "error: unknown option `%s'"
                              (if (string-prefix-p "--" arg)
                                  (substring arg 2) (substring arg 1))))
         (t (ngit--die-with 129 "error: unknown argument `%s'" arg)))))
    (unless (member mode '("stats" "all"))
      (ngit--die-with 129 "error: invalid --mode value '%s'" mode))
    (list directory suffix mode diagnose)))

(defun ngit-diagnostics--summary (repo mode)
  "Return local diagnostic text for REPO and MODE."
  (let* ((refs (ngit-list-refs repo "refs/"))
         (packs (ngit-repo-packs repo))
         (head (ngit-read-ref repo "HEAD"))
         (text (format (concat "ngit diagnostics\n"
                               "Generated: %s\n"
                               "ngit version: %s\n"
                               "Runtime: %s\n"
                               "System: %s (%s)\n"
                               "Repository: %s\n"
                               "Git directory: %s\n"
                               "Common directory: %s\n"
                               "Object format: %s\n"
                               "HEAD: %s\n"
                               "Reference count: %d\n"
                               "Pack count: %d\n"
                               "Mode: %s\n")
                       (format-time-string "%Y-%m-%d %H:%M:%S %z")
                       ngit-version-string emacs-version system-name system-type
                       (expand-file-name default-directory)
                       (ngit-repo-gitdir repo) (ngit-repo-commondir repo)
                       (or (ngit-config-get repo "extensions.objectformat") "sha1")
                       (or head "(unborn or detached)") (length refs) (length packs) mode)))
    (if (equal mode "all")
        (concat text "\nReferences:\n"
                (mapconcat (lambda (ref) (format "%s %s\n" (nth 1 ref) (car ref))) refs ""))
      text)))

(defun ngit-diagnostics--collect (repo command directory suffix mode report)
  "Create command's report in DIRECTORY using SUFFIX and MODE."
  (make-directory directory t)
  (let* ((packs (ngit-repo-packs repo))
         (archive (expand-file-name
                  (concat "git-diagnostics" (if suffix (concat "-" suffix) "") ".zip")
                  directory))
        (report-path (expand-file-name
                      (concat "git-bugreport" (if suffix (concat "-" suffix) "") ".txt")
                      directory)))
    (when (member command '("diagnose" "bugreport"))
      (let* ((temporary (make-temp-file "ngit-diagnostics-" t))
             (summary (expand-file-name "diagnostics.log" temporary))
             (objects (expand-file-name "objects-local.txt" temporary))
             (packs-file (expand-file-name "packs-local.txt" temporary))
             (refs (expand-file-name "refs.txt" temporary))
             (ngit--diagnostic-text (ngit-diagnostics--summary repo mode))
             (default-directory temporary))
        (unwind-protect
            (progn
              (ngit-write-file summary ngit--diagnostic-text)
              (ngit-write-file objects
                               (format "Loose objects: %d\n" (ngit-diagnostics--loose-count repo)))
              (ngit-write-file packs-file
                               (mapconcat (lambda (pack) (concat pack "\n")) packs ""))
              (when (equal mode "all")
                (ngit-write-file refs
                                 (or (and (string-match "\nReferences:\n\\(.*\\)\\'" ngit--diagnostic-text)
                                          (match-string 1 ngit--diagnostic-text)) "")))
              (unless (zerop
                       (if (equal mode "all")
                           (call-process "zip" nil nil nil "-q" "-X" archive
                                         "diagnostics.log" "objects-local.txt"
                                         "packs-local.txt" "refs.txt")
                         (call-process "zip" nil nil nil "-q" "-X" archive
                                       "diagnostics.log" "objects-local.txt" "packs-local.txt")))
                (ngit--die-with 1 "fatal: could not create diagnostic archive")))
          (delete-directory temporary t))))
    (when report
      (ngit-write-file report-path
                       (concat "ngit bug report\n"
                               (ngit-diagnostics--summary repo mode)
                               "\nPlease describe what you expected and what happened.\n")))
    (ngit--emit "Collecting diagnostic info\n\n")
    (ngit-native-write-stderr
     (format "\nDiagnostics complete.\nAll of the gathered info is captured in '%s'\n"
             (file-relative-name archive default-directory)))
    (when report
      (ngit--emit (format "Created new report at '%s'.\n"
                          (file-relative-name report-path default-directory))))
    0))

(defun ngit-cmd-diagnose (_repo args)
  "Create an ngit diagnostics archive using ARGS."
  (let ((options (ngit-diagnostics--parse "diagnose" args)))
(ngit-diagnostics--collect _repo "diagnose" (nth 0 options) (nth 1 options)
                               (nth 2 options) nil)))

(defun ngit-cmd-bugreport (_repo args)
  "Create an ngit bug report and optional diagnostics archive using ARGS."
  (let ((options (ngit-diagnostics--parse "bugreport" args)))
    (when (nth 3 options)
      (ngit-diagnostics--collect _repo "bugreport" (nth 0 options) (nth 1 options)
                                 (nth 2 options) nil))
    (let ((report
           (expand-file-name
            (concat "git-bugreport" (if (nth 1 options) (concat "-" (nth 1 options)) "") ".txt")
            (nth 0 options))))
      (make-directory (nth 0 options) t)
      (when (file-exists-p report)
        (ngit--die-with 128 "fatal: unable to create '%s': File exists"
                        (file-relative-name report default-directory)))
      (ngit-write-file
       report
       (concat "Thank you for filling out a Git bug report!\n"
               "Please answer the following questions to help us understand your issue.\n\n"
               "What did you do before the bug happened? (Steps to reproduce your issue)\n\n"
               "What did you expect to happen? (Expected behavior)\n\n"
               "What happened instead? (Actual behavior)\n\n"
               "What's different between what you expected and what actually happened?\n\n"
               "Anything else you want to add:\n\n"
               "Please review the rest of the bug report below.\n\n"
               (ngit-diagnostics--summary _repo (nth 2 options))
               "\nPlease describe what you expected and what happened.\n"))
    (ngit-native-write-stderr
     (format "Created new report at '%s'.\n"
             (file-relative-name report default-directory)))
      (require 'ngit-editor)
      (when (and (ngit-editor-command _repo)
                 (not (zerop (ngit-editor-run _repo report))))
        (ngit--die-with 1 "fatal: editor failed")))
    0))

(provide 'ngit-diagnostics)
;;; ngit-diagnostics.el ends here
