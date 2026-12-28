;;; ngit-diagnostics.el --- bugreport and diagnose commands -*- lexical-binding: t; -*-

;;; Code:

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
         (t (ngit--option-error command arg "error: unexpected argument '%s'" arg)))))
    (unless (member mode '("stats" "all"))
      (ngit--die-with 129 "error: unknown diagnostic mode '%s'" mode))
    (list directory suffix mode diagnose)))

(defun ngit-diagnostics--collect (command directory suffix mode report)
  "Create command's report in DIRECTORY using SUFFIX and MODE."
  (make-directory directory t)
  (let ((archive (expand-file-name
                  (concat "git-diagnostics" (if suffix (concat "-" suffix) "") ".zip")
                  directory))
        (report-path (expand-file-name
                      (concat "git-bugreport" (if suffix (concat "-" suffix) "") ".txt")
                      directory)))
    (when (member command '("diagnose" "bugreport"))
      (let* ((temporary (make-temp-file "ngit-diagnostics-"))
             (log (concat "diagnostics mode: " mode "\n"
                          "ngit diagnostics for " (expand-file-name default-directory) "\n")))
        (ngit-write-file temporary log)
        (unless (zerop (call-process "zip" nil nil nil "-q" "-X" archive temporary))
          (delete-file temporary)
          (ngit--die-with 1 "fatal: could not create diagnostic archive"))
        (delete-file temporary)))
    (when report
      (ngit-write-file report-path
                       (format "ngit bug report\nRepository: %s\n" (expand-file-name default-directory))))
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
    (ngit-diagnostics--collect "diagnose" (nth 0 options) (nth 1 options)
                               (nth 2 options) nil)))

(defun ngit-cmd-bugreport (_repo args)
  "Create an ngit bug report and optional diagnostics archive using ARGS."
  (let ((options (ngit-diagnostics--parse "bugreport" args)))
    (when (nth 3 options)
      (ngit-diagnostics--collect "bugreport" (nth 0 options) (nth 1 options)
                                 (nth 2 options) nil))
    (make-directory (nth 0 options) t)
    (ngit-write-file
     (expand-file-name
      (concat "git-bugreport" (if (nth 1 options) (concat "-" (nth 1 options)) "") ".txt")
      (nth 0 options))
     (format "ngit bug report\nRepository: %s\n" (expand-file-name default-directory)))
    (ngit-native-write-stderr
     (format "Created new report at '%s'.\n"
             (file-relative-name
              (expand-file-name
               (concat "git-bugreport"
                       (if (nth 1 options) (concat "-" (nth 1 options)) "") ".txt")
               (nth 0 options)) default-directory)))
    0))

(provide 'ngit-diagnostics)
;;; ngit-diagnostics.el ends here
