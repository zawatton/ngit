;;; ngit-request-pull.el --- request-pull command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-cli-usage)
(require 'ngit-log)

(declare-function ngit-cmd-ls-remote "ngit-transport" (repo args))

(defun ngit-request-pull--resolve-revision (repo rev &optional end)
  "Resolve REV for request-pull, with Git's start and end diagnostics."
  (condition-case nil
      (ngit-rev-parse repo rev)
    (error
     (when end
       (ngit-native-write-stderr (format "fatal: No such ref: %s\n" rev)))
     (ngit--die-with (if end 1 128) "fatal: Not a valid revision: %s" rev))))

(defun ngit-request-pull--remote-has-end-p (repo url end end-hex)
  "Whether local repository URL advertises END as END-HEX.
Use ngit's ls-remote implementation for non-local URLs."
  (let ((path (expand-file-name url default-directory)))
    (if (file-directory-p path)
      (condition-case nil
          (ngit-with-other-repo
            (let ((remote (ngit-discover path)))
              (let* ((hex (ngit-rev-parse remote end))
                     (obj (ngit-read-object remote (ngit-unhex hex))))
                (let ((match (equal (if (eq (car obj) 'tag)
                                        (ngit-peel remote hex 'commit) hex)
                                    end-hex)))
                  (when (and (not match) (string-match-p "~" end))
                    (ngit-native-write-stderr (format "fatal: No such ref: %s\n" end)))
                  match))))
        (error
         (when (string-match-p "~" end)
           (ngit-native-write-stderr (format "fatal: No such ref: %s\n" end)))
         nil))
      (condition-case nil
          (progn
            (require 'ngit-transport)
            (let ((refs (ngit--collect-output
                         (lambda () (ngit-cmd-ls-remote repo (list "--refs" url)))
                         (lambda (parts) (apply #'concat parts)))))
              (seq-some (lambda (line)
                          (string-prefix-p (concat end-hex "\t") line))
                        (split-string refs "\n" t))))
        (error nil)))))

(defun ngit-cmd-request-pull (repo args)
  "Implement request-pull summaries and optional patches for REPO and ARGS."
  (let ((bad nil) (patch nil) (empty (null args)) (original (copy-sequence args)))
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "-h") (ngit--option-help "request-pull"))
         ;; In the equal-tip case there are no commits to print as a patch,
         ;; but Git still accepts -p and produces the ordinary request text.
         ((equal arg "-p")
          (setq patch t original (delete "-p" original)))
         ((and (string-prefix-p "-" arg) (not (equal arg "-")))
          (setq bad arg))))
      (when bad
        (ngit-native-write-stderr
         (format "error: unknown option `%s'\n"
                 (substring bad (if (string-prefix-p "--" bad) 2 1))))
        (ngit-native-write-stderr (ngit-cli--usage-text "request-pull"))
        (ngit--die-with 129 "")))
    (when (or (< (length original) 2) (> (length original) 3))
      (princ (ngit-cli--usage-text "request-pull"))
      (ngit--die-with 1 ""))
    (if empty
        (progn
          (princ (ngit-cli--usage-text "request-pull"))
          1)
      (let* ((start (nth 0 original))
             (url (nth 1 original))
             (end-input (or (nth 2 original) "HEAD"))
             (colon (string-match ":" end-input))
             (end (if colon (substring end-input 0 colon) end-input))
             (remote-end (if colon (substring end-input (1+ colon)) end))
             (start-hex (ngit-request-pull--resolve-revision repo start))
             (end-hex-raw (ngit-request-pull--resolve-revision repo end t))
             (end-raw-object (ngit-read-object repo (ngit-unhex end-hex-raw)))
             (end-hex (if (eq (car end-raw-object) 'tag)
                          (ngit-peel repo end-hex-raw 'commit) end-hex-raw))
             (end-label (cond
                         ((not (nth 2 original)) "")
                         ((and (not colon)
                               (ngit-resolve-ref repo (concat "refs/tags/" end)))
                          (concat "tags/" end))
                         (colon remote-end)
                         (t end)))
             (start-obj (ngit-read-object repo (ngit-unhex start-hex)))
             (start-parsed (ngit-parse-commit (cdr start-obj)))
             (start-author (ngit--split-ident (ngit-header start-parsed "committer")))
             (start-subject (car (split-string (plist-get start-parsed :message) "\n")))
             (start-date (ngit-show-date (nth 1 start-author) (nth 2 start-author) '(iso)))
             (remote-match (ngit-request-pull--remote-has-end-p repo url remote-end end-hex)))
        (let* ((obj (ngit-read-object repo (ngit-unhex end-hex)))
               (parsed (ngit-parse-commit (cdr obj)))
               (author (ngit--split-ident (ngit-header parsed "committer")))
               (subject (car (split-string (plist-get parsed :message) "\n")))
               (date (ngit-show-date (nth 1 author) (nth 2 author) '(iso))))
          (let ((tag-message
                 (and (eq (car end-raw-object) 'tag)
                      (let* ((data (cdr end-raw-object))
                             (separator (string-match "\n\n" data)))
                        (and separator (substring data (+ separator 2)))))))
          (ngit--emit
           (format "The following changes since commit %s:\n\n  %s (%s)\n\n"
                   start-hex start-subject start-date)
           (format "are available in the Git repository at:\n\n  %s %s\n\n"
                   url end-label)
           (format "for you to fetch changes up to %s:\n\n  %s (%s)\n\n"
                   end-hex subject date)
           "----------------------------------------------------------------\n")
          (when tag-message
            (ngit--emit tag-message (if (string-suffix-p "\n" tag-message) "" "\n")
                        "\n----------------------------------------------------------------\n"))
          (unless (equal start-hex end-hex)
            (require 'ngit-shortlog)
            (require 'ngit-diff)
            (ngit-shortlog-run repo (list (concat start ".." end)))
            (ngit-cmd-diff repo (list "--stat" "--summary" start end))
            (when patch
              (ngit--emit "\n")
              (ngit-cmd-diff repo (list start end))))
          (unless remote-match
            (ngit-native-write-stderr
             (format (concat "warn: No match for commit %s found at %s\n"
                             "warn: Are you sure you pushed '%s' there?\n")
                     end-hex url end)))
          (if remote-match 0 1)))))))

(provide 'ngit-request-pull)
;;; ngit-request-pull.el ends here
