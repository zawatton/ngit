;;; ngit-tool.el --- shared external diff and merge tool support -*- lexical-binding: t; -*-

(defun ngit-tool--executable-p (program)
  "Whether PROGRAM names an executable or can be found in PATH."
  (if (string-search "/" program)
      (and (file-executable-p program) (not (file-directory-p program)))
    (seq-some
     (lambda (directory)
       (let ((path (expand-file-name program (if (equal directory "") "." directory))))
         (and (file-executable-p path) (not (file-directory-p path)))))
     (split-string (or (getenv "PATH") "") path-separator))))

(defun ngit-tool--configured-commands (repo mode)
  "Return the configured tool command descriptions for MODE in REPO."
  (let ((pattern (concat "\\`" (if (eq mode 'diff) "\\(?:diff\\|merge\\)tool" "mergetool")
                         "\\.\\(.+\\.cmd\\)\\'"))
        (commands nil))
    (dolist (entry (ngit-config-entries repo))
      (when (string-match pattern (car entry))
        (push (concat (match-string 1 (car entry)) " "
                      (if (stringp (cdr entry)) (cdr entry) ""))
              commands)))
    (sort (delete-dups commands) #'string-lessp)))

(defun ngit-tool--read-response ()
  "Read one response line, returning its first byte or the symbol `eof'.
Return a newline byte for an empty line."
  (let* ((owner (nl-ffi-memory-allocate 1))
         (addr (nl-ffi-memory-address owner))
         (first nil)
         (done nil))
    (unwind-protect
        (while (not done)
          (let ((n (ngit-native-fd-read 0 addr 1)))
            (cond
             ((= n -4))
             ((<= n 0) (setq done 'eof))
             (t
              (let ((byte (aref (ptr-read-bytes addr 1) 0)))
                (if (= byte ?\n) (setq done t)
                  (unless first (setq first byte))))))))
      (nl-ffi-memory-release owner))
    (or first (if (eq done 'eof) 'eof ?\n))))

(provide 'ngit-tool)
