;;; ngit-fmt-merge-msg.el --- Format merge messages -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-octopus)
(require 'ngit-rev)
(require 'seq)

(defun ngit-fmt-merge-msg--usage ()
  (ngit--emit
   (concat
    "usage: git fmt-merge-msg [-m <message>] [--log[=<n>] | --no-log] [--file <file>]\n"
    "\n"
    "    --[no-]log[=<n>]      populate log with at most <n> entries from shortlog\n"
    "    -m, --[no-]message <text>\n"
    "                          use <text> as start of message\n"
    "    --[no-]into-name <name>\n"
    "                          use <name> instead of the real target branch\n"
    "    -F, --[no-]file <file>\n"
    "                          file to read from\n\n"))
  (ngit--die-with 129 ""))

(defun ngit-fmt-merge-msg--records (text)
  "Return mergeable (HEX DESCRIPTION) records from FETCH_HEAD TEXT."
  (let (records)
    (dolist (line (split-string text "\n" t))
      (let ((tabs (split-string line "\t" nil)))
        (when (and (>= (length tabs) 3)
                   (string-match-p "\\`[0-9a-f]\\{40,64\\}\\'" (car tabs))
                   (equal (cadr tabs) ""))
          (push (cons (car tabs) (mapconcat #'identity (cddr tabs) "\t")) records))))
    (nreverse records)))

(defun ngit-cmd-fmt-merge-msg (repo args)
  "Format a merge message from FETCH_HEAD input."
  (let ((log-count (ngit--merge-log-config repo))
        (messages nil) (into-name nil) (file nil) (no-message nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help")) (ngit-fmt-merge-msg--usage))
         ((member arg '("--log" "--no-log"))
          (setq log-count (if (equal arg "--log") 20 0)))
         ((string-prefix-p "--log=" arg)
          (let ((value (string-to-number (substring arg 6))))
            (unless (and (> value 0) (equal (number-to-string value) (substring arg 6)))
              (ngit--die-with 129 "fatal: invalid --log value: %s" (substring arg 6)))
            (setq log-count value)))
         ((member arg '("-m" "--message" "--into-name" "-F" "--file"))
          (unless args (ngit--option-missing "fmt-merge-msg" arg))
          (let ((value (pop args)))
            (cond ((member arg '("-m" "--message")) (push value messages))
                  ((equal arg "--into-name") (setq into-name value))
                  (t (setq file value)))))
         ((string-prefix-p "--message=" arg) (push (substring arg 10) messages))
         ((string-prefix-p "--into-name=" arg) (setq into-name (substring arg 13)))
         ((string-prefix-p "--file=" arg) (setq file (substring arg 7)))
         ((equal arg "--no-message") (setq messages nil no-message t))
         ((equal arg "--no-into-name") (setq into-name nil))
         ((equal arg "--no-file") (setq file nil))
         (t (ngit--option-error "fmt-merge-msg" arg "error: unknown option `%s'"
                                (if (string-prefix-p "--" arg) (substring arg 2) arg))))))
    (let* ((text (if file
                     (let ((path (expand-file-name file (ngit-repo-toplevel repo))))
                       (unless (file-exists-p path)
                         (ngit--die-with 128 "fatal: could not open '%s' for reading: No such file or directory" file))
                       (ngit--read-file path))
                   (ngit-native-read-stdin)))
           (records (ngit-fmt-merge-msg--records text))
           ;; A fetch from the current repository is intentionally omitted by
           ;; fmt-merge-msg; merge itself still formats local branch names.
           (records (seq-remove (lambda (record)
                                  (string-suffix-p " of ." (cdr record)))
                                records))
           (descriptions (mapcar #'cdr records))
           (remotes (mapcar #'car records))
           (parsed (mapcar #'ngit-octopus--parse descriptions))
           (names (mapcar (lambda (item) (aref item 2)) parsed))
           (head (ngit-resolve-ref repo "HEAD"))
           (message (ngit-octopus-message repo descriptions head remotes
                                          (and (not no-message) (nreverse messages))
                                          log-count "whitespace" nil into-name names)))
      (when records (ngit--emit message))
      0)))

(provide 'ngit-fmt-merge-msg)
;;; ngit-fmt-merge-msg.el ends here
