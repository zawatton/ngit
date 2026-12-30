;;; ngit-fmt-merge-msg.el --- Format merge messages -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-octopus)
(require 'ngit-rev)
(require 'seq)

(defun ngit-fmt-merge-msg--usage (&optional stderr diagnostic all)
  (let ((usage
         (concat
          "usage: git fmt-merge-msg [-m <message>] [--log[=<n>] | --no-log] [--file <file>]\n"
          "\n"
          "    --[no-]log[=<n>]      populate log with at most <n> entries from shortlog\n"
          (when all "    --[no-]summary[=<n>]  alias for --log (deprecated)\n")
          "    -m, --[no-]message <text>\n"
          "                          use <text> as start of message\n"
          "    --[no-]into-name <name>\n"
          "                          use <name> instead of the real target branch\n"
          "    -F, --[no-]file <file>\n"
          "                          file to read from\n\n")))
    (if stderr (ngit-native-write-stderr (concat diagnostic usage)) (ngit--emit usage)))
  (ngit--die-with 129 ""))

(defun ngit-fmt-merge-msg--records (text)
  "Return mergeable (HEX . DESCRIPTION) records from FETCH_HEAD TEXT."
  (let ((line-number 0) records
        (record (format "\\`\\([0-9a-fA-F]\\{%d\\}\\)\t\\(not-for-merge\\)?\t\\(.+\\)\\'"
                        ngit-hash-hex)))
    (unless (equal text "")
      (dolist (line (split-string (string-remove-suffix "\n" text) "\n" nil))
        (setq line-number (1+ line-number))
        (unless (string-match record line)
          (ngit--die "fatal: error in line %d: %s" line-number line))
        (unless (match-beginning 2)
          (push (cons (downcase (match-string 1 line)) (match-string 3 line)) records))))
    (nreverse records)))

(defun ngit-fmt-merge-msg--ancestor-p (repo ancestor descendant)
  "Whether ANCESTOR is reachable from DESCENDANT's commit parents."
  (let ((pending (and (not (equal ancestor descendant))
                      (ngit-commit-parents repo descendant)))
        (seen (make-hash-table :test 'equal)) found)
    (while (and pending (not found))
      (let ((hex (pop pending)))
        (unless (gethash hex seen)
          (puthash hex t seen)
          (unless (equal hex ancestor)
            (setq pending (append (ngit-commit-parents repo hex) pending)))
          (when (equal hex ancestor) (setq found t)))))
    found))

(defun ngit-cmd-fmt-merge-msg (repo args)
  "Format a merge message from FETCH_HEAD input."
  (let ((log-count (ngit--merge-log-config repo))
        (messages nil) (into-name nil) (file nil) (no-message nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help" "--help-all"))
          (ngit-fmt-merge-msg--usage nil nil (equal arg "--help-all")))
         ((equal arg "--")
          (when args (ngit-fmt-merge-msg--usage t)))
         ((member arg '("--log" "--summary")) (setq log-count 20))
         ((member arg '("--no-log" "--no-summary")) (setq log-count 0))
         ((string-match "\\`--\\(log\\|summary\\)=\\(.*\\)\\'" arg)
          (let ((option (match-string 1 arg)) (value (match-string 2 arg)))
            (unless (string-match-p "\\`[+-]?[0-9]+\\'" value)
              (ngit--die-with 129 "error: option `%s' expects a numerical value" option))
            (setq log-count (string-to-number value))))
         ((member arg '("-m" "--message" "--into-name" "-F" "--file"))
          (unless args (ngit--option-missing "fmt-merge-msg" arg))
          (let ((value (pop args)))
            (cond ((member arg '("-m" "--message")) (push value messages))
                  ((equal arg "--into-name") (setq into-name value))
                  (t (setq file value)))))
         ((string-prefix-p "--message=" arg) (push (substring arg 10) messages))
         ((string-prefix-p "--into-name=" arg) (setq into-name (substring arg 12)))
         ((string-prefix-p "--file=" arg) (setq file (substring arg 7)))
         ((equal arg "--no-message") (setq messages nil no-message t))
         ((equal arg "--no-into-name") (setq into-name nil))
         ((equal arg "--no-file") (setq file nil))
         ((string-prefix-p "--" arg)
          (ngit-fmt-merge-msg--usage
           t (format "error: unknown option `%s'\n" (substring arg 2))))
         ((and (> (length arg) 1) (string-prefix-p "-" arg))
          (ngit-fmt-merge-msg--usage t (format "error: unknown switch `%c'\n" (aref arg 1))))
         (t (ngit-fmt-merge-msg--usage t)))))
    (let* ((text (if file
                     (let ((path (expand-file-name file)))
                       (unless (file-exists-p path)
                         (ngit--die-with 128 "fatal: cannot open '%s': No such file or directory"
                                         (file-relative-name path (ngit-repo-toplevel repo))))
                       (ngit--read-file path))
                   (ngit-native-read-stdin)))
           (head (ngit-resolve-ref repo "HEAD"))
           (records (ngit-fmt-merge-msg--records text))
           (records (if head
                        (seq-remove
                         (lambda (record)
                           (ngit-fmt-merge-msg--ancestor-p repo (car record) head))
                         records)
                      records))
           (descriptions (mapcar #'cdr records))
           (remotes (mapcar #'car records))
           (parsed (mapcar #'ngit-octopus--parse descriptions))
           (names (mapcar (lambda (item) (aref item 2)) parsed))
           (message (ngit-octopus-message repo descriptions head remotes
                                          (and (not no-message) (reverse messages))
                                          log-count "whitespace" nil into-name names)))
      (when (or records messages) (ngit--emit message))
      0)))

(provide 'ngit-fmt-merge-msg)
;;; ngit-fmt-merge-msg.el ends here
