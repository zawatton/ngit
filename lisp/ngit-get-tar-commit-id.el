;;; ngit-get-tar-commit-id.el --- get-tar-commit-id for ngit -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-cmd-get-tar-commit-id (_repo args)
  "Print the commit id in a pax tar archive read from stdin."
  (unless (null args)
    (if (member "-h" args)
        (ngit-native-write-stderr "usage: git get-tar-commit-id\n")
      (ngit-native-write-stderr "usage: git get-tar-commit-id\n"))
    (ngit--die-with 129 ""))
  (let* ((data (ngit-native-read-stdin)) (at (string-search "comment=" data)))
    (when (< (length data) 512)
      (ngit--die-with 128 "fatal: git get-tar-commit-id: EOF before reading tar header: Success"))
    (when at
      (let* ((start (+ at 8)) (end (or (ngit--byte-pos data ?\n start) (length data)))
             (id (substring data start end)))
        (when (and (member (length id) '(40 64))
                   (string-match-p "\\`[0-9a-fA-F]+\\'" id))
          (princ (concat (downcase id) "\n")))))
    0))

(provide 'ngit-get-tar-commit-id)
;;; ngit-get-tar-commit-id.el ends here
