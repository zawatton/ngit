;;; ngit-get-tar-commit-id.el --- get-tar-commit-id for ngit -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-get-tar-commit-id--octal (field)
  "Read tar octal FIELD, returning zero for an invalid value."
  (let ((text (replace-regexp-in-string "[\0 ]+\\\'" "" (decode-coding-string field 'ascii))))
    (if (string-match-p "\\`[0-7]+\\'" text) (string-to-number text 8) 0)))

(defun ngit-cmd-get-tar-commit-id (_repo args)
  "Print the commit id in a pax tar archive read from stdin."
  (unless (null args)
    (ngit-native-write-stderr "usage: git get-tar-commit-id\n")
    (ngit--die-with 129 ""))
  (let ((data (ngit-native-read-stdin)))
    (when (< (length data) 512)
      (ngit--die-with 128 "fatal: git get-tar-commit-id: EOF before reading tar header: %s" (if (= (length data) 0) "No such file or directory" "Success")))
    (if (not (= (aref data 156) ?g)) 1
      (let* ((size (ngit-get-tar-commit-id--octal (substring data 124 136)))
             (payload (substring data 512 (min (length data) (+ 512 size))))
             (at (string-match "\\(?:\\`\\|\n\\)[0-9]+ comment=\\([0-9a-fA-F]+\\)\n" payload)))
        (if (not at) 1
          (let ((id (match-string 1 payload)))
            (if (member (length id) '(40 64)) (progn (princ (concat (downcase id) "\n")) 0) 1)))))))

(provide 'ngit-get-tar-commit-id)
;;; ngit-get-tar-commit-id.el ends here
