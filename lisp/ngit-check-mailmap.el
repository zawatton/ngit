;;; ngit-check-mailmap.el --- check canonical identities -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-check-mailmap--contact (repo contact)
  "Return Git's canonical display for CONTACT in REPO."
  (if (string-match "\\(.*?\\)[ \t]*<\\([^>]*\\)>" contact)
      (let* ((name (string-trim (match-string 1 contact)))
             (mail (match-string 2 contact))
             (person (ngit-mailmap-person repo name mail)))
        (if (equal (car person) "")
            (concat "<" (cdr person) ">")
          (concat (car person) " <" (cdr person) ">")))
    (let ((person (ngit-mailmap-person repo "" contact)))
      (if (equal (car person) "")
          (concat "<" (cdr person) ">")
        (concat (car person) " <" (cdr person) ">")))))

(defun ngit-check-mailmap--file (repo path)
  "Read mailmap entries from PATH into REPO's current command cache."
  (let ((file (expand-file-name path default-directory)))
    ;; Git treats a mailmap file that does not exist as an empty optional
    ;; source. Preserve errors for paths that exist but are not regular files.
    (when (file-exists-p file)
      (unless (file-regular-p file)
        (ngit--die "fatal: unable to read mailmap file: %s" path))
      (ngit-mailmap--read (ngit--read-file file) ngit--mailmap-cache))))

(defun ngit-cmd-check-mailmap (repo args)
  "Implement Git's check-mailmap command for ARGS."
  (let ((stdin nil) (file nil) (blob nil) (contacts nil) (literal nil))
    (while args
      (let* ((arg (pop args))
             (eqpos (and (string-prefix-p "--" arg) (string-search "=" arg)))
             (name (if eqpos (substring arg 0 eqpos) arg)))
        (cond
         ((and (not literal) (equal arg "--")) (setq literal t))
         ((and (not literal) (equal arg "-h")) (ngit--option-help "check-mailmap"))
         ((and (not literal) (equal name "--stdin")) (setq stdin (not (equal name "--no-stdin"))))
         ((and (not literal) (member name '("--no-mailmap-file" "--no-mailmap-blob"))) nil)
         ((and (not literal) (member name '("--mailmap-file" "--mailmap-blob")))
          (let ((value (if eqpos (substring arg (1+ eqpos))
                         (or (pop args)
                             (ngit--option-missing "check-mailmap" arg)))))
            (if (equal name "--mailmap-file") (setq file value) (setq blob value))))
         ((and (not literal) (equal name "--no-stdin")) (setq stdin nil))
         ((and (not literal) (string-prefix-p "-" arg))
          (ngit--option-error "check-mailmap" arg "error: unknown option `%s'"
                              (if (string-prefix-p "--" arg) (substring arg 2)
                                (substring arg 1))))
         (t (push arg contacts)))))
    (setq contacts (nreverse contacts))
    (when (and (null contacts) (not stdin))
      (ngit--die-with 128 "fatal: no contacts specified"))
    (let ((ngit--mailmap-cache (copy-hash-table (ngit-mailmap-load repo))))
      (when file (ngit-check-mailmap--file repo file))
      (when blob
        (let ((hex (let ((ngit-rev-quietly t))
                     (condition-case nil (ngit-rev-parse repo blob) (error nil)))))
          (when hex
            (let ((obj (ngit-read-object repo (ngit-unhex hex))))
              (if (eq (car obj) 'blob)
                  (ngit-mailmap--read (cdr obj) ngit--mailmap-cache)
                (ngit-native-write-stderr
                 (format "error: mailmap is not a blob: %s\n" blob)))))))
      (when stdin
        (setq contacts
              (append contacts
                      (split-string (ngit-native-read-stdin) "\n" t))))
      (dolist (contact contacts)
        (ngit--emit (ngit-check-mailmap--contact repo contact) "\n")))
    0))

(provide 'ngit-check-mailmap)
;;; ngit-check-mailmap.el ends here
