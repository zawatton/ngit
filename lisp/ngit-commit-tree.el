;;; ngit-commit-tree.el --- Create a commit object -*- lexical-binding: t; -*-

(require 'ngit-commit)
(eval-when-compile (require 'subr-x))

(defun ngit-commit-tree--object (repo name type)
  (let ((hex (or (ngit-rev-try repo name)
                 (ngit--die "fatal: not a valid object name %s" name))))
    (unless (eq (car (ngit-rev-read repo hex)) type)
      (ngit--die "fatal: %s is not a valid '%s' object" hex type))
    hex))

(defun ngit-commit-tree--read-message (file)
  (cond
   ((equal file "-") (ngit-native-read-stdin))
   ((file-directory-p file)
    (ngit--die "fatal: git commit-tree: failed to read '%s': Is a directory" file))
   (t
    (condition-case err
        (ngit--read-file (expand-file-name file))
      (file-error
       (ngit--die "fatal: could not open '%s' for reading: %s"
                  file (or (nth 2 err) "No such file or directory")))))))

(defun ngit-cmd-commit-tree (repo args)
  (unless args (ngit--option-help "commit-tree"))
  (require 'ngit-cli-options)
  (setq args (ngit-cli-options--normalize-long-prefixes "commit-tree" args))
  (let (tree parents message options-ended sign sign-key)
    (while args
      (let ((arg (pop args)))
        (cond
         ((and (not options-ended) (ngit--option-stop-p arg))
          (setq options-ended t))
         ((and (not options-ended) (equal arg "-h"))
          (ngit--option-help "commit-tree"))
         ((and (not options-ended) (string-match "\\`-[pmF]" arg))
          (let* ((option (substring arg 0 2))
                 (value (if (> (length arg) 2) (substring arg 2)
                          (or (pop args) (ngit--option-missing "commit-tree" option)))))
            (pcase option
              ("-p"
               (let ((parent (ngit-commit-tree--object repo value 'commit)))
                 (if (member parent parents)
                     (ngit-native-write-stderr
                      (format "error: duplicate parent %s ignored\n" parent))
                   (push parent parents))))
              ("-m"
               (setq message (concat message (and (> (length message) 0) "\n")
                                     (ngit-refname-bytes value)))
               (unless (or (equal message "") (string-suffix-p "\n" message))
                 (setq message (concat message "\n"))))
              ("-F"
               (setq message (concat message (and (> (length message) 0) "\n")
                                     (ngit-commit-tree--read-message value)))))))
         ((and (not options-ended)
               (or (string-prefix-p "-S" arg) (equal arg "--gpg-sign")
                   (string-prefix-p "--gpg-sign=" arg) (equal arg "--no-gpg-sign")))
          (if (equal arg "--no-gpg-sign")
              (setq sign nil sign-key nil)
            (setq sign t
                  sign-key (cond ((string-prefix-p "--gpg-sign=" arg)
                                  (substring arg (length "--gpg-sign=")))
                                 ((and (string-prefix-p "-S" arg) (> (length arg) 2))
                                  (substring arg 2))))))
         ((and (not options-ended) (string-prefix-p "-" arg) (not (equal arg "-")))
          (ngit--option-error "commit-tree" arg "error: unknown option `%s'"
                              (string-remove-prefix "--" arg)))
         (tree (ngit--die "fatal: must give exactly one tree"))
         (t (setq tree (ngit-commit-tree--object repo arg 'tree))))))
    (unless tree (ngit--die "fatal: must give exactly one tree"))
    (when (= (length message) 0)
      (setq message (ngit-native-read-stdin)))
    (when (string-search "\0" message)
      (ngit--die-with 1 "error: a NUL byte in commit log message not allowed."))
    (let ((data (ngit-i18n-commit-object
                 repo (concat "tree " tree "\n"
                              (mapconcat (lambda (p) (concat "parent " p "\n"))
                                         (nreverse parents) "")
                              "author " (ngit-ident repo "AUTHOR") "\n"
                              "committer " (ngit-ident repo "COMMITTER") "\n"
                              "\n" message))))
      (when sign
        (require 'ngit-sign)
        (setq data (ngit-sign--commit-data repo data sign-key 'commit-tree)))
      (ngit--emit (ngit-hex (ngit-write-object repo "commit" data)) "\n"))
    0))

(provide 'ngit-commit-tree)
