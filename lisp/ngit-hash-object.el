;;; ngit-hash-object.el --- Hash files with optional clean conversion -*- lexical-binding: t; -*-

(require 'ngit-write)

(defconst ngit-hash-object--usage
  "usage: git hash-object [-t <type>] [-w] [--path=<file> | --no-filters]
                       [--stdin [--literally]] [--] <file>...
   or: git hash-object [-t <type>] [-w] --stdin-paths [--no-filters]

    -t <type>             object type
    -w                    write the object into the object database
    --[no-]stdin          read the object from stdin
    --[no-]stdin-paths    read file names from stdin
    --no-filters          store file as is without filters
    --filters             opposite of --no-filters
    --[no-]literally      just hash any random garbage to create corrupt objects for debugging Git
    --[no-]path <file>    process file as it were from this path

")

(defun ngit-cmd-hash-object (repo args)
  (let ((write nil) (type "blob") (filters t) (path nil) (files nil))
    (while args
      (let ((a (pop args)))
        (cond ((string= a "-w") (setq write t))
              ((string= a "-t") (setq type (pop args)))
              ((string= a "--no-filters") (setq filters nil))
              ((string= a "--filters") (setq filters t))
              ((string= a "--no-path") (setq path nil))
              ((string= a "--path") (setq path (or (pop args) (ngit--option-missing "hash-object" a))))
              ((string-prefix-p "--path=" a) (setq path (substring a 7)))
              ((ngit--option-stop-p a) (setq files (append (reverse args) files) args nil))
              ((and (not (string= a "-")) (string-prefix-p "-" a))
               (ngit--option-error "hash-object" a "error: unknown option '%s'" a)
               (ngit--die "ngit: hash-object: unsupported option %s" a))
              (t (push a files)))))
    (when (and path (not filters))
      (ngit-native-write-stderr
       (concat "error: Can't use --path with --no-filters\n" ngit-hash-object--usage))
      (ngit--die-with 129 ""))
    (ngit-config-entries repo)
    ;; Git's hash-object applies filters without initializing its index.
    (let ((ngit-convert-ignore-index-crlf t))
      (dolist (f (nreverse files))
        (let* ((data (condition-case err
                         (ngit--read-file (expand-file-name f))
                       (file-missing
                        (ngit--die "fatal: could not open '%s' for reading: No such file or directory" f))
                       (file-error
                        (if (file-exists-p (expand-file-name f))
                            (signal (car err) (cdr err))
                          (ngit--die "fatal: could not open '%s' for reading: No such file or directory" f)))))
               (data (if (and filters (string= type "blob"))
                         (ngit-convert-to-git
                          repo (encode-coding-string
                                (let ((top (ngit-repo-toplevel repo)))
                                  (if top
                                      (string-remove-prefix
                                       (file-name-as-directory top)
                                       (expand-file-name (or path f)))
                                    (or path f)))
                                'utf-8)
                          data (and write 'write))
                       data)))
          (ngit--emit (ngit-hex (ngit-write-object repo type data (not write))) "\n"))))
    0))

(provide 'ngit-hash-object)
