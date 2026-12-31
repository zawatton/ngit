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

(defun ngit-hash-object--write (repo type data path write)
  (let ((top (ngit-repo-toplevel repo)))
    (when (and path (string= type "blob"))
      (setq data (ngit-convert-to-git
                  repo (encode-coding-string
                        (if top (string-remove-prefix (file-name-as-directory top)
                                                      (expand-file-name path))
                          path)
                        'utf-8)
                  data (and write 'write))))
    (ngit--emit (ngit-hex (ngit-write-object repo type data (not write))) "\n")))

(defun ngit-cmd-hash-object (repo args)
  (let (write path files stdin stdin-paths (type "blob") (filters t))
    (while args
      (let ((a (pop args)))
        (cond ((string= a "-w") (setq write t))
              ((string= a "-t") (setq type (pop args)))
              ((string= a "--no-filters") (setq filters nil))
              ((string= a "--filters") (setq filters t))
              ((member a '("--stdin" "--no-stdin")) (setq stdin (equal a "--stdin")))
              ((member a '("--stdin-paths" "--no-stdin-paths"))
               (setq stdin-paths (equal a "--stdin-paths")))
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
    (when (and stdin-paths (or stdin files path))
      (ngit--die-with 129 "error: Can't use --stdin-paths with --stdin, --path, or file arguments"))
    (ngit-config-entries repo)
    (let ((ngit-convert-ignore-index-crlf t))
      (when stdin
        (ngit-hash-object--write repo type (ngit-native-read-stdin) path write))
      (when stdin-paths
        (setq files nil)
        (dolist (line (split-string (ngit-native-read-stdin) "\n"))
          (unless (equal line "")
            (let ((quoted (and (string-prefix-p "\"" line) (ngit--attr-unquote line))))
              (when (and (string-prefix-p "\"" line)
                         (not (and quoted (= (cdr quoted) (length line)))))
                (ngit--die "fatal: line is badly quoted"))
              (push (decode-coding-string (if quoted (car quoted) line) 'utf-8) files)))))
      (dolist (file (nreverse files))
        (let* ((prefix (and repo (ngit-paths-prefix repo)))
               (file (if (or (file-name-absolute-p file) (null repo)
                             (string= prefix "")) file
                       (concat (file-name-as-directory prefix) file)))
               (data (condition-case err
                        (ngit--read-file (expand-file-name file (or (ngit-repo-toplevel repo)
                                                                    default-directory)))
                      (file-error
                       (let ((resolved (expand-file-name file (or (ngit-repo-toplevel repo)
                                                                  default-directory))))
                         (cond ((file-directory-p resolved)
                                (ngit--die "fatal: Unable to hash %s" resolved))
                               ((file-exists-p resolved)
                                (signal (car err) (cdr err)))
                               (t
                                (ngit--die "fatal: could not open '%s' for reading: No such file or directory"
                                           file))))))))
          (ngit-hash-object--write repo type data (and filters (or path file)) write))))
    0))

(provide 'ngit-hash-object)
