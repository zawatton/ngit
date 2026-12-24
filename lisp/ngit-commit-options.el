;;; ngit-commit-options.el --- Optional commit arguments -*- lexical-binding: t; -*-

(require 'ngit-commit)

(defun ngit-commit--pathspec-records (data nul)
  "Split pathspec DATA from --pathspec-from-file.
NUL selects NUL-delimited records; otherwise records use LF and C quoting."
  (if nul
      (split-string data "\0" t)
    (require 'ngit-match)
    (let ((records (split-string data "\n" t)) (paths nil))
      (dolist (record records)
        (if (string-prefix-p "\"" record)
            (let ((quoted (ngit--attr-unquote record)))
              (unless (and quoted (= (cdr quoted) (length record)))
                (ngit--die "fatal: error parsing pathspec file: %s" record))
              (push (car quoted) paths))
          (push record paths)))
      (nreverse paths))))

(provide 'ngit-commit-options)
