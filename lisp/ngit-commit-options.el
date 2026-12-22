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

(defun ngit-commit--trailer-parts (line)
  "Parse a commit trailer LINE as (TOKEN VALUE), or nil if it is not one."
  (when (string-match "\\`\\([^:=]+?\\)[ \t]*[:=][ \t]*\\(.*?\\)[ \t]*\\'" line)
    (let ((token (string-trim (match-string 1 line)))
          (value (string-trim (match-string 2 line))))
      (and (not (string= token "")) (list token value)))))

(defun ngit-commit--apply-trailers (message trailers)
  "Append TRAILERS to MESSAGE using Git's default adjacent deduplication."
  (let* ((base (string-remove-suffix "\n" message))
         (lines (split-string base "\n" nil))
         (last-nonblank (1- (length lines)))
         (last-blank (let ((i (1- (length lines))))
                       (while (and (>= i 0) (not (string= (nth i lines) "")))
                         (setq i (1- i)))
                       (and (>= i 0) i)))
         (paragraph-start (if last-blank (1+ last-blank) (length lines)))
         (trailer-start (length lines))
         (previous nil) (added nil))
    (while (and (>= last-nonblank paragraph-start)
                (ngit-commit--trailer-parts (nth last-nonblank lines)))
      (setq trailer-start last-nonblank
            previous (or previous (ngit-commit--trailer-parts (nth last-nonblank lines)))
            last-nonblank (1- last-nonblank)))
    (dolist (raw (nreverse trailers))
      (let* ((parts (or (ngit-commit--trailer-parts raw)
                        (let ((token (string-trim raw))) (and (not (string= token "")) (list token "")))))
             (line (and parts (concat (car parts) ":" (if (string= (cadr parts) "") "" (concat " " (cadr parts)))))))
        (unless parts (ngit--die "fatal: invalid trailer format: %s" raw))
        (unless (and previous
                     (equal (downcase (car previous)) (downcase (car parts)))
                     (string= (cadr previous) (cadr parts)))
          (push line added)
          (setq previous parts))))
    (setq added (nreverse added))
    (if (null added) message
      (concat base
              (if (string= base "") ""
                (if (< trailer-start (length lines)) "\n" "\n\n"))
              (mapconcat #'identity added "\n") "\n"))))

(provide 'ngit-commit-options)
