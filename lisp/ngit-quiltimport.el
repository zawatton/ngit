;;; ngit-quiltimport.el --- quiltimport command for ngit -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-cmd-am "ngit-patch-am" (repo args))
(defvar ngit-am--quiltimport)

(defconst ngit-quiltimport--usage
  (concat "usage: git quiltimport [options]\n\n"
          "    -n, --[no-]dry-run    dry run\n"
          "    --[no-]author ...     author name and email address for patches without any\n"
          "    --[no-]patches ...    path to the quilt patches\n"
          "    --[no-]series ...     path to the quilt series file\n"
          "    --[no-]keep-non-patch Pass -b to git mailinfo\n\n"))

(defun ngit-quiltimport--usage (&optional help)
  "Print quiltimport usage and exit."
  (if help (princ ngit-quiltimport--usage)
    (ngit-native-write-stderr ngit-quiltimport--usage))
  (ngit--die-with 129 ""))

(defun ngit-quiltimport--option-error (message)
  (ngit-native-write-stderr (concat message "\n" ngit-quiltimport--usage))
  (ngit--die-with 129 ""))

(defun ngit-quiltimport--expand-option (arg)
  "Expand a unique long option prefix in ARG."
  (let* ((names '("--dry-run" "--no-dry-run" "--author" "--patches" "--series"
                  "--keep-non-patch" "--no-keep-non-patch"))
         (equal-pos (and (string-match "\\`\\(--[^=]+\\)=" arg) (match-end 1)))
         (prefix (if equal-pos (substring arg 0 equal-pos) arg))
         (matches (and (string-prefix-p "--" prefix) (not (member prefix names))
                       (seq-filter (lambda (name) (string-prefix-p prefix name)) names))))
    (if (= (length matches) 1)
        (concat (car matches) (if equal-pos (substring arg equal-pos) ""))
      arg)))

(defun ngit-cmd-quiltimport (repo args)
  "Import the patches named in a quilt series using ngit's am command."
  (require 'ngit-patch-am)
  (let ((patches "patches") (series nil) (author nil) (dry nil) (keep nil)
        (operands nil) (rest args))
    (while rest
      (let ((arg (pop rest)))
        (setq arg (ngit-quiltimport--expand-option arg))
        (cond
         ((equal arg "-h") (ngit-quiltimport--usage t))
         ((member arg '("-n" "--dry-run")) (setq dry t))
         ((equal arg "--no-dry-run") (setq dry nil))
         ((member arg '("--keep-non-patch" "--keep-non-patch=true")) (setq keep t))
         ((equal arg "--no-keep-non-patch") (setq keep nil))
         ((equal arg "--patches")
          (unless rest (ngit--die-with 129 "error: option `patches' requires a value"))
          (setq patches (pop rest)))
         ((equal arg "--series")
          (unless rest (ngit--die-with 129 "error: option `series' requires a value"))
          (setq series (pop rest)))
         ((equal arg "--author")
          (unless rest (ngit--die-with 129 "error: option `author' requires a value"))
          (setq author (pop rest)))
         ((and (> (length arg) 10) (string-prefix-p "--patches=" arg)) (setq patches (substring arg 10)))
         ((and (> (length arg) 9) (string-prefix-p "--series=" arg)) (setq series (substring arg 9)))
         ((and (> (length arg) 9) (string-prefix-p "--author=" arg)) (setq author (substring arg 9)))
         ((string-prefix-p "-" arg)
          (ngit-quiltimport--option-error
           (format "error: unknown option `%s'" (string-trim-left arg "-+"))))
         (t (push arg operands)))))
    (unless (null operands) (ngit-quiltimport--usage))
    (setq series (or series (expand-file-name "series" patches)))
    (unless (file-readable-p series)
      (ngit--die "fatal: cannot find series file '%s'" series))
    (let ((files (with-temp-buffer
                   (insert-file-contents series)
                   (delq nil
                         (mapcar (lambda (line)
                                   (let ((name (string-trim line)))
                                     (and (not (string-empty-p name))
                                          (not (string-prefix-p "#" name)) name)))
                                 (split-string (buffer-string) "\n")))))
          (patch-dir (file-name-directory (expand-file-name series))))
      (let ((paths (mapcar (lambda (name) (expand-file-name name patch-dir)) files)))
        (dolist (path paths)
          (unless (file-readable-p path) (ngit--die "fatal: cannot open patch '%s'" path)))
        (dolist (path paths)
          (unless dry
            (let ((ngit-am--quiltimport t))
              (ngit-cmd-am repo (append (list "--quiet")
                                        (and author (list (concat "--author=" author)))
                                        (and keep (list "--keep-non-patch"))
                                        (list path)))))
          (princ (concat (file-name-nondirectory path) "\n"))))
      0)))

(provide 'ngit-quiltimport)
;;; ngit-quiltimport.el ends here
