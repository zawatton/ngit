;;; ngit-quiltimport.el --- quiltimport command for ngit -*- lexical-binding: t; -*-

;;; Code:

(declare-function ngit-cmd-am "ngit-patch-am" (repo args))
(defvar ngit-am--quiltimport)
(defvar ngit-am--quiltimport-author)
(defvar ngit-am--quiltimport-name)
(defvar ngit-am--quiltimport-name)
(defvar ngit-am--quiltimport-subject)
(defvar ngit-am--quiltimport-mail-data)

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

(defun ngit-quiltimport--series-entry (line)
  "Parse one quilt series LINE into (NAME PATCH-LEVEL), or nil."
  (setq line (string-trim line))
  (setq line (car (split-string line "[ \t]+#")))
  (let ((parts (split-string (or line "") "[ \t]+" t)))
    (when parts
      (list (car parts)
            (if (and (cadr parts) (string-match-p "\\`-p[0-9]+\\'" (cadr parts)))
                (cadr parts) "-p1")))))

(defun ngit-quiltimport--author (value)
  "Parse quilt author VALUE as (NAME EMAIL), or report its format error."
  (unless (and value (string-match "\\`\\(.*?\\) *<\\([^<>]+\\)>\\'" value))
    (ngit--die-with 129 "error: --author expects 'Name <email>'"))
  (list (string-trim (match-string 1 value)) (match-string 2 value)))

(defun ngit-quiltimport--has-author-p (path)
  "Return non-nil when PATH contains an author mail header."
  (with-temp-buffer
    (insert-file-contents-literally path)
    (re-search-forward "^From: .+<[^<>]+>" nil t)))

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
         ((member arg '("--no-dry-run" "--no-keep-non-patch"))
          (princ ngit-quiltimport--usage)
          (ngit--die-with 1 ""))
         ((member arg '("--keep-non-patch" "--keep-non-patch=true")) (setq keep t))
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
    (if (not (file-readable-p series))
        (progn (princ (format "The \"%s\" file does not exist.\n" series)) 1)
      (let ((files (with-temp-buffer
                     (insert-file-contents series)
                     (delq nil (mapcar #'ngit-quiltimport--series-entry
                                       (split-string (buffer-string) "\n")))))
            (patch-dir (expand-file-name patches)))
        (dolist (entry files)
          (let* ((name (car entry)) (level (cadr entry))
                 (path (expand-file-name name patch-dir)))
            (if (not (file-readable-p path))
                (princ (format "%s doesn't exist. Skipping.\n" name))
              (unless dry
                (unless (or author (ngit-quiltimport--has-author-p path))
                  (ngit--die-with 128 "fatal: patch '%s' has no author; use --author" name))
                (let* ((ngit-am--quiltimport t)
                       (ngit-am--quiltimport-name (file-name-nondirectory path))
                       (ngit-am--quiltimport-author (and author (ngit-quiltimport--author author)))
                       (ngit-am--quiltimport-subject (file-name-sans-extension (file-name-nondirectory path)))
                       (ngit-am--quiltimport-mail-data
                        (let ((data (ngit--read-file path)))
                          (and ngit-am--quiltimport-author
                               (not (ngit-quiltimport--has-author-p path))
                               (null (ngit-mailsplit-format data))
                               (concat "From: " (car ngit-am--quiltimport-author) " <"
                                       (cadr ngit-am--quiltimport-author) ">\n\n" data)))))
                  (ngit-cmd-am repo (append (list "--quiet" level)
                                            (and keep (list "--keep-non-patch"))
                                            (list path)))))
              (princ (concat (file-name-nondirectory path) "\n")))))
        0))))

(provide 'ngit-quiltimport)
;;; ngit-quiltimport.el ends here
