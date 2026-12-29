;;; ngit-replace.el --- replace object command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-write)
(require 'ngit-update-ref)
(require 'ngit-editor)
(require 'seq)

(defun ngit-replace--usage-error (message)
  "Write MESSAGE followed by replace usage and exit with usage status."
  (require 'ngit-cli-usage)
  (ngit-native-write-stderr (concat message "\n\n" (ngit-cli--usage-text "replace")))
  (ngit--die-with 129 "")
  )

(defun ngit-replace--type (repo hex)
  "Return the object type for HEX in REPO with replacements disabled."
  (let ((ngit--replace-stack (cons hex ngit--replace-stack))
        (ngit--replace-disabled t))
    (car (ngit-read-object repo (ngit-unhex hex)))))

(defun ngit-replace--list (repo format pattern)
  "List replace refs in REPO using FORMAT and optional PATTERN."
  (dolist (entry (ngit-list-refs repo))
    (let ((ref (car entry)) (replacement (cadr entry)))
      (when (and (string-prefix-p "refs/replace/" ref)
                 (or (null pattern) (string-match-p pattern
                                                     (substring ref (length "refs/replace/")))))
        (let ((original (substring ref (length "refs/replace/"))))
          (ngit--emit
           (cond
            ((equal format "short") (concat original "\n"))
            ((equal format "long")
             (format "%s (%s) -> %s (%s)\n" original
                     (ngit-replace--type repo original) replacement
                     (ngit-replace--type repo replacement)))
            (t (format "%s -> %s\n" original replacement)))))))))

(defun ngit-replace--graft (repo args force)
  "Make a replacement commit for commit and parent ARGS in REPO."
  (unless args (ngit-replace--usage-error "fatal: -g needs at least one argument"))
  (let* ((ngit--replace-disabled t)
         (original (ngit-rev-parse repo (car args)))
         (parents (mapcar (lambda (rev) (ngit-rev-parse repo rev)) (cdr args)))
         (ref (concat "refs/replace/" original))
         (parsed (let ((ngit--replace-stack (cons original ngit--replace-stack)))
                   (ngit-parse-commit
                    (cdr (ngit-read-object repo (ngit-unhex original))))))
         (headers (plist-get parsed :headers))
         (tree (ngit-header parsed "tree"))
         (identities
          (mapconcat (lambda (entry) (format "%s %s" (car entry) (cdr entry)))
                     (seq-filter (lambda (entry)
                                   (member (car entry) '("author" "committer" "encoding")))
                                 headers) "\n"))
         (data (concat "tree " tree "\n"
                       (mapconcat (lambda (parent) (concat "parent " parent)) parents "\n")
                       (if parents "\n" "")
                       identities "\n\n" (plist-get parsed :message)))
         (replacement (ngit-hex (ngit-write-object repo "commit" data))))
    (unless (equal (ngit-replace--type repo original) 'commit)
      (ngit--die-with 128 "error: --graft requires a commit object"))
    (when (equal original replacement)
      (ngit--die-with 255 "error: new commit is the same as the old one: '%s'" original))
    (when (and (not force) (ngit-resolve-ref repo ref))
      (ngit--die-with 255 "error: replace ref '%s' already exists" ref))
    (ngit-cmd-update-ref repo (list ref replacement))))

(defun ngit-replace--convert-grafts (repo force)
  "Convert REPO's info/grafts file into replacement refs."
  (let ((path (expand-file-name "info/grafts" (ngit-repo-commondir repo))))
    (if (not (file-exists-p path)) 1
      (dolist (line (split-string (ngit--read-file path) "\n" t))
        (unless (string-prefix-p "#" line)
          (ngit-replace--graft repo (split-string line " " t) force)))
      (delete-file path)
      0)))

(defun ngit-replace--edit (repo args force)
  "Edit the raw object named by ARGS and create its replacement ref."
  (unless (= (length args) 1)
    (ngit-replace--usage-error "fatal: -e needs exactly one argument"))
  (let* ((ngit--replace-disabled t)
         (original (ngit-rev-parse repo (car args)))
         (raw (let ((ngit--replace-stack (cons original ngit--replace-stack)))
                (ngit-read-object repo (ngit-unhex original))))
         (path (expand-file-name "REPLACE_EDITOBJ" (ngit-repo-gitdir repo)))
         (new nil))
    (ngit-write-file path (cdr raw))
    (unless (zerop (ngit-editor-run repo path))
      (ngit--die-with 255 "error: editing object file failed"))
    (with-temp-buffer
      (insert-file-contents-literally path)
      (setq new (ngit-hex (ngit-write-object repo (symbol-name (car raw))
                                            (buffer-string)))))
    (when (equal original new)
      (ngit--die-with 255 "error: new object is the same as the old one: '%s'" original))
    (let ((ref (concat "refs/replace/" original)))
      (when (and (not force) (ngit-resolve-ref repo ref))
        (ngit--die-with 255 "error: replace ref '%s' already exists" ref))
      (ngit-cmd-update-ref repo (list ref new)))))

(defun ngit-cmd-replace (repo args)
  "Implement REPLACE modes for REPO."
  (let ((force nil) (delete nil) (list-mode nil) (edit nil) (graft nil) (raw nil)
        (convert nil) (format "short") (positionals nil) (literal nil))
    (while args
      (let* ((arg (pop args))
             (eqpos (and (string-prefix-p "--" arg) (string-search "=" arg)))
             (name (if eqpos (substring arg 0 eqpos) arg)))
        (cond
         ((and (not literal) (equal arg "--")) (setq literal t))
         ((and (not literal) (equal arg "-h")) (ngit--option-help "replace"))
         ((and (not literal) (member name '("-f" "--force"))) (setq force t))
         ((and (not literal) (equal name "--no-force")) (setq force nil))
         ((and (not literal) (member name '("-d" "--delete"))) (setq delete t))
         ((and (not literal) (member name '("-l" "--list"))) (setq list-mode t))
         ((and (not literal) (member name '("-e" "--edit"))) (setq edit t))
         ((and (not literal) (member name '("-g" "--graft"))) (setq graft t))
         ((and (not literal) (equal name "--convert-graft-file")) (setq convert t))
         ((and (not literal) (equal name "--raw")) (setq raw t))
         ((and (not literal) (equal name "--no-raw")) (setq raw nil))
         ((and (not literal) (equal name "--format"))
          (setq format (or (and eqpos (substring arg (1+ eqpos)))
                           (pop args) (ngit--option-missing "replace" arg))))
         ((and (not literal) (string-prefix-p "-" arg))
          (ngit--option-error "replace" arg "error: unknown option `%s'"
                              (if (string-prefix-p "--" arg) (substring arg 2)
                                (substring arg 1))))
         (t (push arg positionals)))))
    (setq positionals (nreverse positionals))
    (when (and delete (null positionals))
      (require 'ngit-cli-usage)
      (ngit-native-write-stderr
       (concat "fatal: -d needs at least one argument\n\n"
               (ngit-cli--usage-text "replace")))
      (ngit--die-with 129 ""))
    (when (and list-mode (> (length positionals) 1))
      (ngit-replace--usage-error "fatal: only one pattern can be given with -l"))
    (when (and raw (not edit))
      (ngit-replace--usage-error "fatal: --raw only makes sense with --edit"))
    (when (and list-mode (not (member format '("short" "medium" "long"))))
      (ngit--die-with 255 "error: invalid replace format '%s'\nvalid formats are 'short', 'medium' and 'long'" format))
    (when (and (null args) (null positionals) (not (or list-mode delete edit graft convert)))
      (setq list-mode t))
    (cond
     (convert (ngit-replace--convert-grafts repo force))
     (edit (ngit-replace--edit repo positionals force))
     (graft (ngit-replace--graft repo positionals force))
     (list-mode (ngit-replace--list repo format (car positionals)) 0)
     (delete
      (let ((status 0))
        (dolist (arg positionals)
          (let* ((hex (condition-case nil (ngit-rev-parse repo arg) (error nil)))
                 (ref (and hex (concat "refs/replace/" hex))))
            (if (or (null hex) (not (ngit-resolve-ref repo ref)))
                (progn
                  (ngit-native-write-stderr
                   (if hex (format "error: replace ref '%s' not found\n" hex)
                     (format "error: failed to resolve '%s' as a valid ref\n" arg)))
                  (setq status 1))
              (ngit-cmd-update-ref repo (list "-d" ref))
              (make-directory (expand-file-name "refs/replace"
                                                (ngit-repo-commondir repo)) t)
              (ngit--emit (format "Deleted replace ref '%s'\n" hex)))))
        status))
     ((= (length positionals) 2)
      (let* ((ngit--replace-disabled t)
             (original (ngit-rev-parse repo (car positionals)))
             (replacement (ngit-rev-parse repo (cadr positionals)))
             (ref (concat "refs/replace/" original)))
        (let ((original-type (ngit-replace--type repo original))
              (replacement-type (ngit-replace--type repo replacement)))
          (unless (equal original-type replacement-type)
            (ngit--die-with 128
                            (concat "error: Objects must be of the same type.\n"
                                    "'%s' points to a replaced object of type '%s'\n"
                                    "while '%s' points to a replacement object of type '%s'.")
                            (car positionals) original-type (cadr positionals) replacement-type)))
        (when (and (not force) (ngit-resolve-ref repo ref))
          (ngit--die-with 255 "error: replace ref '%s' already exists" ref))
        (ngit-cmd-update-ref repo (list ref replacement))))
     (t (ngit-replace--usage-error "fatal: bad number of arguments")))))

(provide 'ngit-replace)
;;; ngit-replace.el ends here
