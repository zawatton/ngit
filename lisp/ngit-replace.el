;;; ngit-replace.el --- replace object command -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-replace--type (repo hex)
  "Return the object type for HEX in REPO with replacements disabled."
  (let ((ngit--replace-stack (cons hex ngit--replace-stack)))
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

(defun ngit-cmd-replace (repo args)
  "Implement REPLACE modes for REPO."
  (let ((force nil) (delete nil) (list-mode nil) (edit nil) (graft nil)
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
         ((and (not literal) (equal name "--raw")))
         ((and (not literal) (equal name "--no-raw")))
         ((and (not literal) (equal name "--format"))
          (setq format (or (and eqpos (substring arg (1+ eqpos)))
                           (pop args) (ngit--option-missing "replace" arg))))
         ((and (not literal) (string-prefix-p "-" arg))
          (ngit--option-error "replace" arg "error: unknown option `%s'"
                              (if (string-prefix-p "--" arg) (substring arg 2)
                                (substring arg 1))))
         (t (push arg positionals)))))
    (setq positionals (nreverse positionals))
    (cond
     (convert (ngit--die-with 1 "fatal: graft conversion is not implemented"))
     (edit (ngit--die-with 1 "fatal: replace --edit is not implemented"))
     (graft (ngit--die-with 1 "fatal: replace --graft is not implemented"))
     (list-mode (ngit-replace--list repo format (car positionals)) 0)
     (delete
      (let ((status 0))
        (dolist (arg positionals)
          (let* ((hex (ngit-rev-parse repo arg))
                 (ref (concat "refs/replace/" hex)))
            (if (not (ngit-resolve-ref repo ref))
                (progn
                  (ngit-native-write-stderr
                   (format "error: replace ref '%s' not found\n" hex))
                  (setq status 1))
              (ngit-cmd-update-ref repo (list "-d" ref))
              (make-directory (expand-file-name "refs/replace"
                                                (ngit-repo-commondir repo)) t)
              (ngit--emit (format "Deleted replace ref '%s'\n" hex)))))
        status))
     ((= (length positionals) 2)
      (let* ((original (ngit-rev-parse repo (car positionals)))
             (replacement (ngit-rev-parse repo (cadr positionals)))
             (ref (concat "refs/replace/" original)))
        (unless (equal (ngit-replace--type repo original)
                       (ngit-replace--type repo replacement))
          (ngit--die-with 128 "error: objects must be of the same type"))
        (when (and (not force) (ngit-resolve-ref repo ref))
          (ngit--die-with 255 "error: replace ref '%s' already exists" ref))
        (ngit-cmd-update-ref repo (list ref replacement))))
     (t (ngit--option-help "replace")))))

(provide 'ngit-replace)
;;; ngit-replace.el ends here
