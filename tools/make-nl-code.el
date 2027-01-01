;;; make-nl-code.el --- Kernels as a Lisp file  -*- lexical-binding: t; -*-

;; Arguments: the root of ngit, the folder with the compiled kernels, the
;; package, a prefix to drop from the entry names ("" for none; the next
;; letter is then lower-cased) and the kernel names.

(defun make-nl-code--bytes (file)
  "Contents of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun make-nl-code--rename (entry prefix)
  "ENTRY (NAME . OFFSET) with PREFIX dropped from NAME."
  (let ((name (symbol-name (car entry))))
    (if (or (equal prefix "") (not (string-prefix-p prefix name)))
        entry
      (setq name (substring name (length prefix)))
      (cons (intern (concat (downcase (substring name 0 1)) (substring name 1)))
            (cdr entry)))))

(let* ((root (pop command-line-args-left))
       (cache (pop command-line-args-left))
       (package (pop command-line-args-left))
       (prefix (pop command-line-args-left))
       (print-escape-newlines t)
       (units
        (mapcar
         (lambda (name)
           (let* ((feature (format "ngit-codec-%s-source" name))
                  (file (car (directory-files cache t (concat "\\`" feature "-[0-9a-f]+\\'"))))
                  (bytes (make-nl-code--bytes file))
                  (n (+ (aref bytes 32) (ash (aref bytes 33) 8)))
                  (record (car (read-from-string (substring bytes 36 (+ 36 n)))))
                  (source (expand-file-name (concat "lisp/" feature ".el") root)))
             (list (secure-hash 'sha256 (make-nl-code--bytes source))
                   (base64-encode-string (substring bytes (+ 36 n)) t)
                   (mapcar (lambda (e) (make-nl-code--rename e prefix))
                           (nth 1 record)))))
         command-line-args-left)))
  (setq command-line-args-left nil)
  (with-temp-file (expand-file-name (format "packages/%s/src/%s-code.el" package package) root)
    (insert (format ";;; %s-code.el --- Machine code of %s  -*- lexical-binding: t; -*-\n\n" package package)
            (format ";; Made by tools/make-%s-code.sh of ngit; do not edit.\n" package)
            ";; Units are (SHA-256-OF-SOURCE CODE ENTRIES): x86-64, position independent.\n\n"
            (format "(defvar %s-code)\n(setq %s-code\n      '(" package package))
    (dolist (unit units)
      (insert (format "(%S\n         %S\n         %S)\n        " (nth 0 unit) (nth 1 unit) (nth 2 unit))))
    (delete-char -9)
    (insert (format "))\n\n(provide '%s-code)\n\n;;; %s-code.el ends here\n" package package))))
