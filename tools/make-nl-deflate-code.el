;;; make-nl-deflate-code.el --- Kernels as a Lisp file  -*- lexical-binding: t; -*-

;; Arguments: the root of ngit and the folder with the compiled kernels.

(defun make-nl-deflate--bytes (file)
  "Contents of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(let* ((root (pop command-line-args-left))
       (cache (pop command-line-args-left))
       (print-escape-newlines t)
       (units
        (mapcar
         (lambda (name)
           (let* ((feature (format "ngit-codec-%s-source" name))
                  (file (car (directory-files cache t (concat "\\`" feature "-[0-9a-f]+\\'"))))
                  (bytes (make-nl-deflate--bytes file))
                  (n (+ (aref bytes 32) (ash (aref bytes 33) 8)))
                  (record (car (read-from-string (substring bytes 36 (+ 36 n)))))
                  (source (expand-file-name (concat "lisp/" feature ".el") root)))
             (list (secure-hash 'sha256 (make-nl-deflate--bytes source))
                   (base64-encode-string (substring bytes (+ 36 n)) t)
                   (nth 1 record))))
         '("checksum" "inflate" "deflate"))))
  (with-temp-file (expand-file-name "packages/nl-deflate/src/nl-deflate-code.el" root)
    (insert ";;; nl-deflate-code.el --- Machine code of nl-deflate  -*- lexical-binding: t; -*-\n\n"
            ";; Made by tools/make-nl-deflate-code.sh of ngit; do not edit.\n"
            ";; Units are (SHA-256-OF-SOURCE CODE ENTRIES): x86-64, position independent.\n\n"
            "(defvar nl-deflate-code)\n(setq nl-deflate-code\n      '(")
    (dolist (unit units)
      (insert (format "(%S\n         %S\n         %S)\n        " (nth 0 unit) (nth 1 unit) (nth 2 unit))))
    (delete-char -9)
    (insert "))\n\n(provide 'nl-deflate-code)\n\n;;; nl-deflate-code.el ends here\n")))
