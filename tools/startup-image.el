;;; startup-image.el --- build a clean ngit heap -*- lexical-binding: t; -*-

(setq ngit-main--building-image t)
(let ((dir (file-name-as-directory (getenv "NGIT_IMAGE_LISP"))))
  (load (expand-file-name "ngit-main.el" dir) nil t)
  (ngit-main--load dir (mapcar #'car ngit-main--lazy-modules)))
;; Reject bytecode that initialized live state while loading definitions.
(dolist (table '(nl-ffi--libraries nl-ffi--dlsym-cache ngit-native--direct
                 ngit-native--fds ngit-wt--top-fds ngit-native--library-handles
                 ngit-http--functions))
  (when (and (boundp table) (not (zerop (hash-table-count (symbol-value table)))))
    (error "Startup image contains live state in %s" table)))
(dolist (variable '(ngit-native--sha1-context ngit-native--sha1-functions
                    ngit-native--gnutls-stream ngit-native--lookup-unavailable
                    ngit-codec-cache--addresses ngit-codec-cache--pid
                    ngit-native--memfd ngit-native--umask ngit-transport-kernel--attempted
                    ngit-transport-kernel--address ngit-http-wire--tls-initialized))
  (when (and (boundp variable) (symbol-value variable))
    (error "Startup image contains live state in %s" variable)))
(let ((out (getenv "NGIT_IMAGE_OUT")))
  (setq ngit-main--building-image nil
        command-line-args nil
        process-environment nil
        load-history nil)
  (unless (> (nelisp--arena-dump-image-stream out) 0)
    (error "Could not write ngit startup image")))
(kill-emacs 0)
