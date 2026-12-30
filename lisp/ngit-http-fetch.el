;;; ngit-http-fetch.el --- fetch objects over dumb HTTP -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-cli-usage)
(require 'ngit-http-dumb)
(require 'ngit-branch)

(defun ngit-http-fetch--resolve (state target)
  (if (ngit-hex-p target ngit-hash-hex)
      (downcase target)
    (when (and (string-prefix-p "refs/" target) (ngit--valid-branch-name-p target))
      (let* ((url (concat (aref state 1) "/" target))
             (oid (ngit--trim-eol (or (ngit-http-dumb--text state url 65536) ""))))
        (and (ngit-hex-p oid ngit-hash-hex) (downcase oid))))))

(defun ngit-http-fetch--walk (repo state requests verbose recover)
  (let (resolved)
    (dolist (request requests)
      (let ((oid (ngit-http-fetch--resolve state (car request))))
        (unless oid
          (ngit--die-with 255 "error: Could not interpret response from server '%s' as something to pull"
                          (car request)))
        (push (cons oid (cdr request)) resolved)))
    (condition-case err
        (ngit-http-dumb-walk repo state (mapcar #'car resolved) verbose recover)
      (ngit-fatal
       (if (string-prefix-p "error: Unable to find " (cadr err))
           (ngit--die-with 255 "%s" (cadr err))
         (signal (car err) (cdr err)))))
    (dolist (entry (nreverse resolved))
      (when (cdr entry)
        (let ((ref (concat "refs/" (cdr entry))))
          (ngit--write-ref repo ref (car entry) (ngit-resolve-ref repo ref)
                           (concat "fetch from " (aref state 1))))))))

(defun ngit-http-fetch--stdin ()
  (let ((lines (split-string (decode-coding-string (ngit-native-read-stdin) 'utf-8) "\n" t))
        requests)
    (dolist (line lines)
      (let ((tab (string-search "\t" line)))
        (push (if tab (cons (substring line 0 tab) (substring line (1+ tab))) (cons line nil))
              requests)))
    (nreverse requests)))

(defun ngit-cmd-http-fetch (_repo args)
  "Download objects or a pack using the legacy HTTP walker."
  (let (write-ref stdin verbose recover pack index-args)
    ;; Legacy git-http-fetch consumes and ignores unrecognized leading switches.
    (while (and args (string-prefix-p "-" (car args)))
      (let ((arg (pop args)))
        (cond ((member arg '("-h" "--help" "--h")) (ngit-cli-usage--exit "http-fetch"))
              ((equal arg "-w")
               (unless args (ngit-cli-usage--exit "http-fetch"))
               (setq write-ref (pop args)))
              ((equal arg "-v") (setq verbose t))
              ((equal arg "--recover") (setq recover t))
              ((equal arg "--stdin") (setq stdin t))
              ((string-prefix-p "--packfile=" arg) (setq pack (substring arg 11)))
              ((string-prefix-p "--index-pack-args=" arg) (setq index-args (substring arg 18))))))
    (unless (= (length args) (if (or stdin pack) 1 2))
      (ngit-cli-usage--exit "http-fetch"))
    (let* ((repo (condition-case nil (ngit-discover)
                   (error (ngit--die "fatal: not a git repository"))))
           (url (car (last args))))
      (when pack
        (unless (ngit-hex-p pack ngit-hash-hex)
          (ngit--die "fatal: argument to --packfile must be a valid hash (got '%s')" pack))
        (unless index-args
          (ngit--die "fatal: the option '--packfile' requires '--index-pack-args'")))
      (let ((state (ngit-http--state repo url "git-upload-pack")))
        (unwind-protect
            (if pack
                (let ((directory (make-temp-file "ngit-http-pack-" t)))
                  (unwind-protect
                      (unless (ngit-http-dumb-pack repo state (car (ngit-http--url url)) pack directory)
                        (ngit--die "fatal: failed to download pack %s" pack))
                    (delete-directory directory t)))
              (ngit-http-fetch--walk repo state
                                     (if stdin (ngit-http-fetch--stdin) (list (cons (car args) write-ref)))
                                     verbose recover))
          (unless (ngit-windows-p) (ngit-http-wire-close (aref state 10))))))
    0))

(provide 'ngit-http-fetch)
;;; ngit-http-fetch.el ends here
