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
    (setq resolved (nreverse resolved))
    (condition-case err
        (ngit-http-dumb-walk repo state (mapcar #'car resolved) verbose recover)
      (ngit-fatal
       (if (string-prefix-p "error: Unable to find " (cadr err))
           (ngit--die-with 255 "%s" (cadr err))
         (signal (car err) (cdr err)))))
    (dolist (entry resolved)
      (when (cdr entry)
        (let ((ref (concat "refs/" (cdr entry))))
          (ngit--write-ref repo ref (car entry) (ngit-resolve-ref repo ref)
                           (concat "fetch from " (aref state 1))))))))

(defun ngit-http-fetch--stdin ()
  (let* ((text (decode-coding-string (ngit-native-read-stdin) 'utf-8))
         (lines (unless (equal text "")
                  (split-string (if (string-suffix-p "\n" text) (substring text 0 -1) text)
                                "\n" nil)))
         requests)
    (dolist (line lines)
      (let ((tab (string-search "\t" line)))
        (push (if tab (cons (substring line 0 tab) (substring line (1+ tab))) (cons line nil))
              requests)))
    (nreverse requests)))

(defun ngit-http-fetch--packed (repo state url pack arguments)
  (unless (equal (car arguments) "index-pack")
    (ngit--die "fatal: --index-pack-arg must start with index-pack"))
  (let ((file (ngit-http-resource state (car (ngit-http--url url)))))
    (unless file (ngit--die "fatal: failed to download pack %s" pack))
    (unwind-protect
        (progn
          (ngit-http--check (ngit-http--call "fseek" file (- ngit-hash-raw) 2) "pack trailer seek")
          (ngit-native--with-memory (memory ngit-hash-raw)
            (let ((address (nl-ffi-memory-address memory)))
              (unless (and (= ngit-hash-raw
                              (ngit-http--call "fread" address 1 ngit-hash-raw file))
                           (equal (downcase pack) (ngit-hex (ptr-read-bytes address ngit-hash-raw))))
                (ngit--die "fatal: downloaded pack does not match %s" pack))))
          (let ((fd (ngit-http--fd file)))
            (ngit-http--check (ngit-http--call "lseek" fd 0 0) "pack spool rewind")
            (condition-case failure
                (ngit-cmd-index-pack repo (cdr arguments) fd)
              (ngit-fatal
               ;; Git retains a staged pack when index-pack cannot publish it.
               ;; Do not use the canonical pack name for an unindexed object set.
               (let* ((directory (expand-file-name "pack/" (ngit--objects-dir repo)))
                      (temporary (make-temp-file (expand-file-name "tmp_pack_" directory)))
                      (staged file))
                 (setq file nil)
                 (ngit-http--seek staged 0)
                 (ngit-http-dumb--copy-file staged temporary)
                 (unless (ngit-windows-p)
                   (set-file-modes temporary (ngit-native-creation-mode #o444))))
               (ngit--die "%s\nfatal: finish_http_pack_request gave result -1" (cadr failure))))))
      (when file (ngit-http--call "fclose" file)))))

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
              ((string-prefix-p "--index-pack-arg=" arg) (push (substring arg 17) index-args)))))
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
                (ngit-http-fetch--packed repo state url pack (nreverse index-args))
              (ngit-http-fetch--walk repo state
                                     (if stdin (ngit-http-fetch--stdin) (list (cons (car args) write-ref)))
                                     verbose recover))
          (ngit-http-release-state state))))
    0))

(provide 'ngit-http-fetch)
;;; ngit-http-fetch.el ends here
