;;; ngit-clone-bundle.el --- clone from a local bundle -*- lexical-binding: t; -*-

(require 'ngit-pack)
(declare-function ngit-tr--install-pack "ngit-transport" (repo path &optional check))

(defun ngit-clone-bundle-read (repo path)
  "Install the pack in PATH in REPO and return its advertised refs."
  (let ((size (nth 7 (file-attributes path 'integer)))
        (offset 0) (pending "") end refs)
    (unwind-protect
        (progn
          (while (and (not end) (< offset size))
            (let ((chunk (ngit-native-read-bytes path offset (min (- size offset) 8192))))
              (when (string-empty-p chunk)
                (ngit--die "fatal: invalid bundle header"))
              (setq pending (concat pending chunk)
                    offset (+ offset (length chunk)))
              (let ((newline (string-search "\n" pending)))
                (while (and newline (not end))
                  (let ((line (substring pending 0 newline)))
                    (setq pending (substring pending (1+ newline)))
                    (cond
                     ((string-empty-p line) (setq end (- offset (length pending))))
                     ((member line '("# v2 git bundle" "# v3 git bundle" "@object-format=sha1")))
                     ((string-prefix-p "-" line)
                      (ngit--die "fatal: this repository lacks these prerequisite commits: %s"
                                 (substring line 1)))
                     ((and (> (length line) 41) (= (aref line 40) ?\s)
                           (ngit-hex-p (substring line 0 40) 40))
                      (push (list (substring line 41) (substring line 0 40)) refs))
                     (t (ngit--die "fatal: invalid bundle header"))))
                  (setq newline (string-search "\n" pending))))))
          (unless end (ngit--die "fatal: invalid bundle header"))
          (let* ((dir (expand-file-name "objects/pack" (ngit-repo-commondir repo)))
                 (temp (make-temp-file (expand-file-name "incoming-" dir)))
                 (fd (ngit-native-fd-open temp ngit-pack--o-wronly)))
            (unwind-protect
                (progn
                  (when (< fd 0) (ngit--die "fatal: unable to open temporary pack"))
                  (ngit-pack--copy-range path fd end (- size end))
                  (ngit-tr--install-pack repo temp))
              (when (>= fd 0) (ngit-native-fd-close fd))
              (dolist (file (list temp (concat temp ".idx")))
                (when (file-exists-p file) (ngit-delete-file file)))))
          (dolist (ref refs)
            (when (string-prefix-p "refs/tags/" (car ref))
              (let ((oid (ngit-peel repo (cadr ref) nil)))
                (when (and oid (not (equal oid (cadr ref))))
                  (setcdr (cdr ref) (list nil oid))))))
          (nreverse refs))
      (ngit-native-close path))))

(provide 'ngit-clone-bundle)
;;; ngit-clone-bundle.el ends here
