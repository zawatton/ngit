;;; ngit-clone-local.el --- local clone object transfer -*- lexical-binding: t; -*-

(require 'ngit-pack-server)
(require 'ngit-pack)
(require 'ngit-transport-process)

(declare-function ptr-read-u64 nil (address offset))
(declare-function syscall-direct nil (number a b c d e f))

(defun ngit-clone-local--link (source destination)
  (let* ((paths (ngit-transport--cstring-vector (list source destination)))
         (address (cdr paths)))
    (unwind-protect
        (syscall-direct 86 (ptr-read-u64 address 0) (ptr-read-u64 address 8) 0 0 0 0)
      (nl-ffi-memory-release (car paths)))))

(defun ngit-clone-local--copy (source destination no-hardlinks)
  (let ((info (file-attributes source 'integer)))
    (unless (and info (null (car info)))
      (error "fatal: invalid object file '%s'" source))
    (if (and (not no-hardlinks) (= (ngit-clone-local--link source destination) 0))
        (let ((linked (file-attributes destination 'integer)))
          (unless (and linked (null (car linked))
                       (equal (nthcdr 10 linked) (nthcdr 10 info)))
            (error "fatal: object changed while linking '%s'" source)))
      (let ((fd (ngit-native-fd-open
                 destination (logior ngit-pack--o-wronly ngit-pack--o-creat
                                     ngit-pack--o-cloexec #o200)
                 (ngit-native-creation-mode #o444))))
        (when (< fd 0) (error "fatal: cannot copy object file '%s' (errno %d)" source (- fd)))
        (unwind-protect
            (ngit-pack--copy-range source fd 0 (nth 7 info))
          (ngit-native-fd-close fd)
          (ngit-native-close source))))))

(defun ngit-clone-local--copy-directory (source destination no-hardlinks)
  (when (file-symlink-p (directory-file-name source))
    (error "fatal: refusing object directory symlink '%s'" source))
  (ngit-create-directory destination t)
  (dolist (name (directory-files source nil nil t))
    (unless (or (member name '("." "..")) (string-suffix-p ".lock" name))
      (let ((from (expand-file-name name source)) (to (expand-file-name name destination)))
        (cond ((file-symlink-p from) (error "fatal: refusing object symlink '%s'" from))
              ((file-directory-p from) (ngit-clone-local--copy-directory from to no-hardlinks))
              ((not (equal name "alternates")) (ngit-clone-local--copy from to no-hardlinks)))))))

(defun ngit-clone-local--add-alternates (repo paths)
  (when paths
    (let ((file (expand-file-name "info/alternates" (ngit--objects-dir repo)))
          lock)
      (ngit-create-directory (file-name-directory file) t)
      (setq lock (ngit-lock file))
      (unwind-protect
          (let ((data (if (file-exists-p file) (ngit--read-file file) "")))
            (dolist (path paths)
              (when (string-match-p "[\r\n]" path)
                (error "fatal: alternate path contains a line break: '%s'" path))
              (let ((bytes (encode-coding-string
                            path (or (bound-and-true-p file-name-coding-system) 'utf-8))))
                (unless (member bytes (split-string data "\n" t))
                  (unless (or (string-empty-p data) (string-suffix-p "\n" data))
                    (setq data (concat data "\n")))
                  (setq data (concat data bytes "\n")))))
            (ngit-commit-lock lock data)
            (setq lock nil)
            (ngit--forget-alternates repo))
        (when lock (ngit-unlock lock))))))

(defun ngit-clone-local--resolve-reference (path)
  "Return the alternate object directory for PATH or a diagnostic cons."
  (let* ((root (expand-file-name path))
         (dotgit (expand-file-name ".git" root))
         (file (cond ((file-regular-p dotgit) dotgit)
                     ((file-regular-p root) root)))
         (dir (cond (file (ngit--gitdir-from-file file (file-name-directory file)))
                    ((ngit--git-directory-p dotgit) dotgit)
                    ((ngit--git-directory-p root) root)))
         (reason
          (cond ((not (and dir (ngit--git-directory-p dir))) "is not a local repository.")
                ((file-exists-p (expand-file-name "commondir" dir))
                 "as a linked checkout is not supported yet.")
                ((file-exists-p (expand-file-name "shallow" dir)) "is shallow.")
                ((file-exists-p (expand-file-name "info/grafts" dir)) "is grafted."))))
    (if reason (cons 'error (format "reference repository '%s' %s" path reason))
      (directory-file-name (file-truename (expand-file-name "objects" dir))))))

(defun ngit-clone-local-reference (repo path &optional if-able)
  "Register PATH as an alternate for REPO, skipping invalid PATH when IF-ABLE."
  (let ((result
         (condition-case err
             (ngit-clone-local--resolve-reference path)
           (error (cons 'error (error-message-string err))))))
    (cond ((stringp result) (ngit-clone-local--add-alternates repo (list result)))
          (if-able (ngit-native-write-stderr
                    (format "info: Could not add alternate for '%s': %s\n" path (cdr result))))
          (t (ngit--die "fatal: %s" (cdr result))))))

(defun ngit-clone-local-copy (source destination no-hardlinks &optional shared)
  "Transfer SOURCE's object database to DESTINATION, borrowing it when SHARED."
  (let* ((repo (ngit-pack-server-repo source)) (objects (ngit--objects-dir repo)))
    (when (string-prefix-p (file-name-as-directory (file-truename objects))
                           (file-name-as-directory (file-truename (ngit--objects-dir destination))))
      (error "fatal: clone destination is inside the source object database"))
    (unless (file-exists-p (expand-file-name "shallow" (ngit-repo-commondir repo)))
      (if shared
          (ngit-clone-local--add-alternates
           destination (list (directory-file-name (file-truename objects))))
        (ngit-clone-local--copy-directory objects (ngit--objects-dir destination) no-hardlinks)
        (ngit-clone-local--add-alternates destination (ngit--alternate-paths objects)))
      (aset destination 3 nil)
      t)))

(defun ngit-clone-local-dissociate (repo roots)
  "Store the borrowed objects reachable from ROOTS and detach REPO's alternates."
  (let ((file (expand-file-name "info/alternates" (ngit--objects-dir repo))))
    (when (file-exists-p file)
      (let (borrowed)
        (dolist (hex (ngit-pack-reachable repo roots))
          (unless (or (ngit--find-local-packed repo (ngit-unhex hex))
                      (file-exists-p (ngit--loose-path repo hex)))
            (push hex borrowed)))
        (when borrowed
          (ngit-pack-write repo borrowed (expand-file-name "pack/pack" (ngit--objects-dir repo))
                           nil nil t)
          (aset repo 3 nil)))
      (ngit-delete-file file)
      (ngit--forget-alternates repo))))

(provide 'ngit-clone-local)
;;; ngit-clone-local.el ends here
