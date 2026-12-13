;;; ngit-discovery-kernel.el --- cold repository setup syscalls -*- lexical-binding: t; -*-

;;; Commentary:

;; setup.c's setup_git_directory_gently() uses chdir and errno helpers while
;; processing -C and GIT_DIR.
;; Keep their syscall support out of the core until repository discovery needs it.

;;; Code:

(require 'ngit-native)

(defconst ngit--discovery-sys-chdir-number 80 "Linux x86-64 chdir(2).")
(defconst ngit--discovery-sys-getcwd-number 79 "Linux x86-64 getcwd(2).")

(defun ngit--discovery-sys-chdir (path)
  "Call the kernel chdir syscall with PATH exactly as supplied."
  (let ((owner (nl-ffi-memory-cstring (encode-coding-string path 'utf-8))))
    (unwind-protect
        (syscall-direct ngit--discovery-sys-chdir-number
                        (nl-ffi-memory-address owner) 0 0 0 0 0)
      (nl-ffi-memory-release owner))))

(defun ngit--discovery-current-directory ()
  "Return the process cwd as reported by the kernel, without Lisp path cleanup."
  (let* ((buffer (ngit-native--buffer 3 4096))
         (address (nl-ffi-memory-address buffer))
         (size (syscall-direct ngit--discovery-sys-getcwd-number
                               address 4096 0 0 0 0)))
    (unless (> size 0) (error "Unable to read current working directory"))
    (directory-file-name
     (decode-coding-string (ptr-read-bytes address (1- size)) 'utf-8))))

(defun ngit--discovery-chdir (path base)
  "Validate PATH by asking the kernel to chdir to it, relative to BASE.
Return [T ABSOLUTE-CWD 0] on success or [NIL ERRNO] on failure.
Unlike Lisp path predicates, this preserves missing and `..' components."
  (if (ngit-windows-p)
      (let ((target (if (file-name-absolute-p path) path (concat base path))))
        (if (file-directory-p target)
            (vector t (directory-file-name (file-truename target)) 0)
          (vector nil (if (file-exists-p target) 20 2))))
    (let* ((old (ngit--discovery-current-directory))
           (target (if (file-name-absolute-p path) path (concat base path)))
           (rc (ngit--discovery-sys-chdir target))
           (entered (= rc 0))
           (result (if (< rc 0) (vector nil (- rc))
                     (condition-case nil
                         (vector t (ngit--discovery-current-directory) 0)
                       (error (vector nil 2)))))
           (restore (and entered (ngit--discovery-sys-chdir old))))
      (when (and restore (< restore 0))
        (error "Unable to restore current working directory"))
      result)))

(defun ngit--discovery-raw-file-p (path)
  "Return non-nil if PATH names a regular file after raw kernel traversal."
  (if (ngit-windows-p)
      (file-regular-p path)
    (let ((fd (ngit-native-fd-open path
                                   (logior ngit-native--o-rdonly-cloexec #o4000))))
      (when (>= fd 0)
        (unwind-protect (file-regular-p path)
          (ngit-native-fd-close fd))))))

(defun ngit--discovery-errno-string (errno)
  "Return the strerror text for common directory setup ERRNO values."
  (or (cdr (assq errno '((1 . "Operation not permitted")
                         (2 . "No such file or directory")
                         (5 . "Input/output error")
                         (13 . "Permission denied")
                         (20 . "Not a directory")
                         (40 . "Too many levels of symbolic links"))))
      "Input/output error"))

(provide 'ngit-discovery-kernel)

;;; ngit-discovery-kernel.el ends here
