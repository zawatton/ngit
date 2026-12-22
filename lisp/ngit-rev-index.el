;;; ngit-rev-index.el --- index and relative revision paths -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-index)
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-rev--unknown-name "ngit-rev" (rev &optional tree))
(declare-function ngit-tree-lookup "ngit-rev" (repo tree-hex path))
(defvar ngit--invocation-directory nil)
(defvar ngit-rev-only-to-die)
(defvar ngit-rev-diagnose-prefix)
(defvar ngit-rev-record-path)
(defvar ngit-rev-path-context)

(defun ngit-rev-index--prefix (repo)
  "Return the invocation directory relative to the worktree, or nil."
  (let* ((top (ngit-repo-toplevel repo))
         (root (and top (file-name-as-directory (file-truename top))))
         (cwd (file-name-as-directory
               (file-truename (or ngit--invocation-directory default-directory))))
         (gitdir (file-name-as-directory (file-truename (ngit-repo-gitdir repo)))))
    (when (and root (string-prefix-p root cwd) (not (string-prefix-p gitdir cwd)))
      (substring cwd (length root)))))

(defun ngit-rev-resolve-relative-path (repo path)
  "Resolve explicitly cwd-relative PATH into a worktree-relative path."
  (let ((prefix (ngit-rev-index--prefix repo)))
    (unless prefix
      (ngit--die "fatal: relative path syntax can't be used outside working tree"))
    (let ((parts (reverse (split-string prefix "/" t))))
      (dolist (part (split-string path "/" t))
        (cond
         ((string= part "."))
         ((string= part "..")
          (unless parts
            (ngit--die "fatal: '%s' is outside repository at '%s'"
                       path (directory-file-name (ngit-repo-toplevel repo))))
          (pop parts))
         (t (push part parts))))
      (when (and parts (or (string-suffix-p "/" path)
                           (string-suffix-p "/." path)
                           (string-suffix-p "/.." path)))
        (push "" parts))
      (mapconcat #'identity (nreverse parts) "/"))))

(defun ngit-rev-index--disk-path-p (repo path)
  "Whether PATH names something on disk from REPO's worktree root."
  (let* ((base (or (ngit-repo-toplevel repo) default-directory))
         (file (if (string-prefix-p "/" path) path
                 (concat (file-name-as-directory base) path))))
    (and (not (string= path ""))
         (if (string-suffix-p "/" path) (file-directory-p file)
           (or (file-exists-p file) (file-symlink-p file))))))

(defun ngit-rev-index--diagnose (repo entries path stage first)
  "Report why PATH could not be resolved in ENTRIES at STAGE."
  (when first
    (ngit--die "fatal: path '%s' is in the index, but not at stage %d\nhint: Did you mean ':%d:%s'?"
               path stage (aref first 3) path))
  (let* ((prefix (and ngit-rev-diagnose-prefix (ngit-rev-index--prefix repo)))
         (full (and prefix (concat prefix path)))
         (entry (and full (ngit-index-lookup entries (encode-coding-string full 'utf-8)))))
    (when (and entry (/= (aref entry 2) #o40000))
      (ngit--die "fatal: path '%s' is in the index, but not '%s'\nhint: Did you mean ':%d:%s' aka ':%d:./%s'?"
                 full path (aref entry 3) full (aref entry 3) path)))
  (if (ngit-rev-index--disk-path-p repo path)
      (ngit--die "fatal: path '%s' exists on disk, but not in the index" path)
    (ngit--die "fatal: path '%s' does not exist (neither on disk nor in the index)" path)))

(defun ngit-rev-diagnose-tree-path (repo tree path spec)
  "Report why PATH could not be resolved in TREE named by SPEC."
  (when (ngit-rev-index--disk-path-p repo path)
    (ngit--die "fatal: path '%s' exists on disk, but not in '%s'" path spec))
  (let* ((prefix (and ngit-rev-diagnose-prefix (ngit-rev-index--prefix repo)))
         (full (and prefix (concat prefix path))))
    (when (and tree full (ngit-tree-lookup repo tree (encode-coding-string full 'utf-8)))
      (ngit--die "fatal: path '%s' exists, but not '%s'\nhint: Did you mean '%s:%s' aka '%s:./%s'?"
                 full path spec full spec path)))
  (ngit--die "fatal: path '%s' does not exist in '%s'" path spec))

(defun ngit-rev-index (repo rev)
  "Resolve index revision REV, or signal the usual unknown-name error."
  (let* ((staged (and (>= (length rev) 3) (= (aref rev 2) ?:)
                      (<= ?0 (aref rev 1) ?3)))
         (stage (if staged (- (aref rev 1) ?0) 0))
         (path (substring rev (if staged 3 1)))
         (path (if (or (string-prefix-p "./" path) (string-prefix-p "../" path))
                   (ngit-rev-resolve-relative-path repo path) path))
         (raw (encode-coding-string path 'utf-8))
         (entries (ngit-index-entries repo))
         (pos (ngit-index-find entries raw))
         (first nil)
         (entry nil))
    (while (and (not entry) (< pos (length entries))
                (string= (aref (aref entries pos) 0) raw))
      (let ((candidate (aref entries pos)))
        (unless (= (aref candidate 2) #o40000)
          (unless first (setq first candidate))
          (when (= (aref candidate 3) stage) (setq entry candidate))))
      (setq pos (1+ pos)))
    (cond
     (entry
      (when ngit-rev-record-path
        (setq ngit-rev-path-context (cons raw (aref entry 2))))
      (ngit-hex (aref entry 1)))
     (t
      (when (and ngit-rev-only-to-die (> (length rev) 1) (/= (aref rev 1) ?/))
        (ngit-rev-index--diagnose repo entries path stage first))
      (ngit-rev--unknown-name rev)))))

(provide 'ngit-rev-index)
;;; ngit-rev-index.el ends here
