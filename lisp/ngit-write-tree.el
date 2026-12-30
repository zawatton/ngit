;;; ngit-write-tree.el --- Write the index's tree or a subtree -*- lexical-binding: t; -*-

(require 'ngit-write)
(eval-when-compile (require 'subr-x))

(defun ngit-write-tree--report-unmerged (unmerged)
  "Report the unmerged entries that prevent writing a tree."
  (let ((n 0))
    (dolist (entry unmerged)
      (when (< n 10)
        (ngit-native-write-stderr
         (format "%s: unmerged (%s)\n" (aref entry 0) (ngit-hex (aref entry 1)))))
      (when (= n 10) (ngit-native-write-stderr "...\n"))
      (setq n (1+ n)))))

(defun ngit-write-tree--check-unmerged (index)
  (let ((unmerged (aref index 9)))
    (when unmerged
      (ngit-write-tree--report-unmerged unmerged)
      (ngit--die "fatal: git-write-tree: error building trees"))))

(defun ngit-write-tree--check-objects (repo entries)
  (dotimes (i (length entries))
    (let* ((entry (aref entries i))
           (mode (aref entry 2))
           (bin (aref entry 1)))
      (unless (or (= mode #o160000) (memq 'ita (aref entry 5))
                  (ngit-object-exists-p repo bin))
        (ngit-native-write-stderr
         (format "error: invalid object %06o %s for '%s'\n"
                 mode (ngit-hex bin) (aref entry 0)))
        (ngit--die "fatal: git-write-tree: error building trees")))))

(defun ngit-write-tree--subtree (root prefix)
  (let ((node root)
        (parts (split-string (ngit-refname-bytes prefix) "/+")))
    (when (equal (car (last parts)) "") (setq parts (butlast parts)))
    (dolist (name parts)
      (setq node (and node (ngit--ct-sub node name nil))))
    (or (and node (aref node 1))
        (ngit--die "fatal: git-write-tree: prefix %s not found" prefix))))

(defun ngit-cmd-write-tree (repo args)
  (let (missing prefix stop)
    (while (and args (not stop))
      (let ((arg (pop args)))
        (cond
         ((equal arg "-h") (ngit--option-help "write-tree"))
         ((ngit--option-stop-p arg) (setq stop t))
         ((equal arg "--missing-ok") (setq missing t))
         ((equal arg "--no-missing-ok") (setq missing nil))
         ((equal arg "--no-prefix") (setq prefix nil))
         ((string-prefix-p "--prefix=" arg) (setq prefix (substring arg 9)))
         ((equal arg "--prefix")
          (setq prefix (or (pop args) (ngit--option-missing "write-tree" arg))))
         ((string-prefix-p "--no-prefix=" arg)
          (ngit--die-with 129 "error: option `no-prefix' takes no value"))
         ((and (string-prefix-p "-" arg) (not (equal arg "-")))
          (ngit--option-error "write-tree" arg "error: unknown option `%s'"
                              (string-remove-prefix "--" arg))))))
    (let ((lock (ngit-repo-lock repo (ngit-index-file repo))))
      (unwind-protect
          (let* ((index (ngit-read-index repo))
                 (entries (aref index 0))
                 (root (or (ngit-ct-root index) (ngit-ct-new)))
                 (was-valid (and (ngit-ct-fully-valid-p root) (aref root 1)
                                 (ngit-object-exists-p repo (aref root 1))))
                 bin)
            (ngit-write-tree--check-unmerged index)
            (unless (or was-valid missing) (ngit-write-tree--check-objects repo entries))
            (setq bin (ngit-ct-update repo root entries))
            (when (and prefix (not (equal prefix "")))
              (setq bin (ngit-write-tree--subtree root prefix)))
            (unless was-valid
              (ngit-commit-lock lock (ngit-index-bytes repo index entries root))
              (setq lock nil)
              (aset repo 6 nil)
              (ngit-hook-run repo "post-index-change" '("0" "0")))
            (ngit--emit (ngit-hex bin) "\n"))
        (when lock (ngit-unlock lock))))
    0))

(provide 'ngit-write-tree)
