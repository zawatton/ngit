;;; ngit-merge-one-file.el --- Resolve one unmerged path -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-octopus)
(require 'ngit-checkout)
(require 'ngit-write)

(defconst ngit-merge-one-file--usage
  "usage: git merge-one-file <orig blob> <our blob> <their blob> <path> <orig mode> <our mode> <their mode>\n\nBlob ids and modes should be empty for missing files.\n")

(defun ngit-cmd-merge-one-file (repo args)
  "Merge one path using the stage entries in the index."
  (unless (= (length args) 7)
    (ngit-native-write-stderr ngit-merge-one-file--usage)
    (ngit--die-with 1 ""))
  (let* ((path (nth 3 args))
         (index (ngit-read-index repo))
         (entries (aref index 0))
         (start (ngit-index-find entries path))
         (group (and (< start (length entries))
                     (equal path (aref (aref entries start) 0))
                     (ngit-index-group entries start))))
    (unless group
      (ngit-native-write-stderr (format "git checkout-index: %s does not exist at stage 2\n" path))
      (ngit--die-with 1 ""))
    (let* ((stages
            (let ((n 1) found)
              (dolist (pair (list (cons (nth 0 args) (nth 4 args))
                                  (cons (nth 1 args) (nth 5 args))
                                  (cons (nth 2 args) (nth 6 args))))
                (unless (equal (car pair) "")
                  (push (vector path (ngit-unhex (car pair))
                                (string-to-number (cdr pair) 8) n nil nil nil)
                        found))
                (setq n (1+ n)))
              (nreverse found)))
           (result (ngit-octopus--one-file repo path stages))
           (ok (car result))
           (entry (cadr result))
           (untouched (caddr result))
           (fresh (and entry (not untouched) (ngit-checkout-entry repo entry))))
      (when (and ok fresh)
        (let* ((updated (ngit-index-overlay entries (list fresh) (list path)))
               (lock (ngit-repo-lock repo (ngit-index-file repo))))
          (unwind-protect
              (progn
                (ngit-commit-lock lock (ngit-index-bytes repo index updated (ngit-ct-new)))
                (setq lock nil))
            (when lock (ngit-unlock lock)))
          (aset repo 6 nil)))
      (if ok 0 1))))

(provide 'ngit-merge-one-file)
;;; ngit-merge-one-file.el ends here
