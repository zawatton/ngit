;;; ngit-read-tree-debug.el --- Unpack traversal diagnostics -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-read-tree)
(require 'cl-lib)

(defun ngit-read-tree-debug--entry (label stage entry)
  (ngit--emit label
              (cond ((vectorp entry)
                     (format " %06o #%d %s %s\n" (aref entry 2) stage (aref entry 0)
                             (substring (ngit-hex (aref entry 1)) 0 8)))
                    ((eq entry 'conflict) " (conflict)\n")
                    (t " (missing)\n"))))

(defun ngit-read-tree-debug (trees paths current merge)
  "Print the unpack walk over TREES and CURRENT in MERGE mode."
  (let ((count (length trees)))
    (dolist (path (ngit-read-tree--order trees paths current nil t))
      (let ((sides (mapcar (lambda (tree) (gethash path tree)) trees))
            (base (or (file-name-directory path) ""))
            (name (file-name-nondirectory path))
            (mask 0) (dirs 0))
        (cl-loop for side in sides for i from 0 do
                 (when side (setq mask (logior mask (lsh 1 i))))
                 (when (eq side 'directory) (setq dirs (logior dirs (lsh 1 i)))))
        (unless (zerop mask)
          (ngit--emit (format "* unpack mask %d, dirmask %d, cnt %d %s\n"
                              mask dirs count (string-remove-suffix "/" base)))
          (cl-loop for side in sides for i from 0 do
                   (ngit--emit (format "ent#%d %06o %s\n" i
                                       (cond ((eq side 'directory) #o40000)
                                             ((vectorp side) (aref side 2))
                                             (t 0))
                                       (if side name "(missing)")))))
        (when (and merge (or (zerop mask) (/= mask dirs)))
          (ngit--emit (format "* %d-way merge\n" count))
          (ngit-read-tree-debug--entry "index" 0 (gethash path current))
          (cl-loop for tree in trees for side in sides for stage from 1 do
                   (let ((blocked nil))
                     (ngit-read-tree--ancestors path
                       (lambda (parent)
                         (when (vectorp (gethash parent tree)) (setq blocked t))))
                     (ngit-read-tree-debug--entry
                      (format "ent#%d" stage) (if (< count 3) (1+ stage) (max 1 (+ stage (- 3 count))))
                      (if (or blocked (eq side 'directory)) 'conflict side)))))))))

(provide 'ngit-read-tree-debug)
;;; ngit-read-tree-debug.el ends here
