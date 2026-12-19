;;; ngit-command-paths.el --- write-command pathspec adapters -*- lexical-binding: t; -*-

;;; Commentary:

;; Keep literal index ranges fast while sharing invocation and magic parsing.

;;; Code:

(require 'ngit-paths)

(defun ngit-command-path-items (repo paths &optional scoped)
  "Compile PATHS into the range representation used by write commands."
  (let* ((items (ngit-pathspec-items repo paths))
         (originals (copy-sequence paths))
         (shared (seq-some
                  (lambda (item)
                    (and (vectorp item)
                         (or (aref item 2) (aref item 3) (aref item 4) (aref item 8))))
                  items)))
    (when (> (length items) (length paths))
      ;; Keep the implicit positive last to preserve argument indices.
      (setq items (append (cdr items) (list (if scoped (ngit-paths-prefix repo) "")))))
    (mapcar
     (lambda (item)
       (let* ((arg (pop originals))
              ;; Recompile ordinary arguments from their original spelling,
              ;; so ../ retains only the prefix that survives normalization.
              (compiled (if (vectorp item) item
                          (and arg
                               (not (equal (getenv "GIT_LITERAL_PATHSPECS") "1"))
                               (ngit-pathspec-compile repo (concat ":()" arg)))))
              (path (if compiled (aref compiled 0) item))
              (prefix (if compiled (aref compiled 7) 0))
              (wild (and (not (equal (getenv "GIT_LITERAL_PATHSPECS") "1"))
                         compiled (not (aref compiled 1))
                         (ngit--glob-special-p path prefix))))
         (cond
          ((or shared
               (and compiled
                    (or (aref compiled 2) (aref compiled 3)
                        (aref compiled 4) (aref compiled 8)
                        (and wild (ngit--glob-special-p (substring path 0 prefix) 0)))))
           (if compiled (cons compiled 'magic) (cons path nil)))
          ((not wild) (cons path nil))
          ;; The shared matcher also takes the pattern's own text literally.
          (t (cons compiled 'magic)))))
     items)))

(defun ngit-command-path-origin (repo arg)
  "Return ARG with Git's prefix-origin magic for stash diagnostics."
  (if (equal (getenv "GIT_LITERAL_PATHSPECS") "1")
    (progn
      ;; Git pathspec.c:parse_element_magic treats colon-leading arguments
      ;; as ordinary literal paths under the global literal setting.
      (ngit-pathspec-compile repo arg) ; evaluate global-option conflicts
      arg)
    (let* ((item (or (ngit-pathspec-compile repo arg)
		   (ngit-pathspec-compile repo (concat ":()" arg))))
	    ;; Only magic written in ARG counts, not the global settings, which
	    ;; the child command inherits.
	    (close (and (string-prefix-p ":(" arg) (string-search ")" arg)))
	    (names (cond
		     (close (substring arg 2 close))
		     ((string-match "\\`:\\([/!^]+\\)" arg)
		       (let ((short (match-string 1 arg)))
			 (mapconcat #'identity
			   (append (and (string-search "/" short) '("top"))
			     (and (string-match-p "[!^]" short) '("exclude")))
			   ",")))
		     (t "")))
	    (magic (not (string-match-p "\\`,*\\(?:prefix:[0-9]+,*\\)*\\'" names)))
	    (head (concat ":(" (if magic names ""))))
      (concat head (if magic "," "")
	(format "prefix:%d)" (aref item 7)) (aref item 0)
	(if (and (aref item 5) (not (string= (aref item 0) ""))) "/" "")))))

(defun ngit-command-path-class (items path dirp)
  "Classify PATH using literal ranges or the shared magic matcher."
  (if (seq-some (lambda (item) (eq (cdr item) 'magic)) items)
      (ngit-pathspec-class (mapcar #'car items) path dirp)
    (let ((ngit--rv-paths items)) (ngit--ps-class path dirp))))

(defun ngit-command-path-ordered (items paths)
  "Table of the PATHS, in index order, that ITEMS select in one pass.
Nil when no item has a wildcard or magic, and the order cannot matter."
  (when (seq-some (lambda (item) (eq (cdr item) 'magic)) items)
    (let ((table (make-hash-table :test 'equal)))
      (dolist (path (ngit-pathspec-select (mapcar #'car items) paths) table)
        (puthash path t table)))))

(provide 'ngit-command-paths)
;;; ngit-command-paths.el ends here
