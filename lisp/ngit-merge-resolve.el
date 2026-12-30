;;; ngit-merge-resolve.el --- Resolve strategy helper -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-merge-octopus)
(require 'ngit-merge-tree-cmd)
(require 'cl-lib)

(defvar ngit-octopus-resolve-helper)

(defun ngit-merge-resolve-try (repo head remote base-trees &optional trees trivial)
  "Try a two-head resolve merge without changing the index or work tree."
  (let* ((ngit-octopus--written nil)
         (ngit-octopus-resolve-helper t)
         (ngit-octopus-conflict-texts nil)
         (ngit-octopus-raw-checkout (make-hash-table :test 'equal))
         (attempt (catch 'ngit-octopus
                    (ngit-octopus--run repo head (list remote) (list remote) base-trees trees trivial))))
    (if (eq attempt 2)
        (list :strategy-failed t)
      (pcase-let* ((`(,status ,table ,unmerged ,image ,_failures) attempt)
                   (entries (ngit-octopus--index table unmerged))
                   (clean (ngit-octopus--index table nil))
                   (conflicts (mapcar #'car unmerged))
                   (worktree (if image (vconcat (sort (append clean image nil) #'ngit--entry-less))
                               clean))
                   (tree (and (= status 0) (ngit-ct-update repo (ngit-ct-new) clean))))
        (list :entries entries :worktree worktree :tree tree :conflicts conflicts
              :cache-tree (and conflicts (ngit-ct-new)) :keep-auto-merge t
              :raw-checkout ngit-octopus-raw-checkout
              :resolve-texts ngit-octopus-conflict-texts)))))

(defun ngit-merge-resolve-trivial (repo head remote base-tree quiet)
  "Attempt a trivial index merge of HEAD and REMOTE over BASE-TREE."
  (ngit--emit "Trying really trivial in-index merge...\n")
  (let ((attempt (ngit-merge-resolve-try repo head remote (list base-tree) nil t)))
    (if (plist-get attempt :strategy-failed)
        (progn (ngit--emit "Nope.\n") nil)
      (ngit--emit "Wonderful.\n")
      (unless quiet (ngit--emit "In-index merge\n"))
      (plist-put attempt :trivial t))))

(defun ngit-merge-resolve-porcelain (repo head remote bases xopts try-trivial &optional quiet)
  "Run resolve, optionally attempting a trivial in-index merge first."
  (let ((base-trees (mapcar (lambda (commit) (ngit-unhex (ngit--c-tree commit))) bases))
        options)
    (or (and try-trivial (= (length base-trees) 1)
             (ngit-merge-resolve-trivial repo head remote (car base-trees) quiet))
        (cond
         ;; The strategy hands its options to read-tree.
         ((and xopts (eq (setq options (ngit-read-tree-resolve-options xopts)) :invalid))
          (list :strategy-failed t))
         ((not bases) (list :strategy-failed t))
         ((and (or (alist-get 'debug options) (alist-get 'output options))
               (/= 0 (ngit-read-tree-resolve-output
                      repo xopts (ngit--c-hex (car bases)) head remote)))
          (list :strategy-failed t))
         ;; These leave the index as it was, so the result is our side.
         ((or (alist-get 'dry options) (alist-get 'debug options) (alist-get 'output options))
          (ngit--emit "Trying simple merge.\n")
          (let ((ours (ngit--switch-tree repo head)))
            (plist-put (ngit-merge-trees repo ours ours ours "HEAD" "HEAD")
                       :keep-auto-merge t)))
         (t (ngit-merge-resolve-try repo head remote base-trees))))))

(defun ngit-merge-resolve--usage ()
  (ngit--emit "usage: git merge-resolve \n")
  (ngit--die-with 0 ""))

(defun ngit-cmd-merge-resolve (repo args)
  "Run the resolve strategy helper for one head and one remote."
  (when (member "-h" args) (ngit-merge-resolve--usage))
  (ngit-octopus--require-toplevel repo)
  (let* ((current (ngit-resolve-ref repo "HEAD"))
         (staged (and current (ngit-diff-tree-index repo (ngit--switch-tree repo current))))
         (separator (cl-position "--" args :test #'equal))
         (operands (if separator
                       (append (cl-subseq args 0 separator) (nthcdr (1+ separator) args))
                     args)))
    (when staged
      (ngit-octopus--report-staged staged)
      (ngit--die-with 2 ""))
    (when (or (null operands)
              (and separator (or (= separator 0) (> (- (length args) separator) 3))))
      (ngit--die-with 2 ""))
    (let ((option (seq-find (lambda (arg) (and (> (length arg) 1) (string-prefix-p "-" arg)))
                            operands)))
      (when option
        (if (string-prefix-p "--" option)
            (ngit-merge--resolve-option-error (substring option 2))
          (ngit-merge--resolve-option-error (aref option 1) t))
        (ngit--die-with 2 "")))
    (if (null (cddr operands))
        (condition-case err
            (progn
              (ngit-cmd-read-tree repo (append '("-m" "-u" "--aggressive") operands))
              (ngit--emit "Trying simple merge.\n")
              0)
          (ngit-fatal (ngit--die-with 2 "%s" (cadr err))))
      (let* ((remote-name (car (last operands)))
             (head-name (car (last operands 2)))
             (base-trees (mapcar (lambda (name)
                                   (let* ((hex (ngit-merge-resolve--object repo name))
                                          (tree (ngit-rev-lookup-tree repo hex)))
                                     (unless tree (ngit--die-with 2 "fatal: Not a valid object name %s" name))
                                     (ngit-unhex tree)))
                                 (butlast operands 2)))
             (head (ngit-merge-resolve--object repo head-name))
             (remote (ngit-merge-resolve--object repo remote-name))
             (ngit-octopus-resolve-helper t)
             (ngit-octopus-conflict-texts nil))
        (car (ngit-octopus-merge repo head (list remote) (list remote-name) base-trees nil current))))))

(defun ngit-merge-resolve--object (repo name)
  (or (ngit-rev-try repo name)
      (ngit--die-with 2 "fatal: Not a valid object name %s" name)))

(provide 'ngit-merge-resolve)
;;; ngit-merge-resolve.el ends here
