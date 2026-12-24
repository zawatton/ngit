;;; ngit-merge-submodule.el --- merging two gitlinks -*- lexical-binding: t; -*-

;;; Commentary:

;; merge_submodule of merge-ort.c.  The search for an existing merge that
;; contains both commits is not done; the conflict is reported without it.

;;; Code:

(require 'ngit-submodule-walk)

(declare-function ngit-abbrev "ngit-diff" (repo hex &optional length))

(defvar ngit-merge-submodule-conflicts nil
  "Submodules left in conflict, each (PATH . ABBREV-OF-THEIRS), newest first.")

(defun ngit-merge-submodule--ancestor-p (sub one two)
  "Whether the commit ONE is an ancestor of TWO in SUB."
  (let ((result (ngit-submodule-run (ngit-repo-toplevel sub)
                                    (list "merge-base" "--is-ancestor"
                                          (ngit-hex one) (ngit-hex two))
                                    'capture)))
    (eql (car result) 0)))

(defun ngit-merge-submodule (repo path base ours theirs depth)
  "Merge the gitlinks BASE, OURS and THEIRS, index entries, at PATH.
Return (ENTRY CLEAN MESSAGES)."
  (let* ((sub (and base (ngit-submodule-walk-open repo path)))
         (failed (concat "Failed to merge submodule " path))
         (conflict (concat "CONFLICT (submodule): Merge conflict in " path))
         (problem
          (cond ((not base) "")
                ((not sub) " (not checked out)")
                ((not (seq-every-p (lambda (e) (ngit-object-exists-p sub (aref e 1)))
                                   (list base ours theirs)))
                 " (commits not present)")
                ((not (and (ngit-merge-submodule--ancestor-p sub (aref base 1) (aref ours 1))
                           (ngit-merge-submodule--ancestor-p sub (aref base 1) (aref theirs 1))))
                 " (commits don't follow merge-base)"))))
    (cond
     (problem
      (list (or base ours) nil
            (if (equal problem "") (list conflict) (list (concat failed problem) conflict))))
     ((ngit-merge-submodule--ancestor-p sub (aref ours 1) (aref theirs 1))
      (list theirs t (list (concat "Note: Fast-forwarding submodule " path " to "
                                   (ngit-hex (aref theirs 1))))))
     ((ngit-merge-submodule--ancestor-p sub (aref theirs 1) (aref ours 1))
      (list ours t (list (concat "Note: Fast-forwarding submodule " path " to "
                                 (ngit-hex (aref ours 1))))))
     (t
      (when (= depth 0)
        (push (cons path (ngit-abbrev sub (ngit-hex (aref theirs 1))))
              ngit-merge-submodule-conflicts))
      (list base nil (list failed conflict))))))

(defun ngit-merge-submodule-hint ()
  "Return the advice on the submodules in conflict."
  (concat
   "hint: Recursive merging with submodules currently only supports trivial cases.\n"
   "hint: Please manually handle the merging of each conflicted submodule.\n"
   "hint: This can be accomplished with the following steps:\n"
   (mapconcat (lambda (one)
                (format (concat "hint:  - go to submodule (%s), and either merge commit %s\n"
                                "hint:    or update to an existing commit which has merged those changes\n")
                        (car one) (cdr one)))
              (reverse ngit-merge-submodule-conflicts) "")
   "hint:  - come back to superproject and run:\nhint:\n"
   "hint:       git add "
   (mapconcat #'car (reverse ngit-merge-submodule-conflicts) " ")
   "\nhint:\nhint:    to record the above merge or update\n"
   "hint:  - resolve any other conflicts in the superproject\n"
   "hint:  - commit the resulting index in the superproject\n"
   "hint:\nhint: Disable this message with \"git config advice.submoduleMergeConflict false\"\n"))

(provide 'ngit-merge-submodule)
;;; ngit-merge-submodule.el ends here
