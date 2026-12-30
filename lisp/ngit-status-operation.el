;;; ngit-status-operation.el --- Long status during sequencer operations -*- lexical-binding: t; -*-

(require 'ngit-rev)

(declare-function ngit--emit "ngit-cli" (&rest strings))

(defun ngit-status-rebase--read (directory name)
  (let ((file (expand-file-name name directory)))
    (when (file-exists-p file) (ngit--read-file file))))

(defun ngit-status-rebase--commands (repo directory name)
  (let ((comment (or (and (require 'ngit-editor nil t) (ngit-editor-comment repo)) "#"))
        (lines (split-string (or (ngit-status-rebase--read directory name) "") "\n" t))
        (commands nil))
    (dolist (line lines (nreverse commands))
      (let ((line (string-trim line)))
        (unless (or (string-empty-p line) (string-prefix-p comment line))
          (push line commands))))))

(defun ngit-status-rebase--emit-command (repo line)
  ;; git abbreviates whatever the second word names, a branch too.
  (when (string-match "\\`\\([^ ]+\\) \\([^ ]+\\)\\(?: \\(.*\\)\\)?\\'" line)
    (let ((command (match-string 1 line)) (name (match-string 2 line))
          (rest (or (match-string 3 line) "")))
      (unless (member command '("exec" "x" "label" "l"))
        (let ((hex (if (string-match-p "\\`[[:xdigit:]]\\{40,64\\}\\'" name) name
                     (ngit-rev-try repo name))))
          (when hex
            (setq line (concat command " " (ngit-abbrev repo hex) " " rest)))))))
  (ngit--emit "   " line "\n"))

(defun ngit-status-rebase (repo directory branch unmerged staged)
  "Emit the long status of an in-progress rebase."
  (let* ((interactive (file-exists-p (expand-file-name "interactive" directory)))
         (ref (string-trim (or (ngit-status-rebase--read directory "head-name") "")))
         (onto-value (string-trim (or (ngit-status-rebase--read directory "onto") "")))
         (onto (unless (string-empty-p onto-value) (ngit-abbrev repo onto-value)))
         (on-branch (string-prefix-p "refs/heads/" ref))
         (description (if (and on-branch onto)
                          (concat "rebasing branch '" (ngit-refname-text (substring ref 11))
                                  "' on '" onto "'")
                        "rebasing")))
    (unless branch
      (ngit--emit (if interactive "interactive rebase in progress" "rebase in progress")
                  (if onto (concat "; onto " onto) "") "\n"))
    (when interactive
      (let* ((done (ngit-status-rebase--commands repo directory "done"))
             (todo (ngit-status-rebase--commands repo directory "git-rebase-todo"))
             (completed (length done))
             (remaining (length todo)))
        (unless done (ngit--emit "No commands done.\n"))
        (when done
          (ngit--emit (if (= completed 1)
                          "Last command done (1 command done):\n"
                        (format "Last commands done (%d commands done):\n" completed)))
          (dolist (line (last done 2)) (ngit-status-rebase--emit-command repo line))
          (when (> completed 2)
            (ngit--emit "  (see more in file .git/rebase-merge/done)\n")))
        (if todo
            (progn
              (ngit--emit (if (= remaining 1)
                              "Next command to do (1 remaining command):\n"
                            (format "Next commands to do (%d remaining commands):\n" remaining)))
              (dolist (line (seq-take todo 2)) (ngit-status-rebase--emit-command repo line))
              (ngit--emit "  (use \"git rebase --edit-todo\" to view and edit)\n"))
          (ngit--emit "No commands remaining.\n"))))
    (if (file-exists-p (expand-file-name "../MERGE_HEAD" directory))
        ;; The merge is described instead, after the list.
        (when interactive (ngit--emit "\n"))
      (cond
       (unmerged
        (ngit--emit "You are currently " description ".\n"
                    "  (fix conflicts and then run \"git rebase --continue\")\n"
                    "  (use \"git rebase --skip\" to skip this patch)\n"
                    "  (use \"git rebase --abort\" to check out the original branch)\n\n"))
       ((or (not interactive)
            (file-exists-p (expand-file-name "../MERGE_MSG" directory)))
        (ngit--emit "You are currently " description ".\n"
                    "  (all conflicts fixed: run \"git rebase --continue\")\n\n"))
       (t
        (ngit--emit "You are currently editing a commit "
                    (if (and on-branch onto) (concat "while " description) "during a rebase")
                    (if (bound-and-true-p ngit--status-amend-p) ".\n\n"
                      (concat ".\n  (use \"git commit --amend\" to amend the current commit)\n"
                              "  (use \"git rebase --continue\" once you are satisfied with your changes)\n\n"))))))))

(defun ngit-status-am (repo)
  "Print the in-progress am status and advice."
  (let* ((patch (expand-file-name "rebase-apply/patch" (ngit-repo-gitdir repo)))
         (empty (and (file-exists-p patch) (zerop (ngit-native-file-size patch)))))
    (ngit--emit "You are in the middle of an am session.\n")
    (when empty
      (ngit--emit "The current patch is empty.\n"))
    (when (ngit-config-bool repo "advice.statusHints" t)
      (unless empty
        (ngit--emit "  (fix conflicts and then run \"git am --continue\")\n"))
      (ngit--emit "  (use \"git am --skip\" to skip this patch)\n")
      (when empty
        (ngit--emit "  (use \"git am --allow-empty\" to record this patch as an empty commit)\n"))
      (ngit--emit "  (use \"git am --abort\" to restore the original branch)\n"))
    (ngit--emit "\n")))

(provide 'ngit-status-operation)
