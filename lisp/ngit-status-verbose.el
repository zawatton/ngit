;;; ngit-status-verbose.el --- patch output in long status -*- lexical-binding: t; -*-

;; builtin/commit.c passes the verbosity counter through to wt-status.

(require 'ngit-diff)

(defun ngit-status-verbose (repo st paths level)
  "Emit staged and, at LEVEL two or higher, unstaged patches for ST."
  (let ((both (> level 1))
        (staged (plist-get st :staged))
        (unstaged (plist-get st :unstaged))
        (path-args (cons "--" paths)))
    (when (or (not both) staged (plist-get st :unmerged))
      (when (and both staged) (ngit--emit "Changes to be committed:\n"))
      (ngit-cmd-diff
       repo (append '("--cached" "--patch" "--ita-invisible-in-index")
                    (and both '("--src-prefix=c/" "--dst-prefix=i/")) path-args)))
    (when (and both unstaged)
      (ngit--emit "--------------------------------------------------\n"
                  "Changes not staged for commit:\n")
      ;; Status refreshes the index before running this diff.  Restrict the
      ;; patch to paths still dirty after the silent status comparison so
      ;; clean paths whose stat data changed are not converted a second time.
      (let ((process-environment (copy-sequence process-environment))
            (selected nil))
        (dolist (var '("GIT_LITERAL_PATHSPECS" "GIT_GLOB_PATHSPECS"
                       "GIT_NOGLOB_PATHSPECS" "GIT_ICASE_PATHSPECS"))
          (setenv var nil))
        (dolist (change unstaged)
          (push (concat ":(top,literal)" (decode-coding-string (aref change 0) 'utf-8))
                selected)
          (when (aref change 8)
            (push (concat ":(top,literal)" (decode-coding-string (aref change 8) 'utf-8))
                  selected)))
        (ngit-cmd-diff repo (append '("--patch" "--src-prefix=i/" "--dst-prefix=w/" "--")
                                   (nreverse selected)))))))

(provide 'ngit-status-verbose)
;;; ngit-status-verbose.el ends here
