;;; ngit-difftool.el --- external diff tool command -*- lexical-binding: t; -*-

;;; Commentary:

;; Cold command module for `difftool'.

;;; Code:

(defconst ngit-difftool--tools
  '(("araxis" "Use Araxis Merge (requires a graphical session)")
    ("bc" "Use Beyond Compare (requires a graphical session)")
    ("bc3" "Use Beyond Compare (requires a graphical session)")
    ("bc4" "Use Beyond Compare (requires a graphical session)")
    ("codecompare" "Use Code Compare (requires a graphical session)")
    ("deltawalker" "Use DeltaWalker (requires a graphical session)")
    ("diffmerge" "Use DiffMerge (requires a graphical session)")
    ("diffuse" "Use Diffuse (requires a graphical session)")
    ("ecmerge" "Use ECMerge (requires a graphical session)")
    ("emerge" "Use Emacs' Emerge")
    ("examdiff" "Use ExamDiff Pro (requires a graphical session)")
    ("guiffy" "Use Guiffy's Diff Tool (requires a graphical session)")
    ("gvimdiff" "Use gVim (requires a graphical session)")
    ("kdiff3" "Use KDiff3 (requires a graphical session)")
    ("kompare" "Use Kompare (requires a graphical session)")
    ("meld" "Use Meld (requires a graphical session)")
    ("nvimdiff" "Use Neovim")
    ("opendiff" "Use FileMerge (requires a graphical session)")
    ("p4merge" "Use HelixCore P4Merge (requires a graphical session)")
    ("smerge" "Use Sublime Merge (requires a graphical session)")
    ("tkdiff" "Use TkDiff (requires a graphical session)")
    ("vimdiff" "Use Vim")
    ("vscode" "Use Visual Studio Code (requires a graphical session)")
    ("winmerge" "Use WinMerge (requires a graphical session)")
    ("xxdiff" "Use xxdiff (requires a graphical session)")))

(defun ngit-difftool--available-p (name)
  "Whether NAME is present in PATH."
  (if (fboundp 'executable-find)
      (and (executable-find name) t)
    (let ((path (getenv "PATH")) (found nil))
      (dolist (directory (split-string (or path "") path-separator))
        (when (and (not found) (file-executable-p
                                (expand-file-name name (if (equal directory "") "." directory))))
          (setq found t)))
      found)))

(defun ngit-difftool--file-bytes (path)
  "Read PATH as bytes for the initial two-file `--no-index' case."
  (with-temp-buffer
    (insert-file-contents-literally path)
    (buffer-string)))

(defun ngit-cmd-difftool (_repo args)
  "Handle `difftool' --tool-help and its two-file --no-index form in ARGS."
  (if (member "--tool-help" args)
      (progn
        (princ "'git difftool --tool=<tool>' may be set to one of the following:\n")
        (let ((available nil) (missing nil))
          (dolist (tool ngit-difftool--tools)
            (if (ngit-difftool--available-p (car tool))
                (push tool available)
              (push tool missing)))
          (when available
            (dolist (tool (nreverse available))
              (princ (format "\t\t%-16s %s\n" (car tool) (cadr tool))))
            (princ "\n"))
          (when missing
            (princ "The following tools are valid, but not currently available:\n")
            (dolist (tool (nreverse missing))
              (princ (format "\t\t%-16s %s\n" (car tool) (cadr tool))))
            (princ "\n")))
        (princ "Some of the tools listed above only work in a windowed\nenvironment. If run in a terminal-only session, they will fail.\n")
        0)
    (let ((tool nil) (no-prompt nil) (no-index nil) (files nil) (rest args))
      (while rest
        (let ((arg (pop rest)))
          (cond
           ((string-prefix-p "--tool=" arg) (setq tool (substring arg 7)))
           ((equal arg "--tool")
            (unless rest (ngit--die "error: option '%s' requires a value" arg))
            (setq tool (pop rest)))
           ((equal arg "--no-prompt") (setq no-prompt t))
           ((equal arg "--prompt") (setq no-prompt nil))
           ((equal arg "--no-index") (setq no-index t))
           ((equal arg "--") (setq files (append files rest) rest nil))
           ((string-prefix-p "-" arg)
            (ngit--die "error: unknown option `%s'" arg))
           (t (push arg files)))))
      (setq files (nreverse files))
      (unless (and no-index (= (length files) 2))
        (ngit--die "usage: git difftool [<options>] [<commit> [<commit>]] [--] [<path>...]"))
      (let* ((name (or tool (ngit-config-get _repo "diff.tool")))
             (command (and name (ngit-config-get _repo (concat "difftool." name ".cmd"))))
             (cwd (or ngit--invocation-directory default-directory))
             (local (expand-file-name (car files) cwd))
             (remote (expand-file-name (cadr files) cwd)))
        (unless command
          (ngit--die "No difftool configured. Set diff.tool or difftool.<tool>.cmd."))
        (require 'ngit-diff-helper)
        (let ((result (ngit-diff-helper--run
                       _repo command nil
                       (list (concat "LOCAL=" local) (concat "REMOTE=" remote)))))
          (unless (eq (car result) 0)
            (ngit--die "fatal: external diff died, stopping"))
          (unless (string= (cdr result) "") (princ (cdr result)))
          (if (string= (ngit-difftool--file-bytes local)
                       (ngit-difftool--file-bytes remote)) 0 1))))))

(provide 'ngit-difftool)

;;; ngit-difftool.el ends here
