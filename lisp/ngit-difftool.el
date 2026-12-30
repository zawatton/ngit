;;; ngit-difftool.el --- external diff tool command -*- lexical-binding: t; -*-

;;; Commentary:

;; Cold command module for `difftool'.

;;; Code:

(defvar ngit-diff-helper--direct-trust nil)
(defvar ngit-diff-helper--counter 0)
(defvar ngit-diff--queue-total)
(defvar ngit-wt--strict-links)
(defvar ngit-wt--refresh-clean)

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

(defun ngit-difftool--prompt (counter total path tool)
  "Ask whether to launch TOOL for PATH, as diff.c's difftool prompt does."
  (require 'ngit-diff-helper)
  (princ (format "\nViewing (%d/%d): '%s'\nLaunch '%s' [Y/n]? "
                 counter total path tool))
  (let* ((owner (nl-ffi-memory-allocate 1))
         (addr (nl-ffi-memory-address owner)) (answer nil) (done nil) (seen nil))
    (unwind-protect
        (while (not done)
          (let ((n (ngit-native-fd-read 0 addr 1)))
            (cond
             ((<= n 0) (setq answer 'eof done t))
             ((= (aref (ptr-read-bytes addr 1) 0) ?\n)
              (unless seen (setq answer 'yes))
              (setq done t))
             ((memq (aref (ptr-read-bytes addr 1) 0) '(?n ?N))
              (setq answer 'no done t))
             (t (setq seen t answer 'yes)))))
      (nl-ffi-memory-release owner))
    answer))

(defun ngit-difftool--worktree (repo command trust prompt tool)
  "Run configured COMMAND for each unstaged work-tree change in REPO."
  (require 'ngit-diff)
  (require 'ngit-diff-helper)
  (let* ((refresh nil)
         (ngit-wt--strict-links t)
         (ngit-diff-helper--direct-trust trust)
         (ngit-wt--refresh-clean
          (unless (equal (getenv "GIT_OPTIONAL_LOCKS") "0")
            (lambda (source index entry position st)
              (when (and (eq source repo) (aref entry 4) (null (aref entry 5))
                         (not (ngit-index-size-changed-p index entry st)))
                (let ((replacement (ngit-status--refresh-stat index entry st)))
                  (when replacement (push (cons position replacement) refresh)))))))
         (changes (ngit-wt-changes repo t nil nil nil (cons t nil)))
         (ngit-diff-helper--counter 0)
         (ngit-diff--queue-total (length changes)))
    (when (and refresh (ngit-config-bool repo "diff.autorefreshindex" t))
      (ngit-status--write-refresh repo refresh))
    (let ((counter 0))
      (dolist (change changes)
        (setq counter (1+ counter))
        (let ((answer (if prompt
                          (ngit-difftool--prompt counter (length changes)
                                                  (decode-coding-string (aref change 0) 'utf-8)
                                                  tool)
                        'yes)))
          (when (and (eq answer 'eof) trust)
            (ngit--die "fatal: external diff died, stopping at %s"
                       (decode-coding-string (aref change 0) 'utf-8)))
          (when (eq answer 'yes)
            (princ (ngit-diff-helper-run-change repo (cons command nil) change nil t))))))
    0))

(defun ngit-cmd-difftool (_repo args)
  "Handle `difftool' --tool-help and its two-file --no-index form in ARGS."
  (when (member "-h" args) (ngit--option-help "difftool"))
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
    (let ((tool nil) (extcmd nil) (no-prompt nil) (prompt-set nil) (no-index nil)
          (trust nil) (trust-set nil)
          (gui nil) (files nil) (rest args))
      (while rest
        (let ((arg (pop rest)))
          (cond
           ((string-prefix-p "--tool=" arg) (setq tool (substring arg 7)))
           ((member arg '("--tool" "-t"))
            (unless rest (ngit--die "error: option '%s' requires a value" arg))
            (setq tool (pop rest)))
           ((string-prefix-p "--extcmd=" arg) (setq extcmd (substring arg 9)))
           ((member arg '("--extcmd" "-x"))
            (unless rest (ngit--die "error: option '%s' requires a value" arg))
            (setq extcmd (pop rest)))
           ((equal arg "--no-extcmd") (setq extcmd nil))
           ((equal arg "--trust-exit-code") (setq trust t trust-set t))
           ((equal arg "--no-trust-exit-code") (setq trust nil trust-set t))
           ((equal arg "--no-prompt") (setq no-prompt t prompt-set t))
           ((equal arg "--prompt") (setq no-prompt nil prompt-set t))
           ((member arg '("-g" "--gui")) (setq gui t))
           ((equal arg "--no-gui") (setq gui nil))
           ((equal arg "--no-index") (setq no-index t))
           ((equal arg "--") (setq files (append files (reverse rest)) rest nil))
           ((string-prefix-p "-" arg)
            (ngit--die "error: unknown option `%s'" arg))
           (t (push arg files)))))
      (setq files (nreverse files))
      (unless (if no-index (= (length files) 2) (null files))
        (ngit--die "usage: git difftool [<options>] [<commit> [<commit>]] [--] [<path>...]"))
      (let* ((name (or tool (and gui (ngit-config-get _repo "diff.guitool"))
                       (ngit-config-get _repo "diff.tool")
                       (ngit-config-get _repo "merge.tool")))
             (command (or extcmd
                          (and name (ngit-config-get _repo (concat "difftool." name ".cmd")))))
             (prompt (if prompt-set (not no-prompt)
                       (ngit-config-bool _repo "difftool.prompt" t)))
             (trust (if trust-set trust (ngit-config-bool _repo "difftool.trustexitcode" nil)))
             (cwd (or ngit--invocation-directory default-directory))
             (local (and no-index (expand-file-name (car files) cwd)))
             (remote (and no-index (expand-file-name (cadr files) cwd))))
        (when (and gui tool)
          (ngit--die "fatal: options '--gui' and '--tool' cannot be used together"))
        (unless command
          (ngit--die "No difftool configured. Set diff.tool or difftool.<tool>.cmd."))
        (if no-index
            (let ((local-data (ngit-difftool--file-bytes local))
                  (remote-data (ngit-difftool--file-bytes remote)))
              (if (string= local-data remote-data)
                  0
                (let ((answer (if prompt
                                  (ngit-difftool--prompt 1 1 (car files) (or extcmd name))
                                'yes)))
                  (if (not (eq answer 'yes))
                      (progn
                        (when (and trust (eq answer 'eof))
                          (ngit--die "fatal: external diff died, stopping at %s" (car files)))
                        1)
                  (require 'ngit-diff-helper)
                  (let ((result (ngit-diff-helper--run
                                 _repo command nil
                                 (list (concat "LOCAL=" local) (concat "REMOTE=" remote)))))
                    (unless (car result)
                      (ngit--die "fatal: external diff died, stopping"))
                    (unless (string= (cdr result) "") (princ (cdr result)))
                    (when (and trust (not (eq (car result) 0)))
                      (ngit--die "fatal: external diff died, stopping at %s" (car files)))
                    1)))))
          (when files
            (ngit--die "difftool path arguments are not supported yet"))
          (ngit-difftool--worktree _repo command trust prompt (or extcmd name)))))))

(provide 'ngit-difftool)

;;; ngit-difftool.el ends here
