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

(defconst ngit-difftool--builtin-commands
  '(("araxis" . ("araxis" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("bc" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("bc3" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("bc4" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("codecompare" . ("CodeCompare" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("deltawalker" . ("DeltaWalker" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("diffmerge" . ("diffmerge" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("diffuse" . ("diffuse" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("ecmerge" . ("ecmerge" "%TOOL% --default --mode=diff2 \"$LOCAL\" \"$REMOTE\""))
    ("emerge" . ("emacs" "%TOOL% -f emerge-files-command \"$LOCAL\" \"$REMOTE\""))
    ("examdiff" . ("ExamDiff.com" "%TOOL% \"$LOCAL\" \"$REMOTE\" -nh"))
    ("guiffy" . ("guiffy" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("gvimdiff" . ("gvim" "%TOOL% -R -f -d -c \"wincmd l\" -c 'cd $GIT_PREFIX' \"$LOCAL\" \"$REMOTE\""))
    ("kdiff3" . ("kdiff3" "%TOOL% --L1 \"$LOCAL (A)\" --L2 \"$LOCAL (B)\" \"$LOCAL\" \"$REMOTE\""))
    ("kompare" . ("kompare" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("meld" . ("meld" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("nvimdiff" . ("nvim" "%TOOL% -R -f -d -c \"wincmd l\" -c 'cd $GIT_PREFIX' \"$LOCAL\" \"$REMOTE\""))
    ("opendiff" . ("opendiff" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("p4merge" . ("p4merge" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("smerge" . ("smerge" "%TOOL% mergetool \"$LOCAL\" \"$REMOTE\" -o \"$LOCAL\""))
    ("tkdiff" . ("tkdiff" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("vimdiff" . ("vim" "%TOOL% -R -f -d -c \"wincmd l\" -c 'cd $GIT_PREFIX' \"$LOCAL\" \"$REMOTE\""))
    ("vscode" . ("code" "%TOOL% --wait --diff \"$LOCAL\" \"$REMOTE\""))
    ("winmerge" . ("WinMergeU.exe" "%TOOL% -u -e \"$LOCAL\" \"$REMOTE\""))
    ("xxdiff" . ("xxdiff" "%TOOL% -R 'Accel.Search: \"Ctrl+F\"' -R 'Accel.SearchForward: \"Ctrl+G\"' \"$LOCAL\" \"$REMOTE\""))))

(defun ngit-difftool--builtin-command (repo name)
  "Return the built-in diff command for NAME in REPO, honoring its .path."
  (let ((entry (assoc name ngit-difftool--builtin-commands)))
    (when entry
      (require 'ngit-diff-helper)
      (let* ((program (or (ngit-config-get repo (concat "difftool." name ".path"))
                          (cadr entry)))
             (template (caddr entry)))
        (replace-regexp-in-string "%TOOL%"
                                  (ngit-transport--shell-quote program)
                                  template t t)))))

(defun ngit-difftool--available-p (name)
  "Whether NAME is present in PATH."
  (let* ((entry (assoc name ngit-difftool--builtin-commands))
         (program (or (and entry (cadr entry)) name))
         (path (getenv "PATH")) (found nil))
    (dolist (directory (split-string (or path "") path-separator))
      (when (and (not found) (file-executable-p
                              (expand-file-name program
                                                (if (equal directory "") "." directory))))
        (setq found t)))
    found))

(defun ngit-difftool--file-bytes (path)
  "Read PATH as bytes for the initial two-file `--no-index' case."
  (with-temp-buffer
    (insert-file-contents-literally path)
    (buffer-string)))

(defun ngit-difftool--dir-write-side (repo root side files symlinks)
  "Materialize SIDE beneath ROOT; return its destination and updated FILES.
SYMLINKS links the destination to the helper's temporary side when possible."
  (when (/= (nth 1 side) 0)
    (let* ((entry (apply #'ngit-diff-helper--side repo side))
           (source (expand-file-name (nth 1 entry) (ngit-repo-toplevel repo)))
           (relative (decode-coding-string (car side) 'utf-8))
           (destination (expand-file-name relative root)))
      (make-directory (file-name-directory destination) t)
      (when (car entry) (push source files))
      (if (and symlinks (fboundp 'make-symbolic-link))
          (make-symbolic-link source destination t)
        (copy-file source destination t))
      (cons destination files))))

(defun ngit-difftool--dir-diff (repo changes command trust prompt tool symlinks extcmd)
  "Run COMMAND once on temporary directories containing CHANGES of REPO."
  (require 'ngit-diff-helper)
  (let ((local (make-temp-file "git-difftool." t))
        (remote (make-temp-file "git-difftool." t))
        (files nil) (copybacks nil) (tool-status 0))
    (unwind-protect
        (progn
          (dolist (change changes)
            (let* ((path (aref change 0)) (old-path (or (aref change 8) path))
                   (old (list old-path (aref change 2) (aref change 3)
                              (and (> (length change) 10) (aref change 10))
                              (and (> (length change) 10) (aref change 10))))
                   (new (list path (aref change 4) (aref change 5) (aref change 7)
                              (and (aref change 7) t)))
                   (left (ngit-difftool--dir-write-side repo local old files symlinks))
                   (right (ngit-difftool--dir-write-side repo remote new (cdr left) symlinks)))
              (setq files (cdr (or right left)))
              (when (and right (aref change 7))
                (push (list (expand-file-name (decode-coding-string path 'utf-8)
                                              (ngit-repo-toplevel repo))
                            (car right) (ngit-difftool--file-bytes (car right)))
                      copybacks))))
          (when changes
              (let ((result (ngit-diff-helper--run
                             repo command (and extcmd (list local remote))
                             (list (concat "LOCAL=" local) (concat "REMOTE=" remote)))))
                (setq tool-status (or (car result) -1))
                (unless (string= (cdr result) "") (princ (cdr result)))
                (when (and trust (/= tool-status 0))
                  (ngit-native-write-stderr (format "warning: failed: %d\n" tool-status)))))
          (when changes
            (dolist (copyback copybacks)
              (let ((path (nth 0 copyback)) (temporary (nth 1 copyback))
                    (before (nth 2 copyback)))
                (if (file-exists-p temporary)
                    (let ((after (ngit-difftool--file-bytes temporary)))
                      (unless (string= before after)
                        (make-directory (file-name-directory path) t)
                        (require 'ngit-write)
                        (ngit-write-file path after)))
                  (when (file-exists-p path) (delete-file path))))))
          (if (and trust (/= tool-status 0))
              (if (= tool-status -1) 1 tool-status)
            0))
      (ngit-diff-helper--remove files)
      (delete-directory local t)
      (delete-directory remote t))))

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

(defun ngit-difftool--run-changes (repo changes command trust prompt tool dir-diff symlinks extcmd)
  "Run COMMAND for CHANGES of REPO, using difftool's prompt and trust flags."
  (require 'ngit-diff-helper)
  (if dir-diff
      (ngit-difftool--dir-diff repo changes command trust prompt tool symlinks extcmd)
    (let* ((ngit-diff-helper--direct-trust trust)
         (ngit-diff-helper--counter 0)
         (ngit-diff--queue-total (length changes)))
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
            (princ (ngit-diff-helper-run-change
                    repo (cons command nil) change nil (if extcmd 'extcmd t)))))))
    0)))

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
          (trust nil) (trust-set nil) (gui nil) (dir-diff nil) (symlinks nil)
          (files nil) (diff-args nil) (rest args))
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
           ((member arg '("-y" "--no-prompt")) (setq no-prompt t prompt-set t))
           ((equal arg "--prompt") (setq no-prompt nil prompt-set t))
           ((equal arg "--no-tool") (setq tool nil))
           ((equal arg "--no-tool-help") nil)
           ((member arg '("-g" "--gui")) (setq gui t))
           ((equal arg "--no-gui") (setq gui nil))
           ((member arg '("-d" "--dir-diff")) (setq dir-diff t))
           ((equal arg "--no-dir-diff") (setq dir-diff nil))
           ((equal arg "--symlinks") (setq symlinks t))
           ((equal arg "--no-symlinks") (setq symlinks nil))
           ((equal arg "--no-index") (setq no-index t))
           ((equal arg "--index") (setq no-index nil))
           ((equal arg "--")
            (if no-index
                (setq files (append (reverse rest) files))
              (setq diff-args (append (reverse (cons "--" rest)) diff-args)))
            (setq rest nil))
           ((or (string-prefix-p "-" arg) (not no-index)) (push arg diff-args))
           (t (push arg files)))))
      (setq files (nreverse files))
      (setq diff-args (nreverse diff-args))
      (unless (if no-index (= (length files) 2) t)
        (ngit--die "usage: git difftool [<options>] [<commit> [<commit>]] [--] [<path>...]"))
      (let* ((name (or tool (and gui (ngit-config-get _repo "diff.guitool"))
                       (ngit-config-get _repo "diff.tool")
                       (ngit-config-get _repo "merge.tool")))
             (command (or extcmd
                          (and name (ngit-config-get _repo (concat "difftool." name ".cmd")))
                          (and name (ngit-difftool--builtin-command _repo name))))
             (prompt (if prompt-set (not no-prompt)
                       (ngit-config-bool _repo "difftool.prompt" t)))
             (trust (if trust-set trust (ngit-config-bool _repo "difftool.trustexitcode" nil)))
             (cwd (or ngit--invocation-directory default-directory))
             (local (and no-index (expand-file-name (car files) cwd)))
             (remote (and no-index (expand-file-name (cadr files) cwd))))
        (when (and no-index dir-diff)
          (ngit--die "fatal: options '--dir-diff' and '--no-index' cannot be used together"))
        (cond
         ((and gui tool)
          (ngit--die "fatal: options '--gui' and '--tool' cannot be used together"))
         ((and tool extcmd)
          (ngit--die "fatal: options '--tool' and '--extcmd' cannot be used together"))
         ((and gui extcmd)
          (ngit--die "fatal: options '--gui' and '--extcmd' cannot be used together")))
        (unless command
          (ngit--die "No difftool configured. Set diff.tool or difftool.<tool>.cmd."))
        (if no-index
            (if (or (not (file-exists-p local)) (not (file-exists-p remote)))
                (progn
                  (ngit-native-write-stderr
                   (format "error: Could not access '%s'\n"
                           (if (not (file-exists-p local)) (car files) (cadr files))))
                  1)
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
                                 _repo command (and extcmd (list (car files) (cadr files)))
                                 (list (concat "LOCAL=" local) (concat "REMOTE=" remote)
                                       (concat "MERGED=" (car files))
                                       (concat "BASE=" (car files))
                                       "GIT_DIFF_PATH_COUNTER=1" "GIT_DIFF_PATH_TOTAL=1"))))
                    (unless (car result)
                      (ngit--die "fatal: external diff died, stopping"))
                    (unless (string= (cdr result) "") (princ (cdr result)))
                    (when (and trust (not (eq (car result) 0)))
                      (ngit--die "fatal: external diff died, stopping at %s" (car files)))
                    1))))))
          (unless _repo (ngit--die "fatal: not a git repository (or any parent up to mount point /)"))
          (let ((ngit-diff--difftool
                 (list command trust prompt (or extcmd name) dir-diff symlinks extcmd)))
            (catch 'ngit-difftool-stop
              (ngit-cmd-diff _repo diff-args))))))))

(provide 'ngit-difftool)

;;; ngit-difftool.el ends here
