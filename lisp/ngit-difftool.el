;;; ngit-difftool.el --- external diff tool command -*- lexical-binding: t; -*-

;;; Commentary:

;; Cold command module for `difftool'.

;;; Code:

(defvar ngit-diff-helper--direct-trust nil)
(defvar ngit-diff-helper--difftool-p nil)
(defvar ngit-diff-helper--counter 0)
(defvar ngit-diff--queue-total)
(defvar ngit-diff--difftool)
(declare-function ngit-diff-no-index--path "ngit-diff-no-index" (prefix name))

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
  '(("araxis" . ("compare" "%TOOL% -wait -2 \"$LOCAL\" \"$REMOTE\" >/dev/null 2>&1"))
    ("bc" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("bc3" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("bc4" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("codecompare" . ("CodeCompare" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("deltawalker" . ("DeltaWalker" "%TOOL% \"$LOCAL\" \"$REMOTE\" >/dev/null 2>&1"))
    ("diffmerge" . ("diffmerge" "%TOOL% \"$LOCAL\" \"$REMOTE\" >/dev/null 2>&1"))
    ("diffuse" . ("diffuse" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("ecmerge" . ("ecmerge" "%TOOL% --default --mode=diff2 \"$LOCAL\" \"$REMOTE\""))
    ("emerge" . ("emacs" "%TOOL% -f emerge-files-command \"$LOCAL\" \"$REMOTE\""))
    ("examdiff" . ("ExamDiff.com" "%TOOL% \"$LOCAL\" \"$REMOTE\" -nh"))
    ("guiffy" . ("guiffy" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("gvimdiff" . ("gvim" "%TOOL% -R -f -d -c \"wincmd l\" -c 'cd $GIT_PREFIX' \"$LOCAL\" \"$REMOTE\""))
    ("kdiff3" . ("kdiff3" "%TOOL% --L1 \"$LOCAL (A)\" --L2 \"$LOCAL (B)\" \"$LOCAL\" \"$REMOTE\" >/dev/null 2>&1"))
    ("kompare" . ("kompare" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("meld" . ("meld" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("nvimdiff" . ("nvim" "%TOOL% -R -f -d -c \"wincmd l\" -c 'cd $GIT_PREFIX' \"$LOCAL\" \"$REMOTE\""))
    ("opendiff" . ("opendiff" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("p4merge" . ("p4merge" "%TOOL% \"$LOCAL\" \"$REMOTE\""))
    ("smerge" . ("smerge" "%TOOL% mergetool \"$LOCAL\" \"$REMOTE\" -o \"$MERGED\""))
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

(defun ngit-difftool--executable-p (program)
  "Whether PROGRAM names an executable or can be found in PATH."
  (if (string-search "/" program)
      (and (file-executable-p program) (not (file-directory-p program)))
    (seq-some
     (lambda (directory)
       (let ((path (expand-file-name program
                                     (if (equal directory "") "." directory))))
         (and (file-executable-p path) (not (file-directory-p path)))))
     (split-string (or (getenv "PATH") "") path-separator))))

(defun ngit-difftool--available-p (name)
  "Whether the built-in program for NAME is present in PATH."
  (ngit-difftool--executable-p (or (cadr (assoc name ngit-difftool--builtin-commands))
                                   name)))

(defun ngit-difftool--guess ()
  "Report the default tool search and return its selected tool name."
  (let* ((display (getenv "DISPLAY"))
         (graphical (and display (not (equal display ""))))
         (editor (or (getenv "VISUAL") (getenv "EDITOR") ""))
         (candidates (append (when graphical
                               '("opendiff" "kdiff3" "tkdiff" "xxdiff" "meld"))
                             '("kompare")
                             (when graphical
                               '("gvimdiff" "diffuse" "diffmerge" "ecmerge" "p4merge"
                                 "araxis" "bc" "codecompare" "smerge"))
                             (cond ((string-search "nvim" editor)
                                    '("nvimdiff" "vimdiff" "emerge"))
                                   ((string-search "vim" editor)
                                    '("vimdiff" "nvimdiff" "emerge"))
                                   (t '("emerge" "vimdiff" "nvimdiff")))))
         (name (seq-find #'ngit-difftool--executable-p candidates)))
    (ngit-native-write-stderr
     (concat "\nThis message is displayed because 'diff.tool' is not configured.\n"
             "See 'git difftool --tool-help' or 'git help config' for more details.\n"
             "'git difftool' will now attempt to use one of the following tools:\n"
             (mapconcat #'identity candidates " ") "\n"
             (unless name "No known diff tool is available.\n")))
    (or name "")))

(defun ngit-difftool--command (repo name)
  "Return the command selected for NAME, or report why it cannot be run."
  (let ((custom (ngit-config-get repo (concat "difftool." name ".cmd")))
        (entry (assoc name ngit-difftool--builtin-commands)))
    (cond
     ((and custom (not (equal custom ""))) custom)
     ((not entry)
      (ngit-native-write-stderr (format "Unknown merge tool %s\n" name))
      nil)
     (t
      (let ((program (or (ngit-config-get repo (concat "difftool." name ".path"))
                         (cadr entry))))
        (if (ngit-difftool--executable-p program)
            (ngit-difftool--builtin-command repo name)
          (ngit-native-write-stderr
           (format "The diff tool %s is not available as '%s'\n" name program))
          nil))))))

(defun ngit-difftool--file-bytes (path)
  "Read PATH as bytes for the initial two-file `--no-index' case."
  (with-temp-buffer
    (insert-file-contents-literally path)
    (buffer-string)))

(defun ngit-difftool--dir-write-side (repo root side symlinks)
  "Materialize SIDE of REPO beneath ROOT and return its destination."
  (when (/= (nth 1 side) 0)
    (let* ((entry (apply #'ngit-diff-helper--side repo side))
           (source (expand-file-name (nth 1 entry) (ngit-repo-toplevel repo)))
           (relative (decode-coding-string (car side) 'utf-8))
           (destination (expand-file-name relative root)))
      (unwind-protect
          (progn
            (make-directory (file-name-directory destination) t)
            (if (and symlinks (not (car entry)) (fboundp 'make-symbolic-link))
                (make-symbolic-link source destination t)
              (copy-file source destination t)
              (set-file-modes destination #o600))
            (cons destination (not (car entry))))
        (when (car entry) (ngit-diff-helper--remove (list source)))))))

(defun ngit-difftool--dir-diff (repo changes extcmd trust tool symlinks)
  "Run a tool once on temporary directories containing CHANGES of REPO."
  (let* ((root (make-temp-file "git-difftool." t))
         (local (expand-file-name "left/" root))
         (remote (expand-file-name "right/" root))
         (copybacks nil)
         (status 0)
         (keep nil)
         (ngit-diff-helper--difftool-p (not extcmd)))
    (unwind-protect
        (progn
          (make-directory local)
          (make-directory remote)
          (dolist (change changes)
            (let* ((path (aref change 0)) (old-path (or (aref change 8) path))
                   (old-data (and (> (length change) 10) (aref change 10)))
                   (old (list old-path (aref change 2) (aref change 3) old-data old-data))
                   (new-mode (aref change 4))
                   (new-data (aref change 7))
                   (new (list path new-mode (aref change 5) new-data (and new-data t)))
                   (right (ngit-difftool--dir-write-side repo remote new symlinks)))
              (ngit-difftool--dir-write-side repo local old nil)
              (when (and (cdr right) (= (logand new-mode #o170000) #o100000))
                (push (list (expand-file-name (decode-coding-string path 'utf-8)
                                              (ngit-repo-toplevel repo))
                            (car right) (ngit-difftool--file-bytes (car right)))
                      copybacks))))
          (let* ((command (or extcmd (ngit-difftool--command
                                      repo (or tool (ngit-difftool--guess)))))
                 (result (and command
                              (ngit-diff-helper--run
                               repo command (and extcmd (list local remote))
                               nil extcmd
                               (unless extcmd
                                 (list (cons "LOCAL" local) (cons "REMOTE" remote)))))))
            (when result (princ (cdr result)))
            (cond ((not command) (setq status 1))
                  ((ngit-diff-helper--tool-failed-p (car result) trust)
                   (setq status (or (car result) -1))))
            (when (/= status 0)
              (ngit-native-write-stderr (format "warning: failed: %d\n" status))))
          (dolist (copyback (nreverse copybacks))
            (let ((path (nth 0 copyback)) (temporary (nth 1 copyback))
                  (before (nth 2 copyback)))
              (when (and (file-exists-p temporary)
                         (not (equal (file-symlink-p temporary) path)))
                (let* ((after (ngit-difftool--file-bytes temporary))
                       (worktree (and (file-exists-p path)
                                      (ngit-difftool--file-bytes path))))
                  (unless (or (equal before after) (equal worktree after))
                    (if (equal worktree before)
                        (progn (require 'ngit-write) (ngit-write-file path after))
                      (setq keep t)
                      (ngit-native-write-stderr
                       (format "warning: both files modified: '%s' and '%s'.\nwarning: working tree file has been left.\n"
                               path temporary))))))))
          (when keep
            (ngit-native-write-stderr
             (format "warning: \nwarning: temporary files exist in '%s'.\nwarning: you may want to cleanup or recover these.\n"
                     root))
            (setq status 1))
          (if (= status -1) 1 status))
      (unless keep (delete-directory root t)))))

(defun ngit-difftool--prompt (counter total path tool)
  "Ask whether to launch TOOL for PATH, as diff.c's difftool prompt does."
  (require 'ngit-diff-helper)
  (princ (format "\nViewing (%d/%d): '%s'\nLaunch '%s' [Y/n]? "
                 counter total path tool))
  (let* ((owner (nl-ffi-memory-allocate 1))
         (addr (nl-ffi-memory-address owner))
         (first nil)
         (done nil))
    (unwind-protect
        (while (not done)
          (let* ((n (ngit-native-fd-read 0 addr 1))
                 (byte (and (> n 0) (aref (ptr-read-bytes addr 1) 0))))
            (cond
             ((not byte) (setq done 'eof))
             ((= byte ?\n) (setq done t))
             ((not first) (setq first byte)))))
      (nl-ffi-memory-release owner))
    (cond ((and (eq done 'eof) (not first)) 'eof)
          ((memq first '(?n ?N)) 'no)
          (t 'yes))))

(defun ngit-difftool--file-command (repo tool extcmd trust prompt counter total path)
  "Select and, if requested, prompt for a file tool on PATH."
  (let* ((name (or extcmd tool (ngit-difftool--guess)))
         (answer (if prompt (ngit-difftool--prompt counter total path name) 'yes)))
    (when (and (eq answer 'eof) trust)
      (ngit--die "fatal: external diff died, stopping at %s" path))
    (when (eq answer 'yes)
      (or extcmd (ngit-difftool--command repo name)
          (ngit--die "fatal: external diff died, stopping at %s" path)))))

(defun ngit-difftool--run-changes (repo changes trust prompt tool dir-diff symlinks extcmd)
  "Run the requested tool on the diff queue CHANGES."
  (when changes
    (require 'ngit-diff-helper)
    (let ((ngit-diff-helper--difftool-p t))
      (if dir-diff
          (ngit-difftool--dir-diff repo changes extcmd trust tool symlinks)
        (let ((ngit-diff-helper--direct-trust trust)
              (ngit-diff-helper--counter 0)
              (ngit-diff--queue-total (length changes))
              (counter 0))
          (dolist (change changes)
            (setq counter (1+ counter))
            (let ((command (ngit-difftool--file-command
                            repo tool extcmd trust prompt counter ngit-diff--queue-total
                            (decode-coding-string (aref change 0) 'utf-8))))
              (when command
                (setq ngit-diff-helper--counter (1- counter))
                (princ (ngit-diff-helper-run-change
                        repo (cons command nil) change nil (if extcmd 'extcmd t))))))
          0)))))

(defun ngit-difftool--no-index (repo changes prefix blobs trust prompt tool extcmd)
  "Run the tool on no-index CHANGES with files under PREFIX and data in BLOBS."
  (require 'ngit-diff-helper)
  (let ((ngit-diff-helper--difftool-p t)
        (ngit-diff-helper--direct-trust trust)
        (ngit-diff-helper--counter 0)
        (ngit-diff--queue-total (length changes))
        (counter 0))
    (dolist (change changes)
      (setq counter (1+ counter))
      (let* ((left (aref change 8))
             (right (and (aref change 5) (aref change 0)))
             (path (or left right))
             (command (ngit-difftool--file-command
                       repo tool extcmd trust prompt counter ngit-diff--queue-total
                       (decode-coding-string path 'utf-8))))
        (when command
          (let* ((old-path (and left (ngit-diff-no-index--path prefix left)))
                 (new-path (and right (ngit-diff-no-index--path prefix right)))
                 (sides (list (list old-path (aref change 2) (aref change 3)
                                    (gethash (aref change 3) blobs) old-path)
                              (list new-path (aref change 4) (aref change 5)
                                    (gethash (aref change 5) blobs) new-path))))
            (setq ngit-diff-helper--counter (1- counter))
            (princ (ngit-diff-helper-run-external
                    repo (cons command nil) path nil sides nil nil
                    (if extcmd 'extcmd t)))))))
    (if changes 1 0)))

(defun ngit-difftool--tool-help (repo)
  "Show built-in tools and configured tool commands in REPO."
  (let (available missing custom)
    (dolist (tool ngit-difftool--tools)
      (if (ngit-difftool--available-p (car tool))
          (push tool available)
        (push tool missing)))
    (dolist (entry (ngit-config-entries repo))
      (when (string-match "\\`\\(?:diff\\|merge\\)tool\\.\\(.+\\.cmd\\)\\'" (car entry))
        (push (concat (match-string 1 (car entry)) " "
                      (if (stringp (cdr entry)) (cdr entry) ""))
              custom)))
    (princ "'git difftool --tool=<tool>' may be set to one of the following:\n")
    (when available
      (dolist (tool (nreverse available))
        (princ (format "\t\t%-16s %s\n" (car tool) (cadr tool))))
      (princ "\n"))
    (when custom
      (princ "\tuser-defined:\n")
      (dolist (tool (sort (delete-dups custom) #'string-lessp))
        (princ (concat "\t\t" tool "\n")))
      (princ "\n"))
    (when missing
      (princ "The following tools are valid, but not currently available:\n")
      (dolist (tool (nreverse missing))
        (princ (format "\t\t%-16s %s\n" (car tool) (cadr tool))))
      (princ "\n"))
    (princ "Some of the tools listed above only work in a windowed\nenvironment. If run in a terminal-only session, they will fail.\n")
    0))

(defun ngit-difftool--missing-value (arg)
  "Emit the parse-options diagnostic for a required argument to ARG."
  (if (string-prefix-p "--" arg)
      (ngit--die-with 129 "error: option `%s' requires a value" (substring arg 2))
    (ngit--die-with 129 "error: switch `%s' requires a value" (substring arg 1))))

(defun ngit-cmd-difftool (repo args)
  "Run `difftool' with ARGS in REPO."
  (let ((tool nil) (extcmd nil) (no-prompt nil) (prompt-set nil) (no-index nil)
        (trust nil) (trust-set nil) (gui 'default) (dir-diff nil) (symlinks t)
        (tool-help nil) (diff-args nil) (rest args))
    (while rest
      (when (and (> (length (car rest)) 2) (string-match-p "\\`-[gdyhtx]" (car rest)))
        (require 'ngit-cli-options)
        (setq rest (ngit-cli-options--short-options rest nil "gdyh" "tx" nil t)))
      (let ((arg (pop rest)))
        (cond
         ((equal arg "-h") (ngit--option-help "difftool"))
         ((equal arg "--tool-help") (setq tool-help t))
         ((equal arg "--no-tool-help") (setq tool-help nil))
         ((string-match
           "\\`--\\(\\(?:no-\\)?\\(?:gui\\|dir-diff\\|prompt\\|symlinks\\|tool-help\\|trust-exit-code\\|index\\)\\|no-tool\\|no-extcmd\\)="
           arg)
          (ngit--die-with 129 "error: option `%s' takes no value" (match-string 1 arg)))
         ((string-prefix-p "--tool=" arg) (setq tool (substring arg 7)))
         ((member arg '("--tool" "-t"))
          (unless rest (ngit-difftool--missing-value arg))
          (setq tool (pop rest)))
         ((string-prefix-p "--extcmd=" arg) (setq extcmd (substring arg 9)))
         ((member arg '("--extcmd" "-x"))
          (unless rest (ngit-difftool--missing-value arg))
          (setq extcmd (pop rest)))
         ((equal arg "--no-extcmd") (setq extcmd nil))
         ((equal arg "--trust-exit-code") (setq trust t trust-set t))
         ((equal arg "--no-trust-exit-code") (setq trust nil trust-set t))
         ((member arg '("-y" "--no-prompt")) (setq no-prompt t prompt-set t))
         ((equal arg "--prompt") (setq no-prompt nil prompt-set t))
         ((equal arg "--no-tool") (setq tool nil))
         ((member arg '("-g" "--gui")) (setq gui t))
         ((equal arg "--no-gui") (setq gui nil))
         ((member arg '("-d" "--dir-diff")) (setq dir-diff t))
         ((equal arg "--no-dir-diff") (setq dir-diff nil))
         ((equal arg "--symlinks") (setq symlinks t))
         ((equal arg "--no-symlinks") (setq symlinks nil))
         ((equal arg "--no-index")
          (setq no-index t)
          (push arg diff-args))
         ((equal arg "--index")
          (setq no-index nil diff-args (delete "--no-index" diff-args)))
         ((ngit--option-stop-p arg)
          (setq diff-args (append (reverse (cons arg rest)) diff-args)
                rest nil))
         (t (push arg diff-args)))))
    (setq diff-args (nreverse diff-args))
    (if tool-help
        (ngit-difftool--tool-help repo)
      (when (equal tool "")
        (ngit--die "fatal: no <tool> given for --tool=<tool>"))
      (when (equal extcmd "")
        (ngit--die "fatal: no <cmd> given for --extcmd=<cmd>"))
      (when (and no-index dir-diff)
        (ngit--die "fatal: options '--dir-diff' and '--no-index' cannot be used together"))
      (cond
       ((and (eq gui t) tool extcmd)
        (ngit--die "fatal: options '--gui', '--tool', and '--extcmd' cannot be used together"))
       ((and (eq gui t) tool)
        (ngit--die "fatal: options '--gui' and '--tool' cannot be used together"))
       ((and tool extcmd)
        (ngit--die "fatal: options '--tool' and '--extcmd' cannot be used together"))
       ((and (eq gui t) extcmd)
        (ngit--die "fatal: options '--gui' and '--extcmd' cannot be used together")))
      (let* ((use-gui (if (eq gui 'default)
                          (if (equal (ngit-config-get repo "difftool.guidefault") "auto")
                              (let ((display (getenv "DISPLAY")))
                                (and display (not (equal display ""))))
                            (ngit-config-bool repo "difftool.guidefault" nil))
                        gui))
             (name (unless extcmd
                     (or tool
                         (and use-gui (or (ngit-config-get repo "diff.guitool")
                                          (ngit-config-get repo "merge.guitool")))
                         (ngit-config-get repo "diff.tool")
                         (ngit-config-get repo "merge.tool"))))
             (prompt (if prompt-set (not no-prompt)
                       (ngit-config-bool repo "difftool.prompt" t)))
             (trust (if trust-set trust (ngit-config-bool repo "difftool.trustexitcode" nil)))
             (ngit-diff--difftool (list trust prompt name dir-diff symlinks extcmd)))
        (unless (or repo no-index)
          (ngit--die "fatal: not a git repository (or any parent up to mount point /)"))
        (catch 'ngit-difftool-stop
          (if dir-diff
              (condition-case err
                  (ngit-cmd-diff repo (append '("--raw" "--no-abbrev" "-z") diff-args))
                ((ngit-fatal ngit-rev-unknown-name)
                 (unless (equal (cadr err) "")
                   (ngit-native-write-stderr (concat (cadr err) "\n")))
                 (ngit--die-with 1 "error: error occurred running diff --raw")))
            (ngit-cmd-diff repo diff-args)))))))

(provide 'ngit-difftool)

;;; ngit-difftool.el ends here
