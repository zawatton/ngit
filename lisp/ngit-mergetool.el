;;; ngit-mergetool.el --- merge conflict tools -*- lexical-binding: t; -*-

;;; Commentary:

;; Cold command module for `mergetool'.  It reads unmerged index stages and
;; delegates the selected configured command to the existing process layer.

;;; Code:

(require 'ngit-index)
(require 'ngit-diff)
(require 'ngit-write)

(defconst ngit-mergetool--tools
  '(("araxis" "araxis" "Use Araxis Merge (requires a graphical session)")
    ("bc" "bcompare" "Use Beyond Compare (requires a graphical session)")
    ("bc3" "bcompare" "Use Beyond Compare (requires a graphical session)")
    ("bc4" "bcompare" "Use Beyond Compare (requires a graphical session)")
    ("codecompare" "CodeCompare.exe" "Use Code Compare (requires a graphical session)")
    ("deltawalker" "DeltaWalker" "Use DeltaWalker (requires a graphical session)")
    ("diffmerge" "diffmerge" "Use DiffMerge (requires a graphical session)")
    ("diffuse" "diffuse" "Use Diffuse (requires a graphical session)")
    ("ecmerge" "ecmerge" "Use ECMerge (requires a graphical session)")
    ("emerge" "emacs" "Use Emacs' Emerge")
    ("examdiff" "ExamDiff.com" "Use ExamDiff Pro (requires a graphical session)")
    ("guiffy" "guiffy" "Use Guiffy's Diff Tool (requires a graphical session)")
    ("gvimdiff" "gvim" "Use gVim (requires a graphical session) with a custom layout (see `git help mergetool`'s `BACKEND SPECIFIC HINTS` section)")
    ("gvimdiff1" "gvim" "Use gVim (requires a graphical session) with a 2 panes layout (LOCAL and REMOTE)")
    ("gvimdiff2" "gvim" "Use gVim (requires a graphical session) with a 3 panes layout (LOCAL, MERGED and REMOTE)")
    ("gvimdiff3" "gvim" "Use gVim (requires a graphical session) where only the MERGED file is shown")
    ("kdiff3" "kdiff3" "Use KDiff3 (requires a graphical session)")
    ("meld" "meld" "Use Meld (requires a graphical session) with optional `auto merge` (see `git help mergetool`'s `CONFIGURATION` section)")
    ("nvimdiff" "nvim" "Use Neovim with a custom layout (see `git help mergetool`'s `BACKEND SPECIFIC HINTS` section)")
    ("nvimdiff1" "nvim" "Use Neovim with a 2 panes layout (LOCAL and REMOTE)")
    ("nvimdiff2" "nvim" "Use Neovim with a 3 panes layout (LOCAL, MERGED and REMOTE)")
    ("nvimdiff3" "nvim" "Use Neovim where only the MERGED file is shown")
    ("opendiff" "opendiff" "Use FileMerge (requires a graphical session)")
    ("p4merge" "p4merge" "Use HelixCore P4Merge (requires a graphical session)")
    ("smerge" "smerge" "Use Sublime Merge (requires a graphical session)")
    ("tkdiff" "tkdiff" "Use TkDiff (requires a graphical session)")
    ("tortoisemerge" "TortoiseMerge.exe" "Use TortoiseMerge (requires a graphical session)")
    ("vimdiff" "vim" "Use Vim with a custom layout (see `git help mergetool`'s `BACKEND SPECIFIC HINTS` section)")
    ("vimdiff1" "vim" "Use Vim with a 2 panes layout (LOCAL and REMOTE)")
    ("vimdiff2" "vim" "Use Vim with a 3 panes layout (LOCAL, MERGED and REMOTE)")
    ("vimdiff3" "vim" "Use Vim where only the MERGED file is shown")
    ("vscode" "code" "Use Visual Studio Code (requires a graphical session)")
    ("winmerge" "WinMergeU.exe" "Use WinMerge (requires a graphical session)")
    ("xxdiff" "xxdiff" "Use xxdiff (requires a graphical session)")))

(defconst ngit-mergetool--builtin-commands
  '(("bc" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\" \"$BASE\" -mergeoutput=\"$MERGED\""))
    ("bc3" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\" \"$BASE\" -mergeoutput=\"$MERGED\""))
    ("bc4" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\" \"$BASE\" -mergeoutput=\"$MERGED\""))
    ("deltawalker" . ("DeltaWalker" "%TOOL% \"$LOCAL\" \"$REMOTE\" \"$BASE\" -merged=\"$MERGED\""))
    ("diffmerge" . ("diffmerge" "%TOOL% --merge --result=\"$MERGED\" \"$LOCAL\" \"$BASE\" \"$REMOTE\""))
    ("diffuse" . ("diffuse" "%TOOL% \"$LOCAL\" \"$MERGED\" \"$REMOTE\" \"$BASE\""))
    ("ecmerge" . ("ecmerge" "%TOOL% \"$BASE\" \"$LOCAL\" \"$REMOTE\" --default --mode=merge3 --to=\"$MERGED\""))
    ("emerge" . ("emacs" "%TOOL% -f emerge-files-with-ancestor-command \"$LOCAL\" \"$REMOTE\" \"$BASE\" \"$MERGED\""))
    ("examdiff" . ("ExamDiff.com" "%TOOL% -merge \"$LOCAL\" \"$BASE\" \"$REMOTE\" -o:\"$MERGED\" -nh"))
    ("guiffy" . ("guiffy" "%TOOL% -s \"$LOCAL\" \"$REMOTE\" \"$BASE\" \"$MERGED\""))
    ("kdiff3" . ("kdiff3" "%TOOL% --auto --L1 \"$MERGED (Base)\" --L2 \"$MERGED (Local)\" --L3 \"$MERGED (Remote)\" -o \"$MERGED\" \"$BASE\" \"$LOCAL\" \"$REMOTE\""))
    ("meld" . ("meld" "%TOOL% \"$LOCAL\" \"$MERGED\" \"$REMOTE\""))
    ("opendiff" . ("opendiff" "%TOOL% \"$LOCAL\" \"$REMOTE\" -ancestor \"$BASE\" -merge \"$MERGED\""))
    ("p4merge" . ("p4merge" "%TOOL% \"$BASE\" \"$REMOTE\" \"$LOCAL\" \"$MERGED\""))
    ("smerge" . ("smerge" "%TOOL% mergetool \"$BASE\" \"$LOCAL\" \"$REMOTE\" -o \"$MERGED\""))
    ("tkdiff" . ("tkdiff" "%TOOL% -a \"$BASE\" -o \"$MERGED\" \"$LOCAL\" \"$REMOTE\""))
    ("vscode" . ("code" "%TOOL% --wait --merge \"$REMOTE\" \"$LOCAL\" \"$BASE\" \"$MERGED\""))
    ("winmerge" . ("WinMergeU.exe" "%TOOL% -u -e -dl Local -dr Remote \"$LOCAL\" \"$REMOTE\" \"$MERGED\""))
    ("xxdiff" . ("xxdiff" "%TOOL% -X --show-merged-pane -R 'Accel.SaveAsMerged: \"Ctrl+S\"' -R 'Accel.Search: \"Ctrl+F\"' -R 'Accel.SearchForward: \"Ctrl+G\"' --merged-file \"$MERGED\" \"$LOCAL\" \"$BASE\" \"$REMOTE\""))
    ("vimdiff" . ("vim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | leftabove split | leftabove vertical split | 1b | wincmd l | leftabove vertical split | 2b | wincmd l | 3b | wincmd j | 4b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))
    ("vimdiff1" . ("vim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | leftabove vertical split | 1b | wincmd l | 3b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))
    ("vimdiff2" . ("vim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | leftabove vertical split | 1b | wincmd l | leftabove vertical split | 4b | wincmd l | 3b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))
    ("vimdiff3" . ("vim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | silent execute 'bufdo diffthis' | 4b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))
    ("gvimdiff" . ("gvim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | leftabove split | leftabove vertical split | 1b | wincmd l | leftabove vertical split | 2b | wincmd l | 3b | wincmd j | 4b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))
    ("gvimdiff1" . ("gvim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | leftabove vertical split | 1b | wincmd l | 3b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))
    ("gvimdiff2" . ("gvim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | leftabove vertical split | 1b | wincmd l | leftabove vertical split | 4b | wincmd l | 3b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))
    ("gvimdiff3" . ("gvim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | silent execute 'bufdo diffthis' | 4b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))
    ("nvimdiff" . ("nvim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | leftabove split | leftabove vertical split | 1b | wincmd l | leftabove vertical split | 2b | wincmd l | 3b | wincmd j | 4b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))
    ("nvimdiff1" . ("nvim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | leftabove vertical split | 1b | wincmd l | 3b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))
    ("nvimdiff2" . ("nvim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | leftabove vertical split | 1b | wincmd l | leftabove vertical split | 4b | wincmd l | 3b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))
    ("nvimdiff3" . ("nvim" "%TOOL% -f -c \"set hidden diffopt-=hiddenoff | echo | silent execute 'bufdo diffthis' | 4b | execute 'tabdo windo diffthis' | tabfirst\" \"$LOCAL\" \"$BASE\" \"$REMOTE\" \"$MERGED\""))))

(defun ngit-mergetool--builtin-command (repo name)
  "Return NAME's built-in command for REPO, honoring its configured path."
  (let ((entry (assoc name ngit-mergetool--builtin-commands)))
    (when entry
      (require 'ngit-diff-helper)
      (let* ((program (or (ngit-config-get repo (concat "mergetool." name ".path"))
                          (cadr entry)))
             (template (caddr entry)))
        (replace-regexp-in-string "%TOOL%"
                                  (ngit-transport--shell-quote program)
                                  template t t)))))

(defun ngit-mergetool--available-p (program)
  "Whether PROGRAM is executable somewhere in PATH."
  (let ((path (getenv "PATH")) (found nil))
    (dolist (directory (split-string (or path "") path-separator))
      (when (and (not found)
                 (file-executable-p
                  (expand-file-name program (if (equal directory "") "." directory))))
        (setq found t)))
    found))

(defun ngit-mergetool--tool-help ()
  "Print the mergetool list and return zero."
  (princ "'git mergetool --tool=<tool>' may be set to one of the following:\n")
  (let ((available nil) (missing nil))
    (dolist (tool ngit-mergetool--tools)
      (if (and (not (member (car tool) '("codecompare" "tortoisemerge")))
               (ngit-mergetool--available-p (cadr tool)))
          (push tool available)
        (push tool missing)))
    (when available
      (dolist (tool (nreverse available))
        (princ (format "\t\t%-16s %s\n" (car tool) (nth 2 tool))))
      (princ "\n"))
    (when missing
      (princ "The following tools are valid, but not currently available:\n")
      (dolist (tool (nreverse missing))
        (princ (format "\t\t%-16s %s\n" (car tool) (nth 2 tool))))
      (princ "\n")))
  (princ "Some of the tools listed above only work in a windowed\nenvironment. If run in a terminal-only session, they will fail.\n")
  0)

(defun ngit-mergetool--unmerged (repo)
  "Return (PATH . STAGES) for every unmerged index group in REPO."
  (let ((entries (ngit-index-entries repo)) (position 0) (result nil))
    (while (< position (length entries))
      (let* ((group (ngit-index-group entries position))
             (stages (cdr group)))
        (when (> (ngit-index-stage-mask stages) 0)
          (push (cons (aref (aref entries position) 0) stages) result))
        (setq position (car group))))
    (nreverse result)))

(defun ngit-mergetool--order (conflicts file)
  "Order CONFLICTS using FILE's diff order patterns."
  (if (not file)
      conflicts
    (require 'ngit-diff-plumbing)
    (let* ((path (expand-file-name file
                                   (or ngit--invocation-directory default-directory)))
           (patterns (seq-remove (lambda (line) (string-prefix-p "#" line))
                                 (split-string (ngit--read-file path) "\n" t)))
           (ranked (mapcar (lambda (conflict)
                             (cons (ngit-dp--order-rank (car conflict) patterns) conflict))
                           conflicts)))
      (mapcar #'cdr (cl-stable-sort ranked (lambda (a b) (< (car a) (car b))))))))

(defun ngit-mergetool--stage-file (repo path suffix entry files)
  "Materialize ENTRY at PATH with SUFFIX; return the file and updated FILES."
  (if (not entry)
      (cons "/dev/null" files)
    (let* ((temporary-prefix
            (expand-file-name
             (concat (decode-coding-string path 'utf-8) "_" suffix "_")
             (ngit-repo-toplevel repo)))
           (file (make-temp-file temporary-prefix))
           (data (ngit--diff-blob repo (aref entry 2) (aref entry 1))))
      (ngit-write-file file data)
      (cons file (cons file files)))))

(defun ngit-mergetool--read-answer (&optional default-yes)
  "Read a y/n answer; return `yes' or `no', honoring DEFAULT-YES."
  (let* ((owner (nl-ffi-memory-allocate 1))
         (addr (nl-ffi-memory-address owner)) (answer nil) (done nil))
    (unwind-protect
        (while (not done)
          (let ((n (ngit-native-fd-read 0 addr 1)))
            (cond ((<= n 0) (setq done t))
                  ((= (aref (ptr-read-bytes addr 1) 0) ?\n)
                   (setq answer (if default-yes 'yes 'no) done t))
                  ((memq (aref (ptr-read-bytes addr 1) 0) '(?y ?Y))
                   (setq answer 'yes done t))
                  ((memq (aref (ptr-read-bytes addr 1) 0) '(?n ?N))
                   (setq answer 'no done t)))))
      (nl-ffi-memory-release owner))
    answer))

(defun ngit-mergetool--read-conflict-choice ()
  "Read the modified/deleted/abort choice for a deletion conflict."
  (let* ((owner (nl-ffi-memory-allocate 1))
         (addr (nl-ffi-memory-address owner)) (choice nil))
    (unwind-protect
        (while (not choice)
          (let ((n (ngit-native-fd-read 0 addr 1)))
            (if (<= n 0)
                (setq choice 'abort)
              (let ((byte (aref (ptr-read-bytes addr 1) 0)))
                (cond ((memq byte '(?m ?M)) (setq choice 'modified))
                      ((memq byte '(?d ?D)) (setq choice 'deleted))
                      ((memq byte '(?l ?L)) (setq choice 'local))
                      ((memq byte '(?r ?R)) (setq choice 'remote))
                      ((memq byte '(?a ?A)) (setq choice 'abort)))))))
      (nl-ffi-memory-release owner))
    choice))

(defun ngit-mergetool--deleted-conflict (repo path stages)
  "Resolve a one-sided deletion conflict at PATH; return non-nil if handled."
  (let* ((local (aref stages 2)) (remote (aref stages 3))
         (local-name (decode-coding-string path 'utf-8)))
    (when (or (and local (not remote)) (and remote (not local)))
      (princ (format "\nDeleted merge conflict for '%s':\n  {local}: %s\n  {remote}: %s\nUse (m)odified or (d)eleted file, or (a)bort? "
                     local-name
                     (if local "modified file" "deleted")
                     (if remote "modified file" "deleted")))
      (pcase (ngit-mergetool--read-conflict-choice)
        ('modified
         (require 'ngit-add)
         (ngit-cmd-add repo (list "--" local-name)))
        ('deleted
         (require 'ngit-rm)
         (ngit-cmd-rm repo (list "--force" "--" local-name)))
        (_ (ngit-native-write-stderr (format "merge of %s failed\n" local-name))
           1)))))

(defun ngit-mergetool--symbolic-conflict (repo path stages)
  "Resolve a two-sided symbolic link conflict at PATH; return status or nil."
  (let ((local (aref stages 2)) (remote (aref stages 3)))
    (when (and local remote (= (aref local 2) #o120000)
               (= (aref remote 2) #o120000))
      (let* ((local-target (decode-coding-string
                            (ngit--diff-blob repo (aref local 2) (aref local 1)) 'utf-8))
             (remote-target (decode-coding-string
                             (ngit--diff-blob repo (aref remote 2) (aref remote 1)) 'utf-8))
             (name (decode-coding-string path 'utf-8))
             (top (file-name-as-directory (expand-file-name (ngit-repo-toplevel repo))))
             (destination (expand-file-name name top)))
        (princ (format "\nSymbolic link merge conflict for '%s':\n  {local}: a symbolic link -> '%s'\n  {remote}: a symbolic link -> '%s'\nUse (l)ocal or (r)emote, or (a)bort? "
                       name local-target remote-target))
        (let ((choice (ngit-mergetool--read-conflict-choice)))
         (pcase choice
          ((or 'local 'remote)
           (let ((target (if (eq choice 'local) local-target remote-target)))
             (when (or (file-exists-p destination) (file-symlink-p destination))
               (delete-file destination))
             (make-symbolic-link target destination t)
             (require 'ngit-add)
             (ngit-cmd-add repo (list "--" name))))
          (_ (ngit-native-write-stderr (format "merge of %s failed\n" name)) 1)))))))

(defun ngit-mergetool--run-one (repo path stages command name keep-backup keep-temporaries)
  "Run COMMAND for PATH with conflict STAGES; return command status."
  (require 'ngit-diff-helper)
  (let* ((top (file-name-as-directory (expand-file-name (ngit-repo-toplevel repo))))
         (merged (expand-file-name (decode-coding-string path 'utf-8) top))
         (files nil)
         (local-entry (aref stages 2)) (base-entry (aref stages 1))
         (remote-entry (aref stages 3))
         (local-result (ngit-mergetool--stage-file repo path "LOCAL" local-entry files))
         (base-result (ngit-mergetool--stage-file repo path "BASE" base-entry (cdr local-result)))
         (remote-result (ngit-mergetool--stage-file repo path "REMOTE" remote-entry (cdr base-result)))
         (local (car local-result)) (base (car base-result)) (remote (car remote-result))
         (command-result nil) (backup (concat merged ".orig"))
         (before (if (file-exists-p merged)
                     (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally merged)
                       (buffer-string))
                   :missing)))
    (unwind-protect
        (progn
          (setq files (cdr remote-result))
          (when (equal name "meld")
            (let ((program (or (ngit-config-get repo "mergetool.meld.path") "meld")))
              (ngit-diff-helper--run
               repo (concat (ngit-transport--shell-quote program) " --help") nil)))
          (when (and keep-backup (file-exists-p merged) (not (file-exists-p backup)))
            (copy-file merged backup))
          (setq command-result
                (ngit-diff-helper--run
                 repo command nil
                 (list (concat "LOCAL=" local) (concat "BASE=" base)
                       (concat "REMOTE=" remote) (concat "MERGED=" merged))))
          (unless (string= (cdr command-result) "") (princ (cdr command-result)))
          (if (/= (or (car command-result) 1) 0)
              (car command-result)
            (if (or (ngit-config-bool repo (concat "mergetool." name ".trustExitCode") nil)
                    (if (file-exists-p merged)
                        (with-temp-buffer
                          (set-buffer-multibyte nil)
                          (insert-file-contents-literally merged)
                          (not (equal before (buffer-string))))
                      (not (eq before :missing))))
                0
              (princ (format "%s seems unchanged.\nWas the merge successful [y/n]? "
                             (decode-coding-string path 'utf-8)))
              (if (eq (ngit-mergetool--read-answer) 'yes) 0 1))))
      (unless keep-temporaries
        (dolist (file files)
          (when (file-exists-p file) (delete-file file)))))))

(defun ngit-cmd-mergetool (repo args)
  "Handle the configured mergetool command for unmerged paths in ARGS."
  (when (member "-h" args) (ngit--option-help "mergetool"))
  (if (member "--tool-help" args)
      (ngit-mergetool--tool-help)
    (let ((tool nil) (gui nil) (no-prompt nil) (paths nil) (order-file nil)
          (rest args))
    (while rest
      (let ((arg (pop rest)))
        (cond
         ((string-prefix-p "--tool=" arg) (setq tool (substring arg 7)))
         ((member arg '("-t" "--tool"))
          (unless rest (ngit--die "error: option '%s' requires a value" arg))
          (setq tool (pop rest)))
         ((member arg '("-g" "--gui")) (setq gui t))
         ((equal arg "--no-gui") (setq gui nil))
         ((member arg '("-y" "--no-prompt")) (setq no-prompt t))
         ((equal arg "--prompt") (setq no-prompt nil))
         ((string-prefix-p "-O" arg)
          (setq order-file (if (> (length arg) 2) (substring arg 2)
                             (if rest (pop rest) nil))))
         ((equal arg "--") (setq paths (append paths rest) rest nil))
         ((string-prefix-p "-" arg) (ngit--die "error: unknown option '%s'" arg))
         (t (push arg paths)))))
    (setq paths (nreverse paths))
    (let* ((name (or tool (and gui (ngit-config-get repo "merge.guitool"))
                     (ngit-config-get repo "merge.tool")))
           (command (and name
                         (or (ngit-config-get repo (concat "mergetool." name ".cmd"))
                             (ngit-mergetool--builtin-command repo name))))
           (keep-backup (ngit-config-bool repo "mergetool.keepbackup" t))
           (keep-temporaries (ngit-config-bool repo "mergetool.keeptemporaries" nil))
           (prompt (ngit-config-bool repo "mergetool.prompt" t))
           (conflicts (ngit-mergetool--order
                       (ngit-mergetool--unmerged repo) order-file))
           (status 0))
      (unless (ngit-repo-toplevel repo)
        (ngit--die "fatal: this operation must be run in a work tree"))
      (unless command
        (ngit--die "The merge tool %s is not available as '%s'" (or name "") (or name "")))
      (when conflicts
        (princ "Merging:\n")
        (dolist (conflict conflicts)
          (when (or (null paths) (member (decode-coding-string (car conflict) 'utf-8) paths))
            (princ (format "%s\n" (decode-coding-string (car conflict) 'utf-8))))))
      (dolist (conflict conflicts)
        (when (or (null paths) (member (decode-coding-string (car conflict) 'utf-8) paths))
          (let ((handled (or (ngit-mergetool--symbolic-conflict
                              repo (car conflict) (cdr conflict))
                             (ngit-mergetool--deleted-conflict
                              repo (car conflict) (cdr conflict)))))
            (when (and handled (numberp handled) (/= handled 0))
              (setq status handled))
            (unless handled
              (when (and (aref (cdr conflict) 1) (aref (cdr conflict) 2)
                         (aref (cdr conflict) 3))
                (princ (format "\nNormal merge conflict for '%s':\n  {local}: modified file\n  {remote}: modified file\n"
                               (decode-coding-string (car conflict) 'utf-8))))
              (when (or no-prompt (not prompt)
                        (progn
                          (princ (format "Hit return to start merge resolution tool (%s): " name))
                          (not (eq (ngit-mergetool--read-answer t) 'no))))
                (let ((result (ngit-mergetool--run-one
                               repo (car conflict) (cdr conflict) command name
                               keep-backup keep-temporaries)))
                  (if (eq result 0)
                      (progn
                        (require 'ngit-add)
                        (ngit-cmd-add repo (list "--" (decode-coding-string (car conflict) 'utf-8))))
                    (ngit-native-write-stderr
                     (format "merge of %s failed\n" (decode-coding-string (car conflict) 'utf-8)))
                    (setq status (or result 1))))))))
      status)))))

(provide 'ngit-mergetool)

;;; ngit-mergetool.el ends here
