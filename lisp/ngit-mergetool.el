;;; ngit-mergetool.el --- merge conflict tools -*- lexical-binding: t; -*-

;;; Commentary:

;; Cold command module for `mergetool'.  It reads unmerged index stages and
;; delegates the selected configured command to the existing process layer.

;;; Code:

(require 'ngit-index)
(require 'ngit-diff)
(require 'ngit-write)
(require 'ngit-tool)

(defconst ngit-mergetool--tools
  '(("araxis" "compare" "Use Araxis Merge (requires a graphical session)")
    ("bc" "bcompare" "Use Beyond Compare (requires a graphical session)")
    ("bc3" "bcompare" "Use Beyond Compare (requires a graphical session)")
    ("bc4" "bcompare" "Use Beyond Compare (requires a graphical session)")
    ("codecompare" "CodeMerge" "Use Code Compare (requires a graphical session)")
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
    ("tortoisemerge" "tortoisemerge" "Use TortoiseMerge (requires a graphical session)")
    ("vimdiff" "vim" "Use Vim with a custom layout (see `git help mergetool`'s `BACKEND SPECIFIC HINTS` section)")
    ("vimdiff1" "vim" "Use Vim with a 2 panes layout (LOCAL and REMOTE)")
    ("vimdiff2" "vim" "Use Vim with a 3 panes layout (LOCAL, MERGED and REMOTE)")
    ("vimdiff3" "vim" "Use Vim where only the MERGED file is shown")
    ("vscode" "code" "Use Visual Studio Code (requires a graphical session)")
    ("winmerge" "WinMergeU.exe" "Use WinMerge (requires a graphical session)")
    ("xxdiff" "xxdiff" "Use xxdiff (requires a graphical session)")))

(defconst ngit-mergetool--builtin-commands
  '(("araxis" . ("compare" "%TOOL% -wait -merge -3 -a1 \"$BASE\" \"$LOCAL\" \"$REMOTE\" \"$MERGED\" >/dev/null 2>&1"))
    ("codecompare" . ("CodeMerge" "%TOOL% -MF=\"$LOCAL\" -TF=\"$REMOTE\" -BF=\"$BASE\" -RF=\"$MERGED\""))
    ("tortoisemerge" . ("tortoisemerge" "%TOOL% -base:\"$BASE\" -mine:\"$LOCAL\" -theirs:\"$REMOTE\" -merged:\"$MERGED\""
              "echo %TOOL% \"cannot be used without a base\" 1>&2; false"))
    ("bc" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\" \"$BASE\" -mergeoutput=\"$MERGED\""
              "%TOOL% \"$LOCAL\" \"$REMOTE\" -mergeoutput=\"$MERGED\""))
    ("bc3" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\" \"$BASE\" -mergeoutput=\"$MERGED\""
              "%TOOL% \"$LOCAL\" \"$REMOTE\" -mergeoutput=\"$MERGED\""))
    ("bc4" . ("bcompare" "%TOOL% \"$LOCAL\" \"$REMOTE\" \"$BASE\" -mergeoutput=\"$MERGED\""
              "%TOOL% \"$LOCAL\" \"$REMOTE\" -mergeoutput=\"$MERGED\""))
    ("deltawalker" . ("DeltaWalker" "%TOOL% \"$LOCAL\" \"$REMOTE\" \"$BASE\" -merged=\"$PWD/$MERGED\" >/dev/null 2>&1"))
    ("diffmerge" . ("diffmerge" "%TOOL% --merge --result=\"$MERGED\" \"$LOCAL\" \"$BASE\" \"$REMOTE\""
              "%TOOL% --merge --result=\"$MERGED\" \"$LOCAL\" \"$REMOTE\""))
    ("diffuse" . ("diffuse" "%TOOL% \"$LOCAL\" \"$MERGED\" \"$REMOTE\" \"$BASE\""
              "%TOOL% \"$LOCAL\" \"$MERGED\" \"$REMOTE\""))
    ("ecmerge" . ("ecmerge" "%TOOL% \"$BASE\" \"$LOCAL\" \"$REMOTE\" --default --mode=merge3 --to=\"$MERGED\""
              "%TOOL% \"$LOCAL\" \"$REMOTE\" --default --mode=merge2 --to=\"$MERGED\""))
    ("emerge" . ("emacs" "%TOOL% -f emerge-files-with-ancestor-command \"$LOCAL\" \"$REMOTE\" \"$BASE\" \"$MERGED\""
              "%TOOL% -f emerge-files-command \"$LOCAL\" \"$REMOTE\" \"$MERGED\""))
    ("examdiff" . ("ExamDiff.com" "%TOOL% -merge \"$LOCAL\" \"$BASE\" \"$REMOTE\" -o:\"$MERGED\" -nh"))
    ("guiffy" . ("guiffy" "%TOOL% -s \"$LOCAL\" \"$REMOTE\" \"$BASE\" \"$MERGED\""
              "%TOOL% -m \"$LOCAL\" \"$REMOTE\" \"$MERGED\""))
    ("kdiff3" . ("kdiff3" "%TOOL% --auto --L1 \"$MERGED (Base)\" --L2 \"$MERGED (Local)\" --L3 \"$MERGED (Remote)\" -o \"$MERGED\" \"$BASE\" \"$LOCAL\" \"$REMOTE\" >/dev/null 2>&1"))
    ("meld" . ("meld" "%TOOL% \"$LOCAL\" \"$MERGED\" \"$REMOTE\""))
    ("opendiff" . ("opendiff" "%TOOL% \"$LOCAL\" \"$REMOTE\" -ancestor \"$BASE\" -merge \"$MERGED\""
              "%TOOL% \"$LOCAL\" \"$REMOTE\" -merge \"$MERGED\""))
    ("p4merge" . ("p4merge" "%TOOL% \"$BASE\" \"$REMOTE\" \"$LOCAL\" \"$MERGED\""))
    ("smerge" . ("smerge" "%TOOL% mergetool \"$BASE\" \"$LOCAL\" \"$REMOTE\" -o \"$MERGED\""
              "%TOOL% mergetool \"$LOCAL\" \"$REMOTE\" -o \"$MERGED\""))
    ("tkdiff" . ("tkdiff" "%TOOL% -a \"$BASE\" -o \"$MERGED\" \"$LOCAL\" \"$REMOTE\""
              "%TOOL% -o \"$MERGED\" \"$LOCAL\" \"$REMOTE\""))
    ("vscode" . ("code" "%TOOL% --wait --merge \"$REMOTE\" \"$LOCAL\" \"$BASE\" \"$MERGED\""))
    ("winmerge" . ("WinMergeU.exe" "%TOOL% -u -e -dl Local -dr Remote \"$LOCAL\" \"$REMOTE\" \"$MERGED\""))
    ("xxdiff" . ("xxdiff" "%TOOL% -X --show-merged-pane -R 'Accel.SaveAsMerged: \"Ctrl+S\"' -R 'Accel.Search: \"Ctrl+F\"' -R 'Accel.SearchForward: \"Ctrl+G\"' --merged-file \"$MERGED\" \"$LOCAL\" \"$BASE\" \"$REMOTE\""
              "%TOOL% -X -R 'Accel.SaveAsMerged: \"Ctrl+S\"' -R 'Accel.Search: \"Ctrl+F\"' -R 'Accel.SearchForward: \"Ctrl+G\"' --merged-file \"$MERGED\" \"$LOCAL\" \"$REMOTE\""))))

(defun ngit-mergetool--tool-help (repo)
  "Print the mergetool list and return zero."
  (princ "'git mergetool --tool=<tool>' may be set to one of the following:\n")
  (let ((available nil) (missing nil) (custom nil))
    (dolist (tool ngit-mergetool--tools)
      (if (ngit-tool--executable-p (cadr tool))
          (push tool available)
        (push tool missing)))
    (when available
      (dolist (tool (nreverse available))
        (princ (format "\t\t%-16s %s\n" (car tool) (nth 2 tool))))
      (princ "\n"))
    (setq custom (ngit-tool--configured-commands repo 'merge))
    (when custom
      (princ "\tuser-defined:\n")
      (dolist (tool custom)
        (princ (concat "\t\t" tool "\n")))
      (princ "\n"))
    (when missing
      (princ "The following tools are valid, but not currently available:\n")
      (dolist (tool (nreverse missing))
        (princ (format "\t\t%-16s %s\n" (car tool) (nth 2 tool))))
      (princ "\n")))
  (princ "Some of the tools listed above only work in a windowed\nenvironment. If run in a terminal-only session, they will fail.\n")
  0)

(defun ngit-mergetool--ask (question choices)
  "Ask QUESTION until the first letter of a response is in CHOICES."
  (let ((answer nil))
    (while (not answer)
      (princ question)
      (let ((first (ngit-tool--read-response)))
        (cond ((eq first 'eof) (setq answer 'abort))
              ((memq (downcase first) choices) (setq answer (downcase first))))))
    answer))

(defun ngit-mergetool--config-tool (repo gui)
  "Choose REPO's configured merge tool, using GUI if requested."
  (let* ((display (getenv "DISPLAY"))
         (graphical (and display (not (equal display ""))))
         (use-gui
          (cond ((eq gui 'default)
                 (if (equal (ngit-config-get repo "mergetool.guidefault") "auto")
                     graphical
                   (ngit-config-bool repo "mergetool.guidefault" nil)))
                (t gui))))
    (or (and use-gui (ngit-config-get repo "merge.guitool"))
        (ngit-config-get repo "merge.tool"))))

(defun ngit-mergetool--guess ()
  "Report the merge tool search and return the first candidate found."
  (let* ((display (getenv "DISPLAY"))
         (editor (or (getenv "VISUAL") (getenv "EDITOR") ""))
         (tools (append
                 (when (and display (not (equal display "")))
                   '("opendiff" "kdiff3" "tkdiff" "xxdiff" "meld" "tortoisemerge"
                     "gvimdiff" "diffuse" "diffmerge" "ecmerge" "p4merge" "araxis"
                     "bc" "codecompare" "smerge"))
                 (unless (and display (not (equal display ""))) '("tortoisemerge"))
                 (cond ((string-search "nvim" editor) '("nvimdiff" "vimdiff" "emerge"))
                       ((string-search "vim" editor) '("vimdiff" "nvimdiff" "emerge"))
                       (t '("emerge" "vimdiff" "nvimdiff")))))
         (choice (seq-find #'ngit-tool--executable-p tools)))
    (ngit-native-write-stderr
     (concat "\nThis message is displayed because 'merge.tool' is not configured.\n"
             "See 'git mergetool --tool-help' or 'git help config' for more details.\n"
             "'git mergetool' will now attempt to use one of the following tools:\n"
             (mapconcat #'identity tools " ") "\n"
             (unless choice "No known merge tool is available.\n")))
    choice))

(defun ngit-mergetool--meld (repo program)
  "Construct the Meld merge command using PROGRAM's supported options."
  (let* ((has-output (ngit-config-get repo "mergetool.meld.hasoutput"))
         (auto (ngit-config-get repo "mergetool.meld.useautomerge"))
         (help (when (or (not has-output) (equal auto "auto"))
                 (cdr (ngit-diff-helper--run repo (concat program " --help 2>/dev/null") nil))))
         (output (if has-output
                     (ngit-config-bool repo "mergetool.meld.hasoutput" nil)
                   (string-search "--output" help)))
         (auto-merge (if (equal auto "auto")
                         (string-search "--auto-merge" help)
                       (ngit-config-bool repo "mergetool.meld.useautomerge" nil))))
    (concat program (when auto-merge " --auto-merge")
            (if output " --output=\"$MERGED\" \"$LOCAL\" \"$BASE\" \"$REMOTE\""
              " \"$LOCAL\" \"$MERGED\" \"$REMOTE\""))))

(defun ngit-mergetool--layout-window (text base)
  "Return the Vim commands that open the layout TEXT; BASE is nil without a base."
  (let ((depth 0) (position 0) (slash nil) (comma nil) (closed nil) (size (length text)))
    (while (< position size)
      (let ((char (aref text position)))
        (cond ((= char ?\() (setq depth (1+ depth)))
              ((= char ?\))
               (setq depth (1- depth))
               (when (and (= depth 0) (not closed)) (setq closed position)))
              ((and (= depth 0) (= char ?/)) (unless slash (setq slash position)))
              ((and (= depth 0) (= char ?,)) (unless comma (setq comma position)))))
      (setq position (1+ position)))
    (cond
     ((or slash comma)
      (let ((split (or slash comma)))
        (concat (if slash "leftabove split | " "leftabove vertical split | ")
                (ngit-mergetool--layout-window (substring text 0 split) base)
                (if slash " | wincmd j | " " | wincmd l | ")
                (ngit-mergetool--layout-window (substring text (1+ split)) base))))
     ((and closed (= closed (1- size)) (= (aref text 0) ?\())
      (ngit-mergetool--layout-window (substring text 1 closed) base))
     (t
      (let ((name (string-remove-prefix "@" text)))
        (cond ((equal name "LOCAL") "1b")
              ((equal name "BASE") (if base "2b" "quit"))
              ((equal name "REMOTE") (if base "3b" "2b"))
              ((equal name "MERGED") (if base "4b" "3b"))
              (t (format "ERROR: >%s<" name))))))))

(defun ngit-mergetool--vim (repo name program base)
  "Return (COMMAND TARGET) for the Vim tool NAME; BASE is nil without a base.
PROGRAM is quoted for the shell.
TARGET is LOCAL when a layout marks it as the result; git 2.47.3 leaves the
merged file alone for the other marks."
  (string-match "\\`\\([gn]?vimdiff\\)\\([123]?\\)\\'" name)
  (let* ((variant (match-string 1 name))
         (number (match-string 2 name))
         (setting (lambda (tool)
                    (let ((value (ngit-config-get repo (concat "mergetool." tool ".layout"))))
                      (and (stringp value) (not (equal value "")) value))))
         (layout (replace-regexp-in-string
                  "[ \t\n]+" ""
                  (cond ((equal number "1") "@LOCAL,REMOTE")
                        ((equal number "2") "LOCAL,MERGED,REMOTE")
                        ((equal number "3") "MERGED")
                        ((funcall setting variant))
                        ((funcall setting "vimdiff"))
                        (t "(LOCAL,BASE,REMOTE)/MERGED")))))
    (list (concat program " -f -c "
                  (ngit-transport--shell-quote
                   (concat
                    "set hidden diffopt-=hiddenoff | echo | "
                    (mapconcat (lambda (tab)
                                 (concat (unless (string-match-p "[/,]" tab)
                                           "silent execute 'bufdo diffthis' | ")
                                         (ngit-mergetool--layout-window tab base)))
                               (split-string layout "\\+") " | tabnew | ")
                    " | execute 'tabdo windo diffthis' | tabfirst"))
                  " \"$LOCAL\" "
                  (when base "\"$BASE\" ") "\"$REMOTE\" \"$MERGED\"")
          (and (string-match-p "@LOCAL" layout) "LOCAL"))))

(defun ngit-mergetool--execution (repo name base)
  "Return (COMMAND TRUST TARGET) for the tool NAME in REPO.
BASE is nil for a conflict without a base.  TARGET names the version to copy
over the result.  A program that is not installed gives (unavailable PROGRAM)."
  (when name
    (require 'ngit-diff-helper)
    (let* ((key (concat "mergetool." name "."))
           (custom (ngit-config-get repo (concat key "cmd")))
           (vim (and (string-match "\\`\\([gn]?vim\\)diff[123]?\\'" name) (match-string 1 name)))
           (entry (or (assoc name ngit-mergetool--builtin-commands) (and vim (list name vim))))
           (program (or (ngit-config-get repo (concat key "path"))
                        (and (member name '("bc" "bc3" "bc4")) (ngit-tool--executable-p "bcomp")
                             "bcomp")
                        (and (equal name "tortoisemerge")
                             (ngit-tool--executable-p "tortoisegitmerge") "tortoisegitmerge")
                        (cadr entry))))
      (cond
       ((and (stringp custom) (not (equal custom "")))
        (list custom (ngit-config-bool repo (concat key "trustexitcode") nil)))
       ((null entry) nil)
       ((not (ngit-tool--executable-p program)) (list 'unavailable program))
       (t
        (let ((quoted (ngit-transport--shell-quote program))
              (trust (or vim
                         (member name '("deltawalker" "diffmerge" "emerge" "guiffy" "kdiff3" "tkdiff"))
                         (ngit-config-bool repo (concat key "trustexitcode") nil))))
          (if vim
              (let ((command (ngit-mergetool--vim repo name quoted base)))
                (list (car command) trust (cadr command)))
            (list (if (equal name "meld") (ngit-mergetool--meld repo quoted)
                    (let ((command (or (and (not base) (nth 3 entry)) (nth 2 entry))))
                      ;; TortoiseGit's program takes the names as separate arguments.
                      (when (string-suffix-p "tortoisegitmerge" program)
                        (setq command (replace-regexp-in-string ":" " " command t t)))
                      (replace-regexp-in-string "%TOOL%" quoted command t t)))
                  trust))))))))

(defun ngit-mergetool--remaining (repo conflicts)
  "Remove conflicts that rerere has already resolved in REPO."
  (if (not (and conflicts
                (file-exists-p (expand-file-name "MERGE_RR" (ngit-repo-gitdir repo)))
                (ngit-config-bool repo "rerere.enabled"
                                  (file-directory-p (expand-file-name
                                                     "rr-cache" (ngit-repo-commondir repo))))))
      conflicts
    (require 'ngit-rerere)
    (let ((paths (let ((ngit--out nil))
                   (ngit-cmd-rerere repo '("remaining"))
                   (split-string (apply #'concat (nreverse ngit--out)) "\n" t))))
      (seq-filter (lambda (conflict) (member (car conflict) paths)) conflicts))))

(defun ngit-mergetool--unmerged (repo paths)
  "Return the unmerged paths and stages in REPO matching PATHS."
  (let ((entries (ngit-index-entries repo))
        (items (ngit-pathspec-items repo paths))
        (position 0)
        (result nil))
    (while (< position (length entries))
      (let* ((group (ngit-index-group entries position))
             (stages (cdr group))
             (path (aref (aref entries position) 0)))
        (when (and (> (ngit-index-stage-mask stages) 0)
                   (or (not paths) (ngit-pathspec-match-p items path)))
          (push (cons path stages) result))
        (setq position (car group))))
    (nreverse result)))

(defun ngit-mergetool--order (repo conflicts file)
  "Reorder CONFLICTS by the diff order patterns in FILE."
  (if (or (not file) (not conflicts)) conflicts
    (require 'ngit-diff-plumbing)
    (let* ((prefix (ngit-paths-prefix repo))
           (display (if (or (file-name-absolute-p file) (equal prefix ""))
                        file (concat (file-name-as-directory prefix) file)))
           (path (expand-file-name display (ngit-repo-toplevel repo)))
           (data (and (file-regular-p path) (ngit--read-file path))))
      (if (not data)
          (progn (ngit-native-write-stderr
                  (format "fatal: failed to read orderfile '%s': No such file or directory\n" display))
                 nil)
        (let* ((patterns (seq-remove (lambda (line) (string-prefix-p "#" line))
                                     (split-string data "\n" t)))
               (ranked (mapcar (lambda (conflict)
                                 (cons (ngit-dp--order-rank (car conflict) patterns) conflict))
                               conflicts)))
          (mapcar #'cdr (cl-stable-sort ranked (lambda (a b) (< (car a) (car b))))))))))

(defun ngit-mergetool--description (repo entry base)
  "Describe one conflict ENTRY relative to BASE."
  (cond ((not entry) "deleted")
        ((= (aref entry 2) #o120000)
         (format "a symbolic link -> '%s'"
                 (decode-coding-string (ngit--diff-blob repo #o120000 (aref entry 1)) 'utf-8)))
        ((= (aref entry 2) #o160000)
         (format "submodule commit %s" (ngit-hex (aref entry 1))))
        (base "modified file")
        (t "created file")))

(defun ngit-mergetool--stage (repo name &optional delete)
  "Update REPO's index for NAME or remove it when DELETE is non-nil."
  (let* ((root (file-name-as-directory (ngit-repo-toplevel repo)))
         (ngit--invocation-directory root)
         (default-directory root)
         (pathspec (concat ":(top,literal)" name))
         (ngit--out nil))
    (if delete
        (progn (require 'ngit-rm) (ngit-cmd-rm repo (list "-f" "--" pathspec)))
      (require 'ngit-add)
      (ngit-cmd-add repo (list "--" pathspec)))))

(defun ngit-mergetool--stage-gitlink (repo name entry)
  "Resolve NAME to the submodule commit in ENTRY."
  (require 'ngit-update-index)
  (let* ((root (file-name-as-directory (ngit-repo-toplevel repo)))
         (default-directory root)
         (ngit--invocation-directory root)
         (worktree-path (expand-file-name name root)))
    (unless (or (file-exists-p worktree-path) (file-symlink-p worktree-path))
      (require 'ngit-checkout)
      (ngit-checkout-entry repo entry))
    (ngit-update-index-command
     repo (list "--add" "--cacheinfo" "160000" (ngit-hex (aref entry 1)) name))))

(defun ngit-mergetool--resolve-choice (repo name local remote choice)
  "Use the stage selected by CHOICE for NAME in REPO."
  (pcase choice
    ((or ?m ?c)
     (let ((entry (or local remote)))
       (if (= (aref entry 2) #o160000) (ngit-mergetool--stage-gitlink repo name entry)
         (ngit-mergetool--stage repo name)))
     t)
    (?d (ngit-mergetool--stage repo name t) t)
    ((or ?l ?r)
     (let ((entry (if (= choice ?l) local remote)))
       (cond
        ((not entry) (ngit-mergetool--stage repo name t))
        ((= (aref entry 2) #o160000) (ngit-mergetool--stage-gitlink repo name entry))
        (t
         (require 'ngit-checkout)
         (ngit-checkout-entry repo entry)
         (ngit-mergetool--stage repo name)))
       t))
    (_ nil)))

(defun ngit-mergetool--temporary-directory ()
  "Create a private merge-tool scratch directory."
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789")
        (parent (or (getenv "TMPDIR") "/tmp"))
        (directory nil))
    (while (not directory)
      (let ((name (expand-file-name
                   (concat "git-mergetool-"
                           (apply #'string (mapcar
                                            (lambda (_) (aref alphabet (random 62)))
                                            '(1 2 3 4 5 6))))
                   parent)))
        (condition-case err
            (progn (make-directory name) (setq directory name))
          (file-already-exists nil)
          (file-error (signal (car err) (cdr err))))))
    (set-file-modes directory #o700)
    directory))

(defun ngit-mergetool--temp-name (name suffix directory)
  "Construct NAME's temporary SUFFIX path in DIRECTORY, if supplied."
  (let* ((leaf (file-name-nondirectory name))
         (extension (file-name-extension leaf t))
         (ext (and extension (not (equal extension "")) extension))
         (stem (if ext (substring leaf 0 (- (length ext))) leaf))
         (temporary (format "%s_%s_%d%s" stem suffix (emacs-pid) (or ext ""))))
    (if directory
        (expand-file-name temporary directory)
      (concat (or (file-name-directory name) "./") temporary))))

(defun ngit-mergetool--stage-bytes (repo path entry)
  "Return ENTRY's checkout bytes at PATH, or an empty file for an absent stage."
  (if (not entry) ""
    (require 'ngit-checkout)
    (let* ((mode (aref entry 2))
           (data (ngit--diff-blob repo mode (aref entry 1))))
      (if (ngit--regular-mode-p mode) (ngit--checkout-smudge repo path data)
        data))))

(defun ngit-mergetool--stage-content (repo path stages hide-resolved)
  "Return content for PATH and STAGES, filtering resolved hunks when requested."
  (let* ((base (ngit-mergetool--stage-bytes repo path (aref stages 1)))
         (local (ngit-mergetool--stage-bytes repo path (aref stages 2)))
         (remote (ngit-mergetool--stage-bytes repo path (aref stages 3))))
    (when (and hide-resolved
               (not (seq-some (lambda (text) (string-search "\0" text))
                              (list base local remote))))
      (require 'ngit-merge-file)
      (let ((ours (car (ngit-merge-file base local remote :favor 'ours)))
            (theirs (car (ngit-merge-file base local remote :favor 'theirs))))
        (setq local ours remote theirs)))
    (list base local remote)))

(defun ngit-mergetool--run-tool (repo tool execution name variables prompt)
  "Run TOOL with VARIABLES, with a launch prompt when PROMPT is non-nil."
  (require 'ngit-diff-helper)
  (let ((ngit-diff-helper--difftool-p t)
        (merged (expand-file-name name (ngit-repo-toplevel repo))))
    (when prompt
      (princ (format "Hit return to start merge resolution tool (%s): " tool)))
    (cond
     ((and prompt (eq (ngit-tool--read-response) 'eof)) 'abort)
     ((eq (car execution) 'unavailable)
      (ngit-native-write-stderr
       (format "The merge tool %s is not available as '%s'\n" tool (cadr execution)))
      'unavailable)
     (t
      (let* ((before (and (file-exists-p merged)
                          (file-attribute-modification-time (file-attributes merged))))
             (result (ngit-diff-helper--run repo (car execution) nil nil nil variables))
             (attributes (file-attributes merged))
             (after (and attributes (file-attribute-modification-time attributes))))
        (unless (equal (cdr result) "") (princ (cdr result)))
        (when (and (nth 2 execution) (eq (car result) 0))
          (ngit-write-file merged
                           (ngit--read-file (expand-file-name (cdr (assoc (nth 2 execution) variables))
                                                              (ngit-repo-toplevel repo)))))
        (if (nth 1 execution) (eq (car result) 0)
          (or (and after (not (equal before after)))
              (eq (ngit-mergetool--ask
                   (format "%s seems unchanged.\nWas the merge successful [y/n]? " name)
                   '(?y ?n))
                  ?y))))))))

(defun ngit-mergetool--merge-one (repo conflict name keep-backup keep-temporaries
                                       write-to-temp prompt)
  "Resolve one index CONFLICT with the tool NAME.
Return t, nil or `unavailable'."
  (let* ((path (decode-coding-string (car conflict) 'utf-8))
         (stages (cdr conflict))
         (base (aref stages 1))
         (local (aref stages 2))
         (remote (aref stages 3))
         (type (cond ((or (not local) (not remote)) 'deleted)
                     ((or (= (aref local 2) #o120000) (= (aref remote 2) #o120000)) 'symlink)
                     ((or (= (aref local 2) #o160000) (= (aref remote 2) #o160000)) 'submodule)
                     (t 'normal)))
         (label (cdr (assq type '((normal . "Normal") (deleted . "Deleted")
                                  (symlink . "Symbolic link") (submodule . "Submodule")))))
         (root (ngit-repo-toplevel repo))
         (merged (expand-file-name path root))
         (link (file-symlink-p merged))
         (directory (and write-to-temp (ngit-mergetool--temporary-directory)))
         (names (mapcar (lambda (suffix) (ngit-mergetool--temp-name path suffix directory))
                        '("BASE" "LOCAL" "REMOTE" "BACKUP")))
         (backup (expand-file-name (nth 3 names) root))
         (hide-resolved (ngit-config-bool
                         repo (concat "mergetool." name ".hideresolved")
                         (ngit-config-bool repo "mergetool.hideresolved" nil)))
         (files nil)
         (leave nil)
         (resolved nil))
    (unwind-protect
        (progn
          (cond
           (link (make-symbolic-link link backup) (push backup files))
           ((file-regular-p merged)
            (let ((mode (file-modes merged)))
              (copy-file merged backup)
              (set-file-modes backup mode)
              (set-file-modes merged (ngit-native-creation-mode (logand mode #o777)))
              (push backup files))))
          (let ((contents (ngit-mergetool--stage-content repo path stages
                                                          (and hide-resolved (eq type 'normal))))
                (masked-mode (ngit-native-creation-mode #o666)))
            (cl-loop for temporary in names for stage from 1 to 3
                     for entry = (aref stages stage)
                     for file = (expand-file-name temporary root)
                     for mode = (if (or (not entry) (and hide-resolved (/= stage 1)))
                                    masked-mode #o600)
                     do (ngit-write-file file (pop contents) t nil mode)
                     (push file files)))
          (princ (format "\n%s merge conflict for '%s':\n  {local}: %s\n  {remote}: %s\n"
                         label path (ngit-mergetool--description repo local base)
                         (ngit-mergetool--description repo remote base)))
          (if (eq type 'normal)
              (let ((result (ngit-mergetool--run-tool
                             repo name (ngit-mergetool--execution repo name base) path
                             (cons (cons "MERGED" path)
                                   (cl-mapcar #'cons '("BASE" "LOCAL" "REMOTE" "BACKUP") names))
                             prompt)))
                (cond ((eq result 'abort) (setq leave t))
                      ((eq result 'unavailable) (setq leave t resolved result keep-backup nil))
                      (result (ngit-mergetool--stage repo path) (setq resolved t))
                      (t
                       (when (member backup files)
                         (rename-file backup merged t))
                       (setq leave keep-temporaries)
                       (ngit-native-write-stderr (format "merge of %s failed\n" path)))))
            (let ((choice
                   (if (eq type 'deleted)
                       (if base
                           (ngit-mergetool--ask "Use (m)odified or (d)eleted file, or (a)bort? " '(?m ?d ?a))
                         (ngit-mergetool--ask "Use (c)reated or (d)eleted file, or (a)bort? " '(?c ?d ?a)))
                     (ngit-mergetool--ask "Use (l)ocal or (r)emote, or (a)bort? " '(?l ?r ?a)))))
              (setq leave (or (eq choice 'abort) (and (eq type 'symlink) (eq choice ?a)))
                    resolved (ngit-mergetool--resolve-choice repo path local remote choice))
              (when (and leave link)
                (let ((target (and (file-exists-p backup) (ngit--read-file backup))))
                  (when (file-symlink-p merged) (delete-file merged))
                  (if target (ngit-write-file merged target)
                    (ngit-native-write-stderr
                     (format "cp: cannot stat '%s': No such file or directory\n" (nth 3 names))))))
              (when (eq choice ?d) (setq keep-backup nil))))
          (when (and (eq resolved t) (member backup files) (or keep-backup (eq type 'symlink)))
            (rename-file backup (concat merged ".orig") t))
          resolved)
      (unless leave
        (dolist (file files)
          (when (or (file-symlink-p file) (file-exists-p file)) (delete-file file)))
        (when directory (delete-directory directory))))))

(defun ngit-cmd-mergetool (repo args)
  "Run the merge tool on REPO's unmerged paths selected by ARGS."
  (when (equal (car args) "-h")
    (princ (concat ngit-mergetool--usage-text "\n"))
    (ngit--die-with 0 ""))
  (let ((tool nil) (gui 'default) (prompt 'default) (paths nil) (order nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "--") (setq paths (nconc (reverse args) paths) args nil))
         ((equal arg "--tool-help") (setq args nil paths nil tool 'help))
         ((string-prefix-p "--tool=" arg) (setq tool (substring arg 7)))
         ((or (equal arg "--tool") (string-prefix-p "-t" arg))
          (setq tool (if (member arg '("--tool" "-t")) (pop args) (substring arg 2)))
          (unless tool (ngit-mergetool--usage)))
         ((member arg '("-g" "--gui")) (setq gui t))
         ((equal arg "--no-gui") (setq gui nil))
         ((member arg '("-y" "--no-prompt")) (setq prompt nil))
         ((equal arg "--prompt") (setq prompt t))
         ((string-prefix-p "-O" arg)
          (setq order (if (equal arg "-O") (pop args) (substring arg 2))))
         ((string-prefix-p "-" arg) (ngit-mergetool--usage))
         (t (push arg paths)))))
    (cond
     ((eq tool 'help) (ngit-mergetool--tool-help repo))
     (t
      (unless (and repo (ngit-repo-toplevel repo))
        (let* ((git (executable-find "git"))
               (adjacent (and git (expand-file-name "../libexec/git-core"
                                                     (file-name-directory git))))
               (directory (or (getenv "GIT_EXEC_PATH")
                              (and adjacent (file-directory-p adjacent) adjacent))))
          (ngit--die-with 1 "fatal: %s cannot be used without a working tree."
                          (if directory (expand-file-name "git-mergetool" directory)
                            "git-mergetool"))))
      (let* ((configured (or (and tool (not (equal tool "")) tool)
                             (ngit-mergetool--config-tool repo gui)))
             (name (or configured (ngit-mergetool--guess)))
             (conflicts (ngit-mergetool--order
                         repo
                         (let ((candidates (ngit-mergetool--unmerged repo (nreverse paths))))
                           (if paths candidates (ngit-mergetool--remaining repo candidates)))
                         order))
             (execution (and conflicts (ngit-mergetool--execution repo name t)))
             (keep-backup (ngit-config-bool repo "mergetool.keepbackup" t))
             (keep-temporaries (ngit-config-bool repo "mergetool.keeptemporaries" nil))
             (write-to-temp (ngit-config-bool repo "mergetool.writetotemp" nil))
             ;; A guessed tool always asks first.
             (use-prompt (cond ((not configured) t)
                               ((eq prompt 'default) (ngit-config-bool repo "mergetool.prompt" nil))
                               (t prompt)))
             (result nil)
             (status 0))
        (if (null conflicts)
            (princ "No files need merging\n")
          (princ "Merging:\n")
          (dolist (conflict conflicts)
            (princ (concat (decode-coding-string (car conflict) 'utf-8) "\n")))
          (while conflicts
            (let ((conflict (pop conflicts)))
              (unless execution (princ "\n"))
              (setq result (and execution
                                (ngit-mergetool--merge-one repo conflict name keep-backup
                                                           keep-temporaries write-to-temp
                                                           use-prompt)))
              (when (eq result 'unavailable) (setq conflicts nil))
              (unless (eq result t)
                (setq status 1)
                (when conflicts
                  (unless (eq (ngit-mergetool--ask
                               "Continue merging other unresolved paths [y/n]? " '(?y ?n))
                              ?y)
                    (setq conflicts nil)))))))
        status)))))

(defconst ngit-mergetool--usage-text
  "usage: git mergetool [--tool=tool] [--tool-help] [-y|--no-prompt|--prompt] [-g|--gui|--no-gui] [-O<orderfile>] [file to merge] ...")

(defun ngit-mergetool--usage ()
  "Show the command's usage and stop."
  (ngit--die-with 1 "%s" ngit-mergetool--usage-text))

(provide 'ngit-mergetool)

;;; ngit-mergetool.el ends here
