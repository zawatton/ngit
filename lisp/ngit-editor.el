;;; ngit-editor.el --- message editing and identity fallbacks -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded only by commands which need an editor or identity/date fallbacks.
;; The child process uses the same descriptor and wait machinery as hooks.

;;; Code:

(declare-function ngit--status-config "ngit-status" (repo))
(declare-function ngit-exec-path-setup "ngit-exec-path" ())
(declare-function ngit-exec-path-find-command "ngit-exec-path" (name))
(defvar ngit-commit-replay-date nil)
(defvar ngit-commit-fixup nil)
(defvar ngit-commit-reset-author nil)
(defvar ngit-editor-verbose)
(defvar ngit--status-amend-p)
(defvar ngit-s-iflnk)
(defvar ngit-s-ifmt)
(defvar ngit-s-ifreg)
(declare-function ngit--be32 "ngit-store" (s pos))
(declare-function ngit-index-find "ngit-index" (entries path))
(declare-function ngit--stat-clean-p "ngit-changes" (index e st))
(declare-function ngit-refresh-entries "ngit-index-refresh" (repo index entries checked))
(declare-function ngit-write-object "ngit-write" (repo type data &optional dry-run))
(declare-function ngit-convert-to-git "ngit-worktree" (repo path data &optional flags))
(declare-function ngit-wt-mode "ngit-worktree" (st))
(declare-function ngit-wt-read "ngit-worktree" (path size))
(declare-function ngit-wt-readlink "ngit-worktree" (path))

(defun ngit-editor-command (repo)
  "Resolve Git's editor precedence, preserving explicitly empty values."
  (or (getenv "GIT_EDITOR") (ngit-config-get repo "core.editor")
      (and (getenv "TERM") (not (equal (getenv "TERM") "dumb")) (getenv "VISUAL"))
      (getenv "EDITOR")
      (if (or (not (getenv "TERM")) (equal (getenv "TERM") "dumb"))
          (progn (ngit-native-write-stderr "error: Terminal is dumb, but EDITOR unset\n") nil)
        "vi")))

(defun ngit-editor-process (repo argv)
  "Run editor ARGV with inherited terminal descriptors; return (STATUS . ERRNO)."
  (require 'ngit-exec-path)
  (ngit-exec-path-setup)
  (if (and (fboundp 'ngit-windows-p) (ngit-windows-p))
      (let ((conn (ngit-win-process-spawn argv process-environment
                                           (or (and repo (ngit-repo-toplevel repo)) default-directory)
                                           'inherit 'inherit nil)))
        (cons (ngit-win-process-close conn) nil))
  (let* ((program (or (and (string-search "/" (car argv)) (car argv))
                      (ngit-exec-path-find-command (car argv)) (car argv)))
         (av (ngit-transport--cstring-vector argv))
         (ev (ngit-transport--cstring-vector process-environment))
         (pv (ngit-transport--cstring-vector (list program)))
         (sv (ngit-transport--cstring-vector (append (list "/bin/sh" program) (cdr argv))))
         (cv (ngit-transport--cstring-vector (list (or (and repo (ngit-repo-toplevel repo)) default-directory))))
         (pipe (ngit-transport--pipe))
         (memory (nl-ffi-memory-allocate 4))
         (addr (nl-ffi-memory-address memory))
         (pid nil))
    (unwind-protect
        (progn
          (syscall-direct 72 (cdr pipe) 2 1 0 0 0)
          (setq pid (syscall-direct 57 0 0 0 0 0 0))
          (cond
           ((= pid 0)
            (when ngit-native-interrupt-mask
              (syscall-direct 14 2 ngit-native-interrupt-mask 0 8 0 0))
            (syscall-direct 3 (car pipe) 0 0 0 0 0)
            (let ((rc (syscall-direct 80 (ptr-read-u64 (cdr cv) 0) 0 0 0 0 0)))
              (when (= rc 0)
                (setq rc (syscall-direct 59 (ptr-read-u64 (cdr pv) 0) (cdr av) (cdr ev) 0 0 0)))
              (when (= rc -8)
                (setq rc (syscall-direct 59 (ptr-read-u64 (cdr sv) 0) (cdr sv) (cdr ev) 0 0 0)))
              (ptr-write-u32 addr 0 (- rc))
              (syscall-direct 1 (cdr pipe) addr 4 0 0 0)
              (syscall-direct 60 127 0 0 0 0 0)))
           ((< pid 0)
            (syscall-direct 3 (car pipe) 0 0 0 0 0)
            (ngit--die "fatal: fork failed (errno %d)" (- pid)))
           (t
            (syscall-direct 3 (cdr pipe) 0 0 0 0 0)
            (setcdr pipe -1)
            (let* ((conn (vector ngit-transport--tag pid -1 -1 nil nil (car pipe) nil))
                   (err (ngit-transport--exec-error conn))
                   (status (ngit-transport-close conn)))
              (cons status err)))))
      (when (>= (cdr pipe) 0) (syscall-direct 3 (cdr pipe) 0 0 0 0 0))
      (dolist (owner (list (car av) (car ev) (car pv) (car sv) (car cv) memory))
        (nl-ffi-memory-release owner))))))

(defun ngit-editor-run (repo file)
  "Run the configured editor on FILE; return its exit code."
  (let ((editor (ngit-editor-command repo)))
    (cond ((not editor) 1)
          ((equal editor ":") 0)
          ((equal editor "")
           (ngit-native-write-stderr "error: cannot run : No such file or directory\nerror: unable to start editor ''\n")
           1)
          (t
      (unless (featurep 'ngit-hook)
        (load (expand-file-name "ngit-hook.el" ngit-native--dir) nil t))
      (let* ((shell (string-match-p "[|&;<>()$`\\\"' \t\n*?\\[~#=%%]" editor))
             (argv (if (and shell (fboundp 'ngit-windows-p) (ngit-windows-p))
                       (progn
                         (when (member (getenv "NGIT_WINDOWS_SHELL") '(nil ""))
                           (ngit--die "fatal: Windows shell editors require NGIT_WINDOWS_SHELL"))
                         (ngit-win-process-shell
                          (concat editor " " (ngit-transport--shell-quote file))))
                     (if shell
                       (list "/bin/sh" "-c" (concat editor " \"$@\"") editor file)
                     (list editor file))))
             ;; As git, take no interrupt of our own while the editor has
             ;; the terminal, and die with an editor that was interrupted.
             (result (let ((ngit-native-interrupt-ignored '(2 3)))
                       (prog1 (ngit-editor-process repo argv)
                         (ngit-native-check-interrupt))))
             (status (car result)))
        (unless (= status 0)
          (ngit-native-write-stderr
           (if (cdr result)
               (format "error: cannot run %s: %s\nerror: unable to start editor '%s'\n"
                       editor (ngit-transport--errno-string (cdr result)) editor)
             (format "error: there was a problem with the editor '%s'\n" editor))))
        status)))))

(defvar ngit-editor-comment-character nil)

(defun ngit-editor-comment-settings (repo)
  "Return (COMMENT . AUTO) following config.c's ordered assignments."
  (let ((comment "#") auto)
    (dolist (entry (ngit-config-entries repo))
      (when (member (car entry) '("core.commentchar" "core.commentstring"))
        (if (and (stringp (cdr entry)) (equal (downcase (cdr entry)) "auto"))
            (setq auto t)
          (setq comment (cdr entry) auto nil))))
    (cons comment auto)))

(defun ngit-editor-comment (repo)
  (or ngit-editor-comment-character
      (car (ngit-editor-comment-settings repo))))

(defun ngit-editor-auto-comment (repo message)
  "Choose a comment character unused at the start of MESSAGE's lines."
  (when (cdr (ngit-editor-comment-settings repo))
    (let ((candidates (string-to-list "#;@!$%^&|:")))
      (when (string-search "#" message)
        (dolist (line (split-string message "[\n\r]"))
          (when (> (length line) 0) (setq candidates (delq (aref line 0) candidates)))))
      (unless candidates
        (ngit--die "fatal: unable to select a comment character that is not used\nin the current commit message"))
      (string (car candidates)))))

(defun ngit-editor-environment (overrides)
  "Apply OVERRIDES without leaving duplicate names in the exec environment."
  (let ((environment process-environment))
    (dolist (entry overrides)
      (let* ((eq (string-search "=" entry))
             (prefix (concat (if eq (substring entry 0 eq) entry) "=")))
        (setq environment (seq-remove (lambda (old) (string-prefix-p prefix old)) environment))
        (when eq (push entry environment))))
    environment))

(defun ngit-editor-cleanup-mode (repo mode editing)
  (let ((value (or mode (ngit-config-get repo "commit.cleanup") "default")))
    (unless (member value '("default" "strip" "whitespace" "verbatim" "scissors"))
      (ngit--die "fatal: Invalid cleanup mode %s" value))
    (if (equal value "default") (if editing "strip" "whitespace") value)))

(defun ngit-editor-clean (repo message mode editing)
  "Clean MESSAGE according to MODE, including Git's scissors marker."
  (let ((comment (ngit-editor-comment repo)))
    (when (and editing (or (equal mode "scissors") (> ngit-editor-verbose 0)))
      (let* ((marker (concat comment " ------------------------ >8 ------------------------"))
             (start (if (string-prefix-p marker message) 0
                      (let ((hit (string-search (concat "\n" marker) message)))
                        (and hit (1+ hit))))))
        (when start (setq message (substring message 0 start)))))
    (when (equal mode "strip")
      (setq message (mapconcat #'identity
                              (seq-remove (lambda (line) (string-prefix-p comment line))
                                          (split-string message "\n")) "\n")))
    (if (equal mode "verbatim") message (ngit-stripspace message))))

(defun ngit-editor-status (repo &optional amend)
  "Return commit's long status section, including configured stash summary."
  (let ((ngit--out nil) (status (ngit-status-collect repo)) lines)
    (when amend
      (let* ((head (ngit-resolve-ref repo "HEAD"))
             (parsed (and head (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex head))))))
             (parent (and parsed (ngit-header parsed "parent")))
             (tree (and parent (ngit--commit-tree-of repo parent)))
             (staged (ngit-diff-tree-index repo tree)))
        (when (ngit--status-renames-p repo)
          (setq staged (ngit-diffcore-rename repo staged (ngit-config-int repo "status.renameLimit" nil))))
        (setq status (plist-put status :head parent)
              status (plist-put status :staged staged))))
    ;; git_commit_config shares git_status_config, but commit status stays long.
    (let ((ngit--status-amend-p amend))
      (ngit--status-long repo status nil (cdr (ngit--status-config repo))))
    (dolist (line (split-string (apply #'concat (nreverse ngit--out)) "\n"))
      (unless (or (string-prefix-p "  (" line)
                  (string-prefix-p "no changes added" line)
                  (string-prefix-p "nothing " line))
        (push (if (equal line "No commits yet") "Initial commit" line) lines)))
    (setq lines (nreverse lines))
    (when (and lines (equal (car (last lines)) "")) (setq lines (butlast lines)))
    (mapconcat (lambda (line)
                 (concat (ngit-editor-comment repo)
                         (if (or (equal line "") (string-prefix-p "\t" line)) "" " ")
                         line "\n")) lines "")))

(declare-function ngit-status-verbose "ngit-status-verbose" (repo st paths level))

(defun ngit-editor-commit-template (repo message cleanup author committer amend &optional allow-empty-message)
  "Append commit's editable instructions and status to MESSAGE."
  (let* ((comment (ngit-editor-comment repo))
         (a (ngit--split-ident author)) (c (ngit--split-ident committer))
         (ident (unless (equal (car a) (car c))
                  (concat comment " Author:    " (car a) "\n")))
         (date (when (or ngit-commit-replay-date
                         (and amend (not ngit-commit-fixup)
                              (not ngit-commit-reset-author)))
                 (concat comment " Date:      "
                         (ngit-format-date (nth 1 a) (nth 2 a)) "\n")))
         (committer-line (when ngit-commit-implicit-ident
                           (concat comment " Committer: " (car c) "\n"))))
    (concat message
            (if (file-exists-p (expand-file-name "CHERRY_PICK_HEAD" (ngit-repo-gitdir repo)))
                (concat comment "\n"
                        comment " It looks like you may be committing a cherry-pick.\n"
                        comment " If this is not correct, please run\n"
                        comment "\tgit update-ref -d CHERRY_PICK_HEAD\n"
                        comment " and try again.\n\n\n")
              "\n")
            (if (equal cleanup "scissors")
                (concat comment " ------------------------ >8 ------------------------\n"
                        comment " Do not modify or remove the line above.\n"
                        comment " Everything below it will be ignored.\n")
              (concat comment " Please enter the commit message for your changes. Lines starting\n"
                      comment " with '" comment "' "
                      (if (equal cleanup "strip")
                          (if allow-empty-message "will be ignored.\n"
                            "will be ignored, and an empty message aborts the commit.\n")
                        (concat "will be kept; you may remove them yourself if you want to.\n"
                                (unless allow-empty-message
                                  (concat comment " An empty message aborts the commit.\n"))))))
            comment "\n" ident date committer-line
            (when (or ident date committer-line) (concat comment "\n"))
            (ngit-editor-status repo amend)
            (when (> ngit-editor-verbose 0)
              (require 'ngit-status-verbose)
              (let ((ngit--out nil))
                (ngit-status-verbose repo (ngit-status-collect repo) nil ngit-editor-verbose)
                (when ngit--out
                  (concat (unless (equal cleanup "scissors")
                            (concat comment " ------------------------ >8 ------------------------\n"
                                    comment " Do not modify or remove the line above.\n"
                                    comment " Everything below it will be ignored.\n"))
                          (apply #'concat (nreverse ngit--out)))))))))

(defun ngit--commit-merge-editor (repo message &optional cleanup author committer)
  "Return (CLEANED . TEMPLATE) for a merge using an unchanged editor."
  (let* ((comment (ngit-editor-comment repo))
         (clean nil) (ngit--out nil) (status nil))
    (dolist (line (split-string message "\n"))
      (unless (string-prefix-p comment line) (push line clean)))
    (ngit--status-long repo (ngit-status-collect repo) nil
                       (cdr (ngit--status-config repo)))
    (dolist (line (split-string (apply #'concat (nreverse ngit--out)) "\n"))
      (unless (or (string-prefix-p "  (" line)
                  (string-prefix-p "no changes added" line))
        (when (and (equal line "All conflicts fixed but you are still merging.")
                   (equal (car status) (concat comment "\n")))
          (setcar status "\n"))
        (push (concat comment
                      (if (or (string= line "") (= (aref line 0) ?\t)) "" " ")
                      line "\n") status)))
    ;; status has one empty split element after its final blank line.
    (setq status (nreverse status))
    (when (and status (equal (car (last status)) (concat comment "\n")))
      (setq status (butlast status)))
    (cons
     (ngit-stripspace (mapconcat #'identity (nreverse clean) "\n"))
     (concat message
             (if (equal cleanup "scissors")
                 (concat comment " ------------------------ >8 ------------------------\n"
                         comment " Do not modify or remove the line above.\n"
                         comment " Everything below it will be ignored.\n") "")
             comment "\n"
             comment " It looks like you may be committing a merge.\n"
             comment " If this is not correct, please run\n"
             comment "\tgit update-ref -d MERGE_HEAD\n"
             comment " and try again.\n\n\n"
             (if (equal cleanup "scissors") ""
               (concat comment " Please enter the commit message for your changes. Lines starting\n"
                       comment " with '" comment "' "
                       (if (or (not cleanup) (equal cleanup "strip"))
                           "will be ignored, and an empty message aborts the commit.\n"
                         (concat "will be kept; you may remove them yourself if you want to.\n"
                                 comment " An empty message aborts the commit.\n"))))
             comment "\n"
             (let ((who (and author (car (ngit--split-ident author)))))
               (if (or (not who) (equal who (car (ngit--split-ident committer)))) ""
                 (concat comment " Author:    " who "\n" comment "\n")))
             (apply #'concat status)))))

(defun ngit-editor-ident-hint (who)
  (ngit-native-write-stderr
   (concat (if (equal who "AUTHOR") "Author" "Committer") " identity unknown\n\n"
           "*** Please tell me who you are.\n\nRun\n\n"
           "  git config --global user.email \"you@example.com\"\n"
           "  git config --global user.name \"Your Name\"\n\n"
           "to set your account's default identity.\n"
           "Omit --global to set the identity only in this repository.\n\n")))

(defun ngit-editor-merge-autoedit (messages)
  "Resolve merge's default editor flag, including the terminal default."
  (unless messages
    (let ((value (getenv "GIT_MERGE_AUTOEDIT")))
      (if value
          (cond ((member (downcase value) '("yes" "true" "on" "1")) t)
                ((member (downcase value) '("no" "false" "off" "0" "")) nil)
                (t (ngit--die "fatal: Bad value '%s' in environment 'GIT_MERGE_AUTOEDIT'" value)))
        (ngit-native--with-memory (memory 512)
          (let ((addr (nl-ffi-memory-address memory)))
            (and (= 0 (syscall-direct 16 0 #x5401 addr 0 0 0))
                 (= 0 (syscall-direct 16 1 #x5401 addr 0 0 0))
                 (= 0 (syscall-direct 5 0 addr 0 0 0 0))
                 (= 0 (syscall-direct 5 1 (+ addr 256) 0 0 0 0))
                 (equal (ptr-read-bytes addr 16) (ptr-read-bytes (+ addr 256) 16))
                 (equal (ptr-read-bytes (+ addr 24) 4) (ptr-read-bytes (+ addr 280) 4)))))))))

(defun ngit-editor-merge-template (repo message &optional cleanup)
  (let ((comment (ngit-editor-comment repo)))
    (concat message "\n"
            (when (equal cleanup "scissors")
              (concat comment " ------------------------ >8 ------------------------\n"
                      comment " Do not modify or remove the line above.\n"
                      comment " Everything below it will be ignored.\n" comment "\n"))
            comment " Please enter a commit message to explain why this merge is necessary,\n"
            comment " especially if it merges an updated upstream into a topic branch.\n"
            comment "\n"
            (if (equal cleanup "scissors") (concat comment " An empty message aborts the commit.\n")
              (concat comment " Lines starting with '" comment "' will be ignored, and an empty message aborts\n"
                      comment " the commit.\n")))))

(defun ngit-editor-passwd ()
  "Return the current account's passwd fields, independent of USER/LOGNAME."
  (let ((uid (number-to-string (syscall-direct 102 0 0 0 0 0 0))) found)
    (dolist (line (split-string (if (file-exists-p "/etc/passwd") (ngit--read-file "/etc/passwd") "") "\n" t))
      (let ((fields (split-string line ":")))
        (when (equal (nth 2 fields) uid) (setq found fields))))
    (or found '("unknown" "" "" "" "Unknown"))))

(defun ngit-editor-guess-ident (repo who name email &optional allow-default)
  "Fill missing NAME and EMAIL using config-only policy and OS account data."
  (let ((only (and (not allow-default) (ngit-config-bool repo "user.useconfigonly" nil)))
        (pw nil))
    ;; Git checks email before name, and EMAIL does not bypass useConfigOnly.
    (unless email
      (when only
        (ngit-editor-ident-hint who)
        (ngit--die "fatal: no email was given and auto-detection is disabled"))
      (setq email (getenv "EMAIL"))
      (when (or (null email) (equal email ""))
        (setq pw (ngit-editor-passwd))
        (let* ((mailname (and (file-exists-p "/etc/mailname") (ngit--read-file "/etc/mailname")))
               (host (string-trim (or mailname
                                      (and (file-exists-p "/proc/sys/kernel/hostname")
                                           (ngit--read-file "/proc/sys/kernel/hostname")) "(none)"))))
          (unless (or mailname (string-search "." host))
            (setq host (concat host ".(none)")))
          (setq email (concat (car pw) "@" host))
          (when (and (not allow-default) (string-suffix-p ".(none)" host))
            (ngit-editor-ident-hint who)
            (ngit--die "fatal: unable to auto-detect email address (got '%s')" email)))))
    (unless name
      (when only
        (ngit-editor-ident-hint who)
        (ngit--die "fatal: no name was given and auto-detection is disabled"))
      (unless pw (setq pw (ngit-editor-passwd)))
      (setq name (car (split-string (nth 4 pw) ",")))
      (setq name (replace-regexp-in-string
                  "&" (concat (upcase (substring (car pw) 0 1)) (substring (car pw) 1)) name t t)))
    (cons name email)))

(defun ngit-editor-ident-clean (value)
  "VALUE as git puts it in an identity (strbuf_addstr_without_crud)."
  (setq value (replace-regexp-in-string "\\`[\000- ,:;<>\"\\\\']+\\|[\000- ,:;<>\"\\\\']+\\'" "" value))
  (replace-regexp-in-string "[\n<>]" "" value))

(defun ngit-editor-date (value)
  "Parse Git's non-raw calendar date forms; reject relative identity dates."
  (let* ((case-fold-search t) (s value) (zone nil) (hour nil) (minute 0) (second 0)
         (year nil) (month nil) (day nil)
         (months '("jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec")))
    (when (string-match "\\`\\([0-9]\\{4\\}\\)\\([0-9][0-9]\\)\\([0-9][0-9]\\)[T ]\\([0-9][0-9]\\)\\([0-9][0-9]\\)\\([0-9][0-9]\\)\\(.*\\)\\'" s)
      (setq s (concat (match-string 1 s) "-" (match-string 2 s) "-" (match-string 3 s)
                      "T" (match-string 4 s) ":" (match-string 5 s) ":" (match-string 6 s) (match-string 7 s))))
    (setq s (replace-regexp-in-string "[ \t]*([^)]*)" "" s))
    (when (string-match "\\([0-9][0-9]?\\):\\([0-9][0-9]\\)\\(?::\\([0-9][0-9]\\)\\(?:\\.[0-9]+\\)?\\)?" s)
      (setq hour (string-to-number (match-string 1 s))
            minute (string-to-number (match-string 2 s))
            second (string-to-number (or (match-string 3 s) "0"))
            s (concat (substring s 0 (match-beginning 0)) " " (substring s (match-end 0)))))
    (cond ((string-match "\\([-+]\\)\\([0-9][0-9]\\):?\\([0-9][0-9]\\)\\(?:[ )]*\\)\\'" s)
           (setq zone (* (if (equal (match-string 1 s) "-") -1 1)
                         (+ (* 3600 (string-to-number (match-string 2 s)))
                            (* 60 (string-to-number (match-string 3 s)))))
                 s (substring s 0 (match-beginning 0))))
          ((string-match "\\([A-Za-z]+\\) *\\'" s)
           (let ((entry (assoc (upcase (match-string 1 s))
                               '(("Z" . 0) ("UTC" . 0) ("GMT" . 0) ("WET" . 0)
                                 ("IDLE" . 12) ("NZST" . 12) ("NZT" . 12) ("NZDT" . 13)
                                 ("GST" . 10) ("EAST" . 10) ("EADT" . 11) ("JST" . 9)
                                 ("CCT" . 8) ("WAST" . 7) ("WADT" . 8)
                                 ("EET" . 2) ("EEST" . 3) ("CET" . 1) ("CEST" . 2)
                                 ("MET" . 1) ("MEWT" . 1) ("MEST" . 2) ("MESZ" . 2)
                                 ("FWT" . 1) ("FST" . 2) ("BST" . 1) ("WAT" . -1)
                                 ("AST" . -3) ("ADT" . -2) ("EST" . -5) ("EDT" . -4)
                                 ("CST" . -6) ("CDT" . -5) ("MST" . -7) ("MDT" . -6)
                                 ("PST" . -8) ("PDT" . -7) ("YST" . -9) ("YDT" . -8)
                                 ("HST" . -10) ("HDT" . -9) ("CAT" . -10) ("AHST" . -10)
                                 ("NT" . -11) ("IDLW" . -12)))))
             (when entry (setq zone (* 3600 (cdr entry)) s (substring s 0 (match-beginning 0)))))))
    (cond
     ((string-match "\\([0-9]\\{4\\}\\)[-./]\\([0-9][0-9]?\\)[-./]\\([0-9][0-9]?\\)" s)
      (setq year (string-to-number (match-string 1 s)) month (string-to-number (match-string 2 s)) day (string-to-number (match-string 3 s))))
     ((string-match "\\([0-9][0-9]?\\)/\\([0-9][0-9]?\\)/\\([0-9]\\{4\\}\\)" s)
      (setq month (string-to-number (match-string 1 s)) day (string-to-number (match-string 2 s)) year (string-to-number (match-string 3 s))))
     (t
      (let ((tokens (split-string (downcase s) "[^a-z0-9]+" t)) (i 0) (numbers nil))
        (dolist (token tokens)
          (if (member (substring token 0 (min 3 (length token))) months)
              (setq month (1+ (- (length months) (length (member (substring token 0 3) months)))))
            (when (string-match-p "\\`[0-9]+\\'" token) (push (string-to-number token) numbers)))
          (setq i (1+ i)))
        (dolist (number (nreverse numbers))
          (if (> number 31) (setq year (if (< number 100) (+ number (if (< number 70) 2000 1900)) number))
            (unless day (setq day number)))))))
    (unless (and year month day hour (<= 1 month 12) (<= 1 day 31)
                 (<= 0 hour 23) (<= 0 minute 59) (<= 0 second 59))
      (ngit--die "fatal: invalid date format: %s" value))
    (let* ((local (+ (* 86400 (ngit--days-from-civil year month day))
                     (* 3600 hour) (* 60 minute) second))
           (off (or zone (ngit-local-offset (- local (ngit-local-offset local))))))
      (concat (number-to-string (- local off)) " " (ngit--tz-string off)))))

(declare-function ngit-pathspec-select "ngit-pathspec" (items paths))

(defun ngit--editor-commit-entry (repo path raw mode block dry-run)
  (let ((data (if (= (logand mode ngit-s-ifmt) ngit-s-iflnk) raw
                (ngit-convert-to-git repo path raw (unless dry-run 'write)))))
    (ngit-make-entry path (ngit-write-object repo "blob" data dry-run) mode block)))

(defun ngit-editor-path-commit (repo paths include thunk &optional dry-run)
  "Run THUNK with the commit index for PATHS, publishing the real index on success."
  (let* ((saved (getenv "GIT_INDEX_FILE"))
         (index-file (ngit-index-file repo))
         (index (ngit-read-index repo)) (old (aref index 0))
         (head (ngit-resolve-ref repo "HEAD"))
         (head-entries nil) (candidates nil)
         (items (ngit-pathspec-mixed-items repo paths (ngit-pathspec-items repo paths)))
         (filemode (ngit-config-bool repo "core.filemode" t))
         (selected nil) (updates nil) (real nil) (partial nil) (replaced-p nil)
         (pending nil)
         (checked (make-hash-table :test 'eql))
         (temp (expand-file-name (format "next-index-%s" (emacs-pid)) (ngit-repo-gitdir repo)))
         (lock nil) (status nil))
    (when (or (ngit-resolve-ref repo "MERGE_HEAD")
              (file-exists-p (expand-file-name "MERGE_HEAD" (ngit-repo-gitdir repo))))
      (unless include (ngit--die "fatal: cannot do a partial commit during a merge.")))
    (unless include
      (when (ngit-resolve-ref repo "CHERRY_PICK_HEAD")
        (ngit--die "fatal: cannot do a partial commit during a cherry-pick.")))
    (when head
      (ngit--flatten-tree
       repo (ngit--commit-tree-of repo head) ""
       (lambda (path mode bin)
         (push (ngit-make-entry path bin mode
                                (concat (make-string 24 0) (ngit--be32-bytes mode) (make-string 12 0)))
               head-entries)
         (unless include (push path candidates)))))
    (dotimes (i (length old)) (push (aref (aref old i) 0) candidates))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (setq selected
          (condition-case err
              (progn
                (setq candidates (sort (delete-dups candidates) #'string<))
                ;; This reports unmatched items.
                (ngit-pathspec-expand repo items candidates t)
                (ngit-pathspec-select items candidates))
            (ngit-fatal
             (if include (ngit--die "%s" (cadr err)) (signal (car err) (cdr err))))))
    (dolist (path selected)
      (let* ((existing (ngit-index-lookup old path))
             (entry (or existing
                        (seq-find (lambda (e) (equal (aref e 0) path)) head-entries)))
             (st (ngit-wt-lstat path)))
        (cond ((and entry (memq 'skip-worktree (aref entry 5))) (push entry updates))
              ((and (not include) st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
               (let ((head (ngit--gitlink-head repo path)))
                 (cond (head (push (ngit-make-entry path head ngit-mode-gitlink
                                                   (ngit-wt-stat-block ngit-mode-gitlink)) updates))
                       ((and entry (= (aref entry 2) ngit-mode-gitlink)) (push entry updates))
                       (t (ngit--die "error: '%s' does not have a commit checked out\nfatal: updating files failed" path)))))
              ((and st (or (/= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)
                           (and entry (= (aref entry 2) ngit-mode-gitlink))))
               (if include
                   (push (ngit--new-entry repo path st filemode (and entry (aref entry 2)) dry-run)
                         updates)
                 (let* ((wt-mode (ngit-wt-mode st))
                        (mode (if (and (not filemode) entry
                                       (= (logand wt-mode ngit-s-ifmt) ngit-s-ifreg)
                                       (= (logand (aref entry 2) ngit-s-ifmt) ngit-s-ifreg))
                                  (aref entry 2) wt-mode))
                        (block (ngit-wt-stat-block mode))
                        (clean (and existing (= (aref existing 3) 0)
                                    (not (aref existing 5)) (= mode (aref existing 2))
                                    (ngit--stat-clean-p index existing st)))
                        (raw (unless clean
                               (if (= wt-mode #o120000) (ngit-wt-readlink path)
                                 (ngit-wt-read path (aref st 2)))))
                        (new (if clean existing
                               (ngit--editor-commit-entry repo path raw mode block dry-run))))
                   (push new updates)
                   (push (list new raw wt-mode block (aref st 2)) pending)))))))
    ;; Adding a file replaces the entries below it and above it, as
    ;; add_index_entry does, whether or not they match the paths.
    (let ((added (make-hash-table :test 'equal))
          (above (make-hash-table :test 'equal)))
      (dolist (e updates)
        (let ((path (aref e 0)) (start 0) slash)
          (puthash path t added)
          (while (setq slash (ngit--byte-pos path ?/ start))
            (puthash (substring path 0 slash) t above)
            (setq start (1+ slash)))))
      (setq replaced-p
            (lambda (path)
              (and (not (gethash path added))
                   (or (gethash path above)
                       (let ((start 0) slash found)
                         (while (and (not found)
                                     (setq slash (ngit--byte-pos path ?/ start)))
                           (setq found (gethash (substring path 0 slash) added)
                                 start (1+ slash)))
                         found))))))
    (setq real (vconcat (sort (append (seq-remove (lambda (e)
                                                    (or (member (aref e 0) selected)
                                                        (funcall replaced-p (aref e 0))))
                                                (append old nil)) (copy-sequence updates)) #'ngit--entry-less)))
    (unless dry-run (ngit-refresh-entries repo index real checked))
    (if include (setq partial real)
      (let* ((base (vconcat (sort (copy-sequence head-entries) #'ngit--entry-less)))
             (base-index (copy-sequence index))
             (saved-attrs (aref repo 7))
             (replacements nil))
        ;; The second add uses the HEAD-based index for attributes and CRLF.
        (aset base-index 0 base)
        (aset repo 6 base-index)
        (aset repo 7 nil)
        (unwind-protect
            (dolist (one (nreverse pending))
              (let* ((new (nth 0 one)) (path (aref new 0))
                     (entry (ngit-index-lookup base path))
                     (wt-mode (nth 2 one))
                     (mode (if (and (not filemode) entry
                                    (= (logand wt-mode ngit-s-ifmt) ngit-s-ifreg)
                                    (= (logand (aref entry 2) ngit-s-ifmt) ngit-s-ifreg))
                               (aref entry 2) wt-mode)))
                (unless (and (not dry-run) entry (= mode (aref new 2))
                             (= mode (aref entry 2)) (equal (aref new 1) (aref entry 1))
                             (< (ngit--be32 (nth 3 one) 8) (floor (float-time))))
                  (let* ((block (nth 3 one))
                         (block (if (= mode (aref new 2)) block
                                  (concat (substring block 0 24) (ngit--be32-bytes mode)
                                          (substring block 28))))
                         (raw (or (nth 1 one)
                                  (if (= wt-mode #o120000) (ngit-wt-readlink path)
                                    (ngit-wt-read path (nth 4 one)))))
                         (next (ngit--editor-commit-entry repo path raw mode block dry-run))
                         (pos (ngit-index-find base path)))
                    (when entry (aset base pos next))
                    (push (cons path next) replacements)))))
          (aset repo 6 index)
          (aset repo 7 saved-attrs))
        (setq partial
              (vconcat
               (sort (append
                      (delq nil
                            (mapcar
                             (lambda (entry)
                               (let ((path (aref entry 0)))
                                 (unless (or (member path selected)
                                             (funcall replaced-p path))
                                   (let ((staged (ngit-index-lookup real path)))
                                     (if (and staged (= (aref staged 3) 0)
                                              (= (aref staged 2) (aref entry 2))
                                              (equal (aref staged 1) (aref entry 1)))
                                         staged
                                       entry)))))
                             head-entries))
                      (mapcar (lambda (e) (or (cdr (assoc (aref e 0) replacements)) e)) updates))
                     #'ngit--entry-less)))))
    (if dry-run
        (let ((saved-index (aref repo 6))
              (preview (copy-sequence index)))
          ;; status must see the prospective index while all repository files
          ;; remain untouched.  Dropping TREE also prevents stale cache reuse.
          (aset preview 0 partial)
          (aset preview 3 nil)
          (aset preview 9 (seq-filter (lambda (e) (> (aref e 3) 0)) (append partial nil)))
          (aset preview 7 nil)
          (aset preview 8 nil)
          (aset repo 6 preview)
          (unwind-protect (funcall thunk) (aset repo 6 saved-index)))
    (unwind-protect
        (progn
          (setq lock (ngit-repo-lock repo index-file))
          (ngit-write-file lock (ngit-index-bytes repo index real nil checked))
          (ngit-write-file temp (ngit-index-bytes repo index partial nil checked))
          (ngit-repo-adjust-shared-permissions repo temp)
          (setenv "GIT_INDEX_FILE" temp)
          (aset repo 6 nil)
          (let ((ngit-commit-index-publish
                 (lambda ()
                   (when include (ngit-write-file lock (ngit--read-file temp)))
                   (ngit-rename-file lock index-file t)
                   (setq lock nil)
                   (setenv "GIT_INDEX_FILE" saved)
                   (aset repo 6 nil)
                   index-file)))
            (setq status (funcall thunk)))
          status)
      (setenv "GIT_INDEX_FILE" saved)
      (aset repo 6 nil)
      (when lock (ngit-unlock lock))
      (when (file-exists-p temp) (ngit-delete-file temp))
      (when (file-exists-p (concat temp ".lock")) (ngit-delete-file (concat temp ".lock")))))))

(provide 'ngit-editor)
;;; ngit-editor.el ends here
