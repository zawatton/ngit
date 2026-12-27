;;; ngit-stash.el --- save and restore local changes -*- lexical-binding: t; -*-

;;; Commentary:

;; Stash objects follow builtin/stash.c.  Temporary indexes share unchanged
;; entries and cache-tree subtrees; only differing paths need tree lookups.
;; Simple applications merge entry modes and object names directly.
;; Divergent paths use the shared tree/content merge engine.

;;; Code:

(declare-function ngit-autostash-finish-merge "ngit-autostash" (repo &optional save))
(require 'ngit-command-paths)
(require 'ngit-switch)

(declare-function ngit-submodule-modules "ngit-submodule-common" (repo &optional entries))
(declare-function ngit-submodule-by-path "ngit-submodule-common" (modules path))
(declare-function ngit-submodule-config "ngit-submodule-common" (repo name variable))
(defvar ngit-merge--restoring-local) ; ngit-index.el
(defvar ngit-submodule--parsed)
(defvar ngit-diff--inter-hunk-context)
(defvar ngit-patch--index-result)
(defvar ngit--invocation-directory)
(declare-function ngit-diff-context-defaults "ngit-diff" (repo))
(declare-function ngit--status-config "ngit-status" (repo))

(defun ngit--stash-parents (repo commit)
  (ngit-parse-commit-object repo commit)
  (mapcar (lambda (c) (aref c 0)) (aref commit 2)))

(defun ngit--stash-log-file (repo)
  (expand-file-name "logs/refs/stash" (ngit-repo-commondir repo)))

(defun ngit--stash-show-status (repo)
  "Show post-apply status, retaining do_apply_stash's child-error behavior."
  ;; Git's do_apply_stash ignores a failing `git status' child and continues
  ;; to drop the stash; catch only the newly validated status config here.
  (let ((valid t))
    (condition-case err
        (ngit--status-config repo)
      (ngit-fatal
       (setq valid nil)
       (ngit-native-write-stderr (concat (cadr err) "\n"))))
    (when valid (ngit-cmd-status repo nil))))

(defun ngit--stash-log (repo)
  "Return chronological reflog lines."
  (let ((file (ngit--stash-log-file repo)))
    (and (file-exists-p file) (split-string (ngit--read-file file) "\n" t))))

(defun ngit--stash-commit (repo tree parents message)
  (ngit-hex
   (ngit-write-object
    repo "commit"
    (ngit-i18n-commit-object
     repo (concat "tree " (ngit-hex tree) "\n"
                  (mapconcat (lambda (p) (concat "parent " p "\n")) parents "")
                  "author " (ngit-ident repo "AUTHOR") "\n"
                  "committer " (ngit-ident repo "COMMITTER") "\n\n" message)))))

(defun ngit--stash-covered-p (items path)
  (or (null items) (ngit--checkout-match-p items path)))

(defun ngit--stash-index-matches-p (entries item)
  "Check one pathspec without collecting its matching index entries."
  (let ((path (car item)))
    (if (and (vectorp path) (aref path 4)) t
     (if (not (cdr item))
        (or (and (string= path "") (> (length entries) 0))
            (ngit-index-lookup entries path) (ngit-index-dir-p entries (concat path "/")))
      (let ((ngit--rv-paths (list item)) (i 0) (found nil))
        (while (and (not found) (< i (length entries)))
          (setq found (eq (ngit-command-path-class (list item) (aref (aref entries i) 0) nil) 'full)
                i (1+ i)))
        found)))))

(defun ngit--stash-tree (repo index entries changes)
  "Write ENTRIES, reusing INDEX's cache tree except at CHANGES."
  (let ((root (or (ngit-ct-root index) (ngit-ct-new))))
    (dolist (c changes) (ngit-ct-invalidate root (aref c 0)))
    (ngit-ct-update repo root entries)))

(defun ngit--stash-select (repo args)
  "Return (OID REFLOG-INDEX DISPLAY), accepting stash selectors or commits."
  (when (cdr args) (ngit--die-with 1 "Too many revisions specified:%s" (mapconcat #'identity args " ")))
  (let* ((arg (or (car args) "stash@{0}"))
         (n (cond ((member arg '("stash" "refs/stash")) 0)
                  ((string-match "\\`[0-9]+\\'" arg) (string-to-number arg))
                  ((string-match "\\`\\(?:refs/\\)?stash@{\\([0-9]+\\)}\\'" arg)
                   (string-to-number (match-string 1 arg)))))
         (logs (and n (reverse (ngit--stash-log repo))))
         (line (and n (< n (length logs)) (nth n logs)))
         (hex (if n
                  (if line (substring line (1+ ngit-hash-hex) (+ 1 (* 2 ngit-hash-hex)))
                    (if (null logs) (ngit--die-with 1 "No stash entries found.")
                      (ngit--die "fatal: log for '%s' only has %d entries"
                                 (if (string-prefix-p "stash@{" arg) "stash" "refs/stash")
                                 (length logs))))
                (or (ngit-rev-try repo arg)
                    (ngit--die-with 1 "error: %s is not a valid reference"
                                    (if (equal arg "") "refs/stash@{}" arg))))))
    ;; A path lookup leaves the object type to be determined by commit
    ;; parsing. Plain object names can already identify a noncommit.
    (ngit--stash-check-shape repo hex arg (not (ngit-rev--colon arg)))
    (list hex n (if (and n (or (null args) (string-match "\\`[0-9]+\\'" arg)))
                    (format "refs/stash@{%d}" n) arg))))

(defun ngit--stash-check-shape (repo hex display &optional report-type)
  "Require HEX to be a stash-like commit, printing DISPLAY on failure."
  (let* ((peeled (and (ngit-object-exists-p repo (ngit-unhex hex))
                      (ngit-peel repo hex nil)))
         (type (and peeled (car (ngit-read-object repo (ngit-unhex peeled)))))
         (parents (and (eq type 'commit)
                       (ngit--stash-parents repo (ngit-commit peeled)))))
    (when (and report-type type (not (eq type 'commit)))
      (ngit-native-write-stderr
       (format "error: object %s is a %s, not a commit\n" peeled type)))
    (unless (cadr parents)
      (ngit--die "fatal: '%s' is not a stash-like commit" display))))

(defun ngit--stash-store (repo args)
  (let (message quiet revs)
    (while args
      (setq args (ngit--short-options args nil "q" "m" nil t))
      (let ((arg (pop args)))
        (cond
         ((equal arg "--") (setq revs (append (reverse args) revs) args nil))
         ((equal arg "-h")
          (princ (concat "usage: git stash store [(-m | --message) <message>] [-q | --quiet] <commit>\n\n"
                         "    -q, --[no-]quiet      be quiet\n"
                         "    -m, --[no-]message <message>\n"
                         "                          stash message\n\n"))
          (ngit--die-with 129 ""))
         ((member arg '("-q" "--quiet")) (setq quiet t))
         ((equal arg "--no-quiet") (setq quiet nil))
         ((member arg '("-m" "--message"))
          (unless args
            (ngit--die-with 129 "error: %s requires a value"
                            (if (equal arg "-m") "switch `m'" "option `message'")))
          (setq message (pop args)))
         ((string-prefix-p "--message=" arg) (setq message (substring arg 10)))
         ((equal arg "--no-message") (setq message nil))
         (t (push arg revs)))))
    (unless (and revs (null (cdr revs)))
      (ngit--die-with 1 "\"git stash store\" requires one <commit> argument"))
    (let* ((rev (car revs))
           (hex (condition-case nil (ngit-rev-parse repo rev)
                  (ngit-rev-unknown-name nil))))
      (if (null hex)
          (if quiet 1 (ngit--die-with 1 "Cannot update refs/stash with %s" rev))
        (ngit--stash-check-shape repo hex hex t)
        (let ((old (ngit-resolve-ref repo "refs/stash")))
          (unless (equal old hex)
            (ngit--write-ref repo "refs/stash" hex old
                             (or message "Created via \"git stash store\".") t)))
        0))))

(defun ngit--stash-refresh (repo &optional module-paths saving)
  (let* ((index (ngit-read-index repo)) (entries (aref index 0))
         (checked (make-hash-table :test 'eql)))
    (when (aref index 9)
      (dolist (path (delete-dups (mapcar (lambda (entry) (aref entry 0)) (aref index 9))))
        (unless (nth 2 saving) (ngit--emit path ": needs merge\n")))
      (unless saving (ngit--die-with 1 "error: could not write index"))
      ;; `stash create' fails in write-tree instead, naming each stage.
      ;; SAVING is (STATUS SUFFIX REPORTED) for the failure; rebase has
      ;; already REPORTED the paths that need a merge.
      (ngit--flush)
      (dolist (entry (aref index 9))
        (ngit-native-write-stderr
         (concat (aref entry 0) ": unmerged (" (ngit-hex (aref entry 1)) ")\n")))
      (ngit--die-with (car saving) "Cannot save the current index state%s" (cadr saving)))
    (let ((i 0))
      (while (< i (length entries))
        (when (and module-paths (= (aref (aref entries i) 2) ngit-mode-gitlink))
          (push (aref (aref entries i) 0) (car module-paths)))
        (setq i (1+ i))))
    (ngit--reset-refresh repo index entries checked t)
    (when (and (not saving) (file-exists-p (concat (ngit-index-file repo) ".lock")))
      (ngit--die-with 1 "error: could not write index"))
    (ngit-write-index repo index entries (ngit-ct-root index) checked)
    (ngit-read-index repo)))

(defun ngit--stash-restore-paths (repo tree names)
  "Force TREE onto changed NAMES, leaving all other entries alone."
  (let* ((index (ngit-read-index repo)) (old (aref index 0))
         (root (or (ngit-ct-root index) (ngit-ct-new)))
         (dropped (make-hash-table :test 'equal))
         (targets nil) (removed nil) (fresh nil)
         (checked (make-hash-table :test 'eql))
         (ngit--checkout-attr-direction 'index-first)
         (ngit--checkout-attr-cache (make-hash-table :test 'equal))
         (lock (ngit-repo-lock repo (ngit-index-file repo))))
    (unwind-protect
        (progn
          (dolist (path (delete-dups names))
            (let ((target (ngit--literal-entry repo tree path))
                  (current (ngit-index-lookup old path)))
              (puthash path t dropped)
              (ngit-ct-invalidate root path)
              (when current (push current removed))
              (when (and target (/= (car target) ngit-mode-tree))
                (push (ngit--switch-entry path (car target) (cdr target) current) targets))))
          (setq targets (sort targets #'ngit--entry-less))
          (aset index 0 (ngit-index-overlay old targets dropped))
          (aset repo 7 nil)
          (dolist (e removed)
            (unless (= (aref e 2) ngit-mode-gitlink)
              (ngit--unlink-entry repo e)))
          (dolist (e targets) (push (ngit-checkout-entry repo e t) fresh))
          (let ((entries (ngit-index-overlay old (nreverse fresh) dropped)))
            (aset index 0 entries)
            (ngit--reset-refresh repo index entries checked t)
            (ngit-commit-lock lock (ngit-index-bytes repo index entries root checked))
            (setq lock nil)
            (aset repo 6 nil)))
      (when lock (ngit-unlock lock)))))

(defun ngit--stash-binary-p (repo path data)
  "Honor userdiff's binary tristate for stash_staged's internal diff."
  (let* ((diff (cdr (assoc "diff" (ngit-attrs repo path '("diff")))))
         ;; Unknown attributes fall back to default; configured subsections
         ;; and built-in drivers retain their own automatic binary setting.
         (driver (if (and (stringp diff)
                          (or (member diff '("ada" "bash" "bibtex" "cpp" "csharp" "css"
                                             "dts" "elixir" "fortran" "fountain" "golang"
                                             "html" "java" "kotlin" "markdown" "matlab"
                                             "objc" "pascal" "perl" "php" "python"
                                             "ruby" "rust" "scheme" "tex" "default"))
                              (seq-some
                               (lambda (e)
                                 (let ((prefix (concat "diff." diff ".")))
                                   (and (string-prefix-p prefix (car e))
                                        (not (string-search "." (car e) (length prefix))))))
                               (ngit-config-entries repo))))
                     diff "default"))
         (key (concat "diff." driver ".binary"))
         (binary (unless (memq diff '(set unset)) (ngit-config-get repo key))))
    (cond ((eq diff 'unset) t)
          ((eq diff 'set) nil)
          ((and binary (not (and (stringp binary) (string= (downcase binary) "auto"))))
           (ngit--config-boolean-value binary key))
          (t (and (string-match-p "\0" (substring data 0 (min 8000 (length data)))) t)))))

(defun ngit--stash-patch (repo changes context)
  "Build the binary patch for CHANGES."
  (require 'ngit-binary-patch)
  (let ((ngit--out nil)
        (binary-function (symbol-function 'ngit--binary-p))
        (ngit-diff--binary-patch-function
         (lambda (old new) (ngit-binary-patch-emit old new 1))))
    (unwind-protect
        (progn
          (fset 'ngit--binary-p #'ngit--stash-binary-p)
          (dolist (c changes) (ngit--emit-patch repo c context)))
      (fset 'ngit--binary-p binary-function))
    (apply #'concat (nreverse ngit--out))))

(defun ngit--stash-reverse-patch (repo changes context indexed quiet)
  "Reverse the saved CHANGES through apply."
  (require 'ngit-patch)
  (let ((data (ngit--stash-patch repo changes context)))
    (condition-case err
        (ngit-cmd-apply repo (if indexed '("--index" "-R") '("-R")) data)
      (error
       (let ((message (if (eq (car err) 'ngit-fatal) (cadr err)
                        (error-message-string err))))
         (unless (equal message "")
           (ngit-native-write-stderr (concat message "\n"))))
       (ngit--die-with 1 (if (or indexed quiet) "" "Cannot remove worktree changes"))))))

(defun ngit--stash-remove-staged (repo base changes paths keep quiet)
  "Reverse the staged patch and reset the index unless KEEP is set."
  (ngit--stash-reverse-patch repo changes 1 nil quiet)
  (unless keep
    (ngit--reset-index repo base paths t)
    (unless paths (ngit--stash-reset-refs repo))))

(defun ngit--stash-gitlink-change-p (change)
  (and (memq (aref change 2) '(0 #o160000))
       (memq (aref change 4) '(0 #o160000))))

(defun ngit--stash-modules (repo entries)
  "Read .gitmodules from the work tree, the index, then HEAD."
  (require 'ngit-submodule-common)
  (ngit-submodule-modules repo entries))

(defun ngit--stash-submodule-change-p (repo change modules)
  "Apply the per-module override to stash's initial ignore-all setting."
  (let* ((module (ngit-submodule-by-path modules (aref change 0)))
         (configured (and module (ngit-submodule-config
                                  repo (plist-get module :name) "ignore")))
         (ignore (or configured (plist-get module :ignore) "all"))
         (flags (aref change 6)))
    (unless (member ignore '("all" "dirty" "untracked" "none"))
      (ngit--die "fatal: bad --ignore-submodules argument: %s" ignore))
    (and (not (string= ignore "all"))
         (or (not (equal (aref change 3) (aref change 5)))
             (and (string= ignore "none")
                  (or (memq 'modified flags) (memq 'untracked flags)))
             (and (string= ignore "untracked") (memq 'modified flags))))))

(defun ngit--stash-module-candidates (index paths items changes &optional staged)
  "Include clean gitlinks in diff-files order for ignore config validation."
  (if (and (null paths) (null staged)) changes
   (let ((out (copy-sequence changes)) (known (make-hash-table :test 'equal))
        (entries (aref index 0)) (raw (aref index 1)) (added nil))
    (dolist (c changes) (puthash (aref c 0) t known))
    (dolist (c staged)
      (let ((path (aref c 0)))
        (when (and (not (gethash path known)) (ngit--stash-covered-p items path))
          (puthash path t known)
          (push c out)
          (setq added t))))
    (dolist (path paths)
      (when (and (not (gethash path known)) (ngit--stash-covered-p items path))
        (let* ((e (ngit-index-lookup entries path)) (pos (aref e 4)))
          (unless (or (memq 'skip-worktree (aref e 5))
                      (and pos (/= 0 (logand (aref raw (+ pos 40 ngit-hash-raw)) #x80))))
            (push (ngit-change path ?M ngit-mode-gitlink (aref e 1)
                               ngit-mode-gitlink (aref e 1)) out)
            (setq added t)))))
    (if added (sort out (lambda (a b) (string< (aref a 0) (aref b 0)))) out))))

(defun ngit--stash-add (repo paths options)
  "Add PATHS with OPTIONS, as Git's child of stash push does.
Return nil when it fails: the stash is then kept and so are the changes."
  (let* ((arguments (mapcar (lambda (path) (ngit-command-path-origin repo path)) paths))
         (top (file-name-as-directory (ngit-repo-toplevel repo)))
         (default-directory top)
         (ngit--invocation-directory top))
    (aset repo 7 nil)
    (ngit--flush)
    (condition-case err
        (eq 0 (ngit-cmd-add repo (append options '("--") arguments)))
      (ngit-fatal
       (ngit--flush)
       (ngit-native-write-stderr (concat (cadr err) "\n"))
       nil))))

(defun ngit--stash-misses (repo paths items entries)
  "Return error lines for the PATHS, compiled as ITEMS, that miss ENTRIES, or nil."
  (let ((remaining items) (misses nil) (hit nil) (lines nil))
    (dolist (p paths)
      (let ((item (pop remaining)))
        (cond ((and (vectorp (car item)) (aref (car item) 4)) (push (cons p t) misses))
              ((ngit--stash-index-matches-p entries item) (setq hit t))
              (t (push (cons p nil) misses)))))
    ;; An exclusion-only list has an implicit positive item left over.
    (when (and remaining (ngit--stash-index-matches-p entries (car remaining))) (setq hit t))
    (dolist (miss misses)
      (unless (and hit (cdr miss))
        (push (format "error: pathspec '%s' did not match any file(s) known to git\n"
                      (ngit-command-path-origin repo (car miss)))
              lines)))
    (and lines (apply #'concat lines))))

(autoload 'ngit-update-index--blob "ngit-update-index")
(autoload 'ngit-worktree-leading-symlink-p "ngit-worktree-shape")
(autoload 'ngit-worktree-expose-directories "ngit-worktree-shape")
(autoload 'ngit-worktree-check-stash-path "ngit-worktree-shape")
(autoload 'ngit-worktree-report-stash-collisions "ngit-worktree-shape")
(autoload 'ngit-cmd-clean "ngit-clean")

(defun ngit--stash-save-blob (repo path st quiet message &optional index entry mode)
  "Index PATH as the stash update-index child would."
  (condition-case err
      (if entry
          (ngit-update-index--blob repo index entry path st mode)
        (ngit-write-object repo "blob" (ngit-wt-content repo path st 'write)))
    (ngit-fatal
     (ngit--die-with 1 "%s%s" (cadr err) (if quiet "" (concat "\n" message))))))

(defun ngit--stash-push (repo args &optional option-command create)
  ;; Stash judges submodule changes itself (`ngit--stash-submodule-change-p').
  ;; Keep the general comparison from reading the ignore settings too.
  (let ((ngit-submodule-ignore-argument "none"))
    ;; Patch mode holds temporary files: a signal has to unwind it.
    (if (let ((rest args) found)
          (while (and rest (not (equal (car rest) "--")))
            (when (string-match-p "\\`\\(--patch\\'\\|-[kuaSq]*p\\)" (car rest))
              (setq found t))
            (setq rest (cdr rest)))
          found)
        (progn
          (require 'ngit-patch-mode)
          (ngit-patch-mode-interruptible
           (lambda () (ngit--stash-push-1 repo args option-command create))))
      (ngit--stash-push-1 repo args option-command create))))

(defun ngit--stash-push-1 (repo args option-command create)
  (setq option-command (or option-command "stash push"))
  (when (and (not create) (equal args '("-h"))) (ngit--option-help option-command))
  (let ((message (and create (mapconcat #'identity args " ")))
        (keep nil) (untracked nil) (quiet nil) (paths nil)
        (all nil) (staged-only nil) (status 0)
        (patch nil) (no-keep nil) (patch-tree nil) (patch-changes nil))
    (when create (setq args nil))
    (while args
               (setq args (ngit--short-options args option-command "kuaSqp" "m" nil))
      (let ((a (pop args)))
        (cond ((equal a "--")
               (setq paths (nconc (reverse args) (cons a paths)) args nil))
              ((ngit--end-of-options-p a)
               (setq paths (nconc (reverse args) paths) args nil))
              ((member a '("-m" "--message"))
               (setq message (or (pop args) (ngit--option-missing option-command a))))
              ((string-prefix-p "--message=" a) (setq message (substring a 10)))
              ((member a '("-k" "--keep-index")) (setq keep t no-keep nil))
              ((string= a "--no-keep-index") (setq keep nil no-keep t))
              ((member a '("-p" "--patch")) (setq patch t))
              ((string= a "--no-patch") (setq patch nil))
              ((member a '("-a" "--all")) (setq all t untracked t))
              ((member a '("-S" "--staged")) (setq staged-only t))
              ((member a '("-u" "--include-untracked")) (setq untracked t all nil))
              ((member a '("-q" "--quiet")) (setq quiet t))
              ((string= a "--pathspec-from-file")
               (unless args (ngit--option-missing option-command a))
               (ngit--die-with 129 "error: stash option '%s' is not supported" a))
              ((string-prefix-p "-" a)
               (or (ngit--option-error option-command a "error: unknown option '%s'"
                                       (string-remove-prefix "--" (string-remove-prefix "-" a)))
                   (ngit--die-with 129 "error: stash option '%s' is not supported" a)))
              (t (push a paths)))))
    (setq paths (nreverse paths))
    ;; The words after `save' are the message, not paths.
    (when (equal option-command "stash save")
      (when paths (setq message (mapconcat #'identity paths " ") paths nil)))
    (cond ((equal (car paths) "--") (pop paths))
          ((and paths (equal option-command "stash"))
           (ngit--die "fatal: subcommand wasn't specified; 'push' can't be assumed due to unexpected token '%s'"
                      (car paths))))
    (when patch
      (when untracked
        (ngit--die-with 1 "Can't use --patch and --include-untracked or --all at the same time"))
      ;; git's patch mode takes no notice of --staged.
      (setq staged-only nil keep nil))
    (when (and staged-only untracked)
      (ngit--die-with 1 "Can't use --staged and --include-untracked or --all at the same time"))
    (when (member "" paths)
      (ngit--die "fatal: empty string is not a valid pathspec. please use . instead if you meant to match all paths"))
    (let* ((head (or (ngit-resolve-ref repo "HEAD")
                     (ngit--die-with 1 "You do not have the initial commit yet")))
           (base (ngit--switch-tree repo head))
           (items (ngit-command-path-items repo paths))
           (selectors (mapcar #'car items))
           (ngit--untracked-pathspecs (and (ngit-pathspec-attr-p selectors) selectors))
           (module-paths (list nil))
           (index (ngit--stash-refresh repo module-paths (and create (list 1 ""))))
           (old (aref index 0))
           (visible nil)
           (staged (ngit-diff-tree-index repo base))
           (wt (unless staged-only (seq-filter (lambda (c) (ngit--stash-covered-p items (aref c 0)))
                           (ngit-wt-changes repo nil t))))
           (staged-wt (and staged-only
                           (seq-filter (lambda (c) (ngit--stash-covered-p items (aref c 0)))
                                       (ngit-wt-changes repo t))))
           (ngit--no-excludes all)
           (_ (when (and paths untracked)
                (ngit-pathspec-directory-warning
                 repo (ngit-pathspec-items repo paths) t)))
           (unames (and untracked
                        (let ((tracked (ngit--tracked-set old)))
                          (when (seq-some (lambda (c) (= (aref c 4) 0)) wt)
                            (ngit-worktree-expose-directories repo tracked wt))
                          (seq-filter (lambda (p) (ngit--stash-covered-p items p))
                                      (car (ngit-add-untracked repo '("") tracked)))))))
      (when (and paths (not untracked))
        (let ((misses (ngit--stash-misses repo paths items old)))
          (when misses
            (ngit--die-with 1 "%sDid you forget to 'git add'?" misses))))
      ;; Git checks staged changes first, then diff-files (including clean
      ;; gitlinks).  Both quick diffs stop at the first visible change.
      (let* ((modules 'unread)
             (settings (lambda ()
                         (when (eq modules 'unread)
                           (setq modules (ngit--stash-modules repo old)))
                         modules))
             (changed (lambda (c)
                        (or (not (ngit--stash-gitlink-change-p c))
                            (ngit--stash-submodule-change-p repo c (funcall settings)))))
             (work (if staged-only staged-wt wt))
             (candidates nil))
        (setq visible
              (seq-some (lambda (c) (and (ngit--stash-covered-p items (aref c 0))
                                        (funcall changed c))) staged))
        (unless visible
          (setq candidates (ngit--stash-module-candidates index (car module-paths) items work)
                visible (seq-some changed candidates)))
        (when (and staged-only (null staged) visible)
          (ngit--die-with 1 (if quiet "" "No staged changes")))
        (when (or unames visible)
          (if staged-only
              ;; stash_staged's diff-tree child has its own submodule cache
              ;; and no pathspec, so it can emit a second parse warning.
              (when (seq-some #'ngit--stash-gitlink-change-p staged)
                (condition-case err
                    (let ((child-modules
                           ;; A separate process in Git, so it warns again.
                           (progn (require 'ngit-submodule-common)
                                  (let ((ngit-submodule--parsed
                                         (make-hash-table :test 'equal)))
                                    (ngit--stash-modules repo old)))))
                      (dolist (c staged)
                        (when (ngit--stash-gitlink-change-p c)
                          (ngit--stash-submodule-change-p repo c child-modules))))
                  (ngit-fatal
                   (ngit-native-write-stderr (concat (cadr err) "\n"))
                   (ngit--die-with 1 (if quiet "" "Cannot save the current staged state")))))
            ;; Saving the worktree runs a non-quick diff after the initial
            ;; check, validating even clean gitlinks later in path order.
            (let ((links (seq-filter #'ngit--stash-gitlink-change-p staged)))
              (when (or (car module-paths) links)
                (dolist (c (or candidates
                               (ngit--stash-module-candidates
                                index (car module-paths) items work links)))
                  (when (ngit--stash-gitlink-change-p c) (funcall changed c))))))))
      (if (not (or unames visible))
          (unless (or create quiet) (ngit--emit "No local changes to save\n"))
        (let* ((ref (ngit-read-ref repo "HEAD"))
               (branch (if (and ref (string-prefix-p "ref: refs/heads/" ref))
                           (substring ref 16) "(no branch)"))
               (label (concat branch ": " (ngit-abbrev repo head) " " (ngit--subject-of repo head)))
               (iroot (or (ngit-ct-root index) (ngit-ct-new)))
               (itree (ngit-ct-update repo iroot old))
               (icommit (ngit--stash-commit repo itree (list head) (concat "index on " label "\n")))
               (ucommit nil) (targets nil) (dropped (make-hash-table :test 'equal))
               (names nil) (keep-names nil) (work-changes nil) (reverse-changes nil)
               (ordered (and (not staged-only)
                             (ngit-command-path-ordered
                              items (delete-dups (mapcar (lambda (e) (aref e 0)) old)))))
               (ordered-new (and ordered (ngit-command-path-ordered items unames))))
          ;; Prime the real cache tree before deriving the work-tree index.
          (ngit-write-index repo index old iroot)
          (setq index (ngit-read-index repo) old (aref index 0))
          (when untracked
            (let ((entries nil))
              (ngit-wt-setup (ngit-repo-toplevel repo))
              (dolist (p unames)
                (if (string-suffix-p "/" p)
                    ;; A nested repository cannot be saved.
                    (ngit-native-write-stderr
                     (concat "Ignoring path " (decode-coding-string p 'utf-8) "\n"))
                  (let* ((st (ngit-wt-lstat p))
                         (mode (ngit-wt-mode st))
                         (bin (ngit--stash-save-blob repo p st quiet "Cannot save the untracked files")))
                    (push (ngit--switch-entry p mode bin nil) entries))))
              (setq ucommit
                    (ngit--stash-commit repo (ngit-ct-update repo (ngit-ct-new) (vconcat (nreverse entries)))
                                        nil (concat "untracked files on " label "\n")))))
          (when patch
            (require 'ngit-patch-mode)
            (let ((chosen (ngit-patch-mode-stash repo head base paths)))
              (unless chosen
                (ngit--die-with 1 (if quiet "" "No changes selected")))
              (setq patch-tree (car chosen) patch-changes (cdr chosen)
                    wt nil staged nil)))
          (dolist (c wt)
            (puthash (aref c 0) c dropped)
            (push (aref c 0) names))
          (dolist (c staged)
            (when (ngit--stash-covered-p items (aref c 0))
              (push (aref c 0) names)
              (unless (or staged-only (gethash (aref c 0) dropped))
                (puthash (aref c 0) c dropped))))
          (unless staged-only
            (ngit-wt-setup (ngit-repo-toplevel repo))
            (dolist (path (sort (delete-dups (copy-sequence names)) #'string<))
              (let* ((c (gethash path dropped))
                     (mode (aref c 4))
                     (bin (aref c 5))
                     (entry (ngit-index-lookup old path))
                     (base-entry (and (= mode 0) (ngit--literal-entry repo base path)))
                     (base-file (and base-entry (/= (car base-entry) ngit-mode-tree)))
                     (leading-clear (or (/= mode 0) (ngit--checkout-leading-clear-p path)))
                     (st (and (/= mode ngit-mode-gitlink) leading-clear
                              (ngit-wt-lstat path))))
                (when (and base-file (not leading-clear) (ngit-worktree-leading-symlink-p path))
                  (ngit--die-with 1
                                  "error: '%s' is beyond a symbolic link\nfatal: Unable to process path %s%s"
                                  path path (if quiet "" "\nCannot save the current worktree state")))
                (push c work-changes)
                (when (and st entry (= (ngit-wt-mode st) ngit-mode-tree))
                  (setq mode (aref entry 2) bin (aref entry 1) st nil))
                ;; Git does not record where a submodule's HEAD has moved.
                (when (and entry (= mode ngit-mode-gitlink)
                           (= (aref entry 2) ngit-mode-gitlink))
                  (setq bin (aref entry 1)))
                (when (and entry (= mode 0) (not base-file))
                  (setq mode (aref entry 2) bin (aref entry 1)))
                ;; The worktree diff is against HEAD, even for a staged removal.
                (when (and st (= mode 0))
                  (let ((type (logand (aref st 0) ngit-s-ifmt)))
                    (when (memq type (list ngit-s-ifreg ngit-s-iflnk))
                      (setq mode (if (or (= type ngit-s-iflnk)
                                         (ngit-config-bool repo "core.filemode" t))
                                     (ngit-wt-mode st) #o100644)))))
                (when (and st (/= mode 0))
                  (unless entry (ngit-worktree-check-stash-path old path quiet nil))
                  (setq bin (ngit--stash-save-blob repo path st quiet "Cannot save the current worktree state"
                                                  index entry mode)))
                (when bin
                  (push (ngit--switch-entry path mode bin nil) targets)))))
          (let* ((entries (ngit-index-overlay old targets dropped))
                 (tree (or patch-tree
                           (ngit--stash-tree repo index entries work-changes)))
                 (msg (if (and message (not (string= message "")))
                          (concat "On " branch ": " (encode-coding-string message 'utf-8))
                        (concat "WIP on " label)))
                 (hex (ngit--stash-commit repo tree (append (list head icommit) (and ucommit (list ucommit))) msg))
                 (log (ngit--stash-log-file repo)))
            (when create
              (ngit--emit hex "\n")
              (throw 'ngit-stash-created 0))
            ;; refs/stash is always logged, even with logAllRefUpdates=false.
            (ngit-repo-make-directory repo (file-name-directory log))
            (unless (file-exists-p log) (ngit-write-file log ""))
            (condition-case err
                (ngit--write-ref repo "refs/stash" hex (ngit-resolve-ref repo "refs/stash") msg t)
              (ngit-fatal
               (ngit--die-with 1 "error: cannot lock ref 'refs/stash': %s%s"
                               (string-remove-prefix "fatal: " (cadr err))
                               (if quiet "" "\nCannot save the current status"))))
            (unless quiet (ngit--emit "Saved working directory and index state " (decode-coding-string msg 'utf-8) "\n"))
            ;; Git adds the pathspecs before it removes anything.
            (when (and paths (not staged-only) (not patch))
              (when keep (setq keep-names names))
              (unless (ngit--stash-add repo paths
                                       (cond (all '("--force")) ((not untracked) '("-u"))))
                (ngit--die-with 1 ""))
              (let ((changed (make-hash-table :test 'equal)))
                (dolist (c (ngit-diff-tree-index repo base))
                  (when (ngit--stash-covered-p items (aref c 0))
                    (push c reverse-changes)
                    (puthash (aref c 0) t changed)))
                (setq names (seq-filter (lambda (path) (gethash path changed)) names))
                (when (= (hash-table-count changed) 0)
                  (ngit--die-with 1 "error: No valid patches in input (allow with \"--allow-empty\")"))))
            (when ordered-new
              (setq unames (seq-filter (lambda (p) (or (string-suffix-p "/" p)
                                                       (gethash p ordered-new)))
                                       unames)))
            (when untracked
              (cond
               ((null paths)
                (unless (= 0 (ngit-cmd-clean repo (append '("--force" "-q" "-d" ":/")
                                                         (and all '("-x")))))
                  (ngit--die-with 1 (if quiet "" "Cannot remove untracked files"))))
               (ordered
                (dolist (p unames)
                  (unless (string-suffix-p "/" p)
                    (ngit--unlink-entry repo (ngit--switch-entry p #o100644 nil nil)))))))
            ;; Git adds in one pass over the index, but takes back what plain
            ;; matching selects: see `ngit-pathspec-select'.
            (when (and paths ordered)
              (let ((apart (seq-filter
                            (lambda (c) (not (eq (and (gethash (aref c 0) ordered) t)
                                                 (and (ngit--stash-covered-p items (aref c 0)) t))))
                            (ngit-wt-changes repo t))))
                (when apart
                  (let ((errors nil))
                    (dolist (c apart)
                      (let ((path (aref c 0)))
                        (when (ngit--stash-covered-p items path)
                          (if (seq-some (lambda (s) (string= (aref s 0) path)) staged)
                              (push (concat "error: " (decode-coding-string path 'utf-8)
                                            ": does not match index")
                                    errors)
                            (setq names (delete path names))))))
                    ;; Git applies the patch in reverse, the last path first.
                    (when errors
                      (ngit--flush)
                      (unless quiet
                        (setq errors (append errors '("Cannot remove worktree changes"))))
                      (ngit--die-with 1 "%s" (mapconcat #'identity errors "\n")))))))
            (cond
             (patch
              ;; Only the chosen changes leave the work tree; the index
              ;; stays unless --no-keep-index says otherwise.
              (ngit--stash-reverse-patch repo patch-changes 1 nil quiet)
              (when no-keep
                (require 'ngit-reset)
                (ngit-cmd-reset repo (append '("-q") (and paths (cons "--" paths))))))
             (staged-only
                (ngit--stash-remove-staged repo base staged paths keep quiet))
             (t
            (if paths
                (let ((nested (mapcar (lambda (p) (substring p 0 -1))
                                      (seq-filter (lambda (p) (string-suffix-p "/" p)) unames))))
                  (if ordered
                      (ngit--stash-restore-paths
                       repo base (append names nested
                                         (seq-remove (lambda (p) (string-suffix-p "/" p)) unames)))
                    (ngit--stash-reverse-patch repo (nreverse reverse-changes)
                                               (car (ngit-diff-context-defaults repo)) t quiet))
                  ;; The add above recorded them; their directories stay.
                  (when ordered
                    (dolist (p nested)
                      (ngit-native-write-stderr
                       (format "warning: unable to rmdir '%s': Directory not empty\n"
                               (decode-coding-string p 'utf-8))))))
              (if (and ref (string-prefix-p "ref: " ref))
                  (ngit-cmd-reset repo '("--hard" "-q"))
                (ngit--reset-hard repo base "HEAD")
                (ngit--write-ref repo "ORIG_HEAD" head (ngit-resolve-ref repo "ORIG_HEAD") nil)))))
            (when (and keep (not staged-only) (not (equal itree (ngit-unhex ngit-hash-empty-tree))))
              (if paths
                  ;; Git checks the saved index out, which lacks untracked paths.
                  (let ((misses (and untracked (ngit--stash-misses repo paths items old))))
                    (if (null misses)
                        (progn
                          ;; The saved index is read by plain matching, and
                          ;; written out in one pass.
                          (ngit--stash-restore-paths
                           repo itree (if ordered (seq-filter (lambda (p) (gethash p ordered)) keep-names)
                                        keep-names))
                          (when ordered
                            (let ((rest (seq-remove (lambda (p) (gethash p ordered)) keep-names)))
                              (when rest
                                (require 'ngit-restore)
                                (ngit-cmd-restore
                                 repo (append (list "--staged" "--source" icommit "--")
                                              (mapcar (lambda (p)
                                                        (concat ":(top,literal)"
                                                                (decode-coding-string p 'utf-8)))
                                                      rest)))))))
                      (ngit--flush)
                      (ngit-native-write-stderr misses)
                      (setq status 1)))
                (ngit--reset-hard repo itree head)))))))
    status))

(defun ngit--stash-ref-lock (repo &optional revision)
  "Lock refs/stash, reporting the nonfatal ref error used by stash."
  (condition-case err
      (ngit-repo-lock repo (ngit--ref-file repo "refs/stash"))
    (ngit-fatal
     (let ((message (cadr err)))
       (ngit--die-with
        1 "%s%s"
        (concat "error: cannot lock ref 'refs/stash': "
                (if (string-prefix-p "fatal: " message) (substring message 7) message))
        (if revision (concat "\nerror: " revision ": Could not drop stash entry") ""))))))

(defun ngit--stash-drop (repo selected quiet)
  (let* ((n (nth 1 selected)) (hex (car selected)))
    (unless n (ngit--die-with 1 "error: '%s' is not a stash reference" (nth 2 selected)))
    (let ((ref-lock (ngit--stash-ref-lock repo (nth 2 selected))))
      (unwind-protect
          (let* ((lines (ngit--stash-log repo)) (i 0) (out nil)
                 (remove (- (length lines) 1 n)) (prev ngit-hash-null)
                 (selected-line (nth remove lines)))
            (unless (and (>= remove 0) selected-line (string= (substring selected-line (1+ ngit-hash-hex)
                                        (+ 1 (* 2 ngit-hash-hex)))
                             hex))
              (ngit--die-with 1 "error: stash reflog changed while dropping entry"))
            (dolist (line lines)
              (unless (= i remove)
                (push (concat prev (substring line ngit-hash-hex) "\n") out)
                (setq prev (substring line (1+ ngit-hash-hex) (+ 1 (* 2 ngit-hash-hex)))))
              (setq i (1+ i)))
            (let ((lock (ngit-repo-lock repo (ngit--stash-log-file repo))))
              (ngit-commit-lock lock (apply #'concat (nreverse out))))
            (if out
                (ngit-commit-lock ref-lock (concat prev "\n"))
              (ngit-unlock ref-lock))
            (setq ref-lock nil)
            (aset repo 4 nil)
            (unless quiet (ngit--emit "Dropped " (nth 2 selected) " (" hex ")\n"))
            ;; reflog_delete finishes before do_clear_stash starts its
            ;; reference transaction, including when that hook rejects it.
            (unless out (ngit--stash-clear repo)))
        (when ref-lock (ngit-unlock ref-lock))))
    0))

(defun ngit--stash-clear (repo)
  (let ((hex (ngit-resolve-ref repo "refs/stash")))
    (when hex
      (let ((lock (ngit--stash-ref-lock repo)))
        (unwind-protect (ngit--delete-ref repo "refs/stash" lock hex)
          (ngit-unlock lock)))))
  0)

(defun ngit--stash-reset-refs (repo)
  "Update the references touched by stash's internal mixed reset."
  (condition-case err
      (let* ((head (ngit-resolve-ref repo "HEAD"))
             (orig (ngit-resolve-ref repo "ORIG_HEAD"))
             (action (getenv "GIT_REFLOG_ACTION")))
        (ngit--write-ref repo "ORIG_HEAD" head orig
                         (unless (equal head orig)
                           (concat (or action "reset") ": updating ORIG_HEAD")))
        (ngit-update-head repo head head (ngit-ident repo "COMMITTER")
                          (if action (concat action ": updating HEAD")
                            "reset: moving to HEAD"))
        (ngit-commit-clear-merge-state repo)
        (ngit-ref-delete-state repo "AUTO_MERGE")
        (when (file-exists-p (expand-file-name "MERGE_AUTOSTASH" (ngit-repo-gitdir repo)))
          (require 'ngit-autostash)
          (ngit-autostash-finish-merge repo t)))
    (ngit-fatal
     ;; git-stash ignores the child reset's status and continues applying.
     (if (equal (cadr err) "fatal: ref updates aborted by hook")
         (ngit-native-write-stderr (concat (cadr err) "\n"))
       (signal (car err) (cdr err))))))

(defun ngit--stash-merge (repo base theirs index)
  "Return (MERGED-ENTRIES CHANGES), or nil when a tree merge is needed."
  (catch 'stash-needs-merge
   (let* ((old (aref index 0)) (targets nil) (dropped (make-hash-table :test 'equal))
         (changes nil))
    (dolist (c (ngit-diff-trees repo base theirs))
      (let* ((path (aref c 0)) (ours (ngit-index-lookup old path))
             (om (if ours (aref ours 2) 0)) (ob (and ours (aref ours 1)))
             (bm (aref c 2)) (bb (aref c 3)) (tm (aref c 4)) (tb (aref c 5))
             (mode (cond ((= om tm) om) ((= om bm) tm) ((= tm bm) om)))
             (bin (cond ((equal ob tb) (cons t ob))
                        ((equal ob bb) (cons t tb))
                        ((equal tb bb) (cons t ob)))))
        (unless (and mode bin)
          (throw 'stash-needs-merge nil))
        (unless (or (and (= om bm) (equal ob bb))
                    (and (= om tm) (equal ob tb))
                    (and (= (logand bm #o170000) #o100000)
                         (= (logand om #o170000) #o100000)
                         (= (logand tm #o170000) #o100000)))
          (throw 'stash-needs-merge nil))
        (unless (and (= om mode) (equal ob (cdr bin)))
          (unless (or (= mode 0) (cdr bin))
            (throw 'stash-needs-merge nil))
          (setq c (copy-sequence c))
          (aset c 4 mode)
          (aset c 5 (cdr bin))
          (push c changes)
          (puthash path t dropped)
          (unless (= mode 0) (push (ngit--switch-entry path mode (cdr bin) ours) targets)))))
    ;; Independent additions can collide at a file/directory boundary even
    ;; though their literal names do not occur on both sides of the diff.
    (dolist (e targets)
      (let* ((path (aref e 0)) (prefix (concat path "/"))
             (i (ngit-index-find old prefix)) (start 0) (slash nil))
        (while (and (< i (length old)) (string-prefix-p prefix (aref (aref old i) 0)))
          (unless (gethash (aref (aref old i) 0) dropped)
            (throw 'stash-needs-merge nil))
          (setq i (1+ i)))
        (while (setq slash (ngit--byte-pos path ?/ start))
          (let ((ancestor (substring path 0 slash)))
            (when (and (ngit-index-lookup old ancestor) (not (gethash ancestor dropped)))
              (throw 'stash-needs-merge nil)))
          (setq start (1+ slash)))))
    (list (ngit-index-overlay old targets dropped) (nreverse changes)))))

(defun ngit--stash-overwrite-error (paths &optional untracked)
  (when paths
    (ngit-native-write-stderr
     (concat "error: Your local changes to the following files would be overwritten by merge:\n"
             (mapconcat (lambda (p) (concat "\t" p "\n")) (sort paths #'string<) "")
             "Please commit your changes or stash them before you merge.\n")))
  (when untracked
    (ngit-native-write-stderr
     (concat "error: The following untracked working tree files would be overwritten by merge:\n"
             (mapconcat (lambda (p) (concat "\t" p "\n")) (sort (delete-dups untracked) #'string<) "")
             "Please move or remove them before you merge.\n")))
  (when (or paths untracked) (ngit-native-write-stderr "Aborting\n")))

(defun ngit--stash-restore-untracked (repo entries)
  "Restore untracked ENTRIES without replacing existing files."
  (let ((failed nil))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (dolist (e entries)
      (if (or (not (ngit--checkout-leading-clear-p (aref e 0)))
              (ngit-wt-lstat (aref e 0)))
          (progn
            (ngit-native-write-stderr (concat (aref e 0) " already exists, no checkout\n"))
            (setq failed t))
        (ngit-checkout-entry repo e)))
    (when failed (ngit-native-write-stderr "error: could not restore untracked files from stash\n"))
    failed))

(defun ngit--stash-restore-index (repo base itree)
  "Return the entries after applying the saved index patch in memory."
  (require 'ngit-patch)
  (let ((changes (ngit-diff-trees repo base itree))
        (ngit-patch--index-result (list nil)))
    (condition-case err
        (progn
          (ngit-cmd-apply repo '("--cached" "--allow-empty")
                          (ngit--stash-patch repo changes 3))
          (car ngit-patch--index-result))
      (ngit-fatal
       (unless (equal (cadr err) "")
         (ngit-native-write-stderr (concat (cadr err) "\n")))
       (ngit-native-write-stderr "error: conflicts in index. Try without --index.\n")
       (throw 'stash-result 1)))))

(defun ngit--stash-sparse (repo base &rest trees)
  "Do what git's checkout of a restored stash does to a sparse checkout.
What the stash changed from BASE to TREES stays where it was restored."
  (when (ngit-config-bool repo "core.sparseCheckout" nil)
    (aset repo 6 nil)
    (apply #'ngit-sparse-restored repo base trees)))

(defun ngit--stash-apply-content (repo base itree theirs ours index restore-index quiet utree saved)
  "Apply a stash needing a tree merge, preserving its index policy."
  (require 'ngit-merge-tree)
  (let* ((old (aref index 0))
         (result nil) (untracked nil) (failed nil))
    (when utree
      (ngit--flatten-tree repo utree ""
                          (lambda (path mode bin)
                            (push (ngit--switch-entry path mode bin nil) untracked)))
      (setq untracked (nreverse untracked)))
    (let ((ngit-merge-ancestor-label "Stash base"))
      (setq result
            (condition-case err
                (ngit-merge-trees repo base ours theirs
                                  (if (equal base ours) "Version stash was based on" "Updated upstream")
                                  "Stashed changes")
              (ngit-merge-driver-failed
               (ngit-native-write-stderr
                (concat "error: failed to execute internal merge for " (cadr err) "\n"))
               (setq failed t)
               nil))))
    (condition-case err
        (unless failed
          (let ((staged (and saved (ngit-diff-tree-index repo ours))))
            (if staged
                (progn
                  (ngit-native-write-stderr
                   (format "error: Your local changes to the following files would be overwritten by merge:\n  %s\n"
                           (mapconcat (lambda (c) (aref c 0)) (ngit-detect-renames staged) " ")))
                  (setq failed t))
              (let ((ngit-merge--restoring-local t))
                (ngit-merge-apply repo result ours)))))
      (ngit-fatal
       (ngit-native-write-stderr (concat (cadr err) "\n"))
       (aset repo 6 nil)
       (aset repo 7 nil)
       (setq failed t)))
    (if (or failed (plist-get result :conflicted) (plist-get result :conflicts))
        (progn
          (ngit-rerere repo)
          (when restore-index (ngit-native-write-stderr "Index was not unstashed.\n"))
          ;; git's merge stops before writing what it could not finish.
          (ngit--stash-sparse repo base)
          (ngit--stash-restore-untracked repo untracked)
          (unless quiet (ngit--stash-show-status repo))
          1)
      ;; A clean merge stages every result; stash puts existing paths back
      ;; to the pre-merge index and retains only newly introduced entries.
      (let* ((current (ngit-read-index repo)) (entries (aref current 0))
             (final (or saved (and restore-index old)))
             (root (or (ngit-ct-root index) (ngit-ct-new)))
             (checked (make-hash-table :test 'eql)) (new nil) (i 0))
        (unless restore-index
          (while (< i (length entries))
            (let ((e (aref entries i)))
              (unless (ngit-index-lookup old (aref e 0))
                (let ((pos (aref e 4)))
                  (push (ngit-make-entry
                         (aref e 0) (aref e 1) (aref e 2)
                         (if pos (substring (aref current 1) pos (+ pos 40)) (aref e 6))
                         (aref e 5)) new))))
            (setq i (1+ i)))
          (setq new (nreverse new))
          (when new (ngit-worktree-report-stash-collisions old new))
          (setq final (ngit-index-overlay old new nil)))
        (dolist (c (ngit-diff-trees repo ours (plist-get result :tree)))
          (ngit-ct-invalidate root (aref c 0)))
        (when saved
          (dolist (c (ngit-diff-trees repo base itree))
            (ngit-ct-invalidate root (aref c 0)))
          (ngit-ct-update repo root final))
        (ngit--reset-refresh repo index final checked t)
        (ngit-write-index repo index final root checked))
      (ngit--stash-sparse repo base theirs itree)
      (when (equal base theirs) (ngit--emit "Already up to date.\n"))
      (setq failed (ngit--stash-restore-untracked repo untracked))
      (unless quiet (ngit--stash-show-status repo))
      (if failed 1 0))))

(defun ngit--stash-apply (repo selected restore-index quiet)
  (catch 'stash-result
   (let* ((hex (car selected)) (commit (ngit--commit-of repo hex))
         (parents (ngit--stash-parents repo commit))
         (base (ngit--switch-tree repo (car parents)))
         (itree (ngit--switch-tree repo (cadr parents)))
         (theirs (ngit--switch-tree repo hex))
         (utree (and (nth 2 parents) (ngit--switch-tree repo (nth 2 parents))))
         (index (ngit--stash-refresh repo)) (old (aref index 0))
         (root (or (ngit-ct-root index) (ngit-ct-new)))
         (ours (ngit-ct-update repo root old))
         ;; Literal-path disjointness cannot prove independence after a
         ;; deletion: an upstream file/directory rename can relocate additions.
         (merged (and (not (seq-some (lambda (c) (= (aref c 1) ?D))
                                    (ngit-diff-trees repo base ours)))
                      (ngit--stash-merge repo base theirs index)))
         (changes (cadr merged)) (bad nil) (collisions nil) (new-paths nil) (loose nil)
         (saved (and restore-index (not (equal base itree)) (not (equal ours itree))
                     (ngit--stash-restore-index repo base itree)))
         (untracked nil))
    (when saved
      (let ((head-tree (ngit--switch-tree repo (ngit-resolve-ref repo "HEAD"))))
        (ngit--stash-tree repo index saved (ngit-diff-trees repo base itree))
        (ngit--reset-index repo head-tree nil t)
        (ngit--stash-reset-refs repo)
        (unless (equal ours head-tree) (setq merged nil))))
    (when (or (not merged) (seq-some (lambda (c) (= (aref c 4) 0)) changes))
      (throw 'stash-result
             (ngit--stash-apply-content repo base itree theirs ours index
                                        restore-index quiet utree saved)))
    ;; Preflight every tracked write before updating the index or work tree.
    (dolist (c changes)
      (let ((e (ngit-index-lookup old (aref c 0))))
        (when (and (null e) (/= (aref c 4) 0)) (push (aref c 0) new-paths))
        (when (and e (not (ngit--switch-worktree-clean-p repo index e)))
          (push (aref c 0) bad))))
    (when new-paths
      (setq loose (car (ngit-add-untracked repo '("") (ngit--tracked-set old))))
      (dolist (path new-paths)
        (setq collisions (append (ngit--switch-untracked-conflicts loose path) collisions)))
      (when collisions
        (setq bad
              (seq-remove (lambda (path)
                            (seq-some (lambda (blocker)
                                        (string-prefix-p (concat blocker "/") path))
                                      collisions))
                          bad))))
    (when utree
      (ngit--flatten-tree repo utree ""
                          (lambda (path mode bin)
                            (push (ngit--switch-entry path mode bin nil) untracked)))
      (setq untracked (nreverse untracked)))
    (when (or bad collisions)
      (ngit--stash-overwrite-error bad collisions)
      (when restore-index (ngit-native-write-stderr "Index was not unstashed.\n"))
      (ngit--stash-restore-untracked repo untracked)
      (unless quiet (ngit--stash-show-status repo))
      (throw 'stash-result 1))
    (let ((tree (ngit--stash-tree repo index (car merged) changes)))
      (let ((ngit-merge--restoring-local t))
        (ngit--switch-twoway repo ours tree "merge" (and new-paths (list loose))))

      (unless (equal base theirs)
        (ngit--write-ref repo "AUTO_MERGE" (ngit-hex tree)
                         (ngit-resolve-ref repo "AUTO_MERGE") nil t)))
    (when (equal base theirs) (ngit--emit "Already up to date.\n"))
    ;; By default existing paths are unstaged; newly added paths stay staged.
    (let* ((current (ngit-read-index repo)) (entries (aref current 0))
           (new nil) (final (or saved old))
           (checked (make-hash-table :test 'eql)))
      (unless restore-index
        (dolist (c changes)
          (when (and (= (aref c 2) 0) (/= (aref c 4) 0))
            (let* ((e (ngit-index-lookup entries (aref c 0))) (pos (aref e 4)))
              (push (ngit-make-entry (aref e 0) (aref e 1) (aref e 2)
                                     (if pos (substring (aref current 1) pos (+ pos 40)) (aref e 6))
                                     (aref e 5)) new))))
        (setq new (nreverse new))
        (when new (ngit-worktree-report-stash-collisions old new))
        (setq final (ngit-index-overlay old new nil)))
      (let ((final-root (or (ngit-ct-root index) (ngit-ct-new))))
        (dolist (c changes) (ngit-ct-invalidate final-root (aref c 0)))
        (when restore-index
          (dolist (c (ngit-diff-trees repo base itree))
            (ngit-ct-invalidate final-root (aref c 0)))
          (ngit-ct-update repo final-root final))
        (ngit--reset-refresh repo index final checked t)
        (ngit-write-index repo index final final-root checked)))
    (ngit--stash-sparse repo base theirs itree)
    (let ((failed (ngit--stash-restore-untracked repo untracked)))
      (unless quiet (ngit--stash-show-status repo))
      (if failed 1 0)))))

;;;###autoload
(defun ngit-cmd-stash (repo args)
  (ngit-config-entries repo)
  (let* ((explicit-command (and args (not (string-prefix-p "-" (car args)))))
         (command (if explicit-command (pop args) "push")))
    (cond
     ((string= command "push")
      (ngit--stash-push repo args (if explicit-command "stash push" "stash")))
     ((string= command "save")
      (ngit--stash-push repo args "stash save"))
     ((string= command "create")
      (catch 'ngit-stash-created
        (ngit--stash-push repo args "stash create" t)))
     ((string= command "store")
      (ngit--stash-store repo args))
     ((string= command "clear")
      (when args (ngit--die-with 129 "error: too many arguments"))
      (ngit--stash-clear repo))
     ((string= command "list")
      (when (equal args '("-h")) (ngit--option-help "stash list"))
      (when (ngit--stash-log repo)
        ;; builtin/stash.c's list_stash() forwards a missing -n value to the
        ;; reflog walker, which diagnoses it as a non-integer count.
        (when (equal args '("--" "-n"))
          (ngit--die-with 1 "fatal: 'refs/stash': not an integer"))
        (let ((remaining args) done)
          (while (and remaining (not done))
            (let ((arg (pop remaining)))
              (cond
               ((equal arg "--") (setq done t))
               ((and (equal arg "-n")
                     (or (null remaining) (equal (car remaining) "--")))
                (ngit--die-with 1 "fatal: 'refs/stash': not an integer"))
               ((and (string-prefix-p "-" arg)
                     (progn (require 'ngit-cli-options)
                            (ngit-cli-options--known-option-p "log" arg)))
                (when (and (string-prefix-p "--" arg) (string-match-p "=" arg))
                  (condition-case err
                      (ngit--option-error "log" arg nil)
                    (ngit-fatal (ngit--die-with 1 "%s" (cadr err))))))
               ((string-prefix-p "-" arg)
                (ngit--die-with 1 "fatal: unrecognized argument: %s" arg)))))))
      (let ((i 0))
        (dolist (line (reverse (ngit--stash-log repo)))
          (let ((tab (ngit--byte-pos line ?\t 81)))
            (ngit--emit (format "stash@{%d}: " i) (decode-coding-string (substring line (1+ tab)) 'utf-8) "\n"))
          (setq i (1+ i)))) 0)
     ((string= command "show")
      (when (equal args '("-h")) (ngit--option-help "stash show"))
      (when (and args (string-prefix-p "-" (car args))
                 (null (ngit--stash-log repo)))
        (ngit--stash-select repo nil))
      (let ((patch nil) (stat nil) (revs nil)
            (include (ngit-config-bool repo "stash.showincludeuntracked" nil)) (only nil)
            ;; git_diff_ui_config: diff.context and diff.interHunkContext,
            ;; validated whether or not a patch is shown.
            (context-defaults (ngit-diff-context-defaults repo)))
        (while args
          (when (equal (car args) "-h") (ngit--option-help "stash show"))
          (when (and (equal (car args) "-n") (null (cdr args)))
            (ngit--die-with 128 "error: -n requires an argument"))
          (setq args (ngit--short-options args nil "u" "" nil t))
          (let ((a (pop args)))
            (cond ((member a '("-p" "--patch")) (setq patch t))
                  ((string= a "--stat") (setq stat t))
                  ((member a '("-u" "--include-untracked")) (setq include t))
                  ((string= a "--only-untracked") (setq include t only t))
                  ((and (string-prefix-p "-" a) (> (length a) 2)
                        (not (string-prefix-p "--" a))
                        (let ((expanded (ngit--short-options (list a) nil "pu" "" nil)))
                          (if (and (not (equal expanded (list a)))
                                   (member "-p" expanded))
                              (setq patch t)
                            nil))))
                  ((and (string-prefix-p "--" a) (string-match-p "=" a)
                        (progn (require 'ngit-cli-options)
                               (ngit-cli-options--known-option-p "diff" a)))
                   (unless (ngit--option-error "diff" a nil)
                     (push a revs)))
                  ((and (string-prefix-p "-" a) (not (member a '("-p" "--patch" "--stat" "-u" "--include-untracked" "--only-untracked" "--no-include-untracked"))))
                   (if (and (string-prefix-p "--" a)
                            (progn (require 'ngit-cli-options)
                                   (ngit-cli-options--known-option-p "diff" a)))
                       (unless (ngit--option-error "diff" a nil) (push a revs))
                     (ngit--option-error "stash show" a nil)))
                  ((string= a "--no-include-untracked") (setq include nil only nil))
                  (t (push a revs)))))
        (let* ((selected (ngit--stash-select repo (nreverse revs)))
               (hex (car selected)) (commit (ngit--commit-of repo hex))
               (parents (ngit--stash-parents repo commit))
               (utree (and include (nth 2 parents) (ngit--switch-tree repo (nth 2 parents))))
               (changes (sort
                         (append
                          (unless only
                            (ngit-detect-renames
                             (ngit-diff-trees repo (ngit--switch-tree repo (car parents))
                                              (ngit--switch-tree repo hex))))
                          (and utree (ngit-diff-trees repo nil utree)))
                         (lambda (a b) (string< (aref a 0) (aref b 0))))))
          (when (or stat (not patch)) (ngit--emit-stat (ngit--stat-entries repo changes)))
          (when patch
            (when (and stat changes) (ngit--emit "\n"))
            (let ((ngit-diff--inter-hunk-context (cdr context-defaults)))
              (dolist (c changes)
                (ngit--emit-patch repo c (car context-defaults)))))) 0))
     ((member command '("apply" "pop" "drop"))
      (when (equal args '("-h")) (ngit--option-help (concat "stash " command)))
      (let ((restore-index nil) (quiet nil) (revs nil))
        (dolist (a args)
          (when (equal a "-h") (ngit--option-help (concat "stash " command)))
          (cond ((string= a "--index") (setq restore-index t))
                ((member a '("-q" "--quiet")) (setq quiet t))
                ((and (not (string= a "-")) (string-prefix-p "-" a))
                 (if (ngit--option-error (concat "stash " command) a "error: unknown option '%s'"
                                         (string-remove-prefix "--" (string-remove-prefix "-" a)))
                     nil
                   (push a revs)))
                (t (push a revs))))
        (let ((selected (ngit--stash-select repo (nreverse revs))))
          (if (string= command "drop") (ngit--stash-drop repo selected quiet)
            (when (and (string= command "pop") (null (nth 1 selected)))
              (ngit--die-with 1 "error: '%s' is not a stash reference" (nth 2 selected)))
            (let ((result (ngit--stash-apply repo selected restore-index quiet)))
              (when (string= command "pop")
                (if (= result 0) (ngit--stash-drop repo selected quiet)
                  (ngit--emit "The stash entry is kept in case you need it again.\n")))
              result)))))
     ((string= command "branch")
      (let* ((name (or (pop args) (ngit--die-with 1 "No branch name specified")))
             (selected (ngit--stash-select repo args))
             (base (car (ngit--stash-parents repo (ngit--commit-of repo (car selected))))))
        (ngit-cmd-switch repo (list "-c" name base))
        (let ((result (ngit--stash-apply repo selected t nil)))
          (when (and (= result 0) (nth 1 selected)) (ngit--stash-drop repo selected nil))
          result)))
     (t (ngit--die-with 129 "error: stash subcommand '%s' is not supported" command)))))

(provide 'ngit-stash)

;;; ngit-stash.el ends here
