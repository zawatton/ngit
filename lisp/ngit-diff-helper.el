;;; ngit-diff-helper.el --- textconv and external diff drivers -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded only when the configuration or the environment names a helper:
;;
;;   diff.<driver>.textconv, diff.<driver>.command, diff.external and
;;   GIT_EXTERNAL_DIFF run the user's program, as diff.c does.
;;
;;   diff.<driver>.ngitTextconv = office converts inside ngit
;;   (ngit-office.el) and needs no program.  It wins over textconv, so one
;;   configuration can serve both Git, which ignores the key, and ngit.
;;
;; Git lets an external diff write to the inherited standard output.  ngit
;; assembles output in memory, where coloring, graph and line prefixes are
;; applied to whole texts.  The program's output is therefore captured, a
;; marker line stands for it, and `ngit-diff-helper-expand' puts the bytes back
;; untouched when the text is written.

;;; Code:

(require 'ngit-userdiff)
(require 'ngit-exec-path)
(unless (featurep 'ngit-transport-process)
  (load (expand-file-name "ngit-transport-process.el" ngit-native--dir) nil t))

(declare-function ngit--checkout-smudge "ngit-checkout" (repo path data))
(declare-function ngit--stat-clean-p "ngit-changes" (index e st))
(declare-function ngit-office-text "ngit-office" (data))
(declare-function ngit-write-file "ngit-write" (path data &optional excl append mode))
(declare-function ngit--diff-blob "ngit-diff" (repo mode bin))
(declare-function ngit--binary-p "ngit-diff" (repo path data &optional other-data))
(declare-function ngit--unmerged-stages "ngit-diff" (c))

(defvar ngit--attr-skip-index)
(defvar ngit--invocation-directory)
(defvar ngit--out-externals)
(defvar ngit-diff--ext-diff)
(defvar ngit-diff--textconv)
(defvar ngit-diff--force-text)
(defvar ngit-diff--queue-total)
(defvar ngit-diff--full-index)

(defvar ngit-diff-helper--counter 0
  "External diffs run so far (GIT_DIFF_PATH_COUNTER).")
(defvar ngit-diff-helper--results)
(defvar ngit-diff-helper--direct-trust nil)
(defvar ngit-diff-helper--difftool-p nil)
(defvar ngit-diff-helper--texts (make-hash-table :test 'equal)
  "(CONVERSION PATH BIN) -> converted text.")
(defvar ngit-diff-helper--text-bytes 0)
(defconst ngit-diff-helper--text-limit (* 32 1024 1024)
  "Bytes of converted text kept before starting afresh.")

;;;; Running the user's program (run-command.c)

(defun ngit-diff-helper--argv (command args)
  "Argument vector for COMMAND and ARGS as prepare_shell_cmd builds it."
  (if (string-match-p "[|&;<>()$`\\\"' \t\n*?[#~=%]" command)
      (append (list "/bin/sh" "-c" (if args (concat command " \"$@\"") command))
              (cons command args))
    (cons command args)))

(defun ngit-diff-helper--read-all (fd)
  "Read descriptor FD to its end; return the bytes."
  (let* ((size 65536) (owner (nl-ffi-memory-allocate size))
         (addr (nl-ffi-memory-address owner)) (parts nil) (done nil))
    (unwind-protect
        (while (not done)
          (let ((n (ngit-native-fd-read fd addr size)))
            (cond ((= n -4))
                  ((< n 0) (ngit--die "fatal: read from helper failed (errno %d)" (- n)))
                  ((= n 0) (setq done t))
                  (t (push (ptr-read-bytes addr n) parts)))))
      (nl-ffi-memory-release owner))
    (apply #'concat (nreverse parts))))

(defun ngit-diff-helper--prefix (top)
  "GIT_PREFIX for the invocation directory below work tree TOP."
  (let ((cwd (file-name-as-directory
              (expand-file-name (or ngit--invocation-directory default-directory)))))
    (if (and top (string-prefix-p top cwd)) (substring cwd (length top)) "")))

(defun ngit-diff-helper--local-argv (command args locals)
  "Run COMMAND with ARGS and shell-local variables from LOCALS.
Pass values as argv, including when a value has shell syntax."
  (let ((index 0)
        (assignments nil))
    (dolist (entry locals)
      (setq index (1+ index))
      (push (format "%s=\"${%d}\"" (car entry) index) assignments))
    (append (list "/bin/sh" "-c"
                  (concat (mapconcat #'identity (nreverse assignments) " ")
                          (format "\nshift %d\n" index)
                          command (and args " \"$@\""))
                  command)
            (mapcar #'cdr locals) args)))

(defun ngit-diff-helper--run (repo command args &optional env literal locals)
  "Run COMMAND with ARGS at REPO's work tree root, ENV added to the environment.
With LITERAL, COMMAND is a single executable name.  LOCALS holds
shell-local variables for tool commands.
Return (STATUS . OUTPUT).  STATUS is nil when the program could not start,
which is reported as Git's run_command does."
  (when (and (fboundp 'ngit-windows-p) (ngit-windows-p))
    (ngit--die "fatal: running '%s' is unsupported on Windows; diff.<driver>.ngitTextconv needs no program"
               command))
  (ngit-exec-path-setup)
  (let* ((top (and repo (ngit-repo-toplevel repo)
                   (file-name-as-directory (expand-file-name (ngit-repo-toplevel repo)))))
         (argv (cond (literal (cons command args))
                     (locals (ngit-diff-helper--local-argv command args locals))
                     (t (ngit-diff-helper--argv command args))))
         (program (if (string-search "/" (car argv)) (car argv)
                    (and (not (string= (car argv) ""))
                         (ngit-exec-path-find-command (car argv))))))
    (if (null program)
        (progn
          (ngit-native-write-stderr
           (format "error: cannot run %s: No such file or directory\n" (car argv)))
          (cons nil ""))
      (let* ((prefix (ngit-diff-helper--prefix top))
             (changes (seq-remove #'null
                                  (cons (concat "GIT_PREFIX="
                                                (if (and ngit-diff-helper--difftool-p
                                                         (equal prefix ""))
                                                    "." prefix))
                                        env)))
             (names (mapcar (lambda (e) (substring e 0 (1+ (string-search "=" e)))) changes))
             (environment
              (append (seq-remove (lambda (e)
                                    (seq-some (lambda (name) (string-prefix-p name e)) names))
                                  process-environment)
                      changes))
             (conn (ngit-transport--spawn (cons program (cdr argv)) environment
                                          (or top ngit--invocation-directory default-directory)
                                          nil 'inherit
                                          (append (list "/bin/sh" program) (cdr argv)) t))
             (exec-error (ngit-transport--exec-error conn))
             (output (ngit-diff-helper--read-all (aref conn 3)))
             (status (ngit-transport-close conn)))
        (cond
         (exec-error
          (ngit-native-write-stderr
           (format "fatal: cannot exec '%s': %s\n" (car argv)
                   (ngit-transport--errno-string exec-error)))
          (cons nil ""))
         (t (when (and (> (length conn) 7) (aref conn 7)
                       (not (memq (aref conn 7) '(2 3 13))))
              (ngit-native-write-stderr
               (format "error: %s died of signal %d\n" command (aref conn 7))))
            (cons status output)))))))

;;;; Files handed to the program (diff.c prepare_temp_file)

(defun ngit-diff-helper--temp (repo path mode data)
  "Write DATA, the MODE side of PATH, to git-blob-XXXXXX/NAME; return the file name.
Regular files get their work tree form."
  (require 'ngit-write)
  (let* ((directory (make-temp-file "git-blob-" t))
         (name (file-name-nondirectory (directory-file-name path)))
         (file (expand-file-name (decode-coding-string name 'utf-8) directory)))
    (when (and repo (= (logand mode #o170000) #o100000))
      (require 'ngit-checkout)
      (setq data (ngit--checkout-smudge repo path data)))
    (ngit-write-file file data)
    file))

(defun ngit-diff-helper--remove (files)
  "Delete the temporary FILES and their directories."
  (dolist (file files)
    (condition-case nil
        (progn (when (file-exists-p file) (delete-file file))
               (delete-directory (file-name-directory file)))
      (file-error nil))))

(defun ngit-diff-helper--worktree-current-p (repo path bin)
  "Whether the work tree file PATH is known to hold blob BIN.
As reuse_worktree_file: only when the command read the index."
  (and (not ngit--attr-skip-index) (ngit-repo-toplevel repo)
       (let* ((index (ngit-read-index repo))
              ;; Racily clean files are compared by content, as ie_match_stat does.
              (settled (let ((copy (copy-sequence index))) (aset copy 4 most-positive-fixnum) copy))
              (entry (ngit-index-lookup (aref index 0) path)))
         (and entry (equal (aref entry 1) bin)
              (ngit--regular-mode-p (aref entry 2))
              (progn (ngit-wt-setup (ngit-repo-toplevel repo))
                     (let ((st (ngit-wt-lstat path)))
                       (and st (= (ngit-wt-mode st) (aref entry 2))
                            (ngit--stat-clean-p settled entry st)
                            (or (ngit--stat-clean-p index entry st)
                                (equal bin (ngit-hash-blob (ngit-wt-content repo path st)))))))))))

;;;; textconv

(defun ngit-diff-helper-conversion (repo path mode)
  "Conversion of the MODE side of PATH: nil, a command or (ngit . KIND)."
  (let ((driver (ngit-userdiff-driver
                 repo (if (and path (ngit--regular-mode-p mode)) (ngit--diff-attr repo path)
                        'unspecified))))
    (or (and (aref driver 10) (cons 'ngit (aref driver 10)))
        (aref driver 7))))

(defun ngit-diff-helper-convert (repo conversion path mode data bin &optional worktree)
  "Text of DATA, blob BIN at PATH with MODE, after CONVERSION.
WORKTREE says that DATA comes from the work tree file itself, which is then
handed to the program as it is; a string names the file."
  (let* ((key (list conversion path bin))
         (hit (and bin (gethash key ngit-diff-helper--texts))))
    (or hit
        (let ((text
               (if (consp conversion)
                   (progn (require 'ngit-office) (ngit-office-text data))
                 (let* ((direct (and (ngit--regular-mode-p mode)
                                     (or worktree
                                         (and bin (ngit-diff-helper--worktree-current-p
                                                   repo path bin)))))
                        (file (if direct (if (stringp direct) direct path)
                                (ngit-diff-helper--temp repo path mode data)))
                        (result (unwind-protect
                                    (ngit-diff-helper--run repo conversion (list file))
                                  (unless direct (ngit-diff-helper--remove (list file))))))
                   (unless (eq (car result) 0)
                     (ngit--die "fatal: unable to read files to diff"))
                   (ngit-native-indexable (cdr result))))))
          (when bin
            (when (> (+ ngit-diff-helper--text-bytes (length text)) ngit-diff-helper--text-limit)
              (clrhash ngit-diff-helper--texts)
              (setq ngit-diff-helper--text-bytes 0))
            (setq ngit-diff-helper--text-bytes (+ ngit-diff-helper--text-bytes (length text)))
            (puthash key text ngit-diff-helper--texts))
          text))))

(defun ngit-diff-helper-blob (repo path mode bin)
  "Content of blob BIN at PATH, converted when its driver says so."
  (let ((conversion (ngit-diff-helper-conversion repo path mode))
        (data (cdr (ngit-read-object repo bin))))
    (if conversion (ngit-diff-helper-convert repo conversion path mode data bin) data)))

;;;; External diff

(defun ngit-diff-helper-external (repo path)
  "(COMMAND . TRUST) of the external diff for PATH, or nil."
  (let* ((attr (and repo path (ngit--diff-attr repo path)))
         (driver (and (stringp attr) (cdr (assoc attr (ngit-userdiff--drivers repo))))))
    (cond
     ((and driver (aref driver 8)) (cons (aref driver 8) (aref driver 9)))
     ((getenv "GIT_EXTERNAL_DIFF")
      (cons (getenv "GIT_EXTERNAL_DIFF")
            (let ((value (getenv "GIT_EXTERNAL_DIFF_TRUST_EXIT_CODE")))
              (and value (ngit--config-boolean-value value "GIT_EXTERNAL_DIFF_TRUST_EXIT_CODE")))))
     (t (let ((command (and repo (ngit-config-get repo "diff.external"))))
          (and command (cons command (ngit-config-bool repo "diff.trustexitcode" nil))))))))

(defun ngit-diff-helper--side (repo path mode bin data worktree)
  "Return (TEMP FILE HEX MODE) for one side, as add_external_diff_name prints it."
  (cond
   ((not (or bin data)) (list nil "/dev/null" "." "."))
   ((and worktree (= (logand mode #o170000) #o100000))
    (list nil (if (stringp worktree) worktree path) ngit-hash-null (format "%06o" mode)))
   ((and (not worktree) repo (ngit-diff-helper--worktree-current-p repo path bin))
    (list nil path (ngit-hex bin) (format "%06o" mode)))
   (t (let ((file (ngit-diff-helper--temp
                   repo path mode (or data (ngit--diff-blob repo mode bin)))))
        (list t file (if worktree ngit-hash-null (ngit-hex bin)) (format "%06o" mode))))))

(defun ngit-diff-helper--tool-failed-p (status trust)
  "Whether a difftool exit STATUS is fatal under TRUST."
  (or (not (numberp status)) (>= status 126) (and trust (/= status 0))))

(defun ngit-diff-helper-run-external (repo external name other sides metainfo &optional quiet direct-output)
  "Run EXTERNAL, (COMMAND . TRUST), for NAME; return whether it found changes.
OTHER is the new name of a renamed pair, described by METAINFO.  SIDES lists
the arguments of `ngit-diff-helper--side' for both sides, or is nil for an
unmerged path.  With QUIET the output is dropped."
  (setq ngit-diff-helper--counter (1+ ngit-diff-helper--counter))
  (let ((files nil) (args nil) (result nil))
    (unwind-protect
        (progn
          (dolist (side sides)
            (let ((entry (apply #'ngit-diff-helper--side repo side)))
              (when (car entry) (push (nth 1 entry) files))
              (setq args (append args (cdr entry)))))
          (let* ((path (and direct-output (decode-coding-string name 'utf-8)))
                 (extcmd (eq direct-output 'extcmd))
                 (ngit-diff-helper--difftool-p (and ngit-diff-helper--difftool-p (not extcmd)))
                 (env (list (format "GIT_DIFF_PATH_COUNTER=%d" ngit-diff-helper--counter)
                            (format "GIT_DIFF_PATH_TOTAL=%d" ngit-diff--queue-total))))
            (when extcmd (push (concat "BASE=" path) env))
            (setq result
                  (ngit-diff-helper--run
                   repo (car external)
                   (cond (extcmd (list (nth 0 args) (nth 3 args)))
                         ((not direct-output)
                          (append (list name) args (and other (list other metainfo)))))
                   env nil
                   (when direct-output
                     (list (cons "MERGED" path)
                           (cons "BASE" path)
                           (cons "LOCAL" (or (nth 0 args) ""))
                           (cons "REMOTE" (or (nth 3 args) ""))))))))
      (ngit-diff-helper--remove files))
    (unless (or quiet direct-output (string= (cdr result) ""))
      (ngit-diff-helper--emit-output (cdr result)))
    (cond (direct-output
           (when (ngit-diff-helper--tool-failed-p (car result) ngit-diff-helper--direct-trust)
             (unless (string= (cdr result) "") (princ (cdr result)))
             (ngit--die "fatal: external diff died, stopping at %s"
                        (decode-coding-string name 'utf-8)))
           (cdr result))
          ((and (eq (car result) 0) (cdr external)) nil)
          ((eq (car result) 0) t)
          ((and (eq (car result) 1) (cdr external)) t)
          (t (ngit--die "fatal: external diff died, stopping at %s"
                        (decode-coding-string name 'utf-8))))))

(defun ngit-diff-helper-record (change found)
  "Remember for the exit status whether the external diff of CHANGE FOUND any."
  (push (cons change found) ngit-diff-helper--results))

;;;; Captured output

(defconst ngit-diff-helper--marker "diff --ngit-external-output "
  "Start of a line standing for captured output; a patch never has it.")

(defun ngit-diff-helper--emit-output (bytes)
  "Emit a marker line for BYTES written by an external diff."
  (let ((id (number-to-string (length ngit--out-externals))))
    (push (cons id bytes) ngit--out-externals)
    (ngit--emit ngit-diff-helper--marker id "\n")))

(defun ngit-diff-helper-expand (text &optional divert)
  "Replace marker lines in TEXT, with any decoration added to them.
With DIVERT, for text that goes to a file, remove them and write the captured
output to standard output, as the program itself would have."
  (let ((pos 0) (parts nil) hit)
    (while (setq hit (string-search ngit-diff-helper--marker text pos))
      (let* ((bol hit) (start (+ hit (length ngit-diff-helper--marker)))
             (end (or (string-search "\n" text start) (1- (length text))))
             (digits start))
        (while (and (> bol pos) (/= (aref text (1- bol)) ?\n)) (setq bol (1- bol)))
        (while (and (< digits end) (<= ?0 (aref text digits) ?9)) (setq digits (1+ digits)))
        (let ((entry (assoc (substring text start digits) ngit--out-externals)))
          (if (null entry)
              (push (substring text pos (1+ end)) parts)
            (push (substring text pos bol) parts)
            (if divert (princ (cdr entry)) (push (cdr entry) parts))))
        (setq pos (1+ end))))
    (push (substring text pos) parts)
    (apply #'concat (nreverse parts))))

;;;; Exit status (diff_from_contents)

(defun ngit-diff-helper--converted (repo change side)
  "(TEXT . CONVERTED) of SIDE, `old' or `new', of CHANGE."
  (let* ((old (eq side 'old))
         (path (if old (or (aref change 8) (aref change 0)) (aref change 0)))
         (mode (aref change (if old 2 4))) (bin (aref change (if old 3 5)))
         (data (if old (and (> (length change) 10) (aref change 10)) (aref change 7)))
         (conversion (and ngit-diff--textconv (or bin data)
                          (ngit-diff-helper-conversion repo path mode)))
         (text (or data (ngit--diff-blob repo mode bin))))
    (if conversion
        (cons (ngit-diff-helper-convert repo conversion path mode text bin (and data t)) t)
      (cons text nil))))

(defun ngit-diff-helper--visible-p (repo change context)
  "Whether the patch of CHANGE shows anything."
  (let ((external (and ngit-diff--ext-diff
                       (ngit-diff-helper-external repo (or (aref change 8) (aref change 0)))))
        (done (assq change ngit-diff-helper--results)))
    (cond
     (done (cdr done))
     ((ngit--unmerged-stages change) t)
     ((and external (not (cdr external))) t)
     (external (ngit-diff-helper-run-change repo external change t))
     ((not (and (= (aref change 1) ?M) (= (aref change 2) (aref change 4)))) t)
     (t (let ((old (ngit-diff-helper--converted repo change 'old))
              (new (ngit-diff-helper--converted repo change 'new)))
          (or (and (not ngit-diff--force-text)
                   (or (and (not (cdr old))
                            (ngit--binary-p repo (or (aref change 8) (aref change 0)) (car old)))
                       (and (not (cdr new)) (ngit--binary-p repo (aref change 0) (car new)))))
              (not (string= (ngit-xdiff-unified (car old) (car new) (or context 3)) ""))))))))

(defun ngit-diff-helper-visible-changes-p (repo changes context)
  "Whether the patch of any of CHANGES shows anything."
  (and (seq-some (lambda (change) (ngit-diff-helper--visible-p repo change context)) changes)
       t))

(defun ngit-diff-helper-exit-changes-p (repo changes formats out context)
  "Whether CHANGES, shown in FORMATS and OUT, set the status of --exit-code."
  (cond ((memq out '(name-only name-status)) (and changes t))
        ((or (memq 'patch formats) (memq 'none formats))
         (ngit-diff-helper-visible-changes-p repo changes context))
        ;; Statistics compare the unconverted files.
        ((seq-some (lambda (f) (memq f '(stat shortstat numstat dirstat))) formats)
         (ngit-diff--whitespace-visible-changes-p repo changes context))
        ((memq 'raw formats) (and changes t))))

(defun ngit-diff-helper-run-change (repo external change &optional quiet direct-output)
  "Run EXTERNAL for CHANGE of REPO; return whether it found changes."
  (let* ((path (aref change 0)) (old-path (or (aref change 8) path))
         (old-mode (aref change 2)) (new-mode (aref change 4))
         (old-bin (aref change 3)) (new-bin (aref change 5))
         (old-data (and (> (length change) 10) (aref change 10)))
         (new-data (aref change 7))
         (renamed (not (equal old-path path)))
         (old (list old-path old-mode old-bin old-data (and old-data t)))
         (new (list path new-mode new-bin new-data (and new-data t)))
         (none (list path 0 nil nil nil))
         (name (ngit-diff--display old-path))
         (found
          (if (and (or old-bin old-data) (or new-bin new-data)
                   ;; Only a driver's own command sees the two halves.
                   (not (getenv "GIT_EXTERNAL_DIFF"))
                   (not (ngit-config-get repo "diff.external"))
                   (/= (logand old-mode #o170000) (logand new-mode #o170000)))
              ;; A type change is shown as a deletion and a creation.
              (let ((deleted (ngit-diff-helper-run-external
                              repo external name nil (list old none) nil quiet direct-output)))
                (or (ngit-diff-helper-run-external
                     repo external name nil (list none new) nil quiet direct-output)
                    deleted))
            (ngit-diff-helper-run-external
             repo external name (and renamed (ngit-diff--display path)) (list old new)
             (and renamed (ngit-diff-helper--metainfo repo change old-path path))
             quiet direct-output))))
    (unless direct-output (ngit-diff-helper-record change found))
    found))

(defun ngit-diff-helper--metainfo (repo change old-path path)
  "The extended header of the renamed or copied CHANGE (fill_metainfo)."
  (let ((copy (= (aref change 1) ?C))
        (old-bin (aref change 3)) (new-bin (aref change 5)))
    (concat
     (format "similarity index %d%%\n%s from " (ngit-similarity-percent change)
             (if copy "copy" "rename"))
     (ngit-quote-path (ngit-diff--display old-path)) (if copy "\ncopy to " "\nrename to ")
     (ngit-quote-path (ngit-diff--display path)) "\n"
     (if (equal old-bin new-bin) ""
       (concat "index " (ngit--abbrev-bin repo old-bin ngit-diff--full-index) ".."
               (ngit--abbrev-bin repo new-bin ngit-diff--full-index)
               (if (= (aref change 2) (aref change 4))
                   (concat " " (ngit--octal6 (aref change 2))) "")
               "\n")))))

(provide 'ngit-diff-helper)

;;; ngit-diff-helper.el ends here
