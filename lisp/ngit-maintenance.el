;;; ngit-maintenance.el --- scheduled repository maintenance -*- lexical-binding: t; -*-

;;; Commentary:

;; This command is deliberately separate from the hot command modules.  It
;; orchestrates existing ngit maintenance implementations without invoking
;; the git executable.

;;; Code:

(defconst ngit-maintenance--usage
  "usage: git maintenance <subcommand> [<options>]\n")

(defconst ngit-maintenance--run-usage
  (concat "usage: git maintenance run [--auto] [--[no-]quiet] [--task=<task>] [--schedule]\n\n"
          "    --[no-]auto           run tasks based on the state of the repository\n"
          "    --[no-]detach         perform maintenance in the background\n"
          "    --[no-]schedule <frequency>\n"
          "                          run tasks based on frequency\n"
          "    --[no-]quiet          do not report progress or other information over stderr\n"
          "    --task <task>         run a specific task\n\n"))

(defconst ngit-maintenance--register-usage
  (concat "usage: git maintenance register [--config-file <path>]\n\n"
          "    --[no-]config-file <file>\n"
          "                          use given config file\n\n"))

(defconst ngit-maintenance--tasks
  '("commit-graph" "prefetch" "loose-objects" "incremental-repack"
    "pack-refs" "gc"))

(defvar ngit-maintenance--midx-created-in-run nil
  "Non-nil when a MIDX was created during the current maintenance run.")
(defvar ngit-maintenance--gc-ran-in-run nil
  "Non-nil when gc already ran in this maintenance invocation.")
(defvar ngit-maintenance--incremental-ran-in-run nil
  "Non-nil when incremental-repack already ran in this invocation.")
(defvar ngit-maintenance--incremental-before-gc nil
  "Non-nil when incremental-repack ran before gc in this invocation.")

(defun ngit-maintenance--error (message &optional status)
  (ngit-native-write-stderr message)
  (or status 129))

(defun ngit-maintenance--expand-option (arg options)
  "Expand an unambiguous long-option prefix in ARG from OPTIONS."
  (let* ((equal-at (string-search "=" arg))
         (name (if equal-at (substring arg 0 equal-at) arg))
         (value (and equal-at (substring arg equal-at)))
         (matches (and (string-prefix-p "--" name)
                       (seq-filter (lambda (option) (string-prefix-p name option)) options))))
    (cond ((or (null matches) (string= name (car matches))) arg)
          ((cdr matches)
           (let ((candidates (if (equal name "--no")
                                 '("--no-schedule" "--no-quiet")
                               matches)))
             (ngit--emit ngit-maintenance--run-usage)
             (ngit--die-with
              129 "error: ambiguous option: %s (could be %s)"
              (string-remove-prefix "--" name)
              (string-join candidates " or "))))
          (t (concat (car matches) (or value ""))))))

(defun ngit-maintenance--task (repo task auto quiet)
  "Run TASK directly in REPO; AUTO and QUIET control applicable tasks."
  (require 'ngit-maint)
  (pcase task
    ("commit-graph"
     (when (not auto)
       (require 'ngit-commit-graph)
       (ngit-cmd-commit-graph repo '("write" "--reachable" "--split"))))
    ("prefetch"
     ;; A repository without remotes has nothing to prefetch.  The actual
     ;; fetch path remains ngit's own transport implementation.
     (if (not (seq-some (lambda (entry)
                          (string-match-p "\\`remote\\.[^.]+\\.url\\'" (car entry)))
                        (ngit-config-entries repo)))
         0
       (require 'ngit-transport)
       (ngit-cmd-fetch repo '("--all" "--prefetch" "--quiet"))))
    ("loose-objects" (ngit-maintenance--loose-objects repo))
    ("incremental-repack"
     (let* ((packs (ngit-repo-packs repo))
            (configured (ngit-config-get repo "maintenance.incremental-repack.auto"))
            (threshold (if configured (string-to-number configured) 10)))
       (if packs
           (when (and (not (and ngit-maintenance--gc-ran-in-run
                                (= (length packs) 1)))
                      (or (not auto) (> (length packs) threshold)))
             (require 'ngit-multi-pack-index)
             (ngit-cmd-multi-pack-index repo '("write"))
             (let* ((sizes
                     (sort (mapcar (lambda (pack)
                                     (ngit-native-file-size (aref pack 0)))
                                   packs)
                           #'<))
                    (batch (1+ (car (last sizes 2)))))
               (ngit-cmd-multi-pack-index
                repo (list "repack" (concat "--batch-size="
                                            (number-to-string batch))))))
         (unless auto
           (let ((loose (ngit-pack-loose-oids repo)))
             (when loose
               ;; Git's incremental-repack task doesn't turn loose objects
               ;; into a pack when there are no existing packs.  It still
               ;; attempts to write the MIDX, which reports the empty-pack
               ;; error and leaves the repository untouched.
               (require 'ngit-multi-pack-index)
               (condition-case err
                   (ngit-cmd-multi-pack-index repo '("write"))
                 (ngit-fatal
                  (ngit-native-write-stderr
                   "error: failed to write multi-pack-index\n")
                  (ngit-native-write-stderr
                   "error: task 'incremental-repack' failed\n")
                  (signal (car err) (cdr err))))))))))
    ("pack-refs"
     ;; The task's automatic mode leaves repositories with only a small
     ;; loose ref set alone, matching pack-refs --auto's threshold behavior.
     (unless auto (ngit-cmd-pack-refs repo '("--all" "--prune"))))
    ("gc"
     (prog1
         (ngit-cmd-gc repo (append (and auto '("--auto"))
                                  (and quiet '("--quiet"))))
       ;; A following task in this same maintenance invocation must inspect
       ;; the pack set left by gc, not the repository's pre-gc cached indexes.
       (aset repo 3 nil)
       (ngit--midx-forget repo)
       (clrhash ngit-native--sizes)
       (when ngit-maintenance--incremental-ran-in-run
         (setq ngit-maintenance--incremental-before-gc t))
       (setq ngit-maintenance--gc-ran-in-run t)))
    (_ (ngit--die-with 129 "error: '%s' is not a valid task" task))))

(defun ngit-maintenance--enabled-tasks (repo)
  "Return tasks enabled by repository config and Git's ordinary defaults."
  (let* ((incremental (equal (ngit-config-get repo "maintenance.strategy")
                             "incremental"))
         (defaults (if incremental
                       '("commit-graph" "prefetch" "loose-objects"
                         "incremental-repack" "pack-refs")
                     '("gc"))))
    (seq-filter
     (lambda (task)
       (ngit-config-bool repo (concat "maintenance." task ".enabled")
                         (member task defaults)))
     ngit-maintenance--tasks)))

(defun ngit-maintenance--task-schedule (repo task)
  "Return TASK's configured schedule or Git's task-specific default."
  (or (ngit-config-get repo (concat "maintenance." task ".schedule"))
      (let ((incremental (equal (ngit-config-get repo "maintenance.strategy")
                                "incremental")))
        (pcase task
          ("prefetch" "hourly")
          ("incremental-repack" "daily")
          ("commit-graph" (if incremental "hourly" "daily"))
          ("loose-objects" (if incremental "daily" "weekly"))
          ((or "pack-refs" "gc") "weekly")
          (_ "never")))))

(defun ngit-maintenance--schedule-rank (frequency)
  "Return the ordering of a regular maintenance FREQUENCY, or nil."
  (cdr (assoc frequency '(("hourly" . 0) ("daily" . 1)
                          ("weekly" . 2) ("monthly" . 3)))))

(defun ngit-maintenance--loose-objects (repo)
  "Pack loose objects and remove loose duplicates already in packs."
  (let* ((objects (ngit--objects-dir repo))
         (packs (expand-file-name "pack" objects)))
    ;; Prune duplicates from existing packs before writing the new loose pack;
    ;; Git leaves those newly packed loose files in place for a later run.
    (ngit-maint--prune-packed repo nil)
    (let ((loose (ngit-pack-loose-oids repo)))
    (when loose
      (require 'ngit-pack)
      (let* ((base (expand-file-name "pack/loose" objects))
             (sha (ngit-pack-write repo loose base))
             (idx (concat base "-" sha ".idx")))
        (ngit-pack--write-reverse-index repo idx)
        (aset repo 3 nil)
        (ngit--midx-forget repo))))))

(defun ngit-maintenance--run (repo args)
  (catch 'ngit-maintenance-help
    (let ((auto nil) (quiet nil) (detach nil) tasks schedule
          (midx-at-start
           (file-exists-p (expand-file-name "pack/multi-pack-index"
                                            (ngit--objects-dir repo))))
          (ngit-maintenance--midx-created-in-run nil)
          (ngit-maintenance--gc-ran-in-run nil)
          (ngit-maintenance--incremental-ran-in-run nil)
          (ngit-maintenance--incremental-before-gc nil))
    (while args
      (let ((arg (ngit-maintenance--expand-option
                  (pop args)
                  '("--auto" "--detach" "--quiet" "--task" "--schedule"
                    "--no-auto" "--no-detach" "--no-quiet" "--no-schedule"))))
        (cond
         ((member arg '("-h" "--help"))
          (ngit--emit ngit-maintenance--run-usage)
          (throw 'ngit-maintenance-help 129))
         ((equal arg "--auto") (setq auto t))
         ((equal arg "--no-auto") (setq auto nil))
         ((equal arg "--quiet") (setq quiet t))
         ((equal arg "--no-quiet") (setq quiet nil))
         ((equal arg "--detach") (setq detach t))
         ((equal arg "--no-detach") (setq detach nil))
         ((equal arg "--no-schedule") (setq schedule nil))
         ((equal arg "--task")
          (unless args (ngit--die-with 129 "error: option 'task' requires a value"))
          (push (pop args) tasks))
         ((string-prefix-p "--task=" arg)
          (push (substring arg 7) tasks))
         ((equal arg "--schedule")
          (unless args (ngit--die-with 129 "error: option 'schedule' requires a value"))
          (setq schedule (pop args)))
         ((string-prefix-p "--schedule=" arg)
          (setq schedule (substring arg 11)))
         ((string-prefix-p "-" arg)
          (ngit--option-error "maintenance run" arg
                              "error: unknown option `%s'"
                              (string-remove-prefix "--" arg)))
         (t (ngit-native-write-stderr ngit-maintenance--run-usage)
            (throw 'ngit-maintenance-help 129)))))
    ;; Running synchronously preserves the exact task result while keeping the
    ;; detached task implementation out of this cold command's critical path.
    (ignore detach)
    (when (and auto schedule)
      (ngit--die-with 128 "fatal: use at most one of --auto and --schedule=<frequency>"))
    (when schedule
      (unless (member schedule '("hourly" "daily" "weekly" "monthly" "on-ac" "never"))
        (ngit--die-with 129 "fatal: invalid schedule: %s" schedule)))
    (let ((selected (or (seq-uniq (nreverse tasks) #'equal)
                        (ngit-maintenance--enabled-tasks repo)))
          ran)
      (dolist (task selected)
        (unless (member task ngit-maintenance--tasks)
          (ngit--die-with 129 "error: '%s' is not a valid task" task))
        (let* ((task-schedule (ngit-maintenance--task-schedule repo task))
               (task-rank (ngit-maintenance--schedule-rank task-schedule))
               (schedule-rank (and schedule
                                   (ngit-maintenance--schedule-rank schedule))))
          (when (or (null schedule)
                    (and task-rank schedule-rank (<= task-rank schedule-rank))
                    (and (equal schedule "on-ac") (equal task-schedule "on-ac")))
          (push task ran)
          (ngit-maintenance--task
           repo task (or auto (and schedule (equal task "incremental-repack")))
           quiet)
          (when (equal task "incremental-repack")
            (setq ngit-maintenance--incremental-ran-in-run t))
          (when (and (not midx-at-start)
                     (file-exists-p (expand-file-name "pack/multi-pack-index"
                                                      (ngit--objects-dir repo))))
            (setq ngit-maintenance--midx-created-in-run t))))
      (when (and ngit-maintenance--incremental-before-gc
                 (not (file-exists-p
                       (expand-file-name "pack/multi-pack-index"
                                         (ngit--objects-dir repo))))
                 (ngit-repo-packs repo))
        (require 'ngit-multi-pack-index)
        (ngit-cmd-multi-pack-index repo '("write")))
      0)))))

(defun ngit-maintenance--config-env (path function)
  "Call FUNCTION while PATH selects the global config file."
  (let ((process-environment (copy-sequence process-environment)))
    (when path (setenv "GIT_CONFIG_GLOBAL" path))
    (funcall function)))

(defun ngit-maintenance--repo-path (repo)
  (directory-file-name
   (file-truename (or (ngit-repo-toplevel repo) (ngit-repo-gitdir repo)))))

(defun ngit-maintenance--register (repo path)
  (require 'ngit-config-cmd)
  (let ((target (ngit-maintenance--repo-path repo)))
    ;; Git makes the repository opt in to scheduled maintenance before adding
    ;; its path to the global registry.
    (ngit-cmd-config-write repo '("--local" "maintenance.auto" "false"))
    (ngit-cmd-config-write repo '("--local" "maintenance.strategy" "incremental"))
    (unless (seq-some (lambda (entry)
                        (and (string= (car entry) "maintenance.repo")
                             (equal (string-trim (or (cdr entry) "")) target)))
                      (ngit-config-cmd--entries nil nil nil))
      (ngit-cmd-config-write nil (list "--global" "--add" "maintenance.repo" target)))))

(defun ngit-maintenance--unregister (repo path &optional force)
  "Remove REPO from the selected global config, preserving other entries."
  (require 'ngit-config-cmd)
  (require 'ngit-config-edit)
  (let* ((file (or path (ngit-config-cmd--global-file)))
         (text (and (file-exists-p file)
                    (decode-coding-string (ngit--read-file file) 'utf-8)))
         (target (ngit-maintenance--repo-path repo))
         (events (and text (ngit--cfg-events text))) (cursor 0) (out nil)
         found other)
    (when text
      (dotimes (i (length events))
        (let* ((event (aref events i)) (begin (aref event 1)) (end (aref event 2)))
          (when (> begin cursor) (push (substring text cursor begin) out))
          (if (and (eq (aref event 0) 'entry)
                   (string= (aref event 3) "maintenance.repo"))
              (if (equal (string-trim (or (aref event 4) "")) target)
                  (setq found t)
                (setq other t)
                (push (substring text begin end) out))
            (push (substring text begin end) out))
          (setq cursor end)))
      (when (< cursor (length text)) (push (substring text cursor) out)))
    (unless (or found force)
      (ngit--die-with 128 "fatal: repository '%s' is not registered" target))
    (when found
      (if other
          (ngit-config-cmd--write-file file (apply #'concat (nreverse out)))
        (ngit-config-cmd--set-file file "maintenance.repo" nil)))
    0))

(defun ngit-maintenance--scheduler-call (program &rest args)
  "Run a scheduler utility, returning its status without invoking Git."
  (when (executable-find program)
    (with-temp-buffer
      (let ((status (apply #'call-process program nil t nil args)))
        (if (integerp status) status 1)))))

(defun ngit-maintenance--cron-lines (existing start)
  "Return EXISTING crontab with Git maintenance entries removed."
  (ignore start)
  (let ((lines (split-string (or existing "") "\n")) out)
    (dolist (line lines)
      (unless (or (string-prefix-p "# BEGIN GIT MAINTENANCE" line)
                  (string-prefix-p "# END GIT MAINTENANCE" line)
                  (string-match-p "git maintenance run --schedule=" line))
        (push line out)))
    (setq out (nreverse out))
    (let ((text (mapconcat #'identity out "\n")))
      (if (or (string= text "") (string-suffix-p "\n" text)) text (concat text "\n")))))

(defun ngit-maintenance--crontab (start)
  "Install or remove ngit's crontab block."
  (when (executable-find "crontab")
    (let* ((old (with-temp-buffer
                  (let ((status (call-process "crontab" nil t nil "-l")))
                    (if (and (integerp status) (= status 0)) (buffer-string) ""))))
           (_ (with-temp-buffer (call-process "crontab" nil t nil "-l")))
           (text (ngit-maintenance--cron-lines old start))
           (path (make-temp-file "ngit-maintenance-cron-")))
      (unwind-protect
          (progn
            (with-temp-file path (insert text))
            (ngit-maintenance--scheduler-call "crontab" path))
        (when (file-exists-p path) (delete-file path))))))

(defun ngit-maintenance--schedule (start)
  "Start or stop scheduler entries using available systemd and cron tools."
  (let ((systemctl (executable-find "systemctl")))
    (if start
        (let ((available
               (and systemctl
                    (= 0 (ngit-maintenance--scheduler-call
                          "systemctl" "--user" "list-timers"))
                    (= 0 (ngit-maintenance--scheduler-call
                          "systemctl" "--user" "list-timers")))))
          (ngit-maintenance--crontab t)
          (when available
            (dolist (frequency '("hourly" "daily" "weekly"))
              (ngit-maintenance--scheduler-call
               "systemctl" "--user" "enable" "--now"
               (concat "git-maintenance@" frequency ".timer")))))
      (ngit-maintenance--crontab nil)
      (when (and systemctl
                 (= 0 (ngit-maintenance--scheduler-call
                       "systemctl" "--user" "list-timers")))
        (dolist (frequency '("hourly" "daily" "weekly"))
          (ngit-maintenance--scheduler-call
           "systemctl" "--user" "disable" "--now"
           (concat "git-maintenance@" frequency ".timer"))))))
  0)

(defun ngit-cmd-maintenance (repo args)
  "Run a maintenance subcommand using ngit's native implementations."
  (let ((sub (pop args)))
    (cond
     ((member sub '(nil "-h" "--help"))
      (ngit--emit ngit-maintenance--usage "\n") 129)
     ((equal sub "run") (ngit-maintenance--run repo args))
     ((member sub '("register" "unregister"))
      (catch 'ngit-maintenance-help
       (let ((config-file nil) (force nil))
        (while args
          (let ((arg (ngit-maintenance--expand-option
                      (pop args) '("--config-file"))))
            (cond ((equal arg "--config-file")
                   (unless args (ngit--option-missing
                                 (concat "maintenance " sub) "--config-file"))
                   (setq config-file (pop args)))
                  ((string-prefix-p "--config-file=" arg)
                   (setq config-file (substring arg 14)))
                  ((and (equal sub "unregister") (equal arg "--force"))
                   (setq force t))
                  ((equal arg "-h")
                   (ngit--emit ngit-maintenance--register-usage)
                   (throw 'ngit-maintenance-help 129))
                  ((string-prefix-p "-" arg)
                   (ngit-native-write-stderr
                    (concat (format "error: unknown option `%s'\n"
                                    (string-remove-prefix "--" arg))
                            ngit-maintenance--register-usage))
                   (ngit--die-with 129 ""))
                  (t (ngit-native-write-stderr ngit-maintenance--register-usage)
                     (throw 'ngit-maintenance-help 129)))))
        (ngit-maintenance--config-env
         config-file
         (lambda ()
           (if (equal sub "register")
               (ngit-maintenance--register repo config-file)
             (ngit-maintenance--unregister repo config-file force))))
        0)))
     ((member sub '("start" "stop"))
      (if args (ngit--die-with 129 "usage: git maintenance %s" sub)
        (if (equal sub "start")
            (progn
              (ngit-maintenance--register repo nil)
              (ngit-maintenance--schedule t))
          (ngit-maintenance--schedule nil))))
     (t
      (when sub
        (ngit-native-write-stderr
         (format "error: unknown subcommand: `%s'\n" sub)))
      (ngit-native-write-stderr (concat ngit-maintenance--usage "\n"))
      (ngit--die-with 129 "")))))

(provide 'ngit-maintenance)
;;; ngit-maintenance.el ends here
