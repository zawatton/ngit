;;; ngit-maintenance.el --- scheduled repository maintenance -*- lexical-binding: t; -*-

;;; Commentary:

;; This command is deliberately separate from the hot command modules.  It
;; orchestrates existing ngit maintenance implementations without invoking
;; the git executable.

;;; Code:

(defvar ngit--replace-disabled)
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
  '("prefetch" "loose-objects" "incremental-repack" "gc" "commit-graph" "pack-refs"))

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

(defun ngit-maintenance--threshold (repo task default)
  (let ((value (ngit-config-get repo (concat "maintenance." task ".auto"))))
    (if value (string-to-number value) default)))

(defun ngit-maintenance--auto-task-p (repo task)
  (pcase task
    ("loose-objects"
     (let ((threshold (ngit-maintenance--threshold repo task 100)))
       (or (< threshold 0)
           (and (> threshold 0) (>= (length (ngit-pack-loose-oids repo t)) threshold)))))
    ("commit-graph"
     (let ((threshold (ngit-maintenance--threshold repo task 100)))
       (or (< threshold 0)
           (and (> threshold 0)
                (progn
                  (require 'ngit-commit-graph)
                  (let* ((objects (ngit--objects-dir repo))
                         (message (and (ngit-config-bool repo "core.commitGraph" t)
                                       (ngit-commit-graph--load-diagnostic
                                        (expand-file-name "info/commit-graph" objects))))
                         (covered (make-hash-table :test 'equal)))
                    (when message (ngit-native-write-stderr message))
                    (dolist (layer (ngit-commit-graph--layers objects))
                      (dolist (oid (nth 2 layer)) (puthash oid t covered)))
                    (>= (seq-count (lambda (entry) (not (gethash (car entry) covered)))
                                    (ngit-commit-graph--commits repo))
                        threshold)))))))
    ((or "gc" "pack-refs") t)))

(defun ngit-maintenance--midx-task (repo command &rest args)
  (condition-case failure
      (ngit-cmd-multi-pack-index repo (cons command args))
    (ngit-fatal
     (let ((message (nth 1 failure)))
       (when (and message (not (string-empty-p message)))
         (ngit-native-write-stderr (concat message "\n"))))
     (ngit--die-with 1 "error: failed to %s multi-pack-index" command))))

(defun ngit-maintenance--unindexed-packs (repo)
  (let* ((midx (ngit--midx-table repo))
         (indexed (and midx (aref midx 0))))
    (seq-remove (lambda (pack)
                  (member (file-name-nondirectory (aref pack 1)) indexed))
                (ngit-repo-packs repo))))

(defun ngit-maintenance--incremental-repack (repo auto)
  (let* ((threshold (if auto (ngit-maintenance--threshold repo "incremental-repack" 10) -1))
         (enabled (ngit-config-bool repo "core.multiPackIndex" t))
         (unindexed (and enabled (> threshold 0)
                         (mapcar (lambda (pack) (aref pack 0))
                                 (ngit-maintenance--unindexed-packs repo)))))
    (when (and enabled (or (< threshold 0)
                           (and (> threshold 0) (>= (length unindexed) threshold))))
      (require 'ngit-multi-pack-index)
      (ngit-maintenance--midx-task repo "write" "--no-progress")
      (ngit-maintenance--midx-task repo "expire" "--no-progress")
      (aset repo 3 nil)
      (ngit--midx-forget repo)
      (let (sizes)
        (dolist (pack (ngit-repo-packs repo))
          (let* ((path (aref pack 0))
                 (size (ngit-native-file-size path)))
            (push size sizes)
            ;; The auto check opens packs absent from the index. Those
            ;; still present are also encountered through the new index.
            (when (member path unindexed) (push size sizes))))
        (let ((batch (1+ (or (cadr (sort sizes #'>)) 0))))
          (ngit-maintenance--midx-task repo "repack" "--no-progress"
                                     (format "--batch-size=%d" batch)))))))

(defun ngit-maintenance--task (repo task auto quiet)
  "Run TASK directly in REPO, after applying automatic thresholds."
  (require 'ngit-maint)
  (when (or (not auto) (equal task "incremental-repack")
            (ngit-maintenance--auto-task-p repo task))
    (pcase task
      ("commit-graph"
       (require 'ngit-commit-graph)
       (condition-case failure
           (ngit-cmd-commit-graph repo '("write" "--reachable" "--split" "--no-progress"))
         (ngit-fatal
          (ngit--die "%s\nerror: failed to write commit-graph" (cadr failure)))))
      ("prefetch"
       (when (seq-some (lambda (entry)
                         (string-match-p "\\`remote\\.[^.]+\\.url\\'" (car entry)))
                       (ngit-config-entries repo))
         (require 'ngit-transport)
         (ngit-cmd-fetch repo '("--all" "--prefetch" "--quiet"))))
      ("loose-objects" (ngit-maintenance--loose-objects repo))
      ("incremental-repack" (ngit-maintenance--incremental-repack repo auto))
      ("pack-refs"
       (when (or (not auto) (ngit-maint--auto-pack-refs-p repo))
         (ngit-cmd-pack-refs repo '("--all" "--prune"))))
      ("gc"
       (prog1
           (ngit-cmd-gc repo (append (and auto '("--auto")) (and quiet '("--quiet"))))
         (aset repo 3 nil)
         (ngit--midx-forget repo)
         (clrhash ngit-native--sizes))))))

(defconst ngit-maintenance--incremental-schedules
  '(("prefetch" . "hourly") ("loose-objects" . "daily")
    ("incremental-repack" . "daily") ("commit-graph" . "hourly") ("pack-refs" . "weekly")))

(defun ngit-maintenance--schedule-rank (frequency)
  (cdr (assoc frequency '(("hourly" . 0) ("daily" . 1) ("weekly" . 2)))))

(defun ngit-maintenance--selected (repo tasks schedule)
  (let* ((incremental (and schedule
                           (equal (ngit-config-get repo "maintenance.strategy") "incremental")))
         (defaults (and incremental ngit-maintenance--incremental-schedules))
         (frequency (ngit-maintenance--schedule-rank schedule)))
    (seq-filter
     (lambda (task)
       (let* ((key (concat "maintenance." task))
              (default-schedule (cdr (assoc task defaults)))
              (rank (and schedule
                         (ngit-maintenance--schedule-rank
                          (or (ngit-config-get repo (concat key ".schedule")) default-schedule)))))
         (and (or tasks
                  (ngit-config-bool repo (concat key ".enabled")
                                    (or default-schedule (and (not incremental) (equal task "gc")))))
              (or (null schedule) (and rank (<= rank frequency))))))
     (or tasks ngit-maintenance--tasks))))

(defun ngit-maintenance--plan-loose-pack (repo oids window depth)
  "Choose pathless reference deltas among OIDS, then put bases before users."
  (let ((plan (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        (groups (make-hash-table :test 'eq))
        (left ngit-pack--delta-work-budget)
        ordered)
    (when (and (> window 0) (> depth 0))
      (dolist (hex oids)
        (let* ((obj (ngit-read-object repo (ngit-unhex hex)))
               (size (length (cdr obj))))
          (when (<= 50 size ngit-pack--delta-search-limit)
            (push (cons hex size) (gethash (car obj) groups)))))
      (maphash
       (lambda (_ entries)
         (let (bases)
           (dolist (entry (sort (nreverse entries) (lambda (a b) (> (cdr a) (cdr b)))))
             (let* ((hex (car entry))
                    (size (cdr entry))
                    (data (cdr (ngit-read-object repo (ngit-unhex hex))))
                    (best nil))
               (dolist (base bases)
                 (let* ((payload (nth 1 base))
                        (cost (+ size (length payload)))
                        (base-depth (nth 2 base)))
                   (when (and (< base-depth depth) (<= cost left))
                     (setq left (- left cost))
                     (let* ((max-size (min (- (/ size 2) ngit-hash-raw)
                                           (if best (length (nth 1 best)) size)))
                            (delta (and (> max-size 0)
                                        (ngit-pack--create-delta payload data max-size))))
                       (when (and delta
                                  (or (not best)
                                      (< (length delta) (length (nth 1 best)))
                                      (and (= (length delta) (length (nth 1 best)))
                                           (< (1+ base-depth) (nth 2 best)))))
                         (setq best (list (car base) delta (1+ base-depth))))))))
               (when best (puthash hex best plan))
               (push (list hex data (or (nth 2 best) 0)) bases)
               (when (> (length bases) window) (setq bases (butlast bases)))))))
       groups))
    (cl-labels ((emit (hex)
                  (unless (gethash hex seen)
                    (let ((base (car (gethash hex plan))))
                      (when base (emit base)))
                    (puthash hex t seen)
                    (push hex ordered))))
      (dolist (hex oids) (emit hex)))
    (cons (nreverse ordered) plan)))

(defun ngit-maintenance--loose-objects (repo)
  "Pack loose objects and remove loose duplicates already in packs."
  (require 'ngit-pack)
  (let ((ngit--replace-disabled t)
        (ngit-pack--compression-level-override
         (ngit-config-compression-level
          repo "pack.compression"
          (ngit-config-compression-level repo "core.compression" 6))))
    (ngit-maint--prune-packed repo nil)
    (let ((loose (seq-take (ngit-pack-loose-oids repo t) 50000)))
      (when loose
        (let* ((base (expand-file-name "pack/loose" (ngit--objects-dir repo)))
               (window (string-to-number (or (ngit-config-get repo "pack.window") "10")))
               (depth (string-to-number (or (ngit-config-get repo "pack.depth") "50")))
               (planned (ngit-maintenance--plan-loose-pack repo loose window depth))
               (ngit-pack--delta-plan (cdr planned))
               (ngit-pack--no-reuse-objects t)
               (sha (ngit-pack-write repo (car planned) base window depth t)))
          (ngit-pack--write-reverse-index repo (concat base "-" sha ".idx"))
          (aset repo 3 nil)
          (ngit--midx-forget repo))))))

(defun ngit-maintenance--parse-task (task selected)
  (unless (member task ngit-maintenance--tasks)
    (ngit--die-with 129 "error: '%s' is not a valid task" task))
  (when (member task selected)
    (ngit--die-with 129 "error: task '%s' cannot be selected multiple times" task))
  task)

(defun ngit-maintenance--run (repo args)
  (catch 'ngit-maintenance-help
    (let ((auto nil) (quiet t) (detach nil) tasks schedule)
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
          (setq arg (concat "--task=" (pop args)))
          (push (ngit-maintenance--parse-task (substring arg 7) tasks) tasks))
         ((string-prefix-p "--task=" arg)
          (push (ngit-maintenance--parse-task (substring arg 7) tasks) tasks))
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
    (ignore detach)
    (when (and schedule (not (ngit-maintenance--schedule-rank schedule)))
      (ngit--die "fatal: unrecognized --schedule argument '%s'" schedule))
    (when (and auto schedule)
      (ngit--die "fatal: use at most one of --auto and --schedule=<frequency>"))
    (let ((status 0))
      (dolist (task (ngit-maintenance--selected repo tasks schedule))
        (let ((result (condition-case failure
                          (ngit-maintenance--task repo task auto quiet)
                        (ngit-fatal
                         (let ((message (nth 1 failure)))
                           (when (and message (not (string-empty-p message)))
                             (ngit-native-write-stderr (concat message "\n"))))
                         1))))
          (when (and (integerp result) (/= result 0))
            (ngit-native-write-stderr (format "error: task '%s' failed\n" task))
            (setq status 1))))
      status))))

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

(declare-function ngit--subcommand-error "ngit-cli" (subcommand usage))

(defun ngit-cmd-maintenance (repo args)
  "Run a maintenance subcommand using ngit's native implementations."
  (let ((sub (pop args)))
    (cond
     ((member sub '("-h" "--help"))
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
      (when (and (equal sub "start") args)
        (let* ((arg (car args))
               (scheduler (cond ((string-prefix-p "--scheduler=" arg) (substring arg 12))
                                ((equal arg "--scheduler") (cadr args)))))
          (when (and scheduler
                     (not (member scheduler '("auto" "crontab" "systemd-timer" "launchctl" "schtasks"))))
            (ngit--die-with 129 "error: unrecognized --scheduler argument '%s'" scheduler))))
      (if args (ngit--die-with 129 "usage: git maintenance %s" sub)
        (if (equal sub "start")
            (progn
              (ngit-maintenance--register repo nil)
              (ngit-maintenance--schedule t))
          (ngit-maintenance--schedule nil))))
     (t (ngit--subcommand-error sub (concat ngit-maintenance--usage "\n"))))))

(provide 'ngit-maintenance)
;;; ngit-maintenance.el ends here
