;;; ngit-submodule-parallel.el --- clone submodules in parallel -*- lexical-binding: t; -*-

;;; Commentary:

;; "submodule update --jobs N".  At most N clone children run at once and
;; each writes to its own file, so the output of one child stays together.

;;; Code:

(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-filter--io "ngit-filter" (conn data))
(declare-function ngit--flush "ngit-cli" ())
(require 'ngit-submodule-update)

(defconst ngit-submodule--max-jobs 32
  "Upper limit of clone children, whatever the user asks for.")

(defconst ngit-submodule--local-jobs 4
  "Clone children used for local sources when the user chose no number.")

(defun ngit-submodule--jobs (repo options items)
  "Return how many clones of ITEMS may run at once, from OPTIONS or REPO."
  (let ((jobs (plist-get options :jobs)))
    (unless jobs
      (let ((value (ngit-config-get repo "submodule.fetchjobs")))
        (when value
          (let ((number (and (stringp value) (ngit--config-parse-integer value))))
            (unless (and number (not (cdr number)))
              (ngit--die "fatal: bad numeric config value '%s' for 'submodule.fetchjobs': invalid unit"
                         (if (stringp value) value "")))
            (setq jobs (car number))
            (when (< jobs 0)
              (ngit--die "fatal: negative values not allowed for submodule.fetchJobs"))))))
    (setq jobs (cond ((not jobs) (if (ngit-submodule--local-p repo items)
                                     ngit-submodule--local-jobs 1))
                     ((= jobs 0) (max 1 (num-processors)))
                     (t (max 1 jobs))))
    ;; Two submodules that share a git directory, or nest them, must be
    ;; cloned in turn: the second one is checked against the first.
    (if (ngit-submodule--overlap-p items) 1
      (min jobs ngit-submodule--max-jobs))))

(defun ngit-submodule--local-p (repo items)
  "Whether ITEMS are at least two clones, all from this machine."
  (and (cdr items)
       (not (seq-some (lambda (entry) (string-suffix-p ".insteadof" (car entry)))
                      (ngit-config-entries repo)))
       (seq-every-p
        (lambda (item)
          (let ((url (plist-get item :url)))
            (and url
                 (or (string-prefix-p "file://" url)
                     ;; "host:path" and "helper::address" are not paths.
                     (not (string-match-p "\\`[^/]*:" url))))))
        items)))

(defun ngit-submodule--overlap-p (items)
  "Whether two of ITEMS have equal or nested names."
  (let ((names (sort (mapcar (lambda (item)
                               (concat (plist-get (plist-get item :module) :name) "/"))
                             items)
                     #'string<))
        found)
    (while (cdr names)
      (when (string-prefix-p (car names) (cadr names)) (setq found t))
      (setq names (cdr names)))
    found))

(defun ngit-submodule--plan-held (repo item options)
  "Plan the clone of ITEM; return [PLAN MESSAGES EXIT].
Messages are held back so that they appear after those of earlier clones."
  (let ((write (symbol-function 'ngit-native-write-stderr))
        (held nil) (plan nil) (failure nil))
    (unwind-protect
        (progn
          (fset 'ngit-native-write-stderr (lambda (text &rest _) (push text held)))
          (let ((status (catch 'ngit-submodule-exit
                          (condition-case err
                              (setq plan (ngit-submodule--clone-plan
                                          repo (ngit-submodule--clone-options item options)))
                            ;; Left again once earlier clones are reported.
                            (error (setq failure (cons 'signal err))))
                          nil)))
            (when status (setq failure (list 'throw status)))))
      (fset 'ngit-native-write-stderr write))
    (vector plan (nreverse held) failure)))

(defun ngit-submodule--start (args top)
  "Start a child that clones with ARGS; both its streams go to one pipe."
  (ngit--flush)
  (ngit-transport--spawn
   (append (list "/bin/sh" "-c" "exec \"$@\" 2>&1" "ngit-submodule")
           (ngit-submodule-self-command args))
   (ngit--other-repo-environment t) top nil t))

(defun ngit-submodule--clone-parallel (repo items options jobs)
  "Clone the submodules of ITEMS with at most JOBS children.
Results are reported in the order of ITEMS.  As Git, a failed clone is
tried once more after all others; those retries run one at a time."
  (require 'ngit-filter)
  (let ((queue (mapcar (lambda (item) (cons item nil)) items))
        (top (ngit-submodule--top repo))
        (pending nil) (stopped nil))
    (unwind-protect
        (while (or pending queue)
          (while (and queue (not stopped) (< (length pending) jobs)
                      (not (and pending (cdr (car queue)))))
            (let* ((task (pop queue))
                   (held (ngit-submodule--plan-held repo (car task) options))
                   (plan (aref held 0)))
              (setq stopped (aref held 2))
              (setq pending
                    (nconc pending
                           (list (list task held
                                       (and (car plan)
                                            (ngit-submodule--start (car plan) top))))))))
          (pcase-let* ((`(,task ,held ,conn) (pop pending))
                       (`[,plan ,messages ,failure] held)
                       (ok (and plan t)))
            (mapc #'ngit-native-write-stderr messages)
            (pcase failure
              (`(signal ,symbol . ,data) (signal symbol data))
              (`(throw ,status) (throw 'ngit-submodule-exit status)))
            (when conn
              (let (output status)
                (unwind-protect
                    (setq output (ngit-filter--io conn ""))
                  (setq status (ngit-transport-close conn)))
                (ngit-native-write-stderr output)
                (unless (= status 0)
                  (setq ok nil)
                  (ngit-submodule--stderr
                   "fatal: clone of '%s' into submodule path '%s' failed\n"
                   (ngit-submodule-file-name (plist-get (car task) :url))
                   (ngit-submodule--full repo (plist-get (car task) :path))))))
            (if ok
                (funcall (cdr plan))
              (let ((path (ngit-submodule-file-name (plist-get (car task) :path))))
                (when (cdr task)
                  (ngit-submodule--quit
                   1 "Failed to clone '%s' a second time, aborting\n" path))
                (ngit-submodule--stderr "Failed to clone '%s'. Retry scheduled\n" path)
                (setq queue (nconc queue (list (cons (car task) t))))))))
      ;; Reap what is still running after an error.
      (dolist (entry pending)
        (when (nth 2 entry) (ngit-transport-close (nth 2 entry)))))))

(provide 'ngit-submodule-parallel)
;;; ngit-submodule-parallel.el ends here
