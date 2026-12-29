;;; ngit-submodule-parallel.el --- clone and check out submodules in parallel -*- lexical-binding: t; -*-

;;; Commentary:

;; "submodule update --jobs N".  At most N clone children run at once and
;; each writes to its own file, so the output of one child stays together.
;;
;; The checkouts of "submodule update" also run side by side when that
;; cannot be told apart from running them in turn.  Checks and reports stay
;; in the order of the submodules; anything else (a fetch, a merge, a hook,
;; a recursion with something to do) waits for the running children and runs
;; alone.

;;; Code:

(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit-filter--io "ngit-filter" (conn data))
(declare-function ngit--flush "ngit-cli" ())
(require 'ngit-submodule-update)
(eval-when-compile (require 'cl-lib))

(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ptr-write-bytes nil (address bytes))
(declare-function syscall-direct "nelisp" (&rest args))
(declare-function ptr-read-u8 "nelisp" (address offset))

(defconst ngit-submodule--max-jobs 32
  "Upper limit of clone children, whatever the user asks for.")

(defconst ngit-submodule--local-jobs 8
  "Most children used for local work when the user chose no number.")

(defun ngit-submodule--cpus ()
  "The number of CPUs in this process's affinity mask (sched_getaffinity)."
  (if (not (eq system-type 'gnu/linux))
      (max 1 (num-processors))
    (let* ((owner (nl-ffi-memory-allocate 128))
           (mask (nl-ffi-memory-address owner))
           (n (syscall-direct 204 0 128 mask 0 0 0))
           (count 0) (i 0))
      (while (< i (max n 0))
        (let ((byte (ptr-read-u8 mask i)))
          (while (> byte 0) (setq count (+ count (% byte 2)) byte (/ byte 2))))
        (setq i (1+ i)))
      (nl-ffi-memory-release owner)
      (max count 1))))

(defun ngit-submodule--default-jobs ()
  (min ngit-submodule--local-jobs (ngit-submodule--cpus)))

(defun ngit-submodule--requested-jobs (repo options)
  "Return the number of jobs that OPTIONS or REPO ask for, or nil."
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
    (cond ((not jobs) nil)
          ((= jobs 0) (max 1 (num-processors)))
          (t (max 1 jobs)))))

(defun ngit-submodule--jobs (repo options items)
  "Return how many clones of ITEMS may run at once, from OPTIONS or REPO."
  (let ((jobs (or (ngit-submodule--requested-jobs repo options)
                  (if (ngit-submodule--local-p repo items)
                      (ngit-submodule--default-jobs) 1))))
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

(defun ngit-submodule--held (function)
  "Call FUNCTION; return [VALUE MESSAGES EXIT].
Messages are held back so that they appear after those of earlier items."
  (let ((write (symbol-function 'ngit-native-write-stderr))
        (held nil) (value nil) (failure nil))
    (unwind-protect
        (progn
          (fset 'ngit-native-write-stderr (lambda (text &rest _) (push text held)))
          (let ((status (catch 'ngit-submodule-exit
                          (condition-case err
                              (setq value (funcall function))
                            ;; Left again once earlier items are reported.
                            (error (setq failure (cons 'signal err))))
                          nil)))
            (when status (setq failure (list 'throw status)))))
      (fset 'ngit-native-write-stderr write))
    (vector value (nreverse held) failure)))

(defun ngit-submodule--leave (failure)
  "Signal or throw again the FAILURE that `ngit-submodule--held' caught."
  (pcase failure
    (`(signal ,symbol . ,data) (signal symbol data))
    (`(throw ,status) (throw 'ngit-submodule-exit status))))

(defun ngit-submodule--plan-held (repo item options)
  (ngit-submodule--held
   (lambda ()
     (ngit-submodule--clone-plan repo (ngit-submodule--clone-options item options)))))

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
            (ngit-submodule--leave failure)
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

;;; Checkouts

(defconst ngit-submodule--walk-limit 200
  "Most trees read to learn whether a commit has a gitlink.")

(defun ngit-submodule--index-gitlinks-p (sub)
  (ngit-with-other-repo
    (seq-some (lambda (entry) (= (aref entry 2) #o160000))
              (aref (ngit-read-index sub) 0))))

(defun ngit-submodule--gitlinks-p (sub oid)
  "Non-nil unless the index of SUB and the commit OID surely have no gitlink."
  (or (ngit-submodule--index-gitlinks-p sub)
      (ngit-with-other-repo
        (or (not (ngit-object-exists-p sub (ngit-unhex oid)))
            (let ((todo (list (ngit-unhex (ngit-peel sub oid 'tree))))
                  (seen 0) (found nil))
              (while (and todo (not found))
                (if (> (setq seen (1+ seen)) ngit-submodule--walk-limit)
                    (setq found t)
                  (dolist (entry (ngit-parse-tree
                                  (cdr (ngit-read-object sub (pop todo)))))
                    (cond ((equal (car entry) "160000") (setq found t))
                          ((equal (car entry) "40000")
                           (push (nth 2 entry) todo))))))
              found)))))

(defun ngit-submodule--hooked-p (sub)
  "Whether a checkout in SUB would run a hook."
  (ngit-submodule--keeping-config
    (ngit-with-other-repo
      (let ((root (aref (ngit--hook-root-info sub) 0)))
        (and root
             (seq-some (lambda (name) (file-executable-p (expand-file-name name root)))
                       '("post-checkout" "reference-transaction"
                         "post-index-change")))))))

(defun ngit-submodule--checkout-possible-p (sub oid)
  "Whether SUB has the commit OID and no index lock."
  (and (not (file-exists-p (expand-file-name "index.lock" (ngit-repo-gitdir sub))))
       (ngit-with-other-repo (ngit-object-exists-p sub (ngit-unhex oid)))))

(defun ngit-submodule--checkout-plan (repo item options)
  "Check ITEM and say how it can be updated beside others.
Return (checkout . ARGUMENTS), `current' when there is nothing to do, or
`barrier' when it has to run alone."
  (pcase-let* ((`(,sub ,mode ,current)
                (ngit-submodule--update-check repo item options))
               (oid (plist-get item :oid))
               (recursive (plist-get options :recursive))
               (directory (ngit-submodule--full repo (plist-get item :path))))
    (cond
     ((not (or (plist-get options :force) (not (equal oid current))))
      (if (and recursive (ngit-submodule--index-gitlinks-p sub)) 'barrier 'current))
     ((and (equal mode "checkout")
           ;; What makes checkout fatal stops the later ones: run it alone.
           (ngit-submodule--checkout-possible-p sub oid)
           (or (plist-get options :no-fetch)
               (ngit-submodule--reachable-p directory sub oid))
           (not (and recursive
                     (condition-case nil
                         (ngit-submodule--gitlinks-p sub oid)
                       ;; A damaged repository: the serial path reports it.
                       (error t))))
           (not (ngit-submodule--hooked-p sub)))
      (cons 'checkout (ngit-submodule--checkout-arguments options oid current)))
     (t 'barrier))))

(defun ngit-submodule--memfd ()
  "Return the descriptor of a new file in memory; children do not inherit it."
  (let ((name (ngit-native--buffer-address 3 16)))
    (ptr-write-bytes name "ngit-submodule\0")
    (let ((fd (syscall-direct ngit-native--sys-memfd-create name 1 0 0 0 0)))
      (when (< fd 0) (ngit--die "fatal: memfd_create failed (errno %d)" (- fd)))
      fd)))

(defun ngit-submodule--start-checkout (directory args files)
  "Run ngit with ARGS in DIRECTORY; its streams go to FILES, two descriptors.
Files, not pipes: a process that a filter leaves behind cannot block us."
  (ngit--flush)
  (let ((own (format "/proc/%d/fd/" (syscall-direct 39 0 0 0 0 0 0))))
    (ngit-transport--spawn
     (append (list "/bin/sh" "-c" "o=$1 e=$2; shift 2; exec \"$@\" >\"$o\" 2>\"$e\""
                   "ngit-submodule"
                   (concat own (number-to-string (car files)))
                   (concat own (number-to-string (cdr files))))
             (ngit-submodule-self-command args))
     (cons "GIT_DIR=.git" (ngit--other-repo-environment t))
     directory 'inherit t)))

(defun ngit-submodule--take-output (fd)
  "Return the bytes written to the memory file FD and close it."
  (unwind-protect
      (ngit--read-file (format "/proc/self/fd/%d" fd))
    (ngit-native-fd-close fd)))

(defun ngit-submodule--update-serial (repo items options)
  (let ((status 0))
    (dolist (item items)
      (let ((code (ngit-submodule--update-one repo item options)))
        (when (= code 128) (ngit-submodule--quit 128))
        (unless (= code 0) (setq status code))))
    status))

(defun ngit-submodule--update-all (repo items options)
  "Bring the submodules of ITEMS to their commits; return the status."
  (let ((jobs (if (and (cdr items)
                       ;; The children are started through /bin/sh.
                       (eq system-type 'gnu/linux)
                       (not (plist-get options :remote))
                       (not (ngit-submodule--overlap-p items)))
                  (min (or (ngit-submodule--requested-jobs repo options)
                           (ngit-submodule--default-jobs))
                       ngit-submodule--max-jobs)
                1)))
    (if (< jobs 2)
        (ngit-submodule--update-serial repo items options)
      (ngit-submodule--update-parallel repo items options jobs))))

(defun ngit-submodule--update-parallel (repo items options jobs)
  "Like `ngit-submodule--update-serial', with at most JOBS checkouts at once."
  (let ((status 0)
        ;; [ITEM MESSAGES CONNECTION (STDOUT . STDERR)], oldest first.
        (pending nil) (running 0))
    (cl-labels
        ((note-result (code)
           (when (= code 128) (ngit-submodule--quit 128))
           (unless (= code 0) (setq status code)))
         (finish ()
           (pcase-let ((`[,item ,messages ,conn ,files] (car pending)))
             (mapc #'ngit-native-write-stderr messages)
             (if (not conn)
                 (setq pending (cdr pending))
               (let ((code (ngit-transport-close conn))
                     (errors (ngit-submodule--take-output (cdr files)))
                     (output (ngit-submodule--take-output (car files))))
                 (setq pending (cdr pending)
                       running (1- running))
                 (ngit--flush)
                 (ngit-native-write-stderr errors)
                 (unless (equal output "")
                   (ngit--emit output)
                   (ngit--flush))
                 (let ((result (ngit-submodule--checkout-report
                                item options "checkout" (plist-get item :oid) code)))
                   ;; Does nothing without a gitlink, as was predicted.
                   (when (and (= result 0) (plist-get options :recursive))
                     (setq result (ngit-submodule--recurse
                                   (ngit-submodule--full repo (plist-get item :path))
                                   (plist-get item :display) options
                                   (plist-get options :quiet))))
                   (note-result result))))))
         (drain ()
           (while pending (finish))))
      (unwind-protect
          (progn
            (dolist (item items)
              (pcase-let ((`[,plan ,messages ,failure]
                           (ngit-submodule--held
                            (lambda ()
                              (ngit-submodule--checkout-plan repo item options)))))
                (cond
                 (failure
                  (drain)
                  (mapc #'ngit-native-write-stderr messages)
                  (ngit-submodule--leave failure))
                 ((eq plan 'barrier)
                  ;; The serial code checks again and prints for itself.
                  (drain)
                  (note-result (ngit-submodule--update-one repo item options)))
                 ((eq plan 'current)
                  (if pending
                      (setq pending
                            (nconc pending (list (vector item messages nil nil))))
                    (mapc #'ngit-native-write-stderr messages)))
                 (t
                  (while (>= running jobs) (finish))
                  (let* ((files (cons (ngit-submodule--memfd) (ngit-submodule--memfd)))
                         (conn (ngit-submodule--start-checkout
                                (ngit-submodule--full repo (plist-get item :path))
                                (cdr plan) files)))
                    (setq pending
                          (nconc pending (list (vector item messages conn files)))
                          running (1+ running)))))))
            (drain))
        ;; Reap what is still running after an error.
        (dolist (entry pending)
          (when (aref entry 2)
            (ngit-transport-close (aref entry 2))))))
    status))

(provide 'ngit-submodule-parallel)
;;; ngit-submodule-parallel.el ends here
