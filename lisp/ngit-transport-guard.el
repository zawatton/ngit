;;; ngit-transport-guard.el --- Linux transport supervision -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ngit-native)
(require 'ngit-transport-process)
(require 'ngit-transport-memory)

(declare-function syscall-direct nil (number a b c d e f))
(declare-function ptr-read-u8 nil (address offset))
(declare-function ptr-read-u32 nil (address offset))
(declare-function ptr-read-u64 nil (address offset))
(declare-function ptr-write-u8 nil (address offset value))
(declare-function ptr-write-u32 nil (address offset value))
(declare-function ptr-write-u64 nil (address offset value))

(defun ngit-guard--checked (number a b c d e f)
  (let ((result (syscall-direct number a b c d e f)))
    (when (< result 0)
      (error "fatal: transport supervisor syscall %d: errno %d" number (- result)))
    result))

(defun ngit-guard--cap ()
  ;; prlimit64: lower RLIMIT_AS without raising either inherited limit.
  (ngit-native--with-memory (limits 16)
    (let ((address (nl-ffi-memory-address limits))
          (cap 8589934592))
      (ngit-guard--checked 302 0 9 0 address 0 0)
      (dotimes (i 2)
        (let ((value (ptr-read-u64 address (* i 8))))
          (when (or (< value 0) (> value cap))
            (ptr-write-u64 address (* i 8) cap))))
      (ngit-guard--checked 302 0 9 address 0 0 0))))

(defun ngit-guard--proc (pid file)
  (condition-case err
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally (format "/proc/%d/%s" pid file))
        (buffer-string))
    (file-error
     ;; A process may exit during any read. The caller checks its identity.
     ;; One of its threads may too, so check the directory that held FILE.
     (if (or (equal file "smaps_rollup")
             (not (file-exists-p
                   (directory-file-name
                    (file-name-directory (format "/proc/%d/%s" pid file))))))
         nil
       (signal (car err) (cdr err))))))

(defun ngit-guard--identity (pid)
  (let* ((data (ngit-guard--proc pid "stat"))
         (end (and data (cl-position ?\) data :from-end t)))
         (fields (and end (split-string (substring data (+ 2 end)) " " t))))
    (when (and (>= (length fields) 20) (not (equal (car fields) "Z")))
      (cons (string-to-number (nth 1 fields)) (string-to-number (nth 19 fields))))))

(defun ngit-guard--children (pid)
  "List the children of each thread of PID."
  (let (pids)
    (dolist (tid (condition-case nil
                     (directory-files (format "/proc/%d/task" pid) nil "\\`[0-9]+\\'" t)
                   (file-error nil)))
      (dolist (child (split-string (or (ngit-guard--proc pid (format "task/%s/children" tid))
                                       "")
                                   " " t))
        (push (string-to-number child) pids)))
    pids))

(defun ngit-guard--tree (self known)
  "List (PID . START) of the descendants of SELF, and of KNOWN ones still alive.
The kernel may omit a child from its list while a sibling exits.  The next
sample finds it, and SELF adopts orphans and waits until none is left."
  (if (not (file-exists-p (format "/proc/%d/task/%d/children" self self)))
      (ngit-guard--scan self known)
    (let ((seen (make-hash-table :test 'eql)) (pending (list self)) owned)
      (puthash self t seen)
      (while pending
        (dolist (pid (ngit-guard--children (pop pending)))
          (unless (gethash pid seen)
            (puthash pid t seen)
            (let ((identity (ngit-guard--identity pid)))
              (when identity
                (push (cons pid (cdr identity)) owned)
                (push pid pending))))))
      (dolist (entry known)
        (unless (gethash (car entry) seen)
          (let ((identity (ngit-guard--identity (car entry))))
            (when (and identity (= (cdr entry) (cdr identity)))
              (push entry owned)))))
      owned)))

(defun ngit-guard--scan (self known)
  "Like `ngit-guard--tree', for kernels without /proc/PID/task/TID/children."
  (let ((all (make-hash-table :test 'eql)) (owned nil) changed)
    (dolist (path (directory-files "/proc" nil "\\`[0-9]+\\'" t))
      (let* ((pid (string-to-number path))
             (identity (and (/= pid self) (ngit-guard--identity pid))))
        (when identity (puthash pid identity all))))
    (dolist (entry known)
      (let ((identity (gethash (car entry) all)))
        (when (and identity (= (cdr entry) (cdr identity)))
          (push entry owned)
          (remhash (car entry) all))))
    (setq changed t)
    (while changed
      (setq changed nil)
      (maphash (lambda (pid identity)
                 (when (or (= (car identity) self) (assq (car identity) owned))
                   (push (cons pid (cdr identity)) owned)
                   (setq changed t)))
               all)
      (dolist (entry owned) (remhash (car entry) all)))
    owned))

(defun ngit-guard--usage (members)
  (let ((pss 0) (rss 0) (complete t))
    (dolist (member members)
      (let* ((pid (car member))
             (resident (ngit-guard--proc pid "statm"))
             (rollup (ngit-guard--proc pid "smaps_rollup"))
             (identity (ngit-guard--identity pid)))
        (when (and identity (= (cdr identity) (cdr member)))
          (unless resident (error "fatal: cannot read transport RSS for %d" pid))
          (setq rss (+ rss (* 4096 (string-to-number (nth 1 (split-string resident))))))
          (if (and rollup (string-match "^Pss:[ \t]+\\([0-9]+\\)" rollup))
              (setq pss (+ pss (* 1024 (string-to-number (match-string 1 rollup)))))
            (setq complete nil)))))
    (if complete (cons pss "pss") (cons rss "rss-upper-bound"))))

(defun ngit-guard--signal (members signal)
  (dolist (member members)
    (let* ((pid (car member)) (fd (syscall-direct 434 pid 0 0 0 0 0)))
      (cond
       ((= fd -3)) ; exited before pidfd_open
       ((< fd 0) (error "fatal: cannot open transport pidfd: errno %d" (- fd)))
       (t
        (unwind-protect
            (let ((identity (ngit-guard--identity pid)))
              (when (and identity (= (cdr identity) (cdr member)))
                (let ((rc (syscall-direct 424 fd signal 0 0 0 0)))
                  (unless (memq rc '(0 -3))
                    (error "fatal: cannot signal transport process: errno %d" (- rc))))))
          (ngit-native-fd-close fd)))))))

(defun ngit-guard--pause (address)
  (ptr-write-u64 address 0 0)
  (ptr-write-u64 address 8 50000000)
  (syscall-direct 35 address 0 0 0 0 0))

(defun ngit-guard--sleep (address worker-fd control)
  "Wait 50 ms, or until the worker exits or CONTROL has news."
  (ptr-write-u32 address 0 worker-fd)
  (ptr-write-u32 address 4 1)
  (ptr-write-u32 address 8 control)
  (ptr-write-u32 address 12 1)
  (syscall-direct 7 address 2 50 0 0 0))

(defun ngit-guard--wait (pid status options)
  (let ((rc -4))
    (while (= rc -4)
      (setq rc (syscall-direct 61 pid status options 0 0 0)))
    rc))

;; wait4 reports ECHILD when no descendant is left, which needs no /proc scan.
(defun ngit-guard--leftovers (self known address)
  "After the worker exited, return the live descendants of SELF."
  (let ((pid 1))
    (while (> pid 0)
      (setq pid (ngit-guard--wait -1 address 1)))
    (cond ((= pid 0) (ngit-guard--tree self known))
          ((= pid -10) nil)
          (t (error "fatal: transport reap failed: errno %d" (- pid))))))

(defun ngit-guard--watch (parent self worker budget address control)
  ;; The first memory sample waits for one sleep: reading smaps_rollup while
  ;; the worker starts competes with it, and short commands finish before.
  (let ((worker-fd (ngit-guard--checked 434 worker 0 0 0 0 0)) known result slept)
    (unwind-protect
        (while (not result)
          (let* ((pid (ngit-guard--wait worker address 1))
                 (notice (ngit-native-fd-read control (+ address 32) 1)))
            (cond
             ((= notice 1)
              (let ((signal (ptr-read-u8 address 32)))
                (setq known (ngit-guard--tree self known))
                (ngit-guard--signal known signal)
                (setq result (+ 128 signal))))
             ((or (= notice 0) (/= (syscall-direct 110 0 0 0 0 0 0) parent))
              (setq result 137))
             ((not (memq notice '(-4 -11)))
              (error "fatal: transport signal pipe failed: errno %d" (- notice)))
             ((= pid worker)
              (setq result (ngit-transport--status (ptr-read-u32 address 0))
                    known (ngit-guard--leftovers self known address))
              (when known
                (ngit-native-write-stderr
                 "fatal: transport exited leaving descendants; terminating owned tree\n")
                (when (= result 0) (setq result 1))))
             ((< pid 0) (error "fatal: transport wait failed: errno %d" (- pid)))
             ((not slept)
              (setq slept t)
              (ngit-guard--sleep address worker-fd control))
             (t
              (setq known (ngit-guard--tree self known))
              (let* ((origin (ngit-guard--identity parent))
                     (mine (ngit-guard--identity self))
                     (used (ngit-guard--usage
                            (append (and origin (list (cons parent (cdr origin))))
                                    (cons (cons self (cdr mine)) known)))))
                (if (> (car used) (* budget 1048576))
                    (progn
                      (ngit-native-write-stderr
                       (format "fatal: aggregate transport memory budget exceeded: %.1f MiB %s > %d MiB\n"
                               (/ (car used) 1048576.0) (cdr used) budget))
                      (setq result 137))
                  (ngit-guard--sleep address worker-fd control)))))))
      (ngit-native-fd-close worker-fd)
      ;; As subreaper, keep adopting children until wait4 reports ECHILD.
      (let ((signal 15) (waiting t))
        (while waiting
          (let ((pid (ngit-guard--wait -1 address 1)))
            (cond
             ((= pid -10) (setq waiting nil))
             ((< pid 0) (error "fatal: transport reap failed: errno %d" (- pid)))
             ((= pid 0)
              (setq known (ngit-guard--tree self known))
              (ngit-guard--signal known signal)
              (setq signal 9)
              (ngit-guard--pause address)))))))
    result))

(defun ngit-guard--foreground (watcher signal-fd control address)
  ;; Sleep until a signal arrives or the watchdog has finished reaping.
  (let ((watcher-fd (syscall-direct 434 watcher 0 0 0 0 0))
        (pid 0) sent)
    (unwind-protect
        (progn
          (ptr-write-u32 address 0 signal-fd)
          (ptr-write-u32 address 4 1)
          ;; Without a pidfd (-1 is ignored by poll), look every 5 ms.
          (ptr-write-u32 address 8 (if (< watcher-fd 0) #xffffffff watcher-fd))
          (ptr-write-u32 address 12 1)
          (while (= pid 0)
            (syscall-direct 7 address 2 (if (< watcher-fd 0) 5 -1) 0 0 0)
            (when (and (not sent)
                       (= 128 (ngit-native-fd-read signal-fd (+ address 32) 128)))
              (ptr-write-u8 address 32 (ptr-read-u32 address 32))
              (unless (= 1 (ngit-native-fd-write control (+ address 32) 1))
                (error "fatal: cannot relay transport signal"))
              ;; Later signals stay pending until the mask is restored.
              (ptr-write-u32 address 0 #xffffffff)
              (setq sent t))
            (setq pid (ngit-guard--wait watcher (+ address 160) 1))))
      (when (>= watcher-fd 0) (ngit-native-fd-close watcher-fd)))
    (unless (= watcher pid) (error "fatal: cannot wait for the transport watchdog"))
    (ngit-transport--status (ptr-read-u32 address 160))))

(declare-function ngit-clone--remove "ngit-transport" (path existed))
(declare-function ngit-clone--checkout-warning "ngit-transport" ())

(defun ngit-guard--clean (fd)
  "Act on the last state in FD once no process of the command is left."
  (ngit-native--with-memory (memory 65536)
    (let* ((address (nl-ffi-memory-address memory))
           (size (ngit-native-fd-read fd address 65536)))
      (when (> size 0)
        (let* ((records (split-string (ngit-native--read-out address size) "\0\0" t))
               (fields (split-string (car (last records)) "\0" t)))
          (cond
           ((equal (car fields) "checkout")
            (require 'ngit-transport)
            (ngit-native-write-stderr (concat (ngit-clone--checkout-warning) "\n")))
           ((equal (car fields) "remove")
            (require 'ngit-transport)
            (dolist (field (cdr fields))
              (ngit-clone--remove (decode-coding-string (substring field 1) 'utf-8)
                                  (eq (aref field 0) ?1))))))))))

(defun ngit-transport-guard (budget command)
  "Run COMMAND with BUDGET MiB under a watchdog that outlives this PID."
  (let ((parent (syscall-direct 39 0 0 0 0 0 0)))
    (ngit-native--with-memory (memory 168)
      (let* ((address (nl-ffi-memory-address memory))
             (mask (+ address 16)) (old (+ address 24))
             signal-fd input output watcher junk-input junk-output)
        ;; Block HUP, INT and TERM until the worker is detached.
        (ptr-write-u64 mask 0 #x4003)
        (ngit-guard--checked 14 0 mask old 8 0 0)
        (unwind-protect
            (progn
              (setq signal-fd (ngit-guard--checked 289 -1 mask 8 #o2004000 0 0))
              (ngit-guard--checked 293 address #o2004000 0 0 0 0)
              (setq input (ptr-read-u32 address 0)
                    output (ptr-read-u32 address 4))
              (ngit-guard--checked 293 address #o2004000 0 0 0 0)
              (setq junk-input (ptr-read-u32 address 0)
                    junk-output (ptr-read-u32 address 4)
                    watcher (ngit-guard--checked 57 0 0 0 0 0 0))
              (if (= watcher 0)
                  (condition-case err
                      (let ((self (ngit-guard--checked 112 0 0 0 0 0 0)))
                        (ngit-native-fd-close output)
                        (ngit-native-fd-close signal-fd)
                        (ngit-native-fd-close junk-input)
                        (ngit-guard--checked 157 36 1 0 0 0 0)
                        ;; Check pidfd support before the first worker exists.
                        (let ((fd (ngit-guard--checked 434 self 0 0 0 0 0)))
                          (unwind-protect
                              (ngit-guard--checked 424 fd 0 0 0 0 0)
                            (ngit-native-fd-close fd)))
                        (ngit-guard--cap)
                        (when (/= parent (syscall-direct 110 0 0 0 0 0 0))
                          (kill-emacs 137))
                        (let ((worker (ngit-guard--checked 57 0 0 0 0 0 0)))
                          (if (= worker 0)
                              (progn
                                (ngit-native-fd-close input)
                                (ngit-guard--checked 14 2 old 0 8 0 0)
                                (setq ngit-transport-junk-fd junk-output)
                                (kill-emacs (funcall command)))
                            (kill-emacs (ngit-guard--watch
                                         parent self worker budget address input)))))
                    (error (ngit-native-write-stderr (concat (error-message-string err) "\n"))
                           (kill-emacs 2)))
                (ngit-native-fd-close input)
                (setq input nil)
                (prog1 (ngit-guard--foreground watcher signal-fd output address)
                  (ngit-guard--clean junk-input))))
          (dolist (fd (list input output signal-fd junk-input junk-output))
            (when fd (ngit-native-fd-close fd)))
          (ngit-guard--checked 14 2 old 0 8 0 0))))))

(provide 'ngit-transport-guard)
;;; ngit-transport-guard.el ends here
