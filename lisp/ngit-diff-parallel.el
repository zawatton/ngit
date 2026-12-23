;;; ngit-diff-parallel.el --- lazy parallel patch worker -*- lexical-binding: t; -*-

;;; Commentary:

;; Forked patch computation for large diffs, loaded only when requested.
;; The worker protocol and concurrency policy are shared with ngit-diff.el.

;;; Code:

(require 'ngit-diff)

(defconst ngit-diff-parallel--max 4
  "Most processes, the caller included, that compute one patch run.")

(defun ngit-diff-parallel--cpus ()
  "The number of CPUs in this process's affinity mask (sched_getaffinity)."
  (let* ((owner (nl-ffi-memory-allocate 128))
         (mask (nl-ffi-memory-address owner))
         (n (syscall-direct 204 0 128 mask 0 0 0))
         (count 0) (i 0))
    (while (< i (max n 0))
      (let ((b (ptr-read-u8 mask i)))
        (while (> b 0) (setq count (+ count (% b 2)) b (/ b 2))))
      (setq i (1+ i)))
    (nl-ffi-memory-release owner)
    (max count 1)))

(defvar ngit-diff-parallel--cpu-count nil "Cached `ngit-diff-parallel--cpus'.")

(defun ngit-diff-parallel--shares (n &optional workers)
  "How many processes should compute N patches, or nil to stay serial.
The cheap tests come first: a run pinned to one CPU pays one syscall."
  (let ((mode (ngit-diff--parallel-mode)))
    (and (or workers (not (eq mode 'off)))
         (eq system-type 'gnu/linux)
         (>= n (if (or workers (eq mode 'force)) 2 (or ngit-diff--parallel-least ngit-diff--parallel-min)))
         (or workers (eq mode 'force)
             (>= (or ngit-diff-parallel--cpu-count (setq ngit-diff-parallel--cpu-count (ngit-diff-parallel--cpus))) 2))
         (file-directory-p "/proc/self/fd")
         ;; fork is safe only while this process has one thread.
         (= (length (directory-files (concat "/proc/" (number-to-string (emacs-pid)) "/task")
                                     nil "\\`[0-9]"))
            1)
         (let ((shares (if workers (min workers ngit-diff-parallel--max)
                           (if (eq mode 'force) 3
                         (require 'ngit-transport-memory)
                         (min ngit-diff-parallel--max ngit-diff-parallel--cpu-count (/ n 2)
                              (1+ (ngit-transport-memory-workers ngit-diff-parallel--max)))))))
           (and (>= shares 2) (min shares n))))))

(defun ngit-diff-parallel--item-text (fn item)
  "The output FN emits for ITEM, as one string."
  (let ((ngit--out nil))
    (funcall fn item)
    (apply #'concat (nreverse ngit--out))))

(defun ngit-diff-parallel--take (queue buf)
  "The next item index from pipe QUEUE (read through the 4-byte native
BUF), or nil once it is empty.  All indexes are written before any
reader starts, so each 4-byte read returns one whole index."
  (let ((n -4))
    (while (= n -4) (setq n (syscall-direct 0 queue buf 4 0 0 0)))
    (and (= n 4) (ptr-read-u32 buf 0))))

(defun ngit-diff-parallel--work (fn items queue)
  "Compute the texts of FN for the ITEMS (a vector) taken from QUEUE.
Return a list of (INDEX . TEXT)."
  (let* ((owner (nl-ffi-memory-allocate 4)) (buf (nl-ffi-memory-address owner))
         (done nil) k)
    (while (setq k (ngit-diff-parallel--take queue buf))
      (push (cons k (ngit-diff-parallel--item-text fn (aref items k))) done))
    (nl-ffi-memory-release owner)
    done))

(defun ngit-diff-parallel--child (fn items queue fd)
  "A worker: write the texts of the ITEMS it takes from QUEUE to memfd FD
as INDEX, a space, the length in bytes, a newline and the bytes; exit."
  (let ((code 1))
    (unwind-protect
        (condition-case nil
            (let ((out nil))
              ;; PR_SET_PDEATHSIG SIGKILL: die with an interrupted parent.
              (syscall-direct 157 1 9 0 0 0 0)
              (dolist (r (ngit-diff-parallel--work fn items queue))
                (when (multibyte-string-p (cdr r)) (error "multibyte patch text"))
                ;; OUT ends up in reverse order, each header before its text.
                (push (cdr r) out)
                (push (concat (number-to-string (car r)) " "
                              (number-to-string (length (cdr r))) "\n")
                      out))
              (let ((coding-system-for-write 'no-conversion))
                (write-region (apply #'concat out) nil
                              (concat "/proc/self/fd/" (number-to-string fd)) nil 'silent))
              (setq code 0))
          (error nil))
      (syscall-direct 60 code 0 0 0 0 0))))

(defun ngit-diff-parallel--read (fd texts)
  "Store the texts a worker wrote to memfd FD into the vector TEXTS."
  (let ((data (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally
                 (concat "/proc/self/fd/" (number-to-string fd)))
                (buffer-string)))
        (pos 0))
    (while (< pos (length data))
      (let* ((sp (string-search " " data pos))
             (nl (string-search "\n" data sp))
             (k (string-to-number (substring data pos sp)))
             (len (string-to-number (substring data (1+ sp) nl))))
        (aset texts k (substring data (1+ nl) (+ nl 1 len)))
        (setq pos (+ nl 1 len))))))

(defun ngit-diff-parallel--texts (fn items &optional prewarm own workers)
  "Return the outputs of FN (which emits with `ngit--emit') for ITEMS, as a
vector in ITEMS order, computed by forked workers; nil to run serially.
PREWARM, when given, runs before the fork: what it caches the workers
share, and its diagnostics come out once.  OWN lists indexes of ITEMS
the caller computes itself, first, keeping what it caches: work whose
inputs are in its caches, or will be wanted again (except under
NGIT_DIFF_PARALLEL=force, which shares everything).
Every process, the caller included, takes the next item from a pipe
holding all item indexes, so one large file does not hold back a fixed
share.  Workers fork without exec and return their texts through a memfd
each, so nothing is left behind when a pager quits early.  Any failure,
the caller's included, returns nil and the caller redoes everything serially, so errors
and exit codes are those of a serial run.  FN must only emit output:
whatever else a worker changes is lost.  WORKERS requests a process limit."
  (when (eq (ngit-diff--parallel-mode) 'force) (setq own nil))
  (let ((shares (ngit-diff-parallel--shares (- (length items) (length own)) workers)))
    (when shares
      (when prewarm (funcall prewarm))
      (let* ((items (vconcat items)) (n (length items))
             (mine (make-vector n nil))
             (fds nil) (pids nil) (texts (make-vector n nil)) (ok nil)
             (status-owner (nl-ffi-memory-allocate 8))
             (sa (nl-ffi-memory-address status-owner))
             (queue nil))
        (unwind-protect
            (catch 'ngit-diff--serial
              ;; A non-blocking pipe (pipe2 O_NONBLOCK) holding every index;
              ;; keep only its read end.  Once the write end is closed an
              ;; empty pipe reads as end of file.  A pipe too small for all
              ;; indexes (pipe-user-pages-soft) falls back to serial.
              (when (< (syscall-direct 293 sa #o4000 0 0 0 0) 0)
                (throw 'ngit-diff--serial nil))
              (setq queue (ptr-read-u32 sa 0))
              (let* ((w (ptr-read-u32 sa 4))
                     (owner (nl-ffi-memory-allocate (* 4 n)))
                     (a (nl-ffi-memory-address owner)) (i 0) (done 0) (full nil))
                (dolist (k own) (aset mine k t))
                (let ((m 0))
                  (while (< i n)
                    (unless (aref mine i) (ptr-write-u32 a (* 4 m) i) (setq m (1+ m)))
                    (setq i (1+ i)))
                  (setq n m))
                (while (and (not full) (< done (* 4 n)))
                  (let ((r (syscall-direct 1 w (+ a done) (- (* 4 n) done) 0 0 0)))
                    (cond ((> r 0) (setq done (+ done r)))
                          ((/= r -4) (setq full t)))))
                (syscall-direct ngit-native--sys-close w 0 0 0 0 0)
                (nl-ffi-memory-release owner)
                (setq n (length items))
                (when full (throw 'ngit-diff--serial nil)))
              (let ((share 1))
                (while (< share shares)
                  (let* ((name (ngit-native--buffer-address 3 16))
                         (fd (progn (ptr-write-bytes name "ngit-diff\0")
                                    (syscall-direct ngit-native--sys-memfd-create name 1 0 0 0 0))))
                    (when (< fd 0) (throw 'ngit-diff--serial nil))
                    (push fd fds)
                    (let ((pid (syscall-direct 57 0 0 0 0 0 0)))
                      (cond ((= pid 0) (ngit-diff-parallel--child fn items queue fd))
                            ((< pid 0) (throw 'ngit-diff--serial nil))
                            (t (push pid pids)))))
                  (setq share (1+ share))))
              ;; The caller's own error, like a worker's, must not lose the
              ;; texts before it: git prints those first.
              (condition-case nil
                  (progn
                    (dolist (k own)
                      (aset texts k (ngit-diff-parallel--item-text fn (aref items k))))
                    (dolist (r (ngit-diff-parallel--work fn items queue))
                      (aset texts (car r) (cdr r))))
                (error (throw 'ngit-diff--serial nil)))
              (setq ok t)
              (while pids
                (let ((w -4))
                  (while (= w -4) (setq w (syscall-direct 61 (car pids) sa 0 0 0 0)))
                  (unless (and (= w (car pids)) (= (ptr-read-u32 sa 0) 0)) (setq ok nil)))
                (setq pids (cdr pids)))
              (when ok
                (condition-case nil
                    (dolist (fd fds) (ngit-diff-parallel--read fd texts))
                  (error (setq ok nil)))
                (let ((i 0))
                  (while (< i n)
                    (unless (aref texts i) (setq ok nil))
                    (setq i (1+ i))))))
          ;; Interrupted: no worker may outlive the call.
          (dolist (pid pids)
            (syscall-direct 62 pid 9 0 0 0 0)
            (let ((w -4))
              (while (= w -4) (setq w (syscall-direct 61 pid sa 0 0 0 0)))))
          (when queue (syscall-direct ngit-native--sys-close queue 0 0 0 0 0))
          (dolist (fd fds) (syscall-direct ngit-native--sys-close fd 0 0 0 0 0))
          (nl-ffi-memory-release status-owner))
        (let ((log (getenv "NGIT_DIFF_PARALLEL_LOG")))
          ;; Lets tests see whether the workers ran and succeeded: a
          ;; fallback still prints the right output, only slower.
          (when log
            (let ((coding-system-for-write 'no-conversion))
              (write-region (format "%s %d %d\n" (if ok "ok" "fallback") shares n)
                            nil log t 'silent))))
        (and ok texts)))))


(provide 'ngit-diff-parallel)

;;; ngit-diff-parallel.el ends here
