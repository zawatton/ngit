;;; ngit-transport-checkout.el --- parallel initial clone checkout -*- lexical-binding: t; -*-

;;; Commentary:

;; A clone starts with an empty index and work tree.  Its entries have no
;; merge conflicts or local files to protect, so independent contiguous runs
;; can be written by forked workers.  The parent alone constructs and commits
;; the index after collecting each entry's exact 40-byte stat block.

;;; Code:

(require 'ngit-reset)
(declare-function ngit-diff-parallel--cpus "ngit-diff-parallel")
(require 'ngit-transport-memory
         (expand-file-name "ngit-transport-memory.el"
                           (file-name-directory
                            (or (and (boundp 'byte-compile-current-file)
                                     byte-compile-current-file)
                                load-file-name buffer-file-name))))

;; Anything the workers cannot prove equal to the serial reset goes serial:
;; `ngit-transport-checkout--plan' refuses it before the start, and a worker
;; that fails or writes a message makes the parent remove what was written and
;; run the ordinary reset, which prints its own messages.

(defvar ngit-transport-checkout-threshold 192
  "Minimum initial-checkout entry count for parallel workers.
Tests may bind this to 1 to force the parallel path.")

(defvar ngit-transport-checkout-workers 8)

(defvar ngit-transport-checkout-per-worker 64
  "Entries that pay for one more worker.")

(defconst ngit-transport-checkout--sys-lseek 8)
(defconst ngit-transport-checkout--sys-pwrite64 18)
(defconst ngit-transport-checkout--sys-dup2 33)
(defconst ngit-transport-checkout--sys-fork 57)
(defconst ngit-transport-checkout--sys-wait4 61)
(defconst ngit-transport-checkout--sys-kill 62)
(defconst ngit-transport-checkout--sys-rmdir 84)
(defconst ngit-transport-checkout--sys-prctl 157)
(defconst ngit-transport-checkout--sys-getppid 110)
(defconst ngit-transport-checkout--sys-exit-group 231)
(defconst ngit-transport-checkout--sys-pipe2 293)
(defconst ngit-transport-checkout--sys-memfd-create 319)

(defun ngit-transport-checkout--single-thread-p ()
  (= (length (directory-files
              (concat "/proc/" (number-to-string (emacs-pid)) "/task")
              nil "\\`[0-9]")) 1))

(defun ngit-transport-checkout--empty-worktree-p (repo)
  (let ((files (directory-files (ngit-repo-toplevel repo) nil nil t)) found)
    (while (and files (not found))
      (unless (member (car files) '("." ".." ".git")) (setq found t))
      (setq files (cdr files)))
    (not found)))

(defun ngit-transport-checkout--heavy-p (repo)
  "Non-nil when REPO's packs are so large that several big files at once
could exceed the memory budget."
  (let ((bytes 0))
    (dolist (pack (ngit-repo-packs repo))
      (setq bytes (+ bytes (ngit-native-file-size (aref pack 0)))))
    (> bytes (* 512 1024 1024))))

(defun ngit-transport-checkout--workers (repo count)
  "How many workers should write COUNT entries of REPO; 1 means serial.
A submodule clone stays serial: others may run beside it.
NGIT_CHECKOUT_WORKERS overrides the choice, for tests."
  (let ((forced (getenv "NGIT_CHECKOUT_WORKERS")))
    (cond
     (forced (max 1 (min 64 (string-to-number forced))))
     ((or (< count ngit-transport-checkout-threshold)
          (string-search "/.git/modules/" (ngit-repo-gitdir repo))
          (and (< count 4096) (ngit-transport-checkout--heavy-p repo)))
      1)
     (t (require 'ngit-diff-parallel)
        (ngit-transport-memory-workers
         (min ngit-transport-checkout-workers
              (ngit-diff-parallel--cpus)
              (max 2 (/ count (max 1 ngit-transport-checkout-per-worker)))))))))

(defun ngit-transport-checkout--bad-name-p (name)
  "Non-nil when path component NAME could reach .git or leave the tree."
  (or (member name '("" "." ".."))
      (and (memq (aref name 0) '(?. ?g ?G))
           (string-match-p "\\`\\(?:\\.git[. ]*\\(?::.*\\)?\\|git~[0-9]+\\)\\'"
                           (downcase name)))))

(defun ngit-transport-checkout--directories (entries)
  "Return the directories that ENTRIES need, parents first.
Signal when a path is unsafe, repeated, or both a file and a directory."
  (let ((files (make-hash-table :test 'equal))
        (dirs (make-hash-table :test 'equal))
        (last "") order)
    (dotimes (i (length entries))
      (let* ((path (aref (aref entries i) 0))
             (cut (length path)))
        (when (gethash path files) (error "repeated path"))
        (puthash path t files)
        (while (and (> cut 0) (/= (aref path (1- cut)) ?/)) (setq cut (1- cut)))
        (when (ngit-transport-checkout--bad-name-p (substring path cut))
          (error "unsafe path"))
        (when (> cut 0)
          (let ((dir (substring path 0 (1- cut))) new)
            (unless (string= dir last)
              (setq last dir)
              (while (and dir (not (gethash dir dirs)))
                (puthash dir t dirs)
                (push dir new)
                (let ((slash (1- (length dir))))
                  (while (and (>= slash 0) (/= (aref dir slash) ?/))
                    (setq slash (1- slash)))
                  (when (ngit-transport-checkout--bad-name-p
                         (substring dir (1+ slash)))
                    (error "unsafe path"))
                  (setq dir (and (> slash 0) (substring dir 0 slash)))))
              (dolist (d new) (push d order)))))))
    (dolist (dir order)
      (when (gethash dir files) (error "file and directory")))
    (nreverse order)))

(defun ngit-transport-checkout--file (file)
  (and (file-regular-p file) (ngit--read-file file)))

(defun ngit-transport-checkout--filter-attribute-p (repo entries)
  "Non-nil when any attribute source of REPO or ENTRIES names a filter."
  (let ((names (lambda (data) (and data (string-search "filter" data))))
        (i 0) found)
    (setq found
          (or (funcall names (ngit-transport-checkout--file
                              (ngit--attr-global-file repo)))
              (funcall names (ngit-transport-checkout--file
                              (expand-file-name "info/attributes"
                                                (ngit-repo-commondir repo))))))
    (while (and (not found) (< i (length entries)))
      (let ((entry (aref entries i)))
        (when (string-suffix-p ".gitattributes" (aref entry 0))
          (setq found (funcall names (cdr (ngit-read-object repo (aref entry 1)))))))
      (setq i (1+ i)))
    found))

(defun ngit-transport-checkout--plan (repo entries)
  "Return the directories to create for ENTRIES, or `serial'."
  (let ((i 0) (count (length entries)))
    (while (and (< i count)
                (memq (aref (aref entries i) 2) '(#o100644 #o100755 #o120000)))
      (setq i (1+ i)))
    (if (or (< i count)
            (not (ngit-config-bool repo "core.symlinks" t))
            (ngit-config-bool repo "core.ignorecase" nil)
            (ngit-config-bool repo "core.protecthfs" nil)
            (ngit-transport-checkout--filter-attribute-p repo entries))
        'serial
      (ngit-transport-checkout--directories entries))))

(defun ngit-transport-checkout--memfd ()
  "Return the descriptor of a new file in memory."
  (ngit-native--with-memory (name 16)
    (let ((address (nl-ffi-memory-address name)))
      (ptr-write-bytes address "ngit-checkout\0")
      (let ((fd (syscall-direct ngit-transport-checkout--sys-memfd-create
                                address 1 0 0 0 0)))
        (when (< fd 0) (error "memfd_create failed (errno %d)" (- fd)))
        fd))))

(defun ngit-transport-checkout--size (fd)
  (syscall-direct ngit-transport-checkout--sys-lseek fd 0 2 0 0 0))

(defun ngit-transport-checkout--queue (chunks)
  "Return a pipe end holding the numbers below CHUNKS, four bytes each."
  (ngit-native--with-memory (memory (+ 8 (* 4 chunks)))
    (let* ((address (nl-ffi-memory-address memory))
           (rc (syscall-direct ngit-transport-checkout--sys-pipe2
                               address #o2000000 0 0 0 0)))
      (when (< rc 0) (error "pipe failed (errno %d)" (- rc)))
      (let ((input (ptr-read-u32 address 0))
            (output (ptr-read-u32 address 4)))
        (dotimes (i chunks) (ptr-write-u32 address (+ 8 (* 4 i)) i))
        (let ((n (ngit-native-fd-write output (+ address 8) (* 4 chunks))))
          (ngit-native-fd-close output)
          (unless (= n (* 4 chunks))
            (ngit-native-fd-close input)
            (error "cannot fill the checkout queue")))
        input))))

(defun ngit-transport-checkout--link-p (entry)
  (= (aref entry 2) #o120000))

(defun ngit-transport-checkout--links (repo entries)
  "Make the symbolic links of ENTRIES once every file is written.
No worker can follow one then, whatever names the file system takes as equal."
  (dotimes (i (length entries))
    (let ((entry (aref entries i)))
      (when (ngit-transport-checkout--link-p entry)
        (aset entry 6 (aref (ngit-checkout-entry repo entry) 6))))))

(defun ngit-transport-checkout--child (parent repo entries width queue results messages)
  "Write the chunks of ENTRIES that QUEUE hands out, then leave.
Stat blocks go to RESULTS; any message goes to MESSAGES."
  (let ((exit-code 1))
    (unwind-protect
        (progn
          (syscall-direct ngit-transport-checkout--sys-dup2 messages 1 0 0 0 0)
          (syscall-direct ngit-transport-checkout--sys-dup2 messages 2 0 0 0 0)
          ;; Die with the parent; PR_SET_PDEATHSIG, SIGKILL.
          (syscall-direct ngit-transport-checkout--sys-prctl 1 9 0 0 0 0)
          (condition-case err
              (when (= (syscall-direct ngit-transport-checkout--sys-getppid
                                       0 0 0 0 0 0)
                       parent)
                (let ((count (length entries))
                      (number (nl-ffi-memory-allocate 8))
                      (output (nl-ffi-memory-allocate (* 40 width)))
                      got)
                  (while (= (setq got (ngit-native-fd-read
                                       queue (nl-ffi-memory-address number) 4))
                            4)
                    (let* ((begin (* width (ptr-read-u32
                                            (nl-ffi-memory-address number) 0)))
                           (end (min count (+ begin width)))
                           (bytes (* 40 (- end begin)))
                           (address (nl-ffi-memory-address output))
                           (i begin))
                      (while (< i end)
                        (let ((entry (aref entries i)))
                          ;; The parent makes the links at the end.
                          (ptr-write-bytes
                           (+ address (* 40 (- i begin)))
                           (aref (if (ngit-transport-checkout--link-p entry) entry
                                   (ngit-checkout-entry repo entry))
                                 6)))
                        (setq i (1+ i)))
                      (unless (= bytes (syscall-direct
                                        ngit-transport-checkout--sys-pwrite64
                                        results address bytes (* 40 begin) 0 0))
                        (error "cannot report stat data"))))
                  (when (= got 0) (setq exit-code 0))))
            (error
             (ngit-native-write-stderr
              (concat (error-message-string err) "\n")))))
      (syscall-direct ngit-transport-checkout--sys-exit-group
                      exit-code 0 0 0 0 0))))

(defun ngit-transport-checkout--wait (pid status)
  "Reap PID; non-nil when it exited successfully."
  (let ((waited -4))
    (while (= waited -4)
      (setq waited (syscall-direct ngit-transport-checkout--sys-wait4
                                   pid status 0 0 0 0)))
    (and (= waited pid) (= (ptr-read-u32 status 0) 0))))

(defun ngit-transport-checkout--write (repo entries workers meanwhile)
  "Write ENTRIES with WORKERS processes, calling MEANWHILE beside them.
Set each entry's stat block and return non-nil when every worker succeeded
without a message."
  (let* ((count (length entries))
         (width (max 1 (min 64 (/ count (* workers 8)))))
         (chunks (/ (+ count width -1) width))
         (status (nl-ffi-memory-allocate 8))
         (parent (emacs-pid))
         fds pids success)
    (unwind-protect
        (let ((queue (ngit-transport-checkout--queue chunks)))
          (push queue fds)
          (let ((results (ngit-transport-checkout--memfd)))
            (push results fds)
            (let ((messages (ngit-transport-checkout--memfd)))
              (push messages fds)
              (dotimes (_ workers)
                (let ((pid (syscall-direct ngit-transport-checkout--sys-fork
                                           0 0 0 0 0 0)))
                  (when (< pid 0) (error "cannot fork checkout worker"))
                  (when (= pid 0)
                    (ngit-transport-checkout--child
                     parent repo entries width queue results messages))
                  (push pid pids)))
              (funcall meanwhile)
              (let ((ok t))
                ;; Reap every child before interpreting any result.
                (while pids
                  (unless (ngit-transport-checkout--wait
                           (car pids) (nl-ffi-memory-address status))
                    (setq ok nil))
                  (setq pids (cdr pids)))
                (when (and ok
                           (= (ngit-transport-checkout--size messages) 0)
                           (= (ngit-transport-checkout--size results) (* 40 count)))
                  (ngit-native--with-memory (memory (* 40 count))
                    (let ((address (nl-ffi-memory-address memory)))
                      (when (= (* 40 count)
                               (ngit-native-fd-pread results address (* 40 count) 0))
                        (dotimes (i count)
                          (aset (aref entries i) 6
                                (ptr-read-bytes (+ address (* 40 i)) 40)))
                        (setq success t)))))))))
      ;; An error left workers behind: stop them before anything else.
      (dolist (pid pids)
        (syscall-direct ngit-transport-checkout--sys-kill pid 9 0 0 0 0))
      (dolist (pid pids)
        (ngit-transport-checkout--wait pid (nl-ffi-memory-address status)))
      (dolist (fd fds) (ngit-native-fd-close fd))
      (nl-ffi-memory-release status))
    success))

(defun ngit-transport-checkout--wipe (repo entries dirs)
  "Remove what a failed parallel attempt left of ENTRIES and DIRS in REPO.
DIRS were made in an empty tree and no path is both a file and a directory, so
no symbolic link of the workers can lie on the way."
  (ngit-wt-setup (ngit-repo-toplevel repo))
  (dotimes (i (length entries))
    (let* ((path (aref (aref entries i) 0))
           (st (ngit-wt-lstat path)))
      (when (and st (/= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
        (ngit-delete-file (ngit-wt-absolute path)))))
  (dolist (dir (reverse dirs))
    (syscall-direct ngit-transport-checkout--sys-rmdir
                    (ngit-wt--set-path dir) 0 0 0 0 0)))

(defun ngit-transport-checkout--parallel (repo index entries workers)
  "Check ENTRIES out into REPO with WORKERS processes and commit INDEX.
Return nil, leaving the work tree empty, when the serial code must do it."
  (let ((ngit--checkout-attr-direction 'index-first)
        (ngit--checkout-attr-cache (make-hash-table :test 'equal))
        (ngit--checkout-leading-cache (make-hash-table :test 'equal))
        (top (ngit-repo-toplevel repo))
        (old (aref index 0))
        lock dirs made done)
    (unwind-protect
        ;; The serial reset runs the same operations again and reports
        ;; whatever failed here.
        (condition-case nil
            (progn
              (aset index 0 entries)
              (aset repo 7 nil)
              (setq dirs (ngit-transport-checkout--plan repo entries))
              (unless (eq dirs 'serial)
                (setq lock (ngit-repo-lock repo (ngit-index-file repo)))
                (ngit-wt-setup top)
                (setq made t)
                (dolist (dir dirs)
                  (ngit-make-directory
                   (expand-file-name (decode-coding-string dir 'utf-8) top)))
                (let ((root (ngit-ct-new))
                      (checked (make-hash-table :test 'eql)))
                  (ngit--flush)
                  (when (ngit-transport-checkout--write
                         repo entries workers
                         (lambda () (ngit-ct-update repo root entries)))
                    (ngit-transport-checkout--links repo entries)
                    (aset index 8 nil)
                    (aset index 9 nil)
                    (ngit-commit-lock
                     lock (ngit-index-bytes repo index entries root checked))
                    (aset repo 6 nil)
                    (setq lock nil done t)))))
          (error nil))
      (unless done
        (when made (ngit-transport-checkout--wipe repo entries dirs))
        (when lock (ngit-unlock lock))
        (aset index 0 old)
        (aset repo 7 nil)))
    done))

(defun ngit-transport-checkout (repo tree)
  "Check out TREE into a freshly initialized REPO.
Use the ordinary hard-reset path unless the empty initial checkout is large
enough, simple enough and the runtime is safe to fork."
  (let* ((index (ngit-read-index repo))
         (changes (and (not (ngit-windows-p))
                       (= (length (aref index 0)) 0)
                       (ngit-diff-tree-index repo tree)))
         ;; One request, before workers are forked.
         (_prefetch (ngit--prefetch-changes repo changes 2))
         (count (length changes))
         (workers (if (= count 0) 1
                    (ngit-transport-checkout--workers repo count))))
    (unless
        (and (> workers 1)
             (not (ngit-sparse-if-enabled repo))
             (ngit-transport-checkout--single-thread-p)
             (ngit-transport-checkout--empty-worktree-p repo)
             (not (seq-some (lambda (change) (= (aref change 2) 0)) changes))
             (let (targets)
               (dolist (change changes)
                 (push (ngit-make-entry
                        (aref change 0) (aref change 3) (aref change 2)
                        (concat (make-string 24 0)
                                (ngit--be32-bytes (aref change 2))
                                (make-string 12 0)))
                       targets))
               ;; The empty-index diff walks the canonical tree depth first,
               ;; which is already index path order.  TARGETS was pushed.
               (ngit-transport-checkout--parallel
                repo index (vconcat (nreverse targets)) workers)))
      (ngit--reset-hard repo tree "HEAD"))))

(provide 'ngit-transport-checkout)

;;; ngit-transport-checkout.el ends here
