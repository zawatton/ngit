;;; ngit-filter.el --- External clean and smudge filters -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport-process)
(require 'ngit-worktree)
(require 'ngit-exec-path)
(require 'ngit-hook)
(require 'ngit-rev)

(declare-function syscall-direct "ext:nelisp" (number a b c d e f))
(declare-function ptr-read-u32 "ext:nelisp" (address offset))
(declare-function ptr-write-u32 "ext:nelisp" (address offset value))
(declare-function ptr-read-bytes "ext:nelisp" (address count))
(declare-function ptr-write-bytes "ext:nelisp" (address bytes))

(defvar ngit-filter--processes (make-hash-table :test 'equal))
(define-error 'ngit-filter-io "Filter I/O failed")

(defun ngit-filter--error (format &rest args)
  (ngit-native-write-stderr (concat "error: " (apply #'format format args) "\n")))

(defun ngit-filter--command (template path)
  (let ((start 0) parts hit)
    (while (setq hit (string-search "%" template start))
      (push (substring template start hit) parts)
      (setq start (1+ hit))
      (pcase (and (< start (length template)) (aref template start))
        (?% (push "%" parts) (setq start (1+ start)))
        (?f (push (ngit-transport--shell-quote (decode-coding-string path 'utf-8)) parts)
            (setq start (1+ start)))
        (_ (push "%" parts))))
    (apply #'concat (nreverse (cons (substring template start) parts)))))

(defun ngit-filter--start (repo command)
  (when (ngit-windows-p)
    (ngit--die "fatal: external work tree filters are unsupported on Windows"))
  (ngit-exec-path-setup)
  (let* ((cwd (or (ngit-repo-toplevel repo) default-directory))
         (shell (seq-some (lambda (special) (string-search special command))
                          '("|" "&" ";" "<" ">" "(" ")" "$" "`" "\\" "\"" "'" " " "\t" "\n"
                            "*" "?" "[" "#" "~" "=" "%")))
         (env (ngit-hook--env-apply
               process-environment
               (or ngit-convert-filter-environment (ngit-hook--repository-env repo))))
         (ngit--invocation-directory cwd)
         (program (if shell "/bin/sh"
                    (if (string-search "/" command) (expand-file-name command cwd)
                      (ngit-exec-path-find-command command))))
         (conn (and program
                    (ngit-transport--spawn
                     (if shell (list program "-c" command) (list program))
                     env cwd nil nil (unless shell (list "/bin/sh" program)) t)))
         (failure (if conn (ngit-transport--exec-error conn) 2)))
    (when conn
      (dotimes (i 2)
        (syscall-direct ngit-transport--sys-fcntl (aref conn (+ i 2))
                        ngit-transport--f-setfd ngit-transport--fd-cloexec 0 0 0)))
    (if (not failure) conn
      (when conn (ngit-transport-close conn))
      (cond ((>= failure #x10000)
             (ngit-native-write-stderr
              (format "fatal: cannot chdir to '%s': %s\n" cwd
                      (ngit-transport--errno-string (- failure #x10000)))))
            ((null program)
             (ngit-filter--error "cannot run %s: %s" command (ngit-transport--errno-string failure)))
            (t (ngit-native-write-stderr
                (format "fatal: cannot exec '%s': %s\n" command
                        (ngit-transport--errno-string failure)))))
      nil)))

(defun ngit-filter--io (conn data)
  "Feed DATA to CONN and drain stdout, closing input when done."
  (let ((sent 0) (size (length data)) parts (read-fd (aref conn 3)))
    (ngit-native--with-memory (memory (+ 16 4096 65536))
      (let* ((poll (nl-ffi-memory-address memory))
             (input (+ poll 16))
             (output (+ input 4096)))
        ;; pollfd is an int followed by two shorts (events and revents).
        (ptr-write-u32 poll 4 1)
        (ptr-write-u32 poll 12 4)
        (while (or (>= read-fd 0) (>= (aref conn 2) 0))
          (when (= sent size) (ngit-transport-finish-write conn))
          (let ((write-fd (aref conn 2)))
            (when (or (>= read-fd 0) (>= write-fd 0))
              (ptr-write-u32 poll 0 (logand read-fd #xffffffff))
              (ptr-write-u32 poll 8 (logand write-fd #xffffffff))
              (let ((ready (syscall-direct 7 poll 2 -1 0 0 0)))
                (cond
                 ((= ready -4))
                 ((< ready 0) (signal 'ngit-filter-io (list (- ready))))
                 (t
                  (when (and (>= read-fd 0) (/= (ash (ptr-read-u32 poll 4) -16) 0))
                    (let ((got (ngit-native-fd-read read-fd output 65536)))
                      (cond ((= got -4))
                            ((< got 0) (signal 'ngit-filter-io (list (- got))))
                            ((= got 0) (setq read-fd -1))
                            (t (push (ptr-read-bytes output got) parts)))))
                  (when (and (>= write-fd 0) (/= (ash (ptr-read-u32 poll 12) -16) 0))
                    ;; A pollable pipe can accept this atomic write.
                    (let ((end (min size (+ sent 4096))))
                      (ptr-write-bytes input (substring data sent end))
                      (let ((wrote (ngit-native-fd-write write-fd input (- end sent))))
                        (cond ((= wrote -4))
                              ((= wrote -32) (ngit-transport-finish-write conn))
                              ((< wrote 0) (signal 'ngit-filter-io (list (- wrote))))
                              (t (setq sent (+ sent wrote)))))))))))))))
    (apply #'concat (nreverse parts))))

(defun ngit-filter--single (repo path data template)
  (let* ((command (ngit-filter--command template path))
         (conn (ngit-filter--start repo command))
         result)
    (if (null conn)
        (ngit-filter--error "cannot fork to run external filter '%s'" command)
      (unwind-protect
          (condition-case err
              (setq result (ngit-filter--io conn data))
            (ngit-filter-io
             (ngit-filter--error "cannot feed the input to external filter '%s': %s"
                                 command (ngit-transport--errno-string (cadr err)))))
        (let ((status (ngit-transport-close conn)) (sig (aref conn 7)))
          (when (and sig (not (memq sig '(2 3 13))))
            (ngit-filter--error "%s died of signal %d" command sig))
          (unless (= status 0)
            (ngit-filter--error "external filter '%s' failed %d" template status)
            (setq result nil)))))
    (unless result (ngit-filter--error "external filter '%s' failed" template))
    result))

(defun ngit-filter--pkt (text)
  (let ((bytes (if (multibyte-string-p text) (encode-coding-string text 'utf-8) text)))
    (concat (format "%04x" (+ 4 (length bytes))) bytes)))

(defun ngit-filter--send (conn lines)
  (ngit-transport-write conn (concat (mapconcat #'ngit-filter--pkt lines "") "0000")))

(defun ngit-filter--read-list (conn &optional binary)
  (let (header size entries done)
    (while (not done)
      (setq header (ngit-transport-read conn 4))
      (unless header (signal 'ngit-filter-io '("the remote end hung up unexpectedly")))
      (unless (ngit-hex-p header 4)
        (signal 'ngit-filter-io '("invalid filter packet header")))
      (setq size (string-to-number header 16))
      (cond
       ((= size 0) (setq done t))
       ((or (< size 4) (> size 65520)) (signal 'ngit-filter-io '("invalid filter packet length")))
       (t
        (let ((bytes (ngit-transport-read conn (- size 4))))
          (unless bytes (signal 'ngit-filter-io '("unexpected EOF in filter packet")))
          (push (if binary bytes (string-remove-suffix "\n" bytes)) entries)))))
    (nreverse entries)))

(defun ngit-filter--stop-all ()
  (maphash (lambda (_ state) (ngit-transport-finish-write (car state))) ngit-filter--processes)
  (maphash (lambda (_ state) (ngit-transport-close (car state))) ngit-filter--processes)
  (clrhash ngit-filter--processes))

(add-hook 'kill-emacs-hook #'ngit-filter--stop-all)

(defun ngit-filter--handshake (conn command)
  (ngit-filter--send conn '("git-filter-client\n" "version=2\n"))
  (let ((hello (ngit-filter--read-list conn)))
    (cond
     ((not (equal (car hello) "git-filter-server"))
      (ngit-filter--error "Unexpected line '%s', expected git-filter-server" (car hello))
      nil)
     ((not (equal (cadr hello) "version=2"))
      (ngit-filter--error "Version %s not supported"
                          (string-remove-prefix "version=" (or (cadr hello) "")))
      nil)
     (t
      (ngit-filter--send conn '("capability=clean\n" "capability=smudge\n" "capability=delay\n"))
      (let ((caps (ngit-filter--read-list conn)))
        (dolist (cap caps)
          (unless (member cap '("capability=clean" "capability=smudge" "capability=delay"))
            (ngit--die "fatal: subprocess '%s' requested unsupported capability '%s'"
                       command (string-remove-prefix "capability=" cap))))
        (cons conn (delq nil (list (and (member "capability=clean" caps) 'clean)
                                  (and (member "capability=smudge" caps) 'smudge)))))))))

(defun ngit-filter--start-process (repo command key)
  (let ((conn (ngit-filter--start repo command)) state)
    (if (null conn) (ngit-filter--error "cannot fork to run subprocess '%s'" command)
      (unwind-protect
          (condition-case err
              (progn
                (setq state (ngit-filter--handshake conn command))
                (if state (puthash key state ngit-filter--processes)
                  (ngit-filter--error "initialization for subprocess '%s' failed" command)
                  (ngit-transport-abort conn)
                  (when (aref conn 7)
                    (ngit-filter--error "%s died of signal %d" command (aref conn 7)))))
            (ngit-filter-io (ngit--die "fatal: %s" (cadr err))))
        (unless state (ngit-transport-abort conn))))
    state))

(defun ngit-filter--status (lines &optional prior)
  (dolist (line lines prior)
    (when (string-prefix-p "status=" line) (setq prior (substring line 7)))))

(defun ngit-filter--smudge-metadata (repo)
  (let ((fields
         (or ngit-convert-filter-metadata
             (when ngit-convert-filter-revision
               (let* ((name (car ngit-convert-filter-revision))
                      (ref (car (and name (ngit-dwim-ref repo name))))
                      (target (and ref (ngit-read-ref repo ref)))
                      (oid (or (cdr ngit-convert-filter-revision)
                               (and name (ngit-rev-try-merge-base repo name)))))
                 (ngit-convert-filter-context
                  (if (and target (string-prefix-p "ref: " target)) (substring target 5)
                    (unless (equal ref "HEAD") ref))
                  oid))))))
    (append fields
            (and ngit-convert-filter-blob-data
                 (list (concat "blob=" (ngit-hex (ngit-hash-blob ngit-convert-filter-blob-data))
                               "\n"))))))

(defun ngit-filter--process (repo path data command key direction)
  (let ((state (or (gethash key ngit-filter--processes)
                   (ngit-filter--start-process repo command key))))
    (when (and state (memq direction (cdr state)))
      (let ((conn (car state)) (start 0) (size (length data)) status output)
        (condition-case nil
            (progn
              (ngit-filter--send
               conn (append (list (concat "command=" (symbol-name direction) "\n")
                                  (concat "pathname=" path "\n"))
                            (and (eq direction 'smudge) (ngit-filter--smudge-metadata repo))))
              (while (< start size)
                (let ((end (min size (+ start 65516))))
                  (ngit-transport-write conn (ngit-filter--pkt (substring data start end)))
                  (setq start end)))
              (ngit-transport-write conn "0000")
              (setq status (ngit-filter--status (ngit-filter--read-list conn)))
              (when (equal status "success")
                (setq output (ngit-filter--read-list conn t)
                      status (ngit-filter--status (ngit-filter--read-list conn) status)))
              (cond
               ((equal status "success") (apply #'concat output))
               ((equal status "error") nil)
               ((equal status "abort") (setcdr state (delq direction (cdr state))) nil)
               (t (signal 'ngit-filter-io (list status)))))
          ((ngit-filter-io ngit-fatal)
           (remhash key ngit-filter--processes)
           (ngit-transport-abort conn)
           (ngit-filter--error "external filter '%s' failed" command)
           nil))))))

(defun ngit-filter-apply (repo path data driver direction)
  "Apply DRIVER in DIRECTION to DATA, using the repository's filter config."
  (let* ((prefix (concat "filter." driver "."))
         (process (ngit-config-get repo (concat prefix "process")))
         (command (and (null process)
                       (ngit-config-get repo (concat prefix (symbol-name direction)))))
         (required (ngit-config-bool repo (concat prefix "required") nil))
         (result
          (cond ((and (stringp process) (not (string= process "")))
                 (ngit-filter--process repo path data process
                                       (list (ngit-repo-toplevel repo) driver process) direction))
                ((and (stringp command) (not (string= command "")))
                 (ngit-filter--single repo path data command)))))
    (or result
        (when required
          (if (eq direction 'clean)
              (ngit--die "fatal: %s: clean filter '%s' failed" path driver)
            (ngit--die "fatal: %s: smudge filter %s failed" path driver)))
        data)))

(provide 'ngit-filter)
;;; ngit-filter.el ends here
