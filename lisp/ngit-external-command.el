;;; ngit-external-command.el --- external Git command execution -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded only when an external git-* command is selected, matching
;; execv_dashed_external()'s helper lookup after builtin dispatch.

;;; Code:

(require 'ngit-exec-path)
(require 'ngit-transport-process)

(defun ngit-cli--run-external-command (args)
  "Run external command ARGS with inherited standard streams and argv bytes."
  (ngit-exec-path-setup)
  (let ((program (ngit-cli--external-command-path (car args))))
    (unless program
      (ngit--die "ngit: unsupported command: %s" (car args)))
    (ngit-cli--spawn-inherited (cons program (cdr args)))))

(defun ngit-cli--spawn-inherited (argv)
  "Run ARGV with inherited standard streams and return its exit status."
  (let ((environment process-environment)
        (cwd default-directory))
    (if (and (fboundp 'ngit-windows-p) (ngit-windows-p))
        (progn
          (require 'ngit-windows-process)
          (ngit-win-process-close
           (ngit-win-process-spawn argv environment cwd 'inherit 'inherit nil)))
      (let* ((av (ngit-transport--cstring-vector argv))
             (ev (ngit-transport--cstring-vector environment))
             (cv (ngit-transport--cstring-vector (list cwd)))
             (pid (syscall-direct ngit-transport--sys-fork 0 0 0 0 0 0)))
        (when (= pid 0)
          (when (< (syscall-direct ngit-transport--sys-chdir
                                  (ptr-read-u64 (cdr cv) 0) 0 0 0 0 0) 0)
            (syscall-direct ngit-transport--sys-exit 128 0 0 0 0 0))
          (syscall-direct ngit-transport--sys-execve
                          (ptr-read-u64 (cdr av) 0) (cdr av) (cdr ev) 0 0 0)
          (syscall-direct ngit-transport--sys-exit 127 0 0 0 0 0))
        (nl-ffi-memory-release (car av))
        (nl-ffi-memory-release (car ev))
        (nl-ffi-memory-release (car cv))
        (when (< pid 0) (ngit--die "fatal: fork failed (errno %d)" (- pid)))
        (ngit-transport-close
         (vector ngit-transport--tag pid -1 -1 nil nil))))))

(provide 'ngit-external-command)

;;; ngit-external-command.el ends here
