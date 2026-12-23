;;; transport-memory-guard.el --- run the process-tree fixture -*- lexical-binding: t; -*-

(let ((root (expand-file-name ".." (file-name-directory load-file-name))))
  (push (expand-file-name "lisp" root) load-path)
  (require 'ngit-transport-guard)
  (let ((fixture (expand-file-name "test/transport-memory-fixture.py" root)))
    (kill-emacs
     (ngit-transport-guard
      (ngit-transport-memory-budget)
      (lambda ()
        (ngit-transport-close
         (ngit-transport--spawn (list fixture) process-environment
                                nil 'inherit 'inherit)))))))
