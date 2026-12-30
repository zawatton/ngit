;;; ngit-sequencer-strategy.el --- External replay merge strategies -*- lexical-binding: t; -*-

(require 'ngit-editor)
(require 'ngit-exec-path)

(defun ngit-seq-strategy-run (repo name options parent head other)
  "Run the merge strategy NAME for a replay and return its status.
Return nil if no strategy executable is installed."
  (let* ((command (concat "git-merge-" name))
         (program (ngit-exec-path-find-command command)))
    (when program
      (let ((argv (append (list program)
                          (mapcar (lambda (option) (concat "--" option)) options)
                          (and parent (list parent))
                          (list "--" head other))))
        (ngit--flush)
        (prog1 (car (ngit-editor-process repo argv))
          (aset repo 4 nil))))))

(provide 'ngit-sequencer-strategy)
