;;; ngit-sequencer-strategy.el --- External replay merge strategies -*- lexical-binding: t; -*-

(require 'ngit-editor)
(require 'ngit-exec-path)
(require 'ngit-transport-process)

(defun ngit-seq-strategy-find (name)
  "Find the installed strategy executable for NAME."
  (ngit-exec-path-find-command (concat "git-merge-" name)))

(defun ngit-seq-strategy-exec (repo program options bases head others)
  "Run PROGRAM with merge OPTIONS, BASES, HEAD and the remaining OTHERS."
  (let ((argv (append (list program)
                      (mapcar (lambda (option) (concat "--" option)) options)
                      bases (list "--" head) others)))
    (ngit--flush)
    (prog1 (car (ngit-editor-process repo argv))
      (aset repo 6 nil)
      (aset repo 7 nil))))

(defun ngit-seq-strategy-run (repo name options parent head other)
  "Run the merge strategy NAME for a replay, or return nil if it is absent."
  (let ((program (ngit-seq-strategy-find name)))
    (when program
      (ngit-seq-strategy-exec repo program options (and parent (list parent))
                              head (list other)))))

(provide 'ngit-sequencer-strategy)
