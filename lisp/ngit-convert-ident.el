;;; ngit-convert-ident.el --- Git ident expansion -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-worktree)

(defun ngit-convert-ident (data clean)
  "Collapse or expand Git ident tokens in DATA."
  (let ((start 0) (search 0) parts replacement hit)
    (while (setq hit (string-search "$Id" data search))
      (let* ((after (+ hit 3))
             (next (and (< after (length data)) (aref data after)))
             (end (cond ((eq next ?$) after)
                        ((eq next ?:)
                         (let ((dollar (string-search "$" data (1+ after)))
                               (lf (string-search "\n" data (1+ after))))
                           (and dollar (or (null lf) (< dollar lf)) dollar))))))
        (setq search (if end (1+ end) after))
        (when (and end
                   (or clean (eq next ?$)
                       (not (string-search " "
                                            (substring data (min end (+ after 2))
                                                       (max (min end (+ after 2)) (1- end)))))))
          (unless replacement
            (setq replacement (if clean "$Id$" (concat "$Id: " (ngit-hex (ngit-hash-blob data)) " $"))))
          (push (substring data start hit) parts)
          (push replacement parts)
          (setq start search))))
    (if parts (apply #'concat (nreverse (cons (substring data start) parts))) data)))

(provide 'ngit-convert-ident)
;;; ngit-convert-ident.el ends here
