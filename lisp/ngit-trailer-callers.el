;;; ngit-trailer-callers.el --- Trailer operations used by porcelain -*- lexical-binding: t; -*-

(require 'ngit-trailers)

(declare-function ngit-ident "ngit-commit" (repo who &optional allow-default))

(defun ngit-trailer-callers--config (repo)
  "Read trailer configuration and the comment prefix for REPO."
  (let* ((config (and repo (ngit-trailers--configuration repo)))
         (defaults (car config)))
    (list (or (cdr (assoc "separators" defaults)) ":")
          (cdr config)
          (if repo (ngit-trailers--comment repo) "#")
          defaults)))

(defun ngit-trailer-callers--partition (message config)
  (ngit-trailers--partition message (nth 0 config) (nth 1 config) (nth 2 config) t))

(defun ngit-trailer-callers-amend (repo message requests)
  "Apply REQUESTS to MESSAGE in command-line order."
  (let* ((config (ngit-trailer-callers--config repo))
         (separators (nth 0 config))
         (aliases (nth 1 config))
         (defaults (nth 3 config))
         (parts (ngit-trailer-callers--partition message config))
         (records (cadr parts)))
    (dolist (alias aliases)
      (when (assoc "command" (cdr alias))
        (setq records (ngit-trailers--apply
                       records (ngit-trailers--record (car alias) separators aliases t)
                       nil defaults separators))))
    (dolist (request requests)
      (let ((record (ngit-trailers--record request separators aliases t)))
        (cond
         ((eq record 'blank-trailer) (setq records (append records (list record))))
         (record (setq records (ngit-trailers--apply records record nil defaults separators))))))
    (setcar (cdr parts) records)
    (ngit-trailers--render parts separators nil nil nil)))

(defun ngit-trailer-callers-record-origin (repo message hex)
  "Append the cherry-pick record for HEX to MESSAGE."
  (let* ((parts (ngit-trailer-callers--partition message (ngit-trailer-callers--config repo)))
         (raw (nth 3 parts)))
    (concat message
            (unless (string-suffix-p "\n" message) "\n")
            (unless (or raw (string-suffix-p "\n\n" message)) "\n")
            "(cherry picked from commit " hex ")\n")))

(defun ngit-trailer-callers-signoff (repo message &optional at-end)
  "Append the committer's signoff to MESSAGE.
When AT-END is non-nil, append after any suffix, as in cherry-pick."
  (let* ((ident (ngit-ident repo "COMMITTER"))
         (line (concat "Signed-off-by: " (substring ident 0 (1+ (string-search ">" ident))) "\n"))
         (parts (ngit-trailer-callers--partition message (ngit-trailer-callers--config repo)))
         (prefix (car parts))
         (suffix (nth 2 parts))
         (raw (nth 3 parts)))
    (cond
     ((and raw (string-suffix-p line raw)
           (or (equal raw line) (string-suffix-p (concat "\n" line) raw)))
      (if at-end (concat (string-trim-right message "[ \t\r\n]+") "\n") message))
     (at-end
      (concat message
              (unless (string-suffix-p "\n" message) "\n")
              (unless (or raw (string-suffix-p "\n\n" message)) "\n")
              line))
     (t
      (concat prefix raw
              (unless (or raw (string-suffix-p "\n\n" prefix))
                (if (string-suffix-p "\n" prefix) "\n" "\n\n"))
              line suffix)))))

(defun ngit-trailer-callers-format (repo message keys only unfold keyonly valueonly separator kv)
  "Format trailers in MESSAGE according to the pretty-print options."
  (let* ((config (ngit-trailer-callers--config repo))
         (separators (car config))
         (parts (ngit-trailer-callers--partition message config))
         (raw (nth 3 parts))
         out)
    (if (not (or keys only unfold keyonly valueonly separator kv))
        (or raw "")
      (dolist (record (cadr parts))
        (if (stringp record)
            (unless (or only keys) (push record out))
          (let ((key (car record))
                (value (string-trim (cadr record))))
            (when (or (null keys) (member (downcase key) keys))
              (when unfold
                (setq value (ngit-trailer-callers--unfold value)))
              (push (cond (keyonly key) (valueonly value)
                          (t (concat key
                                     (or kv (let ((trimmed (string-trim-right key)))
                                              (unless (and (not (string-empty-p trimmed))
                                                           (string-search (substring trimmed -1) separators))
                                                (concat (if (string-empty-p separators) "\0"
                                                          (substring separators 0 1)) " "))))
                                     value)))
                    out)))))
      (concat (mapconcat #'identity (nreverse out) (or separator "\n"))
              (if (and out (null separator)) "\n" "")))))

(defun ngit-trailer-callers--unfold (value)
  (replace-regexp-in-string "\n[ \t]*" " " value))

(defun ngit-trailer-callers-values (repo message keys)
  "Return unfolded trailer values for KEYS in MESSAGE."
  (let ((parts (ngit-trailer-callers--partition message (ngit-trailer-callers--config repo)))
        values)
    (dolist (record (cadr parts))
      (when (and (consp record) (member (downcase (car record)) keys))
        (push (ngit-trailer-callers--unfold (string-trim (cadr record))) values)))
    (nreverse values)))

(defun ngit-trailer-callers-empty-message-p (message)
  "Return non-nil if MESSAGE contains only blank lines and signoffs."
  (seq-every-p (lambda (line)
                 (or (string-match-p "\\`[ \t\r]*\\'" line)
                     (string-prefix-p "Signed-off-by:" line)))
               (split-string message "\n")))

(provide 'ngit-trailer-callers)
;;; ngit-trailer-callers.el ends here
