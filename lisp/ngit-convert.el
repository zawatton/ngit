;;; ngit-convert.el --- EOL diagnostics and checkout conversion -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-worktree)

(defvar ngit-convert-warning-observer nil)
(defvar ngit-convert--defer-warning nil)

(defun ngit--convert-lone-lf-p (data)
  (let ((pos 0) hit)
    (while (and (setq hit (string-search "\n" data pos))
                (> hit 0) (= (aref data (1- hit)) ?\r))
      (setq pos (1+ hit)))
    hit))

(defun ngit--convert-roundtrip-mode (repo flags)
  (unless (eq flags 'renormalize)
    (let ((value (ngit-config-get repo "core.safecrlf")))
      (cond ((or (null value)
                 (and (stringp value) (string-equal (downcase value) "warn"))) 'warn)
            ((ngit--config-boolean-value value "core.safecrlf")
             (if (eq flags 'write) 'die 'warn))))))

(defun ngit--convert-roundtrip (path from to mode)
  (if (eq mode 'die)
      (ngit--die "fatal: %s would be replaced by %s in %s" from to path)
    (let ((message (format "warning: in the working copy of '%s', %s will be replaced by %s the next time Git touches it\n"
                           path from to)))
      (if ngit-convert--defer-warning
          (funcall ngit-convert--defer-warning message)
        (ngit--convert-emit-warning path message)))))

(defun ngit--convert-emit-warning (path message)
  (when ngit-convert-warning-observer
    (funcall ngit-convert-warning-observer path message))
  (ngit-native-write-stderr message))

(defun ngit--convert-to-git-with-flags (repo path data flags action)
  (let* ((auto (memq action '(auto-input auto-crlf)))
         (stats (and auto (ngit--text-stats data))))
    (if (nth 3 stats)
        data
      (let* ((crlf (if auto (car stats) (string-search "\r\n" data)))
             (strip (and crlf (or (not auto)
                                  (eq flags 'renormalize)
                                  (not (ngit--index-has-crlf-p repo path)))))
             (mode (ngit--convert-roundtrip-mode repo flags)))
        (when mode
          (let* ((lone-lf (ngit--convert-lone-lf-p data))
                 (remaining-crlf (and crlf (not strip)))
                 (checkout-crlf
                  (and (memq action '(auto-crlf text-crlf))
                       (or lone-lf strip)
                       (not (and auto remaining-crlf)))))
            (cond ((and crlf (not remaining-crlf) (not checkout-crlf))
                   (ngit--convert-roundtrip path "CRLF" "LF" mode))
                  ((and lone-lf checkout-crlf)
                   (ngit--convert-roundtrip path "LF" "CRLF" mode)))))
        (if strip (if auto (nth 4 stats) (ngit--strip-crlf data)) data)))))

(defun ngit-convert-to-worktree (repo path data &optional attr-reader)
  "Apply Git's checkout EOL conversion to DATA for PATH.
ATTR-READER can supply attributes from the checkout destination index."
  (let ((action (ngit--crlf-action repo path attr-reader)))
    (if (and (memq action '(text-crlf auto-crlf))
             (ngit--convert-lone-lf-p data)
             (or (eq action 'text-crlf)
                 (let ((stats (ngit--text-stats data)))
                   (not (or (car stats) (nth 3 stats))))))
        (let ((parts nil) (pos 0) hit)
          (while (setq hit (string-search "\n" data pos))
            (push (substring data pos hit) parts)
            (push (if (and (> hit 0) (= (aref data (1- hit)) ?\r)) "\n" "\r\n") parts)
            (setq pos (1+ hit)))
          (push (substring data pos) parts)
          (apply #'concat (nreverse parts)))
      data)))

(defun ngit-convert-eol-info (data)
  "Return Git's ls-files --eol content classification for DATA."
  (if (null data) ""
    (let ((stats (ngit--text-stats data))
          (lf (ngit--convert-lone-lf-p data)))
      (cond ((nth 3 stats) "-text")
            ((car stats) (if lf "mixed" "crlf"))
            (lf "lf")
            (t "none")))))

(defun ngit-convert-attr-info (repo path)
  "Return Git's ls-files --eol attribute classification for PATH."
  (let ((action (ngit--crlf-attr-action (ngit-attrs repo path '("text" "crlf" "eol")))))
    (or (cdr (assq action '((binary . "-text") (text . "text")
                            (text-input . "text eol=lf") (text-crlf . "text eol=crlf")
                            (auto . "text=auto") (auto-input . "text=auto eol=lf")
                            (auto-crlf . "text=auto eol=crlf"))))
        "")))

(provide 'ngit-convert)
;;; ngit-convert.el ends here
