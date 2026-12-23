;;; ngit-convert.el --- EOL diagnostics and checkout conversion -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-worktree)

(defvar ngit-convert-warning-observer nil)
(defvar ngit-convert--defer-warning nil)

(defun ngit--count-literal (literal data)
  "Count nonoverlapping occurrences of LITERAL in DATA."
  (let ((count 0) (pos 0) (width (length literal)) hit)
    (while (setq hit (string-search literal data pos))
      (setq count (1+ count) pos (+ hit width)))
    count))

(defconst ngit--nonprintables
  (let ((l (list (string 127))) (c 0))
    (while (< c 32)
      (unless (memq c '(8 9 10 13 27 12)) (push (string c) l))
      (setq c (1+ c)))
    l)
  "Bytes convert.c gather_stats counts as non-printable.")

(defun ngit--text-stats (s)
  "Return CRLF, bare CR, NUL, binary and LF-normalized data for S."
  (let* ((crlf (and (string-search "\r\n" s) t))
         (lf-data (if crlf (ngit--strip-crlf s) s))
         (lonecr (and (string-search "\r" lf-data) t))
         (nul (and (string-search "\0" s) t))
         (nonprint 0)
         (eof (and (> (length s) 0) (= (aref s (1- (length s))) 26))))
    (unless (or lonecr nul)
      (dolist (c ngit--nonprintables)
        (setq nonprint (+ nonprint (ngit--count-literal c s))))
      (when eof (setq nonprint (1- nonprint))))
    (list crlf lonecr nul
          (or lonecr nul
              (and (> nonprint 0)
                   (let ((printable (- (length lf-data) (ngit--count-literal "\n" lf-data)
                                       nonprint (if eof 1 0))))
                     (< (ash printable -7) nonprint))))
          lf-data)))

(defun ngit--strip-crlf (data)
  "Return DATA with every CR LF replaced by LF."
  (let ((parts nil) (pos 0) (hit nil))
    (while (setq hit (string-search "\r\n" data pos))
      (push (substring data pos hit) parts)
      (setq pos (1+ hit)))
    (push (substring data pos) parts)
    (apply #'concat (nreverse parts))))

(defun ngit--index-has-crlf-p (repo path)
  (unless ngit-convert-ignore-index-crlf
    (let* ((entries (ngit-index-entries repo))
           (e (ngit-index-lookup entries path)))
      ;; read_blob_data_from_index uses our side during a conflict.
      (when (and e (> (aref e 3) 0))
        (setq e (aref (cdr (ngit-index-group entries (ngit-index-find entries path))) 2)))
      (and e
           (let ((object (ngit-read-object repo (aref e 1))))
             (and (eq (car object) 'blob)
                  (string-match-p "\r" (cdr object))
                  (let ((stats (ngit--text-stats (cdr object))))
                    (and (not (nth 3 stats)) (car stats)))))))))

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

(defun ngit--convert-clean-eol (repo path data flags action)
  (cond
   (flags (ngit--convert-to-git-with-flags repo path data flags action))
   ((memq action '(auto-input auto-crlf))
    (let ((stats (ngit--text-stats data)))
      (if (or (nth 3 stats) (ngit--index-has-crlf-p repo path))
          data
        (nth 4 stats))))
   (t (ngit--strip-crlf data))))

(defun ngit--convert-worktree-eol (data action)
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
    data))

(defun ngit-convert-to-worktree (repo path data &optional stack-reader)
  "Convert stored DATA for PATH to its work tree representation."
  (let* ((eol (string-search "\n" data))
         (attrs (ngit--conversion-path-attrs (or stack-reader #'ngit-attr-stack)
                                             repo path eol))
         (encoding (cdr (assoc "working-tree-encoding" attrs)))
         (filter (cdr (assoc "filter" attrs)))
         (ngit-convert-filter-blob-data (and (stringp filter) (not ngit-convert-filter-no-blob) data)))
    (when (eq encoding 'set)
      (ngit--die "fatal: true/false are no valid working-tree-encodings"))
    (when (eq (cdr (assoc "ident" attrs)) 'set)
      (setq data (ngit-convert-ident data nil)))
    (when eol
      (setq data (ngit--convert-worktree-eol
                  data (ngit--crlf-config-action repo (ngit--crlf-attr-action attrs)))))
    (when (stringp encoding)
      (setq data (ngit-convert-encoding repo path data encoding nil nil)))
    (if (stringp filter) (ngit-filter-apply repo path data filter 'smudge) data)))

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
