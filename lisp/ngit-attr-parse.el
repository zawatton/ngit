;;; ngit-attr-parse.el --- Parse Git attribute files -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-match)

(defun ngit--parse-attr-states (fields)
  (let ((states nil))
    (dolist (f fields)
      (push (cond ((string-prefix-p "-" f) (cons (substring f 1) 'unset))
                  ((string-prefix-p "!" f) (cons (substring f 1) 'unspecified))
                  ((string-match "\\`\\([^=]+\\)=\\(.*\\)\\'" f)
                   (cons (match-string 1 f) (match-string 2 f)))
                  (t (cons f 'set)))
            states))
    (nreverse states)))

(defun ngit--attr-unquote (line)
  "C-unquote LINE's initial pattern, returning (PATTERN . END) or nil."
  (let ((position 1) (parts nil) (done nil) (valid t) quote slash end)
    (while (and valid (not done))
      (setq quote (string-search "\"" line position)
            slash (string-search "\\" line position)
            end (if (and slash (or (not quote) (< slash quote))) slash quote))
      (if (not end) (setq valid nil)
        (push (substring line position end) parts)
        (setq position (1+ end))
        (if (equal end quote) (setq done t)
          (if (>= position (length line)) (setq valid nil)
            (let* ((c (aref line position))
                   (escape (assq c '((?a . 7) (?b . 8) (?f . 12) (?n . 10)
                                     (?r . 13) (?t . 9) (?v . 11) (?\\ . 92) (?\" . 34)))))
              (cond (escape (push (unibyte-string (cdr escape)) parts)
                            (setq position (1+ position)))
                    ((and (<= ?0 c) (<= c ?3) (< (+ position 2) (length line))
                          (<= ?0 (aref line (1+ position))) (<= (aref line (1+ position)) ?7)
                          (<= ?0 (aref line (+ position 2))) (<= (aref line (+ position 2)) ?7))
                     (push (unibyte-string (string-to-number (substring line position (+ position 3)) 8)) parts)
                     (setq position (+ position 3)))
                    (t (setq valid nil))))))))
    (and valid done (cons (apply #'concat (nreverse parts)) position))))

(defun ngit--attr-name-p (name)
  (and (not (string-prefix-p "-" name))
       (not (string-match-p "[^A-Za-z0-9_.-]" name))))

(defun ngit--parse-attr-data (data base &optional source)
  "Parse one attribute source into rules, macros, names and diagnostics."
  (let (pats macros names diagnostics (number 0))
    (dolist (raw (split-string data "\n"))
      (setq number (1+ number))
      (let* ((line (string-trim-left (if (string-suffix-p "\r" raw) (substring raw 0 -1) raw) "[ \t]+"))
             (quoted (and (string-prefix-p "\"" line) (ngit--attr-unquote line)))
             (fields (split-string (if quoted (substring line (cdr quoted)) line) "[ \t]+" t))
             (pat (if quoted (car quoted) (pop fields))))
        (when quoted
          (let ((nul (string-search (unibyte-string 0) pat)))
            (when nul (setq pat (substring pat 0 nul)))))
        (when (and pat (not (string-prefix-p "#" line)) (not (string-prefix-p "!" pat)))
          (let* ((macro (and (string-prefix-p "[attr]" pat) (substring pat 6)))
                 (states (ngit--parse-attr-states fields))
                 (invalid (or (and macro (not (ngit--attr-name-p macro)) macro)
                              (car (seq-find (lambda (state) (not (ngit--attr-name-p (car state))))
                                             states)))))
            (cond
             ((or (and macro (not (string= base ""))) invalid)
              (let ((message
                     (if (and macro (not (string= base "")))
                         (format "%s not allowed: %s:%d\n" line source number)
                       (format "%s is not a valid attribute name: %s:%d\n"
                               invalid source number))))
                (push message diagnostics)
                (ngit-native-write-stderr message)))
             (t
              (when macro (push macro names))
              (dolist (state states) (push (car state) names))
              (if macro
                  (push (cons macro (nreverse states)) macros)
                (let ((rule (ngit-parse-pattern pat base)))
                  (aset rule 3 (nreverse states))
                  (push rule pats)))))))))
    (when (or pats macros diagnostics)
      (vector pats macros (delete-dups (nreverse names)) (nreverse diagnostics)))))

(provide 'ngit-attr-parse)
;;; ngit-attr-parse.el ends here
