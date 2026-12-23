;;; ngit-shared.el --- shared repository permissions -*- lexical-binding: t; -*-

(require 'ngit-config)

(defun ngit--shared-octal-mode (value)
  "Parse a complete base-eight VALUE like Git's strtol-to-int conversion."
  (when (and (stringp value)
             (string-match "\\`[ \t\n\r\f\013]*\\([-+]?\\)0*\\([0-7]+\\)\\'" value))
    (let* ((negative (equal (match-string 1 value) "-"))
           (digits (match-string 2 value))
           (limit (if negative "1000000000000000000000" "777777777777777777777"))
           (size (length digits))
           (bits (if (or (> size (length limit))
                         (and (= size (length limit)) (string< limit digits)))
                     (if negative 0 #xffffffff)
                   (let ((tail (string-to-number (substring digits (max 0 (- size 11))) 8)))
                     (logand (if negative (- tail) tail) #xffffffff)))))
      (if (< bits #x80000000) bits (- bits #x100000000)))))

(defun ngit--shared-spec (value key)
  "Return the Git config spelling and permission policy for VALUE.
KEY identifies the input in Git's boolean diagnostics."
  (when value
    (let ((mode (save-match-data (ngit--shared-octal-mode value))))
      (cond
       ((or (member value '("all" "world" "everybody")) (eq mode 2)) '("2" . #o664))
       ((or (equal value "group") (eq mode 1)) '("1" . #o660))
       ((or (equal value "umask") (eq mode 0)) nil)
       (mode
        (unless (= (logand mode #o600) #o600)
          (ngit--die "fatal: problem with core.sharedRepository filemode value (0%03o).\nThe owner of files must always have read and write permissions."
                     (logand mode #xffffffff)))
        (let ((permissions (logand mode #o666)))
          (cons (format "0%o" permissions) (- permissions))))
       ((ngit--config-boolean-value value key) '("1" . #o660))))))

(defun ngit--shared-mode-from-config (value)
  "Return the permission policy selected by core.sharedRepository VALUE."
  (cdr (ngit--shared-spec value "core.sharedrepository")))

(defun ngit--adjust-shared-permissions (path shared)
  "Apply the SHARED permission policy to PATH."
  (when (and shared (not (ngit-windows-p))
             (not (file-symlink-p path)))
    (let* ((old (file-modes path))
           (mask (if (zerop (logand old #o200))
                     (logand (abs shared) #o555)
                   (abs shared)))
           (mask (if (zerop (logand old #o100))
                     mask
                   (logior mask (ash (logand mask #o444) -2))))
           (mode (logior (if (< shared 0) (logand old (lognot #o777)) old) mask)))
      (when (file-directory-p path)
        (setq mode (logior mode (ash (logand mode #o444) -2)))
        (unless (zerop (logand mode #o010))
          (setq mode (logior mode #o2000))))
      (unless (= old mode)
        (set-file-modes path mode)))))

(defun ngit--make-shared-directory (path shared)
  "Create PATH and missing parents, adjusting only the new directories."
  (let* ((dir (directory-file-name path))
         (parent (file-name-directory dir)))
    (unless (file-directory-p dir)
      (when parent (ngit--make-shared-directory parent shared))
      (condition-case err
          (progn
            (ngit-make-directory dir)
            (ngit--adjust-shared-permissions dir shared))
        (file-already-exists
         (unless (file-directory-p dir)
           (signal (car err) (cdr err))))))))

(declare-function ngit-make-directory "ngit-write" (path &optional parents))

(provide 'ngit-shared)
;;; ngit-shared.el ends here
