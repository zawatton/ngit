;;; ngit-patch-id-cmd.el --- patch-id command for ngit -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-patch-id--path (line prefix)
  "Return the path in a --- or +++ LINE after PREFIX."
  (let ((path (ngit-patch--unquote (substring line (length prefix)))))
    (setq path (string-trim-right path "\t"))
    (if (equal path "/dev/null") path
      (if (string-prefix-p "a/" path) (substring path 2)
        (if (string-prefix-p "b/" path) (substring path 2) path)))))

(defun ngit-patch-id--diff-path (line)
  "Return the old path from a diff --git LINE, unquoting C syntax."
  (let* ((rest (substring line 11)) (end nil) (escaped nil) (i 1))
    (if (not (string-prefix-p "\"" rest))
        (let ((split (string-match " b/" rest)))
          (if split (substring rest 2 split) (substring rest 2)))
      (while (and (< i (length rest)) (not end))
        (let ((c (aref rest i)))
          (cond (escaped (setq escaped nil))
                ((= c ?\\) (setq escaped t))
                ((= c ?\") (setq end (1+ i)))))
        (setq i (1+ i)))
      (let ((path (ngit-patch--unquote (substring rest 0 end))))
        (if (string-prefix-p "a/" path) (substring path 2) path)))))

(defun ngit-patch-id--payload (lines verbatim)
  "Make one normalized file payload from diff LINES."
  (let ((path nil) (old nil) (new nil) (mode nil) (chunks nil)
        (diff-line nil) (mode-lines nil) (old-line nil) (new-line nil))
    (dolist (line lines)
      (cond
       ((string-prefix-p "diff --git " line)
        (setq diff-line line)
        (setq path (ngit-patch-id--diff-path line)))
       ((string-prefix-p "new file mode " line) (setq mode (concat "newfilemode" (substring line 14)) mode-lines (append mode-lines (list line))))
       ((string-prefix-p "deleted file mode " line) (setq mode (concat "deletedfilemode" (substring line 18)) mode-lines (append mode-lines (list line))))
       ((string-prefix-p "old mode " line) (setq mode (concat "oldmode" (substring line 9)) mode-lines (append mode-lines (list line))))
       ((string-prefix-p "new mode " line) (setq mode (concat mode "newmode" (substring line 9)) mode-lines (append mode-lines (list line))))
       ((string-prefix-p "--- " line) (setq old (ngit-patch-id--path line "--- ") old-line line))
       ((string-prefix-p "+++ " line) (setq new (ngit-patch-id--path line "+++ ") new-line line))
       ((or (string-prefix-p "@@" line) (string-prefix-p "\\ No newline" line)
            (string-prefix-p "index " line) (string-prefix-p "similarity index " line)
            (string-prefix-p "rename from " line) (string-prefix-p "rename to " line)
            (equal line "-- ")) nil)
       ((and (> (length line) 0) (memq (aref line 0) '(?+ ?- ?\s))) (push line chunks))))
    (unless path (setq path (or old new "")))
    (unless verbatim
      (setq path (ngit-seq-without-space path)
            old (if (or (null old) (equal old "/dev/null")) old (ngit-seq-without-space old))
            new (if (or (null new) (equal new "/dev/null")) new (ngit-seq-without-space new))))
    (let ((head (concat "diff--gita/" path "b/" (or new path)))
          (file-header (concat (if (equal old "/dev/null") "---/dev/null" (concat "---a/" (or old path)))
                               (if (equal new "/dev/null") "+++/dev/null" (concat "+++b/" (or new path)))))
          (body-lines (nreverse chunks)))
      (if verbatim
          (concat diff-line "\n" (mapconcat #'identity mode-lines "\n")
                  (if mode-lines "\n" "") old-line "\n" new-line "\n"
                  (mapconcat #'identity body-lines "\n") (if body-lines "\n" ""))
        (concat head (or mode "") file-header
                (ngit-seq-without-space (apply #'concat body-lines)))))))

(defconst ngit-patch-id--usage-text
  (concat "usage: git patch-id [--stable | --unstable | --verbatim]\n\n"
          "    --unstable            use the unstable patch-id algorithm\n"
          "    --stable              use the stable patch-id algorithm\n"
          "    --verbatim            don't strip whitespace from the patch\n\n"))

(defun ngit-patch-id--usage-error (arg)
  "Report unknown option ARG and the patch-id usage."
  (ngit-native-write-stderr (format "error: unknown option `%s'\n" (substring arg 2)))
  (ngit-native-write-stderr ngit-patch-id--usage-text)
  (ngit--die-with 129 ""))

(defun ngit-cmd-patch-id (_repo args)
  "Print patch id for the diff on stdin according to ARGS."
  (require 'ngit-patch)
  (require 'ngit-sequencer)
  (let ((mode 'unstable))
    (dolist (arg args)
      (let ((option (seq-find (lambda (name) (string-prefix-p arg name))
                              '("--stable" "--unstable" "--verbatim"))))
       (cond ((equal option "--stable") (setq mode 'stable))
            ((equal option "--unstable") (setq mode 'unstable))
            ((equal option "--verbatim") (setq mode 'verbatim))
            ((equal arg "-h")
             (princ ngit-patch-id--usage-text)
             (ngit--die-with 129 ""))
            ((string-prefix-p "--" arg)
             (if (and (string-match "\\`--\\([^=]+\\)=" arg)
                      (member (match-string 1 arg) '("stable" "unstable" "verbatim")))
                 (ngit--die-with 129 "error: option `%s' takes no value" (match-string 1 arg))
               (ngit-patch-id--usage-error arg)))
            ((string-prefix-p "-" arg) (ngit-patch-id--usage-error (concat "--" (substring arg 1))))
            (t (ngit--die-with 129 "usage: git patch-id [--stable | --unstable | --verbatim]")))))
    (let* ((data (ngit-native-read-stdin)) (lines (split-string data "\n"))
           (sections nil) (current nil) (commit ngit-hash-null))
      (dolist (line lines)
        (when (and (string-prefix-p "From " line)
                   (string-match "\\`From \\([0-9a-fA-F]+\\)" line))
          (let ((id (downcase (match-string 1 line))))
            (when (= (length id) (* 2 ngit-hash-raw)) (setq commit id))))
        (if (string-prefix-p "diff --git " line)
            (progn (when current (push (nreverse current) sections)) (setq current (list line)))
          (when current (push line current))))
      (when current (push (nreverse current) sections))
      (setq sections (nreverse sections))
      (when sections
        (let ((sum (make-string ngit-hash-raw 0)) (payloads nil))
          (dolist (section sections)
            (let* ((payload (ngit-patch-id--payload section (eq mode 'verbatim)))
                   (digest (ngit-native-hash payload)) (carry 0) (i 0))
              (if (memq mode '(stable verbatim))
                  (while (< i ngit-hash-raw)
                    (setq carry (+ carry (aref sum i) (aref digest i)))
                    (aset sum i (logand carry 255))
                    (setq carry (ash carry -8) i (1+ i)))
                (push payload payloads))))
          (princ (concat (ngit-hex (if (memq mode '(stable verbatim)) sum
                                     (ngit-native-hash (apply #'concat (nreverse payloads)))))
                          " " commit "\n"))))
      0)))

(provide 'ngit-patch-id-cmd)
;;; ngit-patch-id-cmd.el ends here
