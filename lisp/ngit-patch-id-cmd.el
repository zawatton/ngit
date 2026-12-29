;;; ngit-patch-id-cmd.el --- patch-id command for ngit -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-patch-id--add (sum digest)
  "Add DIGEST to SUM, both read as numbers with the lowest byte first."
  (let ((carry 0) (i 0))
    (while (< i ngit-hash-raw)
      (setq carry (+ carry (aref sum i) (aref digest i)))
      (aset sum i (logand carry 255))
      (setq carry (ash carry -8) i (1+ i)))))

(defun ngit-patch-id--id (line)
  "The object id that starts the patch of a commit at LINE, or nil."
  (let* ((at (cond ((string-prefix-p "commit " line) 7) ((string-prefix-p "From " line) 5) (t 0)))
         (end (+ at (* 2 ngit-hash-raw))) (i at))
    (when (>= (length line) end)
      (while (and (< i end)
                  (let ((c (aref line i)))
                    (or (<= ?0 c ?9) (<= ?a c ?f) (<= ?A c ?F))))
        (setq i (1+ i)))
      (and (= i end) (downcase (substring line at end))))))

(defun ngit-patch-id--print (data mode)
  "Print the ids of the patches in DATA for MODE.
What is read is a state: `text' before the first \"diff\", `header' of a
file, `binary' contents, or the lines of a hunk, of which OLD and NEW are
still to come.  The names of a file count as a hunk of one line each."
  (let ((stable (not (eq mode 'unstable))) (verbatim (eq mode 'verbatim))
        (state 'text) (old 0) (new 0) (parts nil) (seen nil) (blobs nil)
        (sum (make-string ngit-hash-raw 0)) (id ngit-hash-null)
        (at 0) (size (length data)))
    (cl-labels
        ((hunk-end ()
           (ngit-patch-id--add sum (ngit-native-hash (apply #'concat (nreverse parts))))
           (setq parts nil))
         (patch-end (next)
           (when seen
             (hunk-end)
             (princ (concat (ngit-hex sum) " " id "\n")))
           (setq state 'text parts nil seen nil id next
                 sum (make-string ngit-hash-raw 0)))
         (add (line)
           (let ((text (if verbatim line (ngit-seq-without-space line))))
             (unless (string-empty-p text) (setq seen t))
             (push text parts))))
      (while (< at size)
        (let* ((end (ngit--byte-pos data ?\n at)) (next (if end (1+ end) size))
               (line (substring data at next)) (nul (ngit--byte-pos line 0 0))
               (line (if nul (substring line 0 nul) line))
               (diff (string-prefix-p "diff " line)) (commit nil))
          (setq at next)
          (cond
           ;; "\ No newline at end of file", in any language.
           ((and (string-prefix-p "\\ " line) (> (length line) 12))
            (when verbatim (push line parts)))
           ((setq commit (ngit-patch-id--id line)) (patch-end commit))
           ((eq state 'text)
            (when diff (setq state 'header) (add line)))
           ((eq state 'binary)
            ;; This line of the next file is not a part of the id.
            (when diff (setq state 'header)))
           ((and (eq state 'header)
                 (or (string-prefix-p "GIT binary patch" line) (string-prefix-p "Binary files" line)))
            (push (or (car blobs) "") parts)
            (push (or (cdr blobs) "") parts)
            (setq state 'binary)
            (when stable (hunk-end)))
           ((and (eq state 'header) (string-prefix-p "index " line))
            (when (string-match "\\`index \\([^ \n]*?\\)\\.\\.\\([^ \n]*\\)" line)
              (setq blobs (cons (match-string 1 line) (match-string 2 line)))))
           ((and (eq state 'header) (string-prefix-p "--- " line))
            (setq state 'hunk old 0 new 1)
            (add line))
           ((eq state 'header)
            (if (string-match-p "\\`[A-Za-z]" line) (add line) (patch-end ngit-hash-null)))
           ((and (= old 0) (= new 0) (string-prefix-p "@@ -" line))
            ;; What a broken header does not say counts as one old line.
            (string-match "\\`@@ -[0-9]*\\(?:,\\([0-9]*\\)\\)?" line)
            (setq old (string-to-number (or (match-string 1 line) "1")))
            (when (string-match "\\`@@ -[0-9]*,?[0-9]+ \\+[0-9]*\\(?:,\\([0-9]*\\)\\)?" line)
              (setq new (string-to-number (or (match-string 1 line) "1")))))
           ((and (= old 0) (= new 0) (not diff)) (patch-end ngit-hash-null))
           (t
            (when (and (= old 0) (= new 0))
              (when stable (hunk-end))
              (setq state 'header))
            (when (eq state 'hunk)
              (let ((c (if (string-empty-p line) 0 (aref line 0))))
                (when (memq c '(?- ?\s))
                  ;; One old line too many: git reads on as in a header.
                  (when (= (setq old (1- old)) -1) (setq state 'header)))
                (when (memq c '(?+ ?\s)) (setq new (1- new)))))
            (add line)))))
      (patch-end ngit-hash-null))))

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

(defun ngit-cmd-patch-id (repo args)
  "Print patch id for the diff on stdin according to ARGS."
  (require 'cl-lib)
  (require 'ngit-sequencer)
  (let ((mode (cond ((ngit-config-bool repo "patchid.verbatim" nil) 'verbatim)
                    ((ngit-config-bool repo "patchid.stable" nil) 'stable)
                    (t 'unstable))))
    (dolist (arg args)
      (let ((option (seq-find (lambda (name) (string-prefix-p arg name))
                              '("--stable" "--unstable" "--verbatim"))))
       (cond ((equal option "--stable") (setq mode 'stable))
            ((equal option "--unstable") (setq mode 'unstable))
            ((equal option "--verbatim") (setq mode 'verbatim))
            ((equal arg "-h") (princ ngit-patch-id--usage-text) (ngit--die-with 129 ""))
            ((string-prefix-p "--" arg)
             (if (and (string-match "\\`--\\([^=]+\\)=" arg)
                      (member (match-string 1 arg) '("stable" "unstable" "verbatim")))
                 (ngit--die-with 129 "error: option `%s' takes no value" (match-string 1 arg))
               (ngit-patch-id--usage-error arg)))
            ((string-prefix-p "-" arg) (ngit-patch-id--usage-error (concat "--" (substring arg 1))))
            (t (ngit--die-with 129 "usage: git patch-id [--stable | --unstable | --verbatim]")))))
    (ngit-patch-id--print (ngit-native-read-stdin) mode)
    0))

(provide 'ngit-patch-id-cmd)
;;; ngit-patch-id-cmd.el ends here
