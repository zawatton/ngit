;;; ngit-trailers.el --- interpret-trailers command -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'ngit-config)
(require 'ngit-native)
(require 'ngit-trailer-block)
(require 'ngit-plumbing-config)

(autoload 'ngit-editor-comment-settings "ngit-editor")

(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit-rename-file "ngit-windows" (old new &optional replace))
(declare-function ngit-delete-file "ngit-windows" (path &optional trash))

(defconst ngit-trailers--usage
  "usage: git interpret-trailers [--in-place] [--trim-empty]
                              [(--trailer (<key>|<key-alias>)[(=|:)<value>])...]
                              [--parse] [<file>...]

    --[no-]in-place       edit files in place
    --[no-]trim-empty     trim empty trailers
    --[no-]where <placement>
                          where to place the new trailer
    --[no-]if-exists <action>
                          action if trailer already exists
    --[no-]if-missing <action>
                          action if trailer is missing
    --[no-]only-trailers  output only the trailers
    --[no-]only-input     do not apply trailer.* configuration variables
    --[no-]unfold         reformat multiline trailer values as single-line values
    --parse               alias for --only-trailers --only-input --unfold
    --no-divider          do not treat \"---\" as the end of input
    --divider             opposite of --no-divider
    --[no-]trailer <trailer>
                          trailer(s) to add
")

(defconst ngit-trailers--option-names
  '("in-place" "trim-empty" "where" "if-exists" "if-missing"
    "only-trailers" "only-input" "unfold" "parse" "no-divider" "divider" "trailer"))

(defconst ngit-trailers--settings
  '(("where" "end" "start" "before" "after")
    ("if-exists" "addifdifferentneighbor" "addifdifferent" "add" "replace" "donothing")
    ("if-missing" "add" "donothing")))

(defun ngit-trailers--comment (repo)
  (dolist (entry (ngit-config-entries repo))
    (when (member (car entry) '("core.commentchar" "core.commentstring"))
      (ngit-plumbing-config--entry entry "interpret-trailers")))
  (car (ngit-editor-comment-settings repo)))

(defun ngit-trailers--configuration (repo)
  (let (defaults aliases)
    (dolist (entry (ngit-config-entries repo))
      (when (and (stringp (cdr entry))
                 (string-match "\\`trailer\\.\\(?:\\(.+\\)\\.\\)?\\([^.]+\\)\\'" (car entry)))
        (let ((name (match-string 1 (car entry)))
              (setting (replace-regexp-in-string "ifexists\\|ifmissing"
                                                 (lambda (s) (concat "if-" (substring s 2)))
                                                 (match-string 2 (car entry)))))
          (if (and (assoc setting ngit-trailers--settings)
                   (not (member (downcase (cdr entry))
                                (cdr (assoc setting ngit-trailers--settings)))))
              (ngit-native-write-stderr
               (format "warning: unknown value '%s' for key '%s'\n" (cdr entry) (car entry)))
            (if name
                (when (or (assoc setting ngit-trailers--settings)
                          (member setting '("key" "command" "cmd")))
                  (let ((alias (assoc-string name aliases t)))
                    (unless alias
                      (setq alias (list name)
                            aliases (append aliases (list alias))))
                    (setcdr alias (cons (cons setting (cdr entry)) (cdr alias)))))
              (push (cons setting (cdr entry)) defaults))))))
    (cons defaults aliases)))

(defun ngit-trailers--alias (key aliases separators)
  (cl-find-if
   (lambda (alias)
     (let* ((configured (cdr (assoc "key" (cdr alias))))
            (limit (and configured (ngit-trailers--separator configured separators))))
       (or (string-prefix-p key (car alias) t)
           (and configured
                (string-prefix-p key (string-trim (substring configured 0 limit)) t)))))
   aliases))

(defun ngit-trailers--record (raw separators aliases argument)
  (let* ((separator (ngit-trailers--separator raw (if argument (concat separators "=") separators)))
         (key (string-trim (substring raw 0 separator)))
         (alias (ngit-trailers--alias key aliases separators)))
    (cond
     ((and argument (string-empty-p (string-trim raw))) 'blank-trailer)
     ((or (string-empty-p key)
          (and argument (string-search (substring raw 0 1) (concat separators "="))))
      (progn
        (ngit-native-write-stderr (format "error: empty trailer token in trailer '%s'\n" raw))
        nil))
     (t (list (or (cdr (assoc "key" (cdr alias))) key)
              (if separator
                  (funcall (if argument #'string-trim #'string-trim-left)
                           (substring raw (1+ separator)))
                "")
              alias)))))

(defun ngit-trailers--partition (text separators aliases comment no-divider)
  "Return prefix, trailer records, preserved suffix and the raw trailer block."
  (with-temp-buffer
    (insert text)
    (unless (or (bobp) (eq (char-before) ?\n)) (insert "\n"))
    (let ((case-fold-search nil)
          (limit (point)) end start records previous raw)
      (goto-char (point-min))
      (when (and (not no-divider) (re-search-forward "^---\\(?:[ \t\r]\\|$\\)" nil t))
        (setq limit (line-beginning-position)))
      (goto-char (point-min))
      (when (re-search-forward
             (concat "^" (regexp-quote comment) " ------------------------ >8 ------------------------$")
             limit t)
        (setq limit (line-beginning-position)))
      (goto-char limit)
      (while (and (not (bobp))
                  (save-excursion
                    (forward-line -1)
                    (or (looking-at-p "$")
                        (and (not (bobp)) (looking-at-p (regexp-quote comment))))))
        (forward-line -1))
      (setq end (point))
      (let* ((lines (vconcat (split-string (buffer-substring-no-properties (point-min) end) "\n")))
             (keys (apply #'append
                          (mapcar (lambda (alias)
                                    (let ((key (cdr (assoc "key" (cdr alias)))))
                                      (if key (list (car alias) key)
                                        (list (car alias)))))
                                  aliases)))
             (index (ngit-trailer-block-start (if (> end (point-min)) (substring lines 0 -1) [])
                                               separators keys comment)))
        (when index
          (goto-char (point-min))
          (forward-line index)
          (setq start (point)
                raw (buffer-substring-no-properties start (min end (1+ (length text)))))
          (while (< (point) end)
            (let* ((line (buffer-substring-no-properties (point) (line-end-position)))
                   (separator (ngit-trailers--separator line separators)))
              (cond
               ((string-prefix-p comment line) (setq previous nil))
               ((and previous (or (string-empty-p line) (memq (aref line 0) '(32 9 13))))
                (setcar (cdr previous) (concat (cadr previous) "\n" line)))
               (separator
                (setq previous (ngit-trailers--record line separators aliases nil))
                (push previous records))
               (t (setq previous nil) (push line records))))
            (forward-line 1))))
      (unless start
        (setq start end))
      (list (buffer-substring-no-properties (point-min) start)
            (nreverse records)
            (concat (buffer-substring-no-properties
                     (if (and (= end (point-min)) (> limit end)
                              (eq (char-after end) ?\n))
                         (1+ end) end)
                     limit)
                    (buffer-substring-no-properties limit (point-max)))
            raw))))

(defun ngit-trailers--command (record value)
  (let* ((settings (cdr (nth 2 record)))
         (cmd (cdr (assoc "cmd" settings)))
         (command (cdr (assoc "command" settings))))
    (if (not (or cmd command)) (cadr record)
      (let* ((placeholder (and command (string-search "$ARG" command)))
             (script (cond (cmd (concat cmd " \"$@\""))
                           (placeholder (concat (substring command 0 placeholder) value
                                                (substring command (+ placeholder 4))))
                           (t command)))
             (temporary-file-directory "/tmp/")
             (output (make-temp-file "ngit-trailer-"))
             (errors nil))
        (unwind-protect
            (progn
              (setq errors (make-temp-file "ngit-trailer-"))
              (let* ((redirected
                      (concat "exec >\"$1\" 2>\"$2\" </dev/null; shift 2\n" script))
                     (status (if cmd
                                 (call-process "/bin/sh" nil nil nil "-c" redirected cmd output errors value)
                               (call-process "/bin/sh" nil nil nil "-c" redirected command output errors))))
                (with-temp-buffer
                  (insert-file-contents-literally errors)
                  (unless (= (point-min) (point-max))
                    (ngit-native-write-stderr (buffer-string))))
                (if (equal status 0)
                    (with-temp-buffer
                      (insert-file-contents-literally output)
                      (string-trim (buffer-string)))
                  (ngit-native-write-stderr
                   (format "error: running trailer command '%s' failed\n" (or cmd command)))
                  "")))
          (ngit-delete-file output)
          (when errors (ngit-delete-file errors)))))))

(defun ngit-trailers--same-key (left right separators)
  (and (consp left) (consp right)
       (let ((a (car left)) (b (car right)))
         (string-equal-ignore-case
          (string-trim (substring a 0 (ngit-trailers--separator a separators)))
          (string-trim (substring b 0 (ngit-trailers--separator b separators)))))))

(defun ngit-trailers--apply (records record settings defaults separators)
  (let* ((options (append settings (cdr (nth 2 record)) defaults))
         (where (or (cdr (assoc "where" options)) "end"))
         (exists (or (cdr (assoc "if-exists" options)) "addifdifferentneighbor"))
         (missing (or (cdr (assoc "if-missing" options)) "add"))
         (backward (member (downcase where) '("end" "after")))
         (matching (cl-remove-if-not (lambda (old) (ngit-trailers--same-key old record separators)) records))
         (neighbor (if backward (car (last matching)) (car matching))))
    (setq record (list (car record)
                       (ngit-trailers--command record (if (and neighbor (string-empty-p (cadr record)))
                                                          (string-trim (cadr neighbor)) (cadr record)))
                       (nth 2 record)))
    (let ((equal-value (lambda (old)
                         (string-equal-ignore-case (string-trim (cadr old)) (cadr record))))
          (adjacent (pcase (downcase where)
                      ("start" (car records))
                      ("end" (car (last records)))
                      (_ neighbor))))
      (if (if neighbor
              (pcase (downcase exists)
                ("donothing" nil)
                ("addifdifferent" (not (cl-some equal-value matching)))
                ("addifdifferentneighbor"
                 (not (and (ngit-trailers--same-key adjacent record separators)
                           (funcall equal-value adjacent))))
                (_ t))
            (equal (downcase missing) "add"))
          (let* ((replace (and neighbor (equal (downcase exists) "replace")))
                 (position (cond
                            ((and neighbor (string-equal-ignore-case where "before"))
                             (cl-position neighbor records))
                            ((and neighbor (string-equal-ignore-case where "after"))
                             (1+ (cl-position neighbor records)))
                            (backward (length records))
                            (t 0)))
                 (before (cl-subseq records 0 position))
                 (after (nthcdr position records)))
            (append (if replace (delq neighbor before) before) (list record)
                    (if replace (cl-remove neighbor after :test #'eq :count 1) after)))
        records))))

(defun ngit-trailers--render (parts separators only unfold trim-empty)
  (let ((prefix (car parts))
        (records (cadr parts))
        (suffix (nth 2 parts)))
    (concat
     (unless only
       (concat prefix (unless (string-match-p "\\(?:\\`\\|\n\\)[ \t\r]*\n\\'" prefix) "\n")))
     (mapconcat
      (lambda (record)
        (cond
         ((eq record 'blank-trailer) "\n")
         ((stringp record) (unless only (concat record "\n")))
         (t
          (let* ((key (car record))
                 (trimmed-key (string-trim-right key))
                 (value (string-trim (cadr record))))
            (unless (and trim-empty (string-empty-p value))
              (concat key
                      (unless (and (not (string-empty-p trimmed-key))
                                   (string-search (substring trimmed-key -1) separators))
                        (concat (if (string-empty-p separators) "\0" (substring separators 0 1)) " "))
                      (if unfold (replace-regexp-in-string "\n[ \t]*" " " value) value)
                      "\n"))))))
      records "")
     (unless only suffix))))

(defun ngit-trailers--read (file)
  (if (not file) (ngit-native-read-stdin)
    (condition-case err
        (with-temp-buffer
          (insert-file-contents-literally file)
          (buffer-string))
      (file-error
       (ngit--die "fatal: could not read input file '%s': %s" file
                  (or (nth 2 err) "No such file or directory"))))))

(defun ngit-trailers--write (file text)
  (let ((mode (file-modes file)))
    (unless (and mode (/= 0 (logand mode #o200)))
      (ngit--die "fatal: file %s is not writable by user" file))
    (unless (file-regular-p file)
      (ngit--die "fatal: file %s is not a regular file" file))
    (let ((temporary (make-temp-file
                      (expand-file-name "git-interpret-trailers-"
                                        (file-name-directory (expand-file-name file)))))
          (coding-system-for-write 'no-conversion))
      (unwind-protect
          (progn
            (write-region text nil temporary nil 'silent)
            (set-file-modes temporary mode)
            (ngit-rename-file temporary file t)
            (setq temporary nil))
        (when temporary (ngit-delete-file temporary))))))

(defun ngit-trailers--option-name (prefix)
  (let* ((names (append ngit-trailers--option-names
                        (mapcar (lambda (key) (concat "no-" key))
                                (remove "parse" (remove "no-divider" ngit-trailers--option-names)))))
         (matches (cl-remove-if-not (lambda (name) (string-prefix-p prefix name)) names)))
    (cond
     ((member prefix names) prefix)
     ((cdr matches)
      (ngit--die-with 129 "error: ambiguous option: %s (could be --%s or --%s)\n%s"
                      prefix (car matches) (cadr matches) ngit-trailers--usage))
     (t (or (car matches) prefix)))))

(defun ngit-cmd-interpret-trailers (repo args)
  "Read and modify the trailer block of standard input or named files."
  (let (requests files options flags positional)
    (while args
      (let ((arg (pop args)))
        (cond
         (positional (push arg files))
         ((equal arg "--") (setq positional t))
         ((equal arg "-h") (ngit--die-with 129 "%s" ngit-trailers--usage))
         ((string-prefix-p "--" arg)
          (let* ((split (string-search "=" arg))
                 (key (ngit-trailers--option-name (substring arg 2 split)))
                 (value (and split (substring arg (1+ split))))
                 (negative (string-prefix-p "no-" key)))
            (when negative
              (when (and value (member key '("no-where" "no-if-exists" "no-if-missing" "no-trailer")))
                (ngit--die-with 129 "error: option `%s' takes no value" key))
              (setq key (substring key 3)))
            (cond
             ((or (equal key "trailer") (assoc key ngit-trailers--settings))
              (cond
               (negative (if (equal key "trailer") (setq requests nil)
                           (setq options (assoc-delete-all key options))))
               (t
                (setq value (or value (pop args)))
                (unless value (ngit--die-with 129 "error: option `%s' requires a value" key))
                (if (equal key "trailer") (push (cons value (copy-tree options)) requests)
                  (let ((allowed (cdr (assoc key ngit-trailers--settings))))
                    (unless (member (downcase value) allowed) (ngit--die-with 129 ""))
                    (push (cons key value) options))))))
             ((and (not negative) (equal key "parse"))
              (when value (ngit--die-with 129 "error: option `%s' takes no value" key))
              (dolist (flag '("only-input" "only-trailers" "unfold"))
                (push (cons flag (not negative)) flags)))
             ((member key '("in-place" "trim-empty" "only-input" "only-trailers" "unfold" "divider"))
              (when value (ngit--die-with 129 "error: option `%s' takes no value" key))
              (push (cons key (not negative)) flags))
             (t (ngit--die-with 129 "error: unknown option `%s'\n%s" (if negative (concat "no-" key) key) ngit-trailers--usage)))))
         (t (push arg files)))))
    (let* ((config (ngit-trailers--configuration repo))
           (defaults (car config)) (aliases (cdr config))
           (separators (or (cdr (assoc "separators" defaults)) ":"))
           (comment (ngit-trailers--comment repo))
           (only-input (cdr (assoc "only-input" flags)))
           (in-place (cdr (assoc "in-place" flags))))
      (when (and requests only-input)
        (ngit--die-with 129 "fatal: --trailer with --only-input does not make sense\n\n%s" ngit-trailers--usage))
      (when (and in-place (null files))
        (ngit--die "fatal: no input file given for in-place editing"))
      (dolist (file (or (nreverse files) (list nil)))
        (let* ((parts (ngit-trailers--partition (ngit-trailers--read file) separators aliases comment
                                                (equal (assoc "divider" flags) '("divider"))))
               (records (cadr parts)))
          (unless only-input
            (dolist (alias aliases)
              (when (assoc "command" (cdr alias))
                (setq records (ngit-trailers--apply
                               records (ngit-trailers--record (car alias) separators aliases t)
                               nil defaults separators))))
            (dolist (request (reverse requests))
              (let ((record (ngit-trailers--record (car request) separators aliases t)))
                (cond
                 ((eq record 'blank-trailer) (setq records (append records (list record))))
                 (record
                  (setq records (ngit-trailers--apply records record (cdr request) defaults separators)))))))
          (setcar (cdr parts) records)
          (let ((out (ngit-trailers--render parts separators (cdr (assoc "only-trailers" flags))
                                            (cdr (assoc "unfold" flags)) (cdr (assoc "trim-empty" flags)))))
            (if in-place (ngit-trailers--write file out)
              (ngit--emit out))))))))

(provide 'ngit-trailers)
;;; ngit-trailers.el ends here
