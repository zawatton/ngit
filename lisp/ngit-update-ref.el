;;; ngit-update-ref.el --- update refs in transactions -*- lexical-binding: t; -*-

(require 'ngit-branch)
(require 'ngit-commit)
(require 'ngit-cli-options)

(declare-function ngit--option-help "ngit-cli" (command))
(declare-function ngit-cli--option-error-usage "ngit-cli-usage" (command))
(declare-function ngit--attr-unquote "ngit-attr-parse" (text))
(declare-function ptr-write-u64 "ext:nelisp" (address offset value))
(declare-function syscall-direct "ext:nelisp" (number a b c d e f))

(defvar ngit-update-ref--message nil)
(defvar ngit-update-ref--create-log nil)

(cl-defstruct ngit-update-ref--edit ref kind new old direct raw current lock via reflog-new)
(cl-defstruct ngit-update-ref--tx locks edits drops packed packed-input input prepared)

(defun ngit-update-ref--ack (command)
  (let ((text (concat command ": ok\n")))
    (ngit-native--with-memory (memory (length text))
      (let ((address (nl-ffi-memory-address memory)))
        (ngit-native--write-bytes address text)
        (unless (= (ngit-native-fd-write 1 address (length text)) (length text))
          (error "ngit: cannot write transaction response"))))))

(defun ngit-update-ref--with-interrupts (function)
  "Run FUNCTION with Linux signals deferred until its locks can be released."
  (if (ngit-windows-p) (funcall function)
    (ngit-native--with-memory (memory 16)
      (let* ((mask (nl-ffi-memory-address memory))
             (saved (+ mask 8))
             (ngit-native-interrupt-mask saved)
             ngit-native-interrupt-fd)
        ;; HUP, INT, QUIT, PIPE and TERM can interrupt a waiting transaction.
        (ptr-write-u64 mask 0 #x5007)
        (unless (= 0 (syscall-direct 14 0 mask saved 8 0 0))
          (error "ngit: cannot defer signals for the reference transaction"))
        (unwind-protect
            (progn
              (setq ngit-native-interrupt-fd
                    (syscall-direct 289 -1 mask 8 #o2004000 0 0))
              (when (< ngit-native-interrupt-fd 0)
                (error "ngit: cannot open reference transaction signal descriptor"))
              (funcall function))
          (when (and ngit-native-interrupt-fd (>= ngit-native-interrupt-fd 0))
            (ngit-native-fd-close ngit-native-interrupt-fd))
          (syscall-direct 14 2 saved 0 8 0 0))))))

(defun ngit-update-ref--fatal (format &rest args)
  (throw 'ngit-update-ref-error (apply #'format format args)))

(defun ngit-update-ref--valid (ref &optional stdin)
  (and ref (or (not stdin) (string-prefix-p "refs/" ref)
               (let ((case-fold-search nil)) (string-match-p "\\`[A-Z_]+\\'" ref)))
       (ngit--valid-branch-name-p (concat "ref/" ref) t)
       (not (equal ref "@"))))

(defun ngit-update-ref--check-name (ref &optional stdin)
  (unless (ngit-update-ref--valid ref stdin)
    (ngit-update-ref--fatal "refusing to update ref with bad name '%s'" ref)))

(defun ngit-update-ref--sym (raw)
  (and raw (string-prefix-p "ref: " raw) (substring raw 5)))

(defun ngit-update-ref--hook-value (raw)
  (let ((target (ngit-update-ref--sym raw)))
    (if target (concat "ref:" target) raw)))

(defun ngit-update-ref--hook-edit (edit)
  (list (ngit-update-ref--hook-value (ngit-update-ref--edit-old edit))
        (ngit-update-ref--hook-value (ngit-update-ref--edit-new edit))
        (ngit-update-ref--edit-ref edit)))

(defun ngit-update-ref--locked (repo tx ref)
  (let ((file (ngit--ref-file repo ref)))
    (condition-case err
        (progn
          (ngit-repo-make-directory repo (file-name-directory file))
          (let ((lock (ngit-repo-lock repo file)))
            (push lock (ngit-update-ref--tx-locks tx))
            lock))
      (ngit-fatal
       (ngit-update-ref--fatal "cannot lock ref '%s': %s" ref
                               (string-remove-prefix "fatal: " (cadr err))))
      (file-error
       (ngit-update-ref--fatal "cannot lock ref '%s': %s" ref (error-message-string err))))))

(defun ngit-update-ref--lock-edit (repo tx edit head)
  (let* ((ref (ngit-update-ref--edit-ref edit))
         (lock (ngit-update-ref--locked repo tx ref))
         (raw (ngit-read-ref repo ref))
         (target (ngit-update-ref--sym raw))
         (kind (ngit-update-ref--edit-kind edit))
         (new (ngit-update-ref--edit-new edit))
         (old (ngit-update-ref--edit-old edit))
         (current (if target (ngit-resolve-ref repo ref) raw))
         (name (or (ngit-update-ref--edit-via edit) ref))
         (zero (equal current ngit-hash-null))
         extra)
    (when (ngit-ref-broken-value-p raw)
      (ngit-update-ref--fatal "cannot lock ref '%s': unable to resolve reference '%s': reference broken"
                              name ref))
    (when zero (setq current nil))
    (setf (ngit-update-ref--edit-lock edit) lock
          (ngit-update-ref--edit-raw edit) raw
          (ngit-update-ref--edit-current edit) current)
    (cond
     ((and target (not (ngit-update-ref--edit-direct edit)) (not (eq kind 'log)))
      (ngit-update-ref--check-name target)
      (let ((child (copy-ngit-update-ref--edit edit)))
        (setf (ngit-update-ref--edit-ref child) target
              (ngit-update-ref--edit-via child) ref
              (ngit-update-ref--edit-kind edit) 'log
              (ngit-update-ref--edit-reflog-new edit)
              (when (memq kind '(symref delete))
                ngit-hash-null)
              (ngit-update-ref--edit-old edit) nil)
        (push child extra)))
     ((not (eq kind 'log))
      (when old
        (cond
         ((ngit-update-ref--sym old)
          (let ((expected (ngit-update-ref--sym old)))
            (cond
             ((not raw)
              (ngit-update-ref--fatal "cannot lock ref '%s': unable to resolve reference '%s'" name ref))
             ((not target)
              (ngit-update-ref--fatal "cannot lock ref '%s': expected symref with target '%s': but is a regular ref"
                                      ref expected))
             ((not (equal target expected))
              (ngit-update-ref--fatal "verifying symref target: '%s': is at %s but expected %s"
                                      ref target expected)))))
         ((equal old ngit-hash-null)
          (when (or current (and target (ngit-update-ref--edit-direct edit)))
            (ngit-update-ref--fatal "cannot lock ref '%s': reference already exists" name)))
         ((and zero (not target))
          (ngit-update-ref--fatal "cannot lock ref '%s': reference is missing but expected %s" name old))
         ((null current)
          (ngit-update-ref--fatal "cannot lock ref '%s': unable to resolve reference '%s'" name ref))
         ((not (equal current old))
          (ngit-update-ref--fatal "cannot lock ref '%s': is at %s but expected %s" name current old))))
      (when (eq kind 'update)
        (unless (ngit-object-exists-p repo (ngit-unhex new))
          (ngit-update-ref--fatal "cannot update ref '%s': trying to write ref '%s' with nonexistent object %s"
                                  ref ref new))
        (when (and (string-prefix-p "refs/heads/" ref)
                   (not (eq (ngit--object-type repo new) 'commit)))
          (ngit-update-ref--fatal "cannot update ref '%s': trying to write non-commit object %s to branch '%s'"
                                  ref new ref)))
      (when (memq kind '(update symref))
        (ngit-write-file lock (concat new "\n")))
      (when (and (equal ref head)
                 (not (seq-some (lambda (entry)
                                  (equal (ngit-update-ref--edit-ref entry) "HEAD"))
                                (ngit-update-ref--tx-edits tx))))
        (push (make-ngit-update-ref--edit
               :ref "HEAD" :kind 'log :new (unless (eq kind 'symref) new) :old old
               :reflog-new (when (eq kind 'symref) ngit-hash-null))
              extra))))
    extra))

(defun ngit-update-ref--check-conflict (repo ref names)
  (let* ((file (ngit--ref-file repo ref))
         (names (append names (mapcar #'car (ngit--packed-refs repo))
                        (and (file-directory-p file)
                             (ngit--loose-ref-names file (concat ref "/") nil))))
         (prefix (concat ref "/"))
         (child (seq-find (lambda (name) (and name (string-prefix-p prefix name))) names))
         (slash (string-search "/" ref)) parent)
    (while (and slash (not parent))
      (let ((name (substring ref 0 slash)))
        (when (or (member name names) (ngit-read-ref repo name))
          (setq parent name)))
      (setq slash (string-search "/" ref (1+ slash))))
    (when (or parent child)
      (ngit-update-ref--fatal "cannot lock ref '%s': '%s' exists; cannot create '%s'"
                              ref (or parent child) ref))
    (when (file-directory-p file)
      (ngit--remove-empty-dirs file (file-name-directory (directory-file-name file))))))

(defun ngit-update-ref--prepare (repo tx edits)
  (aset repo 4 nil)
  (let ((head (ngit-update-ref--sym (ngit-read-ref repo "HEAD")))
        (names (mapcar #'ngit-update-ref--edit-ref edits))
        seen processed)
    (dolist (ref names)
      (when (member ref seen)
        (ngit-update-ref--fatal "multiple updates for ref '%s' not allowed" ref))
      (push ref seen))
    (setq seen nil)
    (setf (ngit-update-ref--tx-edits tx) edits)
    (setq edits (copy-sequence edits))
    (while edits
      (let* ((edit (pop edits))
             (ref (ngit-update-ref--edit-ref edit)))
        (when (member ref seen)
          (ngit-update-ref--fatal "multiple updates for '%s' (including one via symref '%s') are not allowed"
                                   ref (ngit-update-ref--edit-via edit)))
        (when (and (equal ref head) (member "HEAD" names)
                   (not (equal (ngit-update-ref--edit-ref (car (ngit-update-ref--tx-edits tx))) "HEAD"))
                   (not (ngit-update-ref--edit-direct edit)))
          (ngit-update-ref--fatal "multiple updates for 'HEAD' (including one via its referent '%s') are not allowed" ref))
        (ngit-update-ref--check-conflict repo ref names)
        (push ref seen)
        (setq edits (nconc edits (ngit-update-ref--lock-edit repo tx edit head)))
        (when (eq (ngit-update-ref--edit-kind edit) 'delete)
          (push ref (ngit-update-ref--tx-drops tx)))
        (push edit processed)))
    (setf (ngit-update-ref--tx-edits tx) (nreverse processed)
          (ngit-update-ref--tx-drops tx) (nreverse (ngit-update-ref--tx-drops tx)))
    (let* ((drop (ngit-update-ref--tx-drops tx))
           (packed-updates (mapcar (lambda (ref) (list nil nil ref)) drop))
           (packed-needed (seq-some (lambda (ref) (ngit--packed-ref repo ref)) drop))
           (locks (ngit-update-ref--tx-locks tx))
           (packed (and drop (ngit-repo-lock repo (expand-file-name "packed-refs" (ngit-repo-commondir repo)))))
           (all-locks (if packed (cons packed locks) locks))
           (updates (mapcar #'ngit-update-ref--hook-edit (ngit-update-ref--tx-edits tx))))
      (setf (ngit-update-ref--tx-packed tx) packed
            (ngit-update-ref--tx-prepared tx) t)
      (condition-case err
          (progn
            (when packed-needed
              (setf (ngit-update-ref--tx-packed-input tx)
                    (ngit-ref-prepare repo packed-updates nil all-locks)))
            (setf (ngit-update-ref--tx-input tx)
                  (ngit-ref-prepare repo updates (and drop (not packed-needed))
                                    (if packed-needed locks all-locks)
                                    (and (ngit-update-ref--tx-packed-input tx)
                                         (list (ngit-update-ref--tx-packed-input tx)))
                                    packed-updates (and packed-needed (list packed)))))
        (ngit-fatal
         (when (equal (cadr err) "fatal: ref updates aborted by hook")
           (setf (ngit-update-ref--tx-locks tx) nil
                 (ngit-update-ref--tx-packed tx) nil
                 (ngit-update-ref--tx-packed-input tx) nil)
           (signal (car err) (cdr err)))
         (ngit-update-ref--fatal "%s" (string-remove-prefix "fatal: " (cadr err))))))))

(defun ngit-update-ref--release (repo tx &optional quiet)
  (dolist (lock (ngit-update-ref--tx-locks tx)) (ngit-unlock lock))
  (when (ngit-update-ref--tx-packed tx)
    (ngit-unlock (ngit-update-ref--tx-packed tx)))
  (unless quiet
    (ngit-ref-finish repo (ngit-update-ref--tx-packed-input tx) t)
    (ngit-ref-finish repo (ngit-update-ref--tx-input tx) t))
  (when (and (not (ngit-update-ref--tx-prepared tx)) (ngit-update-ref--tx-drops tx))
    (ngit-ref-abort-unprepared
     repo (mapcar (lambda (ref) (list nil nil ref)) (reverse (ngit-update-ref--tx-drops tx))))))

(defun ngit-update-ref--log-directories (dir)
  "Return empty DIR's directories deepest first, or nil if any file exists."
  (let ((result (list dir)))
    (dolist (file (directory-files dir t "\\`[^.]\\|\\`\\.[^.]") result)
      (setq result
            (and result (file-directory-p file) (not (file-symlink-p file))
                 (let ((children (ngit-update-ref--log-directories file)))
                   (and children (append children result))))))))

(defun ngit-update-ref--check-log (repo ref file)
  "Check whether FILE can be appended, returning empty directories to remove."
  (let* ((relative (file-relative-name file (or (ngit-repo-toplevel repo)
                                               (ngit-repo-gitdir repo))))
         (parent (file-name-directory (directory-file-name file)))
         dirs)
    (while (not (file-exists-p (directory-file-name parent)))
      (setq parent (file-name-directory (directory-file-name parent))))
    (when (file-directory-p file)
      (setq dirs (ngit-update-ref--log-directories file))
      (unless dirs
        (ngit-update-ref--fatal "cannot update the ref '%s': there are still logs under '%s'" ref relative)))
    (let ((reason (cond
                   ((not (file-directory-p parent)) "Not a directory")
                   ((not (file-writable-p (if (and (file-exists-p file) (not dirs))
                                             file parent)))
                    "Permission denied"))))
      (when reason
        (ngit-update-ref--fatal "cannot update the ref '%s': unable to append to '%s': %s"
                                ref relative reason)))
    dirs))

(defun ngit-update-ref--reflogs (repo edits)
  "Collect the reflogs to append before publishing any ref."
  (let (logs)
    (dolist (edit edits)
      (let* ((ref (ngit-update-ref--edit-ref edit))
             (kind (ngit-update-ref--edit-kind edit))
             (new (ngit-update-ref--edit-new edit))
             (raw (ngit-update-ref--edit-raw edit))
             (old (ngit-update-ref--edit-current edit))
             (target (ngit-update-ref--sym new))
             (log-new (or (ngit-update-ref--edit-reflog-new edit)
                          (if target (ngit-resolve-ref repo target) new)))
             (file (ngit--reflog-file repo ref))
             (ngit--force-reflog (and ngit-update-ref--create-log ref)))
        (when (and (memq kind '(update symref log)) log-new
                   (or (eq kind 'log) (not (equal raw new)))
                   (ngit--reflog-enabled-p repo ref file))
          (push (list ref old log-new (ngit-update-ref--check-log repo ref file)) logs))))
    (nreverse logs)))

(defun ngit-update-ref--commit (repo tx)
  (ngit-native-check-interrupt)
  (let* ((drop (ngit-update-ref--tx-drops tx))
         (common (ngit-repo-commondir repo))
         (edits (ngit-update-ref--tx-edits tx))
         (logs (ngit-update-ref--reflogs repo edits))
         (ident (and logs (ngit--branch-ident repo))))
    (dolist (log logs)
      (pcase-let ((`(,ref ,old ,new ,dirs) log))
        (dolist (dir dirs) (ngit-delete-directory dir))
        (let ((ngit--force-reflog (and ngit-update-ref--create-log ref)))
          (ngit--append-reflog repo ref old new ident ngit-update-ref--message))))
    (dolist (edit edits)
      (let ((kind (ngit-update-ref--edit-kind edit))
            (new (ngit-update-ref--edit-new edit))
            (lock (ngit-update-ref--edit-lock edit)))
        (when (and (memq kind '(update symref))
                   (not (equal new (ngit-update-ref--edit-raw edit))))
          (ngit-rename-file lock (substring lock 0 -5) t)
          (setf (ngit-update-ref--tx-locks tx)
                (delq lock (ngit-update-ref--tx-locks tx))))))
    (when drop
      (ngit--rewrite-packed-refs repo drop (ngit-update-ref--tx-packed tx))
      (when (ngit-update-ref--tx-packed-input tx)
        (setf (ngit-update-ref--tx-packed tx) nil))
      (ngit-ref-finish repo (ngit-update-ref--tx-packed-input tx))
      (setf (ngit-update-ref--tx-packed-input tx) nil)
      (dolist (ref drop)
        (let* ((file (ngit--ref-file repo ref))
               (log (ngit--reflog-file repo ref)))
          (when (file-exists-p file) (ngit-delete-file file))
          (when (file-exists-p log)
            (ngit-delete-file log)
            (ngit--remove-empty-dirs (file-name-directory log) (expand-file-name "logs/refs" common))))))
    (aset repo 4 nil)
    (let ((input (ngit-update-ref--tx-input tx)))
      (setf (ngit-update-ref--tx-input tx) nil)
      (ngit-update-ref--release repo tx)
      (setf (ngit-update-ref--tx-locks tx) nil (ngit-update-ref--tx-packed tx) nil)
      (dolist (ref drop)
        (ngit--remove-empty-dirs (file-name-directory (ngit--ref-file repo ref))
                                 (expand-file-name "refs" common)))
      (ngit-ref-finish repo input))))

(defun ngit-update-ref--oid (repo value format &rest args)
  (if (equal value "") ngit-hash-null
    (or (and value
             (ngit-rev-try repo value))
        (apply #'ngit-update-ref--fatal format args))))

(defun ngit-update-ref--words (line)
  (require 'ngit-attr-parse)
  (let ((tail line) words)
    (while tail
      (let* ((quoted (string-prefix-p "\"" tail))
             (decoded (and quoted (ngit--attr-unquote tail)))
             (end (if quoted (cdr decoded)
                    (or (string-match "[[:space:]]" tail) (length tail)))))
        (unless end (ngit-update-ref--fatal "badly quoted argument: %s" tail))
        (push (if quoted (car decoded) (substring tail 0 end)) words)
        (setq tail (when (< end (length tail))
                     (unless (= (aref tail end) ?\s)
                       (ngit-update-ref--fatal "unexpected character after argument: %s" tail))
                     (substring tail (1+ end))))))
    (nreverse words)))

(defun ngit-update-ref--oid-field (repo fields command ref label &optional required)
  (let ((value (car fields)))
    (cond (value (ngit-update-ref--oid repo value "%s %s: invalid <%s>: %s"
                                      command ref label value))
          (required (ngit-update-ref--fatal "%s %s: missing <%s>" command ref label)))))

(defun ngit-update-ref--target (command ref value label required)
  (cond
   ((and value (not (string-empty-p value)))
    (unless (ngit-update-ref--valid value)
      (ngit-update-ref--fatal "invalid ref format: %s" value))
    (concat "ref: " value))
   (required (ngit-update-ref--fatal "%s %s: missing <%s>" command ref label))))

(defun ngit-update-ref--parse-edit (repo command fields direct)
  (let ((ref (pop fields)) kind new old)
    (when (or (null ref) (string-empty-p ref))
      (ngit-update-ref--fatal "%s: missing <ref>" command))
    (unless (ngit-update-ref--valid ref)
      (ngit-update-ref--fatal "invalid ref format: %s" ref))
    (pcase command
      ((or "update" "create" "delete" "verify")
       (when (member command '("update" "create"))
         (setq new (ngit-update-ref--oid-field repo fields command ref "new-oid" t))
         (pop fields))
       (setq old (if (equal command "create") ngit-hash-null
                   (prog1 (ngit-update-ref--oid-field repo fields command ref "old-oid")
                     (pop fields))))
       (when (and (equal command "create") (equal new ngit-hash-null))
         (ngit-update-ref--fatal "create %s: zero <new-oid>" ref))
       (when (and (equal command "delete") (equal old ngit-hash-null))
         (ngit-update-ref--fatal "delete %s: zero <old-oid>" ref))
       (setq kind (cond ((equal command "verify") 'verify)
                        ((or (equal command "delete") (equal new ngit-hash-null)) 'delete)
                        (t 'update)))
       (when (and (eq kind 'verify) (null old)) (setq old ngit-hash-null))
       (when (eq kind 'delete) (setq new nil)))
      ((or "symref-create" "symref-update" "symref-delete" "symref-verify")
       (when (and (member command '("symref-delete" "symref-verify")) (not direct))
         (ngit-update-ref--fatal "%s: cannot operate with deref mode" command))
       (pcase command
         ((or "symref-create" "symref-update")
          (setq kind 'symref
                new (ngit-update-ref--target command ref (pop fields) "new-target" t))
          (if (equal command "symref-create") (setq old ngit-hash-null)
            (when fields
              (let ((type (pop fields)))
                (pcase type
                  ("ref" (setq old (ngit-update-ref--target command ref (pop fields) "old-target" t)))
                  ("oid" (setq old (ngit-update-ref--oid-field repo fields command ref "old-oid" t))
                   (pop fields))
                  (_ (ngit-update-ref--fatal "%s %s: invalid arg '%s' for old value"
                                            command ref type)))))))
         ((or "symref-delete" "symref-verify")
          (setq kind (if (equal command "symref-delete") 'delete 'verify)
                old (ngit-update-ref--target command ref (pop fields) "old-target" nil))
          (when (and (eq kind 'verify) (null old)) (setq old ngit-hash-null))))))
    (when fields
      (ngit-update-ref--fatal "%s %s: extra input:  %s\n" command ref (string-join fields " ")))
    (when (and (eq kind 'verify) (null new))
      (ngit-update-ref--check-name ref t))
    (make-ngit-update-ref--edit :kind kind :ref ref :new new :old old :direct direct)))

(defconst ngit-update-ref--nul-labels
  '(("update" "new-oid" "old-oid") ("create" "new-oid")
    ("delete" "old-oid") ("verify" "old-oid")
    ("symref-create" "new-target") ("symref-update" "new-target" "old-value")
    ("symref-delete" "old-target") ("symref-verify" "old-target")))

(defun ngit-update-ref--stdin (repo nul direct)
  (let ((state 'open) tx edits explicit next-direct command ref labels fields eof)
    (cl-labels
        ((action (line args)
           (cond
            ((equal line "start")
             (cond
              ((eq state 'prepared)
               (ngit-update-ref--fatal "prepared transactions can only be closed"))
              ((eq state 'closed) (setq edits nil))
              (explicit (ngit-update-ref--fatal "cannot restart ongoing transaction")))
             (setq state 'open explicit t)
             (ngit-update-ref--ack "start"))
            ((eq state 'closed) (ngit-update-ref--fatal "transaction is closed"))
            ((equal line "abort")
             (if tx (ngit-update-ref--release repo tx)
               (ngit-ref-abort-unprepared repo (mapcar #'ngit-update-ref--hook-edit (reverse edits))))
             (setq tx nil state 'closed)
             (ngit-update-ref--ack "abort"))
            ((member line '("prepare" "commit"))
             (when (and (eq state 'prepared) (equal line "prepare"))
               (ngit-update-ref--fatal "prepared transactions can only be closed"))
             (when (eq state 'open)
               (setq tx (make-ngit-update-ref--tx))
               (let ((failure (catch 'ngit-update-ref-error
                                (ngit-update-ref--prepare repo tx (reverse edits))
                                nil)))
                 (when failure (ngit-update-ref--fatal "%s: %s" line failure))))
             (if (equal line "prepare") (setq state 'prepared)
               (let ((failure (catch 'ngit-update-ref-error
                                (ngit-update-ref--commit repo tx)
                                nil)))
                 (when failure (ngit-update-ref--fatal "commit: %s" failure)))
               (setq tx nil state 'closed))
             (ngit-update-ref--ack line))
            ((eq state 'prepared) (ngit-update-ref--fatal "prepared transactions can only be closed"))
            ((equal line "option no-deref") (setq next-direct t))
            ((string-prefix-p "option " line)
             (ngit-update-ref--fatal "option unknown: %s\n" (substring line 7)))
            (args
             (push (ngit-update-ref--parse-edit repo line args (or next-direct direct)) edits)
             (setq next-direct nil))
            ((equal line "") (ngit-update-ref--fatal "empty command in input"))
            ((string-match-p "\\`[[:space:]]" line)
             (ngit-update-ref--fatal "whitespace before command: %s\n" line))
            (t (ngit-update-ref--fatal "unknown command: %s\n" line))))
         (record (line)
           (cond
            (labels
             (let ((label (pop labels)))
               (when (and (equal label "old-value") (member line '("oid" "ref")))
                 (push (if (equal line "oid") "old-oid" "old-target") labels))
               (unless (and (equal line "")
                            (member label '("old-value" "old-oid")))
                 (push line fields))
               (unless labels
                 (action command (cons ref (nreverse fields)))
                 (setq command nil ref nil fields nil))))
            (t
             (let* ((end (string-search " " line))
                    (name (if end (substring line 0 end) line))
                    (args (and end (substring line (1+ end))))
                    (spec (assoc name ngit-update-ref--nul-labels)))
               (cond
                ((and spec nul)
                 (unless (and args (not (string-empty-p args)))
                   (ngit-update-ref--fatal "%s: missing <ref>" name))
                 (unless (ngit-update-ref--valid args)
                   (ngit-update-ref--fatal "invalid ref format: %s" args))
                 (setq command name ref args labels (cdr spec)))
                (spec (action name (if args (ngit-update-ref--words args) (list nil))))
                (t (action line nil)))))))
         (partial (line)
           (if labels
               (ngit-update-ref--fatal "%s %s: unexpected end of input when reading <%s>"
                                       command ref (car labels))
             (let* ((words (ngit-update-ref--words line))
                    (spec (assoc (car words) ngit-update-ref--nul-labels)))
               (if spec
                   (ngit-update-ref--fatal "%s %s: unexpected end of input when reading <%s>"
                                           (car words) (cadr words)
                                           (nth (min (1- (length spec)) (max 1 (1- (length words)))) spec))
                 (ngit-update-ref--fatal "unknown command: %s" line))))))
      (unwind-protect
          (progn
            (ngit-native-map-stdin-records (if nul "\0" "\n") #'record #'partial)
            (when labels (partial ""))
            (setq eof t)
            (cond
             ((and (eq state 'open) (not explicit))
              (setq tx (make-ngit-update-ref--tx))
              (ngit-update-ref--prepare repo tx (reverse edits))
              (ngit-update-ref--commit repo tx)
              (setq tx nil))
             ((and explicit (eq state 'open))
              (ngit-ref-abort-unprepared repo (mapcar #'ngit-update-ref--hook-edit (reverse edits))))))
        (when tx (ngit-update-ref--release repo tx (not (and eof (eq state 'prepared)))))))))

(defun ngit-update-ref--single (repo ref value old delete direct)
  (let* ((new (unless delete
                (ngit-update-ref--oid repo value "%s: not a valid SHA1" value)))
         (old (when old (ngit-update-ref--oid repo old "%s: not a valid old SHA1" old)))
         (kind (if (or delete (equal new ngit-hash-null)) 'delete 'update))
         (tx (make-ngit-update-ref--tx)))
    (when (and delete (equal old ngit-hash-null)) (setq old nil))
    (let ((failure
           (catch 'ngit-update-ref-error
             (unwind-protect
                 (progn
                   (ngit-update-ref--check-name ref)
                   (ngit-update-ref--prepare
                    repo tx (list (make-ngit-update-ref--edit
                                   :ref ref :kind kind :new (and (eq kind 'update) new)
                                   :old old :direct direct)))
                   (ngit-update-ref--commit repo tx)
                   (setq tx nil))
               (when tx (ngit-update-ref--release repo tx t)))
             nil)))
      (when failure
        (if delete (ngit--die-with 1 "error: %s" failure)
          (ngit--die "fatal: update_ref failed for ref '%s': %s" ref failure))))))

(defun ngit-cmd-update-ref (repo args)
  "Update, verify, or delete refs in REPO."
  (let (stdin nul delete direct positional
              ngit-update-ref--message ngit-update-ref--create-log)
    (while args
      (let ((arg (car args)))
        (cond
         ((equal arg "--") (setq positional (nconc (reverse (cdr args)) positional) args nil))
         ((equal arg "-m")
          (unless (cdr args) (ngit-cli-options--missing-value "update-ref" ?m))
          (setq ngit-update-ref--message (cadr args) args (cddr args))
          (when (equal ngit-update-ref--message "")
            (ngit--die "fatal: Refusing to perform update with empty message.")))
         ((and (> (length arg) 2) (string-prefix-p "-" arg) (not (string-prefix-p "--" arg)))
          (setq args (ngit-cli-options--short-options args "update-ref" "dz" "m" nil nil)))
         (t
          (pop args)
          (pcase arg
            ("-h" (ngit--option-help "update-ref"))
            ("-d" (setq delete t))
            ("-z" (setq nul t))
            ("--stdin" (setq stdin t))
            ("--no-stdin" (setq stdin nil))
            ("--no-deref" (setq direct t))
            ("--deref" (setq direct nil))
            ("--create-reflog" (setq ngit-update-ref--create-log t))
            ("--no-create-reflog" (setq ngit-update-ref--create-log nil))
            (_ (if (and (string-prefix-p "-" arg) (not (equal arg "-")))
                   (or (ngit-cli-options--option-error "update-ref" arg "error: unknown option '%s'" arg)
                       (ngit--option-help "update-ref"))
                 (push arg positional))))))))
    (setq positional (nreverse positional))
    (when (or (and stdin (or positional delete)) (and nul (not stdin))
              (and (not stdin)
                   (not (memq (length positional) (if delete '(1 2) '(2 3))))))
      (require 'ngit-cli-usage)
      (ngit-native-write-stderr (ngit-cli--option-error-usage "update-ref"))
      (ngit--die-with 129 ""))
    (condition-case err
        (let ((failure
               (catch 'ngit-update-ref-error
                 (ngit-update-ref--with-interrupts
                  (lambda ()
                    (if stdin (ngit-update-ref--stdin repo nul direct)
                      (ngit-update-ref--single repo (car positional) (cadr positional)
                                               (if delete (cadr positional) (nth 2 positional))
                                               delete direct))))
                 nil)))
          (when failure (ngit--die "fatal: %s" failure)))
      (ngit-native-interrupt (ngit--die-with (+ 128 (cadr err)) "")))))

(provide 'ngit-update-ref)
;;; ngit-update-ref.el ends here
