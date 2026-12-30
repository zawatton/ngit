;;; ngit-archive.el --- Export Git trees as archives -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ngit-rev)
(require 'ngit-config)
(require 'ngit-match)
(require 'ngit-paths)
(require 'ngit-pathspec)
(require 'ngit-native)

(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit--parse-approxidate "ngit-date" (s &optional careful))
(declare-function ngit-archive-tar "ngit-archive-tar" (write stamp commit mask entries))
(declare-function ngit-archive-zip "ngit-archive-zip" (write stamp commit level entries))
(declare-function ngit-archive-gzip "ngit-archive-zip" (write level producer))
(declare-function ngit-archive-remote "ngit-archive-remote" (repo url exec args write run))
(declare-function ngit-archive-filter "ngit-archive-remote" (command level output produce))
(declare-function ngit-convert-to-worktree "ngit-convert" (repo path data &optional stack-reader))
(declare-function ngit--parse-date "ngit-commit" (s))
(declare-function ngit-commit "ngit-log" (hex))
(declare-function ngit-parse-commit-object "ngit-log" (repo c))
(declare-function ngit-format-user "ngit-log" (c fmt date-mode))
(declare-function ptr-write-bytes "ext:nelisp" (address bytes))
(defvar ngit--rv-repo)
(defvar ngit--commit-table)
(defvar ngit-archive--remote nil)
(defvar ngit-archive--diagnostic #'ngit-native-write-stderr)

(defconst ngit-archive--usage
  "usage: git archive [<options>] <tree-ish> [<path>...]
   or: git archive --list
   or: git archive --remote <repo> [--exec <cmd>] [<options>] <tree-ish> [<path>...]
   or: git archive --remote <repo> [--exec <cmd>] --list

    --[no-]format <fmt>   archive format
    --[no-]prefix <prefix>
                          prepend prefix to each pathname in the archive
    --[no-]add-file <file>
                          add untracked file to archive
    --[no-]add-virtual-file <path:content>
                          add untracked file to archive
    -o, --[no-]output <file>
                          write the archive to this file
    --[no-]worktree-attributes
                          read .gitattributes in working directory
    -v, --[no-]verbose    report archived files on stderr
    --mtime <time>        set modification time of archive entries
    -NUM                  set compression level

    -l, --[no-]list       list supported archive formats

    --[no-]remote <repo>  retrieve the archive from remote repository <repo>
    --[no-]exec <command> path to the remote git-upload-archive command

")

(declare-function ngit-promisor-prefetch-tree "ngit-promisor" (repo tree))

(defun ngit-archive--formats (repo)
  "Read configured tar filters and return the format registry."
  (let ((formats (list (cons "tar" 'tar) (cons "tgz" 'gzip) (cons "tar.gz" 'gzip))))
    (dolist (entry (ngit-config-entries repo))
      (when (string-match "\\`tar\\.\\(.+\\)\\.command\\'" (car entry))
        (let ((name (match-string 1 (car entry))) (cmd (cdr entry)))
          (when (and (stringp cmd) (not (member name '("tar" "zip"))))
            (let ((existing (assoc name formats)))
              (if existing (setcdr existing cmd)
                (setq formats (append formats (list (cons name cmd))))))))))
    (setq formats (append formats (list (cons "zip" 'zip))))
    (if ngit-archive--remote
        (seq-filter (lambda (entry)
                      (ngit-config-bool repo (concat "tar." (car entry) ".remote")
                                        (member (car entry) '("tar" "tgz" "tar.gz" "zip"))))
                    formats)
      formats)))

(defun ngit-archive--format (formats output)
  (or (and output
           (car (seq-find (lambda (entry) (string-suffix-p (concat "." (car entry)) output))
                          (sort (copy-sequence formats)
                                (lambda (a b) (> (length (car a)) (length (car b))))))))
      "tar"))

(defun ngit-archive--extra (value prefix virtual)
  "Parse an added member, preserving the file prefix at the option position."
  (if virtual
      (let* ((quoted (and (string-prefix-p "\"" value) (ngit--attr-unquote value)))
             (colon (if quoted (cdr quoted) (string-search ":" value))))
        (unless (and colon (< colon (length value)) (= (aref value colon) ?:))
          (ngit--die "fatal: missing colon: '%s'" value))
        (let ((name (if quoted (car quoted) (substring value 0 colon))))
          (when (string-empty-p name) (ngit--die "fatal: empty file name: '%s'" value))
          (vector (ngit-refname-bytes name) #o100644 nil
                  (ngit-refname-bytes (substring value (1+ colon))))))
    (let* ((path (expand-file-name value (or ngit--invocation-directory default-directory)))
           (mode (file-modes path)))
      (unless mode (ngit--die "fatal: File not found: %s" value))
      (unless (file-regular-p path)
        (ngit--die "fatal: Not a regular file: %s" value))
      (vector (concat prefix (ngit-refname-bytes (file-name-nondirectory value)))
              (if (= 0 (logand mode #o100)) #o100644 #o100755) path nil))))

(defconst ngit-archive--long-options
  '("format" "prefix" "add-file" "add-virtual-file" "output" "mtime" "remote" "exec"
    "list" "verbose" "worktree-attributes" "no-format" "no-prefix" "no-output"
    "no-exec" "no-remote" "no-list" "no-verbose" "no-worktree-attributes"
    "no-add-file" "no-add-virtual-file"))

(defun ngit-archive--expand-remote-option (arg help-output)
  (if (not (string-prefix-p "--" arg))
      arg
    (let* ((separator (string-search "=" arg))
           (name (substring arg 2 separator))
           (matches (unless (member name ngit-archive--long-options)
                      (seq-filter (lambda (option) (string-prefix-p name option))
                                  ngit-archive--long-options))))
      (when (cdr matches)
        (let ((choices (last matches 2)))
          (funcall ngit-archive--diagnostic
                   (format "error: ambiguous option: %s (could be --%s or --%s)\n"
                           name (car choices) (cadr choices))))
        (funcall help-output ngit-archive--usage)
        (ngit--die-with 129 ""))
      (if matches (concat "--" (car matches) (and separator (substring arg separator))) arg))))

(defun ngit-archive--options (args &optional help-output)
  "Parse ARGS, also preserving the options forwarded to the remote service."
  (let (result extras forwarded rest stop)
    (while args
      (let ((arg (pop args)))
        (when (and help-output (not stop) (not (equal arg "--")))
          (setq arg (ngit-archive--expand-remote-option arg help-output)))
        (cond
         ((or stop (equal arg "-") (not (string-prefix-p "-" arg))) (push arg rest))
         ((equal arg "--") (push arg forwarded) (setq stop t))
         ((member arg '("-l" "--list" "--no-list"))
          (push arg forwarded) (setq result (plist-put result :list (not (equal arg "--no-list")))))
         ((member arg '("-v" "--verbose" "--no-verbose"))
          (push arg forwarded) (setq result (plist-put result :verbose (not (equal arg "--no-verbose")))))
         ((member arg '("--worktree-attributes" "--no-worktree-attributes"))
          (push arg forwarded)
          (setq result (plist-put result :worktree (equal arg "--worktree-attributes"))))
         ((string-match-p "\\`-[0-9]+\\'" arg)
          (push arg forwarded) (setq result (plist-put result :level (string-to-number (substring arg 1)))))
         ((member arg '("--no-format" "--no-prefix" "--no-output" "--no-exec" "--no-remote"))
          (setq result (plist-put result (intern (concat ":" (substring arg 5))) nil))
          (when (member arg '("--no-format" "--no-prefix")) (push arg forwarded)))
         ((or (string-match "\\`--\\(format\\|prefix\\|add-file\\|add-virtual-file\\|output\\|mtime\\|remote\\|exec\\)\\(?:=\\(?:.\\|
\\)*\\)?\\'" arg)
              (string-prefix-p "-o" arg))
          (let* ((key (if (string-prefix-p "-o" arg) "output" (match-string 1 arg)))
                 (joined (if (string-prefix-p "-o" arg) (and (> (length arg) 2) (substring arg 2))
                           (let ((equal (string-search "=" arg)))
                             (and equal (substring arg (1+ equal))))))
                 (value (or joined (pop args))))
            (unless value
              (if help-output
                  (ngit--die-with 129 "error: option `%s' requires a value" key)
                (ngit--die-with 129 "error: option `%s' requires a value\n%s" arg ngit-archive--usage)))
            (unless (member key '("output" "remote" "exec"))
              (push (concat "--" key "=" value) forwarded))
            (if (member key '("add-file" "add-virtual-file"))
                (push (list value (or (plist-get result :prefix) "") (equal key "add-virtual-file")) extras)
              (setq result (plist-put result (intern (concat ":" key)) value)))))
         ((member arg '("--no-add-file" "--no-add-virtual-file"))
          (push arg forwarded) (setq extras nil))
         ((equal arg "-h")
          (funcall (or help-output #'ngit--emit) ngit-archive--usage)
          (setq result (plist-put result :help t))
          (setq args nil))
         (t (ngit--die-with 129 "%s\n%s"
                            (if (and help-output (= (length arg) 2))
                                (format "error: unknown switch `%c'" (aref arg 1))
                              (format "error: unknown option `%s'" (string-remove-prefix "--" arg)))
                            ngit-archive--usage)))))
    (setq result (plist-put result :args (nreverse rest)))
    (setq result (plist-put result :forward (append (nreverse forwarded) (plist-get result :args))))
    (plist-put result :extras (nreverse extras))))

(defun ngit-archive--put (fd bytes)
  (let* ((size (length bytes))
         (capacity (min size 65536))
         (address (ngit-native--buffer-address 3 (max 1 capacity)))
         (offset 0))
    (while (< offset size)
      (let* ((end (min size (+ offset capacity))) (done 0) (n (- end offset)))
        (ptr-write-bytes address (if (= n size) bytes (substring bytes offset end)))
        (while (< done n)
          (let ((written (ngit-native-fd-write fd (+ address done) (- n done))))
            (cond ((> written 0) (setq done (+ done written)))
                  ((/= written -4) (ngit--die "fatal: archive write failed (errno %d)" (- written))))))
        (setq offset end)))))

(defun ngit-archive--tree (repo oid)
  (ngit-parse-tree (cdr (ngit-read-object repo oid))))

(defun ngit-archive--attr-file (repo tree base worktree)
  (if worktree (ngit--read-worktree-attr-file repo base)
    (let ((source (concat base ".gitattributes"))
          (entry (seq-find (lambda (e) (and (string= (nth 1 e) ".gitattributes")
                                          (string-prefix-p "100" (car e)))) tree)))
      (when entry
        (ngit--parse-attr-data (cdr (ngit-read-object repo (nth 2 entry))) base source)))))

(defun ngit-archive--substitute (repo commit data)
  (let ((ngit--rv-repo repo) (ngit--commit-table (make-hash-table :test 'equal))
        (start 0) match end parts)
    (require 'ngit-log)
    (while (and (setq match (string-search "$Format:" data start))
                (setq end (string-search "$" data (+ match 8))))
      (push (substring data start match) parts)
      (push (ngit-refname-bytes
             (ngit-format-user (ngit-parse-commit-object repo (ngit-commit commit))
                               (substring data (+ match 8) end) 'default)) parts)
      (setq start (1+ end)))
    (if parts (concat (apply #'concat (nreverse parts)) (substring data start)) data)))

(defun ngit-archive--walk (repo tree base stack worktree visit)
  "Visit tree metadata and attributes, descending when VISIT permits."
  (dolist (entry tree)
    (let* ((mode (string-to-number (nth 0 entry) 8))
           (name (nth 1 entry))
           (oid (nth 2 entry))
           (path (concat base name))
           (directory (memq mode '(#o40000 #o160000)))
           (attrs (and stack
                       (ngit--attr-resolve stack path (length base)
                                           '("export-ignore" "export-subst") directory)))
           (descend (funcall visit path mode oid attrs stack)))
      (when (and descend (= mode #o40000))
        (let* ((child (ngit-archive--tree repo oid))
               (base (concat path "/"))
               (attrs (and stack (ngit--attr-extend-stack
                                  stack (ngit-archive--attr-file repo child base worktree)))))
          (ngit-archive--walk repo child base attrs worktree visit))))))

(defun ngit-archive--stream-file (path)
  "Return the size and a chunk producer for a regular file PATH."
  (let ((size (ngit-native-file-size path)))
    (cons size
          (lambda (write)
            (unwind-protect
                (let ((offset 0))
                  (while (< offset size)
                    (let* ((length (min 65536 (- size offset)))
                           (bytes (ngit-native-read-bytes path offset length)))
                      (unless (= (length bytes) length)
                        (ngit--die "fatal: '%s' changed while reading" path))
                      (funcall write bytes)
                      (setq offset (+ offset length)))))
              (ngit-native-close path))))))

(defun ngit-archive--selection (repo oid cwd worktree)
  "Return the selected subtree and its inherited attribute stack for CWD."
  (let* ((tree (ngit-archive--tree repo oid))
         (stack (ngit--attr-make-stack
                 (ngit-read-attr-file (expand-file-name "info/attributes" (ngit-repo-commondir repo)) "")
                 (ngit-archive--attr-file repo tree "" worktree)
                 (ngit-read-attr-file (ngit--attr-global-file repo) "")))
         (base ""))
    (dolist (component (split-string cwd "/" t))
      (let ((entry (seq-find (lambda (entry)
                               (and (equal (car entry) "40000")
                                    (equal (nth 1 entry) component)))
                             tree)))
        (setq tree (and entry (ngit-archive--tree repo (nth 2 entry)))
              base (concat base component "/"))
        (when entry
          (setq stack (ngit--attr-extend-stack
                       stack (ngit-archive--attr-file repo tree base worktree))))))
    (cons tree stack)))

(defvar ngit-pathspec-attr-stack-reader)

(defun ngit-archive--entries (repo root-oid cwd paths prefix commit options extras stream-files)
  "Return a visitor that writes each selected member's metadata and bytes."
  (let* ((worktree (plist-get options :worktree))
         (verbose (plist-get options :verbose))
         (_prefetch (when (ngit--partial-p repo)
                      (require 'ngit-promisor)
                      (ngit-promisor-prefetch-tree repo (ngit-hex root-oid))))
         (items (let ((items (ngit-pathspec-items repo paths)))
                  ;; Exclusions alone come with an added item for the whole
                  ;; work tree; here they apply to the current directory.
                  (if (> (length items) (length paths)) (cdr items) items)))
         (ngit-pathspec-tree-walk t)
         (cwd-prefix (if (string-empty-p cwd) "" (concat cwd "/")))
         (attr-stacks (make-hash-table :test 'equal))
         (attr-reader (lambda (_repo dir)
                        (or (gethash dir attr-stacks)
                            (puthash dir (cdr (ngit-archive--selection repo root-oid dir worktree))
                                     attr-stacks))))
         (ngit-pathspec-attr-stack-reader attr-reader)
         (selected-dirs (and items (make-hash-table :test 'equal)))
         (selection (ngit-archive--selection repo root-oid cwd worktree))
         (tree (car selection))
         (stack (cdr selection))
         (conversion-stacks (unless (string-empty-p cwd) (make-hash-table :test 'equal))))
    (when items
      (dolist (item items)
        (let ((path (if (vectorp item) (aref item 0) item)))
          (unless (or (string= path cwd) (string-prefix-p cwd-prefix path)
                      (and (vectorp item) (aref item 4)))
            (ngit--die "fatal: pathspec '%s' matches files outside the current directory"
                       (nth (cl-position item items) paths)))))
      ;; Each pathspec must find a path by itself; an exclusion finds what it
      ;; leaves.  Git also looks at the current directory's own entry.
      (let* ((find (lambda (pending path)
                     (seq-remove (lambda (item)
                                   (if (and (vectorp item) (aref item 4))
                                       (not (if (string-suffix-p "/" path)
                                                (ngit-pathspec-directory-p item (substring path 0 -1))
                                              (ngit-pathspec-item-match-p item path)))
                                     (or (equal item cwd) (ngit-pathspec-item-match-p item path))))
                                 pending)))
             (pending (if (string-empty-p cwd) items (funcall find items cwd-prefix))))
        (ngit-archive--walk
         repo tree "" nil nil
         (lambda (path mode _oid _attrs _stack)
           (let ((item-path (if (memq mode '(#o40000 #o160000)) (concat path "/") path))
                 (root-path (concat cwd-prefix path)))
             (unless (string-empty-p cwd-prefix)
               (setq item-path (concat cwd-prefix item-path)))
             (setq pending (funcall find pending item-path))
             (when (ngit-pathspec-match-p items item-path)
               (let ((parent (file-name-directory root-path)))
                 (while (and parent (> (length parent) (length cwd-prefix)))
                   (puthash (substring parent (length cwd-prefix) -1) t selected-dirs)
                   (setq parent (file-name-directory (substring parent 0 -1)))))
               (when (= mode #o40000) (puthash path t selected-dirs))))
           t))
        (when pending
          (let* ((item (car pending))
                 (path (or (and (vectorp item) (aref item 6))
                           (nth (cl-position item items) paths))))
            (ngit--die "fatal: pathspec '%s' did not match any files" path)))))
    (lambda (write)
      (let ((ngit-pathspec-tree-walk t)
            (ngit-pathspec-attr-stack-reader attr-reader))
        (cl-labels ((put (path mode oid data &optional extra)
                      (when (and verbose (not extra))
                        (funcall ngit-archive--diagnostic (concat path "\n")))
                      (funcall write path mode oid data)))
          (when (string-suffix-p "/" prefix)
            (put (concat (string-trim-right prefix "/+") "/") #o40000 (ngit-hex root-oid) nil))
          (let (pending)
            (ngit-archive--walk
             repo tree cwd-prefix stack worktree
             (lambda (root-path mode oid attrs entry-stack)
               (let* ((directory (memq mode '(#o40000 #o160000)))
                      (root-path (if directory (concat root-path "/") root-path))
                      (path (substring root-path (length cwd-prefix))))
                 (while (and pending (not (string-prefix-p (caar pending) path)))
                   (pop pending))
                 (let ((ignored (eq (cdr (assoc "export-ignore" attrs)) 'set)))
                   (cond
                    ((= mode #o40000)
                     (when (and (not ignored)
                                (or (not items) (gethash (substring path 0 -1) selected-dirs)))
                       (push (cons path oid) pending)
                       t))
                    ((ngit-paths-match-p items root-path)
                     (dolist (parent (nreverse pending))
                       (put (concat prefix (car parent)) #o40000 (ngit-hex (cdr parent)) nil))
                     (setq pending nil)
                     (unless ignored
                       (let ((data (unless directory (cdr (ngit-read-object repo oid)))))
                         (when (and data (/= mode #o120000))
                           (require 'ngit-convert)
                           (setq data
                                 (ngit-convert-to-worktree
                                  repo path data
                                  (lambda (_repo dir)
                                    (if conversion-stacks
                                        (or (gethash dir conversion-stacks)
                                            (puthash dir
                                                     (cdr (ngit-archive--selection repo root-oid dir worktree))
                                                     conversion-stacks))
                                      entry-stack))))
                           (when (and commit (eq (cdr (assoc "export-subst" attrs)) 'set))
                             (setq data (ngit-archive--substitute repo commit data))))
                         (put (concat prefix path) mode (ngit-hex oid) data))))))))))
          (let ((number 0))
            (dolist (extra extras)
              (let* ((file (aref extra 2))
                     (data (cond ((not file) (aref extra 3))
                                 (stream-files (ngit-archive--stream-file file))
                                 (t (when (> (ngit-native-file-size file) #xffffffff)
                                      (ngit--die "fatal: ZIP archive member exceeds the supported size"))
                                    (ngit--read-file file))))
                     (oid (format "%016x000000000000000000000000" (cl-incf number))))
                (put (aref extra 0) (aref extra 1) oid data t)))))))))

(defun ngit-archive--write (repo options write &optional output)
  (let* ((formats (ngit-archive--formats repo))
         (args (plist-get options :args))
         (format (or (plist-get options :format) (ngit-archive--format formats output)))
         (backend (cdr (assoc format formats)))
         (level (or (plist-get options :level) -1))
         (prefix (ngit-refname-bytes (or (plist-get options :prefix) "")))
         (extras (let ((requested (plist-get options :extras)))
                   (when (and ngit-archive--remote requested)
                     (ngit--die "fatal: options '--add-file' and '--remote' cannot be used together"))
                   (mapcar (lambda (extra) (apply #'ngit-archive--extra extra)) requested))))
    (cond
     ((plist-get options :list)
      (dolist (entry formats) (funcall write (concat (car entry) "\n"))) 0)
     ((not args)
      (funcall ngit-archive--diagnostic ngit-archive--usage) 129)
     (t
      (unless repo (ngit--die "fatal: not a git repository (or any of the parent directories): .git"))
      (unless backend (ngit--die "fatal: Unknown archive format '%s'" format))
      (when (or (and (eq backend 'tar) (>= level 0))
                (and (eq backend 'zip) (> level 9)))
        (ngit--die "fatal: Argument not supported for format '%s': -%d" format level))
      (when (and (eq backend 'gzip) (> level 9))
        (ngit--die "fatal: deflateInit2: stream consistency error (no message)"))
      (let* ((rev (car args))
             (remote-base (and ngit-archive--remote (car (split-string rev ":"))))
             (hex (progn
                    (when (and remote-base
                               (not (ngit-config-bool repo "uploadarchive.allowunreachable" nil))
                               (not (car (ngit-dwim-ref repo remote-base))))
                      (ngit--die "fatal: no such ref: %s" remote-base))
                    (ngit-rev-try repo rev)))
             (commit (and hex (ngit-rev-lookup-commit repo hex t)))
             (tree (and hex (ngit-rev-lookup-tree repo hex)))
             (cwd (ngit-paths-prefix repo))
             (stamp (cond ((plist-get options :mtime)
                           (require 'ngit-date)
                           (require 'ngit-log)
                           (let ((date (plist-get options :mtime)))
                             (if (string-match-p "\\`@?[0-9]+ +[-+][0-9]\\{4\\}\\'" date)
                                 (progn (require 'ngit-commit)
                                        (string-to-number (ngit--parse-date date)))
                               (ngit--parse-approxidate date))))
                          (commit
                           (require 'ngit-log)
                           (aref (ngit-parse-commit-object repo (ngit-commit commit)) 3))
                          (t (floor (float-time))))))
        (unless hex (ngit--die "fatal: not a valid object name: %s" rev))
        (unless tree (ngit--die "fatal: not a tree object: %s" hex))
        (let* ((oid (ngit-unhex tree))
               (entries (ngit-archive--entries repo oid cwd (cdr args) prefix commit options extras
                                               (not (eq backend 'zip)))))
          (if (eq backend 'zip)
              (progn (require 'ngit-archive-zip)
                     (ngit-archive-zip write stamp commit level entries))
            (require 'ngit-archive-tar)
            (let* ((setting (or (ngit-config-get repo "tar.umask") "002"))
                   (mask (if (equal setting "user") (logand #o777 (lognot (ngit-native-creation-mode #o777)))
                           (ngit-config-int repo "tar.umask" #o002)))
                   (tar (lambda (sink) (ngit-archive-tar sink stamp commit mask entries))))
              (cond ((eq backend 'tar) (funcall tar write))
                    ((eq backend 'gzip)
                     (require 'ngit-archive-zip)
                     (ngit-archive-gzip write level tar))
                    (t (require 'ngit-archive-remote)
                       (ngit-archive-filter backend level output tar)))))))
      0))))

(defun ngit-cmd-archive (repo args)
  (let* ((options (ngit-archive--options args))
         (file (plist-get options :output))
         (file (and file (expand-file-name file (or ngit--invocation-directory default-directory))))
         (remote (plist-get options :remote))
         (fd (if file (ngit-native-fd-open file #o1101 #o666) 1)))
    (when (< fd 0)
      (ngit--die "fatal: could not create archive file '%s'" (plist-get options :output)))
    (unwind-protect
        (let ((write (lambda (bytes) (ngit-archive--put fd bytes))))
          (cond
           ((plist-get options :help) 129)
           (remote
            (require 'ngit-archive-remote)
            (let ((forward (plist-get options :forward)))
              (when (and file (not (plist-get options :format)))
                (push (concat "--format=" (ngit-archive--format (ngit-archive--formats repo) file))
                      forward))
              (ngit-archive-remote
               repo remote (plist-get options :exec) forward write
               (lambda (remote-repo)
                 (let ((ngit-archive--remote t))
                   (ngit-archive--write remote-repo options write file))))))
           (t (ngit-archive--write repo options write file))))
      (when file (ngit-native-fd-close fd)))))

(provide 'ngit-archive)
;;; ngit-archive.el ends here
