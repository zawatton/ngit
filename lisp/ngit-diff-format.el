;;; ngit-diff-format.el --- diff output format options -*- lexical-binding: t; -*-

;;; Commentary:

;; Shared state and small helpers for Git diff output formatting.  The
;; command parsers own option ordering; this file keeps formatting policy
;; separate from diff generation.

;;; Code:

(defvar ngit-hash-hex)
(defvar ngit-hash-null)
(defvar ngit-diff--submodule-format)
(defvar ngit-submodule-ignore-argument)

(defvar ngit-diff--check)
(defvar ngit-diff--check-lines)
(defvar ngit-diff--check-failed)
(defvar ngit-diff--filter)
(defvar ngit-diff--force-text)
(defvar ngit-diff--function-context)
(defvar ngit-diff--ignore-submodules)
(defvar ngit-diff--inter-hunk-context)
(defvar ngit-diff--irreversible-delete)
(defvar ngit-diff--ext-diff nil)
(defvar ngit-diff--textconv nil)
(defvar ngit-diff--ita-visible)
(defvar ngit-diff--pickaxe)
(defvar ngit-diff--pickaxe-all)
(defvar ngit-diff--pickaxe-regex)
(defvar ngit-diff--pickaxe-icase nil)
(defvar ngit-diff-format--pickaxe-error-prefix "")
(defvar ngit-diff--rename-empty)
(defvar ngit-diff--rotate-to)
(defvar ngit-diff--skip-to)
(defvar ngit-diff-stat--compact-summary)
(defvar ngit-diff-stat--dirstat)
(defvar ngit-diff-stat--dirstat-cumulative)
(defvar ngit-diff--ws-error-highlight)
(defvar ngit-diff--ws-error-default)
(declare-function ngit--option-stop-p "ngit-cli" (arg))
(declare-function ngit-diff-slot "ngit-cli" (slot))
(declare-function ngit-diff-palette-parse-ws-highlight "ngit-diff-palette" (value))
(defvar ngit-diff--raw-no-abbrev)
(defvar ngit-diff--blob-pair)
(defvar ngit-diff--zero)
(defvar ngit--invocation-directory)
(defvar ngit--out-externals)
(declare-function ngit-diff-helper-expand "ngit-diff-helper" (text &optional divert))
(declare-function ngit-diff--conversion "ngit-diff" (repo path mode))
(declare-function ngit-diff-helper-convert "ngit-diff-helper"
                  (repo conversion path mode data bin &optional worktree))
(defvar ngit-mode-gitlink)
(defvar ngit--pp-color)
(defvar ngit-xdiff--whitespace-options)
(defvar ngit-diff-format--src-prefix nil
  "Prefix for the old side of patch paths.")
(defvar ngit-diff-format--dst-prefix nil
  "Prefix for the new side of patch paths.")
(defvar ngit-diff-format--line-prefix ""
  "Prefix added to each emitted diff line.")
(defvar ngit-diff-format--indicator-new nil)
(defvar ngit-diff-format--indicator-old nil)
(defvar ngit-diff-format--indicator-context nil)

(defun ngit-diff-format--resolve-mnemonic-prefixes (kind)
  "Resolve config mnemonic prefixes for diff KIND after revision parsing.

KIND is `index', `worktree', `cached', or `tree', matching Git's
run_diff_files, run_diff_index, and builtin_diff_tree entry points."
  (when (eq ngit-diff-format--src-prefix 'ngit-diff-format--mnemonic-src)
    (setq ngit-diff-format--src-prefix
          (pcase kind
            ('index "i/") ('tree "a/") (_ "c/"))))
  (when (eq ngit-diff-format--dst-prefix 'ngit-diff-format--mnemonic-dst)
    (setq ngit-diff-format--dst-prefix
          (pcase kind
            ('index "w/") ('cached "i/") ('tree "b/") (_ "w/")))))

(defun ngit-diff-format--patch-path (side path)
  "Return PATH prefixed for patch SIDE, either `src' or `dst'."
  (concat (if (eq side 'src) (or ngit-diff-format--src-prefix "a/")
            (or ngit-diff-format--dst-prefix "b/"))
          path))

(defun ngit-diff-format--parse-option (command arg args)
  "Parse formatting option ARG for COMMAND, consuming from ARGS as needed."
  (let ((key (substring arg 0 (or (string-match "=" arg) (length arg))))
        (value (and (string-match "=" arg) (substring arg (1+ (string-match "=" arg))))))
    (when (member key '("--src-prefix" "--dst-prefix" "--line-prefix"))
      (unless (string-match "=" arg)
        (unless args (ngit--option-missing command arg))
        (setq value (car args) args (cdr args))))
    (pcase key
      ("--src-prefix" (setq ngit-diff-format--src-prefix value))
      ("--dst-prefix" (setq ngit-diff-format--dst-prefix value))
      ("--line-prefix" (setq ngit-diff-format--line-prefix value))
      ("--no-prefix" (setq ngit-diff-format--src-prefix ""
                            ngit-diff-format--dst-prefix ""))
      ("--default-prefix" (setq ngit-diff-format--src-prefix "a/"
                                 ngit-diff-format--dst-prefix "b/"))
      ((or "--output-indicator-new" "--output-indicator-old"
           "--output-indicator-context")
       (unless (string-match "=" arg)
         (unless args (ngit--option-missing command arg))
         (setq value (car args) args (cdr args)))
       (unless (and (= (length value) 1) (= (string-bytes value) 1))
         (ngit--die-with
          129 "error: output-indicator-%s expects a character, got '%s'"
          (substring key (length "--output-indicator-")) value))
       (cond ((equal key "--output-indicator-new")
              (setq ngit-diff-format--indicator-new value))
             ((equal key "--output-indicator-old")
              (setq ngit-diff-format--indicator-old value))
             (t (setq ngit-diff-format--indicator-context value)))))
    args))

(defun ngit-diff-format--extract-output (args command)
  "Return (OUTPUT . ARGS), removing --output options before a separator."
  (let ((rest args) (kept nil) (output nil) (end nil))
    (while rest
      (let ((arg (pop rest)))
        (cond
         (end (push arg kept))
         ((ngit--option-stop-p arg) (setq end t) (push arg kept))
         ((string-prefix-p "--output=" arg)
          (setq output (substring arg 9)))
         ((equal arg "--output")
          (unless rest (ngit--option-missing command "--output"))
          (setq output (pop rest)))
         (t (push arg kept)))))
    (cons output (nreverse kept))))

(defun ngit-diff-format--capture-output (repo args kind output)
  "Capture the output of a diff invocation, optionally prefixing or writing it."
  (let* ((captured
          (let ((ngit--out nil) (status nil))
            (setq status
                  (if kind
                      (progn (require 'ngit-diff-no-index)
                             (ngit-cmd-diff-no-index repo args kind))
                    (ngit-cmd-diff--repo repo args)))
            (cons status (apply #'concat (nreverse ngit--out)))))
         (status (car captured))
         (text (cdr captured)))
    (when ngit-diff-format--line-prefix
      (setq text
            (if (string-search "\0" text)
                (ngit-diff-format--line-prefix-zero-text
                 text ngit-diff-format--line-prefix args)
              (ngit-diff-format--line-prefix-text
               text ngit-diff-format--line-prefix))))
    (if output
        (progn
          (require 'ngit-write)
          ;; An external diff writes to standard output all the same.
          (when ngit--out-externals (setq text (ngit-diff-helper-expand text t)))
          (ngit-write-file (expand-file-name
                            output (or ngit--invocation-directory default-directory))
                           text))
      (ngit--emit text))
    status))

(defun ngit-diff-format--parse-stat-option (arg args formats command)
  "Parse stat option ARG, consuming ARGS and returning (ARGS . FORMATS)."
  (require 'ngit-diff-stat)
  (let ((key (substring arg 0 (or (string-match "=" arg) (length arg))))
        (value (and (string-match "=" arg) (substring arg (1+ (string-match "=" arg))))))
    (cond
     ((equal key "--stat")
      (when value (ngit-diff-stat--parse-stat-option value))
      (setq formats (cons 'stat (delq 'none formats))))
     ((member key '("--shortstat" "--numstat" "--summary"))
      (setq formats (cons (intern (substring key 2)) (delq 'none formats))))
     ((member key '("--stat-width" "--stat-name-width" "--stat-graph-width" "--stat-count"))
      (unless value
        (unless args (ngit--option-missing command key))
        (setq value (car args) args (cdr args)))
      (ngit-diff-stat--set-width-option
       (cond ((equal key "--stat-width") 'stat)
             ((equal key "--stat-name-width") 'name)
             ((equal key "--stat-graph-width") 'graph) (t 'count)) value)
      (setq formats (cons 'stat (delq 'none formats))))
     ((equal key "--dirstat-by-file")
      (setq ngit-diff-stat--dirstat (ngit-diff-stat--parse-dirstat-option "files")
            formats (cons 'dirstat (delq 'none formats))))
     ((equal key "--cumulative")
      (setq ngit-diff-stat--dirstat-cumulative t
            ngit-diff-stat--dirstat (ngit-diff-stat--parse-dirstat-option "cumulative")
            formats (cons 'dirstat (delq 'none formats))))
     ((equal key "--dirstat")
      (setq ngit-diff-stat--dirstat (ngit-diff-stat--parse-dirstat-option value)
            formats (cons 'dirstat (delq 'none formats))))
     ((equal key "--compact-summary")
      (setq ngit-diff-stat--compact-summary t
            formats (cons 'stat (delq 'none formats))))
     ((equal key "--no-compact-summary") (setq ngit-diff-stat--compact-summary nil)))
    (cons args formats)))

(defun ngit-diff-format--shared-option-p (arg)
  "Cheap name check for shared diff-format options handled lazily."
  (or (member arg '("-W" "-D" "-a" "--text" "--no-text"
                    "--no-function-context" "--function-context"
                    "--irreversible-delete"
                    "--ext-diff" "--no-ext-diff" "--textconv" "--no-textconv"
                    "--pickaxe-regex" "--pickaxe-all" "--ita-visible-in-index"
                    "--ita-invisible-in-index" "--rename-empty" "--no-rename-empty"
                    "--ignore-submodules" "--submodule" "--check" "--ws-error-highlight"
                    "--diff-filter" "--rotate-to" "--skip-to"
                    "--inter-hunk-context" "-S" "-G" "--pickaxe-string" "--find-object"))
      (seq-some (lambda (prefix)
                  (string-prefix-p prefix arg))
                '("-S" "-G" "--inter-hunk-context=" "--ignore-submodules=" "--submodule="
                  "--ws-error-highlight=" "--diff-filter=" "--rotate-to=" "--skip-to="
                  "--pickaxe-string=" "--find-object="))))

(defun ngit-diff-format--parse-shared-option (command arg args formats)
  "Parse one shared diff option ARG and return (ARGS . FORMATS).
COMMAND names the diagnostic context; ARGS are remaining arguments."
  (let* ((attached (and (string-match "\\`-\\([SG]\\)\\(.+\\)\\'" arg)
                        (cons (concat "-" (match-string 1 arg))
                              (match-string 2 arg))))
         (key (or (car attached)
                  (substring arg 0 (or (string-match "=" arg) (length arg)))))
         (value (or (cdr attached)
                    (and (string-match "=" arg)
                         (substring arg (1+ (string-match "=" arg)))))))
    (pcase key
      ((or "-W" "--function-context") (setq ngit-diff--function-context t))
      ("--no-function-context" (setq ngit-diff--function-context nil))
      ("--inter-hunk-context"
       (unless value
         (unless args (ngit--option-missing command arg))
         (setq value (pop args)))
       (unless (string-match-p "\\`-?[0-9]+\\'" value)
         (ngit--die-with 129
                         "error: option `inter-hunk-context' expects a numerical value"))
       (setq ngit-diff--inter-hunk-context (string-to-number value)))
      ((or "-D" "--irreversible-delete") (setq ngit-diff--irreversible-delete t))
      ((or "-a" "--text") (setq ngit-diff--force-text t))
      ("--no-text" (setq ngit-diff--force-text nil))
      ("--ext-diff" (setq ngit-diff--ext-diff t))
      ("--no-ext-diff" (setq ngit-diff--ext-diff nil))
      ("--textconv" (setq ngit-diff--textconv t))
      ("--no-textconv" (setq ngit-diff--textconv nil))
      ((or "-S" "-G" "--pickaxe-string" "--find-object")
       (unless (or attached (string-match "=" arg))
         (unless args (ngit--option-missing command arg))
         (setq value (pop args)))
       (let ((kind (cond ((member key '("-S" "--pickaxe-string")) ?S)
                         ((equal key "-G") ?G) (t ?O))))
         (when (and ngit-diff--pickaxe (/= kind (car ngit-diff--pickaxe)))
           (ngit--die "%soptions '-G', '-S', and '--find-object' cannot be used together"
                      ngit-diff-format--pickaxe-error-prefix))
         (when (and (= kind ?G) ngit-diff--pickaxe-regex)
           (ngit--die "%soptions '-G' and '--pickaxe-regex' cannot be used together, use '--pickaxe-regex' with '-S'"
                    ngit-diff-format--pickaxe-error-prefix))
         (setq ngit-diff--pickaxe (cons kind value))))
      ("--pickaxe-regex"
       (when (and ngit-diff--pickaxe (= (car ngit-diff--pickaxe) ?G))
         (ngit--die "%soptions '-G' and '--pickaxe-regex' cannot be used together, use '--pickaxe-regex' with '-S'"
                    ngit-diff-format--pickaxe-error-prefix))
       (setq ngit-diff--pickaxe-regex t))
      ("--pickaxe-all" (setq ngit-diff--pickaxe-all t))
      ("--ita-visible-in-index" (setq ngit-diff--ita-visible t))
      ("--ita-invisible-in-index" (setq ngit-diff--ita-visible nil))
      ("--rename-empty" (setq ngit-diff--rename-empty t))
      ("--no-rename-empty" (setq ngit-diff--rename-empty nil))
      ("--ignore-submodules"
       (setq ngit-submodule-ignore-argument (or value "all"))
       (if (null value) (setq ngit-diff--ignore-submodules 'all)
         (setq value (downcase value))
         (unless (member value '("all" "dirty" "untracked" "none"))
           (ngit--die "fatal: bad --ignore-submodules argument: %s" value))
         (setq ngit-diff--ignore-submodules
               (unless (equal value "none") (intern value)))))
      ("--submodule"
       (setq value (or value "log"))
       (unless (member value '("short" "log" "diff"))
         (ngit--die-with 129 "error: failed to parse --submodule option parameter: '%s'" value))
       (setq ngit-diff--submodule-format value))
      ("--check" (setq ngit-diff--check t))
      ("--ws-error-highlight"
       (unless value
         (unless args (ngit--option-missing command arg))
         (setq value (pop args)))
       (require 'ngit-diff-palette)
       (let ((kinds (ngit-diff-palette-parse-ws-highlight value)))
         (when (integerp kinds)
           (ngit--die-with 129 "error: unknown value after ws-error-highlight=%s"
                           (substring value 0 kinds)))
         (setq ngit-diff--ws-error-highlight (list kinds))))
      ("--diff-filter"
       (unless value
         (unless args (ngit--option-missing command arg))
         (setq value (pop args)))
       (let ((bad (seq-find (lambda (ch)
                              (not (memq ch (string-to-list "ACDMRTUXBacdmrtuxb*"))))
                            value)))
         (when bad
           (ngit--die-with 129 "error: unknown change class '%c' in --diff-filter=%s"
                           bad value)))
       (setq ngit-diff--filter (unless (string-empty-p value) value)))
      ((or "--rotate-to" "--skip-to")
       (unless value
         (unless args (ngit--option-missing command arg))
         (setq value (pop args)))
       (if (equal key "--rotate-to")
           (setq ngit-diff--rotate-to value ngit-diff--skip-to nil)
         (setq ngit-diff--skip-to value ngit-diff--rotate-to nil))))
    (cons args formats)))

(defun ngit-diff-format--indicators (text)
  "Replace leading patch markers in TEXT, preserving its final newline."
  (let ((start 0) (length (length text)))
    (while (< start length)
      (let ((end (or (string-match "\n" text start) length)))
        (when (< start end)
          (let ((replacement (cond ((= (aref text start) ?+)
                                    ngit-diff-format--indicator-new)
                                   ((= (aref text start) ?-)
                                    ngit-diff-format--indicator-old)
                                   ((= (aref text start) ?\s)
                                    ngit-diff-format--indicator-context))))
          (when replacement (aset text start (aref replacement 0)))))
        (setq start (1+ end)))
    )
    text))

(defun ngit-diff-format--line-prefix-zero-text (text prefix args)
  "Prefix each -z output record in TEXT with PREFIX, following ARGS format.
Names following a name-status, raw, or numstat record are fields of that
record and do not receive a separate line prefix."
  (let* ((format (cond ((member "--name-status" args) 'name-status)
                       ((member "--name-only" args) 'name-only)
                       ((member "--numstat" args) 'numstat)
                       ((member "--raw" args) 'raw)
                       (t 'name-only)))
         (size (length text)) (pos 0) (parts nil))
    (cl-labels ((field ()
                  (let ((end (or (string-search "\0" text pos) size)))
                    (prog1 (substring text pos (min size (1+ end)))
                      (setq pos (min size (1+ end)))))))
      (while (< pos size)
        (let ((record (field)))
          (push prefix parts)
          (push record parts)
          (pcase format
            ('name-only nil)
            ('name-status
             (let ((status (string-remove-suffix "\0" record)))
               (setq record (field)) (push record parts)
               (when (and (> (length status) 0)
                          (memq (aref status 0) '(?R ?C)))
                 (setq record (field)) (push record parts))))
            ('raw
             (let* ((header (string-remove-suffix "\0" record))
                    (status (car (last (split-string header " ")))))
               (setq record (field)) (push record parts)
               (when (and status (> (length status) 0)
                          (memq (aref status 0) '(?R ?C)))
                 (setq record (field)) (push record parts))))
            ('numstat
             (when (string-suffix-p "\t\0" record)
               (setq record (field)) (push record parts)
               (setq record (field)) (push record parts))))))
      (apply #'concat (nreverse parts)))))

(defun ngit-diff-format--line-prefix-text (text prefix)
  "Prepend PREFIX to every newline-terminated or unterminated TEXT line."
  (let ((start 0) (length (length text)) (parts nil))
    (while (< start length)
      (let ((end (or (string-match "\n" text start) length)))
        (push prefix parts)
        (push (substring text start (if (< end length) (1+ end) end)) parts)
        (setq start (if (< end length) (1+ end) length)))
    )
    (apply #'concat (nreverse parts))))

(defun ngit-diff--filter-changes (changes filter)
  "Apply upper/lowercase FILTER selection to CHANGES."
  (if (not filter) changes
    (if (equal filter "*") nil
    (let* ((wild (string-search "*" filter))
           (chars (string-to-list filter))
           (positive (seq-some (lambda (ch) (and (>= ch ?A) (<= ch ?Z))) chars))
           (selected
            (seq-filter
             (lambda (c)
               (let* ((status (if (ngit--unmerged-stages c) ?U (aref c 1)))
                      (upper (upcase status)) (lower (downcase status)))
                 (if positive
                     (and (memq upper chars) (not (memq lower chars)))
                   (not (memq lower chars)))))
             changes)))
      (if (and wild selected) changes selected)))))

(defun ngit-diff--rotate-changes (changes path &optional skip)
  "Rotate CHANGES to PATH, or skip records before PATH when SKIP is non-nil."
  (if (not path) changes
    (let ((index 0) (found nil) (count (length changes)))
      (while (and (< index count) (not found))
        (let ((change (nth index changes)))
          (when (or (equal (aref change 0) path)
                    (and (> (length change) 8) (equal (aref change 8) path)))
            (setq found index)))
        (unless found (setq index (1+ index))))
      (if (null found) changes
        (if skip (nthcdr found changes)
          (append (nthcdr found changes) (seq-take changes found)))))))

(defun ngit-diff--pickaxe-data (repo change side &optional blobs)
  "Return SIDE content of CHANGE, converted as its driver says.
BLOBS holds the contents for a no-index diff."
  (let ((bin (aref change (if (eq side 'old) 3 5)))
        (data (if (eq side 'old)
                  (and (> (length change) 10) (aref change 10))
                (aref change 7)))
        (mode (aref change (if (eq side 'old) 2 4))))
    (let ((conversion (ngit-diff--pickaxe-conversion repo change side blobs))
          (text (or data (and bin (if blobs (gethash bin blobs)
                                    (ngit--diff-blob repo mode bin))) "")))
      (if conversion
          (ngit-diff-helper-convert
           repo conversion (if (eq side 'old) (or (aref change 8) (aref change 0)) (aref change 0))
           mode text bin (and data t))
        text))))

(defun ngit-diff--pickaxe-conversion (repo change side blobs)
  "Conversion of SIDE of CHANGE, or nil when absent or for a no-index diff."
  (and (not blobs) (aref change (if (eq side 'old) 3 5))
       (ngit-diff--conversion
        repo (if (eq side 'old) (or (aref change 8) (aref change 0)) (aref change 0))
        (aref change (if (eq side 'old) 2 4)))))

(defun ngit-diff--pickaxe-match-p (repo change pickaxe regex &optional blobs)
  "Whether CHANGE matches PICKAXE of kind `-S', `-G', or `--find-object'."
  (let* ((old (ngit-diff--pickaxe-data repo change 'old blobs))
         (new (ngit-diff--pickaxe-data repo change 'new blobs))
         (case-fold-search ngit-diff--pickaxe-icase)
         (kind (car pickaxe))
         (fold (and (= kind ?S) ngit-diff--pickaxe-icase (not regex)))
         (regex (or regex fold))
         (pattern (if fold (regexp-quote (cdr pickaxe)) (cdr pickaxe))))
    (cond
     ((= kind ?O)
      (if blobs
          (and (equal pattern ngit-hash-null)
               (or (null (aref change 3)) (null (aref change 5))))
        (let ((old-bin (aref change 3)) (new-bin (aref change 5)))
          (or (and old-bin (equal (ngit-hex old-bin) pattern))
              (and new-bin (equal (ngit-hex new-bin) pattern))))))
     ((= kind ?S)
      (let ((count (lambda (text)
                     (let ((at 0) (n 0) found)
                       (while (setq found (if regex (string-match pattern text at)
                                            (string-search pattern text at)))
                         (setq n (1+ n)
                               at (max (1+ found)
                                       (if regex (match-end 0)
                                         (+ found (length pattern))))))
                       n))))
        (/= (funcall count old) (funcall count new))))
     (t
      (unless (and (not ngit-diff--force-text)
                   (if blobs
                       (or (and (aref change 8)
                                (ngit-diff-no-index--binary-p repo "" (aref change 8) old))
                           (and (/= (aref change 1) ?D)
                                (ngit-diff-no-index--binary-p repo "" (aref change 0) new)))
                     (or (and (not (ngit-diff--pickaxe-conversion repo change 'old blobs))
                              (ngit--binary-p repo (aref change 0) old))
                         (and (not (ngit-diff--pickaxe-conversion repo change 'old blobs))
                              (> (length change) 8)
                              (aref change 8)
                              (ngit--binary-p repo (aref change 8) old)))))
        ;; git greps a diff with the usual context: without any, the
        ;; common tail is dropped first and a change can move.
        (let ((diff (ngit-xdiff-unified old new 3)) (hit nil))
          (dolist (line (split-string diff "\n" t))
            (when (and (> (length line) 1) (memq (aref line 0) '(?+ ?-))
                       (string-match-p pattern (substring line 1)))
              (setq hit t)))
          hit))))))

(defun ngit-diff--pickaxe-filter (repo changes pickaxe regex all &optional blobs)
  "Filter CHANGES for PICKAXE; ALL retains the full set after any match."
  (if (not pickaxe) changes
    (let* ((kind (car pickaxe))
           (pickaxe (if (or (= kind ?G) (and (= kind ?S) regex))
                        (progn
                          (require 'ngit-grep)
                          (cons kind (ngit-grep--regexp (cdr pickaxe) 'extended)))
                      pickaxe))
           (matches (seq-filter (lambda (c)
                                  (ngit-diff--pickaxe-match-p repo c pickaxe regex blobs))
                                changes)))
      (if (and all matches) changes matches))))

(defun ngit-diff-format--prepare-changes (repo changes &optional history)
  "Apply optional ignore/filter/pickaxe/rotation/check operations to CHANGES."
  (when (and ngit-diff--pickaxe (= (car ngit-diff--pickaxe) ?O))
    (let ((object-name (cdr ngit-diff--pickaxe)))
      (unless (and (= (length object-name) ngit-hash-hex)
                   (string-match-p "\\`[0-9a-fA-F]+\\'" object-name))
        (setq object-name
              (condition-case nil
                  (ngit-rev-parse repo object-name)
                (error nil)))
        (unless object-name
          (ngit--die-with 129 "error: unable to resolve '%s'"
                          (cdr ngit-diff--pickaxe)))
        (setcdr ngit-diff--pickaxe (downcase object-name)))))
  (when ngit-diff--pickaxe
    (setq changes (ngit-diff--pickaxe-filter
                   repo changes ngit-diff--pickaxe ngit-diff--pickaxe-regex
                   ngit-diff--pickaxe-all)))
  (when (or ngit-diff--rotate-to ngit-diff--skip-to)
    (let ((target (or ngit-diff--rotate-to ngit-diff--skip-to)))
      (let ((found (seq-some (lambda (c)
                               (or (equal (aref c 0) target)
                                   (and (> (length c) 8) (equal (aref c 8) target))))
                             changes)))
        (if found
            (setq changes (ngit-diff--rotate-changes
                           changes target (and ngit-diff--skip-to t)))
          (if history
              (let ((candidate
                     (seq-find (lambda (c) (string-lessp target (aref c 0))) changes)))
                (when candidate
                  (setq changes (ngit-diff--rotate-changes
                                 changes (aref candidate 0)
                                 (and ngit-diff--skip-to t)))))
            (ngit--die-with 128 "fatal: No such path '%s' in the diff" target))))))
  (when ngit-diff--filter
    (setq changes (ngit-diff--filter-changes changes ngit-diff--filter)))
  (when ngit-diff--check
    (require 'ngit-diff-check)
    (dolist (c changes)
      (unless (ngit--unmerged-stages c)
        (let* ((path (aref c 0))
               (old (if (and (aref c 3) (/= (aref c 2) 0))
                        (ngit--diff-blob repo (aref c 2) (aref c 3)) ""))
               (new (or (aref c 7)
                        (if (and (aref c 5) (/= (aref c 4) 0))
                            (ngit--diff-blob repo (aref c 4) (aref c 5)) ""))))
          (let ((lines (unless (ngit--binary-p repo path new)
                         (ngit-diff-check--scan repo path old new path))))
            (when lines (setq ngit-diff--check-failed t))
            (setq ngit-diff--check-lines
                  (nconc ngit-diff--check-lines lines)))))))
  changes)


(defun ngit-diff-format--emit-raw (repo changes &optional new-zero hash-candidates old-zero reverse)
  "Emit CHANGES in Git's raw format, as diff_flush_raw in diff.c.
NEW-ZERO marks work-tree sides whose IDs stay zero; HASH-CANDIDATES records
whose IDs diffcore-rename.c:hash_filespec populated.  Raw records use mode
pairs, abbreviated object names, status and quoted paths."
  (dolist (c changes)
    (let* ((status (aref c 1))
           (old-mode (aref c 2)) (new-mode (aref c 4))
           ;; diff-lib.c:run_diff_files leaves work-tree object names zero;
           ;; gitlinks and diffcore rename candidates retain their IDs.
           (old-zero-p (or (eq old-zero t)
                           (and (hash-table-p old-zero)
                                (gethash (aref c 0) old-zero))))
           (new-zero-p (or (eq new-zero t)
                           (and (hash-table-p new-zero)
                                (gethash (aref c 0) new-zero))))
           (old-keep (or (and reverse hash-candidates
                              (or (memq status '(?A ?D ?R ?C))
                                  (and (eq hash-candidates 'copies) (memq status '(?M ?T)))))
                         (and reverse (= old-mode ngit-mode-gitlink)
                              (not (and (listp (aref c 6))
                                        (memq 'new-commits (aref c 6)))))))
           (old-bin (if (and old-zero-p (not old-keep)) nil (aref c 3)))
           (new-bin (and (or (not new-zero-p)
                             (and (= new-mode ngit-mode-gitlink)
                                  (/= status ?U)
                                  (not (and (listp (aref c 6))
                                            (memq 'new-commits (aref c 6)))))
                             reverse
                             (and hash-candidates
                                  (or (memq status '(?A ?D ?R ?C ?U))
                                      (and (= status ?M) (ngit--rewrite-percent c)))))
                       (or (aref c 5)
                           (and (memq status '(?C ?M)) (aref c 7)
                                (ngit-hash-blob (aref c 7))))))
           (width ngit-diff--raw-no-abbrev))
      (ngit-diff--emit-machine-record
       (concat
        (format ":%06o %06o %s %s %s"
                old-mode new-mode
                (ngit--abbrev-bin repo old-bin width)
                (ngit--abbrev-bin repo new-bin width)
                (if (or (memq status '(?R ?C))
                        (ngit--rewrite-percent c)
                        (and (= status ?U) (aref c 8)))
                    (format "%c%03d" status
                            (or (ngit--rewrite-percent c) (ngit-similarity-percent c)))
                  (string (if (and (not reverse)
                                   (eq (aref c 6) 'ita)) ?A status))))
        (if ngit-diff--zero "\0" "\t")
        (if (and (memq status '(?R ?C)) (aref c 8))
            (concat (ngit-diff--output-path (ngit-diff--display (aref c 8)))
                    (if ngit-diff--zero "\0" "\t")
                    (ngit-diff--output-path (ngit-diff--display (aref c 0))))
          (ngit-diff--output-path (ngit-diff--display
                                   (if (or ngit-diff--blob-pair (= status ?U))
                                       (or (aref c 8) (aref c 0))
                                     (aref c 0)))))
        (if ngit-diff--zero "\0" "\n"))))))

(defun ngit-diff-format--emit-combined-raw (repo c)
  "Emit combined raw record C, as combine-diff.c:show_raw_diff does."
  (let* ((stages (ngit--unmerged-stages c))
         (one (aref stages 2)) (two (aref stages 3))
         (width ngit-diff--raw-no-abbrev)
         (zeros (ngit--abbrev-bin repo nil width)))
    (ngit--emit
     (format "::%06o %06o %06o %s %s %s MM"
             (if one (aref one 2) 0) (if two (aref two 2) 0) (aref c 4)
             (ngit--abbrev-bin repo (and one (aref one 1)) width)
             (ngit--abbrev-bin repo (and two (aref two 1)) width)
             zeros)
     (if ngit-diff--zero "\0" "\t")
     (ngit-diff--output-path (aref c 0)) (if ngit-diff--zero "\0" "\n"))))

(defun ngit-diff-format--combined-output-line (line)
  (if (and (> (length line) 0) (= (aref line (1- (length line))) 13))
      (concat (substring line 0 (1- (length line))) "\r\n")
    (concat line "\n")))

(defun ngit-diff-format--combined-u64 (n)
  "Return N interpreted as an unsigned 64-bit counter."
  (if (< n 0) (+ n 18446744073709551616) n))

(defun ngit-diff-format--combined-dump (lines cnt ctx)
  (let ((lno 0) (mark 4) (no-pre 8) (all 3) out comment)
    (while (<= lno cnt)
      (while (and (<= lno cnt) (= 0 (logand (aref (aref lines lno) 1) mark)))
        (let ((line (aref (aref lines lno) 0)))
          (when (and line (> (length line) 0)
                     (let ((c (aref line 0)))
                       (or (and (>= c ?a) (<= c ?z))
                           (and (>= c ?A) (<= c ?Z)) (memq c '(?_ ?$)))))
            (setq comment line)))
        (setq lno (1+ lno)))
      (when (<= lno cnt)
        (let ((end (1+ lno)) (null-context 0) rlines i)
          (while (and (<= end cnt)
                      (/= 0 (logand (aref (aref lines end) 1) mark)))
            (setq end (1+ end)))
          (setq rlines (- end lno))
          (when (< cnt end) (setq rlines (1- rlines)))
          (when (= ctx 0)
            (setq i lno)
            (while (< i end)
              (when (= 0 (logand (aref (aref lines i) 1) all))
                (setq null-context (1+ null-context)))
              (setq i (1+ i)))
            (setq rlines (- rlines null-context)))
          (let ((p0 (aref (aref (aref lines lno) 3) 0))
                (p1 (aref (aref (aref lines lno) 3) 1))
                (e0 (aref (aref (aref lines end) 3) 0))
                (e1 (aref (aref (aref lines end) 3) 1))
                (comment-limit (and comment (min 40 (length comment))))
                (comment-pos 0) (comment-end 0))
            (while (and comment-limit (< comment-pos comment-limit))
              (unless (memq (aref comment comment-pos) '(9 10 11 12 13 32))
                (setq comment-end comment-pos))
              (setq comment-pos (1+ comment-pos)))
            (push (concat "@@@ -" (number-to-string p0) ","
                          (number-to-string (ngit-diff-format--combined-u64 (- e0 p0 null-context)))
                          " -" (number-to-string p1) ","
                          (number-to-string (ngit-diff-format--combined-u64 (- e1 p1 null-context)))
                          " +" (number-to-string (1+ lno)) ","
                          (number-to-string (ngit-diff-format--combined-u64 rlines)) " @@@"
                          (if (> comment-end 0)
                              (concat " " (substring comment 0 comment-end))
                            "")
                          "\n") out))
          (while (< lno end)
            (let* ((sl (aref lines lno))
                   (lost (if (/= 0 (logand (aref sl 1) no-pre)) nil (aref sl 2))))
              (dolist (ll lost)
                (push (concat (if (/= 0 (logand (aref ll 1) 1)) "-" " ")
                              (if (/= 0 (logand (aref ll 1) 2)) "-" " ")
                              (ngit-diff-format--combined-output-line (aref ll 0))) out))
              (setq lno (1+ lno))
              (when (<= lno cnt)
                (unless (and (= ctx 0) (= 0 (logand (aref sl 1) all)))
                  (push (concat (if (/= 0 (logand (aref sl 1) 1)) "+" " ")
                                (if (/= 0 (logand (aref sl 1) 2)) "+" " ")
                                (ngit-diff-format--combined-output-line (aref sl 0))) out)))))
          (setq comment nil))))
    (apply #'concat (nreverse out))))

(defun ngit-diff-format--combined-hunks (parent0 parent1 result ctx)
  "Return dense combined hunks for two PARENT strings and RESULT."
  (let* ((d0 (ngit--xdiff-script parent0 result))
         (d1 (ngit--xdiff-script parent1 result))
         (result-lines (aref d0 1)) (cnt (length result-lines))
         (lines (make-vector (+ cnt 2) nil)) (i 0))
    (while (<= i (1+ cnt))
      (aset lines i (vector (and (< i cnt) (ngit--combined-line (aref result-lines i)))
                            0 nil (vector 0 0)))
      (setq i (1+ i)))
    (let ((parent 0))
      (dolist (d (list d0 d1))
        (let (per-bucket)
          (dolist (h (aref d 2))
            (let ((pi (aref h 0)) (ri (aref h 1))
                  (pn (aref h 2)) (rn (aref h 3)) lost)
              (while (< pi (+ (aref h 0) pn))
                (push (vector (ngit--combined-line (aref (aref d 0) pi))
                              (ash 1 parent)) lost)
                (setq pi (1+ pi)))
              (when lost
                (let ((cell (assoc ri per-bucket)))
                  (if cell (setcdr cell (append (cdr cell) (nreverse lost)))
                    (push (cons ri (nreverse lost)) per-bucket))))
              (while (< ri (+ (aref h 1) rn))
                (aset (aref lines ri) 1
                      (logior (aref (aref lines ri) 1) (ash 1 parent)))
                (setq ri (1+ ri)))))
          (dolist (bucket per-bucket)
            (let ((sl (aref lines (car bucket))))
              (aset sl 2 (ngit--combined-coalesce (aref sl 2) (cdr bucket) parent)))))
        (let ((p-line 1) (mask (ash 1 parent)))
          (setq i 0)
          (while (<= i cnt)
            (aset (aref (aref lines i) 3) parent p-line)
            (dolist (ll (aref (aref lines i) 2))
              (when (/= 0 (logand (aref ll 1) mask))
                (setq p-line (1+ p-line))))
            (when (and (< i cnt) (= 0 (logand (aref (aref lines i) 1) mask)))
              (setq p-line (1+ p-line)))
            (setq i (1+ i)))
          (aset (aref (aref lines (1+ cnt)) 3) parent p-line))
        (setq parent (1+ parent))))
    (ngit--combined-make-hunks lines cnt ctx)
    (ngit-diff-format--combined-dump lines cnt ctx)))


(defvar ngit-diff-stat--no-oid nil
  "Non-nil when change object names are not Git's (diff --no-index).
diff.c:show_dirstat then cannot skip a pair as unmodified, so a pair
with equal content still gets a damage of at least one.")

(defun ngit-diff-stat--unchanged-p (change)
  (let ((old (aref change 3)))
    (and old (equal old (aref change 5))
         (not (or ngit-diff-stat--no-oid (aref change 7)
                  (and (> (length change) 10) (aref change 10)))))))

(defun ngit-diff-stat--changes-damage (repo change)
  "Compute Git's diffcore damage for CHANGE in --dirstat=changes mode."
  (let* ((path (aref change 0))
         (old-path (or (aref change 8) path))
         (old-bin (aref change 3)) (new-bin (aref change 5)))
    (cond
     ((ngit-diff-stat--unchanged-p change) 0)
     ((or (= (aref change 2) #o040000) (= (aref change 4) #o040000)) 1)
     ((or old-bin new-bin)
      (let* ((old (if old-bin
                      (or (and (> (length change) 10) (aref change 10))
                          (ngit--diff-blob repo (aref change 2) old-bin))
                    ""))
             (new (if new-bin
                      (or (aref change 7)
                          (ngit--diff-blob repo (aref change 4) new-bin))
                    ""))
             (old-text (not (and old-bin (ngit--binary-p repo old-path old))))
             (new-text (not (and new-bin (ngit--binary-p repo path new))))
             (copied (if (and old-bin new-bin)
                         (progn
                           (require 'ngit-rename)
                           (ngit--count-copied (ngit--hash-chars old old-text)
                                               (ngit--hash-chars new new-text)))
                       0))
             (added (if new-bin (max 0 (- (length new) copied)) 0))
             (damage (+ (max 0 (- (length old) copied)) added)))
        (if (= damage 0) 1 damage)))
     (t 0))))

(defun ngit-diff-stat--damage-entries (repo changes mode)
  "Return sorted (PATH . DAMAGE) rows for CHANGES in dirstat MODE."
  (let (rows)
    (dolist (change changes)
      (let ((damage
             (cond
               ((ngit-diff-stat--unchanged-p change) 0)
               ((eq mode 'files) 1)
               ((eq mode 'changes) (ngit-diff-stat--changes-damage repo change))
               ((or (= (aref change 2) #o040000) (= (aref change 4) #o040000)) 0)
               (t
                (let* ((counts (ngit-diff--stat-counts repo change nil))
                       (amount (+ (car counts) (cadr counts))))
                  (if (nth 2 counts) (/ (+ amount 63) 64) amount))))))
        (push (cons (or (aref change 0) (aref change 8)) damage) rows)))
    (sort (nreverse rows) (lambda (a b) (string< (car a) (car b))))))

(defun ngit-diff-stat--gather-dirstat (files changed cutoff cumulative)
  "Recursively aggregate sorted FILES using Git's gather_dirstat rules."
  (let ((index 0) (count (length files)) out walk)
    (setq walk
          (lambda (base)
           (let ((sum 0) (sources 0) (done nil))
             (while (and (< index count) (not done))
               (let* ((row (aref files index))
                      (path (car row)))
                 (if (not (string-prefix-p base path))
                     (setq done t)
                   (let ((slash (string-match "/" path (length base))))
                     (if slash
                         (let ((child-base (substring path 0 (1+ slash))))
                           (setq sum (+ sum (funcall walk child-base))
                                 sources (1+ sources)))
                       (setq sum (+ sum (cdr row))
                             index (1+ index)
                             sources (+ sources 2)))))))
             (when (and (> (length base) 0) (/= sources 1) (> sum 0))
               (let ((permille (/ (* sum 1000) changed)))
                 (when (>= permille cutoff)
                   (push (cons base permille) out)
                   (unless cumulative (setq sum 0)))))
             sum)))
    (when (> changed 0) (funcall walk ""))
    (nreverse out)))

(defun ngit-diff-format--dirstat-entries (repo changes)
  "Return emitted dirstat rows for CHANGES."
  (let* ((spec (or ngit-diff-stat--dirstat '(changes 30)))
         (mode (if (memq (nth 0 spec) '(changes files lines))
                   (nth 0 spec) 'changes))
         (raw-cutoff (or (nth 1 spec) 30))
         (cutoff (if (floatp raw-cutoff) (round (* raw-cutoff 10)) raw-cutoff))
         (cumulative (if (eq (nth 2 spec) 'noncumulative) nil
                       (or (eq (nth 2 spec) 'cumulative)
                           (eq (nth 0 spec) 'cumulative)
                           ngit-diff-stat--dirstat-cumulative)))
         (files (vconcat (ngit-diff-stat--damage-entries repo changes mode)))
         (changed (apply #'+ (mapcar #'cdr (append files nil)))))
    (ngit-diff-stat--gather-dirstat files changed cutoff cumulative)))

(defun ngit-diff-format--emit-dirstat (repo changes)
  "Emit line, file or cumulative dirstat for CHANGES in REPO."
  (let ((rows (ngit-diff-format--dirstat-entries repo changes)))
    (dolist (row rows)
      (ngit--emit (format "%4d.%d%% %s\n" (/ (cdr row) 10)
                          (% (cdr row) 10) (car row))))))

(defconst ngit-diff-format--ws-rules
  '((blank-at-eol blank-at-eof space-before-tab) . 8)
  "Git's default whitespace rules and tab width.")

(defun ngit-diff-format--ws-check (line rules set ws)
  "Check LINE, without its newline, against RULES (NAMES . TABWIDTH).
Return (ERRORS . TEXT), where TEXT has the color SET and errors in WS;
this is ws.c's ws_check_emit_1."
  (let* ((names (car rules)) (errors nil) (out nil)
         (cr (and (memq 'cr-at-eol names) (string-suffix-p "\r" line)))
         (len (- (length line) (if cr 1 0))) (tail len) (written 0) (i 0))
    (when (memq 'blank-at-eol names)
      (while (and (> tail 0) (memq (aref line (1- tail)) '(?\s ?\t ?\r ?\n)))
        (setq tail (1- tail)))
      (when (< tail len) (push 'blank-at-eol errors)))
    (while (and (< i tail) (memq (aref line i) '(?\s ?\t)))
      (when (= (aref line i) ?\t)
        (cond
         ((and (memq 'space-before-tab names) (< written i))
          (push 'space-before-tab errors)
          (push (concat ws (substring line written i) "\e[m\t") out))
         ((memq 'tab-in-indent names)
          (push 'tab-in-indent errors)
          (push (concat (substring line written i) ws "\t\e[m") out))
         (t (push (substring line written (1+ i)) out)))
        (setq written (1+ i)))
      (setq i (1+ i)))
    (when (and (memq 'indent-with-non-tab names) (>= (- i written) (cdr rules)))
      (push 'indent-with-non-tab errors)
      (push (concat ws (substring line written i) "\e[m") out)
      (setq written i))
    (when (> tail written) (push (concat set (substring line written tail) "\e[m") out))
    (when (< tail len) (push (concat ws (substring line tail len) "\e[m") out))
    (when cr (push "\r" out))
    (cons errors (apply #'concat (nreverse out)))))

(defvar ngit-diff-format--moved nil
  "Arguments of `ngit-color-moved-colors' after the text, or nil.")
(declare-function ngit-color-moved-colors "ngit-color-moved"
                  (text mode whitespace palette repo))
(defvar ngit-diff--ws-error-highlight nil)
(defvar ngit-diff-format--indicator-new nil)
(defvar ngit-diff-format--indicator-old nil)
(defvar ngit-diff-format--indicator-context nil)

(defun ngit--ws-error-highlight-p (kind)
  "Whether KIND (new, old, or context) is selected for whitespace markup."
  (memq kind (car (or ngit-diff--ws-error-highlight ngit-diff--ws-error-default
                      '((new))))))

(defun ngit--diff-line-kind (line)
  "Return the logical patch marker of LINE, accounting for custom indicators."
  (when (> (length line) 0)
    (let ((c (aref line 0)))
      (cond ((= c (aref (or ngit-diff-format--indicator-new "+") 0)) 'new)
            ((= c (aref (or ngit-diff-format--indicator-old "-") 0)) 'old)
            ((= c (aref (or ngit-diff-format--indicator-context " ") 0)) 'context)))))

(defun ngit--color-ws-line (line set check rules blank-eof)
  "LINE, sign included, in color SET as diff.c's emit_line_ws_markup prints it.
CHECK marks errors against whitespace RULES; BLANK-EOF says that LINE is a
blank line added at the end of the file."
  (let ((ws (if check (ngit-diff-slot 'whitespace) "")))
    (cond ((string= ws "") (ngit--color-cr set line))
          (blank-eof (ngit--color-cr ws line))
          (t (concat set (substring line 0 1) "\e[m"
                     (cdr (ngit-diff-format--ws-check (substring line 1) rules set ws)))))))

(defun ngit--color-cr (color line)
  "LINE in COLOR (possibly \"\") and reset, a final CR after the reset."
  (let ((n (length line)))
    (if (and (> n 0) (= (aref line (1- n)) ?\r))
        (concat color (substring line 0 (1- n)) "\e[m\r")
      (concat color line "\e[m"))))

(defun ngit-diff-format--color-log-diff (text)
  "Apply the default Git colors to log's patch and stat output.
A state machine as diff.c emits it: a file's header lines (bold) run
from its diff line to its first hunk, and its hunk lines from there, so
a content line that looks like a header stays content.  Added lines are
checked for whitespace errors; the \"\\0E\" lines of
`ngit-diff--mark-blank-eof' give the lines where blank lines at the end
of the file start, and are dropped."
  (if (not ngit--pp-color) text
    (let ((state nil) (combined nil) (parents 2) (out nil)
          (bae-pre 0) (bae-post 0) (lno-pre 0) (lno-post 0)
          (rules ngit-diff-format--ws-rules) (index -1)
          (moved (when ngit-diff-format--moved
                   (require 'ngit-color-moved)
                   (apply #'ngit-color-moved-colors text ngit-diff-format--moved)))
          (context (ngit-diff-slot 'context)) (meta (ngit-diff-slot 'meta))
          (frag (ngit-diff-slot 'frag)) (func-color (ngit-diff-slot 'func))
          (old (ngit-diff-slot 'old)) (new (ngit-diff-slot 'new)))
      (dolist (line (split-string text "\n"))
        (setq index (1+ index))
        (cond
         ((string-prefix-p "\0E " line)
          (let ((f (split-string line " ")))
            (setq bae-pre (string-to-number (nth 1 f)) bae-post (string-to-number (nth 2 f))
                  rules (cons (mapcar #'intern (split-string (nth 4 f) "," t))
                              (string-to-number (nth 3 f))))))
         ((string-prefix-p "\0S" line)
          (setq state nil)
          (push (substring line 2) out))
         ((string= line "\0W") (setq state 'word-hunk))
         ((string= line "\0WEND") (setq state 'hunk))
         (t
          (push
           (cond
            ((eq state 'word-hunk) line)
            ((and (not (eq state 'hunk)) (string-prefix-p "diff --" line))
             (setq state 'header bae-pre 0 bae-post 0
                   combined (or (string-prefix-p "diff --cc " line)
                                (string-prefix-p "diff --combined " line)))
             (concat meta line "\e[m"))
            ((and (eq state 'hunk) (string-prefix-p "diff --" line))
             (setq state 'header bae-pre 0 bae-post 0
                   combined (or (string-prefix-p "diff --cc " line)
                                (string-prefix-p "diff --combined " line)))
             (concat meta line "\e[m"))
            ((and state (string-match "\\`\\(@@+[^@]+@@+\\)\\(.*\\)\\'" line))
             (setq state 'hunk)
             (let ((range (match-string 1 line)) (tail (match-string 2 line)))
               (if combined
                   (setq parents (1- (or (string-search " " range) 3)))
                 (when (string-match "-\\([0-9]+\\)[^+]*\\+\\([0-9]+\\)" range)
                   (setq lno-pre (string-to-number (match-string 1 range))
                         lno-post (string-to-number (match-string 2 range)))))
               (concat frag range "\e[m"
                       ;; diff.c emit_hunk_header colors the whole run of
                       ;; blanks apart from the function text, which a
                       ;; userdiff pattern may start with blanks.
                       (let* ((blank (if combined (min 1 (length tail))
                                       (string-match "\\`[ \t]*" tail)
                                       (match-end 0)))
                              (func (substring tail blank)))
                         (concat (if (> blank 0) (concat context (substring tail 0 blank) "\e[m") "")
                                 (if (string= func "") func
                                   (concat func-color func (if combined "" "\e[m")))
                                 (if (and combined (not (string= tail ""))) "\e[m" ""))))))
            ((and (eq state 'header) combined (string-prefix-p "mode " line)) (concat line "\e[m"))
            ((and (eq state 'header)
                  (string-match-p "\\`\\(?:index \\|old mode \\|new mode \\|deleted file mode \\|new file mode \\|similarity index \\|dissimilarity index \\|rename from \\|rename to \\|copy from \\|copy to \\|--- \\|+++ \\)" line))
             ;; diff.c:emit_rewrite_diff / builtin_diff print the name's
             ;; trailing tab (for names with a space) after the reset.
             (if (and (string-suffix-p "\t" line)
                      (or (string-prefix-p "--- " line) (string-prefix-p "+++ " line)))
                 (concat meta (substring line 0 -1) "\e[m\t")
               (concat meta line "\e[m")))
            ((and (eq state 'hunk) combined (>= (length line) parents)
                  (string-match-p "\\`[ +-]+\\'" (substring line 0 parents)))
             (let* ((prefix (substring line 0 parents))
                    (color (cond ((string-search "-" prefix) old)
                                 ((string-search "+" prefix) new) (t context))))
               (ngit--color-cr color line)))
            ((and (eq state 'hunk) (eq (ngit--diff-line-kind line) 'old))
             (setq lno-pre (1+ lno-pre))
             (ngit--color-ws-line line (or (and moved (aref moved index)) old)
                                  (ngit--ws-error-highlight-p 'old) rules nil))
            ((and (eq state 'hunk) (eq (ngit--diff-line-kind line) 'new))
             (setq lno-post (1+ lno-post))
             (let ((content (substring line 1)))
               (let ((blank-eof
                      (and (> bae-pre 0) (> bae-post 0)
                           (<= bae-pre lno-pre) (<= bae-post lno-post)
                           (ngit--ws-error-highlight-p 'new)
                           (string-match-p "\\`[ \t\r]*\\'" content))))
                 (ngit--color-ws-line line (or (and moved (aref moved index)) new)
                                      (ngit--ws-error-highlight-p 'new)
                                      rules blank-eof))))
            ((and (eq state 'hunk) (eq (ngit--diff-line-kind line) 'context))
             (setq lno-pre (1+ lno-pre) lno-post (1+ lno-post))
             (ngit--color-ws-line line context (ngit--ws-error-highlight-p 'context)
                                  rules nil))
            ((and (eq state 'hunk) (string-prefix-p "\\" line))
             (concat context line "\e[m"))
            ((and (not state) (string-match "\\`\\(.* | +Bin \\)\\([0-9]+\\)\\( -> \\)\\([0-9]+\\)\\( bytes\\)\\'" line))
             (concat (match-string 1 line) old (match-string 2 line) "\e[m"
                     (match-string 3 line) new (match-string 4 line) "\e[m"
                     (match-string 5 line)))
            ((and (not state) (string-match "\\`\\(.* | +[0-9]+ +\\)\\([+-]+\\)\\'" line))
             (let ((prefix (match-string 1 line)) (graph (match-string 2 line)))
               (concat prefix
                       (replace-regexp-in-string
                        "-+" (lambda (run) (concat old run "\e[m"))
                        (replace-regexp-in-string "[+]+" (lambda (run) (concat new run "\e[m")) graph t t) t t))))
            (t line)) out))))
      (mapconcat #'identity (nreverse out) "\n"))))

(defun ngit--combined-line (rec)
  "Return REC without its line feed, as combine-diff stores it."
  (if (and (> (length rec) 0) (= (aref rec (1- (length rec))) 10))
      (substring rec 0 (1- (length rec)))
    rec))

(defun ngit--combined-whitespace-key (line)
  "Normalize LINE as combine-diff.c:match_string_spaces does.
For combined coalescing, -b takes precedence over -w and any whitespace
flag trims trailing XDL whitespace before comparing the remaining bytes."
  (let* ((all (memq 'ignore-all-space ngit-xdiff--whitespace-options))
         (change (memq 'ignore-space-change ngit-xdiff--whitespace-options))
         (trim (or all change
                   (memq 'ignore-space-at-eol ngit-xdiff--whitespace-options)
                   (memq 'ignore-cr-at-eol ngit-xdiff--whitespace-options)))
         (equal-mode trim)
         (collapse (and change equal-mode))
         (end (length line)) (i 0) (j 0) (out (make-string (length line) 0))
         in-space ch)
    ;; combine-diff.c applies the trailing trim before its selected internal
    ;; comparison rule.  In particular --ignore-cr-at-eol trims all trailing
    ;; XDL whitespace here, and -b wins when both -b and -w are set.
    (when trim
      (while (and (> end 0) (memq (aref line (1- end)) '(32 9 13)))
        (setq end (1- end))))
    (if (not equal-mode)
        line
      (while (< i end)
        (setq ch (aref line i))
        (cond
         ((and collapse (memq ch '(32 9 13)))
          (unless in-space (aset out j 32) (setq j (1+ j)))
          (setq in-space t))
         ((and all (not collapse) (memq ch '(32 9 13))))
         (t (aset out j ch) (setq j (1+ j) in-space nil)))
        (setq i (1+ i)))
      ;; Raw-byte characters in a multibyte OUT become plain bytes again.
      (with-no-warnings (string-as-unibyte (substring out 0 j))))))

(defun ngit--combined-equality-keys-p ()
  "Whether current whitespace options alter combined lost-line equality."
  (or (memq 'ignore-all-space ngit-xdiff--whitespace-options)
      (memq 'ignore-space-change ngit-xdiff--whitespace-options)
      (memq 'ignore-space-at-eol ngit-xdiff--whitespace-options)
      (memq 'ignore-cr-at-eol ngit-xdiff--whitespace-options)))


(defun ngit--combined-coalesce (base new parent)
  "Coalesce lost lines NEW into BASE for PARENT using git's LCS ties."
  (cond
   ((null new) base)
   ((null base) new)
   (t
    (let* ((a (vconcat base)) (b (vconcat new))
           (na (length a)) (nb (length b))
           (compare-keys (ngit--combined-equality-keys-p))
           (keys-a (and compare-keys (make-vector na nil)))
           (keys-b (and compare-keys (make-vector nb nil)))
           (lcs (make-vector (1+ na) nil))
           (dir (make-vector (1+ na) nil))
           (i 0) j)
      (when compare-keys
        (while (< i na)
          (aset keys-a i (ngit--combined-whitespace-key (aref (aref a i) 0)))
          (setq i (1+ i)))
        (setq i 0)
        (while (< i nb)
          (aset keys-b i (ngit--combined-whitespace-key (aref (aref b i) 0)))
          (setq i (1+ i)))
        (setq i 0))
      (while (<= i na)
        (aset lcs i (make-vector (1+ nb) 0))
        (aset dir i (make-vector (1+ nb) 'base))
        (setq i (1+ i)))
      (setq j 1)
      (while (<= j nb)
        (aset (aref dir 0) j 'new)
        (setq j (1+ j)))
      (setq i 1)
      (while (<= i na)
        (setq j 1)
        (while (<= j nb)
          (cond
           ;; combine-diff.c:match_string_spaces uses these same whitespace
           ;; flags when it coalesces lines deleted by each parent.
           ((if compare-keys
                (equal (aref keys-a (1- i)) (aref keys-b (1- j)))
              (string= (aref (aref a (1- i)) 0) (aref (aref b (1- j)) 0)))
            (aset (aref lcs i) j (1+ (aref (aref lcs (1- i)) (1- j))))
            (aset (aref dir i) j 'match))
           ((>= (aref (aref lcs i) (1- j))
                (aref (aref lcs (1- i)) j))
            (aset (aref lcs i) j (aref (aref lcs i) (1- j)))
            (aset (aref dir i) j 'new))
           (t
            (aset (aref lcs i) j (aref (aref lcs (1- i)) j))
            (aset (aref dir i) j 'base)))
          (setq j (1+ j)))
        (setq i (1+ i)))
      (setq i na j nb)
      (let (actions out)
        (while (or (> i 0) (> j 0))
          (let ((d (aref (aref dir i) j)))
            (push d actions)
            (cond ((eq d 'match) (setq i (1- i) j (1- j)))
                  ((eq d 'new) (setq j (1- j)))
                  (t (setq i (1- i))))))
        (setq i 0 j 0)
        (dolist (d actions)
          (cond
           ((eq d 'match)
            (let ((line (copy-sequence (aref a i))))
              (aset line 1 (logior (aref line 1) (ash 1 parent)))
              (push line out))
            (setq i (1+ i) j (1+ j)))
           ((eq d 'new)
            (push (aref b j) out)
            (setq j (1+ j)))
           (t
            (push (aref a i) out)
            (setq i (1+ i)))))
        (nreverse out))))))

(defun ngit--combined-find (lines mark i cnt want-clear)
  (while (and (<= i cnt)
              (if want-clear
                  (/= 0 (logand (aref (aref lines i) 1) mark))
                (= 0 (logand (aref (aref lines i) 1) mark))))
    (setq i (1+ i)))
  i)

(defun ngit--combined-adjust-tail (lines all begin i)
  (if (and (<= (1+ begin) i)
           (= 0 (logand (aref (aref lines (1- i)) 1) all)))
      (1- i)
    i))

(defun ngit--combined-give-context (lines cnt ctx)
  (let* ((mark 4) (no-pre 8)
         (i (ngit--combined-find lines mark 0 cnt nil)))
    (if (> i cnt)
        nil
      (while (<= i cnt)
        (let ((j (max 0 (- i ctx))) k)
          (while (< j i)
            (when (= 0 (logand (aref (aref lines j) 1) mark))
              (aset (aref lines j) 1
                    (logior (aref (aref lines j) 1) no-pre)))
            (aset (aref lines j) 1 (logior (aref (aref lines j) 1) mark))
            (setq j (1+ j)))
          (let ((again t))
            (while again
              (setq again nil)
              (setq j (ngit--combined-find lines mark i cnt t))
              (if (> j cnt)
                  (setq i (1+ cnt))
                (setq k (ngit--combined-find lines mark j cnt nil))
                (setq j (ngit--combined-adjust-tail lines 3 i j))
                (if (< k (+ j ctx))
                    (progn
                      (while (< j k)
                        (aset (aref lines j) 1
                              (logior (aref (aref lines j) 1) mark))
                        (setq j (1+ j)))
                      (setq i k again t))
                  (setq i k k (min (1+ cnt) (+ j ctx)))
                  (while (< j k)
                    (aset (aref lines j) 1
                          (logior (aref (aref lines j) 1) mark))
                    (setq j (1+ j)))))))))
      t)))

(defvar ngit-diff-format--dense-combined t
  "Whether to omit worktree hunks that differ from just one parent.")

(defun ngit--combined-make-hunks (lines cnt ctx)
  "Mark dense combined hunks in LINES and add CTX context."
  (let ((i 0) (mark 4) (all 3))
    (while (<= i cnt)
      (if (or (/= 0 (logand (aref (aref lines i) 1) all))
              (aref (aref lines i) 2))
          (aset (aref lines i) 1 (logior (aref (aref lines i) 1) mark))
        (aset (aref lines i) 1 (logand (aref (aref lines i) 1) (lognot mark))))
      (setq i (1+ i)))
    (setq i 0)
    (while (and ngit-diff-format--dense-combined (<= i cnt))
      (while (and (<= i cnt) (= 0 (logand (aref (aref lines i) 1) mark)))
        (setq i (1+ i)))
      (when (<= i cnt)
        (let ((begin i) (j (1+ i)) end (same 0) interesting)
          (catch 'end
            (while (<= j cnt)
              (when (= 0 (logand (aref (aref lines j) 1) mark))
                (let* ((la (ngit--combined-adjust-tail lines all begin j))
                       (limit (min (1+ cnt) (+ la ctx))) (found nil))
                  (setq la limit)
                  (while (and (> la 0) (<= j (1- la)) (not found))
                    (setq la (1- la))
                    (when (/= 0 (logand (aref (aref lines la) 1) mark))
                      (setq found t)))
                  (unless found (throw 'end nil))
                  (setq j la)))
              (setq j (1+ j))))
          (setq end j j begin)
          (while (and (< j end) (not interesting))
            (let ((d (logand (aref (aref lines j) 1) all)))
              (when (/= d 0)
                (if (= same 0) (setq same d)
                  (unless (= same d) (setq interesting t)))))
            (dolist (lost (aref (aref lines j) 2))
              (let ((d (aref lost 1)))
                (if (= same 0) (setq same d)
                  (unless (= same d) (setq interesting t)))))
            (setq j (1+ j)))
          (when (and (not interesting) (/= same all))
            (setq j begin)
            (while (< j end)
              (aset (aref lines j) 1
                    (logand (aref (aref lines j) 1) (lognot mark)))
              (setq j (1+ j))))
          (setq i end))))
    (ngit--combined-give-context lines cnt ctx)))

(defun ngit--combined-hunks (parent0 parent1 result ctx)
  "Return dense combined hunks for two PARENT strings and RESULT."
  (require 'ngit-diff-format)
  (ngit-diff-format--combined-hunks parent0 parent1 result ctx))

(provide 'ngit-diff-format)

;;; ngit-diff-format.el ends here
