;;; ngit-cli-options.el --- clustered short-option parsing -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded on demand for clustered short options and parser diagnostics.

;;; Code:

(require 'seq)
(require 'subr-x)

(define-error 'ngit-option-prefix-retry "Retry command with expanded option")

(declare-function ngit-cli--completion-option-names "ngit-cli-usage" (command))
(declare-function ngit-cli--option-error-usage "ngit-cli-usage" (command))
(declare-function ngit-cli--option-catalogue-text "ngit-cli-usage" (command))
(defvar ngit-cli--option-retry-args)
(defvar ngit-cli--option-dispatch-command)

(defun ngit-cli-options--required-long-value-p (command option)
  "Return non-nil when COMMAND requires a separate value after OPTION."
  (let* ((completion (and (require 'ngit-cli-usage nil t)
                          (ngit-cli--completion-option-names command)))
         (description (ngit-cli-options--option-description command option))
         (start (and description (string-match (regexp-quote option) description)))
         (tail (and start (substring description (+ start (length option))))))
    (cond
     (tail (and (not (string-prefix-p "[" tail))
                (or (string-prefix-p "=" tail)
                    (string-match-p "\\`[[:space:]]+<[^>]+>" tail))))
     ((and description (string-match-p "\\[=<" description)) nil)
     (t (member (concat option "=") completion)))))

(defun ngit-cli-options--short-needs-next-value-p (command arg)
  "Return non-nil when a short option in ARG consumes the next argv item."
  (and (string-match-p "\\`-[[:alnum:]]+\\'" arg)
       (let ((i 1) (n (length arg)) found seen-value)
         (while (and (< i n) (not seen-value))
           (let ((option (concat "-" (char-to-string (aref arg i)))))
             (let ((required (ngit-cli-options--required-short-value-p
                              command option)))
               (when (or required (ngit-cli-options--takes-value-p command option))
               (setq seen-value t
                       found (and required (= (1+ i) n))))))
           (setq i (1+ i)))
         found)))

(defun ngit-cli-options--required-short-value-p (command option)
  "Return non-nil when short OPTION requires a separate value."
  (let* ((description (ngit-cli-options--option-description command option))
         (start (and description (string-match (regexp-quote option) description)))
         (tail (and start (substring description (+ start (length option)))))
         (case-fold-search nil))
    (and tail
         (string-match-p
          "\\`\\(?:,[ \t]+--\\(?:\\[no-\\]\\)?[[:alnum:]-]+\\)?[ \t]+<[^>]+>" tail))))

(defun ngit-cli-options--long-option-candidates (command)
  "Return COMMAND's canonical long option names in parser order."
  (let ((completion (and (require 'ngit-cli-usage nil t)
                         (ngit-cli--completion-option-names command)))
        (usage (and (require 'ngit-cli-usage nil t)
                    (ngit-cli--option-catalogue-text command)))
        names)
    (dolist (option completion)
      (when (string-prefix-p "--" option)
        (let ((name (string-remove-suffix "=" option)))
          (unless (member name names) (push name names)))))
    ;; Completion metadata is intentionally incomplete for a few commands
    ;; (notably config); synopsis spellings fill only those missing names.
    (when (and usage
               (not (and completion
                         (member command '("config" "config get" "config list"
                                           "config set" "config unset"
                                           "config rename-section" "config remove-section"
                                           "config edit")))))
      (let ((case-fold-search nil) (explicit-negatives nil))
        (dolist (line (split-string usage "\n"))
          (let* ((field (car (split-string (string-trim-left line)
                                           "[ \t]\\{2,\\}")))
                 (start 0))
            (while (string-match
                    "--\\(\\[no-\\]\\)?\\([[:alnum:]][[:alnum:]-]*\\)"
                    field start)
              (let* ((negatable (match-string 1 field))
                     (suffix (match-string 2 field))
                     (name (concat "--" suffix))
                     (negative (concat "--no-" suffix)))
                (unless (member name names) (push name names))
                (when (and negatable (not (member negative names)))
                  (push negative names))
                (when (and (not negatable) (string-prefix-p "no-" suffix))
                  (push name explicit-negatives)))
              (setq start (match-end 0)))))
        (dolist (negative explicit-negatives)
          (let ((positive (concat "--" (substring negative 5))))
            (when (member positive names)
              (let ((inverse (concat "--no-" (substring negative 2))))
                (unless (member inverse names) (push inverse names))))))))
    (nreverse names)))

(defun ngit-cli-options--long-option-prefix-p (command arg)
  "Return non-nil when ARG abbreviates a known long option of COMMAND."
  (let* ((equal-pos (and (stringp arg)
                         (string-match "\\`\\(--[^=]+\\)=" arg)))
         (prefix (if equal-pos (match-string 1 arg) arg)))
    (and (stringp prefix) (string-prefix-p "--" prefix)
         (> (length prefix) 2)
         (not (member prefix (ngit-cli-options--long-option-candidates command)))
         (seq-some (lambda (name) (string-prefix-p prefix name))
                  (ngit-cli-options--long-option-candidates command)))))

(defun ngit-cli-options--short-negation-candidates (command prefix equal-value)
  "Return Git's registered candidates for the very short negation PREFIX."
  (let* ((metadata-command (if (equal command "diff --no-index") "diff" command))
         (completion (and (require 'ngit-cli-usage nil t)
                          (ngit-cli--completion-option-names metadata-command)))
         (negations (mapcar (lambda (name) (string-remove-suffix "=" name))
                            (seq-filter
                             (lambda (name) (string-prefix-p "--no-" name))
                             completion))))
    (when (equal command "status")
      (setq negations (append (delete "--no-renames" negations)
                              '("--no-renames"))))
    (when (equal command "merge")
      (setq negations (append (delete "--no-verify" negations)
                              '("--no-verify"))))
    (cond
     ((and equal-value (member prefix '("--n" "--no")))
      (seq-remove (lambda (name) (string-prefix-p "--no-" name))
                    (seq-filter (lambda (name) (string-prefix-p prefix name))
                                      (ngit-cli-options--long-option-candidates
                                       metadata-command))))
     ((and equal-value (equal prefix "--no-")) (last negations 2))
     ((equal prefix "--no-")
      (when negations
        (let ((last-name (car (last negations))))
          (list last-name last-name))))
     ((member prefix '("--n" "--no")) (last negations 2)))))

(defun ngit-cli-options--normalize-long-prefixes
    (command args &optional stop-at-non-option diagnostic-command)
  "Expand unique leading long-option prefixes in ARGS for COMMAND.
The scan stops at `--' or `--end-of-options', consumes required separate values, and
continues past operands unless STOP-AT-NON-OPTION is non-nil.  Ambiguous
prefixes use Git's usage diagnostic."
  (if (not command) args
    (let ((names (ngit-cli-options--long-option-candidates command))
          (display-command (or diagnostic-command command))
          (rest args) (result nil) stopped)
      (while (and rest (not stopped))
        (let* ((arg (car rest))
               (equal-pos (and (stringp arg) (string-match "\\`\\(--[^=]+\\)=" arg)))
               (prefix (if equal-pos (match-string 1 arg) arg))
               (special-prefix (member prefix '("--n" "--no" "--no-")))
               (matches (if special-prefix
                            (ngit-cli-options--short-negation-candidates
                             command prefix equal-pos)
                          (and (stringp prefix) (> (length prefix) 2)
                               (seq-filter
                                (lambda (name) (string-prefix-p prefix name))
                                names))))
               (resolved-name
                (cond ((member prefix names) prefix)
                      ((= (length matches) 1) (car matches))
                      ((and (equal command "clone")
                            (equal matches
                                   '("--recurse-submodules" "--recursive")))
                       "--recurse-submodules")
                      ((and (equal command "clone")
                            (equal matches
                                   '("--no-recurse-submodules" "--no-recursive")))
                       "--no-recurse-submodules")))
               (canonical (if (and resolved-name
                                   (string-prefix-p "--no-no-" resolved-name))
                              (concat "--" (substring resolved-name 8))
                            resolved-name)))
          (cond
           ((member arg '("--" "--end-of-options"))
            (push arg result) (setq rest (cdr rest) stopped t))
           ((and (stringp arg) (string-prefix-p "--" arg))
            (cond
               ((and equal-pos resolved-name
                     (string-prefix-p "--no-no-" resolved-name))
                (ngit--die-with 129 "error: option `%s' takes no value"
                                (substring resolved-name 2)))
               ((and (null canonical) (> (length matches) 1))
                (let* ((shown (substring arg 2))
                       (choices (mapconcat (lambda (name) name)
                                           (last matches 2) " or ")))
                  (ngit-native-write-stderr
                   (format "error: ambiguous option: %s (could be %s)\n"
                           shown choices))
                  (let ((usage (and (require 'ngit-cli-usage nil t)
                                    (ngit-cli--option-error-usage display-command))))
                    (when usage (princ usage)))
                  (ngit--die-with 129 "")))
               (t
                (let* ((abbreviated (and canonical (not (equal prefix canonical))))
                       (join-commit-value
                        (and abbreviated (equal command "commit")
                             (member canonical '("--message" "--file"))
                             (not equal-pos) (cdr rest)
                             (ngit-cli-options--required-long-value-p command canonical))))
                  (push (cond
                         (join-commit-value (concat canonical "=" (cadr rest)))
                         ((and abbreviated)
                          (concat canonical (if equal-pos
                                                (substring arg (length prefix)) "")))
                         (t arg))
                        result)
                  (setq rest (cdr rest))
                  (when join-commit-value (setq rest (cdr rest)))
                  (when (and canonical (not equal-pos) (not join-commit-value)
                             (ngit-cli-options--required-long-value-p command canonical)
                             rest)
                    (push (car rest) result)
                    (setq rest (cdr rest)))
                  (when (and (null canonical) (null matches))
                    (setq stopped t))))))
           ((and (stringp arg) (> (length arg) 1)
                 (= (aref arg 0) ?-) (/= (aref arg 1) ?-))
            (push arg result)
            (setq rest (cdr rest))
            (when (and rest (ngit-cli-options--short-needs-next-value-p
                             command arg))
              (push (car rest) result)
              (setq rest (cdr rest))))
           ((not stop-at-non-option)
            (push arg result)
            (setq rest (cdr rest)))
           (t (setq stopped t)))))
      (append (nreverse result) rest))))

(defun ngit-cli-options--option-description (command option)
  "Return OPTION's synopsis line from COMMAND's static Git usage, if known."
  (when (and command (require 'ngit-cli-usage nil t))
    (let* ((usage (ngit-cli--option-catalogue-text command))
           (long (string-prefix-p "--" option))
           (raw-name (if long (substring option 2) option))
           (name (if (string-prefix-p "no-" raw-name) (substring raw-name 3) raw-name))
          found)
      (let ((case-fold-search nil))
        (when usage
          (dolist (line (split-string usage "\n"))
            (when (and (not found)
                       (if (and (string-prefix-p "-" option)
                                (not (string-prefix-p "--" option)))
                           (string-match-p
                            (concat "\\(?:^\\|[[:space:],]\\)"
                                    (regexp-quote option)
                                    "\\(?:[, =[]\\|$\\)")
                            line)
                         (let ((boundary "\\(?:[, =[]\\|$\\)"))
                           (or (string-match-p
                                (concat (regexp-quote (concat "--" raw-name)) boundary)
                                line)
                               (string-match-p
                                (concat (regexp-quote (concat "--[no-]" name)) boundary)
                                line)))))
              (setq found line)))))
      found)))

(defun ngit-cli-options--known-option-p (command arg)
  "Return non-nil when Git's static metadata lists option ARG for COMMAND."
  (when (and (not (and (equal command "cherry-pick")
                       (equal arg "--no-mainline")))
             (stringp arg) (string-prefix-p "-" arg))
    (let* ((long (string-prefix-p "--" arg))
           (completion (and (require 'ngit-cli-usage nil t)
                            (ngit-cli--completion-option-names command)))
           (name (if long (car (split-string arg "="))
                   (and (= (length arg) 2) arg))))
      (or (and long name completion
               (or (member name completion)
                   (member (concat name "=") completion)))
          (and long name
               (ngit-cli-options--option-description command name))
          (and (not long) (> (length arg) 2)
               (not (ngit-cli-options--unknown-cluster-letter command arg)))
          (and (not long) name
               (or (member name completion)
                   (ngit-cli-options--option-description command name)))))))

(defun ngit-cli-options--takes-value-p (command option)
  "Return non-nil when Git's parser declares OPTION value-taking.
`parse_options_check' accepts both required values and optional values
shown as `[=<value>]' in the command synopsis."
  (let ((completion (and (require 'ngit-cli-usage nil t)
                         (ngit-cli--completion-option-names command)))
        (description (ngit-cli-options--option-description command option)))
    (or (and (member command '("log" "show" "whatchanged" "stash list"))
             (member option '("--max-count" "--skip" "--since" "--since-as-filter"
                              "--until" "--after" "--before" "--author"
                              "--committer" "--grep" "--format" "--pretty"
                              "--date" "--encoding" "--decorate-refs"
                              "--decorate-refs-exclude" "--exclude" "--source"
                              "--max-age" "--min-age" "--max-parents"
                              "--min-parents" "--diff-filter" "--find-renames"
                              "--find-copies" "--find-copies-harder")))
        (and (string-prefix-p "--" option)
             (member (concat option "=") completion))
        (and description
             (let* ((negatable (and (string-prefix-p "--" option)
                                    (string-match-p
                                     (regexp-quote
                                      (concat "--[no-]" (substring option 2)))
                                     description)))
                    (synopsis-option
                     (if negatable
                         (concat "--[no-]" (substring option 2))
                       option))
                    (start (string-match (regexp-quote synopsis-option) description))
                    (tail (and start
                               (substring description
                                          (+ start (length synopsis-option))))))
               (and tail
                    (or (string-prefix-p "=" tail)
                        (string-prefix-p "[=<" tail)
                        (string-prefix-p "[<" tail)
                        (string-match-p "\\`[[:space:]]+<[^>]+>" tail))))))))

(defun ngit-cli-options--unknown-cluster-letter (command arg)
  "Return the first unknown short letter in ARG, or nil if Git accepts it.
Short options with a value consume the remaining cluster, following
parse_options_step() and parse_short_opt() in parse-options.c."
  (when (and (stringp arg) (> (length arg) 2)
             (string-prefix-p "-" arg) (not (string-prefix-p "--" arg)))
    (let ((i 1) (n (length arg)) unknown)
      (let ((case-fold-search nil))
        (while (and (< i n) (not unknown))
          (let ((short (concat "-" (char-to-string (aref arg i)))))
            (if (not (or (ngit-cli-options--option-description command short)
                         (member short (ngit-cli--completion-option-names command))))
                (setq unknown (aref arg i))
              (if (ngit-cli-options--takes-value-p command short)
                  (setq i n)
                (setq i (1+ i)))))))
      unknown)))

(defun ngit-cli-options--missing-if-required (command option args)
  "Signal the Git missing-value error when OPTION has no remaining ARGS."
  (let* ((description (ngit-cli-options--option-description command option))
         (start (and description (string-match (regexp-quote option) description)))
         (tail (and start (substring description (+ start (length option)))))
         (required (and tail
                        (not (string-prefix-p "[" tail))
                        (or (and (string-prefix-p "=" tail)
                                 (or (member (concat option "=")
                                             (ngit-cli--completion-option-names command))
                                     (and (member command '("log" "show" "whatchanged" "stash list"))
                                          (member option '("--max-count" "--skip" "--since"
                                                           "--until" "--after" "--before"
                                                           "--author" "--committer" "--grep"
                                                           "--format" "--pretty" "--date")))))
                            (and (not (member option
                                              (ngit-cli--completion-option-names command)))
                                 (string-match-p
                                  "\\`[[:space:]]+<[^>]+>" tail))))))
    (when (and (null args) required
               (ngit-cli-options--known-option-p command option))
      (ngit-cli-options--missing-option-value command option))))

(defun ngit-cli-options--option-error (command arg format &rest args)
  "Report an invalid ARG for COMMAND using FORMAT and ARGS.
Return nil when ARG is a well-formed Git-known option, so the caller can
retain its existing unsupported-option behavior. Unknown options and
malformed known flags signal Git's parse-options diagnostic and status."
  (let* ((long (and (stringp arg) (string-prefix-p "--" arg)))
         (equals (and long (string-match "\\`\\(--[^=]+\\)=" arg)))
         (name (and equals (match-string 1 arg)))
         (cluster-letter (ngit-cli-options--unknown-cluster-letter command arg))
         (known (ngit-cli-options--known-option-p command arg))
         (takes-value (and name (ngit-cli-options--takes-value-p command name)))
         (malformed (and known equals (not takes-value)))
         (message
          (cond
           (malformed
            (format "error: option `%s' takes no value"
                    (substring name 2)))
           (known nil)
           ((member command '("cherry-pick" "revert")) "")
           ((null format) "")
           ((member command '("diff" "diff --no-index" "blame"))
            (apply #'format format args))
           (cluster-letter
            (if (equal command "blame")
                (format "error: unknown option `-%c'" cluster-letter)
              (format "error: unknown switch `%c'" cluster-letter)))
           ((and long arg) (format "error: unknown option `%s'" (substring arg 2)))
           ((and (stringp arg) (= (length arg) 2) (= (aref arg 0) ?-))
            (format "error: unknown switch `%c'" (aref arg 1)))
           (t (apply #'format format args))))
         (usage (and message (not malformed) (require 'ngit-cli-usage nil t)
                     (ngit-cli--option-error-usage command))))
    ;; -h among other options asks for the usage, as alone.
    (when (and usage (or (equal arg "-h") (eql cluster-letter ?h)))
      (ngit--emit usage)
      (ngit--flush)
      (ngit--die-with 129 ""))
    ;; parse_long_opt in parse-options.c accepts unique long-option prefixes. Retry only from
    ;; its unknown-option path, before this function emits diagnostics or the
    ;; caller can perform work based on a rejected argument.
    (let* ((active-command
            (and (boundp 'ngit-cli--option-dispatch-command)
                 (fboundp 'ngit-cli--option-retry-label)
                 (ngit-cli--option-retry-label
                  ngit-cli--option-dispatch-command
                  ngit-cli--option-retry-args)))
           (retry-command
            (cond ((equal command active-command) active-command)
                  ((and (equal command "config") active-command
                        (string-prefix-p "config " active-command))
                   active-command)
                  ((and (equal command "stash")
                        (equal active-command "stash push"))
                   active-command)
                  ((and (equal command "diff --no-index")
                        (equal active-command "diff"))
                   command))))
    (when (and long retry-command (not known)
               (bound-and-true-p ngit-cli--option-retry-args)
               (ngit-cli-options--long-option-prefix-p retry-command arg))
      (let* ((subcommand (and (string-match "\\`[^ ]+ \\(.+\\)\\'"
                                            retry-command)
                              (match-string 1 retry-command)))
             (skip-token
              (cond ((and subcommand ngit-cli--option-retry-args
                          (equal (car ngit-cli--option-retry-args) subcommand))
                     subcommand)
                    ((and (equal retry-command "diff --no-index")
                          (equal (car ngit-cli--option-retry-args) "--no-index"))
                     "--no-index")))
             (scan-args (if skip-token
                            (cdr ngit-cli--option-retry-args)
                          ngit-cli--option-retry-args))
             (normalized
              (ngit-cli-options--normalize-long-prefixes
               retry-command scan-args
               (member retry-command '("grep" "merge-tree" "config" "config get"
                                       "config list" "config set" "config unset"
                                       "config rename-section" "config remove-section"
                                       "config edit"))
               (and (equal retry-command "stash push")
                    (not (equal (car ngit-cli--option-retry-args) "push"))
                    "stash")))
             (expanded (if skip-token (cons skip-token normalized) normalized)))
        (unless (equal expanded ngit-cli--option-retry-args)
          (signal 'ngit-option-prefix-retry (list expanded)))))
    (when message
      (if usage
          (progn
            (ngit-native-write-stderr
             (if (string= message "") usage (concat message "\n" usage)))
            (ngit--die-with 129 ""))
        (ngit--die-with 129 "%s" message))))))

(defun ngit-cli-options--missing-option-value (command arg)
  "Report Git's missing-value error for option ARG of COMMAND."
  (ignore command)
  (if (and (stringp arg) (string-match "\\`-\\([[:alnum:]]\\)\\'" arg))
      (ngit--die-with 129 "error: switch `%s' requires a value" (match-string 1 arg))
    (ngit--die-with 129 "error: option `%s' requires a value"
                    (if (string-prefix-p "--" arg) (substring arg 2) arg))))

(defun ngit-cli-options--missing-value (command letter)
  "Report a missing short option argument for COMMAND and LETTER."
  (ngit-cli-options--missing-option-value command (concat "-" (char-to-string letter))))

(defun ngit-cli-options--usage-error (command fmt &rest args)
  "Report a short-option error and append COMMAND's static usage, if any."
  (let ((message (if (equal command "cherry-pick") ""
                   (apply #'format fmt args)))
        (usage (and (require 'ngit-cli-usage nil t)
                    (ngit-cli--option-error-usage command))))
    (if usage
        (progn
          (ngit-native-write-stderr
           (if (string= message "") usage (concat message "\n" usage)))
          (ngit--die-with 129 ""))
      (ngit--die-with 129 "%s" message))))

(defun ngit-cli-options--short-options (args command flags required optional keep-unknown)
  "Expand one short-option cluster from the head of ARGS.
COMMAND labels unknown or missing-option diagnostics.  FLAGS contains
boolean letters, REQUIRED contains argument-taking letters, and OPTIONAL
maps letters to long names (nil keeps the short option and attached value).
Required values consume the rest of a cluster or the next argv token."
  (let ((arg (car args))
        (i 1) (n (length (car args))) (expanded nil) consume-next (valid t))
    ;; parse-options.c's parse_options_step and parse_short_opt handle each
    ;; letter and preserve an unknown suffix for the command's second pass.
    (while (and valid (< i n))
      (let* ((letter (aref arg i))
             (tail (substring arg (1+ i)))
             (opt (assq letter optional)))
        (cond
         ((memq letter (string-to-list flags))
          (push (concat "-" (char-to-string letter)) expanded)
          (setq i (1+ i)))
         ((memq letter (string-to-list required))
          (push (concat "-" (char-to-string letter)) expanded)
          (if (> (length tail) 0)
              (progn
                (push tail expanded)
                (setq i n))
            (if (cdr args)
                (progn
                  (push (cadr args) expanded)
                  (setq consume-next t i n))
              (setq i n)
              (when command
                (ngit-cli-options--missing-value command letter)))))
         (opt
          (if (> (length tail) 0)
              (progn
                (push (if (cdr opt)
                          (concat (cdr opt) "=" tail)
                        (concat "-" (char-to-string letter) tail))
                      expanded)
                (setq i n))
            (push (concat "-" (char-to-string letter)) expanded)
            (setq i (1+ i))))
         (t
          (if (and keep-unknown expanded)
              (progn
                (push (concat "-" (substring arg i)) expanded)
                (setq i n))
            (if command
                (let ((diagnostic-letter
                       (if (member command '("stash" "stash push"))
                           (or (ngit-cli-options--unknown-cluster-letter
                                command (concat "-" (substring arg i)))
                               letter)
                         letter)))
                  (ngit-cli-options--usage-error
                   command
                   (if (member command '("shortlog" "blame"))
                       "error: unknown option `-%c'"
                     "error: unknown switch `%c'")
                   diagnostic-letter))
              (setq valid nil)))))))
    (if valid
        (append (nreverse expanded)
                (if consume-next (cddr args) (cdr args)))
      args)))

;; Shared reader of --pathspec-from-file and --pathspec-file-nul.

(defun ngit-cli-options--pathspec-records (data nul)
  "Split pathspec DATA from --pathspec-from-file.
NUL selects NUL-delimited records; otherwise records end with LF or CRLF
and may be C-quoted."
  (let ((records (split-string data (if nul "\0" "\n"))) (paths nil))
    ;; A terminator ends the last record; it does not start an empty one.
    (let ((tail (last records)))
      (when (equal (car tail) "") (setq records (butlast records))))
    (dolist (record records)
      (unless nul
        (when (string-suffix-p "\r" record)
          (setq record (substring record 0 -1)))
        (when (string-prefix-p "\"" record)
          (require 'ngit-match)
          (let ((quoted (ngit--attr-unquote record)))
            (unless (and quoted (= (cdr quoted) (length record)))
              (ngit--die "fatal: line is badly quoted: %s" record))
            (setq record (car quoted)))))
      (push record paths))
    (nreverse paths)))

;; COMMAND, the short letters which take a value, then the options which are
;; off by default as (LONG SHORT VALUE): VALUE is t for a separate or
;; attached value and `optional' for an attached one.
(defconst ngit-cli-options--negatable
  '(("rm" "" ("dry-run" ?n) ("quiet" ?q) ("cached") ("force" ?f) ("ignore-unmatch")
     ("pathspec-from-file" nil t) ("pathspec-file-nul"))
    ("mv" "" ("verbose" ?v) ("dry-run" ?n) ("force" ?f))
    ("clean" "e" ("quiet" ?q) ("dry-run" ?n) ("force" ?f) ("interactive" ?i))
    ("add" "" ("dry-run" ?n) ("verbose" ?v) ("interactive" ?i) ("patch" ?p) ("edit" ?e))
    ("status" "" ("short" ?s) ("porcelain" nil optional) ("long"))
    ("blame" "LSCM" ("incremental") ("show-stats") ("progress")
     ("score-debug") ("show-name" ?f) ("show-number" ?n))
    ("name-rev" "" ("name-only") ("tags") ("all") ("stdin") ("annotate-stdin")
     ("always") ("refs" nil t) ("exclude" nil t))
    ("gc" "" ("quiet" ?q) ("aggressive") ("auto") ("force") ("keep-largest-pack"))
    ("tag" "muF" ("annotate" ?a) ("file" ?F t) ("edit" ?e))
    ("reset" "" ("patch" ?p))
    ("column" "" ("mode" nil optional) ("command" nil t) ("width" nil t)
     ("padding" nil t) ("indent" nil t) ("nl" nil t) ("raw-mode" nil t))
    ("ls-files" "xX" ("abbrev" nil optional))
    ("ls-tree" "" ("full-name") ("full-tree") ("abbrev" nil optional))
    ("for-each-ref" "" ("format" nil t))
    ("log" "SGLnOlIUMCBX" ("quiet" ?q) ("decorate-refs" nil t) ("decorate-refs-exclude" nil t))
    ("show" "SGLnOlIUMCBX" ("quiet" ?q) ("decorate-refs" nil t) ("decorate-refs-exclude" nil t))
    ("whatchanged" "SGLnOlIUMCBX" ("quiet" ?q) ("decorate-refs" nil t) ("decorate-refs-exclude" nil t))))

(defun ngit-cli-options--drop (group option stops)
  "Return GROUP, the tokens of one argument, without OPTION.
STOPS are the short letters after which a cluster is a value."
  (let ((token (car group)) (long (concat "--" (car option)))
        (short (nth 1 option)))
    (cond
     ((or (equal token long) (string-prefix-p (concat long "=") token)) nil)
     ((or (null short) (< (length token) 2) (/= (aref token 0) ?-)
          (= (aref token 1) ?-))
      group)
     (t (let ((i 1) (kept "-") (done nil))
          (while (< i (length token))
            (let ((c (aref token i)))
              (cond (done (setq kept (concat kept (string c))))
                    ((= c short) (when (nth 2 option) (setq i (length token))))
                    (t (setq kept (concat kept (string c))
                             done (seq-contains-p stops c))))
              (setq i (1+ i))))
          (and (> (length kept) 1) (cons kept (cdr group))))))))

(defun ngit-cli-options--negate (command args)
  "Apply the negated options in ARGS of COMMAND: the last one given wins."
  (let* ((entry (assoc command ngit-cli-options--negatable))
         (stops (nth 1 entry)) (options (nthcdr 2 entry)) (out nil))
    (while args
      (let* ((a (pop args))
             (off (and (string-prefix-p "--no-" a) (assoc (substring a 5) options))))
        (cond
         ((member a '("--" "--end-of-options"))
          (setq out (nconc (nreverse (mapcar (function list) (cons a args))) out)
                args nil))
         (off (setq out (delq nil (mapcar (lambda (g)
                                            (ngit-cli-options--drop g off stops))
                                          out))))
         ((and (member command '("branch" "tag" "for-each-ref"))
               (string-match "\\`--with\\(out\\)?\\(=\\|\\'\\)" a))
          (push (list (concat (if (match-beginning 1) "--no-contains" "--contains")
                              (substring a (match-beginning 2))))
                out))
         ((and (= (length a) 2) (= (aref a 0) ?-) (seq-contains-p stops (aref a 1))
               ;; The values of these are attached only.
               (not (and (member command '("log" "show" "whatchanged" "blame"))
                         (seq-contains-p "UMCBX" (aref a 1)))))
          (push (if args (list a (pop args)) (list a)) out))
         ((seq-find (lambda (o) (and (eq (nth 2 o) t)
                                     (or (equal a (concat "--" (car o)))
                                         (and (nth 1 o) (equal a (string ?- (nth 1 o)))))))
                    options)
          (push (if args (list a (pop args)) (list a)) out))
         (t (push (list a) out)))))
    (apply #'append (nreverse out))))

(defun ngit-cli-options--pathspec-option (command args spec)
  "Consume a pathspec file option of COMMAND from the head of ARGS.
SPEC is a list (FILE NUL) which is updated.  Return (t . REST) when the
first argument was consumed, nil otherwise."
  (let ((arg (car args)) (rest (cdr args)))
    (cond
     ((equal arg "--pathspec-file-nul") (setcar (cdr spec) t) (cons t rest))
     ((equal arg "--no-pathspec-file-nul") (setcar (cdr spec) nil) (cons t rest))
     ((equal arg "--no-pathspec-from-file") (setcar spec nil) (cons t rest))
     ((equal arg "--pathspec-from-file")
      (unless rest (ngit-cli-options--missing-option-value command arg))
      (setcar spec (car rest))
      (cons t (cdr rest)))
     ((and (stringp arg) (string-prefix-p "--pathspec-from-file=" arg))
      (setcar spec (substring arg 21))
      (cons t rest)))))

(defun ngit-cli-options--pathspec-file (spec paths)
  "Return the paths of a command given PATHS and the pathspec file SPEC."
  (let ((file (car spec)) (nul (cadr spec)))
    (cond
     ((not file)
      (when nul
        (ngit--die "fatal: the option '--pathspec-file-nul' requires '--pathspec-from-file'"))
      paths)
     (paths
      (ngit--die "fatal: '--pathspec-from-file' and pathspec arguments cannot be used together"))
     (t
      (let ((name (and (not (equal file "-")) (expand-file-name file))))
        (when (and name (not (file-exists-p name)))
          (ngit--die "fatal: could not open '%s' for reading: No such file or directory"
                     file))
        (let ((records (ngit-cli-options--pathspec-records
                        (or (if name (ngit--read-file name) (ngit-native-read-stdin)) "")
                        nul)))
          (when (member "" records)
            (ngit--die "fatal: empty string is not a valid pathspec. please use . instead if you meant to match all paths"))
          records))))))

(provide 'ngit-cli-options)

;;; ngit-cli-options.el ends here
