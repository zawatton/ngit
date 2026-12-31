;;; ngit-config-cmd.el --- writable git config command -*- lexical-binding: t; -*-

;;; Commentary:

;; The read-only config command lives in ngit-status.el.  This module adds
;; the writing forms while reusing ngit-branch.el's config.c-style event
;; parser, so untouched bytes of a config file stay untouched.

;;; Code:

(require 'ngit-config-edit)
(require 'ngit-ere)
;; The core modules are preloaded at run time; the compiler needs their
;; special variables and functions (it used to get them through ngit-branch).
(eval-when-compile (require 'ngit-log))

(defun ngit-config-cmd--global-file ()
  "Return the file selected by `git config --global'."
  (let* ((explicit (getenv "GIT_CONFIG_GLOBAL"))
         (home (getenv "HOME"))
         (xdg (getenv "XDG_CONFIG_HOME"))
         (user-file (and home (expand-file-name ".gitconfig" home)))
         (xdg-file (expand-file-name "git/config"
                                    (if (and xdg (not (string= xdg ""))) xdg
                                      (expand-file-name ".config" home)))))
    (cond ((and explicit (not (string= explicit ""))) (expand-file-name explicit))
          ((and user-file (not (file-exists-p user-file)) (file-exists-p xdg-file)) xdg-file)
          ((and home (not (string= home ""))) user-file)
          (t (ngit--die "fatal: $HOME not set")))))

(defun ngit-config-cmd--local-file (repo)
  (unless repo (ngit--die "fatal: --local can only be used inside a git repository"))
  (expand-file-name "config" (ngit-repo-commondir repo)))

(defun ngit-config-cmd--worktree-file (repo)
  "Select the worktree source, requiring the extension for linked trees."
  (unless repo (ngit--die "fatal: --worktree can only be used inside a git repository"))
  (let ((file (expand-file-name "config.worktree" (ngit-repo-gitdir repo)))
        (admin (expand-file-name "worktrees" (ngit-repo-commondir repo)))
        (multiple nil))
    (if (member file (ngit--config-files repo)) file
      (when (file-directory-p admin)
        (dolist (entry (directory-files admin t "\\`[^.]"))
          (when (file-exists-p (expand-file-name "gitdir" entry))
            (setq multiple t))))
      (when multiple
        (ngit--die (concat "fatal: --worktree cannot be used with multiple working trees unless the config\n"
                           "extension worktreeConfig is enabled. Please read \"CONFIGURATION FILE\"\n"
                           "section in \"git help worktree\" for details")))
      (ngit-config-cmd--local-file repo))))

(defun ngit-config-cmd--printable (text)
  "TEXT with control characters as `?', as git prints messages."
  (replace-regexp-in-string "[\0-\10\13-\37\177]" "?" text t t))

(defun ngit-config-cmd--lock (file &optional omit-reason)
  "Exclusively reserve FILE.lock, preserving errno and lock ownership.
OMIT-REASON leaves the errno text out of the error."
  (let* ((lock (concat file ".lock"))
         (bytes (encode-coding-string lock 'utf-8))
         (address (nl-ffi-memory-address (ngit-native--buffer 3 (1+ (length bytes))))))
    (ngit-native--write-bytes address bytes)
    (ptr-write-u8 address (length bytes) 0)
    ;; O_WRONLY | O_CREAT | O_EXCL, retaining the native close-on-exec flag.
    (let ((descriptor (ngit-native-fd-open lock
                                     (logior ngit-native--o-rdonly-cloexec #o301)
                                     #o666)))
      (when (< descriptor 0)
        (when omit-reason
          (ngit--die-with 255 "error: could not lock config file %s" file))
        (ngit--die-with 255 "error: could not lock config file %s: %s"
                        file (if (= descriptor -17) "File exists"
                               (ngit--config-access-message (- descriptor)))))
      (ngit-native-fd-close descriptor))
    lock))

(defun ngit-config-cmd--write-file (file text)
  "Atomically replace config FILE with TEXT, preserving its mode."
  (let ((directory (file-name-directory file)))
    (when directory (ngit-make-directory directory t)))
  (let* ((mode (or (and (file-exists-p file) (file-modes file))
                   (ngit-native-creation-mode #o666)))
         (lock (ngit-config-cmd--lock file)))
    (unwind-protect
        (progn
          (ngit-commit-lock lock (encode-coding-string text 'utf-8) mode)
          (ngit--config-invalidate))
      (ngit-unlock lock))))

(defun ngit-config-cmd--pair-with-comment (name value comment)
  "Format a config NAME and VALUE with optional COMMENT text."
  (let ((pair (ngit--cfg-pair name value)))
    (if (null comment) pair
      (concat (substring pair 0 -1)
              (if (string-prefix-p "#" comment) " " " # ")
              (replace-regexp-in-string "\n" "\\n" comment t t) "\n"))))

(defun ngit-config-cmd--preflight-lock (file &optional omit-reason)
  "Check the target config path is lockable before filtering its entries.
OMIT-REASON leaves the errno text out, as git does for section edits."
  (ngit-unlock (ngit-config-cmd--lock file omit-reason)))

(defun ngit-config-cmd--set-file (file key value &optional add comment value-pattern fixed-value replace-all)
  "Set KEY to VALUE in FILE, or unset it when VALUE is nil.
With ADD, append a value.  Return nil when Git would report that nothing
was set, including an unset miss and a single-value write over duplicates."
  (ngit-config-cmd--preflight-lock file)
  (let* ((text (and (file-exists-p file)
                    (decode-coding-string (ngit--read-file file) 'utf-8)))
         (split (ngit--cfg-split-key key))
         (base (car split))
         (full (concat base "." (downcase (cdr split)))))
    (when text (ngit-config-cmd--validate-file-header file))
    (if (or (null text) (= (length text) 0))
        (when value
          (ngit-config-cmd--write-file
           file (concat (ngit--cfg-section-header base)
                        (ngit-config-cmd--pair-with-comment (cdr split) value comment)))
          t)
      (let* ((events (ngit--cfg-events text file))
             (nev (length events))
             (slot nil) (matches nil) (key-seen nil) (section-seen nil)
             (in-keys nil) (keys-flags (make-vector nev nil)))
        (dotimes (i nev)
          (let ((e (aref events i)))
            (pcase (aref e 0)
              ('section
               (setq in-keys (string= (aref e 3) base))
               (aset keys-flags i in-keys)
               (when in-keys
                 (setq section-seen t)
                 (unless key-seen (setq slot i))))
              ('entry
               (let ((match (and (not add) (string= (aref e 3) full)
                                 (or (null value-pattern)
                                     (ngit-config-cmd--value-matches-p
                                      (string-trim (aref e 4)) value-pattern fixed-value)))))
                 (cond (key-seen (when match (push i matches)))
                       (in-keys
                        (setq slot i section-seen t)
                        (when match (setq key-seen t) (push i matches)))))))))
        (setq matches (nreverse matches))
        (cond
         ((and (null matches) (null value)) nil)
         ((and (cdr matches) value (not replace-all)) nil)
         (t
          (let ((seen (vconcat (or matches (list (or slot (max 0 (1- nev)))))))
                (out nil) (copy-begin 0) (n (length text)) (k 0))
            (while (< k (length seen))
              (let* ((j (aref seen k)) (e (aref events j))
                     (copy-end 0) (replace-end 0))
                (if (not key-seen)
                    (progn
                      (setq copy-end (if (> nev 0) (aref e 2) 0))
                      (when (and (> copy-end 0) (< copy-end n)
                                 (/= (aref text (1- copy-end)) ?\n)
                                 (= (aref text copy-end) ?\n))
                        (setq copy-end (1+ copy-end)))
                      (setq replace-end copy-end))
                  (setq replace-end (aref e 2) copy-end (aref e 1))
                  (unless value
                    (let ((r (ngit--cfg-maybe-remove-section
                              events keys-flags seen k)))
                      (when r
                        (setq k (nth 0 r) copy-end (nth 1 r)
                              replace-end (nth 2 r)))))
                  (while (and (> copy-end 0)
                              (let ((c (aref text (1- copy-end))))
                                (and (ngit--cfg-space-p c) (/= c ?\n))))
                    (setq copy-end (1- copy-end))))
                (when (> copy-end copy-begin)
                  (push (substring text copy-begin copy-end) out)
                  (when (/= (aref text (1- copy-end)) ?\n) (push "\n" out)))
                (when (and value matches
                           (if replace-all
                               (= k (1- (length matches)))
                             (= k 0)))
                  (push (ngit-config-cmd--pair-with-comment (cdr split) value comment) out))
                (setq copy-begin replace-end))
              (setq k (1+ k)))
            (when (and value (null matches))
              (unless section-seen (push (ngit--cfg-section-header base) out))
              (push (ngit-config-cmd--pair-with-comment (cdr split) value comment) out))
            (when (< copy-begin n) (push (substring text copy-begin) out))
            (ngit-config-cmd--write-file file (apply #'concat (nreverse out)))
            t)))))))

(defun ngit-config-cmd--entries (repo file includes &optional explicit-file required)
  "Read selected FILE or all sources, with the requested INCLUDES policy."
  (ngit--config-load repo includes file (and explicit-file file) required))

(defvar ngit-config-cmd--nul-separator nil)

(defun ngit-config-cmd--origin (entry origins)
  "Emit the origin of ENTRY when ORIGINS was requested."
  (when origins
    ;; Git's show_config_origin() always C-quotes origin paths, independent
    ;; of core.quotePath.
    (let ((ngit--quote-high-bytes t))
      (let ((origin (gethash entry origins)))
        (ngit--emit (ngit-quote-path (if (consp origin) (car origin) origin))
                  (if ngit-config-cmd--nul-separator "\0" "\t"))))))

(defun ngit-config-cmd--scope (entry origins repo explicit-file)
  "Emit ENTRY's Git config scope from ORIGINS and REPO."
  (let* ((origin (gethash entry origins))
         (origin (if (consp origin) (car origin) origin))
         (path (and (stringp origin) (string-prefix-p "file:" origin)
                    (expand-file-name (substring origin 5))))
         (home (getenv "HOME")) (xdg (getenv "XDG_CONFIG_HOME"))
         (system (expand-file-name (or (getenv "GIT_CONFIG_SYSTEM") (ngit--config-system-file))))
         (global (getenv "GIT_CONFIG_GLOBAL"))
         (global-files
          (if global (list (expand-file-name global))
            (append (and home (list (expand-file-name ".gitconfig" home)))
                    (list (expand-file-name "git/config"
                                           (if (and xdg (not (string= xdg ""))) xdg
                                             (expand-file-name ".config" home)))))))
         (local (and repo (expand-file-name "config" (ngit-repo-commondir repo))))
         (worktree (and repo (expand-file-name "config.worktree" (ngit-repo-gitdir repo))))
         (scope (cond ((equal origin "command line:") "command")
                      (explicit-file "command")
                      ((and path (equal path system)) "system")
                      ((and path (member path global-files)) "global")
                      ((and path (equal path local)) "local")
                      ((and path (equal path worktree)) "worktree")
                      (t "unknown"))))
    (ngit--emit scope (if ngit-config-cmd--nul-separator "\0" "\t"))))

(defun ngit-config-cmd--get (entries key)
  (let ((key (ngit--config-normalize key)) (value nil) (seen nil))
    (dolist (entry entries)
      (when (string= (car entry) key)
        (setq value (cdr entry) seen t)))
    (cons seen value)))

(defun ngit-config-cmd--emit-entry (name value show-names name-only null-output)
  "Print NAME (when SHOW-NAMES) and VALUE (unless NAME-ONLY) of one entry."
  (ngit--emit (if show-names name "")
              (if (and show-names (not name-only)) (if null-output "\n" " ") "")
              (if name-only "" value)
              (if null-output "\0" "\n")))

(defun ngit-config-cmd--value-matches-p (value pattern fixed)
  "Return whether VALUE matches PATTERN, literally when FIXED is non-nil.
A regexp after `!' matches the values it does not find."
  (or (null pattern)
      (if fixed (string= value pattern)
        (let* ((negate (string-prefix-p "!" pattern))
               (pattern (if negate (substring pattern 1) pattern)))
          (condition-case nil
              (eq negate
                  (null (ngit-ere-search
                         (ngit-ere-compile pattern t)
                         (encode-coding-string value 'utf-8))))
            (ngit-ere-error (ngit--die-with 6 "error: invalid pattern: %s" pattern)))))))

(defun ngit-config-cmd--validate-value-pattern (pattern)
  "Validate a config value regex before any file operation."
  (let ((regexp (string-remove-prefix "!" pattern)))
    (condition-case nil
        (ngit-ere-compile regexp t)
      (ngit-ere-error
       (ngit--die-with 6 "error: invalid pattern: %s" regexp))))
  pattern)

(defun ngit-config-cmd--valid-color-p (value)
  "Return non-nil when VALUE is a valid config color value."
  (let ((valid t)
        (colors '("black" "red" "green" "yellow" "blue" "magenta" "cyan" "white"))
        (attributes '("bold" "dim" "italic" "ul" "blink" "reverse" "strike" "reset")))
    (dolist (word (split-string value " +" t))
      (unless (or (member word colors) (member word attributes)
                  (string-match-p "\\`[0-9]+\\'" word)
                  (string-match-p "\\`#[0-9a-fA-F]\\{3\\}\\'" word)
                  (string-match-p "\\`#[0-9a-fA-F]\\{6\\}\\'" word))
        (setq valid nil)))
    valid))

(defun ngit-config-cmd--typed-value (value key type &optional entry origin)
  "Return VALUE converted to TYPE for KEY."
  (cond ((equal type "bool")
         (if (ngit--config-boolean-value value key) "true" "false"))
        ((equal type "bool-or-str")
         (if (or (eq value t)
                 (member (downcase (if (stringp value) value ""))
                         '("" "true" "yes" "on" "false" "no" "off"))
                 (null (cdr (ngit--config-parse-integer value))))
             (if (ngit--config-boolean-value value key) "true" "false")
           (if (eq value t) "" value)))
        ((equal type "color")
         (if (or (eq value t) (string= (string-trim (or value "")) "")
                 (string= (string-trim (or value "")) "normal"))
             ""
           (require 'ngit-log)
           (if (and (eq origin 'default)
                    (not (ngit-config-cmd--valid-color-p value)))
               (ngit--die "error: invalid color value: %s\nfatal: failed to format default config value: %s"
                          (ngit-config-cmd--printable value) (ngit-config-cmd--printable value))
             (condition-case err
                 (ngit--format-color
                  (if (string-match-p "\\`#[0-9a-fA-F]\\{3\\}\\'" value)
                      (concat "#" (substring value 1 2) (substring value 1 2)
                              (substring value 2 3) (substring value 2 3)
                              (substring value 3 4) (substring value 3 4))
                    value))
               (ngit-fatal
                (if (and entry (consp origin) (integerp (cdr origin))
                         (stringp (car origin)) (string-prefix-p "file:" (car origin)))
                    (ngit--die "error: invalid color value: %s\nfatal: bad config line %d in file %s"
                               (ngit-config-cmd--printable value)
                               (cdr origin) (substring (car origin) 5))
                  (if entry (signal (car err) (cdr err))
                    (ngit--die "error: invalid color value: %s\nfatal: cannot parse color '%s'"
                               (ngit-config-cmd--printable value) (ngit-config-cmd--printable value)))))))))
        ((equal type "path")
         (let* ((prefix (expand-file-name ".." ngit-native--dir))
                (expanded (replace-regexp-in-string "%(prefix)" prefix value t t)))
           (if (string-prefix-p "~" expanded)
               (let ((path (condition-case nil (expand-file-name expanded)
                             (error (ngit--die "fatal: failed to expand user dir in: '%s'" value)))))
                 (when (string-match-p "\\(?:^\\|/\\)~[^/]+" path)
                   (ngit--die "fatal: failed to expand user dir in: '%s'" value))
                 path)
             expanded)))
        ((equal type "expiry-date")
         (cond ((eq value t)
                (if (and entry (consp origin) (integerp (cdr origin))
                         (stringp (car origin)) (string-prefix-p "file:" (car origin)))
                    (ngit--die "error: missing value for '%s'\nfatal: bad config line %d in file %s"
                               key (cdr origin) (substring (car origin) 5))
                  (ngit--die "error: missing value for '%s'" key)))
               ((equal (downcase (or value "")) "never") "0")
               ((equal (downcase (or value "")) "now") "18446744073709551615")
               (t
                (require 'ngit-log)
                (require 'ngit-date)
                (let ((stamp (and (stringp value) (ngit--parse-approxidate value t))))
                  (if stamp (number-to-string stamp)
                    (if (and entry (consp origin) (integerp (cdr origin))
                             (stringp (car origin)) (string-prefix-p "file:" (car origin)))
                        (ngit--die "error: '%s' for '%s' is not a valid timestamp\nfatal: bad config line %d in file %s"
                                   value key (cdr origin) (substring (car origin) 5))
                      (ngit--die "error: '%s' for '%s' is not a valid timestamp"
                                 value key)))))))
        ((member type '("int" "bool-or-int"))
         (if entry
             (let* ((raw (cdr entry))
                    (parsed (if (eq raw t) (cons nil 'invalid)
                              (ngit--config-parse-integer raw))))
               (cond ((null (cdr parsed)) (number-to-string (car parsed)))
                     ((and (equal type "bool-or-int")
                           (or (eq raw t)
                               (member (downcase (if (stringp raw) raw ""))
                                       '("" "true" "yes" "on" "false" "no" "off"))))
                      (if (ngit--config-boolean-value raw key) "true" "false"))
                     (t (number-to-string
                         (ngit--config-entry-int
                          (cons (car entry) (if (eq raw t) "" raw)) origin))))))
           (let ((parsed (ngit--config-parse-integer value)))
             (cond ((null (cdr parsed)) (number-to-string (car parsed)))
                   ((and (equal type "bool-or-int")
                         (member (downcase value) '("" "true" "yes" "on" "false" "no" "off")))
                    (if (ngit--config-boolean-value value key) "true" "false"))
                   (t
               (ngit--die "fatal: bad numeric config value '%s' for '%s': %s"
                          value key
                          (if (eq (cdr parsed) 'range) "out of range" "invalid unit"))))))
        (t (if (eq value t) "" value))))

(defun ngit-config-cmd--validate-file-header (file)
  "Report malformed config lines in FILE with Git's diagnostics."
  (when (and (stringp file) (file-readable-p file))
    (let ((text (decode-coding-string (ngit--read-file file) 'utf-8)))
      (dolist (line (split-string text "\n" t))
        (let ((trimmed (string-trim line)))
          (when (and (string-prefix-p "[" trimmed)
                     (not (string-search "]" trimmed)))
            (ngit--die-with 3
                            "error: invalid section name '%s'\nerror: invalid config file %s"
                            (string-trim (substring trimmed 1)) file))))
      (let ((ngit--config-source file))
        (ngit--config-parse text)))))

(defun ngit-config-cmd--file-match-count (file key)
  (let ((count 0) (key (ngit--config-normalize key)))
    (when (file-readable-p file)
      (ngit-config-cmd--validate-file-header file)
      (dolist (entry (ngit--config-parse
                      (decode-coding-string (ngit--read-file file) 'utf-8)))
        (when (string= (car entry) key)
          (setq count (1+ count)))))
    count))

(defun ngit-config-cmd--require-section-key (key)
  "Reject malformed config keys before reading or writing a config file."
  (unless (and (not (string= key "")) (string-search "." key 1))
    (ngit--die-with 2 "error: key does not contain a section: %s" key))
  (unless (ngit-config-cmd--key-valid-p key)
    (if (string-suffix-p "." key)
        (ngit--die-with 1 "error: key does not contain variable name: %s" key)
      (ngit--die-with 1 "error: invalid key: %s" key))))

(defun ngit-config-cmd--key-valid-p (key)
  "Whether KEY has a nonempty section and variable without whitespace."
  (let ((i (1- (length key))) dot)
    (while (and (>= i 0) (not dot))
      (when (= (aref key i) ?.) (setq dot i))
      (setq i (1- i)))
    (and dot (> dot 0) (< dot (1- (length key)))
         (string-match-p "^[A-Za-z0-9-]+$" (substring key (1+ dot))))))

(defun ngit-config-cmd--file-value-match-count (file key pattern fixed)
  (let ((count 0) (key (ngit--config-normalize key)))
    (when (file-readable-p file)
      (ngit-config-cmd--validate-file-header file)
      (dolist (entry (ngit--config-parse
                      (decode-coding-string (ngit--read-file file) 'utf-8)))
        (when (and (string= (car entry) key)
                   (ngit-config-cmd--value-matches-p
                    (if (eq (cdr entry) t) "" (cdr entry)) pattern fixed))
          (setq count (1+ count)))))
    count))

;;;###autoload
(defun ngit-cmd-config-write (repo args)
  "Implement config get/list/set/add/unset and --global."
  (when (equal args '("-h")) (ngit--option-help "config"))
  (let ((file (getenv "GIT_CONFIG")) (selection (and (getenv "GIT_CONFIG") t))
        (explicit-file (and (getenv "GIT_CONFIG") t)) (includes 'default) (all nil)
        (action nil) (get-subcommand nil) (list-subcommand nil) (rest nil) (system-selection nil) (show-origin nil) (show-scope nil)
        (show-names nil) (name-only nil) (null-output nil) (fixed-value nil)
        (default-set nil) (default-value nil) (value-type nil) (url nil)
        (set-value-pattern nil)
        (ngit--config-all-origin-lines nil) (comment nil))
    ;; Git 2.47 accepts these subcommands only in the first argument slot.
    ;; A later literal "list" or "add" is an ordinary value.
    (when (member (car args)
                  '("get" "get-all" "get-regexp" "get-urlmatch" "get-color"
                    "get-colorbool" "list" "set" "add" "unset" "unset-all"
                    "replace-all" "rename-section" "remove-section"))
      (setq action (intern (pop args)))
      (setq get-subcommand (eq action 'get) list-subcommand (eq action 'list)))
    (while args
      ;; cmd_config_actions parses with PARSE_OPT_STOP_AT_NON_OPTION: after
      ;; the first operand a value such as "-abc" or "-12" is an operand.
      ;; (Git also treats a later "--add" as an operand, the value-pattern of
      ;; a three-argument set, which ngit does not implement; long options
      ;; keep their old meaning here.)
      (unless rest
        (setq args (ngit--short-options args "config" "lz" "f" nil)))
      (let ((arg (pop args)))
        (cond ((and rest (not (string-prefix-p "--" arg))) (push arg rest))
              ((string= arg "--global")
               (setq selection t file (ngit-config-cmd--global-file)))
              ((string= arg "--system")
               (setq selection t system-selection t file (or (getenv "GIT_CONFIG_SYSTEM") (ngit--config-system-file))))
              ((string= arg "--worktree")
               (setq selection t file (ngit-config-cmd--worktree-file repo)))
              ((string= arg "--local")
               (setq selection t file (ngit-config-cmd--local-file repo)))
              ((member arg '("--file" "-f"))
               (unless args (ngit--option-missing "config" arg))
               (setq selection t explicit-file t file (pop args)))
              ((string-prefix-p "--file=" arg)
               (setq selection t explicit-file t file (substring arg 7)))
              ((string= arg "--blob")
               (unless args (ngit--option-missing "config" arg))
               (setq selection t explicit-file t file (cons 'blob (pop args))))
              ((string-prefix-p "--blob=" arg)
               (setq selection t explicit-file t file (cons 'blob (substring arg 7))))
              ((string= arg "--includes") (setq includes t))
              ((string= arg "--no-includes") (setq includes nil))
              ((string= arg "--show-origin") (setq show-origin t))
              ((string= arg "--show-scope") (setq show-scope t))
              ((string= arg "--show-names") (setq show-names t))
              ((string= arg "--name-only") (setq name-only t))
              ((string= arg "--bool") (setq value-type "bool"))
              ((string= arg "--int") (setq value-type "int"))
              ((string= arg "--bool-or-int") (setq value-type "bool-or-int"))
              ((string= arg "--bool-or-str") (setq value-type "bool-or-str"))
              ((string= arg "--path") (setq value-type "path"))
              ((string= arg "--expiry-date") (setq value-type "expiry-date"))
              ((string= arg "--url")
               (unless args (ngit--option-missing "config" arg))
               (setq url (pop args)))
              ((string-prefix-p "--url=" arg) (setq url (substring arg 6)))
              ((string= arg "--type")
               (unless args (ngit--option-missing "config" arg))
               (setq value-type (pop args)))
              ((string= arg "--no-type") (setq value-type nil))
              ((string= arg "--regexp") (setq action 'get-regexp))
              ((string= arg "--append") (setq action 'add))
              ((string-prefix-p "--type=" arg)
               (setq value-type (substring arg 7)))
              ((string= arg "--default")
               (unless args (ngit--option-missing "config" arg))
               (setq default-set t default-value (pop args)))
              ((string-prefix-p "--default=" arg)
               (setq default-set t default-value (substring arg 10)))
              ((string= arg "--comment")
               (unless args (ngit--option-missing "config" arg))
               (setq comment (pop args)))
              ((string-prefix-p "--comment=" arg)
               (setq comment (substring arg 10)))
              ((string= arg "--value")
               (unless args (ngit--option-missing "config" arg))
               (setq set-value-pattern (pop args)))
              ((string-prefix-p "--value=" arg)
               (setq set-value-pattern (substring arg 8)))
              ((member arg '("-z" "--null")) (setq null-output t))
              ((string= arg "--fixed-value") (setq fixed-value t))
              ((string= arg "--get-all") (setq action 'get all t))
              ((string= arg "--all") (setq all t))
              ((string= arg "--get") (setq action 'get))
              ((string= arg "--get-regexp") (setq action 'get-regexp))
              ((string= arg "--get-urlmatch") (setq action 'get-urlmatch))
              ((string= arg "--get-color") (setq action 'get-color))
              ((string= arg "--get-colorbool") (setq action 'get-colorbool))
              ((member arg '("--list" "-l")) (setq action 'list))
              ((string= arg "--unset") (setq action 'unset))
              ((string= arg "--unset-all") (setq action 'unset-all))
              ((string= arg "--add") (setq action 'add))
              ((string= arg "--replace-all") (setq action 'replace-all))
              ((string= arg "--rename-section") (setq action 'rename-section))
              ((string= arg "--remove-section") (setq action 'remove-section))
              ((string= arg "--edit") (setq action 'edit))
              ((ngit--option-stop-p arg) (setq rest (append (reverse args) rest) args nil))
              ((string-prefix-p "-" arg)
               (or (ngit--option-error "config" arg "error: unknown option '%s'"
                                       (string-remove-prefix "--" (string-remove-prefix "-" arg)))
                   (ngit--die-with 129 "error: unknown option `%s'" arg)))
              (t (push arg rest)))))
    (setq rest (nreverse rest))
    (when (eq includes 'default) (setq includes (or (not selection) (equal file "-"))))
    (setq ngit-config-cmd--nul-separator null-output)
    (setq ngit--config-all-origin-lines (member value-type '("color" "expiry-date")))
    (unless action
      (setq action
             (cond ((= (length rest) 1) 'get)
                   ((= (length rest) 2) 'set)
                   ((and (= (length rest) 3)
                         (not (member (car rest)
                                      '("get" "get-all" "get-regexp" "get-urlmatch"
                                        "get-color" "get-colorbool" "list" "set" "add"
                                        "unset" "unset-all" "replace-all" "rename-section"
                                        "remove-section")))) 'set)
                   (t (ngit--die-with 129 "error: no action specified")))))
    (when (and value-type
               (not (member value-type '("bool" "int" "bool-or-int" "bool-or-str" "color" "path" "expiry-date"))))
      (ngit--die "fatal: unrecognized --type argument, %s" value-type))
    (when (and (string= (symbol-name action) "get") (car rest)
               (not (ngit-config-cmd--key-valid-p (car rest))))
      (let ((key (car rest)))
        (cond ((or (string= key "") (not (string-search "." key 1)))
               (ngit--die-with 1 "error: key does not contain a section: %s" key))
              ((string-suffix-p "." key)
               (ngit--die-with 1 "error: key does not contain variable name: %s" key))
              (t (ngit--die-with 1 "error: invalid key: %s" key)))))
    (when (and value-type (memq action '(get-color get-colorbool)))
      (ngit--die-with 129 "error: --get-color and variable type are incoherent"))
    (when (and (consp file) (eq (car file) 'blob) fixed-value
               (null set-value-pattern))
      (ngit--die-with 129 "error: --fixed-value only applies with 'value-pattern'"))
    (when (and (not system-selection)
               (or (and (eq action 'replace-all) name-only)
                   (and (eq action 'unset) fixed-value)))
      (ngit--config-startup repo)
      (dolist (entry (ngit--config-command-parameters repo))
        (ngit--config-validate-entry entry nil "config")))
    (when (and name-only (not get-subcommand) (not (memq action '(list get-regexp))))
      (ngit--die-with 129 "error: --name-only is only applicable to --list or --get-regexp"))
    (when (and show-origin (not (memq action '(list get get-all get-regexp))) )
      (ngit--die-with 129 (concat "error: --show-origin is only applicable to --get, "
                                  "--get-all, --get-regexp, and --list")))
    (when (and (consp file) (eq (car file) 'blob)
               (not (memq action '(list get get-all get-regexp get-urlmatch get-color get-colorbool))))
      (ngit--die "fatal: writing config blobs is not supported"))
    (when (and value-type (memq action '(get-color get-colorbool)))
      (ngit--die-with 129 "error: --get-color and variable type are incoherent"))
    (when (and default-set get-subcommand (or all url))
      (ngit--die "fatal: --default= cannot be used with --all or --url="))
    (when (and default-set (or (not (eq action 'get)) all))
      (ngit--die-with 129 "error: --default is only applicable to --get"))
    (unless action
      (setq action
             (cond ((= (length rest) 1) 'get)
                   ((= (length rest) 2) 'set)
                   ((and (= (length rest) 3)
                         (not (member (car rest)
                                      '("get" "get-all" "get-regexp" "get-urlmatch"
                                        "get-color" "get-colorbool" "list" "set" "add"
                                        "unset" "unset-all" "replace-all" "rename-section"
                                        "remove-section")))) 'set)
                   (t (ngit--die-with 129 "error: no action specified")))))
    (when (and fixed-value list-subcommand)
      (ngit--option-error "config list" "--fixed-value"
                          (concat "error: unknown option " (string 96) "%s" (string 39))
                          "fixed-value"))
    (when (and (not fixed-value) (not (eq action 'list)))
      (let ((pattern (or set-value-pattern
                         (cond ((memq action '(set replace-all)) (caddr rest))
                               ((memq action '(get get-all unset unset-all)) (cadr rest))))))
        (when pattern (ngit-config-cmd--validate-value-pattern pattern))))
    (when (and fixed-value
               (not set-value-pattern)
               (not (or (and (memq action '(set add replace-all))
                             (= (length rest) 3))
                        (and (memq action '(get unset unset-all get-regexp))
                             (= (length rest) 2)))))
      (ngit--die-with (if get-subcommand 128 129)
        "%s: --fixed-value only applies with 'value-pattern'"
        (if get-subcommand "fatal" "error")))
    (when (and url (or all (eq action 'get-regexp) set-value-pattern))
      (ngit--die "fatal: --url= cannot be used with --all, --regexp or --value"))
    (when (and value-type (memq action '(get-color get-colorbool)))
      (ngit--die-with 129 "error: --get-color and variable type are incoherent"))
    (when (and (eq action 'rename-section)
               (= (length rest) 2)
               (not (ngit-config-section-name-p (cadr rest))))
      (ngit--die-with 255 "error: invalid section name: %s" (cadr rest)))
    (when (and value-type
               (not (equal value-type "expiry-date"))
               (memq action '(set add replace-all))
               (memq (length rest) '(2 3)))
      (ngit-config-cmd--typed-value (cadr rest) (car rest) value-type))
    (when (and system-selection
               (memq action '(set add unset unset-all replace-all rename-section remove-section edit)))
      (ngit-config-cmd--preflight-lock file (memq action '(rename-section remove-section))))
    (ngit--config-startup repo)
    (unless (or (and explicit-file (eq action 'get))
                (eq action 'get-colorbool))
      (dolist (entry (ngit--config-command-parameters repo))
        (ngit--config-validate-entry entry nil "config")))
    (pcase action
      ('list
       (when rest (ngit--die-with 129 "error: wrong number of arguments"))
       ;; List consults the normal config for pager setup, even when the
       ;; eventual list selects one file or disables includes.
       (let ((ngit--config-early t)) (ngit--config-load repo t))
       (let* ((ngit--config-origins (make-hash-table :test 'eq))
              (ngit--config-entry-callback
               (lambda (entry)
                 (when show-scope
                   (ngit-config-cmd--scope entry ngit--config-origins repo explicit-file))
                 (when show-origin
                   (ngit-config-cmd--origin entry ngit--config-origins))
                 (cond
                  (name-only (ngit--emit (car entry) (if null-output "\0" "\n")))
                  (null-output
                   (if (eq (cdr entry) t)
                       (ngit--emit (car entry) "\0")
                     (ngit--emit (car entry) "\n" (cdr entry) "\0")))
                  (t (ngit--emit (car entry)
                                 (if (eq (cdr entry) t) "\n"
                                   (concat "=" (cdr entry) "\n"))))))))
         (ngit-config-cmd--entries repo file includes explicit-file t))
       0)
      ('get
       (unless (memq (length rest) '(1 2))
         (ngit--die-with 129 "error: wrong number of arguments"))
       (when (and fixed-value (null (or (cadr rest) set-value-pattern)))
         (ngit--die-with 129 "error: --fixed-value only applies with 'value-pattern'"))
       (let ((value-pattern (or (cadr rest) set-value-pattern)))
       (when all (let ((ngit--config-early t)) (ngit--config-load repo t)))
       (let* ((ngit--config-origins (make-hash-table :test 'eq))
              (entries (ngit-config-cmd--entries repo file includes explicit-file))
              (key (ngit--config-normalize (car rest)))
              (url-entry (and url
                              (progn
                                (require 'ngit-config-urlmatch)
                                (ngit-config-urlmatch--lookup entries (car rest) url))))
              (found (if url (if url-entry (cons t (cdr url-entry)) (cons nil nil))
                       (ngit-config-cmd--get entries (car rest))))
              (matched-entry nil))
         (if url
             (when (and url-entry
                        (ngit-config-cmd--value-matches-p
                         (if (eq (cdr url-entry) t) "" (cdr url-entry))
                         value-pattern fixed-value))
               (setq matched-entry url-entry))
           (dolist (entry entries)
           (when (and (string= key (car entry)) value-type
                      (or (null value-pattern)
                          (ngit-config-cmd--value-matches-p
                           (if (eq (cdr entry) t) "" (cdr entry))
                           value-pattern fixed-value)))
             (ngit-config-cmd--typed-value (cdr entry) (car entry) value-type entry
                                           (gethash entry ngit--config-origins)))
           (when (and (string= key (car entry))
                      (ngit-config-cmd--value-matches-p
                       (if (eq (cdr entry) t) "" (cdr entry))
                       value-pattern fixed-value))
             (setq matched-entry entry))))
         (if (or (not (car found)) (null matched-entry))
             (if default-set
                 (progn
                   (let ((typed (ngit-config-cmd--typed-value
                                 default-value (ngit--config-normalize (car rest)) value-type nil 'default)))
                     (when show-scope
                       (ngit--emit "command" (if null-output "\0" "\t")))
                     (when show-origin
                       (ngit--emit "command line:" (if null-output "\0" "\t")))
                     (if show-names
                         (ngit--emit (ngit--config-normalize (car rest))
                                     (if null-output "\n" " ") typed
                                     (if null-output "\0" "\n"))
                       (ngit--emit typed (if null-output "\0" "\n"))))
                   0)
               1)
           (if all
               (dolist (entry entries)
                 (when (and (string= key (car entry))
                            (ngit-config-cmd--value-matches-p
                             (if (eq (cdr entry) t) "" (cdr entry))
                             value-pattern fixed-value))
                   (let ((typed (ngit-config-cmd--typed-value
                                 (cdr entry) (car entry) value-type entry
                                 (gethash entry ngit--config-origins))))
                     (when show-scope
                       (ngit-config-cmd--scope entry ngit--config-origins repo explicit-file))
                     (when show-origin
                       (ngit-config-cmd--origin entry ngit--config-origins))
                     (ngit-config-cmd--emit-entry (car entry) typed show-names name-only null-output))))
             (let ((typed (ngit-config-cmd--typed-value
                           (cdr matched-entry) (car matched-entry) value-type matched-entry
                           (gethash matched-entry ngit--config-origins))))
               (when show-scope
                 (ngit-config-cmd--scope matched-entry ngit--config-origins repo explicit-file))
               (when show-origin
                 (ngit-config-cmd--origin matched-entry ngit--config-origins))
               (ngit-config-cmd--emit-entry (car matched-entry) typed show-names name-only null-output)))
           0))))
      ('get-regexp
       (unless (memq (length rest) '(1 2))
         (ngit--die-with 129 "error: wrong number of arguments, should be from 1 to 2"))
       (when (and fixed-value (null (or (cadr rest) set-value-pattern)))
         (ngit--die-with 129 "error: --fixed-value only applies with 'value-pattern'"))
       (let ((key-pattern (car rest)) (value-pattern (or (cadr rest) set-value-pattern))
             (key-re nil) (matched nil))
         (setq key-re
               (condition-case nil (ngit-ere-compile key-pattern t t)
                 (ngit-ere-error
                  (ngit--die-with 6 "error: invalid key pattern: %s" key-pattern))))
         (let* ((ngit--config-origins (make-hash-table :test 'eq))
                (entries (ngit-config-cmd--entries repo file includes explicit-file)))
           (when (and value-type (not name-only))
             (dolist (entry entries)
               (let ((value (if (eq (cdr entry) t) "" (cdr entry))))
                 (when (and (ngit-ere-search key-re
                                             (encode-coding-string (car entry) 'utf-8))
                            (ngit-config-cmd--value-matches-p value value-pattern fixed-value))
                   (ngit-config-cmd--typed-value (cdr entry) (car entry) value-type entry
                                                 (gethash entry ngit--config-origins))))))
           (dolist (entry entries)
             (let ((value (if (eq (cdr entry) t) "" (cdr entry))))
               (when (and (ngit-ere-search key-re
                                           (encode-coding-string (car entry) 'utf-8))
                          (ngit-config-cmd--value-matches-p value value-pattern fixed-value))
                 (setq matched entry)
                 (when (or all (not get-subcommand))
                  (let ((typed (unless name-only
                                (ngit-config-cmd--typed-value
                                 (cdr entry) (car entry) value-type entry
                                 (gethash entry ngit--config-origins)))))
                   (when show-scope
                     (ngit-config-cmd--scope entry ngit--config-origins repo explicit-file))
                   (when show-origin
                     (ngit-config-cmd--origin entry ngit--config-origins))
                   (ngit-config-cmd--emit-entry (car entry) typed
                                                (or show-names (not get-subcommand))
                                                name-only null-output))))))
           (when (and matched get-subcommand (not all))
             (let ((typed (unless name-only
                            (ngit-config-cmd--typed-value
                             (cdr matched) (car matched) value-type matched
                             (gethash matched ngit--config-origins)))))
               (when show-scope
                 (ngit-config-cmd--scope matched ngit--config-origins repo explicit-file))
               (when show-origin
                 (ngit-config-cmd--origin matched ngit--config-origins))
               (ngit-config-cmd--emit-entry (car matched) typed show-names name-only
                                            null-output))))
         (if matched 0 1)))
      ('get-urlmatch
       (unless (= (length rest) 2)
         (ngit--die-with 129 "error: wrong number of arguments, should be 2"))
       (when fixed-value
         (ngit--die-with 129 "error: --fixed-value only applies with 'value-pattern'"))
       (require 'ngit-config-urlmatch)
       (let* ((entries (ngit-config-cmd--entries repo file includes explicit-file))
              (entry (ngit-config-urlmatch--lookup entries (car rest) (cadr rest))))
         (if (null entry) 1
           (when (not (string-match-p "\\." (ngit--config-normalize (car rest))))
             (ngit--emit (car entry) " "))
           (ngit--emit (if (eq (cdr entry) t) "" (cdr entry)) "\n")
           0)))
      ('get-color
       (unless (memq (length rest) '(1 2))
         (ngit--die-with 129 "error: wrong number of arguments, should be from 1 to 2"))
       (let* ((ngit--config-all-origin-lines t)
              (ngit--config-origins (make-hash-table :test 'eq))
              (entries (ngit-config-cmd--entries repo file includes explicit-file))
              (entry (let ((key (ngit--config-normalize (car rest))) match)
                       (dolist (item entries)
                         (when (string= (car item) key) (setq match item)))
                       match))
              (found (ngit-config-cmd--get entries (car rest)))
              (value (if (car found) (cdr found) (cadr rest))))
         (when (and value (not (eq value t)) (not (string= value ""))
                    (not (string= (string-trim value) "normal")))
           (ngit--emit
            (ngit-config-cmd--typed-value
             value (car rest) "color" entry (gethash entry ngit--config-origins))))
         0))
      ('get-colorbool
       (unless (memq (length rest) '(1 2))
         (ngit--die-with 129 "error: wrong number of arguments, should be from 1 to 2"))
       (let* ((entries (ngit-config-cmd--entries repo file includes explicit-file))
              (color (lambda (key)
                       (let* ((found (ngit-config-cmd--get entries key))
                              (value (cdr found)) (word (and (stringp value) (downcase value))))
                         (cond ((not (car found)) nil)
                               ((member word '("always" "never" "auto")) (intern word))
                               ((ngit--config-boolean-value (if (eq value t) "true" value) key) 'auto)
                               (t 'never)))))
              (choice (or (funcall color (car rest))
                          (and (string= (car rest) "color.diff") (funcall color "diff.color"))
                          (funcall color "color.ui") 'auto))
              (tty (if (cadr rest) (ngit--config-boolean-value (cadr rest) "command line")
                     (ngit--config-pager-tty-p 1)))
              (enabled (or (eq choice 'always)
                           (and (eq choice 'auto) tty
                                (not (member (getenv "TERM") '(nil "dumb")))))))
         (if (cadr rest)
             (progn (ngit--emit (if enabled "true\n" "false\n")) 0)
           (if enabled 0 1))))
      (_
       (let ((file (or file (ngit-config-cmd--local-file repo))))
    ;; git leaves an empty file behind when it finds no section.
    (when (and explicit-file
               (stringp file)
               (not (string= file "-"))
               (not (file-exists-p file))
               (memq action '(rename-section remove-section)))
      (ngit-config-cmd--write-file file ""))
    (pcase action
           ('set
            (unless (memq (length rest) '(2 3))
              (ngit--die-with 129 "error: wrong number of arguments"))
            (when (and fixed-value (null (or (caddr rest) set-value-pattern)))
              (ngit--die-with 128 "fatal: --fixed-value only applies with 'value-pattern'"))
            (ngit-config-cmd--require-section-key (car rest))
            (let ((write-value (if (and value-type (not (equal value-type "expiry-date")))
                                   (ngit-config-cmd--typed-value
                                    (cadr rest) (car rest) value-type)
                                 (cadr rest))))
            (if (> (if set-value-pattern
                       (ngit-config-cmd--file-value-match-count
                        file (car rest) set-value-pattern fixed-value)
                     (ngit-config-cmd--file-match-count file (car rest))) 1)
                (progn
                  (ngit-native-write-stderr
                   (if set-value-pattern
                       (format "warning: %s has multiple values\n"
                               (ngit--config-normalize (car rest)))
                     (format (concat "warning: %s has multiple values\n"
                                     "error: cannot overwrite multiple values with a single value\n"
                                     "       Use a regexp, --add or --replace-all to change %s.\n")
                             (ngit--config-normalize (car rest)) (car rest))))
                  5)
              (if (ngit-config-cmd--set-file file (car rest) write-value nil comment
                                            (or (caddr rest) set-value-pattern) fixed-value)
                  0 5))))
           ('add
            (unless (= (length rest) 2)
              (ngit--die-with 129 "error: wrong number of arguments"))
            (ngit-config-cmd--require-section-key (car rest))
            (ngit-config-cmd--set-file
             file (car rest) (if (and value-type (not (equal value-type "expiry-date")))
                                 (ngit-config-cmd--typed-value (cadr rest) (car rest) value-type)
                               (cadr rest)) t comment)
            0)
           ('replace-all
            (unless (memq (length rest) '(2 3))
              (ngit--die-with 129 "error: wrong number of arguments, should be from 2 to 3"))
            (ngit-config-cmd--require-section-key (car rest))
            (ngit-config-cmd--set-file file (car rest)
                                       (if (and value-type (not (equal value-type "expiry-date")))
                                           (ngit-config-cmd--typed-value
                                            (cadr rest) (car rest) value-type)
                                         (cadr rest)) nil comment
                                       (or (caddr rest) set-value-pattern) fixed-value t)
            0)
           ('unset
            (unless (memq (length rest) '(1 2))
              (ngit--die-with 129 "error: wrong number of arguments, should be from 1 to 2"))
            (ngit-config-cmd--require-section-key (car rest))
            (when system-selection
              (ngit-config-cmd--preflight-lock file))
            (let ((pattern (or (cadr rest) set-value-pattern))
                  (count (if (or (cadr rest) set-value-pattern)
                             (ngit-config-cmd--file-value-match-count
                              file (car rest) (or (cadr rest) set-value-pattern) fixed-value)
                           (ngit-config-cmd--file-match-count file (car rest)))))
              (cond ((= count 0) 5)
                    ((> count 1)
                     (ngit-native-write-stderr
                      (format "warning: %s has multiple values\n" (ngit--config-normalize (car rest))))
                     5)
                    (t (ngit-config-cmd--set-file file (car rest) nil nil nil
                                                  pattern fixed-value) 0))))
           ('unset-all
            (unless (memq (length rest) '(1 2))
              (ngit--die-with 129 "error: wrong number of arguments, should be from 1 to 2"))
            (ngit-config-cmd--require-section-key (car rest))
            (if (ngit-config-cmd--set-file file (car rest) nil nil nil
                                           (or (cadr rest) set-value-pattern) fixed-value)
                0 5))
           ('rename-section
            (unless (= (length rest) 2)
              (ngit--die-with 129 "error: wrong number of arguments"))
            (when (and (eq action 'rename-section)
                       (not (ngit-config-section-name-p (cadr rest))))
              (ngit--die-with 255 "error: invalid section name: %s" (cadr rest)))
            (ngit-config-cmd--preflight-lock (or file (ngit-config-cmd--local-file repo)) t)
            (unless (> (ngit-config-rename-section repo (car rest) (cadr rest) nil file) 0)
              (ngit--die "fatal: no such section: %s" (car rest)))
            0)
           ('remove-section
            (unless (= (length rest) 1)
              (ngit--die-with 129 "error: wrong number of arguments"))
            (when (and (eq action 'rename-section)
                       (not (ngit-config-section-name-p (cadr rest))))
              (ngit--die-with 255 "error: invalid section name: %s" (cadr rest)))
            (ngit-config-cmd--preflight-lock (or file (ngit-config-cmd--local-file repo)) t)
            (unless (> (ngit-config-rename-section repo (car rest) nil nil file) 0)
              (ngit--die "fatal: no such section: %s" (car rest)))
            0)
           ('edit
            (unless (null rest)
              (ngit--die-with 129 "error: wrong number of arguments"))
            (let* ((target (or file (ngit-config-cmd--local-file repo)))
                   (mode (or (and (file-exists-p target) (file-modes target))
                             (ngit-native-creation-mode #o666)))
                   (lock (ngit-config-cmd--lock target)))
              (unwind-protect
                  (progn
                    (when (file-exists-p target)
                      (ngit-write-file lock (ngit--read-file target)))
                    (require 'ngit-editor)
                    (when (= (ngit-editor-run repo lock) 0)
                      (ngit-commit-lock lock (ngit--read-file lock) mode)
                      (setq lock nil))
                    ;; config --edit reports the editor diagnostic but returns
                    ;; success after an editor failure, matching Git.
                    0)
                (when lock (ngit-unlock lock))))
            0)))))))

(provide 'ngit-config-cmd)

;;; ngit-config-cmd.el ends here
