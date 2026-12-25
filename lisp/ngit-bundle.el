;;; ngit-bundle.el --- git bundle -*- lexical-binding: t; -*-

;;; Commentary:

;; The bundle header reader shared by every user of bundle files, the
;; "git bundle" command and the installation of a bundle's pack.  The
;; transport side lives in ngit-clone-bundle.el.

;;; Code:

(require 'ngit-pack)
(eval-when-compile
  ;; Creating a bundle loads the walker; reading one does not need it.
  (require 'ngit-log))

(declare-function ngit-tr--install-pack "ngit-transport" (repo path &optional check))
(declare-function ngit-inspect--walk "ngit-describe" (repo args &optional require-revision))
(declare-function ngit-worktree-other-head-names "ngit-worktree-heads" (repo))
(declare-function ngit-diff-helper--prefix "ngit-diff-helper" (top))
(declare-function ngit-transport-tty-p "ngit-transport-process" ())
(declare-function ngit-commit "ngit-log" (hex))
(declare-function ngit-merge-bases "ngit-log" (repo one twos))
(declare-function ngit-parse-commit-object "ngit-log" (repo c))
(declare-function ngit--subject "ngit-log" (msg))
(declare-function ngit--ref-glob-match "ngit-log" (pattern name))
(defvar ngit-inspect--default-head)
(defvar ngit-inspect--boundary)
(defvar ngit--invocation-directory)

;;;; Header

;; A header is [VERSION ALGORITHM FILTER PREREQUISITES REFS OFFSET]; REFS
;; holds (NAME OID) in file order and OFFSET is where the pack starts.
(defsubst ngit-bundle-version (h) (aref h 0))
(defsubst ngit-bundle-algorithm (h) (aref h 1))
(defsubst ngit-bundle-filter (h) (aref h 2))
(defsubst ngit-bundle-prerequisites (h) (aref h 3))
(defsubst ngit-bundle-refs (h) (aref h 4))
(defsubst ngit-bundle-offset (h) (aref h 5))

(defun ngit-bundle-header (path &optional quiet name)
  "Return the header of the bundle file PATH, or nil when it is not one.
Problems are reported on stderr, naming the file NAME.  QUIET, as when
probing a transport URL, only reports bad capabilities."
  (if (not (and (file-regular-p path) (file-readable-p path)))
      (progn
        (unless quiet
          (ngit-native-write-stderr
           (if (file-directory-p path)
               (format "error: '%s' does not look like a v2 or v3 bundle file\n"
                       (or name path))
             (format "error: could not open '%s'\n" (or name path)))))
        nil)
    (ngit-native-close path)
    (let ((offset 0) (pending "") (chunk t)
          version algorithm filter prerequisites refs done failed)
      (unwind-protect
          (while (not (or done failed))
            (let ((newline (string-search "\n" pending)) line)
              (cond
               (newline
                (setq line (substring pending 0 (1+ newline))
                      pending (substring pending (1+ newline))))
               (chunk
                (setq chunk (ngit-native-read-bytes path offset 8192))
                (if (equal chunk "")
                    (setq chunk nil)
                  (setq offset (+ offset (length chunk))
                        pending (concat pending chunk))))
               ;; As git, drop a last line which has no newline.
               (t (setq done t)))
              (cond
               ((null line))
               ((null version)
                (setq version (cond ((equal line "# v2 git bundle\n") 2)
                                    ((equal line "# v3 git bundle\n") 3)))
                (if version
                    (setq algorithm "sha1")
                  (unless quiet
                    (ngit-native-write-stderr
                     (format "error: '%s' does not look like a v2 or v3 bundle file\n"
                             (or name path))))
                  (setq failed t)))
               ((member line '("" "\n")) (setq done t))
               (t
                (setq line (replace-regexp-in-string "[ \t\r\n]+\\'" "" line))
                (cond
                 ((and (= version 3) (string-prefix-p "@" line))
                  (cond
                   ((member line '("@object-format=sha1" "@object-format=sha256"))
                    (setq algorithm (substring line 15)))
                   ((string-prefix-p "@filter=" line) (setq filter (substring line 8)))
                   (t (ngit-native-write-stderr
                       (if (string-prefix-p "@object-format=" line)
                           (format "error: unrecognized bundle hash algorithm: %s\n"
                                   (substring line 15))
                         (format "error: unknown capability '%s'\n" (substring line 1))))
                      (setq failed t))))
                 (t
                  (let* ((prerequisite (string-prefix-p "-" line))
                         (body (if prerequisite (substring line 1) line))
                         (width (if (equal algorithm "sha256") 64 40))
                         (oid (and (>= (length body) width)
                                   (ngit-hex-p (substring body 0 width) width)
                                   (downcase (substring body 0 width)))))
                    (cond
                     ((not (and oid (if (= (length body) width)
                                        prerequisite
                                      (memq (aref body width) '(?\s ?\t)))))
                      (unless quiet
                        (ngit-native-write-stderr
                         (format "error: unrecognized header: %s%s (%d)\n"
                                 (if prerequisite "-" "") body (length body))))
                      (setq failed t))
                     (prerequisite (push oid prerequisites))
                     (t (push (list (substring body (1+ width)) oid) refs))))))))))
        (ngit-native-close path))
      (cond
       (failed nil)
       ((null version)
        (unless quiet
          (ngit-native-write-stderr
           (format "error: '%s' does not look like a v2 or v3 bundle file\n"
                   (or name path))))
        nil)
       (t (vector version algorithm filter (nreverse prerequisites) (nreverse refs)
                  (- offset (length pending))))))))

(defun ngit-bundle-check-prerequisites (repo header &optional quiet)
  "Return non-nil when REPO has every prerequisite of HEADER."
  (let ((missing (seq-remove (lambda (oid)
                               (and (= (length oid) ngit-hash-hex)
                                    (ngit-object-exists-p repo (ngit-unhex oid))))
                             (ngit-bundle-prerequisites header))))
    (when (and missing (not quiet))
      (ngit-native-write-stderr "error: Repository lacks these prerequisite commits:\n")
      (dolist (oid missing)
        (ngit-native-write-stderr (concat "error: " oid " \n"))))
    (not missing)))

(defun ngit-bundle-install (repo path header &optional check)
  "Store the pack of the bundle PATH, with HEADER, in REPO.
A thin pack is completed from REPO.  CHECK is as for
`ngit-tr--install-pack'.  Return nil after reporting a bad pack."
  (require 'ngit-transport)
  (let* ((size (nth 7 (file-attributes (file-truename path) 'integer)))
         (start (ngit-bundle-offset header))
         (dir (expand-file-name "objects/pack" (ngit-repo-commondir repo)))
         temp fd failure)
    (cond
     ((not (equal (ngit-bundle-algorithm header) ngit-hash-name))
      (setq failure (if (= ngit-hash-raw 20) "fatal: pack is corrupted (SHA1 mismatch)"
                      "fatal: early EOF")))
     ((< (- size start) (+ 12 ngit-hash-raw)) (setq failure "fatal: early EOF"))
     (t
      (ngit-create-directory dir t)
      (setq temp (make-temp-file (expand-file-name "incoming-" dir))
            fd (ngit-native-fd-open temp ngit-pack--o-wronly))
      (unwind-protect
          (progn
            (when (< fd 0) (ngit--die "fatal: unable to open temporary pack"))
            (ngit-pack--copy-range path fd start (- size start))
            (ngit-native-fd-close fd)
            (setq fd -1)
            ;; The indexer's own messages differ from index-pack's; a pack
            ;; which ends early is the common cause of the others.
            (condition-case err
                (ngit-tr--install-pack repo temp check)
              (error
               (let ((message (error-message-string err)))
                 (setq failure (if (string-match-p "junk at the end\\|SHA1\\|unresolved" message)
                                   message
                                 "fatal: early EOF"))))))
        (when (>= fd 0) (ngit-native-fd-close fd))
        (ngit-native-close path)
        (ngit-native-close temp)
        (dolist (file (list temp (concat temp ".idx")))
          (when (file-exists-p file) (ngit-delete-file file))))))
    (when failure
      (ngit-native-write-stderr (concat failure "\nerror: index-pack died\n")))
    (not failure)))

;;;; Options

(defconst ngit-bundle--usage
  '((nil . "usage: git bundle create [-q | --quiet | --progress]
                         [--version=<version>] <file> <git-rev-list-args>
   or: git bundle verify [-q | --quiet] <file>
   or: git bundle list-heads <file> [<refname>...]
   or: git bundle unbundle [--progress] <file> [<refname>...]

")
    ("create" . "usage: git bundle create [-q | --quiet | --progress]
                         [--version=<version>] <file> <git-rev-list-args>

    -q, --[no-]quiet      do not show progress meter
    --[no-]progress       show progress meter
    --[no-]version <n>    specify bundle format version

")
    ("verify" . "usage: git bundle verify [-q | --quiet] <file>

    -q, --[no-]quiet      do not show bundle details

")
    ("list-heads" . "usage: git bundle list-heads <file> [<refname>...]

")
    ("unbundle" . "usage: git bundle unbundle [--progress] <file> [<refname>...]

    --[no-]progress       show progress meter

")))

(defconst ngit-bundle--completions
  '((nil . "create verify list-heads unbundle")
    ("create" . "--quiet --progress --version= --no-quiet -- --no-progress --no-version")
    ("verify" . "--quiet --no-quiet")
    ("list-heads" . "")
    ("unbundle" . "--progress --no-progress")))

(defun ngit-bundle--usage-error (sub message)
  (ngit-native-write-stderr
   (concat message (cdr (assoc sub ngit-bundle--usage))))
  (ngit--die-with 129 ""))

(defun ngit-bundle--help (sub arg)
  (cond ((equal arg "-h") (ngit--emit (cdr (assoc sub ngit-bundle--usage)))
         (ngit--die-with 129 ""))
        ((equal arg "--git-completion-helper")
         (ngit--emit (cdr (assoc sub ngit-bundle--completions)) "\n")
         t)))

(defun ngit-bundle--options (sub args)
  "Parse the options of subcommand SUB; return (OPTIONS FILE . REST)."
  (let ((known (pcase sub
                 ("create" '("quiet" "progress" "version" "all-progress" "all-progress-implied"))
                 ("verify" '("quiet"))
                 ("unbundle" '("progress"))))
        options done)
    (while (and args (not done))
      (let ((a (car args)))
        (cond
         ((equal a "--") (pop args) (setq done t))
         ((string-prefix-p "--" a)
          (pop args)
          (let* ((equals (string-search "=" a))
                 (name (substring a 2 equals))
                 (value (and equals (substring a (1+ equals))))
                 (negated (and (string-prefix-p "no-" name) (setq name (substring name 3)) t))
                 (match (if (member name known) (list name)
                          (seq-filter (lambda (option) (string-prefix-p name option)) known))))
            (unless (and match (null (cdr match)) (not (equal name "")))
              (ngit-bundle--usage-error
               sub (format "error: unknown option `%s'\n" (substring a 2))))
            (setq name (car match))
            (cond
             ((equal name "version")
              (if negated (setq value "-1")
                (unless value
                  (unless args
                    (ngit--die-with 129 "error: option `version' requires a value"))
                  (setq value (pop args))))
              (unless (string-match-p "\\`[+-]?[0-9]+\\'" value)
                (ngit--die-with 129 "error: option `version' expects a numerical value"))
              (push (cons 'version (string-to-number value)) options))
             (t
              (when value
                (ngit--die-with 129 "error: option `%s' takes no value" name))
              (cond ((equal name "quiet") (push (cons 'progress nil) options))
                    ((equal name "progress") (push (cons 'progress (not negated)) options))
                    ((equal name "all-progress") (push (cons 'progress t) options)))))))
         ((and (string-prefix-p "-" a) (not (equal a "-")))
          (pop args)
          (dolist (letter (cdr (string-to-list a)))
            (cond ((and (eq letter ?q) (member "quiet" known))
                   (push (cons 'quiet t) options)
                   (push (cons 'progress nil) options))
                  ((eq letter ?h) (ngit-bundle--help sub "-h"))
                  (t (ngit-bundle--usage-error
                      sub (format "error: unknown switch `%c'\n" letter))))))
         (t (setq done t)))))
    (unless args
      (ngit-bundle--usage-error sub "fatal: need a <file> argument\n\n"))
    (cons options args)))

;;;; Files

(defun ngit-bundle--directory ()
  (file-name-as-directory
   (or (and (boundp 'ngit--invocation-directory) ngit--invocation-directory)
       default-directory)))

(defun ngit-bundle--relative (repo file)
  "FILE as git shows it: below the work tree prefix of the invocation."
  (if (or (null repo) (file-name-absolute-p file) (equal file "-")
          (not (ngit-repo-toplevel repo)))
      file
    (require 'ngit-diff-helper)
    (concat (ngit-diff-helper--prefix
             (file-name-as-directory (expand-file-name (ngit-repo-toplevel repo))))
            file)))

(defun ngit-bundle--open (file name)
  "Return (PATH . TEMPORARY) for the bundle argument FILE, spooling stdin."
  (if (not (equal file "-"))
      (cons (expand-file-name file (ngit-bundle--directory)) nil)
    (let* ((temp (make-temp-file "ngit-bundle-"))
           (fd (ngit-native-fd-open temp ngit-pack--o-wronly)))
      (when (< fd 0) (ngit--die "fatal: unable to open temporary file for %s" name))
      (unwind-protect (ngit-pack--copy-stdin-raw fd)
        (ngit-native-fd-close fd))
      (cons temp t))))

(defun ngit-bundle--list (header names)
  (dolist (ref (ngit-bundle-refs header))
    (when (or (null names) (member (car ref) names))
      (ngit--emit (cadr ref) " " (car ref) "\n"))))

;;;; Creating

(defconst ngit-bundle--flag-options
  '("--all" "--branches" "--tags" "--remotes" "--not" "--reverse" "--first-parent"
    "--topo-order" "--date-order" "--author-date-order" "--no-merges" "--merges"
    "--full-history" "--dense" "--sparse" "--no-min-parents" "--no-max-parents"
    "--single-worktree" "--no-walk" "--do-walk" "--boundary"))

(defconst ngit-bundle--value-options
  '("--since" "--after" "--until" "--before" "--max-age" "--min-age"
    "--max-count" "--skip" "-n"))

(defconst ngit-bundle--unsupported-options
  '("--glob" "--exclude" "--author" "--committer" "--grep" "--ancestry-path"
    "--simplify-merges" "--simplify-by-decoration" "--cherry" "--cherry-pick"
    "--cherry-mark" "--left-only" "--right-only" "--left-right" "--reflog"
    "--walk-reflogs" "--indexed-objects" "--alternate-refs" "--objects"
    "--filter" "--exclude-hidden" "--bisect" "--merge" "-g"))

(defun ngit-bundle--stdin-args ()
  (let ((lines (split-string (decode-coding-string (ngit-native-read-stdin) 'utf-8) "\n"))
        out flipped)
    (while (and lines (not (equal (car lines) "")))
      (let ((line (pop lines)))
        (when (equal line "--not") (setq flipped (not flipped)))
        (push line out)))
    (when flipped (push "--not" out))
    (nreverse out)))

(defun ngit-bundle--arguments (args)
  "Split ARGS into (WALK-ARGS . UNKNOWN), expanding --stdin."
  (let (out unknown)
    (while args
      (let* ((a (pop args))
             (name (substring a 0 (string-search "=" a))))
        (cond
         ((equal a "--") (setq out (append (reverse args) (cons a out)) args nil))
         ((equal a "--stdin") (setq args (append (ngit-bundle--stdin-args) args)))
         ((or (equal a "-") (not (string-prefix-p "-" a))) (push a out))
         ((or (member a ngit-bundle--flag-options)
              (string-match-p "\\`-n?[0-9]+\\'" a)
              (string-match-p
               "\\`--\\(branches\\|tags\\|remotes\\|no-walk\\|min-parents\\|max-parents\\)=" a))
          (push a out))
         ((member name ngit-bundle--value-options)
          (push a out)
          (when (and (equal a name) args) (push (pop args) out)))
         ((member name ngit-bundle--unsupported-options)
          (ngit--die "fatal: ngit bundle create does not support %s" name))
         (t (push a unknown)))))
    (cons (nreverse out) (car (last unknown)))))

(defun ngit-bundle--ref-entries (repo prefix pattern short uninteresting)
  "Pending entries for the refs below PREFIX, matching PATTERN when given."
  (delq nil
        (mapcar (lambda (ref)
                  (when (or (null pattern)
                            (ngit--ref-glob-match (concat prefix pattern) (car ref)))
                    (list (if short (substring (car ref) (length prefix)) (car ref))
                          (nth 1 ref) uninteresting)))
                (ngit-list-refs
                 repo prefix
                 (lambda (name reason)
                   (unless (eq reason 'dangling)
                     (ngit--die "fatal: bad object %s" name)))))))

(defun ngit-bundle--object (repo name)
  "The object NAME denotes, or nil."
  (let* ((ngit-rev-quietly t)
         (raw (ngit-rev-try repo name)))
    (and raw (ngit-hex-p raw ngit-hash-hex) raw)))

(defun ngit-bundle--commit (repo name)
  (let ((oid (ngit-bundle--object repo name)))
    (and oid (ngit-peel repo oid 'commit t))))

(defun ngit-bundle--revision (repo arg negative)
  "Pending entries (NAME OID UNINTERESTING) for the revision ARG.
Return `path' when ARG is no revision."
  (let ((dots (string-search ".." arg))
        (not-negative (not negative)))
    (cond
     ((and (string-prefix-p "^" arg) (not dots))
      (ngit-bundle--revision repo (substring arg 1) not-negative))
     ((and dots (not (equal arg "..")))
      (let* ((symmetric (and (< (+ dots 2) (length arg)) (= (aref arg (+ dots 2)) ?.)))
             (a (substring arg 0 dots))
             (b (substring arg (+ dots (if symmetric 3 2))))
             (a (if (equal a "") "HEAD" a))
             (b (if (equal b "") "HEAD" b))
             (x (ngit-bundle--object repo a))
             (y (ngit-bundle--object repo b)))
        (cond ((not (and x y)) 'path)
              (symmetric
               (let ((left (ngit-bundle--commit repo a))
                     (right (ngit-bundle--commit repo b)))
                 (append
                  (mapcar (lambda (base) (list (ngit--c-hex base) (ngit--c-hex base) not-negative))
                          (ngit-merge-bases repo (ngit-commit left) (list (ngit-commit right))))
                  (list (list a x negative) (list b y negative)))))
              (t (list (list a x not-negative) (list b y negative))))))
     ((string-match "\\^\\([!@]\\|-[0-9]*\\)\\'" arg)
      (let* ((kind (match-string 1 arg))
             (name (substring arg 0 (match-beginning 0)))
             (oid (ngit-bundle--commit repo name)))
        (if (null oid)
            'path
          (let ((parents (ngit-commit-parents repo oid)))
            (cond
             ((equal kind "@")
              (mapcar (lambda (p) (list name p negative)) parents))
             ((equal kind "!")
              (append (mapcar (lambda (p) (list name p not-negative)) parents)
                      (list (list name oid negative))))
             (t (let ((parent (nth (1- (if (equal kind "-") 1
                                         (string-to-number (substring kind 1))))
                                   parents)))
                  (list (list name parent not-negative) (list name oid negative)))))))))
     (t (let ((oid (ngit-bundle--object repo arg)))
          (if oid (list (list arg oid negative)) 'path))))))

(defun ngit-bundle--pending (repo args)
  "The objects ARGS name, in git's pending order."
  (let (out negative single)
    (while args
      (let ((a (pop args)))
        (cond
         ((equal a "--") (setq args nil))
         ((equal a "--not") (setq negative (not negative)))
         ((equal a "--single-worktree") (setq single t))
         ((equal a "--all")
          (setq out (append out (ngit-bundle--ref-entries repo "refs/" nil nil negative)))
          (let ((head (ngit-resolve-ref repo "HEAD")))
            (when head (setq out (append out (list (list "HEAD" head negative))))))
          (unless single
            (require 'ngit-worktree-heads)
            (dolist (head (ngit-worktree-other-head-names repo))
              (setq out (append out (list (list (car head) (cdr head) negative)))))))
         ((string-match "\\`--\\(branches\\|tags\\|remotes\\)\\(?:=\\(.*\\)\\)?\\'" a)
          (let ((kind (match-string 1 a)) (pattern (match-string 2 a)))
            (setq out (append out (ngit-bundle--ref-entries
                                   repo (concat "refs/" (if (equal kind "branches") "heads" kind) "/")
                                   pattern t negative)))))
         ((member a ngit-bundle--value-options) (pop args))
         ((and (string-prefix-p "-" a) (not (equal a "-"))))
         (t (let ((entries (ngit-bundle--revision repo a negative)))
              (if (eq entries 'path) (setq args nil)
                (setq out (append out entries))))))))
    out))

(defun ngit-bundle--dwim (repo name)
  "Return the single ref NAME abbreviates, following symrefs, or nil."
  (let ((name (if (equal name "@") "HEAD" name)) found)
    (when (string-search "@{" name)
      (let ((it (ngit-rev-interpret-branch repo name)))
        (when it (setq name (car it)))))
    (dolist (rule ngit--ref-rules)
      (let ((ref (ngit-rev--rule-ref repo rule name)))
        (when ref (push (car ref) found))))
    (when (and found (or (null (cdr found))
                         (not (ngit-config-bool repo "core.warnambiguousrefs" t))))
      (let ((ref (car (last found))) (depth 0) value)
        (while (and (< depth 5)
                    (setq value (ngit-read-ref repo ref))
                    (string-prefix-p "ref: " value))
          (setq ref (substring value 5) depth (1+ depth)))
        ref))))

(defun ngit-bundle--tag-in-range (repo oid)
  (or (not (or ngit--rv-max-age ngit--rv-min-age))
      (let ((line (ngit-header (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex oid))))
                               "tagger")))
        (or (null line)
            (not (string-match ">[ \t]*\\([0-9]+\\)" line))
            (let ((date (string-to-number (match-string 1 line))))
              (and (or (null ngit--rv-max-age) (< ngit--rv-max-age date))
                   (or (null ngit--rv-min-age) (> ngit--rv-min-age date))))))))

(defun ngit-bundle--worktree-head-p (name)
  (string-match-p "\\`\\(main-worktree\\|worktrees/.*\\)/HEAD\\'" name))

(defun ngit-bundle--select-refs (repo pending)
  "Return (REFS . EXCLUDED) for PENDING after the walk.
REFS are (OID . NAME) to list; EXCLUDED are objects which become
uninteresting because their tag is outside the date limits."
  (let ((negative (make-hash-table :test 'equal))
        refs excluded)
    (dolist (entry pending)
      (when (nth 2 entry) (puthash (nth 1 entry) t negative)))
    (while pending
      (let* ((entry (pop pending))
             (name (car entry))
             (oid (nth 1 entry))
             (type (ngit--object-type repo oid))
             (commit (and (eq type 'commit) (ngit-commit oid))))
        (unless (or (gethash oid negative)
                    (and commit (or (ngit--has commit ngit-uninteresting)
                                    (ngit--has commit ngit-boundary))))
          ;; Another worktree's HEAD has no name among the refs here.
          (let ((ref (if (ngit-bundle--worktree-head-p name) name
                       (ngit-bundle--dwim repo name))))
            (when ref
              (let* ((symbolic (let ((value (ngit-read-ref repo name)))
                                 (and value (string-prefix-p "ref: " value))))
                     (display (if (or symbolic (ngit-bundle--worktree-head-p name))
                                  name ref))
                     (value (if (equal display name)
                                (or (ngit-resolve-ref repo name) oid)
                              (ngit-resolve-ref repo ref))))
                (cond
                 ((and (eq type 'tag) (not (ngit-bundle--tag-in-range repo oid)))
                  (push oid excluded)
                  (puthash oid t negative))
                 ((and commit (not (ngit--has commit ngit-shown)))
                  (ngit-native-write-stderr
                   (format "warning: ref '%s' is excluded by the rev-list options\n"
                           (ngit-refname-text name))))
                 ((not (equal value oid))
                  ;; The positive end of a range given as a tag: the tag
                  ;; itself is listed after everything else.
                  (when (and value (equal (ngit-peel repo value 'commit t) oid))
                    (when commit (ngit--set commit ngit-shown))
                    (setq pending (append pending (list (list name value nil))))))
                 (t (push (cons oid display) refs)))))))))
    (cons (nreverse refs) excluded)))

(defun ngit-bundle--objects (repo positive negative)
  "Objects reachable from POSITIVE but not from NEGATIVE."
  (let ((all (ngit-pack-reachable repo positive)))
    (if (null negative) all
      (let ((drop (make-hash-table :test 'equal)) out)
        (dolist (oid (ngit-pack-reachable repo negative)) (puthash oid t drop))
        (dolist (oid all)
          (unless (gethash oid drop) (push oid out)))
        (nreverse out)))))

(defun ngit-bundle--write (repo fd header objects progress)
  "Write HEADER and a pack of OBJECTS to descriptor FD."
  (let* ((base (make-temp-file "ngit-bundle-"))
         pack)
    (unwind-protect
        (let* ((hex (ngit-pack-write repo objects base nil nil t 'temporary))
               (path (concat base "-" hex ".pack")))
          (setq pack path)
          (ngit-pack--write-bytes fd header)
          (ngit-pack--copy-range path fd 0 (ngit-native-file-size path))
          (when progress
            (let ((n (length objects)))
              (ngit-native-write-stderr
               (format (concat "Enumerating objects: %d, done.\n"
                               "Writing objects: 100%% (%d/%d), done.\n")
                       n n n)))))
      (when pack
        (ngit-native-close pack)
        (dolist (file (list pack (concat (substring pack 0 -5) ".idx")))
          (when (file-exists-p file) (ngit-delete-file file))))
      (ngit-delete-file base))))

(defun ngit-bundle--create (repo args)
  (let* ((parsed (ngit-bundle--options "create" args))
         (options (car parsed))
         (file (cadr parsed))
         (rest (cddr parsed))
         (version (or (cdr (assq 'version options)) -1))
         (progress (let ((given (assq 'progress options)))
                     (if given (cdr given)
                       (require 'ngit-transport-process)
                       (ngit-transport-tty-p)))))
    (unless repo (ngit--die "fatal: Need a repository to create a bundle."))
    ;; Only version 3 can name a format other than SHA-1.
    (when (= version -1) (setq version (if (= ngit-hash-raw 20) 2 3)))
    (unless (memq version '(2 3))
      (ngit--die "fatal: unsupported bundle version %d" version))
    (when (and (= version 2) (= ngit-hash-raw 32))
      (ngit--die "fatal: cannot write bundle version 2 with algorithm sha256"))
    (let* ((top (ngit-repo-toplevel repo))
           (name (ngit-bundle--relative repo file))
           (path (and (not (equal file "-"))
                      (if (file-name-absolute-p file) file
                        (concat (file-name-as-directory
                                 (expand-file-name (or top default-directory)))
                                name))))
           lock fd)
      (when path
        (unless (file-directory-p (file-name-directory (expand-file-name path)))
          (ngit--die "fatal: Unable to create '%s.lock': No such file or directory" path))
        (setq lock (ngit-repo-lock repo (expand-file-name path))))
      (unwind-protect
          (let* ((split (ngit-bundle--arguments rest))
                 (walk-args (car split))
                 (commits (progn
                            (require 'ngit-describe)
                            (require 'ngit-log)
                            (let ((ngit-inspect--default-head nil)
                                  (ngit-inspect--boundary t))
                              (ngit-inspect--walk repo walk-args)))))
            (when (cdr split)
              (ngit-native-write-stderr
               (format "error: unrecognized argument: %s\n" (cdr split)))
              (ngit--die-with 1 ""))
            (let* ((pending (ngit-bundle--pending repo walk-args))
                   (prerequisites
                    (seq-filter (lambda (c) (ngit--has c ngit-boundary)) commits))
                   ;; bundle.c drops repeated names from the pending list.
                   ;; The excluded parents of X^! carry X's name too.
                   (selected (ngit-bundle--select-refs
                              repo (seq-uniq pending
                                             (lambda (a b) (and (equal (car a) (car b))
                                                                (eq (nth 2 a) (nth 2 b)))))))
                   (header
                    (concat
                     (format "# v%d git bundle\n" version)
                     (if (= version 3) (concat "@object-format=" ngit-hash-name "\n") "")
                     (mapconcat (lambda (c)
                                  (ngit-parse-commit-object repo c)
                                  (concat "-" (ngit--c-hex c) " "
                                          (encode-coding-string
                                           (ngit--subject (ngit--c-message c)) 'utf-8)
                                          "\n"))
                                prerequisites "")
                     (mapconcat (lambda (ref)
                                  (concat (car ref) " "
                                          (if (multibyte-string-p (cdr ref))
                                              (encode-coding-string (cdr ref) 'utf-8)
                                            (cdr ref))
                                          "\n"))
                                (car selected) "")
                     "\n"))
                   positive negative)
              (unless (car selected)
                (ngit--die "fatal: Refusing to create empty bundle."))
              (dolist (c prerequisites) (push (ngit--c-hex c) negative))
              (dolist (entry pending)
                (if (nth 2 entry) (push (nth 1 entry) negative)
                  (unless (member (nth 1 entry) (cdr selected))
                    (push (nth 1 entry) positive))))
              (setq positive (nreverse positive))
              (if (null lock)
                  (ngit-bundle--write repo 1 header
                                      (ngit-bundle--objects repo positive negative) progress)
                (setq fd (ngit-pack--open-output lock))
                (ngit-bundle--write repo fd header
                                    (ngit-bundle--objects repo positive negative) progress)
                (ngit-native-fd-close fd)
                (setq fd nil)
                (ngit-native-close (expand-file-name path))
                (condition-case nil
                    (ngit-rename-file lock (expand-file-name path) t)
                  (file-error (ngit--die "fatal: cannot create '%s': Is a directory" name)))
                (setq lock nil))
              0))
        (when fd (ngit-native-fd-close fd))
        (when lock (ngit-unlock lock))))))

;;;; Reading commands

(defun ngit-bundle--verify-report (header)
  (let ((refs (ngit-bundle-refs header))
        (required (ngit-bundle-prerequisites header)))
    (ngit--emit (if (= (length refs) 1) "The bundle contains this ref:\n"
                  (format "The bundle contains these %d refs:\n" (length refs))))
    (ngit-bundle--list header nil)
    (if (null required)
        (ngit--emit "The bundle records a complete history.\n")
      (ngit--emit (if (= (length required) 1) "The bundle requires this ref:\n"
                    (format "The bundle requires these %d refs:\n" (length required))))
      (dolist (oid required) (ngit--emit oid " \n")))
    (ngit--emit "The bundle uses this hash algorithm: " (ngit-bundle-algorithm header) "\n")
    (when (ngit-bundle-filter header)
      (ngit--emit "The bundle uses this filter: " (ngit-bundle-filter header) "\n"))))

(defun ngit-bundle--read (repo sub args)
  "Run verify, list-heads or unbundle."
  (let* ((parsed (ngit-bundle--options sub args))
         (options (car parsed))
         (file (cadr parsed))
         (names (mapcar #'ngit-refname-bytes (cddr parsed))))
    (when (and (equal sub "unbundle") (null repo))
      (ngit--die "fatal: Need a repository to unbundle."))
    ;; Git looks for the repository before it opens the file.
    (when (and (equal sub "verify") (null repo))
      (ngit-native-write-stderr "error: need a repository to verify a bundle\n")
      (ngit--die-with 1 ""))
    (let* ((shown (if (equal file "-") "<stdin>" (ngit-bundle--relative repo file)))
           (source (ngit-bundle--open file shown))
           (path (car source)))
      (unwind-protect
          (let ((header (ngit-bundle-header path nil shown)))
            (cond
             ((null header) 1)
             ((equal sub "list-heads") (ngit-bundle--list header names) 0)
             ((equal sub "verify")
              (cond
               ((not (ngit-bundle-check-prerequisites repo header (assq 'quiet options))) 1)
               (t (unless (assq 'quiet options) (ngit-bundle--verify-report header))
                  (ngit-native-write-stderr (concat shown " is okay\n"))
                  0)))
             ((not (ngit-bundle-check-prerequisites repo header)) 1)
             ((not (ngit-bundle-install repo path header)) 1)
             (t (when (cdr (assq 'progress options))
                  (ngit-native-write-stderr "Unbundling objects: 100%, done.\n"))
                (ngit-bundle--list header names)
                0)))
        (when (cdr source) (ngit-delete-file path))))))

(defun ngit-cmd-bundle (repo args)
  "Run git bundle in REPO, which may be nil, with ARGS."
  (let ((sub (car args)))
    (cond
     ((null sub) (ngit-bundle--usage-error nil "error: need a subcommand\n"))
     ((ngit-bundle--help nil sub) 0)
     ((member sub '("create" "verify" "list-heads" "unbundle"))
      (cond ((and (equal (cddr args) nil) (ngit-bundle--help sub (cadr args))) 0)
            ((equal sub "create") (ngit-bundle--create repo (cdr args)))
            (t (ngit-bundle--read repo sub (cdr args)))))
     ((string-prefix-p "--" sub)
      (ngit-bundle--usage-error nil (format "error: unknown option `%s'\n" (substring sub 2))))
     ((and (string-prefix-p "-" sub) (> (length sub) 1))
      (ngit-bundle--usage-error nil (format "error: unknown switch `%c'\n" (aref sub 1))))
     (t (ngit-bundle--usage-error nil (format "error: unknown subcommand: `%s'\n" sub))))))

(provide 'ngit-bundle)
;;; ngit-bundle.el ends here
