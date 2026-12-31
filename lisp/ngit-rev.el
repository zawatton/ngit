;;; ngit-rev.el --- refs and revision parsing -*- lexical-binding: t; -*-

;;; Commentary:

;; Loose refs, packed-refs, symbolic refs and a subset of gitrevisions(7):
;; full and abbreviated object names, "@", ref DWIM rules, and the suffixes
;; ^, ^N, ~N, ^{}, ^{TYPE} and :PATH.

;;; Code:

(require 'ngit-store)

(defconst ngit--ref-rules
  '("%s" "refs/%s" "refs/tags/%s" "refs/heads/%s" "refs/remotes/%s"
    "refs/remotes/%s/HEAD")
  "Ref lookup rules, in git's `ref_rev_parse_rules' order.")

(defconst ngit--hex-digit-p
  (let ((v (make-vector 256 nil)))
    (dolist (c (string-to-list "0123456789abcdefABCDEF")) (aset v c t))
    v)
  "Byte-indexed table: non-nil for hex digits of either case.
The packed-refs scan accepts both, as its former case-folding regexp did.")

(defconst ngit--lower-hex-digit-p
  (let ((v (make-vector 256 nil)))
    (dolist (c (string-to-list "0123456789abcdef")) (aset v c t))
    v)
  "Like `ngit--hex-digit-p', for lower case only.")

(defvar ngit--packed-lower nil
  "The packed-refs alist last parsed with every value in lower case.
A listing of it need not copy each value to lower it.")

(defun ngit-refname-bytes (name)
  "Return the bytes of NAME as used by Git's refs backend."
  (if (and (multibyte-string-p name) (/= (string-bytes name) (length name)))
      (encode-coding-string name 'utf-8)
    name))

(defun ngit-refname-text (name)
  "Decode ref NAME for presentation or config."
  (if (multibyte-string-p name) name
    (let ((i 0) (len (length name)))
      (while (and (< i len) (< (aref name i) 128)) (setq i (1+ i)))
      (if (= i len) name (decode-coding-string name 'utf-8)))))

;; Repo slot 4 holds nil, (TEXT . LOOKUPS) with the bytes of packed-refs
;; while only a few names have been looked up, or the parsed alist.  Writers
;; drop both by storing nil.

(defun ngit--packed-text (repo)
  "Return the bytes of REPO's packed-refs file, or \"\" without one."
  (let ((path (expand-file-name "packed-refs" (ngit-repo-commondir repo))))
    (if (file-exists-p path) (ngit--read-file path) "")))

(defun ngit--packed-refs (repo)
  "Return an alist (REFNAME . HEX) from REPO's packed-refs (cached)."
  (let ((cached (aref repo 4)))
    (if (and cached (not (stringp (car cached))))
        cached
      (aset repo 4
            (let ((data (if cached (car cached) (ngit--packed-text repo)))
                  (refs nil) (lower t))
              ;; Lines of the form "<40 hex digits> <name>"; peeled
              ;; ("^") and comment lines are skipped.  Scanned by hand: a
              ;; split and a regexp match per line cost milliseconds on
              ;; repositories with hundreds of refs.
              (let ((n (length data)) (start 0) (hex ngit--hex-digit-p)
                    (low ngit--lower-hex-digit-p) (digits nil))
                (while (< start n)
                  (let* ((eol (or (string-search "\n" data start) n))
                         (i start))
                    (when (> (- eol start) (1+ ngit-hash-hex))
                      (while (and (< i (+ start ngit-hash-hex)) (let ((c (aref data i))) (and (< c 256) (aref low c))))
                        (setq i (1+ i)))
                      (setq digits (- i start))
                      (while (and (< i (+ start ngit-hash-hex)) (let ((c (aref data i))) (and (< c 256) (aref hex c))))
                        (setq i (1+ i)))
                      (when (and (= i (+ start ngit-hash-hex)) (= (aref data i) ?\s))
                        (when (< digits ngit-hash-hex) (setq lower nil))
                        (push (cons (substring data (+ start 1 ngit-hash-hex) eol)
                                    (substring data start i))
                              refs)))
                    (setq start (1+ eol)))))
              (let ((alist (or (nreverse refs) (list nil))))
                (when lower (setq ngit--packed-lower alist))
                alist))))))

(defun ngit--packed-search (data name)
  "Return the value of the first packed-refs line of DATA naming NAME.
This agrees with the parsed alist without parsing the other lines."
  (let ((width ngit-hash-hex) (n (length data)) (needle (concat " " name "\n"))
        (from 0) (found nil) (at nil))
    (unless (or (string= name "") (string-search "\n" name))
      (while (and (not found) from)
        (setq at (string-search needle data from))
        ;; The last line may lack its newline.
        (unless at
          (let ((tail (- n (length needle) -1)))
            (when (and (>= tail from)
                       (string= (substring data tail) (substring needle 0 -1)))
              (setq at tail))))
        (setq from (and at (1+ at)))
        (when (and at (>= at width)
                   (or (= at width) (eq (aref data (- at width 1)) ?\n)))
          (let ((i (- at width)))
            (while (and (< i at) (let ((c (aref data i))) (and (< c 256) (aref ngit--hex-digit-p c))))
              (setq i (1+ i)))
            (when (= i at)
              (setq found (substring data (- at width) at)))))))
    found))

(defvar ngit-ref-namespace nil
  "Temporary namespace used by pack services, not ordinary ref commands.")

(defun ngit--namespace-ref-name (name)
  "Map logical ref NAME into the active Git namespace, if any."
  (let ((namespace ngit-ref-namespace))
    (if (and namespace (not (string= namespace ""))
             (string-prefix-p "refs/" name))
        (concat "refs/namespaces/" namespace "/" name)
      name)))

(defun ngit--ref-file (repo name)
  "Return the loose file that would hold ref NAME."
  (let* ((name (ngit-refname-bytes name))
         (per-worktree (or (not (string-prefix-p "refs/" name))
                          (string-prefix-p "refs/bisect/" name)
                          (string-prefix-p "refs/worktree/" name)
                          (string-prefix-p "refs/rewritten/" name)))
         (stored (if per-worktree name (ngit--namespace-ref-name name))))
    (expand-file-name stored (if per-worktree
                               (ngit-repo-gitdir repo)
                             (ngit-repo-commondir repo)))))

(defvar ngit--packed-refs-index nil
  "(ALIST COUNT . TABLE) for the packed-refs alist last looked up.
TABLE maps each name to its first value, as `assoc' finds it; it is built
after a few lookups, so a command resolving one ref skips the cost while
listing hundreds of refs no longer scans the alist for each one.  A new
alist (the cache is replaced, never edited) starts a fresh entry.")

(defun ngit--packed-ref (repo name)
  "The packed value of ref NAME in REPO, or nil.
The first lookups search the file's text; many of them parse it once."
  (let ((name (ngit-refname-bytes (ngit--namespace-ref-name name)))
        (cached (aref repo 4)))
    (unless cached
      (setq cached (aset repo 4 (cons (ngit--packed-text repo) 0))))
    (if (and (stringp (car cached)) (< (cdr cached) 8))
        (progn (setcdr cached (1+ (cdr cached)))
               (ngit--packed-search (car cached) name))
      (let ((alist (ngit--packed-refs repo)) (index ngit--packed-refs-index))
        (unless (eq (car index) alist)
          (setq index (list alist 0) ngit--packed-refs-index index))
        (let ((cell (cdr index)))
          (cond
           ((cdr cell) (gethash name (cdr cell)))
           ((< (car cell) 16)
            (setcar cell (1+ (car cell)))
            (cdr (assoc name alist)))
           (t
            (let ((table (make-hash-table :test 'equal :size (* 2 (length alist)))))
              (dolist (r alist)
                (when (and r (not (gethash (car r) table)))
                  (puthash (car r) (cdr r) table)))
              (setcdr cell table)
              (gethash name table)))))))))

(defun ngit-read-ref (repo name)
  "Return the raw value of ref NAME: \"ref: X\" or a hex name, or nil."
  (let ((file (ngit--ref-file repo name)))
    (if (file-regular-p file)
        (let ((value (ngit--trim-eol (ngit--read-file file))))
          (if (and (equal name "FETCH_HEAD") (>= (length value) ngit-hash-hex))
              (substring value 0 ngit-hash-hex) value))
      ;; As git, find no packed ref where a loose file is in the way.
      (let ((value (ngit--packed-ref repo name)))
        (and value (not (ngit-ref-blocking-name repo name)) value)))))

(defun ngit-ref-blocking-name (repo name)
  "Return the leading part of ref NAME that is a loose ref file, or nil."
  ;; The usual case takes one test: the directory of NAME is there.
  (unless (file-directory-p (file-name-directory (ngit--ref-file repo name)))
    (let ((at (string-search "/" name 5)) (found nil))
      (while (and at (not found))
        (let ((part (substring name 0 at)))
          (when (file-regular-p (ngit--ref-file repo part))
            (setq found part)))
        (setq at (string-search "/" name (1+ at))))
      found)))

(defun ngit-resolve-ref (repo name &optional depth)
  "Return the hex object name ref NAME points to, following symrefs."
  (let ((val (ngit-read-ref repo name))
        (depth (or depth 0)))
    (cond ((null val) nil)
          ((> depth 5) nil) ; a loop, or as good as one: git resolves no more
          ((string-prefix-p "ref: " val)
           (ngit-resolve-ref repo (substring val 5) (1+ depth)))
          ((ngit-hex-p val ngit-hash-hex) (downcase val)))))

(defun ngit-rev--rule-ref (repo rule name)
  (let ((full (if (equal rule "%s") name (format rule name))))
    (when (or (string-prefix-p "refs/" full)
              (let ((case-fold-search nil))
                (string-match-p "\\`[A-Z_]+\\'" full)))
      (let ((hex (ngit-resolve-ref repo full)))
        (if hex (cons full hex)
          (when (and (not ngit-rev-no-broken-warning)
                     (file-regular-p (ngit--ref-file repo full)))
            (ngit-rev--warn-unresolved repo full))
          nil)))))

(defvar ngit-rev-no-broken-warning nil
  "Non-nil during a preliminary lookup that a second one reports on.")

(defun ngit-rev--warn-unresolved (repo ref)
  "Warn, as git's expand_ref does, about REF whose file does not resolve."
  (let ((raw (ngit-read-ref repo ref)))
    (cond ((and raw (string-prefix-p "ref: " raw))
           (unless (equal ref "HEAD")
             (ngit-native-write-stderr (format "warning: ignoring dangling symref %s\n" ref))))
          ((string-search "/" ref)
           (ngit-native-write-stderr (format "warning: ignoring broken ref %s\n" ref))))))

(defun ngit-rev--alternative-p (repo rules name)
  (let ((dir (file-name-as-directory (ngit-repo-commondir repo)))
        (found nil))
    (while (and rules (not found))
      (let ((ref (format (pop rules) name)))
        (setq found (or (ngit--packed-ref repo ref)
                        (and (file-regular-p (concat dir ref))
                             (ngit-resolve-ref repo ref))))))
    found))

(defvar ngit-rev-quietly nil
  "Non-nil (rev-parse -q) when a too short reflog exits silently.")

(defun ngit-rev-head-oid (repo &optional alias)
  "Read HEAD and check for competing refs after it resolves."
  (let ((hex (ngit-resolve-ref repo "HEAD")))
    (when (and hex (not ngit-rev-quietly))
      (let ((dir (ngit-repo-commondir repo)))
        (when (and (or (file-exists-p (concat dir "refs/HEAD"))
                       (file-exists-p (concat dir "refs/tags/HEAD"))
                       (file-exists-p (concat dir "refs/heads/HEAD"))
                       (file-exists-p (concat dir "refs/remotes/HEAD"))
                       (file-exists-p (concat dir "refs/remotes/HEAD/HEAD"))
                       (file-exists-p (concat dir "packed-refs")))
                   (ngit-rev--alternative-p repo (cdr ngit--ref-rules) "HEAD")
                   (ngit-config-bool repo "core.warnambiguousrefs" t))
          (ngit-rev--warn-ambiguous (or alias "HEAD")))))
    hex))

(autoload 'ngit-rev--warn-ambiguous "ngit-rev-diagnostics")
(autoload 'ngit-rev--hex-ref-warning "ngit-rev-diagnostics")

(defun ngit-dwim-ref (repo name &optional check)
  "Resolve NAME by the ref rules; return (REFNAME . HEX) or nil.
CHECK is \='warn for object lookup or \='branch for branch creation."
  (let* ((input name) (rules ngit--ref-rules) found
         (it (and (string-search "@{" name) (ngit-rev-interpret-branch repo name))))
    (cond ((cdr it)
           (let ((hex (ngit-resolve-ref repo (car it))))
             (setq rules nil found (and hex (cons (car it) hex)))))
          (it (setq name (car it))))
    (when (and it (not (cdr it)) (ngit-hex-p name ngit-hash-hex))
      (setq rules nil found (cons nil (downcase name))))
    (when (or (string-prefix-p "." name) (string-search "/." name)) (setq rules nil))
    (while (and rules (not found))
      (setq found (ngit-rev--rule-ref repo (pop rules) name)))
    (when (and found check)
      (let ((ambiguous
             (or (ngit-rev--alternative-p repo rules name)
                 (and (eq check 'warn) (>= (length input) 4) (ngit-hex-p input)
                      (let ((matches (ngit-find-prefix repo input)))
                        (and matches (null (cdr matches))))))))
        (when (and ambiguous (ngit-config-bool repo "core.warnambiguousrefs" t))
          (if (eq check 'branch)
              (ngit--die "fatal: ambiguous object name: '%s'" input)
            (ngit-rev--warn-ambiguous input)))))
    found))

;;;; Reference transactions

(defvar ngit-ref-inhibit-hooks nil
  "Non-nil for backend operations which do not use reference transactions.")

(defvar ngit-ref-hook-env nil
  "Additional environment exported by the current reference operation.")

(defvar ngit-ref-hook-cwd nil
  "Working directory for the current reference operation's hooks.")

(defun ngit-ref-hook-input (updates)
  "Serialize reference hook UPDATES as (OLD NEW REF) records."
  (let ((zero ngit-hash-null))
    (mapconcat (lambda (update)
                 (concat (or (nth 0 update) zero) " "
                         (or (nth 1 update) zero) " "
                         (nth 2 update) "\n"))
               updates "")))

(defun ngit-ref-abort-unprepared (repo updates)
  "Report an explicitly abandoned transaction to the reference hook."
  (unless ngit-ref-inhibit-hooks
    (ngit-ref-finish repo (ngit-ref-hook-input updates) t)))

(defun ngit-ref-prepare (repo updates &optional abort-first locks abort-inputs abort-updates abort-locks)
  "Prepare a reference transaction for UPDATES, returning its hook input.
Each update is (OLD NEW REF); nil object names mean the null object.
ABORT-FIRST represents the empty packed-refs transaction used by the
files backend when deleting an unpacked ref.  ABORT-INPUTS are already
prepared nested transactions to abort if this preparation fails.
ABORT-UPDATES overrides UPDATES for the empty packed transaction abort.
ABORT-LOCKS remain held until the nested transactions have been aborted.
Skip all serialization
when no executable reference-transaction hook exists."
  (when (getenv "GIT_QUARANTINE_PATH")
    (ngit--die "fatal: ref updates forbidden inside quarantine environment"))
  (when (and (not ngit-ref-inhibit-hooks)
             (let ((ngit-hook-working-directory ngit-ref-hook-cwd))
               (ngit-hook-exists-p repo "reference-transaction")))
    (let ((ngit-hook-working-directory ngit-ref-hook-cwd)
          (input (ngit-ref-hook-input updates)))
      (when abort-first
        (ngit-hook-run repo "reference-transaction" '("aborted")
                       (if abort-updates (ngit-ref-hook-input abort-updates) input)
                       ngit-ref-hook-env))
      (unless (= 0 (ngit-hook-run repo "reference-transaction" '("prepared") input ngit-ref-hook-env))
        (dolist (lock locks) (ngit-unlock lock))
        (dolist (prior abort-inputs) (ngit-ref-finish repo prior t))
        (dolist (lock abort-locks) (ngit-unlock lock))
        (ngit-hook-run repo "reference-transaction" '("aborted") input ngit-ref-hook-env)
        (ngit--die "fatal: ref updates aborted by hook"))
      input)))

(defun ngit-ref-finish (repo input &optional aborted)
  "Notify the reference hook that INPUT committed, or ABORTED."
  (when input
    (let ((ngit-hook-working-directory ngit-ref-hook-cwd))
      (ngit-hook-run repo "reference-transaction"
                     (list (if aborted "aborted" "committed")) input ngit-ref-hook-env))))

(defun ngit-ref-write (repo name value &optional old)
  "Write raw reference VALUE to NAME, including transaction notifications."
  (let* ((file (ngit--ref-file repo name))
         (new (if (string-prefix-p "ref: " value)
                  (concat "ref:" (substring value 5)) value))
         lock input)
    (ngit-repo-make-directory repo (file-name-directory file))
    (setq lock (ngit-repo-lock repo file))
    (unwind-protect
        (progn
          (setq input (ngit-ref-prepare repo (list (list old new name)) nil (list lock)))
          (ngit-commit-lock lock (concat value "\n"))
          (setq lock nil)
          (aset repo 4 nil)
          (ngit-ref-finish repo input))
      (when lock (ngit-unlock lock)))))

(defun ngit-ref-delete-state (repo name)
  "Delete an unpacked state reference NAME, including when it is absent."
  (let* ((file (ngit--ref-file repo name))
         ;; A packed ref may have a directory at its loose path because of a
         ;; longer ref below it.  Git locks packed-refs and leaves that tree.
         (lock (unless (file-directory-p file) (ngit-repo-lock repo file)))
         packed-lock input)
    (unwind-protect
        (progn
          (setq packed-lock (ngit-repo-lock repo (expand-file-name "packed-refs" (ngit-repo-commondir repo))))
          (setq input (ngit-ref-prepare repo (list (list nil nil name)) t
                                        (delq nil (list lock packed-lock))))
          (when (file-regular-p file) (ngit-delete-file file))
          (ngit-unlock lock)
          (ngit-unlock packed-lock)
          (ngit-ref-finish repo input))
      (ngit-unlock lock)
      (when packed-lock (ngit-unlock packed-lock)))))

;;;; Ref listing

(defun ngit-ref-broken-value-p (raw)
  "Non-nil if RAW, the contents of a ref, is neither a symref nor a name."
  (and raw
       (not (string-prefix-p "ref: " raw))
       (not (ngit-hex-p raw ngit-hash-hex))))

(defun ngit-ref-chain (repo name)
  "Return the refs of REPO to write for NAME: NAME, then what each points to.
The last one is not a symbolic ref.  Die as git does if they form a loop."
  (let ((chain (list name)) raw)
    (while (and (setq raw (ngit-read-ref repo (car chain)))
                (string-prefix-p "ref: " raw))
      (let ((next (substring raw 5)))
        (when (member next chain)
          (ngit--die "fatal: multiple updates for '%s' (including one via symref '%s') are not allowed"
                     next (car chain)))
        (push next chain)))
    (nreverse chain)))

(defun ngit-check-ref-lock (name raw)
  "Die as git does when ref NAME, holding RAW, cannot be locked."
  (when (and (string-prefix-p "refs/" name) (ngit-ref-broken-value-p raw))
    (ngit--die "fatal: cannot lock ref '%s': unable to resolve reference '%s': reference broken"
               name name)))

(defconst ngit--bad-ref-parts
  '(".." "@{" " " "~" "^" ":" "?" "*" "[" "\\" "\t" ".lock/")
  "Strings no ref name may contain (git's check-ref-format).")

(defun ngit--ref-name-bad-p (name)
  "Non-nil if ref NAME breaks git's check-ref-format rules."
  (or (string-suffix-p "." name)
      (string-search "\n" name)
      (seq-some (lambda (part) (string-search part name)) ngit--bad-ref-parts)))

(defun ngit--bad-ref-names (names)
  "Return the badly formed ones of NAMES.
One plain search over all of them answers the usual case of none."
  ;; One `concat' of all of them; `mapconcat' costs several times as much.
  (let ((all (let (parts)
               (dolist (name names)
                 (setq parts (cons "\n" (cons name parts))))
               (apply #'concat (nreverse parts)))))
    (when (or (string-search ".\n" all)
              (seq-some (lambda (part) (string-search part all)) ngit--bad-ref-parts))
      (seq-filter #'ngit--ref-name-bad-p names))))

(defun ngit--loose-ref-names (dir prefix acc)
  "Push the names of loose refs below DIR (named PREFIX...) onto ACC."
  (dolist (f (directory-files dir nil nil t))
    ;; As git, pass over dot files, "." and "..".
    (unless (eq (aref f 0) ?.)
      (let ((path (concat dir "/" f)) (f (ngit-refname-bytes f)))
        (if (file-directory-p path)
            (setq acc (ngit--loose-ref-names path (concat prefix f "/") acc))
          (unless (string-suffix-p ".lock" f)
            (push (concat prefix f) acc))))))
  acc)

(defun ngit--packed-below (repo prefix)
  "Return the packed (NAME . HEX) of REPO below PREFIX, sorted, one per name.
The file is normally sorted already; only then is the sort skipped."
  (let ((rows nil) (last nil) (sorted t))
    (dolist (r (ngit--packed-refs repo))
      (when (and r (string-prefix-p prefix (car r)))
        (when (and last (not (string< last (car r))))
          (setq sorted nil))
        (setq last (car r))
        (push r rows)))
    (setq rows (nreverse rows))
    (if sorted rows
      ;; The sort is stable: the first line of a repeated name stays first.
      (let ((out nil))
        (dolist (r (sort rows (lambda (a b) (string< (car a) (car b)))))
          (unless (and out (string= (car r) (car (car out))))
            (push r out)))
        (nreverse out)))))

(defun ngit--per-worktree-p (name)
  (or (string-prefix-p "refs/bisect/" name)
      (string-prefix-p "refs/rewritten/" name)
      (string-prefix-p "refs/worktree/" name)))

(defun ngit--loose-refs (repo dir prefix)
  "Sorted names of the loose refs of REPO below PREFIX (directory DIR).
A linked worktree has its own refs/bisect/ and refs/worktree/."
  (let ((names (and (file-directory-p dir)
                    (ngit--loose-ref-names dir prefix nil)))
        (gitdir (ngit-repo-gitdir repo)))
    (unless (file-equal-p gitdir (ngit-repo-commondir repo))
      (setq names (seq-remove #'ngit--per-worktree-p names))
      (dolist (own '("refs/bisect/" "refs/worktree/" "refs/rewritten/"))
        ;; The narrower of the two directories: PREFIX or the private one.
        (let* ((below (cond ((string-prefix-p own prefix) prefix)
                            ((string-prefix-p prefix own) own)))
               (path (and below (directory-file-name (expand-file-name below gitdir)))))
          (when (and path (file-directory-p path))
            (setq names (ngit--loose-ref-names path below names))))))
    (sort names #'string<)))

(defun ngit-list-refs (repo &optional prefix broken)
  "Return the refs of REPO below PREFIX (default \"refs/\"), sorted by name.
Each element is (REFNAME HEX SYMREF-TARGET); loose refs override packed
ones.  Refs that are broken are left out, unless the function BROKEN,
called with their name and a reason (`name' for a badly formed name,
`broken' for a value that names nothing, `dangling' for a symref to no
ref), returns an element for them.  Files are read only for names the
directory walk found and for per-worktree names."
  (let* ((prefix (ngit-refname-bytes (or prefix "refs/")))
         (namespace ngit-ref-namespace)
         (namespace-prefix (if (and namespace (not (string= namespace "")))
                               (concat "refs/namespaces/" namespace "/") ""))
         (stored-prefix (concat namespace-prefix prefix))
         (common (ngit-repo-commondir repo))
         (dir (directory-file-name (expand-file-name stored-prefix common)))
         (packed (ngit--packed-below repo stored-prefix))
         (loose (ngit--loose-refs repo dir stored-prefix))
         (bad (and loose
                   (ngit--bad-ref-names
                    (if (string= namespace-prefix "") loose
                      (mapcar (lambda (name)
                                (substring name (length namespace-prefix))) loose)))))
         ;; Without these the walk's names are not the files a lookup finds.
         (read-all (not (and (string-prefix-p "refs/" prefix)
                             (string-suffix-p "/" prefix)
                             (not (eq system-type 'windows-nt)))))
         (lower (eq ngit--packed-lower (aref repo 4)))
         (out nil))
    (while (or packed loose)
      (let* ((pname (car (car packed)))
             (from-loose (and loose (or (not packed) (not (string< pname (car loose))))))
             (stored-name (if from-loose (car loose) pname))
             (name (if (string= namespace-prefix "") stored-name
                     (substring stored-name (length namespace-prefix))))
             (value (cdr (car packed)))
             (row nil) (reason nil))
        (when (and packed (or (not from-loose) (string= pname stored-name)))
          (setq packed (cdr packed)))
        (when from-loose (setq loose (cdr loose)))
        (if (or from-loose read-all (ngit--per-worktree-p name))
            (let* ((raw (ngit-read-ref repo name))
                   (target (and raw (string-prefix-p "ref: " raw) (substring raw 5)))
                   (hex (cond (target (ngit-resolve-ref repo target 1))
                              ((and raw (ngit-hex-p raw ngit-hash-hex)) (downcase raw)))))
              (cond ((and bad (member name bad)) (setq reason 'name))
                    ((and hex (not (string= hex ngit-hash-null)))
                     (setq row (list name hex target)))
                    ;; git says nothing about a symref to a broken ref.
                    (target (setq reason 'dangling))
                    (raw (setq reason 'broken))))
          (if (string= value ngit-hash-null)
              (setq reason 'broken)
            (setq row (list name (if lower value (downcase value)) nil))))
        (when (and reason broken)
          (setq row (funcall broken name reason)))
        (when row (push row out))))
    (nreverse out)))

(defun ngit-ref-warn-ignored (name reason)
  "Say, as git does, why the ref NAME is left out."
  (ngit-native-write-stderr
   (format "warning: ignoring %s %s\n"
           (if (eq reason 'name) "ref with broken name" "broken ref")
           (ngit-refname-text name))))

(defun ngit-ref-read-object (repo hex)
  "Read the object HEX that a ref names, or nil if REPO does not have it."
  (let ((bin (ngit-unhex hex)))
    (condition-case err
        (ngit-read-object repo bin)
      (error (when (ngit-object-exists-p repo bin)
               (signal (car err) (cdr err)))
             nil))))

(defun ngit-ref-check-all (repo format &optional status)
  "Die with FORMAT, given the name, at the first ref of REPO naming no object.
STATUS is the exit status, 128 by default.
Commands that drop unreachable objects call this first: with a broken ref
they cannot know what is reachable."
  (let ((fail (lambda (name reason)
                (unless (eq reason 'dangling)
                  (ngit--die-with (or status 128) format name)))))
    (dolist (ref (ngit-list-refs repo "refs/" fail))
      (unless (ngit-object-exists-p repo (ngit-unhex (nth 1 ref)))
        (ngit--die-with (or status 128) format (car ref))))))

;;;; Peeling

(defun ngit--packed-object-type (repo bin depth)
  "Type of the packed object BIN from entry headers alone, following deltas.
Nil when it is not packed or an entry is unusual; read the object then,
which also reports what is wrong with it.  A loose copy of a packed
object has the same type, so loose objects are not looked for first."
  (unless (> depth 500)
    (let ((hit (ngit--find-packed repo bin)) (offset nil) (type nil))
      (when hit (setq offset (ngit--pack-offset (car hit) (cdr hit))))
      (while offset
        (let ((n (ngit-native-read-head (aref (car hit) 0) offset 48))
              (at offset))
          (setq offset nil)
          (when (> n 0)
            (let* ((c (ngit-native-head-byte 0))
                   (kind (aref ngit--type-names (% (/ c 16) 8)))
                   (p 1))
              (while (and (>= c 128) (< p n))
                (setq c (ngit-native-head-byte p) p (1+ p)))
              (cond
               ((memq kind '(commit tree blob tag)) (setq type kind))
               ((and (eq kind 'ofs-delta) (< p n))
                (setq c (ngit-native-head-byte p) p (1+ p))
                (let ((rel (% c 128)))
                  (while (and (>= c 128) (< p n))
                    (setq c (ngit-native-head-byte p) p (1+ p)
                          rel (+ (* (1+ rel) 128) (% c 128))))
                  (when (and (> rel 0) (< rel at))
                    (setq offset (- at rel)))))
               ((and (eq kind 'ref-delta) (<= (+ p ngit-hash-raw) n))
                (let ((base (substring (ngit-native-head-bytes n) p (+ p ngit-hash-raw))))
                  (setq type (ngit--packed-object-type repo base (1+ depth))))))))))
      type)))

(defun ngit--object-type (repo hex)
  "The type of object HEX, reading only pack headers when it is packed."
  (let ((bin (ngit-unhex hex)))
    (or (ngit--packed-object-type repo bin 0)
        (car (ngit-read-object repo bin)))))

(defun ngit-peel (repo hex want &optional soft)
  "Peel HEX to type WANT, or to a non-tag when WANT is nil.
With SOFT, return nil if the object cannot be peeled to WANT."
  (let ((obj (ngit-read-object repo (ngit-unhex hex))))
    (cond
     ((and want (eq (car obj) want)) hex)
     ((eq (car obj) 'tag)
      (ngit-peel repo (ngit-header (ngit-parse-commit (cdr obj)) "object") want soft))
     ((null want) hex)
     ((and (eq want 'tree) (eq (car obj) 'commit))
      (ngit-header (ngit-parse-commit (cdr obj)) "tree"))
     (soft nil)
     (t (error "fatal: object %s is a %s, not a %s" hex (car obj) want)))))

(autoload 'ngit-shallow-p "ngit-shallow")

(defun ngit-commit-parents (repo hex)
  (unless (ngit-shallow-p repo hex)
    (ngit-header-all (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex hex))))
                     "parent")))

(defun ngit-tree-lookup-entry (repo tree-hex path)
  "Return (HEX . MODE) for PATH inside TREE-HEX, or nil."
  (let ((result (cons tree-hex #o40000))
        (parts (unless (string= path "") (split-string path "/"))))
    (while (and result parts)
      (let ((part (pop parts)))
        (setq result
              (when (= (cdr result) #o40000)
                (if (and (string= part "") (null parts))
                    result
                  (let* ((object (ngit-read-object repo (ngit-unhex (car result))))
                         (entry (and (eq (car object) 'tree)
                                     (assoc part (mapcar (lambda (e) (cons (nth 1 e) e))
                                                         (ngit-parse-tree (cdr object)))))))
                    (when entry
                      (cons (ngit-hex (nth 3 entry)) (string-to-number (nth 1 entry) 8)))))))))
    result))

(defun ngit-tree-lookup (repo tree-hex path)
  "Return the hex name of PATH inside tree TREE-HEX, or nil."
  (car (ngit-tree-lookup-entry repo tree-hex path)))

;;;; Revision parsing

(declare-function ngit-config-get "ngit-config" (repo key))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--upstream "ngit-status" (repo branch &optional first-merge))

(defun ngit-rev-nth-prior (repo n)
  "The branch (or object name) checked out N switches ago, or nil.
interpret_nth_prior_checkout: the Nth \"checkout: moving from X to Y\"
in HEAD's reflog, newest first, gives X."
  (let ((file (expand-file-name "logs/HEAD" (ngit-repo-gitdir repo)))
        (needle "\tcheckout: moving from ") (answer nil))
    (when (and (> n 0) (file-exists-p file))
      (let ((lines (reverse (split-string (ngit--read-file file) "\n" t))))
        (while (and lines (not answer))
          (let* ((line (car lines))
                 (begin (string-search needle line))
                 (from (and begin (+ begin (length needle))))
                 (to (and from (string-search " to " line from))))
            (when (and to (= (setq n (1- n)) 0))
              (setq answer (substring line from to))))
          (setq lines (cdr lines)))))
    answer))

(defun ngit-rev--branch-name (repo branch)
  "BRANCH, or the current branch when it is empty or HEAD (branch_get)."
  (if (not (member branch '("" "HEAD"))) branch
    (let ((head (ngit-read-ref repo "HEAD")))
      (unless (and head (string-prefix-p "ref: refs/heads/" head))
        (ngit--die "fatal: HEAD does not point to a branch"))
      (substring head 16))))

(defun ngit-rev--apply-refspecs (specs ref)
  "The destination the first of refspecs SPECS maps REF to, or nil.
Refspecs without a destination and negative ones are skipped
(apply_refspecs)."
  (let ((found nil))
    (dolist (spec specs)
      (when (and (not found) (stringp spec) (not (string-prefix-p "^" spec)))
        (let* ((spec (string-remove-prefix "+" spec))
               (colon (string-search ":" spec))
               (src (if colon (substring spec 0 colon) spec))
               (dst (and colon (substring spec (1+ colon))))
               (star (string-search "*" src)))
          (cond
           ((member dst '(nil "")))
           ((null star) (when (string= src ref) (setq found dst)))
           (t (let ((pre (substring src 0 star)) (suf (substring src (1+ star))))
                (when (and (string-prefix-p pre ref) (string-suffix-p suf ref)
                           (>= (length ref) (+ (length pre) (length suf))))
                  (let ((mid (substring ref (length pre) (- (length ref) (length suf))))
                        (dstar (string-search "*" dst)))
                    (setq found (if dstar
                                    (concat (substring dst 0 dstar) mid (substring dst (1+ dstar)))
                                  dst))))))))))
    found))

(defun ngit-rev-push-ref (repo branch &optional selected-remote first-merge)
  "The ref BRANCH@{push} names, or die as git does (branch_get_push_1).
When SELECTED-REMOTE is non-nil, use it for ref-filter's remote fallback;
FIRST-MERGE selects the first branch.merge value for remote.c's
remote_ref_for_branch() behavior in ref-filter.
The push remote is branch.B.pushRemote, remote.pushDefault,
branch.B.remote or origin; remote.R.push, remote.R.mirror and
push.default choose the destination, which must map to a
remote-tracking ref through remote.R.fetch."
  (setq branch (ngit-rev--branch-name repo branch))
  (require 'ngit-config)
  (let* ((get (lambda (key) (let ((v (ngit-config-get repo key))) (and (stringp v) v))))
         (refname (concat "refs/heads/" branch))
         (remote (or selected-remote
                     (funcall get (concat "branch." branch ".pushremote"))
                     (funcall get "remote.pushdefault")
                     (funcall get (concat "branch." branch ".remote"))
                     "origin"))
         (tracking
          (lambda (dst)
            (or (ngit-rev--apply-refspecs
                 (ngit-config-get-all repo (concat "remote." remote ".fetch")) dst)
                (ngit--die "fatal: push destination '%s' on remote '%s' has no local tracking branch"
                           dst remote))))
         (push (ngit-config-get-all repo (concat "remote." remote ".push"))))
    (cond
     (push
      (funcall tracking
               (or (ngit-rev--apply-refspecs push refname)
                   (ngit--die "fatal: push refspecs for '%s' do not include '%s'"
                              remote branch))))
     ((ngit-config-bool repo (concat "remote." remote ".mirror") nil)
      (funcall tracking refname))
     (t
      (pcase (downcase (or (funcall get "push.default") "simple"))
        ("nothing" (ngit--die "fatal: push has no destination (push.default is 'nothing')"))
        ((or "matching" "current") (funcall tracking refname))
        ((or "upstream" "tracking") (ngit-rev-upstream-ref repo branch first-merge))
        (_ (let ((up (ngit-rev-upstream-ref repo branch first-merge))
                 (cur (funcall tracking refname)))
             (unless (string= up cur)
               (ngit--die "fatal: cannot resolve 'simple' push to a single destination"))
             cur)))))))

(defun ngit-rev-upstream-ref (repo branch &optional _first-merge)
  "The upstream ref of BRANCH for BRANCH@{upstream}, or die as git does.
An empty BRANCH or HEAD is the current branch (branch_get_upstream).
Use remote.c's first branch.merge value when several are configured."
  (setq branch (ngit-rev--branch-name repo branch))
  (require 'ngit-config)
  (let ((remote (ngit-config-get repo (concat "branch." branch ".remote")))
        (merge (car (ngit-config-get-all repo (concat "branch." branch ".merge")))))
    (unless (and (stringp remote) (stringp merge))
      (if (ngit-resolve-ref repo (concat "refs/heads/" branch))
          (ngit--die "fatal: no upstream configured for branch '%s'" branch)
        (ngit--die "fatal: no such branch: '%s'" branch)))
    (require 'ngit-status)
    (or (ngit--upstream repo branch)
        (ngit--die "fatal: upstream branch '%s' not stored as a remote-tracking branch"
                   merge))))

(defun ngit-rev-interpret-branch (repo name)
  "Expand @{-N}, X@{upstream} and X@{push} in NAME (interpret_branch_name).
Return (REFNAME . t) for an upstream or push ref, (NAME2 . nil) for a name to
resolve as usual, or nil when NAME has no such mark or is unknown.  A
branch without a usable upstream dies with git's message."
  (when (string-search "@{" name)
    (let ((case-fold-search nil) (rest name) (ok t))
      (when (string-match "\\`@{-\\([0-9]+\\)}" rest)
        (let ((end (match-end 0))
              (prior (ngit-rev-nth-prior repo (string-to-number (match-string 1 rest)))))
          (if prior (setq rest (concat prior (substring rest end)))
            (setq ok nil))))
      (cond
       ((not ok) nil)
       ((let ((case-fold-search t))
          (string-match "\\`\\(.*\\)@{\\(u\\|upstream\\)}\\'" rest))
        (let ((branch (match-string 1 rest)))
          (unless (string-search "@{" branch)
            (cons (ngit-rev-upstream-ref repo branch) t))))
       ((let ((case-fold-search t))
          (string-match "\\`\\(.*\\)@{push}\\'" rest))
        (let ((branch (match-string 1 rest)))
          (unless (string-search "@{" branch)
            (cons (ngit-rev-push-ref repo branch) t))))
       ((not (string-search "@{" rest)) (cons rest nil))))))

(defun ngit-rev--log-file (repo ref)
  "The reflog file of full REF."
  (expand-file-name (concat "logs/" ref)
                    (if (or (not (string-prefix-p "refs/" ref))
                            (string-prefix-p "refs/bisect/" ref)
                            (string-prefix-p "refs/worktree/" ref))
                        (ngit-repo-gitdir repo)
                      (ngit-repo-commondir repo))))

(declare-function ngit--parse-approxidate "ngit-date" (s &optional careful))
(declare-function ngit--date-now "ngit-log" ())
(declare-function ngit-local-offset "ngit-log" (stamp))
(declare-function ngit--days-from-civil "ngit-log" (y m d))
(declare-function ngit-show-date "ngit-log" (stamp tz mode))

(defun ngit-rev--approxidate (spec)
  "Return the time SPEC names, or nil if it names no date."
  (require 'ngit-log)
  (require 'ngit-date)
  (ngit--parse-approxidate spec t))

(declare-function ngit-rev--reflog-at "ngit-rev-reflog" (repo base n at))

(defun ngit-rev-reflog-at (repo base n &optional at)
  (require 'ngit-rev-reflog)
  (ngit-rev--reflog-at repo base n at))

(defun ngit--resolve-base (repo name)
  (cond
   ((equal name "HEAD") (ngit-rev-head-oid repo))
   ((equal name "@") (ngit-rev-head-oid repo "@"))
   ;; X@{n} or X@{date}: the last @{ that is not @{-N}, u, upstream or push.
   ((and (string-search "@{" name)
         (string-match "\\`\\(.*\\)@{\\([^{}]*\\)}\\'" name)
         (let ((spec (match-string 2 name)) (case-fold-search t))
           (not (or (string-prefix-p "-" spec)
                    (string-match-p "\\`\\(u\\|upstream\\|push\\)\\'" spec)))))
    (let* ((base (match-string 1 name)) (spec (match-string 2 name))
           (digits (string-match-p "\\`[0-9]+\\'" spec))
           (number (and digits (string-to-number spec))))
      (cond ((and digits (< number 100000000)) (ngit-rev-reflog-at repo base number))
            (digits (ngit-rev-reflog-at repo base nil number))
            (t (let ((at (ngit-rev--approxidate spec)))
                 (and at (ngit-rev-reflog-at repo base nil at)))))))
   ((ngit-hex-p name ngit-hash-hex)
    (when (ngit-rev--alternative-p repo (cdr ngit--ref-rules) name)
      (ngit-rev--hex-ref-warning repo name))
    (downcase name))
   (t (or (cdr (ngit-dwim-ref repo name (unless ngit-rev-quietly 'warn)))
          (and (ngit-hex-p name) (>= (length name) 4)
               (let ((hits (ngit-find-prefix repo name)))
                 (cond ((null hits) nil)
                       ((cdr hits) (error "error: short object ID %s is ambiguous" name))
                       (t (car hits)))))))))

(defun ngit-rev-specific-error (err)
  "The message of ERR from `ngit-rev-parse' when git reports it as is.
git names a missing path in TREE:PATH itself instead of calling the
argument unknown.  The quotes are restored from `format-message'."
  (let ((msg (and (stringp (cadr err)) (cadr err))))
    (when (and msg (string-prefix-p "fatal: path " msg))
      (replace-regexp-in-string (string ?\[ #x2018 #x2019 ?\]) "'" msg))))

(defvar ngit-rev-only-to-die nil
  "Non-nil as GET_OID_ONLY_TO_DIE: :/TEXT is then no commit search.")

(defvar ngit-rev-diagnose-prefix nil
  "Whether misspelling diagnostics should suggest invocation-relative paths.")

(declare-function ngit-rev--diagnose-name "ngit-rev-diagnostics" (repo arg err))

(defun ngit-rev-misspelt-error (repo arg &optional err)
  "Return Git's diagnostic for ARG after its revision lookup failed."
  (require 'ngit-rev-diagnostics)
  (ngit-rev--diagnose-name repo arg err))

(defun ngit-rev-parent-shorthand (repo arg)
  "Expand ARG as rev-parse's try_parent_shorthands, or return nil.
X^! is X and ^P for each parent, X^@ is X's parents, and X^-N (N
defaulting to 1) is X and ^ its Nth parent.  The value is (t . ENTRIES),
ENTRIES being (HEX . EXCLUDED) in output order (none for a root X^@).
nil means ARG is not one of these
forms, X is not a commit, or X has no Nth parent: then ARG is an
ordinary (and here unknown) revision name."
  (when (string-match "\\`\\(.+?\\)\\^\\(!\\|@\\|-\\([0-9]*\\)\\)\\'" arg)
    (let* ((base (match-string 1 arg)) (kind (aref (match-string 2 arg) 0))
           (digits (match-string 3 arg))
           (n (cond ((/= kind ?-) 0)
                    ((string= digits "") 1)
                    (t (string-to-number digits))))
           (hex (and (or (/= kind ?-) (> n 0))
                     (condition-case err
                         (ngit-peel repo (ngit-rev-parse repo base) 'commit)
                       (ngit-fatal (signal (car err) (cdr err)))
                       (error nil))))
           (parents (and hex (ngit-commit-parents repo hex))))
      (when (and hex (<= n (length parents)))
        (cons t (append (and (/= kind ?@) (list (cons hex nil)))
                        (cond ((= kind ?!) (mapcar (lambda (p) (cons p t)) parents))
                              ((= kind ?@) (mapcar (lambda (p) (cons p nil)) parents))
                              (t (list (cons (nth (1- n) parents) t))))))))))

(declare-function ngit-commit "ngit-log" (hex))
(declare-function ngit-merge-bases "ngit-log" (repo one twos))

(defun ngit-rev-range (repo arg)
  "Expand ARG as rev-parse's try_difference, or return nil.
A..B is B and ^A; A...B is B, A and ^ each merge base.  An empty side
is HEAD, but \"..\" alone is a path.  The value is (ENTRIES . ERRORS):
ENTRIES are (HEX EXCLUDED NAME) in output order, NAME being nil for a
merge base.  Non-nil ERRORS mean a side of A...B is not a commit:
git has printed both sides, reports each \"error: ...\" string (a
missing object, `missing', silently), and then reads ARG as an
ordinary name.  nil means ARG is no range or a side is unknown."
  (let ((dots (string-search ".." arg)))
    (when (and dots (not (string= arg "..")))
      (let* ((symmetric (and (< (+ dots 2) (length arg)) (= (aref arg (+ dots 2)) ?.)))
             (start (substring arg 0 dots))
             (end (substring arg (+ dots (if symmetric 3 2))))
             (start (if (string= start "") "HEAD" start))
             (end (if (string= end "") "HEAD" end))
             ;; A side's upstream error (X@{u}) dies, even under -q.
             (a (condition-case err (ngit-rev-parse repo start)
                  (ngit-fatal (signal (car err) (cdr err))) (error nil)))
             (b (and a (condition-case err (ngit-rev-parse repo end)
                         (ngit-fatal (signal (car err) (cdr err))) (error nil)))))
        (when b
          (if (not symmetric)
              (list (list (list b nil end) (list a t start)))
            (let* ((sides (list (list b nil end) (list a nil start)))
                   (errors nil)
                   (commits
                    (mapcar (lambda (hex)
                              ;; A missing object fails silently.
                              (if (not (ngit-object-exists-p repo (ngit-unhex hex)))
                                  (progn (push 'missing errors) nil)
                                (let* ((peeled (ngit-peel repo hex nil))
                                       (type (ngit--object-type repo peeled)))
                                  (if (eq type 'commit) peeled
                                    (push (format "error: object %s is a %s, not a commit"
                                                  peeled type)
                                          errors)
                                    nil))))
                            (list a b))))
              (if errors
                  (cons sides (nreverse errors))
                (require 'ngit-log)
                (list (append sides
                              (mapcar (lambda (base) (list (aref base 0) t nil))
                                      (ngit-merge-bases repo (ngit-commit (car commits))
                                                        (list (ngit-commit (cadr commits)))))))))))))))

(defun ngit-rev--colon (rev)
  "The index of the colon in REV's TREE:PATH, or nil.
A colon inside {...}, as in a date, does not count."
  (let ((i 0) (depth 0) (n (length rev)) (found nil))
    (while (and (< i n) (not found))
      (let ((c (aref rev i)))
        (cond ((= c ?{) (setq depth (1+ depth)))
              ((and (> depth 0) (= c ?})) (setq depth (1- depth)))
              ((and (= depth 0) (= c ?:)) (setq found i))))
      (setq i (1+ i)))
    found))

(defun ngit-rev--onion-end (spec pos)
  "The end of the ^{...} group at POS in SPEC as get_oid_1 reads it, or nil.
git parses suffixes from the right: a trailing `}' closes the last `^{',
trailing digits after `~' or `^' are a count, and the rest is the base."
  (let ((end (length spec)) (result nil) (done nil))
    (while (and (not done) (> end pos))
      (cond
       ((= (aref spec (1- end)) ?})
        (let ((k (- end 2)))
          (while (and (> k 0) (not (and (= (aref spec k) ?{) (= (aref spec (1- k)) ?^))))
            (setq k (1- k)))
          (cond ((<= k 0) (setq done t))
                ((= (1- k) pos) (setq result end done t))
                (t (setq end (1- k))))))
       (t
        (let ((k end))
          (while (and (> k 0) (<= ?0 (aref spec (1- k)) ?9)) (setq k (1- k)))
          (if (and (> k 0) (memq (aref spec (1- k)) '(?~ ?^)))
              (setq end (1- k))
            (setq done t))))))
    result))

(declare-function ngit-rev-oneline "ngit-rev-oneline" (repo pattern starts))
(declare-function ngit-rev-oneline-all "ngit-rev-oneline" (repo pattern))

(declare-function ngit-rev-index "ngit-rev-index" (repo rev))
(declare-function ngit-rev-resolve-relative-path "ngit-rev-index" (repo path))
(declare-function ngit-rev-diagnose-tree-path "ngit-rev-index" (repo tree path spec))

(defvar ngit-rev-record-path nil
  "Whether revision lookup records object path and mode.")

(defvar ngit-rev-path-context nil
  "A recorded revision path and mode, as (PATH . MODE).")

(define-error 'ngit-rev-unknown-name "Unknown revision")

(defun ngit-rev--unknown-name (rev &optional tree)
  "Signal an unknown revision REV, or diagnose invalid TREE."
  (when (and tree ngit-rev-only-to-die)
    (ngit--die "fatal: invalid object name '%s'." tree))
  (signal 'ngit-rev-unknown-name
          (list (format "fatal: ambiguous argument '%s': unknown revision or path not in the working tree." rev))))

(declare-function ngit-rev--name-failed "ngit-rev-diagnostics" (err))
(declare-function ngit-rev--read-failed "ngit-rev-diagnostics" (err))
(declare-function ngit-rev--type-error "ngit-rev-diagnostics" (hex actual want))
(declare-function ngit-rev--onion-error "ngit-rev-diagnostics" (name actual want))

(defun ngit-rev-try (repo rev)
  "Resolve REV, returning nil for an ordinary lookup miss."
  (condition-case err
      (ngit-rev-parse repo rev)
    (ngit-fatal (signal (car err) (cdr err)))
    (ngit-rev-unknown-name nil)
    (error
     (require 'ngit-rev-diagnostics)
     (ngit-rev--name-failed err))))

(defun ngit-rev-read (repo hex)
  "Read HEX, returning nil when the object is missing."
  (condition-case err
      (ngit-read-object repo (ngit-unhex hex))
    (error
     (require 'ngit-rev-diagnostics)
     (ngit-rev--read-failed err))))

(defun ngit-rev-lookup-commit (repo hex &optional quiet)
  "Look up HEX as a commit, following tags as in lookup_commit_reference."
  (let* ((obj (ngit-rev-read repo hex))
         (type (car obj)))
    (cond ((eq type 'commit) hex)
          ((eq type 'tag)
           (let ((target (ngit-header (ngit-parse-commit (cdr obj)) "object")))
             (and target (ngit-rev-lookup-commit repo target quiet))))
          ((and type (not quiet))
           (require 'ngit-rev-diagnostics)
           (ngit-rev--type-error hex type 'commit)
           nil))))

(defun ngit-rev-lookup-tree (repo hex)
  "Look up HEX as a tree, following commits and tags."
  (let ((obj (ngit-rev-read repo hex)))
    (pcase (car obj)
      ('tree hex)
      ('commit (ngit-header (ngit-parse-commit (cdr obj)) "tree"))
      ('tag (let ((target (ngit-header (ngit-parse-commit (cdr obj)) "object")))
              (and target (ngit-rev-lookup-tree repo target)))))))

(defun ngit-rev--peel-onion (repo hex want name)
  "Dereference HEX to WANT for a type suffix in NAME."
  (let* ((obj (ngit-rev-read repo hex))
         (type (car obj)))
    (cond ((null type) nil)
          ((or (eq want 'object) (eq type want)) hex)
          ((eq type 'tag)
           (let ((target (ngit-header (ngit-parse-commit (cdr obj)) "object")))
             (and target (ngit-rev--peel-onion repo target want name))))
          ((null want) hex)
          ((eq type 'commit)
           (let ((tree (ngit-header (ngit-parse-commit (cdr obj)) "tree")))
             (and tree (ngit-rev--peel-onion repo tree want name))))
          (t
           (require 'ngit-rev-diagnostics)
           (ngit-rev--onion-error name type want)
           nil))))

(defun ngit-rev-parse (repo rev)
  "Return the hex object name for revision REV, or signal an error."
  (if (not (string-prefix-p ":" rev))
      (ngit-rev--parse repo rev)
    (if (and (not ngit-rev-only-to-die) (> (length rev) 2) (= (aref rev 1) ?/))
        ;; :/TEXT uses the whole rest as a commit message pattern.
        (progn
          (require 'ngit-rev-oneline)
          (or (ngit-rev-oneline-all repo (substring rev 2))
              (ngit-rev--unknown-name rev)))
      (require 'ngit-rev-index)
      (ngit-rev-index repo rev))))

(defun ngit-rev--parse (repo rev)
  "Return the hex object name for revision REV (not :/TEXT), or signal."
  (let* ((colon (ngit-rev--colon rev))
         (path (and colon (substring rev (1+ colon))))
         (spec (if colon (substring rev 0 colon) rev))
         (base-end (or (string-match "[~^]" spec) (length spec)))
         (hex (ngit--resolve-base repo (substring spec 0 base-end)))
         (pos base-end))
    (unless hex
      (ngit-rev--unknown-name rev (and colon spec)))
    (while (< pos (length spec))
      (cond
       ((and (string-prefix-p "^{/" (substring spec pos))
             (ngit-rev--onion-end spec pos))
        ;; REV^{/TEXT}: the youngest commit from REV whose message
        ;; matches TEXT; REV^{/} is REV's commit.
        (let* ((end (ngit-rev--onion-end spec pos))
               (pattern (substring spec (+ pos 3) (1- end))))
          (setq hex (or (ngit-rev--peel-onion repo hex 'commit (substring spec 0 end))
                        (ngit-rev--unknown-name rev (and colon spec)))
                pos end)
          (unless (string= pattern "")
            (require 'ngit-rev-oneline)
            (require 'ngit-log)
            (setq hex (or (ngit-rev-oneline repo pattern (list (ngit-commit hex)))
                          (ngit-rev--unknown-name rev (and colon spec)))))))
       ((and (string-match "\\^{\\([a-z]*\\)}" spec pos)
             (= (match-beginning 0) pos))
        (let ((type (match-string 1 spec)))
          (setq pos (match-end 0))
          (unless (member type '("" "commit" "tag" "tree" "blob" "object"))
            (ngit-rev--unknown-name rev (and colon spec)))
          (setq hex (or (ngit-rev--peel-onion
                         repo hex (unless (string= type "") (intern type))
                         (substring spec 0 pos))
                        (ngit-rev--unknown-name rev (and colon spec))))))
       ((string-match "\\([~^]\\)\\([0-9]*\\)" spec pos)
        (let* ((op (match-string 1 spec))
               (digits (match-string 2 spec))
               (n (if (string= digits "") 1 (string-to-number digits))))
          (unless (= (match-beginning 0) pos)
            (ngit-rev--unknown-name rev (and colon spec)))
          (setq pos (match-end 0))
          (setq hex (or (ngit-rev-lookup-commit repo hex)
                        (ngit-rev--unknown-name rev (and colon spec))))
          (if (string= op "~")
              (dotimes (_ n)
                (setq hex (or (car (ngit-commit-parents repo hex))
                              (ngit-rev--unknown-name rev (and colon spec)))))
            (unless (= n 0)
              (setq hex (or (nth (1- n) (ngit-commit-parents repo hex))
                            (ngit-rev--unknown-name rev (and colon spec))))))))
       (t (ngit-rev--unknown-name rev (and colon spec)))))
    (when path
      (when (or (string-prefix-p "./" path) (string-prefix-p "../" path))
        (require 'ngit-rev-index)
        (setq path (ngit-rev-resolve-relative-path repo path)))
      (let* ((tree (condition-case err (ngit-peel repo hex 'tree t)
                     (error
                      (unless (equal (cadr err) (format "fatal: Not a valid object name %s" hex))
                        (signal (car err) (cdr err))))))
             (raw (encode-coding-string path 'utf-8))
             (entry (and tree (ngit-tree-lookup-entry repo tree raw))))
        (unless entry
          (when ngit-rev-only-to-die
            (require 'ngit-rev-index)
            (ngit-rev-diagnose-tree-path repo tree path spec))
          (ngit-rev--unknown-name rev))
        (when ngit-rev-record-path
          (setq ngit-rev-path-context (cons raw (cdr entry))))
        (setq hex (car entry))))
    hex))

(provide 'ngit-rev)

;;; ngit-rev.el ends here
