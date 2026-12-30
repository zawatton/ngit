;;; ngit-tag.el --- the tag command -*- lexical-binding: t; -*-

;;; Commentary:

;; Tag listing follows ref-filter.c: reachability peels to commits,
;; points-at checks every object in a tag chain, and dates belong to the
;; referenced object itself.  Writes reuse the branch ref transactions
;; without creating reflogs under refs/tags.

;;; Code:

(require 'ngit-branch)
(require 'ngit-commit)
(defvar ngit--force-reflog)

;;;; Listing

(defun ngit--tag-object (repo item)
  "Read and cache ITEM's object and parsed headers."
  (unless (aref item 2)
    (let ((obj (ngit-read-object repo (ngit-unhex (aref item 1)))))
      (aset item 2 (car obj))
      (when (memq (car obj) '(tag commit))
        (aset item 3 (ngit-parse-commit (cdr obj))))))
  (aref item 3))

(defun ngit--tag-points-at (repo hex points)
  "Whether HEX or any object in its tag chain occurs in POINTS."
  (catch 'found
    (while hex
      (when (member hex points) (throw 'found t))
      (let ((obj (ngit-read-object repo (ngit-unhex hex))))
        (setq hex (and (eq (car obj) 'tag)
                       (ngit-header (ngit-parse-commit (cdr obj)) "object")))))
    nil))

(defconst ngit--tag-version-results
  [2 2 2 2 3 2 2 2 2
   2 -1 -1 1 3 3 1 3 3
   2 2 2 2 2 2 2 2 2
   2 1 1 -1 2 2 -1 2 2]
  "Git versioncmp result table: 2 compares bytes, 3 compares digit lengths.")

(defun ngit--tag-version-key (name)
  "Cache numeric runs as [START END LEADING-ZERO-END] for NAME."
  (let ((prefixes (split-string name "[0-9]+")) (pos 0) (runs nil))
    (dolist (number (split-string name "[^0-9]+" t))
      (setq pos (+ pos (length (pop prefixes))))
      (let* ((len (length number))
             (zeros (and (= (aref number 0) ?0)
                         (compare-strings number nil nil (make-string len ?0) nil nil))))
        (push (vector pos (+ pos len)
                      (and zeros (+ pos (if (eq zeros t) len (1- (abs zeros)))))) runs)
        (setq pos (+ pos len))))
    (vector name (nreverse runs))))

(defun ngit--tag-version-cmp (a b)
  "Git's versioncmp state machine, skipping the common prefix natively."
  (let* ((x (aref a 0)) (y (aref b 0))
         (common (compare-strings x nil nil y nil nil)))
    (if (eq common t) 0
      (let* ((pos (1- (abs common)))
             (cx (if (< pos (length x)) (aref x pos) 0))
             (cy (if (< pos (length y)) (aref y pos) 0))
             (dx (if (= cx ?0) 2 (if (and (> cx ?0) (<= cx ?9)) 1 0)))
             (dy (if (= cy ?0) 2 (if (and (> cy ?0) (<= cy ?9)) 1 0)))
             (run (seq-find (lambda (r) (and (< (aref r 0) pos) (<= pos (aref r 1))))
                            (aref a 1)))
             (state (if (null run) 0
                      (if (null (aref run 2)) 3
                        (if (<= pos (aref run 2)) 9 6))))
             (result (aref ngit--tag-version-results (+ (* (+ state dx) 3) dy))))
        (cond
         ((= result 2) (- cx cy))
         ((= result 3)
          (let ((rx (seq-find (lambda (r) (and (<= (aref r 0) pos) (< pos (aref r 1)))) (aref a 1)))
                (ry (seq-find (lambda (r) (and (<= (aref r 0) pos) (< pos (aref r 1)))) (aref b 1))))
            (if (= (aref rx 1) (aref ry 1)) (- cx cy)
              (- (aref rx 1) (aref ry 1)))))
         (t result))))))

(defun ngit--tag-version-suffixes (repo)
  "Return configured `versionsort.suffix' values, including its legacy alias.
The deprecated `versionsort.prereleasesuffix' values are used only when no
modern suffix is configured, matching Git's versioncmp.c configuration."
  (let ((suffixes (ngit-config-get-all repo "versionsort.suffix"))
        (legacy (ngit-config-get-all repo "versionsort.prereleasesuffix")))
    (when (and suffixes legacy
               (not (equal (cons suffixes legacy) ngit--tag-version-warning-state)))
      (setq ngit--tag-version-warning-state (cons suffixes legacy))
      (ngit-native-write-stderr
       "warning: ignoring versionsort.prereleasesuffix because versionsort.suffix is set\n"))
    (if suffixes suffixes legacy)))

(defvar ngit--tag-version-warning-state nil
  "Last modern and legacy suffix pair diagnosed by versioncmp sorting.")

(defun ngit--tag-version-suffix-match (name off suffixes)
  "Find the preferred configured suffix in NAME around differing byte OFF.
This follows the bounded backwards scan in `swap_prereleases' (versioncmp.c)."
  (let ((best-start nil) (best-length -1) (best-index -1) (index 0))
    (dolist (suffix suffixes)
      (let ((len (length suffix)))
        (when (>= len 0)
          (let ((start (max 0 (- off len)))
                (limit (if (> len best-length) best-start
                         (and best-start (1- best-start)))))
            (setq limit (or limit off))
            (while (and (<= start limit)
                        (or (> (+ start len) (length name))
                            (not (string= suffix (substring name start (+ start len))))))
              (setq start (1+ start)))
            (when (and (<= start limit) (<= (+ start len) (length name)))
              (setq best-start start best-length len best-index index)))))
      (setq index (1+ index)))
    (and best-start (cons best-index best-start))))

(defun ngit--tag-version-cmp-repo (repo a b)
  "Compare version keys A and B using REPO's versionsort suffix config."
  (let* ((x (aref a 0)) (y (aref b 0))
         (common (compare-strings x nil nil y nil nil)))
    (if (eq common t) 0
      (let* ((off (1- (abs common)))
             (suffixes (ngit--tag-version-suffixes repo))
             (mx (ngit--tag-version-suffix-match x off suffixes))
             (my (ngit--tag-version-suffix-match y off suffixes)))
        (cond ((and (null mx) (null my)) (ngit--tag-version-cmp a b))
              ((null mx) 1) ((null my) -1)
              ((< (car mx) (car my)) -1) ((> (car mx) (car my)) 1)
              (t (ngit--tag-version-cmp a b)))))))

(defun ngit--tag-sort (repo items keys icase)
  "Sort ITEMS by KEYS, last key primary.
Keys outside the tag command's own few are sorted as for-each-ref sorts."
  (if (seq-every-p (lambda (k) (member (string-remove-prefix "-" k)
                                       '("refname" "version:refname" "v:refname"
                                         "creatordate" "taggerdate")))
                   keys)
      (ngit--tag-sort-own repo items keys icase)
    (require 'ngit-for-each-ref)
    (mapc #'ngit-for-each-ref--validate-sort keys)
    (mapcar #'caddr (ngit-for-each-ref--sort
                     repo (mapcar (lambda (it) (list (concat "refs/tags/" (aref it 0)) (aref it 1) it)) items)
                     (cons "refname" keys) icase))))

(defun ngit--tag-sort-own (repo items keys icase)
  "Sort ITEMS by KEYS, last key primary; cache values before sorting."
  (let ((specs nil))
    (dolist (key keys)
      (let* ((desc (string-prefix-p "-" key))
             (name (if desc (substring key 1) key)))
        (push (cons name desc) specs)))
    (dolist (it items)
      (let ((values nil))
        (dolist (spec specs)
          (let ((key (car spec)))
            (push
             (cond
              ((member key '("version:refname" "v:refname"))
               (ngit--tag-version-key (concat "refs/tags/" (aref it 0))))
              ((member key '("creatordate" "taggerdate"))
                 (let* ((parsed (ngit--tag-object repo it))
                        (header (cond ((eq (aref it 2) 'tag) "tagger")
                                      ((and (eq (aref it 2) 'commit)
                                            (string= key "creatordate")) "committer")))
                        (ident (and header (ngit-header parsed header))))
                   (if ident (ngit--ident-date ident) 0)))
              (t (aref it 4)))
             values)))
        (aset it 5 (nreverse values))))
    (sort items
          (lambda (a b)
            (let ((va (aref a 5)) (vb (aref b 5)) (ks specs)
                  (decided nil) (result nil))
              (while (and ks (not decided))
                (let ((x (pop va)) (y (pop vb)) (spec (pop ks)))
                  (unless (equal x y)
                    (setq decided t
                          result (if (member (car spec) '("version:refname" "v:refname"))
                                     (if (cdr spec) (> (ngit--tag-version-cmp-repo repo x y) 0)
                                       (< (ngit--tag-version-cmp-repo repo x y) 0))
                                   (if (cdr spec)
                                       (if (stringp x) (string< y x) (< y x))
                                     (if (stringp x) (string< x y) (< x y))))))))
              (if decided result
                (string< (if icase (aref a 4) (aref a 0))
                         (if icase (aref b 4) (aref b 0)))))))))

(defun ngit--tag-list (repo patterns lines keys icase filters &optional format column color omit-empty)
  (let ((items nil)
        (ngit--ref-color (if (eq color 'default) (equal (ngit-config-get repo "color.ui") "always") color)))
    (when format (ngit--ref-format-validate format))
    (setq ngit--rv-repo repo)
    (setq patterns (mapcar (lambda (p) (encode-coding-string p 'utf-8)) patterns))
    (when icase (setq patterns (mapcar #'downcase patterns)))
    (let ((with (plist-get filters :contains)) (without (plist-get filters :no-contains))
          (merged (plist-get filters :merged)) (unmerged (plist-get filters :no-merged))
          (points (plist-get filters :points-at)))
      (dolist (ref (ngit-list-refs repo "refs/tags/"
                                   (lambda (name reason)
                                     (unless (eq reason 'dangling)
                                       (ngit-ref-warn-ignored name reason))
                                     nil)))
        (let* ((name (substring (car ref) 10)) (hex (nth 1 ref))
               (folded (if icase (downcase name) name)))
          (when (and (or (null patterns)
                         (seq-find (lambda (p) (ngit-wildmatch p folded)) patterns))
                     (or (null points) (ngit--tag-points-at repo hex points))
                     (or (not (or with without merged unmerged))
                         (let ((c (ngit--commit-of repo hex)))
                           (and c
                                (or (null with) (seq-find (lambda (w) (ngit--in-merge-bases repo w c)) with))
                                (or (null without) (not (seq-find (lambda (w) (ngit--in-merge-bases repo w c)) without)))
                                (or (null merged) (seq-find (lambda (m) (ngit--in-merge-bases repo c m)) merged))
                                (or (null unmerged) (not (seq-find (lambda (m) (ngit--in-merge-bases repo c m)) unmerged)))))))
            ;; NAME HEX TYPE PARSED SORT-NAME SORT-VALUES.
            (push (vector name hex nil nil folded nil) items)))))
    (setq items (ngit--tag-sort repo items
                                (or keys (ngit-config-get-all repo "tag.sort")
                                    '("refname")) icase))
    (if (or format (and (null lines) (ngit--column-options repo "tag" column)))
        (let ((output (mapcar (lambda (it) (if format (ngit--ref-format repo (concat "refs/tags/" (aref it 0)) (aref it 1) format) (ngit-refname-text (aref it 0)))) items))
              (options (and (null lines) (ngit--column-options repo "tag" column))))
          (when omit-empty
            ;; ref-filter.c's filter_and_format_one() checks output.len before
            ;; appending the record newline; filter before the column printer too.
            (setq output (seq-remove (lambda (line) (string= line "")) output)))
          (if (and options (or output (not omit-empty)))
              (ngit--print-columns output options 2)
            (dolist (line output)
              (ngit--emit line "\n"))))
    (dolist (it items)
      (if (or (null lines) (= lines 0))
          (ngit--emit (ngit-refname-text (aref it 0)) "\n")
        (let* ((parsed (ngit--tag-object repo it))
               (msg (or (plist-get parsed :message) ""))
               (start 0) (limit (length msg)) (parts nil) (count 0))
          ;; contents:lines excludes signatures, including when listing
          ;; tags created by another implementation with signing enabled.
          (dolist (marker '("-----BEGIN PGP SIGNATURE-----"
                             "-----BEGIN SIGNED MESSAGE-----"
                             "-----BEGIN SSH SIGNATURE-----"))
            (let ((pos (if (string-prefix-p marker msg) 0
                         (let ((hit (string-search (concat "\n" marker) msg)))
                           (and hit (1+ hit))))))
              (when pos (setq limit (min limit pos)))))
          ;; find_subpos skips leading empty lines, but keeps other spaces.
          (while (and (< start limit) (= (aref msg start) ?\n))
            (setq start (1+ start)))
          (while (and (< start limit) (< count lines))
            (let ((end (min limit (or (string-search "\n" msg start) limit))))
              (push (substring msg start end) parts)
              (setq start (1+ end) count (1+ count))))
          (ngit--emit (ngit--pad-to (aref it 0) 15) " "
                      (mapconcat #'identity (nreverse parts) "\n    ") "\n")))))
    0))

;;;; Writes

(defun ngit--tag-delete (repo names)
  (let ((found nil) (status 0) (seen nil) (duplicate nil))
    ;; Report missing tags before printing any successful deletions.
    (dolist (name names)
      (let* ((ref (concat "refs/tags/" (encode-coding-string name 'utf-8)))
             (hex (and (ngit--valid-branch-name-p (concat "tag/" name))
                       (ngit-resolve-ref repo ref))))
        (if hex (progn
                  (when (member ref seen) (setq duplicate ref))
                  (push ref seen)
                  (push (list name ref hex) found))
          (ngit--branch-error "tag '%s' not found." name)
          (setq status 1))))
    (if duplicate
        (progn
          (ngit--branch-error "could not delete references: multiple updates for ref '%s' not allowed" duplicate)
          (setq status 1))
      (setq found (nreverse found))
      (when (ngit--delete-refs-locked-p repo (mapcar #'cadr found))
        (setq found nil status 1))
      (dolist (it found)
        (ngit--delete-ref repo (nth 1 it))
        (ngit--emit (format "Deleted tag '%s' (was %s)\n" (car it)
                            (ngit-abbrev repo (nth 2 it) (ngit-default-abbrev repo))))))
    status))

(defun ngit--tag-reflog-message (repo hex)
  "Git's reflog message for a tag naming object HEX."
  (let* ((action (getenv "GIT_REFLOG_ACTION"))
         (type (ngit--object-type repo hex)))
    (concat (or action (concat "tag: tagging " (ngit-abbrev repo hex (ngit-default-abbrev repo))))
            " ("
            (pcase type
              ('commit (let* ((commit (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex hex))))))
                         (concat (car (split-string (plist-get commit :message) "\n"))
                                 ", " (format-time-string "%Y-%m-%d"
                                                     (ngit--ident-date (ngit-header commit "committer")) t))))
              ('tree "tree object")
              ('blob "blob object")
              ('tag "other tag object")
              (_ "object of unknown type"))
            ")")))

(defun ngit-tag--message-location (repo)
  "Return the path Git reports for REPO's saved tag message."
  (let ((gitdir (ngit-repo-gitdir repo))
        (worktree (ngit-repo-toplevel repo))
        (configured (getenv "GIT_DIR")))
    (cond
     ((and configured (not (file-name-absolute-p configured)))
      (concat (file-name-as-directory configured) "TAG_EDITMSG"))
     ((and (not configured) worktree
           (equal (directory-file-name gitdir) (expand-file-name ".git" worktree)))
      ".git/TAG_EDITMSG")
     ((and (not configured) (not worktree)
           (equal (directory-file-name gitdir) (directory-file-name default-directory)))
      "TAG_EDITMSG")
     (t (expand-file-name "TAG_EDITMSG" gitdir)))))

(defun ngit--tag-create (repo names annotate given message file force cleanup &optional edit create-reflog trailers sign-option sign-key)
  (when (cddr names) (ngit--die "fatal: too many arguments"))
  (when (and given file)
    (ngit--die "fatal: options '-F' and '-m' cannot be used together"))
  (when file
    (setq message
          (if (equal file "-")
              (ngit-native-read-stdin)
            (unless (file-exists-p file)
              (ngit--die "fatal: could not open or read '%s': No such file or directory" file))
            (ngit--read-file (expand-file-name file)))))
  (let* ((sign (or (and (not annotate) (or given file)
                      (ngit-config-bool repo "tag.forceSignAnnotated" nil))
                   (and (not (eq sign-option 'no))
                        (or (eq sign-option 'yes)
                            (ngit-config-bool repo "tag.gpgSign" nil)))))
         (annotate (or annotate sign))
         (name (car names)) (rev (or (cadr names) "HEAD"))
         (hex (ngit-rev-try repo (encode-coding-string rev 'utf-8)))
         (ref (concat "refs/tags/" (encode-coding-string name 'utf-8))) (old nil) (target nil))
    (unless hex (ngit--die "fatal: Failed to resolve '%s' as a valid ref." rev))
    ;; Prefixing permits HEAD and @, which are valid tag names.
    (unless (and name (not (string-prefix-p "-" name))
                 (ngit--valid-branch-name-p (concat "tag/" name)))
      (ngit--die "fatal: '%s' is not a valid tag name." name))
    (setq old (ngit-resolve-ref repo ref)
          target hex)
    (when (and old (not force)) (ngit--die "fatal: tag '%s' already exists" name))
    (unless (ngit-object-exists-p repo (ngit-unhex hex))
      (if (or annotate given file) (ngit--die "fatal: bad object type.")
        (ngit--die "fatal: cannot update ref '%s': trying to write ref '%s' with nonexistent object %s"
                   ref ref hex)))
    (when (or annotate given file edit)
      (unless (member cleanup '("strip" "whitespace" "verbatim"))
        (ngit--die "fatal: Invalid cleanup mode %s" cleanup))
      (let ((tagger (ngit-ident repo "COMMITTER"))
            (message-path (expand-file-name "TAG_EDITMSG" (ngit-repo-gitdir repo)))
            (editing (or edit (not (or given file)))))
      (when (and (eq (ngit--object-type repo hex) 'tag) (not (equal (ngit-config-get repo "advice.nestedtag") "false")))
        (ngit-native-write-stderr
         (concat "hint: You have created a nested tag. The object referred to by your new tag is\n"
                 "hint: already a tag. If you meant to tag the object that it points to, use:\n"
                 "hint:\n"
                 "hint: \tgit tag -f " name " " rev "^{}\n"
                 "hint: Disable this message with \"git config advice.nestedTag false\"\n")))
      (when editing
        (require 'ngit-editor)
        (let ((comment (ngit-editor-comment repo)))
          (ngit-write-file
           message-path
           (cond ((or given file) (if (string-suffix-p "\n" message) message (concat message "\n")))
                 ((and old (eq (ngit--object-type repo old) 'tag))
                  (ngit--message-body (cdr (ngit-read-object repo (ngit-unhex old)))))
                 (old "")
                 (t (concat "\n" comment "\n" comment " Write a message for tag:\n"
                            comment "   " name "\n" comment " Lines starting with '" comment "' "
                            (if (equal cleanup "strip") "will be ignored.\n"
                              "will be kept; you may remove them yourself if you want to.\n"))))))
        (set-file-modes message-path #o600)
        (when (/= (ngit-editor-run repo message-path) 0)
          (ngit--die-with 1 "Please supply the message using either -m or -F option."))
        (setq message (ngit--read-file message-path)))
      (setq message (if (multibyte-string-p message) (encode-coding-string message 'utf-8) message))
      (when trailers
        (require 'ngit-trailers)
        (let ((temporary (make-temp-file "ngit-tag-trailer-")))
          (unwind-protect
              (progn
                (ngit-write-file temporary message)
                (ngit-cmd-interpret-trailers
                 repo (append '("--in-place")
                              (mapcar (lambda (value) (concat "--trailer=" value)) trailers)
                              (list temporary)))
                (setq message (ngit--read-file temporary)))
            (when (file-exists-p temporary) (delete-file temporary)))))
      (when (string= cleanup "strip")
        (let ((comment "#"))
          ;; config.c's auto assignment sets a flag without replacing the
          ;; previous comment string.  Tags never auto-select a new string.
          ;; Keep non-editing tags on their existing lazy-load fast path.
          (dolist (entry (ngit-config-entries repo))
            (when (and (member (car entry) '("core.commentchar" "core.commentstring"))
                       (not (and (stringp (cdr entry))
                                 (equal (downcase (cdr entry)) "auto"))))
              (setq comment (cdr entry))))
          (setq message (mapconcat #'identity
                                   (seq-remove (lambda (line) (string-prefix-p comment line))
                                               (split-string message "\n")) "\n"))))
      (unless (string= cleanup "verbatim") (setq message (ngit-stripspace message)))
      (when (and (not (or given file)) (equal message ""))
        (ngit--die "fatal: no tag message?"))
      (let* ((type (ngit--object-type repo hex))
             (data (concat "object " hex "\ntype " (symbol-name type)
                           "\ntag " (encode-coding-string name 'utf-8)
                           "\ntagger " tagger "\n\n" message)))
        (when sign
          (require 'ngit-sign)
          (setq data (concat data (ngit-sign--gpg repo data sign-key 'tag))))
        (setq hex (ngit-hex (ngit-write-object repo "tag" data))))))
    (dolist (existing (ngit-list-refs repo "refs/tags/"))
      (let ((other (car existing)))
        (when (or (string-prefix-p (concat other "/") ref)
                  (string-prefix-p (concat ref "/") other))
          (when (or annotate given file)
            (ngit-native-write-stderr
             (format "The tag message has been left in %s\n" (ngit-tag--message-location repo))))
          (ngit--die "fatal: cannot lock ref '%s': '%s' exists; cannot create '%s'" ref other ref))))
    (let ((ngit--force-reflog (if create-reflog (ngit-refname-bytes ref)
                                (bound-and-true-p ngit--force-reflog))))
      (ngit--write-ref repo ref hex old
                       (and (ngit--reflog-enabled-p repo ref (ngit--reflog-file repo ref))
                            (ngit--tag-reflog-message repo target))))
    (when (and (or annotate given file edit)
               (file-exists-p (expand-file-name "TAG_EDITMSG" (ngit-repo-gitdir repo))))
      (ngit-delete-file (expand-file-name "TAG_EDITMSG" (ngit-repo-gitdir repo))))
    (when (and old force (not (string= old hex)))
      (ngit--emit (format "Updated tag '%s' (was %s)\n" name
                          (ngit-abbrev repo old (ngit-default-abbrev repo)))))
    0))

;;;; Command line

(defun ngit-cmd-tag (repo args)
  (let ((list nil) (list-explicit nil) (delete nil) (annotate nil) (force nil) (icase nil)
        (given nil) (message "") (file nil) (lines nil) (keys nil) (create-reflog nil) (no-sort nil)
        (filters nil) (names nil) (cleanup "strip") (edit nil) (format nil) (column nil) (color 'default)
        (trailers nil) (sign-option nil) (sign-key nil) (verify nil)
        (omit-empty nil))
    (while args
      (setq args (ngit--short-options args "tag" "adfils" "mFu" '((?n . nil))))
      (let ((a (pop args)))
        (cond
         ((ngit--option-stop-p a) (setq names (append names args) args nil))
         ((member a '("-l" "--list")) (setq list t list-explicit t))
         ((member a '("-v" "--verify")) (setq verify t))
         ((member a '("-d" "--delete")) (setq delete t))
         ((member a '("-a" "--annotate")) (setq annotate t))
         ((member a '("-s" "--sign")) (setq annotate t sign-option 'yes))
         ((string= a "--no-sign") (setq sign-option 'no))
         ((member a '("-u" "--local-user"))
          (setq annotate t sign-option 'yes sign-key (pop args))
          (unless sign-key
            (require 'ngit-cli-options)
            (ngit-cli-options--missing-option-value "tag" a)))
         ((string-prefix-p "--local-user=" a)
          (setq annotate t sign-option 'yes sign-key (substring a (length "--local-user="))))
         ((member a '("-e" "--edit")) (setq edit t annotate t))
         ((member a '("-f" "--force")) (setq force t))
         ((member a '("-i" "--ignore-case")) (setq icase t))
         ((or (member a '("-m" "--message")) (string-prefix-p "--message=" a)
              (and (string-prefix-p "-m" a) (> (length a) 2)))
          (let ((v (cond ((member a '("-m" "--message")) (pop args))
                         ((string-prefix-p "--message=" a) (substring a 10))
                         (t (substring a 2)))))
            (unless v
              (require 'ngit-cli-options)
              (ngit-cli-options--missing-option-value "tag" a))
            (setq given t message (concat message (if (string= message "") "" "\n\n") v))))
         ((or (member a '("-F" "--file")) (string-prefix-p "--file=" a)
              (and (string-prefix-p "-F" a) (> (length a) 2)))
          (setq file (cond ((member a '("-F" "--file")) (pop args))
                           ((string-prefix-p "--file=" a) (substring a 7))
                           (t (substring a 2))))
          (unless file
            (require 'ngit-cli-options)
            (ngit-cli-options--missing-option-value "tag" a)))
         ((string-prefix-p "-n" a)
          (setq lines (if (string= a "-n") 1
                        (if (string-match-p "\\`[0-9]+\\'" (substring a 2))
                            (string-to-number (substring a 2))
                          (ngit--die-with 129 "error: option `n' expects a numerical value")))))
         ((or (string= a "--sort") (string-prefix-p "--sort=" a))
          (let ((v (if (string= a "--sort") (pop args) (substring a 7))))
            (unless v
              (require 'ngit-cli-options)
              (ngit-cli-options--missing-option-value "tag" "--sort"))
            (setq keys (append keys (list v)))))
         ((or (string= a "--format") (string-prefix-p "--format=" a))
          (setq format (if (string= a "--format") (pop args) (substring a 9)) list t)
          (unless format
            (require 'ngit-cli-options)
            (ngit-cli-options--missing-option-value "tag" "--format")))
         ((or (string= a "--column") (string-prefix-p "--column=" a))
          (setq column (if (string= a "--column") "always" (concat "always," (substring a 9)))))
         ((string= a "--no-column") (setq column "never"))
         ((or (string= a "--color") (string-prefix-p "--color=" a))
          (let ((v (if (string= a "--color") "always" (substring a 8))))
            (unless (member v '("always" "never" "auto")) (ngit--die "fatal: bad color value '%s' for variable 'command line option'" v))
            (setq color (equal v "always"))))
         ((string= a "--no-color") (setq color nil))
         ;; builtin/tag.c's list_tags() exposes ref-format's omit_empty flag.
         ((string= a "--omit-empty") (setq omit-empty t))
         ((string= a "--no-omit-empty") (setq omit-empty nil))
         ((string= a "--create-reflog") (setq create-reflog t))
         ((string= a "--no-create-reflog") (setq create-reflog nil))
         ((string= a "--no-edit") (setq edit nil))
         ((or (string= a "--trailer") (string-prefix-p "--trailer=" a))
          (let ((value (if (string= a "--trailer") (pop args) (substring a 10))))
            (unless value (ngit--option-missing "tag" a))
            (setq annotate t)
            (setq trailers (append trailers (list value)))))
         ((member a '("--no-local-user")))
         ((string= a "--no-cleanup") (setq cleanup "strip"))
         ((string= a "--no-force") (setq force nil))
         ((string= a "--no-format") (setq format nil))
         ((string= a "--no-ignore-case") (setq icase nil))
         ((string= a "--no-points-at") (setq filters (plist-put filters :points-at nil)))
         ((string= a "--no-sort") (setq no-sort t keys nil))
         ((string-prefix-p "--cleanup=" a) (setq cleanup (substring a 10)))
         ((string-match "\\`--\\(contains\\|no-contains\\|merged\\|no-merged\\|points-at\\)\\(?:=\\(.*\\)\\)?\\'" a)
          (let* ((key (intern (concat ":" (match-string 1 a))))
                 (value (or (match-string 2 a)
                            (and (or (eq key :points-at)
                                     (and args (or (equal (car args) "-")
                                                   (not (string-prefix-p "-" (car args))))))
                                 (pop args))
                            (if (eq key :points-at) (ngit--option-missing "tag" a) "HEAD")))
                 (hex (ngit--ref-filter-selector repo key value)))
            (setq filters (plist-put filters key (append (plist-get filters key)
                                                        (list (if (eq key :points-at) hex (ngit-commit hex))))))))
         ((and (not (equal a "-")) (string-prefix-p "-" a))
          (require 'ngit-cli-options)
          (or (ngit-cli-options--option-error
               "tag" a "ngit: tag: unsupported argument %s" a)
              (ngit--die "ngit: tag: unsupported argument %s" a)))
         (t (setq names (append names (list a)))))))
    (when (and lines column (ngit--column-options repo "tag" column))
      (ngit--die "fatal: options '--column' and '-n' cannot be used together"))
    ;; In Git 2.47.3, --format does not select list mode by itself; retain
    ;; ngit's older inference unless the new --omit-empty mode is requested.
    (when verify (setq list nil))
    (when (and omit-empty names (not list-explicit)) (setq list nil))
    (when (and (not delete) (or (null names) lines filters)) (setq list t))
    (cond
     (delete (when (or list annotate given file force lines filters)
               (ngit--die "ngit: tag: incompatible options with --delete"))
             (ngit--tag-delete repo names))
     (list (when (or annotate given file force)
             (ngit--die "ngit: tag: incompatible options with --list"))
           (ngit--tag-list repo names lines (or keys (and no-sort '("refname")))
                             icase filters format column color omit-empty))
     (verify
      (require 'ngit-verify-sign)
      (ngit-sign--verify-names repo names 'tag t nil format t))
     (t (ngit--tag-create repo names annotate given message file force cleanup edit create-reflog
                          trailers sign-option sign-key)))))

(provide 'ngit-tag)

;;; ngit-tag.el ends here
