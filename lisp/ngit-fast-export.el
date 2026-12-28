;;; ngit-fast-export.el --- fast-export stream writer -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-describe)
(require 'ngit-changes)

(defconst ngit-fast-export--usage
  "usage: git fast-export [<options>] <revision-range>\n\n"
  "Short usage for fast-export.")

(defun ngit-fast-export--data (data &optional delimiter)
  (ngit--emit (format "data %d\n" (string-bytes data)) data
              (when (or delimiter
                        (not (and (> (length data) 0)
                                  (= (aref data (1- (length data))) ?\n))))
                "\n")))

(defun ngit-fast-export--data-text (data)
  (concat (format "data %d\n" (string-bytes data)) data
          (unless (and (> (length data) 0) (= (aref data (1- (length data))) ?\n)) "\n")))

(defun ngit-fast-export--tag-message (message mode oid)
  (if (not (string-match "-----BEGIN PGP SIGNATURE-----" message)) message
    (cond ((member mode '("verbatim" "warn"))
           (when (equal mode "warn")
             (ngit-native-write-stderr
              (format "warning: exporting signed tag %s\n" oid)))
           message)
          ((member mode '("strip" "warn-strip"))
           (when (equal mode "warn-strip")
             (ngit-native-write-stderr
              (format "warning: stripping signature from tag %s\n" oid)))
           (let ((at (string-match "\n-----BEGIN PGP SIGNATURE-----" message)))
             (substring message 0 (if at (1+ at) (length message)))))
          (t (ngit--die "fatal: encountered signed tag %s; use --signed-tags=<mode> to handle it" oid)))))

(defun ngit-fast-export--map-ref (ref refspecs)
  (when ngit-fast-export--anonymize
    (let* ((parts (split-string ref "/"))
           (prefix (if (and (>= (length parts) 3) (equal (car parts) "refs"))
                       (concat (nth 0 parts) "/" (nth 1 parts) "/") "")))
      (setq ref (concat prefix "ref"
                        (ngit-fast-export--anon-number ngit-fast-export--anon-refs ref)))))
  (or (seq-some
       (lambda (spec)
         (let* ((split (string-match ":" spec))
                (from (substring spec 0 split)) (to (substring spec (1+ split)))
                (star (string-match "\\*" from))
                (prefix (if star (substring from 0 star) from))
                (suffix (if star (substring from (1+ star)) "")))
           (when (and split (string-prefix-p prefix ref)
                      (string-suffix-p suffix ref)
                      (>= (length ref) (+ (length prefix) (length suffix))))
             (concat (if star (substring to 0 (or (string-match "\\*" to) (length to))) to)
                     (if star (substring ref (length prefix) (- (length ref) (length suffix))) "")
                     (if (and star (string-match "\\*" to))
                         (substring to (1+ (string-match "\\*" to))) "")))))
       refspecs)
      ref))

(defun ngit-fast-export--map-tag-name (name refspecs)
  (let ((ref (ngit-fast-export--map-ref (concat "refs/tags/" name) refspecs)))
    (if (string-prefix-p "refs/tags/" ref) (substring ref 10) name)))

(defun ngit-fast-export--parent-mark (repo commit-mark hex)
  (let ((pending (and hex (list hex))) (seen (make-hash-table :test 'equal)) mark)
    (while (and pending (not mark))
      (let ((candidate (pop pending)))
        (unless (gethash candidate seen)
          (puthash candidate t seen)
          (setq mark (gethash candidate commit-mark))
          (unless mark
            (setq pending (append (ngit-commit-parents repo candidate) pending))))))
    mark))

(defun ngit-fast-export--path-change-p (repo hex path-items)
  (let* ((parsed (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex hex)))))
         (tree (ngit-header parsed "tree"))
         (parent (car (ngit-commit-parents repo hex)))
         (parent-object (and parent (ngit-read-object repo (ngit-unhex parent))))
         (parent-tree (and parent-object
                           (ngit-header (ngit-parse-commit (cdr parent-object)) "tree")))
         (changes (ngit-diff-trees repo (and parent-tree (ngit-unhex parent-tree))
                                   (ngit-unhex tree))))
    (seq-some (lambda (change)
                (or (ngit-pathspec-match-p path-items (aref change 0))
                    (and (memq (aref change 1) '(?R ?C))
                         (ngit-pathspec-match-p path-items (aref change 8)))))
              changes)))

(defun ngit-fast-export--message (parsed mode oid)
  (let ((encoding (ngit-header parsed "encoding"))
        (message (plist-get parsed :message)))
    (cond ((not encoding) message)
          ((equal mode "no")
           (condition-case nil (encode-coding-string message (intern (downcase encoding)))
             (error message)))
          ((not (equal mode "yes"))
           (ngit--die "fatal: Encountered commit-specific encoding %s in commit %s; use --reencode=[yes|no] to handle it"
                      encoding oid))
          (t (condition-case nil
                 (encode-coding-string
                  (decode-coding-string message (intern (downcase encoding))) 'utf-8)
               (error message))))))

(defun ngit-fast-export--usage-error ()
  (require 'ngit-cli-usage)
  (ngit-native-write-stderr (ngit-cli--usage-text "fast-export"))
  (ngit--die-with 129 ""))

(defvar ngit-fast-export--next-mark 0)
(defvar ngit-fast-export--no-data nil)
(defvar ngit-fast-export--show-original-ids nil)
(defvar ngit-fast-export--anonymize nil)
(defvar ngit-fast-export--anon-names nil)
(defvar ngit-fast-export--anon-refs nil)
(defvar ngit-fast-export--anon-paths nil)
(defvar ngit-fast-export--anon-blobs nil)
(defvar ngit-fast-export--anon-messages nil)
(defvar ngit-fast-export--anon-tag-messages nil)
(defvar ngit-fast-export--anonymize-map nil)
(defvar ngit-fast-export--new-commit-marks nil)

(defun ngit-fast-export--anon-number (table key)
  (or (gethash key table)
      (let ((number (number-to-string (hash-table-count table))))
        (puthash key number table)
        number)))

(defun ngit-fast-export--anon-ident (ident)
  (if (or (not ngit-fast-export--anonymize)
          (not (string-match "\\`\\(.*\\) <\\([^>]+\\)>\\( [0-9]+ [+-][0-9]+\\)\\'" ident)))
      ident
    (let* ((key (concat (match-string 1 ident) " <" (match-string 2 ident) ">"))
           (suffix (match-string 3 ident))
           (number (ngit-fast-export--anon-number ngit-fast-export--anon-names key)))
      (concat "User " number " <user" number "@example.com>" suffix))))

(defun ngit-fast-export--anon-message (message kind)
  (if (not ngit-fast-export--anonymize) message
    (let* ((key (car (split-string message "\n")))
           (number (ngit-fast-export--anon-number
                    (if (equal kind "tag") ngit-fast-export--anon-tag-messages
                      ngit-fast-export--anon-messages)
                                                  (concat kind ":" key))))
      (if (equal kind "tag") (format "tag message %s" number)
        (format "subject %s\n\nbody\n" number)))))

(defun ngit-fast-export--anon-path (path)
  (if ngit-fast-export--anonymize
      (or (cdr (assoc path ngit-fast-export--anonymize-map))
          (mapconcat
           (lambda (part)
             (or (cdr (assoc part ngit-fast-export--anonymize-map))
                 (concat "path" (ngit-fast-export--anon-number
                                  ngit-fast-export--anon-paths part))))
           (split-string path "/" t) "/"))
    path))

(defun ngit-fast-export--blob (repo bin marks)
  (let ((hex (ngit-hex bin)))
    (or (gethash hex marks)
        (let* ((obj (ngit-read-object repo bin))
               (mark (format ":%d" (cl-incf ngit-fast-export--next-mark))))
          (unless (eq (car obj) 'blob)
            (ngit--die "fatal: expected blob object %s" hex))
          (puthash hex mark marks)
          (ngit--emit "blob\nmark " mark "\n")
          (when ngit-fast-export--show-original-ids
            (ngit--emit "original-oid " hex "\n"))
          (ngit-fast-export--data
           (if ngit-fast-export--anonymize
               (format "anonymous blob %s"
                       (ngit-fast-export--anon-number ngit-fast-export--anon-blobs hex))
             (cdr obj)) t)
          mark))))

(defun ngit-fast-export--modify-command (repo mode bin path marks)
  (format "M %o %s %s\n" mode
          (if ngit-fast-export--no-data
              (if ngit-fast-export--anonymize
                  (let* ((number (1+ (string-to-number
                                      (ngit-fast-export--anon-number
                                       ngit-fast-export--anon-blobs (ngit-hex bin)))))
                         (hex (ngit-hex bin)))
                    (concat (make-string (max 0 (- (length hex)
                                                    (length (number-to-string number)))) ?0)
                            (number-to-string number)))
                (ngit-hex bin))
            (ngit-fast-export--blob repo bin marks))
          (ngit-quote-path (ngit-fast-export--anon-path path))))

(defun ngit-fast-export--ref-info (repo args)
  "Return (DESTINATION-REF TAG-OBJECT TAG-NAME) for ARGS."
  (let* ((head (ngit-read-ref repo "HEAD"))
         (head-ref (and (stringp head) (string-prefix-p "ref: " head)
                        (substring head 5)))
         (revision (car (last (seq-remove (lambda (a) (equal a "--all")) args))))
         (revision (and revision
                        (if (string-match "\\.\\.\\(.+\\)\\'" revision)
                            (match-string 1 revision) revision)))
         (tag-ref (and revision (if (string-prefix-p "refs/tags/" revision)
                                    revision (concat "refs/tags/" revision))))
         (branch-ref (and revision (if (string-prefix-p "refs/heads/" revision)
                                       revision (concat "refs/heads/" revision))))
         (tag-oid (and tag-ref (ngit-read-ref repo tag-ref)))
         (tag-object (and tag-oid (ngit-read-object repo (ngit-unhex tag-oid))))
         (tag (and tag-object (eq (car tag-object) 'tag)
                   (ngit-parse-commit (cdr tag-object)))))
    (list (cond (tag-ref (if (and tag-oid (ngit-ref-read-object repo tag-oid)) tag-ref head-ref))
                ((and branch-ref (ngit-read-ref repo branch-ref)) branch-ref)
                (head-ref head-ref)
                (t "refs/heads/master"))
          (and tag (cons tag-oid tag))
          (and tag (ngit-header tag "tag"))
          (and tag-ref tag-oid (if tag (ngit-header tag "object") tag-oid)))))

(defun ngit-fast-export--tree (repo tree marks)
  (let (lines)
    (ngit--flatten-tree
     repo tree ""
     (lambda (path mode bin)
       (let ((mark (ngit-fast-export--blob repo bin marks)))
         (push (format "M %o %s %s\n" mode mark path) lines))))
    (apply #'ngit--emit (nreverse lines))))

(defun ngit-cmd-fast-export (repo args)
  "Export the commit objects selected by ARGS to a basic fast-import stream."
  (require 'ngit-cli-options)
  (setq args (ngit-cli-options--normalize-long-prefixes "fast-export" args))
  (require 'ngit-paths)
  (require 'ngit-pathspec)
    (let ((no-data nil) (full-tree nil) (show-original-ids nil)
        (use-done-feature nil) (mark-tags nil) (signed-tags nil) (refspecs nil)
        (anonymize nil) (anonymize-map nil)
        (reencode nil) (tag-filter-mode nil)
        (rename-score nil) (copy-detection nil) (marks-file nil)
        (import-marks-files nil) (rest nil) (pathspecs nil) (path-mode nil))
    (while args
      (let ((arg (pop args)))
      (cond (path-mode (push arg pathspecs))
            ((equal arg "--") (setq path-mode t))
            ((equal arg "--no-data") (setq no-data t))
            ((equal arg "--data") (setq no-data nil))
            ((equal arg "--full-tree") (setq full-tree t))
            ((equal arg "--no-full-tree") (setq full-tree nil))
            ((equal arg "--show-original-ids") (setq show-original-ids t))
            ((equal arg "--no-show-original-ids") (setq show-original-ids nil))
            ((equal arg "--use-done-feature") (setq use-done-feature t))
            ((equal arg "--no-use-done-feature") (setq use-done-feature nil))
            ((equal arg "--mark-tags") (setq mark-tags t))
            ((equal arg "--no-mark-tags") (setq mark-tags nil))
            ((equal arg "--anonymize") (setq anonymize t))
            ((equal arg "--no-anonymize") (setq anonymize nil))
            ((string-match "\\`--anonymize-map=\\(.+\\)\\'" arg)
             (let ((pair (match-string 1 arg)))
               (unless (string-match "\\`\\([^:]+\\):\\(.*\\)\\'" pair)
                 (ngit-fast-export--usage-error))
               (push (cons (match-string 1 pair) (match-string 2 pair)) anonymize-map)))
            ((equal arg "--anonymize-map")
             (let ((pair (or (pop args) (ngit--option-missing "fast-export" arg))))
               (unless (string-match "\\`\\([^:]+\\):\\(.*\\)\\'" pair)
                 (ngit-fast-export--usage-error))
               (push (cons (match-string 1 pair) (match-string 2 pair)) anonymize-map)))
            ((string-match "\\`--signed-tags=\\(.+\\)\\'" arg)
             (setq signed-tags (match-string 1 arg)))
            ((string-match "\\`--refspec=\\(.+\\)\\'" arg)
             (push (match-string 1 arg) refspecs))
            ((string-match "\\`--reencode=\\(.+\\)\\'" arg)
             (setq reencode (match-string 1 arg)))
            ((string-match "\\`--tag-of-filtered-object=\\(.+\\)\\'" arg)
             (setq tag-filter-mode (match-string 1 arg)))
            ((equal arg "--refspec")
             (push (or (pop args) (ngit--option-missing "fast-export" arg)) refspecs))
            ((equal arg "--no-refspec") (setq refspecs nil))
            ((equal arg "--export-marks")
             (setq marks-file (or (pop args) (ngit--option-missing "fast-export" arg))))
            ((string-prefix-p "--export-marks=" arg)
             (setq marks-file (substring arg (length "--export-marks="))))
            ((equal arg "--no-export-marks") (setq marks-file nil))
            ((member arg '("--import-marks" "--import-marks-if-exists"))
             (let ((path (or (pop args) (ngit--option-missing "fast-export" arg))))
               (push (cons path (equal arg "--import-marks-if-exists")) import-marks-files)))
            ((string-prefix-p "--import-marks-if-exists=" arg)
             (push (cons (substring arg (length "--import-marks-if-exists=")) t)
                   import-marks-files))
            ((string-prefix-p "--import-marks=" arg)
             (push (cons (substring arg (length "--import-marks=")) nil) import-marks-files))
            ((member arg '("--no-import-marks" "--no-import-marks-if-exists"))
             (setq import-marks-files nil))
            ((equal arg "-M") (setq rename-score 30000))
            ((equal arg "-C") (setq rename-score (or rename-score 30000)
                                      copy-detection t))
            ((and (string-match "\\`-M\\([0-9]+\\)%?\\'" arg)
                  (<= (string-to-number (match-string 1 arg)) 100))
             (setq rename-score (* 600 (string-to-number (match-string 1 arg)))))
            (t (push arg rest)))))
    (setq args (nreverse rest)
          pathspecs (nreverse pathspecs))
  (when (null args)
    (ngit-fast-export--usage-error))
  (unless (or (null reencode) (member reencode '("yes" "no" "abort")))
    (ngit-fast-export--usage-error))
  (unless (or (null signed-tags)
              (member signed-tags '("abort" "verbatim" "warn" "warn-strip" "strip")))
    (ngit-fast-export--usage-error))
  (unless (or (null tag-filter-mode) (member tag-filter-mode '("abort" "drop" "rewrite")))
    (ngit-fast-export--usage-error))
  (let ((bad (seq-find (lambda (a) (and (string-prefix-p "-" a)
                                        (not (equal a "--all")))) args)))
    (when bad (ngit-fast-export--usage-error)))
  (let* ((ngit-fast-export--no-data no-data)
         (ngit-fast-export--show-original-ids show-original-ids)
         (ngit-fast-export--anonymize anonymize)
         (ngit-fast-export--anon-names (make-hash-table :test 'equal))
         (ngit-fast-export--anon-refs (make-hash-table :test 'equal))
         (ngit-fast-export--anon-paths (make-hash-table :test 'equal))
         (ngit-fast-export--anon-blobs (make-hash-table :test 'equal))
         (ngit-fast-export--anon-messages (make-hash-table :test 'equal))
         (ngit-fast-export--anon-tag-messages (make-hash-table :test 'equal))
         (ngit-fast-export--anonymize-map (nreverse anonymize-map))
         (ref-info (ngit-fast-export--ref-info repo args))
         (destination-ref (car ref-info))
         (path-items (and pathspecs (ngit-pathspec-items repo pathspecs)))
         (tag-info (cadr ref-info))
         (tag-name (caddr ref-info))
         (tag-target (nth 3 ref-info))
         (all-refs (member "--all" args))
         (range-request (seq-some (lambda (arg) (string-match-p "\\.\\." arg)) args))
         (use-done-feature use-done-feature)
         (branch-tips nil)
         (branch-destination (make-hash-table :test 'equal))
         (branch-distance (make-hash-table :test 'equal))
         (emitted-refs (make-hash-table :test 'equal))
         (marks (make-hash-table :test 'equal))
         (commit-mark (make-hash-table :test 'equal))
         (path-commit-mark (make-hash-table :test 'equal))
         (imported-commits nil)
         (exported-commit-marks nil)
         (ngit-fast-export--new-commit-marks nil)
         (new-commit-ids (make-hash-table :test 'equal))
         (all-tag-records nil)
         (all-tag-error nil)
         (commits nil))
    (setq ngit-fast-export--next-mark 0)
    (when use-done-feature (ngit--emit "feature done\n"))
    (when all-refs
      (dolist (prefix '("refs/heads/" "refs/remotes/"))
        (dolist (ref (ngit-list-refs repo prefix))
          (let* ((name (car ref)) (hex (cadr ref))
                 (object (ngit-read-object repo (ngit-unhex hex))))
            (when (eq (car object) 'commit)
              (push (cons name hex) branch-tips)))))
      (setq branch-tips (nreverse branch-tips))
      (dolist (entry branch-tips)
        (let ((pending (list (cons (cdr entry) 0)))
              (seen (make-hash-table :test 'equal)))
          (while pending
            (let* ((item (pop pending)) (hex (car item)) (distance (cdr item))
                   (old (gethash hex branch-distance)))
              (unless (gethash hex seen)
                (puthash hex t seen)
                (when (or (null old) (< distance old))
                  (puthash hex distance branch-distance)
                  (puthash hex (car entry) branch-destination))
                (dolist (parent (ngit-commit-parents repo hex))
                  (push (cons parent (1+ distance)) pending))))))))
    (dolist (entry (nreverse import-marks-files))
      (let ((path (expand-file-name (car entry))))
        (if (not (file-exists-p path))
            (unless (cdr entry)
              (ngit--die "fatal: could not read marks file '%s'" (car entry)))
          (dolist (line (split-string (ngit--read-file path) "\n" t))
            (unless (string-match "\\`:\\([0-9]+\\) \\([[:xdigit:]]+\\)\\'" line)
              (ngit--die "fatal: marks file '%s' contains invalid line" (car entry)))
            (let* ((mark (concat ":" (match-string 1 line)))
                   (hex (downcase (match-string 2 line)))
                   (obj (ngit-read-object repo (ngit-unhex hex))))
              (puthash hex mark marks)
              (when (eq (car obj) 'commit)
                (puthash hex mark commit-mark)
                (push hex imported-commits)
                (push (concat mark " " hex "\n") exported-commit-marks))
              (setq ngit-fast-export--next-mark
                    (max ngit-fast-export--next-mark (string-to-number (substring mark 1)))))))))
    (when path-items
      (dolist (hex (nreverse imported-commits))
        (when (ngit-fast-export--path-change-p repo hex path-items)
          (puthash hex (gethash hex commit-mark) path-commit-mark))))
    (setq commits (ngit-inspect--walk repo args t)
          commits (seq-remove (lambda (c) (gethash (ngit--c-hex c) commit-mark)) commits))
    (dolist (c (reverse commits))
      (ngit-parse-commit-object repo c)
      (let* ((hex (ngit--c-hex c))
             (parsed (ngit-parse-commit
                      (cdr (ngit-read-object repo (ngit-unhex hex)))))
             (mark nil)
             (tree (ngit-header parsed "tree"))
             (parent (car (ngit--c-parents c)))
             (destination (ngit-fast-export--map-ref
                           (or (and all-refs (gethash (ngit--c-hex c) branch-destination))
                               destination-ref) refspecs))
             (parent-mark (ngit-fast-export--parent-mark
                           repo (if path-items path-commit-mark commit-mark)
                           (and parent (ngit--c-hex parent))))
             (parent-tree (and parent
                               (ngit-header
                                (ngit-parse-commit
                                 (cdr (ngit-read-object repo (ngit-unhex (ngit--c-hex parent)))))
                                "tree")))
             (initial-range (and parent (not path-items) (not parent-mark)))
             (path-changed (and path-items
                                (ngit-fast-export--path-change-p repo hex path-items)))
             (tree-lines nil))
        ;; Emit unique blobs first, as required by fast-import.
        (if (or full-tree initial-range)
            (ngit--flatten-tree
             repo (ngit-unhex tree) ""
             (lambda (path mode bin)
               (when (or (null path-items) (ngit-pathspec-match-p path-items path))
                 (push (ngit-fast-export--modify-command repo mode bin path marks) tree-lines))))
          (let ((changes (ngit-diff-trees repo
                                          (and parent-tree (ngit-unhex parent-tree))
                                          (ngit-unhex tree))))
            (when rename-score
              (require 'ngit-rename)
              (setq changes (ngit-diffcore-rename repo changes nil rename-score copy-detection)))
            (when path-items
              (setq changes
                    (seq-filter
                     (lambda (change)
                       (or (ngit-pathspec-match-p path-items (aref change 0))
                           (and (memq (aref change 1) '(?R ?C))
                                (ngit-pathspec-match-p path-items (aref change 8)))))
                     changes)))
            (dolist (change changes)
              (cond ((= (aref change 1) ?D)
                     (push (concat "D " (ngit-quote-path
                                          (ngit-fast-export--anon-path (aref change 0))) "\n")
                           tree-lines))
                    ((= (aref change 1) ?R)
                     (push (format "R %s %s\n"
                                   (ngit-quote-path (ngit-fast-export--anon-path (aref change 8)))
                                   (ngit-quote-path (ngit-fast-export--anon-path (aref change 0))))
                           tree-lines))
                    ((= (aref change 1) ?C)
                     (push (format "C %s %s\n"
                                   (ngit-quote-path (ngit-fast-export--anon-path (aref change 8)))
                                   (ngit-quote-path (ngit-fast-export--anon-path (aref change 0))))
                           tree-lines))
                    (t (push (ngit-fast-export--modify-command
                              repo (aref change 4) (aref change 5) (aref change 0) marks)
                             tree-lines))))))
        (when (or (null pathspecs) path-changed)
        (setq mark (format ":%d" (cl-incf ngit-fast-export--next-mark)))
        (puthash hex mark commit-mark)
        (when path-items (puthash hex mark path-commit-mark))
        (puthash destination t emitted-refs)
        (puthash hex t new-commit-ids)
        (push (concat mark " " hex "\n") exported-commit-marks)
        (push (concat mark " " hex "\n") ngit-fast-export--new-commit-marks)
        (when (or (null parent)
                  (and path-items (null parent-mark)
                       (or tag-info (not range-request))))
          (ngit--emit "reset " destination "\n"))
        (ngit--emit "commit " destination
                    "\nmark " mark "\n")
        (when ngit-fast-export--show-original-ids
          (ngit--emit "original-oid " hex "\n"))
        (let ((committer (ngit-fast-export--anon-ident
                          (ngit-header parsed "committer")))
              (author (ngit-fast-export--anon-ident (ngit-header parsed "author"))))
          (ngit--emit "author " author "\n" "committer " committer "\n"))
        (when (and (equal reencode "no") (ngit-header parsed "encoding"))
          (ngit--emit "encoding " (ngit-header parsed "encoding") "\n"))
        (ngit-fast-export--data
         (ngit-fast-export--anon-message
          (ngit-fast-export--message parsed reencode (ngit--c-hex c)) "commit"))
        (when parent-mark (ngit--emit "from " parent-mark "\n"))
        (dolist (merge-parent (cdr (ngit--c-parents c)))
          (let ((merge-mark (gethash (ngit--c-hex merge-parent) commit-mark)))
            (when merge-mark (ngit--emit "merge " merge-mark "\n"))))
        (when full-tree (ngit--emit "deleteall\n"))
        (apply #'ngit--emit (nreverse tree-lines))
        (ngit--emit "\n"))))
    (when all-refs
      (dolist (ref (ngit-list-refs repo "refs/tags/"))
        (let* ((name (car ref))
               (oid (cadr ref))
               (object (ngit-read-object repo (ngit-unhex oid)))
               (tag (and (eq (car object) 'tag)
                         (ngit-parse-commit (cdr object))))
               (target (if tag (ngit-header tag "object") oid))
               (exact-mark (gethash target commit-mark))
               (mark (if path-items
                         (ngit-fast-export--parent-mark repo path-commit-mark target)
                       exact-mark)))
          (when (and tag path-items (not exact-mark)
                     (or (null tag-filter-mode) (equal tag-filter-mode "abort")))
            (setq all-tag-error (cons oid tag)))
          (cond ((and tag (or exact-mark (equal tag-filter-mode "rewrite")))
                 (push (list tag oid target (if (equal tag-filter-mode "rewrite")
                                                (or mark target) exact-mark)) all-tag-records))
                 ((and (not tag) mark)
                 (ngit--emit "reset " (ngit-fast-export--map-ref name refspecs)
                             "\nfrom " mark "\n\n"))
                ((not tag)
                 (ngit--emit "reset " (ngit-fast-export--map-ref name refspecs)
                             "\nfrom " ngit-hash-null "\n\n")))))
      (dolist (entry (if path-items (reverse branch-tips) branch-tips))
        (let ((ref (car entry)) (hex (cdr entry))
              (mapped-ref (ngit-fast-export--map-ref (car entry) refspecs))
              (mark (if path-items
                        (ngit-fast-export--parent-mark repo path-commit-mark (cdr entry))
                      (gethash (cdr entry) commit-mark))))
          (when (if path-items
                    (not (gethash mapped-ref emitted-refs))
                  (or (null mark) (not (gethash hex new-commit-ids))
                      (not (equal ref (gethash hex branch-destination)))))
            (ngit--emit "reset " mapped-ref
                        "\nfrom " (or mark ngit-hash-null) "\n\n"))))
      (when all-tag-error
        (ngit-fast-export--tag-message
         (ngit-fast-export--message (cdr all-tag-error) reencode (car all-tag-error))
         signed-tags (car all-tag-error))
        (ngit--die "fatal: tag %s tags unexported object; use --tag-of-filtered-object=<mode> to handle it"
                   (car all-tag-error)))
      (dolist (record (nreverse all-tag-records))
        (let* ((tag (nth 0 record)) (oid (nth 1 record))
               (message (ngit-fast-export--tag-message
                         (ngit-fast-export--anon-message
                          (ngit-fast-export--message tag reencode oid) "tag")
                         signed-tags oid)))
          (ngit--emit "tag " (ngit-fast-export--map-tag-name
                              (ngit-header tag "tag") refspecs) "\n")
          (when mark-tags
            (ngit--emit "mark :" (number-to-string
                                   (cl-incf ngit-fast-export--next-mark)) "\n"))
          (ngit--emit "from " (nth 3 record) "\n")
          (when ngit-fast-export--show-original-ids
            (ngit--emit "original-oid " oid "\n"))
          (when (ngit-header tag "tagger")
            (ngit--emit "tagger " (ngit-fast-export--anon-ident
                                    (ngit-header tag "tagger")) "\n"))
          (ngit--emit (ngit-fast-export--data-text message)
                     (when (and (> (length message) 0)
                                (= (aref message (1- (length message))) ?\n)) "\n")))))
    (unless all-refs
    (when tag-info
      (let* ((tag (cdr tag-info))
             (target (ngit-header tag "object"))
             (target-mark (gethash target commit-mark))
             (message (ngit-fast-export--tag-message
                       (ngit-fast-export--anon-message
                        (ngit-fast-export--message tag reencode (car tag-info)) "tag")
                       signed-tags (car tag-info))))
        (when (and pathspecs (not target-mark)
                   (or (null tag-filter-mode) (equal tag-filter-mode "abort")))
          (ngit--die "fatal: tag %s tags unexported object; use --tag-of-filtered-object=<mode> to handle it"
                     (car tag-info)))
        (when (or target-mark (and pathspecs (equal tag-filter-mode "rewrite")))
          (unless (and pathspecs (equal tag-filter-mode "drop"))
          (ngit--emit "tag " (ngit-fast-export--map-tag-name tag-name refspecs) "\n")
          (when mark-tags
            (ngit--emit "mark :" (number-to-string
                                   (cl-incf ngit-fast-export--next-mark)) "\n"))
          (ngit--emit "from " (if (and pathspecs (equal tag-filter-mode "rewrite"))
                                   target (or target-mark target)) "\n")
          (when ngit-fast-export--show-original-ids
            (ngit--emit "original-oid " (car tag-info) "\n"))
          (when (ngit-header tag "tagger")
          (ngit--emit "tagger " (ngit-fast-export--anon-ident
                                  (ngit-header tag "tagger")) "\n"))
          (ngit-fast-export--data message)
          (when (and (> (length message) 0)
                     (= (aref message (1- (length message))) ?\n))
            (ngit--emit "\n")))))))
    (when (and tag-target (not tag-info) (gethash tag-target commit-mark)
               (not (gethash tag-target new-commit-ids)))
      (ngit--emit "reset " (ngit-fast-export--map-ref destination-ref refspecs) "\nfrom "
                  (gethash tag-target commit-mark) "\n\n"))
    (when (and pathspecs (not all-refs) (not tag-info) (not tag-target) destination-ref
               (null ngit-fast-export--new-commit-marks))
      (let* ((tip (ngit-read-ref repo destination-ref))
             (tip-mark (and tip (ngit-fast-export--parent-mark repo
                                                              path-commit-mark tip))))
        (ngit--emit "reset " (ngit-fast-export--map-ref destination-ref refspecs)
                    "\nfrom " (or tip-mark ngit-hash-null) "\n\n")))
    (when (and marks-file ngit-fast-export--new-commit-marks)
      (ngit-write-file (expand-file-name marks-file)
                       (apply #'concat exported-commit-marks)))
    (when use-done-feature (ngit--emit "done\n"))
    0)))

(provide 'ngit-fast-export)
;;; ngit-fast-export.el ends here
