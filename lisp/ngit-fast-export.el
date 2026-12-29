;;; ngit-fast-export.el --- fast-export stream writer -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-describe)
(require 'ngit-changes)

(defconst ngit-fast-export--usage
  "usage: git fast-export [<options>] <revision-range>\n\n"
  "Short usage for fast-export.")

(defun ngit-fast-export--data (data &optional delimiter)
  (ngit--emit (format "data %d\n" (string-bytes data)) data
              (when delimiter "\n")))

(defun ngit-fast-export--data-text (data)
  (concat (format "data %d\n" (string-bytes data)) data))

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
  (let ((mapped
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
             ref)))
    (if (not ngit-fast-export--anonymize) mapped
      (let* ((parts (split-string mapped "/"))
             (prefix (if (and (>= (length parts) 3) (equal (car parts) "refs"))
                         (concat (nth 0 parts) "/" (nth 1 parts) "/") "")))
        (concat prefix
                (mapconcat
                 (lambda (part)
                   (concat "ref"
                           (ngit-fast-export--anon-number ngit-fast-export--anon-refs part)))
                 (if (string-empty-p prefix) parts (nthcdr 2 parts)) "/"))))))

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
    (cond ((or (not encoding) ngit-fast-export--anonymize) message)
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
(defvar ngit-fast-export--progress nil)
(defvar ngit-fast-export--progress-count 0)
(defvar ngit-fast-export--anonymize nil)
(defvar ngit-fast-export--anon-names nil)
(defvar ngit-fast-export--anon-refs nil)
(defvar ngit-fast-export--anon-oids nil)
(defvar ngit-fast-export--anon-paths nil)
(defvar ngit-fast-export--anon-blobs nil)
(defvar ngit-fast-export--anon-messages nil)
(defvar ngit-fast-export--anon-tag-messages nil)
(defvar ngit-fast-export--anonymize-map nil)
(defvar ngit-fast-export--new-commit-marks nil)
(defvar ngit-fast-export--mark-order nil)

(defun ngit-fast-export--record-mark (mark hex)
  "Record MARK for HEX in the order it entered the mark table."
  (push (cons mark hex) ngit-fast-export--mark-order))

(defun ngit-fast-export--mark-table-slots (entries)
  "Return ENTRIES in Git fast-export's open-addressed hash-table order."
  (let ((size 1500) (count 0) (slots (make-vector 1500 nil)))
    (cl-labels ((slot-for (hex table length)
                  (let* ((first (substring hex 0 8))
                         (little (concat (substring first 6 8)
                                         (substring first 4 6)
                                         (substring first 2 4)
                                         (substring first 0 2)))
                         (slot (% (string-to-number little 16) length)))
                    (while (aref table slot)
                      (setq slot (% (1+ slot) length)))
                    slot)))
      (dolist (entry entries)
        (when (> (* (1+ count) 3) (* size 2))
          (let* ((old slots)
                 (new-size (/ (* (+ size 1000) 3) 2))
                 (new (make-vector new-size nil)))
            (dotimes (i size)
              (let ((old-entry (aref old i)))
                (when old-entry
                  (aset new (slot-for (cdr old-entry) new new-size) old-entry))))
            (setq slots new size new-size)))
        (aset slots (slot-for (cdr entry) slots size) entry)
        (cl-incf count))
      (let (ordered)
        (dotimes (i size)
          (when (aref slots i) (push (aref slots i) ordered)))
        (nreverse ordered)))))

(defun ngit-fast-export--anon-number (table key)
  (or (gethash key table)
      (let ((number (number-to-string (hash-table-count table))))
        (puthash key number table)
        number)))

(defun ngit-fast-export--anon-oid (hex)
  (if (not ngit-fast-export--anonymize) hex
    (format (format "%%0%dd" (length hex))
            (1+ (string-to-number
                 (ngit-fast-export--anon-number ngit-fast-export--anon-oids hex))))))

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
    (if (equal kind "tag")
        (let* ((table ngit-fast-export--anon-tag-messages)
               (number (gethash message table)))
          (unless number
            (setq number (number-to-string (hash-table-count table)))
            (puthash message number table))
          (format "tag message %s" number))
      (let* ((table ngit-fast-export--anon-messages)
             (number (number-to-string (hash-table-count table))))
        (puthash number t table)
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

(defun ngit-fast-export--progress-object ()
  (when ngit-fast-export--progress
    (cl-incf ngit-fast-export--progress-count)
    (when (= (% ngit-fast-export--progress-count ngit-fast-export--progress) 0)
      (ngit--emit "progress " (number-to-string ngit-fast-export--progress-count)
                  " objects\n"))))

(defun ngit-fast-export--blob (repo bin marks)
  (let ((hex (ngit-hex bin)))
    (or (gethash hex marks)
        (let* ((obj (ngit-read-object repo bin))
               (mark (format ":%d" (cl-incf ngit-fast-export--next-mark))))
          (unless (eq (car obj) 'blob)
            (ngit--die "fatal: expected blob object %s" hex))
          (puthash hex mark marks)
          (ngit-fast-export--record-mark mark hex)
          (ngit--emit "blob\nmark " mark "\n")
          (when ngit-fast-export--show-original-ids
            (ngit--emit "original-oid " hex "\n"))
          (ngit-fast-export--data
           (if ngit-fast-export--anonymize
               (format "anonymous blob %s"
                       (ngit-fast-export--anon-number ngit-fast-export--anon-blobs hex))
             (cdr obj)) t)
          (ngit-fast-export--progress-object)
          mark))))

(defun ngit-fast-export--modify-command (repo mode bin path marks)
  (format "M %o %s %s\n" mode
          (if ngit-fast-export--no-data
              (if ngit-fast-export--anonymize
                  (ngit-fast-export--anon-oid (ngit-hex bin))
                (ngit-hex bin))
            (ngit-fast-export--blob repo bin marks))
          (ngit-quote-path (ngit-fast-export--anon-path path))))

(defun ngit-fast-export--path-present-p (repo hex path-items)
  (let* ((parsed (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex hex)))))
         (tree (ngit-header parsed "tree"))
         (found nil))
    (ngit--flatten-tree repo (ngit-unhex tree) ""
                        (lambda (path _mode _bin)
                          (when (ngit-pathspec-match-p path-items path)
                            (setq found t))))
    found))

(defun ngit-fast-export--empty-commit-p (repo hex)
  (let* ((parsed (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex hex)))))
         (tree (ngit-header parsed "tree"))
         (parent (car (ngit-commit-parents repo hex)))
         (parent-tree (and parent
                           (ngit-header
                            (ngit-parse-commit
                             (cdr (ngit-read-object repo (ngit-unhex parent))))
                            "tree")))
         (empty-tree (ngit-hex (ngit-write-object repo "tree" ""))))
    (or (equal tree parent-tree)
        (and (null parent) (equal tree empty-tree)))))

(defun ngit-fast-export--topological-order (commits)
  "Order selected COMMITS parent-first, preserving input order on ties."
  (let ((seen (make-hash-table :test 'equal))
        (unique nil)
        (rank (make-hash-table :test 'equal))
        (nodes (make-hash-table :test 'equal))
        (indegree (make-hash-table :test 'equal))
        (children (make-hash-table :test 'equal))
        (ready nil) (out nil) (index 0))
    (dolist (commit commits)
      (let ((hex (ngit--c-hex commit)))
        (unless (gethash hex seen)
          (puthash hex t seen)
          (puthash hex index rank)
          (setq index (1+ index))
          (push commit unique))))
    (setq commits (nreverse unique))
    (dolist (commit commits)
      (let ((hex (ngit--c-hex commit)))
        (puthash hex commit nodes)
        (puthash hex 0 indegree)))
    (dolist (commit commits)
      (let ((hex (ngit--c-hex commit)))
        (dolist (parent (ngit--c-parents commit))
          (let ((parent-hex (ngit--c-hex parent)))
            (when (gethash parent-hex nodes)
              (puthash hex (1+ (gethash hex indegree)) indegree)
              (puthash parent-hex (cons hex (gethash parent-hex children)) children))))))
    (dolist (commit commits)
      (when (= (gethash (ngit--c-hex commit) indegree) 0)
        (setq ready (ngit-fast-export--ready-insert ready commit rank))))
    (while ready
      (let* ((commit (car ready)) (hex (ngit--c-hex commit)))
        (setq ready (cdr ready))
        (push commit out)
        (dolist (child (nreverse (gethash hex children)))
          (puthash child (1- (gethash child indegree)) indegree)
          (when (= (gethash child indegree) 0)
            (setq ready (ngit-fast-export--ready-insert
                         ready (gethash child nodes) rank))))))
    (if (= (length out) (length commits))
        (nreverse out)
      (nreverse (append out (seq-remove (lambda (c) (memq c out)) commits))))))

(defun ngit-fast-export--ready-insert (ready commit rank)
  "Insert COMMIT into READY according to RANK, preserving input tie order."
  (let ((position (gethash (ngit--c-hex commit) rank)) (previous nil) (rest ready))
    (while (and rest (< (gethash (ngit--c-hex (car rest)) rank) position))
      (setq previous rest rest (cdr rest)))
    (let ((cell (list commit)))
      (if previous (setcdr previous cell) (setq ready cell))
      (setcdr cell rest))
    ready))

(defun ngit-fast-export--tag-points-to-p (repo hex)
  (seq-some
   (lambda (ref)
     (let* ((oid (cadr ref))
            (object (ngit-read-object repo (ngit-unhex oid)))
            (tag (and (eq (car object) 'tag)
                      (ngit-parse-commit (cdr object))))
            (target (if tag (ngit-header tag "object") oid)))
       (equal target hex)))
   (ngit-list-refs repo "refs/tags/")))

(defun ngit-fast-export--tag-payload (repo tag)
  "Return the innermost tag object and its non-tag target from TAG."
  (let ((current tag) (target (ngit-header tag "object")) object)
    (setq object (ngit-read-object repo (ngit-unhex target)))
    (while (eq (car object) 'tag)
      (setq current (ngit-parse-commit (cdr object))
            target (ngit-header current "object")
            object (ngit-read-object repo (ngit-unhex target))))
    (cons current target)))

(defun ngit-fast-export--range-start (repo args)
  (let ((arg (seq-find (lambda (value) (string-match-p "\\.\\." value)) args)))
    (when arg
      (let* ((dots (string-match "\\.\\.?" arg))
             (start (if (or (null dots) (= dots 0)) "HEAD" (substring arg 0 dots))))
        (condition-case nil (ngit-rev-parse repo start) (error nil))))))

(defun ngit-fast-export--ref-info (repo args)
  "Return (DESTINATION-REF TAG-OBJECT TAG-NAME) for ARGS."
  (let* ((head (ngit-read-ref repo "HEAD"))
         (head-ref (and (stringp head) (string-prefix-p "ref: " head)
                        (substring head 5)))
         (revision
          (let ((remaining args) (positive nil))
            (while (and remaining (not (equal (car remaining) "--not")))
              (push (pop remaining) positive))
            (car (last (seq-remove (lambda (a) (equal a "--all"))
                                   (nreverse positive))))))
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
                   (ngit-parse-commit (cdr tag-object))))
         (tag-payload (and tag (ngit-fast-export--tag-payload repo tag))))
    (list (cond ((and tag-ref tag-oid (ngit-ref-read-object repo tag-oid)) tag-ref)
                ((and branch-ref (ngit-read-ref repo branch-ref)) branch-ref)
                (head-ref head-ref)
                (t "refs/heads/master"))
          (and tag (cons tag-oid (car tag-payload)))
          (and tag (ngit-header tag "tag"))
          (and tag-ref tag-oid (if tag (cdr tag-payload) tag-oid)))))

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
  (require 'ngit-paths)
  (require 'ngit-pathspec)
    (let ((no-data nil) (full-tree nil) (show-original-ids nil)
        (use-done-feature nil) (mark-tags nil) (signed-tags nil) (refspecs nil)
        (anonymize nil) (anonymize-map nil)
        (reencode "abort") (tag-filter-mode nil) (progress nil)
        (reference-excluded-parents nil)
        (fake-missing-tagger nil)
        (rename-score nil) (copy-detection nil) (copy-source-count 0) (marks-file nil)
        (import-marks-files nil) (rest nil) (pathspecs nil) (path-mode nil))
    (while args
      (let ((arg (pop args)))
      (cond (path-mode (push arg pathspecs))
            ((equal arg "--") (setq path-mode t))
            ((equal arg "--no-data") (setq no-data t))
            ((equal arg "--data") (setq no-data nil))
            ((equal arg "--fake-missing-tagger") (setq fake-missing-tagger t))
            ((equal arg "--no-fake-missing-tagger") (setq fake-missing-tagger nil))
            ((equal arg "--no-progress") (setq progress nil))
            ((equal arg "--reference-excluded-parents") (setq reference-excluded-parents t))
            ((equal arg "--no-reference-excluded-parents") (setq reference-excluded-parents nil))
            ((equal arg "--progress")
             (setq progress (string-to-number (or (pop args) (ngit--option-missing "fast-export" arg)))))
            ((string-match "\\`--progress=\\([0-9]+\\)\\'" arg)
             (setq progress (string-to-number (match-string 1 arg))))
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
            ((equal arg "--no-signed-tags") (setq signed-tags nil))
            ((string-match "\\`--refspec=\\(.+\\)\\'" arg)
             (push (match-string 1 arg) refspecs))
            ((string-match "\\`--reencode=\\(.+\\)\\'" arg)
             (setq reencode (match-string 1 arg)))
            ((string-match "\\`--tag-of-filtered-object=\\(.+\\)\\'" arg)
             (setq tag-filter-mode (match-string 1 arg)))
            ((equal arg "--no-tag-of-filtered-object") (setq tag-filter-mode nil))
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
                                      copy-detection t
                                      copy-source-count (1+ copy-source-count)))
            ((and (string-match "\\`-M\\([0-9]+\\)%?\\'" arg)
                  (<= (string-to-number (match-string 1 arg)) 100))
             (setq rename-score (* 600 (string-to-number (match-string 1 arg)))))
            (t (push arg rest)))))
    (setq args (nreverse rest)
          pathspecs (nreverse pathspecs))
  (when pathspecs
    (ngit-verify-paths repo (car pathspecs) (cdr pathspecs) nil nil))
  (when (null args)
    (ngit-fast-export--usage-error))
  (unless (or (null reencode) (member reencode '("yes" "no" "abort")))
    (ngit--die-with 129 "error: Unknown reencoding mode: %s" reencode))
  (unless (or (null signed-tags)
              (member signed-tags '("abort" "verbatim" "warn" "warn-strip" "strip")))
    (ngit--die "error: Unknown signed-tags mode: %s" signed-tags))
  (unless (or (null tag-filter-mode) (member tag-filter-mode '("abort" "drop" "rewrite")))
    (ngit-fast-export--usage-error))
  (let ((bad (seq-find (lambda (a) (and (string-prefix-p "-" a)
                                        (not (or (member a '("--all" "--reverse"
                                                             "--topo-order" "--date-order"
                                                             "--author-date-order" "--first-parent"
                                                             "--no-merges" "--not" "--branches"
                                                             "--tags"))
                                                 (string-match-p "\\`-[0-9]+\\'" a))))) args)))
    (when bad (ngit-fast-export--usage-error)))
  (let* ((ngit-fast-export--no-data no-data)
         (ngit-fast-export--show-original-ids show-original-ids)
         (ngit-fast-export--progress progress)
         (ngit-fast-export--progress-count 0)
         (ngit-fast-export--reference-excluded-parents reference-excluded-parents)
         (ngit-fast-export--anonymize anonymize)
         (ngit-fast-export--anon-names (make-hash-table :test 'equal))
         (ngit-fast-export--anon-refs (make-hash-table :test 'equal))
         (ngit-fast-export--anon-oids (make-hash-table :test 'equal))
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
         (export-all (member "--all" args))
         (export-branches (or export-all (member "--branches" args)))
         (export-tags (or export-all (member "--tags" args)))
         (all-refs (or export-branches export-tags))
         (range-request (seq-some (lambda (arg) (string-match-p "\\.\\." arg)) args))
         (use-done-feature use-done-feature)
         (branch-tips nil)
         (tag-blob-targets nil)
         (branch-destination (make-hash-table :test 'equal))
         (emitted-refs (make-hash-table :test 'equal))
         (tag-object-marks (make-hash-table :test 'equal))
         (marks (make-hash-table :test 'equal))
         (marks-file-eligible (make-hash-table :test 'equal))
         (commit-mark (make-hash-table :test 'equal))
         (path-commit-mark (make-hash-table :test 'equal))
         (imported-commits nil)
         (ngit-fast-export--new-commit-marks nil)
         (ngit-fast-export--mark-order nil)
         (new-commit-ids (make-hash-table :test 'equal))
         (all-tag-records nil)
         (all-tag-resets nil)
         (all-tag-empty-resets nil)
         (all-tag-error nil)
         (all-signed-tag-error nil)
         (walk-commits nil)
         (commits nil))
    (setq ngit-fast-export--next-mark 0)
    (when all-refs
      (when export-branches
        (dolist (prefix '("refs/heads/" "refs/remotes/"))
          (dolist (ref (ngit-list-refs repo prefix))
            (let* ((name (car ref)) (hex (cadr ref))
                   (object (ngit-read-object repo (ngit-unhex hex))))
              (when (eq (car object) 'commit)
                (push (cons name hex) branch-tips))))))
      (setq branch-tips (nreverse branch-tips))
      (when export-tags
        (dolist (ref (ngit-list-refs repo "refs/tags/"))
          (let* ((object (ngit-read-object repo (ngit-unhex (cadr ref))))
                 (tag (and (eq (car object) 'tag)
                           (ngit-parse-commit (cdr object))))
                 (payload (and tag (ngit-fast-export--tag-payload repo tag)))
                 (target (if payload (cdr payload) (cadr ref)))
                 (target-object (ngit-read-object repo (ngit-unhex target))))
            (when (eq (car target-object) 'commit)
              (setq branch-tips (append branch-tips (list (cons (car ref) target)))))
            (when (and (eq (car object) 'tag) (eq (car target-object) 'blob))
              (setq tag-blob-targets (append tag-blob-targets (list target))))))
        (dolist (ref (ngit-list-refs repo "refs/tags/"))
          (let* ((name (car ref))
                 (object (ngit-read-object repo (ngit-unhex (cadr ref)))))
            (unless (memq (car object) '(commit tag))
              (ngit-native-write-stderr
               (format "warning: %s: Unexpected object of type %s, skipping.\n"
                       (if (member "--all" args) name (substring name 10))
                       (car object)))))))
      )
    (dolist (entry (nreverse import-marks-files))
      (let ((path (expand-file-name (car entry))))
        (if (not (file-exists-p path))
            (unless (cdr entry)
              (ngit--die "fatal: could not open '%s' for reading: No such file or directory"
                         (car entry)))
          (dolist (line (split-string (ngit--read-file path) "\n" t))
            (unless (string-match "\\`:\\([0-9]+\\) \\([[:xdigit:]]+\\)\\'" line)
              (ngit--die "fatal: marks file '%s' contains invalid line" (car entry)))
            (let* ((mark (concat ":" (match-string 1 line)))
                   (hex (downcase (match-string 2 line)))
                   (obj (ngit-read-object repo (ngit-unhex hex))))
              (puthash hex mark marks)
              (unless (seq-some (lambda (entry) (equal (cdr entry) hex))
                                ngit-fast-export--mark-order)
                (ngit-fast-export--record-mark mark hex))
              (when (eq (car obj) 'commit)
                (puthash hex t marks-file-eligible)
                (puthash hex mark commit-mark)
                (push hex imported-commits))
              (setq ngit-fast-export--next-mark
                    (max ngit-fast-export--next-mark (string-to-number (substring mark 1)))))))))
    (when path-items
      (dolist (hex (nreverse imported-commits))
        (when (ngit-fast-export--path-change-p repo hex path-items)
          (puthash hex (gethash hex commit-mark) path-commit-mark))))
    (setq commits
          (let ((walk-args (copy-sequence args)))
            (unless (seq-some (lambda (option) (member option walk-args))
                              '("--date-order" "--author-date-order" "--topo-order"))
              (setq walk-args (append walk-args '("--topo-order"))))
            (unless (member "--reverse" walk-args)
              (setq walk-args (append walk-args '("--reverse"))))
            (ngit-inspect--walk
             repo (if pathspecs (append walk-args (cons "--" pathspecs)) walk-args) t))
          commits (seq-remove (lambda (c) (gethash (ngit--c-hex c) commit-mark)) commits))
    (setq walk-commits
          (if (or (member "--date-order" args) (member "--author-date-order" args)
                  (member "--topo-order" args) (member "--first-parent" args)
                  (member "--reverse" args)
                  )
              (reverse (copy-sequence commits))
            (cl-stable-sort (reverse (copy-sequence commits))
                            (lambda (left right)
                              (> (ngit--c-date left) (ngit--c-date right))))))
    (when use-done-feature (ngit--emit "feature done\n"))
    (unless (or no-data (equal tag-filter-mode "drop"))
      (dolist (blob (delete-dups tag-blob-targets))
        (ngit-fast-export--blob repo (ngit-unhex blob) marks)))
    (when all-refs
      (let ((pending (mapcar #'cdr branch-tips))
            (seen (make-hash-table :test 'equal))
            (ref-commits nil))
        (while pending
          (let ((hex (pop pending)))
            (unless (gethash hex seen)
              (puthash hex t seen)
              (let ((commit (ngit-commit hex)))
                (push commit ref-commits)
                (dolist (parent (ngit--c-parents commit))
                  (push (ngit--c-hex parent) pending))))))
        (setq walk-commits
              (cl-stable-sort (nreverse ref-commits)
                              (lambda (left right)
                                (> (ngit--c-date left) (ngit--c-date right)))))
        (dolist (entry branch-tips)
          (unless (gethash (cdr entry) branch-destination)
            (puthash (cdr entry) (car entry) branch-destination)))
        (dolist (commit walk-commits)
          (let ((ref (gethash (ngit--c-hex commit) branch-destination)))
            (when ref
              (dolist (parent (ngit--c-parents commit))
                (let ((parent-hex (ngit--c-hex parent)))
                  (unless (gethash parent-hex branch-destination)
                    (puthash parent-hex ref branch-destination)))))))))
    (dolist (c commits)
      (ngit-parse-commit-object repo c)
      (let* ((hex (ngit--c-hex c))
             (parsed (ngit-parse-commit
                      (cdr (ngit-read-object repo (ngit-unhex hex)))))
             (mark nil)
             (tree (ngit-header parsed "tree"))
             (parent (car (ngit--c-parents c)))
             (destination (or (and all-refs (gethash (ngit--c-hex c) branch-destination))
                              destination-ref))
             (parent-mark (and parent
                               (if path-items
                                   (ngit-fast-export--parent-mark
                                    repo path-commit-mark (ngit--c-hex parent))
                                 (gethash (ngit--c-hex parent) commit-mark))))
             (excluded-parent-oid
              (and ngit-fast-export--reference-excluded-parents parent
                   (not path-items) (not parent-mark)
                   (ngit-fast-export--anon-oid (ngit--c-hex parent))))
             (parent-tree (and parent
                               (ngit-header
                                (ngit-parse-commit
                                 (cdr (ngit-read-object repo (ngit-unhex (ngit--c-hex parent)))))
                                "tree")))
             (parent-parent (and parent (car (ngit--c-parents parent))))
             (parent-parent-tree
              (and parent-parent
                   (ngit-header
                    (ngit-parse-commit
                     (cdr (ngit-read-object repo (ngit-unhex (ngit--c-hex parent-parent)))))
                    "tree")))
             (ignored-copy-sources (make-hash-table :test 'equal))
             (initial-range (and parent (not parent-mark)
                                 (not ngit-fast-export--reference-excluded-parents)))
             (path-changed (and path-items
                                (ngit-fast-export--path-change-p repo hex path-items)))
             (ordered-lines nil)
             (copy-source-paths (make-hash-table :test 'equal)))
        (when (and copy-detection parent-parent-tree)
          (require 'ngit-rename)
          (dolist (previous-change
                   (ngit-diffcore-rename
                    repo (ngit-diff-trees repo (ngit-unhex parent-parent-tree)
                                          (ngit-unhex parent-tree))))
            (when (and (= (aref previous-change 1) ?R)
                       (< (aref previous-change 9) ngit-max-score))
              (puthash (aref previous-change 0) t ignored-copy-sources))))
        ;; Emit unique blobs first, as required by fast-import.
        (when (or (null path-items) path-changed)
        (if (or full-tree initial-range)
            (ngit--flatten-tree
             repo (ngit-unhex tree) ""
             (lambda (path mode bin)
               (when (or (null path-items) (ngit-pathspec-match-p path-items path))
                 (push (ngit-fast-export--modify-command repo mode bin path marks) ordered-lines))))
          (let ((changes (ngit-diff-trees repo
                                          (and parent-tree (ngit-unhex parent-tree))
                                          (ngit-unhex tree))))
            (when (and copy-detection (<= copy-source-count 1))
              (dolist (change changes)
                (when (and (= (aref change 1) ?M)
                           (equal (aref change 3) (aref change 5)))
                  (puthash (aref change 0) t ignored-copy-sources))))
            (when rename-score
              (require 'ngit-rename)
              (let (copy-sources)
                (when (and copy-detection (> copy-source-count 1) parent-tree)
                  (ngit--flatten-tree
                   repo (ngit-unhex parent-tree) ""
                   (lambda (path mode bin)
                     (unless (seq-some (lambda (change) (equal path (aref change 0))) changes)
                       (let ((source (vector path ?M mode bin mode bin nil nil nil nil)))
                         (push (vector (ngit--spec path mode bin) source 1) copy-sources))))))
                (setq changes
                      (ngit-diffcore-rename repo changes nil rename-score copy-detection
                                            copy-sources nil
                                            ignored-copy-sources))))
            (when path-items
              (let ((excluded-renames (make-hash-table :test 'equal)) selected)
                (dolist (change changes)
                  (when (and (= (aref change 1) ?C)
                             (ngit-pathspec-match-p path-items (aref change 0)))
                    (puthash (aref change 8) t copy-source-paths)))
                (dolist (change changes)
                  (let* ((destination-match (ngit-pathspec-match-p path-items (aref change 0)))
                         (source-match (and (memq (aref change 1) '(?R ?C))
                                            (ngit-pathspec-match-p path-items (aref change 8)))))
                    (cond (destination-match (push change selected))
                          ((and source-match (= (aref change 1) ?R))
                           (if (gethash (aref change 8) copy-source-paths)
                               (puthash (aref change 8) t excluded-renames)
                             (push (vector (aref change 8) ?D (aref change 2)
                                           (aref change 3) 0 nil nil nil nil) selected))))))
                (setq changes (nreverse selected))
                (maphash
                 (lambda (source _)
                   (let (last-copy)
                     (dolist (change changes)
                       (when (and (= (aref change 1) ?C)
                                  (equal (aref change 8) source))
                         (setq last-copy change)))
                     (when last-copy (aset last-copy 1 ?R))))
                 excluded-renames)))
            (if (seq-some (lambda (change) (= (aref change 1) ?C)) changes)
                (setq changes
                      (append
                       (cl-stable-sort
                        (seq-filter (lambda (change) (= (aref change 1) ?R)) changes)
                        (lambda (left right) (string< (aref left 8) (aref right 8))))
                       (cl-stable-sort
                        (seq-filter (lambda (change) (= (aref change 1) ?C)) changes)
                        (lambda (left right) (string< (aref left 0) (aref right 0))))
                       (cl-stable-sort
                        (seq-remove (lambda (change) (memq (aref change 1) '(?C ?R))) changes)
                        (lambda (left right) (string< (aref left 0) (aref right 0))))))
              (when (or (seq-some (lambda (change) (= (aref change 1) ?R)) changes)
                        (and rename-score (not copy-detection)))
                (setq changes
                      (cl-stable-sort changes
                                      (lambda (left right)
                                        (string< (if (= (aref left 1) ?R)
                                                     (aref left 8) (aref left 0))
                                                 (if (= (aref right 1) ?R)
                                                     (aref right 8) (aref right 0))))))))
            (when (and copy-detection
                       (not (seq-some (lambda (change)
                                        (memq (aref change 1) '(?C ?R))) changes)))
              (let ((placed (make-hash-table :test 'eq)) ordered)
                (dolist (change changes)
                  (unless (gethash change placed)
                    (push change ordered)
                    (puthash change t placed)
                    (when (= (aref change 1) ?T)
                      (dolist (candidate changes)
                        (when (and (= (aref candidate 1) ?A)
                                   (equal (aref change 3) (aref candidate 5)))
                          (push candidate ordered)
                          (puthash candidate t placed))))))
                (setq changes (nreverse ordered))))
            (dolist (change changes)
              (when (and (= (aref change 1) ?C) (aref change 8))
                (puthash (aref change 8) t copy-source-paths)))
            (dolist (change changes)
              (cond ((= (aref change 1) ?D)
                     (push (concat "D " (ngit-quote-path
                                          (ngit-fast-export--anon-path (aref change 0))) "\n")
                           ordered-lines))
                    ((= (aref change 1) ?R)
                     (when (and (not no-data)
                                (eq (car (ngit-read-object repo
                                                          (aref change 5))) 'blob))
                       (ngit-fast-export--blob repo (aref change 5) marks))
                     (push (format "R %s %s\n"
                                   (ngit-quote-path (ngit-fast-export--anon-path (aref change 8)))
                                   (ngit-quote-path (ngit-fast-export--anon-path (aref change 0))))
                           ordered-lines)
                     (when (or (/= (aref change 2) (aref change 4))
                               (not (equal (aref change 3) (aref change 5))))
                       (push (ngit-fast-export--modify-command
                              repo (aref change 4) (aref change 5) (aref change 0) marks)
                             ordered-lines)))
                    ((= (aref change 1) ?C)
                     (when (and (not no-data)
                                (eq (car (ngit-read-object repo
                                                          (aref change 5))) 'blob))
                       (ngit-fast-export--blob repo (aref change 5) marks))
                     (push (format "C %s %s\n"
                                   (ngit-quote-path (ngit-fast-export--anon-path (aref change 8)))
                                   (ngit-quote-path (ngit-fast-export--anon-path (aref change 0))))
                           ordered-lines)
                     (when (or (/= (aref change 2) (aref change 4))
                               (not (equal (aref change 3) (aref change 5))))
                       (push (ngit-fast-export--modify-command
                              repo (aref change 4) (aref change 5) (aref change 0) marks)
                             ordered-lines)))
                    (t (push (ngit-fast-export--modify-command
                              repo (aref change 4) (aref change 5) (aref change 0) marks)
                             ordered-lines)))))))
        (when (or (null pathspecs) path-changed)
        ;; Git does not inspect commit encodings for path-filtered commits.
        ;; For included commits it validates after their blobs, before headers.
        (ngit-fast-export--message parsed reencode hex)
        (setq destination (ngit-fast-export--map-ref destination refspecs))
        (setq mark (format ":%d" (cl-incf ngit-fast-export--next-mark)))
        (puthash hex mark marks)
        (ngit-fast-export--record-mark mark hex)
        (puthash hex mark commit-mark)
        (puthash hex t marks-file-eligible)
        (when path-items (puthash hex mark path-commit-mark))
        (puthash destination mark emitted-refs)
        (puthash hex t new-commit-ids)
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
        (when (and (equal reencode "no") (not ngit-fast-export--anonymize)
                   (ngit-header parsed "encoding"))
          (ngit--emit "encoding " (ngit-header parsed "encoding") "\n"))
        (ngit-fast-export--data
         (ngit-fast-export--anon-message
          (ngit-fast-export--message parsed reencode (ngit--c-hex c)) "commit"))
        (when parent-mark (ngit--emit "from " parent-mark "\n"))
        (when (and ngit-fast-export--reference-excluded-parents parent
                   (not path-items) (not parent-mark))
          (ngit--emit "from " excluded-parent-oid "\n"))
        (dolist (merge-parent (cdr (ngit--c-parents c)))
          (let ((merge-mark (gethash (ngit--c-hex merge-parent) commit-mark)))
            (when merge-mark (ngit--emit "merge " merge-mark "\n"))))
        (when full-tree (ngit--emit "deleteall\n"))
        (apply #'ngit--emit (nreverse ordered-lines))
        (ngit--emit "\n")
        (ngit-fast-export--progress-object))))
    (when all-refs
      (when export-tags
      (dolist (ref (ngit-list-refs repo "refs/tags/"))
        (let* ((name (car ref))
               (oid (cadr ref))
               (object (ngit-read-object repo (ngit-unhex oid)))
               (outer-tag (and (eq (car object) 'tag)
                               (ngit-parse-commit (cdr object))))
               (direct-target (and outer-tag (ngit-header outer-tag "object")))
               (nested-tag (and direct-target
                                (eq (car (ngit-read-object repo (ngit-unhex direct-target))) 'tag)))
               (payload (and outer-tag
                             (ngit-fast-export--tag-payload repo outer-tag)))
               (tag (car payload))
               (target (if payload (cdr payload) oid))
               (target-object (and target
                                   (ngit-read-object repo (ngit-unhex target))))
               (target-date (and (eq (car target-object) 'commit)
                                 (ngit--c-date (ngit-commit target))))
               (exact-mark (gethash target marks))
               (unexpected (not (memq (car object) '(commit tag))))
               (mark (or exact-mark
                         (ngit-fast-export--parent-mark
                          repo (if path-items path-commit-mark commit-mark) target))))
          (when (and outer-tag (equal signed-tags "abort")
                     (string-match-p
                      "-----BEGIN PGP SIGNATURE-----"
                      (ngit-fast-export--message outer-tag reencode oid)))
            (setq all-signed-tag-error (or all-signed-tag-error (cons oid outer-tag))))
          (when (and (or (and nested-tag (not mark-tags))
                         (and tag path-items (or (not mark) (not exact-mark))))
                     (or (null tag-filter-mode) (equal tag-filter-mode "abort")))
            (let ((nested-mark
                   (and nested-tag exact-mark
                        (or (not path-items) (not reference-excluded-parents)))))
              (when (or (null all-tag-error)
                        (and nested-mark (not (nth 4 all-tag-error)))
                        (and (not (nth 4 all-tag-error))
                             (or (not (nth 3 all-tag-error))
                                 (and target-date (> target-date (nth 3 all-tag-error)))))
                        (and nested-mark (nth 4 all-tag-error)
                             (not (equal oid (car all-tag-error)))))
                (setq all-tag-error
                      (list oid tag (substring name 10) target-date nested-mark)))))
          (cond (unexpected nil)
                ((and tag
                      (or exact-mark
                          (and (not (equal tag-filter-mode "drop"))
                               (or mark-tags
                                   (and mark (equal tag-filter-mode "rewrite"))))))
                 (if (and nested-tag mark-tags)
                     (progn
                       (push (list outer-tag oid direct-target nil
                                   (ngit-header outer-tag "tag")
                                   (substring name 10) 'nested-outer)
                             all-tag-records)
                       (push (list tag direct-target target mark
                                   (substring name 10)
                                   (substring name 10) nil)
                             all-tag-records))
                       (push (list tag oid target
                                   (if (equal tag-filter-mode "rewrite")
                                                  (or mark target) (or exact-mark mark))
                               (and outer-tag (ngit-header outer-tag "tag"))
                               (substring name 10) nested-tag direct-target)
                         all-tag-records)))
                ((and (or (not tag)
                          (and (equal tag-filter-mode "rewrite")
                               (not mark-tags) (not mark) (not exact-mark)))
                      (not (and mark (equal mark (gethash name emitted-refs))))
                      (or (not (equal name (gethash target branch-destination)))
                          (not (gethash target commit-mark))))
                 (push (cons name (or mark ngit-hash-null))
                       (if tag all-tag-empty-resets all-tag-resets)))))))
      (dolist (reset all-tag-resets)
        (ngit--emit "reset " (ngit-fast-export--map-ref (car reset) refspecs)
                    "\nfrom " (cdr reset) "\n\n")
        (unless (equal (cdr reset) ngit-hash-null)
          (ngit-fast-export--progress-object)))
      (dolist (entry (if path-items (reverse branch-tips) branch-tips))
        (let* ((ref (car entry)) (hex (cdr entry))
              (tag-ref-p (string-prefix-p "refs/tags/" ref))
              (mapped-ref (and (not tag-ref-p)
                               (ngit-fast-export--map-ref ref refspecs)))
              (mark (or (gethash (cdr entry) commit-mark)
                        (and path-items
                             (ngit-fast-export--parent-mark repo path-commit-mark (cdr entry))))))
          (when (and (not tag-ref-p)
                     (if path-items
                         (and (not (gethash mapped-ref emitted-refs))
                              (or (null mark) (not (gethash hex new-commit-ids))
                                  (not (equal ref (gethash hex branch-destination)))))
                       (or (null mark) (not (gethash hex new-commit-ids))
                           (not (equal ref (gethash hex branch-destination))))))
            (ngit--emit "reset " mapped-ref
                        "\nfrom " (or mark ngit-hash-null) "\n\n"))))
      (when export-tags
      (dolist (record
               (seq-remove
                (lambda (record)
                  (let ((emitted-mark
                         (gethash
                          (ngit-fast-export--map-ref
                           (concat "refs/tags/"
                                   (or (nth 4 record) (nth 5 record))) refspecs)
                          emitted-refs)))
                    (or (and emitted-mark (not (equal emitted-mark (nth 3 record))))
                        (and all-tag-error
                             (equal (nth 1 record) (car all-tag-error))
                             (not (nth 4 all-tag-error)))
                        (and all-tag-error (not (nth 4 all-tag-error))
                             (nth 3 all-tag-error)
                             (let* ((target (nth 2 record))
                                    (object (ngit-read-object repo (ngit-unhex target)))
                                    (date (and (eq (car object) 'commit)
                                               (ngit--c-date (ngit-commit target)))))
                               (or (null date) (<= date (nth 3 all-tag-error))))))))
                all-tag-records))
        (let* ((tag (nth 0 record)) (oid (nth 1 record))
               (nested-tag (nth 6 record))
               (message (ngit-fast-export--tag-message
                         (ngit-fast-export--anon-message
                          (ngit-fast-export--message tag reencode oid) "tag")
                         signed-tags oid)))
          (when (eq nested-tag 'nested-outer)
            (ngit--emit "reset "
                        (ngit-fast-export--map-ref
                         (concat "refs/tags/" (nth 5 record)) refspecs)
                        "\nfrom " ngit-hash-null "\n\n"))
          (when (and (not no-data)
                     (eq (car (ngit-read-object repo (ngit-unhex (nth 2 record)))) 'blob))
            (ngit-fast-export--blob repo (ngit-unhex (nth 2 record)) marks))
          (ngit--emit "tag " (ngit-fast-export--map-tag-name
                              (or (nth 4 record) (ngit-header tag "tag") (nth 5 record)) refspecs) "\n")
          (when mark-tags
            (let ((tag-mark (format ":%d" (cl-incf ngit-fast-export--next-mark))))
              (puthash oid tag-mark tag-object-marks)
              (ngit-fast-export--record-mark tag-mark oid)
              (ngit--emit "mark " tag-mark "\n")))
          (ngit--emit "from " (or (gethash (nth 2 record) tag-object-marks)
                                  (nth 3 record)) "\n")
          (when ngit-fast-export--show-original-ids
            (ngit--emit "original-oid "
                        (if (and nested-tag (nth 7 record)) (nth 7 record) oid) "\n"))
          (when (ngit-header tag "tagger")
            (ngit--emit "tagger " (ngit-fast-export--anon-ident
                                    (ngit-header tag "tagger")) "\n"))
          (ngit--emit (ngit-fast-export--data-text message) "\n")
          (when (and nested-tag (not mark-tags)
                     (equal tag-filter-mode "rewrite"))
            (ngit--die "fatal: Error: Cannot export nested tags unless --mark-tags is specified."))
          (when (and all-tag-error (equal oid (car all-tag-error)))
            (ngit--die "fatal: tag %s tags unexported object; use --tag-of-filtered-object=<mode> to handle it"
                       oid))))))
      (dolist (reset (nreverse all-tag-empty-resets))
        (ngit--emit "reset " (ngit-fast-export--map-ref (car reset) refspecs)
                    "\nfrom " (cdr reset) "\n\n")
        (unless (equal (cdr reset) ngit-hash-null)
          (ngit-fast-export--progress-object)))
      (when all-tag-error
        (let ((oid (car all-tag-error)) (tag (cadr all-tag-error))
              (name (caddr all-tag-error)))
          (when tag
            (ngit-fast-export--tag-message
             (ngit-fast-export--message tag reencode oid) signed-tags oid))
          (ngit--die "fatal: tag %s tags unexported object; use --tag-of-filtered-object=<mode> to handle it"
                     oid)))
      (when all-signed-tag-error
        (ngit-fast-export--tag-message
         (ngit-fast-export--message (cdr all-signed-tag-error) reencode
                                   (car all-signed-tag-error))
         signed-tags (car all-signed-tag-error)))
    (unless all-refs
    (when tag-info
      (let* ((tag (cdr tag-info))
             (outer-object (ngit-read-object repo (ngit-unhex (car tag-info))))
             (outer-parsed (and (eq (car outer-object) 'tag)
                                (ngit-parse-commit (cdr outer-object))))
             (direct-target (and outer-parsed (ngit-header outer-parsed "object")))
             (nested-tag (and direct-target
                              (eq (car (ngit-read-object repo
                                                        (ngit-unhex direct-target))) 'tag)))
             (target (ngit-header tag "object"))
             (target-mark (or (gethash target commit-mark)
                              (and path-items (equal tag-filter-mode "rewrite")
                                   (ngit-fast-export--parent-mark
                                    repo path-commit-mark tag-target))))
             (message (ngit-fast-export--tag-message
                       (ngit-fast-export--anon-message
                        (ngit-fast-export--message tag reencode (car tag-info)) "tag")
                       signed-tags (car tag-info))))
        (when (and pathspecs (not target-mark)
                   (or (null tag-filter-mode) (equal tag-filter-mode "abort")))
          (ngit--die "fatal: tag %s tags unexported object; use --tag-of-filtered-object=<mode> to handle it"
                     (car tag-info)))
        (when target-mark
          (ngit--emit "tag " (ngit-fast-export--map-tag-name tag-name refspecs) "\n")
          (when mark-tags
            (ngit--emit "mark :" (number-to-string
                                   (cl-incf ngit-fast-export--next-mark)) "\n"))
          (ngit--emit "from " target-mark "\n")
          (when ngit-fast-export--show-original-ids
            (ngit--emit "original-oid " (car tag-info) "\n"))
          (when (ngit-header tag "tagger")
            (ngit--emit "tagger " (ngit-fast-export--anon-ident
                                    (ngit-header tag "tagger")) "\n"))
          (ngit-fast-export--data message)
          (ngit--emit "\n")
          )
        (when (and nested-tag
                   (or (null tag-filter-mode) (equal tag-filter-mode "abort")))
          (ngit--die "fatal: tag %s tags unexported object; use --tag-of-filtered-object=<mode> to handle it"
                     (car tag-info)))
        (when (and pathspecs (not target-mark) (equal tag-filter-mode "rewrite"))
          (ngit--emit "reset " (ngit-fast-export--map-ref destination-ref refspecs)
                      "\nfrom " ngit-hash-null "\n\n")))))
    (let ((tag-mark (and tag-target
                         (or (and path-items
                                  (ngit-fast-export--parent-mark
                                   repo path-commit-mark tag-target))
                             (gethash tag-target commit-mark)))))
      (when (and tag-mark destination-ref (not tag-info)
                 (not (gethash tag-target new-commit-ids))
                 (not (gethash (ngit-fast-export--map-ref destination-ref refspecs)
                               emitted-refs)))
        (ngit--emit "reset " (ngit-fast-export--map-ref destination-ref refspecs) "\nfrom "
                    tag-mark "\n\n")))
    (when (and pathspecs (not all-refs) (not tag-info) (not tag-target) destination-ref
               (null ngit-fast-export--new-commit-marks))
      (let* ((tip (ngit-read-ref repo destination-ref))
             (range-start (and range-request (ngit-fast-export--range-start repo args)))
             (tip-mark
              (and tip
                   (if (and range-start
                            (or (ngit-fast-export--path-present-p repo range-start path-items)
                                (ngit-fast-export--tag-points-to-p repo range-start)))
                       (ngit-fast-export--parent-mark repo commit-mark tip)
                     (ngit-fast-export--parent-mark repo path-commit-mark tip)))))
        (ngit--emit "reset " (ngit-fast-export--map-ref destination-ref refspecs)
                    "\nfrom " (or tip-mark ngit-hash-null) "\n\n")))
    (when (and range-request (not pathspecs) (not all-refs) destination-ref
               (null ngit-fast-export--new-commit-marks)
               (not (gethash (ngit-fast-export--map-ref destination-ref refspecs)
                             emitted-refs)))
      (ngit--emit "reset " (ngit-fast-export--map-ref destination-ref refspecs)
                  "\nfrom " (or (and reference-excluded-parents
                                    (ngit-read-ref repo destination-ref))
                               ngit-hash-null) "\n\n"))
    (when (and (null commits) (not all-refs) (not pathspecs) destination-ref
               (null ngit-fast-export--new-commit-marks)
               (not (gethash (ngit-fast-export--map-ref destination-ref refspecs)
                             emitted-refs))
               (not range-request))
      (let ((tip (and reference-excluded-parents (ngit-read-ref repo destination-ref))))
        (ngit--emit "reset " (ngit-fast-export--map-ref destination-ref refspecs)
                    "\nfrom " (or tip ngit-hash-null) "\n\n")))
    (when (and marks-file ngit-fast-export--mark-order)
      (ngit-write-file
       (expand-file-name marks-file)
       (apply #'concat
              (mapcar (lambda (entry) (concat (car entry) " " (cdr entry) "\n"))
                      (seq-filter (lambda (entry)
                                    (gethash (cdr entry) marks-file-eligible))
                      (ngit-fast-export--mark-table-slots
                       (nreverse ngit-fast-export--mark-order)))))))
    (when use-done-feature (ngit--emit "done\n"))
    0)))

(provide 'ngit-fast-export)
;;; ngit-fast-export.el ends here
