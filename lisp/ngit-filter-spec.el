;;; ngit-filter-spec.el --- object filters for partial clone -*- lexical-binding: t; -*-

;; One place parses a filter spec, prints it as Git records it, and decides
;; which objects it keeps.  The client, the server and rev-list share it.

(require 'ngit-pack)
(require 'ngit-match)

(defconst ngit-filter-spec--reserved "~`!@#$^&*()[]{}\\;'\",<>?"
  "Characters Git refuses unescaped in a combine: sub-filter.")

(defun ngit-filter-spec--invalid (text)
  (ngit--die "fatal: invalid filter-spec '%s'" text))

(defun ngit-filter-spec--decode (text)
  "Decode the %XX escapes of TEXT."
  (let ((pos 0) parts)
    (while (string-match "%\\([0-9A-Fa-f][0-9A-Fa-f]\\)" text pos)
      (push (substring text pos (match-beginning 0)) parts)
      (push (unibyte-string (string-to-number (match-string 1 text) 16)) parts)
      (setq pos (match-end 0)))
    (push (substring text pos) parts)
    (apply #'concat (nreverse parts))))

(defun ngit-filter-spec--encode (text)
  "Escape TEXT so that it can be one part of a combine: spec."
  (mapconcat (lambda (c)
               (if (or (<= c 32) (memq c '(?% ?+))
                       (seq-contains-p ngit-filter-spec--reserved c))
                   (format "%%%02x" c)
                 (char-to-string c)))
             text ""))

(defun ngit-filter-spec-parse (text)
  "Parse the filter spec TEXT, or stop with Git's message.
The result is (blob-none), (blob-limit N), (tree DEPTH), (type SYMBOL)
(sparse NAME) or (combine SPEC...)."
  (cond
   ((equal text "blob:none") '(blob-none))
   ((string-prefix-p "blob:limit=" text)
    (unless (string-match "\\`blob:limit=\\([0-9]+\\)\\([kKmMgG]?\\)\\'" text)
      (ngit-filter-spec--invalid text))
    (let ((unit (assoc (downcase (match-string 2 text)) '(("k" . 10) ("m" . 20) ("g" . 30)))))
      (list 'blob-limit (* (string-to-number (match-string 1 text))
                           (ash 1 (or (cdr unit) 0))))))
   ((string-prefix-p "tree:" text)
    (unless (string-match "\\`tree:[0-9]+\\'" text)
      (ngit--die "fatal: expected 'tree:<depth>'"))
    (list 'tree (string-to-number (substring text 5))))
   ((string-prefix-p "object:type=" text)
    (let ((type (substring text 12)))
      (unless (member type '("blob" "tree" "commit" "tag"))
        (ngit--die "fatal: '%s' for 'object:type=<type>' is not a valid object type" type))
      (list 'type (intern type))))
   ;; Only the side that filters looks the blob up.
   ((string-prefix-p "sparse:oid=" text) (list 'sparse (substring text 11)))
   ((string-prefix-p "sparse:path=" text)
    (ngit--die "fatal: sparse:path filters support has been dropped"))
   ((string-prefix-p "combine:" text)
    (let ((body (substring text 8)))
      (when (string-empty-p body) (ngit--die "fatal: expected something after combine:"))
      (cons 'combine
            (mapcar (lambda (part)
                      (dotimes (i (length part))
                        (when (seq-contains-p ngit-filter-spec--reserved (aref part i))
                          (ngit--die "fatal: must escape char in sub-filter-spec: '%c'"
                                     (aref part i))))
                      (ngit-filter-spec-parse (ngit-filter-spec--decode part)))
                    (split-string body "+")))))
   (t (ngit-filter-spec--invalid text))))

(defun ngit-filter-spec-add (old text)
  "Add the command line filter TEXT to OLD (nil for none).
Return the spec in the form Git records: a single size limit is written
out in bytes, and repeated options become one combine: spec."
  (let ((parsed (ngit-filter-spec-parse text)))
    (cond ((null old) (if (eq (car parsed) 'blob-limit)
                          (format "blob:limit=%d" (cadr parsed))
                        text))
          (t (concat (if (string-prefix-p "combine:" old) old
                       (concat "combine:" (ngit-filter-spec--encode
                                           (if (string-prefix-p "blob:limit=" old)
                                               (ngit-filter-spec--shorten old)
                                             old))))
                     "+" (ngit-filter-spec--encode text))))))

(defun ngit-filter-spec--shorten (spec)
  "Write the byte count of the blob:limit SPEC with a unit, as typed."
  (let ((size (string-to-number (substring spec 11))) (unit ""))
    (dolist (u '("k" "m" "g"))
      (when (and (> size 0) (= 0 (% size 1024)))
        (setq size (/ size 1024) unit u)))
    (format "blob:limit=%d%s" size unit)))

(defun ngit-filter-spec-kinds (spec)
  "Return the uploadpackfilter section names that SPEC needs."
  (pcase (car spec)
    ('blob-none '("blob:none"))
    ('blob-limit '("blob:limit"))
    ('tree '("tree"))
    ('type '("object:type"))
    ('sparse '("sparse:oid"))
    ('combine (cons "combine" (apply #'append (mapcar #'ngit-filter-spec-kinds (cdr spec)))))))

(defun ngit-filter-spec-depth (spec)
  "Return the largest tree depth SPEC asks for, or nil."
  (pcase (car spec)
    ('tree (cadr spec))
    ('combine (let (most)
                (dolist (sub (cdr spec) most)
                  (let ((depth (ngit-filter-spec-depth sub)))
                    (when (and depth (or (null most) (> depth most)))
                      (setq most depth))))))))

(defun ngit-filter-spec--sparse-specs (spec)
  "Return all sparse:oid subfilters in SPEC."
  (pcase (car spec)
    ('sparse (list spec))
    ('combine (apply #'append (mapcar #'ngit-filter-spec--sparse-specs (cdr spec))))
    (_ nil)))

(defun ngit-filter-spec--sparse-match-p (patterns path)
  "Whether sparse PATTERNS include PATH."
  (let ((included nil))
    (dolist (raw patterns)
      (let* ((line (string-remove-suffix "\r" raw))
             (exclude (string-prefix-p "!" line))
             (pattern (if exclude (substring line 1) line))
             (anchored (string-prefix-p "/" pattern))
             (directory (string-suffix-p "/" pattern))
             (pattern (string-remove-prefix "/" (string-remove-suffix "/" pattern)))
             (basename (file-name-nondirectory path))
             (match (and (not (string-empty-p pattern))
                         (or (and directory
                                  (or (equal path pattern)
                                      (string-prefix-p (concat pattern "/") path)))
                             (ngit-wildmatch pattern (if (and (not anchored)
                                                               (not (string-match-p "/" pattern)))
                                                          basename path)
                                             t nil)))))
        (when match (setq included (not exclude)))))
    included))

(defun ngit-filter-spec--sparse-patterns (repo name)
  "Return the sparse-checkout patterns stored in NAME in REPO."
  (let* ((hex (if (ngit-hex-p name ngit-hash-hex) (downcase name)
                (ngit--die "fatal: invalid sparse filter object '%s'" name)))
         (object (and (ngit-object-exists-p repo (ngit-unhex hex))
                      (ngit-read-object repo (ngit-unhex hex)))))
    (unless object (ngit--die "fatal: sparse filter object '%s' is missing" name))
    (unless (eq (car object) 'blob)
      (ngit--die "fatal: sparse filter object '%s' is not a blob" name))
    (split-string (decode-coding-string (cdr object) 'utf-8-unix) "\n" nil)))

(defun ngit-filter-spec--sparse-kept (repo objects provided spec)
  "Return a set of objects kept by sparse SPEC over OBJECTS and PROVIDED."
  (let* ((patterns (ngit-filter-spec--sparse-patterns repo (cadr spec)))
         (kept (make-hash-table :test 'equal))
         (visited (make-hash-table :test 'equal)))
    ;; The client needs the pattern blob to evaluate the promised object set.
    (puthash (cadr spec) t kept)
    (letrec ((walk-tree
              (lambda (tree prefix)
                (unless (gethash (cons tree prefix) visited)
                  (puthash (cons tree prefix) t visited)
                  (puthash tree t kept)
                  (let ((obj (ngit-read-object repo (ngit-unhex tree))))
                    (when (eq (car obj) 'tree)
                      (dolist (entry (ngit-parse-tree (cdr obj)))
                        (let* ((mode (car entry)) (path (concat prefix (cadr entry)))
                               (oid (ngit-hex (nth 2 entry))))
                          (if (equal mode "40000")
                              (funcall walk-tree oid (concat path "/"))
                            (when (ngit-filter-spec--sparse-match-p patterns path)
                              (puthash oid t kept)))))))))))
      (dolist (oid (append objects provided))
        (when (and oid (ngit-object-exists-p repo (ngit-unhex oid)))
          (let* ((obj (ngit-read-object repo (ngit-unhex oid)))
                 (tree (cond ((eq (car obj) 'tree) oid)
                             ((eq (car obj) 'commit)
                              (ngit-header (ngit-parse-commit (cdr obj)) "tree")))))
            (when tree (funcall walk-tree tree ""))))))
    kept))

(defun ngit-filter-spec--keep-p (spec type size depth &optional sparse-sets oid path)
  "Non-nil when SPEC keeps an object of TYPE, SIZE bytes, at tree DEPTH.
SIZE is a function, called only when a limit needs it."
  (pcase (car spec)
    ('blob-none (not (eq type 'blob)))
    ('blob-limit (or (not (eq type 'blob))
                     (let ((bytes (funcall size))) (and bytes (< bytes (cadr spec))))))
    ('tree (or (memq type '(commit tag)) (< depth (cadr spec))))
    ('type (eq type (cadr spec)))
    ('sparse
     (or (memq type '(commit tag tree))
         (let ((set (and sparse-sets (gethash (cadr spec) sparse-sets))))
           (and set (if (hash-table-p set) (gethash oid set)
                      (and path (ngit-filter-spec--sparse-match-p set path)))))))
    ('combine (seq-every-p (lambda (sub)
                             (ngit-filter-spec--keep-p sub type size depth sparse-sets oid path))
                           (cdr spec)))))

(defun ngit-filter-spec--depths (repo objects provided)
  "Map each tree and blob of OBJECTS to its smallest depth below a root.
The walk starts at the trees of the commits and at the PROVIDED objects."
  (let ((depths (make-hash-table :test 'equal)) pending)
    (dolist (oid provided) (push (cons oid 0) pending))
    (dolist (oid objects)
      (let ((object (and (ngit-object-exists-p repo (ngit-unhex oid))
                         (ngit-read-object repo (ngit-unhex oid)))))
        (when (eq (car object) 'commit)
          (push (cons (ngit-header (ngit-parse-commit (cdr object)) "tree") 0) pending))))
    (while pending
      (pcase-let ((`(,oid . ,depth) (pop pending)))
        (let ((previous (gethash oid depths)))
          (when (or (null previous) (< depth previous))
            (puthash oid depth depths)
            (when (ngit-object-exists-p repo (ngit-unhex oid))
              (let ((object (ngit-read-object repo (ngit-unhex oid))))
                (when (eq (car object) 'tree)
                  (dolist (link (ngit-object-links object))
                    (push (cons (cdr link) (1+ depth)) pending)))))))))
    depths))

(defun ngit-filter-spec-apply (repo objects provided spec &optional types)
  "Split OBJECTS (hex names) by SPEC into (KEPT . OMITTED), in order.
PROVIDED objects, named by the request, are always kept.  TYPES, when
given, maps names to types so that missing objects can be judged."
  (let ((depths (and (ngit-filter-spec-depth spec)
                     (ngit-filter-spec--depths repo objects provided)))
        (sparse-sets (make-hash-table :test 'equal))
        (named (make-hash-table :test 'equal))
        kept omitted)
    (dolist (sparse (ngit-filter-spec--sparse-specs spec))
      (unless (gethash (cadr sparse) sparse-sets)
        (puthash (cadr sparse)
                 (ngit-filter-spec--sparse-kept repo objects provided sparse)
                 sparse-sets)))
    (dolist (oid provided) (puthash oid t named))
    (dolist (oid objects)
      (let (object)
        (let* ((load (lambda ()
                       (or object
                           (and (ngit-object-exists-p repo (ngit-unhex oid))
                                (setq object (ngit-read-object repo (ngit-unhex oid)))))))
               (type (or (and types (gethash oid types)) (car (funcall load)))))
          (if (or (gethash oid named)
                  (ngit-filter-spec--keep-p
                   spec type (lambda () (let ((o (funcall load))) (and o (length (cdr o)))))
                   (if depths (gethash oid depths 0) 0) sparse-sets oid))
              (push oid kept)
            (push oid omitted)))))
    (cons (nreverse kept) (nreverse omitted))))

(provide 'ngit-filter-spec)
;;; ngit-filter-spec.el ends here
