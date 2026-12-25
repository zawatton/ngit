;;; ngit-filter-spec.el --- object filters for partial clone -*- lexical-binding: t; -*-

;; One place parses a filter spec, prints it as Git records it, and decides
;; which objects it keeps.  The client, the server and rev-list share it.

(require 'ngit-pack)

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

(defun ngit-filter-spec--keep-p (spec type size depth)
  "Non-nil when SPEC keeps an object of TYPE, SIZE bytes, at tree DEPTH.
SIZE is a function, called only when a limit needs it."
  (pcase (car spec)
    ('blob-none (not (eq type 'blob)))
    ('blob-limit (or (not (eq type 'blob))
                     (let ((bytes (funcall size))) (and bytes (< bytes (cadr spec))))))
    ('tree (or (memq type '(commit tag)) (< depth (cadr spec))))
    ('type (eq type (cadr spec)))
    ('combine (seq-every-p (lambda (sub) (ngit-filter-spec--keep-p sub type size depth))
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
        (named (make-hash-table :test 'equal))
        kept omitted)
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
                   (if depths (gethash oid depths 0) 0)))
              (push oid kept)
            (push oid omitted)))))
    (cons (nreverse kept) (nreverse omitted))))

(provide 'ngit-filter-spec)
;;; ngit-filter-spec.el ends here
