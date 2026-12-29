;;; ngit-multi-pack-index.el --- multi-pack indexes -*- lexical-binding: t; -*-

(defvar ngit--replace-disabled)
(require 'ngit-commit-graph)

(defconst ngit-multi-pack-index--usage
  (concat "usage: git multi-pack-index [<options>] write [--preferred-pack=<pack>][--refs-snapshot=<path>]\n"
          "   or: git multi-pack-index [<options>] verify\n"
          "   or: git multi-pack-index [<options>] expire\n"
          "   or: git multi-pack-index [<options>] repack [--batch-size=<size>]\n\n"
          "    --[no-]object-dir <directory>\n"
          "                          object directory containing set of packfile and pack-index pairs\n"))

(defconst ngit-multi-pack-index--write-usage
  (concat "usage: git multi-pack-index [<options>] write [--preferred-pack=<pack>][--refs-snapshot=<path>]\n\n"
          "    --[no-]object-dir <directory>\n"
          "                          object directory containing set of packfile and pack-index pairs\n"
          "    --[no-]preferred-pack <preferred-pack>\n"
          "                          pack for reuse when computing a multi-pack bitmap\n"
          "    --[no-]bitmap         write multi-pack bitmap\n"
          "    --[no-]progress       force progress reporting\n"
          "    --[no-]incremental    write a new incremental MIDX\n"
          "    --[no-]stdin-packs    write multi-pack index containing only given indexes\n"
          "    --[no-]refs-snapshot <file>\n"
          "                          refs snapshot for selecting bitmap commits\n"))

(defconst ngit-multi-pack-index--verify-usage
  (concat "usage: git multi-pack-index [<options>] verify\n\n"
          "    --[no-]object-dir <directory>\n"
          "                          object directory containing set of packfile and pack-index pairs\n"
          "    --[no-]progress       force progress reporting\n"))

(defconst ngit-multi-pack-index--expire-usage
  (concat "usage: git multi-pack-index [<options>] expire\n\n"
          "    --[no-]object-dir <directory>\n"
          "                          object directory containing set of packfile and pack-index pairs\n"
          "    --[no-]progress       force progress reporting\n"))

(defconst ngit-multi-pack-index--repack-usage
  (concat "usage: git multi-pack-index [<options>] repack [--batch-size=<size>]\n\n"
          "    --[no-]object-dir <directory>\n"
          "                          object directory containing set of packfile and pack-index pairs\n"
          "    --batch-size <n>      during repack, collect pack-files of smaller size into a batch that is larger than this size\n"
          "    --[no-]progress       force progress reporting\n"))

(defun ngit-multi-pack-index--u64 (n)
  (concat (ngit-pack--u32 (ash n -32)) (ngit-pack--u32 (logand n #xffffffff))))

(defun ngit-multi-pack-index--u16 (n)
  (unibyte-string (logand (ash n -8) #xff) (logand n #xff)))

(defun ngit-multi-pack-index--bitmap-ewah (positions bit-length)
  "Encode POSITIONS as a simple EWAH bitmap of BIT-LENGTH bits."
  (let* ((nwords (if (= bit-length 0) 0 (/ (+ bit-length 63) 64)))
         (words (make-vector nwords 0)) (encoded (make-string 0 0)))
    (dolist (position positions)
      (when (and (>= position 0) (< position bit-length))
        (aset words (/ position 64)
              (logior (aref words (/ position 64))
                      (ash 1 (% position 64))))))
    (setq encoded (concat (ngit-pack--u32 bit-length)
                          (ngit-pack--u32 (1+ nwords))
                          ;; One RLW, with no zero run and NWORDS literals.
                          (ngit-multi-pack-index--u64 (ash nwords 33))))
    (dotimes (i nwords)
      (setq encoded (concat encoded
                            (ngit-multi-pack-index--u64 (aref words i)))))
    (concat encoded (ngit-pack--u32 0))))

(defun ngit-multi-pack-index--object-type-map (packs)
  "Return a table mapping (pack id . offset) to the object's type."
  (let ((types (make-hash-table :test 'equal)))
    (dotimes (pack-id (length packs))
      (dolist (record (ngit-pack--scan (aref (nth pack-id packs) 0)))
        (puthash (cons pack-id (aref record 0)) (aref record 6) types)))
    types))

(defun ngit-multi-pack-index--pseudo-pack (objects preferred-id)
  "Return OBJECTS in bitmap order with PREFERRED-ID before other packs."
  (sort (copy-sequence objects)
        (lambda (a b)
          (let ((pa (cadr a)) (pb (cadr b)))
            (cond ((= pa pb) (< (caddr a) (caddr b)))
                  ((equal pa preferred-id) t)
                  ((equal pb preferred-id) nil)
                  (t (< pa pb)))))))

(defun ngit-multi-pack-index--bitmap-layout (packs objects pseudo)
  "Return RIDX and BTMP chunks mapping OBJECTS to the PSEUDO order."
  (let* ((positions (make-hash-table :test 'equal))
         (ridx (make-string 0 0)) (btmp (make-string 0 0))
         (pack-ranges (make-vector (length packs) nil)))
    (let ((i 0))
      (dolist (row objects) (puthash (car row) i positions) (setq i (1+ i))))
    (let ((i 0))
      (dolist (row pseudo)
        (let* ((pack-id (cadr row)) (range (aref pack-ranges pack-id)))
          (if range
              (setcdr range (1+ (cdr range)))
            (aset pack-ranges pack-id (cons i 1)))
          (setq ridx (concat ridx (ngit-pack--u32 (gethash (car row) positions)))
                i (1+ i)))))
    (dotimes (i (length packs))
      (let ((range (aref pack-ranges i)))
        (setq btmp (concat btmp
                           (ngit-pack--u32 (if range (car range) 0))
                           (ngit-pack--u32 (if range (cdr range) 0))))))
    (cons ridx btmp)))

(defun ngit-multi-pack-index--bitmap-missing-object (oid single-pack)
  (ngit-native-write-stderr
   (format "warning: Failed to write bitmap index. Packfile doesn't have full closure (object %s is missing)\n"
           oid))
  (if single-pack
      (ngit--die "fatal: failed to write bitmap index")
    (ngit--die-with 1 "error: could not write multi-pack bitmap")))

(defun ngit-multi-pack-index--bitmap-commit-time (repo bin)
  (let* ((obj (ngit-read-object repo bin))
         (committer (ngit-header (ngit-parse-commit (cdr obj)) "committer"))
         (words (split-string committer " " t)))
    (string-to-number (nth (- (length words) 2) words))))

(defun ngit-multi-pack-index--check-pack-bitmap (repo oids)
  "Reject incomplete closure before writing a filtered pack and bitmap."
  (let ((selected (make-hash-table :test 'equal))
        (reachable (make-hash-table :test 'equal))
        commits)
    (dolist (oid oids) (puthash oid t selected))
    (dolist (oid (ngit-pack-reachable repo (delq nil (mapcar #'cadr (ngit-list-refs repo)))))
      (puthash oid t reachable))
    (dolist (oid (sort (copy-sequence oids) #'string<))
      (when (gethash oid reachable)
        (let ((bin (ngit-unhex oid)))
          (when (eq 'commit (car (ngit-read-object repo bin)))
            (push (cons oid (ngit-multi-pack-index--bitmap-commit-time repo bin)) commits)))))
    (dolist (commit (sort (nreverse commits) (lambda (a b) (> (cdr a) (cdr b)))))
      (dolist (oid (ngit-pack-reachable repo (list (car commit))))
        (unless (gethash oid selected)
          (ngit-multi-pack-index--bitmap-missing-object oid t))))))

(declare-function ngit-inspect--walk "ngit-describe" (repo args &optional require-revision))
(defvar ngit-inspect--default-head)

(defun ngit-multi-pack-index--bitmap-order (repo commits refs)
  "Order bitmap COMMITS by date, using the revision queue to resolve ties."
  (let ((times (make-hash-table :test 'equal))
        (dates (make-hash-table :test 'eql))
        ties)
    (dolist (row commits)
      (let ((time (ngit-multi-pack-index--bitmap-commit-time repo (car row))))
        (when (gethash time dates) (setq ties t))
        (puthash time t dates)
        (puthash (car row) time times)))
    (when ties
      (require 'ngit-describe)
      (let* ((ngit-inspect--default-head nil)
             (by-oid (make-hash-table :test 'equal))
             ordered)
        (dolist (row commits) (puthash (ngit-hex (car row)) row by-oid))
        (dolist (commit (ngit-inspect--walk repo refs))
          (when-let* ((row (gethash (ngit--c-hex commit) by-oid)))
            (push row ordered)))
        (setq commits (delete-dups (append (nreverse ordered) commits)))))
    (sort commits (lambda (a b) (> (gethash (car a) times) (gethash (car b) times))))))

(defun ngit-multi-pack-index--bitmap (repo packs objects pseudo midx-data &optional single-pack)
  "Build the bitmap for PACKS using the PSEUDO order encoded in MIDX-DATA."
  (let* ((types (ngit-multi-pack-index--object-type-map packs))
         (pseudo-at (make-hash-table :test 'equal))
         (type-positions (make-hash-table :test 'eq))
         (pos 0)
         (reachable-refs (delq nil (mapcar (lambda (ref) (nth 1 ref))
                                           (ngit-list-refs repo))))
         (reachable-order (ngit-pack-reachable repo reachable-refs))
         (reachable (make-hash-table :test 'equal))
         (commit-rows (make-hash-table :test 'equal)) (commits nil))
    (dolist (row pseudo)
      (let ((type (gethash (cons (cadr row) (caddr row)) types)))
        (puthash (car row) pos pseudo-at)
        (when type (push pos (gethash type type-positions)))
        (setq pos (1+ pos))))
    (dolist (hex reachable-order)
      (puthash hex t reachable))
    (dolist (row objects)
      (let ((type (gethash (cons (cadr row) (caddr row)) types)))
        (when (and (eq type 'commit) (gethash (ngit-hex (car row)) reachable))
          (puthash (ngit-hex (car row)) row commit-rows))))
    (dolist (hex reachable-order)
      (let ((row (gethash hex commit-rows)))
        (when row (push row commits))))
    (setq commits (ngit-multi-pack-index--bitmap-order repo (nreverse commits) reachable-refs))
    (let* ((object-count (length objects))
           (bitmap-header (concat "BITM" (ngit-multi-pack-index--u16 1)
                                  (ngit-multi-pack-index--u16 5)
                                  (ngit-pack--u32 (length commits))
                                  (substring midx-data (- (length midx-data) ngit-hash-raw))))
           (body (make-string 0 0)))
      (dolist (type '(commit tree blob tag))
        (let* ((positions (nreverse (gethash type type-positions)))
               (bits (if positions (1+ (apply #'max positions)) 0)))
          (setq body (concat body (ngit-multi-pack-index--bitmap-ewah positions bits)))))
      (dolist (row commits)
        (let* ((hex (ngit-hex (car row)))
               (closure (ngit-pack-reachable repo (list hex)))
               (positions nil))
          (dolist (oid closure)
            (let ((at (gethash (ngit-unhex oid) pseudo-at)))
              (unless at
                (ngit-multi-pack-index--bitmap-missing-object oid single-pack))
              (push at positions)))
          (setq positions (nreverse positions)
                body (concat body
                             (ngit-pack--u32 (or (cl-position row objects :test #'equal) 0))
                             (unibyte-string 0 0)
                             (ngit-multi-pack-index--bitmap-ewah
                              positions (* 64 (max 1 (/ (+ object-count 63) 64))))))))
      ;; Git reserves one 32-bit name-hash cache entry per MIDX object. Packs
      ;; without reusable bitmap cache data use zeroes here.
      (setq body (concat body (make-string (* 4 object-count) 0)))
      (let ((data (concat bitmap-header body)))
        (concat data (ngit-native-hash data))))))

(defun ngit-multi-pack-index--write-pack-bitmap (repo index)
  "Write a reachability bitmap for the pack described by INDEX."
  (let* ((pack (ngit--open-pack index))
         (path (aref pack 0))
         (objects (mapcar (lambda (entry) (list (aref entry 0) 0 (aref entry 2)))
                          (ngit-pack--idx-info pack)))
         (pseudo (ngit-multi-pack-index--pseudo-pack objects 0))
         (checksum (ngit-native-read-bytes path (- (ngit-native-file-size path) ngit-hash-raw)
                                            ngit-hash-raw))
         (data (ngit-multi-pack-index--bitmap repo (list pack) objects pseudo checksum t))
         (target (concat (file-name-sans-extension index) ".bitmap"))
         (lock (ngit-repo-lock repo target)))
    (unwind-protect (ngit-commit-lock lock data #o444) (ngit-unlock lock))))

(defun ngit-multi-pack-index--pack-time (pack)
  (time-convert (file-attribute-modification-time
                 (file-attributes (aref pack 0))) 'integer))

(defun ngit-multi-pack-index--pack-priority (repo names prior)
  "Order NAMES by their discovery order, keeping indexed packs first."
  (let* ((dir (expand-file-name "pack" (ngit--objects-dir repo)))
         (order (append prior (nreverse (directory-files dir nil "\\.idx\\'" t))))
         (ranks (make-hash-table :test 'equal))
         (rank 0))
    (dolist (name order)
      (unless (gethash name ranks)
        (puthash name rank ranks)
        (setq rank (1+ rank))))
    (mapcar (lambda (name) (gethash name ranks rank)) names)))

(defun ngit-multi-pack-index--write-data (repo &optional selected selected-p bitmap preferred-pack)
  (let* ((packs (ngit-repo-packs repo))
         (packs (if selected-p
                    (seq-filter (lambda (pack)
                                  (member (file-name-nondirectory (aref pack 1)) selected))
                                packs)
                  packs))
         (pack-names (mapcar (lambda (pack)
                               (file-name-nondirectory (aref pack 1))) packs))
         (pack-times (mapcar #'ngit-multi-pack-index--pack-time packs))
         (prior (and bitmap (ngit--midx-table repo)))
         (ranks (ngit-multi-pack-index--pack-priority
                 repo pack-names (and prior (aref prior 0))))
         (explicit-id
          (and preferred-pack
               (cl-position (if (string-suffix-p ".pack" preferred-pack)
                                (concat (substring preferred-pack 0 -5) ".idx")
                              preferred-pack)
                            pack-names :test #'equal)))
         (preferred-id
          (or explicit-id
              (and bitmap packs
                   (if preferred-pack 0
                     (let ((ids (number-sequence 0 (1- (length packs)))))
                       (car (sort ids (lambda (a b)
                                        (let ((ta (nth a pack-times)) (tb (nth b pack-times)))
                                          (if (= ta tb)
                                              (< (nth a ranks) (nth b ranks))
                                            (< ta tb)))))))))))
         (rows nil) objects (fanout (make-string 1024 0))
         (oidl (make-string 0 0)) (ooff (make-string 0 0))
         (pnam (make-string 0 0)) (count 0))
    (when (and preferred-pack (null explicit-id))
      (ngit-native-write-stderr
       (format "warning: unknown preferred pack: '%s'\n" preferred-pack)))
    (when preferred-id
      (let ((pack (nth preferred-id packs)))
        (when (= (aref pack 2) 0)
          (ngit--die-with
           1 (format "error: cannot select preferred pack %s with no objects"
                     (file-relative-name
                      (aref pack 0) (or (ngit-repo-toplevel repo) default-directory)))))))
    (unless packs
      (ngit-native-write-stderr "error: no pack files to index.\n")
      (ngit--die-with 1 ""))
    (dolist (name pack-names) (setq pnam (concat pnam name (unibyte-string 0))))
    (while (/= (% (length pnam) 4) 0)
      (setq pnam (concat pnam (unibyte-string 0))))
    (let ((pack-id 0))
      (dolist (pack packs)
        (let* ((idx (aref pack 1)) (data (ngit-native-read-file idx (ngit-native-file-size idx)))
               (objects (aref pack 2)))
          (dotimes (i objects)
            (push (list (substring data (+ 1032 (* i ngit-hash-raw))
                                  (+ 1032 (* (1+ i) ngit-hash-raw)))
                        pack-id (ngit--pack-offset pack i)) rows)))
        (setq pack-id (1+ pack-id))))
    ;; Git prefers the newest pack when an object occurs more than once.
    ;; Make duplicate ordering explicit instead of depending on how the sort
    ;; implementation handles equal object names.
    (setq rows
          (sort rows
                (lambda (a b)
                  (or (string< (car a) (car b))
                      (and (equal (car a) (car b))
                           (cond
                            ((and preferred-id (= (cadr a) preferred-id)) t)
                            ((and preferred-id (= (cadr b) preferred-id)) nil)
                            (t
                             (let ((ta (nth (cadr a) pack-times))
                                   (tb (nth (cadr b) pack-times)))
                               (if (= ta tb)
                                   (< (nth (cadr a) ranks) (nth (cadr b) ranks))
                                 (> ta tb))))))))))
    (let ((last nil))
      (dolist (row rows)
        (unless (equal last (car row))
          (setq last (car row) count (1+ count)
                objects (cons row objects)
                oidl (concat oidl last)
                ooff (concat ooff (ngit-pack--u32 (cadr row))
                             (ngit-pack--u32 (caddr row))))
          (let ((first (aref last 0)))
            (store-substring fanout (* first 4)
                             (ngit-pack--u32 (1+ (ngit--be32 fanout (* first 4)))))))))
    (let ((sum 0))
      (dotimes (i 256)
        (setq sum (+ sum (ngit--be32 fanout (* i 4))))
        (store-substring fanout (* i 4) (ngit-pack--u32 sum))))
    (setq objects (nreverse objects))
    (let* ((pseudo (and bitmap (ngit-multi-pack-index--pseudo-pack objects preferred-id)))
           (bitmap-layout (and bitmap
                               (ngit-multi-pack-index--bitmap-layout packs objects pseudo)))
           (ridx (and bitmap-layout (car bitmap-layout)))
           (btmp (and bitmap-layout (cdr bitmap-layout)))
           (chunk-count (if bitmap 6 4))
           (table-end (+ 12 (* 12 (1+ chunk-count))))
           (off-pnam table-end)
           (off-fanout (+ off-pnam (length pnam)))
           (off-oidl (+ off-fanout (length fanout)))
           (off-ooff (+ off-oidl (length oidl)))
           (off-ridx (and bitmap (+ off-ooff (length ooff))))
           (off-btmp (and bitmap (+ off-ridx (length ridx))))
           (header (concat "MIDX" (unibyte-string 1 (if (= ngit-hash-raw 32) 2 1)
                                            chunk-count 0)
                           (ngit-pack--u32 (length packs))))
           (table (concat "PNAM" (ngit-multi-pack-index--u64 off-pnam)
                          "OIDF" (ngit-multi-pack-index--u64 off-fanout)
                          "OIDL" (ngit-multi-pack-index--u64 off-oidl)
                          "OOFF" (ngit-multi-pack-index--u64 off-ooff)
                          (if bitmap
                              (concat "RIDX" (ngit-multi-pack-index--u64 off-ridx)
                                      "BTMP" (ngit-multi-pack-index--u64 off-btmp)) "")
                          (unibyte-string 0 0 0 0)
                          (ngit-multi-pack-index--u64
                           (if bitmap (+ off-btmp (length btmp))
                             (+ off-ooff (length ooff))))))
           (data (concat header table pnam fanout oidl ooff ridx btmp))
           (data (concat data (ngit-native-hash data))))
      (if bitmap
          (progn
            (when (ngit-config-bool repo "core.commitGraph" t)
              (let ((path (expand-file-name "info/commit-graph" (ngit--objects-dir repo))))
                (when-let* ((diagnostic (ngit-commit-graph--fanout-diagnostic path)))
                  (ngit-native-write-stderr diagnostic))))
            (cons data (ngit-multi-pack-index--bitmap repo packs objects pseudo data)))
        data))))

(defun ngit-multi-pack-index--verify-file (path &optional check-pack-ids)
  (when (file-exists-p path)
    (let* ((size (ngit-native-file-size path))
           (data (ngit-native-read-file path size))
           (payload (- size ngit-hash-raw))
           (chunks (and (>= size 12) (aref data 6)))
           (table-end (and chunks (+ 12 (* 12 (1+ chunks)))))
           (entries (make-hash-table :test 'equal)))
      (cond
       ((or (< size (+ 24 ngit-hash-raw)) (not (equal (substring data 0 4) "MIDX"))
            (/= (aref data 4) 1)
            (/= (aref data 5) (if (= ngit-hash-raw 32) 2 1))
            (> table-end payload))
        "error: multi-pack-index file is invalid\n")
       (t
        (dotimes (i chunks)
          (let ((at (+ 12 (* i 12))))
            (puthash (substring data at (+ at 4))
                     (ngit-commit-graph--read-u64 data (+ at 4)) entries)))
        (let* ((pnam (gethash "PNAM" entries))
               (fanout (gethash "OIDF" entries))
               (_ (ngit--midx-check-fanout data fanout))
               (oidl (gethash "OIDL" entries))
               (ooff (gethash "OOFF" entries))
               (next (ngit-commit-graph--read-u64 data (+ 16 (* chunks 12))))
               (count (and fanout (ngit-commit-graph--read-u32 data (+ fanout 1020))))
               (packs (ngit-commit-graph--read-u32 data 8)))
          (cond
           ((or (null pnam) (null fanout) (null oidl) (null ooff)
                (not (memq chunks '(4 6))) (/= pnam table-end) (< fanout pnam)
                (/= (- oidl fanout) 1024)
                (/= (- ooff oidl) (* count ngit-hash-raw))
                (if (= chunks 4)
                    (/= (- next ooff) (* count 8))
                  (let ((ridx (gethash "RIDX" entries))
                        (btmp (gethash "BTMP" entries)))
                    (or (null ridx) (null btmp)
                        (/= (- ridx ooff) (* count 8))
                        (/= (- btmp ridx) (* count 4))
                        (/= (- next btmp) (* packs 8)))))
                (> next payload))
            "error: multi-pack-index file is invalid\n")
           ((not (= (length (split-string (substring data pnam fanout) "\0" t)) packs))
            "error: multi-pack-index file is invalid\n")
           (t
            (let ((checksum-error
                   (unless (equal (ngit-native-hash (substring data 0 payload))
                                  (substring data payload))
                     (if check-pack-ids "incorrect checksum\n"
                       "error: multi-pack-index file has incorrect checksum\n"))))
              (when check-pack-ids
                (dotimes (i count)
                  (let ((id (ngit--be32 data (+ ooff (* 8 i)))))
                    (when (>= id packs)
                      (when checksum-error (ngit-native-write-stderr checksum-error))
                      (ngit--die "fatal: bad pack-int-id: %d (%d total packs)" id packs)))))
              checksum-error)))))))))

(defun ngit-multi-pack-index--expire (repo)
  (let* ((dir (expand-file-name "pack" (ngit--objects-dir repo)))
         (path (expand-file-name "multi-pack-index" dir))
         (_ (ngit-multi-pack-index--check-existing-fanout path))
         (failure (ngit-multi-pack-index--verify-file path))
         (data (ngit-native-read-file path (ngit-native-file-size path)))
         (chunks (aref data 6)) (entries (make-hash-table :test 'equal))
         (i 0) (used (make-hash-table :test 'eql)) names removed)
    (when failure (error "%s" (string-trim-right failure)))
    (while (< i chunks)
      (let ((at (+ 12 (* i 12))))
        (puthash (substring data at (+ at 4))
                 (ngit-commit-graph--read-u64 data (+ at 4)) entries))
      (setq i (1+ i)))
    (let* ((pnam (gethash "PNAM" entries)) (oidf (gethash "OIDF" entries))
           (oidl (gethash "OIDL" entries)) (ooff (gethash "OOFF" entries))
           (count (ngit-commit-graph--read-u32 data (+ oidf 1020)))
           (pack-count (ngit-commit-graph--read-u32 data 8)))
      (setq names (split-string (substring data pnam oidf) "\0" t))
      (dotimes (n count)
        (puthash (ngit-commit-graph--read-u32 data (+ ooff (* n 8))) t used))
      (dotimes (n pack-count)
        (unless (gethash n used)
          (let* ((index-name (nth n names))
                 (stem (and index-name (substring index-name 0 -4)))
                 (keep (and stem
                            (or (file-exists-p (expand-file-name (concat stem ".keep") dir))
                                (file-exists-p (expand-file-name (concat stem ".mtimes") dir))))))
            (unless keep
              (dolist (suffix '(".idx" ".pack" ".rev" ".bitmap" ".promisor" ".mtimes"))
                (let ((target (expand-file-name (concat stem suffix) dir)))
                  (when (file-exists-p target)
                    (ngit-delete-file target)
                    (setq removed t)))))))))
    (when removed
      (aset repo 3 nil)
      (ngit--midx-forget repo)
      (ngit-multi-pack-index--write-packs repo nil nil nil nil))
    0))

(defun ngit-multi-pack-index--advertised-packs (repo available)
  "Read a bounded PNAM chunk for advertisements only.
AVAILABLE contains local index names. Never use unchecked names for I/O."
  (let ((path (expand-file-name "pack/multi-pack-index" (ngit--objects-dir repo))))
    (when (file-exists-p path)
      (let* ((size (ngit-native-file-size path))
             (data (ngit-native-read-file path size))
             (chunks (and (>= size 24) (aref data 6)))
             (end (and chunks (+ 12 (* 12 (1+ chunks))))))
        (when (and chunks (> chunks 0) (<= end (- size ngit-hash-raw))
                   (equal (substring data 0 5) "MIDX\1")
                   (equal (substring data 12 16) "PNAM"))
          (let ((start (ngit-commit-graph--read-u64 data 16))
                (limit (ngit-commit-graph--read-u64 data 28)))
            (when (and (<= end start limit) (<= limit (- size ngit-hash-raw)))
              (seq-filter (lambda (name) (member name available))
                          (split-string (substring data start limit) "\0" t)))))))))

(defun ngit-multi-pack-index--global-options (repo args)
  "Return REPO and ARGS after extracting multi-pack-index global options."
  (let ((object-dir nil) (rest nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "--object-dir")
          (unless args (ngit--die-with 129 "error: option `--object-dir' requires a value"))
          (setq object-dir (pop args)))
         ((string-prefix-p "--object-dir=" arg)
          (setq object-dir (substring arg 13)))
         ((equal arg "--no-object-dir") (setq object-dir nil))
         ((or (equal arg "--progress") (equal arg "--no-progress")) nil)
         (t (push arg rest)))))
    (when (and object-dir (string= object-dir ""))
      (ngit--die-with 129 "error: option `--object-dir' requires a value"))
    (when object-dir
      (let* ((path (directory-file-name
                    (expand-file-name object-dir (ngit-repo-toplevel repo))))
             (store (seq-find
                     (lambda (candidate)
                       (equal (file-truename path)
                              (file-truename
                               (directory-file-name (ngit--objects-dir candidate)))))
                     (cons repo (ngit--repo-alternates repo)))))
        (unless store
          (ngit--die "fatal: could not find object directory matching %s" path))
        (setq repo store)))
    (cons repo (nreverse rest))))

(defun ngit-multi-pack-index--batch-size (value)
  "Parse decimal batch VALUE with an optional k, m, or g suffix."
  (unless (string-match "\\`\\([0-9]+\\)\\([kKmMgG]?\\)\\'" value)
    (ngit--die-with
     129 "error: option `batch-size' expects a non-negative integer value with an optional k/m/g suffix"))
  (let* ((number (string-to-number (match-string 1 value)))
         (suffix (downcase (match-string 2 value)))
         (factor (cond ((equal suffix "k") 1024)
                       ((equal suffix "m") (* 1024 1024))
                       ((equal suffix "g") (* 1024 1024 1024))
                       (t 1))))
    (* number factor)))

(defun ngit-multi-pack-index--check-existing-fanout (path)
  "Report a decreasing OID fanout in an existing MIDX at PATH."
  (when (file-exists-p path)
    (let* ((size (ngit-native-file-size path))
           (data (ngit-native-read-file path size))
           (chunks (and (>= size 12) (aref data 6))))
      (when (and chunks (equal (substring data 0 4) "MIDX")
                 (<= (+ 12 (* 12 chunks)) size))
        (dotimes (i chunks)
          (let ((at (+ 12 (* i 12))))
            (when (equal (substring data at (+ at 4)) "OIDF")
              (ngit--midx-check-fanout data (ngit-commit-graph--read-u64 data (+ at 4))))))))))
(defun ngit-multi-pack-index--bitmap-path (dir data)
  (expand-file-name (concat "multi-pack-index-"
                            (ngit-hex (substring data (- (length data) ngit-hash-raw)))
                            ".bitmap")
                    dir))

(defun ngit-multi-pack-index--write (repo args)
  (let ((stdin-packs nil) (bitmap nil) preferred-pack)
    (while args
      (let ((arg (pop args)))
        (cond ((equal arg "--stdin-packs") (setq stdin-packs t))
              ((equal arg "--no-stdin-packs") (setq stdin-packs nil))
              ((equal arg "--bitmap") (setq bitmap t))
              ((equal arg "--no-bitmap") (setq bitmap nil))
              ((equal arg "--no-preferred-pack") (setq preferred-pack nil))
              ((string-prefix-p "--preferred-pack=" arg)
               (setq preferred-pack (substring arg 17)))
              ((equal arg "--preferred-pack")
               (unless args
                 (ngit--die-with 129 "error: option `--preferred-pack' requires a value"))
               (setq preferred-pack (pop args)))
              ((member arg '("--progress" "--no-progress")))
              (t (ngit--die-with 129 "error: unknown option `%s'" arg)))))
    (ngit-multi-pack-index--write-packs
     repo (and stdin-packs
               (split-string (decode-coding-string (ngit-native-read-stdin) 'utf-8)
                             "\n" t))
     stdin-packs bitmap preferred-pack)))

(defun ngit-multi-pack-index--write-packs (repo selected stdin-packs bitmap preferred-pack)
  (let* ((dir (expand-file-name "pack" (ngit--objects-dir repo)))
         (path (expand-file-name "multi-pack-index" dir))
           (prior (ngit--midx-table repo))
           (pack-names (mapcar (lambda (pack) (file-name-nondirectory (aref pack 1)))
                               (ngit-repo-packs repo)))
           (keep-bitmap (and bitmap prior
                             (ngit-multi-pack-index--bitmap-path dir (aref prior 4)))))
      (unless (and prior (not stdin-packs) (equal (aref prior 0) pack-names)
                   (or (not bitmap) (file-exists-p keep-bitmap)))
        (when bitmap (ngit-multi-pack-index--check-existing-fanout path))
        (let* ((written (ngit-multi-pack-index--write-data
                         repo selected stdin-packs bitmap preferred-pack))
               (data (if bitmap (car written) written))
               (bitmap-path (and bitmap (ngit-multi-pack-index--bitmap-path dir data)))
               (lock (ngit-repo-lock repo path)))
          (unwind-protect
              (progn
                (when bitmap
                  (let ((bitmap-lock (ngit-repo-lock repo bitmap-path)))
                    (unwind-protect
                        (ngit-commit-lock bitmap-lock (cdr written) #o444)
                      (ngit-unlock bitmap-lock))))
                (ngit-commit-lock lock data #o444))
            (ngit-unlock lock))
          (setq keep-bitmap bitmap-path)
          (clrhash ngit-native--sizes)
          (ngit--midx-forget repo)))
      (dolist (old (directory-files dir t "\\`multi-pack-index-.*\\.bitmap\\'"))
        (unless (equal old keep-bitmap) (ngit-delete-file old)))
    0))

(defun ngit-multi-pack-index--repack-selection (packs owned batch-size)
  "Return pack IDs for the repack batch, using their owned byte estimates."
  (let ((id 0) eligible)
    (dolist (pack packs)
      (when pack
        (let ((base (file-name-sans-extension (aref pack 1))))
          (unless (or (file-exists-p (concat base ".keep"))
                      (file-exists-p (concat base ".mtimes")))
            (let ((size (if (> (aref pack 2) 0)
                            (/ (* (aref owned id) (ngit-native-file-size (aref pack 0)))
                               (aref pack 2))
                          0)))
              (when (or (= batch-size 0) (< size batch-size))
                (push (list id size (ngit-multi-pack-index--pack-time pack)) eligible))))))
      (setq id (1+ id)))
    (let ((total 0) selected)
      (dolist (entry (sort (nreverse eligible) (lambda (a b) (< (nth 2 a) (nth 2 b)))))
        (when (or (= batch-size 0) (< total batch-size))
          (push (car entry) selected)
          (setq total (+ total (cadr entry)))))
      selected)))

(defun ngit-multi-pack-index--repack (repo args)
  (let ((batch-size 0))
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("--progress" "--no-progress")))
         ((or (equal arg "--batch-size") (string-prefix-p "--batch-size=" arg))
          (let ((value (if (equal arg "--batch-size") (pop args) (substring arg 13))))
            (unless value
              (ngit--die-with 129 "error: option `batch-size' requires a value"))
            (setq batch-size (ngit-multi-pack-index--batch-size value))))
         (t
          (ngit-native-write-stderr
           (concat (format "error: unknown option `%s'\n" (string-remove-prefix "--" arg))
                   ngit-multi-pack-index--repack-usage "\n"))
          (ngit--die-with 129 "")))))
    (let* ((packdir (expand-file-name "pack" (ngit--objects-dir repo)))
           (path (expand-file-name "multi-pack-index" packdir)))
      (when (file-exists-p path)
        (ngit-multi-pack-index--check-existing-fanout path)
        (let ((failure (ngit-multi-pack-index--verify-file path)))
          (when failure
            (ngit-native-write-stderr failure)
            (ngit--die-with 1 "")))
        (let* ((table (or (ngit--midx-table repo)
                          (ngit--die-with 1 "error: multi-pack-index file is invalid")))
               (names (aref table 0))
               (oidl (aref table 1))
               (ooff (aref table 2))
               (count (aref table 3))
               (data (aref table 4))
               (by-name (make-hash-table :test 'equal))
               (owned (make-vector (length names) 0)))
          (dolist (pack (ngit-repo-packs repo))
            (puthash (file-name-nondirectory (aref pack 1)) pack by-name))
          (let ((packs (mapcar (lambda (name) (gethash name by-name)) names)))
            (dotimes (i count)
              (let ((id (ngit--be32 data (+ ooff (* i 8)))))
                (aset owned id (1+ (aref owned id)))))
            (let ((selected (ngit-multi-pack-index--repack-selection packs owned batch-size)))
              (when (cdr selected)
                (let ((sources (make-hash-table :test 'equal))
                      oids)
                  (dotimes (i count)
                    (let* ((id (ngit--be32 data (+ ooff (* i 8))))
                           (oid-at (+ oidl (* i ngit-hash-raw))))
                      (when (memq id selected)
                        (let ((oid (ngit-hex (substring data oid-at (+ oid-at ngit-hash-raw)))))
                          (puthash oid (nth id packs) sources)
                          (push oid oids)))))
                  (let* ((plan (ngit-pack--plan-ordered-reuse (nreverse oids) sources))
                         (ngit-pack--ordered-reuse (cdr plan))
                         (hash (ngit-pack-write repo (car plan)
                                                (expand-file-name "pack" packdir) 10 50 t))
                         (idx (expand-file-name (concat "pack-" hash ".idx") packdir)))
                    (ngit-pack--write-reverse-index repo idx)
                    (aset repo 3 nil)
                    (ngit--midx-forget repo)
                    (ngit-multi-pack-index--write-packs
                     repo (mapcar (lambda (pack) (file-name-nondirectory (aref pack 1)))
                                  (ngit-repo-packs repo))
                     t nil (and oids (file-name-nondirectory idx)))))))))))
    0))

(declare-function ngit--subcommand-error "ngit-cli" (subcommand usage))

(defun ngit-cmd-multi-pack-index (repo args)
  "Handle multi-pack-index operations in REPO."
  (let* ((ngit--replace-disabled t) (prepared (ngit-multi-pack-index--global-options repo args))
         (repo (car prepared)) (args (cdr prepared))
         (sub (pop args)))
    (when (equal sub "-h")
      (ngit--emit ngit-multi-pack-index--usage)
      (ngit--die-with 129 ""))
    (when (member "-h" args)
      (ngit--emit (cond ((equal sub "write") ngit-multi-pack-index--write-usage)
                        ((equal sub "verify") ngit-multi-pack-index--verify-usage)
                        ((equal sub "expire") ngit-multi-pack-index--expire-usage)
                        ((equal sub "repack") ngit-multi-pack-index--repack-usage)
                        (t ngit-multi-pack-index--usage)))
      (ngit--die-with 129 ""))
    (cond
     ((equal sub "write") (ngit-multi-pack-index--write repo args))
     ((equal sub "verify")
      (while args
        (let ((arg (pop args)))
          (unless (member arg '("--progress" "--no-progress"))
            (ngit-native-write-stderr
             (concat (format "error: unknown option `%s'\n"
                             (if (string-prefix-p "--" arg) (substring arg 2) arg))
                     ngit-multi-pack-index--verify-usage "\n"))
            (ngit--die-with 129 ""))))
      (let ((failure (ngit-multi-pack-index--verify-file
                      (expand-file-name "pack/multi-pack-index" (ngit--objects-dir repo)) t)))
        (when failure
          (ngit-native-write-stderr failure)
          (ngit--die-with 1 ""))
        0))
     ((and (equal sub "expire") (null args))
        (let ((path (expand-file-name "pack/multi-pack-index" (ngit--objects-dir repo))))
        (if (file-exists-p path)
            (ngit-multi-pack-index--expire repo)
          0)))
     ((equal sub "expire")
      (ngit-native-write-stderr
       (concat (format "error: unknown option `%s'\n" (car args))
               ngit-multi-pack-index--expire-usage))
      (ngit--die-with 129 ""))
     ((equal sub "repack") (ngit-multi-pack-index--repack repo args))
     (t (ngit--subcommand-error sub (concat ngit-multi-pack-index--usage "\n"))))))

(provide 'ngit-multi-pack-index)
;;; ngit-multi-pack-index.el ends here
