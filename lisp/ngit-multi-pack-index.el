;;; ngit-multi-pack-index.el --- multi-pack indexes -*- lexical-binding: t; -*-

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

(defun ngit-multi-pack-index--bitmap (repo packs objects pseudo midx-data)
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
    (let ((times (make-hash-table :test 'equal)))
      (dolist (row commits)
        (let* ((obj (ngit-read-object repo (car row)))
               (committer (ngit-header (ngit-parse-commit (cdr obj)) "committer"))
               (words (split-string committer " " t)))
          (puthash (car row) (string-to-number (nth (- (length words) 2) words)) times)))
      (setq commits (sort (nreverse commits)
                          (lambda (a b) (> (gethash (car a) times)
                                           (gethash (car b) times))))))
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
              (when at (push at positions))))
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
         (ranks (and bitmap (ngit-multi-pack-index--pack-priority
                             repo pack-names (and prior (aref prior 0)))))
         (explicit-id
          (and preferred-pack
               (cl-position (if (string-suffix-p ".pack" preferred-pack)
                                (concat (substring preferred-pack 0 -5) ".idx")
                              preferred-pack)
                            pack-names :test #'equal)))
         (preferred-id
          (or explicit-id
              (and bitmap packs
                   (let ((ids (number-sequence 0 (1- (length packs)))))
                     (car (sort ids (lambda (a b)
                                      (let ((ta (nth a pack-times)) (tb (nth b pack-times)))
                                        (if (= ta tb)
                                            (< (nth a ranks) (nth b ranks))
                                          (< ta tb))))))))))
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
                                   (if ranks (< (nth (cadr a) ranks) (nth (cadr b) ranks))
                                     (< (cadr a) (cadr b)))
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
          (cons data (ngit-multi-pack-index--bitmap repo packs objects pseudo data))
        data))))

(defun ngit-multi-pack-index--verify-file (path)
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
           ((not (equal (ngit-native-hash (substring data 0 payload))
                        (substring data payload)))
            "error: multi-pack-index file has incorrect checksum\n")
           (t nil))))))))

(defun ngit-multi-pack-index--expire (repo)
  (let* ((dir (expand-file-name "pack" (ngit--objects-dir repo)))
         (path (expand-file-name "multi-pack-index" dir))
         (failure (ngit-multi-pack-index--verify-file path))
         (data (ngit-native-read-file path (ngit-native-file-size path)))
         (chunks (aref data 6)) (entries (make-hash-table :test 'equal))
         (i 0) (used (make-hash-table :test 'eql)) (names nil))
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
                 (keep (and stem (file-exists-p (expand-file-name (concat stem ".keep") dir)))))
            (unless keep
              (dolist (suffix '(".idx" ".pack" ".rev" ".bitmap" ".promisor"))
                (let ((target (expand-file-name (concat stem suffix) dir)))
                  (when (file-exists-p target) (ngit-delete-file target)))))))))
    (let ((lock (ngit-repo-lock repo path)))
      (unwind-protect
          (ngit-commit-lock lock (ngit-multi-pack-index--write-data repo) #o444)
        (ngit-unlock lock)))
    (ngit--midx-forget repo)
    0))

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
      (setq repo (copy-sequence repo))
      (aset repo 3 nil)
      (aset repo 5 (file-name-as-directory (expand-file-name object-dir))))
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
           (chunks (and (>= size 12) (aref data 6)))
           (fanout nil))
      (when (and chunks (equal (substring data 0 4) "MIDX"))
        (dotimes (i chunks)
          (let ((at (+ 12 (* i 12))))
            (when (equal (substring data at (+ at 4)) "OIDF")
              (setq fanout (ngit-commit-graph--read-u64 data (+ at 4))))))
        )
      (when (and fanout (<= (+ fanout 1024) size))
        (let ((previous 0) (i 0) failure)
          (while (and (< i 256) (not failure))
            (let ((current (ngit-commit-graph--read-u32 data (+ fanout (* i 4)))))
              (when (> previous current)
                (setq failure
                      (format "error: oid fanout out of order: fanout[%d] = %x > %x = fanout[%d]\nfatal: multi-pack-index required OID fanout chunk missing or corrupted"
                              (1- i) previous current i)))
              (setq previous current i (1+ i))))
          (when failure (ngit--die-with 128 "%s" failure)))))))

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

(defun ngit-cmd-multi-pack-index (repo args)
  "Handle multi-pack-index operations in REPO."
  (let* ((prepared (ngit-multi-pack-index--global-options repo args))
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
                      (expand-file-name "pack/multi-pack-index" (ngit--objects-dir repo)))))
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
     ((equal sub "repack")
      (let ((batch-size nil) (geometric nil))
        (while args
          (let ((arg (pop args)))
            (cond
             ((equal arg "--progress"))
             ((equal arg "--no-progress"))
             ((string-prefix-p "--geometric=" arg)
              (setq geometric
                    (ngit-multi-pack-index--batch-size (substring arg 12))))
             ((equal arg "--geometric")
              (let ((value (pop args)))
                (unless value
                  (ngit--die-with 129 "fatal: option '--geometric' requires a value"))
                (setq geometric (ngit-multi-pack-index--batch-size value))))
             ((string-prefix-p "--batch-size=" arg)
              (setq batch-size
                    (ngit-multi-pack-index--batch-size (substring arg 13))))
             ((equal arg "--batch-size")
              (let ((value (pop args)))
                (unless value
                  (ngit--die-with 129 "fatal: option '--batch-size' requires a value"))
                (setq batch-size (ngit-multi-pack-index--batch-size value))))
             (t
              (ngit-native-write-stderr
               (concat (format "error: unknown option `%s'\n"
                               (if (string-prefix-p "--" arg) (substring arg 2) arg))
                       ngit-multi-pack-index--repack-usage "\n"))
              (ngit--die-with 129 "")))))
      (let ((path (expand-file-name "pack/multi-pack-index" (ngit--objects-dir repo))))
        (if (not (file-exists-p path))
            0
          (let* ((path path)
             (failure (ngit-multi-pack-index--verify-file path))
             (data (ngit-native-read-file path (ngit-native-file-size path)))
             (chunks (aref data 6)) (entries (make-hash-table :test 'equal))
             (pack-count (ngit-commit-graph--read-u32 data 8))
             (selected (make-hash-table :test 'eql)))
        (when failure
          (ngit-native-write-stderr failure)
          (ngit--die-with 1 ""))
        (dotimes (i chunks)
          (let ((at (+ 12 (* i 12))))
            (puthash (substring data at (+ at 4))
                     (ngit-commit-graph--read-u64 data (+ at 4)) entries)))
        (let* ((fanout (gethash "OIDF" entries))
               (oidl (gethash "OIDL" entries))
               (ooff (gethash "OOFF" entries))
               (count (ngit-commit-graph--read-u32 data (+ fanout 1020)))
               (rows nil) (packs (ngit-repo-packs repo))
               (selected-packs nil))
          (if geometric
              (let* ((sizes (let ((i 0) out)
                              (dolist (pack packs)
                                (push (cons (ngit-native-file-size (aref pack 0)) i) out)
                                (setq i (1+ i)))
                              (sort out (lambda (a b) (< (car a) (car b))))))
                     (total 0))
                (while (and sizes
                            (or (= total 0)
                                (<= (caar sizes) (* geometric total))))
                  (puthash (cdar sizes) t selected)
                  (setq total (+ total (caar sizes)) sizes (cdr sizes)))
                (let ((i 0))
                  (dolist (pack packs)
                    (when (gethash i selected) (push pack selected-packs))
                    (setq i (1+ i)))))
            (if (or (null batch-size) (= batch-size 0))
              (dotimes (i pack-count) (puthash i t selected))
            (let ((i 0) (total 0))
              (dolist (pack packs)
                (let ((size (ngit-native-file-size (aref pack 0))))
                  (when (and (< total batch-size) (< size batch-size))
                    (puthash i t selected)
                    (setq total (+ total size))))
                (setq i (1+ i))))))
          ;; A pack produced by maintenance's loose-objects task is a stable
          ;; separate pack family.  It remains indexed, but incremental MIDX
          ;; repacks do not absorb or remove it.
          (let (indices)
            (maphash (lambda (index _value) (push index indices)) selected)
            (dolist (index indices)
              (let* ((pack (nth index packs))
                     (base (file-name-sans-extension (aref pack 1))))
                (when (string-prefix-p "loose-" (file-name-nondirectory base))
                  (remhash index selected)))))
          (when (if geometric (> (hash-table-count selected) 1)
                  (> (hash-table-count selected) 1))
            (dotimes (i count)
              (push (list (ngit-commit-graph--read-u32 data (+ ooff (* i 8)))
                          (ngit-commit-graph--read-u32 data (+ ooff (* i 8) 4))
                          (ngit-hex (substring data (+ oidl (* i ngit-hash-raw))
                                               (+ oidl (* (1+ i) ngit-hash-raw))))) rows))
            (setq rows (seq-filter (lambda (row) (gethash (car row) selected)) rows))
            (setq rows (sort rows (lambda (a b)
                                    (or (< (car a) (car b))
                                        (and (= (car a) (car b)) (< (cadr a) (cadr b)))))))
            (let* ((pack-name
                    (ngit-pack-write repo (mapcar #'caddr rows)
                                     (expand-file-name "pack/pack"
                                                       (ngit--objects-dir repo)) 10 50))
                   (idx-path (expand-file-name
                              (concat "pack-" pack-name ".idx")
                              (expand-file-name "pack" (ngit--objects-dir repo)))))
              ;; Git's MIDX repack creates a reverse index for the new pack.
              ;; Keep the generated pack family complete before rewriting the
              ;; multi-pack-index that advertises it.
              (ngit-pack--write-reverse-index repo idx-path)
              ;; The replacement pack makes the selected inputs redundant.
              ;; Remove them, except packs protected by .keep, before
              ;; rebuilding the MIDX so it cannot advertise duplicate packs.
              (dolist (pack selected-packs)
                (let* ((base (file-name-sans-extension (aref pack 1)))
                       (keep (concat base ".keep")))
                  (unless (file-exists-p keep)
                    (dolist (suffix '(".idx" ".rev" ".bitmap" ".promisor"
                                      ".mtimes" ".pack"))
                      (let ((file (concat base suffix)))
                        (when (file-exists-p file) (ngit-delete-file file)))))))
              ;; The pack list may have been cached before this repack wrote
              ;; a new pack or removed the selected inputs.
              (aset repo 3 nil))
            (let ((lock (ngit-repo-lock repo path)))
              (unwind-protect
                  (ngit-commit-lock lock (ngit-multi-pack-index--write-data repo) #o444)
                (ngit-unlock lock))
              (clrhash ngit-native--sizes)
              (ngit--midx-forget repo)))
          0))))))
     (t (ngit--emit ngit-multi-pack-index--usage)
        (ngit--die-with 129 "")))))

(provide 'ngit-multi-pack-index)
;;; ngit-multi-pack-index.el ends here
