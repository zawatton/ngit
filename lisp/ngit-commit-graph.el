;;; ngit-commit-graph.el --- commit graph command -*- lexical-binding: t; -*-

;;; Code:

(defvar ngit--replace-disabled)
(require 'ngit-shallow)
(require 'ngit-objects)
(require 'ngit-pack)
(require 'cl-lib)
(require 'seq)

(declare-function ngit-cli-options--missing-option-value "ngit-cli-options" (command arg))

(defvar ngit-commit-graph--filter-ranks nil
  "Packed-input order for allocating new changed-path filters.")

(declare-function ngit-multi-pack-index--check-existing-fanout "ngit-multi-pack-index" (path))

(defconst ngit-commit-graph--verify-usage
  (concat "usage: git commit-graph verify [--object-dir <dir>] [--shallow] [--[no-]progress]\n\n"
          "    --[no-]object-dir <dir>\n                          the object directory to store the graph\n"
          "    --[no-]shallow        if the commit-graph is split, only verify the tip file\n"
          "    --[no-]progress       force progress reporting\n\n"))
(defconst ngit-commit-graph--write-usage
  (concat "usage: git commit-graph write [--object-dir <dir>] [--append]\n"
          "                              [--split[=<strategy>]] [--reachable | --stdin-packs | --stdin-commits]\n"
          "                              [--changed-paths] [--[no-]max-new-filters <n>] [--[no-]progress]\n"
          "                              <split-options>\n\n"
          "    --[no-]object-dir <dir>\n                          the object directory to store the graph\n"
          "    --[no-]reachable      start walk at all refs\n"
          "    --[no-]stdin-packs    scan pack-indexes listed by stdin for commits\n"
          "    --[no-]stdin-commits  start walk at commits listed by stdin\n"
          "    --[no-]append         include all commits already in the commit-graph file\n"
          "    --[no-]changed-paths  enable computation for changed paths\n"
          "    --split[=...]         allow writing an incremental commit-graph file\n"
          "    --[no-]max-commits <n>\n                          maximum number of commits in a non-base split commit-graph\n"
          "    --[no-]size-multiple <n>\n                          maximum ratio between two levels of a split commit-graph\n"
          "    --[no-]expire-time <expiry-date>\n                          only expire files older than a given date-time\n"
          "    --[no-]max-new-filters ...\n                          maximum number of changed-path Bloom filters to compute\n"
          "    --[no-]progress       force progress reporting\n\n"))
(defconst ngit-commit-graph--usage
  (concat "usage: git commit-graph verify [--object-dir <dir>] [--shallow] [--[no-]progress]\n"
          "   or: git commit-graph write [--object-dir <dir>] [--append]\n"
          "                              [--split[=<strategy>]] [--reachable | --stdin-packs | --stdin-commits]\n"
          "                              [--changed-paths] [--[no-]max-new-filters <n>] [--[no-]progress]\n"
          "                              <split-options>\n\n"
          "    --[no-]object-dir <dir>\n                          the object directory to store the graph\n\n"))

(defun ngit-commit-graph--u32 (n)
  (ngit-pack--u32 n))

(defun ngit-commit-graph--u64 (n)
  (ngit-pack--u64 n))

(defun ngit-commit-graph--read-u32 (data at)
  (+ (ash (aref data at) 24) (ash (aref data (+ at 1)) 16)
     (ash (aref data (+ at 2)) 8) (aref data (+ at 3))))

(defun ngit-commit-graph--read-u64 (data at)
  (+ (ash (ngit-commit-graph--read-u32 data at) 32)
     (ngit-commit-graph--read-u32 data (+ at 4))))

(defun ngit-commit-graph--murmur3 (bytes seed)
  "Return the 32-bit Murmur3 hash of BYTES with SEED."
  (let ((h seed) (i 0) (n (length bytes)))
    (while (<= (+ i 4) n)
      (let ((k 0))
        (dotimes (j 4)
          (let ((byte (aref bytes (+ i j))))
            (when (> byte 127) (setq byte (- byte 256)))
            (setq k (logior k (ash byte (* j 8))))))
        (setq k (logand #xffffffff (* k #xcc9e2d51)))
        (setq k (logand #xffffffff (logior (ash k 15) (ash k -17)))
              k (logand #xffffffff (* k #x1b873593))
              h (logand #xffffffff (logxor h k))
              h (logand #xffffffff (logior (ash h 13) (ash h -19)))
              h (logand #xffffffff (+ (* h 5) #xe6546b64))))
      (setq i (+ i 4)))
    (let ((k 0) (tail (- n i)))
      (dotimes (j tail)
        (let ((byte (aref bytes (+ i j))))
          (when (> byte 127) (setq byte (- byte 256)))
          ;; Murmur3's tail is XOR-composed. This matters for version 1's
          ;; signed-char compatibility when UTF-8 bytes are above 0x7f.
          (setq k (logxor k (ash byte (* j 8))))))
      (when (> tail 0)
        (setq k (logand #xffffffff (* k #xcc9e2d51)))
        (setq k (logand #xffffffff (logior (ash k 15) (ash k -17)))
              k (logand #xffffffff (* k #x1b873593))
              h (logand #xffffffff (logxor h k))))
      (setq h (logand #xffffffff (logxor h n))
            h (logand #xffffffff (logxor h (ash h -16)))
            h (logand #xffffffff (* h #x85ebca6b))
            h (logand #xffffffff (logxor h (ash h -13)))
            h (logand #xffffffff (* h #xc2b2ae35))
            h (logand #xffffffff (logxor h (ash h -16))))
      h)))

(defun ngit-commit-graph--bloom-filter (paths)
  "Build a commit-graph Bloom filter for PATHS."
  ;; Git hashes each changed pathname and each parent directory name. This
  ;; lets a query for a directory use the same filter as its descendants.
  (let* ((bloom-paths nil)
         (size nil) (bits nil) (filter nil))
    (dolist (path paths)
      (let ((at 0))
        (while (string-match "/" path at)
          (cl-pushnew (substring path 0 (1- (match-end 0))) bloom-paths :test #'equal)
          (setq at (match-end 0))))
      (cl-pushnew path bloom-paths :test #'equal))
    (setq size (if (or (null bloom-paths) (> (length bloom-paths) 512))
                   1
                 (max 1 (/ (+ (* 10 (length bloom-paths)) 7) 8)))
          bits (* size 8) filter (make-string size 0))
    (when (> (length bloom-paths) 512) (setq filter (make-string 1 #xff)))
    (dolist (path bloom-paths)
      (let* ((bytes (if (multibyte-string-p path)
                        (encode-coding-string path 'utf-8 t)
                      path))
             (h1 (ngit-commit-graph--murmur3 bytes #x293ae76f))
             (h2 (ngit-commit-graph--murmur3 bytes #x7e646e2c)))
        (dotimes (i 7)
          ;; Git's double hashing uses uint32 arithmetic before reducing to
          ;; the filter size.  Keeping the unbounded product changes filters
          ;; when a commit touches more than one path.
          (let ((bit (% (logand (+ h1 (* i h2)) #xffffffff) bits)))
            (aset filter (/ bit 8)
                  (logior (aref filter (/ bit 8)) (ash 1 (% bit 8))))))))
    (string-as-unibyte filter)))

(defun ngit-commit-graph--tree-for (repo oid)
  (ngit-header (ngit-parse-commit (cdr (ngit-read-object repo (ngit-unhex oid)))) "tree"))

(defun ngit-commit-graph--valid-object-dir-p (repo path)
  (ignore repo)
  (file-directory-p path))

(defun ngit-commit-graph--table-error (data chunks limit)
  "Return the diagnostic of a damaged table of CHUNKS chunks in DATA, or nil.
Chunks follow each other and end before LIMIT; the entry after the last
one has no name."
  (let ((i 0) answer)
    (while (and (< i chunks) (not answer))
      (let* ((at (+ 8 (* i 12)))
             (offset (ngit-commit-graph--read-u64 data (+ at 4)))
             (next (ngit-commit-graph--read-u64 data (+ at 16))))
        (setq answer
              (cond ((zerop (ngit-commit-graph--read-u32 data at))
                     "error: terminating chunk id appears earlier than expected\n")
                    ((or (< next offset) (> next limit))
                     (format "error: improper chunk offset(s) %x and %x\n" offset next)))
              i (1+ i))))
    (or answer
        (let ((id (ngit-commit-graph--read-u32 data (+ 8 (* chunks 12)))))
          (unless (zerop id) (format "error: final chunk has non-zero id %x\n" id))))))

(defun ngit-commit-graph--improper-offset-message (path)
  "Return Git's chunk-offset diagnostic for a graph with misplaced chunks."
  (when (file-exists-p path)
    (let* ((size (ngit-native-file-size path))
           (data (ngit-native-read-file path size))
           (chunks (and (>= size 8) (aref data 6)))
           (table-end (and chunks (+ 8 (* 12 (1+ chunks)))))
           (entries nil) (count nil) (expected table-end) (prior nil) answer)
      (when (and chunks (equal (substring data 0 4) "CGPH")
                 (<= table-end (- size ngit-hash-raw)))
        (setq answer (ngit-commit-graph--table-error data chunks (- size ngit-hash-raw)))
        (dotimes (i chunks)
          (let ((at (+ 8 (* i 12))))
            (push (cons (substring data at (+ at 4))
                        (ngit-commit-graph--read-u64 data (+ at 4))) entries)))
        (setq entries (nreverse entries))
        (when (and (null answer) entries (/= (cdar entries) table-end))
          (setq answer
                (format "error: improper chunk offset(s) %x and %x\n"
                        (cdar entries) (or (cdadr entries)
                                           (ngit-commit-graph--read-u64
                                            data (+ 12 (* chunks 12)))))))
        (let ((fanout (cdr (assoc "OIDF" entries))))
          (when (and fanout (<= (+ fanout 1024) size))
            (setq count (ngit-commit-graph--read-u32 data (+ fanout 1020)))))
        (when (and count (null answer))
          (let ((rest entries))
          (while rest
            (let* ((entry (pop rest))
                   (following (or (cadr rest)
                                  (cons "END" (ngit-commit-graph--read-u64
                                               data (+ 12 (* chunks 12))))))
                   (id (car entry)) (offset (cdr entry))
                   (chunk-size
                    (cond ((equal id "OIDF") 1024)
                          ((equal id "OIDL") (* count ngit-hash-raw))
                          ((equal id "CDAT") (* count (+ ngit-hash-raw 16)))
                          ((member id '("GDA2" "GDO2" "BIDX")) (* count 4))
                          ((equal id "BASE") (* (aref data 7) ngit-hash-raw))
                          ((<= offset (cdr following) (- size ngit-hash-raw))
                           (- (cdr following) offset)))))
              (when (and (null answer) (/= offset expected))
                (setq answer
                      (format "error: improper chunk offset(s) %x and %x\n"
                              (or prior offset) offset)))
              (setq prior offset)
              (when chunk-size (setq expected (+ offset chunk-size)))))
          )
          (unless (assoc "BDAT" entries)
            (let ((terminator
                   (ngit-commit-graph--read-u64 data (+ 12 (* chunks 12)))))
              (when (and (null answer) (/= terminator expected))
                (setq answer
                      (format "error: improper chunk offset(s) %x and %x\n"
                              (or prior expected) terminator))))))
        answer))))

(defun ngit-commit-graph--fanout-diagnostic (path)
  "Return the diagnostic for an out-of-order commit-graph fanout."
  (when (file-exists-p path)
    (let* ((size (ngit-native-file-size path))
           (data (ngit-native-read-file path size))
           (chunks (and (>= size 20) (aref data 6))) fanout)
      (when (and chunks (equal (substring data 0 4) "CGPH"))
        (dotimes (i chunks)
          (let ((at (+ 8 (* i 12))))
            (when (equal (substring data at (+ at 4)) "OIDF")
              (setq fanout (ngit-commit-graph--read-u64 data (+ at 4))))))
        )
      (when (and fanout (<= (+ fanout 1024) (- size ngit-hash-raw)))
        (let ((last 0) (i 0) bad)
          (while (and (< i 256) (not bad))
            (let ((now (ngit-commit-graph--read-u32 data (+ fanout (* i 4)))))
              (when (< now last) (setq bad t))
              (setq last now i (1+ i))))
          (when bad
            (concat "error: commit-graph fanout values out of order\n"
                    "error: commit-graph required OID fanout chunk missing or corrupted\n")))))))

(defun ngit-commit-graph--load-diagnostic (path)
  "Return a graph header, chunk table, or fanout diagnostic for PATH."
  (when (file-exists-p path)
    (let ((header (ngit-native-read-bytes path 0 4)))
      (or (and (= (length header) 4)
               (not (equal header "CGPH"))
               (format "error: commit-graph signature %x does not match signature 43475048\n"
                       (ngit-commit-graph--read-u32 header 0)))
          (ngit-commit-graph--improper-offset-message path)
          (ngit-commit-graph--fanout-diagnostic path)))))

(defun ngit-commit-graph--verify-file
    (path &optional base-count parent-count expected-base-hashes write-commits layout-only)
  "Verify a commit graph at PATH and return an error message or nil."
  (when (file-exists-p path)
    (let* ((size (ngit-native-file-size path))
           (data (ngit-native-read-file path size))
           (payload (- size ngit-hash-raw))
           (chunks (and (>= size 8) (aref data 6)))
           (table-end (and chunks (+ 8 (* 12 (1+ chunks)))))
           (entries (make-hash-table :test 'equal)) (previous 0))
      (cond
       ((or (< size (+ 20 ngit-hash-raw))
            (not (equal (substring data 0 4) "CGPH")))
        "error: commit-graph file is invalid\n")
       ((or (/= (aref data 4) 1)
            (/= (aref data 5) (if (= ngit-hash-raw 32) 2 1))
            (> table-end payload))
        "error: commit-graph file is invalid\n")
       ((ngit-commit-graph--table-error data chunks payload))
       (t
        (let ((i 0))
          (while (< i chunks)
            (let* ((at (+ 8 (* i 12)))
                   (id (substring data at (+ at 4)))
                   (offset (ngit-commit-graph--read-u64 data (+ at 4))))
              (puthash id offset entries)
              (setq i (1+ i))))
        (let* ((fanout-at (gethash "OIDF" entries))
               (oid-at (gethash "OIDL" entries))
               (cdat-at (gethash "CDAT" entries))
               (bidx-at (gethash "BIDX" entries))
               (bdat-at (gethash "BDAT" entries))
               (base-at (gethash "BASE" entries))
               (next (ngit-commit-graph--read-u64 data (+ 12 (* chunks 12))))
               (count (and fanout-at
                           (ngit-commit-graph--read-u32 data (+ fanout-at 1020)))))
          (cond
           ((or (null fanout-at) (null oid-at) (null cdat-at))
            "error: commit-graph required OID fanout chunk missing or corrupted\n")
           ((or (/= (aref data 7) (or base-count 0))
                (/= chunks (+ 4 (if bidx-at 2 0) (if base-at 1 0)))
                (not (eq (null bidx-at) (null bdat-at)))
                (if (> (or base-count 0) 0) (null base-at) (not (null base-at)))
                (/= fanout-at table-end) (< oid-at fanout-at)
                (< cdat-at oid-at) (> next payload)
                (/= (- oid-at fanout-at) 1024)
                (/= (- cdat-at oid-at) (* count ngit-hash-raw))
                (< (- (or bidx-at bdat-at base-at next) cdat-at)
                   (* count (+ ngit-hash-raw 16)))
                (and bidx-at
                     (or (< bidx-at cdat-at)
                         (/= (- bdat-at bidx-at) (* 4 count))
                         (< (- (or base-at next) bdat-at) 12)
                         (/= (ngit-commit-graph--read-u32 data bdat-at) 1)
                         (/= (ngit-commit-graph--read-u32 data (+ bdat-at 4)) 7)
                         (/= (ngit-commit-graph--read-u32 data (+ bdat-at 8)) 10)))
                (and base-at (/= (- next base-at) (* (or base-count 0) ngit-hash-raw))))
            "error: commit-graph file is invalid\n")
           ((and expected-base-hashes
                 (not (equal (substring data base-at next)
                             (mapconcat #'ngit-unhex expected-base-hashes ""))))
            "error: commit-graph base graph list is invalid\n")
           ((and (not write-commits)
                 (not (equal (ngit-native-hash (substring data 0 payload))
                             (substring data payload))))
            "the commit-graph file has incorrect checksum and is likely corrupt\n")
           (layout-only nil)
           (t
            (let ((last nil) (j 0) (bad-parent nil))
              (while (< j count)
                (let* ((oid (substring data (+ oid-at (* j ngit-hash-raw))
                                       (+ oid-at (* (1+ j) ngit-hash-raw))))
                       (p1 (ngit-commit-graph--read-u32 data (+ cdat-at (* j (+ ngit-hash-raw 16)) ngit-hash-raw)))
                       (p2 (ngit-commit-graph--read-u32 data (+ cdat-at (* j (+ ngit-hash-raw 16)) ngit-hash-raw 4))))
                  (when (and last (not (string< last oid))) (setq bad-parent 'oid))
                  (let* ((limit (+ (or parent-count 0) count))
                         (invalid (cond ((and (/= p1 #x70000000) (>= p1 limit)) p1)
                                        ((and (/= p2 #x70000000) (< p2 #x80000000)
                                              (>= p2 limit)) p2))))
                    (when invalid
                      (when (and write-commits (gethash (ngit-hex oid) write-commits))
                        (ngit--die "fatal: invalid parent position %d" invalid))
                      (setq bad-parent 'parent)))
                  (setq last oid j (1+ j))))
              (cond ((eq bad-parent 'oid) "error: commit-graph OID order is invalid\n")
                    (bad-parent "error: commit-graph parent position is invalid\n")
                    (t nil))))))))))))

(defun ngit-commit-graph--file-oids
    (path &optional base-count parent-count base-hashes allow-bad-checksum)
  "Read OIDs in a structurally valid graph at PATH.
ALLOW-BAD-CHECKSUM permits a caller to test whether a write is redundant."
  (let ((failure (ngit-commit-graph--verify-file path base-count parent-count base-hashes)))
    (when (or (null failure)
              (and allow-bad-checksum (string-match-p "incorrect checksum" failure)))
      (when (file-exists-p path)
        (let* ((data (ngit-native-read-file path (ngit-native-file-size path)))
               (chunks (aref data 6)) (oid-at nil) (fanout-at nil))
          (dotimes (i chunks)
            (let ((at (+ 8 (* i 12)))
                  (id (substring data (+ 8 (* i 12)) (+ 12 (* i 12)))))
              (cond ((equal id "OIDL") (setq oid-at (ngit-commit-graph--read-u64 data (+ at 4))))
                    ((equal id "OIDF") (setq fanout-at (ngit-commit-graph--read-u64 data (+ at 4)))))))
          (let ((count (ngit-commit-graph--read-u32 data (+ fanout-at 1020))) out)
            (dotimes (i count)
              (push (ngit-hex (substring data (+ oid-at (* i ngit-hash-raw))
                                        (+ oid-at (* (1+ i) ngit-hash-raw)))) out))
            (nreverse out)))))))

(defun ngit-commit-graph--write-locked (repo path data)
  (ngit-create-directory (file-name-directory path) t)
  (let ((lock (ngit-repo-lock repo path)))
    (unwind-protect
        (ngit-commit-lock lock data #o444)
      (ngit-unlock lock))))

(defun ngit-commit-graph--split-hashes (object-dir)
  (let ((chain (expand-file-name "info/commit-graphs/commit-graph-chain" object-dir)))
    (if (file-exists-p chain)
        (split-string (ngit-native-read-file chain (ngit-native-file-size chain)) "\n" t)
      nil)))

(defun ngit-commit-graph--has-chunk-p (path chunk)
  "Whether commit-graph PATH contains CHUNK in its chunk table."
  (when (file-exists-p path)
    (let* ((size (ngit-native-file-size path))
           (data (ngit-native-read-file path size))
           (count (and (>= size 8) (aref data 6)))
           (i 0) found)
      (while (and count (< i count) (not found)
                  (<= (+ 12 (* 12 i)) size))
        (setq found (equal (substring data (+ 8 (* 12 i)) (+ 12 (* 12 i))) chunk)
              i (1+ i)))
      found)))

(defun ngit-commit-graph--layers (object-dir)
  "Return (HASH PATH OIDS) for the valid layers, from oldest to newest."
  (let* ((mono (expand-file-name "info/commit-graph" object-dir))
         (oids (ngit-commit-graph--file-oids mono)))
    (if oids
        (let* ((size (ngit-native-file-size mono))
               (hash (ngit-hex (ngit-native-read-bytes
                                mono (- size ngit-hash-raw) ngit-hash-raw))))
          (list (list hash mono oids)))
      (let ((dir (expand-file-name "info/commit-graphs" object-dir))
            hashes layers (total 0))
        (catch 'invalid
          (dolist (hash (ngit-commit-graph--split-hashes object-dir))
            (let* ((path (expand-file-name (concat "graph-" hash ".graph") dir))
                   (oids (ngit-commit-graph--file-oids path (length hashes) total hashes)))
              (unless oids (throw 'invalid nil))
              (push (list hash path oids) layers)
              (setq hashes (append hashes (list hash))
                    total (+ total (length oids)))))
          (nreverse layers))))))

(declare-function ngit-maint--expiry "ngit-maint" (value now &optional error-description))

(defun ngit-commit-graph--expire-layers (dir keep expire-time)
  (when (file-directory-p dir)
    (let* ((now (float-time))
           (cutoff (cond ((equal expire-time "never") nil)
                         ((or (null expire-time) (equal expire-time "now")) now)
                         (t (require 'ngit-maint)
                            (ngit-maint--expiry expire-time (floor now))))))
      (when cutoff
        (dolist (path (directory-files dir t "\\`graph-[0-9a-f]+\\.graph\\'"))
          (when (and (not (member path keep))
                     (<= (float-time (file-attribute-modification-time
                                      (file-attributes path)))
                         cutoff))
            (ngit-delete-file path)))))))

(defun ngit-commit-graph--write-split (repo object-dir commits layers split multiple max-commits
                                           changed-paths max-new-filters filters expire-time
                                           &optional cached-trees)
  (let* ((dir (expand-file-name "info/commit-graphs" object-dir))
         (chain (expand-file-name "commit-graph-chain" dir))
         (mono (expand-file-name "info/commit-graph" object-dir))
         (remaining (unless (eq split 'replace) (reverse layers)))
         (old (make-hash-table :test 'equal)))
    (dolist (layer remaining)
      (dolist (oid (nth 2 layer)) (puthash oid t old)))
    (let* ((new (seq-remove (lambda (entry) (gethash (car entry) old)) commits))
           (size (length new)))
      (when (or new (eq split 'replace))
        (when (eq split 'merge)
          (while (and remaining
                      (or (<= (length (nth 2 (car remaining))) (* size multiple))
                          (and (> max-commits 0) (> size max-commits))))
            (let ((oids (nth 2 (pop remaining))))
              (setq size (+ size (length oids)))
              (dolist (oid oids) (remhash oid old)))))
        (let* ((base (nreverse remaining))
               (base-hashes (mapcar #'car base))
               (base-oids (apply #'append (mapcar (lambda (layer) (nth 2 layer)) base)))
               (merged (ngit-commit-graph--commits
                        repo (append (mapcar #'car commits)
                                     (apply #'append
                                            (mapcar (lambda (layer) (nth 2 layer))
                                                    (unless (eq split 'replace) layers))))
                        t))
               (new (seq-remove (lambda (entry) (gethash (car entry) old)) merged))
               (data (ngit-commit-graph--make repo new merged base-oids base-hashes
                                              changed-paths max-new-filters filters cached-trees))
               (hash (ngit-hex (substring data (- (length data) ngit-hash-raw))))
               (path (expand-file-name (concat "graph-" hash ".graph") dir))
               (keep (list path)))
          (ngit-create-directory dir t)
          (dolist (layer base)
            (let* ((old-path (nth 1 layer))
                   (layer-path (expand-file-name (concat "graph-" (car layer) ".graph") dir)))
              (when (equal old-path mono)
                (ngit-commit-graph--write-locked
                 repo layer-path (ngit-native-read-file mono (ngit-native-file-size mono))))
              (push layer-path keep)))
          (ngit-commit-graph--write-locked repo path data)
          (ngit-commit-graph--write-locked
           repo chain (concat (mapconcat #'identity (append base-hashes (list hash)) "\n") "\n"))
          (when (file-exists-p mono) (ngit-delete-file mono))
          (ngit-commit-graph--expire-layers dir keep expire-time))))))

(defun ngit-commit-graph--verify-split (object-dir shallow)
  (let* ((dir (expand-file-name "info/commit-graphs" object-dir))
         (hashes (ngit-commit-graph--split-hashes object-dir))
         (total 0) failure)
    (when hashes
      (let ((i 0))
        (while (and (< i (length hashes)) (not failure))
          (let* ((hash (nth i hashes))
                 (path (expand-file-name (concat "graph-" hash ".graph") dir))
                 (tip (= i (1- (length hashes)))))
            (setq failure (if (not (file-exists-p path))
                              "error: commit-graph file is missing\n"
                            (ngit-commit-graph--verify-file
                             path i total (seq-take hashes i))))
            (when (and failure (not tip))
              (setq failure
                    (concat "warning: commit-graph chain does not match\n"
                            "warning: unable to find all commit-graph files\n"
                            failure
                            "error: one or more commit-graph chain files could not be loaded\n")))
            (unless failure
              (let ((data (ngit-native-read-file path (ngit-native-file-size path))))
                (unless (equal hash (ngit-hex (substring data (- (length data) ngit-hash-raw))))
                  (setq failure "error: commit-graph chain hash mismatch\n")))
              (unless failure
                (setq total (+ total
                               (length (ngit-commit-graph--file-oids
                                        path i total (seq-take hashes i)))))))
            (setq i (1+ i))))))
    failure))

(defun ngit-commit-graph--commits (repo &optional roots use-roots)
  (let ((pending (if use-roots (copy-sequence roots)
                   (delq nil (mapcar (lambda (ref) (nth 1 ref)) (ngit-list-refs repo)))))
        (seen (make-hash-table :test 'equal)) commits)
    (while pending
      (let ((oid (pop pending)))
        (unless (gethash oid seen)
          (puthash oid t seen)
          (let ((obj (ngit-read-object repo (ngit-unhex oid))))
            (cond
             ((eq (car obj) 'commit)
              (push (cons oid (cdr obj)) commits)
              (dolist (parent (ngit-header-all (ngit-parse-commit (cdr obj)) "parent"))
                (push parent pending)))
             ((eq (car obj) 'tag)
              (let ((target (ngit-peel repo oid nil t)))
                (when target (push target pending)))))))))
    (sort commits (lambda (a b) (string< (car a) (car b))))))

(defun ngit-commit-graph--packed-commit-oids (repo &optional recent-first)
  "Return commit IDs stored in REPO's packs, newest pack first if RECENT-FIRST."
  (let ((packs (ngit-repo-packs repo)) oids)
    (when (and recent-first packs)
      (let ((rank (make-hash-table :test 'equal))
            (i 0)
            (directory (expand-file-name "pack" (ngit--objects-dir repo))))
        ;; NeLisp's unsorted directory-files returns the last entry read first,
        ;; the same order Git gets by prepending each discovered pack.
        (dolist (index (directory-files directory t "\\.idx\\'" t))
          (puthash index i rank)
          (setq i (1+ i)))
        (setq packs
              (mapcar #'cdr
                      (sort (mapcar (lambda (pack)
                                      (let ((attrs (file-attributes (aref pack 0))))
                                        (cons (if attrs
                                                  (floor (float-time
                                                          (file-attribute-modification-time attrs)))
                                                0)
                                              pack)))
                                    packs)
                            (lambda (a b)
                              (if (= (car a) (car b))
                                  (< (gethash (aref (cdr a) 1) rank i)
                                     (gethash (aref (cdr b) 1) rank i))
                                (> (car a) (car b)))))))))
    (dolist (pack packs)
      (dolist (record (ngit-pack--scan (aref pack 0)))
        (when (eq (aref record 6) 'commit)
          (push (ngit-hex (aref record 8)) oids))))
    (delete-dups (nreverse oids))))

(defun ngit-commit-graph--old-filters (layers)
  (let ((filters (make-hash-table :test 'equal)))
    (dolist (layer layers)
      (let* ((path (nth 1 layer))
             (data (ngit-native-read-file path (ngit-native-file-size path)))
             bidx bdat (offset 0) (i 0))
        (dotimes (j (aref data 6))
          (let ((at (+ 8 (* 12 j))))
            (pcase (substring data at (+ at 4))
              ("BIDX" (setq bidx (ngit-commit-graph--read-u64 data (+ at 4))))
              ("BDAT" (setq bdat (ngit-commit-graph--read-u64 data (+ at 4)))))))
        (when (and bidx bdat)
          (setq bdat (+ bdat 12))
          (dolist (oid (nth 2 layer))
            (let ((next (ngit-commit-graph--read-u32 data (+ bidx (* 4 i)))))
              (when (> next offset)
                (puthash oid (substring data (+ bdat offset) (+ bdat next)) filters))
              (setq offset next i (1+ i)))))))
    filters))

(defun ngit-commit-graph--make (repo commits &optional all-commits base-oids base-hashes
                                          changed-paths max-new-filters filters cached-trees)
  (let* ((count (length commits)) (index (make-hash-table :test 'equal))
         (headers (make-hash-table :test 'equal)) (times (make-hash-table :test 'equal))
         (gens (make-hash-table :test 'equal)) (corrected-times (make-hash-table :test 'equal))
         (fanout (make-string 1024 0))
         (oidl (make-string 0 0)) (cdat (make-string 0 0)) (gda (make-string 0 0))
         (bidx (make-string 0 0)) (bdat (make-string 0 0))
         (hash-size ngit-hash-raw) (at 0)
         (base-data (mapconcat #'ngit-unhex base-hashes "")))
    (dolist (oid base-oids)
      (puthash oid at index)
      (setq at (1+ at)))
    (dolist (entry commits)
      (puthash (car entry) at index)
      (setq at (1+ at)))
    (dolist (entry (or all-commits commits))
      (let* ((parsed (ngit-parse-commit (cdr entry)))
             (parents (ngit-header-all parsed "parent"))
             (committer (ngit-header parsed "committer"))
             (words (and committer (split-string committer " " t)))
             (time (and words (string-to-number (nth (- (length words) 2) words)))))
        (puthash (car entry) (cons (ngit-header parsed "tree") parents) headers)
        (puthash (car entry) (or time 0) times)))
    (cl-labels ((generation (oid)
                  (or (gethash oid gens)
                      (let* ((p (cdr (gethash oid headers)))
                             (g (1+ (seq-max (cons 0 (mapcar #'generation p))))))
                        (puthash oid g gens) g)))
                (corrected-time (oid)
                  (or (gethash oid corrected-times)
                      (let* ((parents (cdr (gethash oid headers)))
                             (parent-date (seq-max (cons -1 (mapcar #'corrected-time parents))))
                             (date (max (gethash oid times 0) (1+ parent-date))))
                        (puthash oid date corrected-times) date))))
      (dolist (entry commits)
        (let* ((oid (car entry))
               (tree (or (and cached-trees (gethash oid cached-trees))
                         (car (gethash oid headers))))
               (parents (cdr (gethash oid headers)))
               (p1 (or (gethash (or (car parents) "") index) #x70000000))
               (p2 (or (gethash (or (cadr parents) "") index) #x70000000))
               (generation (min #x3fffffff (generation oid)))
               (time (logand #x3ffffffff (gethash oid times)))
               (corrected-date (corrected-time oid))
               (corrected (max 0 (- corrected-date (gethash oid times)))))
          (setq oidl (concat oidl (ngit-unhex oid)))
          (setq cdat (concat cdat (ngit-unhex tree)
                             (ngit-commit-graph--u32 p1)
                             (ngit-commit-graph--u32 p2)
                             (ngit-commit-graph--u32 (+ (ash generation 2) (ash time -32)))
                             (ngit-commit-graph--u32 time)))
          (puthash oid corrected-date corrected-times)
          (setq gda (concat gda (ngit-commit-graph--u32 corrected)))))
      (when changed-paths
        (setq bdat (concat (ngit-commit-graph--u32 1)
                           (ngit-commit-graph--u32 7)
                           (ngit-commit-graph--u32 10)))
        (let* ((offset 0)
               (remaining (or max-new-filters -1))
               (filters (or filters (make-hash-table :test 'equal)))
               (ordered (and (>= remaining 0)
                             (sort (copy-sequence commits)
                                   (lambda (a b)
                                     (let ((ra (and ngit-commit-graph--filter-ranks
                                                    (gethash (car a) ngit-commit-graph--filter-ranks)))
                                           (rb (and ngit-commit-graph--filter-ranks
                                                    (gethash (car b) ngit-commit-graph--filter-ranks))))
                                       (cond ((and ra rb) (< ra rb))
                                             (ra t)
                                             (rb nil)
                                             (t (< (corrected-time (car a))
                                                   (corrected-time (car b)))))))))))
          (dolist (entry (or ordered commits))
            (let ((oid (car entry)))
              (when (and (/= remaining 0) (not (gethash oid filters)))
                (let* ((headers-for-commit (gethash oid headers))
                       (tree (car headers-for-commit))
                       (parent (cadr headers-for-commit))
                       (old-tree (and parent (ngit-commit-graph--tree-for repo parent)))
                       (paths (mapcar (lambda (change) (aref change 0))
                                      (ngit-diff-trees repo (and old-tree (ngit-unhex old-tree))
                                                       (ngit-unhex tree)))))
                  (puthash oid (ngit-commit-graph--bloom-filter paths) filters)
                  (setq remaining (1- remaining))))))
          (dolist (entry commits)
            (let ((filter (gethash (car entry) filters "")))
              (setq offset (+ offset (length filter))
                    bidx (concat bidx (ngit-commit-graph--u32 offset))
                    bdat (concat bdat filter))))))
      (let ((counts (make-vector 256 0)))
        (dolist (entry commits)
          (let ((first (string-to-number (substring (car entry) 0 2) 16)))
            (aset counts first (1+ (aref counts first)))))
        (dotimes (i 256)
          (when (> i 0) (aset counts i (+ (aref counts i) (aref counts (1- i)))))
          (store-substring fanout (* i 4) (ngit-commit-graph--u32 (aref counts i)))))
      (let* ((chunk-count (+ 4 (if changed-paths 2 0) (if base-hashes 1 0)))
             (header (unibyte-string ?C ?G ?P ?H 1 (if (= hash-size 32) 2 1) chunk-count
                                     (length base-hashes)))
             (table-size (* 12 (1+ chunk-count)))
             (off1 (+ 8 table-size)) (off2 (+ off1 (length fanout)))
             (off3 (+ off2 (length oidl))) (off4 (+ off3 (length cdat)))
             (off5 (+ off4 (length gda)))
             (off6 (+ off5 (length bidx)))
             (off7 (+ off6 (length bdat)))
             (off8 (+ off7 (length base-data)))
             (table (concat "OIDF" (ngit-commit-graph--u64 off1)
                            "OIDL" (ngit-commit-graph--u64 off2)
                            "CDAT" (ngit-commit-graph--u64 off3)
                            "GDA2" (ngit-commit-graph--u64 off4)
                            (if changed-paths
                                (concat "BIDX" (ngit-commit-graph--u64 off5)
                                        "BDAT" (ngit-commit-graph--u64 off6)) "")
                            (if base-hashes
                                (concat "BASE" (ngit-commit-graph--u64 off7)) "")
                            (unibyte-string 0 0 0 0) (ngit-commit-graph--u64 off8)))
             (data (concat header table fanout oidl cdat gda bidx bdat base-data)))
        (concat data (ngit-native-hash data))))))

(defun ngit-commit-graph--write-roots (repo object-dir source &optional recent-first)
  (pcase source
    ('reachable (delq nil (mapcar (lambda (ref) (nth 1 ref)) (ngit-list-refs repo))))
    ((or 'stdin-commits 'stdin-packs)
     (let* ((input (ngit-native-read-stdin))
            (lines (and (> (length input) 0) (split-string input "\n")))
            (packdir (expand-file-name "pack" object-dir))
            roots)
       (when (and lines (string-suffix-p "\n" input))
         (setq lines (butlast lines)))
       (dolist (line lines)
         (if (eq source 'stdin-commits)
             (progn
               (unless (ngit-hex-p line ngit-hash-hex)
                 (ngit--die-with 1 "error: unexpected non-hex object ID: %s" line))
               (let ((obj (condition-case nil (ngit-read-object repo (ngit-unhex line))
                            (error nil))))
                 (unless obj (ngit--die-with 1 "error: invalid object: %s" line))
                 (when (memq (car obj) '(commit tag))
                   (push (downcase line) roots))))
           (let* ((index (expand-file-name line packdir))
                  (pack (and (string-suffix-p ".idx" index)
                             (concat (substring index 0 -4) ".pack"))))
             (unless (and pack (file-exists-p index) (file-exists-p pack))
               (ngit--die-with 1 "error: error adding pack %s"
                               (file-relative-name index (ngit-repo-toplevel repo))))
             (dolist (record (ngit-pack--scan pack))
               (when (eq (aref record 6) 'commit)
                 (push (ngit-hex (aref record 8)) roots))))))
       (nreverse roots)))
    (_ (ngit-commit-graph--packed-commit-oids repo recent-first))))

(defun ngit-commit-graph--each-tree (path visit)
  "Call VISIT with the binary commit, tree, and direct parent IDs."
  (let* ((data (ngit-native-read-file path (ngit-native-file-size path)))
         (width ngit-hash-raw)
         names commits)
    (dotimes (i (aref data 6))
      (let ((at (+ 8 (* i 12))))
        (pcase (substring data at (+ at 4))
          ("OIDL" (setq names (ngit-commit-graph--read-u64 data (+ at 4))))
          ("CDAT" (setq commits (ngit-commit-graph--read-u64 data (+ at 4)))))))
    (when (and names commits)
      (dotimes (i (/ (- commits names) width))
        (let* ((name-at (+ names (* i width)))
               (commit-at (+ commits (* i (+ width 16))))
               (oid (substring data name-at (+ name-at width)))
               (tree (substring data commit-at (+ commit-at width))))
          (let ((parents nil))
            (dotimes (slot 2)
              (let ((position (ngit-commit-graph--read-u32
                               data (+ commit-at width (* slot 4)))))
                (when (< position (/ (- commits names) width))
                  (let ((at (+ names (* position width))))
                    (push (substring data at (+ at width)) parents)))))
            (funcall visit oid tree (nreverse parents))))))))

(defun ngit-commit-graph--replacement-trees (mono layers)
  "Return cached root trees from graphs used to select a replacement."
  (let ((trees (make-hash-table :test 'equal)))
    (dolist (path (or (and (ngit-commit-graph--file-oids mono nil nil nil t) (list mono))
                      (mapcar #'cadr layers)))
      (ngit-commit-graph--each-tree
       path (lambda (oid tree _parents)
              (puthash (ngit-hex oid) (ngit-hex tree) trees))))
    trees))

(defun ngit-commit-graph--failure-staging-closure (repo path roots)
  "Walk cached commit edges to classify loose copies staged before failure.
Only the classification uses graph metadata. Objects to copy are always
read from their actual packs, and no pack can be retired on this path."
  (let ((cached (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        (pending (copy-sequence roots))
        commits trees)
    (ngit-commit-graph--each-tree
     path
     (lambda (oid tree parents)
       (puthash (ngit-hex oid) (cons (ngit-hex tree) (mapcar #'ngit-hex parents)) cached)))
    (while pending
      (let ((oid (pop pending)))
        (unless (gethash oid seen)
          (puthash oid t seen)
          (let ((entry (gethash oid cached)))
            (if entry
                (progn
                  (push oid commits)
                  (when (ngit-object-exists-p repo (ngit-unhex (car entry)))
                    (push (car entry) trees))
                  (unless (ngit-shallow-p repo oid)
                    (setq pending (append (cdr entry) pending))))
              (let ((object (ngit-read-object repo (ngit-unhex oid))))
                (pcase (car object)
                  ('commit
                   (push oid commits)
                   (dolist (link (ngit-object-links object))
                     (cond ((eq (car link) 'tree) (push (cdr link) trees))
                           ((not (ngit-shallow-p repo oid)) (push (cdr link) pending)))))
                  ('tag
                   (push oid commits)
                   (dolist (link (ngit-object-links object)) (push (cdr link) pending)))
                  (_ (push oid trees)))))))))
    (nconc commits (ngit-pack-reachable repo trees))))

(defun ngit-commit-graph--check-pack-trees (repo path oids &optional on-missing-parent)
  "Reject a missing cached tree named by a commit selected for packing."
  (let ((failure (ngit-commit-graph--verify-file path nil nil nil nil t)))
    (when (and failure (string-match-p "incorrect checksum" failure))
      (let ((selected (make-hash-table :test 'equal)))
        (dolist (oid oids) (puthash oid t selected))
        (ngit-commit-graph--verify-file path nil nil nil selected)
        (ngit-commit-graph--each-tree
         path
         (lambda (oid tree parents)
           (when (gethash (ngit-hex oid) selected)
             (dolist (parent parents)
               (unless (ngit-object-exists-p repo parent)
                 (when on-missing-parent (funcall on-missing-parent path (ngit-hex parent)))
                 (ngit--die "fatal: unable to read %s" (ngit-hex parent))))
             (let* ((name (ngit-hex tree))
                    (type (condition-case err (ngit--object-type repo name)
                            (ngit-fatal (signal 'ngit-fatal (cdr err)))
                            (error nil))))
               (unless (eq type 'tree)
                 (ngit--die "fatal: bad tree object %s" name))))))))))

(defun ngit-commit-graph--verify-trees (repo path)
  "Compare the root trees in a structurally valid graph with its commits."
  (let (messages)
    (ngit-commit-graph--each-tree
     path
     (lambda (oid binary-tree _parents)
       (let* ((tree (ngit-hex binary-tree))
              (obj (condition-case nil (ngit-read-object repo oid) (error nil)))
               (actual (and (eq (car obj) 'commit)
                            (ngit-header (ngit-parse-commit (cdr obj)) "tree"))))
          (cond
           ((not obj)
            (let ((hex (ngit-hex oid)))
              (push (format (concat "error: Could not read %s\n"
                                    "failed to parse commit %s from object database for commit-graph\n")
                            hex hex)
                    messages)))
           ((and actual (not (equal tree actual)))
            (push (format "root tree OID for commit %s in commit-graph is %s != %s\n"
                          (ngit-hex oid) tree actual)
                  messages))))))
    (apply #'concat (nreverse messages))))

(defun ngit-commit-graph-verify (repo object-dir &optional shallow)
  "Report graph verification errors in OBJECT-DIR, returning their exit code."
  (let* ((single (expand-file-name "info/commit-graph" object-dir))
         (has-single (file-exists-p single))
         (failure (if has-single
                      (or (ngit-commit-graph--load-diagnostic single)
                          (ngit-commit-graph--verify-file single))
                    (ngit-commit-graph--verify-split object-dir shallow)))
         (checksum (and failure (string-match-p "checksum" failure)))
         (paths (cond ((and has-single (or (not failure) checksum)) (list single))
                      ((not failure)
                       (let ((layers (ngit-commit-graph--layers object-dir)))
                         (mapcar #'cadr (if shallow (last layers) layers))))))
         (objects (progn
                    (when (and paths (ngit-config-bool repo "core.multiPackIndex" t))
                      (ngit--midx-table repo))
                    (mapconcat (lambda (path) (ngit-commit-graph--verify-trees repo path))
                               paths ""))))
    (unless (and (null failure) (string-empty-p objects))
      (ngit-native-write-stderr (concat failure objects)))
    (cond ((and (null failure) (string-empty-p objects)) 0)
          ((and failure (string-match-p "one or more commit-graph chain files" failure)) 3)
          ((and checksum (string-empty-p objects)) 2)
          (t 1))))

(declare-function ngit--subcommand-error "ngit-cli" (subcommand usage))

(defun ngit-cmd-commit-graph (repo args)
  "Handle the commit-graph subcommands supported by ngit."
  (let ((ngit--replace-disabled t) (sub (pop args)))
    (when (equal sub "-h")
      (ngit--emit ngit-commit-graph--usage)
      (ngit--die-with 129 ""))
    (cond
     ((equal sub "write")
      (let ((append-graph nil) (changed-paths nil)
            (changed-paths-set nil)
            split sources
            (size-multiple 2) (max-commits 0) expire-time
            (max-new-filters nil)
            (object-dir (expand-file-name "objects" (ngit-repo-commondir repo)))
            (object-dir-name nil))
        (while args
          (let ((arg (pop args)))
            (cond
                  ((member arg '("--reachable" "--stdin-commits" "--stdin-packs"))
                   (cl-pushnew (intern (substring arg 2)) sources))
                  ((member arg '("--no-reachable" "--no-stdin-commits" "--no-stdin-packs"))
                   (setq sources (delq (intern (substring arg 5)) sources)))
                  ((and (string-prefix-p "--" arg) (> (length arg) 2)
                        (seq-some (lambda (name) (string-prefix-p arg name))
                                  '("--reachable" "--stdin-commits" "--stdin-packs")))
                   (let ((matches (seq-filter (lambda (name) (string-prefix-p arg name))
                                              '("--reachable" "--stdin-commits" "--stdin-packs"))))
                     (when (cdr matches)
                       (ngit-native-write-stderr
                        (format "error: ambiguous option: %s (could be --stdin-commits or --stdin-packs)\n"
                                (substring arg 2)))
                       (ngit--emit ngit-commit-graph--write-usage)
                       (ngit--die-with 129 ""))
                     (cl-pushnew (intern (substring (car matches) 2)) sources)))
                  ((or (equal arg "--append")
                       (and (string-prefix-p "--" arg) (> (length arg) 2)
                            (string-prefix-p (substring arg 2) "append")))
                   (setq append-graph t))
                  ((equal arg "--no-append") (setq append-graph nil))
                  ((or (equal arg "--changed-paths")
                       (and (string-prefix-p "--" arg) (> (length arg) 2)
                            (string-prefix-p (substring arg 2) "changed-paths")))
                   (setq changed-paths t changed-paths-set t))
                  ((equal arg "--no-changed-paths")
                   (setq changed-paths nil changed-paths-set t))
                  ((or (equal arg "--max-new-filters")
                       (string-prefix-p "--max-new-filters=" arg))
                   (let ((value (if (string-match "=" arg)
                                    (substring arg (1+ (match-beginning 0)))
                                  (pop args))))
                     (unless value
                       (ngit-cli-options--missing-option-value
                        "commit-graph" "--max-new-filters"))
                     (setq max-new-filters (string-to-number value))))
                  ((equal arg "--no-max-new-filters") (setq max-new-filters nil))
                  ((string-match "\\`--\\(max-commits\\|size-multiple\\|expire-time\\)\\(?:=\\(.*\\)\\)?\\'" arg)
                   (let* ((option (match-string 1 arg))
                          (value (or (match-string 2 arg) (pop args))))
                     (unless value
                       (ngit-cli-options--missing-option-value
                        "commit-graph" (concat "--" option)))
                     (pcase option
                       ("max-commits" (setq max-commits (string-to-number value)))
                       ("size-multiple" (setq size-multiple (string-to-number value)))
                       ("expire-time" (setq expire-time value)))))
                  ((equal arg "--no-max-commits") (setq max-commits 0))
                  ((equal arg "--no-size-multiple") (setq size-multiple 0))
                  ((equal arg "--no-expire-time") (setq expire-time nil))
                  ((equal arg "--split") (setq split 'merge))
                  ((equal arg "--split=no-merge") (setq split 'no-merge))
                  ((equal arg "--split=replace") (setq split 'replace))
                  ((string-prefix-p "--split=" arg)
                   (ngit--die "fatal: unrecognized --split argument, %s" (substring arg 8)))
                  ((member arg '("--progress" "--no-progress")) nil)
                  ((equal arg "--no-split") (setq split nil))
                  ((string-prefix-p "--object-dir=" arg)
                   (setq object-dir-name (substring arg 13)
                         object-dir (expand-file-name object-dir-name)))
                  ((or (equal arg "--object-dir")
                       (and (string-prefix-p "--" arg) (> (length arg) 2)
                            (string-prefix-p (substring arg 2) "object-dir")))
                   (unless args
                     (ngit-native-write-stderr "error: option `object-dir' requires a value\n")
                     (ngit--die-with 129 ""))
                   (setq object-dir-name (pop args)
                         object-dir (expand-file-name object-dir-name)))
                  ((member arg '("--no-object-dir"))
                   (setq object-dir (expand-file-name "objects" (ngit-repo-commondir repo))
                         object-dir-name nil))
                  ((equal arg "-h")
                   (ngit--emit ngit-commit-graph--write-usage)
                   (ngit--die-with 129 ""))
                  ((string-prefix-p "-" arg)
                   (ngit-native-write-stderr
                    (concat (format "error: unknown option `%s'\n" (substring arg 2))
                            ngit-commit-graph--write-usage))
                   (ngit--die-with 129 ""))
                  (t
                   (ngit-native-write-stderr ngit-commit-graph--write-usage)
                   (ngit--die-with 129 "")))))
        (when (cdr sources)
          (ngit--die "fatal: use at most one of --reachable, --stdin-commits, or --stdin-packs"))
        (when (and object-dir-name (not (ngit-commit-graph--valid-object-dir-p repo object-dir)))
          (ngit--die "fatal: could not find object directory matching %s" object-dir-name))
        ;; As in git, a graph cannot describe a history that a shallow file cuts.
        (unless (ngit-shallow-oids repo)
        (let* ((graph-path (expand-file-name "info/commit-graph" object-dir))
               (diagnostic (or (ngit-commit-graph--improper-offset-message graph-path)
                               (ngit-commit-graph--fanout-diagnostic graph-path)))
               (layers (ngit-commit-graph--layers object-dir))
               (source (car sources))
               (midx (expand-file-name "pack/multi-pack-index" object-dir))
               (ngit-commit-graph--filter-ranks nil)
               roots)
          (when (and (file-exists-p midx) (ngit-config-bool repo "core.multipackindex" t))
            (require 'ngit-multi-pack-index)
            (ngit-multi-pack-index--check-existing-fanout midx))
          (when diagnostic (ngit-native-write-stderr diagnostic))
          (setq roots (ngit-commit-graph--write-roots repo object-dir source max-new-filters))
          (when (and max-new-filters (memq source '(nil stdin-packs)))
            (setq ngit-commit-graph--filter-ranks (make-hash-table :test 'equal))
            (let ((rank 0))
              (dolist (oid roots)
                (unless (gethash oid ngit-commit-graph--filter-ranks)
                  (puthash oid rank ngit-commit-graph--filter-ranks)
                  (setq rank (1+ rank))))))
          (when append-graph
            (setq roots (append roots (apply #'append (mapcar (lambda (layer) (nth 2 layer)) layers)))))
          (unless changed-paths-set
            (setq changed-paths
                  (seq-some (lambda (layer)
                              (ngit-commit-graph--has-chunk-p (nth 1 layer) "BIDX"))
                            layers)))
          (let ((commits (ngit-commit-graph--commits repo roots t))
                (filters (and changed-paths (ngit-commit-graph--old-filters layers))))
            (when (and commits (not diagnostic) (null layers)
                       (file-exists-p graph-path) (ngit-config-bool repo "core.commitGraph" t))
              (let ((selected (make-hash-table :test 'equal)))
                (dolist (entry commits) (puthash (car entry) t selected))
                (ngit-commit-graph--verify-file graph-path nil nil nil selected)))
            (when (and commits split (not (eq split 'replace))
                       (null layers) (null diagnostic))
              ;; A split write without new commits keeps a structurally readable
              ;; base, even if the checksum is bad or filters were requested.
              (let ((previous (ngit-commit-graph--file-oids graph-path nil nil nil t)))
                (when (and previous
                           (seq-every-p (lambda (entry) (member (car entry) previous)) commits))
                  (setq commits nil))))
            (when (or commits (eq split 'replace))
              (if split
                  (ngit-commit-graph--write-split
                   repo object-dir commits layers split size-multiple max-commits changed-paths
                   max-new-filters filters expire-time
                   (when (and (eq split 'replace) (memq source '(reachable stdin-commits))
                              (ngit-config-bool repo "core.commitGraph" t)
                              (null diagnostic))
                     (ngit-commit-graph--replacement-trees graph-path layers)))
                (ngit-commit-graph--write-locked
                 repo graph-path (ngit-commit-graph--make repo commits nil nil nil changed-paths
                                                         max-new-filters filters))
                (let* ((dir (expand-file-name "info/commit-graphs" object-dir))
                       (chain (expand-file-name "commit-graph-chain" dir)))
                  (when (file-exists-p chain) (ngit-delete-file chain))
                  (ngit-commit-graph--expire-layers dir nil expire-time)))))))
        0))
     ((equal sub "verify")
      (let ((object-dir (expand-file-name "objects" (ngit-repo-commondir repo)))
            (object-dir-name nil)
            (shallow nil) (progress nil))
        (while args
          (let ((arg (pop args)))
            (cond ((or (member arg '("--shallow" "--no-shallow" "--progress" "--no-progress"))
                       (and (string-prefix-p "--" arg)
                            (or (and (> (length arg) 2)
                                     (string-prefix-p (substring arg 2) "shallow"))
                                (and (> (length arg) 2)
                                     (string-prefix-p (substring arg 2) "progress")))))
                   (when (or (equal arg "--shallow") (equal arg "--sh")) (setq shallow t))
                   (when (equal arg "--progress") (setq progress t)))
                  ((equal arg "-h")
                   (ngit--emit ngit-commit-graph--verify-usage)
                   (ngit--die-with 129 ""))
                  ((equal arg "--object-dir")
                   (unless args
                     (ngit-native-write-stderr "error: option `object-dir' requires a value\n")
                     (ngit--die-with 129 ""))
                   (setq object-dir-name (pop args)
                         object-dir (expand-file-name object-dir-name)))
                  ((string-prefix-p "--object-dir=" arg)
                   (setq object-dir-name (substring arg 13)
                         object-dir (expand-file-name object-dir-name)))
                  ((and (string-prefix-p "--" arg) (> (length arg) 2)
                        (string-prefix-p (substring arg 2) "object-dir"))
                   (unless args
                     (ngit-native-write-stderr "error: option `object-dir' requires a value\n")
                     (ngit--die-with 129 ""))
                   (setq object-dir-name (pop args)
                         object-dir (expand-file-name object-dir-name)))
                  ((and (string-prefix-p "--no-" arg) (> (length arg) 5)
                        (string-prefix-p (substring arg 5) "object-dir"))
                   (setq object-dir-name nil
                         object-dir (expand-file-name "objects" (ngit-repo-commondir repo))))
                  ((string-prefix-p "-" arg)
                   (ngit-native-write-stderr
                    (concat (format "error: unknown option `%s'\n" (substring arg 2))
                            ngit-commit-graph--verify-usage))
                   (ngit--die-with 129 ""))
                  (t (ngit--emit ngit-commit-graph--verify-usage)
                     (ngit--die-with 129 "")))))
        (when (and object-dir-name (not (ngit-commit-graph--valid-object-dir-p repo object-dir)))
          (ngit--die "fatal: could not find object directory matching %s" object-dir-name))
        (ngit-commit-graph-verify repo object-dir shallow)))
     (t (ngit--subcommand-error sub ngit-commit-graph--usage)))))

(provide 'ngit-commit-graph)
;;; ngit-commit-graph.el ends here
