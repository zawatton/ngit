;;; ngit-commit-graph.el --- commit graph command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-objects)
(require 'ngit-pack)
(require 'cl-lib)
(require 'seq)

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

(defun ngit-commit-graph--valid-object-dir-p (repo path)
  (ignore repo)
  (file-directory-p path))

(defun ngit-commit-graph--verify-file (path &optional base-count parent-count expected-base-hashes)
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
               (base-at (gethash "BASE" entries))
               (next (ngit-commit-graph--read-u64 data (+ 12 (* chunks 12))))
               (count (and fanout-at
                           (ngit-commit-graph--read-u32 data (+ fanout-at 1020)))))
          (cond
           ((or (null fanout-at) (null oid-at) (null cdat-at))
            "error: commit-graph required OID fanout chunk missing or corrupted\n")
           ((or (/= (aref data 7) (or base-count 0))
                (/= chunks (if (> (or base-count 0) 0) 5 4))
                (if (> (or base-count 0) 0) (null base-at) (not (null base-at)))
                (/= fanout-at table-end) (< oid-at fanout-at)
                (< cdat-at oid-at) (> next payload)
                (/= (- oid-at fanout-at) 1024)
                (/= (- cdat-at oid-at) (* count ngit-hash-raw))
                (< (- next cdat-at) (* count (+ ngit-hash-raw 16)))
                (and base-at (/= (- next base-at) (* (or base-count 0) ngit-hash-raw))))
            "error: commit-graph file is invalid\n")
           ((and expected-base-hashes
                 (not (equal (substring data base-at next)
                             (mapconcat #'ngit-unhex expected-base-hashes ""))))
            "error: commit-graph base graph list is invalid\n")
           ((not (equal (ngit-native-hash (substring data 0 payload))
                        (substring data payload)))
            "the commit-graph file has incorrect checksum and is likely corrupt\n")
           (t
            (let ((last nil) (j 0) (bad-parent nil))
              (while (< j count)
                (let* ((oid (substring data (+ oid-at (* j ngit-hash-raw))
                                       (+ oid-at (* (1+ j) ngit-hash-raw))))
                       (p1 (ngit-commit-graph--read-u32 data (+ cdat-at (* j (+ ngit-hash-raw 16)) ngit-hash-raw)))
                       (p2 (ngit-commit-graph--read-u32 data (+ cdat-at (* j (+ ngit-hash-raw 16)) ngit-hash-raw 4))))
                  (when (and last (not (string< last oid))) (setq bad-parent 'oid))
                  (when (or (and (/= p1 #x70000000) (>= p1 (+ (or parent-count 0) count)))
                            (and (/= p2 #x70000000) (< p2 #x80000000)
                                 (>= p2 (+ (or parent-count 0) count))))
                    (setq bad-parent 'parent))
                  (setq last oid j (1+ j))))
              (cond ((eq bad-parent 'oid) "error: commit-graph OID order is invalid\n")
                    (bad-parent "error: commit-graph parent position is invalid\n")
                    (t nil))))))))))))

(defun ngit-commit-graph--file-oids (path &optional base-count parent-count base-hashes)
  "Return OIDs in a valid graph at PATH, or nil when it is absent or damaged."
  (when (null (ngit-commit-graph--verify-file path base-count parent-count base-hashes))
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
          (nreverse out))))))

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

(defun ngit-commit-graph--write-split (repo object-dir selected)
  (let* ((dir (expand-file-name "info/commit-graphs" object-dir))
         (chain-file (expand-file-name "commit-graph-chain" dir))
         (base-hashes (ngit-commit-graph--split-hashes object-dir))
         (base-oids nil) (base-count 0)
         (old (make-hash-table :test 'equal)) all-commits new data hash path)
    (dolist (hash base-hashes)
      (let ((layer-oids (ngit-commit-graph--file-oids
                         (expand-file-name (concat "graph-" hash ".graph") dir)
                         base-count (length base-oids) (seq-take base-hashes base-count))))
        (setq base-oids (append base-oids layer-oids))
        (setq base-count (1+ base-count))))
    (dolist (oid base-oids) (puthash oid t old))
    (setq new (seq-filter (lambda (entry) (not (gethash (car entry) old))) selected))
    (when new
      (setq all-commits
            (ngit-commit-graph--commits repo
                                        (append base-oids (mapcar #'car new)) t nil))
      (setq data (ngit-commit-graph--make repo new all-commits base-oids base-hashes)
            hash (ngit-hex (substring data (- (length data) ngit-hash-raw)))
            path (expand-file-name (concat "graph-" hash ".graph") dir))
      (ngit-create-directory dir t)
      (ngit-commit-graph--write-locked repo path data)
      (ngit-commit-graph--write-locked repo chain-file
                                       (concat (mapconcat #'identity (append base-hashes (list hash)) "\n") "\n")))))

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

(defun ngit-commit-graph--commits (repo &optional roots use-roots direct)
  (let ((roots (if use-roots roots
                 (delq nil (mapcar (lambda (ref) (nth 1 ref)) (ngit-list-refs repo)))))
        (seen (make-hash-table :test 'equal)) commits)
    (dolist (oid (if direct roots (ngit-pack-reachable repo roots)))
      (unless (gethash oid seen)
        (puthash oid t seen)
        (let ((obj (ngit-read-object repo (ngit-unhex oid))))
          (when (eq (car obj) 'commit) (push (cons oid (cdr obj)) commits)))))
    (sort commits (lambda (a b) (string< (car a) (car b))))))

(defun ngit-commit-graph--make (repo commits &optional all-commits base-oids base-hashes)
  (let* ((count (length commits)) (index (make-hash-table :test 'equal))
         (headers (make-hash-table :test 'equal)) (times (make-hash-table :test 'equal))
         (gens (make-hash-table :test 'equal)) (corrected-times (make-hash-table :test 'equal))
         (fanout (make-string 1024 0))
         (oidl (make-string 0 0)) (cdat (make-string 0 0)) (gda (make-string 0 0))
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
        (let* ((oid (car entry)) (tree (car (gethash oid headers)))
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
      (let ((counts (make-vector 256 0)))
        (dolist (entry commits)
          (let ((first (string-to-number (substring (car entry) 0 2) 16)))
            (aset counts first (1+ (aref counts first)))))
        (dotimes (i 256)
          (when (> i 0) (aset counts i (+ (aref counts i) (aref counts (1- i)))))
          (store-substring fanout (* i 4) (ngit-commit-graph--u32 (aref counts i)))))
      (let* ((chunk-count (if base-hashes 5 4))
             (header (unibyte-string ?C ?G ?P ?H 1 (if (= hash-size 32) 2 1) chunk-count
                                     (length base-hashes)))
             (table-size (* 12 (1+ chunk-count)))
             (off1 (+ 8 table-size)) (off2 (+ off1 (length fanout)))
             (off3 (+ off2 (length oidl))) (off4 (+ off3 (length cdat)))
             (off5 (+ off4 (length gda)))
             (off6 (+ off5 (length base-data)))
             (table (concat "OIDF" (ngit-commit-graph--u64 off1)
                            "OIDL" (ngit-commit-graph--u64 off2)
                            "CDAT" (ngit-commit-graph--u64 off3)
                            "GDA2" (ngit-commit-graph--u64 off4)
                            (if base-hashes
                                (concat "BASE" (ngit-commit-graph--u64 off5)) "")
                            (unibyte-string 0 0 0 0) (ngit-commit-graph--u64 off6)))
             (data (concat header table fanout oidl cdat gda base-data)))
        (concat data (ngit-native-hash data))))))

(defun ngit-cmd-commit-graph (repo args)
  "Handle the commit-graph subcommands supported by ngit."
  (let ((sub (pop args)))
    (unless sub (ngit--die-with 129 "usage: git commit-graph <write|verify>\n"))
    (when (equal sub "-h")
      (ngit--emit ngit-commit-graph--usage)
      (ngit--die-with 129 ""))
    (cond
     ((equal sub "write")
      (let ((source nil) (roots nil) (append-graph nil)
            (split nil)
            (object-dir (expand-file-name "objects" (ngit-repo-commondir repo)))
            (object-dir-name nil))
        (while args
          (let ((arg (pop args)))
            (cond ((or (member arg '("--reachable" "--stdin-commits"))
                       (and (string-prefix-p "--" arg) (> (length arg) 2)
                            (or (string-prefix-p (substring arg 2) "reachable")
                       (string-prefix-p (substring arg 2) "stdin-commits")
                       (string-prefix-p (substring arg 2) "stdin-packs"))))
                   (let ((mode (cond ((string-prefix-p (substring arg 2) "reachable") 'reachable)
                                     ((string-prefix-p (substring arg 2) "stdin-packs") 'stdin-packs)
                                     (t 'stdin-commits))))
                     (when (and source (not (eq source mode)))
                       (ngit--die-with 128 "fatal: use at most one of --reachable, --stdin-commits, or --stdin-packs"))
                     (setq source mode)))
                  ((or (equal arg "--no-reachable") (equal arg "--no-stdin-commits")
                       (equal arg "--no-stdin-packs"))
                   (setq source nil))
                  ((or (equal arg "--append")
                       (and (string-prefix-p "--" arg) (> (length arg) 2)
                            (string-prefix-p (substring arg 2) "append")))
                   (setq append-graph t))
                  ((equal arg "--no-append") (setq append-graph nil))
                  ((or (equal arg "--split") (equal arg "--split=no-merge"))
                   (setq split t))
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
        (let* ((graph-path (expand-file-name "info/commit-graph" object-dir))
               (old-oids (and append-graph (ngit-commit-graph--file-oids graph-path))))
        (when old-oids
          (setq roots (append old-oids roots))
          (unless source (setq source 'append)))
        (when source
          (when (and object-dir-name (not (ngit-commit-graph--valid-object-dir-p repo object-dir)))
            (ngit--die "fatal: could not find object directory matching %s" object-dir-name))
          (when (eq source 'stdin-commits)
            (let ((input (ngit-native-read-stdin)))
              (dolist (line (split-string input "\n" t))
                (let ((oid (string-trim line)))
                  (unless (ngit-hex-p oid ngit-hash-hex)
                    (ngit--die-with 1 "error: unexpected non-hex object ID: %s" oid))
                  (push (downcase oid) roots)))
              (setq roots (nreverse roots))))
          (when (eq source 'stdin-packs)
            (let ((packdir (expand-file-name "pack" object-dir))
                  (input (ngit-native-read-stdin)))
              (dolist (line (split-string input "\n" t))
                (let* ((name (string-trim line))
                       (index (expand-file-name name packdir))
                       (pack (if (string-suffix-p ".idx" index)
                                 (concat (substring index 0 -4) ".pack") index)))
                  (unless (file-exists-p pack)
                    (ngit--die-with 1 "error: error adding pack %s"
                                    (file-relative-name index (ngit-repo-toplevel repo))))
                  (dolist (record (ngit-pack--scan pack))
                    (when (eq (aref record 6) 'commit)
                      (push (ngit-hex (aref record 8)) roots)))))
              (setq roots (nreverse roots))))
          (let* ((commits (ngit-commit-graph--commits repo roots
                                                       (memq source '(stdin-commits stdin-packs))
                                                       (memq source '(stdin-packs append))))
                 (data (and (not split) (ngit-commit-graph--make repo commits))))
            (if split
                (ngit-commit-graph--write-split repo object-dir commits)
              (ngit-commit-graph--write-locked repo graph-path data))))
        0)))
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
        (let* ((single (expand-file-name "info/commit-graph" object-dir))
               (failure (if (file-exists-p single)
                            (ngit-commit-graph--verify-file single)
                          (ngit-commit-graph--verify-split object-dir shallow))))
          (when failure
            (ngit-native-write-stderr failure)
            (ngit--die-with (cond ((string-match-p "one or more commit-graph chain files" failure) 3)
                                  ((string-match-p "checksum" failure) 2)
                                  (t 1)) "")))
        0))
     (t (ngit--emit ngit-commit-graph--usage)
        (ngit--die-with 129 "")))))

(provide 'ngit-commit-graph)
;;; ngit-commit-graph.el ends here
