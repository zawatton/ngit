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

(defun ngit-commit-graph--verify-file (path)
  "Verify the single commit graph at PATH and return an error message or nil."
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
               (next (ngit-commit-graph--read-u64 data (+ 12 (* chunks 12))))
               (count (and fanout-at
                           (ngit-commit-graph--read-u32 data (+ fanout-at 1020)))))
          (cond
           ((or (null fanout-at) (null oid-at) (null cdat-at))
            "error: commit-graph required OID fanout chunk missing or corrupted\n")
           ((or (/= fanout-at table-end) (< oid-at fanout-at)
                (< cdat-at oid-at) (> next payload)
                (/= (- oid-at fanout-at) 1024)
                (/= (- cdat-at oid-at) (* count ngit-hash-raw))
                (< (- next cdat-at) (* count (+ ngit-hash-raw 16))))
            "error: commit-graph file is invalid\n")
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
                  (when (or (and (/= p1 #x70000000) (>= p1 count))
                            (and (/= p2 #x70000000) (< p2 #x80000000) (>= p2 count)))
                    (setq bad-parent 'parent))
                  (setq last oid j (1+ j))))
              (cond ((eq bad-parent 'oid) "error: commit-graph OID order is invalid\n")
                    (bad-parent "error: commit-graph parent position is invalid\n")
                    (t nil))))))))))))

(defun ngit-commit-graph--commits (repo &optional roots use-roots direct)
  (let ((roots (if use-roots roots
                 (delq nil (mapcar (lambda (ref) (nth 1 ref)) (ngit-list-refs repo)))))
        commits)
    (dolist (oid (if direct roots (ngit-pack-reachable repo roots)))
      (let ((obj (ngit-read-object repo (ngit-unhex oid))))
        (when (eq (car obj) 'commit) (push (cons oid (cdr obj)) commits))))
    (sort commits (lambda (a b) (string< (car a) (car b))))))

(defun ngit-commit-graph--make (repo commits)
  (let* ((count (length commits)) (index (make-hash-table :test 'equal))
         (headers (make-hash-table :test 'equal)) (times (make-hash-table :test 'equal))
         (gens (make-hash-table :test 'equal)) (corrected-times (make-hash-table :test 'equal))
         (fanout (make-string 1024 0))
         (oidl (make-string 0 0)) (cdat (make-string 0 0)) (gda (make-string 0 0))
         (hash-size ngit-hash-raw) (at 0))
    (dolist (entry commits)
      (puthash (car entry) at index)
      (let* ((parsed (ngit-parse-commit (cdr entry)))
             (parents (ngit-header-all parsed "parent"))
             (committer (ngit-header parsed "committer"))
             (words (and committer (split-string committer " " t)))
             (time (and words (string-to-number (nth (- (length words) 2) words)))))
        (puthash (car entry) (cons (ngit-header parsed "tree") parents) headers)
        (puthash (car entry) (or time 0) times))
      (setq at (1+ at)))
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
      (let* ((header (unibyte-string ?C ?G ?P ?H 1 (if (= hash-size 32) 2 1) 4 0))
             (table-size (* 12 5))
             (off1 (+ 8 table-size)) (off2 (+ off1 (length fanout)))
             (off3 (+ off2 (length oidl))) (off4 (+ off3 (length cdat)))
             (off5 (+ off4 (length gda)))
             (table (concat "OIDF" (ngit-commit-graph--u64 off1)
                            "OIDL" (ngit-commit-graph--u64 off2)
                            "CDAT" (ngit-commit-graph--u64 off3)
                            "GDA2" (ngit-commit-graph--u64 off4)
                            (unibyte-string 0 0 0 0) (ngit-commit-graph--u64 off5)))
             (data (concat header table fanout oidl cdat gda)))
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
      (let ((source nil) (roots nil))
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
        (when source
          (when (eq source 'stdin-commits)
            (let ((input (ngit-native-read-stdin)))
              (dolist (line (split-string input "\n" t))
                (let ((oid (string-trim line)))
                  (unless (ngit-hex-p oid ngit-hash-hex)
                    (ngit--die-with 1 "error: unexpected non-hex object ID: %s" oid))
                  (push (downcase oid) roots)))
              (setq roots (nreverse roots))))
          (when (eq source 'stdin-packs)
            (let ((packdir (expand-file-name "objects/pack" (ngit-repo-commondir repo)))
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
                                                       (eq source 'stdin-packs)))
                 (path (expand-file-name "objects/info/commit-graph" (ngit-repo-commondir repo))))
            (ngit-create-directory (file-name-directory path) t)
            (ngit-write-file path (ngit-commit-graph--make repo commits) nil nil #o444)))
        0))
     ((equal sub "verify")
      (let ((path (expand-file-name "objects/info/commit-graph" (ngit-repo-commondir repo)))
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
                   (setq path (expand-file-name "info/commit-graph" (pop args))))
                  ((string-prefix-p "--object-dir=" arg)
                   (setq path (expand-file-name "info/commit-graph" (substring arg 13))))
                  ((string-prefix-p "-" arg)
                   (ngit-native-write-stderr
                    (concat (format "error: unknown option `%s'\n" (substring arg 2))
                            ngit-commit-graph--verify-usage))
                   (ngit--die-with 129 ""))
                  (t (ngit--emit ngit-commit-graph--verify-usage)
                     (ngit--die-with 129 "")))))
        (let ((failure (ngit-commit-graph--verify-file path)))
          (when failure
            (ngit-native-write-stderr failure)
            (ngit--die-with (if (string-match-p "checksum" failure) 2 1) "")))
        0))
     (t (ngit--emit ngit-commit-graph--usage)
        (ngit--die-with 129 "")))))

(provide 'ngit-commit-graph)
;;; ngit-commit-graph.el ends here
