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

(defun ngit-multi-pack-index--write-data (repo &optional selected selected-p)
  (let* ((packs (ngit-repo-packs repo))
         (packs (if selected-p
                    (seq-filter (lambda (pack)
                                  (member (file-name-nondirectory (aref pack 1)) selected))
                                packs)
                  packs))
         (pack-names (mapcar (lambda (pack)
                               (file-name-nondirectory (aref pack 1))) packs))
         ;; Git's pack priority uses st_mtime in whole seconds.
         (pack-times (mapcar (lambda (pack)
                               (floor (float-time
                                       (file-attribute-modification-time
                                        (file-attributes (aref pack 0)))))) packs))
         (rows nil) (fanout (make-string 1024 0))
         (oidl (make-string 0 0)) (ooff (make-string 0 0))
         (pnam (make-string 0 0)) (count 0))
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
                           (let ((ta (nth (cadr a) pack-times))
                                 (tb (nth (cadr b) pack-times)))
                             (if (= ta tb)
                                 (< (cadr a) (cadr b))
                               (> ta tb))))))))
    (let ((last nil))
      (dolist (row rows)
        (unless (equal last (car row))
          (setq last (car row) count (1+ count)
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
    (let* ((table-end (+ 12 (* 12 5)))
           (off-pnam table-end)
           (off-fanout (+ off-pnam (length pnam)))
           (off-oidl (+ off-fanout (length fanout)))
           (off-ooff (+ off-oidl (length oidl)))
           (header (concat "MIDX" (unibyte-string 1 (if (= ngit-hash-raw 32) 2 1) 4 0)
                           (ngit-pack--u32 (length packs))))
           (table (concat "PNAM" (ngit-multi-pack-index--u64 off-pnam)
                          "OIDF" (ngit-multi-pack-index--u64 off-fanout)
                          "OIDL" (ngit-multi-pack-index--u64 off-oidl)
                          "OOFF" (ngit-multi-pack-index--u64 off-ooff)
                          (unibyte-string 0 0 0 0)
                          (ngit-multi-pack-index--u64 (+ off-ooff (length ooff)))))
           (data (concat header table pnam fanout oidl ooff)))
      (concat data (ngit-native-hash data)))))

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
                (/= chunks 4) (/= pnam table-end) (< fanout pnam)
                (/= (- oidl fanout) 1024)
                (/= (- ooff oidl) (* count ngit-hash-raw))
                (/= (- next ooff) (* count 8))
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
     ((equal sub "write")
      (let ((stdin-packs nil) (selected nil) (preferred-pack nil) (bitmap nil))
        (while args
          (let ((arg (pop args)))
            (cond ((equal arg "--stdin-packs") (setq stdin-packs t))
                  ((equal arg "--no-stdin-packs") (setq stdin-packs nil))
                  ((equal arg "--bitmap") (setq bitmap t))
                  ((equal arg "--no-bitmap") (setq bitmap nil))
                  ((string-prefix-p "--preferred-pack=" arg)
                   (setq preferred-pack (substring arg 17)))
                  ((equal arg "--preferred-pack")
                   (unless args
                     (ngit--die-with 129 "error: option `--preferred-pack' requires a value"))
                   (setq preferred-pack (pop args)))
                  ((or (equal arg "--progress") (equal arg "--no-progress")))
                  (t (ngit--die-with 129 "error: unknown option `%s'" arg)))))
        (when (and preferred-pack
                   (not (member preferred-pack
                                (mapcar (lambda (pack)
                                          (let ((base (file-name-sans-extension
                                                       (file-name-nondirectory (aref pack 1)))))
                                            (if (string-prefix-p "pack-" base)
                                                (substring base 5) base)))
                                        (ngit-repo-packs repo)))))
          (ngit-native-write-stderr
           (format "warning: unknown preferred pack: '%s'\n" preferred-pack)))
        ;; Git's multi-pack bitmap needs EWAH reachability data for commits
        ;; across packs. Do not publish an incomplete sidecar when that
        ;; writer is unavailable; the MIDX itself remains valid.
        (ignore bitmap)
        (when stdin-packs
          (setq selected
                (split-string (decode-coding-string (ngit-native-read-stdin) 'utf-8)
                              "\n" t)))
        (let* ((path (expand-file-name "pack/multi-pack-index" (ngit--objects-dir repo)))
               (data (ngit-multi-pack-index--write-data repo selected stdin-packs))
               (lock (ngit-repo-lock repo path)))
          (unwind-protect (ngit-commit-lock lock data #o444) (ngit-unlock lock))
          (ngit--midx-forget repo)
          0)))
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
      (let ((batch-size nil))
        (while args
          (let ((arg (pop args)))
            (cond
             ((equal arg "--progress"))
             ((equal arg "--no-progress"))
             ((string-prefix-p "--batch-size=" arg)
              (let ((value (substring arg 13)))
                (unless (string-match-p "\\`[0-9]+\\'" value)
                  (ngit--die-with 129 "fatal: invalid batch size: %s" value))
                (setq batch-size (string-to-number value))))
             ((equal arg "--batch-size")
              (let ((value (pop args)))
                (unless (and value (string-match-p "\\`[0-9]+\\'" value))
                  (ngit--die-with 129 "fatal: option '--batch-size' requires a value"))
                (setq batch-size (string-to-number value))))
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
               (rows nil))
          (if (or (null batch-size) (= batch-size 0))
              (dotimes (i pack-count) (puthash i t selected))
            (let* ((packs (ngit-repo-packs repo))
                   (sizes (let ((i 0) out)
                            (dolist (pack packs)
                              (push (cons (ngit-native-file-size (aref pack 0)) i) out)
                              (setq i (1+ i)))
                            (sort out (lambda (a b) (< (car a) (car b))))))
                   (total 0))
              (while (and sizes (< total batch-size)
                          (< (caar sizes) batch-size))
                (puthash (cdar sizes) t selected)
                (setq total (+ total (caar sizes)) sizes (cdr sizes)))))
          (when (> (hash-table-count selected) 1)
            (dotimes (i count)
              (push (list (ngit-commit-graph--read-u32 data (+ ooff (* i 8)))
                          (ngit-commit-graph--read-u32 data (+ ooff (* i 8) 4))
                          (ngit-hex (substring data (+ oidl (* i ngit-hash-raw))
                                               (+ oidl (* (1+ i) ngit-hash-raw))))) rows))
            (setq rows (seq-filter (lambda (row) (gethash (car row) selected)) rows))
            (setq rows (sort rows (lambda (a b)
                                    (or (< (car a) (car b))
                                        (and (= (car a) (car b)) (< (cadr a) (cadr b)))))))
            (ngit-pack-write repo (mapcar #'caddr rows)
                             (expand-file-name "pack/pack" (ngit--objects-dir repo)) 10 50)
            (let ((lock (ngit-repo-lock repo path)))
              (unwind-protect
                  (ngit-commit-lock lock (ngit-multi-pack-index--write-data repo) #o444)
                (ngit-unlock lock))
              (ngit--midx-forget repo)))
          0))))))
     (t (ngit--emit ngit-multi-pack-index--usage)
        (ngit--die-with 129 "")))))

(provide 'ngit-multi-pack-index)
;;; ngit-multi-pack-index.el ends here
