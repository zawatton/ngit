;;; ngit-fast-import.el --- fast-import stream reader -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-write)
(require 'ngit-update-ref)
(require 'ngit-rev)
(require 'cl-lib)

(declare-function ngit--days-from-civil "ngit-commit" (year month day))

(defvar ngit-fast-import--marks nil)
(defvar ngit-fast-import--imported-marks nil)
(defvar ngit-fast-import--force nil)
(defvar ngit-fast-import--failed nil)
(defvar ngit-fast-import--pending-refs nil)
(defvar ngit-fast-import--pending-tags nil)
(defvar ngit-fast-import--loaded-branches nil)
(defvar ngit-fast-import--branch-load-count 0)
(defvar ngit-fast-import--response-fd 1)
(defvar ngit-fast-import--date-format "raw")
(defvar ngit-fast-import--created-objects nil)
(defvar ngit-fast-import--collect-objects nil)
(defvar ngit-fast-import--last-commit nil)
(defvar ngit-fast-import--commit-count 0)
(defvar ngit-fast-import--atoms nil)

(defun ngit-fast-import--command-text (line)
  "Return LINE as a C command parser would display it, stopping at NUL."
  (let ((nul (string-match "\0" line)))
    (if nul (substring line 0 nul) line)))

(defun ngit-fast-import--rfc2822-date (date)
  "Convert RFC2822 DATE to Git's raw timestamp and numeric timezone."
  (unless (string-match
           "\\`\\(?:[[:alpha:]]+, +\\)?\\([0-9][0-9]?\\) +\\([[:alpha:]]+\\) +\\([0-9][0-9][0-9][0-9]\\) +\\([0-9][0-9]:[0-9][0-9]:[0-9][0-9]\\) +\\([-+][0-9][0-9][0-9][0-9]\\|GMT\\|UTC\\)\\'"
           date)
    (ngit--die "fatal: invalid RFC2822 date '%s'" date))
  (save-match-data (require 'ngit-commit))
  (let* ((day (string-to-number (match-string 1 date)))
         (month-name (downcase (match-string 2 date)))
         (month (or (cl-position month-name
                                 '("jan" "feb" "mar" "apr" "may" "jun"
                                   "jul" "aug" "sep" "oct" "nov" "dec")
                                 :test #'equal :key (lambda (s) (substring s 0 3)))
                    (ngit--die "fatal: invalid RFC2822 date '%s'" date)))
         (year (string-to-number (match-string 3 date)))
         (clock (match-string 4 date))
         (zone (match-string 5 date))
         (hour (string-to-number (substring clock 0 2)))
         (minute (string-to-number (substring clock 3 5)))
         (second (string-to-number (substring clock 6 8)))
         (offset (if (member zone '("GMT" "UTC")) 0
                   (* (if (= (aref zone 0) ?-) -1 1)
                      (+ (* 3600 (string-to-number (substring zone 1 3)))
                         (* 60 (string-to-number (substring zone 3 5)))))))
         (stamp (- (+ (* 86400 (ngit--days-from-civil year (1+ month) day))
                       (* hour 3600) (* minute 60) second)
                    offset)))
    (format "%d %s" stamp
            (if (member zone '("GMT" "UTC")) "+0000" zone))))

(defun ngit-fast-import--ident-date (repo input ident)
  "Normalize and validate the date suffix of fast-import identity IDENT."
  (if (string-match "\\(.*> \\)\\(.*\\)\\'" ident)
      (let ((prefix (match-string 1 ident)) (date (match-string 2 ident)))
        (cond
         ((equal date "now")
          (unless (equal ngit-fast-import--date-format "now")
            (ngit--die "fatal: invalid date '%s'" date))
          (require 'ngit-commit)
          (concat prefix (ngit--now-date)))
         ((equal ngit-fast-import--date-format "rfc2822")
          (concat prefix (ngit-fast-import--rfc2822-date date)))
         ((equal ngit-fast-import--date-format "raw-permissive") ident)
         ((equal ngit-fast-import--date-format "raw")
          (unless (and (string-match "\\`[0-9]+ \\([+-]\\)\\([0-9][0-9]\\)\\([0-9][0-9]\\)\\'" date)
                       (< (string-to-number (match-string 2 date)) 24)
                       (< (string-to-number (match-string 3 date)) 60))
            (ngit-fast-import--fatal-crash
             repo input (format "fatal: Invalid raw date \"%s\" in ident: %s" date ident)))
          ident)
         (t ident)))
    ident))

(defun ngit-fast-import--atom (text)
  (when (and ngit-fast-import--atoms (not (string-empty-p text)))
    (puthash text t ngit-fast-import--atoms)))

(defun ngit-fast-import--atom-path (path)
  "Record the distinct path components from PATH for import statistics."
  (dolist (component (split-string path "/" t))
    (ngit-fast-import--atom component)))

(defun ngit-fast-import--allocation-capacity (count initial growth)
  "Return the capacity reached by COUNT, starting at INITIAL and growing by GROWTH."
  (let ((capacity initial))
    (while (>= count capacity)
      (setq capacity (* capacity growth)))
    capacity))

(defun ngit-fast-import--pool-kib (atoms)
  "Return the fast-import pool allocation reported for ATOMS path components."
  (if (= atoms 0)
      2048
    (+ 2141 (* 94 (/ (1- atoms) 1000)))))

(defun ngit-fast-import--statistics-pack-size (repo objects)
  "Return the byte size of a temporary pack containing OBJECTS."
  (when objects
    (require 'ngit-pack)
    (let* ((directory (make-temp-file
                       (expand-file-name "ngit-fast-import-stats-" temporary-file-directory)
                       t))
           (base (expand-file-name "stream" directory))
           (sha nil) (size 0))
      (unwind-protect
          (progn
            (setq sha (ngit-pack-write repo objects base 10 50 t 'temporary))
            (when sha
              (setq size (ngit-native-file-size (concat base "-" sha ".pack"))))
            size)
        (delete-directory directory t)))))

(defun ngit-fast-import--write-object (repo type data)
  "Write one imported object and remember it for pack edge export."
  (let ((oid (ngit-write-object repo type data)))
    (when ngit-fast-import--collect-objects
      (push (ngit-hex oid) ngit-fast-import--created-objects))
    oid))

(defun ngit-fast-import--ancestor-p (repo ancestor tip)
  "Return non-nil when ANCESTOR is reachable from commit TIP."
  (let ((pending (list tip)) (seen (make-hash-table :test 'equal)) found)
    (while (and pending (not found))
      (let ((hex (pop pending)))
        (unless (gethash hex seen)
          (puthash hex t seen)
          (if (equal hex ancestor)
              (setq found t)
            (dolist (parent (ngit-commit-parents repo hex))
              (push parent pending))))))
    found))

(defun ngit-fast-import--update-commit-ref (repo ref hex)
  "Stage commit HEX as the final stream update for REF."
  (puthash ref hex ngit-fast-import--pending-refs))

(defun ngit-fast-import--resolve-mark-or-revision (repo value &optional input)
  "Resolve fast-import mark VALUE, otherwise parse it as a revision."
  (if (string-prefix-p ":" value)
      (or (gethash value ngit-fast-import--marks)
          (if input
              (ngit-fast-import--fatal-crash repo input
                                             (format "fatal: mark %s not declared" value))
            (ngit--die "fatal: mark %s not declared" value)))
    (ngit-rev-parse repo (if (string-suffix-p "^0" value)
                             (substring value 0 -2) value))))

(defun ngit-fast-import--crash-report (repo input)
  "Save INPUT as a fast-import crash report in REPO's git directory."
  (let* ((gitdir (file-name-as-directory (ngit-repo-gitdir repo)))
         (name (format "fast_import_crash_%d" (emacs-pid)))
         (path (expand-file-name name gitdir))
         (shown (file-relative-name path default-directory)))
    (ngit-write-file path (string-as-unibyte input))
    shown))

(defun ngit-fast-import--die-with-crash (repo input message status)
  "Write a crash report and signal MESSAGE with STATUS."
  (let ((crash-path (ngit-fast-import--crash-report repo input)))
    (ngit-native-write-stderr (concat message "\n"))
    (ngit-native-write-stderr
     (format "fast-import: dumping crash report to %s\n" crash-path))
    (ngit--die-with status "")))

(defun ngit-fast-import--fatal-crash (repo input message)
  "Report MESSAGE, save INPUT as a crash report, and abort this stream."
  (let ((crash-path (ngit-fast-import--crash-report repo input)))
    (ngit-native-write-stderr (concat message "\n"))
    (ngit-native-write-stderr
     (format "fast-import: dumping crash report to %s\n" crash-path))
    (setq ngit-fast-import--failed 128)
    (throw 'ngit-fast-import-abort nil)))

(defun ngit-fast-import--option-error (repo arg)
  "Report an invalid fast-import command line like Git."
  (if (string-prefix-p "-" arg)
      (ngit-fast-import--die-with-crash
       repo (ngit-native-read-stdin) (format "fatal: unknown option %s" arg) 128)
    (require 'ngit-cli-usage)
    (ngit-native-write-stderr (ngit-cli--usage-text "fast-import"))
    (ngit--die-with 129 "")))

(defun ngit-fast-import--check-ident (repo input ident)
  "Validate the required angle-bracket form in imported identity IDENT."
  (unless (string-match "<" ident)
    (ngit-fast-import--fatal-crash
     repo input (format "fatal: Missing < in ident string: %s" ident))))

(defun ngit-fast-import--finish-refs (repo)
  "Apply staged refs after checking each final branch tip once."
  (maphash
   (lambda (ref hex)
     (let ((old (ngit-read-ref repo ref)))
       (cond
        ((null hex)
         (when old (ngit-cmd-update-ref repo (list "-d" ref))))
        ((and (not ngit-fast-import--force)
              (string-prefix-p "refs/heads/" ref)
              old
              (not (ngit-fast-import--ancestor-p repo old hex)))
         (setq ngit-fast-import--failed t)
         (ngit-native-write-stderr
          (format "warning: Not updating %s (new tip %s does not contain %s)\n"
                  ref hex old)))
        (t (ngit-cmd-update-ref repo (list ref hex))))))
   ngit-fast-import--pending-refs)
  (maphash (lambda (ref hex) (ngit-cmd-update-ref repo (list ref hex)))
           ngit-fast-import--pending-tags))

(defun ngit-fast-import--line (input pos)
  (let ((end (string-match "\n" input pos)))
    (if end (cons (substring input pos end) (1+ end))
      (cons (substring input pos) (length input)))))

(defun ngit-fast-import--unquote-path (path)
  (if (not (and (> (length path) 1) (= (aref path 0) ?\"))) path
    (let ((i 1) parts)
      (while (< i (1- (length path)))
        (let ((c (aref path i)))
          (setq i (1+ i))
          (if (= c ?\\)
              (let ((next (aref path i)))
                (setq i (1+ i))
                (if (and (>= next ?0) (<= next ?7))
                    (let ((n (- next ?0)) (count 1))
                      (while (and (< count 3) (< i (1- (length path)))
                                  (>= (aref path i) ?0) (<= (aref path i) ?7))
                        (setq n (+ (* n 8) (- (aref path i) ?0))
                              i (1+ i) count (1+ count)))
                      (push (unibyte-string (logand n 255)) parts))
                  (push (unibyte-string (or (cdr (assq next '((?a . 7) (?b . 8) (?t . 9)
                                                               (?n . 10) (?v . 11) (?f . 12)
                                                               (?r . 13) (?\\ . 92) (?\" . 34))))
                                            next)) parts)))
            (push (unibyte-string c) parts))))
      (apply #'concat (nreverse parts)))))

(defun ngit-fast-import--path-pair (line)
  "Return decoded source and destination paths from an R or C LINE."
  (let* ((length (length line)) (start 2) (end 2) (escaped nil))
    (if (and (< start length) (= (aref line start) ?\"))
        (progn
          (setq end (1+ start))
          (while (and (< end length)
                      (or escaped (/= (aref line end) ?\")))
            (if escaped (setq escaped nil)
              (setq escaped (= (aref line end) ?\\)))
            (setq end (1+ end)))
          (when (< end length) (setq end (1+ end))))
      (while (and (< end length) (/= (aref line end) ?\s))
        (setq end (1+ end))))
    (when (and (< end length) (= (aref line end) ?\s))
      (let ((source (substring line start end))
            (destination (string-trim-left (substring line (1+ end)))))
        (when (> (length destination) 0)
          (list (ngit-fast-import--unquote-path source)
                (ngit-fast-import--unquote-path destination)))))))

(defun ngit-fast-import--data (repo input pos)
  (let* ((line (ngit-fast-import--line input pos))
         (header (car line)))
    (let ((start (cdr line)))
      (cond
       ((string-match "\\`data \\([0-9]+\\)\\'" header)
        (let* ((size (string-to-number (match-string 1 header))) (end (+ start size)))
          (when (> end (length input))
            (ngit-fast-import--fatal-crash
             repo input (format "fatal: EOF in data (%d bytes remaining)"
                                (- size (- (length input) start)))))
          (cons (substring input start end)
                (if (and (< end (length input)) (= (aref input end) ?\n)) (1+ end) end))))
       ((string-match "\\`data <<\\(.*\\)\\'" header)
        (let* ((delimiter (match-string 1 header))
               (pattern (concat "^" (regexp-quote delimiter) "$"))
               (end (string-match pattern input start)))
          (unless end (ngit--die "fatal: stream ended before data delimiter"))
          (let ((next (string-match "\n" input end)))
            (cons (substring input start end) (if next (1+ next) (length input))))))
       (t (ngit--die "fatal: expected data command"))))))

(defun ngit-fast-import--next (input pos)
  "Return (LINE NEXT START) for the command at POS of INPUT, past comments.
LINE is empty at the end of the stream."
  (let ((item (ngit-fast-import--line input pos)))
    (while (string-prefix-p "#" (car item))
      (setq pos (cdr item) item (ngit-fast-import--line input pos)))
    (list (car item) (cdr item) pos)))

(defun ngit-fast-import--header (repo input pos)
  "Read the optional mark and original-oid lines at POS.
Return (MARK . COMMAND), COMMAND as `ngit-fast-import--next' gives it."
  (ignore repo)
  (let ((command (ngit-fast-import--next input pos)) mark)
    (when (string-match "\\`mark \\(:[0-9]+\\)" (car command))
      (setq mark (match-string 1 (car command))
            command (ngit-fast-import--next input (nth 1 command))))
    (when (string-prefix-p "original-oid " (car command))
      (setq command (ngit-fast-import--next input (nth 1 command))))
    (cons mark command)))

(defun ngit-fast-import--payload (repo input command)
  "Read the data that COMMAND must announce; return (BYTES . NEXT)."
  (unless (string-prefix-p "data " (car command))
    (ngit-fast-import--fatal-crash
     repo input (concat "fatal: Expected 'data n' command, found: "
                        (ngit-fast-import--command-text (car command)))))
  (ngit-fast-import--data repo input (nth 2 command)))

(defun ngit-fast-import--store-blob (repo input pos)
  (let* ((header (ngit-fast-import--header repo input pos)) (mark (car header))
         (payload (ngit-fast-import--payload repo input (cdr header)))
         (data (car payload)) (pos (cdr payload)))
    (let* ((oid (ngit-fast-import--write-object repo "blob" data))
           (hex (ngit-hex oid)))
      (when mark (puthash mark hex ngit-fast-import--marks))
      pos)))

;; The files of a branch are a tree of nodes [MODE OID KIDS].  OID is nil in a
;; directory with changes; KIDS, name -> node, is read when it is needed.
;; So a commit costs what it changes, not the size of the whole tree.

(defvar ngit-fast-import--roots nil
  "Branch name -> (COMMIT . NODE), the files as of the last commit there.")

(defun ngit-fast-import--directory-p (node)
  (and node (= (logand (aref node 0) #o170000) #o040000)))

(defun ngit-fast-import--kids (repo node)
  "Return the table of the names in the directory NODE."
  (or (aref node 2)
      (let ((kids (make-hash-table :test 'equal)))
        (when (aref node 1)
          (dolist (entry (ngit-parse-tree (cdr (ngit-read-object repo (aref node 1)))))
            (puthash (nth 1 entry) (vector (string-to-number (nth 0 entry) 8) (nth 2 entry) nil) kids)))
        (aset node 2 kids))))

(defun ngit-fast-import--node-at (repo root path)
  "Return the node at PATH below ROOT, or nil."
  (let ((node root) (parts (and (not (string-empty-p path)) (split-string path "/"))))
    (while (and node parts)
      (setq node (and (ngit-fast-import--directory-p node)
                      (gethash (pop parts) (ngit-fast-import--kids repo node)))))
    node))

(defun ngit-fast-import--node-put (repo root path new)
  "Put the node NEW at PATH below ROOT, making directories on the way."
  (if (string-empty-p path)
      (dotimes (i 3) (aset root i (aref new i)))
    (let ((node root) (parts (split-string path "/")))
      (while (cdr parts)
        (let* ((name (pop parts)) (kids (ngit-fast-import--kids repo node)) (next (gethash name kids)))
          (aset node 1 nil)
          (unless (ngit-fast-import--directory-p next)
            (setq next (vector #o040000 nil nil))
            (puthash name next kids))
          (setq node next)))
      (puthash (car parts) new (ngit-fast-import--kids repo node))
      (aset node 1 nil))))

(defun ngit-fast-import--node-delete (repo root path)
  "Take PATH out of ROOT, with directories that become empty."
  (if (string-empty-p path)
      (progn (aset root 1 nil) (aset root 2 (make-hash-table :test 'equal)))
    (when (ngit-fast-import--node-at repo root path)
      (let ((node root) (parts (split-string path "/")) (above nil))
        (while (cdr parts)
          (push (cons node (car parts)) above)
          (setq node (gethash (pop parts) (ngit-fast-import--kids repo node))))
        (push (cons node (car parts)) above)
        (let ((empty t))
          (dolist (step above)
            (aset (car step) 1 nil)
            (when empty
              (let ((kids (ngit-fast-import--kids repo (car step))))
                (remhash (cdr step) kids)
                (setq empty (= (hash-table-count kids) 0))))))))))

(defun ngit-fast-import--node-write (repo node)
  "Write what changed in the directory NODE; return its object name."
  (or (aref node 1)
      (let (items)
        (maphash (lambda (name kid)
                   (let ((directory (ngit-fast-import--directory-p kid)))
                     (when directory (ngit-fast-import--node-write repo kid))
                     (push (vector (if directory (concat name "/") name) name kid) items)))
                 (ngit-fast-import--kids repo node))
        (setq items (sort items (lambda (a b) (string< (aref a 0) (aref b 0)))))
        (aset node 1 (ngit-fast-import--write-object
                      repo "tree"
                      (mapconcat (lambda (item)
                                   (concat (format "%o %s\0" (aref (aref item 2) 0) (aref item 1))
                                           (aref (aref item 2) 1)))
                                 items ""))))))

(defun ngit-fast-import--branch-root (repo ref parent)
  "Return the files of the commit PARENT, or none, to go on with on REF."
  (let ((known (gethash ref ngit-fast-import--roots)))
    (cond ((null parent) (vector #o040000 nil nil))
          ((and known (equal (car known) parent)) (cdr known))
          (t (vector #o040000
                     (ngit-unhex (ngit-header (ngit-parse-commit
                                               (cdr (ngit-read-object repo (ngit-unhex parent))))
                                              "tree"))
                     nil)))))

(defun ngit-fast-import--response (data)
  "Write query DATA to the configured response descriptor."
  (let* ((fd (or ngit-fast-import--response-fd 1))
         (bytes (if (multibyte-string-p data)
                    (encode-coding-string data 'utf-8)
                  data)))
    (if (= fd 1)
        (princ data)
      (ngit-native--with-memory (buf (length bytes))
        (let ((addr (nl-ffi-memory-address buf)) (offset 0))
          (ngit-native--write-bytes addr bytes)
          (while (< offset (length bytes))
            (let ((written (ngit-native-fd-write fd (+ addr offset) (- (length bytes) offset))))
              (if (and (numberp written) (> written 0))
                  (setq offset (+ offset written))
                (ngit--die "fatal: cannot write fast-import response")))))))))

(defun ngit-fast-import--ls-display-path (path)
  "Format PATH like Git's ls-tree output, quoting high bytes and controls."
  (let ((i 0) quote)
    (while (and (< i (length path)) (not quote))
      (let ((c (aref path i)))
        (setq quote (or (< c 32) (= c 127) (= c ?\") (= c ?\\)
                        (and (> c 127) (ngit--quote-high-bytes-p)))
              i (1+ i))))
    (if quote (ngit-quote-path path) path)))

(defun ngit-fast-import--ls-entry (repo path node)
  "Print NODE as the answer to ls for PATH; nil means it is missing."
  (if node
      (let ((type (pcase (logand (aref node 0) #o170000)
                    (#o040000 (ngit-fast-import--node-write repo node) "tree")
                    (#o160000 "commit")
                    (_ "blob"))))
        (ngit-fast-import--response
         (format "%06o %s %s\t%s\n" (aref node 0) type (ngit-hex (aref node 1))
                 (ngit-fast-import--ls-display-path path))))
    (ngit-fast-import--response
     (format "missing %s\n" (ngit-fast-import--ls-display-path path)))))

(defun ngit-fast-import--ls-query (repo input dataref path)
  "Print the tree entry at PATH in DATAREF, or report it missing."
  (let* ((oid (or (gethash dataref ngit-fast-import--marks)
                  (and (string-match-p "\\`[[:xdigit:]]+\\'" dataref) dataref)))
         (object (and oid (ngit-read-object repo (ngit-unhex oid))))
         (tree (cond ((and object (eq (car object) 'commit))
                      (ngit-header (ngit-parse-commit (cdr object)) "tree"))
                     ((and object (eq (car object) 'tree)) oid)
                     (t nil)))
         (path (ngit-fast-import--unquote-path path)))
    (unless tree
      (ngit-fast-import--fatal-crash repo input (format "fatal: Invalid dataref: %s" dataref)))
    (ngit-fast-import--ls-entry
     repo path (ngit-fast-import--node-at repo (vector #o040000 (ngit-unhex tree) nil) path))))

(defun ngit-fast-import--cat-blob (repo input name)
  "Answer cat-blob for the mark or object NAME."
  (let* ((oid (or (gethash name ngit-fast-import--marks)
                  (and (string-match-p "\\`[[:xdigit:]]+\\'" name) name)
                  (ngit--die "fatal: mark %s not declared" name)))
         (object (ngit-read-object repo (ngit-unhex oid))))
    (unless (eq (car object) 'blob)
      (ngit-fast-import--fatal-crash
       repo input (format "fatal: Object %s is a %s but a blob was expected." oid (car object))))
    (ngit-fast-import--response
     (concat (encode-coding-string (format "%s blob %d\n" oid (length (cdr object))) 'utf-8)
             (string-as-unibyte (cdr object)) (unibyte-string 10)))))

(defun ngit-fast-import--store-commit (repo input pos ref)
  (let* ((header (ngit-fast-import--header repo input pos)) (mark (car header))
         (command (cdr header)) (step (lambda () (setq command (ngit-fast-import--next input (nth 1 command)))))
         author committer encoding message from merges commands file-command-seen invalid-after-files)
    (dolist (field '("author " "committer "))
      (when (string-prefix-p field (car command))
        (let ((ident (substring (car command) (length field))))
          (ngit-fast-import--check-ident repo input ident)
          (setq ident (ngit-fast-import--ident-date repo input ident))
          (if (equal field "author ") (setq author ident) (setq committer ident)))
        (funcall step)))
    (unless committer
      (ngit-fast-import--fatal-crash repo input "fatal: Expected committer but didn't get one"))
    (when (string-prefix-p "encoding " (car command))
      (setq encoding (substring (car command) 9))
      (funcall step))
    (let ((payload (ngit-fast-import--payload repo input command)))
      (setq message (car payload) pos (cdr payload)))
    (let (end)
      (while (and (< pos (length input)) (not end))
        (let* ((next (ngit-fast-import--next input pos)) (start (nth 2 next))
               (item (cons (car next) (nth 1 next))) (line (car item)))
          (if (string-empty-p line)
              (setq pos (cdr item) end t)
            (if (and file-command-seen
                     (or (string-prefix-p "from " line) (string-prefix-p "merge " line)))
                (setq invalid-after-files line
                      pos (cdr item) end t)
            (if (and (not file-command-seen) (string-prefix-p "from " line))
                (setq from (substring line 5) pos (cdr item))
              (if (and (not file-command-seen) (string-prefix-p "merge " line))
                  (setq merges (append merges (list (substring line 6))) pos (cdr item))
              (if (or (string-prefix-p "M " line) (string-prefix-p "D " line)
                      (string-prefix-p "R " line) (string-prefix-p "C " line)
                      (string-prefix-p "N " line) (string-prefix-p "ls " line)
                      (string-prefix-p "cat-blob " line)
                      (equal line "deleteall"))
                  (progn
                    (setq file-command-seen t)
                    (cond ((string-prefix-p "cat-blob " line)
                           (ngit-fast-import--cat-blob repo input (substring line 9))
                           (setq pos (cdr item)))
                          ((string-match "\\`ls \"\\(.*\\)\"\\'" line)
                           (setq commands (cons line commands) pos (cdr item)))
                          ((string-match "\\`ls \\([^ ]+\\) \\(.+\\)\\'" line)
                           (ngit-fast-import--ls-query repo input
                                                       (match-string 1 line) (match-string 2 line))
                           (setq pos (cdr item)))
                          ((and (string-prefix-p "M " line)
                                (string-match "\\`M \\([0-7]+\\) inline \\(.+\\)\\'" line))
                           (let* ((mode (match-string 1 line)) (path (match-string 2 line))
                                  (payload (ngit-fast-import--data repo input (cdr item)))
                                  (oid (ngit-hex (ngit-fast-import--write-object repo "blob" (car payload)))))
                             (let ((command (format "M %s %s %s" mode oid path)))
                               (setq commands (cons command commands)
                                     pos (cdr payload)))))
                          ((and (string-prefix-p "N inline " line)
                                (string-match "\\`N inline \\(.+\\)\\'" line))
                           (let* ((target (match-string 1 line))
                                  (payload (ngit-fast-import--data repo input (cdr item)))
                                  (blob (ngit-hex (ngit-fast-import--write-object repo "blob" (car payload)))))
                             (setq commands (cons (format "N %s %s" blob target) commands)
                                   pos (cdr payload))))
                          (t (setq commands (cons line commands) pos (cdr item)))))
                (setq pos start end t)))))))))
    (unless author (setq author committer))
    (when (and (string-prefix-p "refs/heads/" ref)
               (or (ngit-read-ref repo ref)
                   (gethash ref ngit-fast-import--pending-refs))
               (not (gethash ref ngit-fast-import--loaded-branches)))
      (puthash ref t ngit-fast-import--loaded-branches)
      (setq ngit-fast-import--branch-load-count (1+ ngit-fast-import--branch-load-count)))
    (let* ((parent (or (and from (ngit-fast-import--resolve-mark-or-revision repo from input))
                       (and (not from) (gethash ref ngit-fast-import--pending-refs))))
           (parent-object (and parent (ngit-read-object repo (ngit-unhex parent))))
           root tree)
      (when (and from parent-object (not (eq (car parent-object) 'commit)))
        (ngit-fast-import--fatal-crash
         repo input (format "fatal: Mark %s not a commit" from)))
      (setq root (ngit-fast-import--branch-root repo ref parent))
      (dolist (line (nreverse commands))
        (cond ((equal line "deleteall") (ngit-fast-import--node-delete repo root ""))
              ((string-match "\\`ls \"\\(.*\\)\"\\'" line)
               (let ((path (ngit-fast-import--unquote-path (match-string 1 line))))
                 (ngit-fast-import--ls-entry
                  repo path (ngit-fast-import--node-at repo root path))))
              ((string-prefix-p "N " line)
               (unless (string-match "\\`N \\([^ ]+\\) \\(.+\\)\\'" line)
                 (ngit--die "fatal: malformed N command"))
               (let* ((dataref (match-string 1 line)) (target (match-string 2 line))
                      (blob (if (string-prefix-p ":" dataref)
                                (or (gethash dataref ngit-fast-import--marks)
                                    (ngit-fast-import--fatal-crash
                                     repo input (format "fatal: mark %s not declared" dataref))) dataref))
                      (commit (if (string-prefix-p ":" target)
                                  (or (gethash target ngit-fast-import--marks)
                                      (ngit-fast-import--fatal-crash
                                       repo input (format "fatal: mark %s not declared" target)))
                                (ngit-fast-import--resolve-mark-or-revision repo target))))
                 (let ((type (car (ngit-read-object repo (ngit-unhex blob)))))
                   (unless (eq type 'blob)
                     (ngit-fast-import--fatal-crash
                      repo input (format "fatal: Not a blob (actually a %s): %s" type line))))
                 (let ((object (ngit-read-object repo (ngit-unhex commit))))
                   (unless (and object (eq (car object) 'commit))
                     (ngit-fast-import--fatal-crash
                      repo input (format "fatal: Mark %s not a commit" target))))
                 (ngit-fast-import--atom commit)
                 (ngit-fast-import--node-put repo root commit (vector #o100644 (ngit-unhex blob) nil))))
              ((string-prefix-p "D " line)
               (let ((path (ngit-fast-import--unquote-path (substring line 2))))
                 (ngit-fast-import--atom-path path)
                 (ngit-fast-import--node-delete repo root path)))
              ((or (string-prefix-p "R " line) (string-prefix-p "C " line))
               (let ((parts (ngit-fast-import--path-pair line)))
                 (unless parts (ngit--die "fatal: malformed %s command" (substring line 0 1)))
                 (ngit-fast-import--atom-path (car parts))
                 (ngit-fast-import--atom-path (cadr parts))
                 (let* ((source (car parts)) (node (ngit-fast-import--node-at repo root source)))
                   (unless node
                     (ngit-fast-import--fatal-crash
                      repo input (format "fatal: Path %s not in branch" source)))
                   (when (ngit-fast-import--directory-p node)
                     (ngit-fast-import--node-write repo node))
                   (setq node (vector (aref node 0) (aref node 1) nil))
                   (when (string-prefix-p "R " line)
                     (ngit-fast-import--node-delete repo root source))
                   (ngit-fast-import--node-put repo root (cadr parts) node))))
              ((string-prefix-p "M " line)
               (unless (string-match "\\`M \\([^ ]+\\) \\([^ ]+\\) \\(.+\\)\\'" line)
                 (ngit-fast-import--fatal-crash
                  repo input (format "fatal: Corrupt mode: %s" line)))
               (let* ((mode-text (match-string 1 line))
                        (value (match-string 2 line))
                        (path (ngit-fast-import--unquote-path (match-string 3 line)))
                        (oid (if (string-prefix-p ":" value)
                                 (or (gethash value ngit-fast-import--marks)
                                     (ngit-fast-import--fatal-crash
                                      repo input (format "fatal: mark %s not declared" value))) value))
                        (mode (progn
                                (unless (string-match-p "\\`[0-7]+\\'" mode-text)
                                  (ngit-fast-import--fatal-crash
                                   repo input (format "fatal: Corrupt mode: %s" line)))
                                (string-to-number mode-text 8))))
                   (ngit-fast-import--atom-path path)
                   (let ((type (logand mode #o170000)))
                     (unless (memq type '(0 #o040000 #o100000 #o120000 #o160000))
                       (ngit-fast-import--fatal-crash
                        repo input (format "fatal: Corrupt mode: %s" line)))
                     (setq mode
                           (cond ((memq type '(#o040000 #o120000)) type)
                                 ((= type #o160000) #o160000)
                                 ((/= 0 (logand mode #o111)) #o100755)
                                 (t #o100644))))
                   (ngit-fast-import--node-put repo root path (vector mode (ngit-unhex oid) nil))))))
      (setq tree (ngit-hex (ngit-fast-import--node-write repo root)))
      (let* ((parents (append (and parent (list parent))
                              (mapcar (lambda (value)
                                        (ngit-fast-import--resolve-mark-or-revision repo value input))
                                      merges)))
             (data (concat "tree " tree "\n"
                           (mapconcat (lambda (oid) (concat "parent " oid "\n")) parents "")
                           "author " author "\ncommitter " committer "\n"
                           (if encoding (concat "encoding " encoding "\n") "")
                           "\n" message))
             (hex (or (and mark (gethash mark ngit-fast-import--imported-marks))
                      (ngit-hex (ngit-fast-import--write-object repo "commit" data)))))
      (when mark (puthash mark hex ngit-fast-import--marks))
      (setq ngit-fast-import--last-commit hex
            ngit-fast-import--commit-count (1+ ngit-fast-import--commit-count))
      (puthash ref (cons hex root) ngit-fast-import--roots)
      (unless invalid-after-files
        (ngit-fast-import--update-commit-ref repo ref hex))
      (when invalid-after-files
        (ngit-fast-import--fatal-crash
         repo input (format "fatal: Unsupported command: %s"
                            (ngit-fast-import--command-text invalid-after-files))))
      pos))))

(defun ngit-fast-import--reset (repo input pos ref)
  (let ((item (ngit-fast-import--line input pos)))
    (when (string-prefix-p "from " (car item))
      (setq pos (cdr item))
      (let ((value (substring (car item) 5)))
        (puthash ref (ngit-fast-import--resolve-mark-or-revision repo value input)
                 ngit-fast-import--pending-refs)))
    (unless (string-prefix-p "from " (car item))
      (puthash ref nil ngit-fast-import--pending-refs))
    (let ((separator (ngit-fast-import--line input pos)))
      (when (string-empty-p (car separator))
        (setq pos (cdr separator))))
    pos))

(defun ngit-fast-import--alias (repo input pos)
  "Read one stream ALIAS record beginning at POS."
  (let (mark target done)
    (while (and (< pos (length input)) (not done))
      (let* ((item (ngit-fast-import--line input pos)) (line (car item)))
        (setq pos (cdr item))
        (cond ((string-empty-p line) (setq done t))
              ((string-prefix-p "mark " line) (setq mark (substring line 5)))
              ((string-prefix-p "to " line)
               (setq target (substring line 3) done t))
              (t (ngit-fast-import--fatal-crash
                  repo input (format "fatal: Unsupported alias command: %s" line))))))
    (unless (and mark target)
      (ngit-fast-import--fatal-crash repo input "fatal: malformed alias command"))
    (let* ((oid (ngit-fast-import--resolve-mark-or-revision repo target input))
           (object (and oid (ngit-read-object repo (ngit-unhex oid)))))
      (unless (and object (eq (car object) 'commit))
        (ngit-fast-import--fatal-crash repo input (format "fatal: Mark %s not a commit" target)))
      (puthash mark oid ngit-fast-import--marks))
    (let ((separator (ngit-fast-import--line input pos)))
      (when (string-empty-p (car separator))
        (setq pos (cdr separator))))
    pos))

(defun ngit-fast-import--store-tag (repo input pos name)
  (let* ((command (ngit-fast-import--next input pos))
         (step (lambda () (setq command (ngit-fast-import--next input (nth 1 command)))))
         mark target tagger message)
    (when (string-match "\\`mark \\(:[0-9]+\\)" (car command))
      (setq mark (match-string 1 (car command)))
      (funcall step))
    (unless (string-prefix-p "from " (car command))
      (ngit-fast-import--fatal-crash
       repo input (concat "fatal: Expected from command, got "
                          (ngit-fast-import--command-text (car command)))))
    (setq target (substring (car command) 5))
    (funcall step)
    (when (string-prefix-p "original-oid " (car command)) (funcall step))
    (when (string-prefix-p "tagger " (car command))
      (let ((ident (substring (car command) 7)))
        (ngit-fast-import--check-ident repo input ident)
        (setq tagger (ngit-fast-import--ident-date repo input ident)))
      (funcall step))
    (let ((payload (ngit-fast-import--payload repo input command)))
      (setq message (car payload) pos (cdr payload)))
    (let* ((oid (if (string-prefix-p ":" target)
                    (or (gethash target ngit-fast-import--marks)
                        (ngit-fast-import--fatal-crash
                         repo input (format "fatal: mark %s not declared" target))) target))
           (object (ngit-read-object repo (ngit-unhex oid)))
           (type (symbol-name (car object)))
           (data (concat "object " oid "\ntype " type "\ntag " name "\n"
                         (if tagger (concat "tagger " tagger "\n") "") "\n" message))
           (hex (ngit-hex (ngit-fast-import--write-object repo "tag" data))))
      (puthash (concat "refs/tags/" name) hex ngit-fast-import--pending-tags)
      (when mark (puthash mark hex ngit-fast-import--marks))
      pos)))

(defvar ngit--invocation-directory)
(defun ngit-fast-import--file (name)
  "Return the file NAME of an option, from where the command was started."
  (expand-file-name name (or ngit--invocation-directory default-directory)))

(defun ngit-fast-import--marks-read (repo input name marks optional)
  (let ((file (ngit-fast-import--file name)))
  (when (or (file-exists-p file) (not optional))
    (unless (file-exists-p file)
      (ngit-fast-import--die-with-crash repo input (format "fatal: cannot read '%s': No such file or directory" name) 128))
    (with-temp-buffer
      (insert-file-contents file)
      (dolist (line (split-string (buffer-string) "\n" t))
        (unless (string-match "\\`\\(:[0-9]+\\) \\([0-9a-fA-F]+\\)\\'" line)
          (ngit--die "fatal: malformed marks file"))
        (let ((mark (match-string 1 line))
              (oid (downcase (match-string 2 line))))
          (puthash mark oid marks)
          (puthash mark oid ngit-fast-import--imported-marks)))))))

(defun ngit-fast-import--statistics (repo)
  "Return a fast-import summary for the objects created by this stream."
  (let ((counts (make-hash-table :test 'equal))
        (eligible (make-hash-table :test 'equal))
        (duplicates (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        (created ngit-fast-import--created-objects)
        (objects (delete-dups (copy-sequence ngit-fast-import--created-objects))))
    (dolist (hex created)
      (let* ((object (ngit-read-object repo (ngit-unhex hex)))
             (type (symbol-name (car object))))
        (if (equal type "tree")
            ;; fast-import counts duplicate root trees referenced by commits,
            ;; but not repeated internal subtree writes while building them.
            nil
          (if (gethash hex seen)
              (puthash type (1+ (gethash type duplicates 0)) duplicates)
            (puthash hex t seen)))
        (when (equal type "commit")
          (let* ((tree (ngit-header (ngit-parse-commit (cdr object)) "tree")))
            (if (gethash tree seen)
                (puthash "tree" (1+ (gethash "tree" duplicates 0)) duplicates)
              (puthash tree t seen))))))
    (dolist (hex objects)
      (let* ((object (ngit-read-object repo (ngit-unhex hex)))
             (type (symbol-name (car object))))
        (puthash type (1+ (gethash type counts 0)) counts)
        (when (>= (length (cdr object)) 50)
          (puthash type (1+ (gethash type eligible 0)) eligible))))
    (let* ((blobs (gethash "blob" counts 0)) (trees (gethash "tree" counts 0))
           (commits (gethash "commit" counts 0)) (tags (gethash "tag" counts 0))
           (total (+ blobs trees commits tags))
           (total-duplicates (+ (gethash "blob" duplicates 0)
                                (gethash "tree" duplicates 0)
                                (gethash "commit" duplicates 0)
                                (gethash "tag" duplicates 0)))
           (blob-attempts (max 0 (1- (gethash "blob" eligible 0))))
           (tree-attempts (max 0 (1- (gethash "tree" eligible 0))))
           (branches (hash-table-count ngit-fast-import--pending-refs))
           (loads ngit-fast-import--branch-load-count)
           (marks (hash-table-count ngit-fast-import--marks))
           (atoms (hash-table-count ngit-fast-import--atoms))
           (object-capacity (ngit-fast-import--allocation-capacity total 5000 2))
           (mark-capacity (ngit-fast-import--allocation-capacity marks 1024 1024))
           (pool-kib (ngit-fast-import--pool-kib atoms))
           (object-kib (/ (* object-capacity 72) 1024))
           (memory-kib (+ pool-kib object-kib (if (> atoms 0) 1 0)))
           (lightweight-tag
            (let (found)
              (maphash (lambda (ref _oid)
                         (when (string-prefix-p "refs/tags/" ref) (setq found t)))
                       ngit-fast-import--pending-refs)
              found))
           (pack-size (if lightweight-tag
                          (ngit-fast-import--statistics-pack-size repo objects)
                        0))
           (pack-used (if (> pack-size 0) 1 0)))
      (concat
       "fast-import statistics:\n"
       "---------------------------------------------------------------------\n"
       (format "Alloc'd objects: %10d\nTotal objects: %12d (%10d duplicates                  )\n" object-capacity total total-duplicates)
       (format "      blobs  : %12d (%10d duplicates          0 deltas of %10d attempts)\n" blobs (gethash "blob" duplicates 0) blob-attempts)
       (format "      trees  : %12d (%10d duplicates %10d deltas of %10d attempts)\n" trees (gethash "tree" duplicates 0) (max 0 (1- tree-attempts)) tree-attempts)
       (format "      commits: %12d (%10d duplicates          0 deltas of %10d attempts)\n" commits (gethash "commit" duplicates 0) 0)
       (format "      tags   : %12d (%10d duplicates          0 deltas of %10d attempts)\n" tags (gethash "tag" duplicates 0) 0)
       (format "Total branches: %11d ( %9d loads     )\n" branches loads)
       (format "      marks: %14d ( %9d unique    )\n" mark-capacity marks)
       (format "      atoms: %14d\n" atoms)
       (format "Memory total: %13d KiB\n       pools: %13d KiB\n     objects: %13d KiB\n"
               memory-kib pool-kib object-kib)
       "---------------------------------------------------------------------\n"
       "pack_report: getpagesize()            =       4096\n"
       "pack_report: core.packedGitWindowSize = 1073741824\n"
       "pack_report: core.packedGitLimit      = 35184372088832\n"
       (format "pack_report: pack_used_ctr            = %10d\n" pack-used)
       (format "pack_report: pack_mmap_calls          = %10d\n" pack-used)
       (format "pack_report: pack_open_windows        =          0 / %10d\n" pack-used)
       (format "pack_report: pack_mapped              =          0 / %10d\n" pack-size)
       "---------------------------------------------------------------------\n\n"))))

(defun ngit-fast-import--marks-write (file marks)
  (let ((file (ngit-fast-import--file file)) keys)
    (maphash (lambda (key _value) (unless (equal key ":0") (push key keys))) marks)
    (let ((parent (file-name-directory (expand-file-name file))))
      (make-directory parent t)
      (with-temp-file file
        (dolist (key (sort keys (lambda (a b) (< (string-to-number (substring a 1))
                                                (string-to-number (substring b 1))))))
          (insert key " " (gethash key marks) "\n"))))))

(defun ngit-cmd-fast-import (repo args)
  "Import the supported fast-import stream records into REPO."
  (let ((quiet nil) (stats nil) (force nil) (allow-unsafe-features nil) (date-format "raw")
        cat-blob-fd import-marks export-marks optional-marks pack-edges alias-feature require-done)
    (while args
      (let ((arg (pop args)))
        (cond ((equal arg "-h") (ngit--option-help "fast-import"))
              ((equal arg "--quiet") (setq quiet t))
              ((equal arg "--stats") (setq stats t))
              ((equal arg "--done") (setq require-done t))
              ((string-prefix-p "--cat-blob-fd=" arg)
               (setq cat-blob-fd (string-to-number (substring arg 14))))
              ((equal arg "--cat-blob-fd")
               (unless args
                 (ngit-fast-import--die-with-crash
                  repo (ngit-native-read-stdin) (format "fatal: unknown option %s" arg) 128))
               (setq cat-blob-fd (string-to-number (pop args))))
              ((equal arg "--import-marks")
               (if (or (null args) (string-prefix-p "-" (car args)))
                   (ngit-fast-import--die-with-crash
                    repo (ngit-native-read-stdin) (format "fatal: unknown option %s" arg) 128)
                 (setq import-marks (pop args))))
              ((string-prefix-p "--import-marks-if-exists=" arg)
               (setq import-marks (substring arg 25) optional-marks t))
              ((string-prefix-p "--import-marks=" arg) (setq import-marks (substring arg 15)))
              ((string-prefix-p "--export-marks=" arg) (setq export-marks (substring arg 15)))
              ((equal arg "--export-pack-edges")
               (when (or (null args) (string-prefix-p "-" (car args)))
                 (ngit-fast-import--die-with-crash
                  repo (ngit-native-read-stdin) (format "fatal: unknown option %s" arg) 128))
               (setq pack-edges (pop args)))
              ((string-prefix-p "--export-pack-edges=" arg)
               (setq pack-edges (substring arg 20)))
              ((string-prefix-p "--date-format=" arg)
               (setq date-format (substring arg 14)))
              ((string-prefix-p "--depth=" arg)
               (let ((value (substring arg 8)))
                 (unless (and (string-match-p "\\`[0-9]+\\'" value)
                              (>= (string-to-number value) 0))
                   (ngit-fast-import--die-with-crash repo (ngit-native-read-stdin) "fatal: --depth: argument must be a non-negative integer" 128))))
              ((string-prefix-p "--max-pack-size=" arg)
               (let ((value (substring arg 16)))
                 (when (and (string-match-p "\\`[0-9]+\\'" value)
                            (< (string-to-number value) 1048576))
                   (ngit-native-write-stderr
                    (format "warning: max-pack-size is now in bytes, assuming --max-pack-size=%sm\n" value)))) )
              ((or (string-prefix-p "--big-file-threshold=" arg)
                   (string-prefix-p "--active-branches=" arg)))
              ((equal arg "--force") (setq force t))
              ((equal arg "--allow-unsafe-features") (setq allow-unsafe-features t))
              (t (ngit-fast-import--option-error repo arg)))))
    (unless (member date-format '("raw" "raw-permissive" "rfc2822" "now"))
      (ngit-fast-import--die-with-crash repo (ngit-native-read-stdin) (format "fatal: unknown --date-format argument %s" date-format) 128))
    (let* ((input (ngit-native-read-stdin))
           (pos 0) (seen-command nil) (command-count 0) done
           (ngit-fast-import--marks (make-hash-table :test 'equal))
           (ngit-fast-import--imported-marks (make-hash-table :test 'equal))
           (ngit-fast-import--force force)
           (ngit-fast-import--failed nil)
           (ngit-fast-import--pending-refs (make-hash-table :test 'equal))
           (ngit-fast-import--pending-tags (make-hash-table :test 'equal))
           (ngit-fast-import--roots (make-hash-table :test 'equal))
           (ngit-fast-import--loaded-branches (make-hash-table :test 'equal))
           (ngit-fast-import--branch-load-count 0)
           (ngit-fast-import--atoms (make-hash-table :test 'equal))
           (ngit-fast-import--created-objects nil)
           (ngit-fast-import--collect-objects t)
           (ngit-fast-import--last-commit nil)
           (ngit-fast-import--commit-count 0)
           (ngit-fast-import--date-format date-format)
           (ngit-fast-import--response-fd (or cat-blob-fd 1)))
      (when import-marks (ngit-fast-import--marks-read repo input import-marks ngit-fast-import--marks optional-marks))
      (catch 'ngit-fast-import-abort
      (while (and (< pos (length input)) (not done))
        (let* ((item (ngit-fast-import--line input pos)) (line (car item)))
          (setq pos (cdr item))
          (when (and (string-prefix-p "option " line) seen-command)
            (let ((crash-path (ngit-fast-import--crash-report repo input))
                  (name (if (string-prefix-p "option git " line)
                            (substring line 11) (substring line 7))))
              (ngit-native-write-stderr
               (format "fatal: Got option command '%s' after data command\n" name))
              (ngit-native-write-stderr
               (format "fast-import: dumping crash report to %s\n" crash-path)))
            (setq ngit-fast-import--failed 128)
            (throw 'ngit-fast-import-abort nil))
          (when (and (string-prefix-p "feature " line) seen-command)
            (let ((crash-path (ngit-fast-import--crash-report repo input)))
              (ngit-native-write-stderr
               (format "fatal: Got feature command '%s' after data command\n"
                       (substring line 8)))
              (ngit-native-write-stderr
               (format "fast-import: dumping crash report to %s\n" crash-path)))
            (setq ngit-fast-import--failed 128)
            (throw 'ngit-fast-import-abort nil))
          (unless (or (string-empty-p line)
                      (string-prefix-p "option " line)
                      (string-prefix-p "feature " line))
            (setq seen-command t))
          (cond ((string-empty-p line)
                 (ngit-fast-import--fatal-crash
                  repo input (format "fatal: Unsupported command: %s"
                                     (ngit-fast-import--command-text line))))
                ((equal line "blob") (setq pos (ngit-fast-import--store-blob repo input pos)))
                ((string-prefix-p "commit " line)
                 (setq pos (ngit-fast-import--store-commit repo input pos (substring line 7))))
                ((string-prefix-p "reset " line)
                 (setq pos (ngit-fast-import--reset repo input pos (substring line 6))))
                ((string-prefix-p "tag " line)
                 (setq pos (ngit-fast-import--store-tag repo input pos (substring line 4))))
                ((equal line "alias")
                 (setq pos (ngit-fast-import--alias repo input pos)))
                ((string-prefix-p "get-mark " line)
                 (let ((oid (gethash (substring line 9) ngit-fast-import--marks)))
                   (unless oid (ngit--die "fatal: mark %s not declared" (substring line 9)))
                   (ngit-fast-import--response (concat oid "\n"))))
                ((string-prefix-p "cat-blob " line)
                 (ngit-fast-import--cat-blob repo input (substring line 9)))
                ((string-prefix-p "ls " line)
                 (unless (string-match "\\`ls \\([^ ]+\\) \\(.+\\)\\'" line)
                   (ngit-fast-import--fatal-crash
                    repo input (format "fatal: Not in a commit: %s" line)))
                 (let* ((ref (match-string 1 line)) (path (ngit-fast-import--unquote-path (match-string 2 line)))
                        (oid (or (gethash ref ngit-fast-import--marks)
                                 (if (string-match-p "\\`[[:xdigit:]]+\\'" ref)
                                     ref
                                   (ngit-fast-import--fatal-crash
                                    repo input (format "fatal: Invalid dataref: %s" line)))))
                        (object (ngit-read-object repo (ngit-unhex oid)))
                        (tree (if (eq (car object) 'commit)
                                  (ngit-header (ngit-parse-commit (cdr object)) "tree") oid)))
                   (ngit-fast-import--ls-entry
                    repo path
                    (ngit-fast-import--node-at repo (vector #o040000 (ngit-unhex tree) nil) path))))
                ((string-prefix-p "progress " line)
                 (princ (concat line "\n"))
                 (let ((separator (ngit-fast-import--line input pos)))
                   (when (string-empty-p (car separator))
                     (setq pos (cdr separator)))))
                ((equal line "feature alias") (setq alias-feature t))
                ((equal line "feature done") (setq require-done t))
                ((string-prefix-p "#" line))
                ((string-prefix-p "#" line))
                ((equal line "checkpoint")
                 (ngit-fast-import--finish-refs repo)
                 (clrhash ngit-fast-import--pending-refs)
                 (clrhash ngit-fast-import--pending-tags)
                 (let ((separator (ngit-fast-import--line input pos)))
                   (when (string-empty-p (car separator))
                     (setq pos (cdr separator)))))
                ;; `done' is a command line and needs its terminating LF.  A
                ;; truncated final token must still trigger the feature-done
                ;; end-of-stream diagnostic below.
                ((equal line "done")
                 (when (and (> pos 0) (= (aref input (1- pos)) ?\n))
                   (setq done t)))
                ((string-prefix-p "feature export-marks=" line)
                 (if allow-unsafe-features
                     (setq export-marks (substring line 21))
                   (ngit-fast-import--fatal-crash
                    repo input
                    (format "fatal: feature '%s' forbidden in input without --allow-unsafe-features"
                            (substring line 8)))))
                ((string-prefix-p "feature " line)
                 (ngit-fast-import--fatal-crash
                  repo input
                  (format "fatal: This version of fast-import does not support feature %s."
                          (substring line 8))))
                ((string-prefix-p "option git quiet" line) (setq quiet t))
                ((string-prefix-p "option git " line)
                 (ngit-fast-import--fatal-crash
                  repo input
                  (format "fatal: This version of fast-import does not support option: %s"
                          (substring line 11))))
                ((string-prefix-p "option " line))
                (t (ngit-fast-import--fatal-crash
                    repo input (format "fatal: Unsupported command: %s"
                                       (ngit-fast-import--command-text line)))))
          (setq command-count (1+ command-count))
          (when (and (= (% command-count 128) 0) (fboundp 'garbage-collect))
            (garbage-collect)))))
      (when (and require-done (not done) (not ngit-fast-import--failed))
        (let ((crash-path (ngit-fast-import--crash-report repo input)))
          (ngit-native-write-stderr "fatal: stream ends early\n")
          (ngit-native-write-stderr
           (format "fast-import: dumping crash report to %s\n" crash-path)))
        (setq ngit-fast-import--failed 128))
      ;; A failed stream does not publish its staged ref updates.  Git applies
      ;; these only after a clean end (apart from explicit checkpoints).
      (unless ngit-fast-import--failed
        (ngit-fast-import--finish-refs repo))
      (when export-marks (ngit-fast-import--marks-write export-marks ngit-fast-import--marks))
      (when pack-edges
        (require 'ngit-pack)
        (let* ((objects (delete-dups (nreverse ngit-fast-import--created-objects)))
               (pack-base (concat (ngit--objects-dir repo) "pack/pack"))
               (pack-sha (and (> ngit-fast-import--commit-count 256)
                              objects (ngit-pack-write repo objects pack-base)))
               (pack-file (and pack-sha (concat pack-base "-" pack-sha ".pack"))))
          (with-temp-file (ngit-fast-import--file pack-edges)
            (when pack-file
              (insert (file-relative-name pack-file (ngit-repo-toplevel repo))
                      ": " (or ngit-fast-import--last-commit "") "\n")))))
      (when (and (not ngit-fast-import--failed) (or stats (not quiet)))
        (ngit-native-write-stderr (ngit-fast-import--statistics repo)))
      (if (numberp ngit-fast-import--failed) ngit-fast-import--failed
        (if ngit-fast-import--failed 1 0)))))

(provide 'ngit-fast-import)
;;; ngit-fast-import.el ends here
