;;; ngit-split-index.el --- split index -*- lexical-binding: t; -*-

;; A split index holds its changes against $GIT_DIR/sharedindex.<hash>,
;; named by the "link" extension: the object name of the shared file,
;; then EWAH bitmaps of the shared entries deleted and replaced.
;; Replacing entries come first, without names.  Loaded only for a
;; repository that has or asks for a split index.

(require 'ngit-config)
(require 'ngit-index-ext)

(defvar ngit-at-exit)
(declare-function ngit-read-index "ngit-index" (repo))
(defvar ngit-index--merged)

;; A record is [NAME HEAD STAGE]: HEAD holds the stat data, object name
;; and flags of an entry, with the name length bits cleared.

(defun ngit-split--parse (raw)
  "Return (VERSION RECORDS EXTENSIONS) of the index file bytes RAW."
  (let* ((version (ngit--be32 raw 4))
         (count (ngit--be32 raw 8))
         (records (make-vector count nil))
         (pos 12) (prev "") (extensions nil)
         (end (- (length raw) ngit-hash-raw))
         (flags-at (+ 40 ngit-hash-raw)))
    (dotimes (k count)
      (let* ((high (aref raw (+ pos flags-at)))
             (nlen (+ (* (% high 16) 256) (aref raw (+ pos flags-at 1))))
             (size (if (< (% high 128) 64) (+ flags-at 2) (+ flags-at 4)))
             (head (concat (substring raw pos (+ pos flags-at))
                           (unibyte-string (logand high #xf0) 0)
                           (substring raw (+ pos flags-at 2) (+ pos size))))
             (named (ngit--index-name raw pos size nlen version prev)))
        (aset records k (vector (car named) head (% (/ high 16) 4)))
        (setq prev (car named) pos (cdr named))))
    (while (<= (+ pos 8) end)
      (let ((len (ngit--be32 raw (+ pos 4))))
        (push (cons (substring raw pos (+ pos 4))
                    (substring raw (+ pos 8) (+ pos 8 len)))
              extensions)
        (setq pos (+ pos 8 len))))
    (list version records (nreverse extensions))))

(defun ngit-split--bytes (version records extensions)
  "Return an index file of VERSION holding the list RECORDS and EXTENSIONS."
  (let ((parts (list (concat "DIRC" (ngit--be32-bytes version)
                             (ngit--be32-bytes (length records)))))
        (prev "")
        (at (+ 40 ngit-hash-raw)))
    (dolist (r records)
      (let* ((name (aref r 0))
             (nlen (length name))
             (bits (min nlen #xfff))
             (head (concat (substring (aref r 1) 0 at)
                           (unibyte-string (logior (aref (aref r 1) at) (ash bits -8))
                                           (logand bits 255))
                           (substring (aref r 1) (+ at 2)))))
        (push (if (= version 4)
                  (let ((common (ngit--common-prefix-length prev name)))
                    (concat head (ngit--encode-varint (- (length prev) common))
                            (substring name common) "\0"))
                (concat head name
                        (make-string (- (logand (+ (length head) nlen 8) -8)
                                        (length head) nlen)
                                     0)))
              parts)
        (setq prev name)))
    (dolist (e extensions)
      (push (concat (car e) (ngit--be32-bytes (length (cdr e))) (cdr e)) parts))
    (let ((body (apply #'concat (nreverse parts))))
      (concat body (ngit-native-hash body)))))

(defun ngit-split--shared-file (repo hex)
  (expand-file-name (concat "sharedindex." hex) (ngit-repo-gitdir repo)))

(defun ngit-split--freshen (file)
  (when (fboundp 'set-file-times)
    (condition-case nil (set-file-times file)
      ;; A read-only repository keeps its old time.
      (file-error nil))))

(defun ngit-split--shared (repo hex)
  "Return the parsed shared index HEX of REPO, or die."
  (let ((file (ngit-split--shared-file repo hex)))
    (unless (file-readable-p file)
      (ngit--die "fatal: %s: index file open failed: No such file or directory"
                 (let ((short (file-relative-name file)))
                   (if (string-prefix-p ".." short) file short))))
    (let ((raw (ngit-native-read-file file (file-attribute-size (file-attributes file)))))
      (unless (and (> (length raw) (+ 12 ngit-hash-raw))
                   (equal (ngit-hex (substring raw (- (length raw) ngit-hash-raw))) hex))
        (ngit--die "fatal: broken index, expect %s in %s" hex file))
      (ngit-split--parse raw))))

(defun ngit-split--compare (a b)
  (let ((na (aref a 0)) (nb (aref b 0)))
    (cond ((string< na nb) -1)
          ((string< nb na) 1)
          (t (- (aref a 2) (aref b 2))))))

(defun ngit-split-read (repo raw mtime)
  "Return REPO's index for the split index file RAW, last written at MTIME."
  (let* ((split (ngit-split--parse raw))
         (link (cdr (assoc "link" (nth 2 split))))
         (hex (ngit-hex (substring link 0 ngit-hash-raw)))
         (shared (ngit-split--shared repo hex))
         (base (copy-sequence (nth 1 shared)))
         (records (append (nth 1 split) nil))
         (deleted nil) (added nil) (kept nil) (out nil))
    (when (> (length link) ngit-hash-raw)
      (let* ((d (ngit-ewah-decode link ngit-hash-raw))
             (r (ngit-ewah-decode link (cdr d))))
        (setq deleted (car d))
        (dolist (p (car r))
          (unless (and (< p (length base)) records (equal (aref (car records) 0) ""))
            (ngit--die "fatal: index file corrupt"))
          (aset base p (vector (aref (aref base p) 0) (aref (car records) 1)
                               (aref (car records) 2)))
          (setq records (cdr records)))))
    (setq added records)
    (dotimes (i (length base))
      (if (and deleted (= (car deleted) i))
          (setq deleted (cdr deleted))
        (push (aref base i) kept)))
    (setq kept (nreverse kept))
    (while (or kept added)
      (let ((c (cond ((null kept) 1)
                     ((null added) -1)
                     (t (ngit-split--compare (car kept) (car added))))))
        (cond ((< c 0) (push (pop kept) out))
              ((> c 0) (push (pop added) out))
              (t (pop kept) (push (pop added) out)))))
    (ngit-split--freshen (ngit-split--shared-file repo hex))
    (let ((ngit-index--merged
           (list (ngit-split--bytes 3 (nreverse out)
                                    (seq-remove (lambda (e) (equal (car e) "link"))
                                                (nth 2 split)))
                 mtime (car split) hex)))
      (ngit-read-index repo))))

;;;; Writing

(defun ngit-split-active-p (repo extra)
  "Non-nil when the index of EXTRA data is to be written split."
  (pcase (plist-get extra :split-option)
    ('enable t)
    ('disable nil)
    (_ (if (ngit-config-get repo "core.splitindex")
           (ngit-config-bool repo "core.splitindex" nil)
         (plist-get extra :split)))))

(defun ngit-split--max-change (repo)
  (let ((value (ngit-config-int repo "splitindex.maxpercentchange" -1)))
    (cond ((= value -1) 20)
          ((or (< value 0) (> value 100))
           (ngit-native-write-stderr
            (format "error: splitIndex.maxPercentChange value '%d' should be between 0 and 100\n"
                    value))
           20)
          (t value))))

(defun ngit-split--new-shared-p (repo records base)
  "Non-nil when too many of RECORDS are missing from the shared BASE."
  (let ((max (ngit-split--max-change repo)))
    (cond ((= max 0) t)
          ((= max 100) nil)
          (t (let ((names (make-hash-table :test 'equal)) (new 0))
               (mapc (lambda (r) (puthash (aref r 0) t names)) base)
               (mapc (lambda (r) (unless (gethash (aref r 0) names) (setq new (1+ new))))
                     records)
               (< (* (length records) max) (* new 100)))))))

(defun ngit-split--expire (repo keep)
  "Remove shared index files past their age, but never the one named KEEP."
  (let* ((value (or (ngit-config-get repo "splitindex.sharedindexexpire") "2.weeks.ago"))
         (limit (cond ((equal value "never") nil)
                      ((equal value "now") (1+ (truncate (float-time))))
                      (t (require 'ngit-date)
                         (or (ngit--parse-approxidate value t)
                             (ngit--die "fatal: bad config variable 'splitindex.sharedindexexpire'"))))))
    (when limit
      (let* ((dir (ngit-repo-gitdir repo))
             (main (expand-file-name "index" dir))
             (live (if (file-exists-p main)
                       (ngit-native-read-file
                        main (file-attribute-size (file-attributes main)))
                     "")))
        (dolist (name (directory-files dir))
          (when (string-match "\\`sharedindex\\.\\([0-9a-f]+\\)\\'" name)
            (let* ((hex (match-string 1 name))
                   (file (expand-file-name name dir)))
              (unless (or (equal hex keep)
                          ;; The repository's own index uses it.
                          (and (= (length hex) ngit-hash-hex)
                               (string-search (ngit-unhex hex) live))
                          (> (car (ngit--file-mtime file)) limit))
                (delete-file file)))))))))

(defun ngit-split--write-shared (repo version records)
  "Write RECORDS as a new shared index and return its object name."
  (let* ((bytes (ngit-split--bytes version records nil))
         (hex (ngit-hex (substring bytes (- (length bytes) ngit-hash-raw))))
         (file (ngit-split--shared-file repo hex))
         (temp (concat file ".tmp" (number-to-string (emacs-pid)))))
    (if (file-exists-p file)
        (ngit-split--freshen file)
      (ngit-write-file temp bytes)
      (rename-file temp file t))
    ;; Expire once the new index is in place, so that the shared file of
    ;; the old one is kept if this command fails before that.
    (let ((name hex))
      (push (lambda () (ngit-split--expire repo name)) ngit-at-exit))
    hex))

(defun ngit-split-write (repo extra bytes)
  "Return the split form of the full index BYTES, writing the shared file."
  (let* ((full (ngit-split--parse bytes))
         (version (car full))
         (records (append (nth 1 full) nil))
         (hex (plist-get extra :split))
         (shared (and hex (not (plist-get extra :split-new))
                      (file-exists-p (ngit-split--shared-file repo hex))
                      (ngit-split--shared repo hex)))
         (base (and shared (nth 1 shared)))
         (replaced nil) (deleted nil) (stripped nil) (added nil))
    (if (or (null base) (ngit-split--new-shared-p repo records base))
        (setq hex (ngit-split--write-shared repo version records))
      (ngit-split--freshen (ngit-split--shared-file repo hex))
      (let ((i 0) (n (length base)) (rest records))
        (while (or rest (< i n))
          (let ((c (cond ((null rest) -1)
                         ((>= i n) 1)
                         (t (ngit-split--compare (aref base i) (car rest))))))
            (cond
             ((< c 0) (push i deleted) (setq i (1+ i)))
             ((> c 0) (push (pop rest) added))
             (t (unless (equal (aref (aref base i) 1) (aref (car rest) 1))
                  (push i replaced)
                  (push (vector "" (aref (car rest) 1) (aref (car rest) 2)) stripped))
                (pop rest)
                (setq i (1+ i))))))))
    (ngit-split--bytes
     version (append (nreverse stripped) (nreverse added))
     (cons (cons "link" (concat (ngit-unhex hex)
                                (ngit-ewah-encode (nreverse deleted))
                                (ngit-ewah-encode (nreverse replaced))))
           (nth 2 full)))))

(defun ngit-split-output (repo extra bytes)
  "Return BYTES as they are to be stored: split when asked for."
  (if (ngit-split-active-p repo extra)
      (ngit-split-write repo extra bytes)
    bytes))

(provide 'ngit-split-index)
;;; ngit-split-index.el ends here
