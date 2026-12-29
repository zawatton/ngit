;;; ngit-unpack-objects.el --- unpack pack streams into loose objects -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-pack)
(require 'ngit-write)
(require 'seq)

(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit-native-write-stderr "ngit-native" (text))

(defun ngit-unpack-objects--usage ()
  (concat "usage: git unpack-objects [-n] [-q] [-r] [--strict]\n"))

(defun ngit-unpack-objects--long-name (arg)
  "Return (NAME . VALUE) for the unique long-option prefix in ARG."
  (when (string-prefix-p "--" arg)
    (let* ((equals (string-match "=" arg))
           (name (if equals (substring arg 0 equals) arg))
           (value (and equals (substring arg (1+ equals))))
           (matches (member name '("--strict" "--max-input-size"))))
      (and matches (cons (car matches) value)))))

(defun ngit-unpack-objects--check-object (repo hex expected seen)
  "Check that HEX has EXPECTED type and that its references resolve.
SEEN prevents revisiting shared tree and commit objects."
  (let* ((obj (condition-case nil
                  (ngit-read-object repo (ngit-unhex hex))
                (error nil)))
         (type (car-safe obj)))
    (unless (and obj (or (null expected) (eq type (intern expected))))
      (ngit--die "fatal: object of unexpected type"))
    (unless (gethash hex seen)
      (puthash hex t seen)
      (pcase type
        ('commit
         (let ((parsed (ngit-parse-commit (cdr obj))))
           (ngit-unpack-objects--check-object
            repo (ngit-header parsed "tree") "tree" seen)
           (dolist (parent (ngit-header-all parsed "parent"))
             (ngit-unpack-objects--check-object repo parent "commit" seen))))
        ('tree
         (dolist (entry (ngit-parse-tree (cdr obj)))
           ;; Gitlinks name commits in another repository and need not be
           ;; available in this object database.
           (unless (string= (car entry) "160000")
             (ngit-unpack-objects--check-object
              repo (ngit-hex (nth 2 entry)) (ngit-mode-type (car entry)) seen))))
        ('tag
         (let* ((parsed (ngit-parse-commit (cdr obj)))
                (target (ngit-header parsed "object"))
                (target-type (ngit-header parsed "type")))
           (when (and target target-type)
             (ngit-unpack-objects--check-object repo target target-type seen))))))))

(defun ngit-unpack-objects--report-inflate (max-input)
  (ngit-native-write-stderr
   (format "error: inflate: data stream error (%s)\n" ngit-native--last-inflate-message))
  (when (and max-input (> ngit-native--last-inflate-end max-input))
    (ngit--die "fatal: pack exceeds maximum allowed size"))
  (ngit-native-write-stderr "error: inflate returned -3\n"))

(defun ngit-cmd-unpack-objects (repo args)
  "Read a pack from stdin and write its objects as loose objects."
  (let ((dry-run nil) (quiet nil) (recover nil) (strict nil)
        (max-input nil) files recovered)
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help"))
          (ngit-native-write-stderr (ngit-unpack-objects--usage))
          (ngit--die-with 129 ""))
         ((or (string= arg "-n") (string= arg "--dry-run")) (setq dry-run t))
         ((string= arg "-q") (setq quiet t))
         ((string= arg "-r") (setq recover t))
         ((let ((option (ngit-unpack-objects--long-name arg)))
            (when (and option (string= (car option) "--strict")
                       (null (cdr option)))
              (setq strict t)))
          nil)
         ((let ((option (ngit-unpack-objects--long-name arg)))
            (when (and option (string= (car option) "--strict") (cdr option))
              (ngit--die "fatal: Missing '=': '%s'" (cdr option))))
          nil)
         ((let ((option (ngit-unpack-objects--long-name arg)))
            (when (and option (string= (car option) "--max-input-size"))
              (let ((value (cdr option)))
                (unless value
                  (ngit-native-write-stderr (ngit-unpack-objects--usage))
                  (ngit--die-with 129 ""))
                (let ((number (string-to-number value)))
                  (setq max-input (and (/= number 0) number)))
                t)))
          nil)
         ((string= arg "--") (setq files (append files args) args nil))
         ((string-prefix-p "-" arg)
          (ngit-native-write-stderr (ngit-unpack-objects--usage))
          (ngit--die-with 129 ""))
         (t (push arg files)))))
    (when files (ngit--die-with 129 "usage: git unpack-objects [-n] [-q] [-r] [--strict]"))
    (let* ((tmp (make-temp-file "ngit-unpack-"))
           (fd (ngit-pack--open-output tmp))
           (ngit-pack--hash-stream nil))
      (unwind-protect
          (progn
            (ngit-pack--copy-stdin-raw fd)
            (ngit-native-fd-close fd)
            (setq fd nil)
            (when (equal max-input 0) (setq max-input nil))
            (let* ((ngit-native--last-inflate-message nil)
                   (ngit-pack--thin-bases nil)
                   (result
                    (condition-case failure
                        (ngit-pack--scan
                         tmp nil repo
                         (lambda (type data)
                           (when (or (not strict) (eq type 'blob))
                             (ngit-write-object repo (symbol-name type)
                                                (string-as-unibyte data) dry-run)))
                         max-input
                         (and recover
                              (lambda (message data-at)
                                (when (and (string-match-p "inflate of .* failed (zlib -3)" message)
                                           ngit-native--last-inflate-message
                                           (> ngit-native--last-inflate-end data-at))
                                  (ngit-unpack-objects--report-inflate max-input)
                                  (setq recovered t)))))
                      (args-out-of-range (ngit--die "fatal: early EOF"))
                      (error
                       (let ((message (error-message-string failure)))
                         (cond
                          ((string-match-p "inflate of .* failed (zlib -3)" message)
                           (unless ngit-native--last-inflate-message
                             (ngit--die "fatal: early EOF"))
                           (ngit-unpack-objects--report-inflate max-input)
                           (ngit--die-with 1 ""))
                          ((string-match-p "inflate of .* failed (zlib -5)" message)
                           (if ngit-native--last-inflate-at-eof
                               (ngit--die "fatal: early EOF")
                             (ngit--die-with 1 "error: inflate returned -5")))
                          (t (signal (car failure) (cdr failure))))))))
                   (end (car result))
                   (records (cdr result)))
              (when strict
                (dolist (record records)
                  (let ((type (aref record 6)))
                    (unless (eq type 'blob)
                      (ngit-write-object repo (symbol-name type)
                                         (string-as-unibyte (aref record 7)) dry-run)))))
              (when strict
                (let ((seen (make-hash-table :test 'equal)))
                  (dolist (record records)
                    (ngit-unpack-objects--check-object
                     repo (ngit-hex (aref record 8)) (symbol-name (aref record 6)) seen))))
              (let ((expected (ngit-native-read-bytes tmp end ngit-hash-raw)))
                (when (< (length expected) ngit-hash-raw)
                  (ngit--die "fatal: early EOF"))
                (when (and max-input (> (+ end ngit-hash-raw) max-input))
                  (ngit--die "fatal: pack exceeds maximum allowed size"))
                (unless (equal expected
                               (if (equal ngit-hash-name "sha1")
                                   (ngit-pack--sha1-file tmp end)
                                 (ngit-pack--hash-bytes
                                  ngit-hash-name (ngit-native-read-bytes tmp 0 end))))
                  (ngit--die "fatal: final %s did not match" ngit-hash-name))
                (let* ((trailer-end (+ end ngit-hash-raw))
                       (buffer-end (* 4096 (1+ (/ (1- end) 4096))))
                       (buffer-end (if (> trailer-end buffer-end)
                                       (+ end 4096)
                                     buffer-end))
                       (suffix-end (min buffer-end (ngit-native-file-size tmp))))
                  (when (> suffix-end trailer-end)
                    (ngit--emit (ngit-native-read-bytes
                                 tmp trailer-end (- suffix-end trailer-end)))))))
            (ignore quiet)
            (if recovered 1 0))
        (when fd (ngit-native-fd-close fd))
        (when (file-exists-p tmp) (ngit-delete-file tmp))))))

(provide 'ngit-unpack-objects)
;;; ngit-unpack-objects.el ends here
