;;; ngit-unpack-objects.el --- unpack pack streams into loose objects -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-pack)
(require 'ngit-write)
(require 'seq)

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

(defun ngit-cmd-unpack-objects (repo args)
  "Read a pack from stdin and write its objects as loose objects."
  (let ((dry-run nil) (quiet nil) (recover nil) (strict nil)
        (max-input nil) files)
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
           (repair nil)
           (fd (ngit-pack--open-output tmp))
           (ngit-pack--hash-stream nil))
      (unwind-protect
          (progn
            (ngit-pack--copy-stdin-raw fd)
            (ngit-native-fd-close fd)
            (setq fd nil)
            (let ((size (ngit-native-file-size tmp)))
              (when (and max-input (> size max-input))
                (ngit--die "fatal: pack exceeds maximum allowed size")))
            (let* ((width ngit-hash-raw)
                   (end (- (ngit-native-file-size tmp) width))
                   (expected (and (>= end 0) (ngit-native-read-bytes tmp end width)))
                   (actual (and expected
                                (if (equal ngit-hash-name "sha1")
                                    (ngit-pack--sha1-file tmp end)
                                  (ngit-pack--hash-bytes
                                   ngit-hash-name (ngit-native-read-bytes tmp 0 end)))))
                   (bad-checksum (or (null expected) (not (string= expected actual))))
                   (scan-path tmp))
              (when bad-checksum
                (setq repair (make-temp-file "ngit-unpack-repair-"))
                (let ((repair-fd (ngit-pack--open-output repair)))
                  (unwind-protect
                      (progn
                        (ngit-pack--copy-range tmp repair-fd 0 end)
                        (ngit-pack--write-bytes repair-fd actual))
                    (ngit-native-fd-close repair-fd)))
                (setq scan-path repair))
              (let ((records
                     (condition-case failure
                         (ngit-pack--scan scan-path)
                       (error
                        (let ((message (error-message-string failure)))
                          (cond
                           ((string-match-p "inflate of .* failed (zlib -5)" message)
                            (ngit--die-with 1 "error: inflate returned -5"))
                           ((and (string-match-p "inflate of .* failed (zlib -3)" message)
                                 ngit-native--last-inflate-message)
                            (if (and bad-checksum
                                     (or dry-run
                                         (string-match-p
                                          "\\(invalid distance too far back\\|invalid bit length repeat\\)"
                                          ngit-native--last-inflate-message)))
                                (ngit--die "fatal: early EOF")
                              (ngit-native-write-stderr
                               (format "error: inflate: data stream error (%s)\nerror: inflate returned -3\n"
                                       ngit-native--last-inflate-message))
                              (if (and bad-checksum recover)
                                  (ngit--die "fatal: final %s did not match" ngit-hash-name)
                                (ngit--die-with 1 ""))))
                           ((or (string-match-p "inflate of .* failed" message)
                                  (string-match-p "pack is not a version 2 pack file" message))
                            (ngit--die "fatal: early EOF"))
                           (t (signal (car failure) (cdr failure)))))))))
              (dolist (record records)
                (ngit-write-object repo (symbol-name (aref record 6))
                                   (string-as-unibyte (aref record 7)) dry-run))
              (when strict
                (let ((seen (make-hash-table :test 'equal)))
                  (dolist (record records)
                    (ngit-unpack-objects--check-object
                     repo (ngit-hex (aref record 8)) (symbol-name (aref record 6)) seen))))
              (when bad-checksum
                (ngit--die "fatal: final %s did not match" ngit-hash-name))))
            (ignore quiet recover)
            0)
        (when fd (ngit-native-fd-close fd))
        (when (file-exists-p tmp) (ngit-delete-file tmp))
        (when (and repair (file-exists-p repair)) (ngit-delete-file repair))))))

(provide 'ngit-unpack-objects)
;;; ngit-unpack-objects.el ends here
