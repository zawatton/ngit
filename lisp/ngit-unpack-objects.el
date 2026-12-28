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
              (let ((records (ngit-pack--scan scan-path)))
              (dolist (record records)
                (ngit-write-object repo (symbol-name (aref record 6))
                                   (string-as-unibyte (aref record 7)) dry-run))
              (when bad-checksum
                (ngit--die "fatal: final %s did not match" ngit-hash-name))))
            (ignore quiet recover strict)
            0)
        (when fd (ngit-native-fd-close fd))
        (when (file-exists-p tmp) (ngit-delete-file tmp))
        (when (and repair (file-exists-p repair)) (ngit-delete-file repair))))))

(provide 'ngit-unpack-objects)
;;; ngit-unpack-objects.el ends here
