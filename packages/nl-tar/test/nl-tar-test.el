;;; nl-tar-test.el --- Tests of nl-tar -*- lexical-binding: t; -*-
(require 'ert)
(require 'nl-tar)

(defun nl-tar-test--archive (&rest members)
  "The bytes of an archive of MEMBERS, each (PATH MODE ID DATA)."
  (let ((out nil))
    (nl-tar-write (lambda (bytes) (push bytes out)) 0 nil #o022
                  (lambda (add) (dolist (member members) (apply add member))))
    (apply #'concat (nreverse out))))

(ert-deftest nl-tar-test-member ()
  (let ((tar (nl-tar-test--archive '("dir/a" #o100644 "1" "hello\n"))))
    (should (= (length tar) 10240))
    (should (equal (substring tar 0 6) "dir/a\0"))
    (should (equal (substring tar 100 107) "0000644"))
    (should (equal (substring tar 257 262) "ustar"))
    (should (equal (substring tar 512 518) "hello\n"))))

(ert-deftest nl-tar-test-checksum ()
  (let* ((tar (nl-tar-test--archive '("a" #o100755 "1" "x"))) (sum (* 8 32)))
    (dotimes (i 512) (unless (<= 148 i 155) (setq sum (+ sum (aref tar i)))))
    (should (= sum (string-to-number (substring tar 148 155) 8)))))

(ert-deftest nl-tar-test-long-path ()
  (let ((path (make-string 150 ?p)))
    (should (string-match-p (concat " path=" path "\n")
                            (nl-tar-test--archive (list path #o100644 "id" "x"))))))

(provide 'nl-tar-test)
