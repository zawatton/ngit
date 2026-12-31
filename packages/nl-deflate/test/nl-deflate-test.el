;;; nl-deflate-test.el --- Tests of nl-deflate  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-deflate)

(defconst nl-deflate-test--texts
  (list "" "a" (make-string 5000 ?x) (unibyte-string 0 255 128 10 13)
        (apply #'concat (make-list 300 "The quick brown fox. ")))
  "Data to compress.")

(ert-deftest nl-deflate-test-round-trip ()
  (if (not (nl-deflate-available-p))
      (should-error (nl-deflate-compress "a") :type 'nl-deflate-error)
    (dolist (text nl-deflate-test--texts)
      (dolist (format '(zlib gzip raw))
        (dolist (level '(0 1 6 9))
          (should (equal (nl-deflate-decompress (nl-deflate-compress text format level) format)
                         text)))))))

(ert-deftest nl-deflate-test-checksums ()
  (when (nl-deflate-available-p)
    (should (= (nl-deflate-crc32 "123456789") #xcbf43926))
    (should (= (nl-deflate-crc32 "56789" (nl-deflate-crc32 "1234")) #xcbf43926))
    (should (= (nl-deflate-adler32 "Wikipedia") #x11e60398))))

(ert-deftest nl-deflate-test-damage ()
  (when (nl-deflate-available-p)
    (let ((gz (nl-deflate-compress "some text" 'gzip)))
      (aset gz (- (length gz) 5) (logxor 1 (aref gz (- (length gz) 5))))
      (should-error (nl-deflate-decompress gz 'gzip) :type 'nl-deflate-error))
    (should-error (nl-deflate-decompress "" 'gzip) :type 'nl-deflate-error)
    (should-error (nl-deflate-decompress "no" 'zlib) :type 'nl-deflate-error)
    (should-error (nl-deflate-decompress (concat (nl-deflate-compress "a") "b"))
                  :type 'nl-deflate-error)
    (should-error (nl-deflate-decompress (nl-deflate-compress (make-string 5000 ?x)) nil 4999)
                  :type 'nl-deflate-error)
    (should-error (nl-deflate-compress "\u3042") :type 'wrong-type-argument)))

(provide 'nl-deflate-test)
;;; nl-deflate-test.el ends here
