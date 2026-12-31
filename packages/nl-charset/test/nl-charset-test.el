;;; nl-charset-test.el --- Tests of nl-charset -*- lexical-binding: t; -*-
(require 'ert)
(require 'nl-charset)

(ert-deftest nl-charset-test-japanese ()
  (let ((want (encode-coding-string (string #x65e5 #x672c) 'utf-8 t)))
    (should (equal (nl-charset-to-utf8 (unibyte-string #x93 #xfa #x96 #x7b) "Shift_JIS") want))
    (should (equal (nl-charset-to-utf8 (unibyte-string #xc6 #xfc #xcb #xdc) "euc-jp") want))
    (should (equal (nl-charset-to-utf8 "\e$BF|K\\\e(B" "ISO-2022-JP") want))))

(ert-deftest nl-charset-test-other ()
  (should (equal (nl-charset-to-utf8 (unibyte-string 233) "latin-1") (unibyte-string 195 169)))
  (should (equal (nl-charset-to-utf8 (unibyte-string #xd6 #xd0) "GB18030")
                 (encode-coding-string (string #x4e2d) 'utf-8 t))))

(ert-deftest nl-charset-test-refuses ()
  (should-not (nl-charset-to-utf8 "abc" "no-such-charset"))
  (should-not (nl-charset-to-utf8 (unibyte-string #x93) "Shift_JIS")))

(provide 'nl-charset-test)
