;;; nl-ere-test.el --- Tests of nl-ere -*- lexical-binding: t; -*-
(require 'ert)
(require 'nl-ere)

(defun nl-ere-test--match (pattern string &optional ere icase)
  "The part of STRING that PATTERN matches, or nil."
  (when (nl-ere-search (nl-ere-compile pattern ere icase) string)
    (substring string (match-beginning 0) (match-end 0))))

(ert-deftest nl-ere-test-longest ()
  (should (equal (nl-ere-test--match "a|ab|abc" "xabcd" t) "abc"))
  (should (equal (nl-ere-test--match "(a|ab)(c|bcd)" "abcd" t) "abcd")))

(ert-deftest nl-ere-test-basic-and-extended ()
  (should (equal (nl-ere-test--match "a+" "aa+" nil) "a+"))
  (should (equal (nl-ere-test--match "a+" "aa+" t) "aa"))
  (should (equal (nl-ere-test--match "[[:digit:]]{2,3}" "a12345" t) "123"))
  (should (equal (nl-ere-test--match "\\(ab\\)\\1" "xababab" nil) "abab")))

(ert-deftest nl-ere-test-case ()
  (should-not (nl-ere-test--match "abc" "ABC" t))
  (should (equal (nl-ere-test--match "abc" "xABC" t t) "ABC")))

(ert-deftest nl-ere-test-nested-repetition-ends ()
  (should-not (nl-ere-test--match "(a*)*b" (make-string 100 ?a) t)))

(ert-deftest nl-ere-test-errors ()
  (dolist (pattern '("(" "[a" "a{2,1}"))
    (should-error (nl-ere-compile pattern t) :type 'nl-ere-error)))

(provide 'nl-ere-test)
