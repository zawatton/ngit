;;; nl-xdiff-test.el --- Tests of nl-xdiff  -*- lexical-binding: t; -*-

;; The expected hunks are those of `git diff --no-index' of git 2.47.

(require 'ert)
(require 'nl-xdiff)

(defconst nl-xdiff-test--old "f() {\n  y\n  x\n}\n")
(defconst nl-xdiff-test--new "f() {\nf() {\n  y\n}\n\n  x\n  y\n")

(defmacro nl-xdiff-test--both (&rest body)
  "Run BODY with the machine code, when there is any, and in Lisp."
  `(dolist (disable (if (nl-xdiff-native-p) '(nil t) '(t)))
     (let ((nl-xdiff-disable-native disable))
       ,@body)))

(ert-deftest nl-xdiff-test-unified ()
  (nl-xdiff-test--both
   (should (equal (nl-xdiff-unified nl-xdiff-test--old nl-xdiff-test--new)
                  "@@ -1,4 +1,7 @@\n+f() {\n f() {\n   y\n-  x\n }\n+\n+  x\n+  y\n"))
   (should (equal (nl-xdiff-unified nl-xdiff-test--old nl-xdiff-test--new 3
                                    '(:no-indent-heuristic t))
                  "@@ -1,4 +1,7 @@\n f() {\n+f() {\n   y\n-  x\n }\n+\n+  x\n+  y\n"))
   (should (equal (nl-xdiff-unified "x\ny\0z\nold\nlast" "x\ny\0z\nnew\nlast\nmore")
                  (concat "@@ -1,4 +1,5 @@\n x\n y\0z\n-old\n-last\n"
                          "\\ No newline at end of file\n+new\n+last\n+more\n"
                          "\\ No newline at end of file\n")))
   (should (equal (nl-xdiff-unified "int f()\n{\n  a\n  b\n  c\n  d\n}\n"
                                    "int f()\n{\n  a\n  b\n  c\n  e\n}\n" 1)
                  "@@ -5,3 +5,3 @@ int f()\n   c\n-  d\n+  e\n }\n"))
   (should (equal (nl-xdiff-unified "a\n\200\n" "a\n\377\r\n" 0)
                  "@@ -2 +2 @@ a\n-\200\n+\377\r\n"))
   (should (equal (nl-xdiff-unified "" "a\nb") "@@ -0,0 +1,2 @@\n+a\n+b\n\\ No newline at end of file\n"))
   (should (equal (nl-xdiff-unified "a\n" "") "@@ -1 +0,0 @@\n-a\n"))
   (should (equal (nl-xdiff-unified "a\n" "a\n") ""))
   (should (equal (nl-xdiff-unified "" "") ""))))

;; git keeps 80 bytes of a function name.
(ert-deftest nl-xdiff-test-long-function-name ()
  (let ((old (concat (make-string 100 ?f) "\n 1\n 2\n 3\n a\n")))
    (nl-xdiff-test--both
     (should (equal (nl-xdiff-unified old (concat old " b\n") 1)
                    (concat "@@ -5 +5,2 @@ " (make-string 80 ?f) "\n  a\n+ b\n"))))))

(ert-deftest nl-xdiff-test-changes-and-stat ()
  (nl-xdiff-test--both
   (should (equal (nl-xdiff-changes nl-xdiff-test--old nl-xdiff-test--new)
                  '((0 0 0 1) (2 1 3 0) (4 0 4 3))))
   (should (equal (nl-xdiff-stat nl-xdiff-test--old nl-xdiff-test--new) '(4 . 1)))
   (should (equal (nl-xdiff-changes "" "a\nb\n") '((0 0 0 2))))
   (should (equal (nl-xdiff-changes "a\nb" "") '((0 2 0 0))))
   (should (equal (nl-xdiff-stat "a\nb" "") '(0 . 2)))
   (should-not (nl-xdiff-changes "a" "a"))
   (should (equal (nl-xdiff-stat "a" "a") '(0 . 0)))
   (should (equal (nl-xdiff-stat "a\n" "a") '(1 . 1)))))

(ert-deftest nl-xdiff-test-large ()
  ;; Enough lines and changes for the cost heuristics of the search.
  (let* ((lines (lambda (seed)
                  (let ((x seed) (out nil))
                    (dotimes (_ 3000)
                      (setq x (% (+ (* x 1103515245) 12345) 2147483648))
                      (push (format "%d\n" (% (/ x 65536) 40)) out))
                    (apply #'concat out))))
         (old (funcall lines 1))
         (new (funcall lines 2))
         (results nil))
    (nl-xdiff-test--both
     (dolist (options '(nil (:minimal t)))
       (let ((stat (nl-xdiff-stat old new options))
             (changes (nl-xdiff-changes old new options)))
         (should (= (car stat) (apply #'+ (mapcar (lambda (c) (nth 3 c)) changes))))
         (should (= (cdr stat) (apply #'+ (mapcar (lambda (c) (nth 1 c)) changes)))))
       (push (cons options (nl-xdiff-unified old new 3 options)) results)))
    ;; Machine code and Lisp agree.
    (dolist (r results)
      (should (equal (cdr r) (cdr (assoc (car r) results)))))))

(ert-deftest nl-xdiff-test-errors ()
  (dolist (bad (list "\u3042" nil 1))
    (should-error (nl-xdiff-unified bad "a") :type 'nl-xdiff-error)
    (should-error (nl-xdiff-changes "a" bad) :type 'nl-xdiff-error)
    (should-error (nl-xdiff-stat bad bad) :type 'nl-xdiff-error))
  (should-error (nl-xdiff-unified "a" "b" -1) :type 'nl-xdiff-error))

(provide 'nl-xdiff-test)
;;; nl-xdiff-test.el ends here
