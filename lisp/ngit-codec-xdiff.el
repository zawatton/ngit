;;; ngit-codec-xdiff.el --- native line diff -*- lexical-binding: t; -*-

;; Caller of the kernel in ngit-codec-xdiff-source.el.  Every entry returns
;; nil when the kernel is not usable, and the caller then takes its Lisp
;; path.  A diff never builds the kernel: it is used only when
;; tools/build-native-codecs.sh or the bundle already provides it.
;; NGIT_XDIFF_KERNEL=0 turns it off.

;;; Code:

(require 'ngit-native)
(require 'ngit-codec-cache)

(defvar ngit-xdiff-algorithm)

(declare-function nl-ffi-memory-allocate "ext:nelisp")
(declare-function nl-ffi-memory-address "ext:nelisp")
(declare-function nl-ffi-memory-release "ext:nelisp")
(declare-function ptr-call "ext:nelisp")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")

(defconst ngit-codec-xdiff--max-bytes (* 64 1024 1024)
  "Largest pair of files, together, given to the kernel.")
(defconst ngit-codec-xdiff--max-records (* 1024 1024)
  "Largest number of records, together, given to the kernel.")

(defvar ngit-codec-xdiff--disable nil
  "Non-nil makes every caller take its Lisp path.")

(defun ngit-codec-xdiff--addresses ()
  "Return (LINES . RUN), or nil when the kernel is not to be used."
  (and (not ngit-codec-xdiff--disable)
       (not (equal (getenv "NGIT_XDIFF_KERNEL") "0"))
       (let ((lines (ngit-codec-cache-ready-address
                     'ngitXdiffLines 'ngit-codec-xdiff-source))
             (run (ngit-codec-cache-ready-address
                   'ngitXdiffRun 'ngit-codec-xdiff-source)))
         (and lines run (cons lines run)))))

(defun ngit-codec-xdiff--prepare (old new)
  "Run the kernel over unibyte OLD and NEW.
Return [OWNER WORK N1 N2], to be released with `nl-ffi-memory-release' of
OWNER, or nil when the kernel cannot be used for these files."
  (let ((la (length old)) (lb (length new)) kernel)
    (and (<= (+ la lb) ngit-codec-xdiff--max-bytes)
         (= la (string-bytes old))
         (= lb (string-bytes new))
         (setq kernel (ngit-codec-xdiff--addresses))
         (condition-case nil
             (let ((input (nl-ffi-memory-allocate (max 1 (+ la lb))))
                   (owner nil) (result nil))
               (unwind-protect
                   (let* ((a (nl-ffi-memory-address input))
                          (b (+ a la))
                          n1 n2)
                     (ptr-write-bytes a old)
                     (ptr-write-bytes b new)
                     (setq n1 (ptr-call (car kernel) a la 0 0 0 0)
                           n2 (ptr-call (car kernel) b lb 0 0 0 0))
                     (when (<= (+ n1 n2) ngit-codec-xdiff--max-records)
                       (let ((size (+ 1024 (* 128 (+ n1 n2)))))
                         (setq owner (nl-ffi-memory-allocate size))
                         (let ((work (nl-ffi-memory-address owner)))
                           (ptr-write-u64 work 0 n1)
                           (ptr-write-u64 work 8 n2)
                           (ptr-write-u64 work 16
                                          (if (eq ngit-xdiff-algorithm 'minimal) 1 0))
                           (when (= 0 (ptr-call (cdr kernel) a la b lb work size))
                             (setq result (vector owner work n1 n2)))))))
                 (nl-ffi-memory-release input)
                 (when (and owner (not result))
                   (nl-ffi-memory-release owner)))
               result)
           (error nil)))))

(defun ngit-codec-xdiff-changed-lines (old new)
  "Return (ADDED . DELETED) for OLD and NEW with plain options, or nil."
  (let ((run (ngit-codec-xdiff--prepare old new)))
    (when run
      (unwind-protect
          (cons (ptr-read-u64 (aref run 1) 24) (ptr-read-u64 (aref run 1) 32))
        (nl-ffi-memory-release (aref run 0))))))

(provide 'ngit-codec-xdiff)
;;; ngit-codec-xdiff.el ends here
