;;; ngit-pack-redundant.el --- identify packs covered by other packs -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-pack)
(require 'seq)

(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit-native-write-stderr "ngit-native" (text))

(defconst ngit-pack-redundant--usage
  (concat "usage: git pack-redundant [--verbose] [--alt-odb] (--all | <pack-filename>...)\n"))

(defconst ngit-pack-redundant--warning
  (concat "'git pack-redundant' is nominated for removal.\n"
          "If you still use this command, please add an extra\n"
          "option, '--i-still-use-this', on the command line\n"
          "and let us know you still use it by sending an e-mail\n"
          "to <git@vger.kernel.org>.  Thanks.\n"
          "fatal: refusing to run without --i-still-use-this\n"))

(defun ngit-pack-redundant--pack (path)
  "Return [PATH INDEX OBJECTS SIZE] for pack PATH."
  (let* ((path (expand-file-name path))
         (_ (unless (file-exists-p path)
              (ngit--die "fatal: Bad pack filename: %s"
                        (if (string-suffix-p ".pack" path)
                            (substring (file-name-nondirectory path) 0 -5)
                          path))))
         (records (ngit-pack--scan path))
         (objects (make-hash-table :test 'equal)))
    (dolist (record records) (puthash (ngit-hex (aref record 8)) t objects))
    (let ((index (concat (substring path 0 -5) ".idx")))
      (vector path index objects
              (or (file-attribute-size (file-attributes path 'integer)) 0)
              (if (file-exists-p index)
                  (or (file-attribute-size (file-attributes index 'integer)) 0) 0)))))

(defun ngit-pack-redundant--relative (path)
  (file-relative-name path default-directory))

(defun ngit-pack-redundant--select (packs &optional alternate-objects)
  "Return a smallest bytewise cover of the objects in PACKS."
  (let ((objects (make-hash-table :test 'equal)) (next-bit 0) (target 0)
        (ordered (sort (copy-sequence packs)
                       (lambda (a b) (string< (aref a 0) (aref b 0)))))
        bitmaps)
    (dolist (pack ordered)
      (maphash
       (lambda (oid _)
         (unless (and alternate-objects (gethash oid alternate-objects))
           (unless (gethash oid objects)
             (puthash oid (ash 1 next-bit) objects)
             (setq next-bit (1+ next-bit)))))
       (aref pack 2)))
    (dolist (pack ordered)
      (let ((mask 0))
        (maphash (lambda (oid _)
                   (setq mask (logior mask (or (gethash oid objects) 0))))
                 (aref pack 2))
        (push (cons pack mask) bitmaps)
        (setq target (logior target mask))))
    (setq bitmaps (nreverse bitmaps))
    (if (<= (length ordered) 16)
        (let ((states (make-hash-table :test 'eql)))
          (puthash 0 (cons 0 nil) states)
          (dolist (item bitmaps)
            (let ((pack (car item)) (mask (cdr item))
                  (next (make-hash-table :test 'eql)))
              (maphash (lambda (covered state)
                         (let ((old (gethash covered next)))
                           (when (or (null old) (< (car state) (car old)))
                             (puthash covered state next)))
                         (let* ((combined (logior covered mask))
                                (cost (+ (car state) (aref pack 3) (aref pack 4)))
                                (old (gethash combined next)))
                           (when (or (null old) (< cost (car old)))
                             (puthash combined (cons cost (append (cdr state) (list pack)))
                                      next))))
                       states)
              (setq states next)))
          (cdr (gethash target states)))
      ;; A large pack directory uses a coverage-first approximation to keep
      ;; command time bounded while still preferring small packs on ties.
      (let ((uncovered (make-hash-table :test 'equal)) selected)
        (maphash (lambda (oid bit) (ignore bit) (puthash oid t uncovered)) objects)
        (while (> (hash-table-count uncovered) 0)
          (let (best best-count)
            (dolist (pack ordered)
              (unless (memq pack selected)
                (let ((n 0))
                  (maphash (lambda (oid _)
                             (when (gethash oid uncovered) (setq n (1+ n))))
                           (aref pack 2))
                  (when (and (> n 0)
                             (or (null best) (> n best-count)
                                 (and (= n best-count)
                                      (< (+ (aref pack 3) (aref pack 4))
                                         (+ (aref best 3) (aref best 4)))))
                    (setq best pack best-count n)))))
            (when best
              (push best selected)
              (maphash (lambda (oid _) (remhash oid uncovered)) (aref best 2)))))
        (nreverse selected))))))

(defun ngit-pack-redundant--verbose (packs selected redundant &optional altpacks altobjects)
  "Emit Git's verbose summary for PACKS, SELECTED and REDUNDANT."
  (let ((unique (make-hash-table :test 'equal)) (duplicate 0) (bytes 0))
    (dolist (pack selected)
      (maphash (lambda (oid _)
                 (unless (and altobjects (gethash oid altobjects))
                   (if (gethash oid unique)
                       (setq duplicate (1+ duplicate))
                     (puthash oid t unique))))
               (aref pack 2)))
    (dolist (pack redundant) (setq bytes (+ bytes (aref pack 3))))
    (ngit-native-write-stderr
     (concat (format "There are %d packs available in alt-odbs.\n" (length altpacks))
             "The smallest (bytewise) set of packs is:\n"
             (mapconcat (lambda (pack)
                          (format "\t%s\n"
                                  (ngit-pack-redundant--relative (aref pack 0))))
                        selected "")
             (format "containing %d duplicate objects with a total size of %dkb.\n"
                     duplicate
                     (/ (apply #'+
                               (mapcar (lambda (p) (+ (aref p 3) (aref p 4)))
                                       selected))
                        1024))
             (format "A total of %d unique objects were considered.\n"
                     (hash-table-count unique))
             "Redundant packs (with indexes):\n"
             (format "%dMB of redundant packs in total.\n" (/ bytes (* 1024 1024)))))))

(defun ngit-cmd-pack-redundant (repo args)
  "Print redundant pack filenames from ARGS."
  (let ((verbose nil) (alt-odb nil) (all nil) (consent nil) files)
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help"))
          (ngit-native-write-stderr ngit-pack-redundant--usage)
          (ngit--die-with 129 ""))
         ((string= arg "--i-still-use-this") (setq consent t))
         ((string= arg "--verbose") (setq verbose t))
         ((string= arg "--alt-odb") (setq alt-odb t))
         ((string= arg "--all") (setq all t))
         ((string= arg "--")
          (while args (push (pop args) files)))
         ((and (string-prefix-p "-" arg) (not (string= arg "-")))
          (ngit-native-write-stderr ngit-pack-redundant--usage)
          (ngit--die-with 129 ""))
         (t (push arg files)))))
    (unless consent (ngit-native-write-stderr ngit-pack-redundant--warning)
                    (ngit--die-with 128 ""))
    (setq files (nreverse files))
    (when (ngit-config-bool repo "core.multiPackIndex" t)
      (ngit--midx-table repo))
    (let* ((packdir (expand-file-name "objects/pack" (ngit-repo-commondir repo)))
           (paths (if all
                      (directory-files packdir t "\\.pack\\'")
                    (mapcar (lambda (file)
                              (let ((name (if (string-suffix-p ".pack" file)
                                              file (concat file ".pack"))))
                                (if (or (file-name-absolute-p name)
                                        (file-exists-p name))
                                    name
                                  (expand-file-name (file-name-nondirectory name)
                                                    packdir))))
                            files))))
      (unless paths (ngit--die "fatal: Zero packs found!"))
      (let* ((packs (mapcar #'ngit-pack-redundant--pack paths))
             (altpaths (and alt-odb
                            (apply #'append
                                   (mapcar (lambda (objects)
                                             (let ((dir (expand-file-name "pack" objects)))
                                               (when (file-directory-p dir)
                                                 (directory-files dir t "\\.pack\\'"))))
                                           (ngit--alternate-paths (ngit--objects-dir repo))))))
             (altpacks (mapcar #'ngit-pack-redundant--pack altpaths))
             (altobjects (make-hash-table :test 'equal))
             (_ (dolist (pack altpacks)
                  (maphash (lambda (oid _) (puthash oid t altobjects)) (aref pack 2))))
             (selected (ngit-pack-redundant--select packs (and alt-odb altobjects)))
             (redundant (seq-remove (lambda (pack) (memq pack selected)) packs)))
        (dolist (pack redundant)
          (let ((index (aref pack 1)) (path (aref pack 0)))
            (when (file-exists-p index)
              (ngit--emit (ngit-pack-redundant--relative index) "\n"))
            (ngit--emit (ngit-pack-redundant--relative path) "\n")))
        (when verbose
          (ngit-pack-redundant--verbose packs selected redundant altpacks
                                       (and alt-odb altobjects))))
      (ignore alt-odb))
    0))

(provide 'ngit-pack-redundant)
;;; ngit-pack-redundant.el ends here
