;;; ngit-clone-local.el --- local clone object transfer -*- lexical-binding: t; -*-

(require 'ngit-pack-server)
(require 'ngit-pack)
(require 'ngit-transport-process)

(declare-function ptr-read-u64 nil (address offset))
(declare-function syscall-direct nil (number a b c d e f))

(defun ngit-clone-local--link (source destination)
  (let* ((paths (ngit-transport--cstring-vector (list source destination)))
         (address (cdr paths)))
    (unwind-protect
        (syscall-direct 86 (ptr-read-u64 address 0) (ptr-read-u64 address 8) 0 0 0 0)
      (nl-ffi-memory-release (car paths)))))

(defun ngit-clone-local--copy (source destination no-hardlinks info)
  "Link or copy the object file SOURCE, whose attributes are INFO."
  (unless (and info (null (car info)))
    (ngit--die "fatal: invalid object file '%s'" source))
  (if (and (not no-hardlinks) (= (ngit-clone-local--link source destination) 0))
      (let ((linked (file-attributes destination 'integer)))
        (unless (and linked (null (car linked))
                     (equal (nthcdr 10 linked) (nthcdr 10 info)))
          (ngit--die "fatal: object changed while linking '%s'" source)))
    (let ((fd (ngit-native-fd-open
               destination (logior ngit-pack--o-wronly ngit-pack--o-creat
                                   ngit-pack--o-cloexec #o200)
               (ngit-native-creation-mode #o666))))
      (when (< fd 0) (ngit--die "fatal: cannot copy object file '%s' (errno %d)" source (- fd)))
      (unwind-protect
          (ngit-pack--copy-range source fd 0 (nth 7 info))
        (ngit-native-fd-close fd)
        (ngit-native-close source)))))

(defun ngit-clone-local--copy-directory (source destination no-hardlinks &optional prefix)
  (ngit-create-directory destination t)
  ;; The names are plain, so joining them needs no `expand-file-name', and
  ;; one lstat per entry gives its type and identity.
  (let ((from-dir (file-name-as-directory (expand-file-name source)))
        (to-dir (file-name-as-directory (expand-file-name destination))))
    (dolist (name (directory-files source nil nil t))
      (unless (member name '("." ".."))
        (let* ((from (concat from-dir name))
               (info (file-attributes from 'integer))
               (relative (concat prefix name)))
          (cond
           ((stringp (car info))
            (ngit--die "fatal: symlink '%s' exists, refusing to clone with --local" relative))
           ((eq (car info) t)
            (ngit-clone-local--copy-directory from (concat to-dir name) no-hardlinks
                                              (concat relative "/")))
           ((not (equal relative "info/alternates"))
            (ngit-clone-local--copy from (concat to-dir name) no-hardlinks info))))))))

(defun ngit-clone-local--add-alternates (repo paths)
  (when paths
    (let ((file (expand-file-name "info/alternates" (ngit--objects-dir repo)))
          lock)
      (ngit-create-directory (file-name-directory file) t)
      (setq lock (ngit-lock file))
      (unwind-protect
          (let ((data (if (file-exists-p file) (ngit--read-file file) "")))
            (dolist (path paths)
              (when (string-match-p "[\r\n]" path)
                (ngit--die "fatal: alternate path contains a line break: '%s'" path))
              (let ((bytes (encode-coding-string
                            path (or (bound-and-true-p file-name-coding-system) 'utf-8))))
                (unless (member bytes (split-string data "\n" t))
                  (unless (or (string-empty-p data) (string-suffix-p "\n" data))
                    (setq data (concat data "\n")))
                  (setq data (concat data bytes "\n")))))
            (ngit-commit-lock lock data)
            (setq lock nil)
            (ngit--forget-alternates repo))
        (when lock (ngit-unlock lock))))))

(defun ngit-clone-local--resolve-reference (path)
  "Return the alternate object directory for PATH or a diagnostic cons."
  (let* ((root (expand-file-name path))
         (dotgit (expand-file-name ".git" root))
         (file (cond ((file-regular-p dotgit) dotgit)
                     ((file-regular-p root) root)))
         (dir (cond (file (ngit--gitdir-from-file file (file-name-directory file)))
                    ((ngit--git-directory-p dotgit) dotgit)
                    ((ngit--git-directory-p root) root)))
         (reason
          (cond ((not (and dir (ngit--git-directory-p dir))) "is not a local repository.")
                ((file-exists-p (expand-file-name "commondir" dir))
                 "as a linked checkout is not supported yet.")
                ((file-exists-p (expand-file-name "shallow" dir)) "is shallow.")
                ((file-exists-p (expand-file-name "info/grafts" dir)) "is grafted."))))
    (if reason (cons 'error (format "reference repository '%s' %s" path reason))
      (directory-file-name (file-truename (expand-file-name "objects" dir))))))

(defun ngit-clone-local-reference (repo path &optional if-able)
  "Register PATH as an alternate for REPO, skipping invalid PATH when IF-ABLE."
  (let ((result
         (condition-case err
             (ngit-clone-local--resolve-reference path)
           (error (cons 'error (error-message-string err))))))
    (cond ((stringp result) (ngit-clone-local--add-alternates repo (list result)))
          (if-able (ngit-native-write-stderr
                    (format "info: Could not add alternate for '%s': %s\n" path (cdr result))))
          (t (ngit--die "fatal: %s" (cdr result))))))

(defun ngit-clone-local-copy (source destination no-hardlinks &optional shared)
  "Transfer SOURCE's object database to DESTINATION, borrowing it when SHARED."
  (let* ((repo (ngit-pack-server-repo source)) (objects (ngit--objects-dir repo)))
    (when (string-prefix-p (file-name-as-directory (file-truename objects))
                           (file-name-as-directory (file-truename (ngit--objects-dir destination))))
      (ngit--die "fatal: clone destination is inside the source object database"))
    (unless (file-exists-p (expand-file-name "shallow" (ngit-repo-commondir repo)))
      (if shared
          (ngit-clone-local--add-alternates
           destination (list (directory-file-name objects)))
        (when (file-symlink-p (directory-file-name objects))
          (ngit--die "fatal: '%s' is a symlink, refusing to clone with --local"
                     (directory-file-name objects)))
        (ngit-clone-local--add-alternates destination (ngit--alternate-paths objects))
        (ngit-clone-local--copy-directory objects (ngit--objects-dir destination) no-hardlinks))
      (aset destination 3 nil)
      t)))

(defun ngit-clone-local-finalize-packs (repo)
  "Set received pack permissions and write reverse indexes for REPO."
  (let ((mode (ngit-native-creation-mode #o444))
        (reverse-index (ngit-config-bool repo "pack.writereverseindex" t)))
    (dolist (pack (ngit-repo-packs repo))
      (let* ((index (aref pack 1))
             (reverse-file (concat (file-name-sans-extension index) ".rev")))
        (dolist (path (list (aref pack 0) index))
          (when (= 1 (file-attribute-link-number (file-attributes path)))
            (set-file-modes path mode)
            (ngit-repo-adjust-shared-permissions repo path)))
        (when (and reverse-index (not (file-exists-p reverse-file)))
          (let* ((count (aref pack 2))
                 (data (make-string (+ 12 ngit-hash-raw (* 4 count)) 0))
                 (size (ngit-native-file-size index))
                 ordered)
            (dotimes (pos count)
              (push (logior (ash (ngit--pack-offset pack pos) 32) pos) ordered))
            (store-substring data 0 "RIDX")
            (store-substring data 4 (ngit-pack--u32 1))
            (store-substring data 8 (ngit-pack--u32
                                     (if (= ngit-hash-raw 32) 2 1)))
            (let ((cursor 12))
              (dolist (entry (sort ordered #'<))
                (store-substring data cursor (ngit-pack--u32 (logand entry #xffffffff)))
                (setq cursor (+ cursor 4)))
              (store-substring data cursor (ngit-native-read-bytes
                                             index (- size (* 2 ngit-hash-raw))
                                             ngit-hash-raw)))
            (ngit-write-file reverse-file (concat data (ngit-native-hash data)) t nil mode)
            (ngit-repo-adjust-shared-permissions repo reverse-file)))))))

(defun ngit-clone-local--server-pack-list (packdir previous &optional existing written first-midx)
  "List indexed packs in PACKDIR for objects/info/packs.
PREVIOUS is the old contents, or nil when rebuilding the list.
During repack, EXISTING is the set of packs already known to the process
and WRITTEN lists its output packs in installation order.
FIRST-MIDX means those existing packs were just cataloged in index order."
  (let ((times (make-hash-table :test 'equal))
        (positions (make-hash-table :test 'equal))
        (existing-set (make-hash-table :test 'equal))
        (written-order (make-hash-table :test 'equal))
        names)
    (dolist (name existing) (puthash name t existing-set))
    (let ((position 0))
      (dolist (name written)
        (puthash name position written-order)
        (setq position (1+ position))))
    (dolist (index (and (file-directory-p packdir)
                        (directory-files packdir nil "\\.idx\\'" t)))
      (let* ((name (concat (substring index 0 -4) ".pack"))
             (attrs (file-attributes (expand-file-name name packdir))))
        (when attrs
          (push name names)
          (puthash name (time-convert (file-attribute-modification-time attrs)
                                      'integer)
                   times))))
    (when previous
      (let ((position 0)
            (missing nil))
        (dolist (line (split-string previous "\n" t))
          (if (string-prefix-p "P " line)
              (let ((name (substring line 2)))
                (if (gethash name times)
                    (puthash name position positions)
                  (setq missing t))
                (setq position (1+ position)))
            (ngit-native-write-stderr (format "error: unrecognized: %s\n" line))))
        (when missing (clrhash positions))))
    (sort names
          (lambda (a b)
            (let ((pa (gethash a positions)) (pb (gethash b positions))
                  (ea (gethash a existing-set)) (eb (gethash b existing-set))
                  (wa (gethash a written-order)) (wb (gethash b written-order)))
              (cond ((and pa pb) (< pa pb))
                    (pa t)
                    (pb nil)
                    ((not (eq ea eb)) ea)
                    ((and wa wb) (< wa wb))
                    (wa t)
                    (wb nil)
                    ((and first-midx ea eb) (string< a b))
                    (t (> (gethash a times) (gethash b times)))))))))

(defun ngit-clone-local--write-server-file (path data force)
  "Write metadata DATA at PATH, preserving the file when it is unchanged."
  (when (or force (not (file-exists-p path))
            (not (equal (ngit-refname-bytes data)
                        (ngit-native-read-file path (ngit-native-file-size path)))))
    (ngit-write-file path data)))

(defun ngit-clone-local--server-info (repo &optional force existing written first-midx)
  (let* ((info (expand-file-name "info/" (ngit-repo-commondir repo)))
         (objects (ngit--objects-dir repo))
         (packdir (expand-file-name "pack" objects))
         (packs-path (expand-file-name "info/packs" objects))
         (previous (and (not force) (file-exists-p packs-path)
                        (ngit-native-read-file packs-path (ngit-native-file-size packs-path))))
         refs)
    (dolist (ref (ngit-list-refs repo))
      (let ((name (car ref)) (oid (nth 1 ref)))
        (when oid
          (push (concat oid "\t" name "\n") refs)
          (let ((peeled (ngit-peel repo oid nil t)))
            (when (and peeled (not (equal peeled oid)))
              (push (concat peeled "\t" name "^{}\n") refs))))))
    (ngit-create-directory info t)
    (ngit-clone-local--write-server-file
     (expand-file-name "refs" info) (apply #'concat (nreverse refs)) force)
    (ngit-clone-local--write-server-file
     packs-path
     (concat (mapconcat (lambda (name) (concat "P " name "\n"))
                        (ngit-clone-local--server-pack-list packdir previous existing written first-midx) "")
             "\n")
     force)))

(defun ngit-clone-local-dissociate (repo roots)
  "Store the objects reachable from ROOTS and detach REPO's alternates."
  (let ((file (expand-file-name "info/alternates" (ngit--objects-dir repo))))
    (when (file-exists-p file)
      (let* ((roots (append roots (delq nil (mapcar #'cadr (ngit-list-refs repo)))))
             (objects (ngit-pack-reachable repo roots))
             (base (expand-file-name "pack/pack" (ngit--objects-dir repo)))
             (old-packs (ngit-repo-packs repo))
             (name (and objects (concat base "-" (ngit-pack-write repo objects base nil nil t)))))
        (when name
          (let ((dirs (make-hash-table :test 'equal)))
            (dolist (oid objects)
              (let ((path (ngit--loose-path repo oid)))
                (when (file-exists-p path)
                  (ngit-delete-file path)
                  (puthash (file-name-directory path) t dirs))))
            (maphash (lambda (dir _)
                       (when (null (directory-files dir nil directory-files-no-dot-files-regexp))
                         (ngit-delete-directory dir)))
                     dirs))
          (dolist (pack old-packs)
            (let ((old (file-name-sans-extension (aref pack 0))))
              (unless (or (equal old name) (file-exists-p (concat old ".keep")))
                (dolist (suffix '(".pack" ".idx" ".rev" ".bitmap"))
                  (let ((path (concat old suffix)))
                    (when (file-exists-p path) (ngit-delete-file path))))))))
        (aset repo 3 nil))
      (ngit-delete-file file)
      (ngit--forget-alternates repo)
      (ngit-clone-local-finalize-packs repo)
      (ngit-clone-local--server-info repo))))

(provide 'ngit-clone-local)
;;; ngit-clone-local.el ends here
