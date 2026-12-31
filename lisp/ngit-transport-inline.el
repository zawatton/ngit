;;; ngit-transport-inline.el --- in-process local upload -*- lexical-binding: t; -*-

(require 'ngit-pack-server)

(declare-function ngit-tr--adopt-format "ngit-transport" (name version))
(declare-function ngit-tr--fetch-unpack-limit "ngit-transport" (repo))

(defun ngit-tr--inline-open (path)
  (ngit-hash-preserve
   (let* ((ngit-ref-namespace (getenv "GIT_NAMESPACE"))
          (process-environment (ngit-transport--env 2))
          (source (ngit-pack-server-repo path)))
    ;; A partial source must refuse to fetch, as upload-pack does.
    (unless (or (ngit--partial-p source) (ngit-shallow-oids source)
                (ngit-config-get source "uploadpack.packobjectshook"))
      (vector 'ngit-inline-upload source process-environment
              (ngit-upload--refs source)
              (equal (or (ngit-config-get source "lsrefs.unborn") "advertise") "advertise")
              ngit-hash-name)))))

(defun ngit-tr--inline-adv (conn prefixes)
  (let ((source (aref conn 1)) (process-environment (aref conn 2)) refs)
    (ngit-tr--adopt-format (aref conn 5) 2)
    (dolist (ref (aref conn 3))
      (let ((name (car ref)) (oid (nth 1 ref)))
        (when (and (or oid (and (aref conn 4) (equal name "HEAD") (nth 2 ref)))
                   (or (null prefixes)
                       (seq-some (lambda (prefix) (string-prefix-p prefix name)) prefixes)))
          (push (list name oid (nth 2 ref) (ngit-upload--peeled source ref)) refs))))
    (list (nreverse refs) '(("fetch" . "shallow") (cons "object-format" ngit-hash-name)) 2)))

(defun ngit-tr--inline-pack-matches-p (pack closure)
  (let ((count (aref pack 2)))
    (when (= count (hash-table-count closure))
      (let* ((width ngit-hash-raw)
            (names (ngit-native-read-bytes (aref pack 1) 1032 (* width count)))
            (offset 0) previous)
        (and (= (length names) (* width count))
             (catch 'different
               (while (< offset (length names))
                 (let ((oid (substring names offset (+ offset width))))
                   (unless (and (gethash oid closure) (or (null previous) (string< previous oid)))
                     (throw 'different nil))
                   (setq previous oid offset (+ offset width))))
               t))))))

(defun ngit-tr--inline-copy-file (source destination)
  (let ((fd (ngit-pack--open-output destination)))
    (unwind-protect
        (ngit-pack--copy-range source fd 0 (ngit-native-file-size source))
      (ngit-native-fd-close fd))))

(defun ngit-tr--inline-copy-pack (source repo base closure)
  (let ((pack (seq-find (lambda (candidate) (ngit-tr--inline-pack-matches-p candidate closure))
                        (ngit--all-packs source))))
    (when pack
      (ngit-pack--validate-source pack)
      (let* ((path (aref pack 0))
             (sha (ngit-hex (ngit-native-read-bytes
                              path (- (ngit-native-file-size path) ngit-hash-raw)
                              ngit-hash-raw)))
             (final (concat base "-" sha))
             (shared (ngit-repo-shared-mode repo))
             pack-temp idx-temp)
        (ngit-repo-make-directory repo (file-name-directory base))
        (unwind-protect
            (progn
              (setq pack-temp (make-temp-file (concat base "-copy-"))
                    idx-temp (make-temp-file (concat base "-copy-")))
              (ngit-tr--inline-copy-file path pack-temp)
              (ngit-tr--inline-copy-file (aref pack 1) idx-temp)
              (dolist (file (list pack-temp idx-temp))
                (set-file-modes file (ngit-native-creation-mode #o444))
                (when shared (ngit--adjust-shared-permissions file shared)))
              (ngit-rename-file pack-temp (concat final ".pack") t)
              (setq pack-temp nil)
              (ngit-rename-file idx-temp (concat final ".idx") t)
              (setq idx-temp nil)
              (concat final ".idx"))
          (when pack-temp (ngit-delete-file pack-temp))
          (when idx-temp (ngit-delete-file idx-temp)))))))

(defun ngit-tr--inline-receive (repo conn wants)
  (let* ((source (aref conn 1))
         (needs (seq-remove (lambda (oid) (ngit-object-exists-p repo (ngit-unhex oid)))
                            (delete-dups (delq nil (copy-sequence wants)))))
         (base (expand-file-name "pack/pack" (ngit--objects-dir repo)))
         (tips (and needs (mapcar #'cadr (ngit-list-refs repo))))
         ;; Read the setting before the service environment, which has no -c
         ;; values, could leave REPO's configuration in the cache without them.
         (_shared (ngit-repo-shared-mode repo))
         (unpack-limit (ngit-tr--fetch-unpack-limit repo))
         (client-environment process-environment)
         (process-environment (aref conn 2)))
    (when needs
      (dolist (oid needs)
        (condition-case err
            (ngit-upload--want source (aref conn 3) oid)
          (ngit-upload-refused (ngit--die "fatal: remote error: %s" (cadr err)))))
      (let* ((common (seq-filter (lambda (oid) (ngit-upload--have source oid)) tips))
             (ngit-object--keep-binary-closure (and ngit-tr--clone (null common)))
             (ngit-object--binary-closure nil)
             (objects (if common (ngit-tr--push-objects source needs common
                                                         (ngit-shallow-oids repo))
                        (ngit-pack-reachable source needs)))
             (objects (if (eq ngit-tr--include-tag t)
                          (ngit-upload--include-tags source objects (aref conn 3))
                        objects)))
        (if (and unpack-limit (or (zerop unpack-limit) (< (length objects) unpack-limit)))
            (dolist (oid objects)
              (let ((object (ngit-read-object source (ngit-unhex oid))))
                (ngit-write-object repo (symbol-name (car object)) (cdr object))))
          (let ((index
                 (or (and ngit-object--binary-closure (eq objects (car ngit-object--closure))
                          (ngit-tr--inline-copy-pack source repo base ngit-object--binary-closure))
                     (concat base "-"
                             (ngit-pack-write source objects base nil nil
                                              (eq objects (car ngit-object--closure)) repo)
                             ".idx"))))
            (let ((process-environment client-environment))
              (ngit-pack--write-reverse-index repo index nil (ngit-native-creation-mode #o444)))))
        (aset repo 3 nil)
        (clrhash ngit-native--sizes)))))

(provide 'ngit-transport-inline)
;;; ngit-transport-inline.el ends here
