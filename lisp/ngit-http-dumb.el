;;; ngit-http-dumb.el --- fetch objects from static HTTP servers -*- lexical-binding: t; -*-

;;; Code:
(require 'ngit-transport)
(require 'ngit-transport-http)
(require 'ngit-write)

(defun ngit-http-dumb--read (file limit)
  "Read a bounded metadata FILE and close it."
  (when file
    (unwind-protect
        (progn
          (ngit-http--check (ngit-http--call "fseek" file 0 2) "spool seek")
          (let ((size (ngit-http--call "ftell" file)))
            (unless (<= 0 size limit)
              (ngit-transport--fail "fatal: HTTP metadata is too large"))
            (ngit-http--seek file 0)
            (ngit-native--with-memory (memory (max 1 size))
              (let ((address (nl-ffi-memory-address memory)))
                (unless (= size (ngit-http--call "fread" address 1 size file))
                  (ngit-transport--fail "fatal: cannot read HTTP metadata"))
                (ptr-read-bytes address size)))))
      (ngit-http--call "fclose" file))))

(defun ngit-http-dumb--text (state url &optional limit)
  (ngit-http-dumb--read (ngit-http-resource state url) (or limit 1048576)))

(defun ngit-http-dumb--bad-refs (state)
  (ngit-transport--fail "fatal: %sinfo/refs not valid: is this a git repository?"
                        (ngit-http--diagnostic-url state)))

(defun ngit-http-dumb-advertise (conn)
  "Convert the static info/refs and HEAD resources into a transport advertisement."
  (let* ((state (aref conn 6))
         (file (aref state 4))
         (base (aref state 1))
         (table (make-hash-table :test 'equal))
         width refs)
    (aset state 4 nil)
    (aset conn 3 -1)
    (dolist (line (split-string (ngit-http-dumb--read file (* 32 1024 1024)) "\n" t))
      (let* ((tab (string-search "\t" line))
             (oid (and tab (substring line 0 tab)))
             (name (and tab (substring line (1+ tab))))
             (peeled (and name (string-suffix-p "^{}" name)))
             (plain (and name (if peeled (substring name 0 -3) name))))
        (unless (and oid (member tab '(40 64)) (or (not width) (= width tab))
                     (ngit-hex-p oid tab) (string-prefix-p "refs/" plain)
                     (ngit--valid-branch-name-p plain))
          (ngit-http-dumb--bad-refs state))
        (setq oid (downcase oid) width tab)
        (if peeled
            (let ((entry (gethash plain table)))
              (unless (and entry (not (nth 3 entry))) (ngit-http-dumb--bad-refs state))
              (setcar (nthcdr 3 entry) oid))
          (when (gethash name table) (ngit-http-dumb--bad-refs state))
          (let ((entry (list name oid nil nil)))
            (puthash name entry table)
            (push entry refs)))))
    (when (and ngit-tr--server-options (not ngit-tr--clone))
      (ngit-native-write-stderr "hint: see protocol.version in 'git help config' for more details\n")
      (ngit-transport--fail "fatal: server options require protocol version 2 or later"))
    (let* ((head (ngit--trim-eol (or (ngit-http-dumb--text state (concat base "/HEAD") 65536) "")))
           (target (and (string-prefix-p "ref: " head) (substring head 5)))
           (oid (if target (cadr (gethash target table))
                  (and (ngit-hex-p head (or width 40)) (downcase head)))))
      (setq refs (nreverse refs))
      (when oid (push (list "HEAD" oid target nil) refs)))
    (let ((format (if (= (or width 40) 64) "sha256" "sha1")))
      (when (and width (or ngit-tr--clone ngit-tr--any-format))
        (ngit-tr--adopt-format format 0))
      (list refs (list (concat "object-format=" format)) 0))))

(defun ngit-http-dumb--copy-file (file path)
  "Consume HTTP FILE and write its bytes to private staged PATH."
  (ngit-native-close path)
  (remhash path ngit-native--sizes)
  (unwind-protect
      (let ((fd (ngit-native-fd-open path 577 #o600)))
        (unless (>= fd 0) (ngit-transport--fail "fatal: cannot create HTTP download"))
        (unwind-protect
            (ngit-native--with-memory (memory 65536)
              (let* ((address (nl-ffi-memory-address memory))
                     (count (ngit-http--call "fread" address 1 65536 file)))
                (while (> count 0)
                  (ngit-pack--write-pointer fd address count)
                  (setq count (ngit-http--call "fread" address 1 65536 file)))
                (unless (= 0 (ngit-http--call "ferror" file))
                  (ngit-transport--fail "fatal: cannot read HTTP download"))))
          (ngit-native-fd-close fd)))
    (ngit-http--call "fclose" file)))

(defun ngit-http-dumb--alternate (state object-url line allow-absolute)
  (unless (or (equal line "") (string-prefix-p "#" line)
              (and (not allow-absolute)
                   (not (or (string-prefix-p "../" line) (string-prefix-p "/" line)))))
    (let* ((location (ngit-http--redirect (concat object-url "/") line))
           (parts (condition-case nil (ngit-http--url location) (ngit-fatal nil)))
           (clean (and parts (replace-regexp-in-string "/+\\'" "" (car parts))))
           (primary (ngit-http--url (aref state 1))))
      (when (and clean (not (nth 2 parts)) (not (string-search "?" clean))
                 (not (and (equal (nth 3 primary) "https") (equal (nth 3 parts) "http"))))
        clean))))

(defun ngit-http-dumb--states (state root verbose)
  (let* ((base (aref state 1))
         (seen (make-hash-table :test 'equal))
         (sources (list (vector (concat base "/objects") state nil nil)))
         (pending sources))
    (puthash (concat base "/objects") t seen)
    (while (and pending (< (hash-table-count seen) 32))
      (let* ((source (pop pending))
             (url (aref source 0))
             (current (aref source 1))
             http lines)
        (when (and verbose (equal url (concat base "/objects")))
          (ngit-native-write-stderr (format "Getting alternates list for %s\n" base)))
        (setq http (ngit-http-dumb--text current (concat url "/info/http-alternates"))
              lines (or http (ngit-http-dumb--text current (concat url "/info/alternates"))))
        (dolist (line (and lines (split-string lines "\n" t)))
          (let ((target (ngit-http-dumb--alternate state url (ngit--trim-eol line) http)))
            (when (and target (not (eq (ngit-http--follow (aref current 11)) t)))
              (ngit-native-write-stderr
               (format "warning: alternate disabled by http.followRedirects: %s/\n"
                       (string-remove-suffix "/objects" target)))
              (setq target nil))
            (when (and target (not (gethash target seen)) (< (hash-table-count seen) 32))
              (puthash target t seen)
              (ngit-native-write-stderr
               (format "warning: adding alternate object store: %s/\n"
                       (string-remove-suffix "/objects" target)))
              (let* ((same (equal (nth 1 (ngit-http--url target))
                                  (nth 1 (ngit-http--url base))))
                     (entry (vector target (if same state
                                             (ngit-http--state (aref state 0) target "git-upload-pack" t))
                                    nil nil)))
                ;; ROOT holds all owned states, even if a later alternate fails.
                (push entry (car root))
                (setq pending (nconc pending (list entry)))))))))
    (nreverse (copy-sequence (car root)))))

(defun ngit-http-dumb--pack-list (source directory verbose)
  (unless (aref source 3)
    (let* ((base (aref source 0))
           (state (aref source 1))
           listing packs)
      (when verbose
        (ngit-native-write-stderr
         (format "Getting pack list for %s\n" (string-remove-suffix "/objects" base))))
      (setq listing (ngit-http-dumb--text state (concat base "/info/packs")))
      (dolist (line (and listing (split-string listing "\n" t)))
        (when (and (= (length line) (+ ngit-hash-hex 12))
                   (string-prefix-p "P pack-" line) (string-suffix-p ".pack" line)
                   (ngit-hex-p (substring line 7 -5) ngit-hash-hex))
          (let* ((hash (substring line 7 -5))
                 (path (expand-file-name (concat (secure-hash 'sha1 base) "-" hash ".idx") directory))
                 file)
            (when verbose (ngit-native-write-stderr (format "Getting index for pack %s\n" hash)))
            (setq file (ngit-http-resource state (concat base "/pack/pack-" hash ".idx")))
            (when file
              (ngit-http-dumb--copy-file file path)
              (push (cons hash (ngit--open-pack path)) packs)))))
      (aset source 2 (nreverse packs))
      (aset source 3 t)))
  (aref source 2))

(defun ngit-http-dumb-pack (repo state url hash directory)
  "Fetch, verify and install the pack named by HASH from URL."
  (let* ((path (expand-file-name "download.pack" directory))
         (kept (expand-file-name (concat "objects/pack/pack-" hash) (ngit-repo-commondir repo)))
         (file (unless (and (file-exists-p (concat kept ".pack"))
                            (file-exists-p (concat kept ".idx")))
                 (ngit-http-resource state url))))
    (when file
      (ngit-http-dumb--copy-file file path)
      (let ((size (nth 7 (file-attributes path))))
        (unless (and (>= size (+ 12 ngit-hash-raw))
                     (equal hash (ngit-hex (ngit-native-read-bytes path (- size ngit-hash-raw) ngit-hash-raw))))
          (ngit-transport--fail "fatal: downloaded pack does not match %s" hash)))
      (ngit-native-close path)
      (ngit-tr--install-pack repo path))
    (and (file-exists-p (concat kept ".pack")) (file-exists-p (concat kept ".idx")))))

(defun ngit-http-dumb--install-loose (repo source target)
  "Publish a verified compressed SOURCE at TARGET without replacing a local object."
  (unless (file-exists-p target)
    (let ((temporary (make-temp-file
                      (expand-file-name "tmp_obj_" (file-name-directory target))))
          fd)
      (unwind-protect
          (progn
            (setq fd (ngit-native-fd-open temporary 1))
            (when (< fd 0) (ngit-transport--fail "fatal: cannot open loose object staging file"))
            (ngit-pack--copy-range source fd 0 (file-attribute-size (file-attributes source)))
            (ngit-native-fd-close fd)
            (setq fd nil)
            (unless (ngit-windows-p)
              (set-file-modes temporary (ngit-native-creation-mode #o666)))
            (ngit-repo-adjust-shared-permissions repo temporary)
            (condition-case nil
                (ngit-rename-file temporary target)
              (file-already-exists nil))
            (ngit-abbrev-forget))
        (when (and fd (>= fd 0)) (ngit-native-fd-close fd))
        (when (file-exists-p temporary) (ngit-delete-file temporary))))))

(defun ngit-http-dumb--loose (repo state url hex path verbose)
  (let* ((target (ngit--loose-path repo hex))
         (_ (ngit-repo-make-directory repo (file-name-directory target)))
         (file (ngit-http-resource state (concat url "/" (substring hex 0 2) "/" (substring hex 2)))))
    (when file
      (ngit-http-dumb--copy-file file path)
      (let* ((object (ngit--read-loose repo hex path))
             (type (symbol-name (car object)))
             (data (cdr object)))
        (unless (and (member type '("blob" "tree" "commit" "tag"))
                     (equal hex (ngit-hex (ngit-write-object repo type data t))))
          (ngit-transport--fail "fatal: downloaded object does not match %s" hex))
        (ngit-http-dumb--install-loose repo path target)
        (when verbose (ngit-native-write-stderr (concat "got " hex "\n")))
        object))))

(defun ngit-http-dumb--object (repo source hex directory verbose loose)
  (let ((url (aref source 0)) (state (aref source 1)))
    (if loose
        (ngit-http-dumb--loose repo state url hex (expand-file-name "download.object" directory) verbose)
      (let* ((bin (ngit-unhex hex))
             (entry (seq-find (lambda (pack) (ngit--pack-find (cdr pack) bin))
                              (ngit-http-dumb--pack-list source directory verbose))))
        (when entry
          (let ((hash (car entry)))
            (when verbose
              (ngit-native-write-stderr
               (format "Getting pack %s\n which contains %s\n" hash hex)))
            (when (ngit-http-dumb-pack repo state (concat url "/pack/pack-" hash ".pack") hash directory)
              (ngit-read-object repo bin))))))))

(defun ngit-http-dumb--edges (object shallow)
  (pcase (car object)
    ('commit
     (let ((parsed (ngit-parse-commit (cdr object))))
       (cons (ngit-header parsed "tree") (unless shallow (ngit-header-all parsed "parent")))))
    ('tag (list (ngit-header (ngit-parse-commit (cdr object)) "object")))
    ('tree
     (let (children)
       (dolist (entry (ngit-parse-tree (cdr object)))
         (unless (equal (car entry) "160000") (push (ngit-hex (nth 2 entry)) children)))
       (nreverse children)))))

(defun ngit-http-dumb-walk (repo state wants &optional verbose recover)
  "Fetch the object closure of WANTS through STATE without publishing refs."
  (when wants
    (let* ((directory (make-temp-file "ngit-http-" t))
           (primary (vector (concat (aref state 1) "/objects") state nil nil))
           (owned (list (list primary)))
           (seen (make-hash-table :test 'equal))
           (ngit--replace-disabled t)
           (shallow (ngit-shallow-oids repo))
           sources deferred)
      (unwind-protect
          (while (or wants deferred)
            (unless wants (setq wants (nreverse deferred) deferred nil))
            (let ((hex (pop wants)))
              (unless (gethash hex seen)
                (unless (and hex (ngit-hex-p hex ngit-hash-hex))
                  (ngit-transport--fail "fatal: invalid object name in HTTP object graph"))
                (puthash hex t seen)
                (let* ((bin (ngit-unhex hex))
                       (local (ngit-object-exists-p repo bin))
                       (object (if local (ngit-read-object repo bin)
                                 (ngit-http-dumb--object repo primary hex directory verbose t))))
                  (unless object
                    (unless sources (setq sources (ngit-http-dumb--states state owned verbose)))
                    (setq object
                          (or (seq-some (lambda (source)
                                          (ngit-http-dumb--object repo source hex directory verbose t))
                                        (cdr sources))
                              (seq-some (lambda (source)
                                          (ngit-http-dumb--object repo source hex directory verbose nil))
                                        sources))))
                  (unless object
                    (ngit-transport--fail "error: Unable to find %s under %s\nCannot obtain needed object %s"
                                          hex (aref state 1) hex))
                  (when (and verbose (eq (car object) 'commit))
                    (ngit-native-write-stderr (concat "walk " hex "\n")))
                  (when (or recover (not local) (not (eq (car object) 'commit))
                            (not (ngit-tr--known-wants-p repo (list hex))))
                    (dolist (edge (ngit-http-dumb--edges object (member hex shallow)))
                      (push edge deferred)))))))
        (dolist (source (car owned))
          (let ((other (aref source 1)))
            (unless (or (eq other state) (ngit-windows-p)) (ngit-http-wire-close (aref other 10)))))
        (dolist (file (directory-files directory t "\\`[^.]")) (ngit-native-close file))
        (delete-directory directory t)))))

(defun ngit-http-dumb-receive (repo conn wants check)
  (when (and wants (ngit-tr--deepening-p))
    (ngit-transport--fail "fatal: dumb http transport does not support shallow capabilities"))
  (condition-case err
      (ngit-http-dumb-walk repo (aref conn 6) wants)
    (ngit-fatal
     (if (string-prefix-p "error: Unable to find " (cadr err))
         (ngit--die "%s\nerror: fetch failed." (cadr err))
       (signal (car err) (cdr err)))))
  (when check (funcall check repo)))

(provide 'ngit-http-dumb)
;;; ngit-http-dumb.el ends here
