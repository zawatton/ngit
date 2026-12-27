;;; startup-image.el --- build a clean ngit heap -*- lexical-binding: t; -*-

;;; Commentary:

;; NGIT_IMAGE_LISP names the Lisp directory, NGIT_IMAGE_OUT the new image.
;; NGIT_IMAGE_WARM names an empty directory for the warm-up: common commands run
;; there once, so that the image holds what the runtime prepares on a first call
;; (compiled regexps, compiled library functions).  All state of ngit itself is
;; put back afterwards; a difference that cannot be put back fails the build,
;; and the launcher then builds without a warm-up.

;;; Code:

(defconst ngit-image--modules
  '("ngit-native-codec-stream" "ngit-codec-checksum" "ngit-status-refresh"
    "ngit-index-refresh" "ngit-cli-options" "ngit-cli-usage" "ngit-convert"
    "ngit-attr-parse" "ngit-plumbing-config" "ngit-check-ignore"
    "ngit-diff-parallel" "ngit-diff-stat" "ngit-diff-stat-layout"
    "ngit-diff-plumbing" "ngit-ls-files" "ngit-describe-search"
    "ngit-merge-base" "ngit-merge-rename-candidates" "ngit-rev-reflog"
    "ngit-reflog-show" "ngit-remote-inspect" "ngit-setup-cold" "ngit-editor"
    "ngit-hook" "ngit-exec-path" "ngit-update-index" "ngit-worktree-inspect"
    "ngit-worktree-shape" "ngit-submodule-common" "ngit-submodule"
    "ngit-submodule-ignore" "ngit-transport-memory" "ngit-transport-guard"
    "ngit-transport-inline" "ngit-receive-pack")
  "Modules that common commands load on demand, besides the core and lazy ones.")

(setq ngit-main--building-image t)
(let ((dir (file-name-as-directory (getenv "NGIT_IMAGE_LISP"))))
  (load (expand-file-name "ngit-main.el" dir) nil t)
  (ngit-main--load dir (mapcar #'car ngit-main--lazy-modules))
  (dolist (module ngit-image--modules)
    (when (file-exists-p (expand-file-name (concat module ".el") dir))
      (require (intern module)))))

(defconst ngit-image--commands
  '((0 "init" "-q") (0 "add" "a" "d/b") (0 "commit" "-qm" "one")
    (0 "status") (0 "status" "--short") (0 "diff") (0 "diff" "--stat")
    (0 "add" "-A") (0 "diff" "--cached") (0 "commit" "-qm" "two")
    (0 "log") (0 "log" "--oneline" "-1") (0 "log" "-p" "-1") (0 "show")
    (0 "rev-parse" "HEAD") (0 "branch" "side") (0 "branch") (0 "switch" "-q" "side")
    (0 "config" "user.name") (0 "ls-files") (0 "cat-file" "-p" "HEAD")
    (0 "rev-list" "HEAD") (0 "blame" "a") (0 "blame" "HEAD" "--" "a") (0 "tag" "t") (0 "tag"))
  "Warm-up commands with their exit status, run in order in a new repository.")

(defun ngit-image--state-symbol-p (symbol)
  "Whether SYMBOL can hold state of ngit or of its FFI package."
  (let ((name (symbol-name symbol)))
    (and (or (string-prefix-p "ngit" name) (string-prefix-p "nl-ffi" name))
         (not (string-prefix-p "ngit-image--" name)))))

(defun ngit-image--print (value seen)
  "Return a deep copy of VALUE for `equal': tables become lists, SEEN ends cycles."
  (cond
   ((or (stringp value)) (copy-sequence value))
   ((not (or (consp value) (vectorp value) (hash-table-p value))) value)
   ((gethash value seen) (list 'seen (gethash value seen)))
   (t
    (puthash value (hash-table-count seen) seen)
    (cond
     ((hash-table-p value)
      (let (out)
        (maphash (lambda (key item)
                   (push (cons (ngit-image--print key seen) (ngit-image--print item seen)) out))
                 value)
        (cons 'table (nreverse out))))
     ((vectorp value)
      (let ((out (make-vector (length value) nil)))
        (dotimes (i (length value))
          (aset out i (ngit-image--print (aref value i) seen)))
        out))
     (t
      (let ((out nil) (tail value))
        (while (and (consp tail) (or (eq tail value) (not (gethash tail seen))))
          (unless (eq tail value) (puthash tail (hash-table-count seen) seen))
          (push (ngit-image--print (car tail) seen) out)
          (setq tail (cdr tail)))
        (cons (if (consp tail) (list 'seen (gethash tail seen)) (ngit-image--print tail seen))
              out)))))))

(defun ngit-image--copy (value)
  (ngit-image--print value (make-hash-table :test 'eq)))

(defun ngit-image--snapshot ()
  "Return (SYMBOL BOUND VALUE PARTS COPY FUNCTION) for every state symbol."
  (let (out)
    (mapatoms
     (lambda (symbol)
       (when (ngit-image--state-symbol-p symbol)
         (let* ((bound (boundp symbol)) (value (and bound (symbol-value symbol))))
           (push (list symbol bound value
                       (cond ((vectorp value) (copy-sequence value))
                             ((hash-table-p value)
                              (let (parts)
                                (maphash (lambda (key item) (push (cons key item) parts)) value)
                                (nreverse parts))))
                       (ngit-image--copy value)
                       (and (fboundp symbol) (symbol-function symbol)))
                 out)))))
    out))

(defun ngit-image--restore (snapshot)
  "Put back all state in SNAPSHOT, or signal an error."
  (let ((known (make-hash-table :test 'eq)))
    (dolist (entry snapshot)
      (let ((symbol (nth 0 entry)) (value (nth 2 entry)) (parts (nth 3 entry)))
        (puthash symbol t known)
        (if (not (nth 1 entry))
            (when (boundp symbol) (makunbound symbol))
          (unless (and (boundp symbol) (eq (symbol-value symbol) value)) (set symbol value))
          (cond ((vectorp value)
                 (dotimes (i (length value)) (aset value i (aref parts i))))
                ((hash-table-p value)
                 (clrhash value)
                 (dolist (part parts) (puthash (car part) (cdr part) value)))))
        (unless (equal (nth 4 entry) (ngit-image--copy value))
          (error "Warm-up changed the contents of %s" symbol))
        (unless (eq (nth 5 entry) (and (fboundp symbol) (symbol-function symbol)))
          (error "Warm-up changed the function %s" symbol))))
    (mapatoms (lambda (symbol)
                (when (and (ngit-image--state-symbol-p symbol) (not (gethash symbol known)))
                  (when (fboundp symbol) (error "Warm-up defined %s" symbol))
                  (when (boundp symbol) (makunbound symbol)))))))

;; The runtime compiles an interpreted library function after a few calls and
;; keeps the countdown in the image.  A countdown that the warm-up left near its
;; end would make every later command pay for that compilation.
(defun ngit-image--counts ()
  "Return a table of the call countdowns of the runtime, or nil."
  (when (and (boundp 'nelisp--fx-table) (hash-table-p nelisp--fx-table)
             (fboundp 'nelisp--fx-register) (fboundp 'nelisp--closure-cons))
    (let ((counts (make-hash-table :test 'eq)))
      (maphash (lambda (body state) (when (integerp state) (puthash body state counts)))
               nelisp--fx-table)
      counts)))

(defun ngit-image--finish-counts (before)
  "Compile the named functions whose countdown moved since BEFORE; reset others."
  (when before
    (let ((moved (make-hash-table :test 'eq)))
      (maphash (lambda (body state)
                 (when (and (integerp state) (not (eql state (gethash body before))))
                   (puthash body t moved)))
               nelisp--fx-table)
      (mapatoms
       (lambda (symbol)
         (let* ((function (and (fboundp symbol) (nelisp--closure-cons (symbol-function symbol))))
                (body (and (eq (car-safe function) 'closure) (nthcdr 3 function))))
           (when (and body (gethash body moved))
             (remhash body moved)
             (remhash body nelisp--fx-table)
             (nelisp--fx-register symbol)))))
      (maphash (lambda (body _)
                 (when (integerp (gethash body nelisp--fx-table))
                   (if (gethash body before) (puthash body (gethash body before) nelisp--fx-table)
                     (remhash body nelisp--fx-table))))
               moved))))

(defun ngit-image--warm (directory)
  "Run the warm-up commands in DIRECTORY and restore the state of ngit."
  (let ((snapshot (ngit-image--snapshot)) (loaded (length features))
        (hooks (copy-sequence (bound-and-true-p kill-emacs-hook))) (path (copy-sequence load-path))
        (threshold gc-cons-threshold) (counts (ngit-image--counts)))
    (let ((process-environment
           (append (list (concat "HOME=" directory) "GIT_CONFIG_NOSYSTEM=1" "LC_ALL=C.UTF-8"
                         (concat "GIT_CEILING_DIRECTORIES=" directory))
                   process-environment))
          (default-directory (file-name-as-directory (expand-file-name "work" directory))))
      (make-directory (expand-file-name "d" default-directory) t)
      (write-region "[user]\n\tname = Warm Up\n\temail = warm@example.invalid\n" nil
                    (expand-file-name ".gitconfig" directory) nil 'silent)
      (write-region "one\ntwo\nthree\n" nil (expand-file-name "a" default-directory) nil 'silent)
      (write-region "x\n" nil (expand-file-name "d/b" default-directory) nil 'silent)
      (dolist (command ngit-image--commands)
        (when (equal (cdr command) '("status"))
          (write-region "one\n2\nthree\n" nil (expand-file-name "a" default-directory) nil 'silent)
          (write-region "new\n" nil (expand-file-name "c" default-directory) nil 'silent))
        (let ((status (ngit-main (copy-sequence (cdr command)))))
          (unless (equal status (car command))
            (error "Warm-up command %S returned %S" (cdr command) status)))))
    (unless (= loaded (length features))
      (error "Warm-up loaded %S" (car features)))
    (unless (and (equal hooks (bound-and-true-p kill-emacs-hook)) (equal path load-path)
                 (eql threshold gc-cons-threshold))
      (error "Warm-up changed global state"))
    (ngit-image--restore snapshot)
    (ngit-image--finish-counts counts)))

(let ((directory (getenv "NGIT_IMAGE_WARM")))
  (when directory (ngit-image--warm directory)))

;; The runtime checks each byte-code object on its first call.  Do it now.
(when (fboundp 'nelisp--byte-code-prepare)
  (let ((seen (make-hash-table :test 'eq)) (stack nil))
    (mapatoms (lambda (symbol)
                (when (fboundp symbol) (push (symbol-function symbol) stack))
                (when (boundp symbol) (push (symbol-value symbol) stack))))
    (while stack
      (let ((object (pop stack)))
        (when (and (or (consp object) (vectorp object) (byte-code-function-p object))
                   (not (gethash object seen)))
          (puthash object t seen)
          (cond ((byte-code-function-p object)
                 (nelisp--byte-code-prepare object)
                 (push (aref object 2) stack))
                ((consp object) (push (car object) stack) (push (cdr object) stack))
                (t (dotimes (i (length object)) (push (aref object i) stack)))))))))
;; Reject bytecode that initialized live state while loading definitions.
(dolist (table '(nl-ffi--libraries nl-ffi--dlsym-cache ngit-native--direct
                 ngit-native--fds ngit-wt--top-fds ngit-native--library-handles
                 ngit-http--functions))
  (when (and (boundp table) (not (zerop (hash-table-count (symbol-value table)))))
    (error "Startup image contains live state in %s" table)))
(dolist (variable '(ngit-native--sha1-context ngit-native--sha1-functions
                    ngit-native--gnutls-stream ngit-native--lookup-unavailable
                    ngit-codec-cache--addresses ngit-codec-cache--pid
                    ngit-codec-cache--ready
                    ngit-native--memfd ngit-native--umask ngit-transport-kernel--attempted
                    ngit-transport-kernel--address ngit-http-wire--tls-initialized))
  (when (and (boundp variable) (symbol-value variable))
    (error "Startup image contains live state in %s" variable)))
(let ((out (getenv "NGIT_IMAGE_OUT")))
  (setq ngit-main--building-image nil
        command-line-args nil
        process-environment nil
        load-history nil)
  (garbage-collect)
  (unless (> (nelisp--arena-dump-image-stream out) 0)
    (error "Could not write ngit startup image")))
(kill-emacs 0)
