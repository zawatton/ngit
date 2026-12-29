;;; ngit-replace.el --- replace command -*- lexical-binding: t; -*-

;;; Commentary:

;; A ref named refs/replace/OBJECT holds the object that is read in place of
;; OBJECT.  This command writes, lists and deletes those refs, and it always
;; sees the objects themselves.

;;; Code:

(require 'ngit-write)
(require 'ngit-update-ref)
(require 'ngit-rev)

(declare-function ngit-editor-run "ngit-editor" (repo file))
(declare-function ngit-wildmatch "ngit-match" (pattern text &optional pathname ignore-case))
(declare-function ngit-mktree--entry "ngit-mktree" (repo line nul missing))
(declare-function ngit-cmd-cat-file "ngit-cat-file" (repo args))

(defun ngit-replace--fail (format &rest args)
  "Stop with an error message from FORMAT and ARGS."
  (apply #'ngit--die-with 255 (concat "error: " format) args))

(defun ngit-replace--usage-error (message)
  "Stop with MESSAGE and the usage."
  (require 'ngit-cli-usage)
  (ngit-native-write-stderr (concat "fatal: " message "\n\n" (ngit-cli--usage-text "replace")))
  (ngit--die-with 129 ""))

(defun ngit-replace--base ()
  "The place of the replace refs."
  (file-name-as-directory (or (getenv "GIT_REPLACE_REF_BASE") "refs/replace")))

(defun ngit-replace--type (repo hex)
  "The type of the object HEX in REPO."
  (or (car (ngit-rev-read repo hex)) (ngit-replace--fail "unable to get object type for %s" hex)))

(defun ngit-replace--object (repo name format)
  "The object that NAME stands for in REPO; FORMAT is the message without one."
  (or (ngit-rev-try repo name) (ngit-replace--fail format name)))

(defun ngit-replace--check (repo hex force)
  "Refuse to replace the object HEX of REPO twice without FORCE."
  (when (and (not force) (ngit-resolve-ref repo (concat (ngit-replace--base) hex)))
    (ngit-replace--fail "replace ref '%s%s' already exists" (ngit-replace--base) hex)))

(defun ngit-replace--store (repo name hex by-name by force)
  "Make the object BY replace the object HEX in REPO.
NAME and BY-NAME stand for them in messages."
  (let ((type (ngit-replace--type repo hex)) (by-type (ngit-replace--type repo by)))
    (unless (or force (eq type by-type))
      (ngit-replace--fail (concat "Objects must be of the same type.\n"
                                  "'%s' points to a replaced object of type '%s'\n"
                                  "while '%s' points to a replacement object of type '%s'.")
                          name type by-name by-type))
    (ngit-replace--check repo hex force)
    (ngit-cmd-update-ref repo (list (concat (ngit-replace--base) hex) by))))

(defun ngit-replace--list (repo format pattern)
  "List the replace refs of REPO that match PATTERN in FORMAT."
  (unless (member format '("" "short" "medium" "long"))
    (ngit-replace--fail "invalid replace format '%s'\nvalid formats are 'short', 'medium' and 'long'" format))
  (require 'ngit-match)
  (let ((base (ngit-replace--base)))
    (dolist (entry (ngit-list-refs repo))
      (when (string-prefix-p base (car entry))
        (let ((hex (substring (car entry) (length base))) (by (cadr entry)))
          (when (or (null pattern) (ngit-wildmatch pattern hex))
            (ngit--emit
             (pcase format
               ("medium" (concat hex " -> " by "\n"))
               ("long" (format "%s (%s) -> %s (%s)\n" hex (ngit-replace--type repo hex)
                               by (ngit-replace--type repo by)))
               (_ (concat hex "\n"))))))))
    0))

(defun ngit-replace--delete (repo names)
  "Delete the replacements of the objects NAMES in REPO."
  (let ((status 0))
    (dolist (name names)
      (let* ((hex (ngit-rev-try repo name)) (ref (and hex (concat (ngit-replace--base) hex))))
        (cond ((null hex)
               (ngit-native-write-stderr (format "error: failed to resolve '%s' as a valid ref\n" name))
               (setq status 1))
              ((null (ngit-resolve-ref repo ref))
               (ngit-native-write-stderr (format "error: replace ref '%s' not found\n" hex))
               (setq status 1))
              (t (ngit-cmd-update-ref repo (list "-d" ref))
                 (ngit--emit (format "Deleted replace ref '%s'\n" hex))))))
    status))

(defun ngit-replace--edit (repo name force raw)
  "Replace the object NAME of REPO by one the user makes in the editor.
RAW shows a tree as its bytes."
  (require 'ngit-editor)
  (let* ((hex (ngit-replace--object repo name "not a valid object name: '%s'"))
         (type (ngit-replace--type repo hex))
         (path (expand-file-name "REPLACE_EDITOBJ" (ngit-repo-gitdir repo)))
         (listed (and (eq type 'tree) (not raw))) text new)
    (ngit-replace--check repo hex force)
    (when listed (require 'ngit-cat-file) (require 'ngit-mktree))
    (ngit-write-file path (if listed
                              (ngit--collect-output (lambda () (ngit-cmd-cat-file repo (list "-p" hex)))
                                                    (lambda (parts) (apply #'concat parts)))
                            (cdr (ngit-rev-read repo hex))))
    (unless (= 0 (ngit-editor-run repo path)) (ngit-replace--fail "editing object file failed"))
    (setq text (ngit--read-file path)
          new (ngit-hex
               (ngit-write-object
                repo (symbol-name type)
                (if (not listed) text
                  (mapconcat #'cdr
                             (sort (mapcar (lambda (line) (ngit-mktree--entry repo line nil nil))
                                           (split-string text "\n" t))
                                   (lambda (a b) (string< (car a) (car b))))
                             "")))))
    (when (equal new hex) (ngit-replace--fail "new object is the same as the old one: '%s'" hex))
    (ngit-replace--store repo name hex "replacement" new force)))

(defun ngit-replace--commit (repo name format)
  "The commit that NAME stands for in REPO; FORMAT is the message for others."
  (let ((hex (ngit-replace--object repo name "not a valid object name: '%s'")))
    (while (eq (ngit-replace--type repo hex) 'tag)
      (setq hex (ngit-header (ngit-parse-commit (cdr (ngit-rev-read repo hex))) "object")))
    (unless (eq (ngit-replace--type repo hex) 'commit)
      (ngit-native-write-stderr
       (format "error: object %s is a %s, not a commit\n" hex (ngit-replace--type repo hex)))
      (ngit-replace--fail format name))
    hex))

(defun ngit-replace--with-parents (text parents)
  "The commit TEXT with PARENTS and without a signature, as (TEXT . SIGNED)."
  (let* ((end (or (string-search "\n\n" text) (length text)))
         (out nil) (skip nil) (signed nil))
    (dolist (line (split-string (substring text 0 end) "\n"))
      (cond ((string-prefix-p " " line) (unless skip (push line out)))
            ((string-prefix-p "parent " line) (setq skip t))
            ((string-match-p "\\`gpgsig\\(-sha256\\)? " line) (setq skip t signed t))
            (t (setq skip nil)
               (push line out)
               (when (string-prefix-p "tree " line)
                 (dolist (parent parents) (push (concat "parent " parent) out))))))
    (cons (concat (mapconcat #'identity (nreverse out) "\n") (substring text end)) signed)))

(defun ngit-replace--graft (repo names force gentle)
  "Give the commit that is first in NAMES the parents that follow it.
When nothing changes, GENTLE makes that a warning."
  (let* ((name (car names)) (hex (ngit-replace--commit repo name "could not parse %s"))
         (parents (mapcar (lambda (one) (ngit-replace--commit repo one "could not parse %s as a commit"))
                          (cdr names)))
         (text (cdr (ngit-rev-read repo hex)))
         (new (ngit-replace--with-parents text parents)) by)
    (when (cdr new)
      (ngit-native-write-stderr
       (format "warning: the original commit '%s' has a gpg signature\nwarning: the signature will be removed in the replacement commit!\n" name)))
    (when (string-match-p "\nmergetag " (substring text 0 (string-search "\n\n" text)))
      (dolist (tag (ngit-header-all (ngit-parse-commit text) "mergetag"))
        (let ((object (and (string-match "\\`object \\([0-9a-f]+\\)" tag) (match-string 1 tag))))
          (unless (member object parents)
            (ngit-replace--fail "original commit '%s' contains mergetag '%s' that is discarded; use --edit instead of --graft"
                                name (ngit-hex (ngit-write-object repo "tag" (concat tag "\n") t)))))))
    (setq by (ngit-hex (ngit-write-object repo "commit" (car new))))
    (cond ((not (equal by hex)) (ngit-replace--store repo name hex "replacement" by force))
          (gentle (ngit-native-write-stderr (format "warning: graft for '%s' unnecessary\n" hex)) 0)
          (t (ngit-replace--fail "new commit is the same as the old one: '%s'" hex)))))

(defun ngit-replace--convert-grafts (repo force)
  "Turn the file info/grafts of REPO into replacements."
  (let ((path (expand-file-name "info/grafts" (ngit-repo-commondir repo))) (failed nil))
    (if (not (file-exists-p path)) 1
      (dolist (line (split-string (ngit--read-file path) "\n" t))
        (unless (string-prefix-p "#" line)
          (let ((names (split-string line "[ \t]+" t)))
            (when names
              (condition-case err (ngit-replace--graft repo names force t)
                (ngit-fatal
                 (ngit-native-write-stderr (concat (cadr err) "\n"))
                 (push line failed)))))))
      (if (null failed) (progn (delete-file path) 0)
        (ngit-native-write-stderr
         (concat "warning: could not convert the following graft(s):\n"
                 (mapconcat (lambda (line) (concat "\n\t" line)) (nreverse failed) "") "\n"))
        1))))

(defun ngit-cmd-replace (repo args)
  "Write, list or delete the replacements of REPO as ARGS say."
  (let ((ngit--replace-disabled t) (mode nil) (mode-name nil) (force nil) (raw nil) (format nil) (names nil) (literal nil))
    (while args
      (unless literal (setq args (ngit--short-options args nil "ldefg" "" nil t)))
      (let* ((arg (pop args)) (equal (and (string-prefix-p "--" arg) (string-search "=" arg)))
             (new (cdr (assoc arg '(("-l" . list) ("--list" . list) ("-d" . delete) ("--delete" . delete)
                                    ("-e" . edit) ("--edit" . edit) ("-g" . graft) ("--graft" . graft)
                                    ("--convert-graft-file" . convert))))))
        (cond
         (literal (push arg names))
         ((equal arg "--") (setq literal t))
         ((equal arg "-h") (ngit--option-help "replace"))
         (new (when (and mode (not (eq mode new)))
                (ngit--die-with 129 "error: options '%s' and '%s' cannot be used together" arg mode-name))
              (setq mode new mode-name arg))
         ((member arg '("-f" "--force")) (setq force t))
         ((equal arg "--no-force") (setq force nil))
         ((equal arg "--raw") (setq raw t))
         ((equal arg "--no-raw") (setq raw nil))
         ((equal (if equal (substring arg 0 equal) arg) "--format")
          (setq format (if equal (substring arg (1+ equal))
                         (or (pop args) (ngit--option-missing "replace" arg)))))
         ((equal arg "--no-format") (setq format nil))
         ((and (string-prefix-p "-" arg) (not (equal arg "-")))
          (ngit--option-error "replace" arg "error: unknown option `%s'"
                              (string-remove-prefix "-" (string-remove-prefix "-" arg))))
         (t (push arg names)))))
    (setq names (nreverse names)
          mode (or mode (if names 'replace 'list)))
    (when (and format (not (eq mode 'list)))
      (ngit-replace--usage-error "--format cannot be used when not listing"))
    (when (and force (memq mode '(list delete)))
      (ngit-replace--usage-error "-f only makes sense when writing a replacement"))
    (when (and raw (not (eq mode 'edit)))
      (ngit-replace--usage-error "--raw only makes sense with --edit"))
    (pcase mode
      ('delete (unless names (ngit-replace--usage-error "-d needs at least one argument"))
               (ngit-replace--delete repo names))
      ('replace (unless (= (length names) 2) (ngit-replace--usage-error "bad number of arguments"))
                (let* ((message "failed to resolve '%s' as a valid ref")
                       (hex (ngit-replace--object repo (car names) message))
                       (by (ngit-replace--object repo (cadr names) message)))
                  (ngit-replace--store repo (car names) hex (cadr names) by force)))
      ('edit (unless (= (length names) 1) (ngit-replace--usage-error "-e needs exactly one argument"))
             (ngit-replace--edit repo (car names) force raw))
      ('graft (unless names (ngit-replace--usage-error "-g needs at least one argument"))
              (ngit-replace--graft repo names force nil))
      ('convert (when names (ngit-replace--usage-error "--convert-graft-file takes no argument"))
                (ngit-replace--convert-grafts repo force))
      (_ (when (cdr names) (ngit-replace--usage-error "only one pattern can be given with -l"))
         (ngit-replace--list repo (or format "") (car names))))))

(provide 'ngit-replace)
;;; ngit-replace.el ends here
