;;; ngit-format-patch-mail.el --- format-patch mail options -*- lexical-binding: t; -*-

;;; Commentary:

;; builtin/log.c cmd_format_patch options and format.* settings that shape
;; each mail: extra headers (--to, --cc, --add-header), --from, --signoff,
;; --attach and --inline, --signature, the subject prefix (--subject-prefix,
;; --rfc, -v), file names (--suffix, --filename-max-length) and
;; --ignore-if-in-upstream.  Loaded only when one of them is in effect.
;; ngit-format-patch binds the variables they set.

;;; Code:

(declare-function ngit-ident "ngit-commit" (repo who))
(declare-function ngit--config-boolean-value "ngit-config" (value key &optional environment))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit--option-missing "ngit-cli" (command option))
(declare-function ngit--read-file "ngit-core" (file))
(declare-function ngit--handle-revision "ngit-log" (repo arg flags pending))
(declare-function ngit--c-hex "ngit-log" (c))
(declare-function ngit--c-flags "ngit-log" (c))
(declare-function ngit-commit "ngit-log" (hex))
(declare-function ngit-resolve-ref "ngit-rev" (repo name &optional depth))
(declare-function ngit-inspect--walk "ngit-describe" (repo args &optional require-revision))
(declare-function ngit-seq-patch-id "ngit-sequencer" (repo hex))
(declare-function ngit-patch--non-ascii-p "ngit-format-patch" (s))
(declare-function ngit-patch--bytes "ngit-patch-common" (s))
(declare-function ngit-diff-palette--fatal "ngit-diff-palette" (entry message))

(defvar ngit--commit-table)
(defvar ngit-uninteresting)
(defvar ngit-patch--version)
(defvar ngit-patch--signoff)
(defvar ngit-patch--boundary)
(defvar ngit-patch--attachment)
(defvar ngit-patch--file-name)
(defvar ngit-patch--zero-commit)
(defvar ngit-patch--signature)
(defvar ngit-patch--from-ident)
(defvar ngit-patch--force-from)
(defvar ngit-patch--extra-headers)
(defvar ngit-patch--encode-headers)
(defvar ngit-patch--prefix)
(defvar ngit-patch--suffix)
(defvar ngit-patch--reroll)
(defvar ngit-patch--name-max)
(defvar ngit-patch--mboxrd)

;;;; Options

;; Slots of the state vector.
;; 0 --add-header values, newest first   1 To: addresses, newest first
;; 2 Cc: addresses, newest first         3 --rfc value
;; 4 --subject-prefix was given          5 --signature-file
;; 6 --quiet                             7 --root
;; 8 --ignore-if-in-upstream             9 format.numbered (yes, no, or nil)
;; 10 format.outputDirectory             11 format.signature
;; 12 format.signatureFile               13 --signature or --no-signature given

(defun ngit-patch-mail-new ()
  "A fresh state vector."
  (make-vector 14 nil))

(defconst ngit-patch-mail--flags
  '("--signoff" "--zero-commit" "--quiet" "--root" "--ignore-if-in-upstream"
    "--force-in-body-from" "--encode-email-headers" "--progress" "--always")
  "Options without a value.")

(defconst ngit-patch-mail--values
  '("--to" "--cc" "--add-header" "--signature" "--signature-file" "--suffix"
    "--subject-prefix" "--reroll-count" "--filename-max-length")
  "Options that need a value.")

(defconst ngit-patch-mail--optional '("--attach" "--inline" "--from" "--rfc")
  "Options whose value may follow \"=\".")

(defun ngit-patch-mail-option-p (arg)
  "Whether ARG is an option handled here."
  (let* ((equals (string-search "=" arg)) (name (substring arg 0 equals))
         (name (if (string-prefix-p "--no-" name) (concat "--" (substring name 5)) name)))
    (or (member arg '("-s" "-q" "-v"))
        (member name ngit-patch-mail--flags)
        (member name ngit-patch-mail--values)
        (member name ngit-patch-mail--optional))))

(defun ngit-patch-mail--header (state value)
  "Record VALUE in STATE as add_header does: To: and Cc: are kept apart."
  (while (string-suffix-p "\n" value) (setq value (substring value 0 -1)))
  (let ((slot (cond ((string-prefix-p "to: " value t) 1)
                    ((string-prefix-p "cc: " value t) 2)
                    (t 0))))
    (aset state slot (cons (if (= slot 0) value (substring value 4)) (aref state slot)))))

(defun ngit-patch-mail--committer (repo)
  "REPO's committer as NAME <MAIL>."
  (let ((ident (ngit-ident repo "COMMITTER")))
    (substring ident 0 (1+ (string-search ">" ident)))))

(defun ngit-patch-mail-option (state repo arg args)
  "Apply option ARG of REPO's format-patch to STATE.
Return ARGS without a consumed value."
  (let* ((arg (or (cdr (assoc arg '(("-s" . "--signoff") ("-q" . "--quiet")
                                    ("-v" . "--reroll-count"))))
                  arg))
         (equals (string-search "=" arg))
         (value (and equals (substring arg (1+ equals))))
         (name (substring arg 0 equals))
         (off (string-prefix-p "--no-" name))
         (name (if off (concat "--" (substring name 5)) name))
         (on (not off)))
    (when (and value (or off (member name ngit-patch-mail--flags)))
      (ngit--die-with 129 "error: option `%s' takes no value" (substring arg 2 equals)))
    (when (and on (null value) (member name ngit-patch-mail--values))
      (unless args (ngit--option-missing "format-patch" name))
      (setq value (pop args)))
    (when (and off (member name '("--suffix" "--subject-prefix" "--inline" "--root" "--always")))
      (ngit--die "ngit: format-patch: unsupported argument %s" arg))
    (pcase name
      ("--signoff" (setq ngit-patch--signoff on))
      ("--zero-commit" (setq ngit-patch--zero-commit on))
      ("--quiet" (aset state 6 on))
      ("--root" (aset state 7 t))
      ("--ignore-if-in-upstream" (aset state 8 on))
      ("--force-in-body-from" (setq ngit-patch--force-from on))
      ("--encode-email-headers" (setq ngit-patch--encode-headers on))
      ("--to" (aset state 1 (and on (cons value (aref state 1)))))
      ("--cc" (aset state 2 (and on (cons value (aref state 2)))))
      ("--add-header"
       (if on (ngit-patch-mail--header state value)
         (aset state 0 nil) (aset state 1 nil) (aset state 2 nil)))
      ("--signature" (setq ngit-patch--signature value) (aset state 13 t))
      ("--signature-file" (aset state 5 value))
      ("--suffix" (setq ngit-patch--suffix value))
      ("--subject-prefix" (setq ngit-patch--prefix value) (aset state 4 t))
      ("--reroll-count" (setq ngit-patch--reroll value))
      ("--filename-max-length"
       (when (and on (not (string-match-p "\\`[-+]?[0-9]+\\'" value)))
         (ngit--die-with 129 "error: option `filename-max-length' expects a numerical value"))
       (setq ngit-patch--name-max (if on (string-to-number value) 0)))
      ((or "--attach" "--inline")
       (setq ngit-patch--boundary (and on (or value ngit-patch--version))
             ngit-patch--attachment (string= name "--attach")))
      ("--from"
       (setq ngit-patch--from-ident
             (and on (or value (ngit-patch-mail--committer repo)))))
      ("--rfc" (aset state 3 (and on (or value "RFC")))))
    args))

(defconst ngit-patch-mail-config-keys
  '("format.headers" "format.suffix" "format.to" "format.cc" "format.numbered"
    "format.attach" "format.signoff" "format.signature" "format.signaturefile"
    "format.outputdirectory" "format.from" "format.forceinbodyfrom" "format.mboxrd"
    "format.subjectprefix" "format.encodeemailheaders")
  "The settings `ngit-patch-mail-config' reads.")

(defun ngit-patch-mail-config (state repo entry)
  "Apply config ENTRY (KEY . VALUE) to STATE, as git_format_config does for REPO."
  (let* ((key (car entry)) (value (cdr entry))
         (bool (lambda () (and (ngit--config-boolean-value value key) t))))
    (when (and (not (stringp value))
               (member key '("format.suffix" "format.to" "format.cc" "format.signature"
                             "format.signaturefile" "format.outputdirectory"
                             "format.subjectprefix")))
      (require 'ngit-diff-palette)
      (ngit-diff-palette--fatal entry (format "error: missing value for '%s'" key)))
    (pcase key
      ("format.headers"
       (unless (stringp value) (ngit--die "fatal: format.headers without value"))
       (ngit-patch-mail--header state value))
      ("format.suffix" (setq ngit-patch--suffix value))
      ("format.to" (aset state 1 (cons value (aref state 1))))
      ("format.cc" (aset state 2 (cons value (aref state 2))))
      ("format.numbered"
       (aset state 9 (cond ((and (stringp value) (string= (downcase value) "auto")) nil)
                           ((funcall bool) 'yes)
                           (t 'no))))
      ("format.attach"
       (setq ngit-patch--boundary (cond ((not (stringp value)) ngit-patch--version)
                                        ((string= value "") nil)
                                        (t value))
             ngit-patch--attachment t))
      ("format.signoff" (setq ngit-patch--signoff (funcall bool)))
      ("format.signature" (aset state 11 value))
      ("format.signaturefile"
       (aset state 12 (if (string-prefix-p "~/" value) (expand-file-name value) value)))
      ("format.outputdirectory" (aset state 10 value))
      ("format.from"
       ;; A boolean selects the committer or nobody; other text is the ident.
       (setq ngit-patch--from-ident
             (let ((text (and (stringp value) (downcase value))))
               (cond ((member text '("" "false" "no" "off" "0")) nil)
                     ((or (null text) (member text '("true" "yes" "on"))
                          (string-match-p "\\`[0-9]+\\'" text))
                      (ngit-patch-mail--committer repo))
                     (t value)))))
      ("format.forceinbodyfrom" (setq ngit-patch--force-from (funcall bool)))
      ("format.mboxrd" (setq ngit-patch--mboxrd (funcall bool)))
      ("format.subjectprefix" (setq ngit-patch--prefix value))
      ("format.encodeemailheaders" (setq ngit-patch--encode-headers (funcall bool))))))

(defun ngit-patch-mail-finish (state)
  "Settle the subject prefix, headers, From: and signature from STATE."
  (let ((rfc (aref state 3)))
    (when (and rfc (not (string= rfc "")))
      (aset state 4 t)
      (setq ngit-patch--prefix
            (if (string-prefix-p "-" rfc) (concat ngit-patch--prefix " " (substring rfc 1))
              (concat rfc " " ngit-patch--prefix)))))
  (when ngit-patch--reroll
    (setq ngit-patch--prefix (concat ngit-patch--prefix " v" ngit-patch--reroll)))
  (let ((people (lambda (name list)
                  (if (null list) ""
                    (concat name ": " (mapconcat #'identity (reverse list) ",\n    ") "\n")))))
    (setq ngit-patch--extra-headers
          (concat (mapconcat (lambda (h) (concat h "\n")) (reverse (aref state 0)) "")
                  (funcall people "To" (aref state 1))
                  (funcall people "Cc" (aref state 2)))))
  (let ((from ngit-patch--from-ident))
    (when from
      (unless (string-match-p "<[^>]*>" from)
        (ngit--die "fatal: invalid ident line: %s" from))
      (setq ngit-patch--from-ident from)))
  ;; Mails are unibyte; options and settings may not be.
  (dolist (var '(ngit-patch--prefix ngit-patch--reroll ngit-patch--boundary
                 ngit-patch--from-ident ngit-patch--extra-headers))
    (when (symbol-value var) (set var (ngit-patch--bytes (symbol-value var))))))

(defun ngit-patch-mail-signature (state)
  "Choose the signature: the option, --signature-file, then the settings."
  (let ((file (or (aref state 5) (and (null (aref state 11)) (aref state 12)))))
    (cond ((aref state 13))
          (file
           (setq ngit-patch--signature
                 (condition-case err (ngit--read-file file)
                   (file-error
                    (ngit--die "fatal: unable to read signature file '%s': %s" file
                               (or (nth 2 err) "No such file or directory"))))))
          ((aref state 11) (setq ngit-patch--signature (aref state 11))))
    (when ngit-patch--signature
      (setq ngit-patch--signature (ngit-patch--bytes ngit-patch--signature)))))

;;;; Mail text

(defun ngit-patch-mail--split (ident)
  "(NAME . MAIL) of IDENT."
  (let* ((open (string-search "<" ident)) (close (and open (string-search ">" ident open))))
    (cons (string-trim (substring ident 0 open))
          (if close (substring ident (1+ open) close) ""))))

(defun ngit-patch-mail-in-body (author)
  "The in-body From: line for AUTHOR, or nil when the header names them."
  (let ((a (ngit-patch-mail--split (ngit-patch--bytes author))))
    (when (or ngit-patch--force-from
              (not (equal a (ngit-patch-mail--split ngit-patch--from-ident))))
      (concat "From: " (car a) " <" (cdr a) ">\n"))))

(defun ngit-patch-mail-multipart ()
  "The headers and preamble that open a multipart mail."
  (let ((boundary (concat "------------" ngit-patch--boundary)))
    (concat "MIME-Version: 1.0\nContent-Type: multipart/mixed; boundary=\"" boundary
            "\"\n\nThis is a multi-part message in MIME format.\n--" boundary
            "\nContent-Type: text/plain; charset=" (ngit-i18n-charset) "; format=fixed\n"
            "Content-Transfer-Encoding: 8bit\n\n")))

(defun ngit-patch-mail-part ()
  "The separator before the patch of a multipart mail (stat_sep)."
  (concat "\n--------------" ngit-patch--boundary
          "\nContent-Type: text/x-patch; name=\"" (ngit-patch--bytes ngit-patch--file-name)
          "\"\nContent-Transfer-Encoding: 8bit\nContent-Disposition: "
          (if ngit-patch--attachment "attachment" "inline")
          "; filename=\"" (ngit-patch--bytes ngit-patch--file-name) "\"\n\n"))

(defun ngit-patch-mail-quote-from (text)
  "Quote TEXT's \"From \" lines for the mboxrd format."
  (replace-regexp-in-string "^>*From " ">\\&" text t))

(defun ngit-patch-mail--trailer-p (line)
  "Whether LINE is TOKEN: VALUE, as find_separator reads it."
  (string-match-p "\\`[[:alnum:]-]+[ \t]*:" line))

(defun ngit-patch-mail--footer (lines)
  "The trailer lines that end the message LINES, or nil.
trailer.c's find_trailer_block_start: the last paragraph, not the first,
made of trailers only, or of a quarter of them with one Git writes."
  (let ((block nil) (rest (reverse lines)) (trailers 0) (others 0) (pending 0) (known nil))
    (while (and rest (string-match-p "\\`[ \t\r\v\f]*\\'" (car rest))) (setq rest (cdr rest)))
    (while (and rest (not (string-match-p "\\`[ \t\r\v\f]*\\'" (car rest))))
      (let ((line (pop rest)))
        (push line block)
        (cond ((string-prefix-p "#" line) (setq others (+ others pending) pending 0))
              ((or (string-prefix-p "Signed-off-by: " line)
                   (string-prefix-p "(cherry picked from commit " line))
               (setq trailers (1+ trailers) pending 0 known t))
              ((ngit-patch-mail--trailer-p line) (setq trailers (1+ trailers) pending 0))
              ((memq (aref line 0) '(?\s ?\t)) (setq pending (1+ pending)))
              (t (setq others (+ others 1 pending) pending 0)))))
    (setq others (+ others pending))
    (and rest (or (and known (>= (* 3 trailers) others)) (and (> trailers 0) (= others 0)))
         block)))

(defun ngit-patch-mail-signoff (repo text)
  "Add REPO's committer's Signed-off-by to mail TEXT (append_signoff)."
  (let* ((line (concat "Signed-off-by: " (ngit-patch--bytes (ngit-patch-mail--committer repo))))
         (footer (ngit-patch-mail--footer (split-string text "\n"))))
    (cond ((member line footer) text)
          (footer (concat text line "\n"))
          (t (concat text (if (string-suffix-p "\n\n" text) "" "\n") line "\n")))))

;;;; Commits already upstream

(defun ngit-patch-mail--range (repo revisions)
  "The two ends REVISIONS name in REPO as (HEX . EXCLUDED), or die."
  (let ((pending nil) (ngit--commit-table (make-hash-table :test 'equal)))
    (dolist (rev revisions)
      (let ((next (ngit--handle-revision repo rev 0 pending)))
        (unless (eq next 'not-a-rev) (setq pending next))))
    (when (and (= (length pending) 1) (= (length revisions) 1))
      ;; "format-patch X" is X..HEAD.
      (setq pending (list (cons (ngit-commit (ngit-resolve-ref repo "HEAD")) 0)
                          (cons (car (car pending)) ngit-uninteresting))))
    (mapcar (lambda (entry)
              (cons (ngit--c-hex (car entry)) (/= 0 (logand (cdr entry) ngit-uninteresting))))
            (nreverse pending))))

(defun ngit-patch-mail-upstream-filter (repo revisions single)
  "A predicate for commits of REPO whose patch the other side of REVISIONS has.
SINGLE says that one revision names a commit to list, not a range."
  (let* ((ends (and (not single) (ngit-patch-mail--range repo revisions)))
         (a (car ends)) (b (cadr ends)))
    (cond
     ((and (= (length ends) 2) (equal (car a) (car b))) (lambda (_hex) t))
     ((/= (length ends) 2) (ngit--die "fatal: need exactly one range"))
     ((eq (cdr a) (cdr b)) (ngit--die "fatal: not a range"))
     (t
      (require 'ngit-sequencer)
      (let ((ids (make-hash-table :test 'equal))
            (ngit--commit-table (make-hash-table :test 'equal)))
        (dolist (c (ngit-inspect--walk
                    repo (list "--no-merges" (concat (if (cdr a) "" "^") (car a))
                               (concat (if (cdr b) "" "^") (car b)) "--")))
          (let ((id (ngit-seq-patch-id repo (ngit--c-hex c)))) (when id (puthash id t ids))))
        (lambda (hex)
          (let ((id (ngit-seq-patch-id repo hex))) (and id (gethash id ids)))))))))

(provide 'ngit-format-patch-mail)

;;; ngit-format-patch-mail.el ends here
