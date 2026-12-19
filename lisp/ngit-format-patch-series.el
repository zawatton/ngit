;;; ngit-format-patch-series.el --- format-patch series options -*- lexical-binding: t; -*-

;;; Commentary:

;; builtin/log.c cmd_format_patch options that shape the whole series:
;; threading (--thread, format.thread, --in-reply-to, with log-tree.c
;; log_write_email_headers), --start-number, --numbered-files, and --base /
;; format.useAutoBase (ngit-format-patch-base).  Loaded only when one of them
;; is in effect; ngit-format-patch keeps their state in one vector so that
;; ordinary runs load none of this.

;;; Code:

(defvar ngit-diff-format--line-prefix)
(declare-function ngit-ident "ngit-commit" (repo who))
(declare-function ngit--config-boolean-value "ngit-config" (value key &optional environment))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit--option-missing "ngit-cli" (command option))
(declare-function ngit-patch-base-info "ngit-format-patch-base" (repo base-option auto-base hexes))
(declare-function ngit-patch-base-insert "ngit-format-patch-base" (mail info tail))
(declare-function ngit-patch--signature-text "ngit-format-patch" ())
(declare-function ngit-patch--tail "ngit-format-patch" ())

(defun ngit-patch-thread--email (repo)
  "The committer e-mail of REPO, as git_committer_info(IDENT_NO_NAME)."
  (let* ((ident (ngit-ident repo "COMMITTER"))
         (open (string-match "<" ident))
         (close (and open (string-match ">" ident open))))
    (if close (substring ident (1+ open) close) "")))

(defun ngit-patch-thread--message-id (base time email)
  "builtin/log.c gen_message_id: BASE.TIME.git.EMAIL, without brackets.
TIME is the wall clock (time(NULL)), not the commit dates."
  (format "%s.%d.git.%s" base time email))

(defun ngit-patch-thread--clean (id)
  "builtin/log.c clean_message_id: strip leading blanks and `<', trailing
blanks and `>'."
  (let ((a 0) (z nil) (i 0) (n (length id)))
    (while (and (< a n) (memq (aref id a) '(?\s ?\t ?\n ?\r ?\f ?\v ?<)))
      (setq a (1+ a)))
    (setq i a)
    (while (< i n)
      (unless (memq (aref id i) '(?\s ?\t ?\n ?\r ?\f ?\v ?>)) (setq z i))
      (setq i (1+ i)))
    (unless z (ngit--die "fatal: insane in-reply-to: %s" id))
    (substring id a (1+ z))))

(defun ngit-patch-thread--config (value)
  "git_format_config format.thread: deep, shallow, or a boolean (true is
shallow, false unsets)."
  (let ((v (and (stringp value) (downcase value))))
    (cond ((not (stringp value)) 'shallow)
          ((string= v "deep") 'deep)
          ((string= v "shallow") 'shallow)
          ((ngit--config-boolean-value value "format.thread") 'shallow)
          (t nil))))

(defun ngit-patch-thread--next-refs (refs previous mode cover nr)
  "Return the reference list for the next mail after PREVIOUS.
REFS is ref_message_ids, oldest first; NR is the mail's rev.nr.
cmd_format_patch: deep threading appends every previous Message-ID;
shallow threading keeps only the first one, except that with a cover
letter the mail numbered 1 still appends the cover's."
  (cond ((null previous) refs)
        ((and (eq mode 'shallow) refs (or (not cover) (> nr 1))) refs)
        (t (append refs (list previous)))))

(defun ngit-patch-thread--headers (mail id refs &optional prefix)
  "Insert Message-ID ID and In-Reply-To/References from REFS into MAIL.
PREFIX is the --line-prefix text; Git leaves it out before References.
log-tree.c log_write_email_headers prints them after the From line."
  (let ((at (string-match "\n" mail)))
    (if (not at) mail
      (setq at (1+ at))
      (concat (substring mail 0 at)
              (if id (concat prefix "Message-ID: <" id ">\n") "")
              (if refs
                  (concat prefix "In-Reply-To: <" (car (last refs)) ">\n"
                          "References: <" (mapconcat #'identity refs ">\n\t<") ">\n")
                "")
              (substring mail at)))))

;;;; Series state

;; Slots of the vector ngit-format-patch keeps for these options.
;; 0 thread mode (nil, shallow, deep)   1 thread set on the command line
;; 2 --in-reply-to                      3 --start-number
;; 4 --numbered-files                   5 --base value ("auto" or a name)
;; 6 --base/--no-base given             7 format.useAutoBase (always, whenable)
;; 8 ref_message_ids, oldest first      9 the last Message-ID
;; 10 time(NULL)                        11 committer e-mail
;; 12 print_bases information           13 a cover letter is written

(defun ngit-patch-series-new ()
  "A fresh series state vector."
  (let ((v (make-vector 14 nil))) (aset v 3 1) v))

(defun ngit-patch-series-option (series arg args)
  "Record option ARG in SERIES; return ARGS without a consumed value."
  (let ((value nil) (name arg))
    (when (string-match "\\`\\(--[^=]+\\)=" arg)
      (setq name (match-string 1 arg) value (substring arg (match-end 0))))
    (when (and (null value) (member name '("--in-reply-to" "--start-number" "--base")))
      (unless args (ngit--option-missing "format-patch" name))
      (setq value (pop args)))
    (cond
     ((and (string= name "--thread") (member value '(nil "shallow")))
      (aset series 0 'shallow) (aset series 1 t))
     ((and (string= name "--thread") (equal value "deep"))
      (aset series 0 'deep) (aset series 1 t))
     ((and (string= arg "--no-thread")) (aset series 0 nil) (aset series 1 t))
     ((string= name "--in-reply-to") (aset series 2 value))
     ((string= name "--start-number")
      ;; OPT_INTEGER: strtol over the whole value; cmd_format_patch then
      ;; turns a negative number into 1.
      (unless (string-match-p "\\`[ \t\n\v\f\r]*[-+]?[0-9]+\\'" value)
        (ngit--die-with 129 "error: option `start-number' expects a numerical value"))
      (let ((n (string-to-number (string-trim-left value)))) (aset series 3 (if (< n 0) 1 n))))
     ((string= arg "--no-start-number") (aset series 3 0))
     ((string= arg "--no-in-reply-to") (aset series 2 nil))
     ((string= arg "--numbered-files") (aset series 4 t))
     ((string= arg "--no-numbered-files") (aset series 4 nil))
     ((string= name "--base") (aset series 5 value) (aset series 6 t))
     ((string= arg "--no-base") (aset series 5 nil) (aset series 6 t))
     (t (ngit--die "ngit: format-patch: unsupported argument %s" arg)))
    args))

(defun ngit-patch-series-config (series key value)
  "Apply config KEY (format.thread or format.useautobase) VALUE to SERIES.
The command line wins: cmd_format_patch parses it after the config."
  (cond
   ((string= key "format.thread")
    (unless (aref series 1) (aset series 0 (ngit-patch-thread--config value))))
   ((not (aref series 6))
    ;; format.useAutoBase: whenAble, or a boolean (true is always).
    (aset series 7 (cond ((and (stringp value) (string= (downcase value) "whenable")) 'whenable)
                         ((ngit--config-boolean-value value "format.useautobase") 'always)))))
  series)

(defun ngit-patch-series-prepare (series repo hexes cover)
  "Resolve SERIES for the commits HEXES of REPO, COVER when one is written."
  (aset series 13 cover)
  (when (and hexes (or (aref series 5) (aref series 7)))
    (require 'ngit-format-patch-base)
    (aset series 12 (ngit-patch-base-info repo (aref series 5) (aref series 7) hexes)))
  ;; cmd_format_patch: ref_message_ids starts with --in-reply-to.
  (when (aref series 2) (aset series 8 (list (ngit-patch-thread--clean (aref series 2)))))
  (when (aref series 0)
    (aset series 10 (floor (float-time)))
    (aset series 11 (ngit-patch-thread--email repo))))

(defun ngit-patch-series-cover (series mail)
  "The cover letter MAIL with the SERIES base information and headers."
  (when (aref series 12) (setq mail (ngit-patch-base-insert mail (aref series 12)
                                                             (ngit-patch--signature-text))))
  (when (aref series 0)
    (aset series 9 (ngit-patch-thread--message-id "cover" (aref series 10) (aref series 11))))
  (if (or (aref series 9) (aref series 8))
      (ngit-patch-thread--headers mail (aref series 9) (aref series 8))
    mail))

(defun ngit-patch-series-mail (series mail hex nr first)
  "Patch MAIL for commit HEX numbered NR, with the SERIES headers.
FIRST is non-nil for the first patch, which carries the base information
when there is no cover letter (print_bases runs once)."
  (when (and first (aref series 12) (not (aref series 13)))
    (setq mail (ngit-patch-base-insert mail (aref series 12) (ngit-patch--tail))))
  (when (aref series 0)
    (aset series 8 (ngit-patch-thread--next-refs
                    (aref series 8) (aref series 9) (aref series 0) (aref series 13) nr))
    (aset series 9 (ngit-patch-thread--message-id hex (aref series 10) (aref series 11))))
  (if (or (aref series 9) (aref series 8))
      (ngit-patch-thread--headers mail (aref series 9) (aref series 8)
                                  ngit-diff-format--line-prefix)
    mail))

(provide 'ngit-format-patch-series)

;;; ngit-format-patch-series.el ends here
