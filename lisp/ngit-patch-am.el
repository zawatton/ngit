;;; ngit-patch-am.el --- Mailbox application driver -*- lexical-binding: t; -*-

;;; Commentary:

;; Port of builtin/am.c.  The session lives in rebase-apply as git's does,
;; so either program can continue what the other began.  Refused: --rebasing
;; (git rebase's own use) and --gpg-sign.

;;; Code:

(require 'ngit-patch)
;; am resolves, resets and merges through the sequencer; apply no longer
;; loads it for us.
(require 'ngit-sequencer)
(require 'ngit-mailinfo)

(declare-function ngit-diff-palette--fatal "ngit-diff-palette" (entry message))
(declare-function ngit-patch-mail--footer "ngit-format-patch-mail" (lines))
(declare-function ngit-editor-run "ngit-editor" (repo file))
(declare-function ngit--config-pager-tty-p "ngit-config" (fd))
(defvar ngit-merge-no-directory-renames)
(defvar ngit-merge-recursive-order)
(defvar ngit-merge-verbosity)
(defvar ngit-merge-skip-conflict-tree)

;;;; Session state

(defconst ngit-am--quoted-cr-actions '(("strip" . strip) ("nowarn" . nowarn) ("warn" . warn)))

(defvar ngit-am--state nil "The session's properties, as struct am_state.")
(declare-function ngit-rebase-sign-key "ngit-sequencer" (value))
(defvar ngit-am-allow-rebase nil
  "Non-nil when rebase resumes its apply-backend mail series.")

(defun ngit-am--get (key) (plist-get ngit-am--state key))
(defun ngit-am--set (key value) (setq ngit-am--state (plist-put ngit-am--state key value)))

(defun ngit-patch--am-dir (repo) (expand-file-name "rebase-apply" (ngit-repo-gitdir repo)))

(defun ngit-am--file (repo name) (expand-file-name name (ngit-patch--am-dir repo)))

(defun ngit-am--shown (repo name)
  "The path of state file NAME as git prints it."
  (ngit-hook-path-arg repo (if name (ngit-am--file repo name) (ngit-patch--am-dir repo))))

(defun ngit-am--read (repo name)
  "The contents of state file NAME, or nil."
  (let ((file (ngit-am--file repo name))) (and (file-exists-p file) (ngit--read-file file))))

(defun ngit-am--value (repo name)
  "The contents of state file NAME without the blanks around them, or \"\"."
  (string-trim (or (ngit-am--read repo name) "")))

(defun ngit-am--unlink (repo name)
  (let ((file (ngit-am--file repo name))) (when (file-exists-p file) (ngit-delete-file file))))

(defun ngit-patch--am-write (repo name data)
  (ngit-write-file (ngit-am--file repo name) data))

(defun ngit-am--head (repo)
  "The commit HEAD names now, or nil."
  (aset repo 4 nil)
  (ngit-resolve-ref repo "HEAD"))

(defun ngit-am--head-tree (repo)
  (let ((head (ngit-am--head repo))) (and head (ngit-seq-tree repo head))))

(defun ngit-am--say (&rest strings)
  (unless (ngit-am--get :quiet) (apply #'ngit--emit strings)))

(defun ngit-am--subject ()
  (if ngit-am-allow-rebase
      (car (split-string (ngit-am--get :msg) "\n"))
    (ngit-patch--subject (ngit-am--get :msg))))

(defun ngit-am--dequote (text)
  "The words of TEXT, quoted as `ngit-seq-sq-quote' does, or `bad'."
  (let ((pos 0) (n (length text)) (words nil) (word nil) (bad nil))
    (while (and (not bad) (< pos n))
      (let ((c (aref text pos)))
        (cond
         ((memq c '(?\s ?\t ?\n)) (when word (push word words)) (setq word nil pos (1+ pos)))
         ((= c ?\')
          (let ((end (ngit--byte-pos text ?\' (1+ pos))))
            (if (not end) (setq bad t)
              (setq word (concat word (substring text (1+ pos) end)) pos (1+ end)))))
         ((and (= c ?\\) (< (1+ pos) n) (memq (aref text (1+ pos)) '(?\' ?!)))
          (setq word (concat word (substring text (1+ pos) (+ pos 2))) pos (+ pos 2)))
         (t (setq bad t)))))
    (if bad 'bad (nreverse (if word (cons word words) words)))))

(defun ngit-am--load-author (repo)
  "Read the author script into the state (read_am_author_script)."
  (let* ((script (ngit-am--read repo "author-script")) (values nil) (errors nil)
         (names '("GIT_AUTHOR_NAME" "GIT_AUTHOR_EMAIL" "GIT_AUTHOR_DATE"))
         (fail (lambda () (ngit--die "%sfatal: could not parse author script"
                                     (mapconcat (lambda (e) (concat "error: " e "\n")) (nreverse errors) "")))))
    (when script
      ;; As in git, a name may go over line ends; a value ends at one.
      (let ((at 0))
        (while (< at (length script))
          (let* ((eq (string-search "=" script at))
                 (end (or (string-search "\n" script (or eq at)) (length script)))
                 (value (and eq (ngit-am--dequote (substring script (1+ eq) end)))))
            (when (or (not eq) (not (consp value)) (cdr value))
              (push (if eq (format "unable to dequote value of '%s'" (substring script at eq))
                      (format "no key present in '%s'" (substring script at end)))
                    errors)
              (funcall fail))
            (push (cons (substring script at eq) (car value)) values)
            (setq at (1+ end)))))
      (let ((seen nil))
        (dolist (value (reverse values))
          (cond ((not (member (car value) names)) (push (format "unknown variable '%s'" (car value)) errors))
                ((member (car value) seen) (push (format "'%s' already given" (car value)) errors)))
          (push (car value) seen)))
      (dolist (name names)
        (unless (assoc name values) (push (format "missing '%s'" name) errors)))
      (when errors (funcall fail)))
    (ngit-am--set :author (and script
                               (vector (cdr (assoc "GIT_AUTHOR_NAME" values))
                                       (cdr (assoc "GIT_AUTHOR_EMAIL" values)) nil
                                       (cdr (assoc "GIT_AUTHOR_DATE" values)))))))

(defun ngit-am--load (repo)
  "Read the session from disk (am_load)."
  (let ((flag (lambda (name) (string= (ngit-am--value repo name) "t")))
        (opts (ngit-am--dequote (ngit-am--value repo "apply-opt"))))
    (ngit-am--set :cur (string-to-number (ngit-am--value repo "next")))
    (ngit-am--set :last (string-to-number (ngit-am--value repo "last")))
    (ngit-am--load-author repo)
    (ngit-am--set :msg (ngit-am--read repo "final-commit"))
    (ngit-am--set :threeway (funcall flag "threeway"))
    (ngit-am--set :quiet (funcall flag "quiet"))
    (ngit-am--set :signoff (funcall flag "sign"))
    (ngit-am--set :utf8 (funcall flag "utf8"))
    (ngit-am--set :message-id (funcall flag "messageid"))
    (ngit-am--set :keep (cdr (assoc (ngit-am--value repo "keep") '(("t" . t) ("b" . brackets)))))
    (ngit-am--set :scissors (cdr (assoc (ngit-am--value repo "scissors") '(("t" . t) ("f" . no)))))
    (ngit-am--set :quoted-cr
                  (let ((value (ngit-am--value repo "quoted-cr")))
                    (unless (string= value "")
                      (or (cdr (assoc value ngit-am--quoted-cr-actions))
                          (ngit--die "fatal: could not parse %s" (ngit-am--shown repo "quoted-cr"))))))
    (ngit-am--set :rerere (and (file-exists-p (ngit-am--file repo "rerere-autoupdate"))
                               (if (funcall flag "rerere-autoupdate") t 'no)))
    (when (eq opts 'bad)
      (ngit--die "fatal: could not parse %s" (ngit-am--shown repo "apply-opt")))
    (ngit-am--set :apply-opts opts)
    (when (and (file-exists-p (ngit-am--file repo "rebasing"))
               (not ngit-am-allow-rebase))
      (ngit--die "ngit: am: cannot continue a session of git rebase --apply"))))

(defun ngit-patch--am-state (repo mails)
  "Begin a session for MAILS (am_setup)."
  (let ((n 0) (head (ngit-am--head repo)) (flag (lambda (key) (if (ngit-am--get key) "t\n" "f\n"))))
    (dolist (mail mails)
      (setq n (1+ n))
      (ngit-patch--am-write repo (format "%04d" n) mail))
    (dolist (pair
             (list (cons "threeway" (funcall flag :threeway)) (cons "quiet" (funcall flag :quiet))
                   (cons "sign" (funcall flag :signoff)) (cons "utf8" (funcall flag :utf8))
                   (cons "keep" (pcase (ngit-am--get :keep) ('t "t\n") ('brackets "b\n") (_ "f\n")))
                   (cons "messageid" (funcall flag :message-id))
                   (cons "scissors" (pcase (ngit-am--get :scissors) ('t "t\n") ('no "f\n") (_ "")))
                   (cons "quoted-cr" (let ((action (car (rassq (ngit-am--get :quoted-cr)
                                                               ngit-am--quoted-cr-actions))))
                                       (if action (concat action "\n") "")))
                   (cons "apply-opt" (if (ngit-am--get :apply-opts)
                                         (concat (mapconcat (lambda (o) (concat " " (ngit-seq-sq-quote o)))
                                                            (ngit-am--get :apply-opts) "")
                                                 "\n")
                                       ""))
                   (cons "applying" "")
                   (cons "abort-safety" (if head (concat head "\n") ""))))
      (ngit-patch--am-write repo (car pair) (cdr pair)))
    (when (ngit-am--get :rerere)
      (ngit-patch--am-write repo "rerere-autoupdate" (if (eq (ngit-am--get :rerere) t) "t\n" "f\n")))
    (if head (ngit--merge-write repo "ORIG_HEAD" (concat head "\n"))
      (ngit-ref-delete-state repo "ORIG_HEAD"))
    (ngit-patch--am-write repo "next" "1\n")
    (ngit-patch--am-write repo "last" (format "%d\n" n))
    (ngit-am--set :cur 1)
    (ngit-am--set :last n)))

(defun ngit-am--next (repo)
  "Move on to the next mail (am_next)."
  (let ((head (ngit-am--head repo)))
    (dolist (key '(:author :msg)) (ngit-am--set key nil))
    (dolist (name '("author-script" "final-commit" "original-commit")) (ngit-am--unlink repo name))
    (ngit-ref-delete-state repo "REBASE_HEAD")
    (ngit-patch--am-write repo "abort-safety" (if head (concat head "\n") ""))
    (ngit-am--set :cur (1+ (ngit-am--get :cur)))
    (ngit-patch--am-write repo "next" (format "%d\n" (ngit-am--get :cur)))))

(defun ngit-am--destroy (repo)
  (ngit-worktree-delete-directory (ngit-patch--am-dir repo)))

;;;; Input

(defun ngit-am--input (file shown)
  "The contents of FILE, or of standard input for \"-\"; SHOWN names it."
  (cond ((string= file "-") (ngit-native-read-stdin))
        ((file-readable-p file) (ngit--read-file (expand-file-name file)))
        (t (ngit--die "fatal: could not open '%s' for reading: %s" shown
                      (if (file-exists-p file) "Permission denied" "No such file or directory")))))

(defun ngit-am--maildir-less-p (a b)
  "maildir_filename_cmp: order file names A and B, digits by value."
  (let ((i 0) (j 0) (result nil))
    (while (and (not result) (< i (length a)) (< j (length b)))
      (if (and (<= ?0 (aref a i) ?9) (<= ?0 (aref b j) ?9))
          (let ((x (progn (string-match "[0-9]+" a i) (match-string 0 a))) y)
            (setq i (match-end 0))
            (string-match "[0-9]+" b j)
            (setq y (match-string 0 b) j (match-end 0))
            (let ((p (string-to-number x)) (q (string-to-number y)))
              (unless (= p q) (setq result (if (< p q) 'less 'more)))))
        (unless (= (aref a i) (aref b j)) (setq result (if (< (aref a i) (aref b j)) 'less 'more)))
        (setq i (1+ i) j (1+ j))))
    (if result (eq result 'less) (and (>= i (length a)) (< j (length b))))))

(defun ngit-am--split (file shown keep-cr mboxrd)
  "The mails of mailbox or Maildir FILE, which messages call SHOWN."
  (let ((fail (lambda (fmt &rest args)
                (ngit--die "error: %s\nerror: cannot split patches from %s\nfatal: Failed to split patches."
                           (apply #'format fmt args) shown))))
    (cond
     ((string= file "-") (ngit-mailsplit (ngit-am--input "-" "-") keep-cr mboxrd))
     ((not (file-exists-p file))
      (ngit--die "error: cannot stat %s: No such file or directory\nfatal: Failed to split patches." shown))
     ((file-directory-p file)
      (let ((names nil))
        (dolist (sub '("cur" "new"))
          (let ((dir (expand-file-name sub file)))
            (when (file-directory-p dir)
              (dolist (name (directory-files dir))
                (unless (string-prefix-p "." name) (push (concat sub "/" name) names))))))
        (mapcan (lambda (name)
                  (let ((data (ngit--read-file (expand-file-name name file))))
                    (when (string= data "")
                      (funcall fail "cannot read mail %s/%s: Success" shown name))
                    (ngit-mailsplit data keep-cr mboxrd t)))
                (sort names #'ngit-am--maildir-less-p))))
     (t (let ((mails (ngit-mailsplit (ngit-am--input file shown) keep-cr mboxrd)))
          (or mails (funcall fail "empty mbox: '%s'" shown)))))))

(defun ngit-am--mails (repo files format keep-cr)
  "The mails of FILES in FORMAT, nil to detect it (split_mail)."
  (when (member "" files)
    (ngit--die "fatal: could not open '' for reading: No such file or directory"))
  (let* ((top (ngit-repo-toplevel repo))
         (prefix (and top (file-relative-name default-directory top)))
         (prefix (if (or (null prefix) (equal prefix "./") (string-prefix-p "../" prefix))
                     "" (concat prefix "/")))
         (shown (lambda (f) (if (file-name-absolute-p f) f (concat prefix f))))
         ;; An explicit "-" is prefixed like any other relative mailbox name.
         (prefixed-dash (and (not (equal prefix "")) (member "-" files)))
         (path (lambda (f) (if (and prefixed-dash (equal f "-")) "./-" f)))
         (convert (lambda (files function)
                    (mapcar (lambda (f)
                              (let ((name (funcall shown f)))
                                (condition-case err
                                    (funcall function (ngit-am--input (funcall path f) name))
                                  (ngit-fatal
                                   (ngit--die "%s\nerror: could not parse patch '%s'\nfatal: Failed to split patches."
                                              (cadr err) name)))))
                            files))))
    (unless format
      (let ((first (funcall path (car files))))
        (setq format (if (or (null first) (equal first "-") (file-directory-p first)) 'mbox
                       (ngit-mailsplit-format (ngit-am--input first (funcall shown (car files))))))))
    (pcase format
      ('nil (ngit--die-with 128 "Patch format detection failed."))
      ((or 'mbox 'mboxrd)
       (mapcan (lambda (f) (ngit-am--split (funcall path f) (funcall shown f) keep-cr (eq format 'mboxrd)))
               (or files (list "-"))))
      ('stgit (funcall convert (or files '("-")) #'ngit-mailsplit-stgit))
      ('hg (funcall convert (or files '("-")) #'ngit-mailsplit-hg))
      (_
       (when (or (null files) (cdr files))
         (ngit--die "error: Only one StGIT patch series can be applied at once\nfatal: Failed to split patches."))
       (let ((dir (file-name-directory (car files))))
         (funcall convert
                  (mapcar (lambda (line) (concat (or dir "./") line))
                          (seq-remove (lambda (line) (string-prefix-p "#" line))
                                      (split-string (string-remove-suffix
                                                     "\n" (ngit-am--input (funcall path (car files))
                                                                    (funcall shown (car files))))
                                                    "\n")))
                  #'ngit-mailsplit-stgit))))))

;;;; Mails

(defun ngit-patch--am-mailinfo (repo mail)
  "Parse MAIL under the session's options and REPO's mailinfo.* settings."
  (let ((cr nil) (scissors (ngit-am--get :scissors)) info)
    (dolist (entry (ngit-config-entries repo))
      (when (string= (car entry) "mailinfo.quotedcr")
        (unless (setq cr (cdr (assoc (cdr entry) ngit-am--quoted-cr-actions)))
          (require 'ngit-diff-palette)
          (ngit-diff-palette--fatal
           entry (format "error: bad action '%s' for 'mailinfo.quotedcr'" (cdr entry))))))
    (defvar ngit-mailinfo--target)
    (setq ngit-mailinfo--target (ngit-i18n-commit-encoding repo))
    (setq info (ngit-mailinfo mail (if scissors (eq scissors t)
                                     (ngit-config-bool repo "mailinfo.scissors" nil))
                              (or (ngit-am--get :quoted-cr) cr)
                              (or (ngit-am--get :keep) (and ngit-am-allow-rebase t))
                              (ngit-am--get :message-id) (not (ngit-am--get :utf8))))
    (when (and (aref info 6) (not (aref info 7)))
      (ngit-native-write-stderr
       "warning: Patch sent with format=flowed; space at the end of lines might be lost.\n"))
    info))

(defun ngit-am--signoff (repo)
  "Add the committer's Signed-off-by to the message (append_signoff)."
  (require 'ngit-format-patch-mail)
  (let* ((ident (ngit-ident repo "COMMITTER"))
         (line (concat "Signed-off-by: "
                       (ngit-patch--bytes (substring ident 0 (1+ (string-search ">" ident))))))
         (text (ngit-am--get :msg)) footer)
    (unless (or (string= text "") (string-suffix-p "\n" text)) (setq text (concat text "\n")))
    (setq footer (ngit-patch-mail--footer (split-string text "\n")))
    (ngit-am--set
     :msg
     (cond ((or (string= text (concat line "\n")) (equal (car (last footer)) line)) text)
           (footer (concat text line "\n"))
           (t (concat text (cond ((string= text "") "\n\n") ((string= text "\n") "\n")
                                 ((string-suffix-p "\n\n" text) "") (t "\n"))
                      line "\n"))))))

(defun ngit-am--save-message (repo name email date message)
  (ngit-am--set :author (vector name email nil date))
  (ngit-am--set :msg message)
  (when (ngit-am--get :signoff) (ngit-am--signoff repo))
  (ngit-patch--am-write
   repo "author-script"
   (concat "GIT_AUTHOR_NAME=" (ngit-seq-sq-quote name)
           "\nGIT_AUTHOR_EMAIL=" (ngit-seq-sq-quote email)
           "\nGIT_AUTHOR_DATE=" (ngit-seq-sq-quote date) "\n"))
  (ngit-patch--am-write repo "final-commit" (ngit-am--get :msg))
  t)

(defun ngit-am--parse-rebase (repo mail)
  "Read the format-patch mail in a rebase queue, using the original commit."
  (require 'ngit-rebase-apply-state)
  (let* ((hex (and (string-match "\\`From \\([0-9a-f]+\\) " mail)
                   (match-string 1 mail)))
         (commit (and hex (ngit-seq-commit-object repo hex))))
    (unless commit (ngit--die "fatal: could not parse patch"))
    (let ((author (ngit-rebase-apply-state-author commit)))
      (ngit-patch--am-write repo "patch" (ngit-rebase-apply-state--patch mail))
      (ngit-patch--am-write repo "original-commit" (concat hex "\n"))
      (ngit--merge-write repo "REBASE_HEAD" (concat hex "\n"))
      (ngit-am--save-message repo (aref author 0) (aref author 1) (aref author 2)
                             (ngit--c-message commit)))))

(defun ngit-am--parse (repo mail)
  "Set the state up from MAIL; return nil when it is to be skipped (parse_mail)."
  (let* ((info (ngit-patch--am-mailinfo repo mail)) (name (or (aref info 0) ""))
         (email (or (aref info 1) "")) (date (or (aref info 3) ""))
         (line (lambda (label value)
                 (if value (mapconcat (lambda (one) (concat label (substring one 0 (ngit--byte-pos one 0 0)) "\n"))
                                      (split-string value "\n") "")
                   ""))))
    (ngit-patch--am-write repo "msg" (aref info 4))
    (ngit-patch--am-write repo "patch" (aref info 5))
    (ngit-patch--am-write
     repo "info" (concat (funcall line "Author: " (aref info 0)) (funcall line "Email: " (aref info 1))
                         (funcall line "Subject: " (aref info 2)) (funcall line "Date: " (aref info 3))
                         "\n"))
    (when (aref info 7) (ngit--die "fatal: could not parse patch"))
    ;; Pine keeps its own data in a mail of this name.
    (unless (string= name "Mail System Internal Data")
      (ngit-am--save-message repo name email date
                             (ngit-stripspace
                              (concat (or (aref info 2) "") "\n\n" (aref info 4)))))))


(defun ngit-patch--am-date-ident (info)
  "The author ident of mail INFO, (NAME EMAIL SUBJECT DATE)."
  (let* ((name (or (aref info 0) "")) (email (or (aref info 1) "")) (date (if (ngit-am--get :ignore-date) "" (or (aref info 3) "")))
         (case-fold-search nil))
    (when (string= name "") (ngit--die "fatal: empty ident name (for <%s>) not allowed" email))
    (when (string-match-p ngit-commit-ident-crud (concat name "\n" email))
      (require 'ngit-editor)
      (let ((clean (ngit-editor-ident-clean name)))
        (when (string= clean "")
          (ngit--die "fatal: name consists only of disallowed characters: %s" name))
        (setq name clean email (ngit-editor-ident-clean email))))
    (concat
     name " <" email "> "
     (cond
      ((string= date "") (ngit--now-date))
      ((string-match
        (concat "\\`\\(?:[A-Z][a-z][a-z], \\)?\\([0-9][0-9]?\\) \\([A-Z][a-z][a-z]\\) \\([0-9]\\{4\\}\\)"
                " \\([0-9][0-9]\\):\\([0-9][0-9]\\):\\([0-9][0-9]\\) \\([-+]\\)\\([0-9][0-9]\\)\\([0-9][0-9]\\)\\(?: [^0-9]*\\)?\\'")
        date)
       (let* ((n (lambda (i) (string-to-number (match-string i date))))
              (month (seq-position (append ngit--months nil) (match-string 2 date) #'string=))
              (tz (concat (match-string 7 date) (match-string 8 date) (match-string 9 date))))
         (if (null month) (ngit--die "fatal: invalid date format: %s" date)
           (concat (number-to-string
                    (- (+ (* 86400 (ngit--days-from-civil (funcall n 3) (1+ month) (funcall n 1)))
                          (* 3600 (funcall n 4)) (* 60 (funcall n 5)) (funcall n 6))
                       (* (if (string-prefix-p "-" tz) -1 1)
                          (+ (* 3600 (funcall n 8)) (* 60 (funcall n 9))))))
                   " " tz))))
      (t (ngit--parse-date date))))))

;;;; Applying

(defun ngit-am--index-changes (repo)
  "The paths where the index differs from HEAD."
  (let ((paths nil))
    (dolist (change (ngit-diff-tree-index repo (ngit-am--head-tree repo)))
      (unless (equal (car paths) (aref change 0)) (push (aref change 0) paths)))
    (nreverse paths)))

(defun ngit-am--patch-empty-p (repo) (member (ngit-am--read repo "patch") '(nil "")))

(defun ngit-am--stop (repo)
  "Tell how to go on after a problem, and exit (die_user_resolve)."
  (if ngit-am-allow-rebase
      (ngit-seq-hint
       repo
       (concat "Resolve all conflicts manually, mark them as resolved with\n"
               "\"git add/rm <conflicted_files>\", then run \"git rebase --continue\".\n"
               "You can instead skip this commit: run \"git rebase --skip\".\n"
               "To abort and get back to the state before \"git rebase\", run \"git rebase --abort\".")
       "mergeConflict")
    (let ((command (if (ngit-am--get :interactive) "git am -i" "git am")))
      (ngit-seq-hint
       repo
       (or (ngit-am--get :resolvemsg)
           (concat "When you have resolved this problem, run \"" command " --continue\".\n"
                   "If you prefer to skip this patch, run \"" command " --skip\" instead.\n"
                   (if (and (ngit-config-bool repo "advice.amWorkDir" t) (ngit-am--patch-empty-p repo)
                            (not (ngit-am--index-changes repo)))
                       (concat "To record the empty patch as an empty commit, run \"" command
                               " --allow-empty\".\n")
                     "")
                   "To restore the original branch and stop patching, run \"" command " --abort\"."))
       "mergeConflict")))
  (ngit--die-with (if ngit-am-allow-rebase 1 128) ""))

(defun ngit-am--apply (repo patch options quiet)
  "Run git apply with OPTIONS on PATCH; return t when it applied.
QUIET drops what it has to say."
  (condition-case err
      ;; The result is nil when there was nothing but an index to write.
      (memq (ngit-cmd-apply repo (append (ngit-am--get :apply-opts) options (and quiet '("--quiet"))
                                         (list "--" (ngit-am--shown repo "patch")))
                            patch)
            '(nil 0))
    (ngit-fatal
     (let ((message (or (cadr err) "")))
       ;; What kills git apply kills git am as well.
       (when (string-prefix-p "fatal: " message) (signal (car err) (cdr err)))
       (unless (or quiet (string= message "")) (ngit-native-write-stderr (concat message "\n")))
       nil))))

(defun ngit-am--forget-index (repo) (aset repo 6 nil) (aset repo 7 nil))

(defun ngit-am--index-tree (repo &optional save)
  "Write the index tree and, with SAVE, persist the rebuilt cache tree."
  (let* ((index (ngit-read-index repo))
         (entries (aref index 0))
         (root (ngit-ct-new))
         (tree (ngit-ct-update repo root entries)))
    (when save (ngit-write-index repo index entries root))
    tree))

(defun ngit-am--threeway (repo patch)
  "Merge PATCH by the blobs it names; return t on success (fall_back_threeway)."
  (let* ((file (ngit-am--file repo "patch-merge-index")) (ours (ngit-am--head-tree repo))
         (error (lambda (text) (ngit-native-write-stderr (concat "error: " text "\n")) nil))
         base theirs)
    (if (not (ngit-am--apply repo patch (list (concat "--build-fake-ancestor=" file)) nil))
        (funcall error "could not build fake ancestor")
      (unwind-protect
          (let ((process-environment (cons (concat "GIT_INDEX_FILE=" file) process-environment)))
            (ngit-am--forget-index repo)
            (setq base (ngit-am--index-tree repo))
            (ngit-am--say "Using index info to reconstruct a base tree...\n")
            (dolist (change (ngit-diff-tree-index repo ours))
              (when (memq (aref change 1) '(?A ?M))
                (ngit-am--say (string (aref change 1)) "\t" (ngit-quote-path (aref change 0)) "\n")))
            (when (ngit-am--apply repo patch '("--cached") nil)
              (ngit-am--forget-index repo)
              (setq theirs (ngit-am--index-tree repo t))))
        (ngit-am--forget-index repo))
      (if (not theirs)
          (funcall error (concat "Did you hand edit your patch?\n"
                                 "It does not apply to blobs recorded in its index."))
        (ngit-am--say "Falling back to patching base and 3-way merge...\n")
        (let* ((ngit-merge-verbosity (ngit-config-int repo "merge.verbosity" 2))
               (_verbose
                (when (and (>= ngit-merge-verbosity 5) (not (ngit-am--get :quiet)))
                  (let ((head (ngit-am--head repo)))
                    (when head
                      (require 'ngit-branch)
                      (ngit-am--say "Merging:\n" (ngit-abbrev repo head) " " (ngit--subject-of repo head)
                                    "\nvirtual " (ngit-am--subject)
                                    "\nfound 1 common ancestor:\nvirtual " (ngit-hex base) "\n")))))
               (ngit-merge-ancestor-label "constructed merge base")
               (ngit-merge-recursive-order t)
               (ngit-merge-skip-conflict-tree t)
               (ngit-merge-no-directory-renames t)
               (ours (or ours (ngit-ct-update repo (ngit-ct-new) [])))
               (result (condition-case nil
                           (ngit-merge-trees repo base ours theirs "HEAD" (ngit-am--subject))
                         (ngit-merge-driver-failed
                          (ngit-native-write-stderr "error: failed to execute internal merge\n")
                          'failed))))
          (if (eq result 'failed)
              (progn (ngit-rerere repo (ngit-am--get :rerere))
                     (funcall error "Failed to merge in the changes."))
          (when (ngit-am--get :quiet) (setq result (plist-put result :messages nil)))
          ;; The recursive fallback reports binary merge warnings on stderr.
          (setq result (plist-put result :messages
                                  (delq nil
                                        (mapcar (lambda (message)
                                                  (cond
                                                   ((string-prefix-p "warning: " message)
                                                    (ngit-native-write-stderr (concat message "\n")) nil)
                                                   ((and (> ngit-merge-verbosity 0)
                                                         (or (>= ngit-merge-verbosity 2)
                                                             (not (string-prefix-p "Auto-merging " message))))
                                                    message)))
                                                (plist-get result :messages)))))
          (if (condition-case err
                  (progn (ngit-merge-apply repo (plist-put result :keep-auto-merge t) ours)
                         (not (or (plist-get result :conflicted) (plist-get result :conflicts))))
                (ngit-fatal (ngit-native-write-stderr (concat (cadr err) "\n")) nil))
              t
            (ngit-rerere repo (ngit-am--get :rerere))
            (funcall error "Failed to merge in the changes."))))))))

(defun ngit-patch--am-parent (repo)
  "Resolve HEAD freshly after pre-applypatch, as do_commit does."
  (aset repo 4 nil)
  (let* ((name "HEAD") (value (ngit-read-ref repo name)) (depth 0))
    (while (and value (string-prefix-p "ref: " value) (< depth 6))
      (setq name (substring value 5) value (ngit-read-ref repo name)
            depth (1+ depth)))
    (if (and value (ngit-hex-p value ngit-hash-hex)) (downcase value)
      (unless (ngit-am--get :quiet)
        (ngit-native-write-stderr "applying to an empty history\n"))
      ;; An absent symref target is unborn. A present, invalid ref cannot
      ;; be updated: retain am state and fail before writing any commit.
      (when value
        (ngit--die-with 128
                        "fatal: update_ref failed for ref 'HEAD': cannot lock ref 'HEAD': unable to resolve reference '%s': reference broken"
                        name))
      nil)))

(defun ngit-am--record-rewrite (repo)
  (let ((old (ngit-am--value repo "original-commit")))
    (unless (string-empty-p old)
      (ngit-write-file (ngit-am--file repo "rewritten")
                       (concat old " " (ngit-resolve-ref repo "HEAD") "\n") nil t))))

(defun ngit-am--commit (repo)
  "Commit the index with the mail's message and author (do_commit)."
  ;; When pre-applypatch runs, git-am keeps its in-memory index across the
  ;; hook.  A hook may change the index file, but write_index_as_tree writes
  ;; the already loaded index back.
  (let* ((index (ngit-read-index repo)) (root (or (ngit-ct-root index) (ngit-ct-new)))
         (tree (ngit-ct-update repo root (aref index 0))) (message (ngit-am--get :msg)))
    (when (and (not (ngit-am--get :no-verify)) (ngit-hook-exists-p repo "pre-applypatch"))
      (when (/= (ngit-hook-run repo "pre-applypatch") 0) (ngit--die-with 1 ""))
      (ngit-write-index repo index (aref index 0) root))
    (let* ((head (ngit-patch--am-parent repo)) (author (ngit-patch--am-date-ident (ngit-am--get :author)))
           (committer (ngit-ident repo "COMMITTER"))
           (ngit-commit-reflog-ident (if ngit-am-allow-rebase committer ngit-commit-reflog-ident))
           (rebase-sign (and ngit-am-allow-rebase (ngit-am--value repo "gpg_sign_opt")))
           (ngit-commit-replay-action
            (if ngit-am-allow-rebase "rebase (pick)"
              (or (getenv "GIT_REFLOG_ACTION") "am"))))
      (when (ngit-am--get :author-date)
        (setq committer (concat (substring committer 0 (1+ (string-search ">" committer)))
                                (substring author (1+ (string-search ">" author))))))
      (condition-case err
       (ngit--finish-commit repo head (and head (list head)) tree message nil t nil
                           (ngit-index-file repo) committer author nil t nil t
                           (if (not ngit-am-allow-rebase) (ngit-am--get :sign-option)
                             ;; Without a saved option commit.gpgSign decides.
                             (unless (string-empty-p rebase-sign) 'yes))
                           (if (not ngit-am-allow-rebase) (ngit-am--get :sign-key)
                             (ngit-rebase-sign-key rebase-sign)))
        ;; git rebase turns every failure of its am run into status 1.
        (ngit-fatal (if ngit-am-allow-rebase (ngit--die-with 1 "%s" (cadr err))
                      (signal (car err) (cdr err))))))
    (when ngit-am-allow-rebase (ngit-am--record-rewrite repo))
    (ngit-hook-run repo "post-applypatch")))

(defun ngit-am--reply ()
  "One line of standard input."
  (let* ((addr (ngit-native--buffer-address 0 65536)) (out nil) (done nil))
    (while (not done)
      (if (<= (ngit-native-fd-read 0 addr 1) 0) (setq done t)
        (push (ptr-read-bytes addr 1) out)
        (when (string= (car out) "\n") (setq done t))))
    (or out (ngit--die "fatal: unable to read from stdin; aborting"))
    (apply #'concat (nreverse out))))

(defun ngit-am--ask (repo)
  "Ask about the current mail; return t to apply it (do_interactive)."
  (let ((answer nil))
    (while (not answer)
      (ngit--emit "Commit Body is:\n--------------------------\n" (ngit-am--get :msg)
                  "--------------------------\n"
                  "Apply? [y]es/[n]o/[e]dit/[v]iew patch/[a]ccept all: ")
      (ngit--flush)
      (pcase (downcase (aref (ngit-am--reply) 0))
        (?y (setq answer 'yes))
        (?a (setq answer 'yes) (ngit-am--set :interactive nil))
        (?n (setq answer 'no))
        (?e (require 'ngit-editor)
            (when (= 0 (ngit-editor-run repo (ngit-am--file repo "final-commit")))
              (ngit-am--set :msg (ngit-am--read repo "final-commit"))))
        (?v (ngit--emit (or (ngit-am--read repo "patch") "")))))
    (eq answer 'yes)))

(defun ngit-am--check-resume (repo)
  "Die unless the session holds a message and an author."
  (unless (ngit-am--get :msg)
    (ngit--die "fatal: cannot resume: %s does not exist." (ngit-am--shown repo "final-commit")))
  (unless (ngit-am--get :author)
    (ngit--die "fatal: cannot resume: %s does not exist." (ngit-am--shown repo "author-script"))))

(defun ngit-am--one (repo)
  "Apply and commit the current mail, unless it is to be skipped."
  (let ((empty (ngit-am--patch-empty-p repo)) (patch nil) (applied nil))
    (cond
     ((and (ngit-am--get :interactive) (not (ngit-am--ask repo))))
     ((and empty (eq (ngit-am--get :empty) 'drop))
      (ngit-am--say "Skipping: " (ngit-am--subject) "\n"))
     (t
      (when empty
        (if (eq (ngit-am--get :empty) 'keep)
            (ngit-am--say "Creating an empty commit: " (ngit-am--subject) "\n")
          (ngit--emit "Patch is empty.\n")
          (ngit-am--stop repo)))
      (unless (ngit-am--get :no-verify)
        (when (/= 0 (ngit-hook-run repo "applypatch-msg" (list (ngit-am--shown repo "final-commit"))))
          (ngit--die-with 1 "")))
      (ngit-am--set :msg (or (ngit-am--read repo "final-commit")
                             (ngit--die "fatal: '%s' was deleted by the applypatch-msg hook"
                                        (ngit-am--shown repo "final-commit"))))
      (if empty (ngit-am--commit repo)
        (ngit-am--say "Applying: " (ngit-am--subject) "\n")
        (setq patch (ngit-am--read repo "patch")
              applied (ngit-am--apply repo patch '("--index") (ngit-am--get :threeway)))
        (when (and (not applied) (ngit-am--get :threeway) (ngit-am--threeway repo patch))
          ;; The merge may have found the change in our tree already.
          (setq applied (if (ngit-am--index-changes repo) t 'already)))
        (cond
         ((eq applied 'already)
          (ngit-am--say "No changes -- Patch already applied.\n"))
         (applied (ngit-am--commit repo))
         (t
          (ngit--emit (format "Patch failed at %04d " (ngit-am--get :cur)) (ngit-am--subject) "\n")
          (when (ngit-config-bool repo "advice.amWorkDir" t)
            (ngit-native-write-stderr
             "hint: Use 'git am --show-current-patch=diff' to see the failed patch\n"))
          (ngit-am--stop repo))))))))

(defun ngit-patch--am-run (repo &optional resume)
  "Apply the mails from the current one on (am_run).
RESUME takes the current one's message, author and patch from the session."
  (let ((ngit-patch--prune-cwd (ngit--reset-original-cwd))
        dirty)
    (ngit-am--unlink repo "dirtyindex")
    ;; A copied or touched file is unmodified; only its stat data is stale.
    (ngit-patch--am-refresh-index repo)
    (let ((last nil))
      (mapc (lambda (entry)
              (when (and (/= (aref entry 3) 0) (not (equal (aref entry 0) last)))
                (ngit--emit (setq last (aref entry 0)) ": needs merge\n")))
            (ngit-index-entries repo)))
    (when (setq dirty (ngit-am--index-changes repo))
      (ngit-patch--am-write repo "dirtyindex" "t\n")
      (ngit--die-with 128 "fatal: Dirty index: cannot apply patches (dirty: %s)"
                      (mapconcat #'identity dirty " ")))
    (while (<= (ngit-am--get :cur) (ngit-am--get :last))
      (let ((mail (ngit-am--read repo (format "%04d" (ngit-am--get :cur)))))
        (when mail
          (if resume (ngit-am--check-resume repo))
          (when (or resume
                    (if ngit-am-allow-rebase
                        (ngit-am--parse-rebase repo mail)
                      (ngit-am--parse repo mail)))
            (ngit-am--one repo))))
      (ngit-am--next repo)
      (when resume (ngit-am--load repo) (setq resume nil)))
    (unless ngit-am-allow-rebase (ngit-am--destroy repo))
    0))

(defun ngit-am-rebase-run (repo author-date ignore-date quiet)
  "Replay a newly prepared rebase queue in REPO."
  (let ((ngit-am-allow-rebase t)
        (ngit-am--state (list :author-date author-date :ignore-date ignore-date)))
    (ngit-am--load repo)
    (ngit-am--set :quiet quiet)
    (ngit-patch--am-run repo)))

;;;; Resuming

(defun ngit-patch--am-clear-branch-state (repo)
  "Clear branch state in the order used by git-am's clean_index."
  (ngit-commit-clear-merge-state repo)
  ;; remove_branch_state deletes AUTO_MERGE in both sequencer cleanup and
  ;; merge-state cleanup, even when the reference is already absent.
  (ngit-ref-delete-state repo "AUTO_MERGE"))

(defun ngit-patch--am-refresh-index (repo)
  "Refresh stat data before am's clean_index two-way reset."
  (let* ((index (ngit-read-index repo)) (entries (aref index 0))
         (checked (make-hash-table :test 'eql)))
    (ngit--reset-refresh repo index entries checked t)
    (ngit-write-index repo index entries (ngit-ct-root index) checked)))

(defun ngit-patch--am-reset-index (repo tree head-tree rev)
  "Refresh and reset for am, retaining clean_index's failure diagnostic."
  (ngit-patch--am-refresh-index repo)
  (condition-case err
      (ngit--reset-preserving repo tree head-tree rev nil)
    (ngit-fatal
     (let* ((message (cadr err))
            (tail (string-match
                   "\nfatal: Could not reset index file to revision '.*'\\.\\'" message)))
       (signal (car err)
               (cons (if tail (concat (substring message 0 tail)
                                     "\nfatal: failed to clean index") message)
                     (cddr err)))))))

(defun ngit-am--resolve (repo allow-empty)
  "Commit what the user made of the current mail and go on (am_resolve)."
  (ngit-am--check-resume repo)
  (ngit-am--say "Applying: " (ngit-am--subject) "\n")
  (let ((unmerged (seq-some (lambda (entry) (/= (aref entry 3) 0)) (ngit-index-entries repo))))
    (unless (or unmerged (ngit-am--index-changes repo))
      (if (and allow-empty (ngit-am--patch-empty-p repo))
          (ngit--emit "No changes - recorded it as an empty commit.\n")
        (ngit--emit
         (concat "No changes - did you forget to use 'git add'?\n"
                 "If there is nothing left to stage, chances are that something else\n"
                 "already introduced the same changes; you might want to skip this patch.\n"))
        (ngit-am--stop repo)))
    (when unmerged
      (ngit--emit
       (concat "You still have unmerged paths in your index.\n"
               "You should 'git add' each file with resolved conflicts to mark them as such.\n"
               "You might run `git rm` on a file to accept \"deleted by them\" for it.\n"))
      (ngit-am--stop repo)))
  (when (ngit-am--get :interactive)
    (require 'ngit-diff)
    (let ((ngit--out nil)
          (context (car (ngit-diff-context-defaults repo))))
      (dolist (change (ngit-diff-tree-index repo (ngit-am--head-tree repo)))
        (ngit--emit-patch repo change context))
      (ngit-patch--am-write repo "patch" (apply #'concat (nreverse ngit--out)))))
  (when (or (not (ngit-am--get :interactive)) (ngit-am--ask repo))
    (ngit-rerere repo)
    (ngit-am--commit repo))
  (ngit-am--next repo)
  (ngit-am--load repo)
  (ngit-patch--am-run repo))

(defun ngit-am--skip (repo)
  "Drop the current mail and go on (am_skip)."
  (ngit-rerere-clear repo)
  (let* ((head (ngit-am--head repo)) (tree (ngit-am--head-tree repo)))
    (ngit-patch--am-reset-index repo tree tree head)
    (ngit-patch--am-clear-branch-state repo)
    (when ngit-am-allow-rebase (ngit-am--record-rewrite repo))
    (ngit-am--next repo)
    (ngit-am--load repo)
    (ngit-patch--am-run repo)))

(defun ngit-am--abort (repo)
  "Go back to where the session began, if HEAD is where it left it (am_abort)."
  (let* ((current (ngit-am--head repo)) (safety (ngit-am--value repo "abort-safety")))
    (cond
     ((file-exists-p (ngit-am--file repo "dirtyindex")))
     ((not (equal (or current "") safety))
      (ngit-native-write-stderr
       (concat "warning: You seem to have moved HEAD since the last 'am' failure.\n"
               "Not rewinding to ORIG_HEAD\n")))
     (t
      (ngit-rerere-clear repo)
      (let* ((orig (ngit-resolve-ref repo "ORIG_HEAD")) (value (ngit-read-ref repo "HEAD")))
        ;; clean_index uses a two-way merge, preserving unrelated dirty
        ;; worktree paths whose index entries already match the target.
        (ngit-patch--am-reset-index repo (and orig (ngit-seq-tree repo orig))
                                    (and current (ngit-seq-tree repo current)) orig)
        (ngit-patch--am-clear-branch-state repo)
        (cond
         (orig (ngit-update-head repo orig current (ngit-ident repo "COMMITTER") "am --abort"))
         ((and current (string-prefix-p "ref: " value))
          (ngit-ref-delete-state repo (string-trim-right (substring value 5))))))))
    (ngit-am--destroy repo)
    0))

;;;; Command line

(defconst ngit-am--short-options
  '(("-i" . "--interactive") ("-n" . "--no-verify") ("-b" . "--binary") ("-3" . "--3way")
    ("-q" . "--quiet") ("-s" . "--signoff") ("-u" . "--utf8") ("-k" . "--keep")
    ("-m" . "--message-id") ("-c" . "--scissors") ("-r" . "--resolved") ("-S" . "--gpg-sign"))
  "Short options and the long ones they stand for.")

(defun ngit-am--boolean (name on)
  "Take option NAME without a value, reversed unless ON; nil if there is none."
  (pcase name
    ("interactive" (ngit-am--set :interactive on) t)
    ("no-verify" (ngit-am--set :no-verify on) t)
    ("verify" (ngit-am--set :no-verify (not on)) t)
    ("binary" (ngit-am--set :binary t) t)
    ("3way" (ngit-am--set :threeway on) t)
    ("quiet" (ngit-am--set :quiet on) t)
    ("signoff" (ngit-am--set :signoff (and on 'explicit)) t)
    ("utf8" (ngit-am--set :utf8 on) t)
    ("keep" (ngit-am--set :keep on) t)
    ("keep-non-patch" (ngit-am--set :keep (and on 'brackets)) t)
    ("message-id" (ngit-am--set :message-id on) t)
    ("keep-cr" (ngit-am--set :keep-cr (if on 'yes 'no)) t)
    ("scissors" (ngit-am--set :scissors (if on t 'no)) t)
    ("committer-date-is-author-date" (ngit-am--set :author-date on) t)
    ("ignore-date" (ngit-am--set :ignore-date on) t)
    ("rerere-autoupdate" (ngit-am--set :rerere (if on t 'no)) t)
    ("resolvemsg" (unless on (ngit-am--set :resolvemsg nil) t))
    ("patch-format" (unless on (ngit-am--set :format nil) t))
    ("gpg-sign" (ngit-am--set :sign-option (if on 'yes 'no)) t)
    ((or "ignore-space-change" "ignore-whitespace" "reject")
     (ngit-am--pass (concat (if on "--" "--no-") name)) t)
    ((or "whitespace" "directory" "exclude" "include")
     (unless on (ngit-am--pass (concat "--no-" name)) t))))

(defun ngit-am--pass (option)
  "Hand OPTION over to git apply."
  (ngit-am--set :apply-opts (append (ngit-am--get :apply-opts) (list option))))

(defun ngit-am--mode (mode option)
  "Select the command MODE that OPTION names."
  (let ((old (ngit-am--get :mode)))
    (when (and old (not (eq old mode)))
      (ngit--die-with 129 "error: options '%s' and '%s' cannot be used together" option
                      (ngit-am--get :mode-option)))
    (ngit-am--set :mode mode)
    (ngit-am--set :mode-option option)))

(defun ngit-am--options (args)
  "Read ARGS into the state; return the files among them."
  (require 'ngit-cli-options)
  (let ((files nil)
        (choice (lambda (option value choices)
                  (or (cdr (assoc value choices))
                      (ngit--die-with 129 "error: invalid value for '%s': '%s'" option value)))))
    (while args
      (setq args (ngit--short-options args "am" "inb3qsukmcr" "Cp" '((?S . "--gpg-sign"))))
      (let* ((arg (pop args)) (long (or (cdr (assoc arg ngit-am--short-options)) arg))
             (equals (and (string-prefix-p "--" long) (string-search "=" long)))
             (name (substring long 0 equals)) (value (and equals (substring long (1+ equals)))))
        (when (and (not equals)
                   (member name '("--quoted-cr" "--whitespace" "--directory" "--exclude" "--include"
                                  "--patch-format" "--resolvemsg" "--empty" "-C" "-p")))
          (unless args (ngit--die-with 129 "error: option `%s' requires a value"
                                       (string-trim-left name "-+")))
          (setq value (pop args)))
        (cond
         ((string= arg "--") (setq files (append (reverse args) files) args nil))
         ((or (string= arg "-") (not (string-prefix-p "-" arg))) (push arg files))
         ((member name '("-C" "-p")) (ngit-am--pass (concat name value)))
         ((member name '("--whitespace" "--directory" "--exclude" "--include"))
          (ngit-am--pass (concat name "=" value)))
         ((string= name "--quoted-cr")
          (ngit-am--set :quoted-cr
                        (or (cdr (assoc value ngit-am--quoted-cr-actions))
                            (ngit--die-with 129 "error: bad action '%s' for '--quoted-cr'" value))))
         ((string= name "--patch-format")
          (ngit-am--set :format (funcall choice name value
                                         '(("mbox" . mbox) ("stgit" . stgit) ("stgit-series" . stgit-series)
                                           ("hg" . hg) ("mboxrd" . mboxrd)))))
         ((string= name "--resolvemsg") (ngit-am--set :resolvemsg value))
         ((string= name "--empty")
          (ngit-am--set :empty (funcall choice name value '(("stop" . stop) ("drop" . drop) ("keep" . keep)))))
         ((string= name "--show-current-patch")
          (ngit-am--mode (if value (funcall choice name value '(("raw" . raw) ("diff" . diff))) 'raw) arg))
         ((string= name "--gpg-sign")
          (ngit-am--set :sign-option 'yes)
          (ngit-am--set :sign-key value))
         (equals (ngit--die "ngit: am: unsupported argument %s" arg))
         ((member long '("--continue" "--resolved")) (ngit-am--mode 'resolved arg))
         ((string= long "--skip") (ngit-am--mode 'skip arg))
         ((string= long "--abort") (ngit-am--mode 'abort arg))
         ((string= long "--quit") (ngit-am--mode 'quit arg))
         ((string= long "--retry") (ngit-am--mode 'apply arg))
         ((string= long "--allow-empty") (ngit-am--mode 'allow-empty arg))
         ((and (string-prefix-p "--" long) (ngit-am--boolean (substring long 2) t)))
         ((and (string-prefix-p "--no-" long) (ngit-am--boolean (substring long 5) nil)))
         (t (ngit-cli-options--usage-error
             "am" (if (string-prefix-p "--" arg) "error: unknown option `%s'"
                    "error: unknown switch `%s'")
             (string-trim-left arg "-+"))))))
    (nreverse files)))

(defun ngit-am--start (repo files)
  "Begin a session with the mails of FILES."
  (let ((keep-cr (ngit-am--get :keep-cr)) mails)
    (when (and (ngit-am--get :interactive) (null files))
      (ngit--die "fatal: interactive mode requires patches on the command line"))
    (setq mails (ngit-am--mails repo files (ngit-am--get :format)
                                (if keep-cr (eq keep-cr 'yes) (ngit-config-bool repo "am.keepcr" nil))))
    (ngit-make-directory (ngit-patch--am-dir repo) t)
    (ngit-ref-delete-state repo "REBASE_HEAD")
    (ngit-patch--am-state repo mails)
    (ngit-patch--am-run repo)))

;;;###autoload
(defun ngit-cmd-am (repo args)
  (when (member "-h" args)
    (require 'ngit-cli-usage)
    (ngit-cli-usage--exit "am"))
  (unless (ngit-repo-toplevel repo)
    (ngit--die "fatal: this operation must be run in a work tree"))
  (require 'ngit-cli-options)
  (setq args (ngit-cli-options--normalize-long-prefixes "am" args))
  (let* ((ngit-am--state (list :utf8 t :threeway (ngit-config-bool repo "am.threeway" nil)
                               :message-id (ngit-config-bool repo "am.messageid" nil)))
         (dir (ngit-patch--am-dir repo))
         (active (and (file-exists-p (ngit-am--file repo "next")) (file-exists-p (ngit-am--file repo "last"))))
         files mode)
    (when active (ngit-am--load repo))
    (setq files (ngit-am--options args) mode (ngit-am--get :mode))
    (when (ngit-am--get :binary)
      (ngit-native-write-stderr
       (concat "The -b/--binary option has been a no-op for long time, and\n"
               "it will be removed. Please do not use it anymore.\n")))
    (ngit-ident repo "COMMITTER")
    (cond
     (active
      (when (or files (and (not mode) (not (ngit--config-pager-tty-p 0))))
        (ngit--die "fatal: previous rebase directory %s still exists but mbox given."
                   (ngit-am--shown repo nil)))
      (when (and (eq (ngit-am--get :signoff) 'explicit) (ngit-am--get :msg)) (ngit-am--signoff repo))
      (pcase mode
        ('skip (ngit-am--skip repo))
        ('abort (ngit-am--abort repo))
        ('quit (ngit-rerere-clear repo) (ngit-am--destroy repo) 0)
        ((or 'raw 'diff)
         (let ((name (if (eq mode 'diff) "patch" (format "%04d" (ngit-am--get :cur)))))
           (ngit--emit (or (ngit-am--read repo name)
                           (ngit--die "fatal: failed to read '%s': No such file or directory"
                                      (ngit-am--shown repo name))))
           0))
        ('resolved (ngit-am--resolve repo nil))
        ('allow-empty (ngit-am--resolve repo t))
        (_ (ngit-patch--am-run repo t))))
     ((file-exists-p dir)
      (unless (memq mode '(abort quit))
        (ngit--die "fatal: Stray %s directory found.\nUse \"git am --abort\" to remove it."
                   (ngit-am--shown repo nil)))
      (ngit-am--destroy repo) 0)
     (mode (ngit--die "fatal: Resolve operation not in progress, we are not resuming."))
     (t (ngit-am--start repo files)))))

(provide 'ngit-patch-am)

;;; ngit-patch-am.el ends here
