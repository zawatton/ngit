;;; ngit-format-patch-cover.el --- format-patch --cover-letter -*- lexical-binding: t; -*-

;;; Commentary:

;; The cover letter of builtin/log.c (git 2.47.3): make_cover_letter,
;; prepare_cover_text, find_branch_name and the boundary commit that
;; gives the series diffstat.  Loaded only when a cover letter is made.

;;; Code:

(require 'ngit-format-patch)

(declare-function ngit-mailmap-person "ngit-mailmap")
(declare-function ngit--format-wrap "ngit-log")
(declare-function ngit-dwim-ref "ngit-rev")
(declare-function ngit-diffcore-rename "ngit-rename")
(declare-function ngit-patch-diff-options--relative-changes "ngit-patch-diff-options")
(declare-function ngit-patch-diff-options--detect-changes "ngit-patch-diff-options")
(declare-function ngit-diff--emit-stat "ngit-diff-stat")
(declare-function ngit--color-log-diff "ngit-log" (diff))
(declare-function ngit-diff--advanced-option-p "ngit-diff")

(defvar ngit-patch--reverse)
(defvar ngit-patch--zero-commit)
(defvar ngit-patch--extra-headers)
(defvar ngit-patch--mboxrd)
(declare-function ngit-patch--signature-text "ngit-format-patch" ())
(declare-function ngit-patch-mail-quote-from "ngit-format-patch-mail" (text))
(defvar ngit--out)
(defvar ngit-patch--detect)
(defvar ngit-patch--relative-active)
(defvar ngit-patch--copies-harder)
(defvar ngit-patch--rename-minimum)
(defvar ngit--stat-width-fixed)
(defvar ngit--pp-color)
(defvar ngit-patch--color)
(defvar ngit-diff--mark-blank-eof)

(defconst ngit-patch-cover--modes
  '(("default" . message) ("none" . none) ("message" . message)
    ("subject" . subject) ("auto" . auto))
  "parse_cover_from_description's accepted names.")

(defun ngit-patch-cover-mode (name)
  "Return the cover-from-description mode NAME, or die like git."
  (or (cdr (assoc name ngit-patch-cover--modes))
      (ngit--die-with 128 "fatal: %s: invalid cover from description mode" name)))

(defun ngit-patch-cover-check-options (color args)
  "Refuse diff options whose cover-letter effects are not implemented."
  (let ((rest args) (bad nil))
    (while (and rest (not bad) (not (equal (car rest) "--")))
      (let ((arg (car rest)))
        (when (and (or (ngit-patch--diff-option-candidate-p arg)
                       (ngit-diff--advanced-option-p arg))
                   (not (or (string= arg "--output") (string-prefix-p "--output=" arg)
                            (string-match-p "\\`-U[0-9]+\\'" arg)
                            ;; Diff options parsed by format-patch and consumed
                            ;; by show_diffstat in builtin/log.c.
                            ;; The prefixes do not show in a diffstat, and
                            ;; --ignore-if-in-upstream is no diff option.
                            (member arg '("--no-prefix" "--ignore-if-in-upstream"
                                          "--no-ignore-if-in-upstream" "-p" "-R" "--no-stat" "--stat" "--summary"
                                         "--numstat" "--shortstat" "--dirstat"
                                         "--dirstat-by-file" "--cumulative"
                                         "--compact-summary" "--no-compact-summary"
                                         "-a" "--text" "--no-text"
                                         "--patience" "--histogram"
                                         "--minimal" "--indent-heuristic"
                                         "--no-indent-heuristic" "--color-moved"
                                         "-U0" "--binary" "--no-binary" "--full-index"
                                         "--no-full-index" "--abbrev" "--no-abbrev"
                                         "--no-relative"
                                         "--relative" "--no-relative" "-w" "-b"
                                         "--ignore-all-space" "--ignore-space-change"
                                         "--ignore-space-at-eol" "--ignore-cr-at-eol"
                                         "--ignore-blank-lines"
                                         "--word-diff" "--word-diff=color"
                                         "--word-diff=plain" "--word-diff=porcelain"
                                         "--word-diff=none" "--color"
                                         "--color=always" "--color=never"))
                            (string-prefix-p "--stat=" arg)
                            (string-prefix-p "--stat-width" arg)
                            (string-prefix-p "--stat-name-width" arg)
                            (string-prefix-p "--stat-graph-width" arg)
                            (string-prefix-p "--stat-count" arg)
                            (string-prefix-p "--dirstat=" arg)
                            (string-prefix-p "--color=" arg)
                            (string-prefix-p "--diff-algorithm=" arg)
                            (string-prefix-p "--word-diff=" arg)
                            (string-prefix-p "--color-moved=" arg)
                            (string-prefix-p "--ignore-matching-lines=" arg)
                            (string-prefix-p "--unified=" arg)
                            (string-prefix-p "--abbrev=" arg)
                            (string-prefix-p "--relative=" arg)
                            (string-prefix-p "-I" arg)
                            ;; Rename options reach the diffstat through
                            ;; ngit-patch--detect-changes.
                            (string-match-p "\\`\\(?:-[MC]\\|--find-renames\\|--find-copies\\|--no-renames\\)" arg))))
          (setq bad arg)))
      (setq rest (cdr rest)))
    (when bad
      (ngit--die "ngit: format-patch: --cover-letter with %s is not supported" bad))))

(defun ngit-patch-cover--follow (repo ref)
  "Follow symbolic REF to the ref it names, as refs_resolve_ref_unsafe does."
  (let ((depth 0) (value (ngit-read-ref repo ref)))
    (while (and value (string-prefix-p "ref: " value) (< depth 6))
      (setq ref (substring value 5) value (ngit-read-ref repo ref) depth (1+ depth)))
    ref))

(defun ngit-patch-cover--current-branch (repo)
  "The check_head branch: HEAD's branch name, or \"\" when detached."
  (let ((raw (ngit-read-ref repo "HEAD")))
    (if (and raw (string-prefix-p "ref: refs/heads/" raw)) (substring raw 16) "")))

(defun ngit-patch-cover--find-branch (repo revisions)
  "find_branch_name: the branch when REVISIONS have one positive branch tip."
  (let ((positives nil) (bad nil))
    (dolist (rev (or revisions '("HEAD")))
      (cond ((string-prefix-p "-" rev) (setq bad t))
            ((string-search "..." rev) (setq bad t))
            ((string-match "\\`\\(.*\\)\\.\\.\\(.*\\)\\'" rev)
             (push (if (string= (match-string 2 rev) "") "HEAD" (match-string 2 rev))
                   positives))
            ((string-prefix-p "^" rev))
            ((string-match-p "\\^[!@]\\'\\|\\^-[0-9]*\\'" rev) (setq bad t))
            (t (push rev positives))))
    (when (and (not bad) positives (null (cdr positives)))
      (let ((found (ngit-dwim-ref repo (car positives))))
        (when found
          (let ((full (ngit-patch-cover--follow repo (car found))))
            (and (string-prefix-p "refs/heads/" full) (substring full 11))))))))

(defun ngit-patch-cover-branch (repo revisions max-count)
  "The branch whose description the cover letter uses (cmd_format_patch)."
  (let ((single (and (<= (length revisions) 1)
                     (let ((rev (or (car revisions) "HEAD")))
                       (not (or (string-search ".." rev) (string-prefix-p "^" rev)
                                (string-match-p "\\^[!@]\\'\\|\\^-[0-9]*\\'" rev)))))))
    (if (and single (or (not max-count) (null revisions)
                        (string= (car revisions) "HEAD")))
        (ngit-patch-cover--current-branch repo)
      (ngit-patch-cover--find-branch repo revisions))))

(defun ngit-patch-cover--remainder (text)
  "pretty.c pp_remainder with no indent: skip leading blank lines, trim
trailing whitespace of every line."
  (let ((lines (split-string text "\n")) (out nil) (first t))
    ;; get_one_line never yields the empty piece after a final newline.
    (when (and (cdr lines) (string= (car (last lines)) ""))
      (setq lines (butlast lines)))
    (dolist (line lines)
      (let ((trimmed (string-trim-right line "[ \t\n\r\v\f]+")))
        (unless (and first (string= trimmed ""))
          (setq first nil)
          (push trimmed out) (push "\n" out))))
    (apply #'concat (nreverse out))))

(defun ngit-patch-cover--format-subject (text)
  "format_subject with \" \": (SUBJECT . REST) of TEXT's first paragraph."
  (let ((pos 0) (n (length text)) (parts nil) (done nil))
    (while (not done)
      (let* ((eol (string-search "\n" text pos))
             (end (if eol (1+ eol) n))
             (line (string-trim-right (substring text pos end) "[ \t\n\r\v\f]+")))
        (if (or (= end pos) (string= line ""))
            (setq done t)
          (push line parts))
        (setq pos end)))
    (cons (mapconcat #'identity (nreverse parts) " ") (substring text pos))))

(defun ngit-patch-cover--text (repo branch mode description-file)
  "prepare_cover_text: (SUBJECT . BODY) before pp formatting."
  (let ((subject "*** SUBJECT HERE ***") (body "*** BLURB HERE ***")
        (description nil))
    (unless (eq mode 'none)
      (setq description
            (cond ((and description-file (not (string= description-file "")))
                   (condition-case err
                       (ngit--read-file description-file)
                     (file-error
                      (ngit--die-with 128 "fatal: unable to read branch description file '%s': %s"
                                      description-file
                                      (or (nth 2 err) "No such file or directory")))))
                  ((and branch (not (string= branch "")))
                   (ngit-config-get repo (concat "branch." branch ".description")))))
      (when (and description (not (string= description "")))
        (let ((split (and (memq mode '(subject auto))
                          (ngit-patch-cover--format-subject description))))
          (when split (setq body (cdr split)))
          (if (or (eq mode 'message)
                  (and (eq mode 'auto) (> (length (ngit-patch--bytes (car split))) 100)))
              (setq body description)
            (setq subject (car split))))))
    (cons subject body)))

(defun ngit-patch-cover--shortlog (repo commits)
  "shortlog_output for the series: authors in strcmp order, subjects
oldest first, wrapped at 72 columns with indents 2 and 4."
  (require 'ngit-mailmap)
  (let ((groups (make-hash-table :test 'equal)) (names nil) (out nil))
    (dolist (c commits)
      (let* ((ident (car (ngit--split-ident (ngit--c-author c))))
             (lt (string-search "<" ident)) (gt (and lt (string-search ">" ident lt)))
             (name (if lt (string-trim-right (substring ident 0 lt)) ident))
             ;; shortlog_init reads the mailmap: %aN.
             (name (car (ngit-mailmap-person
                         repo name (if (and lt gt) (substring ident (1+ lt) gt) ""))))
             (subject (ngit--subject (ngit--c-message c)))
             (subject (if (string= subject "") "<none>" subject))
             (group (gethash name groups)))
        (when (string-match "\\`\\[PATCH[^]]*\\] *" subject)
          (setq subject (substring subject (match-end 0))))
        (unless group (push name names) (setq group (list 0)) (puthash name group groups))
        (setcar group (1+ (car group)))
        (setcdr group (cons subject (cdr group)))))
    (dolist (name (sort names #'string<))
      (let ((group (gethash name groups)))
        (push (concat name " (" (number-to-string (car group)) "):\n") out)
        (dolist (subject (reverse (cdr group)))
          (push (ngit--format-wrap (ngit-patch--bytes subject) 72 2 4) out)
          (push "\n" out))
        (push "\n" out)))
    (apply #'concat (nreverse out))))

(defun ngit-patch-cover--origin (repo hexes)
  "The single boundary commit of the series HEXES, or nil (cmd_format_patch)."
  (let ((listed (make-hash-table :test 'equal)) (boundary nil))
    (dolist (hex hexes) (puthash hex t listed))
    (dolist (hex hexes)
      (dolist (parent (ngit--c-parents (ngit-parse-commit-object repo (ngit-commit hex))))
        (let ((p (ngit--c-hex parent)))
          (unless (or (gethash p listed) (member p boundary)) (push p boundary)))))
    (and boundary (null (cdr boundary)) (car boundary))))

(defun ngit-patch-cover-letter (repo hexes total numbered items branch mode description-file
                                     &optional walked)
  "Return the cover letter mail for the series HEXES (oldest first).
WALKED lists the commits before --ignore-if-in-upstream dropped some."
  (let* ((commits (mapcar (lambda (hex) (ngit-parse-commit-object repo (ngit-commit hex))) hexes))
         (head (car (last hexes)))
         (committer (ngit--split-ident (ngit-ident repo "COMMITTER")))
         (eight-bit (let ((found nil) (rest commits))
                      (while (and rest (not found))
                        (let ((c (car rest)))
                          (setq found (or (ngit-patch--non-ascii-p
                                           (ngit-patch--bytes (ngit--c-message c)))
                                          (ngit-patch--non-ascii-p
                                           (ngit-patch--bytes (ngit--c-author c)))
                                          (ngit-patch--non-ascii-p
                                           (ngit-patch--bytes (ngit--c-committer c))))
                                rest (cdr rest))))
                      found))
         (text (ngit-patch-cover--text repo branch mode description-file))
         (origin (ngit-patch-cover--origin repo (or walked hexes)))
         (ngit--out nil))
    (ngit--emit "From " (if ngit-patch--zero-commit (make-string (length head) ?0) head) " Mon Sep 17 00:00:00 2001\n"
                (ngit-patch--from (car committer))
                "Date: " (ngit-show-date (nth 1 committer) (nth 2 committer) '(rfc)) "\n"
                (ngit-patch--subject-prefix (car text) 0 total numbered
                                            ngit-patch--keep-subject)
                (if eight-bit
                    (concat "MIME-Version: 1.0\nContent-Type: text/plain; charset="
                        (ngit-i18n-charset) "\nContent-Transfer-Encoding: 8bit\n")
                  "")
                ngit-patch--extra-headers
                "\n"
                (let ((body (ngit-patch-cover--remainder (cdr text))))
                  (if ngit-patch--mboxrd (ngit-patch-mail-quote-from body) body))
                "\n"
                (ngit-patch-cover--shortlog repo commits))
    ;; show_diffstat: origin..head with --summary --stat, then a newline.
    (when origin
      (let* ((old (and origin (ngit-unhex (ngit-peel repo origin 'tree))))
             (new (ngit-unhex (ngit--c-tree (car (last commits)))))
             (raw (let ((r (ngit-paths-filter-changes items (ngit-diff-trees repo old new) t)))
                    (if (and (boundp 'ngit-patch--relative-active)
                             (memq ngit-patch--relative-active '(t config)))
                        (setq r (ngit-patch-diff-options--relative-changes r)))
                    (if ngit-patch--reverse
                        (mapcar (lambda (ch) (ngit-diff--reverse-change repo ch)) r)
                      r)))
             ;; As ngit-patch--mail: plain rename detection needs neither the
             ;; option parser nor diff-format.
             (changes (if (and (eq ngit-patch--detect 'rename) (not ngit-patch--copies-harder))
                          (ngit-diffcore-rename repo raw nil ngit-patch--rename-minimum)
                        (require 'ngit-patch-diff-options)
                        (ngit-patch-diff-options--detect-changes repo raw old items))))
        (let ((ngit--pp-color ngit-patch--color)
              (ngit-diff--mark-blank-eof ngit-patch--color))
          (when ngit-patch--color (require 'ngit-diff-options))
          (require 'ngit-diff-stat)
          (let ((stat (let ((ngit--out nil))
                        ;; ngit-diff--stat-entries already shows paths relative
                        ;; to ngit-diff--relative-prefix.
                        (ngit-diff--emit-stat (ngit-diff--stat-entries repo changes))
                        (apply #'concat (nreverse ngit--out)))))
            (ngit--emit (if ngit-patch--color
                            (ngit--color-log-diff stat)
                          stat)))
          (ngit--emit-summary changes)
          (ngit--emit "\n"))))
    (ngit--emit (ngit-patch--signature-text))
    (apply #'concat (nreverse ngit--out))))

(provide 'ngit-format-patch-cover)

;;; ngit-format-patch-cover.el ends here
