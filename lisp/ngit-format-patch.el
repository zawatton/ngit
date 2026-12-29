;;; ngit-format-patch.el --- Format-patch command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-patch-common)
(require 'ngit-diff-stat-layout)

(defvar ngit-diff--submodule-format)
(defvar ngit-submodule-ignore-argument)
;; The preload row supplies ngit-log and friends at run time; the
;; compiler needs the definitions it used to get through ngit-patch.
(eval-when-compile (require 'ngit-sequencer))

(declare-function ngit-diff-format--prepare-changes "ngit-diff-format")
(declare-function ngit-patch-diff-options--relative-changes "ngit-patch-diff-options")
(declare-function ngit-patch-diff-options--config-relative "ngit-patch-diff-options")
(declare-function ngit-patch-diff-options--relative-stat-entries "ngit-patch-diff-options")

(defun ngit-patch--non-ascii-p (s)
  (let ((i 0) (n (length s)) (found nil))
    (while (and (not found) (< i n))
      (when (or (>= (aref s i) 128) (= (aref s i) 27)) (setq found t))
      (setq i (1+ i)))
    found))

(defun ngit-patch--wrap (text indent1 indent2 width)
  "utf8.c strbuf_add_wrapped_text for ASCII TEXT: INDENT1 negative
means that many columns of the first line are already used."
  (let ((out nil) (n (length text)) (pos 0) (bol 0)
        (indent indent1) (w indent1) (space nil))
    (when (< indent 0) (setq w (- indent) space 0))
    (catch 'done
      (while t
        (let ((c (and (< pos n) (aref text pos))))
          (if (and c (not (memq c '(?\s ?\t ?\n ?\v ?\f ?\r))))
              (setq w (1+ w) pos (1+ pos))
            (if (or (<= w width) (null space))
                (let ((start bol))
                  (when (and (null c) (= pos start)) (throw 'done nil))
                  (if space (setq start space)
                    (when (> indent 0) (push (make-string indent ?\s) out)))
                  (push (substring text start pos) out)
                  (unless c (throw 'done nil))
                  (setq space pos)
                  (when (= c ?\t) (setq w (logior w 7)))
                  (setq w (1+ w) pos (1+ pos)))
              (push "\n" out)
              (setq pos (+ space (if (and (< space n)
                                          (memq (aref text space) '(?\s ?\t ?\n ?\v ?\f ?\r)))
                                     1 0))
                    bol pos space nil w indent2 indent indent2))))))
    (apply #'concat (nreverse out))))

(defun ngit-patch--from (ident &optional no-rfc2047)
  "pp_user_info's From: header for \"NAME <MAIL>\" IDENT."
  (let* ((no-rfc2047 (or no-rfc2047 (not ngit-patch--encode-headers)))
         (lt (string-search "<" ident))
         (gt (and lt (string-search ">" ident lt)))
         (name (string-trim-right (if lt (substring ident 0 lt) ident)))
         (mail (if (and lt gt) (substring ident (1+ lt) gt) ""))
         (max-length 78)
         (head
          (concat
           "From: "
           ;; needs_rfc2047_encoding: non-ASCII, a newline, or "=?".
           (cond ((and (not no-rfc2047)
                       (or (ngit-patch--non-ascii-p name) (string-search "\n" name)
                           (string-search "=?" name)))
                  (setq max-length 76)
                  (progn (require 'ngit-format-patch-mime)
                         (ngit-patch--rfc2047 name 6 t)))
                 ((string-match-p "[]()<>[:;@,.\"\\]" name)
                  (ngit-patch--wrap
                   (concat "\"" (replace-regexp-in-string "[\"\\]" "\\\\\\&" name) "\"")
                   -6 1 max-length))
                 (t (ngit-patch--wrap name -6 1 max-length))))))
    (concat head
            ;; The length of HEAD's last line, plus " <MAIL>".
            (if (< max-length (+ (- (length head) 1
                                    (let ((i (1- (length head))))
                                      (while (and (>= i 0) (/= (aref head i) ?\n)) (setq i (1- i)))
                                      i))
                                 2 (length mail) 1))
                "\n" "")
            " <" mail ">\n")))

(defun ngit-patch--subject-prefix (subject number total numbered &optional keep-subject)
  "pp_email_subject: the Subject: header, wrapped or RFC 2047 encoded."
  (let ((prefix (concat "Subject: "
                        ;; An empty prefix keeps the brackets for a number.
                        (unless (setq keep-subject
                                      (or keep-subject
                                          (and (not numbered) (string= ngit-patch--prefix ""))))
                          (concat "[" ngit-patch--prefix))
                        (if (and numbered (not keep-subject))
                            (format (concat (if (string= ngit-patch--prefix "") "" " ")
                                            "%0" (number-to-string
                                                    (length (number-to-string total)))
                                            "d/%d")
                                    number total)
                          "")
                        (unless keep-subject "]")
                        (unless keep-subject " "))))
    (concat (if (string= subject "") (string-remove-suffix " " prefix) prefix)
            (if (string= subject "")
                "\n"
              (concat
               (if (and ngit-patch--encode-headers
                        (or (ngit-patch--non-ascii-p subject) (string-search "\n" subject)
                            (string-search "=?" subject)))
                   (progn (require 'ngit-format-patch-mime)
                        (ngit-patch--rfc2047 subject (length prefix) nil))
                 (ngit-patch--wrap subject (- (length prefix)) 1 78))
               "\n")))))

(declare-function ngit-diff-format--line-prefix-text "ngit-diff-format")
(declare-function ngit-history-output-write-file "ngit-history-output")
(declare-function ngit--log-check-diff-helper-support "ngit-log-diff-options")
(declare-function ngit-patch-diff-options--option-p "ngit-patch-diff-options")
(declare-function ngit-patch-diff-options--parse "ngit-patch-diff-options")
(declare-function ngit-patch-diff-options--run "ngit-patch-diff-options")
(declare-function ngit-patch--rfc2047 "ngit-format-patch-mime")
(declare-function ngit-patch--color-moved-output "ngit-format-patch-extra")
(declare-function ngit-binary-patch-emit "ngit-binary-patch")
(declare-function ngit-patch-diff-options--config-detect "ngit-patch-diff-options")
(declare-function ngit-patch-diff-options--detect-changes "ngit-patch-diff-options")
(declare-function ngit-patch-series-new "ngit-format-patch-series")
(declare-function ngit-patch-series-option "ngit-format-patch-series")
(declare-function ngit-patch-series-config "ngit-format-patch-series")
(declare-function ngit-patch-series-prepare "ngit-format-patch-series")
(declare-function ngit-patch-series-cover "ngit-format-patch-series")
(declare-function ngit-patch-series-mail "ngit-format-patch-series")

;; Per-run state, bound by ngit--cmd-format-patch-impl and read only within
;; it.  These are declarations: each top-level form of this file is
;; evaluated when it loads, on every format-patch run (~64k instructions
;; a form in NeLisp), so none of them carries a global value.
;; ngit-patch--color: --color[=always] (format-patch ignores color.ui).
(defvar ngit-patch--color)

(defvar ngit-diff--binary-patch-function)
(defvar ngit-diff--mark-blank-eof)
(defvar ngit-diff--color-moved-config-mode)
(defvar ngit-diff--color-moved-mode)
(defvar ngit-diff--word-color-no-ansi)
(defvar ngit-patch--moved-settings)
(defvar ngit-patch--moved-palette)
(defvar ngit--attr-skip-index)
(defvar ngit--out)
(defvar ngit-patch--diff-failure nil)
(defvar ngit--pp-color)
(defvar ngit--stat-width-fixed)
(defvar ngit-diff--check)
(defvar ngit-diff--filter)
(defvar ngit-diff--pickaxe)
(defvar ngit-diff--rotate-to)
(defvar ngit-diff--skip-to)
(defvar ngit-diff--ext-diff)
(defvar ngit-diff--textconv)
(defvar ngit-diff--word-diff-mode)
(defvar ngit-diff--word-diff-regex)
(defvar ngit-diff--word-diff-regex-cfg)
(defvar ngit--ld-formats)
(defvar ngit-xdiff-ignore-regexes)
(defvar ngit-xdiff-algorithm)
(defvar ngit-xdiff-anchors)
(defvar ngit-xdiff-indent-heuristic)
(defvar ngit-diff-format--line-prefix)
(defvar ngit-diff-stat--dirstat)
;; --stat/--numstat/... requests, and -p/--no-stat.
(defvar ngit-patch--explicit-diff-format)
(defvar ngit-patch--diff-formats)
(defvar ngit-patch--no-stat)
;; Notes refs requested, or :disabled when notes are off; whether the
;; configured refs are included; -k.
(defvar ngit-patch--notes-refs)
(defvar ngit-patch--notes-default)
(defvar ngit-patch--keep-subject)
;; detect_rename (nil, rename or copy), the -M/-C score (nil for the
;; default) and find_copies_harder.
(defvar ngit-patch--detect)
(defvar ngit-patch--rename-minimum)
(defvar ngit-patch--copies-harder)
(defvar ngit-patch--context)
(defvar ngit-patch--binary-enabled)
(defvar ngit-inspect--implicit-separator)
(defvar ngit-diff--force-text)
(defvar ngit-patch--relative-active)
(declare-function ngit-patch-mail-new "ngit-format-patch-mail" ())
(declare-function ngit-patch-mail-option-p "ngit-format-patch-mail" (arg))
(declare-function ngit-patch-mail-option "ngit-format-patch-mail" (state repo arg args))
(declare-function ngit-patch-mail-config "ngit-format-patch-mail" (state repo entry))
(declare-function ngit-patch-mail-finish "ngit-format-patch-mail" (state))
(declare-function ngit-patch-mail-signature "ngit-format-patch-mail" (state))
(declare-function ngit-patch-mail--committer "ngit-format-patch-mail" (repo))
(declare-function ngit-patch-mail-in-body "ngit-format-patch-mail" (author))
(declare-function ngit-patch-mail-multipart "ngit-format-patch-mail" ())
(declare-function ngit-patch-mail-part "ngit-format-patch-mail" ())
(declare-function ngit-patch-mail-quote-from "ngit-format-patch-mail" (text))
(declare-function ngit-patch-mail-signoff "ngit-format-patch-mail" (repo text))
(declare-function ngit-patch-mail-upstream-filter "ngit-format-patch-mail" (repo revisions single))
(defvar ngit-patch-mail-config-keys)

;; Set by ngit-format-patch-mail; the values here are format-patch's defaults.
(defvar ngit-patch--signoff nil "Whether to add the committer's Signed-off-by.")
(defvar ngit-patch--boundary nil "The boundary text of a multipart mail, or nil.")
(defvar ngit-patch--attachment nil "Whether the patch part is an attachment.")
(defvar ngit-patch--file-name nil "The file name of the current patch.")
(defvar ngit-patch--zero-commit nil "Whether the From line hides the commit id.")
(defvar ngit-patch--signature ngit-patch--version "The signature text, or nil.")
(defvar ngit-patch--from-ident nil "The ident for the From: header, or nil.")
(defvar ngit-patch--force-from nil "Whether the body always names the author.")
(defvar ngit-patch--extra-headers "" "Header lines after the subject.")
(defvar ngit-patch--encode-headers t "Whether headers are RFC 2047 encoded.")
(defvar ngit-patch--prefix "PATCH" "The text in the subject's brackets.")
(defvar ngit-patch--suffix ".patch" "The suffix of patch file names.")
(defvar ngit-patch--reroll nil "The -v version, or nil.")
(defvar ngit-patch--name-max 64 "The longest patch file name.")
(defvar ngit-patch--mboxrd nil "Whether body lines like \"From \" are quoted.")
(defconst ngit-patch--part-mark "\001part\n"
  "The line that stands for the part separator until the mail is complete.")

(defvar ngit-patch--reverse nil "Whether -R swaps the two sides of each diff.")

(defun ngit-patch--diff-option-candidate-p (arg)
  "Cheaply identify ARG as a possible format-patch diff option."
  (or (member arg '("-W" "-D" "-a" "-S" "-G" "-M" "-p" "-C" "-w" "-b" "-U" "-R"))
      (member arg '("--ignore-all-space" "--ignore-space-change"
                    "--ignore-space-at-eol" "--ignore-cr-at-eol"
                    "--ignore-blank-lines"))
      (string-prefix-p "-M" arg)
      (string-prefix-p "-C" arg)
      (string-prefix-p "-I" arg)
      (and (> (length arg) 2)
               (or (and (memq (aref arg 0) '(?-))
                    (memq (aref arg 1) '(?S ?G ?U)))
               (and (= (aref arg 0) ?-)
                    (= (aref arg 1) ?-)
                    (let ((ch (aref arg 2)))
                      (pcase ch
                        (?s (or (string-prefix-p "--src-prefix" arg)
                                (string-prefix-p "--stat" arg)
                                (string-prefix-p "--shortstat" arg)
                                (string-prefix-p "--summary" arg)
                                (string-prefix-p "--skip-to" arg)
                                (string-prefix-p "--submodule" arg)))
                        (?d (or (string-prefix-p "--dst-prefix" arg)
                                (string-prefix-p "--dirstat" arg)
                                (string-prefix-p "--diff-filter" arg)
                                (string-prefix-p "--default-prefix" arg)))
                        (?l (string-prefix-p "--line-prefix" arg))
                        (?n (or (member arg '("--no-prefix" "--no-function-context"
                                          "--no-stat" "--numstat"
                                          "--no-text" "--no-ext-diff"
                                          "--no-textconv" "--no-rename-empty"
                                          "--no-compact-summary" "--no-renames"
                                          "--no-full-index" "--no-binary"
                                          "--no-abbrev" "--no-relative"))
                                (string-prefix-p "--no-full-index=" arg)
                                (string-prefix-p "--no-binary=" arg)
                                (string-prefix-p "--no-abbrev=" arg)
                                (string-prefix-p "--no-relative=" arg)))
                        (?o (or (string-prefix-p "--output-indicator-" arg)
                                (member arg '("--output-indicator-new"
                                              "--output-indicator-old"
                                              "--output-indicator-context"
                                              "--output"))
                                (string-prefix-p "--output=" arg)))
                        (?w (or (string-prefix-p "--ws-error-highlight" arg)
                                (string-prefix-p "--word-diff" arg)))
                        (?i (or (string-prefix-p "--inter-hunk-context" arg)
                                (string-prefix-p "--ignore-submodules" arg)
                                (string-prefix-p "--ita-" arg)
                                (string-prefix-p "--irreversible-delete" arg)
                                (string-prefix-p "--ignore-" arg)
                                (string-prefix-p "--ignore-matching-lines" arg)))
                        (?c (or (string-prefix-p "--compact-summary" arg)
                                (string-prefix-p "--cumulative" arg)
                                (string-prefix-p "--check" arg)
                                (string-prefix-p "--color-moved" arg)
                                (string-prefix-p "--color-words" arg)))
                        (?r (or (string-prefix-p "--rotate-to" arg)
                                (string-prefix-p "--rename-empty" arg)
                                (string-prefix-p "--relative" arg)
                                (string-prefix-p "--no-renames" arg)))
                        (?f (or (string-prefix-p "--function-context" arg)
                                (string-prefix-p "--find-object" arg)
                                (string-prefix-p "--find-renames" arg)
                                (string-prefix-p "--find-copies" arg)
                                (string-prefix-p "--full-index" arg)))
                        (?p (or (string-prefix-p "--pickaxe-" arg)
                                (string-prefix-p "--patience" arg)))
                        (?u (or (string-prefix-p "--submodule" arg)
                                (string-prefix-p "--unified" arg)))
                        (?t (string-prefix-p "--text" arg))
                        (?e (string-prefix-p "--ext-diff" arg))
                        (?m (or (string-prefix-p "--minimal" arg)
                                (string-prefix-p "--diff-algorithm" arg)))
                        (?h (string-prefix-p "--histogram" arg))
                        (?a (or (string-prefix-p "--anchored" arg)
                                (string-prefix-p "--abbrev" arg)
                                (string-prefix-p "--no-abbrev" arg)))
                        (?U (string-prefix-p "--unified" arg))
                        (?b (string-prefix-p "--binary" arg)))))))))


;;;###autoload
(defun ngit-cmd-format-patch (repo args)
  "Run format-patch; load its diff state only when such options are present."
  (when (member "-h" args)
    (require 'ngit-cli-usage)
    (ngit-cli-usage--exit "format-patch"))
  (let ((remaining nil) (diff-option nil)
        ;; format-patch does not read diff.submodule.
        (ngit-diff--submodule-format "short")
        (ngit-submodule-ignore-argument nil))
    ;; format.noprefix takes the place of diff.noprefix, whatever its value.
    (when (assoc "format.noprefix" (ngit-config-entries repo))
      (setq args (cons "--no-prefix" args)))
    (setq remaining args)
    (while (and remaining (not diff-option) (not (ngit--option-stop-p (car remaining))))
      (setq diff-option (ngit-patch--diff-option-candidate-p (car remaining))
            remaining (cdr remaining)))
    ;; diff.context and diff.interHunkContext need the diff option state.
    (unless diff-option
      (setq diff-option
            (seq-some (lambda (entry)
                        (member (car entry) '("diff.context" "diff.interhunkcontext")))
                      (ngit-config-entries repo))))
  (if diff-option
      (progn
        (require 'ngit-patch-diff-options)
        (ngit-patch-diff-options--run repo args))
    (ngit--cmd-format-patch-impl repo args))))

(defun ngit-patch--collect-diff (emit)
  "Return the diff from EMIT, saving any error for the mail writer."
  (let ((ngit--out nil))
    (unless ngit-patch--diff-failure
      (condition-case err
          (funcall emit)
        (error (setq ngit-patch--diff-failure err))))
    (apply #'concat (nreverse ngit--out))))

(defun ngit-format-patch--range-spec (repo commits)
  "Return the two-dot range covering COMMITS in REPO, or nil."
  (when commits
    (let* ((first (ngit-parse-commit-object repo (ngit-commit (car commits))))
           (parent (car (ngit--c-parents first))))
      (when parent (concat (ngit--c-hex parent) ".." (car (last commits)))))))

(defun ngit-format-patch--factor (value)
  "The number VALUE of --creation-factor."
  (unless (string-match-p "\\`-?[0-9]+\\'" value)
    (ngit--die-with 129 "error: option `creation-factor' expects a numerical value"))
  ;; A negative one means the default.
  (and (not (string-prefix-p "-" value)) (string-to-number value)))

(defun ngit-format-patch--comparison-title (name)
  "The heading of the comparison NAME with the version before this one."
  (let ((version (and ngit-patch--reroll (string-match-p "\\`[0-9]+\\'" ngit-patch--reroll)
                      (string-to-number ngit-patch--reroll))))
    (if (and version (> version 0)) (format "%s against v%d:\n" name (1- version))
      (concat name ":\n"))))

(defun ngit-format-patch--range-diff-text (repo previous current factor)
  "The range-diff from PREVIOUS to CURRENT, ORIGIN..HEAD, with FACTOR."
  (require 'ngit-range-diff)
  (let* ((head (substring current (+ 2 (string-search ".." current))))
         (old (if (string-match-p "\\.\\." previous) previous (concat head ".." previous))))
    (unless (or (string-match-p "\\.\\." previous) (ngit-rev-try repo previous))
      (ngit--die "fatal: bad revision '%s'" previous))
    (concat (ngit-format-patch--comparison-title "Range-diff")
            (ngit-range-diff-text repo old current (or factor 999)))))

(defun ngit-format-patch--interdiff-text (repo previous commits &optional indent)
  "Return the interdiff between PREVIOUS and one patch in COMMITS."
  (unless commits (ngit--die-with 129 "fatal: interdiff requires a patch"))
  (require 'ngit-diff)
  (let* ((old-hex (ngit-rev-try repo previous))
         (old-id (and old-hex (ngit-rev-lookup-commit repo old-hex t)))
         (new-id (ngit-rev-lookup-commit repo (car (last commits)) t)))
    (unless (and old-id new-id) (ngit--die-with 129 "error: malformed object name '%s'" previous))
    (let ((ngit--out nil)
          (ngit--out-externals nil))
      (ngit-cmd-diff repo (append (list "--no-color" "--no-ext-diff" "--no-textconv")
                                  (list old-id new-id)))
      (let* ((diff (apply #'concat (nreverse ngit--out)))
             (lines (split-string diff "\n" nil)))
        (when (and indent (not (string-empty-p diff)))
          (when (string-empty-p (car (last lines))) (setq lines (butlast lines)))
          (setq diff (concat (mapconcat (lambda (line) (concat "  " line)) lines "\n") "\n")))
        (concat (ngit-format-patch--comparison-title "Interdiff") diff)))))

(defun ngit-format-patch--append (mail &rest texts)
  "MAIL with TEXTS before its signature or its last MIME boundary."
  (let ((at (length mail)) (next nil))
    (when (string-match "\n-- \n\\(?:.\\|\n\\)*\\'" mail)
      ;; The last one: a patch can remove a line that looks the same.
      (setq next (match-beginning 0))
      (while next (setq at (1+ next) next (string-search "\n-- \n" mail (1+ next)))))
    ;; --attach and --inline end with a boundary, and no signature.
    (when (string-match "\n--[^\n]+--\n+\\'" mail)
      (setq at (match-beginning 0)))
    (concat (substring mail 0 at) (apply #'concat texts) (substring mail at))))

(defun ngit-patch--mail (repo hex number total numbered &optional items)
  (let* ((c (ngit-parse-commit-object repo (ngit-commit hex)))
         (parents (ngit--c-parents c))
         (old (and parents (ngit-unhex (ngit--c-tree (ngit-parse-commit-object repo (car parents))))))
         (new (ngit-unhex (ngit--c-tree c)))
         (changes (let ((raw (ngit-submodule-filter
                              repo (ngit-paths-filter-changes
                                    items (ngit-diff-trees repo old new) t)
                              'config)))
                    (when (and (boundp 'ngit-patch--relative-active)
                               (memq ngit-patch--relative-active '(t config)))
                      (setq raw (ngit-patch-diff-options--relative-changes raw)))
                    ;; diff_change swaps the sides before diffcore sees them.
                    (when ngit-patch--reverse
                      (setq raw (mapcar (lambda (ch) (ngit-diff--reverse-change repo ch)) raw)))
                    (if (and (eq ngit-patch--detect 'rename) (not ngit-patch--copies-harder))
                        (ngit-diffcore-rename repo raw nil ngit-patch--rename-minimum)
                      (require 'ngit-patch-diff-options)
                      (ngit-patch-diff-options--detect-changes repo raw old items))))
         (select-pairs (or ngit-diff--filter ngit-diff--pickaxe
                           ngit-diff--rotate-to ngit-diff--skip-to))
         (author (ngit--split-ident (ngit--c-author c)))
         (message (ngit--c-message c))
         (subject (ngit--subject message))
         (body (ngit--body-text c))
         (in-body (and ngit-patch--from-ident (ngit-patch-mail-in-body (car author))))
         (note (when (not (eq ngit-patch--notes-refs :disabled))
                 (require 'ngit-notes)
                 (ngit-notes-for-object repo hex ngit-patch--notes-refs t)))
         (ngit--out nil)
         (ngit-diff--binary-patch-function
          (when (or (not (boundp 'ngit-patch--binary-enabled))
                    ;; cmd_format_patch sets the binary flag only without --text.
                    (and ngit-patch--binary-enabled (not ngit-diff--force-text)))
           (lambda (old new)
            ;; Only a selected binary pair needs the literal encoder.
            (require 'ngit-binary-patch)
            (ngit-binary-patch-emit old new (ngit--loose-level repo))))))
    (when select-pairs
      (setq changes
            (condition-case err
                (ngit-diff-format--prepare-changes repo changes t)
              (invalid-regexp
               (if ngit-diff--pickaxe
                   (ngit--die-with 128
                                   "fatal: invalid regex: Invalid regular expression")
                 (signal (car err) (cdr err)))))))
    (ngit--emit "From " (if ngit-patch--zero-commit (make-string (length hex) ?0) hex)
                " Mon Sep 17 00:00:00 2001\n"
                (ngit-patch--from (or ngit-patch--from-ident (car author)))
                "Date: " (ngit-show-date (nth 1 author) (nth 2 author) '(rfc)) "\n"
                (ngit-patch--subject-prefix subject number total numbered
                                            ngit-patch--keep-subject)
                ;; need_8bit_cte: any non-ASCII byte in the message.
                (if (and (not ngit-patch--boundary)
                         (or (ngit-patch--non-ascii-p (ngit-patch--bytes message))
                             (and in-body (ngit-patch--non-ascii-p in-body))
                             (and ngit-patch--signoff
                                  (ngit-patch--non-ascii-p
                                   (ngit-patch--bytes (ngit-patch-mail--committer repo))))))
                    (concat "MIME-Version: 1.0\nContent-Type: text/plain; charset="
                        (ngit-i18n-charset) "\nContent-Transfer-Encoding: 8bit\n")
                  "")
                ngit-patch--extra-headers
                (if ngit-patch--boundary (ngit-patch-mail-multipart) "")
                "\n" (if in-body (concat in-body "\n") ""))
    (let ((text (if (string= body "") "" (ngit-patch--email-body body))))
      (when ngit-patch--mboxrd (setq text (ngit-patch-mail-quote-from text)))
      ;; pretty_print_commit trims a mail without a body to one blank line.
      (when (and ngit-patch--boundary (string= text ""))
        (setq ngit--out (list (concat (ngit--rtrim (apply #'concat (nreverse ngit--out)))
                                      "\n\n"))))
      (ngit--emit text))
    (when ngit-patch--signoff
      (setq ngit--out
            (list (ngit-patch-mail-signoff repo (apply #'concat (nreverse ngit--out))))))
    ;; The ordinary commit path does not need the extended mail renderer.
    (if (and changes (not note) (not ngit-patch--no-stat)
             (not ngit-patch--explicit-diff-format))
        (let* ((ngit--pp-color ngit-patch--color)
               (ngit-diff--mark-blank-eof ngit-patch--color)
               (_options (when ngit-patch--color (require 'ngit-diff-options)))
               (diff (ngit-patch--collect-diff
                      (lambda ()
                       (let* ((entries (ngit--stat-entries repo changes))
                              (entries (if (and (boundp 'ngit-patch--relative-active)
                                                (memq ngit-patch--relative-active '(t config)))
                                           (ngit-patch-diff-options--relative-stat-entries entries)
                                         entries))
                             (ngit--stat-width-fixed 72))
                         (ngit--emit-stat entries)
                         (ngit--emit-summary changes))
                       (ngit--emit "\n" (if ngit-patch--boundary ngit-patch--part-mark ""))
                       (setq ngit-diff--queue-total (length changes))
                       (dolist (change (ngit-diff--external-first repo changes))
                         (ngit--emit-patch
                          repo change
                          (if (boundp 'ngit-patch--context) ngit-patch--context 3)
                          ngit-patch--reverse))))))
          (ngit--emit "---\n"
                      (if ngit-patch--color
                          (progn (require 'ngit-format-patch-extra)
                                 (ngit-patch--color-moved-output diff repo))
                        diff)))
      (when (or changes ngit-patch--explicit-diff-format note)
        (require 'ngit-format-patch-extra)
        (ngit-patch--mail-extra-diff repo changes note)))
    (let ((mail (apply #'concat (nreverse ngit--out))))
      (when (and ngit-diff-format--line-prefix
                 (not (string= ngit-diff-format--line-prefix "")))
        (setq mail (ngit-diff-format--line-prefix-text mail ngit-diff-format--line-prefix)))
      (when ngit-patch--boundary
        ;; Git writes the separator without the line prefix.
        (let* ((mark (concat ngit-diff-format--line-prefix ngit-patch--part-mark))
               (at (string-search mark mail)))
          (when at
            (setq mail (concat (substring mail 0 at) (ngit-patch-mail-part)
                               (substring mail (+ at (length mark))))))))
      (if ngit-patch--diff-failure mail (concat mail (ngit-patch--tail))))))

(defun ngit-patch--signature-text ()
  "print_signature: the signature and the blank line after it, or nothing."
  (if (or (null ngit-patch--signature) (string= ngit-patch--signature "")) ""
    (concat "-- \n" ngit-patch--signature
            (if (string-suffix-p "\n" ngit-patch--signature) "" "\n") "\n")))

(defun ngit-patch--tail ()
  "What ends a patch mail: the closing boundary or the signature."
  (if ngit-patch--boundary (concat "\n--------------" ngit-patch--boundary "--\n\n\n")
    (ngit-patch--signature-text)))

(defun ngit-patch--output-name (number subject)
  "fmt_output_subject: the file name of mail NUMBER about SUBJECT."
  (let* ((stem (concat (if ngit-patch--reroll
                           (concat (ngit--sanitized-subject (concat "v" ngit-patch--reroll)) "-") "")
                       (format "%04d-" number) subject))
         (suffix (length ngit-patch--suffix))
         ;; Room for "0000-" and the suffix is always left.
         (max (if (<= ngit-patch--name-max (+ 5 suffix)) (+ 5 suffix) ngit-patch--name-max))
         (max (- max suffix 1)))
    (concat (if (> (length stem) max) (substring stem 0 max) stem) ngit-patch--suffix)))

(defun ngit-patch--email-body (body)
  "Format BODY like pretty.c's pp_remainder before the mail signature."
  ;; pretty.c:pp_remainder trims trailing whitespace per line. Clean bodies
  ;; need only the original terminal trim; keep the list walk for edge cases.
  (if (or (string-search " \n" body) (string-search "\t\n" body)
          (string-search "\r\n" body) (string-search "\v\n" body)
          (string-search "\f\n" body)
          (let ((n (length body)))
            (and (> n 0)
                 (memq (aref body (1- n)) '(?\s ?\t ?\r ?\v ?\f)))))
      (let ((lines (mapcar #'ngit--rtrim (split-string body "\n"))))
        (while (and lines (string= (car (last lines)) ""))
          (setq lines (butlast lines)))
        (if lines (concat (mapconcat #'identity lines "\n") "\n") ""))
    (let ((trimmed (ngit--rtrim body)))
      (if (string= trimmed "") "" (concat trimmed "\n")))))

(defun ngit-patch--single-pending (repo rev)
  "Return what to exclude when REV puts exactly one object in pending.
cmd_format_patch then marks that object uninteresting and adds HEAD, so
\"format-patch X\" is X..HEAD.  X^! and X^@ count X's parents: for a root
X^! (or a one-parent X^@) one object is left.  Return nil when REV is a
range or gives several objects; an unresolvable REV is returned as is,
so the walk reports it under its own name."""
  (let ((parents (lambda (name)
                   ;; NAME's parent ids, or the symbol bad when unresolvable.
                   (let ((hex (condition-case nil
                                  (ngit-peel repo (ngit-rev-parse repo name) 'commit)
                                (error nil))))
                     (if (not hex) 'bad
                       (mapcar (lambda (c) (ngit--c-hex c))
                               (ngit--c-parents (ngit-parse-commit-object repo (ngit-commit hex)))))))))
    (cond
     ((string-search ".." rev) nil)
     ((string-match "\\`\\(.+\\)\\^!\\'" rev)
      (let ((base (match-string 1 rev)))
        (and (null (funcall parents base)) base)))
     ((string-match "\\`\\(.+\\)\\^@\\'" rev)
      (let ((ps (funcall parents (match-string 1 rev))))
        (and (consp ps) (null (cdr ps)) (car ps))))
     ((string-match-p "\\^-[0-9]*\\'" rev) nil)
     ((string-prefix-p "^" rev) (substring rev 1))
     (t rev))))

(defun ngit--cmd-format-patch-impl (repo args)
  (require 'ngit-diff)
  (let ((original-args args)
        (config-entries (ngit-config-entries repo))
        (ngit--attr-skip-index t)
        (ngit-patch--color nil) (stdout nil) (output-file nil)
        (ngit-patch--moved-settings nil) (ngit-patch--moved-palette nil)
        (numbered nil) (outdir nil) (revisions nil) (literal nil) (max-count nil)
        (cover nil) (cover-mode nil) (description-file nil)
        (range-diff nil) (interdiff nil) (creation-factor nil)
        (series nil) (mail-options nil)
        (ngit-patch--signoff nil) (ngit-patch--boundary nil) (ngit-patch--attachment nil)
        (ngit-patch--file-name nil) (ngit-patch--zero-commit nil)
        (ngit-patch--signature ngit-patch--version) (ngit-patch--from-ident nil)
        (ngit-patch--force-from nil) (ngit-patch--extra-headers "")
        (ngit-patch--encode-headers t) (ngit-patch--prefix "PATCH")
        (ngit-patch--suffix ".patch") (ngit-patch--reroll nil)
        (ngit-patch--name-max (let ((v (ngit-config-get repo "format.filenameMaxLength")))
                                (if v (string-to-number v) 64)))
        (ngit-patch--mboxrd nil)
        (ngit-patch--notes-refs :disabled)
        (ngit-patch--notes-default nil)
        (ngit-patch--keep-subject nil)
        (ngit-patch--explicit-diff-format nil) (ngit-patch--diff-formats nil)
        (ngit-patch--no-stat nil)
        (ngit-xdiff-ignore-regexes nil)
        (ngit-diff--word-diff-mode nil) (ngit-diff--word-diff-regex nil)
        (ngit-diff--word-diff-regex-cfg nil)
        (ngit-diff--color-moved-mode nil) (ngit-diff--color-moved-config-mode nil)
        (ngit-diff--color-moved-ws nil)
        ;; git_diff_ui_config's diff.renames, then the options in argv order.
        (ngit-patch--detect (if (assoc "diff.renames" (ngit-config-entries repo))
                                (progn (require 'ngit-patch-diff-options)
                                       (ngit-patch-diff-options--config-detect
                                        (ngit-config-entries repo)))
                              'rename))
        (ngit-patch--rename-minimum nil)
        (ngit-patch--copies-harder nil)
        (ngit-xdiff-algorithm nil) (ngit-xdiff-anchors nil)
        (ngit-xdiff-indent-heuristic (ngit-config-bool repo "diff.indentheuristic" t))
        (paths nil))
    (let ((entries config-entries) (option-config nil))
      (while (and entries (not option-config))
        (setq option-config
              (member (car (car entries))
                      '("diff.wordregex" "diff.colormoved" "diff.colormovedws"
                        "diff.algorithm" "diff.indentheuristic"))
              entries (cdr entries)))
    (when option-config
      (require 'ngit-diff-options)
      (ngit-diff-options--validate-algorithm-config repo)
      (ngit-diff-options--apply-config
       (ngit-diff-options--config-table config-entries)))
    )
    (let ((entries config-entries) (color-moved-config nil))
      (while (and entries (not color-moved-config))
        (setq color-moved-config (string= (car (car entries)) "diff.colormoved")
              entries (cdr entries)))
    (when color-moved-config
      (setq ngit-diff--color-moved-config-mode
            (ngit-diff-options--color-moved-config
             (ngit-config-get repo "diff.colormoved"))))
    )
    (ngit-diff-load-colors repo t)
    (dolist (entry config-entries)
      (when (and (string-prefix-p "format." (car entry))
                 (progn (require 'ngit-format-patch-mail)
                        (member (car entry) ngit-patch-mail-config-keys)))
        (unless mail-options (setq mail-options (ngit-patch-mail-new)))
        (ngit-patch-mail-config mail-options repo entry)))
    (while args
      (when (and (not literal) (string-prefix-p "-I" (car args)))
        (let ((tail (substring (car args) 2)))
          (setq args (cons (if (string= tail "") "--ignore-matching-lines"
                             (concat "--ignore-matching-lines=" tail))
                           (cdr args)))))
      (unless literal (setq args (ngit--short-options args nil "nNksq" "ov" nil t)))
      (let* ((arg (pop args))
             (option-result
              (and (not literal) (or (and (ngit-patch--diff-option-candidate-p arg)
                       (require 'ngit-patch-diff-options)
                       (when (ngit-patch-diff-options--option-p arg)
                         (ngit-patch-diff-options--parse arg args repo)))
                  (and (ngit-diff--advanced-option-p arg)
                       (require 'ngit-diff-options)
                       (ngit-diff-options--parse arg args "format-patch"))))))
        (cond ((equal arg "--") (setq paths args args nil))
              (literal (push arg revisions))
              ((ngit--end-of-options-p arg) (setq literal t) (push arg revisions))
              (option-result (setq args (cdr option-result)))
              ((string= arg "--stdout") (setq stdout t))
              ((member arg '("-k" "--keep-subject"))
               (setq ngit-patch--keep-subject t))
              ((string= arg "--notes")
               (setq ngit-patch--notes-default t
                     ngit-patch--notes-refs
                     (if (eq ngit-patch--notes-refs :disabled) nil
                       ngit-patch--notes-refs)))
              ((string-prefix-p "--notes=" arg)
               (require 'ngit-notes)
               (setq ngit-patch--notes-refs
                     (append (and (listp ngit-patch--notes-refs)
                                  ngit-patch--notes-refs)
                             (list (ngit-notes-normalize-ref
                                    (substring arg (length "--notes=")))))))
              ((string= arg "--no-notes")
               (setq ngit-patch--notes-refs :disabled
                     ngit-patch--notes-default nil))
              ((string-prefix-p "--range-diff=" arg)
               (setq range-diff (substring arg (length "--range-diff="))))
              ((string= arg "--range-diff")
               (unless args (ngit--option-missing "format-patch" arg))
               (setq range-diff (pop args)))
              ((string= arg "--no-range-diff") (setq range-diff nil))
              ((string-prefix-p "--creation-factor=" arg)
               (setq creation-factor (ngit-format-patch--factor (substring arg (length "--creation-factor=")))))
              ((string= arg "--creation-factor")
               (unless args (ngit--option-missing "format-patch" arg))
               (setq creation-factor (ngit-format-patch--factor (pop args))))
              ((string-prefix-p "--interdiff=" arg)
               (setq interdiff (substring arg (length "--interdiff="))))
              ((string= arg "--interdiff")
               (unless args (ngit--option-missing "format-patch" arg))
               (setq interdiff (pop args)))
              ((string= arg "--no-interdiff") (setq interdiff nil))
              ((string= arg "--output")
               (unless args (ngit--option-missing "format-patch" arg))
               (setq output-file (pop args))
               (require 'ngit-history-output)
               (ngit-history-output-write-file output-file ""))
              ((string-prefix-p "--output=" arg)
               (setq output-file (substring arg (length "--output=")))
               (require 'ngit-history-output)
               (ngit-history-output-write-file output-file ""))
              ((member arg '("-n" "--numbered")) (setq numbered t))
              ((member arg '("-N" "--no-numbered")) (setq numbered 'never))
              ((string-match "\\`-\\([0-9]+\\)\\'" arg)
               (setq max-count (string-to-number (match-string 1 arg))))
              ((member arg '("-o" "--output-directory")) (setq outdir (pop args)))
              ((ngit--color-option-p arg)
               (let ((value (cond ((string= arg "--color") "always")
                                  ((string= arg "--no-color") "never")
                                  (t (substring arg 8)))))
                 (unless (member value '("always" "never" "auto"))
                   (ngit--die-with 129 "error: option `color' expects \"always\", \"auto\", or \"never\""))
                 ;; Never a terminal here: auto is off.
                 (setq ngit-patch--color (string= value "always")
                       ngit-diff--word-color-no-ansi
                       (and (equal ngit-diff--word-diff-mode "color")
                            (not ngit-patch--color)))))
              ((string-prefix-p "--output-directory=" arg) (setq outdir (substring arg 19)))
              ((string= arg "--cover-letter") (setq cover t))
              ((string= arg "--no-cover-letter") (setq cover 'off))
              ((string-prefix-p "--cover-from-description=" arg)
               (setq cover-mode (substring arg 25)))
              ((string= arg "--cover-from-description")
               (unless args (ngit--option-missing "format-patch" arg))
               (setq cover-mode (pop args)))
              ((string-prefix-p "--description-file=" arg)
               (setq description-file (substring arg 19)))
              ((string= arg "--description-file")
               (unless args (ngit--option-missing "format-patch" arg))
               (setq description-file (pop args)))
              ;; Series options (threading, numbering, --base) live in a file
              ;; loaded only when one is given; other options stay refused.
              ((string-match-p "\\`--\\(?:no-\\)?\\(?:thread\\|in-reply-to\\|start-number\\|numbered-files\\|base\\)\\(?:=\\|\\'\\)" arg)
               (require 'ngit-format-patch-series)
               (setq series (or series (ngit-patch-series-new))
                     args (ngit-patch-series-option series arg args)))
              ((and (string-prefix-p "-" arg)
                    (progn (require 'ngit-format-patch-mail) (ngit-patch-mail-option-p arg)))
               (unless mail-options (setq mail-options (ngit-patch-mail-new)))
               (setq args (ngit-patch-mail-option mail-options repo arg args)))
              ((string-prefix-p "-" arg)
               (ngit--die "fatal: unrecognized argument: %s" arg))
              (t (push arg revisions)))))
    ;; git_format_config: format.coverLetter (bool or auto) and
    ;; format.coverFromDescription; the command line wins.
    (let ((entries config-entries) (config-cover nil) (config-mode nil))
      (while entries
        (let ((key (car (car entries))))
          (cond ((string= key "format.coverletter") (setq config-cover (car entries)))
                ((string= key "format.coverfromdescription")
                 (setq config-mode (cdr (car entries))))
                ;; diff.relative (git_diff_ui_config) applies unless the
                ;; command line said --relative or --no-relative.
                ((and (string= key "diff.relative")
                      (or (not (boundp 'ngit-patch--relative-active))
                          (memq ngit-patch--relative-active '(unset config))))
                 (require 'ngit-patch-diff-options)
                 (ngit-patch-diff-options--config-relative repo (cdr (car entries))))
                ((member key '("format.thread" "format.useautobase"))
                 (require 'ngit-format-patch-series)
                 (setq series (ngit-patch-series-config (or series (ngit-patch-series-new))
                                                        key (cdr (car entries)))))))
        (setq entries (cdr entries)))
      (when (or config-cover config-mode cover cover-mode range-diff interdiff)
        (require 'ngit-format-patch-cover)
        (when (and config-mode (not cover-mode))
          (setq cover-mode (ngit-patch-cover-mode config-mode)))
        (when cover-mode
          (setq cover-mode (if (symbolp cover-mode) cover-mode
                             (ngit-patch-cover-mode cover-mode))))
        (unless cover
          (setq cover (let ((value (cdr config-cover)))
                        (cond ((null config-cover) nil)
                              ((and (stringp value) (string= (downcase value) "auto")) 'auto)
                              ((ngit-config-bool repo "format.coverletter" nil) t)
                              (t 'off)))))))
    (when mail-options
      (ngit-patch-mail-finish mail-options)
      (unless stdout (setq ngit-patch--mboxrd nil))
      (unless (or numbered ngit-patch--keep-subject)
        (setq numbered (cdr (assq (aref mail-options 9) '((yes . t) (no . never)))))))
    (when (and ngit-patch--keep-subject (eq numbered t))
      (ngit--die-with 128 "fatal: options '-n' and '-k' cannot be used together"))
    (when (and ngit-patch--keep-subject mail-options (aref mail-options 4))
      (ngit--die "fatal: options '--subject-prefix/--rfc' and '-k' cannot be used together"))
    ;; notes.c resolves refs once before output, warning once for invalid
    ;; explicit refs rather than repeating the warning for every commit.
    (when (not (eq ngit-patch--notes-refs :disabled))
      (require 'ngit-notes)
      (setq ngit-patch--notes-refs
            (or (ngit-notes-resolve-refs
                 repo (if (and ngit-patch--notes-default
                                (null ngit-patch--notes-refs))
                          nil
                        (append (and ngit-patch--notes-default
                                     (ngit-notes--refs repo nil))
                                ngit-patch--notes-refs))
                 (not (null ngit-patch--notes-refs)))
                :disabled)))
    (when ngit-patch--color
      (let ((moved-requested
             (or (seq-some (lambda (entry)
                             (member (car entry) '("diff.colormoved" "diff.colormovedws")))
                           config-entries)
                 (seq-some (lambda (arg)
                             (or (string= arg "--color-moved")
                                 (string-prefix-p "--color-moved=" arg)
                                 (string= arg "--no-color-moved")
                                 (string-prefix-p "--color-moved-ws=" arg)
                                 (string= arg "--no-color-moved-ws")))
                           original-args))))
        (when moved-requested
          (require 'ngit-diff-options)
          (setq ngit-patch--moved-settings
                (ngit-diff-options--moved-settings repo original-args))
          (when (car ngit-patch--moved-settings)
            (setq ngit-patch--moved-palette
                  (ngit-diff-options--moved-palette))))))
    (when (and stdout outdir)
      (ngit--die "fatal: --stdout and --output-directory are mutually exclusive"))
    (when (and output-file stdout)
      (ngit--die "fatal: options '--stdout' and '--output' cannot be used together"))
    (when (and output-file outdir)
      (ngit--die "fatal: options '--output' and '--output-directory' cannot be used together"))
    (when (and mail-options (not stdout) (not output-file) (not outdir))
      (setq outdir (aref mail-options 10)))
    (setq revisions (nreverse revisions))
    (when (and literal (not (member "--" original-args)))
      (let ((operands (cdr (member "--end-of-options" revisions)))
            (ngit--commit-table (make-hash-table :test 'equal)))
        (while (and operands (not paths))
          (let ((arg (pop operands)))
            (if (eq (ngit--handle-revision repo arg 0 nil) 'not-a-rev)
                (progn
                  (setq paths (ngit-verify-paths repo arg operands nil
                                                 (lambda () (ngit--misspelt-revision repo arg))))
                  (setq revisions (butlast revisions (length paths))))
              (ngit--verify-revision-name repo arg))))))
    (let* ((items (and paths (ngit-pathspec-items
                             repo (mapcar (lambda (path)
                                            (if (or (string-prefix-p ":" path)
                                                    (equal (getenv "GIT_LITERAL_PATHSPECS") "1"))
                                                path
                                              (concat ":()" path))) paths))))
           (commits
            ;; format-patch walks as rev-list does: max_parents = 1 drops
            ;; merges, commit-date order, the newest N kept, then reversed.
            ;; The shared walk also brings revision.c's path pruning.
            (progn
              (require 'ngit-describe)
              (unless revisions
                (unless (ngit-resolve-ref repo "HEAD")
                  (let ((raw (ngit-read-ref repo "HEAD")))
                    (when (and raw (string-prefix-p "ref: refs/heads/" raw))
                      (ngit--die "fatal: your current branch '%s' does not have any commits yet"
                                 (substring raw 16))))))
              (let ((revs (or revisions '("HEAD")))
                    (ngit-inspect--implicit-separator (not (member "--" original-args))))
                ;; "format-patch X" without -N means X..HEAD.
                (let* ((operands (if literal (remove "--end-of-options" revs) revs))
                       (one (and (not max-count) (= (length operands) 1)
                                (not (and mail-options (aref mail-options 7)))
                                (ngit-patch--single-pending repo (car operands)))))
                  (when (and one literal (string-prefix-p "-" one))
                    (setq one (ngit-rev-try repo one)))
                  (when one (setq revs (list "--not" one "--not" "HEAD"))))
                (mapcar (lambda (commit) (ngit--c-hex commit))
                        (ngit-inspect--walk
                         repo (append '("--reverse" "--no-merges")
                                      (and max-count (list (format "--max-count=%d" max-count)))
                                      revs (list "--") paths))))))
           (walked commits)
           (commits
            (if (not (and mail-options (aref mail-options 8))) commits
              (let ((known (ngit-patch-mail-upstream-filter
                            repo (or revisions '("HEAD"))
                            (or max-count (aref mail-options 7)))))
                (seq-remove known commits))))
           (total (length commits)) (num 0) (quiet (and mail-options (aref mail-options 6)))
           (cover (and commits
                       (cond ((eq cover 'auto) (> total 1))
                             ((and (null cover) (> total 1)) (or range-diff interdiff))
                             (t (eq cover t)))))
           (current (progn
                      (when (and interdiff (not cover) (> total 1))
                        (ngit--die "fatal: --interdiff requires --cover-letter or single patch"))
                      (when (and creation-factor commits (not range-diff))
                        (ngit--die "fatal: the option '--creation-factor' requires '--range-diff'"))
                      (when (and range-diff (not cover) (> total 1))
                        (ngit--die "fatal: --range-diff requires --cover-letter or single patch"))
                      nil))
           (current (and range-diff commits
                         (or (ngit-format-patch--range-spec repo commits)
                             (if (string-match-p "\\.\\." range-diff)
                                 (ngit--die "fatal: failed to infer range-diff origin of current series")
                               (ngit-native-write-stderr
                                (format "warning: using '%s' as range-diff origin of current series\n" range-diff))
                               (concat range-diff ".." (car (last commits)))))))
           (numbered (and (not (eq numbered 'never)) (or numbered (> total 1) cover)))
           (start (if series (aref series 3) 1))
           (directory (file-name-as-directory (expand-file-name (or outdir default-directory)))))
      (when (and mail-options commits) (ngit-patch-mail-signature mail-options))
      (when series (ngit-patch-series-prepare series repo commits cover))
      (unless stdout (ngit-make-directory directory t))
      (when cover
        (ngit-patch-cover-check-options ngit-patch--color original-args)
        (let ((mail (ngit-patch-cover-letter
                     repo commits (+ start total -1) numbered items
                     (ngit-patch-cover-branch repo revisions max-count)
                     (or cover-mode 'message) description-file walked)))
          (when interdiff
            (setq mail (ngit-format-patch--append
                        mail (ngit-format-patch--interdiff-text repo interdiff commits))))
          (when range-diff
            (setq mail (ngit-format-patch--append
                        mail (ngit-format-patch--range-diff-text repo range-diff current creation-factor))))
          (when series (setq mail (ngit-patch-series-cover series mail)))
          ;; print_signature already ends the cover with a blank line.
          (if (or stdout output-file) (ngit--emit mail)
            (let ((name (if (and series (aref series 4)) "0"
                          (ngit-patch--output-name 0 "cover-letter"))))
              (ngit-write-file (expand-file-name name directory) mail)
              (unless quiet (ngit--emit (if outdir
                              (if (file-name-absolute-p outdir) (expand-file-name name directory)
                                (concat (file-name-as-directory outdir) name))
                            name)
                          "\n"))))))
      (dolist (hex commits)
        (setq num (1+ num))
        (let* ((actual (+ num start -1))
               (c (ngit-parse-commit-object repo (ngit-commit hex)))
               (name (if (and series (aref series 4)) (number-to-string actual)
                       (ngit-patch--output-name
                        actual (ngit--sanitized-subject (ngit-patch--subject (ngit--c-message c))))))
               (ngit-patch--file-name name)
               (ngit-patch--diff-failure nil)
               (mail (ngit-patch--mail repo hex actual (+ start total -1) numbered items))
               (mail (if (and interdiff (not cover) (= num 1))
                         (ngit-format-patch--append
                          mail "\n" (ngit-format-patch--interdiff-text repo interdiff commits t))
                       mail))
               (mail (if (and range-diff (not cover) (= num 1))
                         (ngit-format-patch--append
                          mail "\n" (ngit-format-patch--range-diff-text repo range-diff current creation-factor))
                       mail))
               (mail (if series
                         (ngit-patch-series-mail series mail hex actual
                                                 (and (= num 1) (not ngit-patch--diff-failure)))
                       mail)))
          (when ngit-patch--diff-failure
            (when (and stdout (not output-file)) (ngit--emit mail))
            (signal (car ngit-patch--diff-failure) (cdr ngit-patch--diff-failure)))
          (if (or stdout output-file) (ngit--emit mail
                          (if (< num total) (concat (or ngit-diff-format--line-prefix "") "\n")
                            ""))
            (let ((path (expand-file-name (decode-coding-string name 'utf-8) directory)))
              (ngit-write-file path mail)
              (unless quiet (ngit--emit (if outdir
                              (if (file-name-absolute-p outdir) path
                                (concat (file-name-as-directory outdir) name))
                            name)
                          "\n"))))))
      (if output-file
          (progn
            (require 'ngit-history-output)
            (ngit-history-output-write-file
             output-file (apply #'concat (nreverse ngit--out))))
        nil)
      0)))

(provide 'ngit-format-patch)

;;; ngit-format-patch.el ends here
