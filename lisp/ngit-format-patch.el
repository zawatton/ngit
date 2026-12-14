;;; ngit-format-patch.el --- Format-patch command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-patch)

(defvar ngit-patch--color nil
  "Non-nil when format-patch was given --color[=always].  Unlike diff and
log, format-patch ignores color.ui and color.diff.")

(defvar ngit-diff--aggregate-moved-output)
(defvar ngit-diff--color-moved-config-mode)
(defvar ngit-patch--moved-settings nil)
(defvar ngit-patch--moved-palette nil)

(defun ngit-patch--binary (repo old new)
  "Load the literal binary patch encoder only for a selected binary pair."
  (require 'ngit-binary-patch)
  (ngit-binary-patch-emit old new (ngit--loose-level repo)))

(defun ngit-patch--mail (repo hex number total numbered &optional items)
  (let* ((c (ngit-seq-commit-object repo hex))
         (parents (ngit--c-parents c))
         (old (and parents (ngit-seq-tree repo (ngit--c-hex (car parents)))))
         (new (ngit-unhex (ngit--c-tree c)))
         (changes (ngit-diffcore-rename
                   repo (ngit-paths-filter-changes items (ngit-diff-trees repo old new))))
         (author (ngit--split-ident (ngit--c-author c)))
         (message (ngit--c-message c))
         (subject (ngit--subject message))
         (body (ngit--body-text c))
         (ngit--out nil)
         (ngit-diff--binary-patch-function
          (lambda (old new) (ngit-patch--binary repo old new))))
    (ngit--emit "From " hex " Mon Sep 17 00:00:00 2001\n"
                (ngit-patch--from (car author))
                "Date: " (ngit-show-date (nth 1 author) (nth 2 author) '(rfc)) "\n"
                (ngit-patch--subject-prefix subject number total numbered)
                ;; need_8bit_cte: any non-ASCII byte in the message.
                (if (ngit-patch--non-ascii-p (ngit-patch--bytes message))
                    "MIME-Version: 1.0\nContent-Type: text/plain; charset=UTF-8\nContent-Transfer-Encoding: 8bit\n"
                  "")
                "\n")
    (unless (string= body "")
      (ngit--emit (string-trim-right body) "\n"))
    (ngit--emit "---\n")
    ;; Only the diff output is colored, never the headers, the message or
    ;; the signature.
    (let* ((ngit--pp-color ngit-patch--color)
           (ngit-diff--mark-blank-eof ngit-patch--color)
           (_options (when ngit-patch--color (require 'ngit-diff-options)))
           (diff (let ((ngit-diff--aggregate-moved-output t)
                       (ngit--out nil))
                   (let ((entries (ngit--stat-entries repo changes))
                         (ngit--stat-width-fixed 72))
                     (ngit--emit-stat entries)
                     (ngit--emit-summary changes))
                   (ngit--emit "\n")
                   (dolist (change changes) (ngit--emit-patch repo change 3))
                   (apply #'concat (nreverse ngit--out)))))
      (when ngit-patch--color
        (setq diff (ngit--color-log-diff diff))
        (when (and ngit-patch--moved-settings
                   (car ngit-patch--moved-settings)
                   (not ngit-diff--word-diff-mode))
          ;; format-patch has no per-commit emit_diff_symbol pass; classify
          ;; after all file pairs, like diff.c:diff_flush_patch_all_file_pairs.
          (require 'ngit-color-moved)
          (setq diff
                (ngit-color-moved-apply
                 diff (car ngit-patch--moved-settings)
                 (cdr ngit-patch--moved-settings) ngit-patch--moved-palette repo))))
      (ngit--emit diff))
    (ngit--emit "-- \n" ngit-patch--version "\n\n")
    (apply #'concat (nreverse ngit--out))))

(defun ngit-patch--filename-subject (subject)
  (ngit--sanitized-subject subject))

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
                               (ngit--c-parents (ngit-seq-commit-object repo hex))))))))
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

;;;###autoload
(defun ngit-cmd-format-patch (repo args)
  (require 'ngit-diff)
  (let ((original-args args)
        (config-entries (ngit-config-entries repo))
        (ngit-patch--moved-settings nil)
        (ngit-patch--moved-palette nil)
        (ngit--attr-skip-index t) (ngit-patch--color nil) (stdout nil) (numbered nil) (outdir nil) (revisions nil) (max-count nil)
        (ngit-xdiff-ignore-regexes nil)
        (ngit-diff--word-diff-mode nil) (ngit-diff--word-diff-regex nil)
        (ngit-diff--color-moved-mode nil) (ngit-diff--color-moved-config-mode nil)
        (ngit-diff--color-moved-ws nil)
        (ngit-xdiff-algorithm nil) (ngit-xdiff-anchors nil)
        (ngit-xdiff-indent-heuristic (ngit-config-bool repo "diff.indentheuristic" t))
        (paths nil))
    (when (and config-entries
               (seq-some (lambda (entry)
                           (member (car entry) '("diff.wordregex" "diff.colormoved"
                                                 "diff.colormovedws" "diff.algorithm"
                                                 "diff.indentheuristic")))
                         config-entries))
      (require 'ngit-diff-options)
      (ngit-diff-options--validate-algorithm-config repo)
      (ngit-diff-options--apply-config
       (ngit-diff-options--config-table config-entries)))
    (when (and config-entries
               (seq-some (lambda (entry) (string= (car entry) "diff.colormoved"))
                         config-entries))
      (setq ngit-diff--color-moved-config-mode
            (ngit-diff-options--color-moved-config
             (ngit-config-get repo "diff.colormoved"))))
    (while args
      (when (string-prefix-p "-I" (car args))
        (let ((tail (substring (car args) 2)))
          (setq args (cons (if (string= tail "") "--ignore-matching-lines"
                             (concat "--ignore-matching-lines=" tail))
                           (cdr args)))))
      (setq args (ngit--short-options args nil "nN" "o" nil t))
      (let* ((arg (pop args))
             (option-result
              (and (ngit-diff--advanced-option-p arg)
                   (require 'ngit-diff-options)
                   (ngit-diff-options--parse arg args "format-patch"))))
        (cond (option-result (setq args (cdr option-result)))
              ((string= arg "--stdout") (setq stdout t))
              ((string= arg "--") (setq paths args args nil))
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
              ((string-prefix-p "-" arg)
               (ngit--die "ngit: format-patch: unsupported argument %s" arg))
              (t (push arg revisions)))))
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
                  (ngit-diff-options--moved-palette repo))))))
    (when (and stdout outdir)
      (ngit--die "fatal: --stdout and --output-directory are mutually exclusive"))
    (setq revisions (nreverse revisions))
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
              (let ((revs (or revisions '("HEAD"))))
                ;; "format-patch X" without -N means X..HEAD.
                (let ((one (and (not max-count) (= (length revs) 1)
                                (ngit-patch--single-pending repo (car revs)))))
                  (when one (setq revs (list "--not" one "--not" "HEAD"))))
                (mapcar (lambda (commit) (ngit--c-hex commit))
                        (ngit-inspect--walk
                         repo (append '("--reverse" "--no-merges")
                                      (and max-count (list (format "--max-count=%d" max-count)))
                                      revs (list "--") paths))))))
           (total (length commits)) (num 0)
           (numbered (and (not (eq numbered 'never)) (or numbered (> total 1))))
           (width (max 4 (length (number-to-string total))))
           (name-max (let ((v (ngit-config-get repo "format.filenameMaxLength")))
                       (if v (string-to-number v) 64)))
           (directory (file-name-as-directory (expand-file-name (or outdir default-directory)))))
      (unless stdout (ngit-make-directory directory t))
      (dolist (hex commits)
        (setq num (1+ num))
        (let* ((c (ngit-seq-commit-object repo hex))
               (mail (ngit-patch--mail repo hex num total numbered items))
               (stem (concat (format (concat "%0" (number-to-string width) "d-") num)
                             (ngit-patch--filename-subject (ngit-patch--subject (ngit--c-message c)))))
               ;; fmt_output_subject: at most format.filenameMaxLength
               ;; (64) bytes with the suffix and a terminator.
               (name (concat (if (> (length stem) (- name-max 7)) (substring stem 0 (max 0 (- name-max 7))) stem)
                             ".patch")))
          (if stdout (ngit--emit mail (if (< num total) "\n" ""))
            (let ((path (expand-file-name (decode-coding-string name 'utf-8) directory)))
              (ngit-write-file path mail)
              (ngit--emit (if outdir
                              (if (file-name-absolute-p outdir) path
                                (concat (file-name-as-directory outdir) name))
                            name)
                          "\n")))))
      0)))

(provide 'ngit-format-patch)

;;; ngit-format-patch.el ends here
