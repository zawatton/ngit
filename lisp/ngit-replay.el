;;; ngit-replay.el --- Replay commits without moving refs -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-sequencer)
(require 'ngit-for-each-ref)

(defun ngit-replay--usage (&optional diagnostic)
  (let ((text (concat
               "usage: (EXPERIMENTAL!) git replay ([--contained] --onto <newbase> | --advance <branch>) <revision-range>...\n\n"
               "    --[no-]advance <branch>\n"
               "                          make replay advance given branch\n"
               "    --[no-]onto <revision>\n"
               "                          replay onto given commit\n"
               "    --[no-]contained      advance all branches contained in revision-range\n\n")))
    (if diagnostic (ngit-native-write-stderr (concat diagnostic text)) (princ text)))
  129)

(defun ngit-replay--option-value-error (option)
  (ngit-native-write-stderr (format "error: option `%s' requires a value\n" option))
  129)

(defun ngit-replay--ambiguous-argument (arg)
  (ngit--die-with
   128
   (concat "fatal: ambiguous argument '%s': unknown revision or path not in the working tree.\n"
           "Use '--' to separate paths from revisions, like this:\n"
           "'git <command> [<revision>...] -- [<file>...]'")
   arg))

(defun ngit-replay--range-error (repo range)
  "Signal Git's diagnostic for invalid revision arguments."
  (let* ((revision (string-remove-prefix "^" range))
         (parts (split-string revision "\\.\\.\\.?" nil)))
    (if (cdr parts)
        (when (seq-some (lambda (part)
                          (not (or (string= part "") (ngit-rev-try repo part))))
                        parts)
          (ngit-replay--ambiguous-argument range))
      (unless (or (ngit-rev-try repo revision)
                  (cl-some (lambda (suffix) (string-suffix-p suffix revision)) '("^!" "^@"))
                  (string-search "^-" revision))
        (ngit-replay--ambiguous-argument range)))))

(defun ngit-replay--rewrite (repo commits base refs)
  "Replay COMMITS on BASE and return the last rewritten commit.
REFS groups the references to report by their original object IDs."
  (let ((tip base) (rewritten (make-hash-table :test 'equal)))
    (dolist (hex commits)
      (let* ((raw (cdr (ngit-read-object repo (ngit-unhex hex))))
             (c (ngit-seq-commit-object repo hex))
             (parents (ngit-commit-parents repo hex))
             (parent (car parents))
             (new-parent (or (gethash parent rewritten) base)))
        (unless parent
          (ngit--die-with 128 "fatal: replaying down to root commit is not supported yet!"))
        (when (cdr parents)
          (ngit--die-with 128 "fatal: replaying merge commits is not supported yet!"))
        (let* ((base-tree (ngit-seq-tree repo parent))
               (ours-tree (ngit-seq-tree repo new-parent))
               (theirs-tree (ngit-seq-tree repo hex))
               (ngit-merge-in-memory t)
               (ngit-merge-ancestor-label (concat "parent of " (ngit-abbrev repo hex)))
               (result (ngit-merge-trees repo base-tree ours-tree theirs-tree
                                         (ngit-abbrev repo new-parent) (ngit-abbrev repo hex)))
               (tree (plist-get result :tree)))
          (when (or (plist-get result :conflicted) (plist-get result :conflicts))
            (ngit--die-with 1 ""))
          (let* ((author (and (string-match "\\(?:\\`\\|\n\\)author \\(.*\\)\n" raw)
                              (match-string 1 raw)))
                 (message (and (string-match "\n\n" raw)
                               (substring raw (match-end 0))))
                 (body (concat "tree " (ngit-hex tree) "\n"
                               "parent " new-parent "\n"
                               "author " author "\n"
                               "committer " (ngit-ident repo "COMMITTER") "\n\n"
                               (or message (ngit--c-message c))))
                 (new (ngit-hex (ngit-write-object repo "commit"
                                                   (ngit-i18n-commit-object repo body)))))
            (puthash hex new rewritten)
            (dolist (ref (and refs (gethash hex refs)))
              (princ (format "update %s %s %s\n" ref new hex)))
            (setq tip new)))))
    tip))

(defun ngit-replay--revision-arguments (repo arguments)
  "Expand explicit revision flags from ARGUMENTS, preserving their order."
  (let (negative revisions)
    (dolist (arg arguments)
      (cond
       ((equal arg "--not") (setq negative (not negative)))
       (t
        (let ((tips (cond ((equal arg "--all") (mapcar #'car (ngit-list-refs repo "refs/" nil)))
                          ((string-prefix-p "-" arg)
                           (ngit--die-with 128 "error: unrecognized argument: %s" arg))
                          (t (list arg)))))
          (dolist (tip tips)
            (push (cond
                   ((not negative) tip)
                   ((string-prefix-p "^" tip) (substring tip 1))
                   ((string-match "\\`\\(.*\\)\\.\\.\\([^.].*\\)\\'" tip)
                    (concat (match-string 2 tip) ".." (match-string 1 tip)))
                   (t (concat "^" tip)))
                  revisions))))))
    (nreverse revisions)))

(defun ngit-replay--select-paths (repo commits paths)
  "Limit the proposed commits to changes matching PATHS."
  (if (not paths) commits
    (require 'ngit-pathspec)
    (let ((items (mapcar (lambda (path)
                           (or (ngit-pathspec-compile repo path)
                               (ngit-pathspec-compile repo (concat ":()" path))))
                         paths)))
      (seq-filter
       (lambda (hex)
         (seq-some (lambda (change) (ngit-pathspec-match-p items (aref change 0)))
                   (ngit-diff-trees repo (ngit-seq-parent-tree repo hex)
                                   (ngit-seq-tree repo hex))))
       commits))))

(defun ngit-replay--sources (ranges)
  "Return the positive tip revisions from RANGES, in argument order."
  (let (sources)
    (dolist (range ranges (nreverse sources))
      (unless (string-prefix-p "^" range)
        (let ((parts (split-string range "\\.\\.\\.?" nil)))
          (when (string-search "..." range)
            (push (if (equal (car parts) "") "HEAD" (car parts)) sources))
          (push (if (equal (car (last parts)) "") "HEAD" (car (last parts))) sources))))))

(defun ngit-replay--refs (repo sources contained)
  "Group source branch refs by their object IDs, in descending refname order."
  (let ((refs (make-hash-table :test 'equal)))
    (if contained
        (dolist (row (ngit-list-refs repo "refs/heads/" nil))
          (push (car row) (gethash (cadr row) refs)))
      (dolist (source sources)
        (let* ((resolved (ngit-dwim-ref repo source))
               (ref (car resolved))
               (old (cdr resolved)))
          (when (equal ref "HEAD")
            (let ((raw (ngit-read-ref repo "HEAD")))
              (setq ref (and raw (string-prefix-p "ref: " raw) (substring raw 5)))))
          (when (and ref (string-prefix-p "refs/heads/" ref))
            (cl-pushnew ref (gethash old refs) :test #'equal))))
      (maphash (lambda (old branches) (puthash old (sort branches #'string>) refs)) refs))
    refs))

(defun ngit-cmd-replay (repo args)
  "Run the experimental replay plumbing command."
  (catch 'ngit-replay-exit
   (let ((mode nil) (target nil) contained ranges paths)
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help" "--help-all"))
          (throw 'ngit-replay-exit (ngit-replay--usage)))
         ((equal arg "--")
          (if ranges (setq paths args) (setq ranges (nreverse args)))
          (setq args nil))
         ((equal arg "--no-contained") (setq contained nil))
         ((equal arg "--contained") (setq contained t))
         ((member arg '("--no-onto" "--no-advance"))
          (when (equal mode (concat "--" (substring arg 5)))
            (setq mode nil target nil))
          (when (and args (not (string-prefix-p "-" (car args)))) (pop args)))
         ((member arg '("--onto" "--advance"))
          (when mode
            (ngit--die-with 128 "fatal: %s and %s are incompatible"
                            mode arg))
          (unless args
            (throw 'ngit-replay-exit
                   (ngit-replay--option-value-error (substring arg 2))))
          (setq mode arg target (pop args)))
         ((string-match "\\`--\\(onto\\|advance\\)=\\(.+\\)\\'" arg)
          (when mode
            (ngit--die-with 128 "fatal: %s and --%s are incompatible"
                            mode (match-string 1 arg)))
          (setq mode (concat "--" (match-string 1 arg)) target (match-string 2 arg)))
         (t (push arg ranges)))))

    (unless mode
      (throw 'ngit-replay-exit
             (ngit-replay--usage "error: option --onto or --advance is mandatory\n")))
    (setq ranges (ngit-replay--revision-arguments repo (nreverse ranges)))
    (dolist (path paths)
      (unless (or (file-exists-p path) (file-symlink-p path))
        (ngit-replay--ambiguous-argument path)))
    (when (and contained (not (equal mode "--onto")))
      (ngit--die-with 128 "fatal: options '%s' and '--contained' cannot be used together"
                      mode))
    (dolist (range ranges) (ngit-replay--range-error repo range))
    (let* ((sources (ngit-replay--sources ranges))
           (advance (equal mode "--advance")))
      (unless sources (ngit--die "fatal: need some commits to replay"))
      (when (and (equal mode "--advance")
                 (not (ngit-resolve-ref
                       repo (if (string-prefix-p "refs/" target) target
                              (concat "refs/heads/" target)))))
        (ngit--die "fatal: argument to --advance must be a reference"))
      (when (and advance (cdr sources))
        (ngit--die "fatal: cannot advance target with multiple sources because ordering would be ill-defined"))
      (let* ((start (if advance
                      (ngit-seq-resolve repo target)
                    (let ((hex (ngit-rev-try repo target)))
                      (or (and hex (ngit-rev-lookup-commit repo hex t))
                          (ngit--die "fatal: Replaying down to root commit is not supported yet!")))))
             (commits (if (seq-some #'ngit-seq--range-arg-p ranges)
                          (ngit-seq-commits repo ranges nil "replay")
                        (ngit--die "fatal: replaying down to root commit is not supported yet!"))))
        (setq commits (ngit-replay--select-paths repo commits paths))
        (unless commits (ngit--die-with 1 ""))
        (let* ((refs (unless advance (ngit-replay--refs repo sources contained)))
               (tip (ngit-replay--rewrite repo commits start refs)))
          (when advance
            (let ((ref (if (string-prefix-p "refs/" target) target
                         (concat "refs/heads/" target))))
              (princ (format "update %s %s %s\n" ref tip start)))))))
    0)))


(provide 'ngit-replay)
;;; ngit-replay.el ends here
