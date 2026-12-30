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

(defun ngit-replay--range-error (repo range)
  "Signal Git's ambiguous-range diagnostic for invalid RANGE endpoints."
  (let ((parts (split-string range "\\.\\.\\.?" nil)) bad)
    (when (> (length parts) 1)
      (dolist (part parts)
        (unless (or (string= part "") (ngit-rev-try repo part))
          (setq bad part)))
      (when bad
        (ngit--die-with
         128
         (concat "fatal: ambiguous argument '%s': unknown revision or path not in the working tree\n"
                 "Use '--' to separate paths from revisions, like this:\n"
                 "'git <command> [<revision>...] -- [<file>...]'")
         range)))))

(defun ngit-replay--rewrite (repo commits base)
  "Replay COMMITS in order on BASE and return (NEW-TIP . MAP).
MAP maps original commit ids to rewritten ids.  No ref or worktree is
changed; only commit and merge objects are written."
  (let ((tip base) (map nil))
    (dolist (hex commits)
      (let* ((raw (cdr (ngit-read-object repo (ngit-unhex hex))))
             (c (ngit-seq-commit-object repo hex))
             (parent (car (ngit-commit-parents repo hex)))
             (base-tree (or (and parent (ngit-seq-tree repo parent))
                            (ngit-unhex ngit-hash-empty-tree)))
             (ours-tree (ngit-seq-tree repo tip))
             (theirs-tree (ngit-seq-tree repo hex))
             (ngit-merge-in-memory t)
             (ngit-merge-ancestor-label (concat "parent of " (ngit-abbrev repo hex)))
             (result (ngit-merge-trees repo base-tree ours-tree theirs-tree
                                       (ngit-abbrev repo tip) (ngit-abbrev repo hex)))
             (tree (plist-get result :tree)))
        (unless parent
          (ngit--die-with 128 "fatal: replaying down to root commit is not supported yet!"))
        (when (or (plist-get result :conflicted) (plist-get result :conflicts))
          (ngit--die-with 1 ""))
        (let* ((author (and (string-match "\\(?:\\`\\|\n\\)author \\(.*\\)\n" raw)
                            (match-string 1 raw)))
               (message (and (string-match "\n\n" raw)
                             (substring raw (match-end 0))))
               (body (concat "tree " (ngit-hex tree) "\n"
                             (when tip (concat "parent " tip "\n"))
                             "author " author "\n"
                             "committer " (ngit-ident repo "COMMITTER") "\n\n"
                             (or message (ngit--c-message c))))
               (new (ngit-hex (ngit-write-object repo "commit"
                                                 (ngit-i18n-commit-object repo body)))))
          (push (cons hex new) map)
          (setq tip new))))
    (cons tip (nreverse map))))

(defun ngit-cmd-replay (repo args)
  "Run the experimental replay plumbing command."
  (catch 'ngit-replay-exit
   (let ((mode nil) (target nil) contained (ranges nil) parsed-in-order)
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help"))
          (throw 'ngit-replay-exit (ngit-replay--usage)))
         ((equal arg "--")
          (setq ranges (append (nreverse ranges) args) args nil parsed-in-order t))
         ((equal arg "--no-contained") (setq contained nil))
         ((equal arg "--contained") (setq contained t))
         ((member arg '("--no-onto" "--no-advance"))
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
         ((string-prefix-p "--" arg)
          (ngit--option-error "replay" arg "error: unknown option `%s'" arg))
         ((string-prefix-p "-" arg)
          (ngit--option-error "replay" arg "error: unknown option `%s'" arg))
         (t (push arg ranges)))))
    (unless parsed-in-order (setq ranges (nreverse ranges)))
    (unless (and mode ranges)
      (throw 'ngit-replay-exit
             (ngit-replay--usage "error: option --onto or --advance is mandatory\n")))
    (when (and contained (not (equal mode "--onto")))
      (ngit--die-with 128 "fatal: options '%s' and '--contained' cannot be used together"
                      mode))
    (when (and (equal mode "--advance")
               (not (ngit-resolve-ref
                     repo (if (string-prefix-p "refs/" target) target
                            (concat "refs/heads/" target)))))
      (ngit--die "fatal: argument to --advance must be a reference"))
    (when (and (equal mode "--onto")
               (seq-some (lambda (range) (not (string-match-p "\\.\\." range))) ranges))
      (ngit--die-with 128 "fatal: replaying down to root commit is not supported yet!"))
    (dolist (range ranges) (ngit-replay--range-error repo range))
    (let* ((commits (ngit-seq-commits repo ranges nil "replay"))
           (start (if (equal mode "--onto")
                      (ngit-seq-resolve repo target)
                    (ngit-seq-resolve repo target)))
           (rewritten (ngit-replay--rewrite repo commits start))
           (tip (car rewritten)) (mapping (cdr rewritten)))
      (cond
       ((equal mode "--advance")
        (let* ((ref (if (string-prefix-p "refs/" target) target
                      (concat "refs/heads/" target)))
               (old (ngit-resolve-ref repo ref)))
          (unless old (ngit--die "fatal: branch '%s' not found" target))
          (princ (format "update %s %s %s\n" ref tip old))))
       (contained
        (dolist (row (ngit-list-refs repo nil nil))
          (let* ((ref (car row)) (old (cadr row)) (new (cdr (assoc old mapping))))
            (when new (princ (format "update %s %s %s\n" ref new old))))))
       (t
        (let* ((range (car ranges))
               (parts (and range (split-string range "\\.\\.\\.?" nil)))
               (tip-name (and parts (car (last parts))))
               (candidate-ref (and tip-name
                                   (if (string-prefix-p "refs/" tip-name) tip-name
                                     (concat "refs/heads/" tip-name))))
               (ref (and candidate-ref (ngit-resolve-ref repo candidate-ref)
                         candidate-ref))
               (old (and ref (ngit-resolve-ref repo ref)))
               (new (and old (or (cdr (assoc old mapping))
                                 (and tip (ngit--c-hex tip))))))
          (unless ref
            (let* ((raw (ngit-read-ref repo "HEAD"))
                   (head-ref (and raw (string-prefix-p "ref: " raw) (substring raw 5)))
                   (head-old (and head-ref (ngit-resolve-ref repo head-ref))))
              (setq ref head-ref old head-old new (and old (cdr (assoc old mapping))))))
          (when (and ref old new)
            (princ (format "update %s %s %s\n" ref new old))))))
      0))))

(provide 'ngit-replay)
;;; ngit-replay.el ends here
