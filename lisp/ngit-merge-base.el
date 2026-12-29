;;; ngit-merge-base.el --- the merge-base command -*- lexical-binding: t; -*-

;;; Commentary:

;; A port of Git v2.47.3 builtin/merge-base.c with get_octopus_merge_bases,
;; reduce_heads (commit-reach.c) and get_fork_point (commit.c).  The
;; merge-base walk itself is `ngit-merge-bases' in ngit-log.el.

;;; Code:

(require 'ngit-log)

(declare-function ngit--in-merge-bases "ngit-branch" (repo commit reference))
(declare-function ngit-rev--log-file "ngit-rev" (repo ref))
(defvar ngit--ref-rules)
(defvar ngit--rv-repo)

(defconst ngit-merge-base--options
  '(("--all" . all) ("--no-all" . no-all) ("--octopus" . octopus)
    ("--independent" . independent) ("--is-ancestor" . is-ancestor)
    ("--fork-point" . fork-point))
  "Long options in parse-options order.")

(defun ngit-merge-base--usage ()
  "Print the usage to stderr and stop with 129 (usage_with_options)."
  (require 'ngit-cli-usage)
  (ngit-native-write-stderr (ngit-cli--usage-text "merge-base"))
  (ngit--die-with 129 ""))

(defun ngit-merge-base--long (arg)
  "The option symbol ARG (a long option, possibly abbreviated) names."
  (let* ((eq (string-search "=" arg))
         (name (if eq (substring arg 0 eq) arg))
         (exact (assoc name ngit-merge-base--options))
         (matches (and (not exact)
                       (seq-filter (lambda (o) (string-prefix-p name (car o)))
                                   ngit-merge-base--options))))
    (cond
     ((and (or exact (= (length matches) 1)) eq)
      (ngit--die-with 129 "error: option `%s' takes no value"
                      (substring (car (or exact (car matches))) 2)))
     (exact (cdr exact))
     ((= (length matches) 1) (cdr (car matches)))
     ((cdr matches)
      ;; parse-options reports the first two candidates and prints the
      ;; usage on stdout for an ambiguous abbreviation.
      (ngit-native-write-stderr
       (format "error: ambiguous option: %s (could be %s or %s)\n"
               (substring name 2) (car (nth 0 matches)) (car (nth 1 matches))))
      (require 'ngit-cli-usage)
      (princ (ngit-cli--usage-text "merge-base"))
      (ngit--die-with 129 ""))
     (t (ngit--option-error "merge-base" arg "")))))

(defun ngit-merge-base--commit (repo arg)
  "The commit ARG names, dying as get_commit_reference does."
  (let ((hex (ngit-rev-try repo arg)))
    (unless hex (ngit--die "fatal: Not a valid object name %s" arg))
    (or (ngit-merge-base--peel repo hex)
        (ngit--die "fatal: Not a valid commit name %s" arg))))

(defun ngit-merge-base--peel (repo hex)
  "The commit HEX peels to, or nil after lookup_commit_reference's error."
  (let ((commit (ngit-rev-lookup-commit repo hex)))
    (and commit (ngit--parse (ngit-commit commit)))))

(defun ngit-merge-base--reduce (commits)
  "reduce_heads: drop repeats, then commits reachable from another."
  (let ((seen nil) (unique nil))
    (dolist (c commits)
      (unless (memq c seen) (push c seen) (push c unique)))
    (ngit--remove-redundant (nreverse unique))))

(defun ngit-merge-base--print (commits all)
  "Print COMMITS (only the first without ALL); return 1 when there is none."
  (if (null commits) 1
    (dolist (c (if all commits (list (car commits))))
      (ngit--emit (ngit--c-hex c) "\n"))
    0))

(defun ngit-merge-base--octopus (repo commits)
  "get_octopus_merge_bases of COMMITS."
  (let ((result (list (car commits))))
    (dolist (i (cdr commits))
      (let ((new nil))
        (dolist (j result)
          (setq new (append new (ngit-merge-bases repo i (list j)))))
        (setq result new)))
    result))

(defun ngit-merge-base--dwim (repo name)
  "(FULLNAME . HEX) for NAME as repo_dwim_ref finds it, dying when no
rule or several rules match."
  (let ((found nil) (count 0))
    (if (string-search "@{" name)
        (when (setq found (ngit-dwim-ref repo name)) (setq count 1))
      (unless (or (string-prefix-p "." name) (string-search "/." name))
        (dolist (rule ngit--ref-rules)
          (let* ((full (format rule name))
                 (hex (and (or (string-prefix-p "refs/" full)
                               (let ((case-fold-search nil))
                                 (string-match-p "\\`[A-Z_]+\\'" full)))
                           (ngit-resolve-ref repo full))))
            (when hex
              (setq count (1+ count))
              (unless found (setq found (cons full hex))))))))
    (cond ((= count 0) (ngit--die "fatal: No such ref: '%s'" name))
          ((> count 1) (ngit--die "fatal: Ambiguous refname: '%s'" name)))
    found))

(defun ngit-merge-base--fork-point (repo refname derived)
  "get_fork_point: the commit of REFNAME's reflog DERIVED forked from."
  (let* ((ref (ngit-merge-base--dwim repo refname))
         (file (ngit-rev--log-file repo (car ref)))
         (revs nil) (initial t)
         (add (lambda (hex)
                (unless (string-match-p "\\`0+\\'" hex)
                  (let ((c (and (ngit-object-exists-p repo (ngit-unhex hex))
                                (eq (car (ngit-read-object repo (ngit-unhex hex))) 'commit)
                                (ngit--parse (ngit-commit hex)))))
                    (when (and c (not (memq c revs))) (push c revs)))))))
    (when (file-readable-p file)
      (dolist (line (split-string (ngit--read-file file) "\n" t))
        (when (string-match "\\`\\([0-9a-f]\\{40,64\\}\\) \\([0-9a-f]\\{40,64\\}\\) " line)
          (let ((old (match-string 1 line)) (new (match-string 2 line)))
            (when initial (setq initial nil) (funcall add old))
            (funcall add new)))))
    (unless revs (funcall add (cdr ref)))
    (setq revs (nreverse revs))
    (when derived
      (let ((bases (ngit-merge-bases repo derived revs)))
        (and bases (null (cdr bases)) (memq (car bases) revs) (car bases))))))

(declare-function ngit-commit-graph--fanout-diagnostic "ngit-commit-graph" (path))

(defun ngit-merge-base--graph-diagnostic (repo)
  (let ((path (expand-file-name "info/commit-graph" (ngit--objects-dir repo))))
    (when (and (file-exists-p path) (ngit-config-bool repo "core.commitgraph" t))
      (require 'ngit-commit-graph)
      (let ((diagnostic (ngit-commit-graph--fanout-diagnostic path)))
        (when diagnostic (ngit-native-write-stderr diagnostic))))))

(defun ngit-cmd-merge-base (repo args)
  "git merge-base."
  (let ((all nil) (mode nil) (words nil))
    (setq ngit--rv-repo repo)
    (while args
      (setq args (ngit--short-options args "merge-base" "ah" "" nil))
      (let ((arg (pop args)))
        (cond
         ((ngit--option-stop-p arg) (setq words (append (reverse args) words) args nil))
         ((string= arg "-h") (ngit--option-help "merge-base"))
         ((string= arg "-a") (setq all t))
         ((string-prefix-p "--" arg)
          (let ((option (ngit-merge-base--long arg)))
            (pcase option
              ('all (setq all t))
              ('no-all (setq all nil))
              (_ (when (and mode (not (eq mode option)))
                   (ngit--die-with 129 "error: options '--%s' and '--%s' cannot be used together"
                                   option mode))
                 (setq mode option)))))
         ((and (string-prefix-p "-" arg) (not (string= arg "-")))
          (ngit--option-error "merge-base" arg ""))
         (t (push arg words)))))
    (setq words (nreverse words))
    (when (>= (length words) 2)
      (ngit-merge-base--graph-diagnostic repo))
    (pcase mode
      ('is-ancestor
       (when (< (length words) 2) (ngit-merge-base--usage))
       (when all
         (ngit--die "fatal: options '--is-ancestor' and '--all' cannot be used together"))
       (unless (= (length words) 2)
         (ngit--die "fatal: --is-ancestor takes exactly two commits"))
       (require 'ngit-branch)
       (let ((one (ngit-merge-base--commit repo (car words)))
             (two (ngit-merge-base--commit repo (cadr words))))
         (if (ngit--in-merge-bases repo one two) 0 1)))
      ('independent
       (when all
         (ngit--die "fatal: options '--independent' and '--all' cannot be used together"))
       (ngit-merge-base--print
        (ngit-merge-base--reduce
         (mapcar (lambda (w) (ngit-merge-base--commit repo w)) words))
        t))
      ('octopus
       (let ((commits (mapcar (lambda (w) (ngit-merge-base--commit repo w)) words)))
         (ngit-merge-base--print
          (and commits (ngit-merge-base--reduce (ngit-merge-base--octopus repo commits)))
          all)))
      ('fork-point
       (unless (<= 1 (length words) 2) (ngit-merge-base--usage))
       (let* ((name (or (cadr words) "HEAD"))
              (hex (condition-case err (ngit-rev-parse repo name)
                     (ngit-fatal (signal (car err) (cdr err)))
                     (error nil)))
              (derived (if hex (ngit-merge-base--peel repo hex)
                         (ngit--die "fatal: Not a valid object name: '%s'" name)))
              (fork (ngit-merge-base--fork-point repo (car words) derived)))
         (ngit-merge-base--print (and fork (list fork)) nil)))
      (_
       (when (< (length words) 2) (ngit-merge-base--usage))
       (let ((commits (mapcar (lambda (w) (ngit-merge-base--commit repo w)) words)))
         (ngit-merge-base--print (ngit-merge-bases repo (car commits) (cdr commits)) all))))))

(provide 'ngit-merge-base)

;;; ngit-merge-base.el ends here
