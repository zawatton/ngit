;;; ngit-format-patch-base.el --- format-patch --base -*- lexical-binding: t; -*-

;;; Commentary:

;; builtin/log.c get_base_commit, prepare_bases and print_bases for
;; format-patch --base and format.useAutoBase.  Loaded only when one of
;; them is in effect.

;;; Code:

(require 'ngit-sequencer)
(require 'ngit-rev)
(require 'ngit-log)
(require 'ngit-format-patch-cover)

(declare-function ngit--upstream "ngit-status" (repo branch &optional first-merge))
(declare-function ngit--in-merge-bases "ngit-branch" (repo commit reference))
(declare-function ngit-inspect--walk "ngit-describe" (repo args &optional require-revision))

(defvar ngit--commit-table)

(defun ngit-patch-base--fail (die-on-failure fmt &rest args)
  "Die with FMT and ARGS when DIE-ON-FAILURE, else return nil."
  (when die-on-failure (apply #'ngit--die-with 128 fmt args)))

(defun ngit-patch-base--commit (repo name)
  "lookup_commit_reference_by_name for --base=NAME: a commit hex or death.
A name of another object type reports object_as_type's error first."
  (let* ((hex (condition-case nil (ngit-rev-parse repo name) (error nil)))
         (target (and hex (ngit-peel repo hex nil)))
         (type (and target (ngit--object-type repo target))))
    (cond ((eq type 'commit) target)
          (type (ngit--die-with 128 "error: object %s is a %s, not a commit\nfatal: unknown commit %s"
                                target type name))
          (t (ngit--die-with 128 "fatal: unknown commit %s" name)))))

(defun ngit-patch-base-commit (repo base-commit auto-base hexes)
  "get_base_commit for the series HEXES (oldest first); a hex or nil.
BASE-COMMIT is --base=<commit>; AUTO-BASE is `always' (--base=auto,
format.useAutoBase=true) or `whenable' (format.useAutoBase=whenAble), whose
failures return nil instead of dying."
  (let ((die (not (eq auto-base 'whenable))) (base nil) (failed nil))
    (if (not auto-base)
        (setq base (ngit-patch-base--commit repo base-commit))
      (require 'ngit-status)
      (let* ((branch (ngit-patch-cover--current-branch repo))
             (upstream (and (not (string= branch "")) (ngit--upstream repo branch)))
             (hex (and upstream (ngit-resolve-ref repo upstream))))
        (cond
         ((not upstream)
          (setq failed t)
          (ngit-patch-base--fail
           die "fatal: failed to get upstream, if you want to record base commit automatically,\nplease use git branch --set-upstream-to to track a remote branch.\nOr you could specify base commit by --base=<base-commit-id> manually"))
         ((not hex)
          (setq failed t)
          (ngit-patch-base--fail die "fatal: failed to resolve '%s' as a valid ref" upstream))
         (t
          (let ((bases (ngit-merge-bases repo (ngit-commit (ngit-peel repo hex nil))
                                         (mapcar #'ngit-commit hexes))))
            (if (and bases (null (cdr bases)))
                (setq base (ngit--c-hex (car bases)))
              (setq failed t)
              (ngit-patch-base--fail die "fatal: could not find exact merge base")))))))
    (unless failed
      ;; Pairwise merge bases of the series, reduced into its first slot.
      (let ((rev (vconcat (mapcar #'ngit-commit hexes))) (n (length hexes)))
        (while (and (not failed) (> n 1))
          (let ((i 0))
            (while (and (not failed) (< i (/ n 2)))
              (let ((mb (ngit-merge-bases repo (aref rev (* 2 i))
                                          (list (aref rev (1+ (* 2 i)))))))
                (if (and mb (null (cdr mb)))
                    (aset rev i (car mb))
                  (setq failed t)
                  (ngit-patch-base--fail die "fatal: failed to find exact merge base")))
              (setq i (1+ i)))
            (when (= (% n 2) 1) (aset rev i (aref rev (* 2 i))))
            (setq n (/ (1+ n) 2))))
        (unless failed
          (require 'ngit-branch)
          (cond
           ((not (ngit--in-merge-bases repo (ngit-commit base) (aref rev 0)))
            (setq failed t)
            (ngit-patch-base--fail die "fatal: base commit should be the ancestor of revision list"))
           ((member base hexes)
            (setq failed t)
            (ngit-patch-base--fail die "fatal: base commit shouldn't be in revision list"))))))
    (and (not failed) base)))

(defun ngit-patch-base-prepare (repo base hexes)
  "prepare_bases: (BASE . PREREQUISITE-PATCH-IDS) in print order.
The walk is HEXES ^BASE with max_parents 1 in topological order; commits of
the series are skipped and print_bases lists the rest last to first.
commit_patch_id is diff.c's stable patch id."
  (let ((series (make-hash-table :test 'equal)) (ids nil))
    (dolist (hex hexes) (puthash hex t series))
    (require 'ngit-describe)
    (dolist (c (ngit-inspect--walk
                repo (append hexes (list (concat "^" base) "--no-merges" "--topo-order"))))
      (let ((hex (ngit--c-hex c)))
        (unless (gethash hex series)
          (let ((id (ngit-seq-patch-id repo hex)))
            (unless id (ngit--die-with 128 "fatal: cannot get patch id"))
            (push (ngit-hex id) ids)))))
    (cons base ids)))

(defun ngit-patch-base-insert (mail info)
  "print_bases: INFO's lines before MAIL's closing signature.
format-patch always ends a mail with \"-- \\n\", the version and a blank line."
  (let ((at (- (length mail) (+ 4 (length ngit-patch--version) 2))))
    (concat (substring mail 0 at)
            "\nbase-commit: " (car info) "\n"
            (mapconcat (lambda (id) (concat "prerequisite-patch-id: " id "\n")) (cdr info) "")
            (substring mail at))))

(defun ngit-patch-base-info (repo base-option auto-base hexes)
  "The print_bases information for HEXES, or nil.
BASE-OPTION is the --base value (\"auto\" selects automatically and dies
on failure); AUTO-BASE comes from format.useAutoBase.  cmd_format_patch
resets the revision walk before each step, so each runs on fresh commit
flags."
  (let ((base (let ((ngit--commit-table (make-hash-table :test 'equal)))
                (if (equal base-option "auto")
                    (ngit-patch-base-commit repo nil 'always hexes)
                  (ngit-patch-base-commit repo base-option auto-base hexes)))))
    (when base
      (let ((ngit--commit-table (make-hash-table :test 'equal)))
        (ngit-patch-base-prepare repo base hexes)))))

(provide 'ngit-format-patch-base)

;;; ngit-format-patch-base.el ends here
