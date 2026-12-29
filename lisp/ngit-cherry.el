;;; ngit-cherry.el --- the cherry command -*- lexical-binding: t; -*-

;;; Commentary:

;; A port of Git v2.47.3 builtin/log.c cmd_cherry: list the commits of HEAD
;; which are not in UPSTREAM, marking with "-" those whose patch UPSTREAM
;; already has.  As in patch-ids.c, a commit is first compared by the paths
;; it changes; its full patch identity is computed only when they collide.

;;; Code:

(require 'ngit-log)
(require 'ngit-diff)

(declare-function ngit--upstream "ngit-status" (repo branch &optional first-merge))

(defun ngit-cherry--usage (&optional stdout)
  "Print the usage and stop with status 129."
  (require 'ngit-cli-usage)
  (if stdout
      (princ (ngit-cli--usage-text "cherry"))
    (ngit-native-write-stderr (ngit-cli--usage-text "cherry")))
  (ngit--die-with 129 ""))

(defun ngit-cherry--abbrev (text)
  "The length --abbrev=TEXT asks for."
  (unless (string-match-p "\\`[ \t]*[-+]?[0-9]*\\'" text)
    (ngit--die-with 129 "error: option `abbrev' expects a numerical value"))
  (let ((n (string-to-number text)))
    (cond ((= n 0) 0) ((< n 4) 4) (t (min n ngit-hash-hex)))))

(defun ngit-cherry--upstream (repo)
  "The upstream ref of the current branch, or nil."
  (let ((head (ngit-read-ref repo "HEAD")))
    (when (and head (string-prefix-p "ref: refs/heads/" head))
      (let ((branch (string-trim-right (substring head 16))))
        (require 'ngit-config)
        (require 'ngit-status)
        (and (ngit-config-get repo (concat "branch." branch ".remote"))
             (ngit-config-get-all repo (concat "branch." branch ".merge"))
             (ngit--upstream repo branch))))))

(defun ngit-cherry--commit (repo name)
  "The commit NAME stands for, dying as add_pending_commit does."
  (let* ((hex (ngit-rev-try repo name))
         (commit (and hex (ngit-rev-lookup-commit repo hex t))))
    (unless commit (ngit--die "fatal: unknown commit %s" name))
    commit))

(defun ngit-cherry--walk (repo include exclude &optional paths)
  "The non-merge commits of INCLUDE not reachable from EXCLUDE, oldest first.
INCLUDE is a commit name in hex and EXCLUDE a list of them.  PATHS, when
non-nil, is a compiled log pathspec."
  ;; A fresh commit table, so that one walk's flags do not reach another.
  (let ((ngit--commit-table (make-hash-table :test 'equal))
        (ngit--rv-repo repo)
        (ngit--rv-commits nil) (ngit--rv-limited nil) (ngit--rv-first-parent nil)
        (ngit--rv-paths paths) (ngit--rv-dense t) (ngit--rv-simplify-history t)
        (ngit--rv-rewrite-parents nil) (ngit--rv-topo nil) (ngit--rv-max-age nil)
        (ngit--rv-min-age nil) (ngit--rv-min-parents 0) (ngit--rv-max-parents 1)
        (ngit--rv-grep nil) (ngit--rv-max-count -1) (ngit--rv-skip 0)
        (ngit--rv-reverse nil) (ngit--rv-no-walk nil) (ngit--rv-cherry nil)
        (ngit--rv-side nil) (ngit--rv-ancestry nil) (ngit--rv-boundary nil)
        (ngit--rv-simplify-merges nil) (ngit--rv-follow nil)
        (out nil) c)
    (ngit-walk-prepare
     repo (cons (cons (ngit-commit include) 0)
                (mapcar (lambda (hex) (cons (ngit-commit hex) ngit-uninteresting))
                        exclude)))
    (while (setq c (ngit-walk-next)) (push c out))
    out))

(defun ngit-cherry--paths-key (repo c)
  "The paths and modes commit C changes."
  (ngit-parse-commit-object repo c)
  (let ((parent (car (aref c 11))))
    (when parent (ngit-parse-commit-object repo parent))
    (mapconcat (lambda (change)
                 (format "%s %o %o" (aref change 0) (aref change 2) (aref change 4)))
               (sort (ngit-diff-trees repo (and parent (ngit-unhex (aref parent 4)))
                                      (ngit-unhex (aref c 4)))
                     (lambda (a b) (string< (aref a 0) (aref b 0))))
               "\n")))

(defun ngit-cherry--present (repo mine theirs)
  "A table of the commits of MINE whose patch some commit of THEIRS has."
  (let ((present (make-hash-table :test 'eq))
        (paths (make-hash-table :test 'equal))
        (keys (make-hash-table :test 'eq)))
    (when theirs
      (dolist (c theirs) (push c (gethash (ngit-cherry--paths-key repo c) paths)))
      (dolist (c mine)
        (let ((candidates (gethash (ngit-cherry--paths-key repo c) paths)))
          (when candidates
            (let ((key (ngit-commit-patch-key repo c)))
              (when (seq-some
                     (lambda (other)
                       (equal key (or (gethash other keys)
                                      (puthash other (ngit-commit-patch-key repo other)
                                               keys))))
                     candidates)
                (puthash c t present)))))))
    present))

(defun ngit-cmd-cherry (repo args)
  "git cherry [-v] [<upstream> [<head> [<limit>]]]."
  (let ((verbose nil) (abbrev 0) (words nil))
    (while args
      (setq args (ngit--short-options args "cherry" "vh" "" nil))
      (let ((arg (pop args)))
        (cond
         ((ngit--option-stop-p arg) (setq words (append (reverse args) words) args nil))
         ((string= arg "-h") (ngit-cherry--usage t))
         ((string= arg "-v") (setq verbose t))
         ((string-prefix-p "--" arg)
          (let* ((eq (string-search "=" arg))
                 (name (substring arg 0 eq))
                 (value (and eq (substring arg (1+ eq))))
                 (all '("--verbose" "--no-verbose" "--abbrev" "--no-abbrev"))
                 (matches (if (member name all) (list name)
                            (seq-filter (lambda (o) (string-prefix-p name o)) all))))
            (unless (= (length matches) 1)
              (ngit--option-error "cherry" arg ""))
            (setq name (car matches))
            (when (and value (not (equal name "--abbrev")))
              (ngit--die-with 129 "error: option `%s' takes no value" (substring name 2)))
            (pcase name
              ("--verbose" (setq verbose t))
              ("--no-verbose" (setq verbose nil))
              ("--no-abbrev" (setq abbrev 0))
              (_ (setq abbrev (if value (ngit-cherry--abbrev value) t))))))
         ((and (string-prefix-p "-" arg) (not (string= arg "-")))
          (ngit--option-error "cherry" arg ""))
         (t (push arg words)))))
    (setq words (nreverse words))
    (let ((upstream nil) (head "HEAD") (limit nil))
      (pcase words
        (`(,u ,h ,l) (setq upstream u head h limit l))
        (`(,u ,h) (setq upstream u head h))
        (`(,u) (setq upstream u))
        (_ (unless (setq upstream (ngit-cherry--upstream repo))
             (ngit-native-write-stderr
              "Could not find a tracked remote branch, please specify <upstream> manually.\n")
             (ngit-cherry--usage))))
      (let ((tip (ngit-cherry--commit repo head))
            (base (ngit-cherry--commit repo upstream)))
        (unless (equal tip base)
          (let* ((theirs (ngit-cherry--walk repo base (list tip)))
                 (mine (ngit-cherry--walk
                        repo tip (cons base (and limit (list (ngit-cherry--commit repo limit))))))
                 (present (ngit-cherry--present repo mine theirs))
                 (length (cond ((eq abbrev t) (ngit-default-abbrev repo))
                               ((> abbrev 0) abbrev))))
            (dolist (c mine)
              (let ((hex (ngit--c-hex c)))
                (ngit--emit (if (gethash c present) "- " "+ ")
                            (if length (ngit-abbrev repo hex length) hex))
                (when verbose
                  ;; The commit-graph carries no message.
                  (ngit-parse-commit-object repo c)
                  (ngit--emit " " (ngit-pretty-builtin c 'oneline nil)))
                (ngit--emit "\n"))))))))
  0)

(provide 'ngit-cherry)

;;; ngit-cherry.el ends here
