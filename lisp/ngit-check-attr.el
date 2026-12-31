;;; ngit-check-attr.el --- Inspect Git attributes -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-status)

(defconst ngit-check-attr--usage
  "usage: git check-attr [--source <tree-ish>] [-a | --all | <attr>...] [--] <pathname>...
   or: git check-attr --stdin [-z] [--source <tree-ish>] [-a | --all | <attr>...]

    -a, --[no-]all        report all attributes set on file
    --[no-]cached         use .gitattributes only from the index
    --[no-]stdin          read file names from stdin
    -z                    terminate input and output records by a NUL character
    --[no-]source <tree-ish>
                          which tree-ish to check attributes at

")

(defun ngit-check-attr--usage-error (message)
  (if (null message)
      (princ ngit-check-attr--usage)
    (ngit-native-write-stderr (concat "error: " message "\n" ngit-check-attr--usage)))
  (ngit--die-with 129 ""))

(defun ngit-cmd-check-attr (repo args)
  (let (all stdin nul names paths separated source
        (ngit--attr-index-only nil))
    (while args
      (let ((arg (pop args)))
        (cond
         (separated (push arg paths))
         ((equal arg "--") (setq separated t))
         ((member arg '("-a" "--all" "--no-all")) (setq all (not (equal arg "--no-all"))))
         ((member arg '("--cached" "--no-cached")) (setq ngit--attr-index-only (equal arg "--cached")))
         ((member arg '("--stdin" "--no-stdin")) (setq stdin (equal arg "--stdin")))
         ((equal arg "-z") (setq nul t))
         ((equal arg "--source")
          (unless args (ngit--die-with 129 "error: option `source' requires a value"))
          (setq source (pop args)))
         ((string-prefix-p "--source=" arg) (setq source (substring arg 9)))
         ((equal arg "-h") (ngit-check-attr--usage-error nil))
         ((string-prefix-p "-" arg)
          (ngit--die-with 129 "ngit: check-attr: unsupported option %s" arg))
         (t (push arg names)))))
    (setq names (nreverse names) paths (nreverse paths))
    (unless (or stdin separated)
      (setq paths (if all names (cdr names))
            names (if all nil (list (car names)))))
    (when (and all names) (ngit-check-attr--usage-error "Attributes and --all both specified"))
    (when (and stdin paths) (ngit-check-attr--usage-error "Can't specify files with --stdin"))
    (when (and (not all) (null (car names))) (ngit-check-attr--usage-error "No attribute specified"))
    (when (and (not stdin) (null paths)) (ngit-check-attr--usage-error "No file specified"))
    (dolist (name names)
      (unless (and (not (equal name "")) (ngit--attr-name-p name))
        (ngit--die "error: %s: not a valid attribute name" name)))
    (when stdin
      (dolist (line (split-string (ngit-native-read-stdin) (if nul "\0" "\n") t))
        (let ((quoted (and (not nul) (string-prefix-p "\"" line) (ngit--attr-unquote line))))
          (when (and (not nul) (string-prefix-p "\"" line)
                     (not (and quoted (= (cdr quoted) (length line)))))
            (ngit--die "fatal: line is badly quoted"))
          (push (decode-coding-string (if quoted (car quoted) line) 'utf-8) paths)))
      (setq paths (nreverse paths)))
    (setq source (or source (getenv "GIT_ATTR_SOURCE")))
    (let ((top (ngit-repo-toplevel repo))
          (query (if all 'all (delete-dups (copy-sequence names))))
          (ngit--attr-source-tree
           (when source
             (let* ((hex (condition-case nil (ngit-rev-parse repo source) (error nil)))
                    (_ (unless hex (ngit--die "fatal: %s: not a valid tree-ish source" source)))
                    (tree (ngit-rev-lookup-tree repo hex)))
               (unless tree (ngit--die "error: '%s' does not resolve to a tree" source))
               (if (= (length tree) ngit-hash-hex) (ngit-unhex tree) tree)))))
      (dolist (p paths)
        (when (and top
                   (or (file-name-absolute-p p)
                       (ngit-repo-invocation-inside-worktree-p repo))
                   (not (file-in-directory-p (expand-file-name p) top)))
          (ngit--die "fatal: '%s' is outside repository at '%s'" p (directory-file-name top)))
        (let* ((bp (encode-coding-string p 'utf-8))
               (path (if top (encode-coding-string (file-relative-name (expand-file-name p) top) 'utf-8)
                       bp))
               (attrs (ngit-attrs repo path query)))
          (dolist (a (if all attrs (mapcar (lambda (name) (assoc name attrs)) names)))
            (let* ((v (cdr a))
                   (value (if (symbolp v) (symbol-name v) v)))
              (if nul
                  (ngit--emit bp "\0" (car a) "\0" value "\0")
                (ngit--emit (ngit-quote-path bp) ": " (car a) ": " value "\n")))))))
    0))

(provide 'ngit-check-attr)
;;; ngit-check-attr.el ends here
