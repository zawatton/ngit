;;; ngit-filter-branch.el --- rewrite commit history through filters -*- lexical-binding: t; -*-

(require 'ngit-describe)
(require 'ngit-write)
(require 'ngit-branch)
(require 'ngit-rev-parse)

(defconst ngit-filter-branch--usage
  (concat "usage: git filter-branch [--setup <command>] [--subdirectory-filter <directory>] [--env-filter <command>]\n"
          "\t[--tree-filter <command>] [--index-filter <command>]\n"
          "\t[--parent-filter <command>] [--msg-filter <command>]\n"
          "\t[--commit-filter <command>] [--tag-name-filter <command>]\n"
          "\t[--original <namespace>]\n"
          "\t[-d <directory>] [-f | --force] [--state-branch <branch>]\n"
          "\t[--] [<rev-list options>...]"))

(defvar ngit-filter-branch--active-filters nil)

(defconst ngit-filter-branch--filters
  '(("--setup" . "SETUP") ("--env-filter" . "ENV") ("--tree-filter" . "TREE")
    ("--index-filter" . "INDEX") ("--parent-filter" . "PARENT") ("--msg-filter" . "MSG")
    ("--commit-filter" . "COMMIT") ("--tag-name-filter" . "TAG")))

(defconst ngit-filter-branch--worker
  "read_value () { cat \"$NGIT_FB_DATA/$1\"; }
map () {
    case $1 in
        '') printf 'cat: %s/t/../map/: Is a directory\\n' \"$NGIT_FB_DATA\" >&2; return 1 ;;
        *[!0123456789abcdef]*) printf '%s\\n' \"$1\" ;;
        *) if test -f \"$NGIT_FB_DATA/map/$1\"; then cat \"$NGIT_FB_DATA/map/$1\";
           else printf '%s\\n' \"$1\"; fi ;;
    esac
}
skip_commit () {
    shift
    while test \"$#\" -ge 2; do shift; map \"$1\"; shift; done
}
git_commit_non_empty_tree () {
    if test \"$#\" -eq 3 && test \"$2\" = -p &&
       test \"$1\" = \"$(read_value parent_tree)\"
    then printf '%s\\n' \"$3\"
    else read_value candidate; printf '\\n'; fi
}
write_identities () {
    printf '%s' \"$GIT_AUTHOR_NAME\" > \"$NGIT_FB_DATA/an\"
    printf '%s' \"$GIT_AUTHOR_EMAIL\" > \"$NGIT_FB_DATA/ae\"
    printf '%s' \"$GIT_AUTHOR_DATE\" > \"$NGIT_FB_DATA/ad\"
    printf '%s' \"$GIT_COMMITTER_NAME\" > \"$NGIT_FB_DATA/cn\"
    printf '%s' \"$GIT_COMMITTER_EMAIL\" > \"$NGIT_FB_DATA/ce\"
    printf '%s' \"$GIT_COMMITTER_DATE\" > \"$NGIT_FB_DATA/cd\"
}
while IFS= read -r step
do
    status=0
    case $step in
    setup) eval \"$NGIT_FB_SETUP\" ;;
    env)
        GIT_COMMIT=$(read_value commit)
        GIT_AUTHOR_NAME=$(read_value an)
        GIT_AUTHOR_EMAIL=$(read_value ae)
        GIT_AUTHOR_DATE=$(read_value ad)
        GIT_COMMITTER_NAME=$(read_value cn)
        GIT_COMMITTER_EMAIL=$(read_value ce)
        GIT_COMMITTER_DATE=$(read_value cd)
        export GIT_COMMIT GIT_AUTHOR_NAME GIT_AUTHOR_EMAIL GIT_AUTHOR_DATE
        export GIT_COMMITTER_NAME GIT_COMMITTER_EMAIL GIT_COMMITTER_DATE
        eval \"$NGIT_FB_ENV\"
        status=$?
        write_identities
        ;;
    tree) eval \"$NGIT_FB_TREE\" ;;
    index) eval \"$NGIT_FB_INDEX\" ;;
    parent) eval \"$NGIT_FB_PARENT\" < \"$NGIT_FB_DATA/input\" > \"$NGIT_FB_DATA/output\" ;;
    msg) eval \"$NGIT_FB_MSG\" < \"$NGIT_FB_DATA/input\" > \"$NGIT_FB_DATA/output\" ;;
    commit)
        set --
        while IFS= read -r arg; do set -- \"$@\" \"$arg\"; done < \"$NGIT_FB_DATA/args\"
        eval \"$NGIT_FB_COMMIT\" < \"$NGIT_FB_DATA/input\" > \"$NGIT_FB_DATA/output\"
        ;;
    tag) eval \"$NGIT_FB_TAG\" < \"$NGIT_FB_DATA/input\" > \"$NGIT_FB_DATA/output\" ;;
    esac > \"$NGIT_FB_DATA/stdout\" < /dev/null
    result=$?
    test \"$step\" != env || result=$status
    printf '%03d\\n' \"$result\"
done
")

(defun ngit-filter-branch--capture (function repo args)
  "Run FUNCTION in REPO on ARGS, returning its buffered standard output."
  (let ((ngit--out nil))
    (funcall function repo args)
    (apply #'concat (nreverse ngit--out))))

(defun ngit-filter-branch--save (directory file contents)
  (ngit-write-file (expand-file-name file directory) (encode-coding-string contents 'utf-8)))

(defun ngit-filter-branch--bytes (directory file)
  (let ((path (expand-file-name file directory)))
    (if (file-exists-p path) (ngit--read-file path) "")))

(defun ngit-filter-branch--step (worker directory step &optional input)
  "Run one filter STEP on WORKER, using DIRECTORY for the input and output."
  (when input (ngit-write-file (expand-file-name "input" directory) input))
  (let ((output (expand-file-name "output" directory)))
    (when (file-exists-p output) (delete-file output)))
  (ngit-transport-write worker (concat step "\n"))
  (let ((status (ngit-transport-read worker 4 t))
        (text (ngit-filter-branch--bytes directory "stdout")))
    (unless (equal text "") (ngit--emit text))
    (unless (equal status "000\n")
      (ngit--die-with 1 "%s filter failed: %s" step
                      (or (cdr (assoc (upcase step) ngit-filter-branch--active-filters)) ""))))
  (ngit-filter-branch--bytes directory "output"))

(defun ngit-filter-branch--object (repo oid)
  (cdr (ngit-read-object repo (ngit-unhex oid))))

(defun ngit-filter-branch--tree (repo oid)
  "Return the tree named by commit OID."
  (let ((commit (ngit-filter-branch--object repo oid)))
    (substring commit 5 (+ 5 ngit-hash-hex))))

(defun ngit-filter-branch--identity (header key)
  (let ((pat (concat "^" key " \\(.*\\) <\\([^<>]*\\)> \\(.*\\)$")))
    (when (string-match pat header)
      (list (match-string 1 header) (match-string 2 header) (match-string 3 header)))))

(defun ngit-filter-branch--headers (directory header oid)
  (ngit-filter-branch--save directory "commit" oid)
  (cl-mapc (lambda (key value)
             (ngit-write-file (expand-file-name key directory) value))
           '("an" "ae" "ad" "cn" "ce" "cd")
           (append (ngit-filter-branch--identity header "author")
                   (ngit-filter-branch--identity header "committer"))))

(defun ngit-filter-branch--new-commit (repo directory tree parents message &optional dry-run)
  (ngit-hex
   (ngit-write-object
    repo "commit"
    (concat "tree " tree "\n"
            (mapconcat (lambda (oid) (concat "parent " oid "\n")) parents "")
            (mapconcat
             (lambda (identity)
               (concat (car identity) " "
                       (ngit-filter-branch--bytes directory (nth 1 identity)) " <"
                       (ngit-filter-branch--bytes directory (nth 2 identity)) "> "
                       (string-remove-prefix "@" (ngit-filter-branch--bytes directory
                                                                            (nth 3 identity)))
                       "\n"))
             '(("author" "an" "ae" "ad") ("committer" "cn" "ce" "cd")) "")
            "\n" message)
    dry-run)))

(defun ngit-filter-branch--tree-filters (repo scratch directory worker tree tree-filter index-filter)
  "Return TREE rewritten by TREE-FILTER or INDEX-FILTER."
  (if (not (or tree-filter index-filter)) tree
    (require 'ngit-read-tree)
    (require 'ngit-write-tree)
    (let* ((top (ngit-repo-toplevel scratch))
           (default-directory top)
           (ngit--invocation-directory top)
           (process-environment (copy-sequence process-environment)))
      (setenv "GIT_INDEX_FILE" (expand-file-name "index" directory))
      (setenv "GIT_DIR" (ngit-repo-gitdir repo))
      (setenv "GIT_WORK_TREE" top)
      (ngit-cmd-read-tree scratch (list "--reset" (if tree-filter "-u" "-i") tree))
      (when tree-filter
        (ngit-filter-branch--step worker directory "tree")
        (require 'ngit-add)
        (ngit-cmd-add scratch '("-A" "-f" "--" ".")))
      (when index-filter (ngit-filter-branch--step worker directory "index"))
      (string-trim
       (ngit-filter-branch--capture #'ngit-cmd-write-tree scratch nil)))))

(defun ngit-filter-branch--parents (output)
  (let ((words (split-string output "[ \t\n]+" t)) (parents nil))
    (while words
      (unless (and (equal (pop words) "-p") words)
        (ngit--die-with 1 "parent filter returned invalid parents"))
      (push (pop words) parents))
    (nreverse parents)))

(defun ngit-filter-branch--rewrite (repo scratch directory worker filters prefix prune row)
  "Rewrite one commit ROW and record its mapping in DIRECTORY."
  (let* ((oid (car row))
         (data (ngit-filter-branch--object repo oid))
         (separator (string-search "\n\n" data))
         (header (substring data 0 separator))
         (message (substring data (+ separator 2)))
         (tree (substring data 5 (+ 5 ngit-hash-hex)))
         (parents
          (delete-dups
           (apply #'append
                  (mapcar (lambda (id)
                            (let ((file (expand-file-name (concat "map/" id) directory)))
                              (if (file-exists-p file)
                                  (split-string (ngit--read-file file) "\n" t)
                                (list id))))
                          (cdr row))))))
    (when prefix
      (let* ((name (concat oid ":" prefix))
             (resolved (condition-case nil (ngit-rev-parse repo name) (error nil))))
        (setq tree (or resolved (ngit-hex (ngit-write-object repo "tree" ""))))))
    (ngit-filter-branch--headers directory header oid)
    (ngit-filter-branch--step worker directory "env")
    (setq tree (ngit-filter-branch--tree-filters
                repo scratch directory worker tree
                (assoc "TREE" filters) (assoc "INDEX" filters)))
    (when (assoc "PARENT" filters)
      (setq parents
            (ngit-filter-branch--parents
             (ngit-filter-branch--step
              worker directory "parent"
              (concat (mapconcat (lambda (id) (concat " -p " id)) parents "") "\n")))))
    (when (assoc "MSG" filters)
      (setq message (ngit-filter-branch--step worker directory "msg" message)))
    (let* ((parent-tree (and (= (length parents) 1)
                             (ngit-filter-branch--tree repo (car parents))))
           (new (if (and prune (equal tree parent-tree))
                    (car parents)
                  (ngit-filter-branch--new-commit repo directory tree parents message
                                                  (assoc "COMMIT" filters)))))
      (when (assoc "COMMIT" filters)
        (ngit-filter-branch--save directory "parent_tree" (or parent-tree ""))
        (ngit-filter-branch--save directory "candidate" new)
        (ngit-filter-branch--save directory "args"
                                  (concat tree "\n"
                                          (mapconcat (lambda (id) (concat "-p\n" id "\n"))
                                                     parents "")))
        (let ((filtered (string-trim-right
                         (ngit-filter-branch--step worker directory "commit" message))))
          (when (member new (split-string filtered "\n" t))
            (ngit-filter-branch--new-commit repo directory tree parents message))
          (setq new filtered)))
      (ngit-filter-branch--save directory (concat "map/" oid)
				(if (equal new "") "" (concat new "\n"))))))

(defun ngit-filter-branch--ref-names (repo &optional prefix)
  (mapcar #'car (ngit-list-refs repo prefix)))

(defun ngit-filter-branch--refs (repo revisions)
  "Get the positive refs selected by REVISIONS."
  (let ((names nil) (result nil))
    (while revisions
      (let ((arg (pop revisions)))
        (cond
         ((equal arg "--") (setq revisions nil))
         ((equal arg "--all") (setq names (nconc names (ngit-filter-branch--ref-names repo))))
         ((member arg '("--branches" "--tags" "--remotes"))
          (setq names (nconc names
                             (ngit-filter-branch--ref-names
                              repo (if (equal arg "--branches") "refs/heads/"
                                     (concat "refs/" (substring arg 2) "/"))))))
         ((or (string-prefix-p "-" arg) (string-prefix-p "^" arg)) nil)
         ((string-match "\\.\\.\\.?\\(.*\\)\\'" arg)
          (let ((right (match-string 1 arg)))
            (setq names (nconc names (list (if (equal right "") "HEAD" right))))))
         (t (setq names (nconc names (list arg)))))))
    (dolist (name names)
      (let ((resolved (ngit-rev-parse--full-ref repo name)))
        (when (and resolved (string-prefix-p "refs/" (car resolved)))
          (push resolved result))))
    (delete-dups (nreverse result))))

(defun ngit-filter-branch--mapped (repo directory oid remap)
  "Read OID's mapping, using its nearest rewritten ancestor with REMAP."
  (let ((queue (list oid))
        (visited (make-hash-table :test 'equal))
        (file nil))
    (while (and queue (not file))
      (let* ((commit (pop queue))
             (candidate (expand-file-name (concat "map/" commit) directory)))
        (unless (gethash commit visited)
          (puthash commit t visited)
          (if (file-exists-p candidate)
              (setq file candidate)
            (when remap
              (setq queue (nconc queue (copy-sequence (ngit-commit-parents repo commit)))))))))
    (if file (split-string (ngit--read-file file) "\n" t) (list oid))))

(defun ngit-filter-branch--update (repo directory refs original head remap)
  (let* ((head-ref (car (ngit-rev-parse--full-ref repo "HEAD")))
         (selected (assoc head-ref refs))
         (next (and selected head (car (ngit-filter-branch--mapped repo directory head remap)))))
    (when (and next (ngit-repo-toplevel repo) (not (equal next head))
               (not (equal (ngit-peel repo head 'tree) (ngit-peel repo next 'tree))))
      (require 'ngit-read-tree)
      (ngit-cmd-read-tree repo (list "-u" "-m" head next))))
  (dolist (ref refs)
    (let* ((name (car ref))
           (old (cdr ref))
           (commit (or (ngit-peel repo old 'commit t) old))
           (new (ngit-filter-branch--mapped repo directory commit remap)))
      (cond
       ((equal new (list commit))
        (ngit-native-write-stderr (format "WARNING: Ref '%s' is unchanged\n" name)))
       ((equal (length new) 1)
        (ngit--write-ref repo (concat original "/" name) commit nil nil)
        (when (equal old commit)
          (ngit--write-ref repo name (car new) old "filter-branch: rewrite"))
        (ngit--emit (format "Ref '%s' was rewritten\n" name))
        (when (and (not (equal old commit))
                   (not (assoc "TAG" ngit-filter-branch--active-filters)))
          (ngit-native-write-stderr
           (concat "WARNING: You said to rewrite tagged commits, but not the corresponding tag.\n"
                   "WARNING: Perhaps use '--tag-name-filter cat' to rewrite the tag.\n"))))
       ((not new)
        (require 'ngit-update-ref)
        (ngit--write-ref repo (concat original "/" name) commit nil nil)
        (when (equal old commit)
          (ngit-cmd-update-ref repo (list "-d" name old)))
        (ngit--emit (format "Ref '%s' was deleted\n" name)))))))

(defun ngit-filter-branch--tags (repo directory worker refs remap)
  "Rewrite tag REFS through WORKER's tag filter."
  (dolist (row refs)
    (let* ((ref (car row))
           (old (cadr row))
           (from (and old (ngit-peel repo old 'commit t)))
           (to (and from (car (ngit-filter-branch--mapped repo directory from remap)))))
      (when (and to (or (not (equal from to))
                        (file-exists-p (expand-file-name (concat "map/" from) directory))))
        (let* ((old-name (substring ref (length "refs/tags/")))
               (new-name (string-trim-right
                          (ngit-filter-branch--step worker directory "tag"
                                                    (concat old-name "\n"))))
               (new-ref (concat "refs/tags/" new-name)))
          (unless (equal new-name "")
            (let* ((old-object (ngit-read-object repo (ngit-unhex old)))
                   (data (cdr old-object))
                   (new
                    (if (eq (car old-object) 'tag)
                        (let* ((end (string-search "\n\n" data))
                               (header (substring data 0 end))
                               (tag (replace-regexp-in-string "^object [^\n]*" (concat "object " to) header t t))
                               (changed (concat
                                         (replace-regexp-in-string "^tag [^\n]*"
                                                                   (concat "tag " new-name) tag t t)
                                         (substring data end)))
                               (signature (string-search "\n-----BEGIN PGP SIGNATURE-----" changed)))
                          (ngit-hex (ngit-write-object repo "tag"
                                                       (if signature (substring changed 0 (1+ signature))
                                                         changed))))
                      to)))
              (ngit--emit (format "%s -> %s (%s -> %s)\n" old-name new-name from to))
              (ngit--write-ref repo new-ref new (ngit-resolve-ref repo new-ref) nil))))))))

(defun ngit-filter-branch--import-state (repo directory ref)
  "Load prior commit mappings stored under REF."
  (let* ((oid (and ref (ngit-resolve-ref repo ref)))
         (blob (and oid (condition-case nil
                            (ngit-rev-parse repo (concat oid ":filter.map"))
                          (error nil)))))
    (when ref
      (ngit-native-write-stderr
       (if oid (format "Populating map from %s (%s)\n" ref oid)
         (format "Branch %s does not exist. Will create\n" ref))))
    (when blob
      (dolist (line (split-string (ngit-filter-branch--object repo blob) "\n" t))
        (when (string-match "\\`\\([[:xdigit:]]+\\):\\(.*\\)\\'" line)
          (let ((from (match-string 1 line)) (to (match-string 2 line)))
            (when (= (length from) ngit-hash-hex)
              (ngit-filter-branch--save directory (concat "map/" from)
					(concat to "\n")))))))))

(defun ngit-filter-branch--export-state (repo directory ref)
  "Store the current commit mappings as a commit on REF."
  (when ref
    (ngit-native-write-stderr (format "Saving rewrite state to %s\n" ref))
    (require 'ngit-commit-tree)
    (let* ((map-dir (expand-file-name "map" directory))
           (paths (directory-files map-dir nil "\\`[[:xdigit:]]+\\'"))
           (map (mapconcat
                 (lambda (old)
                   (concat old ":" (string-trim-right (ngit--read-file (expand-file-name old map-dir)))
                           "\n"))
                 paths ""))
           (blob (ngit-write-object repo "blob" map))
           (tree (ngit-hex (ngit-write-object repo "tree" (concat "100644 filter.map\0" blob))))
           (old (ngit-resolve-ref repo ref))
           (args (append (list tree) (and old (list "-p" old)) '("-m" "Sync")))
           (new (string-trim (ngit-filter-branch--capture #'ngit-cmd-commit-tree repo args))))
      (ngit--write-ref repo ref new old "filter-branch: save state"))))

(defun ngit-filter-branch--walk (repo revisions prefix)
  "Return the rewrite rows, including PREFIX alongside any explicit paths."
  (let* ((options '("--reverse" "--topo-order" "--parents"))
         (ordinary (append options revisions))
         (restricted (and prefix (append ordinary (unless (member "--" revisions) '("--"))
                                         (list prefix)))))
    (condition-case err
        (ngit-filter-branch--capture #'ngit-cmd-rev-list repo (or restricted ordinary))
      (ngit-fatal
       (when (and restricted (not (member "--" revisions)))
         (ngit-filter-branch--capture #'ngit-cmd-rev-list repo ordinary))
       (signal (car err) (cdr err))))))

(defun ngit-cmd-filter-branch (repo args)
  "Rewrite the selected commits and refs of REPO according to ARGS."
  (when (equal (car args) "-h")
    (princ (concat ngit-filter-branch--usage "\n"))
    (ngit--die-with 0 ""))
  (when (and (ngit-repo-toplevel repo) (not (equal (ngit-paths-prefix repo) "")))
    (ngit--die-with 1 "You need to run this command from the toplevel of the working tree."))
  (let ((filters nil) (prefix nil) (directory nil) (original "refs/original")
        (prune nil) (force nil) (state nil))
    (setq args
          (catch 'ngit-filter-options
            (while (and args (string-prefix-p "-" (car args)))
	      (let* ((option (pop args))
		     (entry (assoc option ngit-filter-branch--filters)))
		(cond
		 ((equal option "--") (throw 'ngit-filter-options args))
		 (entry (unless args (ngit--die-with 1 "%s" ngit-filter-branch--usage))
			(setf (alist-get (cdr entry) filters nil nil #'equal) (pop args)))
		 ((equal option "--subdirectory-filter")
		  (unless args (ngit--die-with 1 "%s" ngit-filter-branch--usage))
		  (setq prefix (pop args)))
		 ((equal option "--prune-empty") (setq prune t))
		 ((equal option "--original")
		  (unless args (ngit--die-with 1 "%s" ngit-filter-branch--usage))
		  (setq original (directory-file-name (pop args))))
		 ((equal option "--state-branch")
		  (unless args (ngit--die-with 1 "%s" ngit-filter-branch--usage))
		  (setq state (pop args)))
		 ((equal option "-d")
		  (unless args (ngit--die-with 1 "%s" ngit-filter-branch--usage))
		  (setq directory (pop args)))
		 ((member option '("-f" "--force")) (setq force t))
		 ((equal option "--all") (push option args) (throw 'ngit-filter-options args))
		 (t (ngit--die-with 1 "%s" ngit-filter-branch--usage)))))
            args))
    (unless (equal (getenv "FILTER_BRANCH_SQUELCH_WARNING") "1")
      (ngit--emit "WARNING: git-filter-branch has a glut of gotchas generating mangled history\n"
                  "\t rewrites.  Hit Ctrl-C before proceeding to abort, then use an\n"
                  "\t alternative filtering tool such as 'git filter-repo'\n"
                  "\t (https://github.com/newren/git-filter-repo/) instead.  See the\n"
                  "\t filter-branch manual page for more details; to squelch this warning,\n"
                  "\t set FILTER_BRANCH_SQUELCH_WARNING=1.\n"
                  "Proceeding with filter-branch...\n\n"))
    (when (and prune (assoc "COMMIT" filters))
      (ngit--die-with 1 "Cannot set --prune-empty and --commit-filter at the same time"))
    (let* ((top (or (ngit-repo-toplevel repo) (ngit-repo-gitdir repo)))
           (root (expand-file-name (or directory ".git-rewrite") top))
           (data root)
           (work (expand-file-name "t" root))
           (scratch (copy-sequence repo))
           (revisions (or args '("HEAD")))
           (refs (ngit-filter-branch--refs repo revisions))
           (existing (ngit-filter-branch--ref-names repo (concat original "/")))
           (ngit-filter-branch--active-filters filters)
           (worker nil)
           (remap (or prefix (cdr (member "--" revisions))))
           (head (ngit-resolve-ref repo "HEAD"))
           (tags (when (assoc "TAG" filters) (ngit-list-refs repo "refs/tags/"))))
      (when (and existing (not force))
        (ngit--die-with 1 "Cannot create a new backup.\nA previous backup already exists in %s/\nForce overwriting the backup with -f" original))
      (when (file-exists-p root)
        (ngit--die-with 1 "%s already exists, please remove it" root))

      (when (ngit-repo-toplevel repo)
        (require 'ngit-update-index)
        (require 'ngit-diff)
        (ngit-update-index-command repo '("-q" "--refresh"))
        (unless (eq 0 (ngit-cmd-diff repo '("--quiet" "--")))
          (ngit--die-with 1 "Cannot rewrite branches: You have unstaged changes."))
        (unless (eq 0 (ngit-cmd-diff repo '("--cached" "--quiet" "--")))
          (ngit--die-with 1 "Cannot rewrite branches: Your index contains uncommitted changes.")))
      (make-directory root)
      (unwind-protect
          (progn
            (make-directory work)
            (make-directory (expand-file-name "map" data))
            (aset scratch 2 work)
            (aset scratch 6 nil)
            (let ((process-environment (copy-sequence process-environment)))
              (setenv "GIT_DIR" (ngit-repo-gitdir repo))
              (setenv "GIT_INDEX_FILE" (expand-file-name "index" data))
              (setenv "GIT_WORK_TREE" work)
              (setenv "NGIT_FB_DATA" data)
              (dolist (filter filters) (setenv (concat "NGIT_FB_" (car filter)) (cdr filter)))
              (require 'ngit-transport)
              (setq worker (ngit-transport--spawn
                            (list "/bin/sh" "-c" ngit-filter-branch--worker)
                            process-environment work)))
            (ngit-filter-branch--import-state repo data state)
            (ngit-filter-branch--step worker data "setup")
            (let ((rows (split-string (ngit-filter-branch--walk repo revisions prefix) "\n" t)))
              (unless rows (ngit--die-with 2 "Found nothing to rewrite"))
              (unless refs (ngit--die-with 1 "You must specify a ref to rewrite."))
              (let ((count (length rows)) (number 0))
                (dolist (row rows)
                  (let ((items (split-string row " " t)))
                    (setq number (1+ number))
                    (ngit--emit (format "\rRewrite %s (%d/%d) (0 seconds passed, remaining 0 predicted)    "
                                        (car items) number count))
                    (ngit-filter-branch--rewrite repo scratch data worker filters prefix prune items))))
              (ngit--emit "\n"))
            (when (and force existing)
              (require 'ngit-update-ref)
              (dolist (ref existing)
                (ngit-cmd-update-ref repo (list "-d" ref))))
            (ngit-filter-branch--update repo data refs original head remap)
            (when (assoc "TAG" filters)
              (ngit-filter-branch--tags repo data worker tags remap))
            (ngit-filter-branch--export-state repo data state)
            (when (and head (ngit-repo-toplevel repo) (not (ngit-resolve-ref repo "HEAD")))
              (ngit--die "fatal: Not a valid object name HEAD"))
            0)
        (when worker (ngit-transport-close worker))
        (delete-directory root t)))))

(provide 'ngit-filter-branch)
