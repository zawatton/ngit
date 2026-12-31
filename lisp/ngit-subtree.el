;;; ngit-subtree.el --- integrate and split repository subtrees -*- lexical-binding: t; -*-

(require 'ngit-describe)
(require 'ngit-branch)
(require 'ngit-rev-parse)
(require 'ngit-write)

(declare-function ngit-sign--commit-data "ngit-sign")

(defconst ngit-subtree--commands '("add" "merge" "pull" "push" "split"))

(defun ngit-subtree--capture (command repo arguments)
  (let ((ngit--out nil))
    (funcall command repo arguments)
    (string-trim-right (apply #'concat (nreverse ngit--out)))))

(defun ngit-subtree--object (repo id)
  (cdr (ngit-read-object repo (ngit-unhex id))))

(defun ngit-subtree--resolve (repo name)
  (ngit-peel repo (ngit-rev-parse repo name) 'commit))

(defun ngit-subtree--tree (repo oid prefix &optional require-tree)
  (let* ((tree (condition-case nil
                   (if prefix (ngit-rev-parse repo (concat oid ":" prefix))
                     (ngit-peel repo oid 'tree t))
                 (error nil)))
         (type (and tree (car (ngit-read-object repo (ngit-unhex tree))))))
    (cond ((eq type 'tree) tree)
          ((and type require-tree)
           (ngit--die-with 1 "fatal: tree entry is of type %s, expected tree or commit" type)))))

(defun ngit-subtree--commit (repo tree parents message sign)
  (require 'ngit-commit-tree)
  (ngit-subtree--capture
   #'ngit-cmd-commit-tree repo
   (append (list tree) (apply #'append (mapcar (lambda (parent) (list "-p" parent)) parents))
           (and sign (list sign)) (list "-m" message))))

(defun ngit-subtree--markers (prefix mainline split)
  (concat "git-subtree-dir: " prefix "\n"
          (and mainline (concat "git-subtree-mainline: " mainline "\n"))
          "git-subtree-split: " split "\n"))

(defun ngit-subtree--fetch (repo remote ref)
  (require 'ngit-transport)
  (let ((status (ngit-cmd-fetch repo (list remote ref))))
    (when (and (numberp status) (/= status 0)) (ngit--die-with status "")))
  (ngit-subtree--resolve repo "FETCH_HEAD"))

(defun ngit-subtree--clean (repo)
  (require 'ngit-diff-plumbing)
  (let ((ngit-cli--option-dispatch-command "diff-files"))
    (unless (eq 0 (ngit-cmd-diff-plumbing repo '("--quiet" "--")))
      (ngit--die-with 1 "fatal: working tree has modifications.  Cannot add.")))
  (let ((ngit-cli--option-dispatch-command "diff-index"))
    (unless (eq 0 (ngit-cmd-diff-plumbing repo '("--cached" "--quiet" "HEAD" "--")))
      (ngit--die-with 1 "fatal: index has modifications.  Cannot add."))))

(defun ngit-subtree--add (repo prefix target squash message sign quiet)
  (let* ((head (ngit-resolve-ref repo "HEAD"))
         (source-tree (ngit-peel repo target 'tree))
         (import (if squash
                     (ngit-subtree--commit
                      repo source-tree nil
                      (concat "Squashed '" prefix "/' content from commit "
                              (ngit-abbrev repo target) "\n\n"
                              (ngit-subtree--markers prefix nil target))
                      sign)
                   target)))
    (require 'ngit-read-tree)
    (require 'ngit-write-tree)
    (ngit-cmd-read-tree repo (list "-u" (concat "--prefix=" prefix "/") target))
    (let* ((joined (ngit-subtree--capture #'ngit-cmd-write-tree repo nil))
           (log (if squash
                    (or message (format "Merge commit '%s' as '%s'" import prefix))
                  (concat (or message (format "Add '%s/' from commit '%s'" prefix target))
                          "\n\n" (ngit-subtree--markers prefix head target))))
           (new (ngit-subtree--commit repo joined (delq nil (list head import)) log sign)))
      (when head
        (ngit--write-ref repo "ORIG_HEAD" head (ngit-resolve-ref repo "ORIG_HEAD") nil))
      (ngit--write-ref repo (or (car (ngit-rev-parse--full-ref repo "HEAD")) "HEAD")
                       new head "subtree: add")
      (unless quiet (ngit-native-write-stderr (format "Added dir '%s'\n" prefix)))
      0)))

(defun ngit-subtree--record (repo oid prefix)
  "Return (MAINLINE . SPLIT) from OID's recorded subtree merge."
  (let ((raw (ngit-subtree--object repo oid)))
    (when (string-match-p (concat "^git-subtree-dir: " (regexp-quote prefix) "$") raw)
      (let ((mainline (and (string-match "^git-subtree-mainline: \\([[:xdigit:]]+\\)$" raw)
                           (match-string 1 raw))))
        (when (string-match "^git-subtree-split: \\([[:xdigit:]]+\\)$" raw)
          (cons mainline (match-string 1 raw)))))))

(defun ngit-subtree--split-marker (repo oid prefix)
  (cdr (ngit-subtree--record repo oid prefix)))

(defun ngit-subtree--trace (enabled format-string &rest args)
  (when enabled
    (ngit-native-write-stderr (apply #'format format-string args))))

(defun ngit-subtree--split-copy (repo original tree parents annotate sign)
  (let* ((raw (ngit-subtree--object repo original))
         (end (string-search "\n\n" raw))
         (header (substring raw 0 end))
         (message (substring raw (+ end 2)))
         (author (and (string-match "^author .*" header) (match-string 0 header)))
         (committer (and (string-match "^committer .*" header) (match-string 0 header)))
         (data (concat "tree " tree "\n"
                       (mapconcat (lambda (parent) (concat "parent " parent "\n")) parents "")
                       author "\n" committer "\n\n"
                       (encode-coding-string (or annotate "") 'utf-8) message)))
    (when sign
      (require 'ngit-sign)
      (let ((process-environment (copy-sequence process-environment)))
        (when (string-match "\\`committer \\(.*\\) <\\([^>]*\\)> " committer)
          (let ((name (match-string 1 committer))
                (email (match-string 2 committer)))
            (setenv "GIT_COMMITTER_NAME" name)
            (setenv "GIT_COMMITTER_EMAIL" email)))
        (setq data (ngit-sign--commit-data repo data (substring sign 2) 'commit-tree))))
    (ngit-hex (ngit-write-object repo "commit" data))))

(defun ngit-subtree--ancestor (repo a b)
  (or (equal a b)
      (progn
        (require 'ngit-merge-base)
        (eq 0 (ngit-cmd-merge-base repo (list "--is-ancestor" a b))))))

(defun ngit-subtree--same-parent (repo parents tree)
  (seq-find (lambda (parent)
              (and (equal tree (ngit-peel repo parent 'tree))
                   (seq-every-p (lambda (other) (ngit-subtree--ancestor repo other parent))
                                parents)))
            parents))

(defun ngit-subtree--mark-ancestry (repo pending marked)
  (while pending
    (let ((commit (pop pending)))
      (unless (gethash commit marked)
        (puthash commit commit marked)
        (setq pending (nconc (copy-sequence (ngit-commit-parents repo commit)) pending))))))

(defun ngit-subtree--split (repo prefix rev annotate branch onto ignore-joins rejoin
                                 squash message sign quiet debug)
  (unless (condition-case nil (ngit-subtree--resolve repo rev) (error nil))
    (ngit--die-with 1 "fatal: '%s' does not refer to a commit" rev))
  (let* ((options (list "--topo-order" "--reverse" "--parents" rev))
         (rows (split-string (ngit-subtree--capture #'ngit-cmd-rev-list repo options) "\n" t))
         (mapped (make-hash-table :test 'equal))
         (input (ngit-subtree--resolve repo rev))
         (onto-oid (and onto (ngit-subtree--resolve repo onto)))
         (last nil)
         (n 0) (extra 0) (count 0)
         (exclude nil)
         (cache (and debug (expand-file-name (format "subtree-cache/%d" (emacs-pid))
                                             (ngit-repo-gitdir repo)))))
    (when cache
      (make-directory cache t)
      (make-directory (expand-file-name "notree" cache) t)
      (ngit-subtree--trace debug "Splitting %s...\nUsing cachedir: %s\n" prefix cache))
    (when onto-oid
      (ngit-subtree--mark-ancestry repo (list onto-oid) mapped))
    (ngit-subtree--trace debug "Looking for prior splits...\n")
    (dolist (row (reverse rows))
      (let* ((parts (split-string row " " t))
             (oid (car parts))
             (record (ngit-subtree--record repo oid prefix))
             (mainline (car record))
             (split (cdr record)))
        (when (and split
                   (or (not ignore-joins)
                       (and (cadr parts) (not (ngit-subtree--tree repo (cadr parts) prefix)))))
          (ngit-subtree--trace debug "  Main is: '%s'\n" (or mainline ""))
          (when (and onto-oid (ngit-subtree--ancestor repo split onto-oid))
            (ngit--die-with 1 "fatal: cache for %s already exists!" split))
          (puthash split split mapped)
          (if mainline
              (progn
                (ngit-subtree--trace debug "    Prior: %s -> %s\n" mainline split)
                (puthash mainline split mapped)
                (setq exclude (nconc (copy-sequence (ngit-commit-parents repo mainline)) exclude)))
            (puthash oid split mapped)))))
    (when exclude
      (let ((seen (make-hash-table :test 'equal)))
        (ngit-subtree--mark-ancestry repo exclude seen)
        (setq rows (seq-remove (lambda (row)
                                 (gethash (car (split-string row " " t)) seen))
                               rows))))
    (setq count (length rows))
    (dolist (row rows)
      (let* ((parts (split-string row " " t))
             (original (car parts))
             (prior (gethash original mapped))
             (original-parents (cdr parts))
             (mapped-parents (delq nil (mapcar (lambda (oid) (gethash oid mapped)) original-parents)))
             (parents (delete-dups (copy-sequence mapped-parents)))
             (tree (unless prior (ngit-subtree--tree repo original prefix t)))
             (same (and tree (ngit-subtree--same-parent repo parents tree)))
             (new (or prior same
                      (and tree (ngit-subtree--split-copy repo original tree parents annotate sign)))))
        (setq n (1+ n))
        (unless quiet
          (ngit-native-write-stderr
           (if debug (format "progress: %d/%d (%d) [0]\n" n count extra)
             (format "%d/%d (%d) [0]\r" n count extra))))
        (ngit-subtree--trace debug "Processing commit: %s\n" original)
        (if prior
            (ngit-subtree--trace debug "  prior: %s\n" prior)
          (setq extra (1+ extra))
          (ngit-subtree--trace
           debug "  parents: %s\n  newparents: %s\n  tree is: %s\n"
           (mapconcat (lambda (parent) (concat parent " ")) original-parents "")
           (mapconcat #'identity mapped-parents "\n") (or tree ""))
          (when (and tree (not same))
            (ngit-subtree--trace debug "  copy_commit {%s} {%s} {%s}\n" original tree
                                 (mapconcat (lambda (parent) (concat " -p " parent)) parents "")))
          (when new (ngit-subtree--trace debug "  newrev is: %s\n" new)))
        (when new
          (puthash original new mapped)
          (setq last new))
        (when cache
          (ngit-write-file (expand-file-name (if tree original (concat "notree/" original)) cache)
                           (if new (concat new "\n") "")))))
    (setq last (or (gethash input mapped) last))
    (unless last (ngit--die-with 1 "fatal: no new revisions were found"))
    (when branch
      (let* ((ref (concat "refs/heads/" branch))
             (old (ngit-resolve-ref repo ref)))
        (when (and old (not (ngit-subtree--ancestor repo old last)))
          (ngit--die-with 1 "fatal: branch '%s' is not an ancestor of commit '%s'." branch last))
        (ngit--write-ref repo ref last old "subtree: split")
        (unless quiet
          (ngit-native-write-stderr (format "Created branch '%s'\n" branch)))))
    (when rejoin
      (require 'ngit-merge)
      (let* ((ngit--out nil)
             (status
              (ngit-cmd-merge
               repo (append (list "--no-ff" "--allow-unrelated-histories" (concat "-Xsubtree=" prefix) "-m"
                                  (or message
                                      (concat (format "Split '%s/' into commit '%s'\n\n" prefix last)
                                              (ngit-subtree--markers prefix input last)))
                                  last)
                            (and squash (list "--squash")) (and sign (list sign))
                            (and quiet (list "-q"))))))
        (ngit-native-write-stderr (apply #'concat (nreverse ngit--out)))
        (when (and (integerp status) (/= status 0))
          (ngit--die-with status ""))))
    last))

(defun ngit-subtree--squash-log (repo tip boundary label)
  (let ((ngit--commit-table (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        (pending nil)
        (lines nil))
    (ngit-subtree--mark-ancestry repo (list boundary) seen)
    (setq pending (list (ngit-parse-commit-object repo (ngit-commit tip))))
    (while pending
      (let* ((commit (pop pending))
             (oid (ngit--c-hex commit)))
        (unless (gethash oid seen)
          (puthash oid oid seen)
          (push (format "%s%s %s\n" label (ngit-abbrev repo oid)
                        (ngit--subject (ngit--c-message commit)))
                lines)
          (dolist (parent (ngit--c-parents commit))
            (unless (gethash (ngit--c-hex parent) seen)
              (setq pending (ngit--insert-by-date (ngit-parse-commit-object repo parent)
                                                   pending)))))))
    (apply #'concat (nreverse lines))))

(defun ngit-subtree--squash-message (repo prefix old new)
  (concat (format "Squashed '%s/' changes from %s..%s\n\n"
                  prefix (ngit-abbrev repo old) (ngit-abbrev repo new))
          (ngit-subtree--squash-log repo new old "")
          (ngit-subtree--squash-log repo old new "REVERT: ")
          "\n" (ngit-subtree--markers prefix nil new)))

(defun ngit-subtree--merge (repo prefix revision squash message sign quiet)
  (require 'ngit-merge)
  (let ((target revision))
    (when squash
      (let* ((rows (split-string (ngit-subtree--capture #'ngit-cmd-rev-list repo '("HEAD")) "\n" t))
             (previous (seq-find (lambda (oid) (ngit-subtree--split-marker repo oid prefix)) rows))
             (record (and previous (ngit-subtree--record repo previous prefix)))
             (old (cdr record)))
        (unless previous
          (ngit--die-with 1 "fatal: can't squash-merge: '%s' was never added." prefix))
        (if (equal old revision)
            (progn (ngit--emit (format "Subtree is already at commit %s.\n" revision))
                   (setq target nil))
          (setq target
                (ngit-subtree--commit
                 repo (ngit-peel repo revision 'tree) (list (if (car record) old previous))
                 (ngit-subtree--squash-message repo prefix old revision)
                 sign)))))
    (if target
        (ngit-cmd-merge repo (append (list "--no-ff" (concat "-Xsubtree=" prefix))
                                     (and message (list "-m" message)) (and sign (list sign))
                                     (and quiet (list "-q")) (list target)))
      0)))

(defconst ngit-subtree--usage-text
  (concat "usage: git subtree add   --prefix=<prefix> <commit>\n"
          "   or: git subtree add   --prefix=<prefix> <repository> <ref>\n"
          "   or: git subtree merge --prefix=<prefix> <commit>\n"
          "   or: git subtree split --prefix=<prefix> [<commit>]\n"
          "   or: git subtree pull  --prefix=<prefix> <repository> <ref>\n"
          "   or: git subtree push  --prefix=<prefix> <repository> <refspec>\n\n"
          "    -h, --help            show the help\n"
          "    -q, --quiet           quiet\n"
          "    -d, --debug           show debug messages\n"
          "    -P, --[no-]prefix ... the name of the subdir to split out\n\n"
          "options for 'split' (also: 'push')\n"
          "    --[no-]annotate ...   add a prefix to commit message of new commits\n"
          "    -b, --branch ...      create a new branch from the split subtree\n"
          "    --[no-]ignore-joins   ignore prior --rejoin commits\n"
          "    --[no-]onto ...       try connecting new tree to an existing one\n"
          "    --[no-]rejoin         merge the new branch back into HEAD\n\n"
          "options for 'add' and 'merge' (also: 'pull', 'split --rejoin', and 'push --rejoin')\n"
          "    --[no-]squash         merge subtree changes as a single commit\n"
          "    -m, --message ...     use the given message as the commit message for the merge commit\n\n"))

(defun ngit-subtree--usage (&optional option)
  (if option
      (ngit-native-write-stderr
       (concat (format "error: unknown option `%s'\n" (substring option 2))
               ngit-subtree--usage-text))
    (princ ngit-subtree--usage-text))
  (ngit--die-with 129 ""))

(defconst ngit-subtree--options
  '("--help" "--quiet" "--debug" "--prefix" "--no-prefix" "--annotate" "--no-annotate"
    "--branch" "--ignore-joins" "--no-ignore-joins" "--onto" "--no-onto"
    "--gpg-sign" "--no-gpg-sign" "--rejoin" "--no-rejoin" "--squash" "--no-squash" "--message"))

(defun ngit-subtree--option (word key)
  (let ((matches (and (> (length key) 2)
                      (string-prefix-p "--" key)
                      (seq-filter (lambda (name) (string-prefix-p key name))
                                  ngit-subtree--options))))
    (cond ((member key matches) key)
          ((cdr matches)
           (let ((last-name (car (last matches))))
             (ngit-native-write-stderr
              (format "error: ambiguous option: %s (could be %s or %s)\n"
                      (substring word 2)
                      (if (equal word "--no-") last-name (car (last matches 2)))
                      last-name)))
           (ngit-native-write-stderr ngit-subtree--usage-text)
           (ngit--die-with 129 ""))
          ((car matches))
          (t key))))

(defun ngit-cmd-subtree (repo args)
  "Run a subtree operation in REPO with ARGS."
  (unless (ngit-repo-toplevel repo)
    (ngit--die-with 1 "fatal: %s cannot be used without a working tree."
               (or (executable-find "git-subtree") "git-subtree")))
  (let ((prefix nil) (quiet nil) (debug nil) (squash nil) (annotate nil)
        (rejoin nil) (ignore-joins nil) (branch nil) (onto nil) (message nil)
        (sign nil) (words nil) (flags nil) (done nil))
    (while args
      (let* ((word (pop args))
             (equal-pos (and (string-prefix-p "--" word) (string-search "=" word)))
             (raw-key (if equal-pos (substring word 0 equal-pos) word))
             (key (if done raw-key (ngit-subtree--option word raw-key)))
             (value (and equal-pos (substring word (1+ equal-pos)))))
        (when (and (not done)
                   (member key '("--annotate" "--no-annotate" "--no-ignore-joins"
                                 "--ignore-joins" "--onto" "--no-onto" "--rejoin" "--no-rejoin"
                                 "--branch" "-b" "--squash" "--no-squash" "-m" "--message")))
          (push (if (equal key "--branch") "-b" key) flags))
        (cond
         (done (push word words))
         ((equal word "--") (setq done t))
         ((member word '("-h" "--help")) (ngit-subtree--usage))
         ((member key '("--prefix" "-P")) (setq prefix (or value (pop args))))
         ((and (string-prefix-p "-P" key) (> (length key) 2)) (setq prefix (substring key 2)))
         ((member key '("--quiet" "-q")) (setq quiet t))
         ((equal key "--no-prefix") (setq prefix nil))
         ((equal key "--no-debug") (setq debug nil))
         ((equal key "--no-rejoin") (setq rejoin nil))
         ((equal key "--no-ignore-joins") (setq ignore-joins nil))
         ((equal key "--no-annotate") (setq annotate nil))
         ((equal key "--no-onto") (setq onto nil))
         ((equal key "--no-quiet") (setq quiet nil))
         ((member key '("--debug" "-d")) (setq debug t))
         ((equal key "--squash") (setq squash t))
         ((equal key "--no-squash") (setq squash nil))
         ((equal key "--rejoin") (setq rejoin t))
         ((equal key "--ignore-joins") (setq ignore-joins t))
         ((equal key "--annotate") (setq annotate (or value (pop args))))
         ((equal key "--onto") (setq onto (or value (pop args))))
         ((member key '("--branch" "-b")) (setq branch (or value (pop args))))
         ((member key '("--message" "-m")) (setq message (or value (pop args))))
         ((equal key "--gpg-sign") (setq sign (if value (concat "-S" value) "-S")))
         ((equal key "--no-gpg-sign") (setq sign nil))
         ((string-prefix-p "-S" key) (setq sign key))
         ((string-prefix-p "-" key) (ngit-subtree--usage key))
         (t (push word words)))))
    (when (and (ngit-repo-toplevel repo) (not (equal (ngit-paths-prefix repo) "")))
      (ngit--die-with 1 "You need to run this command from the toplevel of the working tree."))
    (setq words (nreverse words))
    (let* ((command (pop words))
           (n (length words))
           (top (ngit-repo-toplevel repo)))
      (unless (member command ngit-subtree--commands)
        (ngit--die-with 1 "fatal: unknown command '%s'" (or command "")))
      (let* ((splitting (member command '("split" "push")))
             (disallowed (if splitting
                             (unless rejoin '("--squash" "--no-squash" "-m" "--message"))
                           '("--annotate" "--no-annotate" "--no-ignore-joins" "--ignore-joins"
                             "--onto" "--no-onto" "--rejoin" "--no-rejoin" "--branch" "-b")))
             (invalid (seq-find (lambda (flag) (member flag disallowed)) (nreverse flags))))
        (when invalid
          (ngit--die-with 1 "fatal: the '%s' flag does not make sense with 'git subtree %s'."
                          invalid command)))
      (unless (and prefix (not (equal prefix "")))
        (ngit--die-with 1 "fatal: you must provide the --prefix option."))
      (setq prefix (directory-file-name prefix))
      (if (equal command "add")
          (progn
            (unless (memq n '(1 2))
              (ngit--die-with 1 "fatal: you must provide a repository and ref or a commit"))
            (when (and top (file-exists-p (expand-file-name prefix top)))
              (ngit--die-with 1 "fatal: prefix '%s' already exists." prefix)))
        (when (and top (not (file-exists-p (expand-file-name prefix top))))
          (ngit--die-with 1 "fatal: '%s' does not exist; use 'git subtree add'" prefix)))
      (ngit-subtree--trace debug "command: {%s}\nquiet: {%s}\ndir: {%s}\nopts: {%s}\n\n"
                           command (if quiet "1" "") prefix (mapconcat #'identity words " "))
      (when (and rejoin (equal command "split")) (ngit-subtree--clean repo))
      (pcase command
        ("add"
         (ngit-subtree--clean repo)
         (ngit-subtree--add repo prefix
                            (if (= n 1) (ngit-subtree--resolve repo (car words))
                              (ngit--emit (format "git fetch %s %s\n" (car words) (cadr words)))
                              (ngit-subtree--fetch repo (car words) (cadr words)))
                            squash message sign quiet))
        ("merge"
         (unless (= n 1)
           (ngit--die-with 1 "fatal: you must provide exactly one revision, and optionally a repository. Got: '%s'"
                           (mapconcat #'identity words " ")))
         (ngit-subtree--clean repo)
         (ngit-subtree--merge repo prefix (ngit-subtree--resolve repo (car words))
                              squash message sign quiet))
        ("pull"
         (unless (= n 2) (ngit--die-with 1 "fatal: you must provide a repository and ref"))
         (ngit-subtree--clean repo)
         (ngit-subtree--merge repo prefix (ngit-subtree--fetch repo (car words) (cadr words))
                              squash message sign quiet))
        ("split"
         (ngit--emit (ngit-subtree--split repo prefix (or (car words) "HEAD")
                                          annotate branch onto ignore-joins rejoin
                                          squash message sign quiet debug) "\n")
         0)
        ("push"
         (unless (= n 2) (ngit--die-with 1 "fatal: you must provide a repository and refspec"))
         (ngit--emit (format "git push using:  %s %s\n" (car words) (cadr words)))
         (let* ((refspec (cadr words))
                (colon (string-search ":" refspec))
                (input (if colon (substring refspec 0 colon) "HEAD"))
                (output (if colon (substring refspec (1+ colon)) refspec))
                (split
                 (condition-case err
                     (progn
                       (when rejoin (ngit-subtree--clean repo))
                       (ngit-subtree--split repo prefix input annotate branch onto ignore-joins
                                            rejoin squash message sign quiet debug))
                   (ngit-fatal
                    (ngit--die-with (or (nth 2 err) 128) "%s\n" (cadr err))))))
           (require 'ngit-transport)
           (ngit-cmd-push repo (list (car words) (concat split ":refs/heads/" output)))))))))

(provide 'ngit-subtree)
