;;; ngit-subtree.el --- integrate and split repository subtrees -*- lexical-binding: t; -*-

(require 'ngit-describe)
(require 'ngit-branch)
(require 'ngit-rev-parse)
(require 'ngit-write)

(defconst ngit-subtree--commands '("add" "merge" "pull" "push" "split"))

(defun ngit-subtree--capture (command repo arguments)
  (let ((ngit--out nil))
    (funcall command repo arguments)
    (string-trim-right (apply #'concat (nreverse ngit--out)))))

(defun ngit-subtree--object (repo id)
  (cdr (ngit-read-object repo (ngit-unhex id))))

(defun ngit-subtree--resolve (repo name)
  (ngit-peel repo (ngit-rev-parse repo name) 'commit))

(defun ngit-subtree--tree (repo oid prefix)
  (condition-case nil
      (let ((tree (if prefix (ngit-rev-parse repo (concat oid ":" prefix))
                    (ngit-peel repo oid 'tree t))))
        (and tree (eq (car (ngit-read-object repo (ngit-unhex tree))) 'tree) tree))
    (error nil)))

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
                              (substring target 0 7) "\n\n"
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
      (when head (ngit--write-ref repo "ORIG_HEAD" head nil nil))
      (ngit--write-ref repo (or (car (ngit-rev-parse--full-ref repo "HEAD")) "HEAD")
                       new head "subtree: add")
      (unless quiet (ngit-native-write-stderr (format "Added dir '%s'\n" prefix)))
      0)))

(defun ngit-subtree--split-marker (repo oid prefix)
  (let ((raw (ngit-subtree--object repo oid)))
    (when (string-match-p (concat "^git-subtree-dir: " (regexp-quote prefix) "$") raw)
      (when (string-match "^git-subtree-split: \\([[:xdigit:]]+\\)$" raw)
        (match-string 1 raw)))))

(defun ngit-subtree--split-copy (repo original tree parents annotate)
  (let* ((raw (ngit-subtree--object repo original))
         (end (string-search "\n\n" raw))
         (header (substring raw 0 end))
         (message (substring raw (+ end 2)))
         (author (and (string-match "^author .*" header) (match-string 0 header)))
         (committer (and (string-match "^committer .*" header) (match-string 0 header))))
    (ngit-hex (ngit-write-object
               repo "commit"
               (concat "tree " tree "\n"
                       (mapconcat (lambda (parent) (concat "parent " parent "\n")) parents "")
                       author "\n" committer "\n\n"
                       (encode-coding-string (or annotate "") 'utf-8) message)))))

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

(defun ngit-subtree--split (repo prefix rev annotate branch onto ignore-joins rejoin
                                 squash message sign quiet debug)
  (unless (condition-case nil (ngit-subtree--resolve repo rev) (error nil))
    (ngit--die-with 1 "fatal: '%s' does not refer to a commit" rev))
  (let* ((rows (split-string (ngit-subtree--capture
                              #'ngit-cmd-rev-list repo
                              (list "--topo-order" "--reverse" "--parents" rev))
                             "\n" t))
         (mapped (make-hash-table :test 'equal))
         (input (ngit-subtree--resolve repo rev))
         (last nil)
         (n 0) (extra 0) (count 0)
         (joins (make-hash-table :test 'equal))
         (imported (make-hash-table :test 'equal)))
    (when debug (ngit-native-write-stderr (format "Splitting %s...\n" prefix)))
    (when onto
      (dolist (oid (split-string (ngit-subtree--capture #'ngit-cmd-rev-list repo (list onto))
                                 "\n" t))
        (puthash oid oid mapped)))
    (dolist (row rows)
      (let* ((parts (split-string row " " t))
             (oid (car parts))
             (join (ngit-subtree--split-marker repo oid prefix)))
        (when (and join
                   (or (not ignore-joins)
                       (and (cadr parts) (not (ngit-subtree--tree repo (cadr parts) prefix)))))
          (when (and onto (gethash join mapped))
            (ngit--die-with 1 "fatal: cache for %s already exists!" join))
          (puthash oid join joins)
          (unless (gethash join imported)
            (dolist (id (split-string (ngit-subtree--capture #'ngit-cmd-rev-list repo (list join))
                                      "\n" t))
              (puthash id t imported)
              (puthash id id mapped))))))
    (setq rows (seq-remove (lambda (row) (gethash (car (split-string row " " t)) imported)) rows)
          count (length rows))
    (dolist (row rows)
      (let* ((parts (split-string row " " t))
             (original (car parts))
             (tree (ngit-subtree--tree repo original prefix))
             (parents (delete-dups (delq nil (mapcar (lambda (oid) (gethash oid mapped))
                                                     (cdr parts)))))
             (join (gethash original joins))
             (new (or (gethash original mapped)
                      join
                      (if tree
                          (or (ngit-subtree--same-parent repo parents tree)
                              (ngit-subtree--split-copy repo original tree parents annotate))
                        (car parents)))))
        (setq n (1+ n))
        (when (and tree (not join)) (setq extra (1+ extra)))
        (unless quiet (ngit-native-write-stderr (format "%d/%d (%d) [0]\r" n count extra)))
        (when new
          (puthash original new mapped)
          (setq last new))))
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
      (ngit-cmd-merge
       repo (append (list "--no-ff" "-s" "ours" "-m"
                          (or message
                              (concat (format "Split '%s/' into commit '%s'\n\n" prefix last)
                                      (ngit-subtree--markers prefix input last)))
                          last)
                    (and squash (list "--squash")) (and sign (list sign))
                    (and quiet (list "-q")))))
    last))

(defun ngit-subtree--merge (repo prefix revision squash message sign quiet)
  (require 'ngit-merge)
  (let ((target revision))
    (when squash
      (let* ((rows (split-string (ngit-subtree--capture #'ngit-cmd-rev-list repo '("HEAD")) "\n" t))
             (previous (seq-find (lambda (oid) (ngit-subtree--split-marker repo oid prefix)) rows))
             (old (and previous (ngit-subtree--split-marker repo previous prefix))))
        (unless previous
          (ngit--die-with 1 "fatal: can't squash-merge: '%s' was never added." prefix))
        (if (equal old revision)
            (progn (ngit--emit (format "Subtree is already at commit %s.\n" revision))
                   (setq target nil))
          (setq target
                (ngit-subtree--commit
                 repo (ngit-peel repo revision 'tree) (list previous)
                 (concat "Squashed '" prefix "/' changes from " (substring old 0 7)
                         ".." (substring revision 0 7) "\n\n"
                         (ngit-subtree--markers prefix nil revision))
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

(defun ngit-cmd-subtree (repo args)
  "Run a subtree operation in REPO with ARGS."
  (when (and (ngit-repo-toplevel repo) (not (equal (ngit-paths-prefix repo) "")))
    (ngit--die-with 1 "You need to run this command from the toplevel of the working tree."))
  (let ((prefix nil) (quiet nil) (debug nil) (squash nil) (annotate nil)
        (rejoin nil) (ignore-joins nil) (branch nil) (onto nil) (message nil)
        (sign nil) (words nil) (done nil))
    (while args
      (let* ((word (pop args))
             (equal-pos (and (string-prefix-p "--" word) (string-search "=" word)))
             (key (if equal-pos (substring word 0 equal-pos) word))
             (value (and equal-pos (substring word (1+ equal-pos)))))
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
         ((string-prefix-p "-" key) (ngit-subtree--usage key))
         (t (push word words)))))
    (setq words (nreverse words))
    (let* ((command (pop words))
           (n (length words))
           (top (ngit-repo-toplevel repo)))
      (unless (member command ngit-subtree--commands)
        (ngit--die-with 1 "fatal: unknown command '%s'" (or command "")))
      (unless (and prefix (not (equal prefix "")))
        (ngit--die-with 1 "fatal: you must provide the --prefix option."))
      (setq prefix (directory-file-name prefix))
      (let ((invalid (if (member command '("split" "push"))
                         (unless rejoin (or (and squash "--squash") (and message "-m")))
                       (or (and annotate "--annotate") (and branch "-b") (and onto "--onto")
                           (and rejoin "--rejoin") (and ignore-joins "--ignore-joins")))))
        (when invalid
          (ngit--die-with 1 "fatal: the '%s' flag does not make sense with 'git subtree %s'."
                          invalid command)))
      (when (and top (not (equal command "add"))
                 (not (file-exists-p (expand-file-name prefix top))))
        (ngit--die-with 1 "fatal: '%s' does not exist; use 'git subtree add'" prefix))
      (when rejoin (ngit-subtree--clean repo))
      (pcase command
        ("add"
         (unless (memq n '(1 2)) (ngit--die-with 1 "fatal: you must provide a repository and ref or a commit"))
         (when (and top (file-exists-p (expand-file-name prefix top)))
           (ngit--die-with 1 "fatal: prefix '%s' already exists." prefix))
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
         (when (> n 1) (ngit--die-with 1 "fatal: you must provide exactly one commit"))
         (when (and top (not (file-exists-p (expand-file-name prefix top))))
           (ngit--die-with 1 "fatal: '%s' does not exist; use 'git subtree add'" prefix))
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
                (split (ngit-subtree--split repo prefix input annotate branch onto ignore-joins
                                            rejoin squash message sign quiet debug)))
           (require 'ngit-transport)
           (ngit-cmd-push repo (list (car words) (concat split ":refs/heads/" output)))))))))

(provide 'ngit-subtree)
