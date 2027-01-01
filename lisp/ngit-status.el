;;; ngit-status.el --- status, ls-files, config and check-attr -*- lexical-binding: t; -*-

;;; Commentary:

;; `status' in the long, short (-s) and porcelain v1 formats with git's
;; wording (wt-status.c, remote.c format_tracking_info), plus the small
;; inspection commands used to verify the index, config and attribute
;; layers against git.

;;; Code:

(require 'ngit-cli)
(require 'ngit-changes)

(declare-function ngit-status-submodule--limit "ngit-status-submodule" (repo))
(declare-function ngit-status-submodule-summary "ngit-status-submodule" (repo))

;;;; ls-files / config / check-attr

(defvar ngit-wt--strict-links)
(defun ngit--octal6 (mode)
  (let ((s (format "%o" mode)))
    (concat (make-string (max 0 (- 6 (length s))) ?0) s)))

(defconst ngit--quote-specials
  (let ((l (list "\"" "\\" (string 127))) (c 0))
    (while (< c 32) (push (string c) l) (setq c (1+ c)))
    l)
  "Single-byte strings whose presence forces C-style quoting (besides
bytes >= 128).")

(defun ngit--any-literal-p (literals s)
  "Non-nil when any string in LITERALS occurs in S.
NeLisp scans literal regexps quickly but character classes at ~0.5 ms
per byte, so each literal is searched on its own."
  (let ((found nil))
    (while (and literals (not found))
      (setq found (string-match-p (regexp-quote (car literals)) s)
            literals (cdr literals)))
    found))

(defun ngit-quote-paths (names)
  "Return NAMES (a vector) with each element quoted like `ngit-quote-path'.
Scanning every path byte by byte costs ~2.5 ms each in NeLisp, so valid
UTF-8 is detected by decoding and the remaining paths are searched as
one concatenation for each byte that needs quoting."
  (let* ((n (length names))
         (out (make-vector n nil))
         (plain nil) (i 0))
    (while (< i n)
      (let ((name (aref names i)))
        ;; An invalid byte stays one character, but takes two bytes.
        (let ((text (decode-coding-string name 'utf-8)))
          (if (= (length text) (string-bytes text) (length name))
              (push name plain)
            (aset out i (ngit-quote-path name)))))
      (setq i (1+ i)))
    (let* ((blob (apply #'concat plain))
           (special (ngit--any-literal-p ngit--quote-specials blob)))
      (setq i 0)
      (while (< i n)
        (unless (aref out i)
          (aset out i (if special (ngit-quote-path (aref names i)) (aref names i))))
        (setq i (1+ i))))
    out))

(defun ngit-cmd-ls-files (repo args)
  "Use the shared selector and invocation-relative listing implementation."
  (require 'ngit-ls-files)
  (ngit-cmd-list-files repo args))

(defun ngit-cmd-config (repo args)
  (let ((key (car (last args))))
    (unless (member "--get" args) (ngit--die "only config --get is supported"))
    (let ((v (ngit-config-get repo key)))
      (cond ((null v) 1)
            (t (ngit--emit (if (eq v t) "true" v) "\n") 0)))))

;;;; Branch and tracking information

(defun ngit--upstream (repo branch &optional _first-merge)
  "Return BRANCH's upstream ref or nil.
Git's remote.c uses the first branch.merge value when a branch has several."
  (let ((remote (ngit-config-get repo (concat "branch." branch ".remote")))
        (merge (car (ngit-config-get-all repo (concat "branch." branch ".merge")))))
    (when (and (stringp merge) (stringp remote))
      (if (string= remote ".")
          merge
        (let ((found nil))
          (dolist (spec (ngit-config-get-all repo (concat "remote." remote ".fetch")))
            (when (and (not found) (stringp spec))
              (let* ((spec (string-remove-prefix "+" spec))
                     (colon (string-search ":" spec))
                     (src (and colon (substring spec 0 colon)))
                     (dst (and colon (substring spec (1+ colon)))))
                (when src
                  (let ((star (string-search "*" src)))
                    (if star
                        (let ((pre (substring src 0 star)) (suf (substring src (1+ star))))
                          (when (and (string-prefix-p pre merge) (string-suffix-p suf merge)
                                     (>= (length merge) (+ (length pre) (length suf))))
                            (let ((mid (substring merge (length pre) (- (length merge) (length suf))))
                                  (dstar (string-search "*" dst)))
                              (setq found (if dstar
                                              (concat (substring dst 0 dstar) mid
                                                      (substring dst (1+ dstar)))
                                            dst)))))
                      (when (string= src merge) (setq found dst))))))))
          found)))))

(defun ngit--status-upstream (repo branch)
  "Resolve BRANCH's upstream with UTF-8 config-key decoding for status."
  (ngit--upstream repo (if (multibyte-string-p branch)
                           branch
                         (decode-coding-string branch 'utf-8))))

(defun ngit-shorten-ref (repo ref)
  "Shorten REF unambiguously, like git's shorten_unambiguous_ref."
  (let ((rules (reverse ngit--ref-rules)) (result nil) (n (length ngit--ref-rules)))
    (while (and rules (not result))
      (let* ((rule (car rules))
             (pos (string-search "%s" rule))
             (pre (substring rule 0 pos)) (suf (substring rule (+ pos 2)))
             (i (1- (length rules))))
        (when (and (> i 0) (string-prefix-p pre ref) (string-suffix-p suf ref)
                   (> (length ref) (+ (length pre) (length suf))))
          (let ((short (substring ref (length pre) (- (length ref) (length suf))))
                (ambiguous nil) (j 0))
            (while (and (< j n) (not ambiguous))
              (unless (= j i)
                (when (< j i)
                  (when (ngit-resolve-ref repo (format (nth j ngit--ref-rules) short))
                    (setq ambiguous t))))
              (setq j (1+ j)))
            (unless ambiguous (setq result short)))))
      (setq rules (cdr rules)))
    (or result ref)))

(defun ngit--commit-time (repo bin)
  (ngit--commit-date (ngit-parse-commit (cdr (ngit-read-object repo bin)))))

(defvar ngit--ahead-behind-cache nil
  "Nil, or a table from commit name to (TIME . PARENTS) shared by the walks
of one listing, so common history is read once rather than once per ref.
Bind it only around code that does not change the object store.")

(defun ngit--ahead-behind-commit (repo bin)
  "Return (TIME . PARENT-NAMES) for commit BIN."
  (or (and ngit--ahead-behind-cache (gethash bin ngit--ahead-behind-cache))
      (let ((info (cons (ngit--commit-time repo bin)
                        (mapcar #'ngit-unhex (ngit-commit-parents repo (ngit-hex bin))))))
        (when ngit--ahead-behind-cache (puthash bin info ngit--ahead-behind-cache))
        info)))

(defun ngit-ahead-behind (repo ours theirs)
  "Return (AHEAD . BEHIND) between commits OURS and THEIRS (20-byte names)."
  (if (equal ours theirs)
      (cons 0 0)
    (let ((flags (make-hash-table :test 'equal))
          (keys nil) (slop 5) (oldest most-positive-fixnum)
          (queue nil))
      (let ((push-q
             (lambda (bin)
               (let ((item (cons (car (ngit--ahead-behind-commit repo bin)) bin)))
                 (if (or (null queue) (> (car item) (caar queue)))
                     (push item queue)
                   (let ((cell queue))
                     (while (and (cdr cell) (<= (car item) (car (cadr cell))))
                       (setq cell (cdr cell)))
                     (setcdr cell (cons item (cdr cell)))))))))
        (puthash ours 1 flags) (push ours keys) (funcall push-q ours)
        (unless (gethash theirs flags) (push theirs keys))
        (puthash theirs (logior 2 (gethash theirs flags 0)) flags) (funcall push-q theirs)
        ;; When only common commits are left, go on for a few more: with
        ;; clocks that disagree one of them may lead to a commit already
        ;; counted.  Git's limited revision walk has the same margin.
        (while (and queue
                    (let ((live nil))
                      (dolist (q queue) (unless (= (gethash (cdr q) flags) 3) (setq live t)))
                      (cond ((or live (>= (caar queue) oldest)) (setq slop 5))
                            (t (setq slop (1- slop))))
                      (>= slop 0)))
          (let* ((item (pop queue)) (f (gethash (cdr item) flags)))
            (unless (= f 3) (setq oldest (car item)))
            (dolist (pb (cdr (ngit--ahead-behind-commit repo (cdr item))))
              (let* ((old (gethash pb flags 0)) (new (logior old f)))
                (cond
                 ((= old new))
                 ((= old 0)
                  (push pb keys)
                  (puthash pb new flags)
                  (funcall push-q pb))
                 (t
                  ;; A counted commit turned out to be common: so are those
                  ;; already reached from it.
                  (let ((todo (list pb)))
                    (while todo
                      (let ((c (pop todo)))
                        (unless (= (gethash c flags 3) 3)
                          (puthash c 3 flags)
                          (dolist (p (cdr (ngit--ahead-behind-commit repo c)))
                            (push p todo))))))))))))
        (let ((ahead 0) (behind 0))
          ;; `maphash' is slow in NeLisp; walk the recorded keys.
          (dolist (k keys)
            (let ((f (gethash k flags)))
              (cond ((= f 1) (setq ahead (1+ ahead)))
                    ((= f 2) (setq behind (1+ behind))))))
          (cons ahead behind))))))

(defun ngit--plural (n one many) (if (= n 1) one many))

(defun ngit--status-tracking-counts (repo ours theirs quick)
  "Return counts for byte OIDs OURS and THEIRS, skipping graphs in QUICK mode."
  (cond ((equal ours theirs) (cons 0 0))
        (quick 'different)
        (t (ngit-ahead-behind repo ours theirs))))

(defun ngit-tracking-info (repo branch &optional quick)
  "Return tracking text for BRANCH; QUICK avoids a graph walk for unequal refs."
  (let ((up (ngit--status-upstream repo branch)))
    (when up
      (let ((base (ngit-shorten-ref repo up))
            (theirs (ngit-resolve-ref repo up))
            (ours (ngit-resolve-ref repo (concat "refs/heads/" branch))))
        (if (null theirs)
            (concat "Your branch is based on '" base "', but the upstream is gone.\n"
                    "  (use \"git branch --unset-upstream\" to fixup)\n")
          (when ours
            (let* ((ab (ngit--status-tracking-counts repo (ngit-unhex ours) (ngit-unhex theirs) quick))
                   (a (car-safe ab)) (b (cdr-safe ab)))
              (cond
               ((eq ab 'different)
                (concat "Your branch and '" base "' refer to different commits.\n"
                        (if (ngit-config-bool repo "advice.statusHints" t)
                            "  (use \"git status --ahead-behind\" for details)\n"
                          "")))
               ((and (= a 0) (= b 0))
                (concat "Your branch is up to date with '" base "'.\n"))
               ((= b 0)
                (concat "Your branch is ahead of '" base "' by " (number-to-string a)
                        (ngit--plural a " commit.\n" " commits.\n")
                        "  (use \"git push\" to publish your local commits)\n"))
               ((= a 0)
                (concat "Your branch is behind '" base "' by " (number-to-string b)
                        (ngit--plural b " commit, and can be fast-forwarded.\n"
                                      " commits, and can be fast-forwarded.\n")
                        "  (use \"git pull\" to update your local branch)\n"))
               (t
                (concat "Your branch and '" base "' have diverged,\n"
                        "and have " (number-to-string a) " and " (number-to-string b)
                        (ngit--plural (+ a b) " different commit each, respectively.\n"
                                      " different commits each, respectively.\n")
                        "  (use \"git pull\" if you want to integrate the remote branch with yours)\n"))))))))))

(defun ngit-detached-from (repo head)
  "Return (NAME . AT-P) describing a detached HEAD from the HEAD reflog."
  (let ((log (expand-file-name "logs/HEAD" (ngit-repo-gitdir repo)))
        (found nil))
    (when (file-exists-p log)
      (dolist (line (reverse (split-string (ngit--read-file log) "\n" t)))
        (when (and (not found)
                   (string-match "\\`[0-9a-f]+ \\([0-9a-f]+\\) [^\t]*\tcheckout: moving from .* to \\(.*\\)\\'" line))
          (setq found (cons (match-string 1 line) (match-string 2 line))))))
    (when found
      (let* ((noid (car found)) (target (cdr found))
             (dwim (and (not (equal target "HEAD")) (ngit-dwim-ref repo target)))
             (name (if (and dwim
                            (or (string= (cdr dwim) noid)
                                (equal (ignore-errors (ngit-peel repo (cdr dwim) 'commit)) noid)))
                       (let ((r (car dwim)))
                         (cond ((string-prefix-p "refs/tags/" r) (substring r 10))
                               ((string-prefix-p "refs/remotes/" r) (substring r 13))
                               (t r)))
                     (ngit-abbrev repo noid))))
        (cons name (string= noid head))))))

;;;; Collecting

(defvar ngit-diff--ignore-submodules)
(defvar ngit--status-rename-override 'default
  "Command-local status rename setting, or default to use configuration.")
(defvar ngit--status-rename-score nil
  "The score --find-renames=N asks for, or nil for git's default.")
(defvar ngit--status-column nil
  "The column style of --column or --no-column, or nil.")

(declare-function ngit--column-options "ngit-branch" (repo command option))
(declare-function ngit--print-columns "ngit-branch" (lines options padding &optional indent))

(defun ngit--status-other-names (repo paths)
  "Print the untracked or ignored PATHS, in columns when asked to."
  (let ((columns (and (or ngit--status-column
                          (ngit-config-get repo "column.status")
                          (ngit-config-get repo "column.ui"))
                      (progn (require 'ngit-branch)
                             (ngit--column-options repo "status" ngit--status-column))))
        (names (mapcar (lambda (p) (ngit-quote-path (ngit--status-path p))) paths)))
    (if columns
        (ngit--print-columns names columns 1 "\t")
      (dolist (name names) (ngit--emit "\t" name "\n")))))

(defun ngit--status-renames-p (repo)
  (if (not (eq ngit--status-rename-override 'default))
      ngit--status-rename-override
    (let ((key (if (ngit-config-get repo "status.renames") "status.renames" "diff.renames")))
      (ngit-config-renames-p repo key t))))

(defvar ngit--status-untracked-mode "normal")
(defvar ngit--status-ignored-mode "no")
(defvar ngit--status-comparison-head-active nil
  "Non-nil when status compares against `ngit--status-comparison-head'.")
(defvar ngit--status-comparison-head nil
  "Commit hash used as the status comparison base when the active flag is set.")
(defvar ngit--status-initial-commit nil
  "Non-nil to label a root commit preview as an initial commit.")
(defvar ngit--status-amend-p nil
  "Non-nil when long status is being shown for an amend preview.")

(defun ngit--status-other-files (repo items ignored)
  "Collect expanded or collapsed other paths for this status invocation."
  (require 'ngit-ls-files)
  (let* ((top (file-name-as-directory (ngit-repo-toplevel repo)))
         (entries (ngit-index-entries repo))
         (directory (and (not (equal ngit--status-untracked-mode "all")) t)))
    (ngit-wt-setup top)
    (sort (seq-filter
           (lambda (p) (if (and items ignored (string-suffix-p "/" p)
                                (not (equal ngit--status-ignored-mode "matching")))
                           ;; Git walks an ignored directory and collapses it
                           ;; only after a file in it has matched.
                           (ngit-pathspec-file-below-p items top p)
                        (or (ngit-paths-match-p items p)
                           (and (string-suffix-p "/" p)
                                (ngit-pathspec-untracked-class items (substring p 0 -1))))))
           (ngit-ls-files--walk repo top entries "" (ngit-ignore-global-patterns repo)
                                t ignored nil nil directory
                                (not (and ignored (equal ngit--status-ignored-mode "matching")))
                                (and ignored (if (equal ngit--status-ignored-mode "matching") t 'traditional))))
          #'string<)))

(defun ngit--status-submodule-mode (repo)
  "Return the default --ignore-submodules mode of status in REPO."
  (let ((value (ngit-config-get repo "diff.ignoreSubmodules")))
    (cond ((equal value "none") nil)
          (value (intern value))
          ((equal ngit--status-untracked-mode "no") 'untracked))))

(defun ngit-status-collect (repo &optional items)
  "Return branch, merge state and staged, unmerged, unstaged and untracked paths."
  (let* ((head-raw (ngit-read-ref repo "HEAD"))
         (branch (and head-raw (string-prefix-p "ref: refs/heads/" head-raw)
                      (substring head-raw 16)))
         (head (ngit-resolve-ref repo "HEAD"))
         (comparison-head (if ngit--status-comparison-head-active
                              ngit--status-comparison-head head))
         (tree (and comparison-head
                    (ngit-unhex (ngit-peel repo comparison-head 'tree))))
         (_ (when (ngit-config-get repo "status.submodulesummary")
              ;; A bad value stops the command before any output.
              (require 'ngit-status-submodule)
              (ngit-status-submodule--limit repo)))
         (renames (ngit--status-renames-p repo))
         (ngit-diff--ignore-submodules
          (ngit--status-submodule-mode repo))
         (staged (ngit-paths-filter-changes items (ngit-diff-tree-index repo tree)))
         (unstaged (ngit-paths-filter-changes
                    items (let ((ngit-wt--items items)) (let ((ngit-wt--strict-links t))
                                               (ngit-wt-changes repo renames t)))))
         (_ (unless (equal ngit--status-untracked-mode "no")
              (ngit-pathspec-directory-warning
               repo items (not (and (equal ngit--status-untracked-mode "all")
                                    (equal ngit--status-ignored-mode "traditional"))))))
         (untracked (unless (equal ngit--status-untracked-mode "no")
                      (if (equal ngit--status-untracked-mode "all")
                          (ngit--status-other-files repo items nil)
                        (ngit--status-untracked repo items))))
         (ignored (when (and (not (equal ngit--status-untracked-mode "no"))
                             (not (equal ngit--status-ignored-mode "no")))
                    (ngit--status-other-files repo items t)))
         (unmerged nil))
    ;; Staged changes of an ignored submodule are shown unless the command
    ;; line says otherwise; deleted ones follow the configuration.
    (when (equal ngit-submodule-ignore-argument "all")
      (setq staged (ngit-submodule-filter repo staged nil)))
    (setq unstaged (ngit-submodule-filter repo unstaged ngit-diff--ignore-submodules))
    (when renames
      (require 'ngit-rename)
      (let ((limit (ngit-config-int repo "status.renameLimit" nil)))
        (setq staged (ngit-diffcore-rename repo staged limit ngit--status-rename-score)
              unstaged (ngit-diffcore-rename repo unstaged limit ngit--status-rename-score))))
    (setq staged (delq nil (mapcar (lambda (c)
                                    (if (= (aref c 1) ?U)
                                        (progn (push c unmerged) nil)
                                      c)) staged))
          unstaged (seq-filter (lambda (c) (/= (aref c 1) ?U)) unstaged))
    (list :branch branch :head head :staged staged :unstaged unstaged
          :untracked untracked :ignored ignored :unmerged (nreverse unmerged)
          :merging (file-exists-p (expand-file-name "MERGE_HEAD" (ngit-repo-gitdir repo))))))

(defun ngit--status-untracked (repo items)
  "Select untracked paths, expanding a collapsed ancestor of an ITEM."
  (if (ngit-pathspec-magic-p items)
      (let* ((top (file-name-as-directory (ngit-repo-toplevel repo)))
             (ngit--untracked-pathspecs (and (ngit-pathspec-attr-p items) items))
             (tracked (ngit--tracked-set (ngit-index-entries repo))) (out nil))
        (ngit-wt-setup top)
        (dolist (path (ngit-untracked repo))
          (if (ngit-pathspec-match-p items path)
              (push path out)
            (when (string-suffix-p "/" path)
              (ngit--walk-untracked repo top tracked path (ngit-ignore-global-patterns repo)
                                    (lambda (file) (when (ngit-pathspec-match-p items file) (push file out))) nil t))))
        (sort out #'string<))
   (let ((paths (ngit-untracked repo)) (expanded nil) (scanned nil) (out nil))
    (dolist (path paths)
      (let ((directory (string-suffix-p "/" path)))
        (if (and directory
                 (seq-some (lambda (item) (and (> (length item) (length path))
                                               (string-prefix-p path item))) items))
            (progn
              (unless scanned
                (let* ((top (file-name-as-directory (ngit-repo-toplevel repo)))
                       (tracked (ngit--tracked-set (ngit-index-entries repo))))
                  (ngit-wt-setup top)
                  (ngit--walk-untracked repo top tracked "" (ngit-ignore-global-patterns repo)
                                        (lambda (p) (push p expanded)) nil t))
                (setq scanned t))
              (dolist (p expanded)
                (when (and (string-prefix-p path p) (ngit-paths-match-p items p))
                  (let ((dir path))
                    ;; An explicit descendant forces traversal even when
                    ;; a second pathspec also selects its parent.
                    (while (and dir (seq-some (lambda (item) (and (> (length item) (length dir))
                                                                 (string-prefix-p dir item))) items))
                      (let ((slash (string-search "/" p (length dir))))
                        (setq dir (and slash (substring p 0 (1+ slash))))))
                    (push (or dir p) out)))))
          (when (ngit-paths-match-p items path) (push path out)))))
    (sort (delete-dups out) #'string<))))

(defvar ngit--status-prefix "" "Root-relative prefix for human status output.")

(defun ngit--status-path (path)
  "Convert PATH only for the current human status invocation."
  (ngit-paths-relative ngit--status-prefix path))

(defun ngit--status-quote (path)
  "quote_path with QUOTE_PATH_QUOTE_SP: paths with a space are quoted."
  (let ((q (ngit-quote-path path)))
    (if (and (eq q path) (string-search " " path))
        (concat "\"" path "\"")
      q)))

;;;; Sparse checkout

(declare-function ngit-sparse-expanded-p "ngit-sparse" (repo index dirs))

(defun ngit--status-sparse (repo)
  "Say how much of the index of REPO's sparse checkout is present."
  (let* ((entries (ngit-index-entries repo))
         (total (length entries)) (skipped 0))
    (when (> total 0)
      (dotimes (i total)
        (when (memq 'skip-worktree (aref (aref entries i) 5))
          (setq skipped (1+ skipped))))
      (ngit--emit (format (if (let* ((index (ngit-read-index repo))
                                   (trees (plist-get (ngit-index-extra index) :trees))
                                   (dirs nil))
                              (when trees
                                (require 'ngit-sparse)
                                (maphash (lambda (dir _) (push dir dirs)) trees)
                                (not (ngit-sparse-expanded-p repo index dirs))))
                              "You are in a sparse checkout.\n\n"
                            "You are in a sparse checkout with %d%% of tracked files present.\n\n")
                          (- 100 (/ (* 100 skipped) total)))))))

;;;; Short and porcelain formats

(defun ngit--status-short (st porcelain &optional zero)
  "Emit short status; PORCELAIN fixes submodule markers and ZERO ends paths with NUL."
  (let ((table (make-hash-table :test 'equal)) (paths nil)
        (eol (if zero "\0" "\n")))
    (dolist (c (plist-get st :staged))
      (puthash (aref c 0) (vector (aref c 1) ?\s (aref c 8)) table)
      (push (aref c 0) paths))
    (dolist (c (plist-get st :unstaged))
      (let* ((slot (gethash (aref c 0) table))
             (flags (aref c 6))
             (y (cond ((= (aref c 1) ?R) ?R)
                      ((memq 'ita (if (listp flags) flags (list flags))) ?A)
                      ((and (not porcelain) (listp flags) flags)
                       (cond ((memq 'new-commits flags) ?M)
                             ((memq 'modified flags) ?m)
                             ((memq 'untracked flags) ??)
                             (t (aref c 1))))
                      (t (aref c 1)))))
        (if slot
            (aset slot 1 y)
          (puthash (aref c 0) (vector ?\s y (aref c 8)) table)
          (push (aref c 0) paths))))
    (dolist (c (plist-get st :unmerged))
      (let ((xy (aref [nil "DD" "AU" "UD" "UA" "DU" "AA" "UU"]
                      (ngit-index-stage-mask (aref c 6)))))
        (puthash (aref c 0) (vector (aref xy 0) (aref xy 1) nil) table)
        (push (aref c 0) paths)))
    (dolist (p (sort paths #'string<))
      (let ((v (gethash p table)))
        (if zero
            ;; wt_shortstatus_status uses raw paths with -z,
            ;; emitting the destination then source as separate NUL fields.
            (progn (ngit--emit (string (aref v 0) (aref v 1)) " " p "\0")
                   (when (aref v 2) (ngit--emit (aref v 2) "\0")))
          (ngit--emit (string (aref v 0) (aref v 1)) " "
                      (if (aref v 2) (concat (ngit--status-quote (ngit--status-path (aref v 2))) " -> ") "")
                      (ngit--status-quote (ngit--status-path p)) eol))))
    (dolist (u (plist-get st :untracked))
      (ngit--emit "?? " (if zero u (ngit--status-quote (ngit--status-path u))) eol))
    (dolist (u (plist-get st :ignored))
      (ngit--emit "!! " (if zero u (ngit--status-quote (ngit--status-path u))) eol))))

(defun ngit--status-branch-line (repo st ahead &optional zero)
  "Emit the branch header via `wt_shortstatus_print_tracking' rules."
  (let ((branch (plist-get st :branch)) (head (plist-get st :head)))
    (if branch
        (let* ((up (ngit--status-upstream repo branch))
               (theirs (and up (ngit-resolve-ref repo up)))
               (ours (and head (ngit-unhex head)))
               ;; stat_branch_pair compares OIDs before any graph walk.
               (ab (and theirs ours (ngit--status-tracking-counts repo ours (ngit-unhex theirs) (not ahead))))
               (name (if zero branch (ngit-refname-text branch)))
               (rel (if (or (null head) ngit--status-initial-commit) (concat "No commits yet on " name) name))
               (counts (cond ((eq ab 'different) " [different]")
                             ((and ab (or (> (car ab) 0) (> (cdr ab) 0)))
                              (concat " [" (if (> (car ab) 0) (format "ahead %d" (car ab)) "")
                                      (if (and (> (car ab) 0) (> (cdr ab) 0)) ", " "")
                                      (if (> (cdr ab) 0) (format "behind %d" (cdr ab)) "") "]")))))
          (ngit--emit "## " rel
                      (if (and up (or (null theirs) (null ours))) (concat "..." (ngit-shorten-ref repo up) " [gone]")
                        (if up (concat "..." (ngit-shorten-ref repo up) (or counts "")) ""))
                      (if zero "\0" "\n")))
      (ngit--emit "## HEAD (no branch)" (if zero "\0" "\n")))))

;;;; Long format

(defconst ngit--status-labels
  '((?A . "new file:") (?C . "copied:") (?D . "deleted:") (?M . "modified:")
    (?R . "renamed:") (?T . "typechange:") (?X . "unknown:") (?U . "unmerged:")))

(defun ngit--status-line (status path old extra)
  (let ((label (cdr (assq status ngit--status-labels))))
    (concat "\t" label (make-string (- 12 (length label)) ?\s)
            (if old (concat (ngit-quote-path (ngit--status-path old)) " -> ") "")
            (ngit-quote-path (ngit--status-path path)) extra "\n")))

(defun ngit--submodule-extra (flags)
  (if (and (listp flags) flags)
      (let ((parts nil))
        (when (memq 'new-commits flags) (push "new commits" parts))
        (when (memq 'modified flags) (push "modified content" parts))
        (when (memq 'untracked flags) (push "untracked content" parts))
        (concat " (" (mapconcat #'identity (nreverse parts) ", ") ")"))
    ""))

(declare-function ngit-status-verbose "ngit-status-verbose" (repo st paths level))
(autoload 'ngit-status-rebase "ngit-status-operation")
(autoload 'ngit-status-am "ngit-status-operation")

(defun ngit--status-long (repo st &optional quick show-stash verbose paths)
  "Emit long status from ST; QUICK avoids graph walks for tracking differences."
  (let* ((branch (plist-get st :branch))
         (head (plist-get st :head))
         (staged (plist-get st :staged))
         (unstaged (plist-get st :unstaged))
         (unmerged (plist-get st :unmerged))
         (merging (plist-get st :merging))
         (rebase (let* ((gitdir (ngit-repo-gitdir repo))
                        (merge (expand-file-name "rebase-merge" gitdir))
                        (apply (expand-file-name "rebase-apply" gitdir)))
                   (cond ((file-directory-p merge) merge)
                         ((file-exists-p (expand-file-name "rebasing" apply)) apply))))
         (am (and (not merging) (not rebase)
                  (file-regular-p (expand-file-name "rebase-apply/applying" (ngit-repo-gitdir repo)))))
         (hints (or (not (or unstaged unmerged)) (ngit-config-bool repo "advice.statusHints" t)))
         (picking (unless (or rebase am)
                    (let ((path (expand-file-name "CHERRY_PICK_HEAD" (ngit-repo-gitdir repo))))
                      (and (file-exists-p path) (string-trim (ngit--read-file path))))))
         (pick-head (file-exists-p (expand-file-name "CHERRY_PICK_HEAD" (ngit-repo-gitdir repo))))
         (reverting (or (file-exists-p (expand-file-name "REVERT_HEAD" (ngit-repo-gitdir repo)))
                        ;; sequencer_get_last_command: a range in progress
                        ;; whose next todo command is a revert.
                        (let ((todo (expand-file-name "sequencer/todo" (ngit-repo-gitdir repo))))
                          (and (file-exists-p todo)
                               (string-match-p "\\`[ \t\r\n]*r\\(?:evert\\)?[ \t]"
                                               (ngit--read-file todo))))))
         (untracked (plist-get st :untracked)))
    (if branch
        (progn
          (ngit--emit "On branch " (ngit-refname-text branch) "\n")
          (when (and head (not ngit--status-initial-commit))
            (let ((info (ngit-tracking-info repo branch quick)))
              (when info (ngit--emit info "\n")))))
      (unless rebase
        (let ((d (ngit-detached-from repo head)))
          (if d
              (ngit--emit (if (cdr d) "HEAD detached at " "HEAD detached from ") (car d) "\n")
            (ngit--emit "Not currently on any branch.\n")))))
    ;; git describes a rebase before saying there is no commit yet.
    (when rebase (ngit-status-rebase repo rebase branch unmerged staged))
    (when am (ngit-status-am repo))
    (unless head
      (ngit--emit "\n" (if ngit--status-initial-commit "Initial commit\n\n" "No commits yet\n\n")))
    (when merging
      (ngit--emit
       (if unmerged
           "You have unmerged paths.\n  (fix conflicts and run \"git commit\")\n  (use \"git merge --abort\" to abort the merge)\n\n"
         "All conflicts fixed but you are still merging.\n  (use \"git commit\" to conclude merge)\n\n")))
    (when picking
      (ngit--emit "You are currently cherry-picking commit " (ngit-abbrev repo picking) ".\n"
                  (if unmerged "  (fix conflicts and run \"git cherry-pick --continue\")\n"
                    "  (all conflicts fixed: run \"git cherry-pick --continue\")\n")
                  "  (use \"git cherry-pick --skip\" to skip this patch)\n"
                  "  (use \"git cherry-pick --abort\" to cancel the cherry-pick operation)\n\n"))
    (when (and reverting (not am))
      (let ((head (expand-file-name "REVERT_HEAD" (ngit-repo-gitdir repo))))
        (setq head (and (file-exists-p head) (string-trim (ngit--read-file head))))
        (ngit--emit (if head
                        (concat "You are currently reverting commit " (ngit-abbrev repo head) ".\n")
                      "Revert currently in progress.\n")
                    (cond (unmerged "  (fix conflicts and run \"git revert --continue\")\n")
                          (head "  (all conflicts fixed: run \"git revert --continue\")\n")
                          (t "  (run \"git revert --continue\" to continue)\n"))))
      (ngit--emit
                  "  (use \"git revert --skip\" to skip this patch)\n"
                  "  (use \"git revert --abort\" to cancel the revert operation)\n\n"))
    (when (ngit-config-bool repo "core.sparseCheckout" nil)
      (ngit--status-sparse repo))
    (when (and head ngit--status-initial-commit)
      (ngit--emit "\nInitial commit\n\n"))
    (when staged
      (ngit--emit "Changes to be committed:\n"
                  (cond ((or merging picking pick-head) "")
                  ((and head ngit--status-amend-p
                        (not ngit--status-initial-commit))
                   "  (use \"git restore --source=HEAD^1 --staged <file>...\" to unstage)\n")
                  ((and head ngit--status-amend-p ngit--status-initial-commit)
                   "  (use \"git rm --cached <file>...\" to unstage)\n")
                  (head "  (use \"git restore --staged <file>...\" to unstage)\n")
                        (t "  (use \"git rm --cached <file>...\" to unstage)\n")))
      (dolist (c staged)
        (ngit--emit (ngit--status-line (aref c 1) (aref c 0) (aref c 8) "")))
      (ngit--emit "\n"))
    (when unmerged
      (let ((deleted nil) (only-deleted t))
        (dolist (c unmerged)
          (let ((mask (ngit-index-stage-mask (aref c 6))))
            (when (memq mask '(1 3 5)) (setq deleted t))
            (unless (= mask 1) (setq only-deleted nil))))
        (ngit--emit "Unmerged paths:\n")
        (when hints
          (ngit--emit
           (cond ((or merging picking pick-head) "")
                 (head "  (use \"git restore --staged <file>...\" to unstage)\n")
                 (t "  (use \"git rm --cached <file>...\" to unstage)\n"))
           (cond (only-deleted "  (use \"git rm <file>...\" to mark resolution)\n")
                 (deleted "  (use \"git add/rm <file>...\" as appropriate to mark resolution)\n")
                 (t "  (use \"git add <file>...\" to mark resolution)\n"))))
        (dolist (c unmerged)
          (let ((label (aref [nil "both deleted:" "added by us:" "deleted by them:"
                                 "added by them:" "deleted by us:" "both added:" "both modified:"]
                             (ngit-index-stage-mask (aref c 6)))))
            (ngit--emit "\t" label (make-string (- 17 (length label)) ?\s)
                        (ngit-quote-path (ngit--status-path (aref c 0))) "\n")))
        (ngit--emit "\n")))
    (when unstaged
      (let ((has-deleted nil) (dirty-sub nil))
        (dolist (c unstaged)
          (when (= (aref c 1) ?D) (setq has-deleted t))
          (let ((f (aref c 6)))
            (when (and (listp f) (or (memq 'modified f) (memq 'untracked f)))
              (setq dirty-sub t))))
        (ngit--emit "Changes not staged for commit:\n"
                    (if has-deleted
                        "  (use \"git add/rm <file>...\" to update what will be committed)\n"
                      "  (use \"git add <file>...\" to update what will be committed)\n")
                    "  (use \"git restore <file>...\" to discard changes in working directory)\n")
        (when dirty-sub
          (ngit--emit "  (commit or discard the untracked or modified content in submodules)\n"))
        (dolist (c unstaged)
          (let ((f (aref c 6)))
            (ngit--emit (ngit--status-line (if (and (eq f 'ita) (/= (aref c 1) ?R)) ?A (aref c 1))
                                           (aref c 0) (aref c 8)
                                           (ngit--submodule-extra f)))))
        (ngit--emit "\n")))
    (when (ngit-config-get repo "status.submodulesummary")
      (require 'ngit-status-submodule)
      (ngit-status-submodule-summary repo))
    (when untracked
      (ngit--emit "Untracked files:\n"
                  "  (use \"git add <file>...\" to include in what will be committed)\n")
      (ngit--status-other-names repo untracked)
      (ngit--emit "\n"))
    (when (and (equal ngit--status-untracked-mode "no") staged)
      (ngit--emit "Untracked files not listed"
                  (if (ngit-config-bool repo "advice.statushints" t)
                      " (use -u option to show untracked files)" "")
                  "\n"))
    (when (plist-get st :ignored)
      (ngit--emit "Ignored files:\n"
                  "  (use \"git add -f <file>...\" to include in what will be committed)\n")
      (ngit--status-other-names repo (plist-get st :ignored))
      (ngit--emit "\n"))
    (when (and verbose (> verbose 0))
      (require 'ngit-status-verbose)
      (ngit-status-verbose repo st paths verbose))
    (unless (or staged (and merging (null unmerged)))
      (ngit--emit
       (cond (ngit--status-amend-p "No changes\n")
             ((or unstaged unmerged)
              (if hints "no changes added to commit (use \"git add\" and/or \"git commit -a\")\n"
                "no changes added to commit\n"))
             (untracked "nothing added to commit but untracked files present (use \"git add\" to track)\n")
             ((equal ngit--status-untracked-mode "no")
              "nothing to commit (use -u to show untracked files)\n")
             ((null head) "nothing to commit (create/copy files and use \"git add\" to track)\n")
             (t "nothing to commit, working tree clean\n"))))
    (when show-stash
      (let ((count (length (ngit--status-stash-log repo))))
        (when (> count 0)
          (ngit--emit (format "Your stash currently has %d entr%s\n"
                              count (if (= count 1) "y" "ies"))))))))

(declare-function ngit--status-v2 "ngit-status-v2"
                  (repo st &optional zero show-branch show-ab show-stash))

(defun ngit--status-stash-log (repo)
  "Return stash reflog records counted by wt_longstatus_print_stash_summary."
  (let ((file (ngit-rev--log-file repo "refs/stash")))
    (when (file-readable-p file)
      (split-string (ngit--read-file file) "\n" t))))

(defun ngit--status-config (repo)
  "Validate and return status.short and status.showstash in source order."
  (let ((short nil) (stash nil))
    (dolist (entry (ngit-config-entries repo))
      (let ((key (car entry)) (value (cdr entry)))
        (cond ((string= key "status.short")
               (setq short (ngit--config-boolean-value value key)))
              ((string= key "status.showstash")
               (setq stash (ngit--config-boolean-value value key))))))
    (cons short stash)))

(autoload 'ngit-status--refresh-stat "ngit-status-refresh")
(autoload 'ngit-status--write-refresh "ngit-status-refresh")

(defun ngit-cmd-status (repo args)
  (let ((status-config (ngit--status-config repo))
        (fmt nil) (paths nil) (branch-option 'default) (ahead-option 'default) (zero nil)
        (show-stash-option 'default) (verbose 0)
        (ngit--status-rename-override 'default) (find-renames nil)
        (ngit--status-rename-score nil) (ngit--status-column nil)
        (ngit--status-untracked-mode (or (ngit-config-get repo "status.showuntrackedfiles") "normal"))
        (ngit--status-ignored-mode "no")
        (ngit-submodule-ignore-argument nil))
    (while args
      (setq args (ngit--short-options args "status" "sbzv" ""
                                      '((?u . "--untracked-files") (?M . "--find-renames"))))
      (let ((a (pop args)))
        (cond ((ngit--option-stop-p a) (setq paths (append paths args) args nil))
              ((member a '("-s" "--short")) (setq fmt 'short))
              ((member a '("-v" "--verbose")) (setq verbose (1+ verbose)))
              ((string= a "--no-verbose") (setq verbose 0))
              ((string= a "-b") (setq branch-option t))
              ((member a '("-z" "--null")) (setq zero t))
              ((string= a "--no-null") (setq zero nil))
              ((string= a "--no-untracked-files")
               (setq ngit--status-untracked-mode
                     (or (ngit-config-get repo "status.showuntrackedfiles") "normal")))
              ((string= a "--branch") (setq branch-option t))
              ((string= a "--no-branch") (setq branch-option 'no))
              ((string= a "--ahead-behind") (setq ahead-option t))
              ((string= a "--no-ahead-behind") (setq ahead-option 'no))
              ((member a '("--porcelain" "--porcelain=v1" "--porcelain=1")) (setq fmt 'porcelain))
              ((member a '("--porcelain=v2" "--porcelain=2")) (setq fmt 'v2))
              ((member a '("-u" "--untracked-files")) (setq ngit--status-untracked-mode "all"))
              ((or (string-prefix-p "--untracked-files=" a) (string-prefix-p "-u" a))
               (setq ngit--status-untracked-mode (substring a (if (string-prefix-p "--" a) 18 2)))
               (unless (member ngit--status-untracked-mode '("all" "normal" "no"))
                 (ngit--die "fatal: Invalid untracked files mode '%s'" ngit--status-untracked-mode)))
              ((string= a "--no-ignored") (setq ngit--status-ignored-mode "no"))
              ((or (equal a "--ignored") (string-prefix-p "--ignored=" a))
               (setq ngit--status-ignored-mode (if (equal a "--ignored") "traditional" (substring a 10)))
               (unless (member ngit--status-ignored-mode '("traditional" "matching" "no"))
                 (ngit--die "fatal: Invalid ignored mode '%s'" ngit--status-ignored-mode)))
              ((string= a "--long") (setq fmt 'long))
              ((equal a "--no-ignore-submodules") (setq ngit-submodule-ignore-argument nil))
              ((or (equal a "--ignore-submodules") (string-prefix-p "--ignore-submodules=" a))
               (setq ngit-submodule-ignore-argument
                     (if (equal a "--ignore-submodules") "all" (substring a 20)))
               (unless (member (downcase ngit-submodule-ignore-argument)
                               '("all" "dirty" "untracked" "none"))
                 (ngit--die "fatal: bad --ignore-submodules argument: %s"
                            ngit-submodule-ignore-argument)))
              ((string= a "--show-stash") (setq show-stash-option t))
              ((string= a "--no-show-stash") (setq show-stash-option nil))
              ((string= a "--no-renames") (setq ngit--status-rename-override nil))
              ((string= a "--renames") (setq ngit--status-rename-override t))
              ((or (member a '("--find-renames" "-M")) (string-prefix-p "--find-renames=" a))
               (setq find-renames t)
               (let ((value (and (> (length a) 15) (substring a 15))))
                 (when (and value (> (length value) 0))
                   (require 'ngit-diff)
                   (setq ngit--status-rename-score
                         ;; git status takes any value; what is no score
                         ;; means the default.
                         (ignore-errors
                           (ngit--parse-rename-score (string-remove-prefix "=" value)))))))
              ((string= a "--column")
               (setq ngit--status-column (concat ngit--status-column ",always")))
              ((string-prefix-p "--column=" a)
               (setq ngit--status-column (concat ngit--status-column ",always," (substring a 9)))
               (dolist (word (split-string (substring a 9) "[, ]+" t))
                 (unless (member word '("always" "never" "auto" "column" "row" "plain"
                                        "dense" "nodense"))
                   (ngit--die-with 129 "error: unsupported option '%s'" word))))
              ((string= a "--no-column") (setq ngit--status-column "never"))
              ((string-prefix-p "-" a)
               (require 'ngit-cli-options)
               (or (ngit-cli-options--option-error
                    "status" a "unsupported status option %s" a)
                   (ngit--die "unsupported status option %s" a)))
              (t (setq paths (append paths (list a)))))))
    ;; -M turns detection on even beside --no-renames.
    (when find-renames (setq ngit--status-rename-override t))
    (when (and (equal ngit--status-untracked-mode "no") (equal ngit--status-ignored-mode "matching"))
      (ngit--die "fatal: Unsupported combination of ignored and untracked-files arguments"))
    ;; finalize_deferred_config in builtin/commit.c resolves this after options.
    (let ((configured-short (car status-config))
          (configured-stash (cdr status-config)))
      (setq fmt (or fmt (if (and configured-short (not zero)) 'short
                          (if zero 'porcelain 'long)))
            show-stash-option (if (eq show-stash-option 'default) configured-stash show-stash-option)))
    (when (and zero (eq fmt 'long))
      (ngit--die-with 128 "fatal: options '--long' and '-z' cannot be used together"))
    (ngit-require-worktree repo)
    (when (ngit-config-bool repo "core.multiPackIndex" t)
      (ngit--midx-table repo))
    (let* ((items (ngit-pathspec-items repo paths))
           (refresh nil)
           (ngit-wt--refresh-clean
            (unless (or ngit--no-untracked-cache (equal (getenv "GIT_OPTIONAL_LOCKS") "0"))
              (lambda (source index entry position st)
                (when (and (eq source repo) (aref entry 4) (null (aref entry 5))
                           (ngit-paths-match-p items (aref entry 0)))
                  (let ((replacement (ngit-status--refresh-stat index entry st)))
                    (when replacement
                      (push (cons position replacement) refresh)))))))
           (ngit-wt--content-cache
            (when (or (> verbose 1) (assoc "core.autocrlf" (ngit-config-entries repo)))
              (cons repo (make-hash-table :test 'equal))))
           (st (ngit-status-collect repo items))
           (ngit--status-prefix
           (if (or zero (eq fmt 'porcelain) (not (ngit-config-bool repo "status.relativepaths" t)))
               "" (ngit-paths-prefix repo))))
      (when refresh (ngit-status--write-refresh repo refresh))
      (let* ((ngit-wt--refresh-clean nil)
             (configured-branch (ngit-config-bool repo "status.branch" nil))
             (configured-ahead (ngit-config-bool repo "status.aheadBehind" t))
             (show-branch (if (eq branch-option 'default)
                              (and (not zero) (eq fmt 'short) configured-branch)
                            (eq branch-option t)))
             (show-ab (cond ((eq ahead-option 'no) nil)
                            ((eq ahead-option t) t)
                            ;; finalize_deferred_config defers these defaults;
                            ;; -z chooses porcelain only when no format was explicit,
                            ;; and suppresses these config defaults in every format.
                            ((or zero (memq fmt '(porcelain v2))) t)
                            (t configured-ahead))))
        (cond ((eq fmt 'long) (ngit--status-long repo st (not show-ab) show-stash-option verbose paths))
              ((eq fmt 'v2)
               (require 'ngit-status-v2)
               (ngit--status-v2 repo st zero show-branch show-ab show-stash-option))
              (t (when (and show-branch (memq fmt '(short porcelain)))
                 (ngit--status-branch-line repo st show-ab zero))
                 (ngit--status-short st (eq fmt 'porcelain) zero)))))
    0))

(provide 'ngit-status)

;;; ngit-status.el ends here
