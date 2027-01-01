;;; ngit-changes.el --- tree, index and work tree comparisons -*- lexical-binding: t; -*-

;;; Commentary:

;; The comparisons behind status and diff.  A change is a vector
;; [PATH STATUS OLD-MODE OLD-BIN NEW-MODE NEW-BIN EXTRA DATA OLD-PATH]:
;; STATUS is one of ?A ?D ?M ?T ?R ?U, modes are integers (0 when absent),
;; BIN 20-byte names (nil for an absent side), EXTRA a list of submodule
;; flags (`new-commits' `modified' `untracked') or `ita', DATA the new
;; side's content when it came from the work tree, OLD-PATH the rename
;; source.  Lists of changes are in git's path order.
;; For ?U, EXTRA is the four-slot stage vector from `ngit-index-group'.
;;
;; HEAD versus index uses the index's cache-tree to skip unchanged
;; subtrees, as git's unpack_trees does; tree versus tree skips equal
;; subtree names.  Both matter: a full tree walk of a 20k-file tree takes
;; minutes in NeLisp.

;;; Code:

(require 'ngit-rev)
(require 'ngit-worktree)

(defun ngit-change (path status old-mode old-bin new-mode new-bin &optional extra data)
  (vector path status old-mode old-bin new-mode new-bin extra data nil))

(defconst ngit-mode-tree #o040000)
(defconst ngit-mode-gitlink #o160000)
(defconst ngit-mode-symlink #o120000)

(defvar ngit--tree-mode-values (make-hash-table :test 'equal)
  "Integer values of the octal mode strings seen in trees.
A tree uses a handful of distinct modes, and `string-to-number' with a
base costs microseconds per call on NeLisp.")

(defun ngit-tree-items (repo bin)
  "Return the entries of tree BIN as a list of (MODE NAME BIN), MODE an integer."
  (let ((obj (ngit-read-object repo bin)) (modes ngit--tree-mode-values))
    (unless (eq (car obj) 'tree) (error "fatal: %s is not a tree" (ngit-hex bin)))
    (mapcar (lambda (e)
              (let ((text (nth 0 e)))
                (list (or (gethash text modes)
                          (puthash text (string-to-number text 8) modes))
                      (nth 1 e) (nth 2 e))))
            (ngit-parse-tree (cdr obj)))))

(defun ngit--flatten-tree (repo bin prefix fn)
  "Call FN with (PATH MODE BIN) for every non-tree entry below tree BIN."
  (dolist (e (ngit-tree-items repo bin))
    (let ((path (concat prefix (nth 1 e))))
      (if (= (nth 0 e) ngit-mode-tree)
          (ngit--flatten-tree repo (nth 2 e) (concat path "/") fn)
        (funcall fn path (nth 0 e) (nth 2 e))))))

(defun ngit--type-class (mode)
  (let ((fmt (logand mode #o170000)))
    (if (= fmt #o100000) 'file fmt)))

(defun ngit--pair (path old-mode old-bin new-mode new-bin)
  "Return the change between two present sides, or nil when equal."
  (cond ((and (equal old-bin new-bin) (= old-mode new-mode)) nil)
        ((not (eq (ngit--type-class old-mode) (ngit--type-class new-mode)))
         (ngit-change path ?T old-mode old-bin new-mode new-bin))
        (t (ngit-change path ?M old-mode old-bin new-mode new-bin))))

;;;; Tree versus tree

(defun ngit-diff-trees (repo a b &optional prefix)
  "Return the changes from tree A to tree B (20-byte names, nil = empty)."
  (let ((out nil) (prefix (or prefix "")))
    (ngit--diff-trees repo a b prefix (lambda (c) (push c out)))
    (setq ngit--fetch-candidates (nreverse out))))

(defun ngit--tree-key (e)
  (if (= (nth 0 e) ngit-mode-tree) (concat (nth 1 e) "/") (nth 1 e)))

(defun ngit--tree-raw (repo bin)
  "The raw data of tree BIN, or \"\" for nil."
  (if (null bin)
      ""
    (let ((obj (ngit-read-object repo bin)))
      (unless (eq (car obj) 'tree) (error "fatal: %s is not a tree" (ngit-hex bin)))
      (cdr obj))))

(defun ngit--tree-raw-entry (data pos)
  "The entry of raw tree DATA at POS as (MODE NAME BIN), and its end."
  (let* ((sp (ngit--byte-pos data ?\s pos))
         (nul (ngit--byte-pos data 0 sp))
         (text (substring data pos sp)))
    (cons (list (or (gethash text ngit--tree-mode-values)
                    (puthash text (string-to-number text 8) ngit--tree-mode-values))
                (substring data (1+ sp) nul)
                (substring data (1+ nul) (+ nul 1 ngit-hash-raw)))
          (+ nul 1 ngit-hash-raw))))

(defun ngit--tree-same-run (a pa b pb)
  "Length of the whole entries that raw trees A at PA and B at PB share.
Identical bytes are identical entries with the same boundaries in both,
so one native comparison skips them; only the entries that differ are
parsed.  Commits usually change a few entries of a large tree."
  (let ((cmp (compare-strings a pa nil b pb nil)))
    (if (eq cmp t)
        (- (length a) pa)
      (let ((limit (+ pa (1- (abs cmp)))) (p pa) (next nil)
            (tail (1+ ngit-hash-raw)))
        (while (and (< p limit)
                    (setq next (ngit--byte-pos a 0 p))
                    (<= (+ next tail) limit))
          (setq p (+ next tail)))
        (- p pa)))))

(defun ngit--diff-trees (repo a b prefix emit)
  (unless (equal a b)
    (let* ((da (ngit--tree-raw repo a)) (db (ngit--tree-raw repo b))
           (na (length da)) (nb (length db)) (pa 0) (pb 0))
      (while (or (< pa na) (< pb nb))
        (when (and (< pa na) (< pb nb))
          (let ((skip (ngit--tree-same-run da pa db pb)))
            (setq pa (+ pa skip) pb (+ pb skip))))
        (when (or (< pa na) (< pb nb))
          (let* ((ra (and (< pa na) (ngit--tree-raw-entry da pa)))
                 (rb (and (< pb nb) (ngit--tree-raw-entry db pb)))
                 (ea (car ra)) (eb (car rb))
                 (ka (and ea (ngit--tree-key ea))) (kb (and eb (ngit--tree-key eb))))
            (cond
             ((and ea eb (string= ka kb))
              (if (= (nth 0 ea) ngit-mode-tree)
                  (ngit--diff-trees repo (nth 2 ea) (nth 2 eb) (concat prefix ka) emit)
                (let ((c (ngit--pair (concat prefix ka) (nth 0 ea) (nth 2 ea)
                                     (nth 0 eb) (nth 2 eb))))
                  (when c (funcall emit c))))
              (setq pa (cdr ra) pb (cdr rb)))
             ((or (null eb) (and ea (string< ka kb)))
              (ngit--emit-side repo ea prefix ?D emit)
              (setq pa (cdr ra)))
             (t
              (ngit--emit-side repo eb prefix ?A emit)
              (setq pb (cdr rb))))))))))

(defun ngit--emit-side (repo e prefix status emit)
  "Emit E (and everything below it) as added or deleted."
  (let ((one (lambda (path mode bin)
               (funcall emit (if (= status ?A)
                                 (ngit-change path ?A 0 nil mode bin)
                               (ngit-change path ?D mode bin 0 nil))))))
    (if (= (nth 0 e) ngit-mode-tree)
        (ngit--flatten-tree repo (nth 2 e) (concat prefix (nth 1 e) "/") one)
      (funcall one (concat prefix (nth 1 e)) (nth 0 e) (nth 2 e)))))

;;;; Tree versus index

(defun ngit--index-live-p (e)
  (and (= (aref e 3) 0) (not (memq 'ita (aref e 5)))))

(defun ngit-diff-tree-index (repo tree)
  "Return the changes from tree TREE (or nil) to REPO's index."
  (let* ((index (ngit-read-index repo))
         (entries (aref index 0))
         (out nil)
         (emit (lambda (c) (push c out))))
    (ngit--diff-tree-index repo tree "" entries 0 (length entries)
                           (ngit-index-cache-tree index) emit)
    (setq ngit--fetch-candidates (nreverse out))))

(defun ngit--emit-index-added (e emit)
  (when (ngit--index-live-p e)
    (funcall emit (ngit-change (aref e 0) ?A 0 nil (aref e 2) (aref e 1)))))

(defun ngit--emit-index-next (entries i emit &optional old-mode old-bin)
  "Emit the added or unmerged path at I; return the next entry position."
  (let ((e (aref entries i)))
    (if (= (aref e 3) 0)
        (progn (ngit--emit-index-added e emit) (1+ i))
      (let ((group (ngit-index-group entries i)))
        (funcall emit (ngit-change (aref e 0) ?U (or old-mode 0) old-bin 0 nil (cdr group)))
        (car group)))))

(defun ngit--diff-tree-index (repo tree prefix entries lo hi cache-tree emit)
  (let ((ct (and cache-tree tree (gethash prefix cache-tree))))
    (unless (and ct (cdr ct) (= (car ct) (- hi lo)) (equal (cdr ct) tree))
      (let ((items (and tree (ngit-tree-items repo tree)))
            (i lo))
        (dolist (te items)
          (let* ((isdir (= (nth 0 te) ngit-mode-tree))
                 (name (concat prefix (nth 1 te)))
                 (key (if isdir (concat name "/") name)))
            (while (and (< i hi) (string< (aref (aref entries i) 0) key))
              (setq i (ngit--emit-index-next entries i emit)))
            (if isdir
                (let ((sub-hi (min hi (ngit-index-find entries (concat name "0")))))
                  (if (> sub-hi i)
                      (ngit--diff-tree-index repo (nth 2 te) key entries i sub-hi
                                             cache-tree emit)
                    (ngit--emit-side repo te prefix ?D emit))
                  (setq i (max i sub-hi)))
              (let ((e (and (< i hi) (aref entries i))))
                (cond
                 ((and e (string= (aref e 0) key) (> (aref e 3) 0))
                  (setq i (ngit--emit-index-next entries i emit (nth 0 te) (nth 2 te))))
                 ((and e (string= (aref e 0) key) (ngit--index-live-p e))
                    (let ((c (ngit--pair key (nth 0 te) (nth 2 te) (aref e 2) (aref e 1))))
                      (when c (funcall emit c))
                      (setq i (1+ i))))
                 (t
                  (when (and e (string= (aref e 0) key)) (setq i (1+ i)))
                  (ngit--emit-side repo te prefix ?D emit)))))))
        (while (< i hi)
          (setq i (ngit--emit-index-next entries i emit)))))))

;;;; Index versus work tree

(defun ngit--stat-clean-p (index e st)
  "Non-nil when the cached stat data of E matches lstat ST and is not racy.
Compares mtime, ctime, size and inode (a file replaced within the same
second keeps the first three)."
  ;; Arithmetic instead of bit operations: see `ngit--be32'.
  (let* ((raw (aref index 1)) (pos (aref e 4)))
    (and pos
         (let ((mtime (+ (* (aref raw (+ pos 8)) 16777216) (* (aref raw (+ pos 9)) 65536)
                         (* (aref raw (+ pos 10)) 256) (aref raw (+ pos 11)))))
           (and (= mtime (aref st 3))
         (< mtime (aref index 4))
         (= (+ (* (aref raw (+ pos 36)) 16777216) (* (aref raw (+ pos 37)) 65536)
               (* (aref raw (+ pos 38)) 256) (aref raw (+ pos 39)))
            (% (aref st 2) 4294967296))
         (or (/= 0 (aref st 2)) (equal (aref e 1) (ngit-unhex ngit-hash-empty-blob)))
         (= (+ (* (aref raw pos) 16777216) (* (aref raw (+ pos 1)) 65536)
               (* (aref raw (+ pos 2)) 256) (aref raw (+ pos 3)))
            (aref st 5))
         (= (+ (* (aref raw (+ pos 20)) 16777216) (* (aref raw (+ pos 21)) 65536)
               (* (aref raw (+ pos 22)) 256) (aref raw (+ pos 23)))
            (% (aref st 1) 4294967296)))))))

(defvar ngit-diff--ignore-submodules)

(defun ngit-index-size-changed-p (index entry st)
  "Return non-nil if ST differs from ENTRY's known cached size."
  (let ((cached (aref (ngit-index-stat index entry) 4)))
    (and (/= cached 0) (/= cached (logand (aref st 2) #xffffffff)))))

(defvar ngit-submodule-ignore-argument nil
  "The value of --ignore-submodules given to this command, or nil.")

(autoload 'ngit-submodule-ignore-mode "ngit-submodule-ignore")
(autoload 'ngit-submodule-ignore-filter "ngit-submodule-ignore")

(defvar ngit-diff--submodule-format nil
  "The value of --submodule given to this command, or nil.")

(autoload 'ngit-submodule-format-emit "ngit-submodule-format")

(defun ngit-submodule-format (repo)
  "Return `log' or `diff' as a string if patches of REPO show submodules so."
  (let ((value (or ngit-diff--submodule-format (ngit-config-get repo "diff.submodule"))))
    (and (member value '("log" "diff")) value)))

(defun ngit-submodule-change-p (c)
  "Whether change C has a gitlink on either side."
  (or (eql (aref c 2) ngit-mode-gitlink) (eql (aref c 4) ngit-mode-gitlink)))

(defun ngit-submodule-filter (repo changes fallback)
  "Apply `ngit-submodule-ignore-filter' when CHANGES have a gitlink."
  (if (seq-some #'ngit-submodule-change-p changes)
      (ngit-submodule-ignore-filter repo changes fallback)
    changes))

(defun ngit-submodule-state (repo path index-bin)
  "Return (HEAD-BIN . FLAGS) for the submodule checked out at PATH."
  (let* ((top (ngit-repo-toplevel repo))
         (dir (expand-file-name (decode-coding-string path 'utf-8) top))
         (mode (ngit-submodule-ignore-mode
                repo path (bound-and-true-p ngit-diff--ignore-submodules))))
    (if (or (eq mode 'all) (not (file-exists-p (expand-file-name ".git" dir))))
        (cons index-bin nil)
      (ngit-with-other-repo
        (let* ((sub (ngit-discover dir))
               (head (ngit-resolve-ref sub "HEAD"))
               (head-bin (and head (ngit-unhex head)))
               (flags nil))
          (unless (equal head-bin index-bin) (push 'new-commits flags))
          (unless (eq mode 'dirty)
            (let ((dirty (unwind-protect
                             (ngit-repo-dirtiness
                              sub (or (eq mode 'untracked)
                                      (equal (ngit-config-get sub "status.showUntrackedFiles") "no")))
                           (ngit-wt-setup top))))
              (when (memq 'untracked dirty) (push 'untracked flags))
              (when (memq 'modified dirty) (push 'modified flags))))
          (cons (or head-bin index-bin) flags))))))

(declare-function ngit-paths-match-p "ngit-paths" (items path))
(defvar ngit-diff--relative-prefix)
(defvar ngit-wt--refresh-clean nil)
(defvar ngit-convert--defer-warning nil)
(declare-function ngit--stat-match-p "ngit-write" (raw pos st))
(declare-function ngit--convert-emit-warning "ngit-convert" (path message))

(defun ngit-wt--diff-content (repo name st items)
  (ngit-wt-content
   repo name st
   (and (or (string= ngit-diff--relative-prefix "")
            (string-prefix-p ngit-diff--relative-prefix name))
        (ngit-paths-match-p items name)
        'diff)))

(declare-function ngit-pathspec-match-p "ngit-pathspec" (items path))
(declare-function ngit-pathspec-gitlink-match-p "ngit-pathspec" (items path))
(defvar ngit-wt--items nil
  "Pathspec items limiting `ngit-wt-changes', or nil for every path.
Files outside them are not read, so no filter runs on them.")

(defun ngit-wt--selected-p (items entry)
  (or (null items)
      (ngit-pathspec-match-p items (aref entry 0))
      ;; The caller filters the changes again by its own submodule rule.
      (and (= (aref entry 2) ngit-mode-gitlink)
           (ngit-pathspec-gitlink-match-p items (aref entry 0)))))

(declare-function ngit--die "ngit-cli" (fmt &rest args))

(defvar ngit-wt--strict-links nil
  "Non-nil in status and diff, where a linked submodule path is an error.")

(defun ngit-wt-changes (repo &optional want-data size-shortcut selected filemode-policy diff-items)
  "Return the changes from REPO's index to its work tree.
With WANT-DATA, changed regular files and symlinks carry their content.
With SIZE-SHORTCUT (git's refresh logic, read-cache.c ie_modified), a
size that differs from a nonzero cached size counts as modified without
reading the file, even when end-of-line conversion would make the
contents equal; diff compares contents instead.  SELECTED, when non-nil,
is a vector of entries still requiring comparison after a refresh.
FILEMODE-POLICY, when non-nil, is a private policy vector whose first
element is the certified core.filemode boolean; nil reads current config."
  (let* ((items ngit-wt--items)
         ;; Submodules are compared whole, by a nested call.
         (ngit-wt--items nil)
         (index (ngit-read-index repo))
         (entries (or selected (aref index 0)))
         (filemode (if filemode-policy (aref filemode-policy 0)
                     (ngit-config-bool repo "core.filemode" t)))
         (raw (aref index 1))
         ;; Version 2/3 names are NUL-terminated in place (see ngit-index).
         (native (and (/= (aref index 2) 4) (aref index 6)))
         (flags-at (+ 40 ngit-hash-raw))
         (out nil) (k 0) (n (length entries)))
    (ngit-wt-setup (ngit-repo-toplevel repo))
    (while (< k n)
      (let* ((e (aref entries k))
             (name (aref e 0))
             (mode (aref e 2)))
        (if (> (aref e 3) 0)
            (let* ((group (ngit-index-group entries k))
                   (st (ngit-wt-lstat name))
                   (wmode (if st (ngit-wt-mode st) 0))
                   (data (and want-data st (/= wmode ngit-mode-tree)
                              (/= wmode ngit-mode-gitlink) (if diff-items
                                  (ngit-wt--diff-content repo name st (cdr diff-items))
                                (ngit-wt-content repo name st)))))
              (when (= wmode ngit-mode-tree)
                (setq wmode (if (= mode ngit-mode-gitlink) ngit-mode-gitlink 0)))
              (when (and (not filemode) (= (logand wmode #o170000) #o100000)
                         (= (logand mode #o170000) #o100000))
                (setq wmode mode))
              (push (ngit-change name ?U 0 nil wmode nil (cdr group) data) out)
              (setq k (1- (car group))))
          (when (and (not (memq 'skip-worktree (aref e 5)))
                     (let ((pos (aref e 4)))
                       (if pos
                           (< (aref raw (+ pos flags-at)) 128)
                         (not (memq 'assume-unchanged (aref e 5)))))
                     (ngit-wt--selected-p items e))
          (let ((st (if (and native (aref e 4))
                        (let ((pos (aref e 4)))
                          (ngit-wt-lstat-at
                           (+ native pos ngit-hash-raw
                              (if (< (% (aref raw (+ pos 40 ngit-hash-raw)) 128) 64)
                                  42 44))))
                      (ngit-wt-lstat name))))
            (cond
             ((null st)
              (push (ngit-change name ?D mode (aref e 1) 0 nil) out))
             ((and (= mode ngit-mode-gitlink)
                   (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))
                (let ((state (ngit-submodule-state repo name (aref e 1))))
                  (when (cdr state)
                    (push (ngit-change name ?M mode (aref e 1) mode (car state) (cdr state))
                          out))))
             (t
              ;; As Git, a link where a submodule belongs is an error.
              (when (and ngit-wt--strict-links (= mode ngit-mode-gitlink)
                         (= (ngit-wt-mode st) ngit-mode-symlink))
                (ngit--die "error: expected submodule path '%s' not to be a symbolic link"
                           (decode-coding-string name 'utf-8)))
              (let ((wmode (ngit-wt-mode st)))
                (when (and (not filemode) (= (logand wmode #o170000) #o100000)
                           (= (logand mode #o170000) #o100000))
                  (setq wmode mode))
                (cond
                 ((= wmode ngit-mode-tree)
                  (push (ngit-change name ?D mode (aref e 1) 0 nil) out))
                 ((memq 'ita (aref e 5))
                  (let ((data (if diff-items
                                  (ngit-wt--diff-content repo name st (cdr diff-items))
                                (ngit-wt-content repo name st))))
                    (push (ngit-change name ?A 0 nil wmode (ngit-hash-blob data) 'ita
                                       (and want-data data))
                          out)))
                 ((and (= wmode mode) (ngit--stat-clean-p index e st)))
                 ((and size-shortcut (= wmode mode)
                       (ngit-index-size-changed-p index e st))
                  (push (ngit-change name ?M mode (aref e 1) wmode nil) out))
                 (t
                  (let* ((matching-stat
                          (and (or diff-items ngit-wt--refresh-clean)
                               (aref e 4) (= wmode mode)
                               (ngit--stat-match-p raw (aref e 4) st)))
                         (warning nil)
                         (ngit-convert--defer-warning
                          (and diff-items matching-stat
                               (lambda (message) (setq warning message))))
                         (data (if diff-items
                                   (ngit-wt--diff-content repo name st (cdr diff-items))
                                 (ngit-wt-content repo name st)))
                         (bin (ngit-hash-blob data)))
                    (if (and (equal bin (aref e 1)) (= wmode mode))
                        (when (and ngit-wt--refresh-clean (not matching-stat))
                          (funcall ngit-wt--refresh-clean repo index e k st))
                      (when warning (ngit--convert-emit-warning name warning))
                      (push (ngit-change name
                                         (if (eq (ngit--type-class wmode) (ngit--type-class mode)) ?M ?T)
                                         mode (aref e 1) wmode bin nil (and want-data data))
                            out))))))))))))
      (setq k (1+ k)))
    (nreverse out)))

;;;; Untracked files

(defvar ngit--directory-read-observer nil
  "Optional function called before reading a directory's names.")

(defun ngit--dir-names (abs)
  "Return the entry names of directory ABS as unibyte strings."
  (when ngit--directory-read-observer
    (funcall ngit--directory-read-observer abs))
  (let ((names nil))
    (dolist (n (directory-files abs nil nil t))
      (unless (member n '("." ".." ".git"))
        (push (if (multibyte-string-p n) (encode-coding-string n 'utf-8) n) names)))
    names))

(defvar ngit--no-excludes nil "Non-nil to ignore .gitignore rules (add -f).")
(defvar ngit--no-untracked-cache nil
  "Non-nil to prevent status scans from writing the optional untracked cache.")
(defvar ngit--untracked-pathspecs nil
  "Attribute pathspecs limiting untracked directory traversal, when bound.")

(defvar ngit--untracked-record nil
  "During a cached scan, a cell whose car collects (REL . LSTAT) pairs.")

(defun ngit-untracked (repo &optional stop-at-first)
  "Return the untracked paths of REPO (directories as \"dir/\"), sorted.
With STOP-AT-FIRST, return as soon as one is found."
  (let* ((top (file-name-as-directory (ngit-repo-toplevel repo)))
         (entries (ngit-index-entries repo))
         (global (ngit-ignore-global-patterns repo))
         (cache (and (not ngit--no-untracked-cache) (not stop-at-first) (not ngit--untracked-pathspecs)
                     (not ngit--no-excludes) (ngit--untracked-cache-enabled-p repo)
                     (list (ngit--untracked-cache-read repo))))
         (names (and cache (ngit--untracked-cache-names repo entries (car cache))))
         (key (and cache (ngit--untracked-cache-key repo top (cdr names) global)))
         (hit nil))
    (ngit-wt-setup top)
    (when cache
      (setq hit (ngit--untracked-cache-valid (car cache) key)))
    ;; The index was rewritten with the same paths (git refreshes it on
    ;; status): record its new checksum, or every later status recomputes
    ;; the path digest (~3 ms for 2,400 entries).
    (when (and hit (not (eq names (nth 4 (car cache)))))
      (let ((data (car cache)))
        (ngit--untracked-cache-write
         repo (list (nth 0 data) (nth 1 data) (nth 2 data) (nth 3 data) names))))
    (if hit
        (cdr hit)
      (let ((tracked (ngit--tracked-set entries))
            (out nil)
            (ngit--untracked-record (and cache (list nil)))
            (start (and cache (float-time))))
        (catch 'found
          (ngit--walk-untracked repo top tracked "" global
                                (lambda (p)
                                  (push p out)
                                  (when stop-at-first (throw 'found nil)))
                                nil))
        (setq out (sort out #'string<))
        (when cache
          (ngit--untracked-cache-store repo key (car ngit--untracked-record) start out names))
        out))))

;;;; Untracked cache (core.untrackedCache)

;; With core.untrackedCache=true the result of a full untracked scan is
;; kept in $GIT_DIR/ngit-untracked-cache together with the lstat data of
;; every directory the scan read or found untracked and of every
;; .gitignore it consulted.  It is reused while all of those, the set of
;; index paths, the configuration and the global exclude patterns are
;; unchanged: adding or removing a name in a directory changes that
;; directory's mtime, and editing a .gitignore changes its own stat data.
;; Unlike git's UNTR index extension the cache is all or nothing and
;; private to ngit, so git never reads it.

(defconst ngit--untracked-cache-version "ngit-untracked-cache 1")

(defun ngit--untracked-cache-enabled-p (repo)
  "Non-nil when REPO's core.untrackedCache is a true boolean."
  (let ((value (ngit-config-get repo "core.untrackedcache")))
    (or (eq value t)
        (and (stringp value)
             (member (downcase value) '("true" "yes" "on" "1"))))))

(defun ngit--untracked-cache-file (repo)
  (expand-file-name "ngit-untracked-cache" (ngit-repo-gitdir repo)))

(defun ngit--untracked-cache-read (repo)
  "The stored cache data of REPO, or nil."
  (condition-case nil
      (let ((file (ngit--untracked-cache-file repo)))
        (when (file-exists-p file)
          (let ((data (car (read-from-string (ngit--read-file file)))))
            (and (consp data) (equal (nth 0 data) ngit--untracked-cache-version)
                 data))))
    (error nil)))

(defun ngit--untracked-cache-names (repo entries data)
  "(INDEX-CHECKSUM . DIGEST), in hex, of the index paths in ENTRIES.
The digest is reused from DATA while the index file is byte-identical."
  (let* ((raw (aref (ngit-read-index repo) 1))
         (sum (if (>= (length raw) ngit-hash-raw)
                  (ngit-hex (substring raw (- ngit-hash-raw)))
                "")))
    (if (and data (equal (car (nth 4 data)) sum))
        (nth 4 data)
      (let ((names nil) (i (1- (length entries))))
        (while (>= i 0)
          (push (aref (aref entries i) 0) names)
          (setq i (1- i)))
        (cons sum (ngit-hex (ngit-native-hash (mapconcat #'identity names "\0"))))))))

(defun ngit--untracked-cache-key (repo top names-digest global)
  "Digest of everything besides lstat data the scan result depends on."
  (ngit-hex
   (ngit-native-hash
    (encode-coding-string
     (concat ngit--untracked-cache-version "\0" top "\0" names-digest "\0"
             (prin1-to-string (ngit-config-entries repo)) "\0"
             (prin1-to-string global))
     'utf-8))))

(defun ngit--untracked-cache-valid (data key)
  "Return (t . PATHS) when stored DATA is a still valid scan for KEY."
  (when (and data (equal (nth 1 data) key))
    (let ((ok t) (deps (nth 2 data)))
      (while (and ok deps)
        (unless (equal (ngit-wt-lstat (car (car deps))) (cdr (car deps)))
          (setq ok nil))
        (setq deps (cdr deps)))
      (and ok (cons t (nth 3 data))))))

(defun ngit--untracked-cache-store (repo key deps start paths names)
  "Save PATHS for KEY with lstat DEPS, unless one is racy against START.
A directory modified just before the scan read it could be modified
again within the same coarse kernel timestamp, leaving its mtime
unchanged, so such a scan is not saved; the margin covers the coarse
clock lagging `float-time'."
  (let ((racy nil) (limit (- start 0.05)))
    (dolist (d deps)
      (let ((st (cdr d)))
        (when (and st (>= (+ (aref st 3) (/ (aref st 4) 1e9)) limit))
          (setq racy t))))
    (unless racy
      (ngit--untracked-cache-write
       repo (list ngit--untracked-cache-version key (nreverse deps) paths names)))))

(defun ngit--untracked-cache-write (repo data)
  "Replace REPO's cache file with DATA; failures are ignored."
  (condition-case nil
      (let* ((file (ngit--untracked-cache-file repo))
             (tmp (format "%s.%d.tmp" file (emacs-pid)))
             (coding-system-for-write 'no-conversion))
        (write-region (prin1-to-string data) nil tmp nil 'silent)
        (rename-file tmp file t))
    (error nil)))

(defun ngit--tracked-set (entries)
  "Return a hash table of the tracked paths in ENTRIES."
  (let ((set (make-hash-table :test 'equal :size (* 2 (length entries))))
        (i 0) (n (length entries)))
    (while (< i n)
      (puthash (aref (aref entries i) 0) t set)
      (setq i (1+ i)))
    set))

(defun ngit--walk-untracked (repo top tracked dir stack emit check-only &optional expand)
  ;; TRACKED is `ngit--tracked-set'; directories holding tracked files
  ;; are found by binary search, which is cheaper than precomputing them.
  "Report untracked paths under DIR (\"\" or \"a/b/\").  STACK holds the
ignore pattern lists that apply.  In CHECK-ONLY mode, throw `found' at
the first untracked path instead of emitting.  With EXPAND, report the
files of untracked directories instead of the directories; nested
repositories are still reported as \"dir/\"."
  ;; TOP ends in a slash; `expand-file-name' costs ~2.5 ms in NeLisp.
  (when ngit--untracked-record
    ;; Stat before reading, so a change during the scan shows up later.
    (push (cons dir (ngit-wt-lstat dir)) (car ngit--untracked-record))
    ;; Creating a .gitignore changes the directory's mtime; editing one
    ;; in place changes only its own stat data.
    (let* ((ignore (concat dir ".gitignore")) (st (ngit-wt-lstat ignore)))
      (when st (push (cons ignore st) (car ngit--untracked-record)))))
  (let* ((abs (concat top (decode-coding-string dir 'utf-8)))
         (own (ngit-read-ignore-file (concat (file-name-as-directory abs) ".gitignore") dir t))
         (stack (if own (cons (ngit-compile-ignore own) stack) stack))
         (blen (length dir)))
    (dolist (name (ngit--dir-names abs))
      (let ((path (concat dir name)))
        (unless (eq (gethash path tracked) t)
          (let* ((st (ngit-wt-lstat path))
                 (isdir (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir))))
            (when (and st (or ngit--no-excludes (not (ngit-excluded-p stack path blen isdir))))
              (cond
               ((not isdir)
                (when (or (not ngit--untracked-pathspecs)
                          (ngit-pathspec-match-p ngit--untracked-pathspecs path))
                  (if check-only (throw 'found t) (funcall emit path))))
               ((ngit-index-dir-p (ngit-index-entries repo) (concat path "/"))
                (ngit--walk-untracked repo top tracked (concat path "/") stack emit check-only
                                      expand))
               ((and ngit--untracked-pathspecs
                     (not (ngit-pathspec-untracked-class ngit--untracked-pathspecs path))))
               ((and expand (not (ngit-wt-gitdir-lstat path)))
                (ngit--walk-untracked repo top tracked (concat path "/") stack emit nil t))
               ((or (let ((nested (ngit-wt-gitdir-lstat path)))
                      ;; A nested repository is reported without being
                      ;; read, so it depends on its own entries too.
                      (when (and nested ngit--untracked-record)
                        (push (cons path st) (car ngit--untracked-record)))
                      nested)
                    (catch 'found
                      (ngit--walk-untracked repo top tracked (concat path "/") stack nil t)
                      nil))
                (if check-only (throw 'found t) (funcall emit (concat path "/"))))))))))))

;;;; Whole-repository dirtiness (for submodules)

(defun ngit-repo-dirtiness (repo &optional ignore-untracked)
  "Return a list with `modified' and/or `untracked' for REPO's work tree."
  (let* ((flags nil)
         (head (ngit-resolve-ref repo "HEAD"))
         (ngit-submodule-ignore-argument nil)
         (ngit-diff--ignore-submodules
          (let ((value (ngit-config-get repo "diff.ignoreSubmodules")))
            (if (equal value "none") nil
              (or (and value (intern value)) (and ignore-untracked 'untracked)))))
         (staged (ngit-diff-tree-index repo (and head (ngit-unhex (ngit-peel repo head 'tree)))))
         (unstaged (ngit-wt-changes repo nil t)))
    ;; As `git status --porcelain=2' is read: a nested submodule that only
    ;; has untracked files counts as untracked content.
    (dolist (c unstaged)
      (let ((own (aref c 6)))
        (if (and (ngit-submodule-change-p c) (equal own '(untracked)))
            (push 'untracked flags)
          (when (and (consp own) (memq 'untracked own)) (push 'untracked flags))
          (push 'modified flags))))
    (when staged (push 'modified flags))
    (when (and (not ignore-untracked) (not (memq 'untracked flags)) (ngit-untracked repo t))
      (push 'untracked flags))
    flags))

;;;; Rename detection (exact)

(defun ngit--basename (path)
  (let ((i (1- (length path))))
    (while (and (>= i 0) (/= (aref path i) ?/)) (setq i (1- i)))
    (substring path (1+ i))))

(defun ngit-detect-renames (changes)
  "Pair deleted and added entries with identical content as renames."
  (let ((sources (make-hash-table :test 'equal))
        (renamed (make-hash-table :test 'eq))
        (has-add nil))
    (dolist (c changes)
      (cond ((= (aref c 1) ?D) (push c (gethash (aref c 3) sources)))
            ((= (aref c 1) ?A) (setq has-add t))))
    (if (or (not has-add) (= (hash-table-count sources) 0))
        changes
      (let ((out nil))
        (dolist (c changes)
          (if (/= (aref c 1) ?A)
              (push c out)
            (let ((best nil) (best-score -1))
              (dolist (s (reverse (gethash (aref c 5) sources)))
                (when (eq (= (logand (aref s 2) #o170000) #o100000)
                          (= (logand (aref c 4) #o170000) #o100000))
                  (let ((score (+ (if (gethash s renamed) 0 2)
                                  (if (string= (ngit--basename (aref s 0))
                                               (ngit--basename (aref c 0)))
                                      1 0))))
                    (when (> score best-score) (setq best s best-score score)))))
              (if (null best)
                  (push c out)
                (puthash best t renamed)
                (let ((r (copy-sequence c)))
                  (aset r 1 ?R) (aset r 2 (aref best 2)) (aset r 3 (aref best 3))
                  (aset r 8 (aref best 0))
                  (push r out))))))
        (delq nil (mapcar (lambda (c) (unless (gethash c renamed) c)) (nreverse out)))))))

(provide 'ngit-changes)

;;; ngit-changes.el ends here
