;;; ngit-log.el --- revision walking and git log -*- lexical-binding: t; -*-

;;; Commentary:

;; A port of the parts of git's revision.c, commit.c, pretty.c and
;; log-tree.c that `git log' needs: revision arguments and ranges, the
;; date-ordered walk with limiting (limit_list), history simplification
;; for pathspecs, parent rewriting, topological order, the built-in and
;; user pretty formats, dates and ref decorations.
;;
;; Commits are vectors (see `ngit--commit') cached per hex name, with the
;; same flag bits as git's object flags, so the walk can follow git's
;; algorithms step by step; output order is what makes log byte-identical.

;;; Code:

(declare-function ngit-diff-context-defaults "ngit-diff" (repo))
(declare-function ngit--parse-approxidate "ngit-date" (s &optional careful))
(declare-function ngit-worktree-heads-add "ngit-worktree-heads" (repo flags pending))
(declare-function ngit-log-diff-options--emit-check "ngit-log-diff-options")
(declare-function ngit-diff-stat--counts-separator-p "ngit-diff-stat" (repo formats))
(declare-function ngit-log-diff-options--finish-parse "ngit-log-diff-options")
(declare-function ngit-log-diff-options--next-selected "ngit-log-diff-options")
(declare-function ngit-log-diff-options--parse "ngit-log-diff-options")
(declare-function ngit-log-diff-options--prepare-changes "ngit-log-diff-options")
(declare-function ngit-log-diff-options--run "ngit-log-diff-options")
(declare-function ngit-log-diff-options--status "ngit-log-diff-options")
(declare-function ngit--show-merge-diff "ngit-show-merge" (repo commit))
(declare-function ngit-diff--stat-entries "ngit-diff-stat-layout"
                  (repo changes &optional context))

(autoload 'ngit--char-width "ngit-diff-stat-layout")
(autoload 'ngit--display-width "ngit-diff-stat-layout")
(autoload 'ngit--decimal-width "ngit-diff-stat-layout")
(autoload 'ngit--prewarm-diff-attrs "ngit-diff-stat-layout")
(autoload 'ngit--stat-print-name "ngit-diff-stat-layout")
(autoload 'ngit--stat-summary-line "ngit-diff-stat-layout")
(autoload 'ngit--stat-width "ngit-diff-stat-layout")
(autoload 'ngit--scale-linear "ngit-diff-stat-layout")

(require 'ngit-cli)
(require 'ngit-xdiff)

(autoload 'ngit-patch--bytes "ngit-patch-common")
(autoload 'ngit-patch--non-ascii-p "ngit-format-patch")

(declare-function ngit-submodule-filter "ngit-changes" (repo changes fallback))

;;;; Commit objects

(defvar ngit-diff--zero nil
  "Non-nil when log diff records use literal NUL-terminated paths.")
(defvar ngit--log-diff-options-active nil)
(defvar ngit-diff--check nil)
(defvar ngit-diff--check-lines nil)
(defvar ngit-diff--check-failed nil)
(defvar ngit-diff--filter nil)
(defvar ngit-diff--ext-diff nil)
(defvar ngit-diff--textconv nil)
(defvar ngit-diff--force-text nil)
(defvar ngit-diff--function-context)
(defvar ngit-diff--inter-hunk-context)
(defvar ngit-diff--irreversible-delete)
(defvar ngit-diff--ita-visible)
(defvar ngit-diff--pickaxe nil)
(defvar ngit-diff--pickaxe-all)
(defvar ngit-diff--pickaxe-icase nil
  "Whether -S and -G ignore case (log -i).")
(defvar ngit-diff--pickaxe-regex nil)
(defvar ngit-diff--rename-empty)
(defvar ngit-diff--rotate-to)
(defvar ngit-diff--skip-to)
(defvar ngit-diff--ws-error-highlight)
(defvar ngit-diff--ignore-submodules)
(defvar ngit-diff-format--src-prefix)
(defvar ngit-diff-format--dst-prefix)
(defvar ngit-diff-format--line-prefix)
(defvar ngit-diff-format--indicator-new)
(defvar ngit-diff-format--indicator-old)
(defvar ngit-diff-format--indicator-context)
(defvar ngit-diff-stat--width)
(defvar ngit-diff-stat--name-width)
(defvar ngit-diff-stat--graph-width)
(defvar ngit-diff-stat--count)
(defvar ngit-diff-stat--compact-summary)
(defvar ngit-diff-stat--dirstat)
(defvar ngit-diff-stat--dirstat-cumulative)

;; A commit is [HEX FLAGS PARENTS DATE TREE DATA AUTHOR COMMITTER MESSAGE
;; AUX PARSED ORIG-PARENTS GRAPH-HINT].  PARENTS is a list of commits that
;; simplification and parent rewriting may change; ORIG-PARENTS keeps the
;; parsed list.  AUX holds the in-degree during a topological sort.
;; PARSED is nil, t, or `graph' when only PARENTS, DATE and TREE came from
;; the commit-graph; GRAPH-HINT is (GRAPH . POSITION) once a child read
;; from GRAPH has named it.

(defmacro ngit--c-hex (c) `(aref ,c 0))
(defmacro ngit--c-flags (c) `(aref ,c 1))
(defmacro ngit--c-parents (c) `(aref ,c 2))
(defmacro ngit--c-date (c) `(aref ,c 3))
(defmacro ngit--c-tree (c) `(aref ,c 4))
(defmacro ngit--c-data (c) `(aref (ngit--c-full ,c) 5))
(defmacro ngit--c-author (c) `(aref (ngit--c-full ,c) 6))
(defmacro ngit--c-committer (c) `(aref (ngit--c-full ,c) 7))
(defmacro ngit--c-message (c) `(aref (ngit--c-full ,c) 8))
(defmacro ngit--c-aux (c) `(aref ,c 9))
(defmacro ngit--c-parsed (c) `(aref ,c 10))
(defmacro ngit--c-orig-parents (c) `(aref ,c 11))

(defmacro ngit--has (c flag) `(/= 0 (logand (aref ,c 1) ,flag)))
(defmacro ngit--set (c flag) `(aset ,c 1 (logior (aref ,c 1) ,flag)))
(defmacro ngit--clear (c flag) `(aset ,c 1 (logand (aref ,c 1) (lognot ,flag))))

;; Object flag bits, as in git's revision.h.
(defconst ngit-seen 1)
(defconst ngit-uninteresting 2)
(defconst ngit-treesame 4)
(defconst ngit-shown 8)
(defconst ngit-tmp-mark 16)
(defconst ngit-boundary 32)
(defconst ngit-child-shown 64)
(defconst ngit-added 128)
(defconst ngit-symmetric-left 256)
(defconst ngit-patchsame 512)
(defconst ngit-bottom 1024)
(defconst ngit-pull-merge 2048)
;; Merge-base painting (commit-reach.c).
(defconst ngit-parent1 65536)
(defconst ngit-parent2 131072)
(defconst ngit-stale 262144)
(defconst ngit-result 524288)

(defvar ngit--commit-table (make-hash-table :test 'equal)
  "Commit vectors by hex name.")

(defvar ngit--attr-skip-index)

(defun ngit-commit (hex)
  "Return the (possibly unparsed) commit vector for HEX."
  (or (gethash hex ngit--commit-table)
      (puthash hex (vector hex 0 nil 0 nil nil nil nil nil nil nil nil nil)
               ngit--commit-table)))

(defun ngit--ident-date (ident)
  "The timestamp in IDENT (\"Name <email> STAMP TZ\"), or 0."
  (let* ((n (length ident))
         ;; The zone is almost always five characters ("+0900").
         (e (if (and (> n 6) (= (aref ident (- n 6)) ?\s)) (- n 6) (1- n))))
    (while (and (>= e 0) (/= (aref ident e) ?\s)) (setq e (1- e)))
    (let ((s (1- e)))
      (while (and (>= s 0) (/= (aref ident s) ?\s)) (setq s (1- s)))
      (if (and (> s 0) (= (aref ident (1- s)) ?>))
          (string-to-number (substring ident (1+ s) e))
        0))))

(defun ngit-parse-commit-object (repo c)
  "Parse commit C (once) from REPO's object store; return C.
For a commit read from the commit-graph, fill in only the slots the
graph lacks: the walk may already have rewritten its parents."
  (unless (eq (ngit--c-parsed c) t)
    (let* ((obj (ngit-read-object repo (ngit-unhex (ngit--c-hex c))))
           (data (cdr obj)))
      (unless (eq (car obj) 'commit)
        (ngit--die "fatal: object %s is a %s, not a commit" (ngit--c-hex c) (car obj)))
      (let* ((parsed (ngit-parse-commit data))
             (from (ngit-header parsed "encoding"))
             ;; Asked of every commit: the usual UTF-8 one costs nothing more.
             (_ (when (or from ngit-i18n-target
                          (if (eq (car ngit-i18n--cache) repo) (cddr ngit-i18n--cache)
                            (ngit-i18n-target repo)
                            (cddr ngit-i18n--cache)))
                  (setq data (ngit-reencode-commit data from (ngit-i18n-target repo))
                        parsed (ngit-parse-commit data))))
             (parents (unless (ngit-shallow-p repo (ngit--c-hex c))
                        (mapcar #'ngit-commit (ngit-header-all parsed "parent"))))
             (committer (or (ngit-header parsed "committer") "")))
        (unless (ngit--c-parsed c)
          (aset c 2 parents)
          (aset c 11 parents)
          (aset c 3 (ngit--ident-date committer))
          (aset c 4 (ngit-header parsed "tree")))
        (aset c 5 data)
        (aset c 6 (or (ngit-header parsed "author") ""))
        (aset c 7 committer)
        (aset c 8 (plist-get parsed :message))
        (aset c 10 t))))
  c)

;;;; Commit lists

(defun ngit--insert-by-date (c list)
  "Insert C into LIST (newest first) after the entries not older than C."
  (let ((d (ngit--c-date c)))
    (if (or (null list) (< (ngit--c-date (car list)) d))
        (cons c list)
      (let ((cell list))
        (while (and (cdr cell) (>= (ngit--c-date (cadr cell)) d))
          (setq cell (cdr cell)))
        (setcdr cell (cons c (cdr cell)))
        list))))

(defun ngit--sort-by-date (list)
  "Stable sort of LIST by date, newest first."
  (sort list (lambda (a b) (> (ngit--c-date a) (ngit--c-date b)))))

;; A priority queue ordered by date (ties in insertion order), or a stack
;; when there is no comparison, as git's prio_queue.  [ARRAY COUNT CTR DATEP]

(defun ngit--pq-new (date-mode) (vector (make-vector 64 nil) 0 0 date-mode))

(defun ngit--author-date (c)
  "Return C's author timestamp, loading its commit object only if needed.
`ngit--c-author' goes through `ngit--c-full', which fills commit-graph
entries on demand; malformed or absent author identities have timestamp 0."
  (ngit--ident-date (ngit--c-author c)))

(defun ngit--pq-less (a b date-mode)
  "Non-nil when queue entry A comes out before B."
  (let ((da (if (eq date-mode 'author)
                (ngit--author-date (cdr a))
              (ngit--c-date (cdr a))))
        (db (if (eq date-mode 'author)
                (ngit--author-date (cdr b))
              (ngit--c-date (cdr b)))))
    (or (> da db) (and (= da db) (< (car a) (car b))))))

(defun ngit--pq-put (q c)
  (let ((arr (aref q 0)) (n (aref q 1)))
    (when (= n (length arr))
      (let ((bigger (make-vector (* 2 n) nil)) (i 0))
        (while (< i n) (aset bigger i (aref arr i)) (setq i (1+ i)))
        (aset q 0 bigger)
        (setq arr bigger)))
    (aset arr n (cons (aref q 2) c))
    (aset q 2 (1+ (aref q 2)))
    (aset q 1 (1+ n))
    (when (aref q 3)
      (let ((i n))
        (while (> i 0)
          (let ((parent (ash (1- i) -1)))
            (if (ngit--pq-less (aref arr i) (aref arr parent) (aref q 3))
                (let ((tmp (aref arr i)))
                  (aset arr i (aref arr parent))
                  (aset arr parent tmp)
                  (setq i parent))
              (setq i 0))))))))

(defun ngit--pq-get (q)
  (let ((arr (aref q 0)) (n (aref q 1)))
    (cond
     ((= n 0) nil)
     ((not (aref q 3))
      (aset q 1 (1- n))
      (prog1 (cdr (aref arr (1- n))) (aset arr (1- n) nil)))
     (t
      (let ((top (cdr (aref arr 0))))
        (setq n (1- n))
        (aset q 1 n)
        (aset arr 0 (aref arr n))
        (aset arr n nil)
        (let ((i 0) (done nil))
          (while (not done)
            (let* ((l (1+ (* 2 i))) (r (1+ l)) (m i))
              (when (and (< l n) (ngit--pq-less (aref arr l) (aref arr m) (aref q 3))) (setq m l))
              (when (and (< r n) (ngit--pq-less (aref arr r) (aref arr m) (aref q 3))) (setq m r))
              (if (= m i)
                  (setq done t)
                (let ((tmp (aref arr i)))
                  (aset arr i (aref arr m))
                  (aset arr m tmp)
                  (setq i m))))))
        top)))))

(defun ngit--pq-reverse (q)
  (let ((arr (aref q 0)) (i 0) (j (1- (aref q 1))))
    (while (< i j)
      (let ((tmp (aref arr i)))
        (aset arr i (aref arr j))
        (aset arr j tmp))
      (setq i (1+ i) j (1- j)))))

;;;; Walk state (git's rev_info)

(defvar ngit--rv-repo nil)
(defvar ngit--notes-refs nil "Explicit note refs for log formatting, or nil for defaults.")
(defvar ngit--notes-disabled t)
(defvar ngit--notes-explicit nil)
(defvar ngit--notes-resolved nil)
(defvar ngit--notes-active-refs nil)

(defun ngit--log-default-notes-present-p (repo)
  "Return non-nil when REPO may have default notes refs or notes config."
  (let ((entries (ngit-config-entries repo)) configured)
    (dolist (entry entries)
      (when (member (car entry) '("core.notesref" "notes.displayref"))
        (setq configured t)))
    ;; Scan the environment once: getenv is costly on NeLisp.
    (dolist (var process-environment)
      (when (and (> (length var) 10) (eq (aref var 0) ?G) (eq (aref var 4) ?N)
                 (or (string-prefix-p "GIT_NOTES_REF=" var)
                     (string-prefix-p "GIT_NOTES_DISPLAY_REF=" var)))
        (setq configured t)))
    (or configured
        (file-regular-p (ngit--ref-file repo "refs/notes/commits"))
        (ngit--packed-ref repo "refs/notes/commits"))))

(defun ngit--log-notes-text (repo c &optional formatted)
  "Return notes text for commit C when enabled, lazily loading notes.c support."
  (unless ngit--notes-disabled
    (unless ngit--notes-resolved
      (setq ngit--notes-resolved t)
      (when (or ngit--notes-refs (ngit--log-default-notes-present-p repo))
        (require 'ngit-log-notes)
        (setq ngit--notes-active-refs
              (ngit-log-notes-resolve-refs repo ngit--notes-refs))))
    (when ngit--notes-active-refs
      (require 'ngit-notes)
      (ngit-notes-for-object repo (ngit--c-hex c) ngit--notes-active-refs formatted))))

(defun ngit--log-notes-block (repo c)
  "Return the fully formatted notes block for commit C, or nil."
  (let ((block (ngit--log-notes-text repo c t))
        (to (ngit-i18n-target repo)))
    (if (or (null block) (ngit-i18n-utf8-p to) (equal to ""))
        block
      (require 'ngit-reencode)
      (or (ngit-reencode-string (if (multibyte-string-p block)
                                    (encode-coding-string block 'utf-8)
                                  block)
                                "UTF-8" to)
          block))))
(defvar ngit--rv-commits nil "Pending commits, newest first.")
(defvar ngit--rv-limited nil)
(defvar ngit--rv-first-parent nil)
(defvar ngit--rv-paths nil "Pathspec items when pruning by path, else nil.")
(defvar ngit--rv-dense t)
(defvar ngit--rv-simplify-history t)
(defvar ngit--rv-rewrite-parents nil)
(defvar ngit--rv-topo nil "nil, `graph' (topo order) or `date' (date order).")
(defvar ngit--rv-author-date-order nil)
(defvar ngit--rv-side nil "Symmetric-difference side to show: `left', `right', or nil.")
(defvar ngit--rv-max-age nil)
(defvar ngit--rv-min-age nil)
(defvar ngit--rv-min-parents 0)
(defvar ngit--rv-max-parents -1)
(defvar ngit--rv-grep nil "Compiled grep filter, or nil.")
(defvar ngit--rv-max-count -1)
(defvar ngit--rv-skip 0)
(defvar ngit--rv-reverse nil)
(defvar ngit--rv-boundary nil)
(defvar ngit--rv-no-walk nil
  "Non-nil to show only the named commits; `unsorted' keeps their order.")

;;;; Commit-graph file (commit-graph.c)

;; A long walk reads parents, dates and trees from objects/info/commit-graph
;; instead of inflating every commit: about 19 us a commit against 100.
;; Such a commit is marked `graph' in its PARSED slot; the accessors of
;; DATA, AUTHOR, COMMITTER and MESSAGE parse the object on first use and
;; fill only those slots, so parent rewriting done meanwhile survives.

(defconst ngit--cg-threshold 100
  "Commits the walk parses from objects before it opens the commit-graph.
Opening nl-clone's 665 KB graph costs about 8 ms, the parsing of 100
commits from their objects.")

(defvar ngit--cg-count 0 "Commits parsed by the walk so far.")
(defvar ngit--cg-body nil
  "Non-nil when log shows the body of nearly every commit it walks.
Such a walk must parse each object anyway, so it skips the graph unless
it is limited or path-limited, where most walked commits are not shown.")
(defvar ngit--cg nil
  "nil before the commit-graph is looked for, else (COMMONDIR . GRAPH).
GRAPH is nil when there is no usable graph, else [DATA OIDF OIDL CDAT
EDGE COUNT] with chunk offsets into DATA.")

(defconst ngit--cg-no-parent 1879048192 "GRAPH_PARENT_NONE, 0x70000000.")
(defconst ngit--cg-extra-edges 2147483648 "GRAPH_EXTRA_EDGES_NEEDED, 0x80000000.")

(defun ngit--cg-usable-p (repo)
  "Non-nil when REPO can use its commit-graph."
  (let ((common (ngit-repo-commondir repo)))
    (and (ngit-config-bool repo "core.commitGraph" t)
         (not (file-exists-p (expand-file-name "shallow" common)))
         (not (file-exists-p (expand-file-name "info/grafts" common)))
         (not (file-directory-p (expand-file-name "refs/replace" common)))
         (let ((packed (expand-file-name "packed-refs" common)))
           (not (and (file-exists-p packed)
                     (string-search " refs/replace/" (ngit--read-file packed))))))))

(defun ngit--cg-open (repo)
  "Read and check REPO's commit-graph file; return GRAPH or nil.
A split graph (commit-graphs/) or one with base graphs is not used."
  (let* ((path (concat (ngit--objects-dir repo) "info/commit-graph"))
         (attrs (file-attributes path))
         (size (and attrs (file-attribute-size attrs))))
    (when (and size (> size 1100) (ngit--cg-usable-p repo))
      (let* ((s (ngit-native-read-file path size))
             (n (length s))
             (nchunks (aref s 6))
             (chunks nil)
             (i 0))
        (when (and (= n size) (string= (substring s 0 4) "CGPH")
                   (= (aref s 4) 1)
                   (= (aref s 5) (if (= ngit-hash-raw 32) 2 1)) (= (aref s 7) 0)
                   (<= (+ 8 (* 12 (1+ nchunks))) n))
          (while (< i nchunks)
            (let ((p (+ 8 (* 12 i))))
              (push (cons (substring s p (+ p 4))
                          (+ (* 4294967296 (ngit--be32 s (+ p 4))) (ngit--be32 s (+ p 8))))
                    chunks))
            (setq i (1+ i)))
          (let ((fan (cdr (assoc "OIDF" chunks)))
                (oidl (cdr (assoc "OIDL" chunks)))
                (cdat (cdr (assoc "CDAT" chunks)))
                (edge (cdr (assoc "EDGE" chunks))))
            (when (and fan oidl cdat (<= 0 fan) (<= (+ fan 1024) n))
              (let ((count (ngit--be32 s (+ fan 1020)))
                    (previous 0)
                    (valid t))
                (dotimes (bucket 256)
                  (let ((entries (ngit--be32 s (+ fan (* bucket 4)))))
                    (when (< entries previous) (setq valid nil))
                    (setq previous entries)))
                (unless valid
                  (ngit-native-write-stderr
                   (concat "error: commit-graph fanout values out of order\n"
                           "error: commit-graph required OID fanout chunk missing or corrupted\n")))
                (when (and valid
                           (<= (+ oidl (* ngit-hash-raw count)) n)
                           (<= (+ cdat (* (+ ngit-hash-raw 16) count)) n))
                  (vector s fan oidl cdat edge count))))))))))

(defun ngit--cg-graph (repo)
  "REPO's commit-graph once the walk has parsed enough commits, else nil."
  (when (and (or (>= ngit--cg-count ngit--cg-threshold)
                 ngit--rv-limited ngit--rv-paths)
             (or (not ngit--cg-body) ngit--rv-limited ngit--rv-paths))
    (let ((common (ngit-repo-commondir repo)))
      (unless (equal (car ngit--cg) common)
        (setq ngit--cg (cons common (ngit--cg-open repo))))
      (cdr ngit--cg))))

(defun ngit--cg-find (g bin)
  "Position of the 20-byte name BIN in graph G, or nil."
  (let* ((s (aref g 0)) (fan (aref g 1)) (oidl (aref g 2)) (b0 (aref bin 0))
         (lo (if (= b0 0) 0 (ngit--be32 s (+ fan (* 4 (1- b0))))))
         (hi (ngit--be32 s (+ fan (* 4 b0))))
         (found nil))
    (while (< lo hi)
      (let* ((mid (/ (+ lo hi) 2))
             (width ngit-hash-raw)
             (at (+ oidl (* width mid)))
             (r (compare-strings s at (+ at width) bin 0 width)))
        (cond ((eq r t) (setq found mid lo hi))
              ((< r 0) (setq lo (1+ mid)))
              (t (setq hi mid)))))
    found))

(defun ngit--cg-commit (g pos)
  "The commit at position POS of graph G, remembering (G . POS) in it."
  (let* ((width ngit-hash-raw)
         (at (+ (aref g 2) (* width pos)))
         (c (ngit-commit (ngit-hex (substring (aref g 0) at (+ at width))))))
    (unless (aref c 12) (aset c 12 (cons g pos)))
    c))

(defun ngit--cg-check-parent (g position)
  "Return POSITION, or fail as git does when the graph G has no such commit."
  (unless (< position (aref g 5))
    (ngit--die-with 128 "fatal: invalid parent position %d" position))
  position)

(defun ngit--cg-fill (g c pos)
  "Set the parents, date and tree of commit C from position POS of G."
  (let* ((s (aref g 0))
         (width ngit-hash-raw)
         (at (+ (aref g 3) (* (+ width 16) pos)))
         (p1 (ngit--be32 s (+ at width)))
         (p2 (ngit--be32 s (+ at width 4)))
         (parents nil))
    (unless (= p1 ngit--cg-no-parent)
      (push (ngit--cg-commit g (ngit--cg-check-parent g p1)) parents)
      (cond ((= p2 ngit--cg-no-parent))
            ((< p2 ngit--cg-extra-edges)
             (push (ngit--cg-commit g (ngit--cg-check-parent g p2)) parents))
            (t (let ((e (+ (aref g 4) (* 4 (- p2 ngit--cg-extra-edges)))) (done nil))
                 (while (not done)
                   (let ((v (ngit--be32 s e)))
                     (push (ngit--cg-commit g (ngit--cg-check-parent g (% v ngit--cg-extra-edges)))
                           parents)
                     (setq done (>= v ngit--cg-extra-edges) e (+ e 4))))))))
    (setq parents (nreverse parents))
    (aset c 2 parents)
    (aset c 11 parents)
    ;; The low 34 bits of the last two words: the committer date.
    (aset c 3 (+ (* 4294967296 (% (ngit--be32 s (+ at width 8)) 4))
                 (ngit--be32 s (+ at width 12))))
    (aset c 4 (ngit-hex (substring s at (+ at width))))
    (aset c 10 'graph)
    c))

(defun ngit--parse (c)
  "Parse commit C for the walk: from the commit-graph when it has C."
  (if (ngit--c-parsed c)
      c
    (setq ngit--cg-count (1+ ngit--cg-count))
    (let* ((g (ngit--cg-graph ngit--rv-repo))
           (hint (aref c 12))
           (pos (and g (if (eq (car hint) g)
                           (cdr hint)
                         (ngit--cg-find g (ngit-unhex (ngit--c-hex c)))))))
      (if pos
          (ngit--cg-fill g c pos)
        (ngit-parse-commit-object ngit--rv-repo c)))))

(defun ngit--format-needs-body (fmt)
  "Non-nil when the user format FMT has a placeholder that reads the
commit object rather than only its name, parents, tree or refs."
  (let ((i 0) (n (length fmt)) (needs nil))
    (while (and (not needs) (setq i (string-search "%" fmt i)))
      (setq i (1+ i))
      (while (and (< i n) (memq (aref fmt i) '(?+ ?- ?\s))) (setq i (1+ i)))
      (cond ((>= i n))
            ((memq (aref fmt i) '(?% ?H ?h ?T ?t ?P ?p ?d ?D ?n ?C ?m ?w ?< ?> ?x))
             (setq i (1+ i)))
            (t (setq needs t))))
    needs))

(defun ngit--c-full (c)
  "C with DATA, AUTHOR, COMMITTER and MESSAGE parsed."
  (if (eq (aref c 10) 'graph) (ngit-parse-commit-object ngit--rv-repo c) c))


(defun ngit--mark-parents-uninteresting (c)
  (let ((stack nil))
    (dolist (p (ngit--c-parents c)) (push p stack))
    (setq stack (nreverse stack))
    (while stack
      (let ((p (pop stack)))
        (unless (ngit--has p ngit-uninteresting)
          (ngit--set p ngit-uninteresting)
          ;; Unparsed parents have no parents recorded yet; they are marked
          ;; when parsed (see `ngit--process-parents').
          (when (ngit--c-parsed p)
            (setq stack (append (ngit--c-parents p) stack))))))))

(defun ngit--relevant-p (c)
  (/= (logand (ngit--c-flags c) (logior ngit-uninteresting ngit-bottom))
      ngit-uninteresting))

(defun ngit--one-relevant-parent (parents)
  (cond ((null parents) nil)
        ((or ngit--rv-first-parent (null (cdr parents))) (car parents))
        (t (let ((relevant nil) (many nil))
             (dolist (p parents)
               (when (ngit--relevant-p p)
                 (if relevant (setq many t) (setq relevant p))))
             (and (not many) relevant)))))

;;;; Pathspecs and tree comparison

(defun ngit--ps-item (spec)
  "Compile pathspec SPEC (relative to the top) into (LITERAL . GLOB-P)."
  (let ((s (if (string-suffix-p "/" spec) (substring spec 0 -1) spec)))
    (cons s (and (ngit--glob-special-p s 0) t))))

(defun ngit--ps-literal-prefix (item)
  (let* ((s (car item)) (n (length s)) (i 0))
    (if (not (cdr item))
        s
      (while (and (< i n) (not (memq (aref s i) '(?* ?? ?\[ ?\\)))) (setq i (1+ i)))
      (substring s 0 i))))

(defvar ngit-pathspec-tree-walk nil)
(declare-function ngit-pathspec-tree-match-p "ngit-pathspec"
                  (pattern path &optional pathname icase))

(defun ngit--ps-class (path dirp)
  "How the pathspec relates to PATH: `full', `partial' (descend) or nil."
  (let ((result nil) (items ngit--rv-paths))
    (while (and items (not (eq result 'full)))
      (let* ((item (car items)) (s (car item)))
        (cond
         ((not (cdr item))
          (cond ((or (string= s "") (string= s path)
                     (and (> (length path) (length s))
                          (= (aref path (length s)) ?/)
                          (string-prefix-p s path)))
                 (setq result 'full))
                ((and dirp (> (length s) (length path))
                      (= (aref s (length path)) ?/)
                      (string-prefix-p path s))
                 (setq result 'partial))))
         (t
          (let ((lit (ngit--ps-literal-prefix item)))
            (cond ((and (not dirp) (string-prefix-p lit path)
                        (or (ngit-wildmatch s path)
                            (and ngit-pathspec-tree-walk (ngit-pathspec-tree-match-p s path))))
                   (setq result 'full))
                  ((and dirp (or (string-prefix-p lit (concat path "/"))
                                 (string-prefix-p (concat path "/") lit)))
                   (setq result 'partial)))))))
      (setq items (cdr items)))
    result))

(defun ngit--log-path-class (path dirp gitlink)
  "Classify log PATH with directory literal intent, including GITLINK entries."
  (let ((ngit-pathspec-tree-walk t))
  (if (eq (cdar ngit--rv-paths) 'magic)
      (if (and gitlink (not dirp))
          (and (ngit-pathspec-gitlink-match-p (caar ngit--rv-paths) path) 'full)
        (ngit-pathspec-class (caar ngit--rv-paths) path dirp))
   (let ((items nil))
    (dolist (item ngit--rv-paths)
      (if (eq (cdr item) 'directory)
          (unless (and (string= (car item) path) (not dirp) (not gitlink))
            (push (cons (car item) nil) items))
        (push item items)))
    (let ((ngit--rv-paths (nreverse items)))
      (ngit--ps-class path dirp))))))

(defun ngit--ps-tree-has-match (repo tree prefix)
  "Non-nil when tree TREE (20-byte name) has an entry the pathspec matches."
  (if (and (string= prefix "") (ngit--ps-literal-only-p))
      (ngit--ps-literal-differ repo nil tree)
   (let ((found nil) (items (ngit-tree-items repo tree)))
    (while (and items (not found))
      (let* ((e (car items))
             (dirp (= (nth 0 e) ngit-mode-tree))
             (path (concat prefix (nth 1 e)))
             (class (ngit--log-path-class path dirp (= (nth 0 e) #o160000))))
        (cond ((eq class 'full) (setq found t))
              ((eq class 'partial)
               (setq found (ngit--ps-tree-has-match repo (nth 2 e) (concat path "/"))))))
      (setq items (cdr items)))
    found)))

(defvar ngit--tree-data-cache (make-hash-table :test 'equal)
  "Raw tree objects by 20-byte name, for repeated pathspec lookups.")

(defun ngit--tree-data (repo bin)
  (or (gethash bin ngit--tree-data-cache)
      (progn
        (when (> (hash-table-count ngit--tree-data-cache) 512)
          (clrhash ngit--tree-data-cache))
        (puthash bin (cdr (ngit-read-object repo bin)) ngit--tree-data-cache))))

(defun ngit--tree-entry (repo tree name)
  "(MODE . BIN) of entry NAME in tree TREE (20-byte name), or nil.
The raw object is searched for \" NAME\\0\" natively instead of being
parsed entry by entry."
  (let* ((data (ngit--tree-data repo tree))
         (key (concat " " name "\0"))
         (pos 0) (found nil) (n (length data)))
    (while (and (not found) pos (< pos n))
      (let ((hit (string-search key data pos)))
        (if (null hit)
            (setq pos nil)
          ;; The match must start an entry: a tree mode that begins where
          ;; the previous entry ended.  Object ids may end in digits, so
          ;; only git's five modes are accepted.
          (let ((m (cond ((and (>= hit 6) (ngit--tree-entry-start-p data (- hit 6))
                               (member (substring data (- hit 6) hit)
                                       '("100644" "100755" "120000" "160000")))
                          (- hit 6))
                         ((and (>= hit 5) (ngit--tree-entry-start-p data (- hit 5))
                               (string= (substring data (- hit 5) hit) "40000"))
                          (- hit 5)))))
            (if m
                (let ((oid-at (+ hit (length key))))
                  (setq found (cons (string-to-number (substring data m hit) 8)
                                    (substring data oid-at (+ oid-at ngit-hash-raw)))))
              (setq pos (1+ hit)))))))
    found))

(defun ngit--tree-entry-start-p (data m)
  "Non-nil when an entry of tree DATA starts at M."
  (or (= m 0)
      (and (>= m (+ ngit-hash-raw 2))
           ;; The previous entry ends with NUL and a 20-byte name; check the
           ;; NUL that precedes the previous name's object id.
           (= (aref data (- m ngit-hash-raw 1)) 0))))

(defun ngit--ps-literal-only-p ()
  (not (seq-find (lambda (item) (cdr item)) ngit--rv-paths)))

(defun ngit--literal-entry (repo tree path)
  "(MODE . BIN) at PATH (\"a/b\") below TREE, or nil; TREE when PATH is \"\"."
  (if (string= path "")
      (cons ngit-mode-tree tree)
    (let ((parts (split-string path "/")) (cur (cons ngit-mode-tree tree)))
      (while (and parts cur)
        (setq cur (and (= (car cur) ngit-mode-tree)
                       (ngit--tree-entry repo (cdr cur) (car parts))))
        (setq parts (cdr parts)))
      cur)))

(defun ngit--ps-literal-differ (repo a b)
  "Pathspec difference for literal items: compare the entries they name."
  (let ((differ nil) (items ngit--rv-paths))
    (while (and items (not differ))
      (let ((ea (and a (ngit--literal-entry repo a (car (car items)))))
            (eb (and b (ngit--literal-entry repo b (car (car items))))))
        (unless (equal ea eb) (setq differ t)))
      (setq items (cdr items)))
    differ))

(defun ngit--ps-trees-differ (repo a b prefix)
  "Non-nil when trees A and B (20-byte names or nil) differ inside the pathspec."
  (cond
   ((equal a b) nil)
   ((and (string= prefix "") (ngit--ps-literal-only-p))
    (ngit--ps-literal-differ repo a b))
   ((null a) (ngit--ps-tree-has-match repo b prefix))
   ((null b) (ngit--ps-tree-has-match repo a prefix))
   (t
    (let ((as (ngit-tree-items repo a))
          (bs (ngit-tree-items repo b))
          (differ nil))
      (while (and (or as bs) (not differ))
        (let* ((ea (car as)) (eb (car bs))
               (ka (and ea (ngit--tree-key ea))) (kb (and eb (ngit--tree-key eb))))
          (cond
           ((and ea eb (string= ka kb))
            (unless (and (equal (nth 2 ea) (nth 2 eb)) (= (nth 0 ea) (nth 0 eb)))
              (let* ((dirp (= (nth 0 ea) ngit-mode-tree))
                     (path (concat prefix (nth 1 ea)))
                     (class (ngit--log-path-class path dirp (or (= (nth 0 ea) #o160000)
                                                        (= (nth 0 eb) #o160000)))))
                (cond ((eq class 'full) (setq differ t))
                      ((eq class 'partial)
                       (setq differ (ngit--ps-trees-differ repo (nth 2 ea) (nth 2 eb)
                                                           (concat path "/")))))))
            (setq as (cdr as) bs (cdr bs)))
           ((or (null eb) (and ea (string< ka kb)))
            (setq differ (ngit--ps-entry-matters repo ea prefix))
            (setq as (cdr as)))
           (t
            (setq differ (ngit--ps-entry-matters repo eb prefix))
            (setq bs (cdr bs))))))
      differ))))

(defun ngit--ps-entry-matters (repo e prefix)
  "Non-nil when the one-sided entry E has something inside the pathspec."
  (let* ((dirp (= (nth 0 e) ngit-mode-tree))
         (path (concat prefix (nth 1 e)))
         (class (ngit--log-path-class path dirp (= (nth 0 e) #o160000))))
    (cond ((eq class 'full) t)
          ((eq class 'partial) (ngit--ps-tree-has-match repo (nth 2 e) (concat path "/"))))))

(defun ngit--tree-bin (c) (ngit-unhex (ngit--c-tree c)))

(defvar ngit--rv-follow nil "The path --follow is at, or nil.")
(defvar ngit--rv-follow-state nil
  "`pattern' while `ngit--rv-follow' is the given pathspec, else `literal'.")
(defvar ngit--rv-follow-changes nil
  "Alist ((COMMIT . BASE) . CHANGES) for the commit looked at last.")
(defvar ngit--rv-simplify-merges nil)
(defvar ngit--rv-ancestry nil)
(defvar ngit--rv-left-right nil)
(defvar ngit--rv-cherry nil)
(defvar ngit--rv-boundary-list nil)
(defvar ngit--rv-boundary-phase nil)
(defvar ngit--ld-merge nil)
(defvar ngit--dry-object-data)
(autoload 'ngit-log-remerge-tree "ngit-log-remerge")
(autoload 'ngit-log-remerge-with-messages "ngit-log-remerge")
(defvar ngit--ld-parent nil)

(defun ngit--follow-copy (repo parent change changes &optional minimum)
  "Find CHANGE's source among PARENT's files, using tree-diff's follow pass.
CHANGES identifies deleted, modified and unchanged sources.  Exact copies
compete with exact renames before any inexact candidate is considered."
  (require 'ngit-rename)
  (let ((minimum (if (or (null minimum) (= minimum 0))
                     ngit--default-rename-score minimum))
        (sources nil) (by-path (make-hash-table :test 'equal))
        (target (ngit--spec (aref change 0) (aref change 4) (aref change 5)))
        (best nil) (best-score -1) (score nil) (matches 0))
    (dolist (ch changes) (puthash (aref ch 0) (aref ch 1) by-path))
    (ngit--flatten-tree
     repo (ngit--tree-bin parent) ""
     (lambda (path mode bin)
       (push (vector (ngit--spec path mode bin) (gethash path by-path)) sources)))
    (setq sources (nreverse sources))
    ;; find_identical_files: unused (deleted) sources and matching basenames
    ;; each get one point. Equal scores retain source path order.
    (dolist (source sources)
      (let ((spec (aref source 0)))
        (when (and (< matches 100) (< best-score 2)
                   (equal (aref spec 2) (aref target 2))
                   (or (and (ngit--regular-p (aref spec 1))
                            (ngit--regular-p (aref target 1)))
                       (= (aref spec 1) (aref target 1))))
          (setq matches (1+ matches))
          (let ((rank (+ (if (eq (aref source 1) ?D) 1 0)
                         (ngit--basename-same (aref spec 0) (aref target 0)))))
            (when (> rank best-score)
              (setq best source best-score rank score ngit-max-score))))))
    (unless best
      (let* ((limit (or (ngit-config-int repo "diff.renameLimit" nil) 1000))
             (candidates sources)
             (matrix (vector (vector 0 0 nil -1) (vector 0 0 nil -1)
                             (vector 0 0 nil -1) (vector 0 0 nil -1))))
        ;; find_copies_harder degrades to changed sources if only that
        ;; smaller matrix fits the rename limit. Exact matches are unlimited.
        (when (and (> limit 0) (> (length sources) (* limit limit)))
          (setq candidates (seq-filter (lambda (src) (aref src 1)) sources))
          (when (> (length candidates) (* limit limit))
            (setq ngit-rename-limit-warning (length sources) candidates nil)))
        ;; Copy detection skips the basename shortcut. Keep the same four
        ;; best candidates per destination as diffcore-rename's matrix.
        (dolist (source candidates)
          (let* ((spec (aref source 0))
                 (entry (vector (ngit--estimate-similarity repo spec target minimum)
                                (ngit--basename-same (aref spec 0) (aref target 0)) source 0))
                 (worst 0))
            ;; record_if_better replaces the first worst slot, even for
            ;; scores below the threshold. Slot order breaks later ties.
            (dotimes (i 4)
              (when (< (ngit--score-compare (aref matrix worst) (aref matrix i)) 0)
                (setq worst i)))
            (when (> (ngit--score-compare (aref matrix worst) entry) 0)
              (aset matrix worst entry))))
        (setq matrix (seq-filter (lambda (entry) (and (>= (aref entry 3) 0)
                                                     (>= (aref entry 0) minimum)))
                                 (sort (append matrix nil) (lambda (a b) (< (ngit--score-compare a b) 0)))))
        ;; find_renames runs first for unused sources, then for copies.
        (let ((chosen (or (seq-find (lambda (entry) (eq (aref (aref entry 2) 1) ?D)) matrix)
                          (car matrix))))
          (when chosen (setq best (aref chosen 2) score (aref chosen 0))))))
    (if (null best) change
      (let ((found (vconcat change (vector score))) (spec (aref best 0)))
        (aset found 1 (if (eq (aref best 1) ?D) ?R ?C))
        (aset found 2 (aref spec 1))
        (aset found 3 (aref spec 2))
        (aset found 8 (aref spec 0))
        found))))

(defun ngit--follow-path-p (path)
  "Whether the followed pathspec selects PATH."
  (or (string= path ngit--rv-follow)
      (string= ngit--rv-follow "")
      (string-prefix-p (if (string-suffix-p "/" ngit--rv-follow) ngit--rv-follow
                         (concat ngit--rv-follow "/"))
                       path)
      (and (eq ngit--rv-follow-state 'pattern)
           (ngit--glob-special-p ngit--rv-follow 0)
           (ngit-wildmatch ngit--rv-follow path))))

(defun ngit--follow-changes (repo c base)
  "Changes of the followed path from BASE (a commit or `root') to C.
As in tree-diff.c's try_to_follow_renames, a rename moves
`ngit--rv-follow' to the old name for every commit shown after this one,
on whatever branch, so the result is kept for a second look at C."
  (let* ((key (cons c base))
         (seen (assoc key ngit--rv-follow-changes)))
    (if seen (cdr seen)
      (let* ((parent (and (not (eq base 'root)) base))
             (old (and parent (ngit--tree-bin parent))) (new (ngit--tree-bin c))
             (changes
              (unless (and (or (eq ngit--rv-follow-state 'literal)
                               (not (ngit--glob-special-p ngit--rv-follow 0)))
                           parent
                           (equal (ngit--literal-entry repo old ngit--rv-follow)
                                  (ngit--literal-entry repo new ngit--rv-follow)))
                (ngit-submodule-filter repo (ngit-diff-trees repo old new) 'config)))
             (selected nil) (found nil))
        (dolist (ch (seq-filter (lambda (ch) (ngit--follow-path-p (aref ch 0))) changes))
          (when (and parent (string= (aref ch 0) ngit--rv-follow))
            ;; With -R the added file is a deletion, which is not followed.
            (when (and (= (aref ch 1) ?A) (not ngit--ld-reverse))
              (setq ch (ngit--follow-copy repo parent ch changes ngit--ld-minimum))
              (when (memq (aref ch 1) '(?R ?C)) (setq found ch))))
          (push (if ngit--ld-reverse (ngit-diff--reverse-change repo ch) ch) selected))
        ;; The pair found replaces everything else the pathspec selected.
        (setq selected (if found (list found)
                         (ngit--log-diffcore repo old (nreverse selected))))
        (when found
          (setq ngit--rv-follow (aref found 8) ngit--rv-follow-state 'literal))
        (when ngit--log-diff-options-active
          (setq selected (ngit-log-diff-options--prepare-changes repo selected)))
        ;; Only the commit at hand is looked at again.
        (unless (eq c (car (car (car ngit--rv-follow-changes))))
          (setq ngit--rv-follow-changes nil))
        (push (cons key selected) ngit--rv-follow-changes)
        selected))))

(defun ngit--history-reaches (c target)
  "Whether C reaches TARGET through original parents, without walk flags."
  (let ((todo (list c)) (seen (make-hash-table :test 'eq)) (found nil))
    (while (and todo (not found))
      (let ((next (pop todo)))
        (cond ((eq next target) (setq found t))
              ((not (gethash next seen))
               (puthash next t seen) (ngit--parse next)
               (setq todo (append (ngit--c-orig-parents next) todo))))))
    found))

(defun ngit--history-ancestry (starts)
  "Restrict a limited walk to the ancestry corridors selected in STARTS."
  (when ngit--rv-ancestry
    (let ((anchors nil) (explicit (not (eq ngit--rv-ancestry t))))
      (if explicit (setq anchors ngit--rv-ancestry)
        (dolist (s starts)
          (when (/= 0 (logand (cdr s) ngit-uninteresting)) (push (car s) anchors))))
      (unless anchors (ngit--die "fatal: --ancestry-path given but there are no bottom commits"))
      (setq ngit--rv-commits
            (seq-filter (lambda (c)
                          (seq-some (lambda (anchor)
                                      (or (ngit--history-reaches c anchor)
                                          (and explicit (ngit--history-reaches anchor c)))) anchors))
                        ngit--rv-commits)))))

(defun ngit--history-simplify-merges ()
  "Simplify full-history parent lists in parent-before-child order."
  (when (and ngit--rv-simplify-merges ngit--rv-paths)
    (let ((replacements (make-hash-table :test 'eq))
          (ordered (ngit--topo-sort (copy-sequence ngit--rv-commits))))
      (dolist (c (reverse ordered))
        (let ((parents nil))
          (dolist (p (ngit--c-parents c))
            (let ((replacement (gethash p replacements p)))
              (when (and replacement (not (memq replacement parents))) (push replacement parents))))
          (setq parents (nreverse parents))
          ;; Mark redundant ancestors and irrelevant roots, but preserve a
          ;; TREESAME parent when every such parent was marked for removal
          ;; (revision.c:leave_one_treesame_to_parent).
          (let ((marked nil) (same nil))
            (dolist (p parents)
              (when (not (ngit--ps-trees-differ ngit--rv-repo
                                              (ngit--tree-bin p) (ngit--tree-bin c) ""))
                (push p same))
              (when (or (and (null (ngit--c-parents p)) (ngit--has p ngit-treesame))
                        (seq-some (lambda (other)
                                    (and (not (eq p other)) (ngit--history-reaches other p))) parents))
                (push p marked)))
            (when (and same (not (seq-some (lambda (p) (not (memq p marked))) same)))
              (setq marked (delq (car (last same)) marked)))
            (setq parents (seq-filter (lambda (p) (not (memq p marked))) parents)))
          (aset c 2 parents)
          (ngit--clear c ngit-treesame)
          (when (if parents
                    (seq-some (lambda (p) (not (ngit--ps-trees-differ ngit--rv-repo
                                                                 (ngit--tree-bin p) (ngit--tree-bin c) ""))) parents)
                  (not (ngit--ps-tree-has-match ngit--rv-repo (ngit--tree-bin c) "")))
            (ngit--set c ngit-treesame))
          (puthash c (if (and (ngit--has c ngit-treesame) (not (cdr parents))
                              (not (ngit--has c ngit-uninteresting))) (car parents) c) replacements)))
      (setq ngit--rv-commits (seq-filter (lambda (c) (eq (gethash c replacements) c)) ngit--rv-commits)))))

(defun ngit--history-patch-key (c)
  "Return C's patch identity for the current cherry comparison."
  (ngit-commit-patch-key
   ngit--rv-repo c
   (when ngit--rv-paths
     (lambda (file mode)
       (eq (ngit--log-path-class file nil (= mode #o160000)) 'full)))))

(defun ngit--history-cherry ()
  "Mark patch-equivalent commits on opposite sides of a symmetric walk.
This follows revision.c:cherry_pick_list: pick sets SHOWN, mark sets PATCHSAME."
  (when ngit--rv-cherry
    (let ((left nil) (right nil))
      (dolist (c ngit--rv-commits)
        (if (ngit--has c ngit-symmetric-left) (push c left) (push c right)))
      ;; Git returns immediately when either side is empty.  Index only the
      ;; smaller side, as cherry_pick_list does, then probe it with the other.
      (when (and left right)
        (let* ((indexed (if (< (length left) (length right)) left right))
               (probed (if (eq indexed left) right left))
               (patches (make-hash-table :test 'equal)))
          (dolist (c indexed)
            (let ((key (ngit--history-patch-key c)))
              (when key (puthash key (cons c (gethash key patches)) patches))))
          (dolist (c probed)
            (let ((key (ngit--history-patch-key c)))
              (when (and key (gethash key patches))
                (if (eq ngit--rv-cherry 'pick)
                    (ngit--set c ngit-shown)
                  (ngit--set c ngit-patchsame))
                (dolist (matched (gethash key patches))
                  (if (eq ngit--rv-cherry 'pick)
                      (ngit--set matched ngit-shown)
                    (ngit--set matched ngit-patchsame)))))))))))

(defun ngit--history-left-right ()
  "Mark commits outside a requested symmetric side as already shown.
This follows revision.c:limit_left_right after cherry selection."
  (when (and ngit--rv-side (not ngit--rv-no-walk))
    (dolist (c ngit--rv-commits)
      (when (if (eq ngit--rv-side 'left)
                (not (ngit--has c ngit-symmetric-left))
              (ngit--has c ngit-symmetric-left))
        (ngit--set c ngit-shown)))))

;;;; Simplification (try_to_simplify_commit)

(defun ngit--try-to-simplify (c)
  (progn
   (when ngit--rv-paths
    (let ((repo ngit--rv-repo))
      (if (null (ngit--c-parents c))
          (unless (ngit--ps-tree-has-match repo (ngit--tree-bin c) "")
            (ngit--set c ngit-treesame))
        (when (or ngit--rv-dense (cdr (ngit--c-parents c)))
          (let ((relevant-change nil) (irrelevant-change nil)
                (relevant-parents 0) (nth 0)
                (rest (ngit--c-parents c)) (done nil))
            (while (and rest (not done))
              (let ((p (car rest)))
                (when (ngit--relevant-p p)
                  (setq relevant-parents (1+ relevant-parents)))
                (if (and (= nth 1) ngit--rv-first-parent)
                    (setq rest nil)
                  (ngit--parse p)
                  (if (not (ngit--ps-trees-differ repo (ngit--tree-bin p) (ngit--tree-bin c) ""))
                      (if (or (not ngit--rv-simplify-history) (not (ngit--relevant-p p)))
                          (setq rest (cdr rest) nth (1+ nth))
                        ;; TREESAME to this parent: keep only it.
                        (aset c 2 (list p))
                        (ngit--set c ngit-treesame)
                        (setq done t))
                    (if (ngit--relevant-p p)
                        (setq relevant-change t)
                      (setq irrelevant-change t))
                    (when (= nth 0) (ngit--set c ngit-pull-merge))
                    (setq rest (cdr rest) nth (1+ nth))))))
            (unless done
              (when (if (> relevant-parents 0) (not relevant-change) (not irrelevant-change))
                (ngit--set c ngit-treesame))))))))))

;;;; Parents (process_parents)

(defvar ngit--log-sources nil)
(defvar ngit--log-source-names nil)
(defvar ngit--log-source-label nil)

(defun ngit--process-parents (c use-list)
  "Queue the parents of C onto `ngit--rv-commits' when USE-LIST."
  (unless (ngit--has c ngit-added)
    (ngit--set c ngit-added)
    (if (ngit--has c ngit-uninteresting)
        (let ((parents (ngit--c-parents c)) (stop nil))
          (while (and parents (not stop))
            (let ((p (car parents)))
              (setq parents (cdr parents))
              (ngit--set p ngit-uninteresting)
              (ngit--parse p)
              (when (ngit--c-parents p)
                (ngit--mark-parents-uninteresting p))
              (unless (ngit--has p ngit-seen)
                (ngit--set p ngit-seen)
                (when use-list
                  (setq ngit--rv-commits (ngit--insert-by-date p ngit--rv-commits)))))))
      (ngit--try-to-simplify c)
      (unless ngit--rv-no-walk
        (let ((pass (logand (ngit--c-flags c) ngit-symmetric-left))
              (parents (ngit--c-parents c)))
          (while parents
            (let ((p (car parents)))
              (ngit--parse p)
              (when (and ngit--log-sources (not (gethash p ngit--log-sources)))
                (puthash p (gethash c ngit--log-sources) ngit--log-sources))
              (ngit--set p pass)
              (unless (ngit--has p ngit-seen)
                (ngit--set p ngit-seen)
                (when use-list
                  (setq ngit--rv-commits (ngit--insert-by-date p ngit--rv-commits)))))
            (setq parents (if ngit--rv-first-parent nil (cdr parents)))))))))

;;;; limit_list

(defconst ngit--slop 5)

(defun ngit--everybody-uninteresting (list)
  (let ((all t))
    (while (and list all)
      (unless (ngit--has (car list) ngit-uninteresting) (setq all nil))
      (setq list (cdr list)))
    all))

(defun ngit--limit-list ()
  (let ((slop ngit--slop)
        (date most-positive-fixnum)
        (newlist nil)
        (stop nil))
    (while (and ngit--rv-commits (not stop))
      (let ((c (pop ngit--rv-commits)))
        (when (and ngit--rv-max-age (< (ngit--c-date c) ngit--rv-max-age))
          (ngit--set c ngit-uninteresting))
        (ngit--process-parents c t)
        (if (ngit--has c ngit-uninteresting)
            (progn
              (ngit--mark-parents-uninteresting c)
              (setq slop (cond ((null ngit--rv-commits) 0)
                               ((<= date (ngit--c-date (car ngit--rv-commits))) ngit--slop)
                               ((not (ngit--everybody-uninteresting ngit--rv-commits)) ngit--slop)
                               (t (1- slop))))
              (when (= slop 0) (setq stop t)))
          (unless (and ngit--rv-min-age (> (ngit--c-date c) ngit--rv-min-age))
            (setq date (ngit--c-date c))
            (push c newlist)))))
    (setq ngit--rv-commits (nreverse newlist))))

;;;; Topological order (sort_in_topological_order)

(defun ngit--topo-sort (list &optional force-graph-order)
  (let ((q (ngit--pq-new (unless force-graph-order
                           (cond (ngit--rv-author-date-order 'author)
                                 ((eq ngit--rv-topo 'date) t)))))
        (out nil))
    (dolist (c list) (aset c 9 1))
    (dolist (c list)
      (dolist (p (ngit--c-parents c))
        (let ((d (ngit--c-aux p)))
          (when (and d (> d 0)) (aset p 9 (1+ d))))))
    (dolist (c list)
      (when (eql (ngit--c-aux c) 1) (ngit--pq-put q c)))
    (unless (aref q 3) (ngit--pq-reverse q))
    (let ((c (ngit--pq-get q)))
      (while c
        (dolist (p (ngit--c-parents c))
          (let ((d (ngit--c-aux p)))
            (when (and d (> d 0))
              (aset p 9 (1- d))
              (when (= d 2) (ngit--pq-put q p)))))
        (aset c 9 0)
        (push c out)
        (setq c (ngit--pq-get q))))
    (dolist (c list) (aset c 9 nil))
    (nreverse out)))

;;;; Commit selection (get_commit_action, simplify_commit)

(defvar ngit--rv-lines nil "The arguments of -L, for the history of lines.")
(declare-function ngit-log-line-start "ngit-log-line" (repo starts))
(declare-function ngit-log-line-filter "ngit-log-line" (repo commits))
(declare-function ngit-log-line-wanted-p "ngit-log-line" (repo commit))
(declare-function ngit-log-line-show "ngit-log-line" (repo commit))

(defun ngit--want-ancestry () ngit--rv-rewrite-parents)

(defun ngit--commit-action (c)
  "Return `show' or `ignore' for C."
  (cond
   ((ngit--has c ngit-shown) 'ignore)
   ((ngit--has c ngit-uninteresting) 'ignore)
   ;; This comes first: an ignored commit still hands its lines on.
   ((and ngit--rv-lines (not (ngit--want-ancestry))
         (not (ngit-log-line-wanted-p ngit--rv-repo c)))
    'ignore)
   ((and ngit--rv-min-age (> (ngit--c-date c) ngit--rv-min-age)) 'ignore)
   ((let ((n (length (ngit--c-parents c))))
      (or (< n ngit--rv-min-parents)
          (and (>= ngit--rv-max-parents 0) (> n ngit--rv-max-parents))))
    'ignore)
   ((and ngit--rv-grep (not (ngit--grep-match ngit--rv-grep c))) 'ignore)
   ((and ngit--rv-paths ngit--rv-dense (ngit--has c ngit-treesame))
    (if (not (ngit--want-ancestry))
        'ignore
      (let ((n 0))
        (dolist (p (ngit--c-parents c))
          (when (ngit--relevant-p p) (setq n (1+ n))))
        (if (>= n 2) 'show 'ignore))))
   (t 'show)))

(defun ngit--rewrite-one (p)
  "Follow TREESAME commits from parent P; return (RESULT . COMMIT)."
  (let ((result nil) (queue nil))
    (while (not result)
      (unless ngit--rv-limited
        (let ((ngit--rv-commits nil))
          (ngit--process-parents p t)
          (setq queue (append queue ngit--rv-commits))))
      (cond ((ngit--has p ngit-uninteresting) (setq result 'ok))
            ((not (ngit--has p ngit-treesame)) (setq result 'ok))
            ((null (ngit--c-parents p)) (setq result 'noparents))
            (t (let ((next (ngit--one-relevant-parent (ngit--c-parents p))))
                 (if next (setq p next) (setq result 'ok))))))
    ;; merge_queue_into_list: the discovered commits join the pending list.
    (dolist (q (ngit--sort-by-date queue))
      (setq ngit--rv-commits (ngit--merge-into-list q ngit--rv-commits)))
    (cons result p)))

(defun ngit--merge-into-list (c list)
  ;; C was just marked SEEN, so it is not in LIST yet.
  (ngit--insert-by-date c list))

(defun ngit--rewrite-parents (c)
  (let ((out nil))
    (dolist (p (ngit--c-parents c))
      (let ((r (ngit--rewrite-one p)))
        (unless (eq (car r) 'noparents)
          (push (cdr r) out))))
    ;; remove_duplicate_parents
    (let ((seen nil) (uniq nil))
      (dolist (p (nreverse out))
        (unless (memq p seen) (push p seen) (push p uniq)))
      (aset c 2 (nreverse uniq)))))

(defun ngit--simplify-commit (c)
  (let ((action (ngit--commit-action c)))
    (when (and (eq action 'show) ngit--rv-paths ngit--rv-dense (ngit--want-ancestry))
      (ngit--rewrite-parents c))
    action))

;;;; get_revision

(defun ngit--get-revision-1 ()
  (let ((found nil))
    (while (and (not found) ngit--rv-commits)
      (let ((c (pop ngit--rv-commits)))
        (unless (and (not ngit--rv-limited) ngit--rv-max-age
                     (< (ngit--c-date c) ngit--rv-max-age))
          (unless ngit--rv-limited
            (ngit--process-parents c t))
          (when (eq (ngit--simplify-commit c) 'show)
            (setq found c)))))
    found))

(defun ngit--get-revision-internal ()
  (let ((c nil))
    (unless (= ngit--rv-max-count 0)
      (setq c (ngit--get-revision-1))
      (when c
        (while (and c (> ngit--rv-skip 0))
          (setq ngit--rv-skip (1- ngit--rv-skip))
          (setq c (ngit--get-revision-1))))
      (when (> ngit--rv-max-count 0)
        (setq ngit--rv-max-count (1- ngit--rv-max-count))))
    (when c (ngit--set c ngit-shown))
    c))

(defun ngit--no-walk-option (arg pending)
  "The state --no-walk ARG sets when PENDING is selected so far, or nil."
  (let ((mode (cdr (assoc arg '(("--no-walk" . sorted) ("--no-walk=sorted" . sorted)
                                ("--no-walk=unsorted" . unsorted))))))
    (and mode (cons mode pending))))

(defun ngit--no-walk-mode (state pending)
  "The mode of --no-walk STATE once PENDING is complete.
An excluded commit named after the option turns the walk on again
(revision.c:add_pending_object_with_path)."
  (let ((mode (car state)))
    (while (and mode (not (eq pending (cdr state))))
      (when (/= 0 (logand (cdr (car pending)) ngit-uninteresting)) (setq mode nil))
      (setq pending (cdr pending)))
    mode))

(defun ngit-walk-prepare (repo starts)
  "Start a walk in REPO from STARTS, a list of (COMMIT . FLAGS)."
  (setq ngit--rv-repo repo)
  (when ngit--rv-lines (ngit-log-line-start repo starts))
  (let ((list nil))
    (dolist (s starts)
      (let ((c (car s)))
        (ngit--parse c)
        (ngit--set c (cdr s))
        (when (ngit--has c ngit-uninteresting)
          (ngit--mark-parents-uninteresting c)
          (setq ngit--rv-limited t))
        (unless (ngit--has c ngit-seen)
          (ngit--set c ngit-seen)
          (push c list))))
    (setq list (nreverse list)
          ngit--rv-commits (if (eq ngit--rv-no-walk 'unsorted) list
                             (ngit--sort-by-date list))))
  (when (or ngit--rv-topo ngit--rv-ancestry ngit--rv-cherry) (setq ngit--rv-limited t))
  (when (and ngit--rv-limited (not ngit--rv-no-walk))
    (ngit--limit-list)
    (ngit--history-ancestry starts)
    (ngit--history-cherry)
    (ngit--history-left-right)
    (ngit--history-simplify-merges)
    (when ngit--rv-topo
      (setq ngit--rv-commits (ngit--topo-sort ngit--rv-commits))))
  (when (and ngit--rv-lines (ngit--want-ancestry))
    (setq ngit--rv-commits (ngit-log-line-filter repo ngit--rv-commits))))

(defun ngit--boundary-next ()
  "Emit the parents of shown commits after the normal walk is exhausted."
  (unless ngit--rv-boundary-phase
    (setq ngit--rv-boundary-phase t
          ngit--rv-boundary-list (ngit--topo-sort
            (seq-filter (lambda (p) (not (ngit--has p ngit-shown))) ngit--rv-boundary-list) t)))
  (let ((c (pop ngit--rv-boundary-list)))
    (when c (ngit--parse c) (ngit--set c ngit-boundary) (ngit--set c ngit-shown)) c))

(defun ngit-walk-next ()
  "Return the next commit of the walk, or nil."
  (if (not ngit--rv-boundary) (ngit--get-revision-internal)
    (let ((c (and (not ngit--rv-boundary-phase) (ngit--get-revision-internal))))
      (if (null c) (ngit--boundary-next)
        (dolist (p (ngit--c-parents c))
          ;; Without a walk Git has not read the parents when it sorts them.
          (unless ngit--rv-no-walk (ngit--parse p))
          (ngit--set p ngit-child-shown)
          (unless (or (ngit--has p ngit-shown) (memq p ngit--rv-boundary-list))
            (push p ngit--rv-boundary-list))) c))))

;;;; Grep filter (--author, --committer, --grep)

(defvar ngit--grep-icase nil)
(defvar ngit--grep-pcre-cache nil
  "Per-invocation cache of compiled log Perl regular expressions.")

(defvar ngit--grep-checked (make-hash-table :test 'equal)
  "The log patterns known to be right.")

(defun ngit--grep-pcre-pattern (pattern icase &optional origin)
  "Return compiled Perl PATTERN with case-folding mode ICASE."
  (require 'ngit-grep-options)
  (unless ngit--grep-pcre-cache
    (setq ngit--grep-pcre-cache (make-hash-table :test 'equal)))
  (let ((key (cons pattern icase)))
    (or (gethash key ngit--grep-pcre-cache)
        (puthash key (ngit-grep-pcre--compile pattern icase origin) ngit--grep-pcre-cache))))

(defun ngit--grep-compile (opts)
  "OPTS is a plist (:author LIST :committer LIST :grep LIST :all-match B
:invert B :icase B :fixed B)."
  (and (or (plist-get opts :author) (plist-get opts :committer) (plist-get opts :grep))
       opts))

(defun ngit--grep-chars (text)
  (if (multibyte-string-p text) text (decode-coding-string text 'utf-8)))

(defun ngit--grep-safe-re (pat mode icase)
  "Emacs regexp for PAT when its plain translation takes exponential time, or nil.
Only a repeated group can do that.  MODE and ICASE are as for `ngit--grep-re'."
  (when (and (string-match-p (if (eq mode 'extended) ")[*+?{]" "\\\\)\\(?:\\*\\|\\\\[+?{]\\)") pat)
             (not (string-match-p "[^[:ascii:]]" pat)))
    (require 'nl-ere)
    (nl-ere-safe-regexp pat (eq mode 'extended) icase t)))

(defun ngit--grep-re (pat mode &optional icase)
  "Translate grep pattern PAT (MODE `fixed', `extended' or `basic') to an
Emacs regexp.  ICASE is for its character classes."
  (cond
   ((eq mode 'fixed) (regexp-quote pat))
   ((ngit--grep-safe-re pat mode icase))
   (t
    (let ((out nil) (i 0) (n (length pat)) (ere (eq mode 'extended)))
      (while (< i n)
        (let ((ch (aref pat i)))
          (cond
           ((and (= ch ?\\) (< (1+ i) n))
            (let ((nx (aref pat (1+ i))))
              (push (cond ((memq nx '(?\( ?\) ?\{ ?\} ?|)) (if ere (string nx) (string ?\\ nx)))
                          ((memq nx '(?+ ?\?)) (if ere (concat "\\" (string nx)) (string nx)))
                          ((= nx ?s) "[[:space:]]")
                          ((= nx ?S) "[^[:space:]]")
                          (t (string ?\\ nx)))
                    out)
              (setq i (+ i 2))))
           ((memq ch '(?\( ?\) ?\{ ?\} ?|))
            (push (if ere (string ?\\ ch) (string ch)) out)
            (setq i (1+ i)))
           ((memq ch '(?+ ?\?))
            (push (if ere (string ch) (concat "[" (string ch) "]")) out)
            (setq i (1+ i)))
           (t (push (string ch) out) (setq i (1+ i))))))
      (apply #'concat (nreverse out))))))

(defun ngit--grep-hit-p (opts pattern text &optional origin)
  "Whether PATTERN of the log options OPTS matches one line of TEXT.
ORIGIN is for the message about a wrong pattern."
  (let* ((case-fold-search (plist-get opts :icase)) (mode (plist-get opts :mode))
         (text (string-remove-suffix "\n" text)))
    (if (eq mode 'perl)
        (let ((regexp (ngit--grep-pcre-pattern pattern case-fold-search origin)))
          (cl-some (lambda (mask) (/= mask 0))
                   (ngit-grep-pcre--masks
                    (if (multibyte-string-p text) (encode-coding-string text 'utf-8) text)
                    (1+ (cl-count ?\n text)) (list regexp) nil nil)))
      ;; The runtime matches characters, not high bytes.
      (let* ((wide (string-match-p "[^\000-\177]" pattern))
             (text (if wide (ngit--grep-chars text) text))
             (regexp (ngit--grep-re (if wide (ngit--grep-chars pattern) pattern) mode
                                    case-fold-search))
             (size (length text)) (pos 0) (found nil))
        (unless (or (eq mode 'fixed) (gethash (cons pattern mode) ngit--grep-checked))
          (require 'ngit-grep-options)
          (ngit-grep--check-regexp pattern mode case-fold-search (or origin "command line, "))
          (puthash (cons pattern mode) t ngit--grep-checked))
        (while (and (not found) (<= pos size) (string-match regexp text pos))
          (let* ((begin (match-beginning 0)) (newline (string-search "\n" text begin)))
            (if (or (null newline) (<= (match-end 0) newline)) (setq found t)
              ;; It goes on behind the line: does the line match alone?
              (let ((start begin))
                (while (and (> start 0) (/= (aref text (1- start)) ?\n)) (setq start (1- start)))
                (setq found (string-match-p regexp (substring text start newline)) pos (1+ newline))))))
        (and found t)))))

(defun ngit--grep-match (opts c)
  (let* ((authors (plist-get opts :author)) (committers (plist-get opts :committer))
         (greps (plist-get opts :grep))
         (text (ngit--c-message c)) (all (plist-get opts :all-match))
         (header (lambda (patterns ident)
                   (or (null patterns)
                       (let ((ident (ngit--grep-ident ident)))
                         (cl-some (lambda (p) (ngit--grep-hit-p opts p ident "header, ")) patterns)))))
         (body ;; The empty line between the headers and the message counts.
               (lambda (p) (or (ngit--grep-hit-p opts p text) (ngit--grep-hit-p opts p ""))))
         (body-ok (cond ((null greps) t)
                        ((and all (not (plist-get opts :invert))) (cl-every body greps))
                        (t (cl-some body greps)))))
    (when (and greps (plist-get opts :invert)) (setq body-ok (not body-ok)))
    (and (funcall header authors (ngit--c-author c))
         (funcall header committers (ngit--c-committer c))
         body-ok)))

(defun ngit--grep-ident (ident)
  "Search the displayed identity, after optional mailmap rewriting."
  (when ngit--pp-mailmap
    (require 'ngit-mailmap)
    (setq ident (ngit-mailmap-ident ngit--rv-repo ident)))
  (car (ngit--split-ident ident)))

;;;; Dates

(defun ngit--tz-seconds (tz)
  (let ((sign (if (= (aref tz 0) ?-) -1 1)))
    (* sign (+ (* 3600 (string-to-number (substring tz 1 3)))
               (* 60 (string-to-number (substring tz 3 5)))))))

(defun ngit--broken-down (stamp offset)
  "Return [YEAR MONTH DAY HOUR MIN SEC WDAY YDAY] for STAMP shifted by OFFSET."
  (let* ((local (+ stamp offset))
         (days (floor local 86400))
         (secs (- local (* days 86400)))
         (ymd (ngit--civil days)))
    (vector (nth 0 ymd) (nth 1 ymd) (nth 2 ymd)
            (/ secs 3600) (/ (% secs 3600) 60) (% secs 60)
            (mod (+ days 4) 7)
            (- days (ngit--days-from-civil (nth 0 ymd) 1 1)))))

(defconst ngit--full-days ["Sunday" "Monday" "Tuesday" "Wednesday" "Thursday"
                           "Friday" "Saturday"])
(defconst ngit--full-months ["January" "February" "March" "April" "May" "June" "July"
                             "August" "September" "October" "November" "December"])

(defun ngit--pad2 (n) (if (< n 10) (concat "0" (number-to-string n)) (number-to-string n)))

(defun ngit--strftime (fmt tm tz-string)
  "Expand strftime FMT for broken-down time TM (see `ngit--broken-down')."
  (let ((out nil) (i 0) (n (length fmt)))
    (while (< i n)
      (let ((ch (aref fmt i)))
        (if (or (/= ch ?%) (= (1+ i) n))
            (progn (push (string ch) out) (setq i (1+ i)))
          (let ((d (aref fmt (1+ i))))
            (push
             (pcase d
               (?Y (number-to-string (aref tm 0)))
               (?y (ngit--pad2 (% (aref tm 0) 100)))
               (?C (ngit--pad2 (/ (aref tm 0) 100)))
               (?m (ngit--pad2 (aref tm 1)))
               (?d (ngit--pad2 (aref tm 2)))
               (?e (let ((s (number-to-string (aref tm 2)))) (if (< (aref tm 2) 10) (concat " " s) s)))
               (?H (ngit--pad2 (aref tm 3)))
               (?I (ngit--pad2 (let ((h (% (aref tm 3) 12))) (if (= h 0) 12 h))))
               (?M (ngit--pad2 (aref tm 4)))
               (?S (ngit--pad2 (aref tm 5)))
               (?p (if (< (aref tm 3) 12) "AM" "PM"))
               (?a (aref ngit--days (aref tm 6)))
               (?A (aref ngit--full-days (aref tm 6)))
               (?b (aref ngit--months (1- (aref tm 1))))
               (?h (aref ngit--months (1- (aref tm 1))))
               (?B (aref ngit--full-months (1- (aref tm 1))))
               (?u (number-to-string (if (= (aref tm 6) 0) 7 (aref tm 6))))
               (?w (number-to-string (aref tm 6)))
               (?j (let ((s (number-to-string (1+ (aref tm 7)))))
                     (concat (make-string (- 3 (length s)) ?0) s)))
               (?F (concat (number-to-string (aref tm 0)) "-" (ngit--pad2 (aref tm 1))
                           "-" (ngit--pad2 (aref tm 2))))
               (?T (concat (ngit--pad2 (aref tm 3)) ":" (ngit--pad2 (aref tm 4)) ":"
                           (ngit--pad2 (aref tm 5))))
               (?R (concat (ngit--pad2 (aref tm 3)) ":" (ngit--pad2 (aref tm 4))))
               (?D (concat (ngit--pad2 (aref tm 1)) "/" (ngit--pad2 (aref tm 2)) "/"
                           (ngit--pad2 (% (aref tm 0) 100))))
               (?z tz-string)
               (?Z "")
               (?n "\n")
               (?t "\t")
               (?% "%")
               (_ (string ?% d)))
             out)
            (setq i (+ i 2))))))
    (apply #'concat (nreverse out))))

(defun ngit--date-now ()
  "Current seconds, honouring Git's deterministic date test hook."
  (let ((test (getenv "GIT_TEST_DATE_NOW")))
    (if test (string-to-number test) (floor (float-time)))))

(defun ngit--date-unit (n unit)
  (concat (number-to-string n) " " unit (if (= n 1) "" "s")))

(defun ngit--relative-date (stamp)
  "Git's rounded relative date, including the year/month transition."
  (let ((diff (- (ngit--date-now) stamp)))
    (cond
     ((< diff 0) "in the future")
     ((< diff 90) (concat (ngit--date-unit diff "second") " ago"))
     (t
      (setq diff (/ (+ diff 30) 60))
      (cond
       ((< diff 90) (concat (ngit--date-unit diff "minute") " ago"))
       (t
        (setq diff (/ (+ diff 30) 60))
        (cond
         ((< diff 36) (concat (ngit--date-unit diff "hour") " ago"))
         (t
          (setq diff (/ (+ diff 12) 24))
          (concat
           (cond
            ((< diff 14) (ngit--date-unit diff "day"))
            ((< diff 70) (ngit--date-unit (/ (+ diff 3) 7) "week"))
            ((< diff 365) (ngit--date-unit (/ (+ diff 15) 30) "month"))
            ((< diff 1825)
             (let* ((months (/ (+ (* diff 24) 365) 730))
                    (years (/ months 12)) (rest (% months 12)))
               (concat (ngit--date-unit years "year")
                       (if (= rest 0) "" (concat ", " (ngit--date-unit rest "month"))))))
            (t (ngit--date-unit (/ (+ diff 183) 365) "year")))
           " ago")))))))))

(defun ngit--human-date (stamp tz local)
  "Human date using local current time and the commit's original zone."
  (let* ((now (ngit--date-now))
         (now-off (ngit-local-offset now))
         (tm (ngit--broken-down stamp (ngit--tz-seconds tz)))
         (today (ngit--broken-down now now-off))
         (same-year (= (aref tm 0) (aref today 0)))
         (same-month (and same-year (= (aref tm 1) (aref today 1))))
         (same-day (and same-month (= (aref tm 2) (aref today 2))))
         (recent (and same-month (<= (aref tm 2) (aref today 2))
                      (> (+ (aref tm 2) 5) (aref today 2)))))
    (if same-day (ngit--relative-date stamp)
      (concat
       (if same-year (concat (aref ngit--days (aref tm 6)) " ") "")
       (if recent "" (concat (aref ngit--months (1- (aref tm 1))) " "
                                   (number-to-string (aref tm 2))))
       (if same-year (concat (if recent "" " ") (ngit--pad2 (aref tm 3)) ":"
                            (ngit--pad2 (aref tm 4)))
         (concat " " (number-to-string (aref tm 0))))
       (if (and recent (not local) (/= (ngit--tz-seconds tz) now-off))
           (concat " " tz) "")))))

(defun ngit-show-date (stamp tz mode)
  "Format STAMP (with zone string TZ) in date MODE, a cons (TYPE . LOCAL)
with TYPE one of normal, iso, iso-strict, rfc, short, raw, unix or a
strftime format string."
  (let* ((type (car mode))
         (local (cdr mode))
         (tz (if local (ngit--tz-string (ngit-local-offset stamp)) tz))
         (off (ngit--tz-seconds tz)))
    (cond
     ((eq type 'relative) (ngit--relative-date stamp))
     ((eq type 'human) (ngit--human-date stamp tz local))
     ((eq type 'unix) (number-to-string stamp))
     ((eq type 'raw) (concat (number-to-string stamp) " " tz))
     ((eq type 'normal)
      (let ((s (ngit-format-date stamp tz)))
        (if local (substring s 0 -6) s)))
     (t
      (let ((tm (ngit--broken-down stamp off)))
        (cond
         ((eq type 'short)
          (concat (number-to-string (aref tm 0)) "-" (ngit--pad2 (aref tm 1)) "-"
                  (ngit--pad2 (aref tm 2))))
         ((eq type 'iso)
          (concat (number-to-string (aref tm 0)) "-" (ngit--pad2 (aref tm 1)) "-"
                  (ngit--pad2 (aref tm 2)) " " (ngit--pad2 (aref tm 3)) ":"
                  (ngit--pad2 (aref tm 4)) ":" (ngit--pad2 (aref tm 5)) " " tz))
         ((eq type 'iso-strict)
          (concat (number-to-string (aref tm 0)) "-" (ngit--pad2 (aref tm 1)) "-"
                  (ngit--pad2 (aref tm 2)) "T" (ngit--pad2 (aref tm 3)) ":"
                  (ngit--pad2 (aref tm 4)) ":" (ngit--pad2 (aref tm 5))
                  (if (= off 0) "Z" (concat (substring tz 0 3) ":" (substring tz 3 5)))))
         ((eq type 'rfc)
          (concat (aref ngit--days (aref tm 6)) ", " (number-to-string (aref tm 2)) " "
                  (aref ngit--months (1- (aref tm 1))) " " (number-to-string (aref tm 0))
                  " " (ngit--pad2 (aref tm 3)) ":" (ngit--pad2 (aref tm 4)) ":"
                  (ngit--pad2 (aref tm 5)) " " tz))
         ((stringp type) (ngit--strftime type tm (if local tz tz)))
         (t (ngit--die "fatal: unsupported date format"))))))))

(defun ngit-parse-date-mode (spec)
  "Parse a --date= value into a date mode (TYPE . LOCAL)."
  (let ((s (if (string= spec "local") "default-local" spec))
        (type nil) (rest nil))
    (dolist (pair '(("iso8601-strict" . iso-strict) ("iso-strict" . iso-strict)
                    ("iso8601" . iso) ("iso" . iso) ("rfc2822" . rfc) ("rfc" . rfc)
                    ("short" . short) ("default" . normal) ("raw" . raw) ("unix" . unix)
                    ("format" . format) ("relative" . relative) ("human" . human)))
      (when (and (null type) (string-prefix-p (car pair) s))
        (setq type (cdr pair) rest (substring s (length (car pair))))))
    (unless type (ngit--die "fatal: unknown date format %s" spec))
    (let ((local (string-prefix-p "-local" rest)))
      (when local (setq rest (substring rest 6)))
      (if (eq type 'format)
          (progn
            (unless (string-prefix-p ":" rest)
              (ngit--die "fatal: date format missing colon separator: %s" spec))
            (cons (substring rest 1) local))
        (unless (string= rest "") (ngit--die "fatal: unknown date format %s" spec))
        (cons type local)))))

;;;; Decorations

(defvar ngit--decorations nil "Hash: commit hex -> list of (TYPE . REFNAME), git's order.")
(defvar ngit--decorate-full nil)

(defvar ngit--decorate-include nil)
(defvar ngit--decorate-exclude nil)
(declare-function ngit-log-ref-visible-p "ngit-log-diff-options" (ref includes excludes))
(declare-function ngit-log-ref-pattern "ngit-log-diff-options" (pattern))

(defun ngit--load-decorations (repo)
  (let ((table (make-hash-table :test 'equal))
        (add (lambda (table hex item) (puthash hex (cons item (gethash hex table)) table))))
    (dolist (r (ngit-list-refs repo "refs/"))
      (let* ((name (nth 0 r))
             (type (cond ((string-prefix-p "refs/heads/" name) 'local)
                         ((string-prefix-p "refs/tags/" name) 'tag)
                         ((string-prefix-p "refs/remotes/" name) 'remote)
                         ((string= name "refs/stash") 'stash))))
        (when (and type (or (not (or ngit--decorate-include ngit--decorate-exclude))
                            (ngit-log-ref-visible-p name ngit--decorate-include ngit--decorate-exclude)))
          (let* ((hex (nth 1 r))
                 (obj (ngit-ref-read-object repo hex)))
            (when obj
              (funcall add table hex (cons type name))
              (while (eq (car obj) 'tag)
                (setq hex (ngit-header (ngit-parse-commit (cdr obj)) "object"))
                (funcall add table hex (cons 'tag name))
                (setq obj (ngit-read-object repo (ngit-unhex hex)))))))))
    (let ((head (ngit-resolve-ref repo "HEAD")))
      (when (and head (or (not (or ngit--decorate-include ngit--decorate-exclude))
                          (ngit-log-ref-visible-p "HEAD" ngit--decorate-include ngit--decorate-exclude)))
        (funcall add table head (cons 'head "HEAD"))))
    (setq ngit--decorations table)))

(defun ngit--short-refname (name)
  (cond (ngit--decorate-full name)
        ((string-prefix-p "refs/heads/" name) (substring name 11))
        ((string-prefix-p "refs/tags/" name) (substring name 10))
        ((string-prefix-p "refs/remotes/" name) (substring name 13))
        (t name)))

(defun ngit--pretty-color (s slot)
  "Wrap S in color SLOT when automatic pretty coloring is active."
  (if (and ngit--pp-auto-color (not (string= s ""))) (concat (ngit-diff-slot slot) s "\e[m") s))

(defun ngit-format-decorations (repo c prefix suffix)
  "Return C's decorations as git's format_decorations, or \"\"."
  (let ((decos (and ngit--decorations (gethash (ngit--c-hex c) ngit--decorations))))
    (if (null decos)
        ""
      (let* ((head-item (assq 'head decos))
             (target (and head-item
                          (let ((raw (ngit-read-ref repo "HEAD")))
                            (and raw (string-prefix-p "ref: refs/" raw) (substring raw 5)))))
             (current (and target
                           (seq-find (lambda (d) (and (eq (car d) 'local) (string= (cdr d) target)))
                                     decos)))
             (parts nil))
        (dolist (d decos)
          (unless (eq d current)
            (push (concat
                   (if (eq (car d) 'tag) (ngit--pretty-color "tag: " 'decorate-tag) "")
                   (ngit--pretty-color
                    (ngit-refname-text (ngit--short-refname (cdr d)))
                    (pcase (car d) ('head 'decorate-head) ('local 'decorate-branch)
                      ('remote 'decorate-remotebranch) ('tag 'decorate-tag)
                      (_ 'decorate-stash)))
                   (if (and current (eq (car d) 'head))
                       (concat (ngit--pretty-color " -> " 'commit)
                               (ngit--pretty-color (ngit-refname-text (ngit--short-refname (cdr current))) 'decorate-branch)) "")) parts)))
        (concat (ngit--pretty-color prefix 'commit)
                (mapconcat #'identity (nreverse parts) (ngit--pretty-color ", " 'commit))
                (ngit--pretty-color suffix 'commit))))))

;;;; Pretty printing

(defvar ngit--pp-color nil)
(defvar ngit--pp-auto-color nil)
(defvar ngit--pp-mailmap nil)
(defvar ngit--mailmap-cache nil)

(defun ngit--format-color (spec)
  "Return the ANSI SGR for Git's space separated color SPEC."
  (let ((words (split-string spec " +" t)) (codes nil) (background nil))
    (dolist (word words)
      (let ((code (cdr (assoc word '(("normal" . -1) ("black" . 0) ("red" . 1)
                                     ("green" . 2) ("yellow" . 3) ("blue" . 4)
                                     ("magenta" . 5) ("cyan" . 6) ("white" . 7))))))
        (cond
         (code
          (when (>= code 0) (push (number-to-string (+ (if background 40 30) code)) codes))
          (setq background t))
         ((string= word "reset") nil)
         ((assoc word '(("bold" . "1") ("dim" . "2") ("italic" . "3")
                       ("ul" . "4") ("blink" . "5") ("reverse" . "7") ("strike" . "9")))
          (push (cdr (assoc word '(("bold" . "1") ("dim" . "2") ("italic" . "3")
                                   ("ul" . "4") ("blink" . "5") ("reverse" . "7") ("strike" . "9")))) codes))
         ((string-match-p "\\`[0-9]+\\'" word)
          (push (concat (if background "48;5;" "38;5;") word) codes) (setq background t))
         ((string-match-p "\\`#[0-9a-fA-F]\\{6\\}\\'" word)
          (push (format "%s;2;%d;%d;%d" (if background "48" "38")
                        (string-to-number (substring word 1 3) 16)
                        (string-to-number (substring word 3 5) 16)
                        (string-to-number (substring word 5 7) 16)) codes)
          (setq background t))
         (t (ngit--die "error: invalid color value: %s\nfatal: unable to parse --pretty format" spec)))))
    (concat "\e[" (mapconcat #'identity (nreverse codes) ";") "m")))

(defun ngit--format-unhex (s)
  "Expand %xNN in a trailer separator."
  (replace-regexp-in-string "%x\\([0-9a-fA-F][0-9a-fA-F]\\)"
                            (lambda (m) (string (string-to-number (substring m 2) 16))) s t t))

(autoload 'ngit-trailer-callers-format "ngit-trailer-callers")

(defun ngit--format-trailers (c options)
  "Format the final trailer paragraph, with Git's trailer options."
  (let ((keys nil) (only nil) (unfold nil) (keyonly nil) (valueonly nil)
        (separator nil) (kv nil) (valid t))
    (dolist (option (and options (split-string options ",")))
      (let* ((eq (string-search "=" option)) (key (if eq (substring option 0 eq) option))
             (value (if eq (substring option (1+ eq)) "true"))
             (bool (not (member value '("false" "no" "off" "0")))))
        (pcase key
          ("key" (push (downcase (string-remove-suffix ":" value)) keys) (setq only t))
          ("only" (setq only bool)) ("unfold" (setq unfold bool))
          ("keyonly" (setq keyonly bool)) ("valueonly" (setq valueonly bool))
          ("separator" (setq separator (ngit--format-unhex value)))
          ("key_value_separator" (setq kv (ngit--format-unhex value)))
          (_ (setq valid nil)))))
    (when valid
      (ngit-trailer-callers-format ngit--rv-repo (ngit--c-message c)
                                   keys only unfold keyonly valueonly separator kv))))

(defun ngit--format-space-p (ch)
  (and ch (memq ch '(?\s ?\t ?\n ?\r ?\f ?\v))))

(defun ngit--format-on-bytes (function text &rest args)
  "Call FUNCTION with the bytes of TEXT and ARGS; return text of TEXT's kind."
  (if (multibyte-string-p text)
      (decode-coding-string
       (apply function (encode-coding-string text 'utf-8) args) 'utf-8)
    (apply function text args)))

(defun ngit--format-wrap (text width indent1 indent2)
  "Wrap TEXT, which may be characters or bytes, to WIDTH columns."
  (ngit--format-on-bytes #'ngit--format-wrap-bytes text width indent1 indent2))

(defun ngit--format-wrap-bytes (text width indent1 indent2)
  "Port strbuf_add_wrapped_text, including whitespace at joined newlines."
  (let ((out nil) (pos 0) (n (length text)))
    (if (<= width 0)
        (let ((indent indent1))
          (while (< pos n)
            (let ((end (or (string-search "\n" text pos) n)))
              (when (< end n) (setq end (1+ end)))
              (push (concat (make-string (max 0 indent) ?\s) (substring text pos end)) out)
              (setq pos end indent indent2))))
      (let ((bol 0) (space nil) (indent indent1) (w (abs indent1)) (done nil))
        (when (< indent1 0) (setq space 0))
        (while (not done)
          ;; ANSI display sequences do not consume columns.
          (when (and (< pos n) (= (aref text pos) 27)
                     (string-match "\\`\e\\[[0-9;]*m" (substring text pos)))
            (setq pos (+ pos (match-end 0))))
          (let ((ch (and (< pos n) (aref text pos))) (newline nil))
            (if (or (null ch) (ngit--format-space-p ch))
                (if (or (<= w width) (null space))
                    (let ((start (or space bol)))
                      (if (and (null ch) (= pos start)) (setq done t)
                        (when (null space) (push (make-string (max 0 indent) ?\s) out))
                        (push (substring text start pos) out)
                        (if (null ch) (setq done t)
                          (setq space pos)
                          (cond
                           ((= ch ?\t) (setq w (logior w 7)))
                           ((= ch ?\n)
                            (setq space (1+ space))
                            (let ((next (and (< space n) (aref text space))))
                              (cond ((eq next ?\n) (push "\n" out) (setq newline t))
                                    ((not (and next (or (and (>= next ?a) (<= next ?z))
                                                       (and (>= next ?A) (<= next ?Z))
                                                       (and (>= next ?0) (<= next ?9)))))
                                     (setq newline t))
                                    (t (push " " out))))))
                          (unless newline (setq w (1+ w) pos (1+ pos))))))
                  (setq newline t))
              (let* ((end (+ pos (cond ((< ch 128) 1) ((< ch 224) 2) ((< ch 240) 3) (t 4))))
                     (end (min end n)))
                (setq w (+ w (ngit--display-width (substring text pos end))) pos end)))
            (when newline
              (push "\n" out)
              (setq pos (+ space (if (ngit--format-space-p (and (< space n) (aref text space))) 1 0))
                    bol pos space nil w indent2 indent indent2))))))
    (apply #'concat (nreverse out))))

(defun ngit--format-replace-columns (s start width)
  "Replace WIDTH columns at START with dots, retaining UTF-8 and ANSI SGR."
  (let ((out nil) (pos 0) (column 0) (n (length s)) (dots nil))
    (while (< pos n)
      (if (and (= (aref s pos) 27) (string-match "\\`\e\\[[0-9;]*m" (substring s pos)))
          (let ((end (+ pos (match-end 0))))
            (push (substring s pos end) out) (setq pos end))
        (let* ((ch (aref s pos))
               (end (min n (+ pos (cond ((< ch 128) 1) ((< ch 224) 2) ((< ch 240) 3) (t 4)))))
               (part (substring s pos end)) (columns (ngit--display-width part)))
          (if (and (> columns 0) (>= column start) (< column (+ start width)))
              (unless dots (push ".." out) (setq dots t))
            (push part out))
          (setq pos end column (+ column columns)))))
    (apply #'concat (nreverse out))))

(defun ngit--format-pad (s align width trunc)
  "Pad or truncate S to WIDTH display columns."
  (let* ((len (ngit--display-width (replace-regexp-in-string "\e\\[[0-9;]*m" "" s)))
         (extra (- width len)))
    (cond
     ((>= extra 0)
      (let ((left (cond ((string= align ">") extra) ((string= align "><") (/ extra 2)) (t 0))))
        (concat (make-string left ?\s) s (make-string (- extra left) ?\s))))
     ((and trunc (>= width 2))
      (ngit--format-on-bytes
       #'ngit--format-replace-columns
       s (pcase trunc ("ltrunc" 0) ("mtrunc" (/ (- width 2) 2)) (_ (- width 2)))
       (+ (- len width) 2)))
     (t s))))

(defvar ngit--pp-abbrev nil "Abbreviation length for %h etc., or nil for full names.")

(defun ngit--abbrev (hex)
  (if ngit--pp-abbrev (ngit-abbrev ngit--rv-repo hex ngit--pp-abbrev) hex))

(defun ngit--message-lines (msg)
  "Split MSG into lines (without newlines); a final newline adds nothing."
  (let ((lines (split-string msg "\n")))
    (if (and lines (string= (car (last lines)) "")) (butlast lines) lines)))

(defun ngit--rtrim (s)
  (let ((e (length s)))
    (while (and (> e 0) (memq (aref s (1- e)) '(?\s ?\t ?\n ?\r ?\v ?\f))) (setq e (1- e)))
    (if (= e (length s)) s (substring s 0 e))))

(defun ngit--skip-blank (lines)
  (while (and lines (string= (ngit--rtrim (car lines)) "")) (setq lines (cdr lines)))
  lines)

(defun ngit--subject (msg)
  "The subject of MSG: its first paragraph, lines joined with spaces."
  (let ((n (length msg)) (pos 0))
    ;; Fast path: a non-blank first line followed by a blank line or the end.
    (let ((eol (ngit--byte-pos msg ?\n 0)))
      (if (and (> n 0) (not (memq (aref msg 0) '(?\s ?\t ?\n ?\r)))
               (or (null eol) (= (1+ eol) n) (= (aref msg (1+ eol)) ?\n)))
          (ngit--rtrim (if eol (substring msg 0 eol) msg))
        (ignore pos)
        (mapconcat #'identity (car (ngit--subject-and-rest msg)) " ")))))

(defun ngit--subject-and-rest (msg)
  "Return (SUBJECT-LINES . REST-LINES) of commit message MSG."
  (let ((lines (ngit--skip-blank (ngit--message-lines msg)))
        (subject nil))
    (while (and lines (not (string= (ngit--rtrim (car lines)) "")))
      (push (ngit--rtrim (car lines)) subject)
      (setq lines (cdr lines)))
    (cons (nreverse subject) lines)))

(defun ngit--expand-tabs (line)
  "Expand tabs to 8 columns the way git's strbuf_add_tabexpand does."
  (if (not (ngit--byte-pos line ?\t 0))
      line
    (let ((out nil) (col 0) (i 0) (n (length line)) (start 0))
      (while (< i n)
        (when (= (aref line i) ?\t)
          (let ((seg (substring line start i)))
            (setq col (+ col (ngit--display-width seg)))
            (push seg out)
            (push (make-string (- 8 (% col 8)) ?\s) out)
            (setq col 0 start (1+ i))))
        (setq i (1+ i)))
      (push (substring line start) out)
      (apply #'concat (nreverse out)))))

(defun ngit--pp-remainder (lines indent short expand)
  "Lines of the body after the subject, as git's pp_remainder."
  (let ((out nil) (first t) (stop nil))
    (while (and lines (not stop))
      (let ((l (ngit--rtrim (car lines))))
        (setq lines (cdr lines))
        (if (string= l "")
            (cond (first nil)
                  (short (setq stop t))
                  (t (push (concat indent "\n") out)))
          (setq first nil)
          (push (concat indent (if expand (ngit--expand-tabs l) l) "\n") out))))
    (apply #'concat (nreverse out))))

(defun ngit--pp-indent-plain (msg indent)
  "The body `ngit--pp-remainder' makes from MSG for a non-short format, or
nil when MSG needs its per-line path.  Without tabs, carriage returns,
vertical tabs, form feeds or trailing spaces no line is trimmed or
expanded and a blank line is just INDENT, so every line gets INDENT in
one pass over the whole message."
  (let ((n (length msg)) (start 0))
    (unless (or (string-search "\t" msg) (string-search "\r" msg)
                (string-search "\v" msg) (string-search "\f" msg)
                (string-search " \n" msg)
                (and (> n 0) (= (aref msg (1- n)) ?\s)))
      (while (and (< start n) (= (aref msg start) ?\n)) (setq start (1+ start)))
      (if (= start n)
          ""
        (let ((end (if (= (aref msg (1- n)) ?\n) (1- n) n)))
          (concat indent
                  (string-replace "\n" (concat "\n" indent) (substring msg start end))
                  "\n"))))))

(defun ngit--pp-user (what ident fmt date-mode)
  (when ngit--pp-mailmap
    (require 'ngit-mailmap)
    (setq ident (ngit-mailmap-ident ngit--rv-repo ident)))
  (let* ((split (ngit--split-ident ident))
         (out (concat what ": " (if (eq fmt 'fuller) "    " "") (nth 0 split) "\n")))
    (pcase fmt
      ('medium (concat out "Date:   " (ngit-show-date (nth 1 split) (nth 2 split) date-mode) "\n"))
      ('fuller (concat out what "Date: " (ngit-show-date (nth 1 split) (nth 2 split) date-mode) "\n"))
      (_ out))))

(defun ngit--pretty-email (c mboxrd rev-list)
  "Format commit C as Git's email or mboxrd pretty output.
MBOXRD selects pp_remainder's From-line quoting; REV-LIST omits log-tree's
mail envelope, as builtin/rev-list.c calls pretty_print_commit directly."
  (require 'ngit-format-patch)
  ;; log-tree.c:log_write_email_headers owns the envelope.  pretty.c's
  ;; pp_user_info, pp_email_subject and pp_remainder format its payload.
  (let* ((author (ngit--split-ident (ngit--c-author c)))
         (name-email (car author))
         (subject (ngit--subject (ngit--c-message c)))
         (body (ngit--rtrim (ngit--body-text c)))
         (headers (concat
                   (if rev-list ""
                     (concat "From " (ngit--c-hex c) " Mon Sep 17 00:00:00 2001\n"))
                   (ngit-patch--from name-email rev-list)
                   "Date: " (ngit-show-date (nth 1 author) (nth 2 author) '(rfc)) "\n"
                   (if rev-list (concat "Subject: "
                                        (ngit-patch--wrap subject -9 1 78) "\n")
                     (ngit-patch--subject-prefix subject 1 1 nil)))))
    (concat headers
            (if (ngit-patch--non-ascii-p (ngit-patch--bytes (ngit--c-message c)))
                (concat "MIME-Version: 1.0\nContent-Type: text/plain; charset="
                        (ngit-i18n-charset) "\nContent-Transfer-Encoding: 8bit\n")
              "")
            "\n"
            (if (string= body "") ""
              (concat
               (if mboxrd
                   (let ((lines (split-string body "\n" nil)) (out nil)
                         (case-fold-search nil))
                     (dolist (line lines)
                       (setq line (ngit--rtrim line))
                       (when (string-match-p "\\`>*From .+" line)
                         (setq line (concat ">" line)))
                       (push line out))
                     (mapconcat #'identity (nreverse out) "\n"))
                 (mapconcat (lambda (line) (ngit--rtrim line))
                            (split-string body "\n" nil) "\n"))
               "\n")))))

(defun ngit-pretty-builtin (c fmt date-mode &optional rev-list)
  "Message part of a built-in format FMT for commit C, as pretty.c does."
  (when (memq fmt '(email mboxrd))
    (require 'ngit-format-patch))
  (if (memq fmt '(email mboxrd))
      (ngit--pretty-email c (eq fmt 'mboxrd) rev-list)
  (if (eq fmt 'oneline)
      (ngit--subject (ngit--c-message c))
    (let ((head
           (if (eq fmt 'raw)
               (let ((data (ngit--c-data c)))
                 (substring data 0 (- (length data) (length (ngit--c-message c)) 1)))
             (concat
              (if (cdr (ngit--c-parents c))
                  (concat "Merge:"
                          (mapconcat (lambda (p) (concat " " (ngit--abbrev-merge (ngit--c-hex p))))
                                     (ngit--c-parents c) "")
                          "\n")
                "")
              (ngit--pp-user "Author" (ngit--c-author c) fmt date-mode)
              (if (memq fmt '(full fuller))
                  (ngit--pp-user "Commit" (ngit--c-committer c) fmt date-mode)
                ""))))
          (msg (ngit--c-message c)))
      (let ((body (or (and (memq fmt '(medium full fuller))
                           (ngit--pp-indent-plain msg "    "))
                      (ngit--pp-remainder (ngit--skip-blank (ngit--message-lines msg))
                                          "    " (eq fmt 'short)
                                          (memq fmt '(medium full fuller))))))
        (concat (ngit--rtrim (concat head "\n" body)) "\n"))))))

(defvar ngit--merge-abbrev 'default)

(defun ngit--abbrev-merge (hex)
  (cond ((eq ngit--merge-abbrev 'full) hex)
        ((integerp ngit--merge-abbrev)
         (ngit-abbrev ngit--rv-repo hex ngit--merge-abbrev))
        (t (ngit-abbrev ngit--rv-repo hex))))

(defun ngit--person-part (ident part date-mode)
  "Expand %aX / %cX for IDENT; return (STRING . CONSUMED) or nil."
  (when (memq part '(?N ?E ?L))
    (require 'ngit-mailmap)
    (setq ident (ngit-mailmap-ident ngit--rv-repo ident)))
  (let* ((split (ngit--split-ident ident))
         (ne (nth 0 split))
         (lt (ngit--byte-pos ne ?< 0))
         (name (if lt (ngit--rtrim (substring ne 0 lt)) ne))
         (mail (if lt (substring ne (1+ lt) (max (1+ lt) (1- (length ne)))) "")))
    (pcase part
      ((or ?n ?N) name)
      ((or ?e ?E) mail)
      ((or ?l ?L) (let ((at (ngit--byte-pos mail ?@ 0))) (if at (substring mail 0 at) mail)))
      (?r (ngit--relative-date (nth 1 split)))
      (?t (number-to-string (nth 1 split)))
      (?d (ngit-show-date (nth 1 split) (nth 2 split) date-mode))
      (?D (ngit-show-date (nth 1 split) (nth 2 split) '(rfc)))
      (?i (ngit-show-date (nth 1 split) (nth 2 split) '(iso)))
      (?I (ngit-show-date (nth 1 split) (nth 2 split) '(iso-strict)))
      (?s (ngit-show-date (nth 1 split) (nth 2 split) '(short)))
      (_ nil))))

(defun ngit--sanitized-subject (s)
  (let ((out nil) (space 2) (i 0) (n (length s)))
    (while (< i n)
      (let ((ch (aref s i)))
        (if (or (and (>= ch ?a) (<= ch ?z)) (and (>= ch ?A) (<= ch ?Z))
                (and (>= ch ?0) (<= ch ?9)) (= ch ?.) (= ch ?_))
            (progn
              (when (= space 1) (push "-" out))
              (setq space 0)
              (push (string ch) out)
              (when (= ch ?.)
                (while (and (< (1+ i) n) (= (aref s (1+ i)) ?.)) (setq i (1+ i)))))
          (setq space (logior space 1))))
      (setq i (1+ i)))
    (let ((r (apply #'concat (nreverse out))))
      (while (and (> (length r) 0) (memq (aref r (1- (length r))) '(?. ?-)))
        (setq r (substring r 0 -1)))
      r)))

(defun ngit--body-text (c)
  "%b: the message after the subject paragraph and following blank lines."
  (let* ((msg (ngit--c-message c))
         (n (length msg)) (pos 0))
    ;; Skip blank lines, the subject paragraph, then blank lines.
    (let ((phase 0) (done nil))
      (while (and (not done) (< pos n))
        (let* ((eol (or (ngit--byte-pos msg ?\n pos) n))
               (blank (string= (ngit--rtrim (substring msg pos eol)) "")))
          (cond ((and (= phase 0) blank) (setq pos (min n (1+ eol))))
                ((= phase 0) (setq phase 1 pos (min n (1+ eol))))
                ((and (= phase 1) (not blank)) (setq pos (min n (1+ eol))))
                ((= phase 1) (setq phase 2 pos (min n (1+ eol))))
                ((and (= phase 2) blank) (setq pos (min n (1+ eol))))
                (t (setq done t))))))
    (substring msg pos)))

(defvar ngit--reflog-default nil)
(defvar ngit--reflog-entry nil)
(defvar ngit--reflog-date-given nil)
(defvar ngit--reflog-until nil)
(declare-function ngit-reflog--placeholder "ngit-reflog-show" (part date-mode))
(declare-function ngit-reflog--print "ngit-reflog-show" (repo pretty date-mode))
(declare-function ngit-reflog--prepare "ngit-reflog-show" (repo names))
(declare-function ngit-reflog--next "ngit-reflog-show" (repo logs greps))
(declare-function ngit-reflog--refs "ngit-reflog-show" (repo prefix pattern excludes flags &optional heads))
(declare-function ngit-reflog--revision "ngit-reflog-show" (arg pending flags))

(defun ngit--format-one (c fmt i date-mode)
  "Expand the placeholder of user format FMT at I (after %); return
(STRING . CONSUMED) or nil when it is not a placeholder."
  (let* ((n (length fmt))
         (ch (aref fmt i))
         (next (and (< (1+ i) n) (aref fmt (1+ i)))))
    (pcase ch
      (?n '("\n" . 1))
      (?g (when (memq next '(?d ?D ?s ?n ?e ?N ?E))
            (if ngit--reflog-entry (ngit-reflog--placeholder next date-mode)
              '("" . 2))))
      (?x (if (and next (< (+ i 2) n))
              (let ((v (string-to-number (substring fmt (1+ i) (+ i 3)) 16)))
                (cons (string v) 3))
            nil))
      (?H (cons (ngit--pretty-color (ngit--c-hex c) 'commit) 1))
      (?h (cons (ngit--pretty-color (ngit-abbrev ngit--rv-repo (ngit--c-hex c) ngit--pp-abbrev-format) 'commit) 1))
      (?G (when (memq next '(?? ?G ?S ?K ?F ?P ?T))
            (require 'ngit-verify-sign)
            (cons (ngit-sign--format-field ngit--rv-repo (ngit--c-hex c) next) 2)))
      (?T (cons (ngit--c-tree c) 1))
      (?t (cons (ngit-abbrev ngit--rv-repo (ngit--c-tree c) ngit--pp-abbrev-format) 1))
      (?P (cons (mapconcat (lambda (p) (ngit--c-hex p)) (ngit--c-parents c) " ") 1))
      (?p (cons (mapconcat (lambda (p) (ngit-abbrev ngit--rv-repo (ngit--c-hex p) ngit--pp-abbrev-format))
                           (ngit--c-parents c) " ")
                1))
      (?d (cons (ngit-format-decorations ngit--rv-repo c " (" ")") 1))
      (?D (cons (ngit-format-decorations ngit--rv-repo c "" "") 1))
      (?S (let ((source (and ngit--log-sources (gethash c ngit--log-sources))))
            (and source (cons (ngit-refname-text source) 1))))
      (?m (cons (cond ((ngit--has c ngit-boundary) "-")
                      ((ngit--has c ngit-uninteresting) "^")
                      ((ngit--has c ngit-patchsame) "=")
                      ((ngit--has c ngit-symmetric-left) "<")
                      (t ">"))
                1))
      ((or ?a ?c)
       (and next
            (let ((s (ngit--person-part (if (= ch ?a) (ngit--c-author c) (ngit--c-committer c))
                                        next date-mode)))
              (and s (cons s 2)))))
      (?e (cons (or (ngit-header (ngit-parse-commit
                                  (cdr (ngit-read-object ngit--rv-repo (ngit-unhex (ngit--c-hex c)))))
                                 "encoding")
                    "")
                1))
      (?B (cons (ngit--c-message c) 1))
      (?N (cons (if ngit--notes-disabled "%N"
                  (or (ngit--log-notes-text ngit--rv-repo c) "")) 1))
      (?s (cons (ngit--subject (ngit--c-message c)) 1))
      (?f (cons (ngit--sanitized-subject
                 (let* ((m (ngit--c-message c))
                        (lines (ngit--skip-blank (ngit--message-lines m))))
                   (or (car lines) "")))
                1))
      (?b (cons (ngit--body-text c) 1))
      (?\( (when (string-prefix-p "(trailers" (substring fmt i))
              (let ((close (string-search ")" fmt i)))
                (when close
                  (let* ((spec (substring fmt (+ i 9) close))
                         (value (and (or (string= spec "") (string-prefix-p ":" spec))
                                     (ngit--format-trailers c (and (> (length spec) 0) (substring spec 1))))))
                    (and value (cons value (- close i -1))))))))
      (?C (let ((spec nil) (consumed nil) (force nil))
            (cond
             ((and next (= next ?\())
              (let ((close (string-search ")" fmt i)))
                (when close (setq spec (substring fmt (+ i 2) close) consumed (- close i -1)))))
             (t (dolist (name '("reset" "red" "green" "blue"))
                  (when (string-prefix-p name (substring fmt (1+ i)))
                    (setq spec name consumed (1+ (length name)))))))
            (when spec
              (cond ((string-prefix-p "always," spec) (setq force t spec (substring spec 7)))
                    ((string-prefix-p "auto," spec) (setq spec (substring spec 5))))
              (setq ngit--pp-auto-color (and (string= spec "auto") ngit--pp-color))
              (cons (if (or (string= spec "auto") (not (or force ngit--pp-color))) ""
                      (ngit--format-color spec)) consumed))))
      (_ nil))))

(defvar ngit--pp-abbrev-format nil "Abbreviation length for user formats (nil = default).")

(defun ngit-format-user (c fmt date-mode)
  "Expand user format FMT for commit C in the log output encoding.
Git formats in UTF-8 and converts the whole result."
  (let ((to (if ngit--rv-repo (ngit-i18n-target ngit--rv-repo) "UTF-8")))
    (if (ngit-i18n-utf8-p to)
        (ngit--format-user-1 c fmt date-mode)
      (require 'ngit-reencode)
      (ngit-reencode-user ngit--rv-repo c to
                          (lambda (copy) (ngit--format-user-1 copy fmt date-mode))))))

(defun ngit--format-user-1 (c fmt date-mode)
  "Expand a user pretty format, including stateful wrapping and padding."
  (let ((out nil) (finished nil) (i 0) (n (length fmt)) (wrap nil) (pad nil) (ngit--pp-auto-color nil))
    (while (< i n)
      (let ((pct (ngit--byte-pos fmt ?% i)))
        (if (null pct)
            (progn (push (substring fmt i) out) (setq i n))
          (when (> pct i) (push (substring fmt i pct) out))
          (setq i (1+ pct))
          (cond
           ((>= i n) (push "%" out))
           ((= (aref fmt i) ?%) (push "%" out) (setq i (1+ i)))
           ((string-match "\\`w(\\([0-9]*\\)\\(?:,\\([0-9]*\\)\\)?\\(?:,\\([0-9]*\\)\\)?)" (substring fmt i))
            (let* ((spec (substring fmt i))
                   (consumed (match-end 0))
                   (width (match-string 1 spec)) (one (match-string 2 spec)) (two (match-string 3 spec))
                   (text (apply #'concat (nreverse out))))
              (push (if wrap (apply #'ngit--format-wrap text wrap) text) finished)
              (setq out nil wrap (list (if (string= width "") 0 (string-to-number width))
                                       (string-to-number (or one "0")) (string-to-number (or two "0")))
                    i (+ i consumed))))
           ((string-match "\\`\\(<\\|><\\|>\\)(\\([0-9]+\\)\\(?:,\\(trunc\\|ltrunc\\|mtrunc\\)\\)?)" (substring fmt i))
            (let ((spec (substring fmt i)) (consumed (match-end 0)))
              (setq pad (list (match-string 1 spec) (string-to-number (match-string 2 spec)) (match-string 3 spec))
                    i (+ i consumed))))
           (t
            (let* ((magic (and (memq (aref fmt i) '(?+ ?- ?\s)) (< (1+ i) n) (aref fmt i)))
                   (at (if magic (1+ i) i))
                   (r (ngit--format-one c fmt at date-mode)))
              (if (null r)
                  (push "%" out)
                (let ((s (if (memq (aref fmt at) '(?x ?n)) (car r)
                           (ngit-refname-text (car r)))))
                  (when (and ngit--pp-auto-color (= (aref fmt at) ?C)
                             (string-prefix-p "C(auto)" (substring fmt at))
                             (or finished (seq-some (lambda (part) (> (length part) 0)) out)))
                    (setq s "\e[m"))
                  (when (and pad (/= (aref fmt at) ?C))
                    (setq s (apply #'ngit--format-pad s pad) pad nil))
                  (cond
                   ((null magic) (push s out))
                   ((= magic ?-)
                    (if (string= s "")
                        (let ((acc (apply #'concat (nreverse out))))
                          (while (and (> (length acc) 0) (= (aref acc (1- (length acc))) ?\n))
                            (setq acc (substring acc 0 -1)))
                          (setq out (list acc)))
                      (push s out)))
                   ((string= s "") nil)
                   ((= magic ?+) (push (concat "\n" s) out))
                   (t (push (concat " " s) out)))
                  (setq i (+ at (cdr r)))))))))))
    (let ((text (apply #'concat (nreverse out))))
      (push (if wrap (apply #'ngit--format-wrap text wrap) text) finished))
    (apply #'concat (nreverse finished))))

;;;; Merge bases (commit-reach.c)

(defconst ngit--all-paint-flags (logior ngit-parent1 ngit-parent2 ngit-stale ngit-result))

(defun ngit--queue-has-nonstale (q)
  (let ((arr (aref q 0)) (i 0) (n (aref q 1)) (found nil))
    (while (and (< i n) (not found))
      (unless (ngit--has (cdr (aref arr i)) ngit-stale) (setq found t))
      (setq i (1+ i)))
    found))

(defun ngit--paint-down-to-common (one twos)
  "Port of paint_down_to_common; return the common commits, newest first."
  (let ((q (ngit--pq-new t)) (result nil))
    (ngit--set one ngit-parent1)
    (if (null twos)
        (list one)
      (ngit--pq-put q one)
      (dolist (c twos) (ngit--set c ngit-parent2) (ngit--pq-put q c))
      (while (ngit--queue-has-nonstale q)
        (let* ((c (ngit--pq-get q))
               (flags (logand (ngit--c-flags c)
                              (logior ngit-parent1 ngit-parent2 ngit-stale))))
          (when (= flags (logior ngit-parent1 ngit-parent2))
            (unless (ngit--has c ngit-result)
              (ngit--set c ngit-result)
              (setq result (ngit--insert-by-date c result)))
            (setq flags (logior flags ngit-stale)))
          (dolist (p (ngit--c-parents c))
            (unless (= (logand (ngit--c-flags p) flags) flags)
              (ngit--parse p)
              (ngit--set p flags)
              (ngit--pq-put q p)))))
      result)))

(defun ngit--clear-marks (c flags)
  (let ((stack (list c)))
    (while stack
      (let ((x (pop stack)))
        (when (/= 0 (logand (ngit--c-flags x) flags))
          (ngit--clear x flags)
          (dolist (p (ngit--c-parents x)) (push p stack)))))))

(defun ngit--remove-redundant (commits)
  "Port of remove_redundant_no_gen: drop commits reachable from others."
  (let* ((arr (vconcat commits)) (cnt (length arr))
         (redundant (make-vector cnt nil)) (i 0))
    (while (< i cnt)
      (unless (aref redundant i)
        (let ((work nil) (idx nil) (j 0))
          (while (< j cnt)
            (unless (or (= i j) (aref redundant j))
              (push (aref arr j) work) (push j idx))
            (setq j (1+ j)))
          (setq work (nreverse work) idx (nreverse idx))
          (ngit--paint-down-to-common (aref arr i) work)
          (when (ngit--has (aref arr i) ngit-parent2) (aset redundant i t))
          (let ((w work) (k idx))
            (while w
              (when (ngit--has (car w) ngit-parent1) (aset redundant (car k) t))
              (setq w (cdr w) k (cdr k))))
          (ngit--clear-marks (aref arr i) ngit--all-paint-flags)
          (dolist (x work) (ngit--clear-marks x ngit--all-paint-flags))))
      (setq i (1+ i)))
    (let ((out nil) (k 0))
      (while (< k cnt)
        (unless (aref redundant k) (push (aref arr k) out))
        (setq k (1+ k)))
      (nreverse out))))

(defun ngit-merge-bases (repo one twos)
  "Return the merge bases of commit ONE and the list TWOS, newest first."
  (setq ngit--rv-repo repo)
  (ngit--parse one)
  (dolist (c twos) (ngit--parse c))
  (cond
   ((or (null twos) (memq one twos)) (list one))
   ;; A direct parent or a shared sole parent is already the unique best
   ;; base, even when commit timestamps run backwards.  Date queues would
   ;; otherwise visit a large older history before processing the other tip.
   ((and (null (cdr twos)) (memq one (ngit--c-parents (car twos)))) (list one))
   ((and (null (cdr twos)) (memq (car twos) (ngit--c-parents one))) (list (car twos)))
   ((and (null (cdr twos)) (ngit--c-parents one)
         (null (cdr (ngit--c-parents one)))
         (null (cdr (ngit--c-parents (car twos))))
         (eq (car (ngit--c-parents one)) (car (ngit--c-parents (car twos)))))
    (list (ngit--parse (car (ngit--c-parents one)))))
   (t (let* ((list (ngit--paint-down-to-common one twos))
           (result nil))
      (dolist (c list)
        (unless (ngit--has c ngit-stale)
          (setq result (ngit--insert-by-date c result))))
      (ngit--clear-marks one ngit--all-paint-flags)
      (dolist (c twos) (ngit--clear-marks c ngit--all-paint-flags))
      (if (or (null result) (null (cdr result)))
          result
        (let ((out nil))
          (dolist (c (ngit--remove-redundant result))
            (setq out (ngit--insert-by-date c out)))
          out))))))

;;;; Revision arguments

(declare-function ngit-rev--read-failed "ngit-rev-diagnostics" (err))

(defun ngit-rev-try-merge-base (repo name)
  "Resolve NAME as an object, or as a unique merge base."
  (let ((dots (string-search "..." name)))
    (if (null dots)
        (ngit-rev-try repo name)
      (let* ((left (ngit-rev-try repo (if (= dots 0) "HEAD" (substring name 0 dots))))
             (one (and left (ngit-rev-lookup-commit repo left)))
             (right (and one (ngit-rev-try
                              repo (if (= (+ dots 3) (length name))
                                       "HEAD" (substring name (+ dots 3))))))
             (two (and right (ngit-rev-lookup-commit repo right)))
             (bases (and two (ngit-merge-bases repo (ngit-commit one)
                                              (list (ngit-commit two))))))
        (and bases (null (cdr bases)) (aref (car bases) 0))))))

(defvar ngit--rev-reflog-walk nil)

(defun ngit--rev-commit (repo rev &optional accept-other resolved)
  "The commit REV names, nil for an unknown name, or `other' if allowed."
  (let ((hex (if (or resolved (and ngit--log-source-label (ngit-hex-p rev ngit-hash-hex)))
                 rev (ngit-rev-try repo rev))))
    (when hex
      (if (and accept-other ngit--rev-reflog-walk
               (eq (car (ngit-rev-read repo hex)) 'tag))
          'other
       (let ((peeled
             (condition-case err (ngit-peel repo hex 'commit t)
               (error
                (require 'ngit-rev-diagnostics)
                (ngit-rev--read-failed err)
                (ngit--die "fatal: bad object %s" rev)))))
        (if peeled (ngit-commit peeled)
          (and accept-other 'other)))))))

(defun ngit--misspelt-revision (repo rev)
  "What git says about REV, no revision of REPO, if it is a misspelt TREE:PATH."
  (ngit-rev-misspelt-error repo rev))

(defun ngit--bad-revision (rev &optional repo)
  "Die because REV is no revision; with REPO, explain a misspelt TREE:PATH."
  ;; git looks the name up again here, and warns about it again.
  (when repo (ngit-dwim-ref repo rev))
  (let ((failure (and repo (ngit--misspelt-revision repo rev))))
    (when failure (ngit--die "%s" failure)))
  (ngit--die "fatal: ambiguous argument '%s': unknown revision or path not in the working tree.
Use '--' to separate paths from revisions, like this:
'git <command> [<revision>...] -- [<file>...]'" rev))

(defun ngit--verify-revision-name (repo arg)
  "Die if revision ARG, given without \"--\", names a path as well.
handle_revision_arg checks X^! and X^-N after cutting the suffix, and
does not check X^@."
  (let ((mark (string-search "^-" arg)))
    (cond ((string-search ".." arg))
          ((string-suffix-p "^@" arg) (setq arg nil))
          ((string-suffix-p "^!" arg) (setq arg (substring arg 0 -2)))
          ((and mark (> mark 0) (string-match-p "\\`[0-9]*\\'" (substring arg (+ mark 2))))
           (setq arg (substring arg 0 mark))))
    (when arg
      (ngit-verify-non-filename
       repo (if (and (string-prefix-p "^" arg) (not (string-search ".." arg)))
                (substring arg 1) arg)))))

(defun ngit--handle-revision (repo arg flags pending)
  "Add the commits named by ARG with FLAGS to PENDING (reversed); return
the new PENDING, or the symbol `not-a-rev'."
  (let ((dots (string-search ".." arg)))
    (cond
     ((string= arg "..") 'not-a-rev)    ; The parent directory.
     ((and (string-prefix-p "^-" arg) (> (length arg) 2)
           (not (string-match-p "\\`[1-9][0-9]*\\'" (substring arg 2))))
      'not-a-rev)
     ((and (string-prefix-p "^" arg) (not dots))
      ;; "^" also turns the selection of X^!, X^@ and X^-N around.
      (if (string-prefix-p "^" (substring arg 1)) 'not-a-rev
        (ngit--handle-revision repo (substring arg 1)
                               (logxor flags (logior ngit-uninteresting ngit-bottom))
                               pending)))
     ((and dots (not (string-prefix-p "^" arg))
           (string-search ":" arg)
           (not (string-prefix-p "..." (substring arg dots))))
      ;; A two-dot range accepts arbitrary objects and walks its commits.
      (let ((range (ngit-rev-range repo arg)))
        (if range
            (progn
              (dolist (side (reverse (car range)))
                (let ((commit (ngit--rev-commit repo (car side))))
                  (when commit
                    (push (cons commit (if (nth 1 side)
                                           (logxor flags (logior ngit-uninteresting ngit-bottom))
                                         flags))
                          pending))))
              pending)
          (let ((commit (ngit--rev-commit repo arg t)))
            (cond ((null commit) 'not-a-rev)
                  ((eq commit 'other) pending)
                  (t (cons (cons commit flags) pending)))))))
     ((and dots (not (string-prefix-p "^" arg)))
      (let* ((symmetric (and (< (+ dots 2) (length arg)) (= (aref arg (+ dots 2)) ?.)))
             (a-name (substring arg 0 dots))
             (b-name (substring arg (+ dots (if symmetric 3 2))))
             (a-name (if (string= a-name "") "HEAD" a-name))
             (b-name (if (string= b-name "") "HEAD" b-name))
             (a (ngit--rev-commit repo a-name))
             (b (ngit--rev-commit repo b-name))
             (exclude (logxor flags (logior ngit-uninteresting ngit-bottom))))
        (if (not (and a b))
            'not-a-rev
          (if symmetric
              (progn
                (dolist (base (ngit-merge-bases repo a (list b)))
                  (push (cons base exclude) pending))
                (push (cons a (logior flags ngit-symmetric-left)) pending)
                (push (cons b flags) pending))
            (push (cons a exclude) pending)
            (push (cons b flags) pending))
          pending)))
     ((string-suffix-p "^@" arg)
      (let ((c (ngit--rev-commit repo (substring arg 0 -2))))
        (if (null c) 'not-a-rev
          (ngit--parse c)
          (dolist (p (ngit--c-parents c)) (push (cons p flags) pending))
          pending)))
     ((string-suffix-p "^!" arg)
      (let ((c (ngit--rev-commit repo (substring arg 0 -2))))
        (if (null c) 'not-a-rev
          (ngit--parse c)
          (push (cons c flags) pending)
          (dolist (p (ngit--c-parents c))
            (push (cons p (logxor flags (logior ngit-uninteresting ngit-bottom))) pending))
          pending)))
     ((and (not (string-prefix-p "^" arg)) (string-search "^-" arg))
      ;; X^-N (N defaults to 1) is ^X^N X, as revision.c's
      ;; add_parents_only: the Nth parent excluded, X included.  A bad N,
      ;; or X without an Nth parent, leaves "X^-N" as an unknown name.
      (let* ((mark (string-search "^-" arg))
             (digits (substring arg (+ mark 2)))
             (n (cond ((string= digits "") 1)
                      ((string-match-p "\\`[0-9]+\\'" digits) (string-to-number digits))))
             (c (and n (> n 0) (ngit--rev-commit repo (substring arg 0 mark))))
             (parent (and c (progn (ngit--parse c) (nth (1- n) (ngit--c-parents c))))))
        (if (null parent) 'not-a-rev
          (push (cons parent (logxor flags (logior ngit-uninteresting ngit-bottom))) pending)
          (push (cons c flags) pending))))
     (t
      (let ((c (ngit--rev-commit repo arg t)))
        (cond ((null c) 'not-a-rev)
              ((eq c 'other) pending)
              (t (cons (cons c flags) pending))))))))

(defun ngit--ref-glob-match (pattern name)
  "git's refs glob: a pattern without wildcards matches as a prefix."
  (if (ngit--glob-special-p pattern 0)
      (ngit-wildmatch pattern name t)
    (let ((p (if (string-suffix-p "/" pattern) pattern (concat pattern "/"))))
      (string-prefix-p p name))))

(defun ngit--add-refs (repo prefix pattern flags pending &optional sources)
  "Add the refs below PREFIX (matching PATTERN when given) to PENDING."
  (let* ((match (lambda (name)
                  (or (null pattern)
                      (ngit--ref-glob-match
                       (if (string-prefix-p "refs/" pattern) pattern (concat prefix pattern))
                       name))))
         (bad (lambda (name)
                (ngit--die "fatal: bad object %s"
                           (if (equal prefix "refs/") name (substring name (length prefix))))))
         (broken (lambda (name reason)
                   (when (and (not (eq reason 'dangling)) (funcall match name))
                     (funcall bad name)))))
  (dolist (r (ngit-list-refs repo prefix broken))
    (when (funcall match (nth 0 r))
      (let ((obj (or (ngit-ref-read-object repo (nth 1 r)) (funcall bad (nth 0 r)))))
        (let ((hex (nth 1 r)))
          (while (eq (car obj) 'tag)
            (setq hex (ngit-header (ngit-parse-commit (cdr obj)) "object")
                  obj (ngit-read-object repo (ngit-unhex hex))))
          (when (eq (car obj) 'commit)
            (let ((c (ngit-commit hex)))
              (when sources
                (push (cons c (if (equal prefix "refs/") (car r)
                                (substring (car r) (length prefix))))
                      ngit--log-source-names))
              (push (cons c flags) pending))))))))
  pending)

;;;; History graph (graph.c)

(defvar ngit--graph nil "Non-nil while --graph output is active.")
(defvar ngit--g-commit nil)
(defvar ngit--g-num-parents 0)
(defvar ngit--g-width 0)
(defvar ngit--g-expansion-row 0)
(defvar ngit--g-state 'padding)
(defvar ngit--g-prev-state 'padding)
(defvar ngit--g-commit-index 0)
(defvar ngit--g-prev-commit-index 0)
(defvar ngit--g-merge-layout 0)
(defvar ngit--g-edges-added 0)
(defvar ngit--g-prev-edges-added 0)
(defvar ngit--g-num-columns 0)
(defvar ngit--g-num-new-columns 0)
(defvar ngit--g-mapping-size 0)
(defvar ngit--g-columns nil)
(defvar ngit--g-new-columns nil)
(defvar ngit--g-mapping nil)
(defvar ngit--g-old-mapping nil)
(defvar ngit--gl nil "The line being built: (REVERSED-STRINGS . WIDTH).")
(defvar ngit--g-columns-color nil "Color index of each of `ngit--g-columns'.")
(defvar ngit--g-new-columns-color nil "Color index of each of `ngit--g-new-columns'.")
(defvar ngit--g-default-color 11 "graph->default_column_color.")

(defconst ngit--g-colors
  ["\e[31m" "\e[32m" "\e[33m" "\e[34m" "\e[35m" "\e[36m"
   "\e[1;31m" "\e[1;32m" "\e[1;33m" "\e[1;34m" "\e[1;35m" "\e[1;36m"]
  "column_colors_ansi; index 12 (its length) means no color.")

(defun ngit-graph-init ()
  (setq ngit--graph t ngit--g-commit nil ngit--g-num-parents 0 ngit--g-width 0
        ngit--g-expansion-row 0 ngit--g-state 'padding ngit--g-prev-state 'padding
        ngit--g-commit-index 0 ngit--g-prev-commit-index 0 ngit--g-merge-layout 0
        ngit--g-edges-added 0 ngit--g-prev-edges-added 0 ngit--g-num-columns 0
        ngit--g-num-new-columns 0 ngit--g-mapping-size 0
        ngit--g-columns (make-vector 30 nil) ngit--g-new-columns (make-vector 30 nil)
        ngit--g-columns-color (make-vector 30 12) ngit--g-new-columns-color (make-vector 30 12)
        ngit--g-default-color 11
        ngit--g-mapping (make-vector 60 -1) ngit--g-old-mapping (make-vector 60 -1)))

(defun ngit--gl-addch (ch)
  (setcar ngit--gl (cons (string ch) (car ngit--gl)))
  (setcdr ngit--gl (1+ (cdr ngit--gl))))

(defun ngit--gl-addchars (ch n)
  (when (> n 0)
    (setcar ngit--gl (cons (make-string n ch) (car ngit--gl)))
    (setcdr ngit--gl (+ n (cdr ngit--gl)))))

(defun ngit--gl-addstr (s)
  (setcar ngit--gl (cons s (car ngit--gl)))
  (setcdr ngit--gl (+ (length s) (cdr ngit--gl))))

(defun ngit--gl-col (color ch)
  "graph_line_write_column: CH in column color index COLOR."
  (if (< color 12)
      (progn (setcar ngit--gl (cons (concat (aref ngit--g-colors color) (string ch) "\e[m")
                                    (car ngit--gl)))
             (setcdr ngit--gl (1+ (cdr ngit--gl))))
    (ngit--gl-addch ch)))

(defun ngit--g-find-commit-color (c)
  "graph_find_commit_color: C's column color, or the current color."
  (let ((i 0) (found nil))
    (while (and (< i ngit--g-num-columns) (not found))
      (when (eq (aref ngit--g-columns i) c) (setq found (aref ngit--g-columns-color i)))
      (setq i (1+ i)))
    (or found (if ngit--pp-color ngit--g-default-color 12))))

(defun ngit--g-update-state (s)
  (setq ngit--g-prev-state ngit--g-state ngit--g-state s))

(defun ngit--g-ensure-capacity (n)
  (when (< (length ngit--g-columns) n)
    (let ((cap (length ngit--g-columns)))
      (while (< cap n) (setq cap (* 2 cap)))
      (let ((grow (lambda (v size fill)
                    (let ((new (make-vector size fill)) (i 0))
                      (while (< i (length v)) (aset new i (aref v i)) (setq i (1+ i)))
                      new))))
        (setq ngit--g-columns (funcall grow ngit--g-columns cap nil)
              ngit--g-new-columns (funcall grow ngit--g-new-columns cap nil)
              ngit--g-columns-color (funcall grow ngit--g-columns-color cap 12)
              ngit--g-new-columns-color (funcall grow ngit--g-new-columns-color cap 12)
              ngit--g-mapping (funcall grow ngit--g-mapping (* 2 cap) -1)
              ngit--g-old-mapping (funcall grow ngit--g-old-mapping (* 2 cap) -1))))))

(defun ngit--g-interesting-p (c)
  "graph_is_interesting: with --boundary, a parent of a shown commit is."
  (ngit--parse c)
  (or (and ngit--rv-boundary (ngit--has c ngit-child-shown))
      (eq (ngit--commit-action c) 'show)))

(defun ngit--g-next-interesting (rest)
  "The cell after REST (a tail of the parent list) holding an interesting parent."
  (unless ngit--rv-first-parent
    (let ((l (cdr rest)) (found nil))
      (while (and l (not found))
        (if (ngit--g-interesting-p (car l)) (setq found l) (setq l (cdr l))))
      found)))

(defun ngit--g-first-interesting ()
  (let ((parents (ngit--c-parents ngit--g-commit)))
    (cond ((null parents) nil)
          ((ngit--g-interesting-p (car parents)) parents)
          (t (ngit--g-next-interesting parents)))))

(defun ngit--g-find-new-column (c)
  (let ((i 0) (found -1))
    (while (and (< i ngit--g-num-new-columns) (< found 0))
      (when (eq (aref ngit--g-new-columns i) c) (setq found i))
      (setq i (1+ i)))
    found))

(defun ngit--g-insert-into-new-columns (c idx)
  (let ((i (ngit--g-find-new-column c)) (mapping-idx nil))
    (when (< i 0)
      (setq i ngit--g-num-new-columns
            ngit--g-num-new-columns (1+ ngit--g-num-new-columns))
      (aset ngit--g-new-columns i c)
      (aset ngit--g-new-columns-color i (ngit--g-find-commit-color c)))
    (cond
     ((and (> ngit--g-num-parents 1) (> idx -1) (= ngit--g-merge-layout -1))
      (let* ((dist (- idx i))
             (shift (if (> dist 1) (- (* 2 dist) 3) 1)))
        (setq ngit--g-merge-layout (if (> dist 0) 0 1))
        (setq ngit--g-edges-added (+ ngit--g-num-parents ngit--g-merge-layout -2))
        (setq mapping-idx (+ ngit--g-width (* (1- ngit--g-merge-layout) shift)))
        (setq ngit--g-width (+ ngit--g-width (* 2 ngit--g-merge-layout)))))
     ((and (> ngit--g-edges-added 0) (= i (aref ngit--g-mapping (- ngit--g-width 2))))
      (setq mapping-idx (- ngit--g-width 2) ngit--g-edges-added -1))
     (t (setq mapping-idx ngit--g-width ngit--g-width (+ ngit--g-width 2))))
    (aset ngit--g-mapping mapping-idx i)))

(defun ngit--g-update-columns ()
  (let ((tmp ngit--g-columns))
    (setq ngit--g-columns ngit--g-new-columns ngit--g-new-columns tmp))
  (let ((tmp ngit--g-columns-color))
    (setq ngit--g-columns-color ngit--g-new-columns-color ngit--g-new-columns-color tmp))
  (setq ngit--g-num-columns ngit--g-num-new-columns ngit--g-num-new-columns 0)
  (let ((max-new (+ ngit--g-num-columns ngit--g-num-parents)))
    (ngit--g-ensure-capacity max-new)
    (setq ngit--g-mapping-size (* 2 max-new)))
  (dotimes (i ngit--g-mapping-size) (aset ngit--g-mapping i -1))
  (setq ngit--g-width 0
        ngit--g-prev-edges-added ngit--g-edges-added
        ngit--g-edges-added 0)
  (let ((seen-this nil) (in-columns t) (i 0) (stop nil))
    (while (and (not stop) (<= i ngit--g-num-columns))
      (let ((col-commit nil))
        (if (= i ngit--g-num-columns)
            (if seen-this
                (setq stop t)
              (setq in-columns nil col-commit ngit--g-commit))
          (setq col-commit (aref ngit--g-columns i)))
        (unless stop
          (if (eq col-commit ngit--g-commit)
              (progn
                (setq seen-this t ngit--g-commit-index i ngit--g-merge-layout -1)
                (let ((parent (ngit--g-first-interesting)))
                  (while parent
                    ;; A merge, or the start of a new childless column,
                    ;; takes the next color.
                    (when (or (> ngit--g-num-parents 1) (not in-columns))
                      (setq ngit--g-default-color (% (1+ ngit--g-default-color) 12)))
                    (ngit--g-insert-into-new-columns (car parent) i)
                    (setq parent (ngit--g-next-interesting parent))))
                (when (= ngit--g-num-parents 0)
                  (setq ngit--g-width (+ ngit--g-width 2))))
            (ngit--g-insert-into-new-columns col-commit -1))))
      (setq i (1+ i)))
    )
  (while (and (> ngit--g-mapping-size 1)
              (< (aref ngit--g-mapping (1- ngit--g-mapping-size)) 0))
    (setq ngit--g-mapping-size (1- ngit--g-mapping-size))))

(defun ngit--g-num-dashed-parents () (+ ngit--g-num-parents ngit--g-merge-layout -3))

(defun ngit--g-needs-pre-commit-line ()
  (and (>= ngit--g-num-parents 3)
       (< ngit--g-commit-index (1- ngit--g-num-columns))
       (< ngit--g-expansion-row (* 2 (ngit--g-num-dashed-parents)))))

(defun ngit-graph-update (c)
  (setq ngit--g-commit c ngit--g-num-parents 0)
  (let ((parent (ngit--g-first-interesting)))
    (while parent
      (setq ngit--g-num-parents (1+ ngit--g-num-parents))
      (setq parent (ngit--g-next-interesting parent))))
  (setq ngit--g-prev-commit-index ngit--g-commit-index)
  (ngit--g-update-columns)
  (setq ngit--g-expansion-row 0)
  (setq ngit--g-state (cond ((not (eq ngit--g-state 'padding)) 'skip)
                            ((ngit--g-needs-pre-commit-line) 'pre-commit)
                            (t 'commit))))

(defun ngit--g-mapping-correct-p ()
  (let ((ok t) (i 0))
    (while (and ok (< i ngit--g-mapping-size))
      (let ((target (aref ngit--g-mapping i)))
        (unless (or (< target 0) (= target (/ i 2))) (setq ok nil)))
      (setq i (1+ i)))
    ok))

(defun ngit--g-pad-horizontally ()
  (when (< (cdr ngit--gl) ngit--g-width)
    (ngit--gl-addchars ?\s (- ngit--g-width (cdr ngit--gl)))))

(defun ngit--g-output-padding-line ()
  (dotimes (i ngit--g-num-new-columns)
    (ngit--gl-col (aref ngit--g-new-columns-color i) ?|)
    (ngit--gl-addch ?\s)))

(defun ngit--g-output-skip-line ()
  (ngit--gl-addstr "...")
  (ngit--g-update-state (if (ngit--g-needs-pre-commit-line) 'pre-commit 'commit)))

(defun ngit--g-output-pre-commit-line ()
  (let ((seen-this nil))
    (dotimes (i ngit--g-num-columns)
      (let ((col (aref ngit--g-columns i)) (color (aref ngit--g-columns-color i)))
        (cond
         ((eq col ngit--g-commit)
          (setq seen-this t)
          (ngit--gl-col color ?|)
          (ngit--gl-addchars ?\s ngit--g-expansion-row))
         ((and seen-this (= ngit--g-expansion-row 0))
          (ngit--gl-col color (if (and (eq ngit--g-prev-state 'post-merge)
                                       (< ngit--g-prev-commit-index i))
                                  ?\\ ?|)))
         ((and seen-this (> ngit--g-expansion-row 0)) (ngit--gl-col color ?\\))
         (t (ngit--gl-col color ?|)))
        (ngit--gl-addch ?\s))))
  (setq ngit--g-expansion-row (1+ ngit--g-expansion-row))
  (unless (ngit--g-needs-pre-commit-line) (ngit--g-update-state 'commit)))

(defun ngit--g-output-commit-char ()
  (ngit--gl-addstr (ngit--revision-mark ngit--g-commit t)))

(defun ngit--g-draw-octopus-merge ()
  (let ((dashed (ngit--g-num-dashed-parents)))
    (dotimes (i dashed)
      (let ((color (aref ngit--g-new-columns-color
                         (aref ngit--g-mapping (* 2 (+ ngit--g-commit-index i 2))))))
        (ngit--gl-col color ?-)
        (ngit--gl-col color (if (= i (1- dashed)) ?. ?-))))))

(defun ngit--g-output-commit-line ()
  (let ((seen-this nil) (i 0) (stop nil))
    (while (and (not stop) (<= i ngit--g-num-columns))
      (let ((col-commit nil))
        (if (= i ngit--g-num-columns)
            (if seen-this (setq stop t) (setq col-commit ngit--g-commit))
          (setq col-commit (aref ngit--g-columns i)))
        (unless stop
          (cond
           ((eq col-commit ngit--g-commit)
            (setq seen-this t)
            (ngit--g-output-commit-char)
            (when (> ngit--g-num-parents 2) (ngit--g-draw-octopus-merge)))
           ((and seen-this (> ngit--g-edges-added 1))
            (ngit--gl-col (aref ngit--g-columns-color i) ?\\))
           ((and seen-this (= ngit--g-edges-added 1))
            (ngit--gl-col (aref ngit--g-columns-color i)
                          (if (and (eq ngit--g-prev-state 'post-merge)
                                   (> ngit--g-prev-edges-added 0)
                                   (< ngit--g-prev-commit-index i))
                              ?\\ ?|)))
           ((and (eq ngit--g-prev-state 'collapsing)
                 (= (aref ngit--g-old-mapping (1+ (* 2 i))) i)
                 (< (aref ngit--g-mapping (* 2 i)) i))
            (ngit--gl-col (aref ngit--g-columns-color i) ?/))
           (t (ngit--gl-col (aref ngit--g-columns-color i) ?|)))
          (ngit--gl-addch ?\s)))
      (setq i (1+ i))))
  (ngit--g-update-state (cond ((> ngit--g-num-parents 1) 'post-merge)
                              ((ngit--g-mapping-correct-p) 'padding)
                              (t 'collapsing))))

(defconst ngit--g-merge-chars [?/ ?| ?\\])

(defun ngit--g-output-post-merge-line ()
  (let* ((seen-this nil) (first-parent (ngit--g-first-interesting))
         (parent-col nil) (i 0) (stop nil))
    (while (and (not stop) (<= i ngit--g-num-columns))
      (let ((col-commit nil))
        (if (= i ngit--g-num-columns)
            (if seen-this (setq stop t) (setq col-commit ngit--g-commit))
          (setq col-commit (aref ngit--g-columns i)))
        (unless stop
          (cond
           ((eq col-commit ngit--g-commit)
            (let ((parents first-parent) (idx ngit--g-merge-layout))
              (setq seen-this t)
              (dotimes (j ngit--g-num-parents)
                (ngit--gl-col (aref ngit--g-new-columns-color (ngit--g-find-new-column (car parents)))
                              (aref ngit--g-merge-chars idx))
                (if (= idx 2)
                    (when (or (> ngit--g-edges-added 0) (< j (1- ngit--g-num-parents)))
                      (ngit--gl-addch ?\s))
                  (setq idx (1+ idx)))
                (setq parents (ngit--g-next-interesting parents)))
              (when (= ngit--g-edges-added 0) (ngit--gl-addch ?\s))))
           (seen-this
            (ngit--gl-col (aref ngit--g-columns-color i) (if (> ngit--g-edges-added 0) ?\\ ?|))
            (ngit--gl-addch ?\s))
           (t
            (ngit--gl-col (aref ngit--g-columns-color i) ?|)
            (when (or (/= ngit--g-merge-layout 0) (/= i (1- ngit--g-commit-index)))
              (if parent-col (ngit--gl-col parent-col ?_) (ngit--gl-addch ?\s)))))
          (when (eq col-commit (car first-parent))
            (setq parent-col (if (< i ngit--g-num-columns) (aref ngit--g-columns-color i) 12)))))
      (setq i (1+ i))))
  (ngit--g-update-state (if (ngit--g-mapping-correct-p) 'padding 'collapsing)))

(defun ngit--g-output-collapsing-line ()
  (let ((used-horizontal nil) (horizontal-edge -1) (horizontal-edge-target -1))
    (let ((tmp ngit--g-mapping))
      (setq ngit--g-mapping ngit--g-old-mapping ngit--g-old-mapping tmp))
    (dotimes (i ngit--g-mapping-size) (aset ngit--g-mapping i -1))
    (dotimes (i ngit--g-mapping-size)
      (let ((target (aref ngit--g-old-mapping i)))
        (when (>= target 0)
          (cond
           ((= (* 2 target) i) (aset ngit--g-mapping i target))
           ((< (aref ngit--g-mapping (1- i)) 0)
            (aset ngit--g-mapping (1- i) target)
            (when (= horizontal-edge -1)
              (setq horizontal-edge i horizontal-edge-target target)
              (let ((j (+ (* 2 target) 3)))
                (while (< j (- i 2)) (aset ngit--g-mapping j target) (setq j (+ j 2))))))
           ((= (aref ngit--g-mapping (1- i)) target) nil)
           (t
            (aset ngit--g-mapping (- i 2) target)
            (when (= horizontal-edge -1)
              (setq horizontal-edge-target target horizontal-edge (1- i))
              (let ((j (+ (* 2 target) 3)))
                (while (< j (- i 2)) (aset ngit--g-mapping j target) (setq j (+ j 2))))))))))
    (dotimes (i ngit--g-mapping-size)
      (aset ngit--g-old-mapping i (aref ngit--g-mapping i)))
    (when (< (aref ngit--g-mapping (1- ngit--g-mapping-size)) 0)
      (setq ngit--g-mapping-size (1- ngit--g-mapping-size)))
    (dotimes (i ngit--g-mapping-size)
      (let ((target (aref ngit--g-mapping i)))
        (cond
         ((< target 0) (ngit--gl-addch ?\s))
         ((= (* 2 target) i) (ngit--gl-col (aref ngit--g-new-columns-color target) ?|))
         ((and (= target horizontal-edge-target) (/= i (1- horizontal-edge)))
          (unless (= i (+ (* 2 target) 3)) (aset ngit--g-mapping i -1))
          (setq used-horizontal t)
          (ngit--gl-col (aref ngit--g-new-columns-color target) ?_))
         (t
          (when (and used-horizontal (< i horizontal-edge)) (aset ngit--g-mapping i -1))
          (ngit--gl-col (aref ngit--g-new-columns-color target) ?/)))))
    (when (ngit--g-mapping-correct-p) (ngit--g-update-state 'padding))))

(defun ngit--g-next-line ()
  "Build the next graph line; return (STRING . SHOWN-COMMIT-LINE)."
  (let ((ngit--gl (cons nil 0)) (shown nil))
    (pcase ngit--g-state
      ('padding (ngit--g-output-padding-line))
      ('skip (ngit--g-output-skip-line))
      ('pre-commit (ngit--g-output-pre-commit-line))
      ('commit (ngit--g-output-commit-line) (setq shown t))
      ('post-merge (ngit--g-output-post-merge-line))
      ('collapsing (ngit--g-output-collapsing-line)))
    (ngit--g-pad-horizontally)
    (cons (apply #'concat (nreverse (car ngit--gl))) shown)))

(defun ngit--g-padding-line ()
  (if (not (eq ngit--g-state 'commit))
      (car (ngit--g-next-line))
    (let ((ngit--gl (cons nil 0)))
      (dotimes (i ngit--g-num-columns)
        (ngit--gl-col (aref ngit--g-columns-color i) ?|)
        (if (and (eq (aref ngit--g-columns i) ngit--g-commit) (> ngit--g-num-parents 2))
            (ngit--gl-addchars ?\s (* 2 (- ngit--g-num-parents 2)))
          (ngit--gl-addch ?\s)))
      (ngit--g-pad-horizontally)
      (setq ngit--g-prev-state 'padding)
      (apply #'concat (nreverse (car ngit--gl))))))

(defun ngit--g-finished-p () (eq ngit--g-state 'padding))

(defun ngit-graph-show-commit ()
  (when ngit--graph
    (let ((shown nil))
      (when (ngit--g-finished-p)
        (ngit-graph-show-padding)
        (setq shown t))
      (while (and (not shown) (not (ngit--g-finished-p)))
        (let ((r (ngit--g-next-line)))
          (setq shown (cdr r))
          (ngit--emit (car r))
          (unless shown (ngit--emit "\n")))))))

(defun ngit-graph-show-oneline ()
  (when ngit--graph (ngit--emit (car (ngit--g-next-line)))))

(defun ngit-graph-show-padding ()
  (when ngit--graph (ngit--emit (ngit--g-padding-line))))

(defun ngit-graph-show-remainder ()
  (when (and ngit--graph (not (ngit--g-finished-p)))
    (let ((done nil))
      (while (not done)
        (ngit--emit (car (ngit--g-next-line)))
        (if (ngit--g-finished-p) (setq done t) (ngit--emit "\n"))))
    t))

(defun ngit-graph-show-commit-msg (msg)
  "graph_show_commit_msg: MSG with the graph before each continuation line."
  (let ((pos 0) (n (length msg)))
    (while (< pos n)
      (let* ((nl (ngit--byte-pos msg ?\n pos))
             (end (if nl (1+ nl) n)))
        (ngit--emit (substring msg pos end))
        (when (and nl (< end n)) (ngit-graph-show-oneline))
        (setq pos end))))
  (when (and ngit--graph (not (ngit--g-finished-p)))
    (let ((terminated (and (> (length msg) 0) (= (aref msg (1- (length msg))) ?\n))))
      (unless terminated (ngit--emit "\n"))
      (ngit-graph-show-remainder)
      (when terminated (ngit--emit "\n")))))

(defun ngit--graph-prefix-lines (text)
  "Emit TEXT (diff output) with the graph padding before each line."
  (let ((pos 0) (n (length text)))
    (while (< pos n)
      (let* ((nl (ngit--byte-pos text ?\n pos))
             (end (if nl (1+ nl) n)))
        (ngit-graph-show-padding)
        (ngit--emit (substring text pos end))
        (setq pos end)))))

(defun ngit--graph-prefix-plain (text)
  "Emit ordinary TEXT with graph padding at line and NUL boundaries."
  (when ngit--pp-color (setq text (ngit--color-log-diff text)))
  (let ((pos 0) nul)
    (while (setq nul (string-search "\0" text pos))
      (ngit--graph-prefix-lines (substring text pos nul))
      (ngit--emit "\0")
      (setq pos (1+ nul)))
    (ngit--graph-prefix-lines (substring text pos))))

(defun ngit--graph-prefix-parts (parts)
  "Emit tagged machine PARTS and ordinary text with graph padding.
NUL path fields remain grouped in their record."
  (let ((plain nil))
    (dolist (part parts)
      (if (and (consp part) (eq (car part) 'ngit-diff-machine-record))
          (progn
            (when plain
              (ngit--graph-prefix-plain (apply #'concat (nreverse plain)))
              (setq plain nil))
            (if (cadr part)
                (let ((ngit--out nil)) (ngit-graph-show-padding))
              (ngit-graph-show-padding))
            (ngit--emit (caddr part)))
        (push part plain)))
    (when plain (ngit--graph-prefix-plain (apply #'concat (nreverse plain))))))

;;;; Diff output for log (log-tree.c, diff.c diff_flush)

(defvar ngit--ld-formats nil "Diff output formats requested for log.")
(defvar ngit--ld-context 3)
(defvar ngit--ld-renames t)
(defvar ngit--ld-minimum nil
  "Similarity score threshold for log diff rename detection, or nil for Git's default.")
(defvar ngit--ld-copies nil
  "Copy detection mode for log diffs: nil, 1 for -C, 2 for -CC.")
(defvar ngit--ld-copies-harder nil
  "Whether unchanged files are eligible copy sources in log diffs.")
(defvar ngit--ld-break-scores nil
  "Rewrite split and merge thresholds for log diffs, or nil when disabled.")
(defvar ngit--ld-full-diff nil)
(defvar ngit--ld-show-root t)
(defvar ngit--ld-selection-only nil
  "Non-nil when a diff option selects commits without requesting diff output.")
(defvar ngit--ld-selection-count nil
  "Remaining commit matches requested by log's pickaxe or diff-filter.")
(defvar ngit--log-show-state nil
  "Show's shared [SHOWN-ONE NO-WALK] state, or nil for log.")

(defun ngit--log-copy-score (value)
  "Parse copy similarity VALUE with diffcore's copy-specific error text."
  (ngit--parse-rename-score value "error: invalid argument to find-copies"))

(defvar ngit--ld-reverse nil "Whether -R swaps the two sides of log's diffs.")

(defun ngit--log-diffcore (repo old-tree changes)
  "Run the requested rename, copy and rewrite detection on log's CHANGES."
  (cond
   ((or ngit--ld-copies ngit--ld-break-scores)
    (let ((copy-sources (and ngit--ld-copies-harder
                             (ngit--copy-harder-sources repo old-tree changes))))
      (when (and copy-sources (or ngit--rv-follow ngit--rv-paths) (not ngit--ld-full-diff))
        (setq copy-sources
              (seq-filter (lambda (source)
                            (let ((path (aref (aref source 1) 0)))
                              (if ngit--rv-follow (ngit--follow-path-p path)
                                (eq (ngit--log-path-class path nil nil) 'full))))
                          copy-sources)))
      (ngit--diffcore-apply-options repo changes ngit--ld-renames
                                    ngit--ld-minimum ngit--ld-copies
                                    copy-sources ngit--ld-break-scores)))
   (ngit--ld-renames
    (require 'ngit-rename)
    (ngit-diffcore-rename repo changes nil ngit--ld-minimum))
   (t changes)))

(defun ngit--log-first-parent-diff-p ()
  "Non-nil when --first-parent also limits merge diffs to the first parent.
Only log does that (diff_merges_default_to_first_parent); whatchanged
keeps the merge diff mode it was given."
  (and ngit--rv-first-parent (not ngit--whatchanged)))

(defun ngit--log-changes (repo c)
  "The changes log shows for commit C, or nil when it shows no diff."
  (progn
   (let* ((parents (ngit--c-parents c))
         (base (cond (ngit--ld-parent ngit--ld-parent) ((null parents) (if ngit--ld-show-root 'root 'none))
                     ((and (cdr parents) (eq ngit--ld-merge 'remerge))
                      (if (cddr parents) 'none 'remerge))
                     ((and (cdr parents) (not (ngit--log-first-parent-diff-p))) 'none)
                     (t (car parents)))))
    (unless (eq base 'none)
      (unless (memq base '(root remerge)) (ngit--parse base))
      (if (and ngit--rv-follow (not (eq base 'remerge))) (ngit--follow-changes repo c base)
      (let* ((old-tree (cond ((eq base 'remerge) (ngit-log-remerge-tree repo parents))
                             ((not (eq base 'root)) (ngit--tree-bin base))))
             (changes (ngit-submodule-filter
                       repo (ngit-diff-trees repo old-tree (ngit--tree-bin c)) 'config)))
        (when (eq base 'remerge)
          (setq changes (ngit-log-remerge-with-messages repo old-tree changes)))
        (when (and ngit--rv-paths (not ngit--ld-full-diff))
          (setq changes (seq-filter (lambda (ch) (eq (ngit--log-path-class (aref ch 0) nil
                                                                  (or (= (aref ch 2) #o160000)
                                                                      (= (aref ch 4) #o160000))) 'full))
                                    changes)))
        ;; diff_change swaps the sides before diffcore sees them.
        (when ngit--ld-reverse
          (setq changes (mapcar (lambda (ch) (ngit-diff--reverse-change repo ch)) changes)))
        (setq changes (ngit--log-diffcore repo old-tree changes))
        (when ngit--log-diff-options-active
          (setq changes (ngit-log-diff-options--prepare-changes repo changes)))
        changes))))))

(defun ngit--stat-one (repo c &optional context)
  "The diffstat of change C: (ADDED DELETED BINARY), or nil to omit it."
  (let* ((path (aref c 0)) (old-path (or (aref c 8) path))
         (old-bin (aref c 3)) (new-bin (aref c 5))
         (may-differ (not (and old-bin new-bin (equal old-bin new-bin))))
         (old (ngit--diff-blob repo (aref c 2) old-bin))
         (new (ngit--diff-blob repo (aref c 4) new-bin))
         (binary (or (and old-bin (/= (aref c 2) ngit-mode-gitlink)
                          (ngit--binary-p repo old-path old))
                     (and new-bin (/= (aref c 4) ngit-mode-gitlink)
                          (ngit--binary-p repo path new)))))
    (cond
     (binary
      (list (if may-differ (length new) 0) (if may-differ (length old) 0) t))
     (may-differ
      (let ((r (ngit--count-changed-lines old new context)))
        (unless (and (= (aref c 1) ?M) (= (car r) 0) (= (cdr r) 0)
                     (= (aref c 2) (aref c 4)))
          (list (car r) (cdr r) nil))))
     (t (list 0 0 nil)))))

(defun ngit--stat-entries (repo changes)
  "diffstat entries [CHANGE ADDED DELETED BINARY] as compute_diffstat.
Large runs are counted in workers (`ngit-diff--parallel-texts'), which
return each result as \"ADDED DELETED BINARY\" or \"-\"."
  (let* ((texts (and (cdr changes)
                     (ngit-diff--parallel-texts
                      (lambda (c)
                        (let ((r (ngit--stat-one repo c ngit--ld-context)))
                          (ngit--emit (if r (format "%d %d %s" (nth 0 r) (nth 1 r)
                                                    (if (nth 2 r) "1" "0"))
                                        "-"))))
                      changes
                      (lambda () (ngit--prewarm-diff-attrs repo changes))
                      ;; Files whose new side is already split (the old side
                      ;; of the previous commit in a log) stay here, so their
                      ;; old side is cached for the next commit too.
                      (let ((k 0) (own nil))
                        (dolist (c changes)
                          (when (ngit--diff-blob-split-p (aref c 5)) (push k own))
                          (setq k (1+ k)))
                        own))))
         (i 0) (out nil))
    (dolist (c changes)
      (let ((r (if texts
                   (let ((text (aref texts i)))
                     (unless (string= text "-")
                       (let ((f (split-string text " ")))
                         (list (string-to-number (nth 0 f)) (string-to-number (nth 1 f))
                               (string= (nth 2 f) "1")))))
                 (ngit--stat-one repo c ngit--ld-context))))
        (when r (push (vector c (nth 0 r) (nth 1 r) (nth 2 r)) out)))
      (setq i (1+ i)))
    (nreverse out)))

(defun ngit--emit-stat (entries)
  "git's show_stats for ENTRIES."
  (when entries
    (let ((max-change 0) (max-len 0) (bin-width 0) (number-width 0)
          (names (make-hash-table :test 'eq)))
      (dolist (e entries)
        (let ((name (ngit--stat-print-name (aref e 0))))
          (puthash e name names)
          (setq max-len (max max-len (ngit--display-width name)))
          (if (aref e 3)
              (setq bin-width (max bin-width (+ 14 (ngit--decimal-width (aref e 1))
                                                (ngit--decimal-width (aref e 2))))
                    number-width 3)
            (setq max-change (max max-change (+ (aref e 1) (aref e 2)))))))
      (let* ((width (ngit--stat-width))
             (number-width (max number-width (ngit--decimal-width max-change)))
             (width (max width (+ 16 6 number-width)))
             (graph-width (if (> (+ max-change 4) bin-width) max-change (- bin-width 4)))
             (name-width max-len))
        (when (> (+ name-width number-width 6 graph-width) width)
          (when (> graph-width (- (/ (* width 3) 8) number-width 6))
            (setq graph-width (max 6 (- (/ (* width 3) 8) number-width 6))))
          (if (> name-width (- width number-width 6 graph-width))
              (setq name-width (- width number-width 6 graph-width))
            (setq graph-width (- width number-width 6 name-width))))
        (let ((adds 0) (dels 0))
          (dolist (e entries)
            (let* ((name (gethash e names))
                   (len name-width)
                   (prefix "")
                   (added (aref e 1)) (deleted (aref e 2))
                   (name-len (ngit--display-width name)))
              (when (< name-width name-len)
                (setq prefix "..." len (- len 3))
                ;; As show_stats: skip NAME-LEN - LEN bytes, then cut at a slash.
                (setq name (substring name (min (length name) (max 0 (- name-len len)))))
                (let ((slash (ngit--byte-pos name ?/ 0)))
                  (when slash (setq name (substring name slash)))))
              (let ((padding (make-string (max 0 (- len (ngit--display-width name))) ?\s)))
                (if (aref e 3)
                    (ngit--emit " " prefix name padding " | "
                                (format (format "%%%ds" number-width) "Bin")
                                (if (and (= added 0) (= deleted 0))
                                    "\n"
                                  (format " %d -> %d bytes\n" deleted added)))
                  (let ((add added) (del deleted))
                    (when (<= graph-width max-change)
                      (let ((total (ngit--scale-linear (+ add del) graph-width max-change)))
                        (when (and (< total 2) (> add 0) (> del 0)) (setq total 2))
                        (if (< add del)
                            (setq add (ngit--scale-linear add graph-width max-change)
                                  del (- total add))
                          (setq del (ngit--scale-linear del graph-width max-change)
                                add (- total del)))))
                    (ngit--emit " " prefix name padding " | "
                                (format (format "%%%dd" number-width) (+ added deleted))
                                (if (> (+ added deleted) 0) " " "")
                                (make-string (max 0 add) ?+) (make-string (max 0 del) ?-) "\n"))))
              (unless (aref e 3)
                (setq adds (+ adds added) dels (+ dels deleted)))))
          (ngit--emit (ngit--stat-summary-line (length entries) adds dels)))))))

(defun ngit--emit-summary (changes)
  "diff_summary lines (--summary)."
  (dolist (c changes)
    (let ((status (aref c 1)) (path (aref c 0)) (om (aref c 2)) (nm (aref c 4)))
      (pcase status
        (?A (ngit--emit (format " create mode %06o %s\n" nm (ngit-quote-path path))))
        (?D (ngit--emit (format " delete mode %06o %s\n" om (ngit-quote-path path))))
        ((or ?R ?C) (ngit--emit (format " %s %s (%d%%)\n" (if (= status ?C) "copy" "rename")
                                (ngit--pprint-rename (aref c 8) path)
                                (ngit-similarity-percent c)))
            (unless (= om nm)
              (ngit--emit (format " mode change %06o => %06o\n" om nm))))
        ((or ?M ?T)
         (if (and (> (length c) 9) (integerp (aref c 9)) (> (aref c 9) 0))
             (progn
               (ngit--emit (format " rewrite %s (%d%%)\n" (ngit-quote-path path)
                                   (ngit-similarity-percent c)))
               (unless (= om nm)
                 (ngit--emit (format " mode change %06o => %06o\n" om nm))))
           (unless (= om nm)
             (ngit--emit (format " mode change %06o => %06o %s\n" om nm
                                 (ngit-quote-path path))))))
        (_ (unless (= om nm)
             (ngit--emit (format " mode change %06o => %06o %s\n" om nm
                                 (ngit-quote-path path)))))))))

(defun ngit--log-name-status (change)
  "Status token for CHANGE in log's name-status queue."
  (let ((status (aref change 1)))
    (cond ((memq status '(?R ?C))
           (format "%c%03d" status (ngit-similarity-percent change)))
          ((and (memq status '(?M ?T)) (> (length change) 9)
                (integerp (aref change 9)) (> (aref change 9) 0))
           (format "%c%03d" status (ngit-similarity-percent change)))
          (t (string status)))))

(defun ngit--emit-log-diff (repo changes)
  "Emit requested formats as log-tree.c:log_tree_diff_flush does."
  (let ((sep 0) (fmts ngit--ld-formats))
    (when ngit--log-diff-options-active
      (ngit-log-diff-options--emit-check fmts))
    ;; log-tree.c:log_tree_diff_flush calls diff_flush, whose raw pass
    ;; precedes name, stat and patch output (diff.c:diff_flush).
    (when (memq 'raw fmts)
      (ngit-diff--emit-raw repo changes nil nil nil ngit--ld-reverse)
      (setq sep (1+ sep)))
    (when (or (memq 'name-only fmts) (memq 'name-status fmts))
      (if ngit-diff--zero
          (dolist (c changes)
            (if (memq 'name-status fmts)
                (ngit-diff--emit-name-record
                 (ngit--log-name-status c)
                 (aref c 0) (and (memq (aref c 1) '(?R ?C)) (aref c 8)))
              (ngit-diff--emit-name-record nil (aref c 0))))
        (dolist (c changes)
          (if (memq 'name-status fmts)
              (ngit--emit (ngit--log-name-status c) "\t"
                          (if (memq (aref c 1) '(?R ?C))
                              (concat (ngit-quote-path (aref c 8)) "\t") "")
                          (ngit-quote-path (aref c 0)) "\n")
            (ngit--emit (ngit-quote-path (aref c 0)) "\n"))))
      (setq sep (1+ sep)))
    (when (or (memq 'stat fmts) (memq 'shortstat fmts) (memq 'numstat fmts)
              (memq 'dirstat fmts))
      (if (and (memq 'stat fmts)
               (not ngit--log-diff-options-active)
               (not (or (memq 'shortstat fmts) (memq 'numstat fmts)
                        (memq 'dirstat fmts))))
          (progn
            (require 'ngit-diff-stat-layout)
            (ngit--emit-stat
             (ngit-diff--stat-entries repo changes ngit--ld-context)))
        (require 'ngit-diff-stat)
        (ngit-diff--emit-stats repo changes fmts ngit--ld-context))
      (when (or (memq 'stat fmts)
                (progn (require 'ngit-diff-stat)
                       (ngit-diff-stat--counts-separator-p repo fmts)))
        (setq sep (1+ sep))))
    (when (and (memq 'summary fmts)
               (seq-find (lambda (c) (or (memq (aref c 1) '(?A ?D ?R ?C)) (/= (aref c 2) (aref c 4))))
                         changes))
      (ngit--emit-summary changes)
      (setq sep (1+ sep)))
    (when (memq 'patch fmts)
      (setq ngit-diff--queue-total (length changes))
      (ngit-diff--helpers-p repo)
      (when (> sep 0)
        (if ngit-diff--zero (ngit-diff--emit-machine-record "\0")
          (ngit--emit "\n")))
      (let* ((ngit-diff--patch-whitespace-diagnostics
              (when (eq ngit--ld-merge 'remerge) (make-hash-table :test 'eq)))
             (emit-one
              (lambda (c)
                (if (or (/= (aref c 1) ?C) (ngit-diff--external repo (aref c 8)))
                    (ngit--emit-patch repo c ngit--ld-context ngit--ld-reverse)
                  ;; The shared patch emitter handles rename file pairs. Only the
                  ;; extended header wording differs for a followed copy.
                  (let* ((renamed (copy-sequence c))
                         (text (let ((ngit--out nil))
                                 (aset renamed 1 ?R)
                                 (ngit--emit-patch repo renamed ngit--ld-context ngit--ld-reverse)
                                 (apply #'concat (nreverse ngit--out)))))
                    (ngit--emit (replace-regexp-in-string "^rename \\(from\\|to\\) " "copy \\1 " text))))))
             (texts (and (cdr changes)
                         ;; Attribute diagnostics must be emitted in path order.
                         (not ngit-diff--patch-whitespace-diagnostics)
                         (ngit-diff--parallel-texts
                          emit-one changes
                          (lambda () (ngit--prewarm-diff-attrs repo changes))))))
        (if texts
            (mapc #'ngit--emit texts)
          (dolist (c (ngit-diff--external-first repo changes)) (funcall emit-one c)))))))

;;;; log

(defvar ngit--ld-moved-settings nil)
(defvar ngit-diff-format--moved nil)
(defvar ngit--ld-moved-palette nil)
(defvar ngit-diff--word-diff-mode)
(defvar ngit-diff--word-diff-regex-cfg)
(defvar ngit-diff--color-moved-config-mode)
(defvar ngit--ld-formats)

(defun ngit--color-log-diff (text)
  "Color diff TEXT according to Git patch coloring options.
When moved-line coloring is active, classify the complete commit patch
after diff.c:diff_flush_patch_all_file_pairs has collected its file pairs."
  (require 'ngit-diff-format)
  (let ((ngit-diff-format--moved
         (or ngit-diff-format--moved
             (and (car ngit--ld-moved-settings)
                  (memq 'patch ngit--ld-formats)
                  (not ngit-diff--word-diff-mode)
                  (list (car ngit--ld-moved-settings) (cdr ngit--ld-moved-settings)
                        ngit--ld-moved-palette ngit--rv-repo)))))
    (ngit-diff-format--color-log-diff text)))

(defun ngit--log-opt-value (a name args)
  "Value of option NAME given as A (\"NAME=V\" or \"NAME\" V); return
(VALUE . REST-ARGS) or nil."
  (cond ((string-prefix-p (concat name "=") a)
         (cons (substring a (1+ (length name))) args))
        ((string= a name)
         (unless args
           (if (string= name "-n")
               (ngit--die "error: -n requires an argument")
             (ngit--die "fatal: Option '%s' requires a value" name)))
         (cons (car args) (cdr args)))))

(defun ngit--log-count-value (value)
  "Parse the count in a malformed clustered revision option."
  (unless (string-match-p "\\`[ \t\n\r\f\v]*[+-]?[0-9]+\\'" value)
    (ngit--die "fatal: '%s': not an integer" value))
  (string-to-number value))

(defun ngit--log-age-value (value option)
  "Parse integer timestamp VALUE supplied to OPTION."
  (unless (string-match-p "\\`[+-]?[0-9]+\\'" value)
    (ngit--die "fatal: '%s': not a number of seconds since epoch" value))
  (let ((n (string-to-number value)))
    (when (or (> n 9223372036854775807) (< n -9223372036854775808))
      (ngit--die "fatal: '%s': not a number of seconds since epoch" value))
    (cond ((= n -1) nil)
          ((< n 0) 18446744073709551614)
          (t n))))

(defun ngit--log-pathspec (repo paths)
  "Pathspec items for PATHS given relative to the current directory."
  (let ((compiled (ngit-pathspec-items repo paths)))
   (if (ngit-pathspec-magic-p compiled)
       (list (cons (ngit-pathspec-mixed-items repo paths compiled) 'magic))
    (mapcar (lambda (p)
            ;; Keep log's glob compiler; only normalize the path prefix.
            ;; The shared API also retains the invocation cwd after -C.
            (let ((item (car (ngit-paths-items
                              repo (list (if (string-prefix-p ":/" p)
                                             (concat (file-name-as-directory
                                                      (or (ngit-repo-toplevel repo)
                                                          ngit--invocation-directory default-directory))
                                                     (substring p 2))
                                           p))))))
              ;; Directory literals also select gitlinks, but never regular
              ;; files. Keep glob directory matching on the existing matcher.
              (if (string-suffix-p "/" item)
                  (let ((compiled (ngit--ps-item item)))
                    (if (cdr compiled) (ngit--ps-item (concat item "*"))
                      (cons (car compiled) 'directory)))
                (ngit--ps-item item))))
          paths))))

(defun ngit--revision-mark (c &optional graph)
  "Return C's marker as revision.c:get_revision_mark or graph.c:show_commit_line."
  (cond ((ngit--has c ngit-boundary) (if graph "o" "-"))
        ((ngit--has c ngit-patchsame) "=")
        ((and ngit--rv-left-right (ngit--has c ngit-symmetric-left)) "<")
        (ngit--rv-left-right ">")
        (graph "*")
        ((eq ngit--rv-cherry 'mark) "+")
        (t "")))

(defun ngit--log-diff-option-candidate-p (arg)
  "Whether ARG might need the lazily loaded diff option parser."
  (and (stringp arg) (> (length arg) 1) (= (aref arg 0) ?-)
       (let ((short (aref arg 1))
             (prefixes '("--output=" "--line-prefix=" "--src-prefix="
                         "--dst-prefix=" "--output-indicator-new="
                         "--output-indicator-old=" "--output-indicator-context="
                         "--stat=" "--stat-width=" "--stat-name-width="
                         "--stat-graph-width=" "--stat-count=" "--dirstat="
                         "--ws-error-highlight=" "--diff-filter=" "--rotate-to="
                         "--skip-to=" "--inter-hunk-context=" "--submodule=" "--ignore-submodules="
                         "--pickaxe-string=" "--find-object="))
             found)
         (or (and (= short ?-) (member arg
                                      '("--output" "--line-prefix" "--src-prefix"
                                        "--dst-prefix" "--no-prefix" "--default-prefix"
                                        "--output-indicator-new" "--output-indicator-old"
                                        "--output-indicator-context" "--check" "--text"
                                        "--no-text" "--function-context" "--no-function-context"
                                        "--irreversible-delete" "--ext-diff" "--no-ext-diff"
                                        "--textconv" "--no-textconv" "--pickaxe-regex"
                                        "--pickaxe-all" "--ita-visible-in-index"
                                        "--ita-invisible-in-index" "--rename-empty"
                                        "--no-rename-empty" "--submodule" "--ignore-submodules" "--ws-error-highlight"
                                        "--diff-filter" "--rotate-to" "--skip-to"
                                        "--inter-hunk-context" "--stat-width"
                                        "--stat-name-width" "--stat-graph-width" "--stat-count"
                                        "--dirstat" "--dirstat-by-file" "--cumulative"
                                        "--compact-summary" "--no-compact-summary"
                                        "--pickaxe-string" "--find-object")))
             (and (= short ?-)
                  (progn
                    (while (and prefixes (not found))
                      (when (string-prefix-p (car prefixes) arg)
                        (setq found t))
                      (setq prefixes (cdr prefixes)))
                    found))
             (and (memq short '(?S ?G)) t)
             (and (memq short '(?W ?D ?a)) (= (length arg) 2))))))

(defvar ngit--whatchanged nil
  "Non-nil while `git whatchanged' runs the log code: raw output by default,
no history simplification and no commits without a diff (builtin/log.c
cmd_whatchanged).")

(defun ngit-cmd-whatchanged (repo args)
  "Run `git whatchanged': log with raw output and without empty entries."
  (let ((ngit--whatchanged t))
    (ngit-cmd-log repo args)))

(defun ngit-cmd-log (repo args)
  "Run log, loading shared diff-format support only when requested."
  (when (ngit-config-bool repo "core.multiPackIndex" t)
    (ngit--midx-table repo))
  ;; Bare --stat has always been handled by the common log path.  Do not
  ;; load the option support layer for it; parameterized stat options still
  ;; need that layer to preserve their newer parsing behavior.
  (let ((line-range (cl-loop for arg in args
                             while (not (ngit--option-stop-p arg))
                             thereis (or (string= arg "-L")
                                         (string-prefix-p "-L" arg))))
        (diff-option nil) (rest args))
    (if (and line-range (null ngit--rv-lines))
        (progn (require 'ngit-log-line) (ngit-log-line--run repo args))
      (while (and rest (not diff-option) (not (ngit--option-stop-p (car rest))))
        (setq diff-option (ngit--log-diff-option-candidate-p (car rest))
              rest (cdr rest)))
      (if (or diff-option
          ;; These settings alter HEAD's stat layout and are interpreted by
          ;; the extended stat renderer, so retain that path when configured.
          (and (member "--stat" args)
               (let ((entries (ngit-config-entries repo)) configured)
                 (dolist (entry entries)
                   (when (member (car entry)
                                 '("diff.statnamewidth" "diff.statgraphwidth"
                                   "diff.dirstat"))
                     (setq configured t)))
                 configured)))
      (progn (require (quote ngit-log-diff-options))
             (let ((needed nil) (remaining args))
               (while (and remaining (not needed) (not (ngit--option-stop-p (car remaining))))
                 (setq needed (ngit-log-diff-options--needed-p (car remaining))
                       remaining (cdr remaining)))
             (if needed
                 (ngit-log-diff-options--run repo args)
               (ngit--cmd-log-impl repo args))))
      (ngit--cmd-log-impl repo args)))))

(defun ngit--cmd-log-impl (repo args)
  (let* ((ngit--attr-skip-index t)
         ;; log and show convert by default but run no external diff.
         (ngit-diff--pickaxe-icase nil)
         (ngit-diff--textconv (if ngit--log-diff-options-active ngit-diff--textconv t)) (pending nil) (flags 0) (paths nil) (seen-rev nil)
        (single-worktree nil) (literal nil) (original-args args)
        (ngit--notes-refs nil) (ngit--notes-disabled nil) (ngit--notes-explicit nil)
        (pretty-given nil) (show-signature (ngit-config-bool repo "log.showSignature" nil))
        (source nil) (ngit--log-source-names nil)
        (ngit--decorate-include nil) (ngit--decorate-exclude nil)
        (ngit--log-sources nil)
        (reflog ngit--reflog-default) reflog-names reflog-grep reflog-excludes
        (ngit--reflog-entry nil) (ngit--reflog-date-given nil)
        (ngit--notes-resolved nil) (ngit--notes-active-refs nil)
        (config-entries (ngit-config-entries repo))
        (diff-config-present
         (let ((entries config-entries) (found nil))
           (while (and entries (not found))
             (setq found
                   (member (car (car entries))
                           '("diff.algorithm" "diff.colormoved" "diff.colormovedws"
                             "diff.wordregex" "diff.indentheuristic"))
                   entries (cdr entries)))
           found))
        (no-output (or (member "-q" args) (member "--quiet" args)))
        (fmt (if ngit--reflog-default '(oneline)
               (let ((cfg (ngit-config-get repo "format.pretty"))) (if cfg (list 'spec cfg) nil))))
        (abbrev-commit (or ngit--reflog-default (ngit-config-bool repo "log.abbrevCommit" nil)))
        (abbrev-given nil)
        (date-mode (let ((cfg (ngit-config-get repo "log.date")))
                     (if cfg (ngit-parse-date-mode cfg) '(normal))))
        (date-given nil)
        (decorate (let ((cfg (ngit-config-get repo "log.decorate")))
                    (cond ((null cfg) nil)
                          ((member cfg '("full")) 'full)
                          ((member cfg '("short" "true" "yes" "on" "1")) 'short)
                          (t nil))))
        (decorate-given nil)
        (grep nil) (grep-mode 'basic) (ngit--grep-pcre-cache nil)
        (print-parents nil) (graph nil)
        (ngit--rv-follow nil) (ngit--rv-follow-state nil)
        (ngit--rv-follow-changes nil)
        (ngit--rv-simplify-merges nil) (ngit--rv-ancestry nil)
        (ngit--rv-left-right nil) (ngit--rv-cherry nil)
        (ngit--rv-side nil) (ngit--rv-author-date-order nil)
        (cherry-pick-option nil) (cherry-mark-option nil)
        (ngit--rv-boundary nil) (ngit--rv-boundary-list nil) (ngit--rv-boundary-phase nil)
        (ngit--ld-merge (and ngit--log-show-state 'dense)) (ngit--ld-parent nil)
        (ngit--dry-object-data (and (boundp 'ngit--dry-object-data) ngit--dry-object-data))
        (ngit--ld-minimum nil) (ngit--ld-copies nil) (ngit--ld-copies-harder nil)
        (ngit--ld-break-scores nil) (ngit--ld-reverse nil)
        (_colors (ngit-diff-load-colors repo t))
        (ngit--merge-abbrev 'default)
        (word-color-state
         (let ((remaining args) (found nil))
           (while (and remaining (not found))
             (let ((arg (car remaining)))
               (setq found (or (string= arg "--color-words")
                               (string-prefix-p "--color-words=" arg)
                               (string= arg "--word-diff=color"))))
             (setq remaining (cdr remaining)))
         (when found
           (require 'ngit-diff-options)
           (ngit-diff-options--word-color-state repo args))))
        (ngit--pp-color (if word-color-state (cdr word-color-state)
                          (ngit--diff-color repo args)))
        (ngit--pp-mailmap (ngit-config-bool repo "log.mailmap" t))
        (ngit-diff--zero nil)
        (ngit-diff--abbrev-length nil)
        (ngit-diff--full-index nil) (ngit-diff--binary-patch-function nil) (no-walk nil)
        (ngit-diff--raw-no-abbrev nil)
        (ngit-xdiff--whitespace-options nil)
        (ngit-xdiff-ignore-regexes nil)
        (ngit-diff--word-diff-mode nil)
        (ngit-diff--word-diff-regex nil) (ngit-diff--word-diff-regex-cfg nil)
        (ngit-diff--color-moved-mode nil)
        (ngit-diff--color-moved-config-mode nil)
        (ngit-diff--color-moved-ws nil)
        (ngit-xdiff-algorithm nil)
        (ngit-xdiff-anchors nil)
        (ngit-xdiff-indent-heuristic
         (if diff-config-present
             (ngit-config-bool repo "diff.indentheuristic" t)
           t))
        (raw-requested nil) (no-abbrev-requested nil)
        (ngit--mailmap-cache nil)
        (ngit--cg-body nil))
    (let ((moved-requested
           (let ((entries config-entries) (remaining original-args) (found nil))
             (while (and entries (not found))
               (setq found (member (car (car entries))
                                   '("diff.colormoved" "diff.colormovedws"))
                     entries (cdr entries)))
             (while (and remaining (not found))
               (let ((arg (car remaining)))
                 (setq found (or (string= arg "--color-moved")
                                 (string-prefix-p "--color-moved=" arg)
                                 (string= arg "--no-color-moved")
                                 (string-prefix-p "--color-moved-ws=" arg)
                                 (string= arg "--no-color-moved-ws"))))
               (setq remaining (cdr remaining)))
             found)))
      (when moved-requested (require 'ngit-diff-options))
    (let* ((ngit--ld-moved-settings
           (and moved-requested
                (ngit-diff-options--moved-settings repo original-args)))
          (ngit--ld-moved-palette (and moved-requested
                                       (car ngit--ld-moved-settings)
                                       (ngit-diff-options--moved-palette))))
    (setq ngit--rv-repo repo
          ngit--rv-no-walk (and ngit--log-show-state (aref ngit--log-show-state 1))
          ngit--rv-commits nil ngit--rv-limited nil ngit--rv-first-parent nil
          ngit--rv-paths nil ngit--rv-dense t
          ngit--rv-simplify-history (not ngit--whatchanged)
          ngit--rv-rewrite-parents nil ngit--rv-topo nil ngit--rv-max-age nil
          ngit--rv-min-age nil ngit--rv-min-parents 0 ngit--rv-max-parents -1
          ngit--rv-grep nil ngit--rv-max-count -1 ngit--rv-skip 0 ngit--rv-reverse nil
          ngit--decorations nil ngit--decorate-full nil
          ngit--ld-formats nil
          ngit--ld-context (car (ngit-diff-context-defaults repo))
          ngit--ld-selection-only nil
          ngit--ld-selection-count nil
          ngit--ld-renames (ngit-config-renames-p repo "diff.renames" t)
          ngit--ld-copies (and (consp ngit--ld-renames) 1)
          ngit--ld-copies-harder nil
          ngit--ld-break-scores nil
          ngit--ld-full-diff nil
          ngit--ld-show-root (ngit-config-bool repo "log.showRoot" t))
    ;; diff.interHunkContext; the option path binds its own value.
    (unless ngit--log-diff-options-active
      (setq ngit-diff--inter-hunk-context (cdr (ngit-diff-context-defaults repo))))
    (when diff-config-present
      (let ((algorithm (ngit-config-get repo "diff.algorithm"))
            (moved-config (ngit-config-get repo "diff.colormoved")))
        (when moved-config (require 'ngit-diff-options))
        (when (or algorithm moved-config (ngit-config-get repo "diff.colormovedws"))
          (require 'ngit-diff-options)
          (ngit-diff-options--validate-algorithm-config repo))
        (when algorithm
          (unless (member (downcase algorithm) '("myers" "minimal" "patience" "histogram" "default"))
            (ngit--die "error: unknown value for config 'diff.algorithm': %s" algorithm))
          (unless (member (downcase algorithm) '("myers" "default"))
            (setq ngit-xdiff-algorithm (intern (downcase algorithm)))))
        (setq ngit-diff--color-moved-mode
              (and moved-config (ngit-diff-options--color-moved-config moved-config))
              ngit-diff--color-moved-config-mode
              (and moved-config (ngit-diff-options--color-moved-config moved-config))
              ngit-diff--color-moved-ws (ngit-config-get repo "diff.colormovedws")
              ngit-diff--word-diff-regex-cfg
              (ngit-config-get repo "diff.wordregex"))))
    (while args
      (unless literal
        (let ((arg (car args)))
          (when (string-prefix-p "-I" arg)
            (let ((tail (substring arg 2)))
              (setq args (cons (if (string= tail "") "--ignore-matching-lines"
                                 (concat "--ignore-matching-lines=" tail))
                               (cdr args)))))
          (when (and (not (string-prefix-p "-I" arg))
                     (> (length arg) 2) (= (aref arg 0) ?-)
                     (/= (aref arg 1) ?-)
                     (/= (aref arg 1) ?n)
                     (not (and (>= (aref arg 1) ?0) (<= (aref arg 1) ?9))))
            (setq args
                  (if (= (aref arg 1) ?q)
                      (ngit--short-options args nil "q" "" nil t)
                      (ngit--short-options args nil "gpsuzwbR" ""
                                         '((?U . "--unified") (?M . "--find-renames")
                                           (?C . "--find-copies") (?B . "--break-rewrites"))))))))
      (let* ((a (pop args))
             (option-result
              (and (not literal)
                   (or (and ngit--log-diff-options-active
                            (ngit-log-diff-options--parse a args))
                       (and (ngit-diff--advanced-option-p a)
                            (require 'ngit-diff-options)
                            (ngit-diff-options--parse a args "log")))))
             (v nil))
        (ngit--revision-option-case a literal (setq paths (append paths args) args nil)
         (option-result (setq args (cdr option-result)))
         ((member a '("-g" "--walk-reflogs"))
          (require 'ngit-reflog-show)
          (setq reflog t))
         ((setq v (ngit--log-opt-value a "--grep-reflog" args))
          (push (car v) reflog-grep)
          (setq args (cdr v)))
         ((and (string-match "\\`-n?\\([0-9]+\\)\\'" a))
          (setq ngit--rv-max-count (string-to-number (match-string 1 a))))
         ((and (> (length a) 2) (= (aref a 0) ?-)
               (or (= (aref a 1) ?n)
                   (and (>= (aref a 1) ?0) (<= (aref a 1) ?9)))
               (string-match-p
                "\\`[0-9]"
                (substring a (if (= (aref a 1) ?n) 2 1))))
          (setq ngit--rv-max-count
                (ngit--log-count-value (substring a (if (= (aref a 1) ?n) 2 1)))))
         ((setq v (or (ngit--log-opt-value a "--max-count" args)
                      (and (string= a "-n") (ngit--log-opt-value a "-n" args))))
          (setq ngit--rv-max-count (string-to-number (car v)) args (cdr v)))
         ((setq v (ngit--log-opt-value a "--skip" args))
          (setq ngit--rv-skip (string-to-number (car v)) args (cdr v)))
         ((string= a "--follow") (setq ngit--rv-follow t))
         ((string= a "--no-follow") (setq ngit--rv-follow nil))
         ((member a '("--use-mailmap" "--mailmap")) (setq ngit--pp-mailmap t))
         ((member a '("--no-use-mailmap" "--no-mailmap")) (setq ngit--pp-mailmap nil))
         ((ngit--color-option-p a))
         ((string= a "-z") (setq ngit-diff--zero t))
         ((string= a "-m") (setq ngit--ld-merge 'separate ngit--rv-simplify-history nil))
         ((member a '("--remerge-diff" "--diff-merges=remerge" "--diff-merges=r"))
          (setq ngit--ld-merge 'remerge ngit--rv-simplify-history nil no-output nil
                ngit--dry-object-data (make-hash-table :test 'equal))
          (push 'patch ngit--ld-formats))
         ((member a '("--cc" "-c"))
          (require 'ngit-show)
          (setq ngit--ld-merge (if (string= a "--cc") 'dense 'combined)))
         ((string= a "--simplify-merges")
          (setq ngit--rv-simplify-merges t ngit--rv-simplify-history nil ngit--rv-rewrite-parents t)
          (unless ngit--rv-topo (setq ngit--rv-topo 'graph)))
         ((string= a "--ancestry-path") (unless ngit--rv-ancestry (setq ngit--rv-ancestry t)))
         ((string-prefix-p "--ancestry-path=" a)
          (let ((c (ngit--rev-commit repo (substring a 16))))
            (unless c (ngit--die "fatal: bad revision '%s'" (substring a 16)))
            (setq ngit--rv-ancestry (cons c (and (listp ngit--rv-ancestry) ngit--rv-ancestry)))))
         ((string= a "--boundary") (setq ngit--rv-boundary t))
         ((string= a "--left-right") (setq ngit--rv-left-right t))
         ((string= a "--left-only")
          (when (eq ngit--rv-side 'right)
            (ngit--die "fatal: options '--left-only' and '--right-only/--cherry' cannot be used together"))
          (setq ngit--rv-side 'left))
         ((string= a "--right-only")
          (when (eq ngit--rv-side 'left)
            (ngit--die "fatal: options '--right-only' and '--left-only' cannot be used together"))
          (setq ngit--rv-side 'right))
         ((string= a "--cherry")
          (when (eq ngit--rv-side 'left)
            (ngit--die "fatal: options '--cherry' and '--left-only' cannot be used together"))
          ;; revision.c's --cherry shorthand selects the right side, marks
          ;; patch equivalents, and excludes merge commits.
          (setq ngit--rv-side 'right ngit--rv-cherry 'mark
                ngit--rv-max-parents 1 cherry-mark-option t))
         ((string= a "--cherry-pick")
          (when cherry-mark-option
            (ngit--die "fatal: options '--cherry-pick' and '--cherry-mark' cannot be used together"))
          (setq ngit--rv-cherry 'pick cherry-pick-option t))
         ((string= a "--cherry-mark")
          (when cherry-pick-option
            (ngit--die "fatal: options '--cherry-mark' and '--cherry-pick' cannot be used together"))
          (setq ngit--rv-cherry 'mark cherry-mark-option t))
         ((string= a "--reverse") (setq ngit--rv-reverse t))
         ((or (string= a "--no-walk") (string-prefix-p "--no-walk=" a))
          (unless (setq no-walk (ngit--no-walk-option a pending))
            (ngit--die "error: invalid argument to --no-walk\nfatal: unrecognized argument: %s" a)))
         ((string= a "--do-walk") (setq no-walk nil))
         ((string= a "--no-notes")
          (setq ngit--notes-disabled t ngit--notes-explicit t
                ngit--notes-refs nil))
         ((member a '("--notes" "--show-notes"))
          (require 'ngit-log-notes)
          (setq ngit--notes-disabled nil ngit--notes-explicit t
                ngit--notes-refs (delete-dups
                                  (append (ngit-log-notes-default-refs repo)
                                          ngit--notes-refs))))
         ((or (string-prefix-p "--notes=" a) (string-prefix-p "--show-notes=" a))
          (require 'ngit-log-notes)
          (require 'ngit-notes)
          (let* ((show-notes (string-prefix-p "--show-notes=" a))
                 (ref (ngit-notes-normalize-ref
                       (substring a (1+ (string-search "=" a))))))
            (setq ngit--notes-disabled nil ngit--notes-explicit t
                  ngit--notes-refs
                  (append (or ngit--notes-refs
                              (and show-notes
                                   (ngit-log-notes-default-refs repo)))
                          (list ref)))))
         ;; log accepts revision object-walk flags but only displays commits.
         ((string= a "--objects") nil)
         ((string= a "--show-signature") (setq show-signature t))
         ((string= a "--no-show-signature") (setq show-signature nil))
         ((string= a "--oneline") (setq fmt '(oneline) abbrev-commit t pretty-given t))
         ((member a '("--pretty" "--format")) (setq fmt '(medium) pretty-given t))
         ((or (string-prefix-p "--pretty=" a) (string-prefix-p "--format=" a))
          (setq fmt (list 'spec (substring a (1+ (string-search "=" a))))
                pretty-given t))
         ((string= a "--abbrev-commit") (setq abbrev-commit t abbrev-given t))
         ((string= a "--no-abbrev-commit") (setq abbrev-commit nil abbrev-given t))
         ((string= a "--abbrev")
          (setq ngit--pp-abbrev nil ngit--merge-abbrev 'default
                ngit-diff--abbrev-length nil ngit-diff--raw-no-abbrev nil
                no-abbrev-requested nil))
         ((string-prefix-p "--abbrev=" a)
          ;; revs->abbrev serves the diff, the Merge line and the formats.
          (setq ngit-diff--abbrev-length (ngit-diff--parse-abbrev (substring a 9))
                ngit--pp-abbrev ngit-diff--abbrev-length
                ngit--merge-abbrev (or ngit-diff--abbrev-length 'default)
                ngit-diff--raw-no-abbrev nil no-abbrev-requested nil))
         ((string= a "--no-abbrev")
          (when reflog (setq abbrev-commit nil))
          (setq ngit--merge-abbrev 'full ngit--pp-abbrev ngit-hash-hex ngit-diff--abbrev-length nil
                ngit-diff--raw-no-abbrev t no-abbrev-requested t))
         ((ngit-xdiff--whitespace-option a)
          (push (ngit-xdiff--whitespace-option a) ngit-xdiff--whitespace-options))
         ((setq v (ngit--log-opt-value a "--date" args))
          (setq date-mode (ngit-parse-date-mode (car v)) date-given t args (cdr v)))
         ((string= a "--source") (setq source t))
         ((string= a "--no-source") (setq source nil))
         ((string= a "--clear-decorations")
          (setq ngit--decorate-include nil ngit--decorate-exclude nil))
         ((setq v (ngit--log-opt-value a "--decorate-refs" args))
          (require 'ngit-log-diff-options)
          (push (ngit-log-ref-pattern (car v)) ngit--decorate-include)
          (setq args (cdr v)))
         ((setq v (ngit--log-opt-value a "--decorate-refs-exclude" args))
          (require 'ngit-log-diff-options)
          (push (ngit-log-ref-pattern (car v)) ngit--decorate-exclude)
          (setq args (cdr v)))
         ((string= a "--decorate") (setq decorate 'short decorate-given t))
         ((string-prefix-p "--decorate=" a)
          (let ((d (substring a 11)))
            (setq decorate-given t
                  decorate (cond ((string= d "full") 'full)
                                 ((member d '("short" "true" "yes" "on" "1")) 'short)
                                 ((member d '("no" "false" "off" "0" "auto")) nil)
                                 (t (ngit--die "fatal: invalid --decorate option: %s" d))))))
         ((string= a "--no-decorate") (setq decorate nil decorate-given t))
         ((and reflog (setq v (ngit--log-opt-value a "--exclude" args)))
          (push (car v) reflog-excludes)
          (setq args (cdr v)))
         ((and reflog (setq v (ngit--log-opt-value a "--glob" args)))
          (let ((pattern (car v)))
            (unless (string-prefix-p "refs/" pattern) (setq pattern (concat "refs/" pattern)))
            (setq reflog-names (nconc (ngit-reflog--refs repo nil pattern reflog-excludes flags)
                                     reflog-names)
                  reflog-excludes nil seen-rev t args (cdr v))))
         ((string= a "--all")
          (setq seen-rev t)
          (if reflog
              (setq reflog-names
                    (nconc (ngit-reflog--refs repo nil nil reflog-excludes flags
                                             (if single-worktree 'single 'all))
                           reflog-names)
                    reflog-excludes nil)
            (setq pending (ngit--add-refs repo "refs/" nil flags pending t))
            (let ((head (ngit-resolve-ref repo "HEAD")))
              (when head
                (let ((c (ngit--rev-commit repo head nil t)))
                  (when c (push (cons c "HEAD") ngit--log-source-names)
                  (push (cons c flags) pending)))))
            ;; revision.c also takes other worktree HEADs for --all.
            (unless single-worktree
              (require 'ngit-worktree-heads)
              (setq pending (ngit-worktree-heads-add repo flags pending)))))
         ((string= a "--single-worktree") (setq single-worktree t))
         ((or (string= a "--branches") (string-prefix-p "--branches=" a))
          (setq seen-rev t)
          (let ((pattern (and (> (length a) 10) (substring a 11))))
            (if reflog
                (setq reflog-names
                      (nconc (ngit-reflog--refs repo "refs/heads/" pattern reflog-excludes flags)
                             reflog-names)
                      reflog-excludes nil)
              (setq pending (ngit--add-refs repo "refs/heads/" pattern flags pending t)))))
         ((or (string= a "--tags") (string-prefix-p "--tags=" a))
          (setq seen-rev t)
          (let ((pattern (and (> (length a) 6) (substring a 7))))
            (if reflog
                (setq reflog-names
                      (nconc (ngit-reflog--refs repo "refs/tags/" pattern reflog-excludes flags)
                             reflog-names)
                      reflog-excludes nil)
              (setq pending (ngit--add-refs repo "refs/tags/" pattern flags pending t)))))
         ((or (string= a "--remotes") (string-prefix-p "--remotes=" a))
          (setq seen-rev t)
          (let ((pattern (and (> (length a) 9) (substring a 10))))
            (if reflog
                (setq reflog-names
                      (nconc (ngit-reflog--refs repo "refs/remotes/" pattern reflog-excludes flags)
                             reflog-names)
                      reflog-excludes nil)
              (setq pending (ngit--add-refs repo "refs/remotes/" pattern flags pending t)))))
         ((string= a "--not") (setq flags (logxor flags (logior ngit-uninteresting ngit-bottom))))
         ((string= a "--first-parent") (setq ngit--rv-first-parent t))
         ((string= a "--merges") (setq ngit--rv-min-parents 2))
         ((string= a "--no-merges") (setq ngit--rv-max-parents 1))
         ((string-prefix-p "--min-parents=" a)
          (setq ngit--rv-min-parents (string-to-number (substring a 14))))
         ((string-prefix-p "--max-parents=" a)
          (setq ngit--rv-max-parents (string-to-number (substring a 14))))
         ((string= a "--no-min-parents") (setq ngit--rv-min-parents 0))
         ((string= a "--no-max-parents") (setq ngit--rv-max-parents -1))
         ((setq v (or (ngit--log-opt-value a "--since" args) (ngit--log-opt-value a "--after" args)))
          (require 'ngit-date)
          (setq ngit--rv-max-age (ngit--parse-approxidate (car v)) args (cdr v)))
         ((setq v (or (ngit--log-opt-value a "--until" args) (ngit--log-opt-value a "--before" args)))
          (require 'ngit-date)
          (setq ngit--rv-min-age (ngit--parse-approxidate (car v)) args (cdr v)))
         ((setq v (ngit--log-opt-value a "--max-age" args))
          (require 'ngit-date)
          (setq ngit--rv-max-age (ngit--log-age-value (car v) "--max-age") args (cdr v)))
         ((setq v (ngit--log-opt-value a "--min-age" args))
          (require 'ngit-date)
          (setq ngit--rv-min-age (ngit--log-age-value (car v) "--min-age") args (cdr v)))
         ((setq v (ngit--log-opt-value a "--author" args))
          (setq grep (plist-put grep :author (append (plist-get grep :author) (list (car v))))
                args (cdr v)))
         ((setq v (ngit--log-opt-value a "--committer" args))
          (setq grep (plist-put grep :committer (append (plist-get grep :committer) (list (car v))))
                args (cdr v)))
         ((setq v (ngit--log-opt-value a "--grep" args))
          (setq grep (plist-put grep :grep (append (plist-get grep :grep) (list (car v))))
                args (cdr v)))
         ((string= a "--all-match") (setq grep (plist-put grep :all-match t)))
         ((string= a "--invert-grep") (setq grep (plist-put grep :invert t)))
         ((member a '("-i" "--regexp-ignore-case")) (setq grep (plist-put grep :icase t)
                                                             ngit-diff--pickaxe-icase t))
         ((member a '("-E" "--extended-regexp")) (setq grep-mode 'extended))
         ((member a '("-F" "--fixed-strings")) (setq grep-mode 'fixed))
         ((member a '("-G" "--basic-regexp")) (setq grep-mode 'basic))
         ((member a '("-P" "--perl-regexp"))
          (setq grep-mode 'perl))
         ((string= a "--no-perl-regexp")
          (when (eq grep-mode 'perl) (setq grep-mode 'basic)))
         ((string= a "--topo-order") (setq ngit--rv-author-date-order nil ngit--rv-topo 'graph))
         ((string= a "--date-order") (setq ngit--rv-author-date-order nil ngit--rv-topo 'date))
         ((string= a "--author-date-order") (setq ngit--rv-author-date-order t ngit--rv-topo 'date))
         ((string= a "--full-history") (setq ngit--rv-simplify-history nil))
         ((string= a "--dense") (setq ngit--rv-dense t))
         ((string= a "--sparse") (setq ngit--rv-dense nil))
         ((string= a "--parents") (setq ngit--rv-rewrite-parents t print-parents t))
         ((string= a "--graph") (setq graph t))
         ((string= a "--no-graph") (setq graph nil))
         ((member a '("-p" "-u" "--patch")) (push 'patch ngit--ld-formats) (setq no-output nil))
         ((string= a "--binary")
          (push 'patch ngit--ld-formats)
          (setq no-output nil
                ngit-diff--binary-patch-function
                (lambda (old new) (ngit-diff--emit-binary-patch repo old new))))
         ((string-prefix-p "--binary=" a)
          (ngit--die-with 129 "error: option `binary' takes no value"))
         ((string= a "--raw") (setq raw-requested t) (push 'raw ngit--ld-formats))
         ((string= a "--patch-with-raw")
          (setq raw-requested t)
          (push 'patch ngit--ld-formats) (push 'raw ngit--ld-formats) (setq no-output nil))
         ((string= a "-R") (setq ngit--ld-reverse t))
         ((string= a "--full-index") (setq ngit-diff--full-index t))
         ((member a '("-s" "--no-patch"))
          (setq ngit--ld-formats nil no-output t ngit-diff--check nil))
         ((member a '("-q" "--quiet"))
          (unless (memq 'patch ngit--ld-formats) (setq no-output t)))
         ((string= a "--stat") (push 'stat ngit--ld-formats))
         ((string= a "--shortstat") (push 'shortstat ngit--ld-formats))
         ((string= a "--numstat") (push 'numstat ngit--ld-formats))
         ((string= a "--name-only") (push 'name-only ngit--ld-formats))
         ((string= a "--name-status") (push 'name-status ngit--ld-formats))
         ((string= a "--summary") (push 'summary ngit--ld-formats))
         ;; diff_opt_unified: without a value only the patch is enabled.
         ((member a '("-U" "--unified"))
          (push 'patch ngit--ld-formats) (setq no-output nil))
         ((string-match "\\`\\(?:-U\\|--unified=\\)\\([0-9]+\\)\\'" a)
          (setq ngit--ld-context (string-to-number (match-string 1 a)))
          (push 'patch ngit--ld-formats) (setq no-output nil))
         ((string= a "--no-renames")
          (setq ngit--ld-renames nil ngit--ld-copies nil))
         ((member a '("-M" "--find-renames" "--find-renames="))
          (setq ngit--ld-renames t ngit--ld-copies nil ngit--ld-minimum nil))
         ((or (string-match "\\`-M\\(.+\\)\\'" a)
              (string-match "\\`--find-renames=\\(.+\\)\\'" a))
          (setq ngit--ld-renames t ngit--ld-copies nil
                ngit--ld-minimum (ngit--parse-rename-score (match-string 1 a))))
         ((member a '("-C" "--find-copies" "--find-copies="))
          ;; diff.c diff_opt_find_copies: -C while copy detection is
          ;; already on (a second -C, or diff.renames=copies) sets
          ;; find_copies_harder.
          (when ngit--ld-copies (setq ngit--ld-copies-harder t))
          (setq ngit--ld-renames t ngit--ld-copies (if ngit--ld-copies 2 1)
                ngit--ld-minimum nil))
         ((or (string-match "\\`-C\\(.+\\)\\'" a)
              (string-match "\\`--find-copies=\\(.+\\)\\'" a))
          (when ngit--ld-copies (setq ngit--ld-copies-harder t))
          (setq ngit--ld-renames t ngit--ld-copies (if ngit--ld-copies 2 1)
                ngit--ld-minimum (ngit--log-copy-score (match-string 1 a))))
         ((string= a "--find-copies-harder")
          (setq ngit--ld-copies-harder t))
         ((string= a "--no-find-copies-harder") (setq ngit--ld-copies-harder nil))
         ((string-prefix-p "--find-copies-harder=" a)
          (ngit--die-with 129 "error: option `find-copies-harder' takes no value"))
         ((member a '("-B" "--break-rewrites" "--break-rewrites="))
          (setq ngit--ld-break-scores (ngit--parse-break-scores "")
                ngit--ld-renames t))
         ((or (string-match "\\`-B\\(.+\\)\\'" a)
              (string-match "\\`--break-rewrites=\\(.*\\)\\'" a))
          (setq ngit--ld-break-scores (ngit--parse-break-scores (match-string 1 a))
                ngit--ld-renames t))
         ((string= a "--full-diff") (setq ngit--ld-full-diff t))
         ((string= a "--root") (setq ngit--ld-show-root t))
         ((string-prefix-p "-" a)
          (when (and (string= a "--output") (null args))
            (require 'ngit-cli-options)
            (ngit-cli-options--missing-option-value "log" a))
          (when (string-prefix-p "--quiet=" a)
            (require 'ngit-cli-options)
            (when (ngit-cli-options--known-option-p "log" a)
              (ngit-cli-options--option-error
               "log" a "fatal: unrecognized argument: %s" a)))
          (ngit--die "fatal: unrecognized argument: %s" a))
         (t
          (let* ((ngit--rev-reflog-walk reflog)
                 (r (ngit--handle-revision repo a flags pending)))
            (cond ((not (eq r 'not-a-rev))
                   ;; cmd_log's revarg_opt makes handle_dotdot skip the check.
                   (unless (or (member "--" args) (string-search ".." a))
                     (ngit--verify-revision-name repo a))
                   (when (and reflog (not (eq r pending)))
                     (push (ngit-reflog--revision a r flags) reflog-names))
                   (unless reflog
                     (let ((entries r))
                       (while (not (eq entries pending))
                         (push (cons (caar entries) (or ngit--log-source-label (string-remove-prefix "^" a)))
                               ngit--log-source-names)
                         (setq entries (cdr entries)))))
                   (setq pending r seen-rev t))
                  (t
                   ;; Everything after the first path is a path too.
                   (setq paths (append paths
                                       (ngit-verify-paths
                                        repo a args (member "--" args)
                                        (lambda () (ngit--misspelt-revision repo a))))
                         args nil))))))))
    (when no-walk (setq ngit--rv-no-walk (ngit--no-walk-mode no-walk pending)))
    (when ngit--log-diff-options-active
      (when (and ngit-diff--check
                 (or no-output (memq 'name-only ngit--ld-formats) (memq 'name-status ngit--ld-formats)))
        (ngit--die "fatal: options '--name-only', '--name-status', '--check', and '-s' cannot be used together"))
      (ngit-log-diff-options--finish-parse))
    (when ngit--ld-copies-harder
      (setq ngit--ld-copies (max 1 (or ngit--ld-copies 0))))
    (when raw-requested
      (when no-abbrev-requested
        (setq abbrev-commit nil ngit--pp-abbrev ngit-hash-hex))
      (unless no-abbrev-requested
        (when ngit-diff--abbrev-length
          (setq ngit--pp-abbrev ngit-diff--abbrev-length
                ngit--merge-abbrev ngit-diff--abbrev-length)))
      (when no-abbrev-requested (setq ngit--merge-abbrev 'full)))
    (when (and (memq ngit--ld-merge '(dense combined)) (not ngit--ld-formats) (not no-output))
      (push 'patch ngit--ld-formats))
    (when (and ngit--whatchanged (not ngit--ld-formats) (not no-output))
      (setq raw-requested t)
      (push 'raw ngit--ld-formats))
    (when (or (memq 'name-only ngit--ld-formats) (memq 'name-status ngit--ld-formats))
      (when (or no-output (and (memq 'name-only ngit--ld-formats) (memq 'name-status ngit--ld-formats)))
        (ngit--die "fatal: options '--name-only', '--name-status', '--check', and '-s' cannot be used together"))
      (setq ngit--ld-formats (list (if (memq 'name-only ngit--ld-formats) 'name-only 'name-status))))
    (setq ngit--graph nil)
    (when graph
      (when ngit--rv-reverse
        (ngit--die "fatal: options '--graph' and '--reverse' cannot be used together"))
      (when ngit--rv-no-walk
        (ngit--die "fatal: options '--no-walk' and '--graph' cannot be used together"))
      (ngit-graph-init)
      (unless ngit--rv-topo (setq ngit--rv-topo 'graph))
      (setq ngit--rv-rewrite-parents t))
    (when reflog
      (when (or graph ngit--rv-reverse)
        (ngit--die "fatal: options '%s' and '--walk-reflogs' cannot be used together"
                   (if graph "--graph" "--reverse")))
      (when (or ngit--rv-follow ngit--rv-ancestry ngit--rv-side
                ngit--rv-cherry ngit--rv-boundary ngit--rv-topo ngit--rv-simplify-merges)
        (ngit--die "fatal: cannot combine --walk-reflogs with history-limiting options")))
    (when (and reflog-grep (not reflog))
      (ngit--die "fatal: the option '--grep-reflog' requires '--walk-reflogs'"))
    (when (or grep reflog-grep)
      (setq grep (plist-put grep :mode grep-mode))
      ;; A newline separates patterns.  A wrong one is reported before output.
      (dolist (key '(:author :committer :grep))
        (setq grep (plist-put grep key (cl-mapcan (lambda (p) (split-string p "\n")) (plist-get grep key))))
        (dolist (p (reverse (plist-get grep key)))
          (ngit--grep-hit-p grep p "" (unless (eq key :grep) "header, "))))
      (setq ngit--rv-grep grep))
    (when ngit--pp-mailmap
      (setq ngit--pp-mailmap
            (or (ngit-config-get repo "mailmap.file") (ngit-config-get repo "mailmap.blob")
                (not (ngit-repo-toplevel repo))
                (file-exists-p (expand-file-name ".mailmap" (ngit-repo-toplevel repo))))))
    (when ngit--rv-follow
      (unless (and (= (length paths) 1) (not ngit--ld-full-diff)) (ngit--die "fatal: --follow requires exactly one pathspec")))
    (when paths
      (setq ngit--rv-paths (ngit--log-pathspec repo paths)))
    (when ngit--rv-follow
      (setq ngit--rv-follow
            (if (eq (cdar ngit--rv-paths) 'magic)
                (let ((items (caar ngit--rv-paths)))
                  (unless (= (length items) 1) (ngit--die "fatal: --follow requires exactly one pathspec"))
                  (let ((item (car items)))
                    (when (vectorp item)
                      (dolist (magic '((8 . "attr") (2 . "glob") (3 . "icase")))
                        (when (and (> (length item) (car magic)) (aref item (car magic)))
                          (ngit--die "fatal: pathspec magic not supported by --follow: '%s'"
                                     (cdr magic)))))
                    (when (and (vectorp item) (aref item 1))
                      (setq ngit--rv-follow-state 'literal))
                    (if (vectorp item) (aref item 0) item)))
              (caar ngit--rv-paths))))
    ;; Default revision, unless a revision option was given (even one that
    ;; named no commits).
    (when (and reflog (not seen-rev))
      (when (ngit-rev-head-oid repo) (push "HEAD" reflog-names)))
    (unless (or reflog pending seen-rev)
      (let ((head (ngit-rev-head-oid repo)))
        (if head
            (let ((c (ngit-commit head)))
              (push (cons c 0) pending)
              (push (cons c "HEAD") ngit--log-source-names))
          (let ((raw (ngit-read-ref repo "HEAD")))
            (if (and raw (string-prefix-p "ref: refs/heads/" raw))
                (ngit--die "fatal: your current branch '%s' does not have any commits yet"
                           (substring raw 16))
              (ngit--bad-revision "HEAD"))))))
    ;; revision.c does not prune with --follow: the path changes on the
    ;; way.  Each commit is diffed when its turn comes and hidden when the
    ;; followed path did not change.
    (when ngit--rv-follow
      (setq ngit--rv-paths nil
            ngit--rv-follow-state (or ngit--rv-follow-state 'pattern))
      (require 'ngit-log-diff-options)
      (ngit-log-diff-options--select))
    ;; Format.
    (let* ((spec (cadr fmt))
           (kind (car fmt))
           (pretty nil) (user nil) (terminator nil))
      (cond
       ((null kind) (setq pretty 'medium))
       ((eq kind 'oneline) (setq pretty 'oneline terminator t))
       ((eq kind 'medium) (setq pretty 'medium))
       ((string-prefix-p "format:" spec) (setq user (substring spec 7)))
       ((or (string= spec "") (string-prefix-p "tformat:" spec) (string-search "%" spec))
        (setq user (if (string-prefix-p "tformat:" spec) (substring spec 8) spec) terminator t))
       (t
        (let ((found nil))
          (dolist (name '("raw" "medium" "short" "email" "mboxrd" "fuller" "full" "oneline" "reference"))
            ;; git picks the shortest name the value is a prefix of.
            (when (and (string-prefix-p (downcase spec) name)
                       (or (null found) (< (length name) (length found))))
              (setq found name)))
          (pcase found
            ((or "raw" "medium" "short" "email" "mboxrd" "fuller" "full") (setq pretty (intern found)))
            ("oneline" (setq pretty 'oneline terminator t))
            ("reference" (setq user "%C(auto)%h (%s, %ad)" terminator t)
             (unless date-given (setq date-mode '(short))))
            (_ (ngit--die "fatal: invalid --pretty format: %s" spec))))))
      (when (and (eq pretty 'raw) (not decorate-given)) (setq decorate nil))
      (when (and (eq pretty 'raw) (not abbrev-given) (not (eq kind 'oneline))) (setq abbrev-commit nil))
      (when user
        (if (or (string-search "%d" user) (string-search "%D" user)
                (string-search "%+d" user) (string-search "%-d" user) (string-search "% d" user)
                (string-search "%+D" user) (string-search "%-D" user) (string-search "% D" user))
            (unless decorate (setq decorate 'short))
          (setq decorate nil)))
      (when (or source (and user (string-match-p "%[-+ ]?S" user)))
        (setq ngit--log-sources (make-hash-table :test 'eq))
        (dolist (entry ngit--log-source-names)
          (puthash (car entry) (cdr entry) ngit--log-sources)))
      (when decorate
        (setq ngit--decorate-full (eq decorate 'full))
        (ngit--load-decorations repo))
      (setq ngit--pp-abbrev-format ngit--pp-abbrev)
      (setq ngit--cg-body (or pretty ngit--rv-grep (and user (ngit--format-needs-body user))))
      (let ((commit-abbrev (and abbrev-commit (or ngit--pp-abbrev (ngit-default-abbrev repo))))
            (ngit--reflog-date-given date-given)
            (ngit--reflog-until ngit--rv-min-age)
            (logs (and reflog (ngit-reflog--prepare repo (nreverse reflog-names)))))
        (unless reflog
          (ngit-walk-prepare repo (nreverse pending))
          (ngit--log-parallel-setup))
        (let ((commits nil) (c nil)
              (shown-one (and ngit--log-show-state (aref ngit--log-show-state 0)))
              (missing-newline nil))
          (if ngit--rv-reverse
              (progn
                (while (setq c (ngit-walk-next)) (push c commits))
                (setq c (pop commits)))
            (setq c (if reflog (ngit-reflog--next repo logs reflog-grep)
                      (ngit--log-next repo))))
          (while c
            (let ((entries (if (and (eq ngit--ld-merge 'separate)
                                          (or ngit--ld-formats ngit--ld-selection-only
                                              ngit--whatchanged)
                                          (not (ngit--log-first-parent-diff-p))
                                          (cdr (ngit--c-parents c)))
                                     (ngit--c-parents c) (list nil)))
                  (shown nil))
             ;; get_revision updates the graph once per commit; -m shows the
             ;; commit once per parent behind padding lines.
             (when ngit--graph (ngit-graph-update c))
             (dolist (parent entries)
            (let* ((ngit--ld-parent parent)
                   (ngit-diff--remerge-messages nil)
                   (hex (ngit--c-hex c))
                   (combined (and (memq ngit--ld-merge '(dense combined))
                                  (or ngit--ld-formats ngit--whatchanged)
                                  (cdr (ngit--c-parents c))
                                  (not (ngit--log-first-parent-diff-p))))
                   (pre (and ngit--log-pre (null parent) (gethash c ngit--log-pre)))
                   (changes (if pre (car pre)
                              (and (or ngit--ld-formats ngit--ld-selection-only
                                       ngit--whatchanged)
                                   (ngit--log-changes repo c)))))
              (when (and (or (null parent) changes)
                         (or (not ngit--ld-selection-only) changes combined)
                         (or (not ngit--whatchanged) changes combined))
              (setq shown t)
              ;; show_log
              (when (and shown-one (not terminator))
                (unless (and ngit-diff--zero (not terminator))
                  (unless missing-newline (ngit-graph-show-padding)))
                (ngit--emit (if ngit-diff--zero "\0" "\n")))
              (setq shown-one t)
              (when ngit--log-show-state (aset ngit--log-show-state 0 t))
              (ngit-graph-show-commit)
              (unless (or user (memq pretty '(email mboxrd)))
                (ngit--emit
                 (if ngit--pp-color (ngit-diff-slot 'commit) "")
                 (if (eq pretty 'oneline) "" "commit ")
                 (if (or ngit--graph
                         (not (or ngit--rv-boundary ngit--rv-left-right ngit--rv-cherry))) ""
                   (let ((mark (ngit--revision-mark c)))
                     (if (string= mark "") "" (concat mark " "))))
                 (if commit-abbrev (ngit-abbrev repo hex commit-abbrev) hex)
                 (if print-parents
                     (mapconcat (lambda (p) (concat " " (if commit-abbrev
                                                             (ngit-abbrev repo (ngit--c-hex p) commit-abbrev)
                                                           (ngit--c-hex p))))
                                (ngit--c-parents c) "")
                   "")
                 (if parent
                     (concat " (from " (if commit-abbrev (ngit-abbrev repo (ngit--c-hex parent) commit-abbrev)
                                          (ngit--c-hex parent)) ")") "")
                 (if ngit--pp-color "\e[m" "")
                 (if (and ngit--log-sources (gethash c ngit--log-sources))
                     (concat "\t" (ngit-refname-text (gethash c ngit--log-sources))) "")
                 (if decorate
                     (let ((ngit--pp-auto-color ngit--pp-color)) (ngit-format-decorations repo c " (" ")")) ""))
                (if (eq pretty 'oneline)
                    (ngit--emit " ")
                  (ngit--emit "\n")
                  (ngit-graph-show-oneline)))
              (when show-signature
                (require 'ngit-verify-sign)
                (let ((signature (ngit-sign--show-commit repo hex)))
                  (when signature
                    (let ((newline (and ngit--graph (string-search "\n" signature))))
                      (if newline
                          (progn
                            (ngit--emit (substring signature 0 (1+ newline)))
                            (ngit--graph-prefix-lines (substring signature (1+ newline)))
                            (when (string-suffix-p "\n" signature)
                              (ngit-graph-show-padding)))
                        (ngit--emit signature))))))
              (when (and reflog (not user) (not (memq pretty '(email mboxrd))))
                (ngit-reflog--print repo pretty date-mode))
              (unless (and reflog (eq pretty 'oneline))
                (let* ((notes (and (not user) (or ngit--notes-explicit (not pretty-given))
                                  (ngit--log-notes-block repo c)))
                      (msg (if user (ngit-format-user c user date-mode)
                             (ngit-pretty-builtin c pretty date-mode))))
                 (when (and (not user) (or reflog decorate source))
                   (setq msg (ngit-refname-text msg)))
                 (when notes
                   (setq msg (concat msg (if (eq pretty 'email) "---\n" "") notes)))
                 (setq missing-newline (or (= (length msg) 0)
                                           (/= (aref msg (1- (length msg))) ?\n)))
                 (ngit-graph-show-commit-msg msg)
                 (when (and terminator (not (and user (string= user ""))))
                   (unless missing-newline (ngit-graph-show-padding))
                   (ngit--emit (if ngit-diff--zero "\0" "\n")))))
              (when ngit--rv-lines (ngit-log-line-show repo c))
              (when (and (or changes combined) ngit--ld-formats)
                ;; log_tree_diff_flush: a separator after a verbose header,
                ;; then the diff, each line behind the graph padding.
                (let* ((tag-records (and ngit--graph ngit-diff--zero))
                       (show
                        (lambda (parts)
                          (let ((text (unless tag-records (apply #'concat parts))))
                            (cond (ngit--graph
                                   (if tag-records (ngit--graph-prefix-parts parts)
                                     (when ngit--pp-color (setq text (ngit--color-log-diff text)))
                                     (ngit--graph-prefix-lines text)))
                                  (t
                                   (when ngit--pp-color (setq text (ngit--color-log-diff text)))
                                   (ngit--emit text))))
                          "")))
                  (ngit--collect-output
                   (lambda ()
                     (let ((ngit-diff--tag-machine-records tag-records))
                       (unless (or (and (not combined) (eq pretty 'oneline))
                                   (and user (string= user "")))
                         (let ((separator (if (and combined ngit-diff--zero) "\0" "\n")))
                           (ngit--emit (if (and (not combined) (memq 'stat ngit--ld-formats)
                                                (memq 'patch ngit--ld-formats))
                                           "---" ""))
                           (if (and combined ngit-diff--zero)
                               (ngit-diff--emit-machine-record separator)
                             (ngit--emit separator))))
                       (cond (combined
                              (require 'ngit-show-merge)
                              (ngit--show-merge-diff repo c))
                             ((cdr pre) (ngit--emit (cdr pre)))
                             (t (ngit--emit-log-diff repo changes)))))
                   show)))
              ))
             ;; cmd_log_walk: a commit that was not shown does not count
             ;; against -n (--reverse limits before showing).
             (when (and ngit--whatchanged (not shown) (not ngit--rv-reverse)
                        (>= ngit--rv-max-count 0))
               (setq ngit--rv-max-count (1+ ngit--rv-max-count))))
            (setq c (cond (reflog (ngit-reflog--next repo logs reflog-grep))
                          (ngit--rv-reverse (pop commits))
                          (t (ngit--log-next repo))))))))
    (if ngit--log-diff-options-active (ngit-log-diff-options--status) 0))))))

(defvar ngit--log-pre nil
  "Commit -> (CHANGES . TEXT) precomputed by `ngit--log-next', or nil when
log computes each commit as it shows it.  TEXT is the diff output, or
nil to compute it in place.")

(defvar ngit--log-ahead nil
  "Commits `ngit--log-next' walked and precomputed but has not returned.")

(defvar ngit--log-walk-error nil
  "An error the walk signalled while `ngit--log-next' walked ahead, to
signal again once the commits before it are shown.")

(defconst ngit--log-batch 48
  "Commits `ngit--log-next' walks ahead to compute their diffs in workers.")

(defun ngit--log-single-entry-p (c)
  "Non-nil when log shows commit C once, diffed against its first parent
or nothing (no per-parent or combined merge diff)."
  (or (null (cdr (ngit--c-parents c))) (ngit--log-first-parent-diff-p)
      (not (memq ngit--ld-merge '(separate dense combined)))))

(defun ngit--log-parallel-setup ()
  "Turn on commit-level diffs in workers when they can pay: diff output
that costs (patches or stats), commits shown in walk order, and no
--follow (its changes decide the walk), --graph or --boundary (they read
the walk's state as each commit is shown)."
  (setq ngit-diff--mark-blank-eof ngit--pp-color)
  (setq ngit--log-ahead nil ngit--log-walk-error nil
        ngit--log-pre
        (and (or (memq 'patch ngit--ld-formats) (memq 'stat ngit--ld-formats)
                 (memq 'numstat ngit--ld-formats) (memq 'shortstat ngit--ld-formats))
             (not (eq ngit--ld-merge 'remerge))
             (not ngit--rv-follow) (not ngit--rv-reverse)
             (not (and ngit--ld-moved-settings
                       (car ngit--ld-moved-settings)))
             (not ngit--graph) (not ngit--rv-boundary)
             (not ngit-diff--check) (not ngit-diff--filter)
             (not ngit-diff--pickaxe) (not ngit-diff--rotate-to)
             (not ngit-diff--skip-to)
             ;; Walking ahead would spend -n on commits not shown.
             (not (and ngit--whatchanged (>= ngit--rv-max-count 0)))
             (eq system-type 'gnu/linux)
             (not (eq (ngit-diff--parallel-mode) 'off))
             (make-hash-table :test 'eq))))

(defun ngit--log-chunk-text (repo chunk)
  "Emit, for each (COMMIT . CHANGES) of CHUNK, the length of its diff
output, a newline and the output."
  (let ((ngit-diff--parallel-off t) (ngit--ld-parent nil))
    (dolist (e chunk)
      (let ((text (let ((ngit--out nil))
                    (ngit--emit-log-diff repo (cdr e))
                    (apply #'concat (nreverse ngit--out)))))
        (ngit--emit (number-to-string (length text)) "\n" text)))))

(defun ngit--log-precompute (repo batch)
  "Record the changes of the commits of BATCH in `ngit--log-pre', in walk
order, and their diff output computed in workers, a few consecutive
commits each: a worker then splits a file's blob once for the commit
that adds it and the one before (`ngit-xdiff--split-shared')."
  (clrhash ngit--log-pre)
  (let ((work nil))
    ;; A commit whose changes fail stays out, and so does every later
    ;; one: the main loop computes them in place and fails where a serial
    ;; run does.
    (catch 'ngit--log-stop
      (dolist (c batch)
        (when (ngit--log-single-entry-p c)
          (let ((changes (condition-case nil
                             (let ((ngit--ld-parent nil)) (ngit--log-changes repo c))
                           (error (throw 'ngit--log-stop nil)))))
            (puthash c (cons changes nil) ngit--log-pre)
            (when changes (push (cons c changes) work))))))
    (setq work (nreverse work))
    (when (cdr work)
      (let* ((n (length work)) (size (max 1 (/ (+ n 7) 8))) (chunks nil))
        (while work
          (push (seq-take work size) chunks)
          (setq work (nthcdr size work)))
        (setq chunks (nreverse chunks))
        ;; A failure (in the caller's own share too) leaves every text to
        ;; be computed in place, so errors come where a serial run has them.
        (ngit-diff--helpers-p repo)
        (let ((texts (condition-case nil
                         (let ((ngit-diff--parallel-least 2))
                       (ngit-diff--parallel-texts
                        (lambda (chunk) (ngit--log-chunk-text repo chunk))
                        chunks
                        (lambda ()
                          (dolist (chunk chunks)
                            (dolist (e chunk) (ngit--prewarm-diff-attrs repo (cdr e)))))))
                       (error nil))))
          (when texts
            (let ((i 0))
              (dolist (chunk chunks)
                (let ((data (aref texts i)) (pos 0))
                  (dolist (e chunk)
                    (let* ((nl (string-search "\n" data pos))
                           (len (string-to-number (substring data pos nl))))
                      (setcdr (gethash (car e) ngit--log-pre)
                              (substring data (1+ nl) (+ nl 1 len)))
                      (setq pos (+ nl 1 len)))))
                (setq i (1+ i))))))))))

(defun ngit--log-next (repo)
  "The next commit of the walk, precomputing the diffs of a batch ahead
when `ngit--log-pre' is on."
  (cond (ngit--ld-selection-only
         (ngit-log-diff-options--next-selected repo))
        (ngit--log-ahead (pop ngit--log-ahead))
        (ngit--log-walk-error
         (let ((err ngit--log-walk-error))
           (setq ngit--log-walk-error nil)
           (signal (car err) (cdr err))))
        ((not ngit--log-pre) (ngit-walk-next))
        (t (let ((batch nil) (k 0) c)
             (while (and (< k ngit--log-batch)
                         (setq c (condition-case err (ngit-walk-next)
                                   (error (setq ngit--log-walk-error err) nil))))
               (push c batch)
               (setq k (1+ k)))
             (setq batch (nreverse batch))
             (when batch (ngit--log-precompute repo batch))
             (setq ngit--log-ahead (cdr batch))
             ;; An empty batch ends the walk, or signals its pending error.
             (if (or batch (not ngit--log-walk-error)) (car batch)
               (ngit--log-next repo))))))

(defun ngit--shortlog-with-mailmap (repo args)
  "Load identity mapping only when shortlog is invoked."
  (require 'ngit-mailmap)
  (ngit-mailmap-shortlog repo args))

;; Keep shortlog's existing parser/grouping in ngit-describe; its dispatcher
;; wrapper scopes mapping to the identity accessor, leaving commit objects raw.
(setcdr (assoc "shortlog" ngit--commands) #'ngit--shortlog-with-mailmap)

(provide 'ngit-log)

;;; ngit-log.el ends here
