;;; ngit-match.el --- wildmatch, gitignore and gitattributes -*- lexical-binding: t; -*-

;;; Commentary:

;; A port of git's wildmatch.c (`dowild') and the pattern rules shared by
;; .gitignore and .gitattributes (dir.c `parse_path_pattern',
;; `match_basename', `match_pathname').  Paths and patterns are unibyte
;; strings relative to the work tree.
;;
;; A pattern is a vector [TEXT FLAGS BASE ATTRS]: TEXT without the leading
;; "!" and trailing "/", FLAGS a list of symbols (negative mustbedir nodir
;; literal endswith), BASE the directory of the defining file ("" or
;; "dir/"), ATTRS the parsed attribute assignments (gitattributes only).

;;; Code:

(require 'ngit-config)
(declare-function ngit-index-lookup "ngit-index" (entries path))
(declare-function ngit-read-object "ngit-objects" (repo bin))

;;;; wildmatch

(defsubst ngit--wm-at (s i)
  (if (< i (length s)) (aref s i) 0))

(defun ngit--wm-ascii-fold (text)
  "Fold ASCII uppercase bytes in TEXT for Git's WM_CASEFOLD flag."
  (apply #'string
         (mapcar (lambda (char) (if (and (>= char ?A) (<= char ?Z)) (+ char 32) char))
                 (string-to-list text))))

(defun ngit--wm-ascii-fold-char (char)
  "Fold ASCII uppercase CHAR as Git's `tolower' in wildmatch.c does."
  (if (and (>= char ?A) (<= char ?Z)) (+ char 32) char))

(defun ngit--wm-char-equal (pattern text ignore-case)
  "Compare ordinary wildmatch characters, honoring WM_CASEFOLD."
  (or (= pattern text)
      (and ignore-case
           (= (ngit--wm-ascii-fold-char pattern)
              (ngit--wm-ascii-fold-char text)))))

(defun ngit--wm-range-p (low high char ignore-case)
  "Test CHAR against bracket range LOW..HIGH with Git casefold rules."
  (or (and (<= low char) (<= char high))
      (and ignore-case
           (let ((other (cond ((and (>= char ?A) (<= char ?Z)) (+ char 32))
                              ((and (>= char ?a) (<= char ?z)) (- char 32)))))
             (and other (<= low other) (<= other high))))))

(defun ngit--wm-class-p (name c &optional ignore-case)
  (pcase name
    ("alnum" (or (and (>= c ?0) (<= c ?9)) (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))))
    ("alpha" (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))))
    ("blank" (memq c '(?\s ?\t)))
    ("cntrl" (or (< c 32) (= c 127)))
    ("digit" (and (>= c ?0) (<= c ?9)))
    ("graph" (and (> c 32) (< c 127)))
    ("lower" (or (and (>= c ?a) (<= c ?z))
                  (and ignore-case (>= c ?A) (<= c ?Z))))
    ("print" (and (>= c 32) (< c 127)))
    ("punct" (and (> c 32) (< c 127)
                  (not (or (and (>= c ?0) (<= c ?9)) (and (>= c ?a) (<= c ?z))
                           (and (>= c ?A) (<= c ?Z))))))
    ("space" (memq c '(?\s ?\t ?\n ?\r ?\f ?\v)))
    ("upper" (or (and (>= c ?A) (<= c ?Z))
                  (and ignore-case (>= c ?a) (<= c ?z))))
    ("xdigit" (or (and (>= c ?0) (<= c ?9)) (and (>= c ?a) (<= c ?f)) (and (>= c ?A) (<= c ?F))))
    (_ 'malformed)))

(defun ngit--dowild (pat p text ti pathname &optional ignore-case)
  "Match PAT from P against TEXT from TI.
Return one of `match', `nomatch', `abort-all', `abort-to-starstar'."
  (let ((result nil) (plen (length pat)))
    (while (and (null result) (< p plen))
      (let ((p-ch (aref pat p))
            (t-ch (ngit--wm-at text ti)))
        (if (and (= t-ch 0) (/= p-ch ?*))
            (setq result 'abort-all)
          (cond
           ((= p-ch ??)
            (when (and pathname (= t-ch ?/)) (setq result 'nomatch)))
           ((= p-ch ?*)
            (let ((match-slash nil))
              (setq p (1+ p))
              (if (= (ngit--wm-at pat p) ?*)
                  (let ((prev-p (- p 2)))
                    (while (= (ngit--wm-at pat (1+ p)) ?*) (setq p (1+ p)))
                    (setq p (1+ p))
                    (if (and (or (< prev-p 0) (= (aref pat prev-p) ?/))
                             (let ((c (ngit--wm-at pat p)))
                               (or (= c 0) (= c ?/)
                                   (and (= c ?\\) (= (ngit--wm-at pat (1+ p)) ?/)))))
                        (progn
                          (when (and (= (ngit--wm-at pat p) ?/)
                                     (eq (ngit--dowild pat (1+ p) text ti pathname ignore-case) 'match))
                            (setq result 'match))
                          (setq match-slash t))
                      (setq match-slash (not pathname))))
                (setq match-slash (not pathname)))
              (unless result
                (cond
                 ((= (ngit--wm-at pat p) 0)
                  (setq result (if (and (not match-slash)
                                        (let ((i ti) (found nil))
                                          (while (and (not found) (< i (length text)))
                                            (setq found (= (aref text i) ?/) i (1+ i)))
                                          found))
                                   'nomatch 'match)))
                 ((and (not match-slash) (= (ngit--wm-at pat p) ?/))
                  (let ((i ti))
                    (while (and (< i (length text)) (/= (aref text i) ?/)) (setq i (1+ i)))
                    (if (>= i (length text))
                        (setq result 'nomatch)
                      ;; The slash is consumed by the outer loop.
                      (setq ti i))))
                 (t
                  (let ((done nil))
                    (while (not done)
                      (setq t-ch (ngit--wm-at text ti))
                      (if (= t-ch 0)
                          (setq done t result 'abort-all)
                        (let ((pc (ngit--wm-at pat p)) (fail nil))
                          (unless (memq pc '(?* ?? ?\[ ?\\))
                            (while (and (/= (setq t-ch (ngit--wm-at text ti)) 0)
                                        (or match-slash (/= t-ch ?/))
                                        (not (ngit--wm-char-equal pc t-ch ignore-case)))
                              (setq ti (1+ ti)))
                            (when (not (ngit--wm-char-equal pc t-ch ignore-case))
                              (setq fail t done t
                                    result (if (or match-slash (= t-ch 0))
                                               'abort-all 'abort-to-starstar))))
                          (unless fail
                            (let ((m (ngit--dowild pat p text ti pathname ignore-case)))
                              (cond
                               ((and (not (eq m 'nomatch))
                                     (or (not match-slash) (not (eq m 'abort-to-starstar))))
                                (setq done t result m))
                               ((and (eq m 'nomatch) (not match-slash) (= t-ch ?/))
                                (setq done t result 'abort-to-starstar))
                               (t (setq ti (1+ ti)))))))))))))))
           ((= p-ch ?\[)
            (setq p (1+ p))
            (let* ((pc (ngit--wm-at pat p))
                   (negated nil) (matched nil) (prev 0) (stop nil))
              (when (= pc ?^) (setq pc ?!))
              (when (= pc ?!) (setq negated t p (1+ p) pc (ngit--wm-at pat p)))
              (while (not stop)
                (cond
                 ((= pc 0) (setq result 'abort-all stop t))
                 ((= pc ?\\)
                  (setq p (1+ p) pc (ngit--wm-at pat p))
                  (if (= pc 0) (setq result 'abort-all stop t)
                    (when (= t-ch pc) (setq matched t))))
                 ((and (= pc ?-) (/= prev 0) (/= (ngit--wm-at pat (1+ p)) 0)
                       (/= (ngit--wm-at pat (1+ p)) ?\]))
                  (setq p (1+ p) pc (ngit--wm-at pat p))
                  (when (= pc ?\\) (setq p (1+ p) pc (ngit--wm-at pat p)))
                  (if (= pc 0) (setq result 'abort-all stop t)
                    (when (ngit--wm-range-p prev pc t-ch ignore-case) (setq matched t))
                    (setq pc 0)))
                 ((and (= pc ?\[) (= (ngit--wm-at pat (1+ p)) ?:))
                  (let* ((s (+ p 2)) (q s))
                    (while (and (/= (ngit--wm-at pat q) 0) (/= (aref pat q) ?\]))
                      (setq q (1+ q)))
                    (cond
                     ((= (ngit--wm-at pat q) 0) (setq result 'abort-all stop t))
                     ((or (< (- q s 1) 0) (/= (aref pat (1- q)) ?:))
                      (when (= t-ch ?\[) (setq matched t))
                      (setq pc ?\[))
                     (t
                      (let ((r (ngit--wm-class-p (substring pat s (1- q)) t-ch ignore-case)))
                        (if (eq r 'malformed)
                            (setq result 'abort-all stop t)
                          (when r (setq matched t))
                          (setq p q pc 0)))))))
                 ((= t-ch pc) (setq matched t)))
                (unless stop
                  (setq prev pc p (1+ p) pc (ngit--wm-at pat p))
                  (when (= pc ?\]) (setq stop t))))
              (unless result
                (when (or (eq matched negated) (and pathname (= t-ch ?/)))
                  (setq result 'nomatch)))))
           (t
            (let ((escaped (= p-ch ?\\)))
              (when escaped
                (setq p (1+ p) p-ch (ngit--wm-at pat p)))
              (unless (if (and ignore-case (not escaped))
                          (ngit--wm-char-equal p-ch t-ch t)
                        (= t-ch p-ch))
                (setq result 'nomatch)))))
          (setq p (1+ p) ti (1+ ti)))))
    (or result (if (< ti (length text)) 'nomatch 'match))))

(defun ngit-wildmatch (pattern text &optional pathname ignore-case)
  "Non-nil when PATTERN matches TEXT as Git's `wildmatch' does.
WM-PATHNAME enables pathname rules; IGNORE-CASE requests WM_CASEFOLD."
  (eq (ngit--dowild pattern 0 (if ignore-case (ngit--wm-ascii-fold text) text)
                    0 pathname ignore-case)
      'match))

;;;; Patterns

(defun ngit--glob-special-p (s from)
  (let ((n (length s)) (i from) (found nil))
    (while (and (< i n) (not found))
      (setq found (memq (aref s i) '(?* ?? ?\[ ?\\)) i (1+ i)))
    found))

(defun ngit--trim-trailing-spaces (s)
  (let ((end (length s)) (i 0) (last-keep 0))
    (while (< i end)
      (let ((c (aref s i)))
        (cond ((= c ?\\) (setq i (1+ i)) (setq last-keep (min end (1+ i))))
              ((/= c ?\s) (setq last-keep (1+ i)))))
      (setq i (1+ i)))
    (substring s 0 last-keep)))

(defun ngit-parse-pattern (text base)
  "Parse pattern TEXT defined in directory BASE into a pattern vector."
  (let ((flags nil))
    (when (and (> (length text) 0) (= (aref text 0) ?!))
      (push 'negative flags) (setq text (substring text 1)))
    (when (and (> (length text) 0) (= (aref text (1- (length text))) ?/))
      (push 'mustbedir flags) (setq text (substring text 0 -1)))
    (unless (string-search "/" text) (push 'nodir flags))
    (cond ((not (ngit--glob-special-p text 0)) (push 'literal flags))
          ((and (> (length text) 0) (= (aref text 0) ?*)
                (not (ngit--glob-special-p text 1)))
           (push 'endswith flags)))
    (vector text flags base nil)))

(defun ngit-pattern-match-p (pat path basename-start isdir)
  "Non-nil when pattern PAT matches PATH (BASENAME-START is its offset)."
  (let ((text (aref pat 0)) (flags (aref pat 1)))
    (and (or isdir (not (memq 'mustbedir flags)))
         (if (memq 'nodir flags)
             (let ((base (if (= basename-start 0) path (substring path basename-start))))
               (cond ((memq 'literal flags) (string= text base))
                     ((memq 'endswith flags) (string-suffix-p (substring text 1) base))
                     (t (ngit-wildmatch text base nil))))
           (let* ((pbase (aref pat 2))
                  (text (if (and (> (length text) 0) (= (aref text 0) ?/))
                            (substring text 1)
                          text)))
             (and (> (length path) (length pbase))
                  (string= pbase (substring path 0 (length pbase)))
                  (let ((name (substring path (length pbase))))
                    (if (memq 'literal flags)
                        (string= text name)
                      (ngit-wildmatch text name t)))))))))

(defun ngit--pattern-lines (data)
  "Split file DATA into lines with CR stripped, skipping blanks/comments."
  (let ((lines nil))
    (dolist (l (split-string data "\n"))
      (when (string-suffix-p "\r" l) (setq l (substring l 0 -1)))
      (unless (or (string= l "") (= (aref l 0) ?#))
        (push l lines)))
    (nreverse lines)))

;;;; gitignore

(defun ngit--worktree-nofollow-p (path name)
  "Reject a worktree symlink PATH with Git's nofollow diagnostic for NAME."
  (if (file-symlink-p path)
      (progn
        (ngit-native-write-stderr
         (concat "warning: unable to access '" (decode-coding-string name 'utf-8)
                 "': Too many levels of symbolic links\n"))
        nil)
    t))

(defun ngit--read-worktree-file (path name)
  "Read PATH atomically without following a symlink, diagnosing NAME.
The descriptor is private; a rename between lstat and open cannot redirect
attribute or ignore reads to the target of a symlink."
  (if (ngit-windows-p)
      (ngit-win-read-nofollow path)
   (let* ((bytes (encode-coding-string path 'utf-8))
         (address (nl-ffi-memory-address (ngit-native--buffer 3 (1+ (length bytes))))))
    (ptr-write-bytes address bytes)
    (ptr-write-u8 address (length bytes) 0)
    (let ((descriptor (syscall-direct ngit-native--sys-open address
                                      (logior ngit-native--o-rdonly-cloexec #o400000)
                                      0 0 0 0)))
      (if (< descriptor 0)
          (progn
            (when (= descriptor -40)
              (ngit-native-write-stderr
               (concat "warning: unable to access '" (decode-coding-string name 'utf-8)
                       "': Too many levels of symbolic links\n")))
            nil)
        (unwind-protect
            (let ((buffer (nl-ffi-memory-address (ngit-native--buffer 0 65536)))
                  parts done)
              (while (not done)
                (let ((size (syscall-direct 0 descriptor buffer 65536 0 0 0)))
                  (if (<= size 0) (setq done t)
                    (push (ptr-read-bytes buffer size) parts))))
              (apply #'concat (nreverse parts)))
          (syscall-direct ngit-native--sys-close descriptor 0 0 0 0 0)))))))

(defvar ngit-ignore-sparse nil
  "(REPO . ENTRIES) of the sparse checkout whose index was read, or nil.
It is where the .gitignore files the checkout leaves out are read from.")

(defun ngit-ignore--parse (data base)
  "Return the patterns of the ignore file text DATA, last line first."
  (let ((pats nil))
    (dolist (l (ngit--pattern-lines data))
      (let ((l (ngit--trim-trailing-spaces l)))
        (unless (string= l "")
          (push (ngit-parse-pattern l base) pats))))
    pats))

(defun ngit-ignore--from-index (path base)
  "Return the patterns of BASE's .gitignore when it is skip-worktree.
PATH is where the file would be; nil for another repository's."
  (let* ((repo (car ngit-ignore-sparse))
         (name (concat base ".gitignore"))
         (entry (and (equal path (concat (file-name-as-directory (ngit-repo-toplevel repo))
                                         (decode-coding-string name 'utf-8)))
                     (ngit-index-lookup (cdr ngit-ignore-sparse) name))))
    (when (and entry (memq 'skip-worktree (aref entry 5)))
      (ngit-ignore--parse (cdr (ngit-read-object repo (aref entry 1))) base))))

(defun ngit-read-ignore-file (path base &optional nofollow)
  "Return the patterns of ignore file PATH, last line first."
  (if (and (or (not nofollow)
               (ngit--worktree-nofollow-p path (concat base ".gitignore")))
           (file-regular-p path))
      (ngit-ignore--parse
       (if nofollow (or (ngit--read-worktree-file path (concat base ".gitignore")) "")
         (ngit--read-file path))
       base)
    ;; NOFOLLOW marks the per-directory files, the only ones git looks up.
    (and ngit-ignore-sparse nofollow (not (file-exists-p path))
         (ngit-ignore--from-index path base))))

(defun ngit-ignore-global-patterns (repo)
  "Return the info/exclude and core.excludesFile pattern lists, in check order."
  (let* ((xf (ngit-config-get repo "core.excludesfile"))
         (xdg (getenv "XDG_CONFIG_HOME"))
         (xf (cond ((stringp xf) (expand-file-name xf))
                   (t (expand-file-name "git/ignore"
                                        (if (and xdg (not (string= xdg ""))) xdg
                                          (expand-file-name ".config" (getenv "HOME"))))))))
    (delq nil
          (mapcar (lambda (pats) (and pats (ngit-compile-ignore pats)))
                  (list (ngit-read-ignore-file
                         (expand-file-name "info/exclude" (ngit-repo-commondir repo)) "")
                        (ngit-read-ignore-file xf ""))))))

(defun ngit-compile-ignore (pats)
  "Index pattern list PATS (last line first) for fast matching.
Matching every pattern costs ~1 ms each in NeLisp, so patterns are
bucketed: literal basenames and \"*SUFFIX\" basenames by hash, slash
patterns by their literal first component; the rest are tried in turn.
Slash patterns whose first component is a glob (\"**/x/y\") are
bucketed by a literal last component instead.
Return [LITERALS SUFFIXES FIRST-COMPONENT OTHERS HAS-SLASH BASE
LAST-COMPONENT], each bucket holding (INDEX . PATTERN) with higher INDEX
for later lines."
  (let ((lit (make-hash-table :test 'equal))
        (lastc (make-hash-table :test 'equal))
        (suffixes nil)
        (comp (make-hash-table :test 'equal))
        (others nil) (has-slash nil) (base "")
        (idx (length pats)))
    (dolist (p pats)
      (let* ((text (aref p 0)) (flags (aref p 1)) (item (cons idx p)))
        (setq base (aref p 2))
        (cond
         ((and (memq 'nodir flags) (memq 'literal flags))
          (push item (gethash text lit)))
         ((and (memq 'nodir flags) (memq 'endswith flags))
          (let* ((suf (substring text 1))
                 (slot (or (assq (length suf) suffixes)
                           (car (push (cons (length suf) (make-hash-table :test 'equal))
                                      suffixes)))))
            (push item (gethash suf (cdr slot)))))
         ((memq 'nodir flags) (push item others))
         (t
          (setq has-slash t)
          (let* ((tx (if (and (> (length text) 0) (= (aref text 0) ?/)) (substring text 1) text))
                 (slash (string-search "/" tx))
                 (first (and slash (substring tx 0 slash))))
            (if (and first (not (ngit--glob-special-p first 0)))
                (push item (gethash first comp))
              (let* ((ls (let ((i (1- (length tx)))) (while (and (>= i 0) (/= (aref tx i) ?/)) (setq i (1- i))) i))
                     (last (substring tx (1+ ls))))
                (if (and (> (length last) 0) (not (ngit--glob-special-p last 0)))
                    (push item (gethash last lastc))
                  (push item others))))))))
      (setq idx (1- idx)))
    (vector lit suffixes comp others has-slash base lastc)))

(defun ngit--compiled-match (m path bstart isdir)
  "Return the matching pattern of highest index in compiled list M, or nil."
  (let* ((basename (if (= bstart 0) path (substring path bstart)))
         (blen (length basename))
         (cands (append (gethash basename (aref m 0)) (gethash basename (aref m 6)))))
    (dolist (s (aref m 1))
      (when (>= blen (car s))
        (setq cands (append (gethash (substring basename (- blen (car s))) (cdr s)) cands))))
    (when (aref m 4)
      (let* ((base (aref m 5))
             (rel (if (string= base "") path
                    (and (> (length path) (length base))
                         (string= base (substring path 0 (length base)))
                         (substring path (length base)))))
             (slash (and rel (let ((i 0) (n (length rel)))
                               (while (and (< i n) (/= (aref rel i) ?/)) (setq i (1+ i)))
                               (and (< i n) i)))))
        (when slash
          (setq cands (append (gethash (substring rel 0 slash) (aref m 2)) cands)))))
    (let ((best nil))
      (dolist (c cands)
        (when (and (or (null best) (> (car c) (car best)))
                   (ngit-pattern-match-p (cdr c) path bstart isdir))
          (setq best c)))
      (dolist (c (aref m 3))
        (when (and (or (null best) (> (car c) (car best)))
                   (ngit-pattern-match-p (cdr c) path bstart isdir))
          (setq best c)))
      (cdr best))))

(defun ngit-excluded-p (stack path basename-start isdir)
  "Non-nil when PATH is ignored.  STACK is a list of compiled pattern
lists (see `ngit-compile-ignore') in check order: deepest .gitignore
first, then info/exclude and core.excludesFile."
  (let ((found nil))
    (while (and stack (not found))
      (setq found (ngit--compiled-match (car stack) path basename-start isdir)
            stack (cdr stack)))
    (and found (not (memq 'negative (aref found 1))))))

;;;; gitattributes

(defconst ngit--attr-macros '(("binary" . (("diff" . unset) ("merge" . unset) ("text" . unset))))
  "Built-in attribute macros.")

(defconst ngit--conversion-attrs '("filter" "ident" "working-tree-encoding"))

(autoload 'ngit--parse-attr-data "ngit-attr-parse")
(autoload 'ngit--attr-unquote "ngit-attr-parse")
(autoload 'ngit--attr-name-p "ngit-attr-parse")

(defun ngit-read-attr-file (path base)
  "Read rules and macros from PATH."
  (when (file-regular-p path)
    (ngit--parse-attr-data (ngit--read-file path) base path)))

(defvar ngit--attr-index-only nil)
(defvar ngit--attr-source-tree nil
  "Tree object used by check-attr --source, when non-nil.")

(defun ngit--attr-source-object (repo tree path)
  "Return the source tree's object at PATH, traversing binary object IDs."
  (let ((current tree) (parts (split-string path "/")) entry)
    (while (and current parts)
      (let* ((obj (ngit-read-object repo current))
             (part (pop parts)))
        (setq entry (and (eq (car obj) 'tree)
                         (seq-find (lambda (e) (string= (nth 1 e) part))
                                   (ngit-parse-tree (cdr obj)))))
        (setq current (and entry (nth 2 entry))))
      (when (null entry) (setq current nil)))
    (and current (null parts) (ngit-read-object repo current))))

(defvar ngit--attr-worktree-overlay nil
  "Virtual worktree attributes for an operation that prepares changes in memory.")
(defvar ngit--attr-worktree-overlay-cache nil)

(defun ngit--read-worktree-attr-file (repo base)
  "Read BASE's .gitattributes, falling back to the index when absent.
An existing empty file must override the index just like any other file."
  (let* ((name (concat base ".gitattributes"))
         (overlay (and ngit--attr-worktree-overlay (gethash name ngit--attr-worktree-overlay)))
         (top (ngit-repo-toplevel repo))
         (path (and top (expand-file-name (decode-coding-string name 'utf-8) top))))
    (cond
     ((and overlay (not ngit--attr-index-only))
      (ngit--parse-attr-data overlay base name))
     ((and (not ngit--attr-index-only) path (ngit--worktree-nofollow-p path name)
             (or (file-regular-p path)
                 ;; Git opens a directory as an empty attribute source.
                 (file-directory-p path)))
        (when (file-regular-p path)
          (let ((data (ngit--read-worktree-file path name)))
            (if data (ngit--parse-attr-data data base name)
              ;; An open-time symlink race uses the same index fallback.
              (ngit--read-index-attr-file repo name base)))))
     ((or top ngit--attr-index-only)
      (ngit--read-index-attr-file repo name base)))))

(defvar ngit--attr-index-entries nil
  "When non-nil, the sorted index entries attribute lookups fall back to.
Bound by commit to the entries it has just written, so its summary does
not read the new index file again (~8 ms on 2,441 entries).")

(defvar ngit--attr-skip-index nil
  "Non-nil when attribute lookups must not fall back to the index.
Git reads attribute files from the index only when the command has
loaded it; log, show and diff between two trees never do, so a
.gitattributes that is staged but absent from the work tree does not
apply to them.  This also spares them reading the index.")

(defun ngit--read-index-attr-file (repo name base)
  "Read NAME's attribute blob from the index, with directory BASE."
  (require 'ngit-index)
  (unless ngit--attr-skip-index
  (let* ((entries (or ngit--attr-index-entries (ngit-index-entries repo)))
         (pos (ngit-index-find entries name)) (entry nil))
    ;; Git reads ours while the attribute file is unmerged.  Never
    ;; use the base or theirs when stage 0 and stage 2 are absent.
    (while (and (not entry) (< pos (length entries))
                (string= name (aref (aref entries pos) 0)))
      (when (memq (aref (aref entries pos) 3) '(0 2))
        (setq entry (aref entries pos)))
      (setq pos (1+ pos)))
    (when entry
      (let ((object (ngit-read-object repo (aref entry 1))))
        ;; read_blob_data_from_index checks object type, not entry mode.
        (when (eq (car object) 'blob)
          (ngit--parse-attr-data (cdr object) base name)))))))

(defun ngit--attr-global-file (repo)
  (let ((file (ngit-config-get repo "core.attributesfile"))
        (xdg (getenv "XDG_CONFIG_HOME")))
    (if (stringp file) (expand-file-name file)
      (expand-file-name "git/attributes"
                        (if (and xdg (not (string= xdg ""))) xdg
                          (expand-file-name ".config" (getenv "HOME")))))))

(defconst ngit--attr-builtin-names '("binary" "diff" "merge" "text"))
(defconst ngit--attr-empty-stack
  (vector nil ngit--attr-macros ngit--attr-builtin-names nil nil))

(defun ngit--attr-make-stack (info root global)
  (if (not (or info root global)) ngit--attr-empty-stack
    (let* ((sources (list info root global))
           (macros (append (and info (aref info 1)) (and root (aref root 1))
                           (and global (aref global 1)) ngit--attr-macros))
           (names (delete-dups (append ngit--attr-builtin-names
                                        (and global (aref global 2))
                                        (and root (aref root 2))
                                        (and info (copy-sequence (aref info 2)))))))
      (vector sources macros names
              (seq-some (lambda (name) (member name names)) ngit--conversion-attrs)
              (delq nil (mapcar (lambda (source) (and source (aref source 3)))
                                (list global root info)))))))

(defun ngit--attr-extend-stack (parent own)
  (if (null own) parent
    (let* ((sources (aref parent 0))
           (own-names (aref own 2)))
      (vector (cons (car sources) (cons own (cdr sources)))
              (aref parent 1)
              (delete-dups (append (aref parent 2) (copy-sequence own-names)))
              (or (aref parent 3)
                  (seq-some (lambda (name) (member name own-names)) ngit--conversion-attrs))
              (if (aref own 3)
                  (append (aref parent 4) (list (aref own 3)))
                (aref parent 4))))))

(defun ngit--attr-source-tree-from-env (repo)
  "Resolve GIT_ATTR_SOURCE to a tree, or fail as Git does."
  (let ((source (getenv "GIT_ATTR_SOURCE")))
    (when (and source (not (string= source "")))
      (let* ((hex (condition-case nil (ngit-rev-parse repo source) (error nil)))
             (tree (and hex (condition-case nil
                                (ngit-rev-lookup-tree repo hex) (error nil)))))
        (unless tree (ngit--die "fatal: bad --attr-source or GIT_ATTR_SOURCE"))
        (if (= (length tree) ngit-hash-hex) (ngit-unhex tree) tree)))))

(defun ngit-attr-stack (repo dir)
  "Return the attribute stack for DIR, cached per directory."
  (let ((ngit--attr-source-tree
         (or ngit--attr-source-tree (ngit--attr-source-tree-from-env repo)))
        (cache (or ngit--attr-worktree-overlay-cache
                   (aref repo 7) (aset repo 7 (make-hash-table :test 'equal))))
        (key (cond (ngit--attr-index-only (cons 'index-only dir))
                   (ngit--attr-skip-index (cons 'skip-index dir))
                   (t dir))))
    (or (gethash key cache)
        (puthash
         key
         (if ngit--attr-source-tree
             (let* ((global (ngit-read-attr-file (ngit--attr-global-file repo) ""))
                    (info (ngit-read-attr-file
                           (expand-file-name "info/attributes" (ngit-repo-commondir repo)) ""))
                    (name (concat dir ".gitattributes"))
                    (object (ngit--attr-source-object repo ngit--attr-source-tree name))
                    (root (and object (eq (car object) 'blob)
                               (ngit--parse-attr-data (cdr object) dir name))))
               (if (string= dir "") (ngit--attr-make-stack info root global)
                 (ngit--attr-extend-stack (ngit-attr-stack repo
                                      (or (file-name-directory (substring dir 0 -1)) "")) root)))
           (if (string= dir "")
               (let* ((global (ngit-read-attr-file (ngit--attr-global-file repo) ""))
                      (root (ngit--read-worktree-attr-file repo ""))
                      (info (ngit-read-attr-file
                             (expand-file-name "info/attributes" (ngit-repo-commondir repo)) "")))
                 (ngit--attr-make-stack info root global))
             (let* ((parent-dir (or (file-name-directory (substring dir 0 -1)) ""))
                    (parent (ngit-attr-stack repo parent-dir)))
               (ngit--attr-extend-stack parent (ngit--read-worktree-attr-file repo dir)))))
         cache))))

(defun ngit--attr-fill (state result macros)
  (let ((slot (assoc (car state) result)))
    (when (and slot (null (cdr slot)))
      (setcdr slot (cdr state))
      (when (eq (cdr state) 'set)
        (dolist (expanded (cdr (assoc (car state) macros)))
          (ngit--attr-fill expanded result macros))))))

(defun ngit--attr-resolve (stack path basename names &optional directory)
  (let* ((macros (aref stack 1))
         (all (eq names 'all))
         (names (if all (aref stack 2) names))
         (requested (mapcar (lambda (name) (cons name nil)) names))
         (result requested))
    (unless all
      (dolist (macro macros)
        (unless (assoc (car macro) result)
          (push (cons (car macro) nil) result))))
    (catch 'done
      (dolist (source (aref stack 0))
        (when source
          (dolist (pat (aref source 0))
            (when (ngit-pattern-match-p pat path basename directory)
              (dolist (state (aref pat 3)) (ngit--attr-fill state result macros))
              (unless (rassq nil requested) (throw 'done nil)))))))
    (if all
        (seq-filter (lambda (slot) (and (cdr slot) (not (eq (cdr slot) 'unspecified)))) requested)
      (dolist (slot requested)
        (unless (cdr slot) (setcdr slot 'unspecified)))
      requested)))

(defvar ngit-attr-diagnostic-context nil
  "An identity table for diagnostics in a second attribute lookup context.")

(defun ngit--attrs (stack-reader repo path names)
  (let* ((slash (ngit--attr-basename-start path))
         (stack (funcall stack-reader repo (if (= slash 0) "" (substring path 0 slash)))))
    (when ngit-attr-diagnostic-context
      (dolist (messages (aref stack 4))
        (unless (gethash messages ngit-attr-diagnostic-context)
          (puthash messages t ngit-attr-diagnostic-context)
          (dolist (message messages)
            (ngit-native-write-stderr message)))))
    (ngit--attr-resolve stack path slash names)))

(defun ngit--attr-basename-start (path)
  (let ((start 0) slash)
    (while (setq slash (string-search "/" path start)) (setq start (1+ slash)))
    start))

(defun ngit-attrs (repo path names)
  "Return the states of NAMES for PATH, or all assigned attributes for `all'."
  (ngit--attrs #'ngit-attr-stack repo path names))

(provide 'ngit-match)

;;; ngit-match.el ends here
