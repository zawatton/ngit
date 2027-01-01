;;; ngit-update-index.el --- explicit index updates -*- lexical-binding: t; -*-

;; Refresh follows read-cache.c: stat-only refresh verifies clean content
;; without staging it, and reports entries needing a content update.

(require 'ngit-add)
(require 'ngit-changes)
(require 'ngit-cli)
(require 'ngit-index-ext)
(require 'ngit-merge-tree)

(defun ngit-update-index--path-error (path reason)
  "Report REASON for a failed update of PATH."
  (ngit--die "error: %s: %s\nfatal: Unable to process path %s" path reason path))

(defvar ngit-update-index--write 'write
  "`write' to store new blobs, nil under --info-only.")

(defun ngit-update-index--blob (repo index old path st mode)
  "Return PATH's index object name, reusing OLD when ie_match_stat is clean."
  (let* ((pos (and old (= (aref old 3) 0) (= (aref old 2) mode)
                   (not (memq 'ita (aref old 5))) (aref old 4)))
         (cached (and pos (aref old 1))))
    (cond
     ((and cached (ngit--stat-clean-p index old st)) cached)
     ((and cached (ngit--stat-match-p (aref index 1) pos st))
      ;; ie_match_stat checks racily clean content without diagnostics.
      (let* ((link (= mode ngit-mode-symlink))
             (raw (if link (ngit-wt-readlink path) (ngit-wt-read path (aref st 2))))
             (data (if link raw (ngit-convert-to-git repo path raw))))
        (cond
         ((equal cached (ngit-hash-blob data)) cached)
         ((not ngit-update-index--write) (ngit-hash-blob data))
         (t (ngit-write-object
             repo "blob"
             (if link raw (ngit-convert-to-git repo path raw 'write)))))))
     ((not ngit-update-index--write)
      (ngit-hash-blob (ngit-wt-content repo path st nil)))
     (t (ngit-write-object repo "blob" (ngit-wt-content repo path st 'write))))))

(defun ngit-update-index--entry (repo index old path st filemode chmod)
  "Stage PATH from ST, honoring the old mode and the explicit CHMOD."
  (let* ((mode (ngit-wt-mode st))
         (type (logand (aref st 0) ngit-s-ifmt))
         (stat (ngit-wt-stat-block mode))
         (bin (cond ((= type ngit-s-ifdir)
                     (setq mode ngit-mode-gitlink)
                     (or (ngit--gitlink-head repo path)
                         (ngit-update-index--path-error
                          path "is a directory - add individual files instead")))
                    ((memq type (list ngit-s-ifreg ngit-s-iflnk))
                     (when (and old (not filemode) (= type ngit-s-ifreg)
                                (= (logand (aref old 2) #o170000) #o100000))
                       (setq mode (aref old 2)))
                     (ngit-update-index--blob repo index old path st mode))
                    (t (ngit-update-index--path-error path "unsupported file type")))))
    (when (and chmod (/= type ngit-s-ifreg))
      (ngit--die "fatal: git update-index: cannot chmod %cx '%s'" chmod path))
    (setq mode (ngit--chmod-mode mode chmod))
    (ngit-make-entry path bin mode
                     (concat (substring stat 0 24) (ngit--be32-bytes mode)
                             (substring stat 28)))))

(defun ngit-update-index--conflict-p (entries path)
  "Return non-nil if adding PATH would replace a directory or its ancestor."
  (or (ngit-index-dir-p entries (concat path "/"))
      (let ((start 0) slash conflict)
        (while (and (not conflict) (setq slash (ngit--byte-pos path ?/ start)))
          (setq conflict (ngit-index-lookup entries (substring path 0 slash))
                start (1+ slash)))
        conflict)))

(defun ngit-update-index--check-leading-path (path)
  "Reject a PATH whose leading components include a symbolic link."
  (let ((start 0) slash)
    (while (setq slash (ngit--byte-pos path ?/ start))
      (let ((st (ngit-wt-lstat (substring path 0 slash))))
        (when (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-iflnk))
          (ngit--die "error: '%s' is beyond a symbolic link\nfatal: Unable to process path %s"
                     path path)))
      (setq start (1+ slash)))))

(defun ngit-update-index--drop (entries root path)
  "Remove every stage of PATH from ENTRIES."
  (if (not (ngit-index-lookup entries path))
      entries
    (let ((dropped (make-hash-table :test 'equal)))
      (puthash path t dropped)
      (when root (ngit-ct-invalidate root path))
      (ngit-index-overlay entries nil dropped))))

(defun ngit-update-index--put (entries entry)
  "Add ENTRY to ENTRIES, keeping the other stages of its path.
Entries in the way of ENTRY's path are replaced."
  (let* ((name (aref entry 0))
         (stage (aref entry 3))
         (i (ngit-index-find entries name))
         (keep nil))
    (while (and (< i (length entries)) (string= name (aref (aref entries i) 0)))
      (let* ((old (aref entries i)) (s (aref old 3)))
        (unless (or (= s stage) (= s 0) (= stage 0)) (push old keep)))
      (setq i (1+ i)))
    (let* ((out (ngit-index-overlay entries (list entry) nil))
           (at (ngit-index-find out name)))
      (if (null keep) out
        (vconcat (substring out 0 at)
                 (sort (cons entry keep) (lambda (a b) (< (aref a 3) (aref b 3))))
                 (substring out (1+ at)))))))

(defun ngit-update-index--verify-path (path)
  (not (or (string= path "") (string-prefix-p "/" path) (string-suffix-p "/" path)
           (seq-some (lambda (part) (member (downcase part) '("" "." ".." ".git")))
                     (split-string path "/")))))

(defun ngit-update-index--path (repo index entries root path flags)
  "Apply a working-tree update of PATH under FLAGS; return the new entries."
  ;; Check the leading directories first: the stat block of the new
  ;; entry comes from the last lstat.
  (ngit-update-index--check-leading-path path)
  (let* ((st (ngit-wt-lstat path))
         (old (ngit-index-lookup entries path))
         (chmod (plist-get flags :chmod)))
    (cond
     ((and old (memq 'skip-worktree (aref old 5)))
      (if (and (plist-get flags :remove) (not (plist-get flags :ignore-skip)))
          (ngit-update-index--drop entries root path)
        entries))
     ((not st)
      (unless (plist-get flags :remove)
        (ngit-update-index--path-error path "does not exist and --remove not passed"))
      (ngit-update-index--drop entries root path))
     (t
      (let ((entry (ngit-update-index--entry repo index old path st
                                             (plist-get flags :filemode) chmod)))
        (unless (or old (plist-get flags :add))
          (ngit-update-index--path-error
           path "cannot add to the index - missing --add option?"))
        (when (and (not (plist-get flags :replace))
                   (ngit-update-index--conflict-p entries path))
          (ngit-native-write-stderr
           (format "error: '%s' appears as both a file and as a directory\n" path))
          (ngit-update-index--path-error path "cannot add to the index - missing --add option?"))
        (when root (ngit-ct-invalidate root path))
        (ngit-index-overlay entries (list entry) nil))))))

(defun ngit-update-index--raw-valid-p (index entry)
  (let ((pos (aref entry 4)))
    (and pos (>= (aref (aref index 1) (+ pos 40 ngit-hash-raw)) 128))))

(defun ngit-update-index--refresh (repo index entries flags really)
  "Refresh ENTRIES against the work tree and return (ENTRIES . STATUS).
REALLY checks the entries marked assume-unchanged too."
  (let* ((assumed (lambda (entry)
                    (or (memq 'assume-unchanged (aref entry 5))
                        (ngit-update-index--raw-valid-p index entry))))
         ;; Give the entries fresh objects without the assume-unchanged bit.
         (eligible
          (vconcat
           (delq nil
                 (mapcar
                  (lambda (entry)
                    (cond
                     ((and (plist-get flags :ignore-submodules)
                           (= (aref entry 2) ngit-mode-gitlink))
                      nil)
                     ((not (funcall assumed entry)) entry)
                     ((not really) nil)
                     (t (ngit-make-entry
                         (aref entry 0) (aref entry 1) (aref entry 2)
                         (substring (aref index 1) (aref entry 4) (+ (aref entry 4) 40))
                         (delq 'assume-unchanged (copy-sequence (aref entry 5)))))))
                  (append entries nil)))))
         (changes (ngit-wt-changes repo nil t eligible))
         (blocked (make-hash-table :test 'equal))
         (out entries)
         (status 0))
    (dolist (change changes)
      (let ((path (aref change 0)))
        (puthash path t blocked)
        (cond ((= (aref change 1) ?U)
               (unless (plist-get flags :unmerged)
                 (ngit--emit path ": needs merge\n")
                 (setq status 1)))
              ((and (plist-get flags :ignore-missing) (not (ngit-wt-lstat path))))
              ((not (plist-get flags :quiet))
               (ngit--emit path ": needs update\n")
               (setq status 1)))))
    (dotimes (i (length entries))
      (let* ((entry (aref entries i))
             (path (aref entry 0))
             (valid (funcall assumed entry)))
        (when (and really valid (gethash path blocked) (aref entry 4)
                   (ngit-wt-lstat path))
          (when (eq out entries) (setq out (copy-sequence entries)))
          (aset out i (ngit-make-entry
                       path (aref entry 1) (aref entry 2)
                       (substring (aref index 1) (aref entry 4) (+ (aref entry 4) 40))
                       (delq 'assume-unchanged (copy-sequence (aref entry 5))))))
        (unless (or (gethash path blocked)
                    (> (aref entry 3) 0)
                    (and valid (not really))
                    (and (plist-get flags :ignore-submodules)
                         (= (aref entry 2) ngit-mode-gitlink))
                    (memq 'skip-worktree (aref entry 5)))
          (let ((st (ngit-entry-lstat index entry)))
            (when (and st (not (ngit--stat-clean-p index entry st)))
              (when (eq out entries) (setq out (copy-sequence entries)))
              (aset out i (ngit-make-entry
                           path (aref entry 1) (aref entry 2)
                           (ngit-wt-stat-block (aref entry 2))
                           (if (and valid (not (memq 'assume-unchanged (aref entry 5))))
                               (cons 'assume-unchanged (aref entry 5))
                             (aref entry 5)))))))))
    (cons out status)))

(defun ngit-update-index--cacheinfo-add (entries root path number oid stage flags)
  "Install mode NUMBER and object OID (hex) for PATH at STAGE."
  (let ((mode (cond ((= (logand number #o170000) #o100000)
                     (if (= 0 (logand number #o100)) #o100644 #o100755))
                    ((= (logand number #o170000) #o120000) #o120000)
                    (t #o160000))))
    (unless (or (plist-get flags :add) (ngit-index-lookup entries path))
      (ngit--die "error: %s: cannot add to the index - missing --add option?\nfatal: git update-index: --cacheinfo cannot add %s"
                 path path))
    (when (and (not (plist-get flags :replace))
               (ngit-update-index--conflict-p entries path))
      (ngit--die "error: '%s' appears as both a file and as a directory\nerror: %s: cannot add to the index - missing --add option?\nfatal: git update-index: --cacheinfo cannot add %s"
                 path path path))
    (when root (ngit-ct-invalidate root path))
    (let ((entry (ngit-make-entry path (ngit-unhex oid) mode
                                  (concat (make-string 24 0) (ngit--be32-bytes mode)
                                          (make-string 12 0)))))
      (aset entry 3 stage)
      (ngit-update-index--put entries entry))))

(defun ngit-update-index--cacheinfo (entries root args flags)
  "Install an explicit mode, object and path from ARGS.
Return (ENTRIES PATH . UNUSED-ARGS)."
  (let ((first (pop args)) mode oid name)
    (cond
     ((and first (string-match "\\`\\([0-7]+\\),\\([^,]*\\),\\(.*\\)\\'" first))
      (setq mode (match-string 1 first) oid (match-string 2 first) name (match-string 3 first)))
     (first (setq mode first oid (pop args) name (pop args))))
    (unless (and mode (string-match-p "\\`[0-7]+\\'" mode)
                 oid (ngit-hex-p oid ngit-hash-hex) name)
      (ngit--die-with 129 "error: option 'cacheinfo' expects <mode>,<sha1>,<path>"))
    (let ((path (encode-coding-string name 'utf-8)))
      (unless (ngit-update-index--verify-path path)
        (ngit--die "error: Invalid path '%s'\nfatal: git update-index: --cacheinfo cannot add %s"
                   path path))
      (cons (ngit-update-index--cacheinfo-add entries root path (string-to-number mode 8)
                                             oid 0 flags)
            (cons path args)))))

(defun ngit-update-index--unquote (line)
  "Undo C-style quoting of LINE."
  (if (not (and (> (length line) 1) (eq (aref line 0) ?\")))
      line
    (let ((i 1) (n (length line)) (out nil) (done nil))
      (while (and (not done) (< i n))
        (let ((c (aref line i)))
          (cond
           ((eq c ?\") (setq done t))
           ((eq c ?\\)
            (setq i (1+ i))
            (let ((e (and (< i n) (aref line i))))
              (cond
               ((and e (<= ?0 e ?7) (< (+ i 2) n))
                (push (string-to-number (substring line i (+ i 3)) 8) out)
                (setq i (+ i 2)))
               ((assq e '((?a . 7) (?b . 8) (?f . 12) (?n . 10) (?r . 13) (?t . 9)
                          (?v . 11) (?\\ . ?\\) (?\" . ?\")))
                (push (cdr (assq e '((?a . 7) (?b . 8) (?f . 12) (?n . 10) (?r . 13)
                                     (?t . 9) (?v . 11) (?\\ . ?\\) (?\" . ?\"))))
                      out))
               (t (ngit--die "fatal: line is badly quoted")))))
           (t (push c out))))
        (setq i (1+ i)))
      (unless (and done (= i n)) (ngit--die "fatal: line is badly quoted"))
      (apply #'unibyte-string (nreverse out)))))

(defun ngit-update-index--input (zero)
  "Return the records of standard input, ended by NUL when ZERO."
  (let ((text (ngit-native-read-stdin))
        (records nil))
    (setq records (split-string text (if zero "\0" "\n")))
    (if (equal (car (last records)) "") (butlast records) records)))

(defun ngit-update-index--index-info (entries root zero flags say)
  "Apply --index-info records from standard input to ENTRIES.
SAY reports a message under --verbose."
  (dolist (line (ngit-update-index--input zero) entries)
    (let ((tab (ngit--byte-pos line ?\t 0)) head mode oid stage path)
      (when tab
        (setq head (split-string (substring line 0 tab) " "))
        (when (string-match-p "\\`[0-7]+\\'" (car head))
          (setq mode (string-to-number (car head) 8))
          ;; The object is the last word, or the one before a stage.
          (let ((words (reverse (cdr head))))
            (setq stage 0)
            (when (and (cdr words) (member (car words) '("0" "1" "2" "3")))
              (setq stage (string-to-number (pop words))))
            (setq oid (car words)))))
      (unless (and oid (ngit-hex-p oid ngit-hash-hex))
        (ngit--die "fatal: malformed index info %s" line))
      (setq path (substring line (1+ tab)))
      (unless zero (setq path (ngit-update-index--unquote path)))
      (cond
       ((not (ngit-update-index--verify-path path))
        (ngit-native-write-stderr (format "Ignoring path %s\n" path)))
       ((= mode 0) (setq entries (ngit-update-index--drop entries root path)))
       (t (setq entries (ngit-update-index--cacheinfo-add
                         entries root path mode oid stage
                         (list :add t :replace t)))
          (funcall say "add '%s'" path))))))

(defun ngit-update-index--unresolve (repo index entries root args)
  "Restore the stages of the resolved paths matching ARGS from REUC."
  (let ((items (and args (ngit-pathspec-items repo args)))
        (undo (or (aref index 8) ""))
        (pos 0) (kept nil))
    (while (< pos (length undo))
      (let* ((start pos) (nul (ngit--byte-pos undo 0 pos))
             (name (substring undo pos nul))
             (modes nil) (stages nil))
        (setq pos (1+ nul))
        (dotimes (_ 3)
          (setq nul (ngit--byte-pos undo 0 pos))
          (push (string-to-number (substring undo pos nul) 8) modes)
          (setq pos (1+ nul)))
        (setq modes (nreverse modes))
        (dotimes (i 3)
          (let ((mode (nth i modes)))
            (unless (= mode 0)
              (push (list (1+ i) mode (substring undo pos (+ pos ngit-hash-raw))) stages)
              (setq pos (+ pos ngit-hash-raw)))))
        (let ((old (ngit-index-lookup entries name)))
          (if (or (and old (> (aref old 3) 0))
                  (not (ngit-paths-match-p items name)))
              (push (substring undo start pos) kept)
            (setq entries (ngit-update-index--drop entries root name))
            (dolist (s (nreverse stages))
              (let ((entry (ngit-make-entry
                            name (nth 2 s) (nth 1 s)
                            (concat (make-string 24 0) (ngit--be32-bytes (nth 1 s))
                                    (make-string 12 0)))))
                (aset entry 3 (nth 0 s))
                (setq entries (ngit-update-index--put entries entry))))
            (when root (ngit-ct-invalidate root name))))))
    (aset index 8 (and kept (apply #'concat (nreverse kept))))
    entries))

(defun ngit-update-index--head-entries (repo)
  (let ((head (ngit-resolve-ref repo "HEAD")))
    (if head
        (ngit-merge-tree-entries repo (ngit-unhex (ngit-peel repo head 'tree)))
      [])))

(defun ngit-update-index--changed-from-head (repo entries args)
  "Return the paths in ENTRIES matching ARGS that differ from HEAD."
  (let ((items (and args (ngit-pathspec-items repo args)))
        (head (ngit-update-index--head-entries repo))
        (out nil))
    (dotimes (i (length entries) (nreverse out))
      (let* ((e (aref entries i))
             (h (ngit-index-lookup head (aref e 0))))
        (unless (or (> (aref e 3) 0)
                    (not (ngit-paths-match-p items (aref e 0)))
                    (and h (= (aref h 2) (aref e 2)) (equal (aref h 1) (aref e 1))))
          (push (aref e 0) out))))))

(defun ngit-update-index--mark (index entries path mark)
  "Change the index flag named by MARK on PATH, preserving its stat data."
  (let* ((entry (ngit-index-lookup entries path))
         (raw (aref index 1))
         (pos (and entry (aref entry 4)))
         (flag (car mark)))
    (unless (and entry (= (aref entry 3) 0))
      (ngit--die "fatal: Unable to mark file %s" path))
    (let ((flags (copy-sequence (aref entry 5))))
      (when (and pos (>= (aref raw (+ pos 40 ngit-hash-raw)) 128))
        (push 'assume-unchanged flags))
      ;; The file system monitor bit lives in FSMN, so always rewrite for it.
      (if (and (not (eq flag 'fsmonitor-valid))
               (eq (not (null (memq flag flags))) (cdr mark)))
          entries
        (setq flags (if (cdr mark) (cons flag flags) (delq flag flags)))
        (ngit-index-overlay
         entries (list (ngit-make-entry path (aref entry 1) (aref entry 2)
                                        (if pos (substring raw pos (+ pos 40)) (aref entry 6))
                                        flags))
         nil)))))

(defconst ngit-update-index--usage
  "usage: git update-index [<options>] [--] [<file>...]

    -q                    continue refresh even when index needs update
    --[no-]ignore-submodules
                          refresh: ignore submodules
    --[no-]add            do not ignore new files
    --[no-]replace        let files replace directories and vice-versa
    --[no-]remove         notice files missing from worktree
    --[no-]unmerged       refresh even if index contains unmerged entries
    --refresh             refresh stat information
    --really-refresh      like --refresh, but ignore assume-unchanged setting
    --cacheinfo <mode>,<object>,<path>
                          add the specified entry to the index
    --chmod (+|-)x        override the executable bit of the listed files
    --assume-unchanged    mark files as \"not changing\"
    --no-assume-unchanged clear assumed-unchanged bit
    --skip-worktree       mark files as \"index-only\"
    --no-skip-worktree    clear skip-worktree bit
    --[no-]ignore-skip-worktree-entries
                          do not touch index-only entries
    --[no-]info-only      add to index only; do not add content to object database
    --[no-]force-remove   remove named paths even if present in worktree
    -z                    with --stdin: input lines are terminated by null bytes
    --stdin               read list of paths to be updated from standard input
    --index-info          add entries from standard input to the index
    --unresolve           repopulate stages #2 and #3 for the listed paths
    -g, --again           only update entries that differ from HEAD
    --[no-]ignore-missing ignore files missing from worktree
    --[no-]verbose        report actions to standard output
    --clear-resolve-undo  (for porcelains) forget saved unresolved conflicts
    --[no-]index-version <n>
                          write index in this format
    --[no-]show-index-version
                          report on-disk index format version
    --[no-]split-index    enable or disable split index
    --[no-]untracked-cache
                          enable/disable untracked cache
    --[no-]test-untracked-cache
                          test if the filesystem supports untracked cache
    --[no-]force-untracked-cache
                          enable untracked cache without testing the filesystem
    --[no-]force-write-index
                          write out the index even if is not flagged as changed
    --[no-]fsmonitor      enable or disable file system monitor
    --fsmonitor-valid     mark files as fsmonitor valid
    --no-fsmonitor-valid  clear fsmonitor valid bit

")

(defun ngit-update-index--test-untracked (repo)
  "Check the directory modification times the untracked cache relies on."
  (let* ((top (directory-file-name (ngit-repo-toplevel repo)))
         (dir (make-temp-file (concat top "/mtime-test-") t))
         (sub (concat dir "/new-dir"))
         (stamp (lambda () (ngit--file-mtime dir)))
         (ok t))
    (ngit-native-write-stderr (format "Testing mtime in '%s' " top))
    (unwind-protect
        (dolist (step (list (cons t (lambda () (write-region "" nil (concat dir "/newfile") nil 0)))
                            (cons t (lambda () (make-directory sub)))
                            (cons nil (lambda () (write-region "data" nil (concat dir "/newfile") nil 0)))
                            (cons nil (lambda () (write-region "" nil (concat sub "/new") nil 0)))
                            (cons t (lambda () (delete-file (concat dir "/newfile"))))
                            (cons t (lambda ()
                                      (delete-file (concat sub "/new"))
                                      (delete-directory sub)))))
          (when ok
            (let ((before (funcall stamp)))
              (call-process "sleep" nil nil nil "1")
              (funcall (cdr step))
              (setq ok (eq (car step) (not (equal before (funcall stamp)))))
              (ngit-native-write-stderr "."))))
      (delete-directory dir t))
    (ngit-native-write-stderr (if ok " OK\n" " directory stat info does not change\n"))
    (if ok 0 1)))

(defun ngit-update-index--split (repo index mode)
  "Apply --split-index or --no-split-index, MODE, and return t."
  (let ((config (and (ngit-config-get repo "core.splitindex")
                     (if (ngit-config-bool repo "core.splitindex" nil) 'true 'false))))
    (when (and (eq mode 'enable) (eq config 'false))
      (ngit-native-write-stderr "warning: core.splitIndex is set to false; remove or change it, if you really want to enable split index\n"))
    (when (and (eq mode 'disable) (eq config 'true))
      (ngit-native-write-stderr "warning: core.splitIndex is set to true; remove or change it, if you really want to disable split index\n")))
  (when (and (eq mode 'enable) (eq (and (ngit-config-get repo "core.splitindex") (ngit-config-bool repo "core.splitindex" nil)) nil)
             (ngit-config-get repo "core.splitindex"))
    (setq mode 'disable))
  (ngit-index-put index :split-option mode)
  (ngit-index-put index :split-new (eq mode 'enable))
  t)

(defconst ngit-update-index--long
  ;; The long options in usage order; t marks those with a "no-" form.
  '(("ignore-submodules" . t) ("add" . t) ("replace" . t) ("remove" . t)
    ("unmerged" . t) ("refresh") ("really-refresh") ("cacheinfo") ("chmod")
    ("assume-unchanged") ("no-assume-unchanged") ("skip-worktree")
    ("no-skip-worktree") ("ignore-skip-worktree-entries" . t) ("info-only" . t)
    ("force-remove" . t) ("stdin") ("index-info") ("unresolve") ("again")
    ("ignore-missing" . t) ("verbose" . t) ("clear-resolve-undo")
    ("index-version" . t) ("show-index-version" . t) ("split-index" . t)
    ("untracked-cache" . t) ("test-untracked-cache" . t)
    ("force-untracked-cache" . t) ("force-write-index" . t) ("fsmonitor" . t)
    ("fsmonitor-valid") ("no-fsmonitor-valid")))

(defun ngit-update-index--expand (arg)
  "Return the long option ARG with its name spelled out, as git reads it."
  (let* ((equal (string-search "=" arg))
         (name (substring arg 2 equal))
         (rest (if equal (substring arg equal) ""))
         (names nil))
    (dolist (option ngit-update-index--long)
      (push (car option) names)
      (when (cdr option) (push (concat "no-" (car option)) names)))
    (if (member name names)
        arg
      (let ((found (seq-filter (lambda (full) (string-prefix-p name full))
                               (nreverse names))))
        (cond ((null found) arg)
              ((null (cdr found)) (concat "--" (car found) rest))
              ;; Git names the last two matches, and adds the usage.
              (t (ngit--emit ngit-update-index--usage)
                 (ngit--die-with 129 "error: ambiguous option: %s (could be --%s or --%s)"
                                 (substring arg 2) (car (last found 2))
                                 (car (last found)))))))))

(defun ngit-update-index-command (repo args)
  "Run update-index options and literal paths in command-line order."
  (let* ((lock (ngit-add--hold-index-lock repo))
         (status 0) (flags nil) (chmod nil) (mark nil) (options t)
         (worktree nil) (force nil) (force-remove nil) (verbose nil) (zero nil)
         (version nil) (untracked nil) (fsmonitor nil) (split nil)
         (changed nil) (done nil))
    (unwind-protect
        (let* ((index (ngit-read-index repo))
               (original (aref index 0))
               (entries original)
               (root (ngit-ct-root index))
               (say (lambda (fmt &rest values)
                      (when verbose
                        (ngit--emit (apply #'format fmt values) "\n"))))
               (enter
                (lambda ()
                  (unless worktree
                    (ngit-require-worktree repo)
                    (ngit-wt-setup (ngit-repo-toplevel repo))
                    (setq worktree t)
                    (setq flags (plist-put flags :filemode
                                           (ngit-config-bool repo "core.filemode" t))))))
               (chmod-entry
                (lambda (path)
                  (let ((entry (ngit-index-lookup entries path)))
                    (unless (and entry (= (logand (aref entry 2) #o170000) #o100000))
                      (ngit--die "fatal: git update-index: cannot chmod %cx '%s'" chmod path))
                    (let ((mode (if (= chmod ?+) #o100755 #o100644)))
                      (unless (= mode (aref entry 2))
                        (setq entries
                              (ngit-index-overlay
                               entries
                               (list (ngit-make-entry
                                      path (aref entry 1) mode
                                      (let ((stat (if (aref entry 4)
                                                      (substring (aref index 1) (aref entry 4)
                                                                 (+ (aref entry 4) 40))
                                                    (aref entry 6))))
                                        (concat (substring stat 0 24) (ngit--be32-bytes mode)
                                                (substring stat 28)))
                                      (aref entry 5)))
                               nil))
                        (when root (ngit-ct-invalidate root path))))
                    (funcall say "chmod %cx '%s'" chmod path))))
               (one
                (lambda (path directory)
                  (cond
                   ((not (ngit-update-index--verify-path path))
                    (ngit-native-write-stderr
                     (format "Ignoring path %s\n" (if directory (concat path "/") path))))
                   (mark
                    (setq entries (ngit-update-index--mark index entries path mark)))
                   (force-remove
                    (setq entries (ngit-update-index--drop entries root path))
                    (funcall say "remove '%s'" path))
                   (t
                    (funcall enter)
                    (setq entries (ngit-update-index--path
                                   repo index entries root path
                                   (plist-put (copy-sequence flags) :chmod nil)))
                    (funcall say "add '%s'" path)))
                  (when chmod
                    (funcall chmod-entry (if directory (concat path "/") path)))))
               (file
                (lambda (arg)
                  (funcall enter)
                  (let* ((path (if (string= arg "") "" (car (ngit-paths-items repo (list arg)))))
                         (directory (string-suffix-p "/" arg)))
                    (funcall one (if (and directory (not (string-suffix-p "/" path))
                                          (not (string= path "")))
                                     (concat path "/")
                                   path)
                             nil)))))
          (while args
            (let ((arg (pop args)))
              (when (and options (string-prefix-p "--" arg) (> (length arg) 2))
                (setq arg (ngit-update-index--expand arg)))
              (cond
               ((and options (ngit--option-stop-p arg)) (setq options nil))
               ((not (and options (string-prefix-p "-" arg) (not (equal arg "-"))))
                (funcall file arg))
               ((equal arg "-q") (setq flags (plist-put flags :quiet t)))
               ((equal arg "-z") (setq zero t))
               ((equal arg "-h")
                (ngit-native-write-stderr ngit-update-index--usage)
                (setq status 129 args nil done t))
               ((string-match "\\`--\\(no-\\)?\\(ignore-submodules\\|add\\|replace\\|remove\\|unmerged\\|ignore-missing\\|info-only\\|ignore-skip-worktree-entries\\)\\'" arg)
                (setq flags (plist-put flags
                                       (pcase (match-string 2 arg)
                                         ("ignore-submodules" :ignore-submodules)
                                         ("add" :add)
                                         ("replace" :replace)
                                         ("remove" :remove)
                                         ("unmerged" :unmerged)
                                         ("ignore-missing" :ignore-missing)
                                         ("info-only" :info-only)
                                         (_ :ignore-skip))
                                       (not (match-string 1 arg)))))
               ((member arg '("--force-remove" "--no-force-remove"))
                (setq force-remove (equal arg "--force-remove")))
               ((member arg '("--verbose" "--no-verbose"))
                (setq verbose (equal arg "--verbose")))
               ((member arg '("--assume-unchanged" "--no-assume-unchanged"
                              "--skip-worktree" "--no-skip-worktree"
                              "--fsmonitor-valid" "--no-fsmonitor-valid"))
                (setq mark (cons (cond ((string-suffix-p "skip-worktree" arg) 'skip-worktree)
                                       ((string-suffix-p "fsmonitor-valid" arg) 'fsmonitor-valid)
                                       (t 'assume-unchanged))
                                 (not (string-prefix-p "--no-" arg)))))
               ((or (equal arg "--cacheinfo") (string-prefix-p "--cacheinfo=" arg))
                (when (string-prefix-p "--cacheinfo=" arg) (push (substring arg 12) args))
                (let ((result (ngit-update-index--cacheinfo entries root args flags)))
                  (setq entries (car result) args (cddr result))
                  (funcall say "add '%s'" (cadr result))))
               ((member arg '("--force-write-index" "--no-force-write-index"))
                (setq force (equal arg "--force-write-index")))
               ((or (equal arg "--chmod") (string-prefix-p "--chmod=" arg))
                (let ((value (if (equal arg "--chmod") (pop args) (substring arg 8))))
                  (unless value
                    (ngit--die-with 129 "error: option `chmod' requires a value"))
                  (unless (member value '("+x" "-x"))
                    (ngit--die-with 129 "error: option 'chmod' expects \"+x\" or \"-x\""))
                  (setq chmod (aref value 0))))
               ((member arg '("--refresh" "--really-refresh"))
                (funcall enter)
                (let ((result (ngit-update-index--refresh
                               repo index entries flags (equal arg "--really-refresh"))))
                  (setq entries (car result) status (max status (cdr result)))))
               ((equal arg "--stdin")
                (when args
                  (ngit--die-with 129 "error: option 'stdin' must be the last argument"))
                (funcall enter)
                (dolist (line (ngit-update-index--input zero))
                  (funcall file (if zero line (ngit-update-index--unquote line)))))
               ((equal arg "--index-info")
                (when args
                  (ngit--die-with 129 "error: option 'index-info' must be the last argument"))
                (setq entries (ngit-update-index--index-info entries root zero flags say)))
               ((equal arg "--unresolve")
                (setq entries (ngit-update-index--unresolve repo index entries root args)
                      args nil))
               ((member arg '("--again" "-g"))
                (funcall enter)
                (dolist (path (ngit-update-index--changed-from-head repo entries args))
                  (funcall one path nil))
                (setq args nil))
               ((equal arg "--clear-resolve-undo")
                (when (aref index 8) (setq changed t))
                (aset index 8 nil)
                (aset index 9 nil))
               ((or (equal arg "--index-version") (string-prefix-p "--index-version=" arg))
                (let ((value (if (equal arg "--index-version") (pop args) (substring arg 16))))
                  (unless value
                    (ngit--die-with 129 "error: option `index-version' requires a value"))
                  (unless (string-match-p "\\`-?[0-9]+\\'" value)
                    (ngit--die-with 129 "error: option `index-version' expects a numerical value"))
                  (setq version (string-to-number value))))
               ((equal arg "--no-index-version") (setq version nil))
               ((equal arg "--show-index-version") (setq version 'show))
               ((equal arg "--no-show-index-version") (setq version nil))
               ((member arg '("--split-index" "--no-split-index"))
                (setq split (if (equal arg "--split-index") 'enable 'disable)))
               ((equal arg "--untracked-cache") (setq untracked 'enable))
               ((equal arg "--no-untracked-cache") (setq untracked 'disable))
               ((equal arg "--test-untracked-cache") (setq untracked 'test))
               ((equal arg "--force-untracked-cache") (setq untracked 'force))
               ((member arg '("--no-test-untracked-cache" "--no-force-untracked-cache"))
                (setq untracked nil))
               ((equal arg "--fsmonitor") (setq fsmonitor 'enable))
               ((equal arg "--no-fsmonitor") (setq fsmonitor 'disable))
               (t (ngit-native-write-stderr
                   (if (string-prefix-p "--" arg)
                       (format "error: unknown option '%s'\n" (substring arg 2))
                     (format "error: unknown switch `%c'\n" (aref arg 1))))
                  (ngit-native-write-stderr ngit-update-index--usage)
                  (setq status 129 args nil done t))))
            (setq ngit-update-index--write (if (plist-get flags :info-only) nil 'write)))
          (unless done
            (when (eq version 'show)
              (ngit--emit (format "%d\n" (aref index 2)))
              (setq version nil))
            (when version
              (unless (and (>= version 2) (<= version 4))
                (ngit--die "fatal: index-version %d not in range: 2..4" version))
              (funcall say "index-version: was %d, set to %d" (aref index 2) version)
              (unless (= version (aref index 2))
                (setq changed t)
                ;; Git stores a converted index whole.
                (ngit-index-put index :split-option 'disable))
              (aset index 2 version)
              (ngit-index-put index :version t))
            (when split
              (setq changed (or (ngit-update-index--split repo index split) changed)))
            (pcase untracked
              ('test (funcall enter)
                     (setq status (ngit-update-index--test-untracked repo) done t))
              ('disable
               (when (eq (ngit-index-ext-untracked-setting repo) 'true)
                 (ngit-native-write-stderr "warning: core.untrackedCache is set to true; remove or change it, if you really want to disable the untracked cache\n"))
               (ngit-index-put index :untracked-option 'disable)
               (when (plist-get (ngit-index-extra index) :untr) (setq changed t))
               (funcall say "Untracked cache disabled"))
              ((or 'enable 'force)
               (funcall enter)
               (when (eq (ngit-index-ext-untracked-setting repo) 'false)
                 (ngit-native-write-stderr "warning: core.untrackedCache is set to false; remove or change it, if you really want to enable the untracked cache\n"))
               (ngit-index-put index :untracked-option 'enable)
               (unless (plist-get (ngit-index-extra index) :untr) (setq changed t))
               (funcall say "Untracked cache enabled for '%s'"
                        (directory-file-name (ngit-repo-toplevel repo)))))
            (when fsmonitor
              (if (eq fsmonitor 'enable)
                  (progn
                    (unless (ngit-index-ext-fsmonitor-p repo)
                      (ngit-native-write-stderr "warning: core.fsmonitor is unset; set it if you really want to enable fsmonitor\n"))
                    (funcall say "fsmonitor enabled"))
                (when (ngit-index-ext-fsmonitor-p repo)
                  (ngit-native-write-stderr "warning: core.fsmonitor is set; remove it if you really want to disable fsmonitor\n"))
                (funcall say "fsmonitor disabled"))
              (ngit-index-put index :fsmonitor-option fsmonitor)
              (setq changed t))
            (when (or force changed (not (eq original entries))
                      ;; Reading cleared skip-worktree of a file that is there.
                      (plist-get (ngit-index-extra index) :expanded))
              (ngit-write-index repo index entries root nil lock))))
      (ngit-unlock lock))
    status))

(provide 'ngit-update-index)
;;; ngit-update-index.el ends here
