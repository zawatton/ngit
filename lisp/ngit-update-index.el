;;; ngit-update-index.el --- explicit index updates -*- lexical-binding: t; -*-

;; Refresh follows read-cache.c: stat-only refresh verifies clean content
;; without staging it, and reports entries needing a content update.

(require 'ngit-add)
(require 'ngit-changes)
(require 'ngit-cli)

(defun ngit-update-index--path-error (path reason)
  "Report REASON for a failed update of PATH."
  (ngit--die "error: %s: %s\nfatal: Unable to process path %s" path reason path))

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
        (if (equal cached (ngit-hash-blob data)) cached
          (ngit-write-object repo "blob" (if link raw (ngit-convert-to-git repo path raw 'write))))))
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

(defun ngit-update-index--path (repo index entries root arg add remove chmod filemode)
  "Update the exact path ARG in ENTRIES and return the new entry vector."
  (let* ((path (if (string= arg "") "" (car (ngit-paths-items repo (list arg)))))
         (st (and (not (string= path "")) (ngit-wt-lstat path)))
         (directory (and st (= (logand (aref st 0) ngit-s-ifmt) ngit-s-ifdir)))
         (display-path (if (and directory (not (string-suffix-p "/" path)))
                           (concat path "/") path)))
    (when (and chmod (or (string= path "") directory (string-suffix-p "/" path)))
      (ngit-native-write-stderr (format "Ignoring path %s\n" display-path))
      (ngit--die "fatal: git update-index: cannot chmod %cx '%s'" chmod display-path))
    (if (or (string= path "") (string-suffix-p "/" path)
            (member ".git" (split-string (downcase path) "/" t)))
        (progn (ngit-native-write-stderr (format "Ignoring path %s\n" path)) entries)
      (ngit-update-index--check-leading-path path)
      (let ((old (ngit-index-lookup entries path)))
        (cond
         ((and old (memq 'skip-worktree (aref old 5))) entries)
         ((not st)
          (unless remove
            (ngit-update-index--path-error path "does not exist and --remove not passed"))
          (if (not old) entries
            (let ((dropped (make-hash-table :test 'equal)))
              (puthash path t dropped)
              (when root (ngit-ct-invalidate root path))
              (ngit-index-overlay entries nil dropped))))
         (t
          (let ((entry (ngit-update-index--entry repo index old path st filemode chmod)))
            (unless (or old add)
              (ngit-update-index--path-error
               path "cannot add to the index - missing --add option?"))
            (when (ngit-update-index--conflict-p entries path)
              (ngit-update-index--path-error path "cannot add to the index"))
            (when root (ngit-ct-invalidate root path))
            (ngit-index-overlay entries (list entry) nil))))))))

(defun ngit-update-index--refresh (repo index entries quiet)
  "Refresh ENTRIES against the work tree and return (ENTRIES . STATUS)."
  (let* ((eligible (vconcat (seq-remove
                             (lambda (entry) (memq 'assume-unchanged (aref entry 5)))
                             entries)))
         (changes (ngit-wt-changes repo nil t eligible))
         (blocked (make-hash-table :test 'equal))
         (out entries)
         (status 0))
    (dolist (change changes)
      (let ((path (aref change 0)))
        (puthash path t blocked)
        (cond ((= (aref change 1) ?U)
               (ngit--emit path ": needs merge\n")
               (setq status 1))
              ((not quiet)
               (ngit--emit path ": needs update\n")
               (setq status 1)))))
    (dotimes (i (length entries))
      (let* ((entry (aref entries i))
             (path (aref entry 0)))
        (unless (or (gethash path blocked)
                    (memq 'assume-unchanged (aref entry 5))
                    (memq 'skip-worktree (aref entry 5)))
          (let ((st (ngit-entry-lstat index entry)))
            (when (and st (not (ngit--stat-clean-p index entry st)))
              (when (eq out entries) (setq out (copy-sequence entries)))
              (aset out i (ngit-make-entry path (aref entry 1) (aref entry 2)
                                          (ngit-wt-stat-block (aref entry 2))
                                          (aref entry 5))))))))
    (cons out status)))

(defun ngit-update-index--cacheinfo (entries root args add)
  "Install an explicit mode, object and path, returning entries and unused ARGS."
  (let ((first (pop args)) mode oid name)
    (cond
     ((and first (string-match "\\`\\([0-7]+\\),\\([^,]*\\),\\(.*\\)\\'" first))
      (setq mode (match-string 1 first) oid (match-string 2 first) name (match-string 3 first)))
     (first (setq mode first oid (pop args) name (pop args))))
    (unless (and mode (string-match-p "\\`[0-7]+\\'" mode)
                 oid (ngit-hex-p oid ngit-hash-hex) name)
      (ngit--die-with 129 "error: option 'cacheinfo' expects <mode>,<sha1>,<path>"))
    (let* ((path (encode-coding-string name 'utf-8))
           (number (string-to-number mode 8))
           (mode (cond ((= (logand number #o170000) #o100000)
                        (if (= 0 (logand number #o100)) #o100644 #o100755))
                       ((memq number '(#o120000 #o160000)) number))))
      (unless (and mode (not (string= path "")) (not (string-prefix-p "/" path))
                   (not (seq-some (lambda (part) (member (downcase part) '("" "." ".." ".git")))
                                  (split-string path "/"))))
        (ngit--die "error: Invalid path '%s'\nfatal: git update-index: --cacheinfo cannot add %s" path path))
      (unless (and (or add (ngit-index-lookup entries path))
                   (not (ngit-update-index--conflict-p entries path)))
        (ngit--die "error: %s: cannot add to the index - missing --add option?\nfatal: git update-index: --cacheinfo cannot add %s"
                   path path))
      (when root (ngit-ct-invalidate root path))
      (cons (ngit-index-overlay
             entries (list (ngit-make-entry path (ngit-unhex oid) mode
                                           (concat (make-string 24 0) (ngit--be32-bytes mode)
                                                   (make-string 12 0)))) nil)
            args))))

(defun ngit-update-index--mark (repo index entries arg mark)
  "Change the index flag named by MARK on ARG, preserving its stat data."
  (let* ((path (car (ngit-paths-items repo (list arg))))
         (entry (and path (ngit-index-lookup entries path)))
         (raw (aref index 1))
         (pos (and entry (aref entry 4)))
         (flag (car mark)))
    (unless (and entry (= (aref entry 3) 0))
      (ngit--die "fatal: Unable to mark file %s" (or path arg)))
    (let ((flags (copy-sequence (aref entry 5))))
      (when (and pos (>= (aref raw (+ pos 40 ngit-hash-raw)) 128))
        (push 'assume-unchanged flags))
      (if (eq (not (null (memq flag flags))) (cdr mark))
          entries
        (setq flags (if (cdr mark) (cons flag flags) (delq flag flags)))
        (ngit-index-overlay
         entries (list (ngit-make-entry path (aref entry 1) (aref entry 2)
                                        (if pos (substring raw pos (+ pos 40)) (aref entry 6))
                                        flags))
         nil)))))

(defun ngit-update-index-command (repo args)
  "Run update-index options and literal paths in command-line order."
  (if (equal args '("--force-write-index"))
      (ngit-cmd-update-index repo args)
    (let* ((lock (ngit-add--hold-index-lock repo))
           (status 0) (add nil) (remove nil) (quiet nil) (chmod nil)
           (force nil) (mark nil) (options t) (worktree nil) (filemode nil))
      (unwind-protect
          (let* ((index (ngit-read-index repo))
                 (original (aref index 0))
                 (entries original)
                 (root (ngit-ct-root index)))
            (while args
              (let ((arg (pop args)))
                (cond
                 ((and options (ngit--option-stop-p arg)) (setq options nil))
                 ((and options (member arg '("--add" "--no-add")))
                  (setq add (equal arg "--add")))
                 ((and options (member arg '("--remove" "--no-remove")))
                  (setq remove (equal arg "--remove")))
                 ((and options (equal arg "-q")) (setq quiet t))
                 ((and options (member arg '("--assume-unchanged" "--no-assume-unchanged"
                                             "--skip-worktree" "--no-skip-worktree")))
                  (setq mark (cons (if (string-suffix-p "skip-worktree" arg)
                                       'skip-worktree 'assume-unchanged)
                                   (not (string-prefix-p "--no-" arg)))))
                 ((and options (or (equal arg "--cacheinfo") (string-prefix-p "--cacheinfo=" arg)))
                  (when (string-prefix-p "--cacheinfo=" arg) (push (substring arg 12) args))
                  (let ((result (ngit-update-index--cacheinfo entries root args add)))
                    (setq entries (car result) args (cdr result))))
                 ((and options (member arg '("--force-write-index" "--no-force-write-index")))
                  (setq force (equal arg "--force-write-index")))
                 ((and options (or (equal arg "--chmod") (string-prefix-p "--chmod=" arg)))
                  (let ((value (if (equal arg "--chmod") (pop args) (substring arg 8))))
                    (unless value
                      (ngit--die-with 129 "error: option `chmod' requires a value"))
                    (unless (member value '("+x" "-x"))
                      (ngit--die-with 129 "error: option 'chmod' expects \"+x\" or \"-x\""))
                    (setq chmod (aref value 0))))
                 ((or (and options (equal arg "--refresh"))
                      (not (and options (string-prefix-p "-" arg) (not (equal arg "-")))))
                  (unless worktree
                    (ngit-require-worktree repo)
                    (ngit-wt-setup (ngit-repo-toplevel repo))
                    (setq worktree t filemode (ngit-config-bool repo "core.filemode" t)))
                  (if (and options (equal arg "--refresh"))
                      (let ((result (ngit-update-index--refresh repo index entries quiet)))
                        (setq entries (car result) status (max status (cdr result))))
                    (setq entries (if mark (ngit-update-index--mark repo index entries arg mark)
                                    (ngit-update-index--path repo index entries root arg
                                                             add remove chmod filemode)))))
                 (t (ngit--die-with 129 "error: unknown option '%s'"
                                     (string-trim-left arg "-+"))))))
            (when (or force (not (eq original entries)))
              (ngit-write-index repo index entries root nil lock)))
        (ngit-unlock lock))
      status)))

(provide 'ngit-update-index)
;;; ngit-update-index.el ends here
