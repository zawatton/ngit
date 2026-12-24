;;; ngit-submodule-summary.el --- submodule summary -*- lexical-binding: t; -*-

;;; Commentary:

;; "git submodule summary": the gitlinks that differ between a commit and the
;; index or the work tree, with the commits between the two ends.

;;; Code:

(require 'ngit-submodule)
(require 'ngit-changes)
(require 'ngit-worktree)

(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit--flush "ngit-cli" ())
(declare-function ngit-resolve-ref "ngit-rev" (repo name &optional depth))
(declare-function ngit-peel "ngit-rev" (repo hex want &optional soft))
(declare-function ngit-rev-try "ngit-rev" (repo rev))
(declare-function ngit-pathspec-match-p "ngit-pathspec" (items path))
(declare-function ngit-pathspec-gitlink-match-p "ngit-pathspec" (items path))

(defconst ngit-submodule-summary--null (make-string 40 ?0))

(defun ngit-submodule-summary--gitlink-p (mode) (= mode #o160000))

(defun ngit-submodule-summary--tree (repo name)
  "Return a table of (MODE . HEX) by path for the tree of revision NAME."
  (let ((table (make-hash-table :test 'equal))
        (tree (and name (ngit-peel repo name 'tree t))))
    (when tree
      (ngit--flatten-tree repo (ngit-unhex tree) ""
                          (lambda (path mode bin)
                            (puthash path (cons mode (ngit-hex bin)) table))))
    table))

(defun ngit-submodule-summary--worktree (repo path indexed)
  "Return (MODE . HEX) for PATH in the work tree of REPO, or nil if absent.
INDEXED is (MODE . HEX) from the index.  HEX is all zeros when the work tree
differs from it."
  (let* ((full (directory-file-name (ngit-submodule-directory repo path)))
         (link (file-symlink-p full)))
    (cond
     (link (ngit-submodule-summary--blob
            #o120000 (encode-coding-string link 'utf-8) indexed))
     ((file-directory-p full)
      (when (ngit-submodule-summary--gitlink-p (car indexed))
        (let* ((sub (ngit-submodule-open (file-name-as-directory full)))
               (head (and sub (ngit-resolve-ref sub "HEAD"))))
          (if (or (not head) (equal head (cdr indexed)))
              indexed
            (cons #o160000 ngit-submodule-summary--null)))))
     ((file-exists-p full)
      (ngit-submodule-summary--blob
       (if (= 0 (logand (file-modes full) #o100)) #o100644 #o100755)
       (ngit--read-file full) indexed)))))

(defun ngit-submodule-summary--blob (mode data indexed)
  (let ((id (ngit-native-object-id 'blob data)))
    (if (and (= mode (car indexed)) (equal (ngit-hex id) (cdr indexed)))
        indexed
      (cons mode ngit-submodule-summary--null))))

(defun ngit-submodule-summary--hash (repo path mode)
  "Return the blob name of the work tree file PATH of MODE."
  (let ((full (directory-file-name (ngit-submodule-directory repo path))))
    (ngit-hex (ngit-native-object-id
               'blob (if (= mode #o120000)
                          (encode-coding-string (file-symlink-p full) 'utf-8)
                        (ngit--read-file full))))))

(defun ngit-submodule-summary--changes (repo head cached files items)
  "Return the changes that involve a gitlink, as vectors.
Each is [PATH STATUS OLD-MODE OLD-HEX NEW-MODE NEW-HEX]."
  (let ((old-tree (and (not files) (ngit-submodule-summary--tree repo head)))
        (stages (make-hash-table :test 'equal))
        (paths (make-hash-table :test 'equal))
        (entries (ngit-index-entries repo))
        changes)
    (dotimes (i (length entries))
      (let ((entry (aref entries i)))
        (push (cons (aref entry 3) (cons (aref entry 2) (ngit-hex (aref entry 1))))
              (gethash (aref entry 0) stages))
        (puthash (aref entry 0) t paths)))
    (unless files
      (maphash (lambda (path _value) (puthash path t paths)) old-tree))
    (let (sorted)
      (maphash (lambda (path _value) (push path sorted)) paths)
      (dolist (path (sort sorted #'string<))
        (let* ((all (gethash path stages))
               (indexed (cdr (assq 0 all)))
               (unmerged (and all (not indexed)))
               (add (lambda (old new &optional status)
                      (let ((old-mode (if old (car old) 0))
                            (new-mode (if new (car new) 0)))
                        (when (and (or (ngit-submodule-summary--gitlink-p old-mode)
                                       (ngit-submodule-summary--gitlink-p new-mode))
                                   (or (null items)
                                       (ngit-pathspec-gitlink-match-p items path)))
                          (push (vector path
                                        (or status
                                            (cond ((= new-mode 0) ?D)
                                                  ((= old-mode 0) ?A)
                                                  ((/= (logand old-mode #o170000)
                                                       (logand new-mode #o170000))
                                                   ?T)
                                                  (t ?M)))
                                        old-mode
                                        (if old (cdr old) ngit-submodule-summary--null)
                                        new-mode
                                        (if new (cdr new) ngit-submodule-summary--null))
                                changes))))))
          (cond
           (files
            (cond
             (unmerged
              (let* ((ours (cdr (assq 2 all)))
                     (new (ngit-submodule-summary--worktree
                           repo path (or ours (cdar all)))))
                (when new
                  (funcall add nil (cons (car new) ngit-submodule-summary--null) ?U))
                (when (and ours new (not (equal new ours)))
                  (funcall add ours new))))
             (t (let ((new (ngit-submodule-summary--worktree repo path indexed)))
                  (unless (equal new indexed) (funcall add indexed new))))))
           (t
            (let ((old (gethash path old-tree)))
              (cond
               ((and unmerged cached) (funcall add old nil ?U))
               (unmerged
                (let ((new (ngit-submodule-summary--worktree
                            repo path (or (cdr (assq 2 all)) (cdar all)))))
                  (funcall add old (and new (cons (car new) ngit-submodule-summary--null)))))
               (t
                (let ((new (if (or cached (not indexed)) indexed
                             (ngit-submodule-summary--worktree repo path indexed))))
                  (unless (equal old new) (funcall add old new)))))))))))
    (nreverse changes)))

(defun ngit-submodule-summary--ngit (directory args output)
  "Run ngit ARGS in the submodule DIRECTORY without its error messages."
  (ngit-submodule-spawn
   directory
   (append '("/bin/sh" "-c" "exec \"$@\" 2>/dev/null" "sh")
           (ngit-submodule-self-command args))
   output '("GIT_DIR=.git")))

(defun ngit-submodule-summary--has-commit (directory hex)
  (and (ngit-submodule-gitdir directory)
       (equal 0 (car (ngit-submodule-summary--ngit
                      directory (list "rev-parse" "-q" "--verify" (concat hex "^0"))
                      'capture)))))

(defun ngit-submodule-summary--one (repo change limit)
  (let* ((path (aref change 0))
         (status (aref change 1))
         (old-mode (aref change 2))
         (old (aref change 3))
         (new-mode (aref change 4))
         (new (aref change 5))
         (directory (ngit-submodule-directory repo path))
         (display (ngit-submodule-display repo path nil))
         (old-link (ngit-submodule-summary--gitlink-p old-mode))
         (new-link (ngit-submodule-summary--gitlink-p new-mode)))
    (when (or (memq status '(?D ?T)) (ngit-submodule-gitdir directory))
      (when (and (equal new ngit-submodule-summary--null) (/= new-mode 0))
        (if new-link
            (let ((sub (ngit-submodule-open directory)))
              (setq new (or (and sub (ngit-resolve-ref sub "HEAD")) new)))
          (setq new (ngit-submodule-summary--hash repo path new-mode))))
      (let (missing-old missing-new total range)
        (cond
         ((file-directory-p directory)
          (when old-link
            (setq missing-old (not (ngit-submodule-summary--has-commit directory old))))
          (when new-link
            (setq missing-new (not (ngit-submodule-summary--has-commit directory new)))))
         ((or old-link new-link)
          (when (= status ?T)
            (ngit-submodule--warn "fatal: exec 'rev-parse': cd to '%s' failed: %s\n"
                                  (ngit-submodule-file-name path)
                                  (if (file-exists-p (directory-file-name directory))
                                      "Not a directory"
                                    "No such file or directory")))
          (setq missing-old old-link missing-new new-link)))
        (setq range (if (and old-link new-link) (concat old "..." new)
                      (if old-link old new)))
        (unless (or missing-old missing-new (= status ?D))
          (when (and (or old-link new-link) (file-directory-p directory)
                     (ngit-submodule-gitdir directory))
            (let ((result (ngit-submodule-summary--ngit
                           directory (list "rev-list" "--first-parent" "--count" range "--")
                           'capture)))
              (when (equal (car result) 0)
                (setq total (string-to-number
                             (decode-coding-string (cdr result) 'utf-8)))))))
        (ngit--emit
         (cond ((= status ?T)
                (format (if new-link "* %s %s(blob)->%s(submodule)"
                          "* %s %s(submodule)->%s(blob)")
                        display (substring old 0 7) (substring new 0 7)))
               (t (format "* %s %s...%s" display (substring old 0 7) (substring new 0 7))))
         (if total (format " (%d)" total) "")
         ":\n")
        (cond
         ((or missing-old missing-new)
          ;; No message when the new side is not a submodule.
          (when new-link
            (ngit--emit
             (if (and missing-old missing-new)
                 (format "  Warn: %s doesn't contain commits %s and %s\n" display old new)
               (format "  Warn: %s doesn't contain commit %s\n"
                       display (if missing-old old new))))))
         (total
          (ngit-submodule-summary--ngit
           directory
           (append (list "log")
                   (cond ((and old-link new-link)
                          (append (list "--pretty=  %m %s" "--first-parent")
                                  (and (> limit 0) (list (format "-%d" limit)))
                                  (list range)))
                         (new-link (list "--pretty=  > %s" "-1" new))
                         (t (list "--pretty=  < %s" "-1" old)))
                   '("--"))
           nil)))
        (ngit--emit "\n")))))

(defun ngit-submodule-summary--ignored-p (repo modules change)
  "Whether \"status\" leaves CHANGE out because of submodule.NAME.ignore."
  (when (memq (aref change 1) '(?M ?U))
    (let ((module (ngit-submodule-by-path modules (aref change 0))))
      (when module
        (equal (or (ngit-submodule-config repo (plist-get module :name) "ignore")
                   (plist-get module :ignore))
               "all")))))

(defun ngit-submodule-summary--run (repo args cached files limit for-status)
  (when (and cached files)
    (ngit--die "fatal: options '--cached' and '--files' cannot be used together"))
  (unless (= limit 0)
    (let ((head (and args (ngit-rev-try repo (car args)))))
      (cond (head (pop args))
            ((equal (car args) "HEAD") (pop args))
            (t (setq head (ngit-resolve-ref repo "HEAD"))))
      (let ((items (and args (ngit-pathspec-items repo args)))
            (modules (and for-status (ngit-submodule-modules repo))))
        (dolist (change (ngit-submodule-summary--changes repo head cached files items))
          (unless (and for-status
                       (ngit-submodule-summary--ignored-p repo modules change))
            (ngit-submodule-summary--one repo change limit)))))))

(defun ngit-submodule-cmd-summary (repo args _quiet)
  (let ((cached ngit-submodule--cached) files for-status (limit -1)
        (number (lambda (text)
                  (unless (and text (string-match "\\`\\(?:0\\|-?[1-9][0-9]*\\)\\'" text))
                    (ngit-submodule-usage))
                  (string-to-number text))))
    (setq args (ngit-submodule-options
                args (lambda (arg rest)
                       (cond
                        ((equal arg "--cached") (setq cached t) 0)
                        ((equal arg "--files") (setq files t) 0)
                        ((equal arg "--for-status") (setq for-status t) 0)
                        ((member arg '("-n" "--summary-limit"))
                         (setq limit (funcall number (car rest)))
                         1)
                        ((string-prefix-p "--summary-limit=" arg)
                         (setq limit (funcall number (substring arg 16)))
                         0)))))
    (ngit-submodule-summary--run repo args cached files limit for-status)
    0))

(provide 'ngit-submodule-summary)
;;; ngit-submodule-summary.el ends here
