;;; ngit-rerere.el --- reuse recorded conflict resolutions -*- lexical-binding: t; -*-

;;; Commentary:

;; A port of git 2.47.3's rerere.c and builtin/rerere.c.  Callers that may
;; leave or end a conflict go through `ngit-rerere' in ngit-commit.el, which
;; loads this file only when the feature is on.
;;
;; An ID is the vector [HEX VARIANT]; VARIANT is nil until one is assigned.
;; The outstanding paths (git's merge_rr) are an alist (PATH . ID), sorted.

;;; Code:

(require 'ngit-store)
(require 'ngit-index)
(require 'ngit-write)
(require 'ngit-commit)

(declare-function ngit-merge-file "ngit-merge-file" (base ours theirs &rest options))
(declare-function ngit--checkout-unresolve "ngit-checkout" (repo index items))
(declare-function ngit--checkout-match-p "ngit-checkout" (items path))
(declare-function ngit-maint--expiry "ngit-maint" (value now))
(declare-function ngit-cmd-add "ngit-add" (repo args))

(defvar ngit-rerere--dirs nil
  "Table from a conflict's hash to its vector of variant states.
Bit 1 of a state stands for a postimage, bit 2 for a preimage.")

(defvar ngit-rerere-index-bytes nil
  "The index file as it was, when the caller still holds git's index lock.")

(defun ngit-rerere--say (&rest strings)
  "Write STRINGS to the standard error; return nil."
  (ngit-native-write-stderr (apply #'concat strings))
  nil)

(defun ngit-rerere--errno (file)
  "Why FILE cannot be opened, in the words of strerror."
  (cond ((not (file-exists-p file)) "No such file or directory")
        ((file-directory-p file) "Is a directory")
        (t "Permission denied")))

;;;; The cache

(defun ngit-rerere--path (repo id &optional file)
  "The directory of ID, or its FILE for the variant in use."
  (let ((dir (expand-file-name (concat "rr-cache/" (aref id 0)) (ngit-repo-commondir repo)))
        (variant (or (aref id 1) 0)))
    (cond ((null file) dir)
          ((<= variant 0) (concat dir "/" file))
          (t (concat dir "/" file "." (number-to-string variant))))))

(defun ngit-rerere--shown (repo id &optional file)
  (ngit-hook-path-arg repo (ngit-rerere--path repo id file)))

(defun ngit-rerere--fit (hex variant)
  "Give the states of HEX room for VARIANT, and return them."
  (let ((states (gethash hex ngit-rerere--dirs)))
    (when (<= (length states) variant)
      (setq states (vconcat states (make-vector (- (1+ variant) (length states)) 0)))
      (puthash hex states ngit-rerere--dirs))
    states))

(defun ngit-rerere--scan (repo hex)
  "Learn which variants of HEX are on disk."
  (unless (gethash hex ngit-rerere--dirs)
    (puthash hex [] ngit-rerere--dirs)
    (let ((dir (ngit-rerere--path repo (vector hex nil))))
      (when (file-directory-p dir)
        (dolist (name (directory-files dir nil nil t))
          (when (string-match "\\`\\(post\\|pre\\)image\\(?:\\.\\([0-9]+\\)\\)?\\'" name)
            (let* ((bit (if (string= (match-string 1 name) "post") 1 2))
                   (variant (string-to-number (or (match-string 2 name) "0")))
                   (states (ngit-rerere--fit hex variant)))
              (aset states variant (logior (aref states variant) bit)))))))))

(defun ngit-rerere--id (repo hex &optional variant)
  (ngit-rerere--scan repo hex)
  (when variant (ngit-rerere--fit hex variant))
  (vector hex variant))

(defun ngit-rerere--state (id)
  (aref (gethash (aref id 0) ngit-rerere--dirs) (aref id 1)))

(defun ngit-rerere--set-state (id state)
  (aset (gethash (aref id 0) ngit-rerere--dirs) (aref id 1) state))

(defun ngit-rerere--assign (id)
  "Settle ID's variant: the first free one unless it has one."
  (let ((states (gethash (aref id 0) ngit-rerere--dirs)) (variant (aref id 1)))
    (unless variant
      (setq variant 0)
      (while (and (< variant (length states)) (/= (aref states variant) 0))
        (setq variant (1+ variant))))
    (ngit-rerere--fit (aref id 0) variant)
    (aset id 1 variant)))

(defun ngit-rerere--unlink (file)
  (when (file-exists-p file) (ngit-delete-file file)))

(defun ngit-rerere--remove-variant (repo id)
  (ngit-rerere--unlink (ngit-rerere--path repo id "postimage"))
  (ngit-rerere--unlink (ngit-rerere--path repo id "preimage"))
  (ngit-rerere--set-state id 0))

(defun ngit-rerere--rmdir (repo id)
  "Remove the directory of ID if nothing is left in it."
  (let ((dir (ngit-rerere--path repo id)))
    (when (and (file-directory-p dir)
               (null (directory-files dir nil directory-files-no-dot-files-regexp t)))
      (delete-directory dir))))

;;;; MERGE_RR

(defun ngit-rerere--insert (rr path id)
  "Return RR with PATH standing for ID, in order."
  (let ((found (assoc path rr)))
    (if found (progn (setcdr found id) rr)
      (let ((before nil))
        (while (and rr (string< (car (car rr)) path)) (push (pop rr) before))
        (nconc (nreverse before) (cons (cons path id) rr))))))

(defun ngit-rerere--file (repo) (expand-file-name "MERGE_RR" (ngit-repo-gitdir repo)))

(defun ngit-rerere--read (repo)
  "The outstanding paths MERGE_RR names."
  (let* ((file (ngit-rerere--file repo)) (rr nil) (pos 0)
         (text (if (file-exists-p file) (ngit--read-file file) "")) (size (length text)))
    (while (< pos size)
      (let* ((end (or (ngit--byte-pos text 0 pos) size)) (line (substring text pos end)))
        (unless (string-match "\\`\\([0-9a-fA-F]\\{40\\}\\)\\(?:\\.\\([0-9]+\\)\\)?\t" line)
          (ngit--die "fatal: corrupt MERGE_RR"))
        (let ((path (substring line (match-end 0))) (variant (match-string 2 line))
              (hex (match-string 1 line)))
          (setq rr (ngit-rerere--insert
                    rr path (ngit-rerere--id repo hex (if variant (string-to-number variant) 0)))
                pos (1+ end)))))
    rr))

(defun ngit-rerere--write (rr lock)
  "Write RR through LOCK, leaving out the paths that are done."
  (ngit-commit-lock
   lock
   (mapconcat (lambda (item)
                (let ((id (cdr item)))
                  (if (null id) ""
                    (concat (aref id 0) (if (> (aref id 1) 0) (format ".%d" (aref id 1)) "")
                            "\t" (car item) "\0"))))
              rr "")))

(defun ngit-rerere--setup (repo)
  "Make the cache directory that rerere.enabled asks for."
  (let ((dir (expand-file-name "rr-cache" (ngit-repo-commondir repo))))
    (unless (file-directory-p dir) (ngit-make-directory dir))))

(defun ngit-rerere--session (repo writing body)
  "Call BODY with the outstanding paths and, when WRITING, the lock on them.
The lock goes away unless BODY committed it."
  (let ((ngit-rerere--dirs (make-hash-table :test 'equal)) (lock nil))
    (ngit-rerere--setup repo)
    (when writing (setq lock (ngit-lock (ngit-rerere--file repo))))
    (unwind-protect (funcall body (ngit-rerere--read repo) lock)
      (when lock (ngit-unlock lock)))))

;;;; Conflicted text

(defvar ngit-rerere--text "")
(defvar ngit-rerere--pos 0)

(defun ngit-rerere--line ()
  "Take the next line off the text, or return nil."
  (when (< ngit-rerere--pos (length ngit-rerere--text))
    (let* ((start ngit-rerere--pos) (nl (ngit--byte-pos ngit-rerere--text ?\n start)))
      (setq ngit-rerere--pos (if nl (1+ nl) (length ngit-rerere--text)))
      (substring ngit-rerere--text start ngit-rerere--pos))))

(defun ngit-rerere--marker-p (line char size)
  "Whether LINE starts with exactly SIZE times CHAR (is_cmarker)."
  (and (> (length line) size) (= (aref line 0) char)
       (string-prefix-p (make-string size char) line)
       (if (memq char '(?< ?>)) (= (aref line size) ?\s)
         (memq (aref line size) '(?\s ?\t ?\n ?\r)))))

(defun ngit-rerere--conflict (size)
  "Read a conflict after its first marker; return (TEXT ONE TWO), or nil.
The sides come back in byte order and the ancestor's version is dropped."
  (catch 'done
    (let ((hunk 'one) (one nil) (two nil) line)
      (while (setq line (ngit-rerere--line))
        (cond
         ((ngit-rerere--marker-p line ?< size)
          (let ((inner (car (or (ngit-rerere--conflict size) (throw 'done nil)))))
            (if (eq hunk 'one) (push inner one) (push inner two))))
         ((ngit-rerere--marker-p line ?| size)
          (unless (eq hunk 'one) (throw 'done nil))
          (setq hunk 'original))
         ((ngit-rerere--marker-p line ?= size)
          (when (eq hunk 'two) (throw 'done nil))
          (setq hunk 'two))
         ((ngit-rerere--marker-p line ?> size)
          (unless (eq hunk 'two) (throw 'done nil))
          (let ((a (apply #'concat (nreverse one))) (b (apply #'concat (nreverse two))))
            (when (string< b a) (setq a (prog1 b (setq b a))))
            (throw 'done (list (concat (make-string size ?<) "\n" a (make-string size ?=) "\n"
                                       b (make-string size ?>) "\n")
                               a b))))
         ((eq hunk 'one) (push line one))
         ((eq hunk 'two) (push line two))))
      nil)))

(defun ngit-rerere--plain (text)
  "TEXT outside conflicts as git copies it, each line up to its first NUL."
  (if (not (ngit--byte-pos text 0 0)) text
    (let ((ngit-rerere--text text) (ngit-rerere--pos 0) (out nil) line)
      (while (setq line (ngit-rerere--line))
        (push (substring line 0 (ngit--byte-pos line 0 0)) out))
      (apply #'concat (nreverse out)))))

(defun ngit-rerere--normalize (text size)
  "Return (FOUND HEX NORMALIZED) for the conflicts of TEXT (handle_path).
FOUND is nil without conflicts and `bad' when one cannot be parsed."
  (let ((ngit-rerere--text text) (ngit-rerere--pos 0) (found nil) (sides nil) (out nil)
        (marker (concat (make-string size ?<) " ")) (from 0) (at 0))
    (while (and (not (eq found 'bad)) (setq at (string-search marker text at)))
      (if (not (or (= at 0) (= (aref text (1- at)) ?\n)))
          (setq at (1+ at))
        (push (ngit-rerere--plain (substring text from at)) out)
        (setq ngit-rerere--pos at)
        (ngit-rerere--line)
        (let ((conflict (ngit-rerere--conflict size)))
          (if (null conflict) (setq found 'bad)
            (setq found t from ngit-rerere--pos at from)
            (push (car conflict) out)
            (setq sides (cons "\0" (cons (nth 2 conflict)
                                         (cons "\0" (cons (nth 1 conflict) sides)))))))))
    (push (ngit-rerere--plain (substring text from)) out)
    (list found (ngit-hex (ngit-native-sha1 (apply #'concat (nreverse sides))))
          (apply #'concat (nreverse out)))))

(defun ngit-rerere--marker-size (repo path)
  (let ((value (cdr (assoc "conflict-marker-size"
                           (ngit-attrs repo path '("conflict-marker-size"))))))
    (if (and (stringp value) (> (string-to-number value) 0)) (string-to-number value) 7)))

(defun ngit-rerere--worktree (repo path) (expand-file-name path (ngit-repo-toplevel repo)))

(defun ngit-rerere--handle (repo path &optional output)
  "Look for conflicts in the work-tree file PATH (handle_file).
Return (FOUND HEX) with FOUND as in `ngit-rerere--normalize', or `bad'.
With OUTPUT, write the normalized text there."
  (let* ((file (ngit-rerere--worktree repo path))
         (text (and (file-readable-p file) (not (file-directory-p file)) (ngit--read-file file))))
    (if (null text)
        (progn (ngit-rerere--say "error: could not open '" path "': "
                                 (ngit-rerere--errno file) "\n")
               (list 'bad nil))
      (let ((result (ngit-rerere--normalize text (ngit-rerere--marker-size repo path))))
        (if (eq (car result) 'bad)
            (progn (when output (ngit-rerere--unlink output))
                   (ngit-rerere--say "error: could not parse conflict hunks in '" path "'\n"))
          (when output
            (condition-case nil (ngit-write-file output (nth 2 result))
              (file-error
               (ngit-rerere--say "error: could not write '" (ngit-hook-path-arg repo output)
                                 "': No such file or directory\n")
               (setq result (list 'bad nil))))))
        result))))

(defun ngit-rerere--merge (repo path base ours theirs &optional labels)
  "Merge as ll_merge does for PATH; return (TEXT . CLEAN)."
  (require 'ngit-merge-file)
  (let* ((driver (cdr (assoc "merge" (ngit-attrs repo path '("merge")))))
         (head (lambda (text) (ngit--byte-pos (substring text 0 (min 8000 (length text))) 0 0)))
         (style (ngit-config-get repo "merge.conflictstyle")))
    (if (or (eq driver 'unset) (equal driver "binary")
            (funcall head base) (funcall head ours) (funcall head theirs))
        (cons ours nil)
      (let ((merged (ngit-merge-file
                     base ours theirs :labels (or labels '(nil "" "")) :level 2
                     :style (cond ((equal style "diff3") 'diff3) ((equal style "zdiff3") 'zdiff3)
                                  (t 'merge))
                     :favor (if (equal driver "union") 'union 'none)
                     :marker-size (ngit-rerere--marker-size repo path))))
        (cons (car merged) (= (cdr merged) 0))))))

(defun ngit-rerere--present (repo id file)
  "Whether FILE of ID can be read; say so as read_mmfile does if not."
  (let ((path (ngit-rerere--path repo id file)))
    (or (file-readable-p path)
        (ngit-rerere--say "error: Could not stat " (ngit-rerere--shown repo id file) ": "
                          (ngit-rerere--errno path) "\n"))))

(defun ngit-rerere--try (repo id path current)
  "Apply the resolution ID records to CURRENT; return the text, or nil."
  (let ((pre (ngit-rerere--path repo id "preimage")) (post (ngit-rerere--path repo id "postimage")))
    (when (and (ngit-rerere--present repo id "preimage") (ngit-rerere--present repo id "postimage"))
      (let ((merged (ngit-rerere--merge repo path (ngit--read-file pre) current
                                        (ngit--read-file post))))
        (and (cdr merged) (car merged))))))

(defun ngit-rerere--replay (repo id path)
  "Resolve PATH the way ID records; return t on success (merge)."
  (let* ((this (ngit-rerere--path repo id "thisimage"))
         (text (and (not (eq (car (ngit-rerere--handle repo path this)) 'bad))
                    (ngit-rerere--try repo id path (ngit--read-file this)))))
    (when text
      ;; git marks the postimage as used with utime; writing it again does.
      (let ((post (ngit-rerere--path repo id "postimage")))
        (ngit-write-file post (ngit--read-file post)))
      (ngit-write-file (ngit-rerere--worktree repo path) text)
      t)))

;;;; Conflicts in the index

(defun ngit-rerere--walk (entries visit)
  "Call VISIT with each name of ENTRIES and its kind (check_one_conflict).
The kind is `resolved', `punted' or `three'.  As in git, stage 1 entries
that follow each other are passed over together, whatever their names."
  (let ((i 0) (n (length entries)))
    (while (< i n)
      (let* ((entry (aref entries i)) (name (aref entry 0)) (kind 'punted))
        (if (= (aref entry 3) 0) (setq kind 'resolved i (1+ i))
          (while (and (< i n) (= (aref (aref entries i) 3) 1)) (setq i (1+ i)))
          (when (< (1+ i) n)
            (let ((two (aref entries i)) (three (aref entries (1+ i))))
              (when (and (= (aref two 3) 2) (= (aref three 3) 3) (string= name (aref three 0))
                         (= (logand (aref two 2) #o170000) #o100000)
                         (= (logand (aref three 2) #o170000) #o100000))
                (setq kind 'three))))
          (while (and (< i n) (string= name (aref (aref entries i) 0))) (setq i (1+ i))))
        (funcall visit name kind)))))

(defun ngit-rerere--conflicts (entries)
  (let ((names nil))
    (ngit-rerere--walk entries (lambda (name kind) (when (eq kind 'three) (push name names))))
    (nreverse names)))

;;;; The work after a merge

(defun ngit-rerere--stage (repo paths)
  "Put the resolved PATHS into the index."
  (when ngit-rerere-index-bytes
    ;; git apply still holds the lock its own index is written through, so
    ;; staging fails there and takes that index along.
    (let* ((file (ngit-index-file repo)) (lock (ngit-lock file)))
      (unwind-protect (ngit-lock file)
        (if (stringp ngit-rerere-index-bytes) (ngit-commit-lock lock ngit-rerere-index-bytes)
          (ngit-delete-file file)
          (ngit-unlock lock)))))
  (aset repo 6 nil) (aset repo 7 nil)
  (ngit-cmd-add repo (cons "--" (mapcar (lambda (path) (concat ":(top,literal)" path)) paths)))
  (dolist (path paths)
    (ngit-rerere--say "Staged '" path "' using previous resolution.\n")))

(defun ngit-rerere--one (repo item auto)
  "Record or replay the resolution of ITEM (do_rerere_one_path).
Return t if AUTO and the path is now to be staged."
  (let* ((path (car item)) (id (cdr item)) (states nil) (variant 0) (done nil))
    (cond
     ;; Has the user resolved it already?
     ((and (aref id 1) (null (car (ngit-rerere--handle repo path))))
      (let ((post (ngit-rerere--path repo id "postimage")))
        (condition-case nil
            (ngit-write-file post (ngit--read-file (ngit-rerere--worktree repo path)) t)
          (file-error nil)))
      (ngit-rerere--set-state id (logior (ngit-rerere--state id) 1))
      (ngit-rerere--say "Recorded resolution for '" path "'.\n")
      (setcdr item nil)
      nil)
     (t
      (setq states (gethash (aref id 0) ngit-rerere--dirs))
      (while (and (not done) (< variant (length states)))
        (when (and (= (aref states variant) 3)
                   (ngit-rerere--replay repo (vector (aref id 0) variant) path))
          (setq done t)
          (when (and (aref id 1) (/= (aref id 1) variant)) (ngit-rerere--remove-variant repo id))
          (unless auto
            (ngit-rerere--say "Resolved '" path "' using previous resolution.\n"))
          (setcdr item nil))
        (setq variant (1+ variant)))
      (unless done
        (ngit-rerere--assign id)
        (ngit-rerere--handle repo path (ngit-rerere--path repo id "preimage"))
        (when (= (logand (ngit-rerere--state id) 1) 1)
          (ngit-delete-file (ngit-rerere--path repo id "postimage")))
        (ngit-rerere--set-state id 2)
        (ngit-rerere--say "Recorded preimage for '" path "'\n"))
      (and done auto)))))

(defun ngit-rerere-run (repo auto)
  "Record new conflicts and resolutions, and replay known ones (repo_rerere).
AUTO is t to stage what a replay resolved, `no' not to, and nil to follow
rerere.autoupdate."
  (setq auto (if auto (eq auto t) (ngit-config-bool repo "rerere.autoupdate" nil)))
  (ngit-rerere--session
   repo t
   (lambda (rr lock)
     (let ((staged nil))
       (dolist (path (ngit-rerere--conflicts (ngit-index-entries repo)))
         (let* ((result (ngit-rerere--handle repo path)) (found (car result))
                (old (assoc path rr)))
           (when (and found old)
             (ngit-rerere--remove-variant repo (cdr old))
             (setq rr (delq old rr)))
           (when (eq found t)
             (let* ((id (ngit-rerere--id repo (nth 1 result))) (dir (ngit-rerere--path repo id)))
               (setq rr (ngit-rerere--insert rr path id))
               (unless (file-directory-p dir) (ngit-make-directory dir))))))
       (dolist (item rr)
         (when (ngit-rerere--one repo item auto) (push (car item) staged)))
       (when staged (ngit-rerere--stage repo (nreverse staged)))
       (ngit-rerere--write rr lock)
       0))))

(defun ngit-rerere--drop (repo id)
  "Remove all that variant ID consists of (unlink_rr_item)."
  (ngit-rerere--unlink (ngit-rerere--path repo id "thisimage"))
  (ngit-rerere--remove-variant repo id))

(defun ngit-rerere-drop-session (repo)
  "Forget the outstanding conflicts and the preimages only they need."
  (ngit-rerere--session
   repo t
   (lambda (rr _lock)
     (dolist (item rr)
       (unless (= (ngit-rerere--state (cdr item)) 3)
         (ngit-rerere--drop repo (cdr item))
         (ngit-rerere--rmdir repo (cdr item))))
     (ngit-rerere--unlink (ngit-rerere--file repo))
     0)))

;;;; git rerere

(defun ngit-rerere--cached (repo entries path)
  "Make the conflict of PATH again from its stages in ENTRIES (handle_cache)."
  (let ((sides (vector nil "" "" "")))
    (mapc (lambda (entry)
            (when (and (/= (aref entry 3) 0) (string= (aref entry 0) path))
              (aset sides (aref entry 3) (cdr (ngit-read-object repo (aref entry 1))))))
          entries)
    (ngit-rerere--normalize
     (car (ngit-rerere--merge repo path (aref sides 1) (aref sides 2) (aref sides 3)
                              '(nil "ours" "theirs")))
     (ngit-rerere--marker-size repo path))))

(defun ngit-rerere--forget-one (repo entries path rr)
  "Drop the resolution recorded for PATH; return the new RR."
  (let ((conflict (ngit-rerere--cached repo entries path)))
    (if (not (eq (car conflict) t))
        (progn (ngit-rerere--say "error: could not parse conflict hunks in '" path "'\n") rr)
      (let* ((id (ngit-rerere--id repo (nth 1 conflict))) (found nil) (variant 0)
             (states (gethash (aref id 0) ngit-rerere--dirs)))
        (while (and (not found) (< variant (length states)))
          (aset id 1 variant)
          (when (= (aref states variant) 3)
            (ngit-write-file (ngit-rerere--path repo id "thisimage") (nth 2 conflict))
            (setq found (ngit-rerere--try repo id path (nth 2 conflict))))
          (setq variant (1+ variant)))
        (if (not found)
            (progn (ngit-rerere--say "error: no remembered resolution for '" path "'\n") rr)
          (ngit-delete-file (ngit-rerere--path repo id "postimage"))
          (ngit-write-file (ngit-rerere--path repo id "preimage") (nth 2 conflict))
          (ngit-rerere--say "Updated preimage for '" path "'\n"
                            "Forgot resolution for '" path "'\n")
          (ngit-rerere--insert rr path id))))))

(defun ngit-rerere--forget (repo paths)
  (require 'ngit-checkout)
  (let ((items (ngit-command-path-items repo (or paths '(".")))))
    (ngit-rerere--session
     repo t
     (lambda (rr lock)
       (let ((entries (ngit--checkout-unresolve repo (ngit-read-index repo) items)))
         (dolist (path (ngit-rerere--conflicts entries))
           (when (ngit--checkout-match-p items path)
             (setq rr (ngit-rerere--forget-one repo entries path rr)))))
       (ngit-rerere--write rr lock)
       0))))

(defun ngit-rerere--cutoff (repo key days now)
  "The time before which KEY lets records go, DAYS ago by default."
  (let ((value (ngit-config-get repo key)))
    (cond ((null value) (- now (* days 86400)))
          ((string-match-p "\\`-?[0-9]+\\'" value) (- now (* (string-to-number value) 86400)))
          (t (require 'ngit-maint) (ngit-maint--expiry value now)))))

(defun ngit-rerere-gc (repo)
  "Remove records that were not used for long (rerere_gc)."
  (ngit-rerere--session
   repo t
   (lambda (_rr _lock)
     (let* ((now (floor (float-time))) (empty nil)
            (resolved (ngit-rerere--cutoff repo "gc.rerereresolved" 60 now))
            (unresolved (ngit-rerere--cutoff repo "gc.rerereunresolved" 15 now))
            (time (lambda (file)
                    (let ((attrs (file-attributes file)))
                      (if attrs (floor (float-time (file-attribute-modification-time attrs))) 0)))))
       (dolist (hex (directory-files (expand-file-name "rr-cache" (ngit-repo-commondir repo))
                                     nil "\\`[0-9a-fA-F]\\{40\\}\\'" t))
         (let ((left nil) (variant 0) (id (ngit-rerere--id repo hex)))
           (while (< variant (length (gethash hex ngit-rerere--dirs)))
             (aset id 1 variant)
             (let* ((used (funcall time (ngit-rerere--path repo id "postimage")))
                    (then (if (/= used 0) used
                            (funcall time (ngit-rerere--path repo id "preimage")))))
               (when (and (/= then 0) (< then (if (/= used 0) resolved unresolved)))
                 (ngit-rerere--drop repo id))
               (when (/= (ngit-rerere--state id) 0) (setq left t)))
             (setq variant (1+ variant)))
           (unless left (push id empty))))
       (dolist (id empty) (ngit-rerere--rmdir repo id))
       0))))

(defun ngit-rerere--diff (repo rr)
  (dolist (item rr)
    (let ((texts (mapcar (lambda (pair)
                           (if (and (file-readable-p (car pair)) (not (file-directory-p (car pair))))
                               (ngit--read-file (car pair))
                             (ngit-rerere--say "error: Could not "
                                               (if (file-exists-p (car pair)) "open " "stat ") (cdr pair) ": "
                                               (ngit-rerere--errno (car pair)) "\n")
                             (ngit--flush)
                             (ngit--die "fatal: unable to generate diff for '%s'"
                                        (ngit-rerere--shown repo (cdr item)))))
                         (list (cons (ngit-rerere--path repo (cdr item) "preimage")
                                     (ngit-rerere--shown repo (cdr item) "preimage"))
                               (cons (ngit-rerere--worktree repo (car item)) (car item))))))
      (ngit--emit "--- a/" (car item) "\n+++ b/" (car item) "\n"
                  ;; These headers never name the function around a hunk.
                  (replace-regexp-in-string
                   "^\\(@@ -[0-9,]+ \\+[0-9,]+ @@\\).*" "\\1"
                   (ngit-xdiff-unified (car texts) (cadr texts) 3 t))))))

;;;###autoload
(defun ngit-cmd-rerere (repo args)
  (let ((auto nil) (words nil) (known "--rerere-autoupdate") (no "--no-rerere-autoupdate"))
    (while args
      (let ((arg (pop args)))
        (cond
         ((string= arg "--") (setq words (append (reverse args) words) args nil))
         ((string= arg "-h") (ngit--option-help "rerere"))
         ((and (string-prefix-p "--" arg) (string-prefix-p arg no) (string-prefix-p "--n" arg))
          (setq auto 'no))
         ((and (string-prefix-p "--" arg) (string-prefix-p arg known)) (setq auto t))
         ((and (string-prefix-p "-" arg) (not (string= arg "-")))
          (ngit--option-error "rerere" arg ""))
         (t (push arg words)))))
    (setq words (nreverse words))
    (let ((verb (car words)) (on (ngit-rerere-enabled-p repo)))
      (cond
       ((null verb) (if on (ngit-rerere-run repo auto) 0))
       ((string= verb "forget")
        (unless (cdr words)
          (ngit-rerere--say "warning: 'git rerere forget' without paths is deprecated\n"))
        (if on (ngit-rerere--forget repo (cdr words)) 0))
       ((not (member verb '("clear" "gc" "status" "remaining" "diff")))
        (require 'ngit-cli-usage)
        (ngit-rerere--say (ngit-cli--usage-text "rerere"))
        (ngit--die-with 129 ""))
       ((not on) 0)
       ((string= verb "clear") (ngit-rerere-drop-session repo))
       ((string= verb "gc") (ngit-rerere-gc repo))
       (t
        (ngit-rerere--session
         repo nil
         (lambda (rr _lock)
           (if (string= verb "diff") (ngit-rerere--diff repo rr)
             (when (string= verb "remaining")
               (ngit-rerere--walk
                (ngit-index-entries repo)
                (lambda (name kind)
                  (cond ((eq kind 'punted) (setq rr (ngit-rerere--insert rr name nil)))
                        ((eq kind 'resolved) (setq rr (delq (assoc name rr) rr)))))))
             (dolist (item rr) (ngit--emit (car item) "\n")))
           0)))))))

(provide 'ngit-rerere)

;;; ngit-rerere.el ends here
