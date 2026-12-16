;;; ngit-patch-am.el --- Mailbox application driver -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-patch)
;; am resolves, resets and merges through the sequencer; apply no longer
;; loads it for us.
(require 'ngit-sequencer)

(defun ngit-patch--am-dir (repo) (expand-file-name "rebase-apply" (ngit-repo-gitdir repo)))

(defun ngit-patch--am-write (repo name data)
  (ngit-write-file (expand-file-name name (ngit-patch--am-dir repo)) data))

(defun ngit-patch--am-state (repo mails)
  (let ((dir (ngit-patch--am-dir repo)) (n 0))
    (ngit-make-directory dir t)
    (dolist (mail mails)
      (setq n (1+ n))
      (ngit-patch--am-write repo (format "%04d" n) mail))
    (ngit-patch--am-write repo "next" "1\n")
    (ngit-patch--am-write repo "last" (format "%d\n" n))
    (ngit-patch--am-write repo "abort-safety" (concat (ngit-resolve-ref repo "HEAD") "\n"))
    (ngit--merge-write repo "ORIG_HEAD" (concat (ngit-resolve-ref repo "HEAD") "\n"))
    (dolist (pair '(("apply-opt" . "") ("applying" . "") ("keep" . "f\n")
                    ("messageid" . "f\n") ("quiet" . "f\n")
                    ("quoted-cr" . "") ("scissors" . "") ("sign" . "f\n")
                    ("threeway" . "f\n") ("utf8" . "t\n")))
      (ngit-patch--am-write repo (car pair) (cdr pair)))))

(defvar ngit-patch--am-no-verify nil)

(defun ngit-patch--am-no-verify-p (_repo)
  ngit-patch--am-no-verify)

(defun ngit-patch--am-date-ident (repo mail)
  (let* ((author (ngit-patch--mail-author mail))
         (from (concat (car author) " <" (cdr author) ">"))
         (date (or (ngit-patch--mail-header mail "Date") ""))
         (words (split-string date "[ ,:]+" t))
         (day (string-to-number (or (nth 1 words) "1")))
         (month (1+ (or (seq-position (append ngit--months nil) (nth 2 words)
                                      #'string=) 0)))
         (year (string-to-number (or (nth 3 words) "1970")))
         (hour (string-to-number (or (nth 4 words) "0")))
         (minute (string-to-number (or (nth 5 words) "0")))
         (second (string-to-number (or (nth 6 words) "0")))
         (tz (or (nth 7 words) "+0000"))
         (sign (if (string-prefix-p "-" tz) -1 1))
         (off (* sign (+ (* 3600 (string-to-number (substring tz 1 3)))
                         (* 60 (string-to-number (substring tz 3 5))))))
         (stamp (- (+ (* 86400 (ngit--days-from-civil year month day))
                      (* hour 3600) (* minute 60) second) off)))
    (ignore repo)
    (concat from " " (number-to-string stamp) " " tz)))

(defun ngit-patch--am-current (repo)
  (let* ((next (string-to-number (ngit--read-file (expand-file-name "next" (ngit-patch--am-dir repo)))))
         (last (string-to-number (ngit--read-file (expand-file-name "last" (ngit-patch--am-dir repo))))))
    (and (<= next last) (cons next (ngit--read-file (expand-file-name (format "%04d" next)
                                                                      (ngit-patch--am-dir repo)))))))

(defun ngit-patch--am-write-author-state (repo mail subject)
  "Write the current mail's author metadata before invoking hooks."
  (let* ((author (ngit-patch--mail-author mail))
         (date (or (ngit-patch--mail-header mail "Date") ""))
         (name (car author))
         (email (cdr author)))
    (ngit-patch--am-write
     repo "author-script"
     (concat "GIT_AUTHOR_NAME=" (ngit-seq-sq-quote name)
             "\nGIT_AUTHOR_EMAIL=" (ngit-seq-sq-quote email)
             "\nGIT_AUTHOR_DATE=" (ngit-seq-sq-quote date) "\n"))
    (ngit-patch--am-write
     repo "info" (concat "Author: " name "\nEmail: " email "\nSubject: " subject
                         "\nDate: " date "\n\n"))))

(defun ngit-patch--am-parent (repo)
  "Resolve HEAD freshly after pre-applypatch, as do_commit does."
  (aset repo 4 nil)
  (let* ((name "HEAD") (value (ngit-read-ref repo name)) (depth 0))
    (while (and value (string-prefix-p "ref: " value) (< depth 6))
      (setq name (substring value 5) value (ngit-read-ref repo name)
            depth (1+ depth)))
    (if (and value (ngit-hex-p value 40)) (downcase value)
      (ngit-native-write-stderr "applying to an empty history\n")
      ;; An absent symref target is unborn. A present, invalid ref cannot
      ;; be updated: retain am state and fail before writing any commit.
      (when value
        (ngit--die-with 128
                        "fatal: update_ref failed for ref 'HEAD': cannot lock ref 'HEAD': unable to resolve reference '%s': reference broken"
                        name))
      nil)))

(defun ngit-patch--am-run (repo)
  (let ((status 0) current)
    (ngit-patch--am-write repo "msg" "")
    (while (and (= status 0) (setq current (ngit-patch--am-current repo)))
      (let* ((number (car current)) (mail (cdr current))
             (message (ngit-patch--mail-message mail))
             (message-file (expand-file-name "final-commit" (ngit-patch--am-dir repo)))
             (subject (ngit-patch--subject message))
             (patch-data (substring mail (ngit-patch--mail-patch-start mail)))
             committing)
        (ngit-patch--am-write repo "final-commit" message)
        (ngit-patch--am-write-author-state repo mail subject)
        (ngit-patch--am-write repo "patch" patch-data)
        (unless (ngit-patch--am-no-verify-p repo)
          (when (/= (ngit-hook-run repo "applypatch-msg"
                                   (list (ngit-hook-path-arg repo message-file))) 0)
            (ngit--die-with 1 ""))
          (setq message (ngit--read-file message-file)
                subject (ngit-patch--subject message)))
        (ngit--emit "Applying: " subject "\n")
        (condition-case err
            (let* ((patches (ngit-patch--parse patch-data))
                   (prepared (progn
                               (unless patches
                                 (ngit--die-with 128 "error: No valid patches in input (allow with \"--allow-empty\")"))
                               (ngit-patch--prepare repo patches nil nil t))))
                (ngit-patch--preflight-windows repo prepared t)
                (ngit-patch--write-worktree repo prepared)
              (ngit-patch--write-index repo prepared t)
              ;; When pre-applypatch runs, git-am keeps its in-memory index
              ;; across the hook.  A hook may change the index file, but
              ;; write_index_as_tree writes the already loaded index back.
              (let* ((index (ngit-read-index repo))
                     (root (or (ngit-ct-root index) (ngit-ct-new)))
                     (tree (ngit-ct-update repo root (aref index 0)))
                     (hook-ran (and (not (ngit-patch--am-no-verify-p repo))
                                    (ngit-hook-exists-p repo "pre-applypatch")))
                     (hook-status (if hook-ran
                                      (ngit-hook-run repo "pre-applypatch")
                                    0)))
                (if (/= hook-status 0)
                    (setq status 1)
                  (setq committing t)
                  (when hook-ran
                    (ngit-write-index repo index (aref index 0) root))
                  (let* ((head (ngit-patch--am-parent repo))
                         (author (ngit-patch--am-date-ident repo mail)))
                    (let ((ngit-commit-replay-action "am"))
                      (ngit--finish-commit repo head (and head (list head)) tree message nil t nil
                                           (ngit-index-file repo) (ngit-ident repo "COMMITTER") author
                                           nil t nil t)))
                  (ngit-hook-run repo "post-applypatch")
                  (ngit-ref-delete-state repo "REBASE_HEAD")
                  (ngit-patch--am-write repo "abort-safety"
                                        (concat (ngit-resolve-ref repo "HEAD") "\n"))
                  (ngit-patch--am-write repo "next" (format "%d\n" (1+ number))))))
          (error
           (when (or committing (and (eq (car err) 'ngit-fatal)
                      (or (equal (cadr err) "fatal: ref updates aborted by hook")
                          (string-prefix-p "fatal: size_t overflow: " (cadr err)))))
             (signal (car err) (cdr err)))
           (setq status 128)
           (when (and (cdr err) (stringp (cadr err)) (not (equal (cadr err) "")))
             (ngit-native-write-stderr (concat (cadr err) "\n")))
           (ngit-patch--am-write repo "final-commit" message)
           (ngit--emit (format "Patch failed at %04d %s\n" number subject))
           (ngit-native-write-stderr
            (concat "hint: Use 'git am --show-current-patch=diff' to see the failed patch\n"
                    "hint: When you have resolved this problem, run \"git am --continue\".\n"
                    "hint: If you prefer to skip this patch, run \"git am --skip\" instead.\n"
                    "hint: To restore the original branch and stop patching, run \"git am --abort\".\n"
                    "hint: Disable this message with \"git config advice.mergeConflict false\"\n"))))))
    (when (and (= status 0) (not (ngit-patch--am-current repo)))
      (ngit--switch-delete-directory-tree (ngit-patch--am-dir repo)))
    status))

(defun ngit-patch--am-clear-branch-state (repo)
  "Clear branch state in the order used by git-am's clean_index."
  (ngit-commit-clear-merge-state repo)
  ;; remove_branch_state deletes AUTO_MERGE in both sequencer cleanup and
  ;; merge-state cleanup, even when the reference is already absent.
  (ngit-ref-delete-state repo "AUTO_MERGE"))

(defun ngit-patch--am-refresh-index (repo)
  "Refresh stat data before am's clean_index two-way reset."
  (let* ((index (ngit-read-index repo)) (entries (aref index 0))
         (checked (make-hash-table :test 'eql)))
    (ngit--reset-refresh repo index entries checked t)
    (ngit-write-index repo index entries (ngit-ct-root index) checked)))

(defun ngit-patch--am-reset-index (repo tree head-tree rev)
  "Refresh and reset for am, retaining clean_index's failure diagnostic."
  (ngit-patch--am-refresh-index repo)
  (condition-case err
      (ngit--reset-preserving repo tree head-tree rev nil)
    (ngit-fatal
     (let* ((message (cadr err))
            (tail (string-match
                   "\nfatal: Could not reset index file to revision '.*'\\.\\'" message)))
       (signal (car err)
               (cons (if tail (concat (substring message 0 tail)
                                     "\nfatal: failed to clean index") message)
                     (cddr err)))))))

(defun ngit-patch--am-control (repo control)
  (unless (file-directory-p (ngit-patch--am-dir repo))
    (ngit--die "fatal: Resolve operation not in progress, we are not resuming."))
  (cond
   ((string= control "--abort")
    (let* ((dir (ngit-patch--am-dir repo))
           (dirty (file-exists-p (expand-file-name "dirtyindex" dir)))
           (current (ngit-resolve-ref repo "HEAD"))
           (safety (string-trim-right
                    (ngit--read-file (expand-file-name "abort-safety" dir)))))
      (cond
       (dirty nil)
       ((not (equal current safety))
        (ngit-native-write-stderr
         (concat "warning: You seem to have moved HEAD since the last 'am' failure.\n"
                 "Not rewinding to ORIG_HEAD\n")))
       (t
        (let ((target (string-trim-right
                       (ngit--read-file (expand-file-name "ORIG_HEAD"
                                                         (ngit-repo-gitdir repo))))))
          ;; clean_index uses a two-way merge, preserving unrelated dirty
          ;; worktree paths whose index entries already match the target.
          (ngit-patch--am-reset-index repo (ngit-seq-tree repo target)
                                     (ngit-seq-tree repo current) target)
          (ngit-patch--am-clear-branch-state repo)
          (ngit-update-head repo target current (ngit-ident repo "COMMITTER")
                            "am --abort")))))
    (ngit--switch-delete-directory-tree (ngit-patch--am-dir repo)) 0)
   ((string= control "--skip")
    (let* ((cur (ngit-patch--am-current repo)) (head (ngit-resolve-ref repo "HEAD")))
      (ngit-patch--am-reset-index repo (ngit-seq-tree repo head)
                                 (ngit-seq-tree repo head) head)
      (ngit-patch--am-clear-branch-state repo)
      (ngit-ref-delete-state repo "REBASE_HEAD")
      ;; am_next refreshes abort-safety on skip as well as after a commit.
      (aset repo 4 nil)
      (ngit-patch--am-write repo "abort-safety" (concat (ngit-resolve-ref repo "HEAD") "\n"))
      (ngit-patch--am-write repo "next" (format "%d\n" (1+ (car cur))))
      (ngit-patch--am-run repo)))
   (t
    (ngit--commit-check-unmerged repo (ngit-index-entries repo))
    (let* ((cur (ngit-patch--am-current repo)) (mail (cdr cur))
           (message (or (ngit--read-file
                         (expand-file-name "final-commit" (ngit-patch--am-dir repo)))
                        (ngit-patch--mail-message mail)))
           (index (ngit-read-index repo))
           (root (or (ngit-ct-root index) (ngit-ct-new)))
           (tree (ngit-ct-update repo root (aref index 0)))
           (head (ngit-resolve-ref repo "HEAD")))
      (ngit--emit "Applying: " (ngit-patch--subject message) "\n")
      (if (equal tree (ngit-seq-tree repo head))
          (progn
            (ngit--emit
             (concat "No changes - did you forget to use 'git add'?\n"
                     "If there is nothing left to stage, chances are that something else\n"
                     "already introduced the same changes; you might want to skip this patch.\n"))
            (ngit-native-write-stderr
             (concat "hint: When you have resolved this problem, run \"git am --continue\".\n"
                     "hint: If you prefer to skip this patch, run \"git am --skip\" instead.\n"
                     "hint: To restore the original branch and stop patching, run \"git am --abort\".\n"
                     "hint: Disable this message with \"git config advice.mergeConflict false\"\n"))
            128)
        (let ((ngit-commit-replay-action "am"))
          (unless (ngit-patch--am-no-verify-p repo)
            (when (/= (ngit-hook-run repo "pre-applypatch") 0)
              (ngit--die-with 1 "")))
          ;; do_commit resolves the parent after pre-applypatch, which may
          ;; move HEAD. Retain the index loaded before the hook, as Git does.
          (ngit-write-index repo index (aref index 0) root)
          (setq head (ngit-patch--am-parent repo))
          (ngit--finish-commit repo head (and head (list head)) tree message nil t nil (ngit-index-file repo)
                               (ngit-ident repo "COMMITTER") (ngit-patch--am-date-ident repo mail)
                               nil t nil t))
        (ngit-hook-run repo "post-applypatch")
        (ngit-ref-delete-state repo "REBASE_HEAD")
        (ngit-patch--am-write repo "abort-safety" (concat (ngit-resolve-ref repo "HEAD") "\n"))
        (ngit-patch--am-write repo "next" (format "%d\n" (1+ (car cur))))
        (ngit-patch--am-run repo))))))

;;;###autoload
(defun ngit-cmd-am (repo args)
  (let ((ngit-patch--am-no-verify
         (and (seq-some (lambda (arg) (member arg '("-n" "--no-verify"))) args) t)))
    (setq args (seq-remove (lambda (arg) (member arg '("-n" "--no-verify"))) args))
  (if (and (= (length args) 1) (member (car args) '("--abort" "--continue" "--skip")))
      (ngit-patch--am-control repo (car args))
    (let* ((data (ngit-patch--read-inputs args)) (mails (ngit-patch--mails data)))
      (unless mails (ngit--die-with 128 "Patch format detection failed."))
      (when (file-directory-p (ngit-patch--am-dir repo))
        (ngit--die "fatal: previous rebase directory .git/rebase-apply still exists but mbox given."))
      (let* ((head (ngit-resolve-ref repo "HEAD"))
             (dirty (ngit-diff-tree-index repo (ngit-seq-tree repo head))))
        (ngit-ref-delete-state repo "REBASE_HEAD")
        (ngit-patch--am-state repo mails)
        (when dirty
          (ngit-patch--am-write repo "dirtyindex" "t\n")
          (ngit--die-with 128 "fatal: Dirty index: cannot apply patches (dirty: %s)"
                          (aref (car dirty) 0))))
      (ngit-patch--am-run repo)))))

;;;; am

(defun ngit-patch--mail-header-raw (mail name)
  "Header NAME of MAIL with RFC 2822 folding undone as mailinfo does:
each continuation line, right-trimmed, joins with its first blank as a
space."
  (let* ((text (concat "\n" mail))
         (headers-end (or (string-search "\n\n" text) (length text)))
         (pos (string-search (concat "\n" name ": ") text)))
    (when (and pos (< pos headers-end))
      (let* ((start (+ pos (length name) 3))
             (end (or (ngit--byte-pos text ?\n start) (length text)))
             (parts (list (substring text start end))))
        (while (and (< (1+ end) (length text))
                    (memq (aref text (1+ end)) '(?\s ?\t)))
          (let* ((cstart (1+ end))
                 (cend (or (ngit--byte-pos text ?\n cstart) (length text))))
            (push (concat " " (string-trim-right (substring text (1+ cstart) cend))) parts)
            (setq end cend)))
        (apply #'concat (nreverse parts))))))

(defun ngit-patch--q-decode (s)
  "decode_q_segment with rfc2047: =XX bytes and _ as space."
  (let ((out nil) (i 0) (n (length s)))
    (while (< i n)
      (let ((c (aref s i)))
        (cond ((and (= c ?=) (< (+ i 2) n)
                    (string-match-p "\\`[0-9A-Fa-f][0-9A-Fa-f]\\'" (substring s (1+ i) (+ i 3))))
               (push (unibyte-string (string-to-number (substring s (1+ i) (+ i 3)) 16)) out)
               (setq i (+ i 3)))
              ((= c ?_) (push " " out) (setq i (1+ i)))
              (t (push (substring s i (1+ i)) out) (setq i (1+ i))))))
    (apply #'concat (nreverse out))))

(defun ngit-patch--decode-header (s)
  "mailinfo decode_header for UTF-8 Q and B encoded words; whitespace
between two encoded words is dropped.  A malformed word leaves S as is."
  (setq s (ngit-patch--bytes s))
  (catch 'bad
    (let ((out nil) (in 0) (first t) (n (length s)))
      (while (let ((ep (string-search "=?" s in)))
               (when ep
                 (let ((gap (substring s in ep)))
                   (when (or first (string-match-p "[^ \t\n\r\v\f]" gap))
                     (push gap out)))
                 (let* ((cp (or (string-search "?" s (+ ep 2)) (throw 'bad s)))
                        (enc (if (< (+ cp 2) n) (aref s (1+ cp)) (throw 'bad s)))
                        (_ (unless (= (aref s (+ cp 2)) ??) (throw 'bad s)))
                        (end (or (string-search "?=" s (+ cp 3)) (throw 'bad s)))
                        (piece (substring s (+ cp 3) end)))
                   (push (pcase (downcase enc)
                           (?q (ngit-patch--q-decode piece))
                           (?b (base64-decode-string piece))
                           (_ (throw 'bad s)))
                         out)
                   (setq in (+ end 2) first nil))
                 t)))
      (push (substring s in) out)
      (apply #'concat (nreverse out)))))

(defun ngit-patch--cleanup-space (s)
  "mailinfo cleanup_space: each run of whitespace becomes one space."
  (replace-regexp-in-string "[ \t\n\r\v\f]+" " " s t t))

(defun ngit-patch--mail-header (mail name)
  "Header NAME of MAIL, unfolded and decoded."
  (let ((raw (ngit-patch--mail-header-raw mail name)))
    (and raw (ngit-patch--decode-header raw))))

(defun ngit-patch--cleanup-subject (s)
  "mailinfo cleanup_subject: drop leading Re:, blanks, colons and [...]
groups, then trim; then cleanup_space."
  (let ((at 0) (go t))
    (while (and go (< at (length s)))
      (let ((c (aref s at)))
        (cond ((and (memq c '(?r ?R)) (> (length s) (+ at 3))
                    (memq (aref s (1+ at)) '(?e ?E)) (= (aref s (+ at 2)) ?:))
               (setq s (concat (substring s 0 at) (substring s (+ at 3)))))
              ((memq c '(?\s ?\t ?:))
               (setq s (concat (substring s 0 at) (substring s (1+ at)))))
              ((and (= c ?\[) (string-search "]" s at))
               (setq s (concat (substring s 0 at) (substring s (1+ (string-search "]" s at))))))
              (t (setq go nil)))))
    (ngit-patch--cleanup-space (string-trim s "[ \t\n\r\v\f]+" "[ \t\n\r\v\f]+"))))

(defun ngit-patch--unquote-pairs (s)
  "mailinfo unquote_quoted_pair: \"...\" strings lose their quotes and
backslashes; (...) comments keep their parentheses."
  (let ((out nil) (i 0) (n (length s)))
    (while (< i n)
      (let ((c (aref s i)))
        (setq i (1+ i))
        (cond
         ((= c ?\")
          (let ((lit nil) (done nil))
            (while (and (not done) (< i n))
              (let ((d (aref s i)))
                (setq i (1+ i))
                (cond (lit (setq lit nil) (push (substring s (1- i) i) out))
                      ((= d ?\\) (setq lit t))
                      ((= d ?\") (setq done t))
                      (t (push (substring s (1- i) i) out)))))))
         ((= c ?\()
          (push "(" out)
          (let ((lit nil) (depth 1))
            (while (and (> depth 0) (< i n))
              (let ((d (aref s i)))
                (setq i (1+ i))
                (cond (lit (setq lit nil) (push (substring s (1- i) i) out))
                      ((= d ?\\) (setq lit t))
                      ((= d ?\() (push "(" out) (setq depth (1+ depth)))
                      ((= d ?\)) (push ")" out) (setq depth (1- depth)))
                      (t (push (substring s (1- i) i) out)))))))
         (t (push (substring s (1- i) i) out)))))
    (apply #'concat (nreverse out))))

(defun ngit-patch--sane-name (name email)
  "get_sane_name: the email when NAME is empty, over 60 bytes or has @<>."
  (if (or (string= name "") (> (length name) 60) (string-match-p "[@<>]" name)) email name))

(defun ngit-patch--mail-author (mail)
  "mailinfo handle_from: (NAME . EMAIL) of MAIL's From header."
  (let* ((from (ngit-patch--cleanup-space (or (ngit-patch--mail-header mail "From") "")))
         (f (ngit-patch--unquote-pairs from))
         (at (string-search "@" f)))
    (if (null at)
        ;; parse_bogus_from: "John Doe <johndoe>".
        (let* ((bra (string-search "<" from))
               (ket (and bra (string-search ">" from bra))))
          (if (not ket) (cons "" "")
            (let ((email (substring from (1+ bra) ket)))
              (cons (ngit-patch--sane-name (string-trim (substring from 0 bra)) email) email))))
      (let ((start at))
        (while (and (> start 0) (not (memq (aref f (1- start)) '(?\s ?\t ?\n ?\r ?\v ?\f ?<))))
          (setq start (1- start)))
        (when (and (> start 0) (= (aref f (1- start)) ?<))
          (setq f (concat (substring f 0 (1- start)) " " (substring f start))))
        (let* ((el (let ((j start))
                     (while (and (< j (length f)) (not (memq (aref f j) '(?\s ?\n ?\t ?\r ?\v ?\f ?>))))
                       (setq j (1+ j)))
                     (- j start)))
               (email (substring f start (+ start el)))
               (name (string-trim
                      (ngit-patch--cleanup-space
                       (concat (substring f 0 start)
                               (substring f (min (length f) (+ start el (if (< (+ start el) (length f)) 1 0)))))))))
          (when (and (> (length name) 1) (= (aref name 0) ?\() (= (aref name (1- (length name))) ?\)))
            (setq name (substring name 1 -1)))
          (cons (ngit-patch--sane-name name email) email))))))

(defun ngit-patch--mail-patch-start (mail)
  "Find mailinfo's first patch boundary after the mail headers."
  (let ((body (or (string-search "\n\n" mail) 0))
        (case-fold-search nil))
    ;; mailinfo keeps this boundary in the patch; apply counts even lines
    ;; it skips before a valid traditional or Git diff header.
    (or (string-match
         "^\\(?:diff -\\|Index: \\|---\\(?: [^ \t\r\n\v\f]\\|[ \t\r\v\f]*\n\\)\\)"
         mail body)
        (length mail))))

(defun ngit-patch--mail-message (mail)
  (let* ((subject (or (ngit-patch--mail-header mail "Subject") ""))
         (subject (ngit-patch--cleanup-subject subject))
         (sep (ngit-patch--mail-patch-start mail))
         (headers-end (string-search "\n\n" mail))
         (body (if (and sep headers-end (< (1+ headers-end) sep))
                   (substring mail (+ headers-end 2) sep) "")))
    (concat subject "\n" (if (string= body "") "" (concat "\n" (string-trim-right body) "\n")))))

(defun ngit-patch--mails (data)
  (let ((starts nil) (pos 0) (n (length data)) out)
    (when (string-prefix-p "From " data) (push 0 starts))
    ;; mailsplit also accepts a bare message beginning with From:.
    (when (string-prefix-p "From: " data) (push 0 starts))
    (while (and (< pos n) (setq pos (string-search "\nFrom " data pos)))
      (let* ((start (1+ pos)) (eol (ngit--byte-pos data ?\n start))
             (line (and eol (substring data start eol))))
        (when (and line (= (length line) 70)
                   (string-suffix-p " Mon Sep 17 00:00:00 2001" line))
          (push start starts)))
      (setq pos (+ pos 6)))
    (setq starts (nreverse starts))
    (while starts
      (let ((start (pop starts)))
        (push (substring data start (or (car starts) n)) out)))
    (nreverse out)))

(provide 'ngit-patch-am)

;;; ngit-patch-am.el ends here
