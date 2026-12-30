;;; ngit-commit.el --- git commit -*- lexical-binding: t; -*-

;;; Commentary:

;; git commit with explicit or edited messages (no signing).
;; The sequence follows builtin/commit.c: refresh the index (and stage
;; tracked changes for -a), update the cache tree, write the index
;; (through index.lock for -a, committed only on success), write
;; COMMIT_EDITMSG, then the commit object, the ref, the reflogs and the
;; summary.
;;
;; NeLisp's `format-time-string' always reports UTC, so the local offset
;; comes from the TZif file named by TZ or /etc/localtime, with its POSIX
;; footer rule (Mm.w.d DST transitions) beyond the last transition.

;;; Code:

(declare-function ngit-autostash-finish-merge "ngit-autostash" (repo &optional save))
(autoload 'ngit-notes-copy-rewritten "ngit-notes-command")
(declare-function ngit-editor-passwd "ngit-editor" ())
(declare-function ngit-editor-guess-ident "ngit-editor" (repo who name email &optional allow-default))

(require 'cl-lib)

(defvar ngit-editor-comment-character nil)
(autoload 'ngit--merge-file "ngit-merge")
(defvar ngit-editor-verbose 0)

(require 'ngit-add)
(require 'ngit-status)
(require 'ngit-xdiff)
(require 'ngit-diff)

(defvar ngit-commit-editing nil
  "Non-nil when commit hooks must retain the user's editor environment.")

(defvar ngit-commit-implicit-ident nil
  "Non-nil when the committer email came from the operating system.")

(defvar ngit--attr-index-entries)

(defvar ngit-commit-index-publish nil
  "Optional partial-commit callback publishing the real index before post hooks.")

(defvar ngit-commit-reword-partial nil
  "Non-nil while --fixup=reword is committing its prepared index.")

(defun ngit-commit-author-env (author)
  "Return the GIT_AUTHOR_* environment represented by AUTHOR."
  (let (env)
    (when author
      (let* ((open (string-search " <" author))
             (close (and open (string-search "> " author (+ open 2)))))
        (when close
          (setq env (list (concat "GIT_AUTHOR_NAME=" (substring author 0 open))
                          (concat "GIT_AUTHOR_EMAIL=" (substring author (+ open 2) close))
                          (concat "GIT_AUTHOR_DATE=@" (substring author (+ close 2))))))))
    env))

(defun ngit-commit--date-ident (value)
  "Return VALUE as an ident date, accepting Git's approximate date forms."
  (condition-case nil
      (ngit--parse-date value)
    (error
     (let ((stamp (condition-case nil
                      (ngit-rev--approxidate value)
                    (error nil))))
       (if (numberp stamp)
           (concat (number-to-string stamp) " " (ngit--tz-string (ngit-local-offset stamp)))
         (ngit--die "fatal: invalid date format: %s" value))))))

(defun ngit-commit--author-nickname (repo pattern)
  "Find an existing commit author matching PATTERN across refs reachable history."
  (let ((starts nil) (queue nil) (seen (make-hash-table :test 'equal)) (found nil))
    (let ((head (ngit-resolve-ref repo "HEAD")))
      (when head (push head starts)))
    (dolist (ref (ngit-list-refs repo "refs/"))
      (push (nth 1 ref) starts))
    (setq queue (nreverse starts))
    (let ((case-fold-search t))
      (while (and queue (not found))
        (let ((hex (pop queue)))
          (unless (gethash hex seen)
            (puthash hex t seen)
            (let* ((oid (condition-case nil
                            (ngit-peel repo hex 'commit)
                          (error nil)))
                   (data (and oid (cdr (ngit-read-object repo (ngit-unhex oid)))))
                   (parsed (and data (ngit-parse-commit data)))
                   (author (and parsed (ngit-header parsed "author"))))
              (when (and author (string-match-p pattern (car (ngit--split-ident author))))
                (setq found author))
              (when (and parsed (not found))
                (setq queue (append queue (ngit-header-all parsed "parent")))))))))
    (or found
        (ngit--die "fatal: --author '%s' is not 'Name <email>' and matches no existing author"
                   pattern))))

(defun ngit-commit--author-ident (repo inherited author-option date-option)
  "Return the AUTHOR ident, deriving from INHERITED and command overrides.
AUTHOR-OPTION accepts Git's explicit `Name <email>' form."
  (if (not (or author-option date-option))
      (or inherited (ngit-ident repo "AUTHOR"))
    (let* ((inherited-env (and inherited (ngit-commit-author-env inherited)))
           (author-parts
            (if author-option
                (if (string-match "\\`\\(.*?\\) *<\\([^<>]+\\)>\\'" author-option)
                    (list (concat "GIT_AUTHOR_NAME=" (match-string 1 author-option))
                          (concat "GIT_AUTHOR_EMAIL=" (match-string 2 author-option)))
                  (let ((nickname-env
                         (ngit-commit-author-env
                          (ngit-commit--author-nickname repo author-option))))
                    (list (nth 0 nickname-env) (nth 1 nickname-env))))
              (and inherited-env (list (nth 0 inherited-env) (nth 1 inherited-env)))))
           (date-env (or (and date-option
                              (list (concat "GIT_AUTHOR_DATE=@"
                                            (ngit-commit--date-ident date-option))))
                         (and inherited-env (list (nth 2 inherited-env)))))
           (process-environment
            (progn (require 'ngit-editor)
                   (ngit-editor-environment (append author-parts date-env)))))
      (ngit-ident repo "AUTHOR"))))

(defun ngit-commit-hook-env (index-file author &optional reflog-action)
  "Return Git's commit-hook environment for INDEX-FILE and AUTHOR."
  (let ((env (append (list (concat "GIT_INDEX_FILE=" index-file))
                     (unless ngit-commit-editing '("GIT_EDITOR=:"))
                     (ngit-commit-author-env author))))
    (when reflog-action
      (setq env (append env (list (concat "GIT_REFLOG_ACTION=" reflog-action)))))
    env))

(defun ngit-hook-path-arg (repo path)
  "Return PATH in the form Git passes to hooks from REPO's hook cwd."
  (let* ((root (ngit-repo-toplevel repo))
         (gitdir (directory-file-name (expand-file-name (ngit-repo-gitdir repo))))
         (ordinary (and root
                        (equal gitdir (directory-file-name
                                       (expand-file-name ".git" root))))))
    (if (and ordinary (file-name-absolute-p path))
        (ngit--hook-relative-path path root)
      path)))

(declare-function ngit-hook--gitdir "ngit-hook" (repo))

(defun ngit-commit-run-hook (repo name index-file author &optional args input reflog-action)
  "Run commit hook NAME with Git's index, author and editor environment."
  (if (not (ngit-hook-exists-p repo name)) 0
    (when (and args (member name '("prepare-commit-msg" "commit-msg")))
      (setq args (cons (ngit-hook-path-arg repo (car args)) (cdr args))))
    (ngit-hook--run repo name args input
                    (ngit-commit-hook-env
                     (cond
                      ((string-suffix-p ".lock" index-file) index-file)
                      ((equal index-file (ngit-index-file repo))
                       (or (getenv "GIT_INDEX_FILE")
                           (concat (file-name-as-directory
                                    (or (ngit-hook--gitdir repo) ".git")) "index")))
                      (t (ngit-hook-path-arg repo index-file)))
                     author reflog-action))))

(defun ngit-commit-read-hook-index (repo index-file)
  "Read INDEX-FILE after a hook, without retaining it in REPO's cache."
  (let ((saved (getenv "GIT_INDEX_FILE")) index)
    (unwind-protect
        (progn
          (setenv "GIT_INDEX_FILE" index-file)
          (aset repo 6 nil)
          (setq index (ngit-read-index repo)))
      (setenv "GIT_INDEX_FILE" saved)
      (aset repo 6 nil))
    index))

(defun ngit-commit-clean-hook-message (repo data comments)
  "Clean hook-written message DATA, removing comment lines when COMMENTS."
  (ngit-stripspace
   (if (not comments) data
     (let ((prefix (or (ngit-config-get repo "core.commentstring")
                       (ngit-config-get repo "core.commentchar") "#")))
       (mapconcat #'identity
                  (seq-remove (lambda (line) (string-prefix-p prefix line))
                              (split-string data "\n"))
                  "\n")))))

;;;; Time zones

(defun ngit--days-from-civil (y m d)
  (let* ((y (if (<= m 2) (1- y) y))
         (era (/ (if (>= y 0) y (- y 399)) 400))
         (yoe (- y (* era 400)))
         (doy (+ (/ (+ (* 153 (if (> m 2) (- m 3) (+ m 9))) 2) 5) (1- d)))
         (doe (+ (* yoe 365) (/ yoe 4) (- (/ yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(defun ngit--posix-offset (s pos)
  "Parse a POSIX TZ offset ([+-]hh[:mm[:ss]]) at POS; return (SECONDS . NEXT).
SECONDS is west of UTC, as written."
  (let ((sign 1) (parts nil) (n (length s)))
    (when (and (< pos n) (memq (aref s pos) '(?+ ?-)))
      (when (= (aref s pos) ?-) (setq sign -1))
      (setq pos (1+ pos)))
    (while (progn
             (let ((v 0))
               (while (and (< pos n) (<= ?0 (aref s pos) ?9))
                 (setq v (+ (* v 10) (- (aref s pos) ?0)) pos (1+ pos)))
               (push v parts))
             (and (< pos n) (= (aref s pos) ?:) (setq pos (1+ pos)))))
    (setq parts (nreverse parts))
    (cons (* sign (+ (* 3600 (or (nth 0 parts) 0)) (* 60 (or (nth 1 parts) 0)) (or (nth 2 parts) 0)))
          pos)))

(defun ngit--posix-name-end (s pos)
  (if (and (< pos (length s)) (= (aref s pos) ?<))
      (1+ (or (ngit--byte-pos s ?> pos) (1- (length s))))
    (while (and (< pos (length s))
                (let ((c (aref s pos))) (or (<= ?a c ?z) (<= ?A c ?Z))))
      (setq pos (1+ pos)))
    pos))

(defun ngit--mrule-day (year spec)
  "Return the day number (days since epoch) of rule Mm.w.d in YEAR."
  (let* ((f (mapcar #'string-to-number (split-string spec "\\.")))
         (m (nth 0 f)) (w (nth 1 f)) (d (nth 2 f))
         (first (ngit--days-from-civil year m 1))
         (dow (mod (+ first 4) 7))
         (day (+ 1 (mod (- d dow) 7) (* 7 (1- w))))
         (mdays (- (ngit--days-from-civil (if (= m 12) (1+ year) year) (if (= m 12) 1 (1+ m)) 1)
                   first)))
    (while (> day mdays) (setq day (- day 7)))
    (+ first (1- day))))

(defun ngit--posix-tz-offset (s time)
  "Return the UTC offset in seconds east for POSIX TZ string S at TIME."
  (let* ((p (ngit--posix-name-end s 0))
         (std (ngit--posix-offset s p))
         (stdoff (- (car std)))
         (p (cdr std)))
    (if (>= p (length s))
        stdoff
      (let* ((p2 (ngit--posix-name-end s p))
             (dstoff (if (and (< p2 (length s)) (/= (aref s p2) ?,))
                         (- (car (ngit--posix-offset s p2)))
                       (+ stdoff 3600)))
             (comma (ngit--byte-pos s ?, p2))
             (rules (and comma (split-string (substring s (1+ comma)) ","))))
        (if (not (and (= (length rules) 2)
                      (string-prefix-p "M" (car rules)) (string-prefix-p "M" (cadr rules))))
            stdoff
          (let* ((year (car (ngit--civil (floor (+ time stdoff) 86400))))
                 (edge (lambda (rule off)
                         (let* ((slash (ngit--byte-pos rule ?/ 0))
                                (at (if slash (car (ngit--posix-offset rule (1+ slash))) 7200)))
                           (- (+ (* 86400 (ngit--mrule-day year (substring rule 1 slash))) at) off))))
                 (start (funcall edge (car rules) stdoff))
                 (end (funcall edge (cadr rules) dstoff)))
            (if (if (< start end) (and (<= start time) (< time end))
                  (not (and (<= end time) (< time start))))
                dstoff
              stdoff)))))))

(defun ngit--be32s (s pos)
  (let ((v (ngit--be32 s pos))) (if (>= v #x80000000) (- v #x100000000) v)))

(defun ngit--be64s (s pos)
  (let ((v (logior (ash (ngit--be32 s pos) 32) (ngit--be32 s (+ pos 4)))))
    (if (>= (aref s pos) 128) (- v (ash 1 64)) v)))

(defun ngit--tzif-offset (data time)
  "Return the UTC offset (seconds east) at TIME from TZif DATA, or nil."
  (when (and (> (length data) 44) (string= (substring data 0 4) "TZif"))
    (let* ((v2 (/= (aref data 4) 0))
           (counts (lambda (p) (mapcar (lambda (i) (ngit--be32 data (+ p 20 (* 4 i)))) '(0 1 2 3 4 5))))
           (c (funcall counts 0))
           (base 44) (tsize 4))
      (when v2
        ;; Skip the 32-bit block to the 64-bit header.
        (setq base (+ 44 (* 5 (nth 3 c)) (* 6 (nth 4 c)) (nth 5 c) (* 8 (nth 2 c))
                      (nth 1 c) (nth 0 c)))
        (setq c (funcall counts base) base (+ base 44) tsize 8))
      (let* ((timecnt (nth 3 c)) (typecnt (nth 4 c))
             (times base)
             (idxs (+ times (* tsize timecnt)))
             (types (+ idxs timecnt))
             (lo 0) (hi timecnt) (last -1))
        ;; Transition times ascend (RFC 8536 3.2): binary search for the
        ;; last one at or before TIME.  A linear scan read every 64-bit
        ;; time, about 10M instructions a call for a zone like New York.
        (while (< lo hi)
          (let ((mid (/ (+ lo hi) 2)))
            (if (<= (if v2 (ngit--be64s data (+ times (* 8 mid)))
                      (ngit--be32s data (+ times (* 4 mid))))
                    time)
                (setq lo (1+ mid))
              (setq hi mid))))
        (setq last (1- lo))
        (let* ((footer (and v2 (= last (1- timecnt))
                            (let* ((p (+ types (* 6 typecnt) (nth 5 c) (* 12 (nth 2 c))
                                         (nth 1 c) (nth 0 c))))
                              (and (< (1+ p) (length data)) (= (aref data p) ?\n)
                                   (let ((e (ngit--byte-pos data ?\n (1+ p))))
                                     (and e (> e (1+ p)) (substring data (1+ p) e))))))))
          (if footer
              (ngit--posix-tz-offset footer time)
            (ngit--be32s data (+ types (* 6 (if (>= last 0) (aref data (+ idxs last)) 0))))))))))

(defun ngit-local-offset (time)
  "Return the local UTC offset in seconds east at epoch TIME."
  (let* ((tz (getenv "TZ"))
         (tz (if (and tz (string-prefix-p ":" tz)) (substring tz 1) tz))
         (file (cond ((null tz) "/etc/localtime")
                     ((string= tz "") nil)
                     ((file-name-absolute-p tz) tz)
                     ((file-exists-p (concat "/usr/share/zoneinfo/" tz))
                      (concat "/usr/share/zoneinfo/" tz)))))
    (or (and file (file-readable-p file) (ngit--tzif-offset (ngit--read-file file) time))
        (and tz (not (string= tz "")) (ngit--posix-tz-offset tz time))
        0)))

(defun ngit--tz-string (off)
  (let ((a (abs off)))
    (format "%s%02d%02d" (if (< off 0) "-" "+") (/ a 3600) (/ (% a 3600) 60))))

;;;; Identities

(defun ngit--parse-date (s)
  "Parse a GIT_*_DATE value into \"STAMP TZ\": raw (\"[@]STAMP [TZ]\") or
ISO 8601 (\"YYYY-MM-DD[T ]HH:MM[:SS][ ][TZ]\")."
  (let ((case-fold-search nil))
    (cond
     ((string-match "\\`@?\\([0-9]+\\)\\(?: +\\([-+][0-9][0-9]:?[0-9][0-9]\\)\\)?\\'" s)
      (let ((stamp (string-to-number (match-string 1 s))) (tz (match-string 2 s)))
        (concat (number-to-string stamp) " "
                (if tz (replace-regexp-in-string ":" "" tz)
                  (ngit--tz-string (ngit-local-offset stamp))))))
     ((string-match "\\`\\([0-9]\\{4\\}\\)-\\([0-9][0-9]\\)-\\([0-9][0-9]\\)[T ]\\([0-9][0-9]\\):\\([0-9][0-9]\\)\\(?::\\([0-9][0-9]\\)\\)? *\\(Z\\|[-+][0-9][0-9]:?[0-9][0-9]\\)?\\'" s)
      (let* ((n (lambda (i) (string-to-number (or (match-string i s) "0"))))
             (local (+ (* 86400 (ngit--days-from-civil (funcall n 1) (funcall n 2) (funcall n 3)))
                       (* 3600 (funcall n 4)) (* 60 (funcall n 5)) (funcall n 6)))
             (tz (match-string 7 s))
             ;; Git 2.47.3 date.c parse_date_basic passes tm_isdst = -1 to
             ;; mktime.  Away from a UTC offset change (none within three
             ;; hours) the wall time is unambiguous and the plain offset
             ;; lookup is exact; only gap and overlap times need the glibc
             ;; mktime emulation in ngit-date, which costs a file load.
             (stamp (and (null tz)
                         (let* ((guess (- local (ngit-local-offset
                                                 (- local (ngit-local-offset local)))))
                                (off (ngit-local-offset guess)))
                           (if (and (= off (ngit-local-offset (- guess 10800)))
                                    (= off (ngit-local-offset (+ guess 10800)))
                                    (= guess (- local off)))
                               guess
                             (require 'ngit-date)
                             (ngit--approxidate-mktime local 'unset)))))
             (off (cond ((null tz) (- local stamp))
                        ((string= tz "Z") 0)
                        (t (let ((d (replace-regexp-in-string ":" "" tz)))
                             (* (if (= (aref d 0) ?-) -1 1)
                                (+ (* 3600 (string-to-number (substring d 1 3)))
                                   (* 60 (string-to-number (substring d 3 5))))))))))
        (concat (number-to-string (if (null tz) stamp (- local off))) " " (ngit--tz-string off))))
     (t (require 'ngit-editor) (ngit-editor-date s)))))

(defun ngit--now-date ()
  (let ((now (floor (float-time))))
    (concat (number-to-string now) " " (ngit--tz-string (ngit-local-offset now)))))

(defconst ngit-commit-ident-crud
  "[<>]\\|[\000- ,:;\"\\\\']\\(?:\n\\|\\'\\)\\|\\(?:\\`\\|\n\\)[\000- ,:;\"\\\\']"
  "Matches a name and an email with a line end between that git would clean.")

(defun ngit-ident (repo who &optional allow-default)
  "Return \"Name <email> STAMP TZ\" for WHO, \"AUTHOR\" or \"COMMITTER\".
ALLOW-DEFAULT permits fallback identity fields when listing variables."
  (let* ((role (downcase who))
         (name (or (getenv (concat "GIT_" who "_NAME"))
                   (ngit-config-get repo (concat role ".name"))
                   (ngit-config-get repo "user.name")))
         (email (or (getenv (concat "GIT_" who "_EMAIL"))
                    (ngit-config-get repo (concat role ".email"))
                    (ngit-config-get repo "user.email")))
         (date (getenv (concat "GIT_" who "_DATE"))))
    (unless (and name email)
      (require 'ngit-editor)
      (when (and (equal who "COMMITTER") (not email)
                 (or (not (getenv "EMAIL")) (equal (getenv "EMAIL") "")))
        (setq ngit-commit-implicit-ident t))
      (let ((guessed (ngit-editor-guess-ident repo who name email allow-default)))
        (setq name (car guessed) email (cdr guessed))))
    (when (equal name "")
      (unless allow-default (ngit--die "fatal: empty ident name (for <%s>) not allowed" email))
      (require 'ngit-editor)
      (setq name (car (ngit-editor-passwd))))
    (when (string-match-p ngit-commit-ident-crud (concat name "\n" email))
      (require 'ngit-editor)
      (when (and (not allow-default) (equal (ngit-editor-ident-clean name) ""))
        (ngit--die "fatal: name consists only of disallowed characters: %s" name))
      (setq name (ngit-editor-ident-clean name) email (ngit-editor-ident-clean email)))
    ;; `getenv' returns multibyte strings on runtimes that follow GNU Emacs;
    ;; a multibyte date would turn the unibyte message bytes it is
    ;; concatenated with into raw-byte characters, so encode every part.
    (concat (encode-coding-string name 'utf-8) " <" (encode-coding-string email 'utf-8) "> "
            (encode-coding-string
             (if (and date (not (equal date ""))) (ngit--parse-date date) (ngit--now-date))
             'utf-8))))

;;;; Messages

(defun ngit-stripspace (msg)
  "git's strbuf_stripspace without comment stripping."
  (let ((lines (split-string msg "\n")) (out nil) (empties 0))
    (when (string-suffix-p "\n" msg) (setq lines (butlast lines)))
    (dolist (line lines)
      (let ((len (length line)))
        (while (and (> len 0) (memq (aref line (1- len)) '(?\s ?\t ?\r)))
          (setq len (1- len)))
        (if (= len 0)
            (setq empties (1+ empties))
          (when (and (> empties 0) out) (push "\n" out))
          (setq empties 0)
          (push (substring line 0 len) out)
          (push "\n" out))))
    (apply #'concat (nreverse out))))

(defun ngit--message-body (data)
  "Return the message of commit DATA (after the header)."
  (let ((i (string-match "\n\n" data)))
    (if i (substring data (+ i 2)) "")))

(defun ngit--commit-message-args (messages)
  "Build repeated -m MESSAGES as builtin/commit.c opt_parse_m does."
  (let ((buffer ""))
    (dolist (message (reverse messages))
      (when (> (length buffer) 0) (setq buffer (concat buffer "\n")))
      (setq buffer (concat buffer message))
      (when (and (> (length buffer) 0) (not (string-suffix-p "\n" buffer)))
        (setq buffer (concat buffer "\n"))))
    buffer))

(defun ngit--commit-subject (message)
  "Return the first nonblank paragraph of MESSAGE, like Git's %s formatter."
  (let ((start 0))
    (while (and (< start (length message))
                (memq (aref message start) '(?\s ?\t ?\r ?\v ?\f ?\n)))
      (setq start (1+ start)))
    (ngit--subject (substring message start))))

(defun ngit--commit-after-subject (message)
  "Return MESSAGE after its first nonblank paragraph."
  (let ((start 0))
    (while (and (< start (length message))
                (let ((end (or (ngit--byte-pos message ?\n start) (length message))))
                  (string-match-p "\\`[ \t\r\v\f]*\\'" (substring message start end))))
      (setq start (let ((end (ngit--byte-pos message ?\n start)))
                    (if end (1+ end) (length message)))))
    (let ((separator (string-match "\n[ \t\r\v\f]*\n" message start)))
      (if separator (substring message (match-end 0)) ""))))

(defun ngit--subject (msg)
  "Return the first paragraph of MSG with its lines joined by spaces."
  (let ((out nil))
    (catch 'done
      (dolist (line (split-string msg "\n"))
        (let ((len (length line)))
          (while (and (> len 0) (memq (aref line (1- len)) '(?\s ?\t ?\r ?\v ?\f)))
            (setq len (1- len)))
          (when (= len 0) (throw 'done nil))
          (push (substring line 0 len) out))))
    (mapconcat #'identity (nreverse out) " ")))

(defun ngit--reflog-message (msg)
  "git's copy_reflog_msg: collapse whitespace runs, trim both ends."
  (let ((msg (ngit-refname-bytes msg)) (out nil) (wasspace t))
    (dotimes (i (length msg))
      (let* ((c (aref msg i)) (sp (memq c '(?\s ?\t ?\n ?\r ?\v ?\f))))
        (unless (and wasspace sp)
          (setq wasspace sp)
          (push (if sp ?\s c) out))))
    (while (and out (= (car out) ?\s)) (pop out))
    (apply #'unibyte-string (nreverse out))))

;;;; Refs

(defvar ngit--force-reflog nil)

(defun ngit--reflog-file (repo ref)
  (let* ((ref (ngit-refname-bytes ref))
         (dir (if (or (string= ref "HEAD") (not (string-prefix-p "refs/" ref)))
                  (ngit-repo-gitdir repo)
                (ngit-repo-commondir repo))))
    (expand-file-name (concat "logs/" ref) dir)))

(defun ngit--reflog-enabled-p (repo ref file)
  (let* ((setting (ngit-config-get repo "core.logallrefupdates"))
         (always (equal setting "always"))
         (auto (if (null setting) (ngit-repo-toplevel repo)
                 (or always (ngit-config-bool repo "core.logallrefupdates" nil)))))
    (or (equal (ngit-refname-bytes ref) ngit--force-reflog)
        (file-exists-p file)
        always
        (and auto (or (string= ref "HEAD") (string-prefix-p "refs/heads/" ref)
                      (string-prefix-p "refs/remotes/" ref) (string-prefix-p "refs/notes/" ref))))))

(defun ngit--append-reflog (repo ref old new ident msg)
  (let ((file (ngit--reflog-file repo ref)))
    (when (ngit--reflog-enabled-p repo ref file)
      (ngit-repo-make-directory repo (file-name-directory file))
      (ngit-write-file
       file (concat (or old ngit-hash-null) " " new " " ident
                    (and msg (concat "\t" (ngit--reflog-message msg))) "\n")
       nil t)
      (ngit-repo-adjust-shared-permissions repo file))))

(defun ngit-update-head (repo new old ident msg &optional check-unborn)
  "Point HEAD (or the branch it names) at NEW, logging MSG.
Check a non-nil OLD under lock.  CHECK-UNBORN also checks that a nil OLD
still denotes an absent ref; otherwise a nil OLD is an unchecked update."
  (let* ((chain (ngit-ref-chain repo "HEAD"))
         (ref (car (last chain)))
         (file (ngit--ref-file repo ref))
         (lock (progn (ngit-repo-make-directory repo (file-name-directory file)) (ngit-repo-lock repo file)))
         input head-lock)
    (unwind-protect
        (progn
          (let ((raw (ngit-read-ref repo ref)))
            (when (and (string-prefix-p "refs/" ref) (ngit-ref-broken-value-p raw))
              (ngit--die "fatal: cannot lock ref 'HEAD': unable to resolve reference '%s': reference broken"
                         ref)))
          (unless (string= ref "HEAD")
            (setq head-lock (ngit-repo-lock repo (ngit--ref-file repo "HEAD"))))
          ;; Check the expected value while both files are locked, before
          ;; invoking the prepared transaction hook.  A prior hook may have
          ;; moved the ref (including its packed value) since commit began.
          (aset repo 4 nil)
          (when (or old check-unborn)
            (let ((current (ngit-resolve-ref repo ref)))
              (unless (equal current old)
                (ngit--die "fatal: cannot lock ref '%s': is at %s but expected %s"
                           ref (or current ngit-hash-null)
                           (or old ngit-hash-null)))))
          (setq input
                (ngit-ref-prepare
                 repo (if (string= ref "HEAD") (list (list old new "HEAD"))
                        (list (list nil new "HEAD") (list old new ref)))
                 nil (delq nil (list lock head-lock))))
          ;; The files backend neither rewrites nor logs a ref that
          ;; already has the value; a symbolic HEAD still logs below.
          (if (equal (ngit-read-ref repo ref) new)
              (ngit-unlock lock)
            (ngit-commit-lock lock (concat new "\n")))
          (setq lock nil)
          (unless (equal old new)
            (ngit--append-reflog repo ref old new ident msg))
          (dolist (via (cdr (reverse chain)))
            (ngit--append-reflog repo via old new ident msg))
          (when head-lock (ngit-unlock head-lock) (setq head-lock nil))
          (ngit-ref-finish repo input))
      (when lock (ngit-unlock lock))
      (when head-lock (ngit-unlock head-lock)))
    ref))

;;;; Summary

(defun ngit--pprint-rename (a b)
  (if (or (ngit--needs-quote-p a) (ngit--needs-quote-p b))
      (concat (ngit-quote-path a) " => " (ngit-quote-path b))
    (let* ((la (length a)) (lb (length b))
           (at (lambda (s i) (if (< i (length s)) (aref s i) 0)))
           (pfx 0) (i 0))
      (while (and (< i la) (< i lb) (= (aref a i) (aref b i)))
        (when (= (aref a i) ?/) (setq pfx (1+ i)))
        (setq i (1+ i)))
      (let* ((adj (if (> pfx 0) 1 0)) (oa la) (ob lb) (sfx 0))
        (while (and (<= (- pfx adj) oa) (<= (- pfx adj) ob)
                    (= (funcall at a oa) (funcall at b ob)))
          (when (= (funcall at a oa) ?/) (setq sfx (- la oa)))
          (setq oa (1- oa) ob (1- ob)))
        (let ((am (max 0 (- la pfx sfx))) (bm (max 0 (- lb pfx sfx))))
          (if (> (+ pfx sfx) 0)
              (concat (substring a 0 pfx) "{" (substring a pfx (+ pfx am)) " => "
                      (substring b pfx (+ pfx bm)) "}" (substring a (- la sfx)))
            (concat (substring a pfx (+ pfx am)) " => " (substring b pfx (+ pfx bm)))))))))

(defun ngit--count-lines (s)
  "Number of lines in S, a final unterminated line included."
  (if (> (length s) 16384)
      ;; The native `count-lines' of a buffer wins past ~16 KB (2.3 MB:
      ;; 16.5 -> 3 ms) despite the buffer setup that dominates small strings.
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert s)
        (count-lines (point-min) (point-max)))
   (ngit--count-lines-scan s)))

(defun ngit--count-lines-scan (s)
  "`ngit--count-lines' by native newline search, for short S."
  (let ((n 0) (i 0) (len (length s)))
    (while (and (< i len) (setq i (string-search "\n" s i)))
      (setq n (1+ n) i (1+ i)))
    (if (and (> len 0) (/= (aref s (1- len)) ?\n)) (1+ n) n)))

(defun ngit--count-changed-lines (old new &optional context)
  "Return (ADDED . DELETED) lines between OLD and NEW, as git's diffstat
\(`ngit-xdiff-changed-lines'; a missing side only counts lines)."
  (cond ((string= old new) (cons 0 0))
        ((and (not ngit-xdiff--whitespace-options) (not ngit-xdiff-ignore-regexes)
              (string= old ""))
         (cons (ngit--count-lines new) 0))
        ((and (not ngit-xdiff--whitespace-options) (not ngit-xdiff-ignore-regexes)
              (string= new ""))
         (cons 0 (ngit--count-lines old)))
        (t (ngit-xdiff-changed-lines old new context))))

(defun ngit--commit-diffstat (repo old-tree new-tree)
  "Emit git's shortstat and summary from OLD-TREE (nil = empty) to NEW-TREE."
  (require 'ngit-rename)
  (let ((changes (ngit-diffcore-rename
                    repo (ngit-submodule-filter repo (ngit-diff-trees repo old-tree new-tree)
                                                'config)))
        (files 0) (adds 0) (dels 0) (summary nil))
    (dolist (c changes)
      (let* ((path (aref c 0)) (status (aref c 1))
             (old-mode (aref c 2)) (new-mode (aref c 4)))
        (setq files (1+ files))
        (unless (and (= status ?R) (= (ngit-similarity-percent c) 100))
          (let ((old (ngit--diff-blob repo old-mode (aref c 3)))
                (new (ngit--diff-blob repo new-mode (aref c 5))))
            (unless (or (ngit--binary-p repo path old) (ngit--binary-p repo path new))
              (let ((r (ngit--count-changed-lines old new)))
                (setq adds (+ adds (car r)) dels (+ dels (cdr r)))))))
        (pcase status
          (?A (push (format " create mode %06o %s\n" new-mode (ngit-quote-path path)) summary))
          (?D (push (format " delete mode %06o %s\n" old-mode (ngit-quote-path path)) summary))
          (?R (push (format " rename %s (%d%%)\n" (ngit--pprint-rename (aref c 8) path)
                            (ngit-similarity-percent c)) summary)
              (unless (= old-mode new-mode)
                (push (format " mode change %06o => %06o\n" old-mode new-mode) summary)))
          (_ (unless (= old-mode new-mode)
               (push (format " mode change %06o => %06o %s\n" old-mode new-mode
                             (ngit-quote-path path))
                     summary))))))
    (when (> files 0)
      (ngit--emit (format (if (= files 1) " %d file changed" " %d files changed") files)
                  (if (or (> adds 0) (= dels 0))
                      (format (if (= adds 1) ", %d insertion(+)" ", %d insertions(+)") adds)
                    "")
                  (if (or (> dels 0) (= adds 0))
                      (format (if (= dels 1) ", %d deletion(-)" ", %d deletions(-)") dels)
                    "")
                  "\n")
      (apply #'ngit--emit (nreverse summary)))))

;;;; Refreshing the index

(autoload 'ngit-refresh-entries "ngit-index-refresh")

;;;; The command

(autoload 'ngit--commit-dry-status "ngit-commit-preview")

(defun ngit--commit-tree-of (repo hex)
  (ngit-unhex (ngit-peel repo hex 'tree)))

(defun ngit-commit--resolve-commit (repo revision)
  "Resolve REVISION to a commit, matching read_commit_message diagnostics."
  (let ((hex (ngit-rev-try repo revision)))
    (or (and hex (ngit-rev-lookup-commit repo hex))
        (ngit--die "fatal: could not lookup commit '%s'" revision))))

(defun ngit--commit-check-unmerged (repo entries)
  "Refuse a commit of unmerged ENTRIES with git's refresh diagnostics."
  (let ((i 0) (n (length entries)) (unmerged nil))
    (while (< i n)
      (let ((e (aref entries i)))
        (if (= (aref e 3) 0)
            (setq i (1+ i))
          (setq unmerged t)
          (ngit--emit "U\t" (aref e 0) "\n")
          (setq i (car (ngit-index-group entries i))))))
    (when unmerged
      (ngit--die
       (concat "error: Committing is not possible because you have unmerged files.\n"
               (if (ngit-config-bool repo "advice.resolveConflict" t)
                   "hint: Fix them up in the work tree, and then use 'git add/rm <file>'\nhint: as appropriate to mark resolution and make a commit.\n"
                 "")
               "fatal: Exiting because of an unresolved conflict.")))))

(autoload 'ngit-rerere-run "ngit-rerere")
(autoload 'ngit-rerere-drop-session "ngit-rerere")

(defun ngit-rerere-enabled-p (repo)
  "Whether conflict resolutions are to be recorded (is_rerere_enabled)."
  (ngit-config-bool repo "rerere.enabled"
                    (file-directory-p (expand-file-name "rr-cache" (ngit-repo-commondir repo)))))

(defun ngit-rerere (repo &optional auto)
  "Record or replay conflict resolutions where git runs rerere.
AUTO is t for --rerere-autoupdate and `no' for --no-rerere-autoupdate."
  (when (ngit-rerere-enabled-p repo) (ngit-rerere-run repo auto)))

(defun ngit-rerere-clear (repo)
  "Drop the conflicts that rerere waits for."
  (when (ngit-rerere-enabled-p repo) (ngit-rerere-drop-session repo)))

(defun ngit-commit-clear-merge-state (repo &optional keep-rerere keep-squash keep-sequencer)
  "Remove state files consumed by a completed or aborted merge.
KEEP-RERERE preserves MERGE_RR.  KEEP-SQUASH preserves SQUASH_MSG.
KEEP-SEQUENCER preserves the cherry-pick and revert state."
  (unless keep-sequencer
    (dolist (name '("CHERRY_PICK_HEAD" "REVERT_HEAD"))
      (when (ngit-read-ref repo name) (ngit-ref-delete-state repo name))))
  (ngit-ref-delete-state repo "AUTO_MERGE")
  (dolist (name (append '("MERGE_HEAD" "MERGE_MSG" "MERGE_MODE")
                        (unless keep-squash '("SQUASH_MSG"))
                        (unless keep-rerere '("MERGE_RR"))))
    (let ((path (expand-file-name name (ngit-repo-gitdir repo))))
      (when (file-exists-p path) (ngit-delete-file path)))))

(declare-function ngit--commit-merge-editor "ngit-editor"
                  (repo message &optional cleanup author committer))
(autoload 'ngit-octopus-commit-parents "ngit-merge-octopus")
(autoload 'ngit-trailer-callers-amend "ngit-trailer-callers")
(autoload 'ngit-trailer-callers-signoff "ngit-trailer-callers")
(autoload 'ngit-trailer-callers-empty-message-p "ngit-trailer-callers")

(defvar ngit-commit-forced-action)
(defvar ngit-commit-refusal-to-stderr)
(defvar ngit-commit-reflog-ident nil
  "Identity for the reflog when the commit's committer date is not now.")

(defvar ngit-commit--patched nil
  "Non-nil while committing the index that `commit -p' just selected.")

(declare-function ngit-patch-mode-commit "ngit-patch-mode"
                  (repo args paths dry-run))

(defun ngit-commit-read-log-file (file)
  "Read a log message from FILE, or stdin for a dash."
  (if (equal file "-")
      (ngit-native-read-stdin)
    (let* ((path (expand-file-name file))
           (error (cond ((not (file-exists-p path)) "No such file or directory")
                        ((file-directory-p path) "Is a directory")
                        ((not (file-readable-p path)) "Permission denied"))))
      (when error (ngit--die "fatal: could not read log file '%s': %s" file error))
      (ngit--read-file path))))

(defun ngit-cmd-commit (repo args)
  (unless (member "-h" args) (ngit-require-worktree repo))
  ;; builtin/commit.c's cmd_commit validates status config on every invocation.
  (ngit--status-config repo)
  (catch 'ngit-commit-patch
  (let ((messages nil) (file nil) (all nil) (quiet nil) (allow-empty nil)
        (dry-run nil) (dry-format nil) (dry-zero nil) (dry-branch nil)
        (dry-untracked nil) (dry-verbose 0) (preview-only-option nil)
        (allow-empty-message nil) (amend nil) (no-edit nil)
        (no-verify nil) (no-post-rewrite nil) (reuse nil)
        (edit nil) (reedit nil) (reuse-seen nil) (reedit-seen nil)
        (cleanup nil) (template nil) (author nil) (date nil)
        (fixup nil) (squash nil) (trailers nil) (signoff nil)
        (sign-option nil) (sign-key nil)
        (pathspec-file nil) (pathspec-file-nul nil)
        (paths nil) (only nil) (include nil) (forward nil)
        (reset-author nil) (ahead-behind nil) (status-option 'default)
        (patch nil) (interactive nil) (given args))
    (while args
      (when (and (string-prefix-p "-u" (car args)) (> (length (car args)) 2)
                 (member (substring (car args) 2) '("all" "normal" "no")))
        (setq args (cons (concat "--untracked-files=" (substring (car args) 2)) (cdr args))))
      (setq args (ngit--short-options args "commit" "qaenoisp" "mFCct"
                                      '((?S . "--gpg-sign"))))
      (let* ((start args) (a (pop args)) (path-option nil))
        (cond ((member a '("-m" "--message")) (push (or (pop args)
                            (progn (require 'ngit-cli-options)
                                   (ngit-cli-options--missing-option-value "commit" a))) messages))
              ((string= a "--dry-run") (setq dry-run t))
              ((member a '("--short" "--porcelain" "--long"))
               (setq dry-format a))
              ((member a '("--no-short" "--no-porcelain" "--no-long"))
               (setq dry-format nil))
              ((string= a "--no-dry-run") (setq dry-run nil))
              ((string= a "--status") (setq status-option t))
              ((string= a "--no-status") (setq status-option nil))
              ((member a '("--ahead-behind" "--no-ahead-behind"))
               (setq ahead-behind a))
              ((string= a "--reset-author") (setq reset-author t))
              ((string= a "--no-reset-author") (setq reset-author nil))
              ((member a '("--porcelain=v1" "--porcelain=v2"))
               (ngit--die-with 129 "error: option `porcelain' takes no value"))
              ((member a '("-z" "--null")) (setq dry-zero t))
              ((string= a "--no-null") (setq dry-zero nil))
              ((string= a "--branch") (setq dry-branch t))
              ((string= a "--no-branch") (setq dry-branch nil))
              ((or (string= a "-u") (string= a "--untracked-files"))
               (setq dry-untracked "all" preview-only-option (or preview-only-option a)))
              ((or (string-prefix-p "-u" a) (string-prefix-p "--untracked-files=" a))
               (setq dry-untracked (substring a (if (string-prefix-p "--" a) 18 2))
                     preview-only-option (or preview-only-option a)))
              ((member a '("-v" "--verbose"))
               (setq dry-verbose (1+ dry-verbose)))
              ((string= a "--no-verbose") (setq dry-verbose 0))
              ((string-prefix-p "--message=" a) (push (substring a 10) messages))
              ((and (string-prefix-p "-m" a) (> (length a) 2)) (push (substring a 2) messages))
              ((string= a "-F") (setq file (or (pop args)
                              (progn (require 'ngit-cli-options)
                                     (ngit-cli-options--missing-option-value "commit" a)))))
              ((string= a "--file")
               (setq file (or (pop args)
                              (progn (require 'ngit-cli-options)
                                     (ngit-cli-options--missing-option-value "commit" a)))))
              ((string-prefix-p "--file=" a) (setq file (substring a 7)))
              ((string= a "-C") (setq reuse-seen t reuse (or (pop args)
                               (progn (require 'ngit-cli-options)
                                      (ngit-cli-options--missing-option-value "commit" a)))))
              ((string= a "-c") (setq reedit-seen t reedit t edit t
                               reuse (or (pop args)
                               (progn (require 'ngit-cli-options)
                                      (ngit-cli-options--missing-option-value "commit" a)))))
              ((string= a "--reuse-message")
               (setq reuse-seen t reuse (or (pop args)
                               (progn (require 'ngit-cli-options)
                                      (ngit-cli-options--missing-option-value "commit" a)))))
              ((string= a "--reedit-message")
               (setq reedit-seen t reedit t edit t
                     reuse (or (pop args)
                               (progn (require 'ngit-cli-options)
                                      (ngit-cli-options--missing-option-value "commit" a)))
                     ))
              ((string-prefix-p "--reedit-message=" a)
               (setq reuse (substring a 17) reedit-seen t reedit t edit t))
              ((string-prefix-p "--reuse-message=" a)
               (setq reuse (substring a 16) reuse-seen t))
              ((member a '("--author" "--date"))
               (let ((value (or (pop args)
                                (progn (require 'ngit-cli-options)
                                       (ngit-cli-options--missing-option-value "commit" a)))))
                 (if (string= a "--author") (setq author value) (setq date value))))
              ((string-prefix-p "--author=" a) (setq author (substring a 9)))
              ((string-prefix-p "--date=" a) (setq date (substring a 7)))
              ((member a '("--fixup" "--squash"))
               (let ((value (or (pop args)
                                (progn (require 'ngit-cli-options)
                                       (ngit-cli-options--missing-option-value "commit" a)))))
                 (if (string= a "--fixup") (setq fixup value) (setq squash value))))
              ((string-prefix-p "--fixup=" a) (setq fixup (substring a 8)))
              ((string-prefix-p "--squash=" a) (setq squash (substring a 9)))
              ((member a '("-S" "--gpg-sign")) (setq sign-option 'yes sign-key nil))
              ((string-prefix-p "--gpg-sign=" a)
               (setq sign-option 'yes sign-key (substring a (length "--gpg-sign="))))
              ((string= a "--no-gpg-sign") (setq sign-option 'no sign-key nil))
              ((member a '("-s" "--signoff")) (setq signoff t))
              ((string= a "--no-signoff") (setq signoff nil))
              ((string= a "--trailer")
               (push (or (pop args)
                         (progn (require 'ngit-cli-options)
                                (ngit-cli-options--missing-option-value "commit" a))) trailers))
              ((string-prefix-p "--trailer=" a) (push (substring a 10) trailers))
              ((string= a "--pathspec-from-file")
               (setq path-option t)
               (setq pathspec-file (or (pop args)
                                       (progn (require 'ngit-cli-options)
                                              (ngit-cli-options--missing-option-value "commit" a)))))
              ((string-prefix-p "--pathspec-from-file=" a)
               (setq path-option t)
               (setq pathspec-file (substring a 21)))
              ((string= a "--pathspec-file-nul") (setq pathspec-file-nul t path-option t))
              ((member a '("-a" "--all")) (setq all t))
              ((member a '("-p" "--patch")) (setq patch t))
              ((string= a "--no-patch") (setq patch nil))
              ((string= a "--interactive") (setq interactive t))
              ((string= a "--no-interactive") (setq interactive nil))
              ((member a '("-q" "--quiet")) (setq quiet t))
              ((string= a "--allow-empty") (setq allow-empty t))
              ((string= a "--allow-empty-message") (setq allow-empty-message t))
              ((string= a "--amend") (setq amend t))
              ((string= a "--no-edit") (setq no-edit t edit nil))
              ((member a '("-e" "--edit")) (setq edit t no-edit nil))
              ((string-prefix-p "--cleanup=" a) (setq cleanup (substring a 10)))
              ((string= a "--cleanup")
               (setq cleanup (or (pop args)
                                 (progn (require 'ngit-cli-options)
                                        (ngit-cli-options--missing-option-value "commit" a)))))
              ((member a '("-t" "--template"))
               (setq template (or (pop args)
                                 (progn (require 'ngit-cli-options)
                                        (ngit-cli-options--missing-option-value "commit" a)))))
              ((string-prefix-p "--template=" a) (setq template (substring a 11)))
              ((member a '("-o" "--only")) (setq only t path-option t))
              ((member a '("-i" "--include")) (setq include t path-option t))
              ((ngit--option-stop-p a) (setq paths (append paths args) args nil path-option t))
              ((member a '("-n" "--no-verify")) (setq no-verify t))
              ((string= a "--verify") (setq no-verify nil))
              ((string= a "--no-post-rewrite") (setq no-post-rewrite t))
              ((string= a "--post-rewrite") (setq no-post-rewrite nil))
              ((string-prefix-p "-" a)
               (require 'ngit-cli-options)
               (or (ngit-cli-options--option-error
                    "commit" a "ngit: commit: unsupported argument %s" a)
                   (ngit--die "ngit: commit: unsupported argument %s" a)))
              (t (setq paths (append paths (list a)) path-option t)))
        (unless path-option
          (while (not (eq start args))
            (push (car start) forward)
            (setq start (cdr start))))))
    ;; Git validates ordinary argv paths before it opens the pathspec file.
    (when (and pathspec-file-nul (not pathspec-file))
      (ngit--die "fatal: the option '--pathspec-file-nul' requires '--pathspec-from-file'"))
    (when (and fixup squash)
      (ngit--die "fatal: options '--squash' and '--fixup' cannot be used together"))
    (when (and fixup (or file reuse))
      (ngit--die "fatal: options '%s' and '--fixup' cannot be used together"
                 (if file "-F" "-C")))
    (when (and fixup messages (not dry-run)
               (or (string-prefix-p "reword:" fixup)
                   (string-prefix-p "amend:" fixup)))
      (ngit--die "fatal: options '-m' and '%s' cannot be used together"
                 (cond ((string-prefix-p "reword:" fixup) "--fixup:reword")
                       ((string-prefix-p "amend:" fixup) "--fixup:amend")
                       (t "--fixup"))))
    (when (and fixup (string-match-p "\\`[A-Za-z]+:" fixup)
               (not (or (string-prefix-p "amend:" fixup)
                        (string-prefix-p "reword:" fixup))))
      (ngit--die "fatal: unknown option: --fixup=%s" fixup))
    (when (and fixup (or (string-prefix-p "amend:" fixup)
                         (string-prefix-p "reword:" fixup)))
      (setq allow-empty t))
    (when (and reset-author author)
      (ngit--die "fatal: options '--reset-author' and '--author' cannot be used together"))
    (when (and reset-author (not (or amend reuse)))
      (require 'ngit-commit-preview)
      (unless (ngit-commit--replaying-p repo)
        (ngit--die "fatal: --reset-author can be used only with -C, -c or --amend.")))
    (when (and reuse-seen reedit-seen)
      (ngit--die "fatal: options '-C' and '-c' cannot be used together"))
    ;; builtin/commit.c parse_and_validate_options() calls
    ;; check_fixup_reword_options() before prepare_index() handles paths.
    (when (and fixup (string-prefix-p "reword:" fixup))
      (when paths
        (ngit--die "fatal: reword option of '--fixup' and path '%s' cannot be used together"
                   (car paths)))
      (when (or all include only)
        (ngit--die "fatal: reword option of '--fixup' and '--patch/--interactive/--all/--include/--only' cannot be used together")))
    (when (or patch interactive)
      (when all
        (ngit--die "fatal: options '-a/--all' and '--interactive/-p/--patch' cannot be used together"))
      (when (or include only)
        (ngit--die "fatal: options '%s' and '--interactive/-p/--patch' cannot be used together"
                   (if include "-i/--include" "-o/--only")))
      (when pathspec-file
        (ngit--die "fatal: options '--pathspec-from-file' and '--interactive/--patch' cannot be used together"))
      (if ngit-commit--patched
          (setq paths nil)
        (require 'ngit-patch-mode)
        (throw 'ngit-commit-patch
               (ngit-patch-mode-commit
                repo given paths dry-run
                (and (not patch)
                     (progn (require 'ngit-interactive-menu)
                            (lambda (repo paths)
                              (ngit-interactive-menu-run repo paths t))))))))
    ;; These come before the checks of the path options, as in git.
    (when amend
      (let ((gitdir (ngit-repo-gitdir repo)))
        (unless (ngit-resolve-ref repo "HEAD")
          (ngit--die "fatal: You have nothing to amend."))
        (when (file-exists-p (expand-file-name "MERGE_HEAD" gitdir))
          (ngit--die "fatal: You are in the middle of a merge -- cannot amend."))
        (when (file-exists-p (expand-file-name "CHERRY_PICK_HEAD" gitdir))
          (ngit--die "fatal: You are in the middle of a %s -- cannot amend."
                     (if (and (file-directory-p (expand-file-name "rebase-merge" gitdir))
                              (file-exists-p (expand-file-name "REBASE_HEAD" gitdir)))
                         "rebase" "cherry-pick")))))
    (when (and all only)
      (ngit--die "fatal: options '-o/--only' and '-a/--all' cannot be used together"))
    (when (and all include)
      (ngit--die "fatal: options '-i/--include' and '-a/--all' cannot be used together"))
    (when (and only include)
      (ngit--die "fatal: options '-i/--include' and '-o/--only' cannot be used together"))
    ;; builtin/commit.c prepare_index() checks raw argv paths before loading
    ;; the --pathspec-from-file records.
    (when (and pathspec-file paths)
      (ngit--die "fatal: '--pathspec-from-file' and pathspec arguments cannot be used together"))
    (when (and all pathspec-file)
      (ngit--die "fatal: options '--pathspec-from-file' and '-a' cannot be used together"))
    (when pathspec-file
      (require 'ngit-cli-options)
      (setq paths (ngit-cli-options--pathspec-file
                   (list pathspec-file pathspec-file-nul) nil)))
    (when (and include (not paths))
      (ngit--die "fatal: No paths with --include/--only does not make sense."))
    (when (> (+ (if messages 1 0) (if file 1 0) (if reuse 1 0)) 1)
      (ngit--die
       (if (not dry-run)
           (cond ((and messages file) "fatal: options '-m' and '-F' cannot be used together")
                 ((and messages reuse) "fatal: options '-m' and '-C' cannot be used together")
                 (t "fatal: options '-F' and '-C' cannot be used together"))
         (cond ((and messages file) "fatal: options '-m' and '-F' cannot be used together")
               ((and messages reuse) "fatal: options '-m' and '-C' cannot be used together")
               (t "fatal: options '-F' and '-C' cannot be used together")))))
    (when (and all paths)
      (ngit--die "fatal: paths '%s ...' with -a does not make sense" (car paths)))
    (when (and only (not paths) (not (or amend allow-empty)))
      (ngit--die "fatal: No paths with --include/--only does not make sense."))
    ;; Git's format switches select the dry-run status presentation even when
    ;; --dry-run was omitted (builtin/commit.c finalize_deferred_config).
    (when (or dry-zero dry-format) (setq dry-run t))
    (when (and dry-run dry-zero (not dry-format)) (setq dry-format "--porcelain"))
    (when (and dry-run (equal dry-format "--long") dry-zero)
      (ngit--die-with 128 "fatal: options '--long' and '-z' cannot be used together"))
    (when (and (not dry-run) dry-untracked)
      (ngit--die "ngit: commit: unsupported argument %s" preview-only-option))
    (when (and dry-run (ngit-config-bool repo "commit.verbose" nil))
      (setq dry-verbose (max dry-verbose 1)))
    (if dry-run
        (let ((status-args
               (append (list (or dry-format "--long"))
                       (when dry-zero '("-z"))
                       (when dry-branch '("--branch"))
                       (when ahead-behind (list ahead-behind))
                       (when dry-untracked (list (concat "--untracked-files=" dry-untracked))))))
          ;; The preview keeps the original index and runs without hooks.
          (ngit--commit-dry-status
           repo all paths include
           (or only (and fixup (string-prefix-p "reword:" fixup)))
           amend dry-verbose status-args))
    (if (and (not ngit-commit-reword-partial)
             (or paths include only
                 (and fixup (string-prefix-p "reword:" fixup))))
        (progn
          (require 'ngit-editor)
          (ngit-editor-path-commit repo paths include
                                   (lambda ()
                                     (let ((ngit-commit-reword-partial
                                            (and fixup (string-prefix-p "reword:" fixup) t)))
                                       (ngit-cmd-commit repo (nreverse forward))))))
    (progn
    (unless all
      (when (aref (ngit-read-index repo) 9)
        (ngit--commit-check-unmerged repo (ngit-index-entries repo))))
    (let* ((head (ngit-resolve-ref repo "HEAD"))
           (pick-head (ngit-resolve-ref repo "CHERRY_PICK_HEAD"))
           (revert-head (ngit-resolve-ref repo "REVERT_HEAD"))
           (pick-parsed (and pick-head (ngit-parse-commit (ngit-i18n-recode repo (cdr (ngit-read-object repo (ngit-unhex pick-head)))))))
           (reuse-hex (and reuse (ngit-commit--resolve-commit repo reuse)))
           (reuse-data (and reuse-hex (ngit-i18n-recode repo (cdr (ngit-read-object repo (ngit-unhex reuse-hex))))))
           (reuse-parsed (and reuse-data (ngit-parse-commit reuse-data)))
           ;; builtin/commit.c prepare_to_commit() formats fixup and squash
           ;; messages from their resolved commit subjects.
           (fixup-mode (and fixup (cond ((string-prefix-p "amend:" fixup) "amend")
                                        ((string-prefix-p "reword:" fixup) "reword")
                                        (t "fixup"))))
           (fixup-rev (and fixup (if (equal fixup-mode "fixup") fixup
                                  (substring fixup (1+ (length fixup-mode))))))
           (fixup-hex (and fixup (not dry-run) fixup-rev
                           (ngit-commit--resolve-commit repo fixup-rev)))
           (fixup-data (and fixup-hex (ngit-i18n-recode repo (cdr (ngit-read-object repo (ngit-unhex fixup-hex))))))
           (squash-hex (and squash (not dry-run)
                            (ngit-commit--resolve-commit repo squash)))
           (squash-data (and squash-hex (ngit-i18n-recode repo (cdr (ngit-read-object repo (ngit-unhex squash-hex))))))
           (fixup-subject (and fixup-data (ngit--commit-subject (ngit--message-body fixup-data))))
           (squash-subject (and squash-data (ngit--commit-subject (ngit--message-body squash-data))))
           (author-option author)
           (date-option date)
           (ngit-commit-replay-action
            (or ngit-commit-forced-action
                (and pick-head
                     (if (file-directory-p (expand-file-name "rebase-merge" (ngit-repo-gitdir repo)))
                         "commit (rebase)" "commit (cherry-pick)"))))
           (ngit-commit-replay-date (if reset-author date-option
                                      (or pick-head reuse-parsed date-option)))
           (ngit-commit-reset-author reset-author)
           (ngit-commit-fixup fixup)
           (merge-head (let ((path (expand-file-name "MERGE_HEAD" (ngit-repo-gitdir repo))))
                         (and (file-exists-p path) (ngit--read-file path))))
           (head-data (and head (ngit-i18n-recode repo (cdr (ngit-read-object repo (ngit-unhex head))))))
           (parsed (and head-data (ngit-parse-commit head-data)))
           (parents (cond ((not head) nil)
                          (amend (ngit-header-all parsed "parent"))
                          (t (cons head (and merge-head
                                             (mapcar (lambda (hex) (ngit-peel repo hex 'commit))
                                                     (split-string merge-head "\n" t)))))))
           ;; commit.c drops contained parents unless the merge was --no-ff.
           ;; Only a merge of several heads can leave such a parent behind.
           (parents (if (or (not (cddr parents))
                            (let ((mode (expand-file-name "MERGE_MODE" (ngit-repo-gitdir repo))))
                              (and (file-exists-p mode) (equal (ngit--read-file mode) "no-ff"))))
                        parents
                      (ngit-octopus-commit-parents repo parents)))
           (editing (and (not no-edit)
                         (or edit reedit (and (not fixup) (not (or messages file reuse)))
                             (member fixup-mode '("amend" "reword")))))
           (ngit-commit-editing editing)
           (template (and (not (or messages file reuse amend merge-head pick-head revert-head fixup squash))
                          (or template (ngit-config-get repo "commit.template"))))
           (template-data (and template (ngit--read-file (expand-file-name template))))
           (cleanup (if (or editing cleanup (ngit-config-get repo "commit.cleanup"))
                        (progn (require 'ngit-editor)
                               (ngit-editor-cleanup-mode repo cleanup editing)) "whitespace"))
           (message-source (cond ((or messages file) "message")
                                 (reuse-data "commit")
                                 ((and amend head) "commit")
                                 ((or fixup squash) "message")
                                 ((file-exists-p (expand-file-name "SQUASH_MSG" (ngit-repo-gitdir repo))) "squash")
                                 ((or merge-head
                                      (file-exists-p (expand-file-name "MERGE_MSG" (ngit-repo-gitdir repo)))) "merge")
                                 ((or pick-head revert-head) "commit")
                                 (template "template")
                                 (t nil)))
           (message-source-id (and (equal message-source "commit")
                                   (cond (reuse reuse)
                                         ((and amend head) "HEAD")
                                         (fixup fixup-rev)
                                         (squash squash)
                                         (pick-head "CHERRY_PICK_HEAD")
                                         (revert-head "REVERT_HEAD"))))
           message)
      (when (and amend (not head))
        (ngit--die "fatal: You have nothing to amend."))
      (when (and amend merge-head)
        (ngit--die "fatal: You are in the middle of a merge -- cannot amend."))
      (let* ((index (ngit-read-index repo))
             (entries (copy-sequence (aref index 0)))
             (root (or (ngit-ct-root index) (ngit-ct-new)))
             (checked (make-hash-table :test 'eql))
             (index-file (ngit-index-file repo))
             (message-file (expand-file-name "COMMIT_EDITMSG" (ngit-repo-gitdir repo)))
             (committer nil) (author nil)
             (status-index nil)
             (ngit-editor-comment-character nil)
             (ngit-editor-verbose dry-verbose)
             (lock nil))
        (when all
          (ngit-add-tracked repo index entries '("") root checked #'ignore nil)
          (setq entries (vconcat (delq nil (append entries nil))))
          (ngit--commit-check-unmerged repo entries))
        (let* ((refreshed (ngit-refresh-entries repo index entries checked))
               (valid (ngit-ct-fully-valid-p root))
               (bytes (and (or all refreshed (not valid))
                           (progn
                             (ngit-ct-update repo root entries)
                             (ngit-index-bytes repo index entries root checked)))))
          (when bytes
            (setq lock (ngit-repo-lock repo index-file))
            (ngit-write-file lock bytes)
            (unless all
              (ngit-rename-file lock index-file t)
              (setq lock nil)))
          (aset repo 6 nil)
          (when editing
            ;; Git's status keeps the prepared index snapshot, while worktree
            ;; collection happens after pre-commit has run.
            (setq status-index (ngit-commit-read-hook-index repo (or lock index-file))))
          ;; Git establishes the author environment before pre-commit.
          (setq author
                (condition-case err
                    (ngit-commit--author-ident
                     repo (cond (reset-author nil)
                                ;; The picked commit wins over -C, which wins over --amend.
                                (pick-parsed (ngit-header pick-parsed "author"))
                                (reuse-parsed (ngit-header reuse-parsed "author"))
                                ((and amend (not fixup) parsed) (ngit-header parsed "author")))
                     author-option date-option)
                  (error (when lock (ngit-unlock lock)) (signal (car err) (cdr err)))))
          ;; determine_author_info exports these for every later hook, including
          ;; reference-transaction hooks reached through the ref update.  Avoid
          ;; rebuilding the process environment when no hook directory exists.
          (when (aref (ngit--hook-root-info repo) 0)
            (dolist (entry (ngit-commit-author-env author))
              (let ((eq (string-search "=" entry)))
                (ngit-hook-setenv (substring entry 0 eq) (substring entry (1+ eq))))))
          (let* ((hook-index (or lock index-file))
                 (pre-ran (and (not no-verify)
                               (ngit-hook-exists-p repo "pre-commit"))))
            (when (and pre-ran
                       (/= (ngit-commit-run-hook repo "pre-commit" hook-index author) 0))
              (when lock (ngit-unlock lock))
              (ngit--die-with 1 ""))
            (when pre-ran
              (setq index (ngit-commit-read-hook-index repo hook-index)
                    entries (aref index 0)
                    root (or (ngit-ct-root index) (ngit-ct-new))
                    checked (make-hash-table :test 'eql))))
          ;; Git prepares and refreshes the index and runs pre-commit before
          ;; reading a message file. Preserve the prepared index on read errors.
          (setq message
                (condition-case err
                    (let* ((message (cond
                                           ;; builtin/commit.c prepare_amend_commit() uses only
                                           ;; the prior message body when its subject is amend!.
                                           (fixup
                                            (if (member fixup-mode '("amend" "reword"))
                                                (if (and (equal fixup-mode "amend")
                                                         (string-prefix-p "amend! " fixup-subject))
                                                    (concat "amend! " fixup-subject "\n\n"
                                                            (ngit--commit-after-subject
                                                             (ngit--message-body fixup-data)))
                                                  (concat "amend! " fixup-subject "\n\n"
                                                          (ngit--message-body fixup-data)))
                                              (concat "fixup! " fixup-subject "\n"
                                                      (when messages
                                                        (concat "\n" (ngit--commit-message-args messages))))))
                                           (squash
                                            (let* ((source-commit (or reuse (and amend "HEAD")))
                                                   (body (cond (messages (ngit--commit-message-args messages))
                                                              (file (ngit-commit-read-log-file file))
                                                              (reuse-data (ngit--message-body reuse-data))
                                                              ((and amend head)
                                                               (ngit--message-body head-data))))
                                                   (same-source (and source-commit (equal squash source-commit))))
                                              (if same-source
                                                  (concat "squash! " (or body ""))
                                                (concat "squash! " squash-subject
                                                        (if body (concat "\n\n" body) "\n")))))
                                           (messages (ngit--commit-message-args messages))
                                           (file (ngit-commit-read-log-file file))
                                           (reuse-data (ngit--message-body reuse-data))
                                           ((and amend head) (ngit--message-body head-data))
                                           ((or merge-head pick-head revert-head)
                                            (or (ngit--read-file (expand-file-name "MERGE_MSG" (ngit-repo-gitdir repo))) ""))
                                           (template-data template-data)
                                           ((file-exists-p (expand-file-name "SQUASH_MSG" (ngit-repo-gitdir repo)))
                                            ;; A squash that stopped leaves its conflicts in MERGE_MSG.
                                            (let ((more (expand-file-name "MERGE_MSG" (ngit-repo-gitdir repo))))
                                              (concat (ngit--read-file (expand-file-name "SQUASH_MSG" (ngit-repo-gitdir repo)))
                                                      (if (file-exists-p more) (ngit--read-file more) ""))))
                                           (t "")))
                            (message (let ((bytes (if (multibyte-string-p message)
                                                      (encode-coding-string message 'utf-8) message)))
                                       (if (equal cleanup "verbatim") bytes (ngit-stripspace bytes))))
                            ;; builtin/commit.c run_add_trailer() applies trailers to the
                            ;; prepared message in prepare_to_commit().
                            (message (if signoff (ngit-trailer-callers-signoff repo message) message))
                            (message (if trailers
                                         (ngit-trailer-callers-amend repo message (nreverse trailers))
                                       message)))
                      message)
                  (error (when lock (ngit-unlock lock))
                         (signal (car err) (cdr err)))))
          (ngit-write-file message-file message)
          (when (featurep 'ngit-editor)
            (setq ngit-editor-comment-character (ngit-editor-auto-comment repo message)))
          ;; The strict committer check follows the message file.
          (setq committer (condition-case err (ngit-ident repo "COMMITTER")
                            (error (when lock (ngit-unlock lock)) (signal (car err) (cdr err)))))
          (when editing
            (let ((process-environment
                   (ngit-editor-environment
                    (ngit-commit-hook-env (ngit-hook-path-arg repo (or lock index-file)) author))))
              (aset repo 6 status-index)
              (unwind-protect
                  (ngit-write-file message-file
                                   (cond
                                    ((not (if (eq status-option 'default)
                                              (ngit-config-bool repo "commit.status" t)
                                            status-option))
                                     message)
                                    (merge-head
                                     (cdr (ngit--commit-merge-editor
                                           repo message cleanup author committer)))
                                    (t (ngit-editor-commit-template repo message cleanup author committer amend allow-empty-message))))
                (aset repo 6 nil))))
          (let* ((tree (ngit-ct-update repo root entries))
                 (committable
                 (if (cdr parents) t
                  (if (null parents)
                     (seq-some (lambda (e) (not (memq 'ita (aref e 5)))) entries)
                   (not (equal tree (ngit--commit-tree-of repo (car parents))))))))
            (if (and (not committable) (not allow-empty))
                (let ((saved (getenv "GIT_INDEX_FILE")))
                  (unwind-protect
                      (progn
                        (when lock (setenv "GIT_INDEX_FILE" lock))
                        ;; An amend compares the index with the parent of HEAD.
                        (let ((ngit--status-comparison-head-active amend)
                              (ngit--status-comparison-head (and amend (car parents)))
                              (ngit--status-initial-commit (null (if amend parents head)))
                              (ngit--status-amend-p amend)
                              (refused nil))
                          (if ngit-commit-refusal-to-stderr
                              ;; The sequencer captures a quiet commit's output.
                              (ngit--collect-output
                               (lambda ()
                                 (ngit-cmd-status repo (cons "--long" (and ahead-behind
                                                                           (list ahead-behind)))))
                               (lambda (parts) (setq refused (apply #'concat parts)) ""))
                            (ngit-cmd-status repo (cons "--long" (and ahead-behind
                                                                      (list ahead-behind)))))
                        (when amend
                          (ngit--flush)
                          (ngit-native-write-stderr
                           (concat "You asked to amend the most recent commit, but doing so would make\n"
                                   "it empty. You can repeat your command with --allow-empty, or you can\n"
                                   "remove the commit entirely with \"git reset HEAD^\".\n")))
                          (when refused (ngit-native-write-stderr refused)))
                        (when pick-head
                          (ngit--flush)
                          (ngit-native-write-stderr
                           (concat "The previous cherry-pick is now empty, possibly due to conflict resolution.\n"
                                   "If you wish to commit it anyway, use:\n\n    git commit --allow-empty\n\n"
                                   "Otherwise, please use 'git "
                                   (if (file-directory-p (expand-file-name "rebase-merge" (ngit-repo-gitdir repo)))
                                       "rebase" "cherry-pick")
                                   " --skip'\n"))))
                    (setenv "GIT_INDEX_FILE" saved)
                    (when lock (ngit-unlock lock)))
                  1)
              (progn
                (when (/= (ngit-commit-run-hook
                           repo "prepare-commit-msg" (or lock index-file) author
                           (delq nil (list message-file message-source message-source-id))) 0)
                  (when lock (ngit-unlock lock))
                  (ngit--die-with 1 ""))
                (when (and editing
                           (/= (let ((process-environment
                                      (ngit-editor-environment
                                       (ngit-commit-hook-env (ngit-hook-path-arg repo (or lock index-file)) author))))
                                 (ngit-editor-run repo message-file)) 0))
                  (when lock (ngit-unlock lock))
                  (ngit--die-with 1 "Please supply the message using either -m or -F option."))
                (when (and (not no-verify)
                           (/= (ngit-commit-run-hook repo "commit-msg" (or lock index-file)
                                                    author (list message-file)) 0))
                  (when lock (ngit-unlock lock))
                  (ngit--die-with 1 ""))
                (setq message
                      (if (and (not editing) (equal cleanup "whitespace"))
                          (ngit-stripspace (ngit--read-file message-file))
                        (progn (require 'ngit-editor)
                               (ngit-editor-clean repo (ngit--read-file message-file) cleanup editing))))
                (when (and (not allow-empty-message)
                           (string-prefix-p "amend! " (ngit--commit-subject message))
                           (string= (ngit--commit-after-subject message) ""))
                  (when lock (ngit-unlock lock))
                  (ngit--die-with 1 "Aborting commit due to empty commit message body."))
                (when (and template-data (not allow-empty-message)
                           (equal message (ngit-editor-clean repo template-data cleanup editing)))
                  (when lock (ngit-unlock lock))
                  (ngit--die-with 1 "Aborting commit; you did not edit the message."))
              (if (and (not allow-empty-message)
                       (or (string-empty-p message)
                           (and signoff (not (equal cleanup "verbatim"))
                                (ngit-trailer-callers-empty-message-p message))))
                  (progn
                    (when lock (ngit-unlock lock))
                    (ngit-native-write-stderr "Aborting commit due to empty commit message.\n")
                    1)
                (condition-case err
                    (let ((ngit--attr-index-entries
                           (and (not ngit-commit-index-publish) entries)))
                      (aset repo 7 nil)
                      (prog1 (ngit--finish-commit repo head parents tree message amend quiet lock
                                                  index-file committer author no-post-rewrite
                                                  nil nil nil sign-option sign-key nil
                                                  (and (or amend merge-head)
                                                       (ngit-commit--mergetags
                                                        repo (and amend parsed) merge-head parents)))
                        (when (file-exists-p (expand-file-name "MERGE_AUTOSTASH" (ngit-repo-gitdir repo)))
                          (require 'ngit-autostash)
                          (ngit-autostash-finish-merge repo))))
                  (error (when lock (ngit-unlock lock))
                         (signal (car err) (cdr err)))))))))))))))))

(defvar ngit-commit-replay-action nil)
(defvar ngit-commit-refusal-to-stderr nil)
(defvar ngit-commit-forced-action nil
  "Reflog action of the command running commit for its own replay.")
(defvar ngit-commit-replay-date nil)
(defvar ngit-commit-fixup nil)
(defvar ngit-commit-reset-author nil
  "Non-nil under --reset-author.")

(defun ngit-commit--invalid-utf8 (text pos)
  "Where TEXT stops being UTF-8 at or after POS, or nil (find_invalid_utf8)."
  (let ((n (length text)) (bad nil))
    (while (and (not bad) (setq pos (string-match "[^\000-\177]" text pos)))
      (let* ((c (aref text pos))
             (more (cond ((<= #xc2 c #xdf) 1) ((<= #xe0 c #xef) 2) ((<= #xf0 c #xf4) 3)))
             (code (and more (logand c (aref [0 31 15 7] more)))) (i 1))
        (if (or (null more) (>= (+ pos more) n)) (setq bad pos)
          (while (and code (<= i more))
            (let ((next (aref text (+ pos i))))
              (setq code (and (<= #x80 next #xbf) (+ (* 64 code) (logand next 63))) i (1+ i))))
          (if (or (null code) (< code (aref [0 #x80 #x800 #x10000] more)) (> code #x10ffff)
                  (<= #xd800 code #xdfff) (<= #xfdd0 code #xfdef) (>= (logand code #xffff) #xfffe))
              (setq bad pos)
            (setq pos (+ pos more 1))))))
    bad))

(defvar ngit-commit--silent-utf8-repair nil)

(defun ngit-commit--verify-utf8 (text)
  "TEXT with the bytes that are no UTF-8 read as Latin 1, warning of them."
  (let ((pos 0) (out nil) bad)
    (while (setq bad (ngit-commit--invalid-utf8 text pos))
      (let ((c (aref text bad)))
        (push (substring text pos bad) out)
        (push (unibyte-string (+ #xc0 (ash c -6)) (+ #x80 (logand c 63))) out)
        (setq pos (1+ bad))))
    (if (null out) text
      (unless ngit-commit--silent-utf8-repair
        (ngit-native-write-stderr
         (concat "Warning: commit message did not conform to UTF-8.\n"
                 "You may want to amend it after fixing the message, or set the config\n"
                 "variable i18n.commitEncoding to the encoding your project uses.\n")))
      (apply #'concat (nreverse (cons (substring text pos) out))))))

(defun ngit-commit--mergetags (repo parsed original-merge-head parents)
  "Return folded mergetag headers for an amended or continued merge."
  (let* ((existing (and parsed (ngit-header-all parsed "mergetag")))
         (pending (and original-merge-head
                       (seq-remove (lambda (oid) (member oid parents))
                                   (split-string original-merge-head "\n" t)))))
    (when (or existing pending)
      (require 'ngit-verify-sign)
      (concat (mapconcat #'ngit-sign--fold-mergetag existing "")
              (ngit-sign--mergetag-headers repo pending parents)))))

(defun ngit--finish-commit (repo head parents tree message amend quiet lock index-file
                                   committer author &optional no-post-rewrite no-post-commit
                                   no-hook-author no-state-cleanup sign-option sign-key sign-kind mergetags)
  (let* ((body (concat "tree " (ngit-hex tree) "\n"
                       (mapconcat (lambda (p) (concat "parent " p "\n")) parents "")
                       "author " author "\n"
                       "committer " committer (or mergetags "") "\n\n"
                       message))
         (plain body)
         (body (ngit-i18n-commit-object repo body))
         (body (if (if (eq sign-option 'no) nil
                     (or (eq sign-option 'yes)
                         (ngit-config-bool repo "commit.gpgSign" nil)))
                   (progn
                     (require 'ngit-sign)
                     (ngit-sign--commit-data repo body sign-key sign-kind))
                 body))
         (hex (ngit-hex (ngit-write-object repo "commit" body)))
         (first-line (substring message 0 (or (ngit--byte-pos message ?\n 0) (length message))))
         (ref (ngit-update-head repo hex head (or ngit-commit-reflog-ident committer)
                                (concat (or ngit-commit-replay-action
                                            (cond (amend "commit (amend)")
                                              ((null head) "commit (initial)")
                                              ((cdr parents) "commit (merge)")
                                              (t "commit")))
                                        ": " first-line) t)))
    (when lock (ngit-rename-file lock index-file t))
    (when ngit-commit-index-publish
      (setq index-file (funcall ngit-commit-index-publish)))
    (unless no-state-cleanup
      (ngit-commit-clear-merge-state repo t)
      (ngit-rerere repo))
    (unless no-post-commit
      (ngit-commit-run-hook repo "post-commit" index-file
                            (unless no-hook-author author)))
    (when (and amend (not no-post-rewrite))
      (when (or (getenv "GIT_NOTES_REWRITE_REF") (ngit-config-get repo "notes.rewriteRef"))
        (ngit-notes-copy-rewritten repo "amend" (concat head " " hex "\n")
                                   "Notes added by 'git commit --amend'\n"))
      (ngit-hook-run repo "post-rewrite" '("amend")
                     (concat head " " hex "\n")
                     (ngit-commit-author-env author)))
    (unless quiet
      (let* ((shown (unless (eq body plain) (ngit-i18n-shown body)))
             (message (if shown (car shown) message))
             (a (ngit--split-ident (if shown (ngit-header (cdr shown) "author") author)))
             (c (ngit--split-ident (if shown (ngit-header (cdr shown) "committer") committer)))
             (subject (ngit-i18n-summary repo (ngit--subject (ngit-stripspace message))
                                         (unless (string= (car a) (car c)) (car a)))))
        (ngit--emit "[" (if (string-prefix-p "refs/heads/" ref) (substring ref 11)
                          (if (string= ref "HEAD") "detached HEAD" ref))
                    (if (null head) " (root-commit)" "")
                    " " (ngit-abbrev repo hex) "] "
                    subject "\n")
        (unless (string= (car a) (car c))
          (ngit--emit " Author: " (car a) "\n"))
        (when (or ngit-commit-replay-date
                  (and amend (not ngit-commit-fixup) (not ngit-commit-reset-author)))
          (ngit--emit " Date: " (ngit-format-date (nth 1 a) (nth 2 a)) "\n"))
        (when ngit-commit-implicit-ident
          (ngit--emit " Committer: " (car c) "\n")
          (when (ngit-config-bool repo "advice.implicitidentity" t)
            (ngit--emit
             "Your name and email address were configured automatically based\n"
             "on your username and hostname. Please check that they are accurate.\n"
             "You can suppress this message by setting them explicitly:\n\n"
             "    git config --global user.name \"Your Name\"\n"
             "    git config --global user.email you@example.com\n\n"
             "After doing this, you may fix the identity used for this commit with:\n\n"
             "    git commit --amend --reset-author\n\n"))))
      (unless (cdr parents)
        (ngit--commit-diffstat repo (and parents (ngit--commit-tree-of repo (car parents))) tree)))
    0))

(provide 'ngit-commit)

;;; ngit-commit.el ends here
