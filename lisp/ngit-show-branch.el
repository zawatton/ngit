;;; ngit-show-branch.el --- the show-branch command -*- lexical-binding: t; -*-

;;; Commentary:

;; A port of Git v2.47.3 builtin/show-branch.c.  Commits are walked newest
;; first from every tip, each tip owning one flag bit, until every commit
;; left is reachable from all of them; the column matrix is read from
;; those bits.

;;; Code:

(require 'ngit-log)

(declare-function ngit-rev--log-file "ngit-rev" (repo ref))

(defconst ngit-show-branch--max 26 "MAX_REVS: flag bits minus two.")

(defconst ngit-show-branch--colors
  ["\e[31m" "\e[32m" "\e[33m" "\e[34m" "\e[35m" "\e[36m"
   "\e[1;31m" "\e[1;32m" "\e[1;33m" "\e[1;34m" "\e[1;35m" "\e[1;36m"])

(defconst ngit-show-branch--options
  '(("all" . t) ("remotes" . t) ("color" . t) ("more" . t) ("list" . t)
    ("no-name") ("name") ("current" . t) ("sha1-name" . t) ("merge-base" . t)
    ("independent" . t) ("topo-order") ("topics" . t) ("sparse" . t)
    ("date-order") ("reflog"))
  "Long options, the negatable ones with a non-nil cdr.")

(defvar ngit-show-branch--refs nil "Names of the shown refs, last first.")
(defvar ngit-show-branch--count 0)
(defvar ngit-show-branch--values nil "What the shown reflog names stand for.")

(defun ngit-show-branch--usage (&optional stdout)
  "Print the usage and stop with status 129."
  (require 'ngit-cli-usage)
  (if stdout
      (princ (ngit-cli--usage-text "show-branch"))
    (ngit-native-write-stderr (ngit-cli--usage-text "show-branch")))
  (ngit--die-with 129 ""))

;;;; Options

(defun ngit-show-branch--long (arg)
  "(NAME NEGATED VALUE) for the long option ARG."
  (let* ((eq (string-search "=" arg))
         (name (substring arg 2 eq))
         (value (and eq (substring arg (1+ eq))))
         (all (append (mapcar (lambda (o) (list (car o) (car o) nil))
                              ngit-show-branch--options)
                      (delq nil (mapcar (lambda (o)
                                          (and (cdr o) (list (concat "no-" (car o)) (car o) t)))
                                        ngit-show-branch--options))))
         (matches (if (assoc name all) (list (assoc name all))
                    (seq-filter (lambda (o) (string-prefix-p name (car o))) all))))
    (cond
     ((null matches) (ngit--option-error "show-branch" arg ""))
     ((cdr matches)
      (ngit-native-write-stderr
       (format "error: ambiguous option: %s (could be --%s or --%s)\n"
               ;; git names the last two candidates.
               name (car (car (last matches 2))) (car (car (last matches)))))
      (ngit-show-branch--usage t)))
    (let ((match (car matches)))
      (when (and value (or (nth 2 match)
                           (not (member (nth 1 match) '("color" "more" "reflog")))))
        (ngit--die-with 129 "error: option `%s' takes no value" (car match)))
      (list (nth 1 match) (nth 2 match) value))))

(defun ngit-show-branch--parse (args)
  "Parse ARGS into a plist; the words left are its :words."
  (let ((o (list :all nil :remotes nil :color nil :extra 0 :no-name nil :current nil
                 :sha1 nil :base nil :independent nil :date nil :topics nil :dense t
                 :reflog 0 :reflog-base nil :words nil))
        (done nil))
    (cl-flet ((reflog (value)
                (unless (string-match "\\`[ \t]*\\+?\\([0-9]*\\)\\(,\\(.*\\)\\)?\\'" value)
                  (ngit--die-with 129 "error: unrecognized reflog param '%s'" value))
                (let ((n (string-to-number (match-string 1 value))))
                  (setq o (plist-put o :reflog-base (match-string 3 value)))
                  (setq o (plist-put o :reflog (if (> n 0) n 4))))))
      (while (and args (not done))
        (let ((arg (pop args)))
          (cond
           ((ngit--option-stop-p arg) (setq done t))
           ((string= arg "-h") (ngit-show-branch--usage t))
           ((string-prefix-p "--" arg)
            (pcase-let ((`(,name ,no ,value) (ngit-show-branch--long arg)))
              (pcase name
                ("all" (setq o (plist-put o :all (not no))))
                ("remotes" (setq o (plist-put o :remotes (not no))))
                ("color"
                 (when (and value (not (member value '("always" "never" "auto"))))
                   (ngit--die-with 129 "error: option `color' expects \"always\", \"auto\", or \"never\""))
                 (setq o (plist-put o :color (cond (no "never") (value value) (t "always")))))
                ("more"
                 (when (and value (not (string-match-p "\\`[ \t]*[-+]?[0-9]+\\'" value)))
                   (ngit--die-with 129 "error: option `more' expects a numerical value"))
                 (setq o (plist-put o :extra (cond (no 0) (value (string-to-number value)) (t 1)))))
                ("list" (setq o (plist-put o :extra (if no 0 -1))))
                ("no-name" (setq o (plist-put o :no-name t)))
                ("name" (setq o (plist-put o :no-name nil)))
                ("current" (setq o (plist-put o :current (not no))))
                ("sha1-name" (setq o (plist-put o :sha1 (not no))))
                ("merge-base" (setq o (plist-put o :base (not no))))
                ("independent" (setq o (plist-put o :independent (not no))))
                ("topo-order" (setq o (plist-put o :date nil)))
                ("date-order" (setq o (plist-put o :date t)))
                ("topics" (setq o (plist-put o :topics (not no))))
                ;; OPT_SET_INT: unsetting stores 0 as well.
                ("sparse" (setq o (plist-put o :dense nil)))
                ("reflog" (reflog (or value ""))))))
           ((and (string-prefix-p "-" arg) (not (string= arg "-")))
            (let ((i 1))
              (while (< i (length arg))
                (pcase (aref arg i)
                  (?a (setq o (plist-put o :all t)))
                  (?r (setq o (plist-put o :remotes t)))
                  (?h (ngit-show-branch--usage t))
                  (?g (reflog (substring arg (1+ i))) (setq i (length arg)))
                  (c (ngit--option-error "show-branch" (string ?- c) "")))
                (setq i (1+ i)))))
           (t (push arg args) (setq done t))))))
    (plist-put o :words args)))

;;;; Refs

(defun ngit-show-branch--commit (repo hex)
  "The commit HEX peels to, or nil."
  (let ((c (ngit-rev-lookup-commit repo hex t)))
    (and c (ngit--c-hex (ngit-commit c)))))

(defun ngit-show-branch--add (repo name hex &optional duplicates)
  "Add NAME, standing for HEX, to the shown refs (append_ref)."
  (when (and (ngit-show-branch--commit repo hex)
             (or duplicates (not (member name ngit-show-branch--refs))))
    (if (>= ngit-show-branch--count ngit-show-branch--max)
        (ngit-native-write-stderr
         (ngit-refname-bytes
          (format "warning: ignoring %s; cannot handle more than %d refs\n"
                  (ngit-refname-text name) ngit-show-branch--max)))
      (push name ngit-show-branch--refs)
      (setq ngit-show-branch--count (1+ ngit-show-branch--count)))))

(defun ngit-show-branch--add-short (repo ref hex offset)
  "Add REF without its first OFFSET characters, unless that names another."
  (let ((found (ngit-rev-try repo (substring ref offset))))
    (ngit-show-branch--add repo (substring ref (if (equal found hex) offset 5)) hex)))

(defun ngit-show-branch--add-full (repo ref hex)
  "Add REF of value HEX under the name its namespace shows."
  (cond ((string-prefix-p "refs/heads/" ref)
         (ngit-show-branch--add-short repo ref hex 11))
        ((string-prefix-p "refs/tags/" ref)
         (ngit-show-branch--add repo (substring ref 5) hex))
        (t (ngit-show-branch--add repo ref hex))))

(defun ngit-show-branch--digits (s i)
  "(VALUE . END) of the digits of S from I."
  (let ((v 0) (n (length s)))
    (while (and (< i n) (<= ?0 (aref s i) ?9))
      (setq v (+ (* 10 v) (- (aref s i) ?0)) i (1+ i)))
    (cons v i)))

(defun ngit-show-branch--version-less (a b)
  "version_cmp: whether A sorts before B."
  (catch 'done
    (let ((i 0) (j 0) (m (length a)) (n (length b)))
      (while t
        (let ((va (ngit-show-branch--digits a i))
              (vb (ngit-show-branch--digits b j)))
          (unless (= (car va) (car vb)) (throw 'done (< (car va) (car vb))))
          (setq i (cdr va) j (cdr vb))
          (let ((more t))
            (while more
              (let ((ca (if (< i m) (aref a i) 0))
                    (cb (if (< j n) (aref b j) 0)))
                (when (<= ?0 ca ?9) (setq ca 0))
                (when (<= ?0 cb ?9) (setq cb 0))
                (unless (= ca cb) (throw 'done (< ca cb)))
                (if (= ca 0) (setq more nil)
                  (setq i (1+ i) j (1+ j))))))
          (when (and (>= i m) (>= j n)) (throw 'done nil)))))))

(defun ngit-show-branch--sort-new (before)
  "Sort the names added since there were BEFORE of them."
  (let* ((added (- ngit-show-branch--count before))
         (new (seq-take ngit-show-branch--refs added))
         (old (nthcdr added ngit-show-branch--refs)))
    (setq ngit-show-branch--refs
          (nconc (nreverse (sort (nreverse new) #'ngit-show-branch--version-less)) old))))

(defun ngit-show-branch--snarf (repo prefix offset)
  "Add the refs below PREFIX, shortened by OFFSET characters."
  (let ((before ngit-show-branch--count))
    (dolist (ref (ngit-list-refs repo prefix))
      (ngit-show-branch--add-short repo (car ref) (cadr ref) offset))
    (ngit-show-branch--sort-new before)))

(defun ngit-show-branch--add-rev (repo word)
  "Add the revision or pattern WORD (append_one_rev)."
  (let ((hex (ngit-rev-try repo word)))
    (cond
     (hex (ngit-show-branch--add repo word hex))
     ((string-match-p "[*?[]" word)
      (require 'ngit-match)
      (let ((before ngit-show-branch--count)
            (slashes (seq-count (lambda (c) (= c ?/)) word)))
        (dolist (ref (ngit-list-refs repo))
          (let* ((name (car ref))
                 (skip (- (seq-count (lambda (c) (= c ?/)) name) slashes))
                 (i 0))
            (while (and (< i (length name)) (> skip 0))
              (when (= (aref name i) ?/) (setq skip (1- skip)))
              (setq i (1+ i)))
            (when (and (< i (length name)) (ngit-wildmatch word (substring name i)))
              (ngit-show-branch--add-full repo name (cadr ref)))))
        (when (and (= before ngit-show-branch--count) (< before ngit-show-branch--max))
          (ngit-native-write-stderr
           (ngit-refname-bytes (format "error: no matching refs with %s\n"
                                       (ngit-refname-text word)))))
        (ngit-show-branch--sort-new before)))
     (t (ngit--die "fatal: bad sha1 reference %s" (ngit-refname-text word))))))

(defun ngit-show-branch--target (repo ref)
  "The ref the symbolic REF leads to; REF itself when it is direct."
  (let ((depth 0) raw)
    (while (and (< depth 5) (setq raw (ngit-read-ref repo ref))
                (string-prefix-p "ref: " raw))
      (setq ref (string-trim-right (substring raw 5)) depth (1+ depth)))
    ref))

(defun ngit-show-branch--head (repo)
  "(REF . HEX) that HEAD resolves to, or nil."
  (let ((ref (ngit-show-branch--target repo "HEAD")))
    (let ((hex (ngit-resolve-ref repo ref)))
      (and hex (cons ref hex)))))

(defun ngit-show-branch--is-head (head name)
  (and head
       (equal (if (string-prefix-p "refs/heads/" (car head)) (substring (car head) 11)
                (car head))
              (cond ((string-prefix-p "refs/heads/" name) (substring name 11))
                    ((string-prefix-p "heads/" name) (substring name 6))
                    (t name)))))

(defun ngit-show-branch--entry (name lines k oid)
  "The object name of entry K of LINES, newest first (read_ref_at).
When the entry after K records no old value git leaves OID, the name it
held before, and warns when K does not record it.  NAME is the ref for the
warnings."
  (let* ((line (nth k lines))
         (new (substring line (1+ ngit-hash-hex) (+ 1 (* 2 ngit-hash-hex))))
         (newer (and (> k 0) (nth (1- k) lines)))
         (warning nil) (value oid))
    (if (and newer (not (string-prefix-p ngit-hash-null newer)))
        (progn (unless (string-prefix-p new newer) (setq warning "has gap after"))
               (setq value new))
      (unless (equal new oid) (setq warning "unexpectedly ended on")))
    (when warning
      (require 'ngit-log)
      (let ((time (ngit-rev--entry-time line)))
        (ngit-native-write-stderr
         (ngit-refname-bytes
          (format "warning: log for ref %s %s %s\n" (ngit-refname-text name) warning
                  (ngit-show-date (car time) (cdr time) '(rfc)))))))
    value))

(defun ngit-show-branch--reflog (repo o)
  "Add the entries of one reflog; return their header texts."
  (let ((words (plist-get o :words))
        (wanted (plist-get o :reflog))
        (texts nil))
    (unless words
      (let ((head (ngit-show-branch--head repo)))
        (unless head (ngit--die "fatal: no branches given, and HEAD is not valid"))
        (setq words (list (car head)))))
    (when (cdr words) (ngit--die "fatal: --reflog option needs one branch name"))
    (when (> wanted ngit-show-branch--max)
      (ngit--die "fatal: only %d entries can be shown at one time." ngit-show-branch--max))
    (require 'ngit-rev-reflog)
    (let* ((name (car words))
           (found (or (ngit-dwim-ref repo name)
                      (ngit--die "fatal: no such ref %s" name)))
           (full (car found))
           (target (ngit-show-branch--target repo full))
           (current (ngit-resolve-ref repo full))
           (oid current)
           ;; A symbolic ref such as HEAD reads the log of its target.
           (file (ngit-rev--log-file repo target))
           (lines (and (file-exists-p file)
                       (nreverse (split-string (ngit--read-file file) "\n" t))))
           (base 0)
           (spec (plist-get o :reflog-base))
           (i 0))
      (when spec
        (if (string-match-p "\\`[ \t]*\\+?[0-9]*\\'" spec)
            (setq base (string-to-number spec))
          (let ((at (progn (require 'ngit-date) (ngit--parse-approxidate spec)))
                (rest lines))
            (while (and rest (> (car (ngit-rev--entry-time (car rest))) at))
              (setq rest (cdr rest) base (1+ base)))
            ;; Looking the date up already reads the entry found.
            (when rest
              (setq oid (ngit-show-branch--entry target lines base oid))))))
      ;; A start other than entry 0 reads the log even when it is empty.
      (when (and spec (null lines)
                 (not (and (string-match-p "\\`[ \t]*\\+?[0-9]*\\'" spec) (= base 0))))
        (ngit--die "fatal: log for %s is empty" full))
      (let ((entries (nthcdr base lines)))
        (while (and entries (< i wanted))
          (setq oid (ngit-show-branch--entry target lines (+ base i) oid))
          (let* ((line (pop entries))
                 (tab (string-search "\t" line))
                 (message (if tab (substring line (1+ tab)) "")))
            (push (format "(%s) %s" (ngit--relative-date (car (ngit-rev--entry-time line)))
                          (if (string= message "") "(none)" message))
                  texts)
            (ngit-show-branch--add repo (format "%s@{%d}" name (+ base i)) oid t)
            (setq i (1+ i)))))
    ;; git then looks every shown name up afresh, starting from the value
    ;; of the ref itself and in the log the name stands for, which for HEAD
    ;; is its own.
    (let* ((own (ngit-rev--log-file repo full))
           (log (if (and (not (equal full target)) (file-exists-p own))
                    (cons full (nreverse (split-string (ngit--read-file own) "\n" t)))
                  (cons target lines))))
      (dotimes (j i)
        (when (nth (+ base j) (cdr log))
          (push (cons (format "%s@{%d}" name (+ base j))
                      (ngit-show-branch--entry (car log) (cdr log) (+ base j) current))
                ngit-show-branch--values)))))
    (nreverse texts)))

;;;; The walk

(defconst ngit-show-branch--uninteresting 1)

(defun ngit-show-branch--insert (c list)
  "Insert C into LIST, newest first, after the commits of its date."
  (let ((date (ngit--c-date c)))
    (if (or (null list) (< (ngit--c-date (car list)) date))
        (cons c list)
      (let ((tail list))
        (while (and (cdr tail) (>= (ngit--c-date (cadr tail)) date))
          (setq tail (cdr tail)))
        (setcdr tail (cons c (cdr tail)))
        list))))

(defun ngit-show-branch--join (list seen flags all extra)
  "join_revs: walk LIST, recording FLAGS; return SEEN, last added first."
  (catch 'stop
    (while list
      (let* ((interesting
              (seq-some (lambda (c) (= 0 (logand (gethash c flags 0)
                                                 ngit-show-branch--uninteresting)))
                        list))
             (c (pop list))
             (f (gethash c flags 0)))
        (when (and (not interesting) (<= extra 0)) (throw 'stop nil))
        (when (= f 0) (push c seen))
        (when (= (logand f all) all)
          (setq f (logior f ngit-show-branch--uninteresting)))
        (dolist (p (ngit--c-parents c))
          (let ((have (gethash p flags 0)))
            (unless (= (logand have f) f)
              (ngit--parse p)
              (when (= have 0)
                (push p seen)
                (unless interesting (setq extra (1- extra))))
              (puthash p (logior have f) flags)
              (setq list (ngit-show-branch--insert p list))))))))
  ;; Everything reachable from a merge base is uninteresting.
  (let ((member (make-hash-table :test 'eq))
        (todo nil))
    (dolist (c seen)
      (puthash c t member)
      (let ((f (gethash c flags 0)))
        (when (or (= (logand f all) all) (/= 0 (logand f ngit-show-branch--uninteresting)))
          (push c todo))))
    (while todo
      (dolist (p (ngit--c-parents (pop todo)))
        (let ((f (gethash p flags 0)))
          (when (= 0 (logand f ngit-show-branch--uninteresting))
            (puthash p (logior f ngit-show-branch--uninteresting) flags)
            (when (gethash p member) (push p todo)))))))
  seen)

;;;; Names

(defun ngit-show-branch--name-chain (c names)
  "name_first_parent_chain; return how many commits it named."
  (let ((i 0))
    (while c
      (let ((name (gethash c names))
            (p (car (ngit--c-parents c))))
        (if (and name p (not (gethash p names)))
            (progn (puthash p (cons (car name) (1+ (cdr name))) names)
                   (setq i (1+ i) c p))
          (setq c nil))))
    i))

(defun ngit-show-branch--suffixed (name)
  "NAME, a (HEAD-NAME . GENERATION), as text."
  (pcase (cdr name)
    (0 (car name))
    (1 (concat (car name) "^"))
    (n (format "%s~%d" (car name) n))))

(defun ngit-show-branch--names (list tips refs)
  "name_commits: names for the commits of LIST from the TIPS named REFS."
  (let ((names (make-hash-table :test 'eq))
        (more t))
    (dolist (c list)
      (unless (gethash c names)
        (let ((rest tips) (names-rest refs))
          (while (and rest (not (eq (car rest) c)))
            (setq rest (cdr rest) names-rest (cdr names-rest)))
          (when rest (puthash c (cons (car names-rest) 0) names)))))
    (while more
      (setq more nil)
      (dolist (c list)
        (when (> (ngit-show-branch--name-chain c names) 0) (setq more t))))
    (setq more t)
    (while more
      (setq more nil)
      (dolist (c list)
        (let ((name (gethash c names))
              (nth 0))
          (when name
            (dolist (p (ngit--c-parents c))
              (setq nth (1+ nth))
              (unless (gethash p names)
                (puthash p (cons (concat (ngit-show-branch--suffixed name)
                                         (if (= nth 1) "^" (format "^%d" nth)))
                                 0)
                         names)
                (setq more t)
                (ngit-show-branch--name-chain p names)))))))
    names))

;;;; Output

(defun ngit-show-branch--subject (c)
  (let ((subject (ngit-pretty-builtin c 'oneline nil)))
    (if (string-prefix-p "[PATCH] " subject) (substring subject 8) subject)))

(defun ngit-show-branch--colored (i mark color)
  (if color
      (concat (aref ngit-show-branch--colors (% i (length ngit-show-branch--colors)))
              (string mark) "\e[m")
    (string mark)))

(defun ngit-show-branch--check-colors (repo)
  "Stop on a color value which is neither a color word nor a boolean."
  (dolist (key '("color.showbranch" "color.ui"))
    (dolist (value (ngit-config-get-all repo key))
      (unless (or (null value)
                  (member (downcase value) '("never" "always" "auto" "true" "false"
                                             "yes" "no" "on" "off" ""))
                  (string-match-p "\\`[-+]?[0-9]+\\'" value))
        (ngit--die "fatal: bad boolean config value '%s' for '%s'" value key)))))

(defun ngit-cmd-show-branch (repo args)
  "git show-branch."
  (require 'ngit-config)
  (let ((ngit-show-branch--refs nil)
        (ngit-show-branch--count 0)
        (ngit-show-branch--values nil))
    (ngit-show-branch--check-colors repo)
    (unless args
      (setq args (ngit-config-get-all repo "showbranch.default"))
      (when (memq nil args)
        (ngit--die "error: missing value for 'showbranch.default'")))
    (let* ((o (ngit-show-branch--parse args))
           (words (plist-get o :words))
           (all (plist-get o :all))
           (remotes (or all (plist-get o :remotes)))
           (extra (plist-get o :extra))
           (reflog (> (plist-get o :reflog) 0))
           (topics (plist-get o :topics))
           (texts nil))
      (when (and (or (/= extra 0) reflog)
                 (or (plist-get o :independent) (plist-get o :base)))
        (ngit-show-branch--usage))
      (when reflog
        (when (or (> extra 0) all remotes)
          (ngit--die "fatal: options '--reflog' and '--all/--remotes/--independent/--merge-base' cannot be used together"))
        (when (plist-get o :current)
          (ngit--die "fatal: options '--reflog' and '--current' cannot be used together")))
      (when (and (<= (length words) (if topics 1 0)) (not all) (not remotes))
        (setq all 'heads))
      (if reflog
          (setq texts (ngit-show-branch--reflog repo o))
        (dolist (word words)
          (ngit-show-branch--add-rev repo word))
        (when (or all remotes)
          (when all (ngit-show-branch--snarf repo "refs/heads/" 11))
          (when remotes (ngit-show-branch--snarf repo "refs/remotes/" 13))))
      (let ((head (ngit-show-branch--head repo)))
        (when (and (plist-get o :current) head
                   (not (seq-some (lambda (name) (ngit-show-branch--is-head head name))
                                  ngit-show-branch--refs)))
          (ngit-show-branch--add-rev
           repo (if (string-prefix-p "refs/heads/" (car head)) (substring (car head) 11)
                  (car head))))
        (if (null ngit-show-branch--refs)
            (progn (ngit-native-write-stderr "No revs to be shown.\n") 0)
          (ngit-show-branch--show repo o (nreverse ngit-show-branch--refs)
                                  head texts))))))

(defun ngit-show-branch--show (repo o refs head texts)
  "Walk from the REFS and print what the options O ask for."
  (let* ((ngit--rv-repo repo)
         (flags (make-hash-table :test 'eq))
         (seen nil) (list nil) (tips nil) (i 0)
         (extra (plist-get o :extra))
         (when-color (or (plist-get o :color)
                         (ngit-config-get repo "color.showbranch")
                         (ngit-config-get repo "color.ui")))
         (color (equal when-color "always"))
         (count (length refs))
         (all (ash (1- (ash 1 count)) 2))
         (head-at -1))
    (dolist (name refs)
      (let* ((hex (or (cdr (assoc name ngit-show-branch--values))
                      (ngit-rev-try repo name)
                      (ngit--die "fatal: '%s' is not a valid ref." name)))
             (c (ngit--parse (ngit-commit (ngit-show-branch--commit repo hex))))
             (bit (ash 1 (+ 2 i))))
        (when (= (gethash c flags 0) 0) (push c seen))
        (puthash c (logior (gethash c flags 0) bit) flags)
        (when (= (gethash c flags) bit)
          (setq list (ngit-show-branch--insert c list)))
        (push c tips)
        (setq i (1+ i))))
    (setq tips (nreverse tips))
    (let ((masks (mapcar (lambda (c) (gethash c flags)) tips)))
      (when (>= extra 0)
        (setq seen (ngit-show-branch--join list seen flags all extra)))
      (setq seen (sort (copy-sequence seen)
                       (lambda (a b) (> (ngit--c-date a) (ngit--c-date b)))))
      (cond
       ((plist-get o :base)
        (let ((status 1))
          (dolist (c seen)
            (let ((f (gethash c flags 0)))
              (when (and (= 0 (logand f ngit-show-branch--uninteresting))
                         (= (logand f all) all))
                (ngit--emit (ngit--c-hex c) "\n")
                (setq status 0)
                (puthash c (logior f ngit-show-branch--uninteresting) flags))))
          status))
       ((plist-get o :independent)
        (dolist (c tips)
          (when (= (gethash c flags) (pop masks))
            (ngit--emit (ngit--c-hex c) "\n"))
          (puthash c (logior (gethash c flags) ngit-show-branch--uninteresting) flags))
        0)
       (t
        (when (or (> count 1) (< extra 0))
          (setq i 0)
          (dolist (name refs)
            (let ((is-head (and (ngit-show-branch--is-head head name)
                                (equal (cdr head) (ngit--c-hex (nth i tips))))))
              (if (< extra 0)
                  (ngit--emit (if is-head "* [" "  [") (ngit-refname-text name) "] ")
                (ngit--emit (make-string i ?\s)
                            (ngit-show-branch--colored i (if is-head ?* ?!) color)
                            " [" (ngit-refname-text name) "] "))
              (ngit--emit (if texts (nth i texts)
                            (ngit-show-branch--subject (nth i tips)))
                          "\n")
              (when is-head (setq head-at i)))
            (setq i (1+ i)))
          (when (>= extra 0)
            (ngit--emit (make-string count ?-) "\n")))
        (when (>= extra 0)
          (ngit-show-branch--matrix repo o seen flags all tips refs head-at color extra))
        0)))))

(defun ngit-show-branch--matrix (repo o seen flags all tips refs head-at color extra)
  "Print the commits of SEEN with one column for each tip."
  (let* ((ngit--rv-topo (if (plist-get o :date) 'date 'graph))
         (ngit--rv-author-date-order nil)
         (sorted (ngit--topo-sort seen))
         (no-name (plist-get o :no-name))
         (names (if (or no-name (plist-get o :sha1))
                    (make-hash-table :test 'eq)
                  (ngit-show-branch--names sorted tips refs)))
         (count (length refs))
         (abbrev (ngit-default-abbrev repo))
         (merge-point nil))
    (catch 'done
      (dolist (c sorted)
        (let* ((f (gethash c flags 0))
               (point (= (logand f all) all))
               (merge (cdr (ngit--c-parents c)))
               (show t))
          (when point (setq merge-point t))
          (when (> count 1)
            (cond
             ((and (plist-get o :topics) (not point) (/= 0 (logand f 4))) (setq show nil))
             ;; omit_in_dense: a merge reachable from exactly one tip.
             ((and (plist-get o :dense) merge (not (memq c tips))
                   (let ((bits (logand f all)))
                     (and (/= bits 0) (= (logand bits (1- bits)) 0))))
              (setq show nil)))
            (when show
              (dotimes (i count)
                (ngit--emit
                 (if (= 0 (logand f (ash 1 (+ 2 i)))) " "
                   (ngit-show-branch--colored
                    i (cond (merge ?-) ((= i head-at) ?*) (t ?+)) color))))
              (ngit--emit " ")))
          (when show
            (unless no-name
              (let ((name (gethash c names)))
                (ngit--emit "[" (if name (ngit-refname-text (ngit-show-branch--suffixed name))
                                  (ngit-abbrev repo (ngit--c-hex c) abbrev))
                            "] ")))
            (ngit--emit (ngit-show-branch--subject c) "\n")
            (when (and merge-point (< (setq extra (1- extra)) 0))
              (throw 'done nil))))))))

(provide 'ngit-show-branch)

;;; ngit-show-branch.el ends here
