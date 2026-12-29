;;; ngit-range-diff.el --- range-diff command -*- lexical-binding: t; -*-

;;; Commentary:

;; The command starts with the empty-range case.  Its range parsing and
;; revision validation use ngit's revision and diff code directly.

;;; Code:

(require 'ngit-diff)
(require 'ngit-cherry)

(defvar ngit-range-diff--context 3)

(defun ngit-range-diff--usage (&optional stdout message)
  "Print range-diff usage and stop with status 129."
  (require 'ngit-cli-usage)
  (if stdout
      (princ (ngit-cli--usage-text "range-diff"))
    (ngit-native-write-stderr
     (concat (or message "") (ngit-cli--usage-text "range-diff"))))
  (ngit--die-with 129 ""))

(defun ngit-range-diff--resolve (repo name)
  "Resolve NAME to a commit object name in REPO."
  (let* ((hex (ngit-rev-try repo name))
         (commit (and hex (ngit-rev-lookup-commit repo hex t))))
    (unless hex (ngit--die-with 128 "fatal: bad revision '%s'" name))
    (unless commit (ngit--die "fatal: unknown commit %s" name))
    commit))

(defun ngit-range-diff--range (repo spec)
  "Resolve two-dot range SPEC to a pair of commit object names."
  (let ((range (ngit-diff--range repo spec)))
    (when (eq range 'unknown)
      (ngit--die-with 128 "fatal: bad revision '%s'" spec))
    (unless (and (consp range) (= (length range) 2))
      (ngit--die-with 129 "fatal: range-diff requires two <base>..<tip> ranges"))
    range))

(defun ngit-range-diff--symmetric-ranges (repo spec)
  "Resolve three-dot SPEC into the two ranges it denotes in REPO."
  (let ((sym (ngit-diff--range repo spec)))
    (unless (and (consp sym) (eq (car sym) 'symmetric))
      (ngit--die-with 129 "fatal: expected a symmetric commit range"))
    (let ((base (ngit-diff--merge-base repo sym)))
      (list (list base (nth 3 sym)) (list base (nth 4 sym))))))

(defun ngit-range-diff--patch-text (repo commit paths)
  "Return normalized patch text for COMMIT, restricted to PATHS."
  (ngit-parse-commit-object repo commit)
  (let* ((parent (car (aref commit 11)))
         (old-tree (and parent (ngit-unhex (aref parent 4))))
         (new-tree (ngit-unhex (aref commit 4)))
         (changes (ngit-diff-trees repo old-tree new-tree))
         (out nil))
    (dolist (change changes)
      (let* ((path (aref change 0))
             (old (ngit--diff-blob repo (aref change 2) (aref change 3)))
             (new (ngit--diff-blob repo (aref change 4) (aref change 5))))
        (when (and (or (null paths) (ngit-paths-match-p paths path))
                   (not (string-match-p "\0" old))
                   (not (string-match-p "\0" new)))
          (let ((hunks (ngit-xdiff-unified old new 3 t)))
            (when (not (string-empty-p hunks))
              (setq hunks
                    (let ((case-fold-search nil) (case-replace nil))
                      (replace-regexp-in-string
                       "^@@ -[0-9]+\\(?:,[0-9]+\\)? +[+][0-9]+\\(?:,[0-9]+\\)? @@\\(.*\\)$"
                       "@@ context:\\1"
                       (replace-regexp-in-string
                        "^@@ CONTEXT: " "@@ context: " hunks))))
              (push (concat "@@ path: " (ngit-quote-path path)
                            (cond ((zerop (aref change 2)) " (new)")
                                  ((zerop (aref change 4)) " (gone)")
                                  (t ""))
                            "\n" hunks) out))))))
    (apply #'concat (nreverse out))))

(defun ngit-range-diff--comparison-body (patch)
  "Convert normalized PATCH headers to body lines for the nested diff."
  (let ((path nil) (out nil))
    (dolist (line (split-string patch "\n" t))
      (cond
       ((string-prefix-p "@@ path: " line)
        (setq path (substring line 9)))
       ((string-prefix-p "@@ context:" line)
        (let ((context (substring line 11)))
          (push (if (string-empty-p (string-trim context)) "@@"
                  (concat "@@ " path ":" context)) out)))
       ((string-prefix-p "@@ CONTEXT: " line)
        (push (concat "@@ " path ":" (substring line 11)) out))
       (t (push line out))))
    (concat (mapconcat #'identity (nreverse out) "\n") "\n")))

(defun ngit-range-diff--patch-comparison (repo old new paths &optional color dual-color)
  "Return the nested patch comparison for OLD and NEW commits."
  (let* ((left (ngit-range-diff--patch-text repo old paths))
         (right (ngit-range-diff--patch-text repo new paths))
         (left-body (ngit-range-diff--comparison-body left))
         (right-body (ngit-range-diff--comparison-body right))
         (diff (let ((ngit-xdiff-find-func (lambda (_line) nil)))
                 (ngit-xdiff-unified left-body right-body ngit-range-diff--context t)))
         (old-subject (ngit-pretty-builtin old 'oneline nil))
         (new-subject (ngit-pretty-builtin new 'oneline nil))
         (message-changed (not (equal old-subject new-subject)))
         (lines (split-string diff "\n" nil))
         (header-changed (seq-some (lambda (line)
                                     (or (string-prefix-p "-@@" line)
                                         (string-prefix-p "+@@" line)))
                                   lines))
         (all-lines (split-string left "\n" t))
         (path-lines (seq-filter (lambda (line) (string-prefix-p "@@ path: " line))
                                 all-lines))
         (right-path-lines
          (seq-filter (lambda (line) (string-prefix-p "@@ path: " line))
                      (split-string right "\n" t)))
         (right-path-labels (mapcar (lambda (line) (substring line 9))
                                    right-path-lines))
         (left-path-labels (mapcar (lambda (line) (substring line 9)) path-lines))
         (context-lines
          (seq-filter (lambda (line)
                        (or (string-prefix-p "@@ context:" line)
                            (string-prefix-p "@@ CONTEXT: " line)))
                      all-lines))
         (path-labels
          (let ((index 0))
            (mapcar
             (lambda (line)
               (let* ((context (nth index context-lines))
                      (start (if (and context (string-prefix-p "@@ CONTEXT: " context)) 12 11)))
                 (setq index (1+ index))
                 (concat (substring line 9)
                         (if (and (not header-changed) context (> (length context) start))
                             (concat ":" (substring context start)) ""))))
             path-lines)))
         (path-prefix (if message-changed
                          (concat
                           "    @@ Metadata\n"
                           "     Author: " (car (ngit--split-ident (ngit--c-author old))) "\n"
                           "     \n"
                           "      ## Commit message ##\n"
                           "    -    " old-subject "\n"
                           "    +    " new-subject "\n"
                           "     \n"
                           (if (equal left-path-labels right-path-labels)
                               (mapconcat (lambda (label)
                                            (concat "      ## " label " ##\n"
                                                    (unless header-changed "     @@\n")))
                                          path-labels "")
                             (concat
                              (mapconcat (lambda (label)
                                           (concat "    - ## " label " ##\n"))
                                         path-labels "")
                              (mapconcat (lambda (label)
                                           (concat "    + ## " label " ##\n"))
                                         right-path-labels ""))))
                        (if path-labels
                            (let ((context-count
                                   (length (seq-filter
                                            (lambda (line)
                                              (string-prefix-p " " line))
                                            (split-string left-body "\n" t)))))
                              (cond
                               (header-changed
                                (concat "    @@ Commit message\n"
                                        "         " old-subject "\n"
                                        "     \n"
                                        (mapconcat (lambda (label)
                                                     (concat "      ## " label " ##\n"))
                                                   path-labels "")))
                               ((<= context-count 1)
                                (concat "    @@ Commit message\n"
                                        (mapconcat
                                         (lambda (label)
                                           (concat "      ## " label " ##\n"))
                                         path-labels "")))
                               (t
                                (mapconcat (lambda (label)
                                             (concat "    @@ " label "\n"))
                                           path-labels ""))))
                          "")))
         (seen-hunk nil) (out nil))
    (when (and lines (string-empty-p (car (last lines))))
      (setq lines (butlast lines)))
    (dolist (line lines)
      (cond
       ((string-prefix-p "@@ -" line) (setq seen-hunk t))
       ((string-prefix-p "@@ " line))
       (seen-hunk
        (let ((text (concat "    " line (if color "\033[m" "") "\n")))
          (when (and color (string-prefix-p "-" line))
            (setq text
                  (if dual-color
                      (concat "    \033[7m\033[31m-\033[m\033[2;32m"
                              (substring line 1) "\033[m\n")
                    (concat "    \033[31m" line "\033[m\n"))))
          (when (and color (string-prefix-p "+" line))
            (setq text
                  (if dual-color
                      (concat "    \033[7m\033[32m+\033[m\033[1;32m"
                              (substring line 1) "\033[m\n")
                    (concat "    \033[32m+\033[m\033[32m"
                            (substring line 1) "\033[m\n"))))
          (push text out)))))
    (when color
      (setq path-prefix
            (replace-regexp-in-string
             "^    @@ \\(.*\\)$"
             (if dual-color
                 "    \033[7m\033[36m@@\033[m \033[m\\1\033[m"
               "    \033[36m@@\033[m \033[m\\1\033[m")
             path-prefix)))
    (concat path-prefix (apply #'concat (nreverse out)))))

(defun ngit-range-diff--patch-similarity (repo old new paths)
  "Return the line similarity score from 0 through 100 for OLD and NEW."
  (let* ((left (split-string (ngit-range-diff--patch-text repo old paths) "\n" t))
         (right (split-string (ngit-range-diff--patch-text repo new paths) "\n" t))
         (left-context (seq-filter (lambda (line) (string-prefix-p " " line)) left))
         (right-context (seq-filter (lambda (line) (string-prefix-p " " line)) right))
         (m (length left-context)) (n (length right-context))
         (table (make-vector (1+ m) nil)))
    (dotimes (i (1+ m)) (aset table i (make-vector (1+ n) 0)))
    (let ((i (1- m)))
      (while (>= i 0)
        (let ((j (1- n)))
          (while (>= j 0)
            (aset (aref table i) j
                  (if (equal (nth i left-context) (nth j right-context))
                      (1+ (aref (aref table (1+ i)) (1+ j)))
                    (max (aref (aref table (1+ i)) j)
                         (aref (aref table i) (1+ j)))))
            (setq j (1- j))))
        (setq i (1- i))))
    (let ((shared (aref (aref table 0) 0))
          (replacement (or (seq-some (lambda (line) (string-prefix-p "-" line)) left)
                           (seq-some (lambda (line) (string-prefix-p "-" line)) right))))
      (max 0 (- 100 (* (if replacement 5 25) shared))))))

(defun ngit-range-diff--emit-comparison-ordered (repo old-range new-range &optional paths color left-only right-only dual-color creation-factor suppress-patch context require-both)
  "Emit patch-equivalent matches and unmatched commits for two ranges."
  (let* ((old (let ((commits (ngit-cherry--walk repo (cadr old-range)
                                                (list (car old-range)))))
                (if paths
                    (seq-filter (lambda (commit)
                                  (not (string-empty-p
                                        (ngit-range-diff--patch-text repo commit paths))))
                                commits)
                  commits)))
         (new (let ((commits (ngit-cherry--walk repo (cadr new-range)
                                                (list (car new-range)))))
                (if paths
                    (seq-filter (lambda (commit)
                                  (not (string-empty-p
                                        (ngit-range-diff--patch-text repo commit paths))))
                                commits)
                  commits)))
         (old-count (length old)) (new-count (length new))
         (old-keys (make-vector old-count nil)) (new-keys (make-vector new-count nil))
         (old-subjects (make-vector old-count nil)) (new-subjects (make-vector new-count nil))
         (table (make-vector (1+ old-count) nil))
         (abbrev (ngit-default-abbrev repo))
         (i 0) (j 0)
         (out nil))
    (when (and require-both (or (null old) (null new)))
      (ngit-range-diff--usage nil "fatal: need two commit ranges\n\n"))
    (dolist (commit old)
      (ngit-parse-commit-object repo commit)
      (aset old-keys i (ngit-commit-patch-key repo commit))
      (aset old-subjects i (ngit-pretty-builtin commit 'oneline nil))
      (setq i (1+ i)))
    (setq i 0)
    (dolist (commit new)
      (ngit-parse-commit-object repo commit)
      (aset new-keys i (ngit-commit-patch-key repo commit))
      (aset new-subjects i (ngit-pretty-builtin commit 'oneline nil))
      (setq i (1+ i)))
    (dotimes (row (1+ old-count))
      (aset table row (make-vector (1+ new-count) 0)))
    (setq i (1- old-count))
    (while (>= i 0)
      (setq j (1- new-count))
      (while (>= j 0)
        (aset (aref table i) j
              (if (or (equal (aref old-keys i) (aref new-keys j))
                      (and (equal (aref old-subjects i) (aref new-subjects j))
                           (<= (ngit-range-diff--patch-similarity
                                repo (nth i old) (nth j new) paths)
                               creation-factor)))
                  (1+ (aref (aref table (1+ i)) (1+ j)))
                (max (aref (aref table (1+ i)) j)
                     (aref (aref table i) (1+ j)))))
        (setq j (1- j)))
      (setq i (1- i)))
    (setq i 0 j 0)
    (while (or (< i old-count) (< j new-count))
      (cond
       ((and (< i old-count) (< j new-count)
             (or (equal (aref old-keys i) (aref new-keys j))
                 (and (equal (aref old-subjects i) (aref new-subjects j))
                      (<= (ngit-range-diff--patch-similarity
                           repo (nth i old) (nth j new) paths)
                          creation-factor))))
        (let* ((left (nth i old)) (right (nth j new))
               (same-patch (and (equal (aref old-keys i) (aref new-keys j))
                                (equal (aref old-subjects i)
                                       (aref new-subjects j))))
               (line (format "%d:  %s %s %d:  %s %s"
                             (1+ i) (ngit-abbrev repo (ngit--c-hex left) abbrev)
                             (if same-patch "=" "!")
                             (1+ j) (ngit-abbrev repo (ngit--c-hex right) abbrev)
                             (aref old-subjects i)))
               (patch-diff (and (not suppress-patch) (not same-patch)
                                (let ((ngit-range-diff--context (or context 3)))
                                  (ngit-range-diff--patch-comparison
                                   repo left right paths color dual-color)))))
          (let ((colored-line
                 (if (and color same-patch)
                     (concat "\033[33m" line "\033[m\n")
                   (if color
                       (format "\033[31m%d:  %s \033[m\033[33m%s\033[m\033[32m %d:  %s\033[m\033[33m %s\033[m\n"
                               (1+ i) (ngit-abbrev repo (ngit--c-hex left) abbrev)
                               (if same-patch "=" "!")
                               (1+ j) (ngit-abbrev repo (ngit--c-hex right) abbrev)
                               (aref old-subjects i))
                     (concat line "\n")))))
          (cond
           (same-patch
            (push colored-line out))
           (t
            (push colored-line out)
            (when (and patch-diff (not (string-empty-p patch-diff)))
              (push patch-diff out)))))
        (setq i (1+ i) j (1+ j))))
       ((and (< i old-count)
             (or (= j new-count)
                 (>= (aref (aref table (1+ i)) j)
                     (aref (aref table i) (1+ j)))))
        (unless right-only
          (let* ((commit (nth i old))
                 (line (format "%d:  %s < -:  ------- %s"
                               (1+ i) (ngit-abbrev repo (ngit--c-hex commit) abbrev)
                               (aref old-subjects i)))
                 (line (if color (concat "\033[31m" line "\033[m\n")
                         (concat line "\n"))))
            (push line out)))
        (setq i (1+ i)))
       (t
        (unless left-only
          (let* ((commit (nth j new))
                 (line (format "-:  ------- > %d:  %s %s"
                               (1+ j) (ngit-abbrev repo (ngit--c-hex commit) abbrev)
                               (aref new-subjects j)))
                 (line (if color (concat "\033[32m" line "\033[m\n")
                         (concat line "\n"))))
            (push line out)))
        (setq j (1+ j)))))
    (dolist (line (nreverse out)) (ngit--emit line))))

(defun ngit-range-diff--emit-comparison-unordered
    (repo old-range new-range &optional paths color left-only right-only dual-color
          creation-factor suppress-patch context require-both)
  "Compare patch ranges with global matching for high CREATION-FACTOR."
  (let* ((old (let ((commits (ngit-cherry--walk repo (cadr old-range)
                                                (list (car old-range)))))
                (if paths
                    (seq-filter (lambda (commit)
                                  (not (string-empty-p
                                        (ngit-range-diff--patch-text repo commit paths))))
                                commits)
                  commits)))
         (new (let ((commits (ngit-cherry--walk repo (cadr new-range)
                                                (list (car new-range)))))
                (if paths
                    (seq-filter (lambda (commit)
                                  (not (string-empty-p
                                        (ngit-range-diff--patch-text repo commit paths))))
                                commits)
                  commits)))
         (old-count (length old)) (new-count (length new))
         (old-keys (make-vector (length old) nil))
         (new-keys (make-vector (length new) nil))
         (old-subjects (make-vector (length old) nil))
         (new-subjects (make-vector (length new) nil))
         (pairs (make-vector (length new) nil))
         (used-old (make-vector (length old) nil))
         (abbrev (ngit-default-abbrev repo)) (out nil))
    (when (and require-both (or (null old) (null new)))
      (ngit-range-diff--usage nil "fatal: need two commit ranges\n\n"))
    (dotimes (i old-count)
      (let ((commit (nth i old)))
        (ngit-parse-commit-object repo commit)
        (aset old-keys i (ngit-commit-patch-key repo commit))
        (aset old-subjects i (ngit-pretty-builtin commit 'oneline nil))))
    (dotimes (j new-count)
      (let ((commit (nth j new)))
        (ngit-parse-commit-object repo commit)
        (aset new-keys j (ngit-commit-patch-key repo commit))
        (aset new-subjects j (ngit-pretty-builtin commit 'oneline nil))))
    ;; Reserve exact patch matches first, then same-subject rewrites.
    (dotimes (j new-count)
      (let ((i 0))
        (while (and (< i old-count)
                    (or (aref used-old i)
                        (not (equal (aref old-keys i) (aref new-keys j)))))
          (setq i (1+ i)))
        (when (< i old-count)
          (aset pairs j i)
          (aset used-old i t))))
    (dotimes (j new-count)
      (unless (aref pairs j)
        (let ((i 0) (chosen nil))
          (while (and (< i old-count) (not chosen))
            (when (and (not (aref used-old i))
                       (equal (aref old-subjects i) (aref new-subjects j))
                       (<= (ngit-range-diff--patch-similarity
                            repo (nth i old) (nth j new) paths)
                           creation-factor))
              (setq chosen i))
            (setq i (1+ i)))
          (when chosen
            (aset pairs j chosen)
            (aset used-old chosen t)))))
    ;; Match the remaining commits by their closest patch text. This permits
    ;; a rewritten series to move a commit across an inserted patch.
    (dotimes (j new-count)
      (unless (aref pairs j)
        (let ((best nil) (best-score nil))
          (dotimes (i old-count)
            (unless (aref used-old i)
              (let ((score (ngit-range-diff--patch-similarity
                            repo (nth i old) (nth j new) paths)))
                (when (and (<= score creation-factor)
                           (or (null best-score) (< score best-score)))
                  (setq best i best-score score)))))
          (when best
            (aset pairs j best)
            (aset used-old best t)))))
    (dotimes (j new-count)
      (let ((i (aref pairs j)))
        (if (numberp i)
            (let* ((left (nth i old)) (right (nth j new))
                   (same-patch (and (equal (aref old-keys i) (aref new-keys j))
                                    (equal (aref old-subjects i)
                                           (aref new-subjects j))))
                   (line (format "%d:  %s %s %d:  %s %s"
                                 (1+ i) (ngit-abbrev repo (ngit--c-hex left) abbrev)
                                 (if same-patch "=" "!")
                                 (1+ j) (ngit-abbrev repo (ngit--c-hex right) abbrev)
                                 (aref old-subjects i)))
                   (patch-diff (and (not suppress-patch) (not same-patch)
                                    (let ((ngit-range-diff--context (or context 3)))
                                      (ngit-range-diff--patch-comparison
                                       repo left right paths color dual-color))))
                   (colored-line
                    (if (and color same-patch)
                        (concat "\033[33m" line "\033[m\n")
                      (if color
                          (format "\033[31m%d:  %s \033[m\033[33m%s\033[m\033[32m %d:  %s\033[m\033[33m %s\033[m\n"
                                  (1+ i) (ngit-abbrev repo (ngit--c-hex left) abbrev)
                                  (if same-patch "=" "!")
                                  (1+ j) (ngit-abbrev repo (ngit--c-hex right) abbrev)
                                  (aref old-subjects i))
                        (concat line "\n")))))
              (push colored-line out)
              (when (and patch-diff (not (string-empty-p patch-diff)))
                (push patch-diff out)))
          (unless left-only
            (let* ((commit (nth j new))
                   (line (format "-:  ------- > %d:  %s %s"
                                 (1+ j) (ngit-abbrev repo (ngit--c-hex commit) abbrev)
                                 (aref new-subjects j)))
                   (line (if color (concat "\033[32m" line "\033[m\n")
                           (concat line "\n"))))
              (push line out))))))
    (dotimes (i old-count)
      (when (and (not (aref used-old i)) (not right-only))
        (let* ((commit (nth i old))
               (line (format "%d:  %s < -:  ------- %s"
                             (1+ i) (ngit-abbrev repo (ngit--c-hex commit) abbrev)
                             (aref old-subjects i)))
               (line (if color (concat "\033[31m" line "\033[m\n")
                       (concat line "\n"))))
          (push line out))))
    (dolist (line (nreverse out)) (ngit--emit line))))

(defun ngit-range-diff--emit-comparison (&rest args)
  "Emit a patch comparison, allowing global matches at high factors."
  (if (> (or (nth 8 args) 60) 100)
      (apply #'ngit-range-diff--emit-comparison-unordered args)
    (apply #'ngit-range-diff--emit-comparison-ordered args)))

(defun ngit-cmd-range-diff (repo args)
  "Compare two patch ranges in REPO."
  (let* ((all-args (copy-sequence args))
         (ranges nil) (args (copy-sequence all-args))
        (paths nil)
        (creation-factor 60) (dual-color t) (left-only nil) (right-only nil)
        (notes nil) (suppress-patch nil) (context 3))
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "-h") (ngit-range-diff--usage t))
         ((member arg '("-s" "--no-patch")) (setq suppress-patch t))
         ((member arg '("-p" "--patch")) (setq suppress-patch nil))
         ((equal arg "-U"))
         ((string-match "\\`-U\\([0-9]+\\)\\'" arg)
          (setq context (string-to-number (match-string 1 arg))))
         ((equal arg "--")
          (setq paths args args nil))
         ((and (> (length arg) 1) (= (aref arg 0) ?-))
          (let* ((eq (string-search "=" arg))
                 (name (substring arg 0 eq))
                 (value (and eq (substring arg (1+ eq))))
                 (all '("--creation-factor" "--no-creation-factor" "--unified"
                        "--no-dual-color" "--dual-color" "--color" "--no-color"
                        "--notes" "--no-notes"
                        "--left-only" "--no-left-only" "--right-only"
                        "--no-right-only"))
                 (matches (if (member name all) (list name)
                            (seq-filter (lambda (option) (string-prefix-p name option)) all))))
            (unless (= (length matches) 1) (ngit--option-error "range-diff" arg ""))
            (setq name (car matches))
            (when (and (equal name "--creation-factor") (not value))
              (unless args (ngit--option-error "range-diff" arg ""))
              (setq value (pop args)))
            (when (and (equal name "--unified") (not value))
              (unless args (ngit--option-error "range-diff" arg ""))
              (setq value (pop args)))
            (when (and value (not (member name '("--creation-factor" "--unified" "--notes" "--color"))))
              (ngit--option-error "range-diff" arg ""))
            (pcase name
              ("--creation-factor"
               (unless (and (string-match-p "\\`[0-9]+\\'" value)
                            (<= 1 (string-to-number value) 999))
                 (ngit--die-with 129 "fatal: invalid creation factor: %s" value))
               (setq creation-factor (string-to-number value)))
              ("--unified"
               (unless (string-match-p "\\`[0-9]+\\'" value)
                 (ngit--option-error "range-diff" arg ""))
               (setq context (string-to-number value)))
              ("--no-creation-factor" (setq creation-factor 60))
              ("--no-dual-color" (setq dual-color nil))
              ("--dual-color" (setq dual-color t))
              ("--color")
              ("--no-color")
              ("--notes" (setq notes value))
              ("--no-notes" (setq notes nil))
              ("--left-only" (setq left-only t))
              ("--no-left-only" (setq left-only nil))
              ("--right-only" (setq right-only t))
              ("--no-right-only" (setq right-only nil))
              )))
         (t (push arg ranges)))))
    (setq ranges (nreverse ranges))
    (when (and left-only right-only)
      (ngit--die-with 255
                      "error: options '--left-only' and '--right-only' cannot be used together"))
    (when paths
      (setq paths (ngit-pathspec-items repo (if (stringp paths) (list paths) paths))))
    (ignore notes)
    (let ((color (ngit--diff-color repo all-args)))
    (pcase (length ranges)
      (1 (unless (string-match-p "\\.\\.\\." (car ranges))
           (ngit-range-diff--usage nil "fatal: need two commit ranges\n\n"))
         (let ((pair (ngit-range-diff--symmetric-ranges repo (car ranges))))
           (ngit-range-diff--emit-comparison repo (car pair) (cadr pair)
                                             paths color left-only right-only dual-color
                                             creation-factor suppress-patch context)))
      (2 (unless (and (string-match-p "\\.\\." (car ranges))
                      (string-match-p "\\.\\." (cadr ranges)))
           (let ((bad (seq-find
                       (lambda (spec)
                         (and (not (string-match-p "\\.\\." spec))
                              (not (ngit-rev-try repo spec))))
                       ranges)))
             (if bad
                 (ngit--die-with 128 "fatal: bad revision '%s'" bad)
               (ngit-range-diff--usage nil "fatal: need two commit ranges\n\n"))))
         (ngit-range-diff--emit-comparison
          repo (ngit-range-diff--range repo (car ranges))
          (ngit-range-diff--range repo (cadr ranges)) paths color left-only right-only dual-color
          creation-factor suppress-patch context t))
      (3 (ngit-range-diff--emit-comparison
          repo (list (ngit-range-diff--resolve repo (car ranges))
                     (ngit-range-diff--resolve repo (cadr ranges)))
          (list (ngit-range-diff--resolve repo (car ranges))
                (ngit-range-diff--resolve repo (caddr ranges)))
          paths color left-only right-only dual-color creation-factor suppress-patch context))
      (_ (ngit-range-diff--usage nil "fatal: need two commit ranges\n\n")))
    0)))

(provide 'ngit-range-diff)

;;; ngit-range-diff.el ends here
