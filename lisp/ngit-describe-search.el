;;; ngit-describe-search.el --- Describe commits by refs -*- lexical-binding: t; -*-

(require 'ngit-log)
(declare-function ngit-cmd-name-rev "ngit-describe" (repo args &optional describe-contains))
(declare-function ngit-cli-options--missing-option-value "ngit-cli-options" (command option))
(declare-function ngit-cli-options--option-error "ngit-cli-options" (command arg fmt &rest args))

(defun ngit-describe--tag (repo ref)
  "Return [COMMIT NAME ANNOTATED TAGGER-DATE OBJECT] for tag REF."
  (let* ((hex (nth 1 ref)) (obj (ngit-read-object repo (ngit-unhex hex))))
    (if (eq (car obj) 'tag)
        (let ((parsed (ngit-parse-commit (cdr obj))))
          (vector (ngit-peel repo hex nil)
                  (or (ngit-header parsed "tag") (substring (car ref) 10)) t
                  (nth 1 (ngit--split-ident (or (ngit-header parsed "tagger") ""))) hex))
      (vector hex (substring (car ref) 10) nil 0 hex))))

(defvar ngit-describe--peeled (make-hash-table :test 'equal)
  "Object name -> its peeled name, or nil when it is missing.
It is cleared for each run, so one entry also answers whether the object
exists.")

(defun ngit-describe--peel (repo hex)
  "Like `ngit-peel' to a non-tag, but read only tags; nil if HEX is missing.
Many refs name the same object, and the type of a packed one is known from
its entry headers, which also tell that it is there."
  (let ((known (gethash hex ngit-describe--peeled t)))
    (if (not (eq known t))
        known
      (let* ((bin (ngit-unhex hex))
             (type (or (ngit--packed-object-type repo bin 0)
                       (and (ngit-object-exists-p repo bin)
                            (car (ngit-read-object repo bin))))))
        (puthash hex
                 (cond ((eq type 'tag) (ngit-peel repo hex nil))
                       (type hex))
                 ngit-describe--peeled)))))

(defun ngit-describe--name (repo ref all matches excludes)
  (let* ((path (car ref))
         (tag (string-prefix-p "refs/tags/" path))
         (short (cond (tag (substring path 10))
                      ((string-prefix-p "refs/heads/" path) (substring path 11))
                      ((string-prefix-p "refs/remotes/" path) (substring path 13)))))
    (when (and (or tag all)
               (or (not (or matches excludes)) short)
               (or (not matches) (seq-some (lambda (p) (ngit-wildmatch p short)) matches))
               (not (seq-some (lambda (p) (ngit-wildmatch p short)) excludes)))
      (let* ((name (if all (substring path 5) short))
             (data (if tag
                       (and (ngit-object-exists-p repo (ngit-unhex (nth 1 ref)))
                            (ngit-describe--tag repo ref))
                     (vector (ngit-describe--peel repo (nth 1 ref)) name nil 0 (nth 1 ref))))
             (priority (cond ((and data (aref data 2)) 2) (tag 1) (t 0))))
        (when (and data (aref data 0))
          (vector (aref data 0) name priority (aref data 3)
                  (cond ((not (aref data 2)) name)
                        (all (concat "tags/" (aref data 1)))
                        (t (aref data 1))) nil))))))

(defun ngit-describe--push-parents (repo c queue marks bits first-parent)
  (let ((parents (ngit--c-orig-parents c)))
    (while parents
      (let* ((p (pop parents)) (old (gethash p marks)))
        (unless old
          (ngit-parse-commit-object repo p)
          (setq queue (ngit--insert-by-date p queue)))
        (puthash p (logior bits (or old 0)) marks)
        (when first-parent (setq parents nil)))))
  queue)

(defun ngit-describe--search (repo start known all tags maximum first-parent debug)
  (let ((marks (make-hash-table :test 'eq))
        ;; Without names (--always) there is nothing to search for.
        (queue (and (> (hash-table-count known) 0) (list start)))
        (seen 0) (number 0) (annotated nil) (candidates nil) (unannotated nil) gave-up)
    (ngit-parse-commit-object repo start)
    (puthash start 1 marks)
    (while (and queue (not gave-up))
      (let* ((c (pop queue)) (bits (gethash c marks))
             (name (gethash (ngit--c-hex c) known)))
        (setq seen (1+ seen))
        (when name
          (cond
           ((not (or tags all (= (aref name 2) 2))) (setq unannotated t))
           ((= number maximum) (setq gave-up c))
           (t
            (setq number (1+ number))
            (let ((bit (ash 1 number)))
              (push (vector name (1- seen) bit) candidates)
              (setq bits (logior bits bit))
              (puthash c bits marks))
            (when (= (aref name 2) 2) (setq annotated t)))))
        (unless gave-up
          (dolist (candidate candidates)
            (when (zerop (logand bits (aref candidate 2)))
              (aset candidate 1 (1+ (aref candidate 1)))))
          (if (and annotated (null queue)
                   (let ((depth (apply #'min (mapcar (lambda (x) (aref x 1)) candidates))))
                     (seq-every-p (lambda (x)
                                    (or (/= (aref x 1) depth)
                                        (/= 0 (logand bits (aref x 2)))))
                                  candidates)))
              (when debug
                (ngit-native-write-stderr (format "finished search at %s\n" (ngit--c-hex c))))
            (setq queue (ngit-describe--push-parents repo c queue marks bits first-parent))))))
    (setq candidates (cl-stable-sort (nreverse candidates)
                                     (lambda (a b) (< (aref a 1) (aref b 1)))))
    (when gave-up
      (setq seen (1- seen)))
    (when (and candidates gave-up)
      (let* ((best (car candidates)) (bit (aref best 2)))
        (setq queue (ngit--insert-by-date gave-up queue))
        (while queue
          (let* ((c (pop queue)) (bits (gethash c marks)))
            (setq seen (1+ seen))
            (if (zerop (logand bits bit))
                (aset best 1 (1+ (aref best 1)))
              (when (seq-every-p (lambda (p) (/= 0 (logand bit (gethash p marks)))) queue)
                (setq queue nil c nil)))
            (when c
              (setq queue (ngit-describe--push-parents repo c queue marks bits nil)))))))
    (when (and debug candidates)
      (dolist (candidate candidates)
        (let ((name (aref candidate 0)))
          (ngit-native-write-stderr
           (format " %-11s %8d %s\n" (aref ["head" "lightweight" "annotated"] (aref name 2))
                   (aref candidate 1) (ngit-refname-text (aref name 1))))))
      (ngit-native-write-stderr (format "traversed %d commits\n" seen))
      (when gave-up
        (ngit-native-write-stderr
         (format "more than %d tags found; listed %d most recent\ngave up search at %s\n"
                 maximum maximum (ngit--c-hex gave-up)))))
    (cons (car candidates) unannotated)))

(defun ngit-describe--emit (repo name hex depth abbrev suffix long)
  (let ((misnamed (not (equal (aref name 1) (aref name 4)))))
    (when (and misnamed (not (aref name 5)))
      (aset name 5 t)
      (ngit-native-write-stderr
       (format "warning: tag '%s' is externally known as '%s'\n"
               (ngit-refname-text (aref name 1))
               (ngit-refname-text (string-remove-prefix "tags/" (aref name 4))))))
    (ngit--emit (aref name 4)
                (if (or misnamed long)
                    (concat "-" (number-to-string depth) "-g"
                            (if (eq abbrev 0) hex (ngit-abbrev repo hex abbrev)))
                  "")
                suffix)))

(declare-function ngit-describe-blob-find "ngit-describe-blob" (repo hex))

(defun ngit-describe--commit (repo hex known tags all maximum first-parent debug
                              abbrev long always suffix)
  (let ((exact (gethash hex known)))
    (cond
     ((and exact (or tags all (= (aref exact 2) 2)))
      (ngit-describe--emit repo exact hex 0 abbrev suffix long))
     ((zerop maximum) (ngit--die "fatal: no tag exactly matches '%s'" hex))
     (t
      (when debug
        (ngit-native-write-stderr "No exact match on refs or tags, searching to describe\n"))
      (let* ((result (ngit-describe--search repo (ngit-commit hex) known all tags
                                            maximum first-parent debug))
             (best (car result)))
        (cond (best (ngit-describe--emit repo (aref best 0) hex (aref best 1)
                                         abbrev suffix (not (eq abbrev 0))))
              (always (ngit--emit (if (eq abbrev 0) hex (ngit-abbrev repo hex abbrev)) suffix))
              ((cdr result)
               (ngit--die "fatal: No annotated tags can describe '%s'.\nHowever, there were unannotated tags: try --tags." hex))
              (t (ngit--die "fatal: No tags can describe '%s'.\nTry --always, or create some tags." hex))))))))

(defun ngit-describe-run (repo args)
  ;; `cmd_describe' in builtin/describe.c (Git v2.47.3) delegates --contains
  ;; to name-rev, translating match/exclude patterns into ref filters.
  (catch 'ngit-describe-done
  (let ((tags nil) (all nil) (contains nil) (always nil) (long nil) (dirty nil) (broken nil)
        (abbrev nil) (revs nil) (matches nil) (excludes nil)
        (maximum 10) (first-parent nil) (debug nil)
        (known (make-hash-table :test 'equal)))
    (while args
      (let* ((a (pop args)) (v nil))
        (cond ((string= a "--tags") (setq tags t))
              ((string= a "--all") (setq all t))
              ((string= a "--no-all") (setq all nil))
              ((string= a "--no-tags") (setq tags nil))
              ((string= a "--no-contains") (setq contains nil))
              ((string= a "--no-always") (setq always nil))
              ((string= a "--no-long") (setq long nil))
              ((string= a "--no-dirty") (setq dirty nil))
              ((string= a "--no-broken") (setq broken nil))
              ((string= a "--broken") (setq broken "-broken"))
              ((string-prefix-p "--broken=" a) (setq broken (substring a 9)))
              ((string= a "--first-parent") (setq first-parent t))
              ((string= a "--no-first-parent") (setq first-parent nil))
              ((member a '("--exact-match" "--no-candidates")) (setq maximum 0))
              ((string= a "--no-exact-match") (setq maximum 10))
              ((string= a "--debug") (setq debug t))
              ((string= a "--no-debug") (setq debug nil))
              ((string= a "--no-match") (setq matches nil))
              ((string= a "--no-exclude") (setq excludes nil))
              ((ngit--option-stop-p a) (setq revs (append (reverse args) revs) args nil))
              ((setq v (ngit--log-opt-value a "--candidates" args))
               (unless (string-match-p "\\`[+-]?[0-9]+\\'" (car v))
                 (ngit--die-with 129 "error: option `candidates' expects a numerical value"))
               (setq maximum (min 31 (max 0 (string-to-number (car v)))) args (cdr v)))
              ((string= a "--contains") (setq contains t))
              ((string= a "--always") (setq always t))
              ((string= a "--long") (setq long t))
              ((string= a "--dirty") (setq dirty "-dirty"))
              ((string-prefix-p "--dirty=" a) (setq dirty (substring a 8)))
              ((and (member a '("--match" "--exclude" "--candidates")) (null args))
               (require 'ngit-cli-options)
               (ngit-cli-options--missing-option-value "describe" a))
              ((setq v (ngit--log-opt-value a "--match" args))
               (push (car v) matches) (setq args (cdr v)))
              ((setq v (ngit--log-opt-value a "--exclude" args))
               (push (car v) excludes) (setq args (cdr v)))
              ((string= a "--abbrev") (setq abbrev nil))
              ((string= a "--no-abbrev") (setq abbrev 0))
              ((string-prefix-p "--abbrev=" a)
               (let ((value (substring a 9)))
                 (unless (string-match-p "\\`[+-]?[0-9]+\\'" value)
                   (ngit--die-with 129 "error: option `abbrev' expects a numerical value"))
                 (let ((width (string-to-number value)))
                   (setq abbrev (if (zerop width) 0 (min ngit-hash-hex (max 4 width)))))))
              ((and (not (equal a "-")) (string-prefix-p "-" a))
               (require 'ngit-cli-options)
               (or (ngit-cli-options--option-error
                    "describe" a "unsupported describe option %s" a)
                   (ngit--die "unsupported describe option %s" a)))
              (t (push a revs)))))
    (when (and long (eq abbrev 0))
      (ngit--die "fatal: options '--long' and '--abbrev=0' cannot be used together"))
    (when contains
      (let ((name-args (list "--name-only" "--no-undefined" "--peel-tag")))
        (when always (push "--always" name-args))
        (unless all (push "--tags" name-args))
        (unless all
          (dolist (pattern (nreverse matches))
            (setq name-args (append name-args (list (concat "--refs=refs/tags/" pattern)))))
          (dolist (pattern (nreverse excludes))
            (setq name-args (append name-args (list (concat "--exclude=refs/tags/" pattern))))))
        (setq name-args (append name-args (if revs (nreverse revs) '("HEAD"))))
        (throw 'ngit-describe-done (ngit-cmd-name-rev repo name-args t))))
    (setq matches (mapcar #'ngit-refname-bytes matches)
          excludes (mapcar #'ngit-refname-bytes excludes))
    (clrhash ngit-describe--peeled)
    (dolist (r (ngit-list-refs repo (unless all "refs/tags/")))
      (let* ((name (ngit-describe--name repo r all matches excludes))
             (hex (and name (aref name 0)))
             (old (and hex (gethash hex known))))
        (when (and name (or (null old) (> (aref name 2) (aref old 2))
                            (and (= (aref name 2) 2) (= (aref old 2) 2)
                                 (> (aref name 3) (aref old 3)))))
          (puthash hex name known))))
    (when (and (zerop (hash-table-count known)) (not always))
      (ngit--die "fatal: No names found, cannot describe anything."))
    (when (and dirty revs)
      (ngit--die "fatal: option '--dirty' and commit-ishes cannot be used together"))
    (when (and broken revs)
      (ngit--die "fatal: option '--broken' and commit-ishes cannot be used together"))
    (let ((suffix
           (if (or dirty broken)
               (condition-case err
                   (if (or (ngit-wt-changes repo nil t)
                           (ngit-diff-tree-index repo (ngit--tree-of repo "HEAD")))
                       (or dirty "-dirty")
                     "")
                 (error (if broken broken (signal (car err) (cdr err)))))
             "")))
      (dolist (rev (if revs (nreverse revs) '("HEAD")))
        (when debug (ngit-native-write-stderr (format "describe %s\n" rev)))
        (let* ((raw (or (ngit-rev-try repo rev)
                        (ngit--die "fatal: Not a valid object name %s" rev)))
               (hex (ngit-rev-lookup-commit repo raw t)))
          (cond
           (hex (ngit-describe--commit repo hex known tags all maximum first-parent
                                       debug abbrev long always suffix))
           ((eq (car (ngit-rev-read repo raw)) 'blob)
            (require 'ngit-describe-blob)
            (let ((found (ngit-describe-blob-find repo raw)))
              (when found
                (ngit-describe--commit repo (car found) known tags all maximum
                                       first-parent debug abbrev long always "")
                (ngit--emit ":" (cdr found)))))
           (t (ngit--die "fatal: %s is neither a commit nor blob" rev)))
          (ngit--emit "\n"))))

    0)))


(provide 'ngit-describe-search)
