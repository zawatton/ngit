;;; ngit-blame-range.el --- revision ranges and colors for blame -*- lexical-binding: t; -*-

;;; Commentary:

;; What `blame' needs only for a range of revisions, for --reverse,
;; --first-parent, -S and dates, and for colored output.

;;; Code:

(defvar ngit-blame--limits)
(defvar ngit-blame--reversed)
(defvar ngit--rv-repo)
(defvar ngit--rv-limited)
(defvar ngit--rv-commits)
(defvar ngit--rv-first-parent)
(defvar ngit--rv-max-age)
(defvar ngit--rv-min-age)
(defvar ngit--rv-no-walk)

;;;; Revisions

(defun ngit-blame-range-pending (repo revisions)
  "Return the commits REVISIONS name in REPO as (COMMIT FLAGS NAME)."
  (let ((out nil) (ngit--rv-repo repo))
    (dolist (rev revisions)
      (let* ((found (ngit--handle-revision repo rev 0 nil))
             (dots (string-search ".." rev))
             (names (if (and dots (> dots 0))
                        (list (string-remove-prefix "." (substring rev (+ dots 2)))
                              (substring rev 0 dots))
                      (list (string-remove-prefix "^" rev)))))
        (when (eq found 'not-a-rev)
          (when (seq-every-p (lambda (name) (ngit-rev-try repo name)) names)
            (dolist (name (reverse names))
              (unless (ngit-peel repo (ngit-rev-try repo name) 'commit t)
                (ngit--die "fatal: Non commit %s?" name))))
          (ngit--die "fatal: bad revision '%s'" rev))
        (unless found (ngit--die "fatal: Non commit %s?" (car names)))
        (let ((fresh nil))
          (dolist (entry found)
            (let ((name (or (pop names) rev)))
              (push (list (car entry) (cdr entry) (if (string= name "") "HEAD" name))
                    fresh)))
          (setq out (append out fresh)))))
    out))

(defun ngit-blame-range-final (pending reverse)
  "Return the entry of PENDING to blame, or nil for the work tree.
With REVERSE it is the one excluded commit."
  (let ((found nil) (out nil))
    ;; A commit excluded once is excluded by all its names.
    (dolist (entry pending)
      (when (/= 0 (logand (nth 1 entry) ngit-uninteresting))
        (push (car entry) out)))
    (dolist (entry pending)
      (when (eq (and reverse t) (and (memq (car entry) out) t))
        (when found
          (if reverse
              (ngit--die "fatal: More than one commit to dig up from, %s and %s?"
                         (nth 2 entry) (nth 2 found))
            (ngit--die "fatal: More than one commit to dig from %s and %s?"
                       (nth 2 entry) (nth 2 found))))
        (setq found entry)))
    found))

(defun ngit-blame-range-reverse-start (repo pending)
  "Return PENDING for --reverse in REPO: one commit alone means up to HEAD."
  (if (or (/= (length pending) 1)
          (/= 0 (logand (nth 1 (car pending)) ngit-uninteresting)))
      pending
    (let ((head (ngit-rev-try repo "HEAD")))
      (if (null head) pending
        (list (list (caar pending) (logior ngit-uninteresting ngit-bottom)
                    (nth 2 (car pending)))
              (list (ngit-commit (ngit-peel repo head 'commit t)) 0 "HEAD"))))))

(defun ngit-blame-range-walk (repo pending start first-parent since until reverse)
  "Set the limits of blame in REPO from PENDING and the commit START.
FIRST-PARENT, SINCE, UNTIL and REVERSE are the options of those names."
  (let ((children (and reverse (make-hash-table :test 'equal)))
        (ngit--rv-commits nil) (ngit--rv-limited t) (ngit--rv-no-walk nil)
        (ngit--rv-first-parent first-parent)
        (ngit--rv-max-age since) (ngit--rv-min-age until))
    (if (and reverse first-parent)
        (let* ((last (ngit-blame-range-final pending nil))
               (c (or (car last)
                      (ngit--die "fatal: --reverse and --first-parent together require specified latest commit"))))
          (ngit-parse-commit-object repo c)
          (while (and (not (eq c start)) (ngit--c-orig-parents c))
            (let ((parent (car (ngit--c-orig-parents c))))
              (puthash (ngit--c-hex parent) (list c) children)
              (ngit-parse-commit-object repo parent)
              (setq c parent)))
          (unless (eq c start)
            (ngit--die "fatal: --reverse --first-parent together require range along first-parent chain"))
          (ngit--set start ngit-uninteresting))
      (when (or reverse since until
                (seq-some (lambda (entry) (/= 0 (logand (nth 1 entry) ngit-uninteresting)))
                          pending))
        (ngit-walk-prepare
         repo (append (mapcar (lambda (entry) (cons (car entry) (nth 1 entry))) pending)
                      (unless (or reverse (assq start pending)) (list (cons start 0)))))
        (when reverse
          ;; The oldest child comes first.
          (dolist (c ngit--rv-commits)
            (dolist (parent (ngit--c-orig-parents c))
              (push c (gethash (ngit--c-hex parent) children)))))))
    (setq ngit-blame--reversed (and reverse t)
          ngit-blame--limits (vector first-parent since children))))

(defun ngit-blame-range-parents (repo origin)
  "Return the commits that may have given ORIGIN its lines.
Mark ORIGIN when it lies on the boundary of the range."
  (let* ((c (aref origin 0)) (limits ngit-blame--limits)
         (since (aref limits 1)) (children (aref limits 2)))
    (ngit-parse-commit-object repo c)
    (when (or (ngit--has c ngit-uninteresting)
              (and (not children) since (< (ngit--c-date c) since)))
      (aset origin 5 t))
    (cond (children (gethash (ngit--c-hex c) children))
          ((aref origin 5)
           (dolist (p (ngit--c-orig-parents c))
             (ngit--set p ngit-uninteresting))
           nil)
          ((aref limits 0) (seq-take (ngit--c-orig-parents c) 1))
          (t (ngit--c-orig-parents c)))))

(defun ngit-blame-range-grafts (repo file)
  "Replace the parents of commits of REPO as FILE, of blame -S, says."
  (unless (file-readable-p file)
    (ngit--die "fatal: reading graft file '%s' failed: %s" file
               (if (file-exists-p file) "Permission denied" "No such file or directory")))
  (dolist (line (split-string (with-temp-buffer
                                (set-buffer-multibyte nil)
                                (insert-file-contents-literally file)
                                (buffer-string))
                              "\n" t))
    (unless (string-prefix-p "#" line)
      (let ((names (split-string line "[ \t\r]+" t)))
        (if (seq-some (lambda (name) (not (ngit-hex-p name ngit-hash-hex))) names)
            (ngit-native-write-stderr (format "error: bad graft data: %s\n" line))
          (when names
            (let ((c (ngit-commit (car names)))
                  (parents (mapcar #'ngit-commit (cdr names))))
              (ngit-parse-commit-object repo c)
              (aset c 2 parents)
              (aset c 11 parents))))))))

;;;; Colors

(defun ngit-blame-range-coloring (repo)
  "Return the coloring blame.coloring asks for in REPO, or nil."
  (let ((value (ngit-config-get repo "blame.coloring")))
    (cond ((member value '(nil "none")) nil)
          ((string= value "repeatedLines") 'lines)
          ((string= value "highlightRecent") 'age)
          (t (ngit-native-write-stderr
              (format "warning: invalid value for 'blame.coloring': '%s'\n" value))
             nil))))

(defun ngit-blame-range-repeated (repo)
  "Return the color of repeated lines in REPO."
  (require 'ngit-diff-palette)
  (let* ((name "color.blame.repeatedLines") (value (ngit-config-get repo name))
         (color (and value (ngit-diff-palette-parse value))))
    (when (and value (not (stringp color)))
      (ngit-native-write-stderr
       (format "error: invalid color value: %s\nwarning: invalid value for '%s': '%s'\n"
               value name value)))
    (if (and (stringp color) (not (string= color ""))) color "\e[36m")))

(defun ngit-blame-range-ages (repo)
  "Return color.blame.highlightRecent of REPO as (LIMIT . COLOR) conses.
The last LIMIT is nil."
  (require 'ngit-diff-palette)
  (require 'ngit-date)
  (let ((fields (split-string (or (ngit-config-get repo "color.blame.highlightRecent")
                                  "blue,12 month ago,white,1 month ago,red")
                              ","))
        (out nil))
    (when (= (% (length fields) 2) 0) (setq out 'date))
    (let ((rest fields) (ages nil))
      (while rest
        (let ((color (ngit-diff-palette-parse (car rest))))
          (unless (stringp color)
            (ngit--die "error: invalid color value: %s\nfatal: expecting a color: %s"
                       (car rest) (car rest)))
          (push (cons (and (cdr rest) (ngit--parse-approxidate (cadr rest))) color) ages)
          (setq rest (cddr rest))))
      (when (eq out 'date) (ngit--die "fatal: must end with a color"))
      (nreverse ages))))

(defun ngit-blame-range-age-color (ages time)
  "Return the color of AGES for a line written at TIME."
  (while (and (cdr ages) (> time (caar ages)))
    (setq ages (cdr ages)))
  (cdar ages))

(provide 'ngit-blame-range)
;;; ngit-blame-range.el ends here
