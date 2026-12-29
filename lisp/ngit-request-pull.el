;;; ngit-request-pull.el --- request-pull command -*- lexical-binding: t; -*-

;;; Commentary:

;; A text that asks somebody to pull: from where, what is new there, and the
;; changes since the newest commit both sides have.

;;; Code:

(require 'ngit-rev)
(require 'ngit-log)

(declare-function ngit-cmd-ls-remote "ngit-transport" (repo args))
(declare-function ngit-check-ref-format--valid-p "ngit-check-ref-format" (name onelevel pattern))
(declare-function ngit-cmd-show "ngit-show" (repo args))
(declare-function ngit-cmd-diff "ngit-diff" (repo args))
(declare-function ngit-shortlog-run "ngit-shortlog" (repo args))

(defconst ngit-request-pull--rule (concat (make-string 64 ?-) "\n"))

(defun ngit-request-pull--output (function &rest args)
  "What FUNCTION with ARGS prints; an error message goes to the terminal."
  (condition-case err
      (ngit--collect-output (lambda () (apply function args)) (lambda (parts) (apply #'concat parts)))
    (ngit-fatal (ngit-native-write-stderr (concat (cadr err) "\n")) "")))

(defun ngit-request-pull--commit (repo name)
  "The commit NAME stands for in REPO, or nil."
  (ngit-rev-try repo (concat name "^0")))

(defun ngit-request-pull--head (repo name)
  "The ref or object that NAME stands for in REPO.
Several refs give one text that names nothing."
  (let ((value (or (ngit-read-ref repo name) "")))
    (or (and (string-prefix-p "ref: " value) (substring value 5))
        (progn
          (unless (ngit-check-ref-format--valid-p name t nil)
            (ngit-native-write-stderr (format "fatal: No such ref: %s\n" name)))
          (let ((refs (seq-filter (lambda (ref)
                                    (and (string-match-p "\\`refs/\\(?:heads\\|tags\\)/" ref)
                                         (string-suffix-p (concat "/" name) (concat "/" ref))))
                                  (mapcar #'car (ngit-list-refs repo)))))
            (and refs (mapconcat #'identity refs "\n"))))
        (ngit-rev-try repo name)
        (ngit--die-with 1 "fatal: Not a valid revision: %s" name))))

(defun ngit-request-pull--there (listing name hex)
  "Find NAME in LISTING, the refs of the other side.
Return (OBJECT . REF), REF being nil unless it is at the commit HEX."
  (let ((object nil) (found nil))
    (dolist (line (split-string listing "\n" t))
      (when (string-match "\\`\\([^ \t]+\\)[ \t]+\\([^^]+\\)\\(.*\\)\\'" line)
        (let ((sha (match-string 1 line)) (ref (match-string 2 line)) (peeled (not (equal (match-string 3 line) ""))))
          (when (equal sha name) (setq object sha found sha))
          (when (string-suffix-p (concat "/" name) (concat "/" ref))
            (unless peeled (setq object sha))
            (when (equal sha hex) (setq found ref))))))
    (cons (or object hex) found)))

(defun ngit-cmd-request-pull (repo args)
  "Print a request to pull from REPO as ARGS say."
  (let ((patch nil) (names nil) (literal nil))
    (while args
      (let ((arg (pop args)))
        (cond (literal (push arg names))
              ((equal arg "--") (setq literal t))
              ((equal arg "-h") (ngit--option-help "request-pull"))
              ((equal arg "-p") (setq patch t))
              ((and (string-prefix-p "-" arg) (not (equal arg "-")))
               (ngit--option-error "request-pull" arg "error: unknown option `%s'"
                                   (string-remove-prefix "-" (string-remove-prefix "-" arg))))
              (t (push arg names)))))
    (setq names (nreverse names))
    (when (or (member (nth 0 names) '(nil "")) (member (nth 1 names) '(nil "")))
      (require 'ngit-cli-usage)
      (ngit--emit (ngit-cli--usage-text "request-pull"))
      (ngit--die-with 1 ""))
    (require 'ngit-transport)
    (require 'ngit-check-ref-format)
    (require 'ngit-show)
    (require 'ngit-shortlog)
    (let* ((start (nth 0 names)) (url (nth 1 names)) (end (or (nth 2 names) "")) (status 0)
           (base (or (ngit-request-pull--commit repo start)
                     (ngit--die-with 1 "fatal: Not a valid revision: %s" start)))
           (colon (string-search ":" end))
           (local (if (string-match ":[^:]*\\'" end) (substring end 0 (match-beginning 0)) end))
           (local (if (equal local "") "HEAD" local))
           (remote (if colon (substring end (1+ colon)) end))
           (shown (string-remove-prefix "heads/" (string-remove-prefix "refs/" remote)))
           (wanted (if (equal remote "") "HEAD" remote))
           (head (ngit-request-pull--head repo local))
           (tip (or (ngit-request-pull--commit repo head)
                    (ngit--die-with 1 "fatal: Ambiguous revision: %s" local)))
           (object (ngit-rev-try repo head))
           (branch (string-remove-prefix "refs/heads/" head))
           (description (ngit-config-get repo (concat "branch." branch ".description")))
           (since (or (car (ngit-merge-bases repo (ngit-commit base) (list (ngit-commit tip))))
                      (ngit--die-with 1 "fatal: No commits in common between %s and %s" start head)))
           (since (ngit--c-hex since))
           (there (ngit-request-pull--there
                   (ngit-with-other-repo ; the other side can use another hash
                     (ngit-request-pull--output #'ngit-cmd-ls-remote repo (list url))) wanted tip))
           (problem (cond ((null (cdr there)) (format "No match for commit %s found at %s" tip url))
                          ((not (equal object (car there)))
                           (format "%s found at %s but points to a different object" head url)))))
      (when problem
        (ngit-native-write-stderr (format "warn: %s\nwarn: Are you sure you pushed '%s' there?\n" problem wanted))
        (setq status 1))
      (when (equal (cdr there) (concat "refs/tags/" shown)) (setq shown (concat "tags/" shown)))
      (dolist (part
               (list (ngit-request-pull--output
                      #'ngit-cmd-show repo
                      (list "-s" "--format=The following changes since commit %H:%n%n  %s (%ci)%n%nare available in the Git repository at:%n" since))
                     (concat "  " (string-trim-right
                                   (ngit-request-pull--output #'ngit-cmd-ls-remote repo (list "--get-url" url)) "\n")
                             " " shown "\n")
                     (ngit-request-pull--output
                      #'ngit-cmd-show repo
                      (list "-s" "--format=%nfor you to fetch changes up to %H:%n%n  %s (%ci)%n" tip))
                     ngit-request-pull--rule))
        (ngit--emit part))
      (let ((data (ngit-rev-read repo object)))
        (when (eq (car data) 'tag)
          (let* ((text (substring (cdr data) (+ 2 (or (string-search "\n\n" (cdr data)) (- (length (cdr data)) 2)))))
                 (signature (string-match "^-----BEGIN \\(?:PGP\\|SSH\\|SIGNED\\) " text)))
            (ngit--emit (if signature (substring text 0 signature) text)
                        "\n" ngit-request-pull--rule))))
      (when description
        (ngit--emit "(from the branch description for " branch " local branch)\n\n"
                    description "\n" ngit-request-pull--rule))
      (ngit-shortlog-run repo (list (concat "^" base) tip))
      (ngit-cmd-diff repo (append '("-M" "--stat" "--summary") (and patch '("-p")) (list (concat since ".." tip))))
      status)))

(provide 'ngit-request-pull)
;;; ngit-request-pull.el ends here
