;;; ngit-mktag.el --- Validate and write annotated tag objects -*- lexical-binding: t; -*-

(require 'ngit-write)
(eval-when-compile (require 'subr-x))

(declare-function ngit--valid-branch-name-p "ngit-branch" (name &optional existing))

(defun ngit-mktag--report (repo strict id text &optional warning)
  (let ((level (ngit-config-get repo (concat "fsck." (downcase id)))))
    (unless (equal level "ignore")
      (let ((fatal (or strict (not (or (equal level "warn") (and warning (null level)))))))
        (ngit-native-write-stderr
         (format "%s: tag input does not pass fsck: %s: %s\n"
                 (if fatal "error" "warning") id text))
        (when fatal (ngit--die "fatal: tag on stdin did not pass our strict fsck check"))))))

(defun ngit-mktag--required (repo strict lines label id)
  (let* ((prefix (concat label " "))
         (line (car lines)))
    (unless (and line (string-prefix-p prefix line))
      (ngit-mktag--report repo strict id
                         (format "invalid format - expected '%s' line" label))
      (ngit--die "fatal: tag on stdin did not pass our strict fsck check"))
    (substring line (length prefix))))

(defun ngit-mktag--identity-error (ident)
  (let* ((open (string-search "<" ident))
         (early-close (string-search ">" ident))
         (close (and open (string-search ">" ident (1+ open))))
         (date (and close (substring ident (1+ close)))))
    (cond
     ((and early-close (or (not open) (< early-close open))) '("badName" . "bad name"))
     ((not open) '("missingEmail" . "missing email"))
     ((or (= open 0) (/= (aref ident (1- open)) ?\s))
      '("missingSpaceBeforeEmail" . "missing space before email"))
     ((or (null close) (string-search "<" (substring ident (1+ open) close)))
      '("badEmail" . "bad email"))
     ((not (string-prefix-p " " date)) '("missingSpaceBeforeDate" . "missing space before date"))
     ((string-match-p "\\` 0[0-9]" date) '("zeroPaddedDate" . "zero-padded date"))
     ((not (string-match "\\` [0-9]+ " date)) '("badDate" . "bad date"))
     ((not (string-match-p "\\`[+-][0-9]\\{4\\}\\'" (substring date (match-end 0))))
      '("badTimezone" . "bad time zone")))))

(defun ngit-mktag--validate (repo strict data)
  (let* ((end (string-search "\n\n" data))
         (header (if end (substring data 0 (1+ end)) data))
         (lines (split-string header "\n"))
         (nul (string-search "\0" header))
         (case-fold-search nil))
    (when nul
      (ngit-mktag--report repo strict "nulInHeader"
                         (format "unterminated header: NUL at offset %d" nul))
      (ngit--die "fatal: tag on stdin did not pass our strict fsck check"))
    (unless (and (> (length header) 0) (string-suffix-p "\n" header))
      (ngit-mktag--report repo strict "unterminatedHeader" "unterminated header")
      (ngit--die "fatal: tag on stdin did not pass our strict fsck check"))
    (let* ((hex (ngit-mktag--required repo strict lines "object" "missingObject"))
           (type (ngit-mktag--required repo strict (cdr lines) "type" "missingType"))
           (tag (ngit-mktag--required repo strict (cddr lines) "tag" "missingTag"))
           (ident (nth 3 lines)))
      (unless (string-match-p "\\`[0-9a-fA-F]\\{40\\}\\'" hex)
        (ngit-mktag--report repo strict "badObjectSha1" "invalid 'object' line format - bad sha1")
        (ngit--die "fatal: tag on stdin did not pass our strict fsck check"))
      (unless (member type '("blob" "tree" "commit" "tag"))
        (ngit-mktag--report repo strict "badType" "invalid 'type' value")
        (ngit--die "fatal: tag on stdin did not pass our strict fsck check"))
      (require 'ngit-branch)
      (unless (ngit--valid-branch-name-p (concat "refs/tags/" tag) t)
        (ngit-mktag--report repo strict "badTagName" (concat "invalid 'tag' name: " tag) t))
      (if (not (and ident (string-prefix-p "tagger " ident)))
          (ngit-mktag--report repo strict "missingTaggerEntry"
                             "invalid format - expected 'tagger' line" t)
        (let ((problem (ngit-mktag--identity-error (substring ident 7))))
          (when problem
            (ngit-mktag--report repo strict (car problem)
                               (concat "invalid author/committer line - " (cdr problem)))))
        (when (and (nth 4 lines) (not (equal (nth 4 lines) "")))
          (ngit-mktag--report repo strict "extraHeaderEntry"
                             "invalid format - extra header(s) after 'tagger'" t)))
      (let ((actual (car (ngit-rev-read repo (downcase hex)))))
        (unless actual (ngit--die "fatal: could not read tagged object '%s'" hex))
        (unless (equal type (symbol-name actual))
          (ngit--die "fatal: object '%s' tagged as '%s', but is a '%s' type" hex type actual))))))

(defun ngit-cmd-mktag (repo args)
  (let ((strict t) stop)
    (dolist (arg args)
      (unless stop
        (pcase arg
          ("--strict" (setq strict t))
          ("--no-strict" (setq strict nil))
          ("-h" (ngit--option-help "mktag"))
          ((or "--" "--end-of-options") (setq stop t))
          ((pred (lambda (a) (and (not (equal a "-")) (string-prefix-p "-" a))))
           (ngit--option-error "mktag" arg "error: unknown option `%s'"
                              (string-remove-prefix "--" arg))))))
    (let ((data (ngit-native-read-stdin)))
      (ngit-mktag--validate repo strict data)
      (ngit--emit (ngit-hex (ngit-write-object repo "tag" data)) "\n"))
    0))

(provide 'ngit-mktag)
