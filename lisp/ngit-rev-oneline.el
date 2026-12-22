;;; ngit-rev-oneline.el --- :/TEXT and REV^{/TEXT} revisions -*- lexical-binding: t; -*-

;;; Commentary:

;; object-name.c's get_oid_oneline: the commit whose message matches a POSIX
;; extended regexp, searched from some starting commits.  `:/TEXT' starts
;; from every ref and HEAD (handle_one_ref, sorted by date), REV^{/TEXT} from
;; REV.  A leading `!-' negates the match, `!!' stands for a literal `!',
;; and any other `!' is reserved (no match).  The walk is git's: the starting
;; list is reversed when it is copied, and each popped commit's unseen
;; parents are inserted by date (pop_most_recent_commit).

;;; Code:

(require 'ngit-log)
(require 'ngit-ere)

(defconst ngit-rev-oneline--seen (ash 1 20) "git's ONELINE_SEEN flag.")

(defun ngit-rev-oneline--message (repo c)
  "The text of commit C after its header, up to any NUL, or nil."
  (let* ((data (ngit--c-data (ngit-parse-commit-object repo c)))
         (start (string-search "\n\n" data)))
    (when start
      (substring data (+ start 2) (string-search "\0" data (+ start 2))))))

(defun ngit-rev-oneline (repo pattern starts)
  "The hex of the first commit from STARTS whose message matches PATTERN.
STARTS is the commit list in git's order; nil when nothing matches or
PATTERN is invalid, as get_oid_oneline returns -1."
  (let ((negative nil) (valid t) (re nil))
    (when (string-prefix-p "!" pattern)
      (setq pattern (substring pattern 1))
      (cond ((string-prefix-p "-" pattern)
             (setq pattern (substring pattern 1) negative t))
            ((not (string-prefix-p "!" pattern)) (setq valid nil))))
    (setq re (and valid (condition-case nil (ngit-ere-compile pattern t)
                          (ngit-ere-error nil))))
    (when re
      (let ((copy nil) (marked nil) (found nil))
        (dolist (c starts)
          (ngit--set c ngit-rev-oneline--seen)
          (push c marked)
          (push c copy))
        (while (and copy (not found))
          (let ((c (pop copy)))
            ;; pop_most_recent_commit.
            (dolist (p (ngit--c-parents (ngit-parse-commit-object repo c)))
              (ngit-parse-commit-object repo p)
              (unless (ngit--has p ngit-rev-oneline--seen)
                (ngit--set p ngit-rev-oneline--seen)
                (push p marked)
                (setq copy (ngit--insert-by-date p copy))))
            (let ((message (ngit-rev-oneline--message repo c)))
              (when (if negative
                        (not (and message (ngit-ere-search re message)))
                      (and message (ngit-ere-search re message)))
                (setq found (ngit--c-hex c))))))
        (dolist (c marked) (ngit--clear c ngit-rev-oneline--seen))
        found))))

(defun ngit-rev-oneline--ref-commit (repo hex)
  "The commit HEX names after peeling tags, or nil (handle_one_ref)."
  (let ((obj (ngit-read-object repo (ngit-unhex hex))))
    (while (eq (car obj) 'tag)
      (setq hex (ngit-header (ngit-parse-commit (cdr obj)) "object")
            obj (ngit-read-object repo (ngit-unhex hex))))
    (and (eq (car obj) 'commit) (ngit-commit hex))))

(defun ngit-rev-oneline-all (repo pattern)
  "Resolve :/PATTERN: search from every ref and HEAD; the hex or nil."
  (let ((list nil))
    (dolist (r (ngit-list-refs repo "refs/"))
      (let ((c (ignore-errors (ngit-rev-oneline--ref-commit repo (nth 1 r)))))
        (when c (push c list))))
    (let* ((head (ngit-resolve-ref repo "HEAD"))
           (c (and head (ignore-errors (ngit-rev-oneline--ref-commit repo head)))))
      (when c (push c list)))
    (dolist (c list) (ngit-parse-commit-object repo c))
    ;; commit_list_sort_by_date is stable; the copy then reverses it.
    (ngit-rev-oneline repo pattern (ngit--sort-by-date list))))

(provide 'ngit-rev-oneline)

;;; ngit-rev-oneline.el ends here
