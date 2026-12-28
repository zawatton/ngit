;;; ngit-blame-range.el --- optional blame range options -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-blame-range-option-p (argument option)
  "Return non-nil when ARGUMENT is an unambiguous prefix of OPTION."
  (and (string-prefix-p argument option)
       (>= (length argument) (length "--first-p"))))

(defvar ngit-blame--range-boundaries nil)

(defun ngit-blame-range-excluded (repo revision)
  "Return the commits reachable from REVISION, including REVISION itself."
  (let ((seen (make-hash-table :test 'equal)) (todo nil))
    (let ((hex (ngit-rev-try repo revision)))
      (unless hex (ngit--die "fatal: bad revision '%s'" revision))
      (let ((commit (ngit-peel repo hex 'commit t)))
        (unless commit (ngit--die "fatal: Non commit %s?" revision))
        (push (ngit-commit commit) todo)))
    (while todo
      (let* ((commit (pop todo)) (hex (ngit--c-hex commit)))
        (unless (gethash hex seen)
          (puthash hex t seen)
          (ngit-parse-commit-object repo commit)
          (setq todo (append (ngit--c-orig-parents commit) todo)))))
    seen))

(defun ngit-blame-range-split (repo revision)
  "Parse REVISION as A..B and return (B . boundary-table), or nil."
  (let ((dots (string-match "\\.\\." revision)))
    (when dots
      (let ((left (substring revision 0 dots))
            (right (substring revision (+ dots 2))))
        (when (or (string= left "") (string= right ""))
          (ngit--die "fatal: bad revision '%s'" revision))
        (cons right (ngit-blame-range-excluded repo left))))))

(provide 'ngit-blame-range)
;;; ngit-blame-range.el ends here
