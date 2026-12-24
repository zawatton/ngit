;;; ngit-status-v2.el --- porcelain v2 status output -*- lexical-binding: t; -*-

(require 'ngit-status)

(defun ngit-status-v2--unmerged-sub (repo path stages stat)
  "Return the submodule field of the unmerged PATH with STAGES and lstat STAT."
  (let ((ours (aref stages 2))
        (directory (and stat (= (ngit-wt-mode stat) ngit-mode-tree))))
    (if (not (or directory
                 (seq-some (lambda (n)
                             (and (aref stages n)
                                  (= (aref (aref stages n) 2) ngit-mode-gitlink)))
                           '(1 2 3))))
        "N..."
      ;; The work tree is compared with our side only.
      (let ((flags (and ours directory
                        (cdr (ngit-submodule-state repo path (aref ours 1))))))
        (unless (and ours (= (aref ours 2) ngit-mode-gitlink))
          (setq flags (and (memq 'new-commits flags) '(new-commits))))
        (concat "S" (if (memq 'new-commits flags) "C" ".")
                (if (memq 'modified flags) "M" ".")
                (if (memq 'untracked flags) "U" "."))))))

(defun ngit--status-v2 (repo st &optional zero show-branch show-ab show-stash)
  "Emit porcelain v2 records; ZERO selects NUL separators and branch flags control headers."
  (let ((staged (make-hash-table :test 'equal))
        (unstaged (make-hash-table :test 'equal)) (paths nil)
        (entries (ngit-index-entries repo)) (zero-oid (make-string 40 ?0))
        (eol (if zero "\0" "\n")))
    (when show-branch
      (let* ((branch (plist-get st :branch)) (head (plist-get st :head))
             (up (and branch (ngit--status-upstream repo branch)))
             (theirs (and up (ngit-resolve-ref repo up)))
             (ours (and head (ngit-unhex head))))
        (ngit--emit "# branch.oid " (or head "(initial)") eol
                    "# branch.head " (or branch "(detached)") eol)
        (when up (ngit--emit "# branch.upstream " (ngit-shorten-ref repo up) eol))
        (when (and up theirs ours)
          ;; wt_porcelain_v2_print_tracking reports unknown counts in quick mode.
          (let ((ab (ngit--status-tracking-counts repo ours (ngit-unhex theirs) (not show-ab))))
            (ngit--emit (if (eq ab 'different) "# branch.ab +? -?"
                          (format "# branch.ab +%d -%d" (car ab) (cdr ab)))
                        eol)))))
    ;; wt_porcelain_v2_print_stash emits this after branch headers, before rows.
    (when show-stash
      (let ((count (length (ngit--status-stash-log repo))))
        (when (> count 0) (ngit--emit (format "# stash %d" count) eol))))
    (dolist (c (plist-get st :staged))
      (puthash (aref c 0) c staged) (push (aref c 0) paths))
    (dolist (c (plist-get st :unstaged))
      (puthash (aref c 0) c unstaged) (push (aref c 0) paths))
    (dolist (path (sort (delete-dups paths) #'string<))
      (let* ((x (gethash path staged)) (y (gethash path unstaged))
             (e (ngit-index-lookup entries path))
             (ita (and e (memq 'ita (aref e 5))))
             (hm (if ita 0 (if x (aref x 2) (if e (aref e 2) 0))))
             (im (if ita 0 (if e (aref e 2) 0)))
             (wm (if y (aref y 4) im))
             (hb (unless ita (if x (aref x 3) (and e (aref e 1)))))
             (ib (and e (not ita) (aref e 1)))
             (old (or (and x (aref x 8)) (and y (aref y 8))))
             (flags (and y (aref y 6)))
             (sub (if (or (= im ngit-mode-gitlink) (= hm ngit-mode-gitlink))
                      (concat "S" (if (and (listp flags) (memq 'new-commits flags)) "C" ".")
                              (if (and (listp flags) (memq 'modified flags)) "M" ".")
                              (if (and (listp flags) (memq 'untracked flags)) "U" ".")) "N...")))
        (ngit--emit (if old "2 " "1 ")
                    (string (if x (aref x 1) ?.) (if ita ?A (if y (aref y 1) ?.)))
                    " " sub " " (ngit--octal6 hm) " " (ngit--octal6 im) " " (ngit--octal6 wm)
                    " " (if hb (ngit-hex hb) zero-oid) " " (if ib (ngit-hex ib) zero-oid) " "
                    (if old (let ((rename (if (and x (aref x 8)) x y)))
                              (concat (string (aref rename 1)) (number-to-string (ngit-similarity-percent rename)) " ")) "")
                    (if zero path (ngit-quote-path (ngit--status-path path)))
                    ;; wt_porcelain_v2_print_changed_entry uses NUL between rename paths.
                    (if old (concat (if zero "\0" "\t") (if zero old (ngit-quote-path (ngit--status-path old)))) "") eol)))
    (dolist (c (plist-get st :unmerged))
      (let* ((g (aref c 6)) (path (aref c 0)) (stat (ngit-wt-lstat path))
             (xy (aref [nil "DD" "AU" "UD" "UA" "DU" "AA" "UU"] (ngit-index-stage-mask g))))
        (ngit--emit "u " xy " " (ngit-status-v2--unmerged-sub repo path g stat))
        (dolist (stage '(1 2 3))
          (ngit--emit " " (ngit--octal6 (if (aref g stage) (aref (aref g stage) 2) 0))))
        (ngit--emit " " (ngit--octal6
                          (cond ((not stat) 0)
                                ;; A directory is a gitlink to the index.
                                ((= (ngit-wt-mode stat) ngit-mode-tree) ngit-mode-gitlink)
                                (t (ngit-wt-mode stat)))))
        (dolist (stage '(1 2 3))
          (ngit--emit " " (if (aref g stage) (ngit-hex (aref (aref g stage) 1)) zero-oid)))
        (ngit--emit " " (if zero path (ngit-quote-path (ngit--status-path path))) eol)))
    (dolist (p (plist-get st :untracked)) (ngit--emit "? " (if zero p (ngit-quote-path (ngit--status-path p))) eol))
    (dolist (p (plist-get st :ignored)) (ngit--emit "! " (if zero p (ngit-quote-path (ngit--status-path p))) eol))))

(provide 'ngit-status-v2)
