;;; ngit-mergetool.el --- merge conflict tools -*- lexical-binding: t; -*-

;;; Commentary:

;; Cold command module for `mergetool'.  It reads unmerged index stages and
;; delegates the selected configured command to the existing process layer.

;;; Code:

(require 'ngit-index)
(require 'ngit-diff)
(require 'ngit-write)

(defconst ngit-mergetool--tools
  '("araxis" "bc" "bc3" "bc4" "codecompare" "deltawalker" "diffmerge"
    "diffuse" "ecmerge" "emerge" "examdiff" "guiffy" "gvimdiff" "gvimdiff1"
    "gvimdiff2" "gvimdiff3" "kdiff3" "meld" "nvimdiff" "nvimdiff1" "nvimdiff2"
    "nvimdiff3" "opendiff" "p4merge" "smerge" "tkdiff" "tortoisemerge"
    "vimdiff" "vimdiff1" "vimdiff2" "vimdiff3" "vscode"))

(defun ngit-mergetool--unmerged (repo)
  "Return (PATH . STAGES) for every unmerged index group in REPO."
  (let ((entries (ngit-index-entries repo)) (position 0) (result nil))
    (while (< position (length entries))
      (let* ((group (ngit-index-group entries position))
             (stages (cdr group)))
        (when (> (ngit-index-stage-mask stages) 0)
          (push (cons (aref (aref entries position) 0) stages) result))
        (setq position (car group))))
    (nreverse result)))

(defun ngit-mergetool--stage-file (repo path suffix entry files)
  "Materialize ENTRY at PATH with SUFFIX; return the file and updated FILES."
  (if (not entry)
      (cons "/dev/null" files)
    (let* ((temporary-prefix
            (expand-file-name
             (concat (decode-coding-string path 'utf-8) "_" suffix "_")
             (ngit-repo-toplevel repo)))
           (file (make-temp-file temporary-prefix))
           (data (ngit--diff-blob repo (aref entry 2) (aref entry 1))))
      (ngit-write-file file data)
      (cons file (cons file files)))))

(defun ngit-mergetool--run-one (repo path stages command keep-backup keep-temporaries)
  "Run COMMAND for PATH with conflict STAGES; return command status."
  (require 'ngit-diff-helper)
  (let* ((top (file-name-as-directory (expand-file-name (ngit-repo-toplevel repo))))
         (merged (expand-file-name (decode-coding-string path 'utf-8) top))
         (files nil)
         (local-entry (aref stages 2)) (base-entry (aref stages 1))
         (remote-entry (aref stages 3))
         (local-result (ngit-mergetool--stage-file repo path "LOCAL" local-entry files))
         (base-result (ngit-mergetool--stage-file repo path "BASE" base-entry (cdr local-result)))
         (remote-result (ngit-mergetool--stage-file repo path "REMOTE" remote-entry (cdr base-result)))
         (local (car local-result)) (base (car base-result)) (remote (car remote-result))
         (command-result nil) (backup (concat merged ".orig")))
    (unwind-protect
        (progn
          (setq files (cdr remote-result))
          (when (and keep-backup (file-exists-p merged) (not (file-exists-p backup)))
            (copy-file merged backup))
          (setq command-result
                (ngit-diff-helper--run
                 repo command nil
                 (list (concat "LOCAL=" local) (concat "BASE=" base)
                       (concat "REMOTE=" remote) (concat "MERGED=" merged))))
          (unless (string= (cdr command-result) "") (princ (cdr command-result)))
          (car command-result))
      (unless keep-temporaries
        (dolist (file files)
          (when (file-exists-p file) (delete-file file)))))))

(defun ngit-cmd-mergetool (repo args)
  "Handle the configured mergetool command for unmerged paths in ARGS."
  (when (member "-h" args) (ngit--option-help "mergetool"))
  (let ((tool nil) (gui nil) (no-prompt nil) (paths nil) (order-file nil)
        (rest args))
    (while rest
      (let ((arg (pop rest)))
        (cond
         ((string-prefix-p "--tool=" arg) (setq tool (substring arg 7)))
         ((member arg '("-t" "--tool"))
          (unless rest (ngit--die "error: option '%s' requires a value" arg))
          (setq tool (pop rest)))
         ((member arg '("-g" "--gui")) (setq gui t))
         ((equal arg "--no-gui") (setq gui nil))
         ((member arg '("-y" "--no-prompt")) (setq no-prompt t))
         ((equal arg "--prompt") (setq no-prompt nil))
         ((string-prefix-p "-O" arg)
          (setq order-file (if (> (length arg) 2) (substring arg 2)
                             (if rest (pop rest) nil))))
         ((equal arg "--") (setq paths (append paths rest) rest nil))
         ((string-prefix-p "-" arg) (ngit--die "error: unknown option '%s'" arg))
         (t (push arg paths)))))
    (setq paths (nreverse paths))
    (let* ((name (or tool (and gui (ngit-config-get repo "merge.guitool"))
                     (ngit-config-get repo "merge.tool")))
           (command (and name (ngit-config-get repo (concat "mergetool." name ".cmd"))))
           (keep-backup (ngit-config-bool repo "mergetool.keepbackup" t))
           (keep-temporaries (ngit-config-bool repo "mergetool.keeptemporaries" nil))
           (conflicts (ngit-mergetool--unmerged repo)) (status 0))
      (unless (ngit-repo-toplevel repo)
        (ngit--die "fatal: this operation must be run in a work tree"))
      (unless command
        (ngit--die "The merge tool %s is not available as '%s'" (or name "") (or name "")))
      (when conflicts
        (princ "Merging:\n")
        (dolist (conflict conflicts)
          (when (or (null paths) (member (decode-coding-string (car conflict) 'utf-8) paths))
            (princ (format "%s\n" (decode-coding-string (car conflict) 'utf-8))))))
      (dolist (conflict conflicts)
        (when (or (null paths) (member (decode-coding-string (car conflict) 'utf-8) paths))
          (when (and (aref (cdr conflict) 1) (aref (cdr conflict) 2)
                     (aref (cdr conflict) 3))
            (princ (format "\nNormal merge conflict for '%s':\n  {local}: modified file\n  {remote}: modified file\n"
                           (decode-coding-string (car conflict) 'utf-8))))
          (unless no-prompt
            (ngit-native-write-stderr "error: mergetool prompt is not available yet\n")
            (setq status 1))
          (when no-prompt
            (let ((result (ngit-mergetool--run-one
                           repo (car conflict) (cdr conflict) command
                           keep-backup keep-temporaries)))
              (if (eq result 0)
                  (progn
                    (require 'ngit-add)
                    (ngit-cmd-add repo (list "--" (decode-coding-string (car conflict) 'utf-8))))
                (ngit-native-write-stderr
                 (format "merge of %s failed\n" (decode-coding-string (car conflict) 'utf-8)))
                (setq status (or result 1)))))))
      status)))

(provide 'ngit-mergetool)

;;; ngit-mergetool.el ends here
