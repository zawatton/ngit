;;; ngit-quiltimport.el --- quiltimport command for ngit -*- lexical-binding: t; -*-

;; Commit the patches of a quilt series one by one.  Unlike `am' this keeps
;; the message as it is, runs no hooks and leaves a failure where it is.

;;; Code:

(require 'ngit-mailinfo)
(require 'ngit-patch-mode)
(require 'ngit-write)
(require 'ngit-worktree-shape)

(defconst ngit-quiltimport--usage
  (concat "usage: git quiltimport [options]\n\n"
          "    -n, --[no-]dry-run    dry run\n"
          "    --[no-]author ...     author name and email address for patches without any\n"
          "    --[no-]patches ...    path to the quilt patches\n"
          "    --[no-]series ...     path to the quilt series file\n"
          "    --[no-]keep-non-patch Pass -b to git mailinfo\n\n"))

(defun ngit-quiltimport--stop (status &optional text)
  "Print TEXT as a line, if any, and exit with STATUS."
  (when text (ngit--emit text "\n"))
  (ngit--die-with status ""))

(defun ngit-quiltimport--wrong (fmt name)
  "Report option NAME with FMT and the usage."
  (ngit-native-write-stderr (concat (format fmt name) "\n" ngit-quiltimport--usage))
  (ngit--die-with 129 ""))

(defun ngit-quiltimport--help (status)
  "Print the usage and exit with STATUS."
  (ngit--emit ngit-quiltimport--usage)
  (ngit--die-with status ""))

(defun ngit-quiltimport--long (arg)
  "Read long option ARG as (NAME . VALUE); a negated one ends the command."
  (let* ((names '("dry-run" "author" "patches" "series" "keep-non-patch"))
         (equal-at (string-search "=" arg)) (given (substring arg 2 equal-at))
         (value (and equal-at (substring arg (1+ equal-at))))
         (all (append names (mapcar (lambda (one) (concat "no-" one)) names)))
         (found (if (member given all) (list given)
                  (seq-filter (lambda (one) (string-prefix-p given one)) all)))
         (name (car found)))
    (cond ((null found) (ngit-quiltimport--wrong "error: unknown option `%s'" (substring arg 2)))
          ((cdr found)
           (ngit--die-with 129 "error: ambiguous option: %s (could be --%s or --%s)"
                           given (car found) (cadr found)))
          ((and value (or (string-prefix-p "no-" name) (member name '("dry-run" "keep-non-patch"))))
           (ngit--die-with 129 "error: option `%s' takes no value" name))
          ((string-prefix-p "no-" name) (ngit-quiltimport--help 1)))
    (cons name value)))

(defun ngit-quiltimport--options (args)
  "Read ARGS as an alist of option names and values."
  (let ((options nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((string= arg "--") (setq args nil))
         ((string-prefix-p "--" arg)
          (let ((one (ngit-quiltimport--long arg)))
            (when (and (not (cdr one)) (member (car one) '("author" "patches" "series")))
              (unless args (ngit--die-with 129 "error: option `%s' requires a value" (car one)))
              (setcdr one (pop args)))
            (push one options)))
         ((and (string-prefix-p "-" arg) (> (length arg) 1))
          (dolist (c (string-to-list (substring arg 1)))
            (cond ((= c ?n) (push (list "dry-run") options))
                  ((= c ?h) (ngit-quiltimport--help 129))
                  (t (ngit-quiltimport--wrong "error: unknown switch `%s'" (char-to-string c)))))))))
    options))

(defun ngit-quiltimport--author (text)
  "Split TEXT, \"Name <email>\", as (NAME . EMAIL); nil when it is not one."
  (and text (string-match "\\`\\(.*[^ ]\\) *<\\([^>]+\\)>[^>]*\\'" text)
       (cons (string-trim-left (match-string 1 text) " +") (match-string 2 text))))

(defun ngit-quiltimport--series (file)
  "The (NAME LEVEL REST) of the lines of series FILE that name a patch.
A last line without its end does not count, and a backslash quotes."
  (delq nil
        (mapcar
         (lambda (line)
           (let ((words nil) (word nil) (i 0) (size (length line)))
             (while (< i size)
               (let ((c (aref line i)))
                 (cond ((and (memq c '(?\s ?\t)) (< (length words) 2))
                        (when word (push (concat (nreverse word)) words) (setq word nil)))
                       ((and (= c ?\\) (< (1+ i) size))
                        (setq i (1+ i)) (push (aref line i) word))
                       ((or word (not (memq c '(?\s ?\t)))) (push c word))))
               (setq i (1+ i)))
             (when word (push (string-trim-right (concat (nreverse word)) "[ \t]+") words))
             (setq words (nreverse words))
             (and words (not (string-prefix-p "#" (car words))) words)))
         (butlast (split-string (ngit--read-file file) "\n")))))

(defun ngit-quiltimport--ask (name message)
  "Ask for the author of patch NAME, showing MESSAGE."
  (let ((author nil))
    (while (not author)
      (ngit--flush)
      (ngit-native-write-stderr (format "No author found in %s\n" name))
      (ngit--emit "---\n" message "Author: ")
      ;; git asks for ever when its input has ended.
      (let ((line (or (ngit-patch-mode--read-line)
                      (ngit-quiltimport--stop 1 ""))))
        (ngit--emit line "\n")
        (setq author (ngit-quiltimport--author line))))
    author))

(defun ngit-quiltimport--apply (repo patch level)
  "Apply the file PATCH with LEVEL to the index and the work tree, or exit."
  (let ((status (condition-case stop
                    (ngit-cmd-apply repo (append '("--index" "-C1") (and level (list level)) (list patch)))
                  (ngit-fatal
                   (unless (string-empty-p (nth 1 stop))
                     (ngit-native-write-stderr (concat (string-remove-suffix "\n" (nth 1 stop)) "\n")))
                   1))))
    (unless (memq status '(0 nil)) (ngit--die-with 4 ""))))

(defun ngit-quiltimport--commit (repo head name author date message)
  "Commit the index over HEAD for patch NAME by AUTHOR at DATE with MESSAGE."
  (unless head (ngit--die-with 4 "fatal: not a valid object name HEAD"))
  (let* ((process-environment (copy-sequence process-environment))
         (index (ngit-read-index repo)) (root (or (ngit-ct-root index) (ngit-ct-new)))
         (tree (ngit-ct-update repo root (aref index 0))))
    (setenv "GIT_AUTHOR_NAME" (car author))
    (setenv "GIT_AUTHOR_EMAIL" (cdr author))
    (setenv "GIT_AUTHOR_DATE" date)
    (when (ngit--byte-pos message 0 0)
      (ngit--die-with 4 "error: a NUL byte in commit log message not allowed."))
    (let* ((committer (ngit-ident repo "COMMITTER"))
           (new (ngit-hex (ngit-write-object
                           repo "commit"
                           (ngit-i18n-commit-object
                            repo (concat "tree " (ngit-hex tree) "\nparent " head "\nauthor " (ngit-ident repo "AUTHOR")
                                         "\ncommitter " committer "\n\n" message))))))
      (condition-case stop
          (ngit-update-head repo new nil committer (concat "quiltimport: " name))
        (ngit-fatal
         (ngit--die-with 4 "fatal: update_ref failed for ref 'HEAD': %s"
                         (string-remove-prefix "fatal: " (nth 1 stop)))))
      new)))

(defun ngit-quiltimport--patch (repo folder dir entry options head)
  "Import the patch of series ENTRY in FOLDER, keeping files in DIR.
Return the new head, or HEAD in a dry run."
  (let* ((name (car entry)) (text (ngit--read-file (concat folder "/" name)))
         (file (concat dir "/patch"))
         (quoted-cr (ngit-config-get repo "mailinfo.quotedcr"))
         (level (nth 1 entry)))
    (ngit--emit name "\n")
    (dolist (one '("/msg" "/patch" "/info")) (ngit-write-file (concat dir one) ""))
    (when (string-empty-p text)
      (ngit--die-with 3 "error: empty patch: '%s'" file))
    (let* ((info (ngit-mailinfo text (ngit-config-bool repo "mailinfo.scissors" nil)
                                (and quoted-cr (intern quoted-cr))
                                (and (assoc "keep-non-patch" options) 'brackets)))
           (author (cons (or (aref info 0) "") (or (aref info 1) "")))
           (subject (or (aref info 2) "")) (message (aref info 4)))
      (when (aref info 7) (ngit--die-with 3 ""))
      (ngit-write-file (concat dir "/msg") message)
      (ngit-write-file file (aref info 5))
      (ngit-write-file (concat dir "/info")
                       (concat (mapconcat (lambda (one)
                                            (let ((value (aref info (cdr one))))
                                              (if value (concat (car one) ": " value "\n") "")))
                                          '(("Author" . 0) ("Email" . 1) ("Subject" . 2) ("Date" . 3)) "")
                               "\n"))
      (when (string-empty-p (aref info 5))
        (ngit-quiltimport--stop 1 "Patch is empty.  Was it split wrong?"))
      (when (equal author '("" . ""))
        (setq author (or (ngit-quiltimport--author (cdr (assoc "author" options)))
                         (ngit-quiltimport--ask name message))))
      (when (string-empty-p subject)
        (setq subject (if (and (> (length name) 5) (string-suffix-p "patch" name))
                          (substring name 0 -6)
                        name)))
      (if (assoc "dry-run" options) head
        (ngit-quiltimport--apply repo file level)
        (ngit-quiltimport--commit repo head name author (or (aref info 3) "")
                                  (concat subject "\n\n" message))))))

(defun ngit-cmd-quiltimport (repo args)
  "Import the patches named in a quilt series."
  (let* ((options (ngit-quiltimport--options args))
         (author (cdr (assoc "author" options)))
         (set (lambda (name) (let ((value (getenv name))) (and value (not (string= value "")) value))))
         (folder (or (cdr (assoc "patches" options)) (funcall set "QUILT_PATCHES") "patches"))
         (series (or (cdr (assoc "series" options)) (funcall set "QUILT_SERIES")
                     (concat folder "/series")))
         (top (ngit-repo-toplevel repo)) (dir (expand-file-name "rebase-apply" (ngit-repo-gitdir repo)))
         (head nil))
    (when (and top (not (string= (file-name-as-directory (file-truename top))
                                 (file-name-as-directory (file-truename default-directory)))))
      (ngit--die-with 1 "You need to run this command from the toplevel of the working tree."))
    (unless (or (not author) (string-empty-p author) (ngit-quiltimport--author author))
      (ngit--die-with 1 "malformed --author parameter"))
    (unless (file-directory-p folder)
      (ngit-quiltimport--stop 1 (format "The \"%s\" directory does not exist." folder)))
    (unless (file-exists-p series)
      (ngit-quiltimport--stop 1 (format "The \"%s\" file does not exist." series)))
    (when (file-exists-p dir)
      (ngit--die-with 2 "mkdir: cannot create directory '%s': File exists" dir))
    (make-directory dir)
    (setq head (ngit-resolve-ref repo "HEAD"))
    (unless head
      (ngit-native-write-stderr
       (concat "fatal: ambiguous argument 'HEAD': unknown revision or path not in the working tree.\n"
               "Use '--' to separate paths from revisions, like this:\n"
               "'git <command> [<revision>...] -- [<file>...]'\n")))
    (dolist (entry (ngit-quiltimport--series series))
      (let ((level (nth 1 entry)) (rest (nth 2 entry)))
        (cond ((or (null level) (string-prefix-p "#" level)) (setq level nil))
              ((not (string-prefix-p "-p" level))
               (ngit--emit "unable to parse patch level, ignoring it.\n")
               (setq level nil)))
        (when (and rest (not (string-prefix-p "#" rest)))
          (ngit-quiltimport--stop 1 (concat "trailing garbage found in series file: " rest)))
        (if (file-regular-p (concat folder "/" (car entry)))
            (setq head (ngit-quiltimport--patch repo folder dir (list (car entry) level) options head))
          (ngit--emit (car entry) " doesn't exist. Skipping.\n"))))
    (ngit-worktree-delete-directory dir)
    0))

(provide 'ngit-quiltimport)
;;; ngit-quiltimport.el ends here
