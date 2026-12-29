;;; ngit-diagnostics.el --- bugreport and diagnose commands -*- lexical-binding: t; -*-

;;; Commentary:

;; diagnose writes a zip archive with facts about the program, the machine and
;; the object store, and with --mode=all the small files of the git directory.
;; bugreport writes a form to fill in, followed by facts about the system.

;;; Code:

(require 'ngit-version)
(require 'ngit-config)
(require 'ngit-store)

(declare-function ngit-archive-zip "ngit-archive-zip" (write stamp commit level entries))
(declare-function ngit-editor-run "ngit-editor" (repo file))

(defvar ngit--invocation-directory)

(defconst ngit-diagnostics--hooks
  '("applypatch-msg" "commit-msg" "fsmonitor-watchman" "p4-changelist" "p4-post-changelist"
    "p4-pre-submit" "p4-prepare-changelist" "post-applypatch" "post-checkout" "post-commit"
    "post-index-change" "post-merge" "post-receive" "post-rewrite" "post-update"
    "pre-applypatch" "pre-auto-gc" "pre-commit" "pre-merge-commit" "pre-push" "pre-rebase"
    "pre-receive" "prepare-commit-msg" "proc-receive" "push-to-checkout" "reference-transaction"
    "sendemail-validate" "update")
  "The hooks bugreport looks for.")

(defconst ngit-diagnostics--form
  "Thank you for filling out a Git bug report!
Please answer the following questions to help us understand your issue.

What did you do before the bug happened? (Steps to reproduce your issue)

What did you expect to happen? (Expected behavior)

What happened instead? (Actual behavior)

What's different between what you expected and what actually happened?

Anything else you want to add:

Please review the rest of the bug report below.
You can delete any lines you don't wish to share.
")

;;;; Facts

(defun ngit-diagnostics--top (repo)
  "The directory git works from: the top of the work tree of REPO, if any."
  (file-name-as-directory (expand-file-name (or (and repo (ngit-repo-toplevel repo)) default-directory))))

(defun ngit-diagnostics--command-line (program &rest args)
  "The first line PROGRAM prints when run with ARGS, or nil."
  (when (executable-find program)
    (with-temp-buffer
      (when (eql 0 (apply #'call-process program nil t nil args))
        (car (split-string (buffer-string) "\n" t))))))

(defun ngit-diagnostics--version ()
  "The version text with the facts about the build."
  (let ((zlib (ngit-version--zlib-version))
        (curl (ngit-diagnostics--command-line "curl" "--version")))
    (concat "git version " ngit-version-string "\n"
            "cpu: " (ngit-version--cpu) "\n"
            "no commit associated with this build\n"
            (format "sizeof-long: %d\nsizeof-size_t: %d\n"
                    (ngit-version--long-size) (ngit-version--pointer-size))
            "shell-path: " (if (eq system-type 'windows-nt) "sh" "/bin/sh") "\n"
            (if (and curl (string-match "\\`curl \\([0-9.]+\\)" curl))
                (concat "libcurl: " (match-string 1 curl) "\n") "")
            (if (and (stringp zlib) (not (string= zlib ""))) (concat "zlib: " zlib "\n") ""))))

(defun ngit-diagnostics--mount-flags (device)
  "The flags statvfs gives for the file system mounted at DEVICE's place."
  (let ((flags 0))
    (when (file-readable-p "/proc/mounts")
      (dolist (line (split-string (with-temp-buffer (insert-file-contents-literally "/proc/mounts")
                                                    (buffer-string)) "\n" t))
        (let ((fields (split-string line " ")))
          ;; The last mount at a place is the one in use.
          (when (equal (nth 1 fields) device)
            (setq flags 0)
            (dolist (option (split-string (nth 3 fields) ","))
              (setq flags (logior flags (or (cdr (assoc option '(("ro" . 1) ("nosuid" . 2) ("nodev" . 4)
                                                                 ("noexec" . 8) ("sync" . 16) ("mand" . 64)
                                                                 ("noatime" . 1024) ("nodiratime" . 2048)
                                                                 ("relatime" . 4096)))) 0))))))))
    flags))

(defun ngit-diagnostics--size (bytes)
  "BYTES for a reader."
  (cond ((> bytes (ash 1 30)) (ngit-diagnostics--scaled bytes 30 "GiB"))
        ((> bytes (ash 1 20)) (ngit-diagnostics--scaled bytes 20 "MiB"))
        ((> bytes (ash 1 10)) (ngit-diagnostics--scaled bytes 10 "KiB"))
        (t (format "%d byte%s" bytes (if (= bytes 1) "" "s")))))

(defun ngit-diagnostics--scaled (bytes shift unit)
  (format "%d.%02d %s" (ash bytes (- shift))
          (/ (* 100 (logand bytes (1- (ash 1 shift)))) (ash 1 shift)) unit))

(defun ngit-diagnostics--space (directory)
  "The line about the free space for DIRECTORY, or nothing when unknown."
  (let* ((out (with-temp-buffer
                (and (executable-find "df")
                     (eql 0 (call-process "df" nil t nil "-Pk" directory))
                     (buffer-string))))
         (line (nth 1 (split-string (or out "") "\n" t))))
    (if (and line (string-match "[ \t]+[0-9]+[ \t]+[0-9]+[ \t]+\\([0-9]+\\)[ \t]+[-0-9]+%?[ \t]+\\(/.*\\)\\'" line))
        (let ((free (* 1024 (string-to-number (match-string 1 line)))) (mount (match-string 2 line)))
          (format "Available space on '%s': %s (mount flags 0x%x)\n" directory
                  (ngit-diagnostics--size free) (ngit-diagnostics--mount-flags mount)))
      "")))

(defun ngit-diagnostics--summary (repo)
  "What diagnose tells about the program and REPO, which may be nil."
  (let ((top (and repo (ngit-repo-toplevel repo))))
    (concat "Collecting diagnostic info\n\n" (ngit-diagnostics--version)
            "Repository root: " (if top (directory-file-name (expand-file-name top)) "(null)") "\n"
            (ngit-diagnostics--space (directory-file-name (ngit-diagnostics--top repo))))))

(defun ngit-diagnostics--stores (repo)
  "The object directories of REPO as (SHOWN-NAME . PATH)."
  (when repo
    (let ((own (directory-file-name (expand-file-name "objects" (ngit-repo-commondir repo))))
          (here (ngit-diagnostics--top repo)))
      (cons (cons (if (string-prefix-p here own) (substring own (length here)) own) own)
            (mapcar (lambda (store)
                      (let ((path (directory-file-name (ngit--objects-dir store)))) (cons path path)))
                    (ngit--repo-alternates repo))))))

(defun ngit-diagnostics--packs (repo)
  "The names and sizes of the pack files of REPO."
  (mapconcat
   (lambda (store)
     (let ((directory (expand-file-name "pack" (cdr store))))
       (concat "Contents of " (car store) ":\n"
               (if (not (file-directory-p directory)) ""
                 (mapconcat (lambda (name)
                              (format "%-70s %16d\n" name
                                      (nth 7 (file-attributes (expand-file-name name directory)))))
                            (directory-files directory nil "\\`[^.]") "")))))
   (ngit-diagnostics--stores repo) ""))

(defun ngit-diagnostics--loose (repo)
  "The counts of the loose objects of REPO."
  (mapconcat
   (lambda (store)
     (let ((total 0) (out nil))
       (dolist (fan (and (file-directory-p (cdr store))
                         (directory-files (cdr store) nil "\\`[0-9a-f][0-9a-f]\\'")))
         (let ((count (length (directory-files (expand-file-name fan (cdr store)) nil "\\`[0-9a-f]+\\'"))))
           (when (> count 0) (push (format "%s : %7d files\n" fan count) out))
           (setq total (+ total count))))
       (concat "Object directory stats for " (cdr store) ":\n" (apply #'concat (nreverse out))
               (format "Total: %d loose objects" total))))
   (seq-take (ngit-diagnostics--stores repo) 1) ""))

;;;; Archive

(defun ngit-diagnostics--files (root name recursive)
  "The files of directory NAME in ROOT as names in ROOT, with RECURSIVE all."
  (let ((directory (expand-file-name name root)) (out nil))
    (when (file-directory-p directory)
      (dolist (one (directory-files directory nil "\\`\\([^.]\\|\\.[^.]\\|\\.\\..\\)"))
        (let ((path (concat name "/" one)))
          (cond ((file-symlink-p (expand-file-name path root)))
                ((file-regular-p (expand-file-name path root)) (push path out))
                ((and recursive (file-directory-p (expand-file-name path root)))
                 (setq out (append (reverse (ngit-diagnostics--files root path t)) out)))))))
    (nreverse out)))

(defun ngit-diagnostics--read (path)
  "The bytes of the file PATH."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (buffer-string)))

(defun ngit-diagnostics--archive (repo path mode)
  "Write the archive PATH about REPO, with the files MODE asks for."
  (require 'ngit-archive-zip)
  (let* ((summary (ngit-diagnostics--summary repo)) (parts nil)
         (members (list (cons "diagnostics.log" summary)
                        (cons "packs-local.txt" (ngit-diagnostics--packs repo))
                        (cons "objects-local.txt" (ngit-diagnostics--loose repo)))))
    (ngit--emit summary)
    (when (and repo (equal mode "all"))
      (let ((root (expand-file-name (ngit-repo-commondir repo))))
        (dolist (one '(("." . nil) ("hooks" . nil) ("info" . nil) ("logs" . t) ("objects/info" . nil)))
          (dolist (name (ngit-diagnostics--files root (car one) (cdr one)))
            (setq name (string-remove-prefix "./" name))
            (setq members (append members (list (cons (concat ".git/" name)
                                                      (ngit-diagnostics--read (expand-file-name name root))))))))))
    (make-directory (file-name-directory path) t)
    (ngit-archive-zip (lambda (bytes) (push bytes parts)) (floor (float-time)) nil 6
                      (lambda (emit)
                        (dolist (member members) (funcall emit (car member) #o100644 nil (cdr member)))))
    (ngit-write-file path (apply #'concat (nreverse parts)))))

(defun ngit-diagnostics--create (repo path shown mode)
  "Write the archive PATH, called SHOWN, about REPO for MODE."
  (unless (equal mode "none")
    (ngit-diagnostics--archive repo path mode)
    (ngit--flush)
    (ngit-native-write-stderr
     (format "\nDiagnostics complete.\nAll of the gathered info is captured in '%s'\n" shown))))

;;;; Commands

(defun ngit-diagnostics--parse (command args)
  "Read ARGS of COMMAND; return (DIRECTORY SUFFIX MODE)."
  (let* ((report (equal command "bugreport")) (directory nil) (suffix "%Y-%m-%d-%H%M")
         (mode (if report "none" "stats")))
    (while args
      (let* ((arg (pop args)) (equal (and (string-prefix-p "--" arg) (string-search "=" arg)))
             (name (if equal (substring arg 0 equal) arg))
             (value (cond (equal (substring arg (1+ equal)))
                          ((string-match-p "\\`-[os]." arg)
                           (setq name (substring arg 0 2))
                           (substring arg 2))))
             (needed (lambda () (or value (pop args) (ngit--option-missing command name)))))
        (cond
         ((equal arg "-h") (ngit--option-help command))
         ((equal arg "--"))
         ((member name '("-o" "--output-directory")) (setq directory (funcall needed)))
         ((equal name "--no-output-directory") (setq directory nil))
         ((member name '("-s" "--suffix")) (setq suffix (funcall needed)))
         ((equal name "--no-suffix") (setq suffix nil))
         ((and report (equal name "--no-diagnose")) (setq mode "none"))
         ((or (and report (equal name "--diagnose")) (and (not report) (equal name "--mode")))
          (setq mode (if report (or value "stats") (funcall needed)))
          (unless (member mode '("stats" "all"))
            (ngit--die-with 129 "error: invalid %s value '%s'" name mode)))
         ((string-prefix-p "-" arg)
          (ngit--option-error command arg "error: unknown option `%s'"
                              (string-remove-prefix "-" (string-remove-prefix "-" arg))))
         (report
          (ngit-native-write-stderr
           (concat "error: unknown argument `" arg "'\n"
                   "usage: git bugreport [(-o | --output-directory) <path>]\n"
                   "              [(-s | --suffix) <format> | --no-suffix]\n"
                   "              [--diagnose[=<mode>]]\n"))
          (ngit--die-with 129 "")))))
    (list directory suffix mode)))

(defun ngit-diagnostics--place (repo options stem ending)
  "The file of REPO for STEM and ENDING under OPTIONS, as (PATH . SHOWN)."
  (let* ((from (file-name-as-directory (or ngit--invocation-directory default-directory)))
         (top (ngit-diagnostics--top repo))
         (directory (nth 0 options)) (suffix (nth 1 options))
         (name (concat (if (member directory '(nil "")) "" (file-name-as-directory directory)) stem
                       (if suffix (concat "-" (format-time-string suffix)) "") ending)))
    (cons (expand-file-name name from)
          (if (or (file-name-absolute-p name) (not (string-prefix-p top from))) name
            (concat (substring from (length top)) name)))))

(defun ngit-cmd-diagnose (repo args)
  "Write an archive with facts about REPO as ARGS say."
  (let* ((options (ngit-diagnostics--parse "diagnose" args))
         (place (ngit-diagnostics--place repo options "git-diagnostics" ".zip")))
    (ngit-diagnostics--create repo (car place) (cdr place) (nth 2 options))
    0))

(defun ngit-cmd-bugreport (repo args)
  "Write a form for a bug report about REPO as ARGS say."
  (let* ((options (ngit-diagnostics--parse "bugreport" args))
         (place (ngit-diagnostics--place repo options "git-bugreport" ".txt"))
         (archive (ngit-diagnostics--place repo options "git-diagnostics" ".zip"))
         (uname (ngit-diagnostics--command-line "uname" "-srvm"))
         (shell (getenv "SHELL")))
    (make-directory (file-name-directory (car place)) t)
    (ngit-diagnostics--create repo (car archive) (cdr archive) (nth 2 options))
    (when (file-exists-p (car place))
      (ngit--die "fatal: unable to create '%s': File exists" (cdr place)))
    (ngit-write-file
     (car place)
     (concat ngit-diagnostics--form
             "\n\n[System Info]\ngit version:\n" (ngit-diagnostics--version)
             "uname: " (or uname (format "%s" system-type)) "\n"
             "compiler info: no compiler information available\n"
             "libc info: no libc information available\n"
             "$SHELL (typically, interactive shell): " (or shell "<unset>") "\n"
             "\n\n[Enabled Hooks]\n"
             (if (null repo) "not run from a git repository - no hooks to show\n"
               (mapconcat (lambda (name) (if (ngit-hook-exists-p repo name) (concat name "\n") ""))
                          ngit-diagnostics--hooks ""))))
    (ngit-native-write-stderr (format "Created new report at '%s'.\n" (cdr place)))
    (require 'ngit-editor)
    (if (= 0 (ngit-editor-run repo (car place))) 0 1)))

(provide 'ngit-diagnostics)
;;; ngit-diagnostics.el ends here
