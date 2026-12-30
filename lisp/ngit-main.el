;;; ngit-main.el --- command-line entry point for ngit -*- lexical-binding: t; -*-

;;; Commentary:

;; Usage: nelisp --load ngit-main.el -- COMMAND ARGS...
;; Exits with the command's status via `kill-emacs'.

;;; Code:

;; git.c handle_options() exits for a leading --version/-v (and the
;; version command) before command discovery: load only ngit-version.el.
;; This file runs as source on every invocation, so keep the check small;
;; --version after other global options goes through the normal dispatch.
(let ((argv (member "--" command-line-args)))
  (when (and (not (getenv "NGIT_MEMORY_BUDGET_MIB"))
             (member (nth 2 argv) '("@--version" "@-v" "@version")))
    (let ((dir (file-name-directory (or load-file-name buffer-file-name))))
      (setq load-path (cons dir load-path))
      (load (expand-file-name "ngit-version.el" dir) nil t)
      (kill-emacs (ngit-version-main
                   (mapcar (lambda (a) (substring a 1)) (nthcdr 3 argv)))))))

(defvar ngit-main--building-image nil)
(defvar ngit-main--image-elc nil)

(defconst ngit-main--lazy-modules
  '(("status-server" "ngit-status-watch" "ngit-status-session")
    ("credential" "ngit-cred")
    ("credential-cache" "ngit-credential-cache")
    ("credential-cache--daemon" "ngit-credential-cache-daemon")
    ("credential-store" "ngit-credential-store")
    ("http-backend" "ngit-http-backend")
    ("http-fetch" "ngit-http-fetch")
    ("init" "ngit-init")
    ("init-db" "ngit-init")
    ("stage" "ngit-add")
    ("fsck-objects" "ngit-objects" "ngit-pack" "ngit-fsck")
    ("column" "ngit-column")
    ("check-mailmap" "ngit-check-mailmap" "ngit-mailmap")
    ("for-each-repo" "ngit-for-each-repo")
    ("send-pack" "ngit-transport-kernel" "ngit-transport-delta" "ngit-transport-index" "ngit-transport-process" "ngit-negotiate" "ngit-transport" "ngit-send-pack")
    ("fetch-pack" "ngit-transport-kernel" "ngit-transport-delta" "ngit-transport-index" "ngit-transport-process" "ngit-negotiate" "ngit-transport" "ngit-fetch-pack")
    ("hook" "ngit-hook-command" "ngit-hook")
    ("request-pull" "ngit-request-pull")
    ("help" "ngit-help" "ngit-command-list")
    ("refs" "ngit-refs-command" "ngit-describe")
    ("diagnose" "ngit-diagnostics")
    ("bugreport" "ngit-diagnostics")
    ("sparse-checkout" "ngit-add" "ngit-checkout" "ngit-switch" "ngit-sparse" "ngit-config-edit" "ngit-sparse-cmd")
    ("remote" "ngit-rename" "ngit-log" "ngit-branch" "ngit-remote")
    ("clone" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-objects" "ngit-pack" "ngit-transport-kernel" "ngit-transport-delta" "ngit-transport-index" "ngit-transport-checkout" "ngit-remote" "ngit-transport-process" "ngit-negotiate" "ngit-transport")
    ("fetch" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-objects" "ngit-pack" "ngit-transport-kernel" "ngit-transport-delta" "ngit-transport-index" "ngit-transport-checkout" "ngit-remote" "ngit-transport-process" "ngit-negotiate" "ngit-transport")
    ("ls-remote" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-objects" "ngit-pack" "ngit-transport-kernel" "ngit-transport-delta" "ngit-transport-index" "ngit-transport-checkout" "ngit-remote" "ngit-transport-process" "ngit-negotiate" "ngit-transport")
    ("push" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-objects" "ngit-pack" "ngit-transport-kernel" "ngit-transport-delta" "ngit-transport-index" "ngit-transport-checkout" "ngit-remote" "ngit-transport-process" "ngit-negotiate" "ngit-transport")
    ("pull" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-merge-file" "ngit-merge-rename" "ngit-merge-tree" "ngit-merge" "ngit-sequencer" "ngit-objects" "ngit-pack" "ngit-transport-kernel" "ngit-transport-delta" "ngit-transport-index" "ngit-transport-checkout" "ngit-remote" "ngit-transport-process" "ngit-negotiate" "ngit-transport")
    ("pack-objects" "ngit-objects" "ngit-pack")
    ("pack-redundant" "ngit-objects" "ngit-pack" "ngit-pack-redundant")
    ("update-server-info" "ngit-objects" "ngit-pack" "ngit-pack-server" "ngit-transport-process" "ngit-clone-local" "ngit-update-server-info")
    ("commit-graph" "ngit-objects" "ngit-pack" "ngit-commit-graph")
    ("multi-pack-index" "ngit-objects" "ngit-pack" "ngit-multi-pack-index")
    ("maintenance" "ngit-maintenance")
    ("index-pack" "ngit-objects" "ngit-pack")
    ("verify-pack" "ngit-objects" "ngit-pack")
    ("repack" "ngit-objects" "ngit-pack" "ngit-maint")
    ("gc" "ngit-objects" "ngit-pack" "ngit-maint")
    ("prune" "ngit-objects" "ngit-pack" "ngit-maint")
    ("prune-packed" "ngit-objects" "ngit-maint" "ngit-prune-packed")
    ("pack-refs" "ngit-objects" "ngit-maint")
    ("count-objects" "ngit-objects" "ngit-maint")
    ("reflog" "ngit-objects" "ngit-maint")
    ("fsck" "ngit-objects" "ngit-pack" "ngit-fsck")
    ("log" "ngit-log")
    ("whatchanged" "ngit-log")
    ("cherry" "ngit-rename" "ngit-log" "ngit-cherry")
    ("show-branch" "ngit-rename" "ngit-log" "ngit-show-branch")
    ("range-diff" "ngit-range-diff")
    ("blame" "ngit-rename" "ngit-log" "ngit-lines" "ngit-line-range" "ngit-blame-diff" "ngit-blame")
    ("annotate" "ngit-rename" "ngit-log" "ngit-lines" "ngit-line-range" "ngit-blame-diff" "ngit-blame")
    ("grep" "ngit-rename" "ngit-log" "ngit-lines" "ngit-grep")
    ("describe" "ngit-rename" "ngit-log" "ngit-describe")
    ("name-rev" "ngit-rename" "ngit-log" "ngit-describe")
    ("shortlog" "ngit-rename" "ngit-log" "ngit-describe")
    ("rev-list" "ngit-rename" "ngit-log" "ngit-describe")
    ("fast-export" "ngit-fast-export")
    ("fast-import" "ngit-fast-import")
    ("merge-file" "ngit-merge-file")
    ("merge" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-merge-file" "ngit-merge-rename" "ngit-merge-tree" "ngit-merge")
    ("cherry-pick" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-merge-file" "ngit-merge-rename" "ngit-merge-tree" "ngit-merge" "ngit-sequencer")
    ("revert" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-merge-file" "ngit-merge-rename" "ngit-merge-tree" "ngit-merge" "ngit-sequencer")
    ("rebase" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-merge-file" "ngit-merge-rename" "ngit-merge-tree" "ngit-merge" "ngit-sequencer")
    ("show" "ngit-rename" "ngit-log" "ngit-show")
    ("mailsplit" "ngit-mail-cmd")
    ("mailinfo" "ngit-mailinfo-cmd" "ngit-mailinfo")
    ("patch-id" "ngit-patch-id-cmd" "ngit-sequencer")
    ("get-tar-commit-id" "ngit-get-tar-commit-id")
    ("quiltimport" "ngit-rename" "ngit-log" "ngit-checkout" "ngit-patch-common" "ngit-patch" "ngit-mailinfo" "ngit-quiltimport")
    ("format-patch" "ngit-rename" "ngit-log" "ngit-patch-common" "ngit-format-patch")
    ("apply" "ngit-rename" "ngit-log" "ngit-checkout" "ngit-patch-common" "ngit-patch")
    ("am" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-merge-file" "ngit-merge-rename" "ngit-merge-tree" "ngit-merge" "ngit-sequencer" "ngit-patch" "ngit-patch-am")
    ("clean" "ngit-clean")
    ("worktree" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-worktree-cmd")
    ("config" "ngit-config-edit" "ngit-config-cmd")
    ("bisect" "ngit-rename" "ngit-log" "ngit-show" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-bisect")
    ("branch" "ngit-rename" "ngit-log" "ngit-branch")
    ("reset" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset")
    ("switch" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch")
    ("checkout" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch")
    ("rm" "ngit-rename" "ngit-log" "ngit-checkout" "ngit-rm")
    ("mv" "ngit-rename" "ngit-log" "ngit-checkout" "ngit-rm")
    ("restore" "ngit-rename" "ngit-log" "ngit-checkout" "ngit-restore")
    ("stash" "ngit-rename" "ngit-log" "ngit-branch" "ngit-checkout" "ngit-reset" "ngit-switch" "ngit-merge-file" "ngit-merge-rename" "ngit-merge-tree" "ngit-stash")
    ("tag" "ngit-rename" "ngit-log" "ngit-branch" "ngit-tag")
    ("for-each-ref" "ngit-rename" "ngit-log" "ngit-branch" "ngit-for-each-ref"))
  "Commands whose large modules load only when an argument names them.
A false hit (a path argument spelled like a command) only costs time.")

(defconst ngit-main--core-modules
  '("ngit-windows" "ngit-native" "ngit-store" "ngit-rev" "ngit-pathspec"
    "ngit-paths" "ngit-cli" "ngit-config" "ngit-match" "ngit-index"
    "ngit-worktree" "ngit-changes" "ngit-status" "ngit-xdiff" "ngit-diff"
    "ngit-write" "ngit-add" "ngit-commit")
  "Modules every command loads, in load order.
tools/compile.el also concatenates their byte code into ngit-core.elc.")

(defun ngit-main--args ()
  (let ((args (cdr (member "--" command-line-args))))
    (if (equal (car args) "--@")
        (mapcar (lambda (arg) (substring arg 1)) (cdr args))
      args)))

(defun ngit-main--bundle-elc-p (dir)
  "Check the shipped source digests in DIR when loading an image or sources."
  (let ((stamp (expand-file-name ".bundle-elc" dir)))
    (when (file-readable-p stamp)
      (let ((sources (directory-files dir nil "\\.el\\'" nil)))
        (with-temp-buffer
          (insert-file-contents stamp)
          (equal (split-string (buffer-string) "\n" t)
                 (mapcar
                  (lambda (name)
                    (concat (with-temp-buffer
                              (set-buffer-multibyte nil)
                              (insert-file-contents-literally (expand-file-name name dir))
                              (secure-hash 'sha256 (current-buffer)))
                            " " name))
                  sources)))))))

(defun ngit-main--fresh-elc-p (dir)
  (unless (getenv "NGIT_NO_ELC")
    (if (file-exists-p (expand-file-name ".bundle-elc" dir))
        (ngit-main--bundle-elc-p dir)
      (let ((stamp (file-attributes (expand-file-name ".elc-stamp" dir))))
        (and stamp
              (let ((time (float-time (nth 5 stamp))))
                (catch 'stale
                  (dolist (el (directory-files-and-attributes dir t "\\.el\\'" t) t)
                    (let ((change (nth 7 el)))
                      (when (or (> (float-time (nth 6 el)) time)
                                (and change (> (float-time change) time)))
                        (throw 'stale nil)))))))))))

(defun ngit-main--load (dir args &optional resumed)
  (let ((files (copy-sequence ngit-main--core-modules)))
    (unless (member dir load-path)
      (push dir load-path))
    (dolist (entry ngit-main--lazy-modules)
      (when (member (car entry) args)
        (dolist (f (cdr entry))
          (unless (member f files) (setq files (append files (list f)))))))
    ;; Byte code skips NeLisp's first-call cost for each function. Check
    ;; freshness once when building an image, and reuse that decision at
    ;; resume. Route ngit features to their .elc files too.
    (let ((elc (if resumed ngit-main--image-elc (ngit-main--fresh-elc-p dir))))
      (when ngit-main--building-image (setq ngit-main--image-elc elc))
      (when (and elc (not (featurep 'ngit-native)))
        (let ((require-function (symbol-function 'require)))
          (fset 'require
                (lambda (feature &optional filename noerror)
                  (let ((file (and (not filename) (not (featurep feature))
                                   (expand-file-name (concat (symbol-name feature) ".elc") dir))))
                    (if (and file (string-prefix-p "ngit-" (symbol-name feature))
                             (file-exists-p (substring file 0 -1))
                             (file-exists-p file))
                        (progn (load file nil t) feature)
                      (funcall require-function feature filename noerror)))))))
      ;; One file instead of one per module: NeLisp spends about 0.3 ms on
      ;; each `load' before reading anything.
      (let ((core (expand-file-name "ngit-core.elc" dir)))
        (when (and elc (not (featurep 'ngit-native)) (file-exists-p core)
                   (catch 'missing
                     (dolist (name ngit-main--core-modules t)
                       (unless (file-exists-p (expand-file-name (concat name ".el") dir))
                         (throw 'missing nil)))))
          (load core nil t)))
      (dolist (f files)
        (let ((source (expand-file-name (concat f ".el") dir))
              (compiled (expand-file-name (concat f ".elc") dir)))
          (unless (or (featurep (intern f)) (not (file-exists-p source)))
            (load (if (and elc (file-exists-p compiled)) compiled source) nil t)))))
    (when (equal (getenv "NGIT_PROFILE") "1")
      (load (expand-file-name "ngit-profile.el" dir) nil t))))

(declare-function syscall-direct nil (number a b c d e f))
(declare-function ngit-main "ngit-cli" (args))
(declare-function ngit-native-read-environment "ngit-native" ())
(declare-function ngit-server-main "ngit-server" (args from-image))
(declare-function ngit-transport-fork-prepare "ngit-transport-process" (args))
(declare-function ngit-transport-fork-discard "ngit-transport-process" ())

(defun ngit-main--from-image ()
  (when (equal (nth 2 (member "--" command-line-args)) "@server")
    (let ((file (expand-file-name "ngit-server.el" ngit-native--dir)))
      (load (if (and ngit-main--image-elc (file-exists-p (concat file "c")))
                (concat file "c")
              file)
            nil t))
    (kill-emacs (ngit-server-main (cdr (ngit-main--args)) t)))
  ;; Close the pinned files and restore the executable name for helpers.
  (syscall-direct 3 7 0 0 0 0 0)
  (syscall-direct 3 8 0 0 0 0 0)
  (syscall-direct 3 9 0 0 0 0 0)
  (let ((binary (file-symlink-p "/proc/self/exe")))
    (when binary
      (setcar command-line-args binary)
      (setq invocation-name (file-name-nondirectory binary)
            invocation-directory (file-name-directory binary))))
  (random t)
  (ngit-native-read-environment)
  (let ((args (ngit-main--args)))
    (ngit-main--load ngit-native--dir args t)
    ;; Before anything is read: see `ngit-transport-fork-prepare'.
    (if (not (and (member "push" args) (featurep 'ngit-transport-process)))
        (kill-emacs (ngit-main args))
      ;; Both sides of a push are short; a collection costs more than it frees.
      (setq gc-cons-threshold (max gc-cons-threshold (* 128 1024 1024)))
      (ngit-transport-fork-prepare args)
      (let ((status (ngit-main args)))
        (ngit-transport-fork-discard)
        (kill-emacs status)))))

(unless ngit-main--building-image
  (let ((args (ngit-main--args))
        (dir (file-name-directory (or load-file-name buffer-file-name))))
    (when (equal (car args) "server")
      (load (expand-file-name "ngit-server.el" dir) nil t)
      (kill-emacs (ngit-server-main (cdr args) nil)))
    (ngit-main--load dir args)
    (kill-emacs (ngit-main args))))

;;; ngit-main.el ends here
