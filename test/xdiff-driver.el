;;; xdiff-driver.el --- Run ngit-xdiff-unified from the command line  -*- lexical-binding: t; -*-

;; Usage:
;;   nelisp --load test/xdiff-driver.el -- OLD NEW CONTEXT
;;     prints the hunks for one pair.
;;   nelisp --load test/xdiff-driver.el -- --list FILE
;;     FILE holds one "OLD NEW CONTEXT" triple per line; for each case the
;;     driver prints a separator line "@@@NGIT-XDIFF-CASE@@@" followed by
;;     the hunks.
;;   nelisp --load test/xdiff-driver.el -- --numstat --list FILE
;;     the same, printing "ADDED<TAB>DELETED" from
;;     `ngit-xdiff-changed-lines' (git's diffstat) for each case.

(add-to-list 'load-path (expand-file-name "../lisp"
                                           (file-name-directory load-file-name)))
(load (expand-file-name "../lisp/ngit-xdiff.el"
                        (file-name-directory load-file-name))
      nil t)

(when (getenv "NGIT_XDIFF_ALGORITHM")
  (setq ngit-xdiff-algorithm (intern (getenv "NGIT_XDIFF_ALGORITHM"))))
(when (getenv "NGIT_XDIFF_NO_INDENT")
  (setq ngit-xdiff-indent-heuristic nil))
(when (getenv "NGIT_XDIFF_ANCHOR")
  (setq ngit-xdiff-anchors (list (getenv "NGIT_XDIFF_ANCHOR"))))

(defun ngit-xdiff-driver--read (f)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally f)
    (buffer-string)))

(defvar ngit-xdiff-driver--numstat nil)

(defun ngit-xdiff-driver--run (a b ctx)
  (let ((old (ngit-xdiff-driver--read a)) (new (ngit-xdiff-driver--read b)))
    (if (not ngit-xdiff-driver--numstat)
        (princ (ngit-xdiff-unified old new ctx))
      (unless (string= old new)
        (let ((r (ngit-xdiff-changed-lines old new)))
          (princ (format "%d\t%d\n" (car r) (cdr r))))))))

(let ((args (cdr (member "--" command-line-args))))
  (when (equal (car args) "--numstat")
    (setq ngit-xdiff-driver--numstat t args (cdr args)))
  (condition-case err
      (if (equal (car args) "--list")
          (dolist (line (split-string (ngit-xdiff-driver--read (nth 1 args))
                                      "\n" t))
            (let ((f (split-string line " " t)))
              (princ "@@@NGIT-XDIFF-CASE@@@\n")
              (ngit-xdiff-driver--run (nth 0 f) (nth 1 f)
                                      (string-to-number (nth 2 f)))))
        (ngit-xdiff-driver--run (nth 0 args) (nth 1 args)
                                (string-to-number (nth 2 args))))
    (error (princ (format "ERROR: %S\n" err))
           (kill-emacs 2)))
  (kill-emacs 0))
