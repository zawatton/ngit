;;; compile.el --- byte-compile ngit with the host Emacs -*- lexical-binding: t; -*-

;;; Commentary:

;; Usage: emacs --batch -Q -L lisp -l tools/compile.el OUTDIR FILE.el...
;; Called by tools/build-elc.sh.  NeLisp runs Emacs byte code, and loading
;; it avoids NeLisp's per-function cost on the first call of source code.
;; The settings below keep the output inside what NeLisp reads and runs
;; correctly.

;;; Code:

(require 'bytecomp)

;; Modules call zlib through nl-ffi at load time, which the host lacks.
(advice-add 'ffi:library :override #'ignore)

;; NeLisp's Bsubstring opcode rejects vectors; compile a plain call.
(put 'substring 'byte-opcode nil)
(put 'substring 'byte-compile nil)

;; NeLisp's reader handles neither #@ lazy docstrings nor the #N= / #N#
;; labels that print-circle emits for shared constants.
(setq byte-compile-dynamic-docstrings nil
      load-prefer-newer t)
;; Top-level `defalias' costs NeLisp about 25 us against 5 us for `fset',
;; a fifth of ngit's module load time.  ngit needs no load-history
;; entries or `defalias-fset-function' hooks, so a plain definition
;; without a docstring argument is written as `fset'.
(defvar ngit-compile--plain-definitions t
  "Non-nil while compiling ngit's own modules.
nl-ffi keeps `defalias': the advice on `ffi:library' above must survive
when the host loads nl-ffi's byte code while compiling ngit.")

(defun ngit-compile--plain-definition (form)
  "Return FORM, with a three-element `defalias' turned into `fset'."
  (if (and ngit-compile--plain-definitions
           (eq (car-safe form) 'defalias) (= (length form) 3)
           (eq (car-safe (nth 1 form)) 'quote))
      (cons 'fset (cdr form))
    form))

(defun byte-compile-output-file-form (form)
  (setq form (ngit-compile--plain-definition form))
  (let ((print-escape-newlines t) (print-length nil) (print-level nil)
        (print-quoted t) (print-gensym t) (print-circle nil))
    (princ "\n" byte-compile--outbuffer)
    (prin1 form byte-compile--outbuffer)
    nil))

(defun ngit-compile--core-modules (main)
  "Return the value of `ngit-main--core-modules' as defined in MAIN."
  (with-temp-buffer
    (insert-file-contents main)
    (let (modules form)
      (condition-case nil
          (while (not modules)
            (setq form (read (current-buffer)))
            (when (and (eq (car-safe form) 'defconst)
                       (eq (nth 1 form) 'ngit-main--core-modules))
              (setq modules (eval (nth 2 form) t))))
        (end-of-file nil))
      modules)))

;; NeLisp pays about 0.3 ms per `load' call before reading anything, so the
;; modules ngit-main.el loads on every start also go into one file,
;; ngit-core.elc, in its order.  Each later file drops its ";ELC" header.
(defun ngit-compile--bundle (outdir main)
  "Write OUTDIR/ngit-core.elc from the core modules MAIN names."
  (let ((modules (ngit-compile--core-modules main)))
    (unless modules (error "No ngit-main--core-modules in %s" main))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dolist (module modules)
        (let ((start (point-max)))
          (goto-char start)
          (insert-file-contents-literally (concat outdir module ".elc"))
          (unless (= start 1)
            (goto-char start)
            (delete-region start (line-beginning-position 2)))
          (goto-char (point-max))
          (insert "\n")))
      (let ((coding-system-for-write 'no-conversion))
        (write-region nil nil (concat outdir "ngit-core.elc") nil 'silent)))))

;; nl-ffi ships as source, and NeLisp loads nl-ffi.el in 9 ms against 4 ms
;; as byte code.  `ngit-native--load-nl-ffi' looks for a copy named after
;; the size and modification time of its source; build-elc.sh computes
;; the same name to decide whether to call this.
(defun ngit-compile--nl-ffi (outdir srcdir &optional bundled)
  "Compile nl-ffi-memory.el and nl-ffi.el of SRCDIR into OUTDIR."
  (let ((failed 0) (ngit-compile--plain-definitions nil))
    (dolist (name '("nl-ffi-memory" "nl-ffi"))
      (let* ((source (expand-file-name (concat name ".el") srcdir))
             (attributes (file-attributes source))
             (byte-compile-dest-file-function
              (lambda (_file)
                (if bundled (concat outdir name ".elc")
                  (format "%s%s-%d-%d.elc" outdir name
                        (file-attribute-size attributes)
                        (truncate (float-time
                                   (file-attribute-modification-time attributes))))))))
        (unless (byte-compile-file source)
          (setq failed (1+ failed))
          (message "FAILED %s" source))))
    failed))

(when (member (car command-line-args-left) '("--nl-ffi" "--bundle-ffi"))
  (let ((bundled (equal (pop command-line-args-left) "--bundle-ffi"))
        (outdir (file-name-as-directory (pop command-line-args-left)))
        (srcdir (file-name-as-directory (pop command-line-args-left))))
    (setq command-line-args-left nil)
    (kill-emacs (if (> (ngit-compile--nl-ffi outdir srcdir bundled) 0) 1 0))))

(let* ((outdir (file-name-as-directory (pop command-line-args-left)))
       (byte-compile-dest-file-function
        (lambda (file) (concat outdir (file-name-nondirectory file) "c")))
       (main (and command-line-args-left
                  (expand-file-name "ngit-main.el"
                                    (file-name-directory (car command-line-args-left)))))
       (failed 0))
  (dolist (file command-line-args-left)
    (unless (byte-compile-file file)
      (setq failed (1+ failed))
      (message "FAILED %s" file)))
  (setq command-line-args-left nil)
  (when (and (= failed 0) main (file-exists-p main))
    (ngit-compile--bundle outdir main))
  (kill-emacs (if (> failed 0) 1 0)))

;;; compile.el ends here
