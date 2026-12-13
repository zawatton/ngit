;;; ngit-version.el --- Git version command -*- lexical-binding: t; -*-

;;; Commentary:

;; Keep the version command self-contained so it can run before command
;; discovery or the normal core module set is loaded.

;;; Code:

(declare-function ngit-native-write-stderr "ngit-native" (string))
(declare-function ngit-native--resolve "ngit-native" (symbol))
(declare-function ngit-native--zlib-address "ngit-native" (symbol))
;; NeLisp FFI primitives; callers guard them with `fboundp' or
;; `condition-case'.
(declare-function ptr-call "ext:nelisp")
(declare-function ffi:library "ext:nelisp")

;; Git v2.47.3: help.c (cmd_version/get_version_info) and parse-options.c define
;; the command's output and option parsing contract. The exposed release
;; string is part of ngit's Git 2.47.3 compatibility ABI.
(defconst ngit-version-string "2.47.3"
  "Git release string exposed by ngit for Git 2.47.3 ABI parity.
Keep this in sync with the Git version whose command behavior is supported.")

(defconst ngit-version--usage
  "usage: git version [--build-options]\n\n    --[no-]build-options  also print build options\n\n")

(defun ngit-version--error (message &optional usage-stream)
  "Write MESSAGE to stderr and usage to USAGE-STREAM when requested.
Return Git's option-error status.  A nil MESSAGE prints usage only."
  (when message
    (require 'ngit-native)
    (ngit-native-write-stderr message))
  (pcase usage-stream
    ('stdout (princ ngit-version--usage))
    ('stderr
     (require 'ngit-native)
     (ngit-native-write-stderr ngit-version--usage)))
  129)

(defun ngit-version--long-option-error (name &optional usage-stream)
  "Return the (MESSAGE . USAGE-STREAM) error for long option NAME."
  (cond
   ((equal name "no-")
    (cons "error: ambiguous option: no- (could be --no-build-options or --no-build-options)\n" 'stdout))
   ((equal name "")
    (cons "error: option `build-options' takes no value\n" nil))
   ((string-prefix-p name "build-options")
    (cons (format "error: option `%s' takes no value\n"
                  "build-options")
          nil))
   ((string-prefix-p name "no-build-options")
    (cons "error: option `no-build-options' takes no value\n" nil))
   (t
    (cons (format "error: unknown option `%s'\n" name) (or usage-stream 'stderr)))))

(defun ngit-version--parse-long-option (arg build)
  "Parse long option ARG, returning (BUILD-OPTIONS . ERROR)."
  (let* ((body (substring arg 2))
         (equal-pos (string-match "=" body))
         (name (if equal-pos (substring body 0 equal-pos) body))
         (value-p (not (null equal-pos)))
         (positive (string-prefix-p name "build-options"))
         (negative (string-prefix-p name "no-build-options"))
         (error-result nil))
    (cond
     ((equal name "no-")
      (setq error-result
            (if value-p
                (cons "error: option `no-build-options' takes no value\n" nil)
              (ngit-version--long-option-error name))))
     ((and (equal name "") value-p)
      (setq error-result (ngit-version--long-option-error name)))
     ((and (equal name "help") (not value-p))
      (setq error-result 'help))
     ((and (equal name "no") value-p)
      (setq error-result (ngit-version--long-option-error body 'stderr)))
     ((and (or positive negative) value-p)
      (setq error-result
            (if negative
                (cons "error: option `no-build-options' takes no value\n" nil)
              (cons "error: option `build-options' takes no value\n" nil))))
     (positive (setq build t))
     (negative (setq build nil))
     (t (setq error-result (ngit-version--long-option-error body 'stderr))))
    (cons build error-result)))

(defun ngit-version--parse-short-option (arg)
  "Parse the single-dash version option ARG and return any error."
  (let* ((body (substring arg 1))
         (equals (string-match "=" body))
         (check (if equals (substring body 0 equals) body)))
    (cond
     ((and (>= (length check) 3)
           (or (string-prefix-p check "build-options")
               (string-prefix-p "no-" check)))
      (cons (format "error: did you mean `--%s` (with two dashes)?\n" body) nil))
     ((= (aref arg 1) ?h) 'help)
     (t (cons (format "error: unknown switch `%c'\n" (aref arg 1)) 'stderr)))))

(defun ngit-version--read-options (args)
  "Parse version ARGS, returning (BUILD-OPTIONS . ERROR).
ERROR is nil, `help', or a (MESSAGE . USAGE-STREAM) pair."
  (let ((build nil)
        (error-result nil)
        (stop nil))
    (while (and args (not stop) (not error-result))
      (let ((arg (car args)))
        (setq args (cdr args))
        (cond
         ((member arg '("--" "--end-of-options"))
          (setq stop t))
         ((member arg '("--help" "--help-all"))
          (setq error-result 'help))
         ((string-prefix-p "--" arg)
          (let ((parsed (ngit-version--parse-long-option arg build)))
            (setq build (car parsed)
                  error-result (cdr parsed))))
         ((and (> (length arg) 1)
               (= (aref arg 0) ?-)
               (/= (aref arg 1) ?-))
          (setq error-result (ngit-version--parse-short-option arg)))
         ;; Git ignores non-option operands while it scans for version flags.
         (t nil))))
    (cons build error-result)))

(defun ngit-version--cpu ()
  "Return the compiler architecture name used in build metadata."
  (if (and (boundp 'system-configuration) (stringp system-configuration))
      (car (split-string system-configuration "-" t))
    "unknown"))

(defun ngit-version--pointer-size ()
  "Return the host pointer size in bytes for known architectures."
  (if (member (ngit-version--cpu)
              '("x86_64" "amd64" "aarch64" "arm64" "ppc64" "ppc64le"
                "s390x" "riscv64" "sparc64" "mips64"))
      8 4))

(defun ngit-version--long-size ()
  "Return the host C long size, including Windows' LLP64 ABI."
  (if (eq system-type 'windows-nt) 4 (ngit-version--pointer-size)))

(defun ngit-version--zlib-version ()
  "Return the loaded zlib runtime version when the FFI can read it."
  (when (and (eq system-type 'gnu/linux)
             (fboundp 'ptr-call)
             (require 'ngit-native nil t)
             (fboundp 'nl-ffi-get-string))
    (let ((address (ngit-native--zlib-address "zlibVersion")))
      (when (and (integerp address) (> address 0))
        (let ((pointer (apply #'ptr-call address '(0 0 0 0 0 0))))
          (when (and (integerp pointer) (> pointer 0))
            (nl-ffi-get-string pointer)))))))

(defun ngit-version--curl-version ()
  "Return libcurl's runtime version when libcurl and the FFI are available."
  (when (and (eq system-type 'gnu/linux)
             (require 'ngit-native nil t)
             (fboundp 'nl-ffi-get-string))
    (condition-case nil
        (progn
          ;; `ffi:library' makes the external symbol resolvable through the
          ;; same nl-ffi lookup path used by the HTTP transport.
          (ffi:library "libcurl.so.4")
          (let ((address (ngit-native--resolve "curl_version")))
            (when (and (integerp address) (> address 0))
              (let* ((pointer (apply #'ptr-call address '(0 0 0 0 0 0)))
                     (full (and (integerp pointer) (> pointer 0)
                                (nl-ffi-get-string pointer))))
                (when (and (stringp full)
                           (string-match "\\`libcurl/\\([^ ]+\\)" full))
                  (match-string 1 full))))))
      (error nil))))

(defun ngit-version--build-output ()
  "Print version and host build metadata.
The release is exact; compiler provenance and unavailable optional
libraries are not inferred from the running Lisp process."
  (princ (format "git version %s\n" ngit-version-string))
  (princ (format "cpu: %s\n" (ngit-version--cpu)))
  ;; This checkout has no associated Git source commit to report.  The
  ;; metadata is a synthesized diagnostic record for the local runtime.
  (princ "no commit associated with this build\n")
  (princ (format "sizeof-long: %d\nsizeof-size_t: %d\n"
                 (ngit-version--long-size) (ngit-version--pointer-size)))
  (princ (format "shell-path: %s\n"
                 (if (eq system-type 'windows-nt) "sh" "/bin/sh")))
  (let ((curl (condition-case nil (ngit-version--curl-version) (error nil)))
        (zlib (condition-case nil (ngit-version--zlib-version) (error nil))))
    (when (and (stringp curl) (not (string= curl "")))
      (princ (format "libcurl: %s\n" curl)))
    (when (and (stringp zlib) (not (string= zlib "")))
      (princ (format "zlib: %s\n" zlib)))))

(defun ngit-version-main (args)
  "Run the Git-compatible version command with command ARGS.
Return the process exit status; ARGS excludes the `version' token."
  (let* ((parsed (ngit-version--read-options args))
         (build (car parsed))
         (error-result (cdr parsed)))
    (cond
     ((eq error-result 'help) (ngit-version--error nil 'stdout))
     ((consp error-result)
      (ngit-version--error (car error-result) (cdr error-result)))
     (t
      (if build
          (ngit-version--build-output)
        (princ (format "git version %s\n" ngit-version-string)))
      0))))

(provide 'ngit-version)

;;; ngit-version.el ends here
