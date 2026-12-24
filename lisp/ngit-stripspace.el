;;; ngit-stripspace.el --- Normalize whitespace in messages -*- lexical-binding: t; -*-

(require 'ngit-cli)
(require 'ngit-commit)
(require 'ngit-editor)
(require 'ngit-plumbing-config)

(defconst ngit-stripspace--usage
  "usage: git stripspace [-s | --strip-comments]
   or: git stripspace [-c | --comment-lines]

    -s, --strip-comments  skip and remove all lines starting with comment character
    -c, --comment-lines   prepend comment character and space to each line

")

(defun ngit-stripspace--usage-error (&optional error)
  (ngit-native-write-stderr (concat error ngit-stripspace--usage))
  (ngit--die-with 129 ""))

(defun ngit-cmd-stripspace (repo args)
  (let (mode)
    (when (equal args '("-h"))
      (ngit--emit ngit-stripspace--usage)
      (ngit--die-with 129 ""))
    (while args
      (let* ((arg (pop args))
             (option
              (cond
               ((member arg '("--" "--end-of-options")) (when args (ngit-stripspace--usage-error)) nil)
               ((string-prefix-p "--" arg)
                (let* ((eq (string-search "=" arg))
                       (name (substring arg 0 eq))
                       (kind (cond ((string-prefix-p name "--strip-comments") ?s)
                                   ((string-prefix-p name "--comment-lines") ?c))))
                  (unless kind
                    (ngit-stripspace--usage-error
                     (format "error: unknown option `%s'\n" (substring name 2))))
                  (when eq
                    (ngit--die-with 129 "error: option `%s' takes no value" (substring name 2)))
                  kind))
               ((and (> (length arg) 1) (= (aref arg 0) ?-))
                (let ((short (aref arg 1)))
                  (unless (memq short '(?s ?c))
                    (ngit-stripspace--usage-error (format "error: unknown switch `%c'\n" short)))
                  (when (> (length arg) 2) (push (concat "-" (substring arg 2)) args))
                  short))
               (t (ngit-stripspace--usage-error)))))
        (when option
          (when (and mode (/= mode option))
            (ngit--die-with 129 "error: options '-%c' and '-%c' cannot be used together"
                           option mode))
          (setq mode option))))
    (when mode
      (dolist (entry (ngit-config-entries repo))
        (ngit-plumbing-config--entry entry "stripspace")))
    (let* ((input (ngit-native-read-stdin))
           (comment (when mode (encode-coding-string (ngit-editor-comment repo) 'utf-8)))
           (lines (when mode (split-string input "\n"))))
      (pcase mode
        (?c
         (when (or (equal input "") (string-suffix-p "\n" input))
           (setq lines (butlast lines)))
         (dolist (line lines)
           (ngit--emit comment
                       (if (or (equal line "") (string-prefix-p "\t" line)) "" " ")
                       line "\n")))
        (?s
         (ngit--emit (ngit-stripspace
                      (mapconcat #'identity
                                 (seq-remove (lambda (line) (string-prefix-p comment line)) lines)
                                 "\n"))))
        (_ (ngit--emit (ngit-stripspace input)))))
    0))

(provide 'ngit-stripspace)
;;; ngit-stripspace.el ends here
