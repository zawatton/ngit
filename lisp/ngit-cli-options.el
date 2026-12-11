;;; ngit-cli-options.el --- clustered short-option parsing -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded only when a command receives a multi-letter short-option token.

;;; Code:

(declare-function ngit-cli--usage-text "ngit-cli-usage" (command))

(defun ngit-cli-options--missing-value (command letter)
  "Report a missing short option argument for COMMAND and LETTER."
  (ignore command)
  (ngit--die-with 129 "error: switch `%c' requires a value" letter))

(defun ngit-cli-options--usage-error (command fmt &rest args)
  "Report a short-option error and append COMMAND's static usage, if any."
  (let ((message (apply #'format fmt args))
        (usage (and (require 'ngit-cli-usage nil t)
                    (ngit-cli--usage-text command))))
    (if usage
        (progn
          (ngit-native-write-stderr (concat message "\n" usage))
          (ngit--die-with 129 ""))
      (ngit--die-with 129 "%s" message))))

(defun ngit-cli-options--short-options (args command flags required optional keep-unknown)
  "Expand one short-option cluster from the head of ARGS.
COMMAND labels unknown or missing-option diagnostics.  FLAGS contains
boolean letters, REQUIRED contains argument-taking letters, and OPTIONAL
maps letters to long names (nil keeps the short option and attached value).
Required values consume the rest of a cluster or the next argv token."
  (let ((arg (car args))
        (i 1) (n (length (car args))) (expanded nil) consume-next (valid t))
    ;; parse-options.c's parse_options_step and parse_short_opt handle each
    ;; letter and preserve an unknown suffix for the command's second pass.
    (while (and valid (< i n))
      (let* ((letter (aref arg i))
             (tail (substring arg (1+ i)))
             (opt (assq letter optional)))
        (cond
         ((memq letter (string-to-list flags))
          (push (concat "-" (char-to-string letter)) expanded)
          (setq i (1+ i)))
         ((memq letter (string-to-list required))
          (push (concat "-" (char-to-string letter)) expanded)
          (if (> (length tail) 0)
              (progn
                (push tail expanded)
                (setq i n))
            (if (cdr args)
                (progn
                  (push (cadr args) expanded)
                  (setq consume-next t i n))
              (setq i n)
              (when command
                (ngit-cli-options--missing-value command letter)))))
         (opt
          (if (> (length tail) 0)
              (progn
                (push (if (cdr opt)
                          (concat (cdr opt) "=" tail)
                        (concat "-" (char-to-string letter) tail))
                      expanded)
                (setq i n))
            (push (concat "-" (char-to-string letter)) expanded)
            (setq i (1+ i))))
         (t
          (if (and keep-unknown expanded)
              (progn
                (push (concat "-" (substring arg i)) expanded)
                (setq i n))
            (if command
                (ngit-cli-options--usage-error
                 command
                 (if (member command '("shortlog" "blame"))
                     "error: unknown option `-%c'"
                   "error: unknown switch `%c'")
                 letter)
              (setq valid nil)))))))
    (if valid
        (append (nreverse expanded)
                (if consume-next (cddr args) (cdr args)))
      args)))

(provide 'ngit-cli-options)

;;; ngit-cli-options.el ends here
