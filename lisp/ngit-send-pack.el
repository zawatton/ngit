;;; ngit-send-pack.el --- send-pack command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport)

(defun ngit-send-pack--usage (&optional stderr)
  "Print the send-pack usage text and terminate with Git's usage status."
  (let ((text
         "usage: git send-pack [--mirror] [--dry-run] [--force]\n                     [--receive-pack=<git-receive-pack>]\n                     [--verbose] [--thin] [--atomic]\n                     [--[no-]signed | --signed=(true|false|if-asked)]\n                     [<host>:]<directory> (--all | <ref>...)\n\n    -v, --[no-]verbose    be more verbose\n    -q, --[no-]quiet      be more quiet\n    --[no-]receive-pack <receive-pack>\n                          receive pack program\n    --[no-]exec <receive-pack>\n                          receive pack program\n    --[no-]remote <remote>\n                          remote name\n    --[no-]all            push all refs\n    -n, --[no-]dry-run    dry run\n    --[no-]mirror         mirror all refs\n    -f, --[no-]force      force updates\n    --[no-]signed[=(yes|no|if-asked)]\n                          GPG sign the push\n    --[no-]push-option <server-specific>\n                          option to transmit\n    --[no-]progress       force progress reporting\n    --[no-]thin           use thin pack\n    --[no-]atomic         request atomic transaction on remote side\n    --[no-]stateless-rpc  use stateless RPC protocol\n    --[no-]stdin          read refs from stdin\n    --[no-]helper-status  print status from remote helper\n    --[no-]force-with-lease[=<refname>:<expect>]\n                          require old value of ref to be at this value\n    --[no-]force-if-includes\n                          require remote updates to be integrated locally\n\n"))
    (if stderr (ngit-native-write-stderr text) (ngit--emit text)))
  (ngit--die-with 129 ""))

(defun ngit-cmd-send-pack (repo args)
  "Send objects and refs using the transport options in ARGS."
  (let (options operands stdin all mirror push-option remote-name)
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "--") (setq operands (nconc (reverse args) operands) args nil))
         ((equal arg "-h") (ngit-send-pack--usage))
         ((equal arg "--stdin") (setq stdin t))
         ((equal arg "--no-stdin") (setq stdin nil))
         ((equal arg "--remote")
          (unless args (ngit--die-with 129 "error: option `remote' requires a value"))
          (setq remote-name (pop args)))
         ((string-prefix-p "--remote=" arg) (setq remote-name (substring arg 9)))
         ((equal arg "--no-remote") (setq remote-name nil))
         ((string-prefix-p "--no-remote=" arg)
          (ngit--die-with 129 "error: option `no-remote' takes no value"))
         ((member arg '("-o" "--push-option" "--receive-pack" "--exec"))
          (push arg options)
          (when (member arg '("-o" "--push-option")) (setq push-option t))
          (when args (push (pop args) options)))
         ((and (string-prefix-p "-" arg) (not (equal arg "-")))
          (cond ((member arg '("--all" "--no-all")) (setq all (equal arg "--all")))
                ((member arg '("--mirror" "--no-mirror")) (setq mirror (equal arg "--mirror")))
                ((or (string-prefix-p "-o" arg) (string-prefix-p "--push-option=" arg))
                 (setq push-option t)))
          (push arg options))
         (t (push arg operands)))))
    (unless operands (ngit-send-pack--usage t))
    (setq operands (nreverse operands))
    (let* ((refspecs (append (cdr operands) (when stdin (ngit-tr--stdin-ref-lines t))))
           (ngit-tr--send-pack-mode t)
           (ngit-tr--send-pack-remote remote-name))
      (dolist (spec refspecs)
        (ngit-tr--validate-refspec (ngit-refname-bytes spec) nil))
      (when (or (and all mirror) (and refspecs (or all mirror)))
        (ngit-send-pack--usage t))
      (when remote-name
        (let ((urls (ngit-tr--config-all repo (concat "remote." remote-name ".url"))))
          (unless (seq-some (lambda (url)
                              (equal (car operands)
                                     (or (ngit-tr--rewrite-url repo url "insteadof") url)))
                            urls)
            (ngit--die "fatal: Destination %s is not a uri for %s" (car operands) remote-name))))
      (unless (or all mirror refspecs)
        (setq refspecs '(":")))
      (let ((status (ngit-cmd-push
                     repo (append (unless push-option '("--no-push-option"))
                                  (nreverse options) (list "--" (car operands)) refspecs))))
        (if (= status 0) 0 255)))))

(provide 'ngit-send-pack)
;;; ngit-send-pack.el ends here
