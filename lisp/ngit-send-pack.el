;;; ngit-send-pack.el --- send-pack command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport)

(defconst ngit-send-pack--usage-text
  "usage: git send-pack [--mirror] [--dry-run] [--force]\n                     [--receive-pack=<git-receive-pack>]\n                     [--verbose] [--thin] [--atomic]\n                     [--[no-]signed | --signed=(true|false|if-asked)]\n                     [<host>:]<directory> (--all | <ref>...)\n\n    -v, --[no-]verbose    be more verbose\n    -q, --[no-]quiet      be more quiet\n    --[no-]receive-pack <receive-pack>\n                          receive pack program\n    --[no-]exec <receive-pack>\n                          receive pack program\n    --[no-]remote <remote>\n                          remote name\n    --[no-]all            push all refs\n    -n, --[no-]dry-run    dry run\n    --[no-]mirror         mirror all refs\n    -f, --[no-]force      force updates\n    --[no-]signed[=(yes|no|if-asked)]\n                          GPG sign the push\n    --[no-]push-option <server-specific>\n                          option to transmit\n    --[no-]progress       force progress reporting\n    --[no-]thin           use thin pack\n    --[no-]atomic         request atomic transaction on remote side\n    --[no-]stateless-rpc  use stateless RPC protocol\n    --[no-]stdin          read refs from stdin\n    --[no-]helper-status  print status from remote helper\n    --[no-]force-with-lease[=<refname>:<expect>]\n                          require old value of ref to be at this value\n    --[no-]force-if-includes\n                          require remote updates to be integrated locally\n\n")

(defun ngit-send-pack--usage (&optional stderr)
  "Print the send-pack usage text and terminate with Git's usage status."
  (if stderr
      (ngit-native-write-stderr ngit-send-pack--usage-text)
    (princ ngit-send-pack--usage-text))
  (ngit--die-with 129 ""))

(defconst ngit-send-pack--long-options
  '("verbose" "quiet" "receive-pack" "exec" "remote" "all" "dry-run" "mirror"
    "force" "signed" "push-option" "progress" "thin" "atomic" "stateless-rpc"
    "stdin" "helper-status" "force-with-lease" "force-if-includes"))

(declare-function ngit-cli-options--normalize-long-prefixes "ngit-cli-options"
                  (command args &optional stop-at-non-option diagnostic-command))

(defun ngit-send-pack--long-option-name (arg)
  (substring arg 2 (string-search "=" arg)))

(defun ngit-send-pack--normalize-long-option (arg)
  "Expand an abbreviated send-pack option ARG and validate its value form."
  (let* ((name (ngit-send-pack--long-option-name arg))
         (positive (string-remove-prefix "no-" name)))
    (unless (member positive ngit-send-pack--long-options)
      (require 'ngit-cli-options)
      (setq arg (car (ngit-cli-options--normalize-long-prefixes "send-pack" (list arg)))
            name (ngit-send-pack--long-option-name arg)
            positive (string-remove-prefix "no-" name)))
    (unless (member positive ngit-send-pack--long-options)
      (ngit-native-write-stderr (format "error: unknown option %c%s'\n" 96 (substring arg 2)))
      (ngit-send-pack--usage t))
    (when (and (string-search "=" arg)
               (or (not (equal name positive))
                   (not (member name '("receive-pack" "exec" "remote" "push-option"
                                       "signed" "force-with-lease")))))
      (ngit--die-with 129 "error: option %c%s' takes no value" 96 name))
    (if (string-prefix-p "--signed=" arg)
        (let ((value (substring arg 9)))
          (if (equal value "if-asked") arg
            (condition-case nil
                (if (ngit--config-boolean-value value "push.gpgSign")
                    "--signed=yes" "--signed=no")
              (error (ngit--die "fatal: bad signed argument: %s" value)))))
      arg)))

(defun ngit-send-pack--helper-status (refs updates)
  "Print machine-readable push status for REFS and UPDATES."
  (let ((by-name (make-hash-table :test 'equal)) names)
    (dolist (ref refs)
      (when (string-prefix-p "refs/" (car ref))
        (push (car ref) names)
        (puthash (car ref) 'unmatched by-name)))
    (dolist (update updates)
      (let ((name (aref update 1)))
        (unless (gethash name by-name) (push name names))
        (puthash name update by-name)))
    (dolist (name (nreverse names))
      (let* ((entry (gethash name by-name))
             (reason (if (eq entry 'unmatched) 'skipped (aref entry 5)))
             (ok (memq reason '(nil uptodate)))
             (message (cond ((eq reason 'uptodate) "up to date")
                            ((eq reason 'skipped) "no match")
                            ((consp reason) (cdr reason))
                            ((equal reason "non-fast-forward") "non-fast forward")
                            (t reason))))
        (unless (equal reason "atomic push failed")
          (ngit--emit (if ok "ok " "error ") name (if message (concat " " message) "") "\n"))))))

(defun ngit-send-pack--rpc-refspecs (conn)
  "Read stateless send-pack refspec packets from CONN up to its first flush."
  (let ((packet (ngit-tr--read conn)) refspecs)
    (while (stringp packet)
      (let ((name (substring packet 0 (string-search "\0" packet))))
        (push (ngit-tr--chomp name) refspecs))
      (setq packet (ngit-tr--read conn)))
    (nreverse refspecs)))

(defun ngit-cmd-send-pack (repo args)
  "Send objects and refs using the transport options in ARGS."
  (let (options operands stdin all mirror push-option remote-name helper-status stateless)
    (while args
      (let ((arg (pop args)))
        (when (and (string-prefix-p "--" arg) (not (equal arg "--")))
          (setq arg (ngit-send-pack--normalize-long-option arg)))
        (cond
         ((equal arg "--") (setq operands (nconc (reverse args) operands) args nil))
         ((equal arg "-h") (ngit-send-pack--usage))
         ((equal arg "--helper-status") (setq helper-status t))
         ((equal arg "--no-helper-status") (setq helper-status nil))
         ((equal arg "--stateless-rpc") (setq stateless t))
         ((equal arg "--no-stateless-rpc") (setq stateless nil))
         ((equal arg "--stdin") (setq stdin t))
         ((equal arg "--no-stdin") (setq stdin nil))
         ((equal arg "--remote")
          (unless args (ngit--die-with 129 "error: option `remote' requires a value"))
          (setq remote-name (pop args)))
         ((string-prefix-p "--remote=" arg) (setq remote-name (substring arg 9)))
         ((equal arg "--no-remote") (setq remote-name nil))
         ((member arg '("--push-option" "--receive-pack" "--exec"))
          (unless args
            (ngit--die-with 129 "error: option %c%s' requires a value" 96 (substring arg 2)))
          (when (equal arg "--push-option") (setq push-option t))
          (push arg options)
          (push (pop args) options))
         ((string-prefix-p "--" arg)
          (cond ((member arg '("--all" "--no-all")) (setq all (equal arg "--all")))
                ((member arg '("--mirror" "--no-mirror")) (setq mirror (equal arg "--mirror")))
                ((string-prefix-p "--push-option=" arg) (setq push-option t)))
          (push arg options))
         ((and (string-prefix-p "-" arg) (not (equal arg "-")))
          (dolist (flag (string-to-list (substring arg 1)))
            (unless (memq flag '(?v ?q ?n ?f ?h))
              (ngit-native-write-stderr (format "error: unknown switch %c%c'\n" 96 flag))
              (ngit-send-pack--usage t))
            (when (= flag ?h) (ngit-send-pack--usage))
            (push (string ?- flag) options)))
         (t (push arg operands)))))
    (unless operands (ngit-send-pack--usage t))
    (setq operands (nreverse operands))
    (let* ((ngit-tr--send-pack-rpc
            (when stateless (vector 'ngit-transport 0 1 0 nil nil nil nil nil nil)))
           (refspecs (append (cdr operands)
                            (when stdin
                              (if stateless (ngit-send-pack--rpc-refspecs ngit-tr--send-pack-rpc)
                                (ngit-tr--stdin-ref-lines t)))))
           (ngit-tr--send-pack-mode t)
           (ngit-tr--send-pack-remote remote-name)
           (ngit-tr--send-pack-status (and helper-status #'ngit-send-pack--helper-status)))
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
      (when stateless (aset ngit-tr--send-pack-rpc 9 t))
      (let ((status (ngit-cmd-push
                     repo (append (unless push-option '("--no-push-option"))
                                  (nreverse options) (list "--" (car operands)) refspecs))))
        (if (= status 0) 0 255)))))

(provide 'ngit-send-pack)
;;; ngit-send-pack.el ends here
