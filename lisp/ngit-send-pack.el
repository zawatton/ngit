;;; ngit-send-pack.el --- send-pack command -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-transport)

(defun ngit-send-pack--positionals (args)
  "Return non-option operands from send-pack ARGS."
  (let ((rest args) expect-value count)
    (while rest
      (let ((arg (pop rest)))
        (cond
         (expect-value (setq expect-value nil))
         ((member arg '("-o" "--push-option" "--receive-pack" "--exec" "--remote"))
          (setq expect-value t))
         ((or (string-prefix-p "--receive-pack=" arg)
              (string-prefix-p "--exec=" arg)
              (string-prefix-p "--push-option=" arg)
              (string-prefix-p "-o" arg)) nil)
         ((and (string-prefix-p "-" arg) (not (equal arg "-"))) nil)
         (t (push arg count)))))
    (nreverse count)))

(defun ngit-send-pack--matching-refspecs (repo remote)
  "Return matching branch refspecs for REPO and REMOTE."
  (let* ((url (ngit-tr--url repo remote t))
         (conn (ngit-tr--open-upload repo url)) refs)
    (unwind-protect
        (progn
          (setq refs (car (ngit-tr--advertise conn)))
          (let ((remote-names (mapcar #'car refs)))
            (mapcar (lambda (ref) (concat (car ref) ":" (car ref)))
                    (seq-filter
                     (lambda (ref)
                       (and (string-prefix-p "refs/heads/" (car ref))
                            (member (car ref) remote-names)))
                     (ngit-tr--local-refs repo)))))
      (ngit-tr--finish-write conn)
      (ngit-tr--close conn))))

(defun ngit-send-pack--usage (&optional stderr)
  "Print the send-pack usage text and terminate with Git's usage status."
  (let ((text
         "usage: git send-pack [--mirror] [--dry-run] [--force]\n                     [--receive-pack=<git-receive-pack>]\n                     [--verbose] [--thin] [--atomic]\n                     [--[no-]signed | --signed=(true|false|if-asked)]\n                     [<host>:]<directory> (--all | <ref>...)\n\n    -v, --[no-]verbose    be more verbose\n    -q, --[no-]quiet      be more quiet\n    --[no-]receive-pack <receive-pack>\n                          receive pack program\n    --[no-]exec <receive-pack>\n                          receive pack program\n    --[no-]remote <remote>\n                          remote name\n    --[no-]all            push all refs\n    -n, --[no-]dry-run    dry run\n    --[no-]mirror         mirror all refs\n    -f, --[no-]force      force updates\n    --[no-]signed[=(yes|no|if-asked)]\n                          GPG sign the push\n    --[no-]push-option <server-specific>\n                          option to transmit\n    --[no-]progress       force progress reporting\n    --[no-]thin           use thin pack\n    --[no-]atomic         request atomic transaction on remote side\n    --[no-]stateless-rpc  use stateless RPC protocol\n    --[no-]stdin          read refs from stdin\n    --[no-]helper-status  print status from remote helper\n    --[no-]force-with-lease[=<refname>:<expect>]\n                          require old value of ref to be at this value\n    --[no-]force-if-includes\n                          require remote updates to be integrated locally\n\n"))
    (if stderr (ngit-native-write-stderr text) (ngit--emit text)))
  (ngit--die-with 129 ""))

(defun ngit-cmd-send-pack (repo args)
  "Send objects and refs using the transport options in ARGS."
  (let* ((operands (ngit-send-pack--positionals args))
         (_usage (when (and (member "-h" args)
                            (ngit-send-pack--usage nil))))
         (refs (and (= (length operands) 1)
                    (not (member "--all" args))
                    (not (member "--mirror" args))
                    (not (member "--stdin" args))
                    (ngit-send-pack--matching-refspecs repo (car operands)))))
    (when (and (> (length operands) 1)
               (or (member "--all" args) (member "--mirror" args)))
      (ngit-send-pack--usage t))
    (let* ((ngit-tr--send-pack-mode t)
           (push-args (append (unless (or (member "-o" args)
                                          (member "--push-option" args)
                                          (seq-some (lambda (arg)
                                                      (or (string-prefix-p "-o" arg)
                                                          (string-prefix-p "--push-option=" arg)))
                                                    args))
                                '("--no-push-option"))
                              args refs)))
      (let ((status (ngit-cmd-push repo push-args)))
        (if (= status 0) 0 255)))))

(provide 'ngit-send-pack)
;;; ngit-send-pack.el ends here
