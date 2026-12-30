;;; ngit-remote-ext.el --- Git's ext:: helper -*- lexical-binding: t; -*-

(require 'ngit-remote-helper)

(defun ngit-remote-ext--parse (template service)
  "Expand TEMPLATE into (ARGV REPOSITORY HOST) for SERVICE."
  (let ((i 0) (n (length template)) argv repository host)
    (while (< i n)
      (let (pieces marker separated)
        (while (and (< i n) (not separated))
          (let ((char (aref template i)))
            (setq i (1+ i))
            (cond
             ((= char ?\s) (setq separated t))
             ((/= char ?%) (push (char-to-string char) pieces))
             (t
              (when (= i n) (ngit--die "fatal: remote-ext command has incomplete placeholder"))
              (let ((code (aref template i)))
                (setq i (1+ i))
                (cond
                 ((= code ?s) (push (string-remove-prefix "git-" service) pieces))
                 ((= code ?S) (push service pieces))
                 ((memq code '(?\s ?%)) (push (char-to-string code) pieces))
                 ((and (memq code '(?G ?V)) (null pieces) (null marker))
                  (setq marker code))
                 (t (ngit--die "fatal: Bad remote-ext placeholder '%%%c'." code))))))))
        (let ((argument (apply #'concat (nreverse pieces))))
          (pcase marker
            (?G (setq repository argument))
            (?V (setq host argument))
            (_ (push argument argv))))))
    (list (nreverse argv) repository host)))

(defun ngit-remote-ext--exec-failed (command path errno on-failure)
  "Report the failure to execute COMMAND."
  (ngit-native-write-stderr
   (format (if path "fatal: cannot exec '%s': %s\n" "error: cannot run %s: %s\n")
           command (ngit-transport--errno-string errno)))
  (when on-failure
    (ngit-native-write-stderr "fatal: Can't run specified command\n")
    (funcall on-failure))
  (ngit--die "fatal: Can't run specified command"))

(defun ngit-remote-ext--spawn (argv environment on-failure)
  "Start the helper given by ARGV."
  (let* ((command (car argv))
         (path (string-search "/" command))
         (executable (if path
                         (expand-file-name command)
                       (condition-case nil
                           (ngit-transport--executable command)
                         (ngit-fatal
                          (ngit-remote-ext--exec-failed command nil 2 on-failure)))))
         (argv (cons executable (cdr argv)))
         (conn (ngit-transport--spawn argv environment nil nil nil (cons "/bin/sh" argv) t))
         (errno (ngit-transport--exec-error conn)))
    (when errno
      (ngit-transport-close conn)
      (ngit-remote-ext--exec-failed command path errno on-failure))
    conn))

(defun ngit-remote-ext-open (template service environment &optional on-failure)
  "Launch TEMPLATE as an ext:: service and send any git-daemon request."
  (pcase-let* ((`(,argv ,repository ,host) (ngit-remote-ext--parse template service))
               (process-environment (copy-sequence environment)))
    (unless argv (ngit--die "fatal: empty ext:: command"))
    (setenv "GIT_EXT_SERVICE" service)
    (setenv "GIT_EXT_SERVICE_NOPREFIX" (string-remove-prefix "git-" service))
    (let ((conn (ngit-remote-ext--spawn argv process-environment on-failure)))
      (when repository
        (condition-case err
            (let* ((request (encode-coding-string
                             (concat service " " repository "\0"
                                     (and host (concat "host=" host "\0"))) 'utf-8)))
              (when (> (length request) 65516)
                (ngit--die "fatal: remote-ext repository request is too long"))
              (ngit-transport-write conn (concat (format "%04x" (+ 4 (length request))) request)))
          (error
           (ngit-transport-close conn)
           (signal (car err) (cdr err)))))
      conn)))

(defun ngit-remote-ext--warn-bad-command ()
  (ngit-native-write-stderr "Bad command"))

(defun ngit-remote-ext--bad-command (_command)
  "Report a rejected remote-ext control command."
  (ngit-remote-ext--warn-bad-command)
  (ngit--die-with 1 ""))

(defun ngit-cmd-remote-ext (_repo args)
  (unless (= (length args) 2)
    (ngit--die-with 129 "usage: git remote-ext <remote> <url>"))
  (ngit-remote-helper--serve
   (lambda (service) (ngit-remote-ext-open (cadr args) service process-environment))
   #'ngit-remote-ext--bad-command))

(provide 'ngit-remote-ext)
;;; ngit-remote-ext.el ends here
