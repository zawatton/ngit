;;; ngit-remote-fd.el --- Git's fd:: helper -*- lexical-binding: t; -*-

(require 'ngit-remote-helper)

(defun ngit-remote-fd--parse (url)
  "Return the input and output descriptors named by URL."
  (let* ((number "[ \t\n\r\f\v]*\\([+-]?[0-9]+\\)")
         (pattern (concat "\\`" number "\\(?:," number "\\)?\\(?:/\\|\\'\\)")))
    (unless (string-match pattern url)
      (ngit--die "fatal: Bad URL syntax"))
    (let* ((input (string-to-number (match-string 1 url)))
           (output (if (match-beginning 2) (string-to-number (match-string 2 url)) input)))
      ;; The helper reads a signed long and uses the low bits as a file descriptor.
      (mapcar (lambda (descriptor)
                (let ((native (logand #xffffffff
                                      (max (- (ash 1 63)) (min (1- (ash 1 63)) descriptor)))))
                  (if (> native #x7fffffff) (- native (ash 1 32)) native)))
              (list input output)))))

(defun ngit-remote-fd--connect (input output)
  (when (< (syscall-direct 72 input 1 0 0 0 0) 0)
    (ngit--die (concat "error: read(remote input) failed: Bad file descriptor\n"
                       "error: Program to git copy thread failed\n"
                       "fatal: Copying data between file descriptors failed")))
  (vector 'ngit-transport 0 output input nil nil nil nil nil nil
          (if (= input output) 'socket 'fd)))

(defun ngit-remote-fd-open (url)
  (apply #'ngit-remote-fd--connect (ngit-remote-fd--parse url)))

(defun ngit-cmd-remote-fd (_repo args)
  (unless (= (length args) 2)
    (ngit--die-with 129 "usage: git remote-fd <remote> <url>"))
  (let ((fds (ngit-remote-fd--parse (cadr args))))
    (ngit-remote-helper--serve
     (lambda (_service) (apply #'ngit-remote-fd--connect fds))
     (lambda (command)
       (ngit--die "fatal: Bad command: %s"
                  (replace-regexp-in-string "[\001-\010\013-\037\177]" "?" command))))))

(provide 'ngit-remote-fd)
;;; ngit-remote-fd.el ends here
