;;; ngit-remote-helper.el --- stdio protocol for native transport helpers -*- lexical-binding: t; -*-

(require 'ngit-transport-process)

(defun ngit-remote-helper--line (stdio)
  "Read one helper command without buffering the raw bytes after it."
  (let (bytes byte (size 0))
    (while (and (setq byte (ngit-transport-read stdio 1))
                (not (equal byte "\n")))
      (push byte bytes)
      (when (> (cl-incf size) 65520)
        (ngit--die "fatal: helper command is too long")))
    (when (or byte bytes)
      (let* ((line (apply #'concat (nreverse bytes)))
             (command (substring line 0 (string-search "\0" line))))
        (replace-regexp-in-string "[ \t\r]+\\'" "" command)))))

(defun ngit-remote-helper--copy (conn)
  "Forward stdio and CONN in both directions until the peer closes."
  (ngit-native--with-memory (poll 16)
    (ngit-native--with-memory (buffer 8192)
      (let ((poll-address (nl-ffi-memory-address poll))
            (buffer-address (nl-ffi-memory-address buffer))
            ;; Each route holds the current source, destination, size and offset.
            (routes (vector (vector 0 (aref conn 2) 0 0)
                            (vector (aref conn 3) 1 0 0))))
        (while (>= (aref (aref routes 1) 0) 0)
          (dotimes (i 2)
            (let* ((route (aref routes i))
                   (pending (> (aref route 2) (aref route 3)))
                   (slot (* i 8)))
              (ptr-write-u32 poll-address slot (logand #xffffffff (aref route (if pending 1 0))))
              (ptr-write-u32 poll-address (+ slot 4) (if pending 4 1))))
          (let ((ready (syscall-direct 7 poll-address 2 -1 0 0 0)))
            (unless (= ready -4)
              (when (< ready 0)
                (ngit--die "fatal: transport poll failed (errno %d)" (- ready)))
              (dotimes (i 2)
                (let* ((route (aref routes i))
                       (size (aref route 2))
                       (offset (aref route 3))
                       (address (+ buffer-address (* i 4096))))
                  (when (/= 0 (ptr-read-u8 poll-address (+ (* i 8) 6)))
                    (let* ((writing (< offset size))
                           (count (if writing
                                      (syscall-direct 1 (aref route 1) (+ address offset)
                                                      (- size offset) 0 0 0)
                                    (syscall-direct 0 (aref route 0) address 4096 0 0 0))))
                      (cond
                       ((= count -4) nil)
                       ((< count 0)
                        (ngit--die "fatal: Copying data between file descriptors failed"))
                       (writing (aset route 3 (+ offset count)))
                       ((= count 0)
                        (aset route 0 -1)
                        (when (= i 0) (ngit-transport-finish-write conn)))
                       (t (aset route 2 count) (aset route 3 0))))))))))))))

(defun ngit-remote-helper--serve (open bad-command)
  "Read helper requests and call OPEN with the selected service."
  (catch 'connected
    (let ((stdio (vector 'ngit-transport 0 1 0 nil nil))
          line)
      (while (setq line (ngit-remote-helper--line stdio))
        (cond
         ((equal line "capabilities") (ngit-transport-write stdio "*connect\n\n"))
         ((string-prefix-p "connect " line)
          (ngit-transport-write stdio "\n")
          (let ((conn (funcall open (substring line 8))) status)
            (unwind-protect
                (ngit-remote-helper--copy conn)
              (setq status (ngit-transport-close conn)))
            (throw 'connected status)))
         (t (funcall bad-command line)))))
    0))

(provide 'ngit-remote-helper)
;;; ngit-remote-helper.el ends here
