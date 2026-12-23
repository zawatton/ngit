;;; startup-manifest.el --- Write the native client's image inventory -*- lexical-binding: t; -*-

(defun ngit-manifest--i64 (value)
  (let ((bytes (make-string 8 0)))
    (dotimes (i 8)
      (aset bytes i (logand 255 (ash value (* -8 i)))))
    (string-as-unibyte bytes)))

(defun ngit-manifest--time (address seconds)
  (ngit-manifest--i64 (+ (* (ptr-read-u64 address seconds) 1000000000)
                         (ptr-read-u64 address (+ seconds 8)))))

(defun ngit-manifest--record (entry address)
  (let* ((kind (aref entry 0))
         (path (substring entry 1)))
    (unless (= kind ?2)
      (when (memq kind '(?0 ?1)) (setq kind ?D))
      (let* ((owner (nl-ffi-memory-cstring path))
             (status (syscall-direct 262 -100 (nl-ffi-memory-address owner) address
                                     (if (memq kind '(?D ?A)) 256 0) 0 0)))
        (unwind-protect
            (if (= kind ?A)
                (unless (= status -2) (error "Manifest input appeared: %s" path))
              (unless (= status 0) (error "Cannot stat manifest input: %s" path))
              (when (and (= kind ?D)
                         (/= (logand #xf000 (ptr-read-u32 address 24)) #x4000))
                (error "Manifest directory changed: %s" path)))
          (nl-ffi-memory-release owner)))
      (insert (unibyte-string kind)
              (if (= kind ?I) "ngit.cold" path) "\0"
              (if (= kind ?A)
                  (make-string 40 0)
                (concat (ptr-read-bytes address 16)
                        (ptr-read-bytes (+ address 48) 8)
                        (ngit-manifest--time address 88)
                        (ngit-manifest--time address 104)))))))

(let ((inputs (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally (getenv "NGIT_MANIFEST_INPUTS"))
                (split-string (buffer-string) "\0" t)))
      (owner (nl-ffi-memory-allocate 144))
      (coding-system-for-write 'no-conversion))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert "NGITM01\0")
    (dolist (key '("RUNTIME" "ROOT" "LOOKUP" "BINARY"))
      (insert (string-as-unibyte (getenv (concat "NGIT_MANIFEST_" key))) "\0"))
    (dolist (entry inputs)
      (ngit-manifest--record entry (nl-ffi-memory-address owner)))
    (write-region nil nil (getenv "NGIT_MANIFEST_OUTPUT") nil 'silent)))
(kill-emacs 0)
