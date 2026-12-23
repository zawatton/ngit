;;; compile-ngit-client.el --- write the static ngit client -*- lexical-binding: t; -*-

(require 'nelisp-aot-compiler)
(require 'cl-lib)

(defvar ngit-client-build--commands nil)

(defun ngit-client-build--commands (source)
  (with-temp-buffer
    (insert-file-contents (expand-file-name "ngit-cli.el" (file-name-directory source)))
    (goto-char (point-min))
    (re-search-forward "^(defconst ngit--commands\\_>")
    (goto-char (match-beginning 0))
    (mapcar #'car (cadr (nth 2 (read (current-buffer)))))))

(defun ngit-client-build--expand (form)
  (pcase form
    (`(sys ,number . ,args)
     (cons 'syscall-direct
           (mapcar #'ngit-client-build--expand
                   (cons number (append args (make-list (- 6 (length args)) 0))))))
    (`(literal ,ptr ,string)
     (let ((bytes (concat string "\0"))
           (offset 0)
           stores)
       (while (< offset (length bytes))
         (if (<= (+ offset 4) (length bytes))
             (progn
               (push (list 'ptr-write-u32 ptr offset
                           (cl-loop for i below 4
                                    sum (ash (aref bytes (+ offset i)) (* 8 i))))
                     stores)
               (setq offset (+ offset 4)))
           (push (list 'ptr-write-u8 ptr offset (aref bytes offset)) stores)
           (setq offset (1+ offset))))
       (cons 'progn (nreverse stores))))
    (`(known-command ,cmd ,scratch)
     (ngit-client-build--expand
      (cons 'or
            (mapcar (lambda (name)
                      `(progn (literal ,scratch ,name) (ncEqual ,cmd ,scratch)))
                    ngit-client-build--commands))))
    ((pred consp) (mapcar #'ngit-client-build--expand form))
    (_ form)))

(defun ngit-client-build--le (value width)
  (apply #'unibyte-string
         (cl-loop for i below width collect (logand 255 (ash value (* -8 i))))))

(defun ngit-client-build--symbol (unit name)
  (plist-get (cl-find name (plist-get unit :symbols)
                      :key (lambda (symbol) (plist-get symbol :name))
                      :test #'equal)
             :value))

(defun ngit-client-build--link (unit)
  (let* ((le #'ngit-client-build--le)
         (text (copy-sequence (plist-get unit :text)))
         (base #x400000)
         (start 176)
         ;; mov rdi,rsp; call ngitClientMain; mov edi,eax; mov eax,60; syscall
         (stub (concat (unibyte-string #x48 #x89 #xe7 #xe8)
                       (funcall le (+ 9 (ngit-client-build--symbol unit "ngitClientMain")) 4)
                       (unibyte-string #x89 #xc7 #xb8 60 0 0 0 #x0f #x05)))
         (size (+ start (length stub) (length text))))
    (when (or (plist-get unit :extern-symbols)
              (> (length (plist-get unit :data)) 0)
              (> (length (plist-get unit :rodata)) 0)
              (> (or (plist-get unit :bss-size) 0) 0))
      (error "ngit client must be self-contained"))
    (dolist (reloc (plist-get unit :relocs))
      (let* ((at (plist-get reloc :offset))
             (target (ngit-client-build--symbol unit (plist-get reloc :symbol)))
             (addend (or (plist-get reloc :addend) 0)))
        (unless (and (memq (plist-get reloc :type) '(pc32 plt32))
                     (integerp target) (<= 0 target) (< target (length text))
                     (<= 0 at) (<= (+ at 4) (length text)))
          (error "Invalid ngit client relocation %S" reloc))
        (let ((delta (funcall le (+ (- target at) addend) 4)))
          (dotimes (i 4) (aset text (+ at i) (aref delta i))))))
    (concat
     (unibyte-string 127 ?E ?L ?F 2 1 1 0 0 0 0 0 0 0 0 0)
     (funcall le 2 2) (funcall le 62 2) (funcall le 1 4)
     (funcall le (+ base start) 8) (funcall le 64 8) (funcall le 0 8)
     (funcall le 0 4) (funcall le 64 2) (funcall le 56 2) (funcall le 2 2)
     (funcall le 0 2) (funcall le 0 2) (funcall le 0 2)
     (funcall le 1 4) (funcall le 5 4) (funcall le 0 8)
     (funcall le base 8) (funcall le base 8)
     (funcall le size 8) (funcall le size 8) (funcall le 4096 8)
     ;; PT_GNU_STACK, read/write and no execute permission.
     (funcall le #x6474e551 4) (funcall le 6 4)
     (funcall le 0 8) (funcall le 0 8) (funcall le 0 8)
     (funcall le 0 8) (funcall le 0 8) (funcall le 16 8)
     stub text)))

(defun ngit-client-build--write-deps (file compiler id)
  (let ((directory (file-name-as-directory compiler))
        files)
    (dolist (entry load-history)
      (let ((path (car entry)))
        (when (and path (string-prefix-p directory path)
                   (string-match-p "\\.elc?\\'" path))
          (push (substring path (length directory)) files))))
    (unless files (error "No NeLisp compiler dependencies recorded"))
    (let ((coding-system-for-write 'utf-8-unix))
      (with-temp-file file
        (insert id "\n" (mapconcat #'identity (delete-dups files) "\n") "\n")))))

(let* ((source (pop command-line-args-left))
       (output (pop command-line-args-left))
       (build-stamp (pop command-line-args-left))
       (deps-output (pop command-line-args-left))
       (compiler (pop command-line-args-left))
       (compiler-id (pop command-line-args-left))
       (ngit-client-build--commands (ngit-client-build--commands source))
       (forms (with-temp-buffer
                (insert-file-contents source)
                (goto-char (point-min))
                (let ((program (read (current-buffer))))
                  (unless (eq (car-safe program) 'seq)
                    (error "Expected ngit client seq"))
                  (ngit-client-build--expand program))))
       (nelisp-aot-compiler--runtime-entry-params nil)
       (unit (nelisp-aot-compile-to-link-unit forms :arch 'x86_64 :format 'elf))
       (data (ngit-client-build--link unit))
       (modified (and build-stamp (file-attribute-modification-time
                                   (file-attributes build-stamp))))
       (temp (make-temp-file (concat output ".")))
       deps-temp)
  (unwind-protect
      (progn
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert data)
          (let ((coding-system-for-write 'no-conversion))
            (write-region (point-min) (point-max) temp nil 'silent)))
        (set-file-modes temp #o755)
        (when modified (set-file-times temp modified))
        (when deps-output
          (setq deps-temp (make-temp-file (concat deps-output ".")))
          (ngit-client-build--write-deps deps-temp compiler compiler-id)
          (set-file-times deps-temp modified)
          (rename-file deps-temp deps-output t))
        (rename-file temp output t))
    (when (file-exists-p temp) (delete-file temp))
    (when (and deps-temp (file-exists-p deps-temp)) (delete-file deps-temp))))
