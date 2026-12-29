;;; ngit-show-index.el --- show pack index entries -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-cli-options)

(declare-function ngit--emit "ngit-cli" (&rest strings))
(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--die-with "ngit-cli" (status fmt &rest args))
(declare-function ngit-native-write-stderr "ngit-native" (text))
(declare-function ngit-cli-options--missing-option-value "ngit-cli-options" (command arg))

(defun ngit-show-index--u32 (data at)
  (+ (ash (aref data at) 24) (ash (aref data (+ at 1)) 16)
     (ash (aref data (+ at 2)) 8) (aref data (+ at 3))))

(defun ngit-show-index--hex (data at size)
  (mapconcat (lambda (byte) (format "%02x" byte))
             (string-to-list (substring data at (+ at size))) ""))

(defun ngit-show-index--read (data hash-size)
  "Emit the entries in DATA for object names of HASH-SIZE bytes."
  (let* ((len (length data))
         (versioned (and (>= len 8)
                         (= (ngit-show-index--u32 data 0) #xff744f63)))
         (base (if versioned 8 0))
         (entries-at (+ base (* 256 4)))
         (count 0))
    (when (< len 8)
      (ngit--die "fatal: unable to read header"))
    (when (and versioned (/= (ngit-show-index--u32 data 4) 2))
      (ngit--die "fatal: unknown index version"))
    (when (< len entries-at)
      (ngit--die "fatal: unable to read index"))
    (dotimes (i 256)
      (let ((next (ngit-show-index--u32 data (+ base (* i 4)))))
        (when (< next count)
          (ngit--die "fatal: corrupt index file"))
        (setq count next)))
    (if versioned
        (ngit-show-index--read-v2 data hash-size entries-at count)
      (let ((entry-size (+ 4 hash-size)))
        (dotimes (i count)
          (let ((at (+ entries-at (* i entry-size))))
            (when (> (+ at entry-size) len)
              (ngit--die "fatal: unable to read entry %d/%d" i count))
            (ngit--emit (format "%d %s\n"
                                (ngit-show-index--u32 data at)
                                (ngit-show-index--hex data (+ at 4) hash-size)))))))))

(defun ngit-show-index--read-v2 (data hash-size names-at count)
  "Emit COUNT entries from DATA with the name table at NAMES-AT."
  (let* ((len (length data))
         (crc-at (+ names-at (* count hash-size)))
         (offset-at (+ crc-at (* count 4)))
         (large-at (+ offset-at (* count 4)))
         (large-index 0))
    (when (< len crc-at)
      (ngit--die "fatal: unable to read sha1 %d/%d" (/ (- len names-at) hash-size) count))
    (when (< len offset-at)
      (ngit--die "fatal: unable to read crc %d/%d" (/ (- len crc-at) 4) count))
    (when (< len large-at)
      (ngit--die "fatal: unable to read 32b offset %d/%d" (/ (- len offset-at) 4) count))
    (dotimes (i count)
      (let ((offset (ngit-show-index--u32 data (+ offset-at (* i 4)))))
        (when (>= offset #x80000000)
          (unless (= (logand offset #x7fffffff) large-index)
            (ngit--die "fatal: inconsistent 64b offset index"))
          (when (> (+ large-at 8) len)
            (ngit--die "fatal: unable to read 64b offset %d" large-index))
          (setq offset (+ (ash (ngit-show-index--u32 data large-at) 32)
                          (ngit-show-index--u32 data (+ large-at 4)))
                large-at (+ large-at 8)
                large-index (1+ large-index)))
        (ngit--emit (format "%d %s (%08x)\n"
                            offset
                            (ngit-show-index--hex data (+ names-at (* i hash-size)) hash-size)
                            (ngit-show-index--u32 data (+ crc-at (* i 4)))))))))

(defconst ngit-show-index--usage
  (concat "usage: git show-index [--object-format=<hash-algorithm>]\n\n"
          "    --[no-]object-format <hash-algorithm>\n"
          "                          specify the hash algorithm to use\n\n"))

(defun ngit-cmd-show-index (_repo args)
  "Display offset and object name records from a pack index on stdin."
  (let (object-format)
    (while args
      (let* ((arg (pop args))
             (equals (string-match "=" arg))
             (name (if equals (substring arg 0 equals) arg)))
        (cond
         ((member arg '("-h" "--help"))
          (ngit--emit ngit-show-index--usage)
          (ngit--die-with 129 ""))
         ((string= arg "--") (setq args nil))
         ((and (string-prefix-p "--" name)
               (string-prefix-p name "--object-format"))
          (setq object-format
                (cond (equals (substring arg (1+ equals)))
                      (args (pop args))
                      (t (ngit-cli-options--missing-option-value
                          "show-index" "--object-format")))))
         ((and (string-prefix-p "--n" name)
               (string-prefix-p name "--no-object-format"))
          (when (string= name "--no-")
            (ngit-native-write-stderr
             "error: ambiguous option: no- (could be --no-object-format or --no-object-format)\n")
            (ngit--emit ngit-show-index--usage)
            (ngit--die-with 129 ""))
          (when equals
            (ngit--die-with 129 "error: option `no-object-format' takes no value"))
          (setq object-format nil))
         ((and (string-prefix-p "-" arg) (not (string= arg "-")))
          (ngit-native-write-stderr
           (concat (if (string-prefix-p "--" arg)
                       (format "error: unknown option `%s'\n" (substring arg 2))
                     (format "error: unknown switch `%c'\n" (aref arg 1)))
                   ngit-show-index--usage))
          (ngit--die-with 129 "")))))
    (let ((hash-size
           (cond ((null object-format) ngit-hash-raw)
                 ((string= object-format "sha1") 20)
                 ((string= object-format "sha256") 32)
                 (t (ngit--die "fatal: Unknown hash algorithm")))))
      (ngit-show-index--read (ngit-native-read-stdin) hash-size))))

(provide 'ngit-show-index)
;;; ngit-show-index.el ends here
