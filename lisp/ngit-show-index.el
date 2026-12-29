;;; ngit-show-index.el --- show pack index entries -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-cli-options)

(declare-function ngit--emit "ngit-cli" (fmt &rest args))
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

(defun ngit-cmd-show-index (_repo args)
  "Display offset and object name records from a pack index on stdin."
  (let ((hash-size ngit-hash-raw) (seen nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("-h" "--help"))
          (ngit--emit "usage: git show-index [--object-format=<hash-algorithm>]\n\n")
          (ngit--emit "    --[no-]object-format <hash-algorithm>\n                          specify the hash algorithm to use\n\n")
          (setq args nil seen 'help)
          (ngit--die-with 129 ""))
         ((string= arg "--") (setq args nil))
         ((or (string-prefix-p "--object-format=" arg)
              (and (string-prefix-p "--" arg)
                   (string-match "\\`\\(--[[:alnum:]-]+\\)=\\(.*\\)\\'" arg)
                   (string-prefix-p (match-string 1 arg) "--object-format")))
          (let ((value (substring arg (1+ (string-match "=" arg)))))
            (cond ((string= value "sha1") (setq hash-size 20))
                  ((string= value "sha256") (setq hash-size 32))
                  (t (ngit--die "fatal: Unknown hash algorithm")))))
         ((and (string-prefix-p "--" arg)
               (string-prefix-p arg "--object-format"))
          (if args
              (let ((format (pop args)))
                (cond ((string= format "sha1") (setq hash-size 20))
                      ((string= format "sha256") (setq hash-size 32))
                      (t (ngit--die "fatal: Unknown hash algorithm"))))
            (ngit-cli-options--missing-option-value "show-index" "--object-format")))
         ((and (string-prefix-p "-" arg) (not (string= arg "-")))
          (ngit-native-write-stderr
           (concat (if (string-prefix-p "--" arg)
                       (format "error: unknown option `%s'\n" (substring arg 2))
                     (format "error: unknown switch `%c'\n" (aref arg 1)))
                   "usage: git show-index [--object-format=<hash-algorithm>]\n\n"
                   "    --[no-]object-format <hash-algorithm>\n"
                   "                          specify the hash algorithm to use\n\n"))
          (ngit--die-with 129 ""))
         (t nil))))
    (unless (eq seen 'help)
      (let* ((data (ngit-native-read-stdin))
             (len (length data))
             (v2 (and (>= len 8) (= (ngit-show-index--u32 data 0) #xff744f63)))
             (base (if v2 8 0))
             (table (+ base (* 256 4)))
             (count (if (>= len (+ base (* 4 256)))
                        (ngit-show-index--u32 data (+ base (* 255 4))) -1))
             (hash-at table)
             (crc-at (+ hash-at (* count hash-size)))
             (offset-at (if v2 (+ crc-at (* count 4)) table))
             (large-count 0) (large-seen (make-hash-table :test 'eql))
             (bad-large nil) (bad-large-at nil) (i 0))
        (when (or (< count 0) (and v2 (/= (ngit-show-index--u32 data 4) 2))
                  (and (not v2) (> (+ offset-at (* count (+ 4 hash-size))
                                   (* hash-size 2)) len)))
          (if (< count 0)
              (ngit--die (if (< len 8) "fatal: unable to read header"
                           "fatal: unable to read index"))
            (ngit--die "fatal: corrupt pack index")))
        (when v2
          (let* ((names-end (+ hash-at (* count hash-size)))
                 (crc-end (+ names-end (* count 4)))
                 (offset-end (+ crc-end (* count 4))))
            (when (< len names-end)
              (ngit--die "fatal: unable to read sha1 %d/%d"
                         (max 0 (/ (- len hash-at) hash-size)) count))
            (when (< len crc-end)
              (ngit--die "fatal: unable to read crc %d/%d"
                         (max 0 (/ (- len names-end) 4)) count))
            (when (< len offset-end)
              (ngit--die "fatal: unable to read 32b offset %d/%d"
                         (max 0 (/ (- len crc-end) 4)) count)))
          (while (< i count)
            (let ((word (ngit-show-index--u32 data (+ offset-at (* i 4)))))
              (when (>= word #x80000000)
                (let ((slot (logand word #x7fffffff)))
                  (when (gethash slot large-seen)
                    (setq bad-large t bad-large-at i))
                  (puthash slot t large-seen)
                  (setq large-count (max large-count (1+ slot))))))
            (setq i (1+ i)))
          ;; show-index streams the entries and does not validate the trailer
          ;; when --object-format intentionally interprets another format.
          )
        (setq i 0)
        (while (< i count)
          (when (and bad-large (= i bad-large-at))
            (ngit--die "fatal: inconsistent 64b offset index"))
          (let* ((word (ngit-show-index--u32 data
                                            (if v2 (+ offset-at (* i 4))
                                              (+ offset-at (* i (+ 4 hash-size))))))
                 (offset (if (and v2 (>= word #x80000000))
                             (let ((slot (logand word #x7fffffff)))
                               (when (> (+ offset-at (* count 4) (* 8 (1+ slot))) len)
                                 (ngit--die "fatal: inconsistent 64b offset index"))
                               (+ (ash (ngit-show-index--u32 data
                                                       (+ offset-at (* count 4)
                                                          (* 8 slot))) 32)
                                (ngit-show-index--u32 data
                                                      (+ offset-at (* count 4)
                                                         (* 8 slot) 4))))
                           word))
                 (oid (ngit-show-index--hex data
                                             (if v2 (+ hash-at (* i hash-size))
                                               (+ hash-at (* i (+ 4 hash-size)) 4))
                                             hash-size)))
            (ngit--emit (if v2
                            (format "%d %s (%08x)\n" offset oid
                                    (ngit-show-index--u32 data (+ crc-at (* i 4))))
                          (format "%d %s\n" offset oid))))
          (setq i (1+ i)))
        (when (and v2 (not bad-large)
                   (/= (hash-table-count large-seen) large-count))
          (ngit--die "fatal: inconsistent 64b offset index"))))))

(provide 'ngit-show-index)
;;; ngit-show-index.el ends here
