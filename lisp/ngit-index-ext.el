;;; ngit-index-ext.el --- optional index extensions -*- lexical-binding: t; -*-

;; EWAH bitmaps and the extensions ngit keeps beside TREE and REUC: the
;; untracked cache (UNTR) and the file system monitor state (FSMN).
;; Loaded only when an index or the configuration asks for one of them.

(require 'ngit-config)

;;;; EWAH bitmaps
;; A 64-bit word is handled as two 32-bit halves or as eight bytes, since
;; not every word fits a fixnum.

(defun ngit-ewah--u32 (v)
  (unibyte-string (logand (ash v -24) 255) (logand (ash v -16) 255)
                  (logand (ash v -8) 255) (logand v 255)))

(defun ngit-ewah-decode (s pos)
  "Decode the EWAH bitmap in S at POS; return (POSITIONS . NEXT-POS).
POSITIONS are the set bits in increasing order."
  (let* ((count (ngit--be32 s (+ pos 4)))
         (p (+ pos 8)) (left count) (bit 0) (out nil))
    (while (> left 0)
      (let* ((hi (ngit--be32 s p)) (lo (ngit--be32 s (+ p 4)))
             (run (logior (ash lo -1) (ash (logand hi 1) 31)))
             (literals (ash hi -1)))
        (setq p (+ p 8) left (1- left))
        (if (= (logand lo 1) 1)
            (dotimes (_ (* 64 run)) (push bit out) (setq bit (1+ bit)))
          (setq bit (+ bit (* 64 run))))
        (dotimes (_ literals)
          (dotimes (i 8)
            (let ((byte (aref s (+ p (- 7 i)))))
              (unless (= byte 0)
                (dotimes (j 8)
                  (when (/= 0 (logand byte (ash 1 j)))
                    (push (+ bit (* i 8) j) out))))))
          (setq p (+ p 8) bit (+ bit 64) left (1- left)))))
    (cons (nreverse out) (+ p 4))))

(defun ngit-ewah-encode (positions)
  "Encode the increasing bit POSITIONS as a serialized EWAH bitmap."
  (let ((bit-size 0) (words nil) (k -1) (current nil))
    ;; Collect the nonzero words as (INDEX . BYTES).
    (dolist (b positions)
      (let ((w (/ b 64)))
        (unless (= w k)
          (setq k w current (make-vector 8 0))
          (push (cons w current) words))
        (let ((at (- 7 (/ (% b 64) 8))))
          (aset current at (logior (aref current at) (ash 1 (% b 8)))))
        (setq bit-size (1+ b))))
    (setq words (nreverse words))
    (let ((groups nil) (next 0))
      ;; A group is [ONES RUN LITERALS]: RUN equal words, then literals.
      (while words
        (let* ((index (car (car words)))
               (zeros (- index next))
               (full (ngit-ewah--full-p (cdr (car words))))
               (ones 0) (literals nil))
          (if (and full (= zeros 0))
              (while (and words (= (car (car words)) (+ index ones))
                          (ngit-ewah--full-p (cdr (car words))))
                (setq ones (1+ ones) words (cdr words)))
            nil)
          (setq next (if (> ones 0) (+ index ones) index))
          (while (and words (= (car (car words)) next)
                      (not (ngit-ewah--full-p (cdr (car words)))))
            (push (cdr (pop words)) literals)
            (setq next (1+ next)))
          (when (and (= ones 0) (null literals) words (= (car (car words)) next))
            ;; A full word after zeros: emit the zeros on their own.
            nil)
          (push (vector (> ones 0) (if (> ones 0) ones zeros) (nreverse literals))
                groups)))
      (unless groups (setq groups (list (vector nil 0 nil))))
      (let ((parts nil) (total 0) (last 0))
        (dolist (g (nreverse groups))
          (let* ((run (aref g 1)) (literals (aref g 2)) (n (length literals))
                 (lo (logior (if (aref g 0) 1 0) (logand (ash run 1) #xffffffff)))
                 (hi (logior (ash run -31) (ash n 1))))
            (setq last total total (+ total 1 n))
            (push (ngit-ewah--u32 hi) parts)
            (push (ngit-ewah--u32 lo) parts)
            (dolist (w literals) (push (apply #'unibyte-string (append w nil)) parts))))
        (concat (ngit-ewah--u32 bit-size) (ngit-ewah--u32 total)
                (apply #'concat (nreverse parts)) (ngit-ewah--u32 last))))))

(defun ngit-ewah--full-p (word)
  (and (= (aref word 0) 255) (= (aref word 1) 255) (= (aref word 2) 255)
       (= (aref word 3) 255) (= (aref word 4) 255) (= (aref word 5) 255)
       (= (aref word 6) 255) (= (aref word 7) 255)))

;;;; Settings

(defun ngit-index-ext-many-files-p (repo)
  (ngit-config-bool repo "feature.manyFiles" nil))

(defun ngit-index-ext-default-version (repo)
  "Return the format version of a new index, as git chooses it."
  (let ((value (or (getenv "GIT_INDEX_VERSION") (ngit-config-get repo "index.version"))))
    (cond
     ((null value) (if (ngit-index-ext-many-files-p repo) 4 2))
     ((and (stringp value) (member value '("2" "3" "4"))) (string-to-number value))
     (t (ngit-native-write-stderr
         (format "warning: %s set, but the value is invalid.\nUsing version 3\n"
                 (if (getenv "GIT_INDEX_VERSION") "GIT_INDEX_VERSION" "index.version")))
        3))))

(defun ngit-index-ext-untracked-setting (repo)
  "Return `true', `false' or `keep' for core.untrackedCache."
  (let ((value (ngit-config-get repo "core.untrackedcache")))
    (cond ((null value) (if (ngit-index-ext-many-files-p repo) 'true 'keep))
          ((equal value "keep") 'keep)
          ((ngit-config-bool repo "core.untrackedcache" nil) 'true)
          (t 'false))))

(defun ngit-index-ext-fsmonitor-p (repo)
  "Non-nil when core.fsmonitor enables a file system monitor."
  (let ((value (ngit-config-get repo "core.fsmonitor")))
    (and value (not (member (if (stringp value) (downcase value) value)
                            '("false" "no" "off" "0" ""))))))

;;;; Untracked cache
;; Only an empty cache is written: git fills it in again.

(defun ngit-index-ext-untracked-ident (repo)
  (format "Location %s, system %s"
          (directory-file-name (file-truename (ngit-repo-toplevel repo)))
          (cond ((eq system-type 'darwin) "Darwin")
                ((eq system-type 'windows-nt) "Windows")
                (t "Linux"))))

(defun ngit-index-ext--untracked (repo)
  (let* ((ident (concat (encode-coding-string (ngit-index-ext-untracked-ident repo) 'utf-8)
                        "\0"))
         (all (equal (ngit-config-get repo "status.showuntrackedfiles") "all")))
    (concat (ngit--encode-varint (length ident)) ident
            (make-string 72 0) (ngit-ewah--u32 (if all 0 6))
            (make-string (* 2 ngit-hash-raw) 0) ".gitignore\0\0")))

;;;; File system monitor

(defun ngit-index-ext-fsmonitor-state (index)
  "Return (TOKEN . DIRTY-POSITIONS) of INDEX's FSMN data, or nil."
  (let* ((raw (aref index 1))
         (range (plist-get (ngit-index-extra index) :fsmn)))
    (when (and range (= (ngit--be32 raw (car range)) 2))
      (let* ((start (+ (car range) 4))
             (nul (ngit--byte-pos raw 0 start)))
        (cons (substring raw start nul)
              (car (ngit-ewah-decode raw (+ nul 5))))))))

(defun ngit-index-ext--fsmonitor (index entries)
  (let* ((state (ngit-index-ext-fsmonitor-state index))
         (valid (make-hash-table :test 'eql))
         (old (aref index 0))
         (dirty nil) (i 0) (n (length entries)))
    (when state
      (let ((bad (make-hash-table :test 'eql)))
        (dolist (p (cdr state)) (puthash p t bad))
        (dotimes (k (length old))
          (let ((pos (aref (aref old k) 4)))
            (when (and pos (not (gethash k bad))) (puthash pos t valid))))))
    (while (< i n)
      (let ((e (aref entries i)))
        (unless (if (aref e 4)
                    (gethash (aref e 4) valid)
                  (memq 'fsmonitor-valid (aref e 5)))
          (push i dirty)))
      (setq i (1+ i)))
    (let ((bitmap (ngit-ewah-encode (nreverse dirty))))
      (concat (ngit-ewah--u32 2)
              (if state (car state)
                (format "%d000000000" (truncate (float-time))))
              "\0" (ngit-ewah--u32 (length bitmap)) bitmap))))

;;;; The extensions that follow REUC

(defun ngit-index-ext--section (signature data)
  (concat signature (ngit--be32-bytes (length data)) data))

(defun ngit-index-ext-tail (repo index entries)
  "Return the UNTR and FSMN extensions to write for ENTRIES."
  (let* ((extra (ngit-index-extra index))
         (untracked (plist-get extra :untracked-option))
         (fsmonitor (plist-get extra :fsmonitor-option))
         (parts nil))
    (when (and (ngit-repo-toplevel repo)
               (pcase (or untracked (ngit-index-ext-untracked-setting repo))
                 ((or 'true 'enable) t)
                 ((or 'false 'disable) nil)
                 (_ (plist-get extra :untr))))
      (push (ngit-index-ext--section "UNTR" (ngit-index-ext--untracked repo)) parts))
    (when (pcase fsmonitor
            ('enable t)
            ('disable nil)
            (_ (ngit-index-ext-fsmonitor-p repo)))
      (push (ngit-index-ext--section "FSMN" (ngit-index-ext--fsmonitor index entries))
            parts))
    (apply #'concat (nreverse parts))))

(provide 'ngit-index-ext)
;;; ngit-index-ext.el ends here
