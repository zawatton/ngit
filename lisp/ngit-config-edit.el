;;; ngit-config-edit.el --- config file editing as config.c does -*- lexical-binding: t; -*-

;;; Commentary:

;; Split from ngit-branch so that `git config' need not load branch.

;;; Code:

;; The core modules are preloaded at run time; the compiler needs their
;; special variables and functions (it used to get them through ngit-branch).
(eval-when-compile (require 'ngit-log))
(defun ngit--cfg-space-p (c) (memq c '(?\s ?\t ?\n ?\r ?\f ?\v)))

(defun ngit--cfg-alpha-p (c) (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))))

(defun ngit--cfg-keychar-p (c)
  (or (ngit--cfg-alpha-p c) (and (>= c ?0) (<= c ?9)) (= c ?-)))

(defun ngit--cfg-parse-section (text pos)
  "Parse a section header after `[' at POS; return (VAR . END) where VAR
is \"section.subsection\" (section lowercased) and END follows `]'."
  (let ((n (length text)) (name nil) (sub nil) (i pos))
    (while (and (< i n) (or (ngit--cfg-keychar-p (aref text i)) (= (aref text i) ?.)))
      (push (downcase (aref text i)) name)
      (setq i (1+ i)))
    (when (and (< i n) (ngit--cfg-space-p (aref text i)))
      (while (and (< i n) (ngit--cfg-space-p (aref text i))) (setq i (1+ i)))
      (when (and (< i n) (= (aref text i) ?\"))
        (setq i (1+ i))
        (while (and (< i n) (/= (aref text i) ?\"))
          (when (= (aref text i) ?\\) (setq i (1+ i)))
          (when (< i n) (push (aref text i) sub))
          (setq i (1+ i)))
        (setq i (1+ i))))
    (while (and (< i n) (/= (aref text i) ?\])) (setq i (1+ i)))
    (cons (concat (apply #'string (nreverse name))
                  (if sub (concat "." (apply #'string (nreverse sub))) ""))
          (min n (1+ i)))))

(defun ngit--cfg-parse-entry (text pos)
  "Parse an entry starting at POS; return (NAME VALUE END), END after the
line's newline.  VALUE is t for a key without `='."
  (let ((n (length text)) (i pos) (name nil) (value nil))
    (while (and (< i n) (ngit--cfg-keychar-p (aref text i)))
      (push (downcase (aref text i)) name)
      (setq i (1+ i)))
    (while (and (< i n) (memq (aref text i) '(?\s ?\t))) (setq i (1+ i)))
    (if (or (>= i n) (/= (aref text i) ?=))
        ;; No value: the rest of the line (a comment at most).
        (progn
          (while (and (< i n) (/= (aref text i) ?\n)) (setq i (1+ i)))
          (setq value t))
      (setq i (1+ i))
      (let ((quote nil) (comment nil) (acc nil) (done nil))
        (while (and (< i n) (not done))
          (let ((c (aref text i)))
            (cond
             ((= c ?\n) (if quote (setq i (1+ i)) (setq done t)))
             (comment (setq i (1+ i)))
             ((and (not quote) (memq c '(?\; ?#))) (setq comment t i (1+ i)))
             ((= c ?\\)
              (let ((d (and (< (1+ i) n) (aref text (1+ i)))))
                (cond ((eq d ?\n) nil)
                      ((eq d ?n) (push ?\n acc))
                      ((eq d ?t) (push ?\t acc))
                      ((eq d ?b) (when acc (pop acc)))
                      (d (push d acc)))
                (setq i (+ i 2))))
             ((= c ?\") (setq quote (not quote) i (1+ i)))
             (t (push c acc) (setq i (1+ i))))))
        (setq value (string-trim-right (apply #'string (nreverse acc))))))
    (when (< i n) (setq i (1+ i)))
    (list (apply #'string (nreverse name)) value i)))

(defun ngit--cfg-events (text &optional source)
  "Parse events of config TEXT: a vector of [TYPE BEGIN END VAR VALUE],
TYPE one of whitespace, comment, section, entry; VAR the section for a
section event and the full key for an entry."
  (let ((n (length text)) (pos 0) (line 1) (events nil) (base "") (comment nil) (prev nil))
    (while (< pos n)
      (let ((c (aref text pos)))
        (cond
         ((= c ?\n)
          (unless (eq (car prev) 'whitespace)
            (setq prev (list 'whitespace pos nil nil))
            (push prev events))
          (setq comment nil line (1+ line) pos (1+ pos)))
         (comment (setq pos (1+ pos)))
         ((ngit--cfg-space-p c)
          (unless (eq (car prev) 'whitespace)
            (setq prev (list 'whitespace pos nil nil))
            (push prev events))
          (setq pos (1+ pos)))
         ((memq c '(?# ?\;))
          (setq prev (list 'comment pos nil nil) comment t)
          (push prev events)
          (setq pos (1+ pos)))
         ((= c ?\[)
          (let ((r (ngit--cfg-parse-section text (1+ pos))))
            (setq base (car r))
            (setq prev (list 'section pos (car r) nil))
            (push prev events)
            (setq pos (cdr r))))
         ((ngit--cfg-alpha-p c)
          (let ((r (ngit--cfg-parse-entry text pos)))
            (setq prev (list 'entry pos (concat base "." (nth 0 r)) (nth 1 r)))
            (push prev events)
            (setq pos (nth 2 r))))
         (t (if source (ngit--die "fatal: bad config line %d in file %s" line source) (ngit--die "fatal: bad config line in %s" "config"))))))
    (setq events (nreverse events))
    ;; Each event ends where the next one begins.
    (let ((v (make-vector (length events) nil)) (i 0) (rest events))
      (while rest
        (let ((e (car rest)) (next (cadr rest)))
          (aset v i (vector (nth 0 e) (nth 1 e) (if next (nth 1 next) n) (nth 2 e) (nth 3 e))))
        (setq rest (cdr rest) i (1+ i)))
      v)))

(defun ngit--cfg-split-key (key)
  "Return (BASE . NAME) of KEY: BASE \"section.sub\" normalized, NAME as spelled."
  (let ((last (let ((i (1- (length key)))) (while (and (>= i 0) (/= (aref key i) ?.)) (setq i (1- i))) i))
        (first (string-search "." key)))
    (cons (concat (downcase (substring key 0 first)) (substring key first last))
          (substring key (1+ last)))))

(defun ngit--cfg-section-header (base)
  "store_create_section for BASE (\"section.sub\" or \"section\")."
  (let ((dot (string-search "." base)))
    (if (null dot)
        (concat "[" base "]\n")
      (concat "[" (substring base 0 dot) " \""
              (mapconcat (lambda (ch) (if (memq ch '(?\" ?\\)) (string ?\\ ch) (string ch)))
                         (substring base (1+ dot)) "")
              "\"]\n"))))

(defun ngit--cfg-pair (name value)
  "write_pair: \"\\tNAME = VALUE\\n\" with git's quoting."
  (let ((quote (if (or (and (> (length value) 0) (= (aref value 0) ?\s))
                       (seq-find (lambda (ch) (memq ch '(?\; ?# ?\r))) value)
                       (and (> (length value) 0) (= (aref value (1- (length value))) ?\s)))
                   "\"" "")))
    (concat "\t" name " = " quote
            (mapconcat (lambda (ch)
                         (pcase ch
                           (?\n "\\n") (?\t "\\t") (?\" "\\\"") (?\\ "\\\\")
                           (_ (string ch))))
                       value "")
            quote "\n")))

(defvar ngit-config-file-override nil
  "When non-nil, the file that configuration writes go to.")

(defun ngit--config-file (repo)
  (or ngit-config-file-override
      (expand-file-name "config" (ngit-repo-commondir repo))))

(defun ngit--config-write (repo text &optional path)
  (let* ((file (or path (ngit--config-file repo)))
         (mode (or (and (file-exists-p file) (file-modes file))
                   (ngit-native-creation-mode #o666)))
         (lock (ngit-lock file (if (= mode #o600) #o600 'defer))))
    (ngit-commit-lock lock (encode-coding-string text 'utf-8) mode)
    (ngit--config-invalidate)))

(defun ngit-config-set (repo key value &optional add)
  "Set KEY to VALUE in REPO's config, or unset it when VALUE is nil; with
ADD, append another value (git's CONFIG_REGEX_NONE).  Return nil when
nothing was set (git's CONFIG_NOTHING_SET)."
  (let* ((file (ngit--config-file repo))
         (text (and (file-exists-p file) (decode-coding-string (ngit--read-file file) 'utf-8)))
         (split (ngit--cfg-split-key key))
         (base (car split))
         (full (concat base "." (downcase (cdr split)))))
    (if (null text)
        (when value
          (ngit--config-write repo (concat (ngit--cfg-section-header base)
                                           (ngit--cfg-pair (cdr split) value)))
          t)
      (let* ((events (ngit--cfg-events text))
             (nev (length events))
             (slot nil) (matches nil) (key-seen nil) (section-seen nil) (in-keys nil)
             (keys-flags (make-vector nev nil)))
        ;; store_aux_event and store_aux.
        (dotimes (i nev)
          (let ((e (aref events i)))
            (pcase (aref e 0)
              ('section
               (setq in-keys (string= (aref e 3) base))
               (aset keys-flags i in-keys)
               (when in-keys
                 (setq section-seen t)
                 (unless key-seen (setq slot i))))
              ('entry
               (let ((match (and (not add) (string= (aref e 3) full))))
                 (cond (key-seen (when match (push i matches)))
                       (in-keys
                        (setq slot i section-seen t)
                        (when match (setq key-seen t) (push i matches)))))))))
        (setq matches (nreverse matches))
        (cond
         ((and (null matches) (null value)) nil)
         ((and (cdr matches) value) nil)
         (t
          (let ((seen (vconcat (or matches (list (or slot (max 0 (1- nev)))))))
                (out nil) (copy-begin 0) (n (length text)) (k 0))
            (while (< k (length seen))
              (let* ((j (aref seen k)) (e (aref events j)) (copy-end 0) (replace-end 0))
                (if (not key-seen)
                    (progn
                      (setq copy-end (if (> nev 0) (aref e 2) 0))
                      (when (and (> copy-end 0) (< copy-end n)
                                 (/= (aref text (1- copy-end)) ?\n)
                                 (= (aref text copy-end) ?\n))
                        (setq copy-end (1+ copy-end)))
                      (setq replace-end copy-end))
                  (setq replace-end (aref e 2) copy-end (aref e 1))
                  (unless value
                    (let ((r (ngit--cfg-maybe-remove-section events keys-flags seen k)))
                      (when r
                        (setq k (nth 0 r) copy-end (nth 1 r) replace-end (nth 2 r)))))
                  (while (and (> copy-end 0)
                              (let ((c (aref text (1- copy-end))))
                                (and (ngit--cfg-space-p c) (/= c ?\n))))
                    (setq copy-end (1- copy-end))))
                (when (> copy-end copy-begin)
                  (push (substring text copy-begin copy-end) out)
                  (when (/= (aref text (1- copy-end)) ?\n) (push "\n" out)))
                (setq copy-begin replace-end))
              (setq k (1+ k)))
            (when value
              (unless section-seen (push (ngit--cfg-section-header base) out))
              (push (ngit--cfg-pair (cdr split) value) out))
            (when (< copy-begin n) (push (substring text copy-begin) out))
            (ngit--config-write repo (apply #'concat (nreverse out)))
            t)))))))

;;;; Several writes at once

(defun ngit--config-current-text (repo)
  (let ((file (ngit--config-file repo)))
    (and (file-exists-p file) (decode-coding-string (ngit--read-file file) 'utf-8))))

(defun ngit--config-split-end (text)
  "Split TEXT where `ngit-config-set' adds a new section: (HEAD . TAIL)."
  (if (null text)
      (cons "" "")
    (let* ((events (ngit--cfg-events text))
           (pos (if (> (length events) 0) (aref (aref events (1- (length events))) 2) 0)))
      (when (and (> pos 0) (< pos (length text))
                 (/= (aref text (1- pos)) ?\n) (= (aref text pos) ?\n))
        (setq pos (1+ pos)))
      (cons (concat (substring text 0 pos)
                    (if (and (> pos 0) (/= (aref text (1- pos)) ?\n)) "\n" ""))
            (substring text pos)))))

(defun ngit-config-set-batch (repo writes)
  "Apply WRITES to REPO's configuration, in order.
Each element is (KEY . VALUE), or (:add KEY . VALUE) to append another
value; a nil VALUE unsets KEY.  The bytes are those of one
`ngit-config-set' per element, but the file is written only once for the
elements that only extend new sections."
  (when writes
    (let ((original (let ((text (ngit--config-current-text repo)) names)
                      (when text
                        (dolist (event (append (ngit--cfg-events text) nil))
                          (when (eq (aref event 0) 'section) (push (aref event 3) names))))
                      names))
          ;; HEAD (reversed parts) and TAIL of the file not yet written;
          ;; LAST is the section at the end of HEAD and KEYS its variables.
          (head nil) (tail nil) (appended nil) (last nil) (keys nil))
      (let ((flush (lambda ()
                     (when head
                       (let ((text (apply #'concat (append (reverse head) (list tail)))))
                         (setq head nil last nil)
                         (ngit--config-write repo text))))))
        (unwind-protect
            (dolist (write writes)
              (let* ((add (eq (car write) :add))
                     (pair (if add (cdr write) write))
                     (value (cdr pair))
                     (split (ngit--cfg-split-key (car pair)))
                     (base (car split))
                     (name (downcase (cdr split)))
                     (new (not (or (member base original) (member base appended))))
                     (ours (equal base last)))
                (cond
                 ;; Nothing to unset in a section that is not in the file.
                 ((and (null value) (or new (and ours (not (member name keys))))))
                 ((and value (or new ours) (or add new (not (member name keys))))
                  (unless ours
                    (unless head
                      (let ((end (ngit--config-split-end (ngit--config-current-text repo))))
                        (setq head (list (car end)) tail (cdr end))))
                    (push (ngit--cfg-section-header base) head)
                    (push base appended)
                    (setq last base keys nil))
                  (push (ngit--cfg-pair (cdr split) value) head)
                  (push name keys))
                 (t (funcall flush)
                    (ngit-config-set repo (car pair) value add)))))
          ;; An error leaves what the elements before it wrote.
          (funcall flush))))))

(defun ngit--cfg-maybe-remove-section (events keys-flags seen k)
  "maybe_remove_section for the entry SEEN[K]: return (K BEGIN END) to
remove the whole section, or nil to remove the entry only."
  (catch 'keep
    (let ((i (aref seen k)) (section-seen nil) (stop nil))
      (while (and (not stop) (> i 0))
        (let ((type (aref (aref events (1- i)) 0)))
          (cond ((eq type 'comment) (throw 'keep nil))
                ((eq type 'entry)
                 (if section-seen (setq stop t) (throw 'keep nil)))
                ((eq type 'section)
                 (if (aref keys-flags (1- i))
                     (setq section-seen t)
                   (setq stop t)))))
        (unless stop (setq i (1- i))))
      (let ((begin (aref (aref events i) 1))
            (i (1+ (aref seen k)))
            (nev (length events))
            (stop nil))
        (while (and (not stop) (< i nev))
          (let ((type (aref (aref events i) 0)))
            (cond ((eq type 'comment) (throw 'keep nil))
                  ((eq type 'section)
                   (if (aref keys-flags i) (setq i (1+ i)) (setq stop t)))
                  ((eq type 'entry)
                   (setq k (1+ k))
                   (if (and (< k (length seen)) (= i (aref seen k)))
                       (setq i (1+ i))
                     (throw 'keep nil)))
                  (t (setq i (1+ i))))))
        (list k begin (if (< i nev) (aref (aref events i) 1) (aref (aref events (1- nev)) 2)))))))

(defun ngit--cfg-section-name-match (buf name)
  "section_name_match: offset after the header in BUF when it is section
NAME (\"branch.x\"), else 0."
  (let ((n (length buf)) (nlen (length name)) (i 1) (j 0) (dot nil) (brk nil)
        (at (lambda (s idx len) (if (< idx len) (aref s idx) 0))))
    (if (or (= n 0) (/= (aref buf 0) ?\[))
        0
      (while (and (not brk) (< i n) (/= (aref buf i) ?\]))
        (let ((c (aref buf i)))
          (if (and (not dot) (ngit--cfg-space-p c))
              (progn
                (setq dot t)
                (if (/= (funcall at name j nlen) ?.)
                    (setq brk t j (1+ j))
                  (setq j (1+ j) i (1+ i))
                  (while (and (< i n) (ngit--cfg-space-p (aref buf i))) (setq i (1+ i)))
                  (if (/= (funcall at buf i n) ?\")
                      (setq brk t)
                    (setq i (1+ i)))))
            (cond ((and (= c ?\\) dot) (setq i (1+ i)))
                  ((and (= c ?\") dot)
                   (setq i (1+ i))
                   (while (and (< i n) (ngit--cfg-space-p (aref buf i))) (setq i (1+ i)))
                   (setq brk 'quote)))
            (unless brk
              (if (/= (funcall at buf i n) (funcall at name j nlen))
                  (setq brk t j (1+ j))
                (setq j (1+ j) i (1+ i)))))))
      (if (and (= (funcall at buf i n) ?\]) (= j nlen))
          (progn
            (setq i (1+ i))
            (while (and (< i n) (ngit--cfg-space-p (aref buf i))) (setq i (1+ i)))
            i)
        0))))

(defun ngit-config-section-name-p (name)
  "Whether git takes NAME for a new section: it checks up to the first dot."
  (and (not (string= name ""))
       (string-match-p "\\`[A-Za-z0-9-]*\\(?:\\.\\|\\'\\)" name)))

(defun ngit-config-rename-section (repo old new &optional copy path)
  "Rename section OLD (\"branch.x\") to NEW, remove it when NEW is nil, or
copy it with COPY; return the number of sections matched.
PATH names another file than the repository's configuration."
  (when (and new (not (ngit-config-section-name-p new)))
    (ngit--die-with 255 "error: invalid section name: %s" new))
  (let* ((file (or path (ngit--config-file repo)))
         (count 0))
    (when (file-exists-p file)
      (let* ((text (decode-coding-string (ngit--read-file file) 'utf-8))
             (lines (let ((acc nil) (pos 0) (n (length text)))
                      (while (< pos n)
                        (let* ((nl (string-search "\n" text pos)) (end (if nl (1+ nl) n)))
                          (push (substring text pos end) acc)
                          (setq pos end)))
                      (nreverse acc)))
             (out nil) (remove nil) (copystr nil))
        (dolist (line lines)
          (let ((i 0) (output line) (is-section nil) (skip nil))
            (while (and (< i (length line)) (ngit--cfg-space-p (aref line i))) (setq i (1+ i)))
            (when (and (< i (length line)) (= (aref line i) ?\[))
              (setq is-section t)
              (when copystr (push copystr out) (setq copystr nil))
              (let ((offset (ngit--cfg-section-name-match (substring line i) old)))
                (when (> offset 0)
                  (setq count (1+ count))
                  (if (null new)
                      (setq remove t skip t)
                    (if (not copy)
                        (let ((rest (substring line (+ i offset))))
                          (push (ngit--cfg-section-header new) out)
                          (setq output (if (> (length rest) 0) (concat "\t" rest) "")))
                      (setq copystr (ngit--cfg-section-header new))))))
              (unless skip (setq remove nil)))
            (unless (or skip remove)
              (when (and (not is-section) copystr)
                (setq copystr (concat copystr output)))
              (push output out))))
        (when copystr (push copystr out))
        ;; Git takes the lock and rewrites the file even without a match.
        (ngit--config-write repo (apply #'concat (nreverse out)) path)))
    count))

;;;; Errors and messages


(provide 'ngit-config-edit)

;;; ngit-config-edit.el ends here
