;;; ngit-blame-ignore.el --- ignored revisions for blame -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-rev)

(defun ngit-blame-ignore--resolve (repo text)
  "Resolve TEXT to a commit id in REPO, ignoring invalid names."
  (let ((hex (ngit-rev-try repo text)))
    (when hex
      (let ((commit (ngit-peel repo hex 'commit t)))
        (and commit (ngit--c-hex (ngit-commit commit)))))))

(defun ngit-blame-ignore--file (repo name set)
  "Read ignore revisions from NAME into SET, accepting Git's comment syntax."
  (let* ((optional (string-prefix-p ":(optional)" name))
         (path (if optional (substring name 11) name))
         (path (expand-file-name path (or (ngit-repo-toplevel repo) default-directory))))
    (when (file-readable-p path)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally path)
        (dolist (line (split-string (buffer-string) "\n" t))
          (let ((id (string-trim (replace-regexp-in-string "\\r$" "" line))))
            (unless (or (string-empty-p id) (string-prefix-p "#" id))
              (let ((hex (ngit-blame-ignore--resolve repo id)))
                (unless hex (ngit--die "fatal: invalid object name: %s" id))
                (puthash hex t set)))))))
    (when (and (not optional) (not (file-readable-p path)))
      (ngit--die "fatal: cannot open '%s': No such file or directory" name))))

(defun ngit-blame-ignore-revisions (repo command-values)
  "Return ignored commit ids from REPO config and COMMAND-VALUES.
COMMAND-VALUES contains (rev . VALUE), (file . VALUE), or (clear)."
  (let ((set (make-hash-table :test 'equal)))
    (dolist (value (ngit-config-get-all repo "blame.ignoreRevsFile"))
      (when (and value (not (equal value "")))
        (ngit-blame-ignore--file repo value set)))
    (dolist (entry command-values)
      (pcase (car entry)
        ('clear (clrhash set))
        ('rev (let ((hex (ngit-blame-ignore--resolve repo (cdr entry))))
                (unless hex (ngit--die "fatal: cannot find revision %s to ignore" (cdr entry)))
                (puthash hex t set)))
        ('file (if (equal (cdr entry) "") (clrhash set)
                 (ngit-blame-ignore--file repo (cdr entry) set)))))
    set))

(defun ngit-blame-ignore--pair-counts (line)
  (let ((bytes (append line '(32))) (counts (make-hash-table :test 'equal)) (prev nil))
    (dolist (c bytes)
      (setq c (cond ((or (= c 9) (= c 10) (= c 11) (= c 12) (= c 13) (= c 32)) 32)
                    ((and (>= c 65) (<= c 90)) (+ c 32))
                    (t c)))
      (when (and prev (not (and (= prev 32) (= c 32))))
        (let ((key (cons prev c))) (puthash key (1+ (gethash key counts 0)) counts)))
      (setq prev c))
    counts))

(defun ngit-blame-ignore--score (a b)
  (let ((score 0))
    (maphash (lambda (key count)
               (setq score (+ score (min count (gethash key b 0))))) a)
    score))

(defun ngit-blame-ignore-pass (ranges current parent)
  "Guess parent origins for remaining RANGES from CURRENT and PARENT lines."
  (let* ((old (mapcar #'ngit-blame-ignore--pair-counts parent))
         (new (mapcar #'ngit-blame-ignore--pair-counts current))
         (used (make-hash-table :test 'eql)) (passed nil) (remain nil)
         (oldn (length old)) (newn (length new)))
    (dolist (range ranges)
      (let ((final (car range)) (src (nth 1 range)) (count (nth 2 range)))
        (while (> count 0)
          (let* ((guess (if (> newn 1) (round (* src (/ (float (max 0 (1- oldn)))
                                                          (max 1 (1- newn))))) 0))
                 (lo (max 0 (- guess 10))) (hi (min (1- oldn) (+ guess 10)))
                 (best nil) (best-score 0) (second-score 0))
            (when (>= src 0)
              (let ((j lo))
                (while (<= j hi)
                  (let ((score (if (gethash j used) 0
                                 (ngit-blame-ignore--score (nth src new) (nth j old)))))
                    (cond
                     ((> score best-score)
                      (setq second-score best-score best j best-score score))
                     ((and (> score second-score) (/= j best))
                      (setq second-score score))))
                  (setq j (1+ j)))))
            (if (and best (>= best-score 2) (> best-score second-score))
                (progn (puthash best t used)
                       (push (list final best 1) passed))
              (push (list final src 1) remain)))
          (setq final (1+ final) src (1+ src) count (1- count)))))
    (cons (nreverse passed) (nreverse remain))))

(provide 'ngit-blame-ignore)
;;; ngit-blame-ignore.el ends here
