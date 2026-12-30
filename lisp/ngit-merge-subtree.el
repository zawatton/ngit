;;; ngit-merge-subtree.el --- Align tree layouts for a merge -*- lexical-binding: t; -*-

(require 'ngit-changes)
(require 'ngit-write)

(defun ngit-merge-subtree--path (repo tree parts)
  "Find the tree at PARTS below TREE."
  (while (and tree parts)
    (let ((entry (seq-find (lambda (item)
                            (and (= (car item) ngit-mode-tree)
                                 (equal (nth 1 item) (car parts))))
                          (ngit-tree-items repo tree))))
      (setq tree (nth 2 entry) parts (cdr parts))))
  tree)

(defun ngit-merge-subtree--splice (repo tree parts replacement)
  "Replace the tree at PARTS in TREE with REPLACEMENT."
  (if (null parts) replacement
    (let ((entries (ngit-parse-tree (cdr (ngit-read-object repo tree)))))
      (ngit-write-object
       repo "tree"
       (mapconcat
        (lambda (entry)
          (let ((name (nth 1 entry)) (bin (nth 2 entry)))
            (concat (car entry) " " name "\0"
                    (if (equal name (car parts))
                        (ngit-merge-subtree--splice repo bin (cdr parts) replacement)
                      bin))))
        entries "")))))

(defun ngit-merge-subtree--score (repo left right)
  "Score the similarity of the entries at the roots of LEFT and RIGHT."
  (let ((entries (make-hash-table :test 'equal))
        (score 0))
    (dolist (entry (ngit-tree-items repo left))
      (puthash (nth 1 entry) entry entries))
    (dolist (entry (ngit-tree-items repo right))
      (let* ((name (nth 1 entry))
             (prior (gethash name entries)))
        (if prior
            (progn
              (remhash name entries)
              (setq score
                    (+ score (cond ((/= (logand (car prior) #o170000)
                                        (logand (car entry) #o170000)) -100)
                                   ((not (equal (nth 2 prior) (nth 2 entry))) 5)
                                   ((= (car entry) ngit-mode-tree) 1000)
                                   ((= (car entry) #o120000) 500)
                                   (t 250)))))
          (setq score (- score (ngit-merge-subtree--missing (car entry)))))))
    (maphash (lambda (_ entry)
               (setq score (- score (ngit-merge-subtree--missing (car entry)))))
             entries)
    score))

(defun ngit-merge-subtree--missing (mode)
  (cond ((= mode ngit-mode-tree) 1000)
        ((= mode #o120000) 500)
        (t 50)))

(defun ngit-merge-subtree-shift (repo ours other prefix)
  "Align OTHER to OURS using the literal directory PREFIX."
  (let* ((bytes (if (multibyte-string-p prefix) (encode-coding-string prefix 'utf-8) prefix))
         (parts (split-string bytes "/" t))
         (inner-ours (and parts (ngit-merge-subtree--path repo ours parts)))
         (inner-other (and parts (ngit-merge-subtree--path repo other parts))))
    (cond
     ((and inner-ours inner-other)
      (let ((unshifted (ngit-merge-subtree--score repo ours other))
            (add (ngit-merge-subtree--score repo inner-ours other))
            (strip (ngit-merge-subtree--score repo ours inner-other)))
        (cond ((and (> add strip) (> add unshifted))
               (ngit-merge-subtree--splice repo ours parts other))
              ((and (>= strip add) (> strip unshifted)) inner-other)
              (t other))))
     (inner-ours (ngit-merge-subtree--splice repo ours parts other))
     (inner-other inner-other)
     (t other))))

(provide 'ngit-merge-subtree)
