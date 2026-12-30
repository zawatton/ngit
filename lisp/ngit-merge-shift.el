;;; ngit-merge-shift.el --- Align subtree merge inputs -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ngit-log)
(require 'ngit-write)

(defun ngit-merge-shift--entries (repo tree)
  (when tree
    (ngit-parse-tree (cdr (ngit-read-object repo tree)))))

(defun ngit-merge-shift--missing-score (entry)
  (pcase (car entry)
    ("40000" -1000)
    ("120000" -500)
    (_ -50)))

(defun ngit-merge-shift--score (left right)
  "Score the similarity of two immediate tree entry lists."
  (let ((table (make-hash-table :test 'equal))
        (score 0))
    (dolist (entry right)
      (puthash (nth 1 entry) entry table))
    (dolist (entry left)
      (let* ((name (nth 1 entry))
             (other (gethash name table)))
        (if (not other)
            (cl-incf score (ngit-merge-shift--missing-score entry))
          (remhash name table)
          (cl-incf score
                   (let ((mode (car entry)) (other-mode (car other)))
                     (cond
                      ((not (eq (equal mode "40000") (equal other-mode "40000"))) -100)
                      ((not (eq (equal mode "120000") (equal other-mode "120000"))) -50)
                      ((not (equal (nth 2 entry) (nth 2 other))) -5)
                      ((equal mode "40000") 1000)
                      ((equal mode "120000") 500)
                      (t 250)))))))
    (maphash (lambda (_ entry)
               (cl-incf score (ngit-merge-shift--missing-score entry)))
             table)
    score))

(defun ngit-merge-shift--pick (repo entries sought best depth prefix)
  "Find a subtree of ENTRIES that more closely matches SOUGHT than BEST."
  (dolist (entry entries best)
    (when (equal (car entry) "40000")
      (let* ((path (concat prefix (nth 1 entry)))
             (tree (ngit-merge-shift--entries repo (nth 2 entry)))
             (score (ngit-merge-shift--score tree sought)))
        (when (> score (car best))
          (setq best (cons score path)))
        (when (> depth 1)
          (setq best (ngit-merge-shift--pick repo tree sought best
                                            (1- depth) (concat path "/"))))))))

(defun ngit-merge-shift--graft (repo root tree parts)
  "Substitute TREE at the existing directory PARTS in ROOT."
  (let ((payload
         (mapconcat
          (lambda (entry)
            (let ((mode (nth 0 entry))
                  (name (nth 1 entry))
                  (oid (nth 2 entry)))
              (when (equal name (car parts))
                (setq oid (if (cdr parts)
                              (ngit-merge-shift--graft repo oid tree (cdr parts))
                            tree)))
              (concat mode " " name "\0" oid)))
          (ngit-merge-shift--entries repo root) "")))
    (ngit-write-object repo "tree" payload)))

(defun ngit-merge-shift--subtree (repo tree path)
  (let ((entry (ngit--literal-entry repo tree path)))
    (when (and entry (= (car entry) ngit-mode-tree))
      (cdr entry))))

(defvar ngit-merge-shift-empty-path)

(defun ngit-merge-shift--insert-empty (repo tree components)
  "Retain an explicitly shifted empty subtree in TREE at COMPONENTS."
  (let* ((entries (ngit-merge-shift--entries repo tree))
         (name (car components))
         (entry (seq-find (lambda (candidate) (equal (nth 1 candidate) name)) entries))
         (child (nth 2 entry))
         (next
          (cond
           ((and entry (or (not (cdr components)) (not (equal (car entry) "40000"))))
            child)
           ((cdr components)
            (ngit-merge-shift--insert-empty repo child (cdr components)))
           (t (ngit-unhex ngit-hash-empty-tree)))))
    (if (equal child next)
        tree
      (let ((parts (cons (list "40000" name next) (delq entry entries))))
        (ngit-write-object
         repo "tree"
         (mapconcat
          (lambda (part) (concat (car part) " " (nth 1 part) "\0" (nth 2 part)))
          (sort parts
                (lambda (left right)
                  (string< (concat (nth 1 left) (when (equal (car left) "40000") "/"))
                           (concat (nth 1 right) (when (equal (car right) "40000") "/")))))
          ""))))))

(defun ngit-merge-shift-retain-empty (repo tree path)
  "Restore the shifted empty directory PATH, unless TREE has content there."
  (ngit-merge-shift--insert-empty repo tree (split-string path "/")))

(defun ngit-merge-shift--tree (repo ours other prefix &optional incoming)
  (if (or (not other) (equal ours other))
      other
    (let (prepend strip)
      (if (equal prefix "")
          (let* ((left (ngit-merge-shift--entries repo ours))
                 (right (ngit-merge-shift--entries repo other))
                 (initial (cons (ngit-merge-shift--score left right) nil))
                 (into (ngit-merge-shift--pick repo left right initial 2 ""))
                 (from (ngit-merge-shift--pick repo right left initial 2 "")))
            (if (> (car from) (car into))
                (setq strip (cdr from))
              (setq prepend (cdr into))))
        (let ((left (ngit-merge-shift--subtree repo ours prefix))
              (right (ngit-merge-shift--subtree repo other prefix)))
          (cond
           ((and left right)
            (let* ((ours-entries (ngit-merge-shift--entries repo ours))
                   (other-entries (ngit-merge-shift--entries repo other))
                   (unshifted (ngit-merge-shift--score ours-entries other-entries))
                   (into (ngit-merge-shift--score (ngit-merge-shift--entries repo left)
                                                 other-entries))
                   (from (ngit-merge-shift--score ours-entries
                                                 (ngit-merge-shift--entries repo right))))
              (cond ((> from (max into unshifted)) (setq strip prefix))
                    ((> into unshifted) (setq prepend prefix)))))
           (left (setq prepend prefix))
           (right (setq strip prefix)))))
      (cond
       (strip (ngit-merge-shift--subtree repo other strip))
       (prepend
        (when (and incoming (equal other (ngit-unhex ngit-hash-empty-tree)))
          (setq ngit-merge-shift-empty-path prepend))
        (ngit-merge-shift--graft repo ours other (split-string prepend "/")))
       (t other)))))

(defun ngit-merge-shift (repo base ours theirs prefix)
  "Align BASE and THEIRS to OURS using PREFIX, or auto-detect an empty PREFIX."
  (let* ((shifted (ngit-merge-shift--tree repo ours theirs prefix t))
         (shifted-base (if (equal base theirs) shifted
                         (ngit-merge-shift--tree repo ours base prefix))))
    ;; An unchanged directory can take the explicit empty tree as a unit.
    ;; A changed directory is merged entry by entry and may disappear.
    (when (and ngit-merge-shift-empty-path
               (not (equal (ngit-merge-shift--subtree repo ours ngit-merge-shift-empty-path)
                           (ngit-merge-shift--subtree repo shifted-base ngit-merge-shift-empty-path))))
      (setq ngit-merge-shift-empty-path nil))
    (cons shifted-base shifted)))

(provide 'ngit-merge-shift)
;;; ngit-merge-shift.el ends here
