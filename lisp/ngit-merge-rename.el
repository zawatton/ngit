;;; ngit-merge-rename.el --- File rename reconciliation for tree merges -*- lexical-binding: t; -*-

;;; Commentary:

;; Reconcile file identities before the pathname merge.  Rename detection
;; receives fresh diff records: diffcore mutates its candidates in place.
;; Infer directory moves only from established file rename pairs.

;;; Code:

(require 'ngit-rename)

;; Declare shared dynamic bindings before this module is byte-compiled.
;; The tree engine loads this module before installing its own defaults.
(defvar ngit-merge-ancestor-label)
(defvar ngit-merge-marker-extra)
(defvar ngit-merge-in-memory)
(defvar ngit-merge-resolve-strategy nil)

(defvar ngit-merge-recursive-order)
(defvar ngit-merge-early-diagnostics)
(defvar ngit-merge-undo-records)
(defvar ngit-merge-rename-selection 'config
  "Whether to detect file renames in recursive strategies.")

(defun ngit-merge-renames-p (repo)
  "Return whether the current merge detects file renames.
Resolve merges the index by path without looking for renames."
  (and (not ngit-merge-resolve-strategy)
   (or (not ngit-merge-recursive-order)
      (if (eq ngit-merge-rename-selection 'config)
          (let* ((merge (ngit-config-get repo "merge.renames"))
                 (value (or merge (ngit-config-get repo "diff.renames"))))
            (or (null value)
                (and (stringp value) (member (downcase value) '("copy" "copies")))
                (ngit--config-boolean-value value (if merge "merge.renames" "diff.renames"))))
        ngit-merge-rename-selection))))

(autoload 'ngit-merge-rename--candidates "ngit-merge-rename-candidates")
(autoload 'ngit-merge-directory-map "ngit-merge-rename-candidates")

(defvar ngit-merge-report-rename-limits t
  "Whether to emit rename limit warnings for the merge.")

(defvar ngit-merge-rename-minimum nil
  "Rename score asked for by -Xfind-renames, or nil for the default.")

(declare-function ngit--literal-entry "ngit-log" (repo tree path))

(defun ngit-merge-rename--relevant-sources (repo sources base side other)
  "Keep fuzzy SOURCES whose moves could change the other side's merge result."
  (let (opposite-additions scanned relevant)
    (dolist (source (append sources nil))
      (let* ((change (aref source 1))
             (path (aref change 0))
             (entry (ngit--literal-entry repo other path))
             (dir (file-name-directory path))
             (remaining (and dir (ngit--literal-entry repo side (substring dir 0 -1)))))
        (when (or (not (and entry (= (car entry) (aref change 2))
                            (equal (cdr entry) (aref change 3))))
                  (and dir (not (and remaining (= (car remaining) ngit-mode-tree)))
                       (progn
                         (unless scanned
                           (setq scanned t
                                 opposite-additions
                                 (seq-filter (lambda (c) (= (aref c 1) ?A))
                                             (ngit-diff-trees repo base other))))
                         (seq-some (lambda (c) (string-prefix-p dir (aref c 0)))
                                   opposite-additions))))
          (push source relevant))))
    (vconcat (nreverse relevant))))

(defun ngit-merge-rename-map (repo base side &optional other)
  "Return fresh (SOURCE . DESTINATION) pairs from BASE to SIDE."
  (let* ((limit (or (ngit-config-int repo "merge.renameLimit" nil)
                    (ngit-config-int repo "diff.renameLimit" 7000)))
         ;; Zero means unlimited, as in diffcore-rename.
         (limit (if (<= limit 0) 32767 limit))
         (ngit-rename-limit-warning nil)
         (ngit-rename-fuzzy-limit-filter
          (and other (not ngit-merge-recursive-order)
               (lambda (sources) (ngit-merge-rename--relevant-sources repo sources base side other))))
         (candidates (ngit-merge-rename--candidates repo (ngit-diff-trees repo base side)
                                                   base side other))
         (changes (ngit-diffcore-rename repo (car candidates) limit
                                       ngit-merge-rename-minimum))
         (out nil))
    (when (cdr candidates)
      (setq changes (ngit-diffcore-rename repo (append changes (cdr candidates)) limit
                                          ngit-merge-rename-minimum)))
    (dolist (c changes)
      (when (= (aref c 1) ?R) (push (cons (aref c 8) (aref c 0)) out)))
    (when (and ngit-merge-report-rename-limits ngit-rename-limit-warning)
      (ngit-native-write-stderr
       (format "warning: exhaustive rename detection was skipped due to too many files.\nwarning: you may want to set your merge.renamelimit variable to at least %d and retry the command.\n"
               ngit-rename-limit-warning)))
    (nreverse out)))

(defun ngit-merge-rename--clear (rec)
  "Remove all sides of REC before reconciling their new names."
  (dotimes (i 6) (aset rec (1+ i) nil)))

(defun ngit-merge-rename--labels (base ours theirs ol tl)
  "Return merge-file labels, decorating differing original paths."
  (let ((bp (and base (aref base 0)))
        (op (and ours (aref ours 0))) (tp (and theirs (aref theirs 0))))
    (list (if (and bp (or (not (equal bp op)) (not (equal bp tp))))
              (concat ngit-merge-ancestor-label ":" bp) ngit-merge-ancestor-label)
          (if (and op tp (not (equal op tp))) (concat ol ":" op) ol)
          (if (and op tp (not (equal op tp))) (concat tl ":" tp) tl))))

(defun ngit-merge-rename--delete-message (source destination renamer deleter)
  (if ngit-merge-recursive-order
      (concat "CONFLICT (rename/delete): " source " deleted in " deleter
              " and renamed to " destination " in " renamer ". Version "
              renamer " of " destination " left in tree.")
    (concat "CONFLICT (rename/delete): " source " renamed to " destination
            " in " renamer ", but deleted in " deleter ".")))

(defun ngit-merge-rename--content (repo path b o th ol tl depth)
  "Merge one renamed identity using its original-path marker labels."
  (let* ((labels (ngit-merge-rename--labels b o th ol tl))
         (ngit-merge-ancestor-label (car labels)))
    (ngit-merge--content repo path b o th (nth 1 labels) (nth 2 labels) depth)))

(defun ngit-merge-rename--merged (repo path b o th ol tl depth &optional details)
  "Return the merged entry, or the content result when DETAILS is non-nil."
  (let ((result
         (cond ((not o) (list th t))
               ((not th) (list o t))
               ((ngit-merge--same o th) (list o t))
               ((ngit-merge--same b o) (list th t))
               ((ngit-merge--same b th) (list o t))
               (t (ngit-merge-rename--content repo path b o th ol tl depth)))))
    (if details result (car result))))

(defun ngit-merge-rename--collision-message (source destination)
  (concat "CONFLICT (rename involved in collision): rename of " source " -> " destination
          " has content conflicts AND collides with another path;"
          " this may result in nested conflict markers."))

(defun ngit-merge-rename--split-peer (repo destination side original renames identities ol tl depth)
  "Return the other side of a split rename at DESTINATION.
A distinct rename arriving at the destination must first merge any edits
from its own source. A plain addition has no source to merge."
  (let* ((entry (aref (gethash destination original) side))
         (identity (and entry (not ngit-merge-recursive-order)
                        (gethash (car (rassoc destination renames)) identities))))
    (if identity
        (ngit-merge--copy
         (ngit-merge-rename--merged repo destination (aref identity 0)
                                   (aref identity 1) (aref identity 2) ol tl depth)
         destination)
      entry)))

(defun ngit-merge-rename--identity (original source left right)
  "Normalize SOURCE from immutable ORIGINAL records and both rename maps.
Return [BASE OURS THEIRS REPLACEMENT-OURS REPLACEMENT-THEIRS OURS-DEST
THEIRS-DEST].  A different object type at the old name is an independent
addition and must never become content of the renamed identity."
  (let* ((old (gethash source original)) (b (aref old 1))
         (od (cdr (assoc source left))) (td (cdr (assoc source right)))
         (o (if od (aref (gethash od original) 2) (aref old 2)))
         (th (if td (aref (gethash td original) 3) (aref old 3)))
         (ro (and (not od) o
                  (/= (logand (aref b 2) #o170000) (logand (aref o 2) #o170000)) o))
         (rt (and (not td) th
                  (/= (logand (aref b 2) #o170000) (logand (aref th 2) #o170000)) th)))
    (vector b (unless ro o) (unless rt th) ro rt od td)))

(defun ngit-merge-rename--source (record identity &optional original)
  "Remove renamed content from RECORD while retaining independent additions.
Record resolve-undo when consuming an unmerged ORIGINAL."
  (when (and original (aref original 1) (not (and (aref original 2) (aref original 3))))
    (let ((path (aref original 0)))
      (push (cons path (ngit--resolve-undo-record
                        path (vector nil (aref original 1) (aref original 2) (aref original 3))))
            ngit-merge-undo-records)))
  (ngit-merge-rename--clear record)
  (aset record 2 (aref identity 3)) (aset record 3 (aref identity 4))
  (aset record 4 (or (aref identity 3) (aref identity 4)))
  (aset record 7 t))

(defun ngit-merge-rename-reconcile (repo table left right ol tl depth)
  "Reconcile LEFT and RIGHT rename maps in pathname records in TABLE.
Record slots 7 and 8 carry processing state and content labels.  State
`path-conflict' leaves content processing to the pathname merger while
retaining unmerged stages even when that content merge is clean.
Original entries remain immutable, so both independent rename maps can
consume a source even when two different sources meet at one destination."
  (let ((original (make-hash-table :test 'equal))
        (identities (make-hash-table :test 'equal))
        (done (make-hash-table :test 'equal))
        (split-destinations (make-hash-table :test 'equal))
        (sources nil) split single)
    (dolist (pair (append left right))
      (unless (member (car pair) sources) (push (car pair) sources))
      (dolist (path (list (car pair) (cdr pair)))
        (let ((rec (gethash path table)))
          (unless (gethash path original) (puthash path (copy-sequence rec) original)))))
    ;; Normalize every source before consuming any record: a destination
    ;; collision may consume both source records in a single iteration.
    (setq sources (sort sources #'string<))
    (dolist (s sources)
      (let* ((identity (ngit-merge-rename--identity original s left right))
             (od (aref identity 5)) (td (aref identity 6)))
        (puthash s identity identities)
        (if (and od td (not (equal od td))) (push s split) (push s single))))
    (dolist (s (append (nreverse split) (nreverse single)))
      (unless (gethash s done)
        (let* ((src (gethash s table)) (identity (gethash s identities))
               (b (aref identity 0)) (od (aref identity 5)) (td (aref identity 6))
               (d (or od td)) (dest (gethash d table))
               (o (aref identity 1)) (th (aref identity 2))
               (replacement-o (aref identity 3)) (replacement-th (aref identity 4))
               (other (car (rassoc d (if od right left)))))
          (puthash s t done)
          (ngit-merge-rename--source
           src identity (when (and ngit-merge-recursive-order (zerop depth)
                                   (not (and od td (not (equal od td)))))
                          (gethash s original)))
          (cond
           ;; One source, two destinations: merge content before splitting
           ;; the merged version across stage 2 and stage 3 destinations.
           ((and od td (not (equal od td)))
            (let* ((content
                    (let ((ngit-merge-marker-extra
                           (if (and ngit-merge-recursive-order
                                    (not (aref (gethash od original) 3))
                                    (not (aref (gethash td original) 2)))
                               ngit-merge-marker-extra
                             (1+ ngit-merge-marker-extra))))
                      (ngit-merge-rename--merged repo s b o th ol tl depth t)))
                   (merged (car content))
                   ;; An opaque merge can only select a side, not synthesize
                   ;; shared content.  Preserve the other side at its name.
                   (theirs-merged (if (and (not (nth 1 content))
                                          (ngit-merge--same merged o)) th merged))
                   (orec (gethash od table)) (trec (gethash td table)))
              (aset src 1 b) (aset src 5 t)
              (aset src 6
                    (if ngit-merge-recursive-order
                        (cons (concat "CONFLICT (rename/rename): Rename \"" s "\"->\"" od
                                      "\" in branch \"" ol "\" rename \"" s "\"->\"" td
                                      "\" in \"" tl "\"")
                              (mapcar (lambda (line)
                                        (if (string-prefix-p "Auto-merging " line)
                                            (concat "Auto-merging " od " and " td ", both renamed from " s)
                                          line))
                                      (or (nth 2 content)
                                          (when (and (>= ngit-merge-verbosity 2)
                                                     (ngit-merge--same o th)
                                                     (not (ngit-merge--same b o)))
                                            (list (concat "Auto-merging " s))))))
                      (append (nth 2 content)
                              (list (concat "CONFLICT (rename/rename): " s " renamed to " od
                                            " in " ol " and to " td " in " tl ".")))))
              (puthash od t split-destinations)
              (puthash td t split-destinations)
              (dolist (rec (list orec trec))
                (ngit-merge-rename--clear rec)
                (aset rec 5 t) (aset rec 7 'path-conflict))
              ;; Let the ordinary merge handle collisions after both
              ;; identities have incorporated any edits to their sources.
              (aset orec 2 (ngit-merge--copy merged od))
              (aset orec 3 (ngit-merge-rename--split-peer repo od 3 original right identities ol tl depth))
              (aset trec 2 (ngit-merge-rename--split-peer repo td 2 original left identities ol tl depth))
              (aset trec 3 (ngit-merge--copy theirs-merged td))
              (when (and ngit-merge-recursive-order (= depth 0))
                (let (destinations)
                  (dolist (rec (list orec trec))
                    (when (and (aref rec 2) (aref rec 3))
                      (push rec destinations)
                      ;; An independent addition is merged at the destination.
                      ;; The source still records the rename/rename conflict.
                      (aset rec 5 nil)
                      (aset rec 7 'rename-add)
                      (let ((path (aref rec 0))
                            (left (aref rec 2))
                            (right (aref rec 3)))
                        (if (ngit-merge--same left right)
                            (aset rec 6 (list (concat "Auto-merging " path)))
                          (push (cons path (ngit--resolve-undo-record
                                           path (vector nil nil left right)))
                                ngit-merge-undo-records)))))
                  (when destinations
                    (push (cons src (nreverse destinations)) ngit-merge-early-diagnostics)))
                (unless (aref orec 3)
                  (aset orec 2 (ngit-merge--copy o od))
                  (aset orec 4 (ngit-merge--copy merged od))
                  (aset orec 7 t))
                (unless (aref trec 2)
                  (aset trec 3 (ngit-merge--copy th td))
                  (aset trec 4 (ngit-merge--copy theirs-merged td))
                  (aset trec 7 t)))))
           ((gethash d split-destinations)
            (unless (or (and o th) replacement-o replacement-th)
              (aset dest 6
                    (append (aref dest 6)
                            (list (ngit-merge-rename--delete-message s d (if od ol tl) (if od tl ol)))))))
           ;; Different sources reaching one destination become an add/add
           ;; after each source has incorporated its opposite-side edits.
           ((and other (not (equal s other)))
            (let* ((other-identity (gethash other identities))
                   (oi (if od identity other-identity))
                   (ti (if td identity other-identity))
                   (inner-extra (if ngit-merge-recursive-order ngit-merge-marker-extra
                                  (1+ ngit-merge-marker-extra)))
                   (rename-ours (let ((ngit-merge-marker-extra inner-extra))
                                  (ngit-merge-rename--merged repo d (aref oi 0)
                                                            (aref oi 1) (aref oi 2) ol tl depth t)))
                   (rename-theirs (let ((ngit-merge-marker-extra inner-extra))
                                    (ngit-merge-rename--merged repo d (aref ti 0)
                                                              (aref ti 1) (aref ti 2) ol tl depth t)))
                   (ordered (if (string< s other)
                                (list identity other-identity)
                              (list other-identity identity)))
                   anchor messages)
              (puthash other t done)
              (ngit-merge-rename--source
               (gethash other table) other-identity
               (when (and ngit-merge-recursive-order (zerop depth)) (gethash other original)))
              ;; ort treats a type replacement plus a destination collision
              ;; as an undetected same-destination rename.  Its sorted source
              ;; processing installs the affected source's base at the target.
              (dolist (candidate ordered)
                (cond
                 ((or (aref candidate 3) (aref candidate 4))
                  (setq anchor (aref candidate 0)))
                 ((and (not ngit-merge-recursive-order)
                       (not (and (aref candidate 1) (aref candidate 2))))
                  (let ((left (eq candidate oi)))
                    (push (ngit-merge-rename--delete-message
                           (aref (aref candidate 0) 0) d
                           (if left ol tl) (if left tl ol))
                          messages)))))
              (ngit-merge-rename--clear dest)
              (when ngit-merge-recursive-order
                (aset dest 7 'rename-rename)
                (push (concat "CONFLICT (rename/rename): Rename " (aref (aref oi 0) 0)
                              "->" d " in " ol ". Rename " (aref (aref ti 0) 0)
                              "->" d " in " tl)
                      messages))
              (unless ngit-merge-recursive-order
                (dolist (inner (list (cons oi rename-ours) (cons ti rename-theirs)))
                  (let* ((source (aref (aref (car inner) 0) 0))
                         (result (cdr inner)))
                    (when (or (nth 2 result) (not (nth 1 result)))
                      (let ((record (gethash source table)))
                        (aset record 6 (append (aref record 6) (list (concat "Auto-merging " source))))))
                    (unless (nth 1 result)
                      (push (ngit-merge-rename--collision-message source d) messages)))))
              (aset dest 6 (nreverse messages))
              (aset dest 1 anchor)
              (aset dest 2 (ngit-merge--copy (car rename-ours) d))
              (aset dest 3 (ngit-merge--copy (car rename-theirs) d))
              (when anchor
                (aset dest 8 (ngit-merge-rename--labels anchor (aref dest 2)
                                                      (aref dest 3) ol tl)))))
           (t
            (let* ((prior (gethash d original))
                   (collision (if od (aref prior 3) (aref prior 2))))
              (when (and ngit-merge-recursive-order (zerop depth) collision (not (and od td)))
                (dolist (record (list (gethash s original) prior))
                  (let ((path (aref record 0)) (base (aref record 1))
                        (ours (aref record 2)) (theirs (aref record 3)))
                    (when (and (not (ngit-merge--same ours theirs))
                               (not (assoc path ngit-merge-undo-records)))
                      (push (cons path (ngit--resolve-undo-record
                                        path (vector nil base ours theirs)))
                            ngit-merge-undo-records)))))
              (ngit-merge-rename--clear dest)
              (cond
               ;; The legacy strategy resolves rename/delete before
               ;; considering an unrelated addition at the destination.
               ((and collision (not (and od td))
                     (or (not ngit-merge-recursive-order) (and o th) replacement-o replacement-th))
                (let* ((ngit-merge-marker-extra (1+ ngit-merge-marker-extra))
                       (inner (if (and ngit-merge-recursive-order (not od))
                                  (ngit-merge-rename--merged repo d b th o ol tl depth t)
                                (ngit-merge-rename--merged repo d b o th ol tl depth t)))
                       (same-destination (and (not ngit-merge-recursive-order)
                                              (ngit-merge--same (aref prior 2) (aref prior 3)))))
                  (aset dest (if od 2 3)
                        (if same-destination collision (ngit-merge--copy (car inner) d)))
                  (aset dest (if od 3 2) collision)
                  (when (and ngit-merge-recursive-order o th
                             (not (or replacement-o replacement-th))
                             (not (ngit-merge--same (car inner) collision)))
                    (aset dest 7 'rename-add)
                    (aset dest 6
                          (cons (concat "CONFLICT (rename/add): Rename " s "->" d
                                        " in " (if od ol tl) ".  Added " d " in " (if od tl ol))
                                (when (nth 2 inner)
                                  (list (concat "Auto-merging version of " d " from " s))))))
                  (unless (or (and o th) replacement-o replacement-th)
                    (aset dest 7 'path-conflict)
                    (aset dest 6
                          (list (ngit-merge-rename--delete-message s d (if od ol tl) (if od tl ol)))))
                  (unless ngit-merge-recursive-order
                    (when (or (nth 2 inner) (not (nth 1 inner)))
                      (aset src 6 (append (aref src 6) (list (concat "Auto-merging " s)))))
                    (unless (nth 1 inner)
                      (aset dest 6
                            (append (aref dest 6)
                                    (list (ngit-merge-rename--collision-message s d))))))
                  ;; Type replacement plus an occupied destination uses the
                  ;; same base rule as the two-source collision above.
                  (when (or replacement-o replacement-th)
                    (aset dest 1 b)
                    (aset dest 8 (ngit-merge-rename--labels b (aref dest 2)
                                                          (aref dest 3) ol tl)))))
               (t
                (aset dest 1 b) (aset dest 2 o) (aset dest 3 th)
                (aset dest 8
                      (if (and ngit-merge-recursive-order od td)
                          (list (concat ngit-merge-ancestor-label ":" s)
                                (concat ol ":" d) (concat tl ":" s))
                        (ngit-merge-rename--labels b o th ol tl)))
                (when (and ngit-merge-recursive-order (zerop depth) od td
                           (not (aref (gethash d original) 1))
                           (not (ngit-merge--same o th)))
                  (push (cons d (ngit--resolve-undo-record d (vector nil nil o th)))
                        ngit-merge-undo-records))
                (when (and ngit-merge-recursive-order (zerop depth)
                           od td o th (ngit-merge--same o th))
                  (cond
                   ((and (>= ngit-merge-verbosity 2) (not (ngit-merge--same b o)))
                    (aset dest 6 (list (concat "Auto-merging " d))))
                   ((>= ngit-merge-verbosity 5)
                    (aset dest 6 (list (concat "Skipped " d " (merged same as existing)"))))))
                (when (not (and o th))
                  (when (and ngit-merge-recursive-order (= depth 0)) (aset dest 1 nil))
                  (aset dest 4 (or o th)) (aset dest 5 t) (aset dest 7 t)
                  (unless (or replacement-o replacement-th)
                    (aset dest 6
                          (list (ngit-merge-rename--delete-message s d (if od ol tl) (if od tl ol)))))
                  (when (and (not ngit-merge-recursive-order)
                             (or replacement-o replacement-th
                                 (not (equal (aref b 1) (aref (or o th) 1)))))
                    (aset dest 6
                          (append (aref dest 6)
                                  (list (concat "CONFLICT (modify/delete): " d " deleted in "
                                                (if od tl ol) " and modified in " (if od ol tl)
                                                ".  Version " (if od ol tl) " of " d
                                                " left in tree."))))))))))))))))

(defun ngit-merge-directory--occupied (path entries)
  "Return whether immutable ENTRIES obstruct an implicit move to PATH."
  (let ((i 0) (found nil))
    (while (and (< i (length entries)) (not found))
      (let ((other (aref (aref entries i) 0)))
        (when (or (equal path other) (string-prefix-p (concat path "/") other))
          (setq found t)))
      (setq i (1+ i)))
    found))

(defvar ngit-merge-no-directory-renames nil
  "Whether directory renames are ignored whatever the configuration says.")

(defun ngit-merge-directory--mapping (mapping path)
  (seq-find (lambda (pair) (string-prefix-p (concat (car pair) "/") path)) mapping))

(defun ngit-merge-directory--destination (pair path)
  (if (equal (cdr pair) "")
      (substring path (1+ (length (car pair))))
    (concat (cdr pair) (substring path (length (car pair))))))

(defun ngit-merge-directory--enabled-p (config)
  (not (or ngit-merge-no-directory-renames
           (member config '("false" "no" "off" "0")))))

(defun ngit-merge-directory--location-message (description label destination suggest)
  (concat (if suggest "CONFLICT (file location): " "Path updated: ")
          description " inside a directory that was renamed in " label
          (if suggest ", suggesting it should perhaps be moved to " "; moving it to ")
          destination "."))

(defun ngit-merge-directory-split-messages (left right ol tl config relocations)
  "Describe conflicting recursive moves of the same source directory."
  (when (ngit-merge-directory--enabled-p config)
    (let (messages)
      (dolist (move left)
        (let ((other (cdr (assoc (car move) right))))
          (when (and (cdr move) other (not (equal (cdr move) other))
                     ;; An implicit relocation has already reconciled the
                     ;; directory move. Its remaining split is file-level.
                     (not (seq-some (lambda (relocation)
                                      (let ((source (nth 3 relocation)))
                                        (and source (string-prefix-p (concat (car move) "/") source))))
                                    relocations)))
            (push (concat "CONFLICT (rename/rename): Rename directory "
                          (car move) "->" (cdr move) " in " ol ". Rename directory "
                          (car move) "->" other " in " tl)
                  messages))))
      (nreverse messages))))

(defun ngit-merge-directory-align-renames (table left right ld rd ol tl config depth)
  "Move file rename destinations through the opposite side's directory moves.
Return (PATH FORCE-UNMERGED MESSAGE SPLIT-SOURCE) for each move."
  (let ((suggest (equal config "conflict")) aligned)
    (when (ngit-merge-directory--enabled-p config)
      (dolist (item (list (list left right rd ld 2 ol tl)
                         (list right left ld rd 3 tl ol)))
        (pcase-let ((`(,renames ,opposite ,mapping ,reverse-map ,side ,from-label ,to-label) item))
          (dolist (pair (and mapping renames))
            (let* ((source (car pair)) (from (cdr pair))
                   (other (cdr (assoc source opposite)))
                   (directory (and other (not (equal from other))
                                   (ngit-merge-directory--mapping mapping from)))
                   (to (and (cdr directory)
                            (ngit-merge-directory--destination directory from)))
                   (split (and to (not (equal to other)))))
              (when (and to (not (assoc (cdr directory) reverse-map))
                         (or (not split) ngit-merge-recursive-order))
                (let ((old (gethash from table)) (target (gethash to table)))
                  (when (and (not (aref old 1)) (not (aref old (- 5 side)))
                             (if split (not target) (not (aref target side))))
                    (unless target
                      (setq target (vector to nil nil nil nil nil nil nil nil))
                      (puthash to target table))
                    (aset target side (aref old side))
                    (aset old side nil)
                    (setcdr pair to)
                    (push (list to (and suggest (zerop depth))
                                (ngit-merge-directory--location-message
                                 (concat source " renamed to " from " in " from-label ",")
                                 to-label to suggest)
                                (and split source))
                          aligned)))))))))
    (nreverse aligned)))

(defun ngit-merge-directory-reconcile (repo table paths left right ours theirs ol tl depth config)
  "Relocate opposite-side additions using directory maps LEFT and RIGHT.
Return (PATHS METADATA CONFLICT), where METADATA associates paths with
(FORCE-UNMERGED . MESSAGES).  Plan all moves before mutating any record."
  (let* ((enabled (ngit-merge-directory--enabled-p config))
         (suggest (equal config "conflict"))
         (metadata (make-hash-table :test 'equal))
         (plans nil) (conflict nil) (reported nil) (skipped nil))
    (when enabled
      (dolist (item (list (list left 3 theirs tl ol) (list right 2 ours ol tl)))
        (let ((mapping (nth 0 item)) (side (nth 1 item)) (tree (nth 2 item))
              (added-label (nth 3 item)) (renamed-label (nth 4 item)))
          (dolist (path paths)
            (let* ((rec (gethash path table)) (match nil)
                   (base (aref rec 1))
                   (rename-delete (and (eq (aref rec 7) t) base
                                       (not (equal path (aref base 0)))
                                       (not (aref rec (- 5 side))))))
              (when (and (aref rec side)
                         (or rename-delete (not (eq (aref rec 7) t)))
                         (or (and (not (aref rec 1)) (not (aref rec (- 5 side))))
                             rename-delete
                             ;; A rename into the moved directory has already
                             ;; incorporated the opposite edit at its old name.
                             (and (aref rec 1) (aref rec (- 5 side))
                                  (not (equal path (aref (aref rec 1) 0)))
                                  (equal (aref (aref rec (- 5 side)) 0)
                                         (aref (aref rec 1) 0)))))
                (setq match (ngit-merge-directory--mapping mapping path))
                (when match
                  (cond
                   ;; Git excludes implicit moves into a directory that the
                   ;; receiving side itself renamed.  Preserve both layouts.
                   ((and (cdr match) (assoc (cdr match) (if (= side 3) right left)))
                    (unless (member match skipped)
                      (push match skipped)
                      (puthash path
                               (cons nil (list (concat "WARNING: Avoiding applying "
                                                      (car match) " -> " (cdr match) " rename to "
                                                      path ", because " (cdr match)
                                                      " itself was renamed."))) metadata)))
                   ((not (cdr match))
                      (unless (member (car match) reported)
                        (push (car match) reported)
                        (setq conflict t)
                        (puthash path
                                 (cons nil (list (concat "CONFLICT (directory rename split): Unclear where to rename "
                                                        (car match) " to; it was renamed to multiple other directories, with no destination getting a majority of the files."))) metadata)))
                   (t
                    (let ((dest (ngit-merge-directory--destination match path)))
                      (push (list path dest side tree added-label renamed-label
                                  (copy-sequence rec) rename-delete) plans))))))))))
      ;; A source is retained if its destination was independently occupied on
      ;; that same side, or if multiple implicit renames target one pathname.
      (let ((accepted nil))
       (dolist (plan plans)
        (let* ((src (nth 0 plan)) (dst (nth 1 plan)) (side (nth 2 plan))
               (blocked (ngit-merge-directory--occupied dst (nth 3 plan)))
               (colliders nil))
          (dolist (other plans)
            (when (and (equal dst (nth 1 other)) (= side (nth 2 other)))
              (push (car other) colliders)))
          (setq colliders (sort colliders #'string<))
          (if (or blocked (> (length colliders) 1))
              (progn
                (setq conflict t)
                (unless (member dst reported)
                  (push dst reported)
                  (puthash src
                           (cons nil (list (concat "CONFLICT (implicit dir rename): "
                                                  (if blocked
                                                      (concat "Existing file/dir at " dst " in the way of implicit directory rename(s) putting the following path(s) there: ")
                                                    (concat "Cannot map more than one path to " dst "; implicit directory renames tried to put these paths there: "))
                                                  (mapconcat #'identity colliders ", ")
                                                  (if blocked "." "")))) metadata)))
            (push plan accepted))))
       (setq plans (nreverse accepted)))
      ;; Consume all accepted sources before installing any destinations.
      ;; A destination may also be another plan's source; every read below
      ;; uses the immutable record snapshot retained by that plan.
      (dolist (plan plans)
        (let ((source (gethash (car plan) table)))
          (ngit-merge-rename--clear source)
          (aset source 7 t)))
      (dolist (plan plans)
        (let* ((src (nth 0 plan)) (dst (nth 1 plan)) (side (nth 2 plan))
               (source (nth 6 plan)) (target (gethash dst table))
                   (base (aref source 1))
                   (rename-delete (nth 7 plan))
                   (relevant (and base (not (ngit-merge--same base (aref source (- 5 side))))))
                   (description (if relevant
                                    (concat (aref base 0) " renamed to " src " in " (nth 4 plan) ",")
                                  (concat src " added in " (nth 4 plan))))
                   (message (ngit-merge-directory--location-message description (nth 5 plan) dst suggest)))
              (unless target
                (setq target (vector dst nil nil nil nil nil nil nil nil))
                (puthash dst target table) (push dst paths))
              (aset target 7 nil)
              (if (and relevant (not (aref target (- 5 side))))
                  (progn
                    (dotimes (i 3) (aset target (1+ i) (aref source (1+ i))))
                    (aset target 8 (aref source 8)))
                (aset target 8
                      (ngit-merge-rename--labels
                       nil (if (= side 2) (aref source side) (aref target 2))
                       (if (= side 3) (aref source side) (aref target 3)) ol tl))
                (aset target side
                      (ngit-merge--copy
                       (if relevant
                           (ngit-merge-rename--merged repo dst base (aref source 2)
                                                      (aref source 3) ol tl depth)
                         (aref source side)) dst)))
              (when suggest (setq conflict t))
              (let ((deleted (and rename-delete (not (aref target (- 5 side))))))
                (when deleted
                  (aset target 4 (aref target side))
                  (aset target 5 t)
                  (aset target 7 t))
                (puthash dst
                         (cons (and suggest (= depth 0))
                               (cons message
                                     (when deleted
                                       (list (concat "CONFLICT (rename/delete): " (aref base 0)
                                                     " renamed to " dst " in " (nth 4 plan)
                                                     ", but deleted in " (nth 5 plan) ".")))))
                         metadata)))))
    (list (sort paths #'string<) metadata (and (= depth 0) conflict))))

(provide 'ngit-merge-rename)
;;; ngit-merge-rename.el ends here
