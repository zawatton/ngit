;;; ngit-office.el --- text of Office documents for diffs -*- lexical-binding: t; -*-

;;; Commentary:

;; The conversion behind diff.<driver>.ngitTextconv = office.  It reads
;; docx, xlsx, pptx and OpenDocument files in Lisp, recognized by content:
;; a ZIP archive whose XML parts are scanned for text.  No program runs.
;;
;; The text is made for comparing, not for reading back: one paragraph, table
;; row or spreadsheet cell per line, and one line with size and checksum for
;; each picture.  Cell values are the stored ones, so a date is a number.

;;; Code:

(require 'ngit-pack)

(declare-function ptr-call "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")

(defconst ngit-office--part-limit (* 256 1024 1024)
  "Largest inflated part read, in bytes.")

;;;; ZIP

(defun ngit-office--le16 (s i) (+ (aref s i) (* 256 (aref s (1+ i)))))
(defun ngit-office--le32 (s i)
  (+ (ngit-office--le16 s i) (* 65536 (ngit-office--le16 s (+ i 2)))))

(defun ngit-office--fail (reason)
  (signal 'error (list reason)))

(defun ngit-office--directory (data)
  "Entries [NAME METHOD CRC PACKED SIZE OFFSET] of the ZIP archive DATA, in order."
  (let* ((n (length data)) (pos (max 0 (- n 65557))) (eocd nil) hit)
    (while (setq hit (string-search "PK\5\6" data pos))
      (setq eocd hit pos (1+ hit)))
    (unless (and eocd (<= (+ eocd 22) n)) (ngit-office--fail "not a ZIP archive"))
    (let ((count (ngit-office--le16 data (+ eocd 10)))
          (at (ngit-office--le32 data (+ eocd 16))) (entries nil))
      (dotimes (_ count)
        (unless (and (<= (+ at 46) n) (eq (string-search "PK\1\2" data at) at))
          (ngit-office--fail "damaged ZIP directory"))
        (unless (= 0 (logand 1 (aref data (+ at 8)))) (ngit-office--fail "encrypted"))
        (let ((name-length (ngit-office--le16 data (+ at 28))))
          (push (vector (substring data (+ at 46) (+ at 46 name-length))
                        (ngit-office--le16 data (+ at 10)) (ngit-office--le32 data (+ at 16))
                        (ngit-office--le32 data (+ at 20)) (ngit-office--le32 data (+ at 24))
                        (ngit-office--le32 data (+ at 42)))
                entries)
          (setq at (+ at 46 name-length (ngit-office--le16 data (+ at 30))
                      (ngit-office--le16 data (+ at 32))))))
      (nreverse entries))))

(defun ngit-office--inflate (raw size crc)
  "Inflate the raw ZIP stream, then validate its size and CRC."
  (if (not (ngit-windows-p))
      (let* ((n (length raw))
             (source (ngit-native--buffer-address 0 n))
             (target (ngit-native--buffer-address 1 size)))
        (ptr-write-bytes source raw)
        (let ((result (ngit-native-inflate-pointer source n target size t)))
          (unless (and (= (car result) 0) (= (nth 1 result) n)
                       (= (nth 2 result) size)
                       (= crc (ngit-pack--crc-pointer 0 target size)))
            (ngit-office--fail "damaged ZIP entry")))
        (ngit-native--read-out target size))
    (ngit-office--inflate-library raw size crc)))

(defun ngit-office--inflate-library (raw size crc)
  "Inflate the deflate stream RAW to SIZE bytes with checksum CRC.
The library entry point ngit uses wants a zlib stream, whose trailer checksums
the output.  ZIP has none, so the call reports a data error after it has written
all the output; the CRC of the archive decides instead."
  (let* ((n (+ 6 (length raw)))
         (source (ngit-native--buffer-address 0 n))
         (target (ngit-native--buffer-address 1 (+ size 64)))
         (lengths (ngit-native--buffer-address 2 16)))
    (ngit-native--write-bytes source (concat (unibyte-string #x78 #x9c) raw (make-string 4 0)))
    (ptr-write-u64 lengths 0 (+ size 64))
    (ptr-write-u64 lengths 8 n)
    (let ((fn (ngit-native--codec-address "uncompress2")))
      (when (= fn 0) (error "ngit: missing Windows zlib uncompress2"))
      (ptr-call fn target lengths source (+ lengths 8) 0 0))
    (unless (= crc (ngit-pack--crc-pointer 0 target size)) (ngit-office--fail "damaged ZIP entry"))
    (ngit-native--read-out target size)))

(defun ngit-office--part (data entries name)
  "Content of the part NAME of archive DATA, or nil when it is missing."
  (let ((entry (seq-find (lambda (e) (string= (aref e 0) name)) entries)))
    (when entry
      (let* ((local (aref entry 5)) (packed (aref entry 3)) (size (aref entry 4))
             (_ (unless (and (<= (+ local 30) (length data)) (<= size ngit-office--part-limit))
                  (ngit-office--fail "unsupported ZIP entry")))
             (start (+ local 30 (ngit-office--le16 data (+ local 26))
                       (ngit-office--le16 data (+ local 28))))
             (_ (when (> (+ start packed) (length data)) (ngit-office--fail "truncated ZIP archive")))
             (raw (substring data start (+ start packed))))
        (pcase (aref entry 1)
          (0 raw)
          (8 (if (= size 0) "" (ngit-office--inflate raw size (aref entry 2))))
          (_ (ngit-office--fail "unsupported ZIP compression")))))))

;;;; XML

(defun ngit-office--utf8 (code)
  (condition-case nil (encode-coding-string (string code) 'utf-8) (error "")))

(defun ngit-office--decode (text)
  "Expand the entities of XML character data TEXT."
  (if (not (string-search "&" text)) text
    (let ((pos 0) (parts nil) amp)
      (while (setq amp (string-search "&" text pos))
        (let* ((end (string-search ";" text amp))
               (name (and end (substring text (1+ amp) end)))
               (value (and name
                           (or (cdr (assoc name '(("lt" . "<") ("gt" . ">") ("amp" . "&")
                                                  ("quot" . "\"") ("apos" . "'"))))
                               (and (string-match "\\`#x\\([0-9a-fA-F]+\\)\\'" name)
                                    (ngit-office--utf8
                                     (string-to-number (match-string 1 name) 16)))
                               (and (string-match "\\`#\\([0-9]+\\)\\'" name)
                                    (ngit-office--utf8
                                     (string-to-number (match-string 1 name))))))))
          (push (substring text pos amp) parts)
          (push (or value "&") parts)
          (setq pos (if value (1+ end) (1+ amp)))))
      (push (substring text pos) parts)
      (apply #'concat (nreverse parts)))))

(defun ngit-office--attribute (tag name)
  "Decoded value of attribute NAME, with its prefix, in start tag TAG, or nil."
  (let ((pos 0) (value nil) hit)
    (while (and (not value) (setq hit (string-search name tag pos)))
      (let* ((after (+ hit (length name))) (quote-at (1+ after)))
        (if (and (> hit 0) (memq (aref tag (1- hit)) '(?\s ?\t ?\n ?\r))
                 (< quote-at (length tag)) (= (aref tag after) ?=)
                 (memq (aref tag quote-at) '(?\" ?')))
            (let ((end (string-search (string (aref tag quote-at)) tag (1+ quote-at))))
              (setq value (ngit-office--decode
                           (substring tag (1+ quote-at) (or end (length tag))))))
          (setq pos (1+ hit)))))
    value))

(defun ngit-office--scan (xml function)
  "Call FUNCTION for each piece of XML: (text STRING nil), (open NAME TAG),
\(close NAME TAG).  NAME has no namespace prefix.  An empty element opens and closes."
  (let ((pos 0) (n (length xml)) lt)
    (while (and (< pos n) (setq lt (string-search "<" xml pos)))
      (when (> lt pos)
        (funcall function 'text (ngit-office--decode (substring xml pos lt)) nil))
      (let ((next (if (< (1+ lt) n) (aref xml (1+ lt)) 0)))
        (cond
         ((and (= next ?!) (eq (string-search "<!--" xml lt) lt))
          (let ((end (string-search "-->" xml lt))) (setq pos (if end (+ end 3) n))))
         ((and (= next ?!) (eq (string-search "<![CDATA[" xml lt) lt))
          (let ((end (or (string-search "]]>" xml lt) n)))
            (funcall function 'text (substring xml (+ lt 9) end) nil)
            (setq pos (min n (+ end 3)))))
         (t
          (let* ((end (or (string-search ">" xml lt) n))
                 (closing (= next ?/))
                 (empty (= (aref xml (1- end)) ?/))
                 (tag (substring xml (if closing (+ lt 2) (1+ lt)) (if empty (1- end) end))))
            (unless (memq next '(?! ??))
              (let* ((stop (string-match "[ \t\r\n]" tag))
                     (name (if stop (substring tag 0 stop) tag))
                     (colon (string-search ":" name))
                     (name (if colon (substring name (1+ colon)) name)))
                (if closing (funcall function 'close name tag)
                  (funcall function 'open name tag)
                  (when empty (funcall function 'close name tag)))))
            (setq pos (1+ end)))))))))

;;;; Text of a word processing or drawing part

(defun ngit-office--flat (text)
  "TEXT of a table cell on one line."
  (string-trim (replace-regexp-in-string "[\n\r\t ]*[\n\r][\n\r\t ]*" " " text)))

(defun ngit-office--paragraphs (xml)
  "Lines of the paragraphs and table rows of XML (docx and pptx parts).
Deleted text of tracked changes, phonetic guides and the fallback copy of
drawings are left out."
  (let ((lines nil) (text nil) (in-text nil) (skip 0) (tables 0) (cells nil) (cell nil))
    (ngit-office--scan
     xml
     (lambda (kind name _tag)
       (pcase kind
         ('text (when (and in-text (= skip 0)) (push name text)))
         ('open
          (cond ((member name '("Fallback" "rt" "del" "tabs" "tabLst")) (setq skip (1+ skip)))
                ((string= name "t") (setq in-text t))
                ((> skip 0))
                ((string= name "tab") (push "\t" text))
                ((member name '("br" "cr")) (push "\n" text))
                ((string= name "tbl") (setq tables (1+ tables)))
                ((and (string= name "tr") (= tables 1)) (setq cells nil))
                ((and (string= name "tc") (= tables 1)) (setq cell nil))))
         ('close
          (cond ((member name '("Fallback" "rt" "del" "tabs" "tabLst")) (setq skip (1- skip)))
                ((string= name "t") (setq in-text nil))
                ((> skip 0))
                ((string= name "p")
                 (let ((line (apply #'concat (nreverse text))))
                   (setq text nil)
                   (if (> tables 0) (push (concat line "\n") cell) (push line lines))))
                ((and (string= name "tc") (= tables 1))
                 (push (ngit-office--flat (apply #'concat (nreverse cell))) cells)
                 (setq cell nil))
                ((and (string= name "tr") (= tables 1))
                 (push (concat "| " (mapconcat #'identity (nreverse cells) " | ") " |") lines)
                 (setq cells nil))
                ((string= name "tbl") (setq tables (1- tables))))))))
    (nreverse lines)))

(defun ngit-office--blank-p (lines)
  (not (seq-some (lambda (line) (string-match-p "[^ \t\n]" line)) lines)))

(defun ngit-office--relations (data entries part)
  "Alist (ID . PART-NAME) of the internal relations of PART."
  (let* ((directory (file-name-directory part))
         (xml (ngit-office--part
               data entries (concat directory "_rels/" (file-name-nondirectory part) ".rels")))
         (out nil))
    (when xml
      (ngit-office--scan
       xml
       (lambda (kind name tag)
         (when (and (eq kind 'open) (string= name "Relationship")
                    (not (equal (ngit-office--attribute tag "TargetMode") "External")))
           (let ((target (or (ngit-office--attribute tag "Target") "")) (base directory))
             (if (string-prefix-p "/" target) (setq target (substring target 1))
               (while (string-prefix-p "../" target)
                 (setq target (substring target 3)
                       base (or (file-name-directory (directory-file-name base)) "")))
               (setq target (concat base target)))
             (push (cons (ngit-office--attribute tag "Id") target) out))))))
    out))

(defun ngit-office--media (entries)
  "One line for each picture or embedded file among ENTRIES."
  (let ((files (seq-filter (lambda (e)
                             (and (string-match-p
                                   "\\(?:\\`\\|/\\)\\(?:media\\|embeddings\\|Pictures\\)/[^/]+\\'"
                                   (aref e 0))
                                  (> (aref e 4) 0)))
                           entries)))
    (when files
      (cons "== Media"
            (sort (mapcar (lambda (e) (format "%s\t%d bytes\tcrc32 %08x"
                                              (aref e 0) (aref e 4) (aref e 2)))
                          files)
                  #'string<)))))

(defun ngit-office--docx (data entries)
  (let ((lines (ngit-office--paragraphs
                (or (ngit-office--part data entries "word/document.xml") ""))))
    (dolist (name (sort (seq-filter
                         (lambda (n)
                           (string-match-p
                            "\\`word/\\(?:header\\|footer\\|footnotes\\|endnotes\\|comments\\)[0-9]*\\.xml\\'" n))
                         (mapcar (lambda (e) (aref e 0)) entries))
                        #'string<))
      (let ((more (ngit-office--paragraphs (ngit-office--part data entries name))))
        (unless (ngit-office--blank-p more)
          (setq lines (append lines (list (concat "== " (substring name 5 -4))) more)))))
    lines))

(defun ngit-office--pptx (data entries)
  (let ((relations (ngit-office--relations data entries "ppt/presentation.xml"))
        (slides nil) (lines nil) (number 0))
    (ngit-office--scan
     (or (ngit-office--part data entries "ppt/presentation.xml") "")
     (lambda (kind name tag)
       (when (and (eq kind 'open) (string= name "sldId"))
         (push (cdr (assoc (ngit-office--attribute tag "r:id") relations)) slides))))
    (dolist (slide (nreverse slides))
      (setq number (1+ number))
      (push (format "== Slide %d" number) lines)
      (when slide
        (dolist (line (ngit-office--paragraphs (or (ngit-office--part data entries slide) "")))
          (push line lines))
        (dolist (relation (ngit-office--relations data entries slide))
          (when (string-prefix-p "ppt/notesSlides/" (cdr relation))
            (let ((notes (ngit-office--paragraphs
                          (or (ngit-office--part data entries (cdr relation)) ""))))
              (unless (ngit-office--blank-p notes)
                (push (format "== Notes %d" number) lines)
                (dolist (line notes) (push line lines))))))))
    (nreverse lines)))

;;;; Spreadsheets

(defun ngit-office--shared-strings (xml)
  "Vector of the shared strings in XML, without phonetic guides."
  (let ((out nil) (text nil) (in-text nil) (phonetic nil))
    (ngit-office--scan
     xml
     (lambda (kind name _tag)
       (pcase kind
         ('text (when (and in-text (not phonetic)) (push name text)))
         ('open (cond ((string= name "t") (setq in-text t))
                      ((string= name "rPh") (setq phonetic t))))
         ('close (cond ((string= name "t") (setq in-text nil))
                       ((string= name "rPh") (setq phonetic nil))
                       ((string= name "si")
                        (push (apply #'concat (nreverse text)) out)
                        (setq text nil)))))))
    (vconcat (nreverse out))))

(defun ngit-office--one-line (text)
  "TEXT with its line breaks written as \\n."
  (if (string-match-p "[\r\n]" text)
      (replace-regexp-in-string "\r\n\\|[\r\n]" "\\\\n" text) text))

(defun ngit-office--sheet (xml strings)
  "Lines CELL<TAB>[=FORMULA<TAB>]VALUE of the worksheet XML."
  (let ((lines nil) (cell nil) (type nil) (value nil) (formula nil) (shared nil)
        (into nil) (phonetic nil))
    (ngit-office--scan
     xml
     (lambda (kind name tag)
       (pcase kind
         ('text (cond (phonetic) ((eq into 'value) (push name value))
                      ((eq into 'formula) (push name formula))))
         ('open
          (cond ((string= name "c")
                 (setq cell (ngit-office--attribute tag "r") type (ngit-office--attribute tag "t")
                       value nil formula nil shared nil))
                ((member name '("v" "t")) (setq into 'value))
                ((string= name "rPh") (setq phonetic t))
                ((string= name "f")
                 (setq into 'formula)
                 (when (equal (ngit-office--attribute tag "t") "shared")
                   (setq shared (ngit-office--attribute tag "si"))))))
         ('close
          (cond ((member name '("v" "t" "f")) (setq into nil))
                ((string= name "rPh") (setq phonetic nil))
                ((string= name "c")
                 (let ((v (apply #'concat (nreverse value)))
                       (f (apply #'concat (nreverse formula))))
                   ;; A cell can have a type and no value.
                   (pcase (and (not (string= v "")) type)
                     ("s" (let ((i (string-to-number v)))
                            (setq v (if (< -1 i (length strings)) (aref strings i) v))))
                     ("b" (setq v (if (string= v "1") "TRUE" "FALSE"))))
                   (when (and (string= f "") shared) (setq f (concat "[shared " shared "]")))
                   (unless (and (string= v "") (string= f ""))
                     (push (concat (or cell "?") "\t"
                                   (if (string= f "") "" (concat "=" (ngit-office--one-line f) "\t"))
                                   (ngit-office--one-line v))
                           lines)))))))))
    (nreverse lines)))

(defun ngit-office--xlsx (data entries)
  (let* ((relations (ngit-office--relations data entries "xl/workbook.xml"))
         (strings (ngit-office--shared-strings
                   (or (ngit-office--part data entries "xl/sharedStrings.xml") "")))
         (sheets nil) (names nil) (defined nil) (lines nil))
    (ngit-office--scan
     (or (ngit-office--part data entries "xl/workbook.xml") "")
     (lambda (kind name tag)
       (pcase kind
         ('text (when defined (push (concat defined "\t=" name) names)))
         ('open
          (cond ((string= name "sheet")
                 (push (list (ngit-office--attribute tag "name")
                             (ngit-office--attribute tag "state")
                             (cdr (assoc (ngit-office--attribute tag "r:id") relations)))
                       sheets))
                ((string= name "definedName")
                 (setq defined (ngit-office--attribute tag "name")))))
         ('close (when (string= name "definedName") (setq defined nil))))))
    (dolist (sheet (nreverse sheets))
      (push (concat "== Sheet " (or (car sheet) "")
                    (if (nth 1 sheet) (concat " (" (nth 1 sheet) ")") ""))
            lines)
      (when (nth 2 sheet)
        (dolist (line (ngit-office--sheet
                       (or (ngit-office--part data entries (nth 2 sheet)) "") strings))
          (push line lines))))
    (when names
      (push "== Names" lines)
      (dolist (name (nreverse names)) (push name lines)))
    (nreverse lines)))

;;;; OpenDocument

(defun ngit-office--odf (data entries)
  "Lines of the OpenDocument file DATA: paragraphs, tables as rows."
  (let ((lines nil) (text nil) (level 0) (skip 0) (tables 0) (cells nil) (cell nil) (repeat 1)
        (formula nil))
    (ngit-office--scan
     (or (ngit-office--part data entries "content.xml") "")
     (lambda (kind name tag)
       (pcase kind
         ('text (when (and (> level 0) (= skip 0)) (push name text)))
         ('open
          (cond ((member name '("tracked-changes" "ruby-text")) (setq skip (1+ skip)))
                ((> skip 0))
                ((member name '("p" "h")) (setq level (1+ level)))
                ((string= name "tab") (push "\t" text))
                ((string= name "line-break") (push "\n" text))
                ((string= name "s")
                 (push (make-string (min 1000 (string-to-number
                                               (or (ngit-office--attribute tag "text:c") "1")))
                                    ?\s)
                       text))
                ((string= name "page")
                 (push (concat "== Page " (or (ngit-office--attribute tag "draw:name") "")) lines))
                ((string= name "table")
                 (setq tables (1+ tables))
                 (when (= tables 1)
                   (push (concat "== Table " (or (ngit-office--attribute tag "table:name") ""))
                         lines)))
                ((and (string= name "table-row") (= tables 1)) (setq cells nil))
                ((and (member name '("table-cell" "covered-table-cell")) (= tables 1))
                 (setq cell nil
                       formula (ngit-office--attribute tag "table:formula")
                       repeat (string-to-number
                               (or (ngit-office--attribute tag "table:number-columns-repeated")
                                   "1"))))))
         ('close
          (cond ((member name '("tracked-changes" "ruby-text")) (setq skip (1- skip)))
                ((> skip 0))
                ((member name '("p" "h"))
                 (setq level (1- level))
                 (when (= level 0)
                   (let ((line (apply #'concat (nreverse text))))
                     (setq text nil)
                     (if (> tables 0) (push (concat line "\n") cell) (push line lines)))))
                ((and (member name '("table-cell" "covered-table-cell")) (= tables 1))
                 (push (cons (concat (if formula (concat formula " ") "")
                                     (ngit-office--flat (apply #'concat (nreverse cell))))
                             repeat)
                       cells))
                ((and (string= name "table-row") (= tables 1))
                 ;; Spreadsheets end rows with one much repeated empty cell.
                 (while (and cells (string= (caar cells) "")) (setq cells (cdr cells)))
                 (when cells
                   (push (concat "|" (mapconcat
                                      (lambda (c)
                                        (if (and (string= (car c) "") (> (cdr c) 64))
                                            (format " [%d empty] |" (cdr c))
                                          (let ((one (concat " " (car c) " |")) (out ""))
                                            (dotimes (_ (min 1024 (cdr c)) out)
                                              (setq out (concat out one))))))
                                      (nreverse cells) ""))
                         lines)
                   (setq cells nil)))
                ((string= name "table") (setq tables (1- tables))))))))
    (nreverse lines)))

;;;; Entry point

(defun ngit-office--lines (data)
  "Lines of the document DATA; an error means that it is none."
  (let* ((entries (ngit-office--directory data))
         (has (lambda (name) (seq-some (lambda (e) (string= (aref e 0) name)) entries)))
         (lines (cond ((funcall has "word/document.xml") (ngit-office--docx data entries))
                      ((funcall has "xl/workbook.xml") (ngit-office--xlsx data entries))
                      ((funcall has "ppt/presentation.xml") (ngit-office--pptx data entries))
                      ((funcall has "content.xml") (ngit-office--odf data entries))
                      (t (ngit-office--fail "unknown kind of ZIP archive")))))
    (append lines (ngit-office--media entries))))

(defun ngit-office--hash-label ()
  "Name the hash of the repository in a message."
  (if (equal ngit-hash-name "sha256") "SHA-256" "SHA-1"))

(defun ngit-office-text (data)
  "Text of the Office document DATA, or one line that identifies DATA.
The line keeps a difference visible between files that cannot be read."
  (if (string= data "") ""
    (condition-case err
        (let ((lines (ngit-office--lines data)))
          (ngit-native-indexable
           (mapconcat (lambda (line) (concat line "\n")) lines "")))
      (error
       (format "[not a readable Office document: %s; %d bytes, %s %s]\n"
               (error-message-string err) (length data) (ngit-office--hash-label)
               (ngit-hex (ngit-native-hash data)))))))

(provide 'ngit-office)

;;; ngit-office.el ends here
