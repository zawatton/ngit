;;; ngit-mailinfo.el --- Mail splitting and parsing for am -*- lexical-binding: t; -*-

;;; Commentary:

;; Port of mailinfo.c and builtin/mailsplit.c: headers with folding and
;; encoded words, headers in the message body, nested multipart bodies,
;; base64 and quoted-printable, format=flowed, scissors and the split
;; between message and patch.  ngit-charset.el converts the charsets.

;;; Code:

(require 'ngit-patch-common)

(declare-function ngit--die "ngit-cli" (fmt &rest args))
(declare-function ngit--byte-pos "ngit-core" (string byte &optional start))
(declare-function ngit-native-write-stderr "ngit-native" (text))
(declare-function ngit-charset-to-utf8 "ngit-charset" (text name))
(declare-function ngit-patch--bytes "ngit-patch-common" (s))
(declare-function ngit-show-date "ngit-log" (stamp tz &optional mode))

;;;; Encodings

(defvar ngit-mailinfo--bad nil "Whether the mail cannot be taken (input_error).")

(defun ngit-mailinfo--fail (fmt &rest args)
  "Report FMT with ARGS and note that the mail is bad; return nil.
Like git, the parser goes on to the next place where it looks at that."
  (setq ngit-mailinfo--bad t)
  (ngit-native-write-stderr (concat "error: " (apply #'format fmt args) "\n"))
  nil)

(defvar ngit-mailinfo--recode t "Whether to convert to UTF-8 (git am --no-utf8 does not).")

(defvar ngit-mailinfo--target "UTF-8" "The charset of commit text (i18n.commitEncoding).")

(defun ngit-mailinfo--utf8 (text charset)
  "Convert bytes TEXT from CHARSET to the commit encoding, or return nil."
  (if (or (not ngit-mailinfo--recode) (member charset '(nil ""))
          (ngit-i18n-same-p charset ngit-mailinfo--target))
      text
    (require 'ngit-reencode)
    (or (ngit-reencode-string text charset ngit-mailinfo--target)
        (ngit-mailinfo--fail "cannot convert from %s to %s" charset ngit-mailinfo--target))))

(defvar ngit-mailinfo--keep nil
  "What stays in front of the subject: t for all, `brackets' for [...] but [PATCH].")

(defun ngit-mailinfo--base64 (text)
  "decode_b_segment: the bytes of TEXT, skipping other characters."
  (let* ((clean (replace-regexp-in-string "[^A-Za-z0-9+/]+" "" text t t))
         (over (% (length clean) 4)))
    (when (= over 1) (setq clean (substring clean 0 -1) over 0))
    (base64-decode-string (concat clean (make-string (% (- 4 over) 4) ?=)))))

(defun ngit-mailinfo--quoted (line)
  "decode_q_segment of a body LINE; a final = joins it to the next one."
  (let ((out nil) (at 0) (n (length line)) next)
    (while (and at (setq next (string-search "=" line at)))
      (push (substring line at next) out)
      (cond ((or (= (1+ next) n) (= (aref line (1+ next)) ?\n)) (setq at nil))
            ((eq (string-match "=[0-9A-Fa-f][0-9A-Fa-f]" line next) next)
             (push (unibyte-string (string-to-number (substring line (1+ next) (+ next 3)) 16)) out)
             (setq at (+ next 3)))
            (t (push "=" out) (setq at (1+ next)))))
    (when at (push (substring line at) out))
    (apply #'concat (nreverse out))))

;;;; Header text

(defun ngit-patch--q-decode (s)
  "decode_q_segment with rfc2047: =XX bytes and _ as space."
  (let ((out nil) (i 0) (n (length s)))
    (while (< i n)
      (let ((c (aref s i)))
        (cond ((and (= c ?=) (< (+ i 2) n)
                    (string-match-p "\\`[0-9A-Fa-f][0-9A-Fa-f]\\'" (substring s (1+ i) (+ i 3))))
               (push (unibyte-string (string-to-number (substring s (1+ i) (+ i 3)) 16)) out)
               (setq i (+ i 3)))
              ((= c ?_) (push " " out) (setq i (1+ i)))
              (t (push (substring s i (1+ i)) out) (setq i (1+ i))))))
    (apply #'concat (nreverse out))))

(defun ngit-patch--decode-header (s)
  "mailinfo decode_header for Q and B encoded words; whitespace
between two encoded words is dropped.  A malformed word leaves S as is."
  (setq s (ngit-patch--bytes s))
  (catch 'done
    (catch 'bad
     (let ((out nil) (in 0) (first t) (n (length s)))
      (while (let ((ep (string-search "=?" s in)))
               (when ep
                 (let ((gap (substring s in ep)))
                   (when (or first (string-match-p "[^ \t\n\r\v\f]" gap))
                     (push gap out)))
                 (let* ((cp (or (string-search "?" s (+ ep 2)) (throw 'bad s)))
                        (enc (if (< (+ cp 2) n) (aref s (1+ cp)) (throw 'bad s)))
                        (_ (unless (= (aref s (+ cp 2)) ??) (throw 'bad s)))
                        (end (or (string-search "?=" s (+ cp 3)) (throw 'bad s)))
                        (piece (substring s (+ cp 3) end)))
                   (push (or (ngit-mailinfo--utf8
                          (pcase (downcase enc)
                            (?q (ngit-patch--q-decode piece))
                            (?b (ngit-mailinfo--base64 piece))
                            (_ (throw 'bad s)))
                          (substring s (+ ep 2) cp))
                             (throw 'bad s))
                         out)
                   (setq in (+ end 2) first nil))
                 t)))
      (push (substring s in) out)
      (throw 'done (apply #'concat (nreverse out)))))
    (setq ngit-mailinfo--bad t)
    s))

(defun ngit-patch--cleanup-space (s)
  "mailinfo cleanup_space: each run of whitespace becomes one space."
  (replace-regexp-in-string "[ \t\n\r\v\f]+" " " s t t))

(defun ngit-patch--cleanup-subject (s)
  "mailinfo cleanup_subject: drop leading Re:, blanks, colons and [...]
groups, then trim; then cleanup_space.  `ngit-mailinfo--keep' may spare
groups without PATCH."
  (let ((at 0) (go t))
    (while (and go (< at (length s)))
      (let ((c (aref s at)))
        (cond ((and (memq c '(?r ?R)) (> (length s) (+ at 3))
                    (memq (aref s (1+ at)) '(?e ?E)) (= (aref s (+ at 2)) ?:))
               (setq s (concat (substring s 0 at) (substring s (+ at 3)))))
              ((memq c '(?\s ?\t ?:))
               (setq s (concat (substring s 0 at) (substring s (1+ at)))))
              ((and (= c ?\[) (string-search "]" s at))
               (let ((end (1+ (string-search "]" s at))))
                 (if (or (not ngit-mailinfo--keep) (string-search "PATCH" (substring s at end)))
                     (setq s (concat (substring s 0 at) (substring s end)))
                   (setq at end)
                   (when (and (< at (length s)) (memq (aref s at) '(?\s ?\t ?\n ?\r ?\v ?\f)))
                     (setq at (1+ at))))))
              (t (setq go nil)))))
    (ngit-patch--cleanup-space (string-trim s "[ \t\n\r\v\f]+" "[ \t\n\r\v\f]+"))))

(defun ngit-patch--unquote-pairs (s)
  "mailinfo unquote_quoted_pair: \"...\" strings lose their quotes and
backslashes; (...) comments keep their parentheses."
  (let ((out nil) (i 0) (n (length s)))
    (while (< i n)
      (let ((c (aref s i)))
        (setq i (1+ i))
        (cond
         ((= c ?\")
          (let ((lit nil) (done nil))
            (while (and (not done) (< i n))
              (let ((d (aref s i)))
                (setq i (1+ i))
                (cond (lit (setq lit nil) (push (substring s (1- i) i) out))
                      ((= d ?\\) (setq lit t))
                      ((= d ?\") (setq done t))
                      (t (push (substring s (1- i) i) out)))))))
         ((= c ?\()
          (push "(" out)
          (let ((lit nil) (depth 1))
            (while (and (> depth 0) (< i n))
              (let ((d (aref s i)))
                (setq i (1+ i))
                (cond (lit (setq lit nil) (push (substring s (1- i) i) out))
                      ((= d ?\\) (setq lit t))
                      ((= d ?\() (push "(" out) (setq depth (1+ depth)))
                      ((= d ?\)) (push ")" out) (setq depth (1- depth)))
                      (t (push (substring s (1- i) i) out)))))))
         (t (push (substring s (1- i) i) out)))))
    (apply #'concat (nreverse out))))

(defun ngit-patch--sane-name (name email)
  "get_sane_name: the email when NAME is empty, over 60 bytes or has @<>."
  (if (or (string= name "") (> (length name) 60) (string-match-p "[@<>]" name)) email name))

(defun ngit-patch--mail-author (header)
  "mailinfo handle_from: (NAME . EMAIL) of the From HEADER text."
  (let* ((from (ngit-patch--cleanup-space header))
         (f (ngit-patch--unquote-pairs from))
         (at (string-search "@" f)))
    (if (null at)
        ;; parse_bogus_from: "John Doe <johndoe>".
        (let* ((bra (string-search "<" from))
               (ket (and bra (string-search ">" from bra))))
          (if (not ket) (cons "" "")
            (let ((email (substring from (1+ bra) ket)))
              (cons (ngit-patch--sane-name (string-trim (substring from 0 bra)) email) email))))
      (let ((start at))
        (while (and (> start 0) (not (memq (aref f (1- start)) '(?\s ?\t ?\n ?\r ?\v ?\f ?<))))
          (setq start (1- start)))
        (when (and (> start 0) (= (aref f (1- start)) ?<))
          (setq f (concat (substring f 0 (1- start)) " " (substring f start))))
        (let* ((el (let ((j start))
                     (while (and (< j (length f)) (not (memq (aref f j) '(?\s ?\n ?\t ?\r ?\v ?\f ?>))))
                       (setq j (1+ j)))
                     (- j start)))
               (email (substring f start (+ start el)))
               (name (string-trim
                      (ngit-patch--cleanup-space
                       (concat (substring f 0 start)
                               (substring f (min (length f) (+ start el (if (< (+ start el) (length f)) 1 0)))))))))
          (when (and (> (length name) 1) (= (aref name 0) ?\() (= (aref name (1- (length name))) ?\)))
            (setq name (substring name 1 -1)))
          (cons (ngit-patch--sane-name name email) email))))))

;;;; Parser state

(defvar ngit-mailinfo--text nil "The mail.")
(defvar ngit-mailinfo--pos 0 "Where the next line of the mail starts.")
(defvar ngit-mailinfo--line nil "The current line, with its newline.")
(defvar ngit-mailinfo--primary nil "Headers of the mail and its parts, (NAME . TEXT).")
(defvar ngit-mailinfo--secondary nil "Headers found in the body, (NAME . TEXT).")
(defvar ngit-mailinfo--boundaries nil "Multipart separators, innermost first.")
(defvar ngit-mailinfo--charset "" "The charset of the current part.")
(defvar ngit-mailinfo--encoding nil "The transfer encoding: base64, quoted or nil.")
(defvar ngit-mailinfo--flowed nil "Whether the text is format=flowed.")
(defvar ngit-mailinfo--delsp nil "Whether flowed text has delsp=yes.")
(defvar ngit-mailinfo--in-patch nil "Whether the patch has begun.")
(defvar ngit-mailinfo--header-stage t "Whether body lines may still be headers.")
(defvar ngit-mailinfo--pending "" "A body header that may be continued.")
(defvar ngit-mailinfo--log nil "Message lines, newest first.")
(defvar ngit-mailinfo--patch nil "Patch text, newest first.")
(defvar ngit-mailinfo--scissors nil "Whether a scissors line restarts the message.")
(defvar ngit-mailinfo--quoted-cr nil "What to do with an encoded CRLF: nowarn, strip or warn.")
(defvar ngit-mailinfo--add-message-id nil "Whether the Message-ID ends the message.")
(defvar ngit-mailinfo--message-id nil "The Message-ID, when it is to be added.")
(defvar ngit-mailinfo--seen-cr nil "Whether the current part had an encoded CRLF.")

(defconst ngit-mailinfo--headers '("From" "Subject" "Date"))

(defun ngit-mailinfo--getline ()
  "Read the next line into `ngit-mailinfo--line'; nil at the end."
  (let ((n (length ngit-mailinfo--text)))
    (when (< ngit-mailinfo--pos n)
      (let ((end (ngit--byte-pos ngit-mailinfo--text ?\n ngit-mailinfo--pos)))
        (setq end (if end (1+ end) n)
              ngit-mailinfo--line (substring ngit-mailinfo--text ngit-mailinfo--pos end)
              ngit-mailinfo--pos end)
        t))))

(defun ngit-mailinfo--rtrim (line)
  "LINE without the blanks at its end."
  (let ((end (length line)))
    (while (and (> end 0) (memq (aref line (1- end)) '(?\s ?\t ?\n ?\r ?\v ?\f)))
      (setq end (1- end)))
    (substring line 0 end)))

(defun ngit-mailinfo--header-line ()
  "read_one_header_line: the next header, unfolded, or nil.
A line that is no header stays in `ngit-mailinfo--line' without its
trailing blanks."
  (if (not (ngit-mailinfo--getline)) (progn (setq ngit-mailinfo--line "") nil)
    (let ((line (ngit-mailinfo--rtrim ngit-mailinfo--line)) (text ngit-mailinfo--text))
      (if (not (string-match-p "\\`\\(?:>?From \\|[!-9;-~]*:\\)" line))
          (progn (setq ngit-mailinfo--line (concat line "\n")) nil)
        (while (and (< ngit-mailinfo--pos (length text))
                    (memq (aref text ngit-mailinfo--pos) '(?\s ?\t)))
          (ngit-mailinfo--getline)
          (setq line (concat line (ngit-mailinfo--rtrim
                                   (concat " " (substring ngit-mailinfo--line 1))))))
        line))))

(defun ngit-mailinfo--value (line name)
  "skip_header: the text of header NAME in LINE, or nil."
  (let ((n (length name)))
    (when (and (> (length line) n) (= (aref line n) ?:)
               (string= (downcase (substring line 0 n)) (downcase name)))
      (string-trim-left (substring line (1+ n)) "[ \t\n\r\v\f]+"))))

(defun ngit-mailinfo--attribute (line name)
  "slurp_attr: the value after NAME (\"charset=\") in LINE, or nil."
  (let ((at (let ((case-fold-search t)) (string-match (regexp-quote name) line))))
    (when at
      (setq at (+ at (length name)))
      (let ((quoted (and (< at (length line)) (= (aref line at) ?\"))))
        (when quoted (setq at (1+ at)))
        (substring line at (string-match (if quoted "\"\\|\\'" "[; \t]\\|\\'") line at))))))

(defun ngit-mailinfo--check-header (line secondary)
  "check_header: record what header LINE says; nil when it is of no interest.
SECONDARY selects the body headers, where the first one of a name counts."
  (let ((found nil) value)
    (dolist (name ngit-mailinfo--headers)
      (when (and (not found) (setq value (ngit-mailinfo--value line name)))
        (setq found t value (ngit-patch--decode-header value))
        (if secondary
            (unless (assoc name ngit-mailinfo--secondary)
              (push (cons name value) ngit-mailinfo--secondary))
          (push (cons name value) ngit-mailinfo--primary))))
    (cond
     (found t)
     ((setq value (ngit-mailinfo--value line "Content-Type"))
      (setq value (ngit-patch--decode-header value))
      (let ((format (ngit-mailinfo--attribute value "format="))
            (delsp (ngit-mailinfo--attribute value "delsp="))
            (boundary (ngit-mailinfo--attribute value "boundary=")))
        (setq ngit-mailinfo--flowed (and format (string= (downcase format) "flowed"))
              ngit-mailinfo--delsp (and delsp (string= (downcase delsp) "yes"))
              ngit-mailinfo--charset (or (ngit-mailinfo--attribute value "charset=") "")
              ;; A name ends at a NUL, which an encoded word may hold.
              ngit-mailinfo--charset (substring ngit-mailinfo--charset 0
                                                (ngit--byte-pos ngit-mailinfo--charset 0 0)))
        (when boundary
          (if (>= (length ngit-mailinfo--boundaries) 4)
              (ngit-mailinfo--fail "Too many boundaries to handle")
            (push (concat "--" boundary) ngit-mailinfo--boundaries))))
      t)
     ((setq value (ngit-mailinfo--value line "Content-Transfer-Encoding"))
      (setq ngit-mailinfo--encoding
            (let ((case-fold-search t))
              (cond ((string-match-p "base64" value) 'base64)
                    ((string-match-p "quoted-printable" value) 'quoted))))
      t)
     ((setq value (ngit-mailinfo--value line "Message-ID"))
      (setq value (ngit-patch--decode-header value))
      (when ngit-mailinfo--add-message-id (setq ngit-mailinfo--message-id value))
      t))))

;;;; Message and patch

(defun ngit-mailinfo--flush-header ()
  "Record the body header collected so far."
  (unless (string= ngit-mailinfo--pending "")
    (ngit-mailinfo--check-header ngit-mailinfo--pending t)
    (setq ngit-mailinfo--pending "")))

(defun ngit-mailinfo--scissors-p (line)
  "is_scissors_line: whether LINE is a perforation with scissors."
  (let ((i 0) (n (length line)) (scissors nil) (gap 0) (first nil) (last 0) (perforation 0) (in nil))
    (while (< i n)
      (let ((c (aref line i)))
        (if (memq c '(?\s ?\t ?\n ?\r ?\v ?\f))
            (when in (setq perforation (1+ perforation) gap (1+ gap)))
          (setq last i first (or first i))
          (cond ((= c ?-) (setq in t perforation (1+ perforation)))
                ((and (< (1+ i) n) (member (substring line i (+ i 2)) '(">8" "8<" ">%" "%<")))
                 (setq in t perforation (+ perforation 2) scissors t i (1+ i)))
                (t (setq in nil)))))
      (setq i (1+ i)))
    (let ((visible (if first (1+ (- last first)) 0)))
      (and scissors (<= 8 visible) (< visible (* perforation 3)) (< (* gap 2) perforation)))))

(defun ngit-mailinfo--body-header-p (line)
  "check_inbody_header: whether LINE belongs to the headers in the body."
  (cond
   ((and (not (string= ngit-mailinfo--pending "")) (memq (aref line 0) '(?\s ?\t))
         (not (and ngit-mailinfo--scissors (ngit-mailinfo--scissors-p line))))
    (setq ngit-mailinfo--pending
          (concat (string-trim-right ngit-mailinfo--pending "\n") line))
    t)
   (t
    (let ((continued (and (not (string= ngit-mailinfo--pending "")) (memq (aref line 0) '(?\s ?\t)))))
      (ngit-mailinfo--flush-header)
      (cond
       (continued nil)
       ((string-match-p "\\`>From[ \t\n\r\v\f]" line)
        (string-match-p "\\`>From [0-9a-f]\\{40\\} Mon Sep 17 00:00:00 2001\n\\'" line))
       ((string-match-p "\\`\\[PATCH\\][ \t\n\r\v\f]" line)
        (setq ngit-mailinfo--secondary
              (cons (cons "Subject" line) (assoc-delete-all "Subject" ngit-mailinfo--secondary)))
        t)
       ((seq-some (lambda (name) (and (not (assoc name ngit-mailinfo--secondary))
                                      (ngit-mailinfo--value line name)))
                  ngit-mailinfo--headers)
        (setq ngit-mailinfo--pending line)
        t))))))

(defun ngit-mailinfo--message-line (line)
  "handle_commit_msg: take LINE; return t when the patch starts with it."
  (cond
   ((and ngit-mailinfo--header-stage (member line '("" "\n")))
    (unless (string= ngit-mailinfo--pending "")
      (ngit-mailinfo--flush-header)
      (setq ngit-mailinfo--header-stage nil))
    nil)
   ((and ngit-mailinfo--header-stage
         (setq ngit-mailinfo--header-stage (ngit-mailinfo--body-header-p line)))
    nil)
   (t
    (setq line (ngit-mailinfo--utf8 line ngit-mailinfo--charset))
    (cond
     ((null line) nil)
     ((and ngit-mailinfo--scissors (ngit-mailinfo--scissors-p line))
      (setq ngit-mailinfo--log nil ngit-mailinfo--header-stage t ngit-mailinfo--secondary nil)
      nil)
     ((string-match-p
       "\\`\\(?:diff -\\|Index: \\|---\\(?: [^ \t\r\n\v\f]\\|[ \t\r\v\f]*\n\\)\\)" line)
      (when ngit-mailinfo--message-id
        (push (concat "Message-ID: " ngit-mailinfo--message-id "\n") ngit-mailinfo--log))
      t)
     (t (push line ngit-mailinfo--log) nil)))))

(defun ngit-mailinfo--filter (line)
  "handle_filter: give LINE to the message or the patch."
  (when (or ngit-mailinfo--in-patch
            (setq ngit-mailinfo--in-patch (ngit-mailinfo--message-line line)))
    (push line ngit-mailinfo--patch)))

;;;; Multipart bodies

(defun ngit-mailinfo--boundary-p ()
  "Whether the current line starts with the innermost separator."
  (and ngit-mailinfo--boundaries
       (string-prefix-p (car ngit-mailinfo--boundaries) ngit-mailinfo--line)))

(defun ngit-mailinfo--find-boundary ()
  "Skip to the next separator line; nil when there is none."
  (let ((found nil))
    (while (and (not found) (ngit-mailinfo--getline)) (setq found (ngit-mailinfo--boundary-p)))
    found))

(defun ngit-mailinfo--enter-part ()
  "handle_boundary: pass a separator and the headers of the part after it.
Leave the first body line current; nil when no part follows."
  (let ((more t))
    (while (and more (string-prefix-p (concat (car ngit-mailinfo--boundaries) "--")
                                      ngit-mailinfo--line))
      (pop ngit-mailinfo--boundaries)
      (ngit-mailinfo--filter "\n")
      (setq more (and (not ngit-mailinfo--bad) (ngit-mailinfo--find-boundary))))
    (when more
      (setq ngit-mailinfo--encoding nil ngit-mailinfo--charset "")
      (let (line)
        (while (setq line (ngit-mailinfo--header-line))
          ;; The headers of the mail win over those of a part.
          (let ((known ngit-mailinfo--primary))
            (ngit-mailinfo--check-header line nil)
            (unless (eq known ngit-mailinfo--primary)
              (when (assoc (car (car ngit-mailinfo--primary)) known)
                (setq ngit-mailinfo--primary known))))))
      (and (ngit-mailinfo--getline)
           (setq ngit-mailinfo--line
                 (concat (string-trim-right ngit-mailinfo--line "\n") "\n"))))))

(defun ngit-mailinfo--cr-summary ()
  "summarize_quoted_cr."
  (when (and ngit-mailinfo--seen-cr (eq ngit-mailinfo--quoted-cr 'warn))
    (ngit-native-write-stderr "warning: quoted CRLF detected\n"))
  (setq ngit-mailinfo--seen-cr nil))

(defun ngit-mailinfo--strip-cr (text)
  "Note the CRLF line ends of TEXT, and remove their CR when asked to."
  (if (not (string-search "\r\n" text)) text
    (setq ngit-mailinfo--seen-cr t)
    (if (eq ngit-mailinfo--quoted-cr 'strip) (replace-regexp-in-string "\r\n" "\n" text t t) text)))

(defun ngit-mailinfo--decoded (text)
  "Filter the complete lines of decoded TEXT and return the rest."
  (let ((at 0) (previous "") end)
    (while (setq end (ngit--byte-pos text ?\n at))
      (let ((line (substring text at (1+ end))))
        (if ngit-mailinfo--flowed (setq previous (ngit-mailinfo--flow line previous))
          (ngit-mailinfo--filter (ngit-mailinfo--strip-cr line))))
      (setq at (1+ end)))
    (concat previous (substring text at))))

(defun ngit-mailinfo--flow (line previous)
  "handle_filter_flowed: filter flowed LINE after PREVIOUS, the joined start.
Return the start of a line that goes on."
  (let ((len (length line)))
    (when (string-suffix-p "\n" line)
      (setq len (1- len))
      (when (and (> len 0) (= (aref line (1- len)) ?\r)) (setq len (1- len))))
    (cond
     ((and (= len 3) (string-prefix-p "-- " line))
      (unless (string= previous "") (ngit-mailinfo--filter previous))
      (ngit-mailinfo--filter line)
      "")
     (t
      (when (and (> len 0) (= (aref line 0) ?\s)) (setq line (substring line 1) len (1- len)))
      (if (and (> len 0) (= (aref line (1- len)) ?\s))
          (concat previous (substring line 0 (if ngit-mailinfo--delsp (1- len) len)))
        (ngit-mailinfo--filter (concat previous line))
        "")))))

(defun ngit-mailinfo--plain-patch ()
  "Take the rest of an unencoded patch, up to a separator, in one piece."
  (let* ((text ngit-mailinfo--text) (from ngit-mailinfo--pos)
         (end (if (null ngit-mailinfo--boundaries) (length text)
                (let ((at (string-search (concat "\n" (car ngit-mailinfo--boundaries)) text
                                         (max 0 (1- from)))))
                  (if at (1+ at) (length text))))))
    (when (> end from)
      (push (ngit-mailinfo--strip-cr (substring text from end)) ngit-mailinfo--patch)
      (setq ngit-mailinfo--pos end))))

(defun ngit-mailinfo--body ()
  "handle_body, starting with the current line."
  (let ((previous "") (go (or (null ngit-mailinfo--boundaries) (ngit-mailinfo--find-boundary))))
    (while go
      (when (ngit-mailinfo--boundary-p)
        (unless (string= previous "") (ngit-mailinfo--filter previous) (setq previous ""))
        (ngit-mailinfo--cr-summary)
        (setq go (ngit-mailinfo--enter-part)))
      (when go
        (let ((line ngit-mailinfo--line))
          (cond
           (ngit-mailinfo--encoding
            (setq previous
                  (ngit-mailinfo--decoded
                   (concat previous (if (eq ngit-mailinfo--encoding 'base64)
                                        (ngit-mailinfo--base64 line)
                                      (ngit-mailinfo--quoted line))))))
           (ngit-mailinfo--flowed (setq previous (ngit-mailinfo--flow line previous)))
           (t (ngit-mailinfo--filter (ngit-mailinfo--strip-cr line))
              (when ngit-mailinfo--in-patch (ngit-mailinfo--plain-patch)))))
        (setq go (and (not ngit-mailinfo--bad) (ngit-mailinfo--getline)))))
    (unless (string= previous "") (ngit-mailinfo--filter previous))
    (ngit-mailinfo--cr-summary)
    (ngit-mailinfo--flush-header)))

(defun ngit-mailinfo (mail &optional scissors quoted-cr keep message-id raw)
  "Parse MAIL as [NAME EMAIL SUBJECT DATE LOG PATCH FLOWED BAD].
Absent headers are nil; FLOWED tells that the text was format=flowed and
BAD that the mail cannot be used.
SCISSORS honors scissors lines.  QUOTED-CR is `strip', `nowarn' or nil.
KEEP is t to leave the subject alone or `brackets' to drop only [PATCH]
from its start, MESSAGE-ID adds that header to the message, and RAW
leaves charsets alone."
  (let ((ngit-mailinfo--text mail) (ngit-mailinfo--pos 0) (ngit-mailinfo--line "")
        (ngit-mailinfo--primary nil) (ngit-mailinfo--secondary nil)
        (ngit-mailinfo--boundaries nil) (ngit-mailinfo--charset "")
        (ngit-mailinfo--encoding nil) (ngit-mailinfo--flowed nil) (ngit-mailinfo--delsp nil)
        (ngit-mailinfo--in-patch nil) (ngit-mailinfo--header-stage t)
        (ngit-mailinfo--pending "") (ngit-mailinfo--log nil) (ngit-mailinfo--patch nil)
        (ngit-mailinfo--scissors scissors) (ngit-mailinfo--quoted-cr (or quoted-cr 'warn))
        (ngit-mailinfo--bad nil) (ngit-mailinfo--seen-cr nil) (ngit-mailinfo--keep keep) (ngit-mailinfo--recode (not raw))
        (ngit-mailinfo--add-message-id message-id) (ngit-mailinfo--message-id nil)
        (case-fold-search nil) line)
    (while (setq line (ngit-mailinfo--header-line)) (ngit-mailinfo--check-header line nil))
    (ngit-mailinfo--body)
    (let* ((patch (apply #'concat (nreverse ngit-mailinfo--patch)))
           (get (lambda (name)
                  ;; Body headers count only in a mail with a patch.
                  (cdr (or (and (not (string= patch "")) (assoc name ngit-mailinfo--secondary))
                           (assoc name ngit-mailinfo--primary)))))
           (from (funcall get "From")) (subject (funcall get "Subject"))
           (date (funcall get "Date"))
           (author (and from (ngit-patch--mail-author (substring from 0 (ngit--byte-pos from 0 0))))))
      (dolist (one (list (cons "From" from) (cons "Subject" subject) (cons "Date" date)))
        (when (and (cdr one) (ngit--byte-pos (cdr one) 0 0))
          (ngit-mailinfo--fail "a NUL byte in '%s' is not allowed." (car one))))
      (vector (car author) (cdr author)
              (and subject (if (eq keep t) subject (ngit-patch--cleanup-subject subject)))
              (and date (ngit-patch--cleanup-space date))
              (apply #'concat (nreverse ngit-mailinfo--log)) patch ngit-mailinfo--flowed
              ngit-mailinfo--bad))))

;;;; Mailboxes

(defun ngit-mailsplit--from-line-p (line)
  "is_from_line: whether LINE is an mbox From line with a date."
  (and (>= (length line) 20) (string-prefix-p "From " line)
       (let ((colon (string-match ":[^:]*\\'" line (min 5 (length line)))))
         (and colon (> colon 9) (< (+ colon 3) (length line))
              (string-match-p "\\`[0-9].[0-9][0-9]:[0-9][0-9]" (substring line (- colon 4)))
              (> (string-to-number (substring line (+ colon 3))) 90)))))

(defun ngit-mailsplit-format (data)
  "detect_patch_format: `mbox', `stgit', `stgit-series', `hg' or nil for DATA."
  (if (string-match-p "\\`\\(?:\r?\n\\)*From:? " data) 'mbox
    (let* ((blank (string-match-p "\\`\r?\n" data))
           (lines (split-string (substring data 0 (min (length data) 65536)) "\r?\n"))
           (rest lines) (first nil))
      (while (and rest (string= (car rest) "")) (setq rest (cdr rest)))
      (setq first (car rest))
      (cond
       ((null first) nil)
       ((string-prefix-p "# This series applies on GIT commit" first) 'stgit-series)
       ((string= first "# HG changeset patch") 'hg)
       ((and (equal (nth 1 rest) "") (nth 2 rest)
             (string-match-p "\\`\\(?:From\\|Author\\|Date\\):" (nth 2 rest)))
        'stgit)
       (blank 'mbox)
       (t
        ;; is_mail: nothing but headers up to an empty line.
        (while (and lines (not (string= (car lines) ""))
                    (string-match-p "\\`\\(?:[ \t]\\|[!-9;-~]+:\\)" (car lines)))
          (setq lines (cdr lines)))
        (and (or (null lines) (string= (car lines) "")) 'mbox))))))

(defun ngit-mailsplit (data &optional keep-cr mboxrd single)
  "The mails of file contents DATA, as mailsplit -b cuts them.
KEEP-CR keeps carriage returns at line ends.  MBOXRD unquotes >From lines.
SINGLE takes DATA as the file of one message in a Maildir."
  (unless single (setq data (string-trim-left data "[ \t\n\r\v\f]+")))
  (let* ((n (length data)) (start 0) (pos 0) (out nil)
         (line-at (lambda (at) (substring data at (let ((e (ngit--byte-pos data ?\n at)))
                                                    (if e (1+ e) n))))))
    (when (and (> n 0) (ngit-mailsplit--from-line-p (funcall line-at 0)))
      (while (setq pos (string-search "\nFrom " data pos))
        (setq pos (1+ pos))
        (when (ngit-mailsplit--from-line-p (funcall line-at pos))
          (push (substring data start pos) out)
          (setq start pos))))
    (when (> n 0) (push (substring data start) out))
    ;; split_maildir takes the first message of each file only.
    (setq out (nreverse out))
    (when single (setq out (and out (list (car out)))))
    (mapcar (lambda (mail)
              (when (and (not keep-cr) (string-search "\r\n" mail))
                (setq mail (replace-regexp-in-string "\r\n" "\n" mail t t)))
              (if mboxrd (replace-regexp-in-string "^>\\(>*From \\)" "\\1" mail t) mail))
            out)))

(defun ngit-mailsplit-stgit (data)
  "Turn the StGit patch DATA into a mail (stgit_patch_to_mail)."
  (let ((out nil) (pos 0) (n (length data)) (subject nil) (done nil))
    (while (and (not done) (< pos n))
      (let* ((end (or (ngit--byte-pos data ?\n pos) n)) (line (substring data pos end)))
        (setq pos (min n (1+ end)))
        (cond ((string-match-p "\\`[ \t\r\v\f]*\\'" line))
              ((string-prefix-p "Author:" line) (push (concat "From:" (substring line 7) "\n") out))
              ((string-match-p "\\`\\(?:From\\|Date\\)" line) (push (concat line "\n") out))
              ((not subject) (push (concat "Subject: " line "\n") out) (setq subject t))
              (t (push (concat "\n" line "\n") out) (setq done t)))))
    (concat (apply #'concat (nreverse out)) (substring data pos))))

(defun ngit-mailsplit-hg (data)
  "Turn the Mercurial patch DATA into a mail (hg_patch_to_mail)."
  (let ((out nil) (pos 0) (n (length data)) (done nil))
    (while (and (not done) (< pos n))
      (let* ((end (or (ngit--byte-pos data ?\n pos) n)) (line (substring data pos end)))
        (setq pos (min n (1+ end)))
        (cond
         ((string-prefix-p "# User " line) (push (concat "From: " (substring line 7) "\n") out))
         ((string-prefix-p "# Date " line)
          (unless (string-match "\\`# Date \\([0-9]*\\) [ \t]*\\([-+]?[0-9]*\\)\\'" line)
            (signal 'ngit-fatal (list "error: invalid Date line")))
          (let* ((stamp (string-to-number (match-string 1 line)))
                 ;; Mercurial counts the seconds west of UTC.
                 (west (string-to-number (match-string 2 line))) (size (abs west))
                 (zone (format "%s%04d" (if (and (> west 0) (>= size 60)) "-" "+")
                               (+ (* 100 (/ size 3600)) (/ (% size 3600) 60)))))
            (push (concat "Date: " (ngit-mailsplit--rfc2822 stamp zone) "\n") out)))
         ((string-prefix-p "# " line))
         (t (push (concat "\n" line "\n") out) (setq done t)))))
    (concat (apply #'concat (nreverse out)) (substring data pos))))

(defun ngit-mailsplit--rfc2822 (stamp zone)
  "STAMP in time zone ZONE as in a mail."
  (require 'ngit-log)
  (ngit-show-date stamp zone '(rfc)))

(provide 'ngit-mailinfo)

;;; ngit-mailinfo.el ends here
