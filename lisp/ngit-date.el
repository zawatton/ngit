;;; ngit-date.el --- Approximate date parsing -*- lexical-binding: t; -*-

;; Git's approxidate rules are needed only by date limits and reflog selectors.
;; The civil-time helpers remain in ngit-log, which is loaded by history commands.
(declare-function ngit--civil "ngit-cli" (days))
(declare-function ngit--date-now "ngit-log" ())
(declare-function ngit-local-offset "ngit-log" (stamp))
(declare-function ngit--broken-down "ngit-log" (stamp offset))
(declare-function ngit--days-from-civil "ngit-log" (year month day))
(declare-function ngit--parse-date "ngit-log" (date))
(declare-function ngit--read-file "ngit-store" (path))
(declare-function ngit--be32 "ngit-store" (s pos))
(declare-function ngit--byte-pos "ngit-store" (s byte start))
(declare-function ngit--be32s "ngit-commit" (s pos))
(declare-function ngit--be64s "ngit-commit" (s pos))
(declare-function ngit--posix-tz-offset "ngit-commit" (s time))
(declare-function ngit--posix-offset "ngit-commit" (s pos))
(declare-function ngit--posix-name-end "ngit-commit" (s pos))

(defvar ngit--approxidate-isdst 'unset
  "The tm_isdst flag date.c's approxidate_str carries into mktime.
It starts as NOW's flag and follows each update_tm's localtime_r.")

(defvar ngit--approxidate-zone 'unread
  "The local zone's TZif data, POSIX TZ string or nil, read once.")

(defun ngit--approxidate-zone ()
  "Return the local zone as TZif data, a POSIX TZ string, or nil.
This resolves TZ the way `ngit-local-offset' does."
  (when (eq ngit--approxidate-zone 'unread)
    (let* ((tz (getenv "TZ"))
           (tz (if (and tz (string-prefix-p ":" tz)) (substring tz 1) tz))
           (file (cond ((null tz) "/etc/localtime")
                       ((string= tz "") nil)
                       ((file-name-absolute-p tz) tz)
                       ((file-exists-p (concat "/usr/share/zoneinfo/" tz))
                        (concat "/usr/share/zoneinfo/" tz))))
           (data (and file (file-readable-p file) (ngit--read-file file))))
      (setq ngit--approxidate-zone
            (cond ((and data (> (length data) 44) (string= (substring data 0 4) "TZif"))
                   data)
                  ((and tz (not (string= tz ""))) tz)))))
  ngit--approxidate-zone)

(defun ngit--approxidate-posix-info (rule time)
  "Return (OFFSET . ISDST) for POSIX TZ string RULE at TIME."
  (let ((off (ngit--posix-tz-offset rule time))
        (std (- (car (ngit--posix-offset rule (ngit--posix-name-end rule 0))))))
    (cons off (/= off std))))

(defun ngit--approxidate-zone-info (time)
  "Return (OFFSET . ISDST) of the local zone at TIME, as localtime_r does."
  (let ((zone (ngit--approxidate-zone)))
    (cond
     ((null zone) (cons 0 nil))
     ((not (string-prefix-p "TZif" zone))
      (ngit--approxidate-posix-info zone time))
     (t
      (let* ((data zone)
             (v2 (/= (aref data 4) 0))
             (counts (lambda (p) (mapcar (lambda (i) (ngit--be32 data (+ p 20 (* 4 i))))
                                         '(0 1 2 3 4 5))))
             (c (funcall counts 0)) (base 44) (tsize 4))
        (when v2
          (setq base (+ 44 (* 5 (nth 3 c)) (* 6 (nth 4 c)) (nth 5 c) (* 8 (nth 2 c))
                        (nth 1 c) (nth 0 c)))
          (setq c (funcall counts base) base (+ base 44) tsize 8))
        (let* ((timecnt (nth 3 c)) (typecnt (nth 4 c))
               (idxs (+ base (* tsize timecnt)))
               (types (+ idxs timecnt))
               (lo 0) (hi timecnt) (last -1))
          ;; Ascending transition times: binary search, as ngit--tzif-offset.
          (while (< lo hi)
            (let ((mid (/ (+ lo hi) 2)))
              (if (<= (if v2 (ngit--be64s data (+ base (* 8 mid)))
                        (ngit--be32s data (+ base (* 4 mid))))
                      time)
                  (setq lo (1+ mid))
                (setq hi mid))))
          (setq last (1- lo))
          (let ((footer (and v2 (= last (1- timecnt))
                             (let ((p (+ types (* 6 typecnt) (nth 5 c) (* 12 (nth 2 c))
                                         (nth 1 c) (nth 0 c))))
                               (and (< (1+ p) (length data)) (= (aref data p) ?\n)
                                    (let ((e (ngit--byte-pos data ?\n (1+ p))))
                                      (and e (> e (1+ p)) (substring data (1+ p) e))))))))
            (if footer
                (ngit--approxidate-posix-info footer time)
              (let ((ti (+ types (* 6 (if (>= last 0) (aref data (+ idxs last)) 0)))))
                (cons (ngit--be32s data ti) (/= (aref data (+ ti 4)) 0)))))))))))

(defun ngit--approxidate-isdst-at (time)
  "Whether TIME falls in daylight saving time in the local zone."
  (cdr (ngit--approxidate-zone-info time)))

(defun ngit--approxidate-mktime (raw isdst)
  "Convert local wall-clock seconds RAW to epoch seconds as glibc mktime does.
ISDST is the tm_isdst flag date.c leaves in the struct tm, or `unset'.
When the date's DST state differs, mktime probes in 601200-second
strides, nearest first, for a time in the requested state and reads the
wall clock with its offset; with none within 228621600 seconds it
assumes a one-hour difference (glibc mktime.c __mktime_internal)."
  (let* ((guess (- raw (car (ngit--approxidate-zone-info raw))))
         (info (ngit--approxidate-zone-info guess))
         (first-offset (car info))
         (guess (- raw (car info)))
         (info (ngit--approxidate-zone-info guess)))
    (if (and (eq isdst 'unset) (/= first-offset (car info)))
        ;; Git 2.47.3 date.c parse_date_basic lets mktime normalize a DST gap
        ;; forward using the pre-transition (smaller eastward) UTC offset.
        (- raw (min first-offset (car info)))
      (if (or (eq isdst 'unset) (eq (cdr info) isdst))
        (- raw (car info))
      (let ((stride 601200) (bound (+ (/ 457243200 2) 601200))
            (delta 601200) (found nil))
        (while (and (not found) (< delta bound))
          (let ((before (ngit--approxidate-zone-info (- guess delta))))
            (if (eq (cdr before) isdst)
                (setq found (car before))
              (let ((after (ngit--approxidate-zone-info (+ guess delta))))
                (when (eq (cdr after) isdst) (setq found (car after))))))
          (setq delta (+ delta stride)))
        (- raw (or found (+ (car info) (if isdst 3600 -3600)))))))))

(defun ngit--approxidate-now ()
  "Return the test clock or current time without loading ngit-log."
  (if (fboundp 'ngit--date-now)
      (ngit--date-now)
    (let ((test (getenv "GIT_TEST_DATE_NOW")))
      (if test (string-to-number test) (floor (float-time))))))

(defun ngit--approxidate-date-valid-p (year month day)
  "Whether YEAR, MONTH, DAY form a Gregorian calendar date."
  (and (<= 1 month 12)
       (let* ((leap (or (= (% year 400) 0)
                        (and (= (% year 4) 0) (/= (% year 100) 0))))
              (days (aref [31 28 31 30 31 30 31 31 30 31 30 31] (1- month)))
              (days (if (and leap (= month 2)) 29 days)))
         (<= 1 day days))))

(defun ngit--approxidate-position (item items &optional prefix)
  "Return the index of ITEM in ITEMS, optionally matching by PREFIX."
  (let ((index 0) found)
    (while (and items (null found))
      (when (if prefix (string-prefix-p item (car items)) (equal item (car items)))
        (setq found index))
      (setq index (1+ index) items (cdr items)))
    found))

(defun ngit--approxidate-digit-p (char)
  "Whether CHAR is an ASCII digit, as date.c's isdigit test requires."
  (and (<= ?0 char) (<= char ?9)))

(defun ngit--approxidate-alpha-p (char)
  "Whether CHAR is an ASCII letter, as date.c's isalpha test requires."
  (or (and (<= ?a char) (<= char ?z))
      (and (<= ?A char) (<= char ?Z))))

(defun ngit--approxidate-numeric-date (s)
  "Decode a numeric date S as (YEAR MONTH DAY), using Git's field order."
  (let (year month day)
    (cond
     ((string-match "\\`\\([0-9]\\{4\\}\\)\\([./-]\\)\\([0-9][0-9]?\\)\\2\\([0-9][0-9]?\\)\\'" s)
      (setq year (string-to-number (match-string 1 s))
            month (string-to-number (match-string 3 s))
            day (string-to-number (match-string 4 s)))
      (unless (ngit--approxidate-date-valid-p year month day)
        (let ((tmp month)) (setq month day day tmp)))
      (unless (ngit--approxidate-date-valid-p year month day) (setq year nil)))
     ((string-match "\\`\\([0-9][0-9]?\\)\\([./]\\)\\([0-9][0-9]?\\)\\2\\([0-9]\\{4\\}\\)\\'" s)
      (let ((a (string-to-number (match-string 1 s)))
            (b (string-to-number (match-string 3 s))))
        (setq year (string-to-number (match-string 4 s)))
        (if (string= (match-string 2 s) ".")
            (setq day a month b)
          (if (> a 12) (setq day a month b) (setq month a day b)))
        (unless (ngit--approxidate-date-valid-p year month day)
          (let ((tmp month)) (setq month day day tmp)))
        (unless (ngit--approxidate-date-valid-p year month day) (setq year nil)))))
    ;; date.c match_multi_number passes no "now" to is_date for these
    ;; explicit-year forms, so a future date keeps its year; a year-last
    ;; date refused as future is re-read field by field to the same date.
    (when year
      (vector year month day))))

(defun ngit--approxidate-normalize-date (s)
  "Normalize a numeric date prefix in S to ISO while preserving its suffix."
  (let ((date-token nil) (suffix nil))
    (when (or (string-match "\\`\\([0-9]\\{4\\}[./-][0-9][0-9]?[./-][0-9][0-9]?\\)\\(.*\\)\\'" s)
              (string-match "\\`\\([0-9][0-9]?[./][0-9][0-9]?[./][0-9]\\{4\\}\\)\\(.*\\)\\'" s))
      (setq date-token (match-string 1 s) suffix (match-string 2 s))
      (let ((date (ngit--approxidate-numeric-date date-token)))
        (when date
          (format "%04d-%02d-%02d%s" (aref date 0) (aref date 1) (aref date 2) suffix))))))

(defun ngit--approxidate-stamp (tm)
  "Convert the local broken-down date TM to epoch seconds."
  (let ((raw (+ (* 86400 (ngit--days-from-civil (aref tm 0) (aref tm 1) (aref tm 2)))
                (* 3600 (aref tm 3)) (* 60 (aref tm 4)) (aref tm 5))))
    ;; date.c:update_tm calls mktime with the tm_isdst bit inherited from
    ;; NOW or from the previous localtime_r.
    (ngit--approxidate-mktime raw ngit--approxidate-isdst)))

(defun ngit--approxidate-update (tm now seconds)
  "Apply date.c:update_tm to TM using NOW and relative SECONDS."
  (when (< (aref tm 2) 0) (aset tm 2 (aref now 2)))
  (when (< (aref tm 1) 0) (aset tm 1 (aref now 1)))
  (when (< (aref tm 0) 0)
    (aset tm 0 (aref now 0))
    (when (> (aref tm 1) (aref now 1)) (aset tm 0 (1- (aref tm 0)))))
  (let* ((stamp (- (ngit--approxidate-stamp tm) seconds))
         (local (+ stamp (ngit-local-offset stamp)))
         (days (floor local 86400)) (secs (- local (* days 86400)))
         (date (ngit--civil days)))
    (aset tm 0 (nth 0 date)) (aset tm 1 (nth 1 date)) (aset tm 2 (nth 2 date))
    (aset tm 3 (/ secs 3600)) (aset tm 4 (/ (% secs 3600) 60)) (aset tm 5 (% secs 60))
    (setq ngit--approxidate-isdst (ngit--approxidate-isdst-at stamp))
    stamp))

(defun ngit--approxidate-pending (tm number)
  "Apply date.c:pending_number's field selection to TM."
  (when (/= number 0)
    (cond ((and (< (aref tm 2) 0) (< number 32)) (aset tm 2 number))
          ((and (< (aref tm 1) 0) (< number 13)) (aset tm 1 number))
          ((< (aref tm 0) 0)
           (aset tm 0 (cond ((and (> number 1969) (< number 2100)) number)
                            ((and (> number 69) (< number 100)) (+ number 1900))
                            ((< number 38) (+ 2000 number))
                            (t -1)))))))

(defun ngit--approxidate-date (tm year month day now-stamp &optional refuse-future)
  "Apply date.c:set_date semantics to TM; return non-nil on accepted fields."
  (when (and (numberp month) (numberp day) (<= 1 month) (<= month 12)
             (<= 1 day) (<= day 31))
    (let* ((yearless (or (null year) (and (numberp year) (= year -1))))
           (year (cond (yearless (aref (ngit--broken-down now-stamp 0) 0))
                       ((and (>= year 1970) (< year 2100)) year)
                       ((and (> year 70) (< year 100)) (+ year 1900))
                       ((< year 38) (+ year 2000))))
           (raw (and year (+ (* 86400 (ngit--days-from-civil year month day))
                             (* 3600 (aref tm 3)) (* 60 (aref tm 4)) (aref tm 5)))))
      ;; date.c:is_date without a "now" (the explicit-year forms) writes
      ;; tm_mon and tm_mday before it checks the year, so a refused year
      ;; such as 1969 leaves them set for pending_number.
      (unless (or raw refuse-future)
        (aset tm 1 month) (aset tm 2 day))
      (when (and raw (or (not refuse-future) (<= raw (+ now-stamp 864000))))
        ;; date.c:set_date uses the check year only for the future guard; a
        ;; yearless date leaves tm_year unset for update_tm's local rollover.
        (unless yearless (aset tm 0 year))
        (aset tm 1 month) (aset tm 2 day) t))))

(defun ngit--approxidate-multi (tm a sep b c now-stamp)
  "Port date.c:match_multi_number for A SEP B C."
  (if (= sep ?:)
      (when (and (<= a 24) (<= b 59) (<= (or c 0) 60))
        (aset tm 3 a) (aset tm 4 b) (aset tm 5 (or c 0)) t)
    (let* ((explicit-year (> a 70))
           (choices (if explicit-year
                        (list (list a b c) (list a c b))
                      (append (unless (= sep ?.) (list (list c a b)))
                              (list (list c b a))
                              (when (= sep ?.) (list (list c a b))))))
           (accepted nil))
      (while (and choices (not accepted))
        (let ((v (car choices)))
          (setq accepted (ngit--approxidate-date tm (nth 0 v) (nth 1 v) (nth 2 v)
                                                now-stamp (not explicit-year)))
          (setq choices (cdr choices))))
      accepted)))

(defun ngit--approximate-seconds (s)
  "Parse S using Git v2.47.3 date.c's approxidate_str token loop."
  (let* ((now-stamp (ngit--approxidate-now))
         (now (ngit--broken-down now-stamp (ngit-local-offset now-stamp)))
         (tm (copy-sequence now)) (pos 0) (len (length s))
         (ngit--approxidate-isdst (ngit--approxidate-isdst-at now-stamp))
         (number 0) (touched nil)
         (months '("january" "february" "march" "april" "may" "june" "july" "august" "september" "october" "november" "december"))
         (weekdays '("sunday" "monday" "tuesday" "wednesday" "thursday" "friday" "saturday")))
    ;; date.c:approxidate_str resets only the date fields; local clock fields stay from now.
    (aset tm 0 -1) (aset tm 1 -1) (aset tm 2 -1)
    (while (< pos len)
      (let ((ch (aref s pos)))
        (setq pos (1+ pos))
        (cond
         ((ngit--approxidate-digit-p ch)
          (ngit--approxidate-pending tm number)
          (let ((start (1- pos)))
            (while (and (< pos len) (ngit--approxidate-digit-p (aref s pos))) (setq pos (1+ pos)))
            (let* ((value (string-to-number (substring s start pos)))
                   (digits-end pos))
              (if (and (< pos len) (memq (aref s pos) '(?: ?. ?/ ?-))
                       (< (1+ pos) len) (ngit--approxidate-digit-p (aref s (1+ pos))))
                  (let* ((sep (aref s pos)) (p (1+ pos)))
                    (while (and (< p len) (ngit--approxidate-digit-p (aref s p))) (setq p (1+ p)))
                    (let ((b (string-to-number (substring s (1+ pos) p))) c (finish p))
                      (when (and (< p len) (= (aref s p) sep)
                                 (< (1+ p) len) (ngit--approxidate-digit-p (aref s (1+ p))))
                        (setq pos (1+ p))
                        (let ((q pos))
                          (while (and (< q len) (ngit--approxidate-digit-p (aref s q)))
                            (setq q (1+ q)))
                          (setq c (string-to-number (substring s pos q)) finish q)))
                      (if (ngit--approxidate-multi tm value sep b c now-stamp)
                          (setq number 0 pos finish)
                        (setq number value pos digits-end))))
                (when (or (/= ch ?0) (<= (- digits-end start) 2)) (setq number value))
                (setq pos digits-end))
              (setq touched t))))
         ((ngit--approxidate-alpha-p ch)
          (let ((start (1- pos)))
            (while (and (< pos len) (ngit--approxidate-alpha-p (aref s pos)))
              (setq pos (1+ pos)))
            (let* ((word (downcase (substring s start pos)))
                   (month (and (>= (length word) 3)
                               (ngit--approxidate-position word months t)))
                   (weekday (and (>= (length word) 3)
                                 (ngit--approxidate-position word weekdays t)))
                   (unit-index (ngit--approxidate-position
                                word '("seconds" "minutes" "hours" "days" "weeks") t))
                   (unit (and unit-index
                              (let* ((name (nth unit-index '("seconds" "minutes" "hours" "days" "weeks")))
                                     (threshold (1- (length name))))
                                (and (>= (length word) threshold)
                                     (nth unit-index '(1 60 3600 86400 604800)))))))
              (cond
               (month (aset tm 1 (1+ month)) (setq touched t))
               ((member word '("yesterday" "noon" "midnight" "tea" "pm" "am" "never" "now"))
                (setq touched t)
                (cond
                 ((string= word "yesterday") (setq number 0) (ngit--approxidate-update tm now 86400))
                 ((member word '("noon" "midnight" "tea"))
                  (ngit--approxidate-pending tm number) (setq number 0)
                  (let ((hour (cond ((string= word "noon") 12) ((string= word "tea") 17) (t 0))))
                    (when (< (aref tm 3) hour) (ngit--approxidate-update tm now 86400))
                    (aset tm 3 hour) (aset tm 4 0) (aset tm 5 0)))
                 ((member word '("pm" "am"))
                  (let ((has-number (/= number 0))
                        (hour (if (/= number 0) number (aref tm 3))))
                    (setq number 0)
                    (aset tm 3 (+ (% hour 12) (if (string= word "pm") 12 0)))
                    (when has-number (aset tm 4 0) (aset tm 5 0))))
                 ((string= word "never")
                  (setq tm (ngit--broken-down 0 (ngit-local-offset 0))
                        ngit--approxidate-isdst (ngit--approxidate-isdst-at 0)
                        number 0))
                 ((string= word "now")
                  (setq number 0) (ngit--approxidate-update tm now 0))))
               ((= number 0)
                (let ((n (ngit--approxidate-position word '("zero" "one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten"))))
                  (when (and n (> n 0)) (setq number n touched t))
                  (when (string= word "last") (setq number 1 touched t))))
               (unit (ngit--approxidate-update tm now (* unit number)) (setq number 0 touched t))
               (weekday
                (let* ((diff (- (aref tm 6) weekday)) (n (1- number)))
                  (setq number 0) (when (<= diff 0) (setq n (1+ n)))
                  (ngit--approxidate-update tm now (* 86400 (+ diff (* 7 n)))) (setq touched t)))
               ((and (> number 0) (string-prefix-p word "months") (>= (length word) 5))
                (ngit--approxidate-update tm now 0)
                (let ((n (- (1- (aref tm 1)) number)))
                  (while (< n 0) (setq n (+ n 12)) (aset tm 0 (1- (aref tm 0))))
                  (aset tm 1 (1+ n))) (setq number 0 touched t))
               ((and (> number 0) (string-prefix-p word "years") (>= (length word) 4))
                (ngit--approxidate-update tm now 0) (aset tm 0 (- (aref tm 0) number))
                (setq number 0 touched t)))))))))
    (ngit--approxidate-pending tm number)
    (when touched (ngit--approxidate-update tm now 0))))

(defun ngit--approxidate-basic-compact (s)
  "Parse date.c compact ISO dates and clocks in S, or return nil."
  (let (date hour minute second zone)
    (cond
     ((string-match "\\`\\([0-9]\\{8\\}\\)T\\([0-9][0-9]\\(?:[0-9][0-9]\\(?:[0-9][0-9]\\)?\\)?\\)\\(?:[ ]*\\(Z\\|UTC\\|GMT\\|[-+][0-9][0-9]:?[0-9][0-9]\\)\\)?\\'" s)
      (let ((clock (match-string 2 s)))
        (setq date (match-string 1 s) zone (match-string 3 s)
              hour (string-to-number (substring clock 0 2))
              minute (if (>= (length clock) 4) (string-to-number (substring clock 2 4)) 0)
              second (if (= (length clock) 6) (string-to-number (substring clock 4 6)) 0))))
     ((string-match "\\`\\([0-9]\\{8\\}\\) +\\([0-9][0-9]?\\):\\([0-9][0-9]\\)\\(?::\\([0-9][0-9]\\)\\)?\\(?:[ ]+\\(Z\\|UTC\\|GMT\\|[-+][0-9][0-9]:?[0-9][0-9]\\)\\)?\\'" s)
      (setq date (match-string 1 s) hour (string-to-number (match-string 2 s))
            minute (string-to-number (match-string 3 s))
            second (string-to-number (or (match-string 4 s) "0"))
            zone (match-string 5 s))))
    (when (and date (<= 0 hour) (<= hour 24) (<= 0 minute) (<= minute 59)
               (<= 0 second) (<= second 60))
      (let ((year (string-to-number (substring date 0 4)))
            (month (string-to-number (substring date 4 6)))
            (day (string-to-number (substring date 6 8))))
        (when (ngit--approxidate-date-valid-p year month day)
          (let* ((raw (+ (* 86400 (ngit--days-from-civil year month day))
                         (* 3600 hour) (* 60 minute) second))
                 (offset (cond
                          ((or (null zone) (member zone '("Z" "UTC" "GMT")))
                           (if zone 0 (ngit-local-offset raw)))
                          (t (let* ((z (replace-regexp-in-string ":" "" zone))
                                    (sign (if (= (aref z 0) ?-) -1 1)))
                               (* sign (+ (* 3600 (string-to-number (substring z 1 3)))
                                          (* 60 (string-to-number (substring z 3 5))))))))))
            (- raw offset)))))))

(defun ngit--parse-approxidate (s &optional careful)
  "Parse S as Git approxidate, returning epoch seconds.
With CAREFUL, return nil when S names no date.  Otherwise, as log's
date-limit parser does, an unrecognised value means the current time.
This follows date.c:approxidate_careful and match_multi_number in Git
v2.47.3."
  (let* ((clean (string-trim s))
         (at-prefix (string-prefix-p "@" clean))
         (parse-input (if at-prefix (substring clean 1) clean))
         (number-prefix (and (string-match "\\`\\([0-9]+\\)" parse-input)
                             (match-string 1 parse-input)))
         ;; parse_date_basic accepts a leading epoch before ignored trailing words.
         (raw-stamp (and number-prefix
                         (<= 100000000 (string-to-number number-prefix) 4102444799)
                         (or (not at-prefix)
                             (string= parse-input number-prefix)
                             (string-match-p "\\`[0-9]+ +[-+][0-9][0-9][0-9][0-9]\\'" parse-input))))
         ;; date.c:approxidate_careful tries parse_date_basic before its token loop.
         (compact (ngit--approxidate-basic-compact clean))
         (basic (and (not compact)
                     (or (string-match-p "[T:]" clean) (string-match-p "," clean))
                     (condition-case nil (ngit--parse-date clean) (error nil))))
         (stamp
          (or (and raw-stamp
                   (condition-case nil
                       (let ((parsed (ngit--parse-date number-prefix)))
                         (string-to-number (car (split-string parsed " "))))
                     (error nil)))
              ;; date.c:parse_date_basic fails on a time before the
              ;; epoch, so approxidate_str reads the words (and ignores
              ;; the zone) instead.
              (and compact (>= compact 0) compact)
              (and basic
                   (let ((v (string-to-number (car (split-string basic " ")))))
                     (and (>= v 0) v)))
              (ngit--approximate-seconds (downcase clean)))))
    ;; date.c returns timestamp_t.  Conversion of a pre-epoch time therefore
    ;; wraps modulo 2^64, including values used by revision age limits.
    (cond ((and stamp (< stamp 0)) (+ stamp 18446744073709551616))
          (stamp stamp)
          (careful nil)
          (t (ngit--approxidate-now)))))

(provide 'ngit-date)
;;; ngit-date.el ends here
