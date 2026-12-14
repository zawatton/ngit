;;; ngit-date.el --- Approximate date parsing -*- lexical-binding: t; -*-

;; Git's approxidate rules are needed only by date limits and reflog selectors.
;; The civil-time helpers remain in ngit-log, which is loaded by history commands.
(declare-function ngit--date-now "ngit-log" ())
(declare-function ngit-local-offset "ngit-log" (stamp))
(declare-function ngit--broken-down "ngit-log" (stamp offset))
(declare-function ngit--days-from-civil "ngit-log" (year month day))
(declare-function ngit--parse-date "ngit-log" (date))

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

(defun ngit--approximate-seconds (s)
  "Parse Git's approxidate words in local civil time."
  (let* ((s (downcase (string-trim s)))
         (now (ngit--date-now)) (off (ngit-local-offset now))
         (tm (ngit--broken-down now off))
         (year (aref tm 0)) (month (aref tm 1)) (day (aref tm 2))
         (hour (aref tm 3)) (minute (aref tm 4)) (second (aref tm 5))
         (current-hour (aref tm 3)) (daypart nil) (bare-clock nil) (weekday-stamp nil)
         (units '(("second" . 1) ("minute" . 60) ("hour" . 3600)
                  ("day" . 86400) ("week" . 604800)))
         (numbers '("zero" "one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten"))
         (stamp now) (touched nil) (clock nil) (zone nil) (date-only nil)
         (rest s) (amount 0))
    ;; The ISO form is the strictest and carries an optional explicit zone.
    (when (string-match
           "\\`\\([0-9]\\{4\\}\\)-\\([0-9][0-9]\\)-\\([0-9][0-9]\\)\\(?:[t ]\\([0-9][0-9]?\\):\\([0-9][0-9]\\)\\(?::\\([0-9][0-9]\\)\\)?\\)?[ ]*\\(z\\|[-+][0-9][0-9]:?[0-9][0-9]\\)?\\'" s)
      (setq year (string-to-number (match-string 1 s))
            month (string-to-number (match-string 2 s))
            day (string-to-number (match-string 3 s))
            date-only (null (match-string 4 s))
            hour (if (match-string 4 s) (string-to-number (match-string 4 s)) hour)
            minute (if (match-string 4 s) (string-to-number (or (match-string 5 s) "0")) minute)
            second (if (match-string 4 s) (string-to-number (or (match-string 6 s) "0")) second)
            zone (match-string 7 s) touched t rest ""))
    ;; Git v2.47.3 date.c:match_multi_number accepts dotted/slash dates.
    (when (not touched)
      (let ((date (ngit--approxidate-numeric-date s)))
        (when date
          (setq year (aref date 0) month (aref date 1) day (aref date 2)
                touched t date-only t rest ""))))
    (when (not touched)
      (let* ((month-first (string-match
                           "\\`\\([a-z]+\\) +\\([0-9][0-9]?\\)\\(?:,? +\\([0-9]\\{4\\}\\)\\)?\\'" s))
             (match (or month-first
                        (string-match "\\`\\([0-9][0-9]?\\) +\\([a-z]+\\)\\(?: +\\([0-9]\\{4\\}\\)\\)?\\'" s))))
        (when match
          (let* ((reverse-order (not month-first))
                 (month-name (match-string (if reverse-order 2 1) s))
                 (day-text (match-string (if reverse-order 1 2) s))
                 (year-text (match-string 3 s))
                 (names '("january" "february" "march" "april" "may" "june" "july" "august" "september" "october" "november" "december"))
                 (month-index (ngit--approxidate-position month-name names t)))
            (when month-index
              (setq day (string-to-number day-text)
                    month (1+ month-index)
                    year (string-to-number (or year-text (number-to-string
                                                         (if (> month (aref tm 1)) (1- year) year))))
                    touched t date-only t rest ""))))))
    ;; Extract a time suffix; it can be combined with a date or relative day.
    (when (and (not touched)
               (string-match "\\`\\(.*?\\)\\(?:[ ,]+\\)?\\([0-9][0-9]?\\):\\([0-9][0-9]\\)\\(?::\\([0-9][0-9]\\)\\)?\\([ap]m\\)?\\'" s))
      (setq rest (string-trim (match-string 1 s))
            hour (string-to-number (match-string 2 s))
            minute (string-to-number (match-string 3 s))
            second (string-to-number (or (match-string 4 s) "0"))
            clock t touched t))
    (when (and (not clock) (string-match "\\`\\(.*?\\)\\(?:[ ,]+\\)?\\([0-9][0-9]?\\)\\([ap]m\\)\\'" s))
      (setq rest (string-trim (match-string 1 s)) hour (string-to-number (match-string 2 s))
            minute 0 second 0 clock t touched t))
    (when (and (not touched) (not clock)
               (string-match "\\`\\(.*?\\)[ ,]+\\([0-9][0-9]?\\)\\'" s))
      (setq rest (string-trim (match-string 1 s)) hour (string-to-number (match-string 2 s))
            minute 0 second 0 clock t touched t bare-clock t))
    (when (and (not clock) (string-match "\\`\\(?:\\(.*\\)[ ,]+\\)?\\(noon\\|midnight\\|tea\\)\\'" s))
      (setq rest (string-trim (or (match-string 1 s) ""))
            hour (pcase (match-string 2 s) ("noon" 12) ("tea" 17) (_ 0))
            minute 0 second 0 clock t touched t daypart t))
    (when (and clock (string-match "\\(?:am\\|pm\\)\\'" s))
      (let ((suffix (match-string 0 s)))
        (setq hour (mod hour 12))
        (when (string= suffix "pm") (setq hour (+ hour 12)))))
    (when (and bare-clock
               (string-match "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]\\'" rest))
      (setq clock nil hour (aref tm 3) minute (aref tm 4) second (aref tm 5)))
    (when (and (not touched)
               (string-match "\\`\\(?:last +\\)?\\([0-9]+ +\\)?\\(sun\\|mon\\|tues\\|wednes\\|thurs\\|fri\\|satur\\)day\\'" s))
      (let* ((count-text (match-string 1 s))
             (name (match-string 2 s))
             (names '("sun" "mon" "tues" "wednes" "thurs" "fri" "satur"))
             (wd (ngit--approxidate-position name names))
             (n (cond (count-text (1- (string-to-number count-text)))
                      ((string-prefix-p "last " s) 0)
                      (t 0)))
             (diff (- (aref tm 6) wd))
             ;; date.c:approxidate_alpha treats the weekday count as
             ;; *num - 1, then moves non-future weekdays back in whole weeks.
             (delta (progn (when (<= diff 0) (setq n (1+ n)))
                           (+ diff (* 7 n))))
             )
        (setq stamp (- now (* delta 86400)) touched t rest "" weekday-stamp t)))
    (when (and (not (string= rest ""))
               (string-match "\\`\\([0-9]\\{4\\}\\)-\\([0-9][0-9]\\)-\\([0-9][0-9]\\)\\'" rest))
      (setq year (string-to-number (match-string 1 rest)) month (string-to-number (match-string 2 rest))
            day (string-to-number (match-string 3 rest)) touched t date-only t rest ""))
    (when (and touched date-only)
      (setq stamp (- (+ (* 86400 (ngit--days-from-civil year month day))
                        (* hour 3600) (* minute 60) second) off)))
    (when (and touched (not date-only) (not weekday-stamp) (string= rest ""))
      (let ((raw (+ (* 86400 (ngit--days-from-civil year month day)) (* hour 3600) (* minute 60) second)))
        (setq stamp
              (- raw (cond ((equal zone "z") 0)
                           (zone (* (if (= (aref zone 0) ?-) -1 1)
                                    (+ (* 3600 (string-to-number (substring zone 1 3)))
                                       (* 60 (string-to-number (substring zone (if (= (aref zone 3) ?:) 4 3)))))))
                           (t (ngit-local-offset raw)))))))
    (when (and daypart (< current-hour hour))
      (setq stamp (- stamp 86400)))
    (if (and touched (string= rest "")) stamp
      (let ((words (split-string (if (string= rest "") s rest) "[ .]+" t))
            (weekday nil))
        (let ((phrase (string-trim (or rest s))))
        (unless weekday
          (when (string-match "\\`\\(?:last +\\|\\([0-9]+ +\\)\\)?\\(sun\\|mon\\|tues\\|wednes\\|thurs\\|fri\\|satur\\)day\\'" phrase)
            (setq weekday (match-string 2 phrase))))
        (if weekday
            (let* ((names '("sun" "mon" "tues" "wednes" "thurs" "fri" "satur"))
                   (wd (ngit--approxidate-position weekday names))
                   (count-text (and (string-match "\\`\\([0-9]+\\) +" phrase)
                                    (match-string 1 phrase)))
                   (n (if count-text (1- (string-to-number count-text)) 0))
                   (diff (- (aref tm 6) wd))
                   (days (unless clock
                           (when (<= diff 0) (setq n (1+ n)))
                           (+ diff (* 7 n))))
                   (target-day (if clock
                                   (ngit--days-from-civil year month day)
                                 (- (ngit--days-from-civil year month day) days)))
                   (raw (+ (* 86400 target-day) (* (if clock hour current-hour) 3600)
                           (* (if clock minute (aref tm 4)) 60)
                           (if clock second (aref tm 5))))
                   (candidate (- raw (ngit-local-offset raw))))
              ;; date.c:approxidate_alpha moves weekdays; date_time applies a
              ;; following clock to the current local day. Its named dayparts
              ;; are rolled back below when that hour is still in the future.
              (setq stamp candidate touched t rest "")))
          (while words
            (let* ((word (pop words)) (unit (assoc (string-remove-suffix "s" word) units))
                   (num (ngit--approxidate-position word numbers)))
              (cond
               ((string-match-p "\\`[0-9]+\\'" word) (setq amount (string-to-number word)))
               (num (setq amount num))
               ((string= word "last") (setq amount 1))
               ((member word '("yesterday")) (setq stamp (- stamp 86400) touched t))
               ((string= word "now") (setq touched t))
               ((string= word "never") (setq stamp 0 touched t words nil))
               ((member word '("midnight" "noon" "tea"))
                (setq off (ngit-local-offset stamp) tm (ngit--broken-down stamp off)
                      stamp (- (+ (* 86400 (ngit--days-from-civil (aref tm 0) (aref tm 1) (aref tm 2)))
                                  (pcase word ("noon" 43200) ("tea" 61200) (_ 0))) off)
                      touched t amount 0 daypart t))
               (unit (setq stamp (- stamp (* amount (cdr unit))) touched t amount 0))
               ((member word '("month" "months" "year" "years"))
                (setq off (ngit-local-offset stamp) tm (ngit--broken-down stamp off))
                (let* ((months (if (string-prefix-p "year" word) (* amount 12) amount))
                       (total (- (+ (* (aref tm 0) 12) (1- (aref tm 1))) months))
                       (y (floor total 12)) (m (1+ (mod total 12))))
                  (setq stamp (- (+ (* 86400 (ngit--days-from-civil y m (aref tm 2)))
                                    (* 3600 (aref tm 3)) (* 60 (aref tm 4)) (aref tm 5)) off)
                        touched t amount 0))))))
          (when (and touched clock)
            (let* ((toff (ngit-local-offset stamp)) (dt (ngit--broken-down stamp toff)))
              (setq stamp
                    (- (+ (* 86400 (ngit--days-from-civil (aref dt 0) (aref dt 1) (aref dt 2)))
                          (* hour 3600) (* minute 60) second) toff))))
          (when (and touched daypart (< current-hour hour))
            (setq stamp (- stamp 86400)))
          (if touched stamp nil))))))

(defun ngit--parse-approxidate (s &optional careful)
  "Parse S as Git approxidate, returning epoch seconds.
With CAREFUL, return nil when S names no date.  Otherwise, as log's
date-limit parser does, an unrecognised value means the current time.
This follows date.c:approxidate_careful and match_multi_number in Git
v2.47.3."
  (let* ((clean (downcase (string-trim s)))
         (candidate (or (ngit--approxidate-normalize-date clean) clean))
         (bare-weekday (string-match-p
                        "\\`\\(?:sun\\|mon\\|tues\\|wednes\\|thurs\\|fri\\|satur\\)day\\'"
                        clean))
         (raw-stamp (or (string-prefix-p "@" clean)
                        (string-match-p "\\`[0-9]+\\(?: +[-+][0-9][0-9]:?[0-9][0-9]\\)?\\'" clean)))
         (stamp
          (unless bare-weekday
            (or (and raw-stamp
                     (condition-case nil
                         (let ((parsed (ngit--parse-date
                                        (if (string-prefix-p "@" clean)
                                            (substring clean 1) clean))))
                           (string-to-number (car (split-string parsed " "))))
                       (error nil)))
                (ngit--approximate-seconds candidate)
                (and (not raw-stamp)
                     (condition-case nil
                         (let ((parsed (ngit--parse-date candidate)))
                           (string-to-number (car (split-string parsed " "))))
                       (error nil)))))))
    (cond (stamp stamp)
          (careful nil)
          (t (ngit--date-now)))))

(provide 'ngit-date)
;;; ngit-date.el ends here
