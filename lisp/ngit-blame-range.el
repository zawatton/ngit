;;; ngit-blame-range.el --- optional blame range options -*- lexical-binding: t; -*-

;;; Code:

(defun ngit-blame-range-option-p (argument option)
  "Return non-nil when ARGUMENT is an unambiguous prefix of OPTION."
  (and (string-prefix-p argument option)
       (>= (length argument) (length "--first-p"))))

(provide 'ngit-blame-range)
;;; ngit-blame-range.el ends here
