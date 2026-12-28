;;; ngit-update-server-info.el --- write dumb HTTP server metadata -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-clone-local)

(defconst ngit-update-server-info--usage
  "usage: git update-server-info [-f | --force]\n\n    -f, --[no-]force      update the info files from scratch\n\n")

(defun ngit-cmd-update-server-info (repo args)
  "Update the dumb HTTP metadata for REPO."
  (let ((seen nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((or (equal arg "-f")
              (and (string-prefix-p "--" arg)
                   (or (and (string-prefix-p "--" arg)
                            (string-prefix-p (substring arg 2) "force"))
                       (and (string-prefix-p "--no-" arg)
                            (string-prefix-p (substring arg 5) "force")))))
          (push arg seen))
         ((equal arg "-h")
          (ngit-native-write-stderr ngit-update-server-info--usage)
          (ngit--die-with 129 ""))
         ((string-prefix-p "-" arg)
          (ngit-native-write-stderr
           (concat (format "error: unknown option `%s'\n"
                           (if (string-prefix-p "--" arg) (substring arg 2) arg))
                   ngit-update-server-info--usage))
          (ngit--die-with 129 ""))
         (t
          (ngit-native-write-stderr ngit-update-server-info--usage)
          (ngit--die-with 129 "")))))
    (ngit-clone-local--server-info repo)
    0))

(provide 'ngit-update-server-info)
;;; ngit-update-server-info.el ends here
