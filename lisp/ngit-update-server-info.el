;;; ngit-update-server-info.el --- write dumb HTTP server metadata -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-clone-local)

(defconst ngit-update-server-info--usage
  "usage: git update-server-info [-f | --force]\n\n    -f, --[no-]force      update the info files from scratch\n\n")

(defun ngit-cmd-update-server-info (repo args &optional existing written fanout-reported first-midx)
  "Update the dumb HTTP metadata for REPO."
  (let ((force nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((or (equal arg "-f")
              (and (string-prefix-p "--" arg)
                   (or (and (string-prefix-p "--" arg)
                            (string-prefix-p (substring arg 2) "force"))
                       (and (string-prefix-p "--no-" arg)
                            (string-prefix-p (substring arg 5) "force")))))
          (setq force (not (string-prefix-p "--no-" arg))))
         ((equal arg "-h")
          (ngit--emit ngit-update-server-info--usage)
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
    (when (ngit-config-bool repo "core.multiPackIndex" t)
      (ngit--midx-table repo))
    (require 'ngit-commit-graph)
    (let* ((object-dir (expand-file-name "objects" (ngit-repo-commondir repo)))
           (graph (expand-file-name "info/commit-graph" object-dir))
           (diagnostic
            (or (and (not fanout-reported) (ngit-config-bool repo "core.commitGraph" t)
                     (ngit-commit-graph--fanout-diagnostic graph))
                (ngit-commit-graph--improper-offset-message graph))))
      (when diagnostic (ngit-native-write-stderr diagnostic)))
    (ngit-clone-local--server-info repo force existing written first-midx)
    0))

(provide 'ngit-update-server-info)
;;; ngit-update-server-info.el ends here
