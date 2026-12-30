;;; ngit-pack-uris.el --- Protocol v2 packfile URI downloads -*- lexical-binding: t; -*-

(require 'ngit-transport)
(require 'ngit-transport-http)

(defun ngit-pack-uris--download (repo uri path temp)
  "Download URI to PATH and keep the server's temporary pack name on HTTP failure."
  (condition-case err
      (ngit-http-download repo uri path 'packfile)
    (ngit-http-download-failed
     (condition-case nil (ngit-write-file temp "" t) (file-already-exists nil))
     (let* ((parts (ngit-http--url uri))
            (authority (nth 4 parts))
            (host (if (string-prefix-p "[" authority)
                      (substring authority 1 (string-search "]" authority))
                    (substring authority 0 (string-search ":" authority)))))
       (ngit--die
        (concat "fatal: failed to get '%s' url from '%s' (full URL redacted due to GIT_TRACE_REDACT setting)\n"
                "The requested URL returned error: %d\n"
                "fatal: fetch-pack: expected keep then TAB at start of http-fetch output")
        (nth 3 parts) host (cadr err))))))

(defun ngit-pack-uris--install (repo path dir)
  "Index a downloaded pack, retaining the failed indexing input in DIR."
  (condition-case err
      (progn
        (when (< (ngit-native-file-size path) 12) (ngit--die "fatal: early EOF"))
        (ngit-tr--install-pack repo path))
    (error
     (when (file-exists-p path)
       (ngit-native-close path)
       (set-file-modes path (ngit-native-creation-mode #o444))
       (ngit-rename-file path (make-temp-file (expand-file-name "tmp_pack_" dir)) t))
     (ngit--die "%s\nfatal: finish_http_pack_request gave result -1\nfatal: fetch-pack: expected keep then TAB at start of http-fetch output"
                (if (eq (car err) 'ngit-fatal) (cadr err) (error-message-string err))))))

(defun ngit-pack-uris-install (repo entries)
  "Download and install the verified (CHECKSUM . URI) ENTRIES into REPO."
  (let ((dir (expand-file-name "objects/pack/" (ngit-repo-commondir repo)))
        (ngit-tr--keep-received-pack (ngit-tr--pack-keep-message))
        (ngit-tr--kept-pack nil)
        locks)
    (dolist (entry entries)
      (let* ((uri (cdr entry))
             (protocol (ngit-transport--protocol uri))
             (path (make-temp-file "ngit-pack-uri-"))
             (expected (downcase (car entry)))
             (temp (expand-file-name (concat "pack-" expected ".pack.temp") dir)))
        (unwind-protect
            (progn
              (unless (member protocol '("http" "https"))
                (ngit--die "fatal: unsupported packfile URI protocol: %s" protocol))
              (ngit-transport-check-allowed repo protocol)
              (ngit-pack-uris--download repo uri path temp)
              (let* ((size (ngit-native-file-size path))
                     (actual (and (>= size (+ 12 ngit-hash-raw))
                                  (ngit-hex (ngit-native-read-bytes
                                             path (- size ngit-hash-raw) ngit-hash-raw)))))
                (setq ngit-tr--kept-pack nil)
                (ngit-pack-uris--install repo path dir)
                (unless (equal actual expected)
                  (ngit--die "fatal: fetch-pack: pack downloaded from %s does not match expected hash %s"
                             uri expected))
                (when ngit-tr--kept-pack
                  (push (expand-file-name (concat "pack-" ngit-tr--kept-pack ".keep") dir) locks))))
          (ngit-native-close path)
          (dolist (file (list path (concat path ".idx")))
            (when (file-exists-p file) (ngit-delete-file file))))))
    (dolist (lock locks) (ngit-delete-file lock))))

(provide 'ngit-pack-uris)
;;; ngit-pack-uris.el ends here
