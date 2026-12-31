;;; ngit-config-urlmatch.el --- URL-specific config lookup -*- lexical-binding: t; -*-

;;; Code:

(require 'ngit-config-edit)

(defun ngit-config-urlmatch--url-parts (url)
  "Parse URL into (SCHEME HOST PORT PATH), or signal Git's URL error."
  (unless (and (string-match
                "\\`\\([A-Za-z][A-Za-z0-9+.-]*\\)://\\([^/?#]*\\)\\(/[^?#]*\\)?\\(?:[?#].*\\)?\\'"
                url))
    (ngit--die-with 128 "fatal: invalid URL scheme name or missing '://' suffix"))
  (let* ((scheme (downcase (match-string 1 url)))
         (authority (match-string 2 url))
         (path (or (match-string 3 url) ""))
         (at (string-search "@" authority))
         (authority (if at (substring authority (1+ at)) authority))
         host port)
    (cond
     ((string-match "\\`\\(\\[[^]]+\\]\\)\\(?::\\([0-9]+\\)\\)?\\'" authority)
      (setq host (downcase (match-string 1 authority))
            port (and (match-string 2 authority) (string-to-number (match-string 2 authority))))
      (when (and port (or (< port 1) (> port 65535)))
        (ngit--die-with 128 "fatal: invalid URL scheme name or missing '://' suffix")))
     ((string-match "\\`\\([^:]*\\)\\(?::\\([0-9]+\\)\\)?\\'" authority)
      (setq host (downcase (match-string 1 authority))
            port (and (match-string 2 authority) (string-to-number (match-string 2 authority))))
      (when (and port (or (< port 1) (> port 65535)))
        (ngit--die-with 128 "fatal: invalid URL scheme name or missing '://' suffix")))
     (t (ngit--die-with 128 "fatal: invalid URL scheme name or missing '://' suffix")))
    (list scheme host (or port (cdr (assoc scheme '(("http" . 80) ("https" . 443)
                                                       ("ftp" . 21) ("git" . 9418)
                                                       ("ssh" . 22))))) path)))

(defun ngit-config-urlmatch--parts-match-p (candidate wanted)
  "Whether candidate URL PARTS matches the requested URL PARTS."
  (let ((path (nth 3 candidate)) (wanted-path (nth 3 wanted)))
    (and (equal (nth 0 candidate) (nth 0 wanted))
         (equal (nth 1 candidate) (nth 1 wanted))
         (equal (nth 2 candidate) (nth 2 wanted))
         (or (string= path "")
             (and (string-prefix-p path wanted-path)
                  (or (string-suffix-p "/" path)
                      (= (length path) (length wanted-path))
                      (= (aref wanted-path (length path)) ?/)))))))

(defun ngit-config-urlmatch--lookup (entries key url)
  "Find the most specific URL-scoped ENTRY in ENTRIES for KEY and URL."
  (let* ((split (ngit--cfg-split-key (ngit--config-normalize key)))
         (base (car split)) (name (downcase (cdr split)))
         (wanted (ngit-config-urlmatch--url-parts url))
         (best nil) (score -1))
    (dolist (entry entries)
      (let* ((entry-split (ngit--cfg-split-key (car entry)))
             (entry-base (car entry-split))
             (entry-name (downcase (cdr entry-split))))
        (when (and (equal entry-name name)
                   (or (equal entry-base base)
                       (string-prefix-p (concat base ".") entry-base)))
          (let ((candidate-score 0))
            (unless (equal entry-base base)
              (let* ((url-text (substring entry-base (1+ (length base))))
                     (candidate (condition-case nil
                                    (ngit-config-urlmatch--url-parts url-text)
                                  (ngit-fatal nil))))
                (when (and candidate
                           (ngit-config-urlmatch--parts-match-p candidate wanted))
                  (setq candidate-score (+ 1 (length (nth 3 candidate)))))))
            (when (and (or (equal entry-base base) (> candidate-score 0))
                       (>= candidate-score score))
              (setq best entry score candidate-score))))))
    (or best
        ;; Git also accepts a bare section name and returns its first
        ;; matching variable (for example, query "http" can select http.proxy).
        (when (not (string-match-p "\\." (ngit--config-normalize key)))
          (let ((prefix (concat (ngit--config-normalize key) ".")) match)
            (dolist (entry entries)
              (when (string-prefix-p prefix (car entry))
                (setq match entry)))
            match)))))

(provide 'ngit-config-urlmatch)

;;; ngit-config-urlmatch.el ends here
