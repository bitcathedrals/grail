(require 'custom-key)
(require 'visual-regexp-steroids)

(custom-key-group "search" "s" t
  ("g" . grep)
  ("r" . rgrep)
  ("o" . occur)
  ("f" . vr/isearch-forward)
  ("b" . vr/isearch-backward)
  ("t" . vr/query-replace))

;; we only have python3 so make visual-regex-steroids use that instead
;; of python
(setq vr/command-python
      (format "python3 %s"
              (shell-quote-argument
               (expand-file-name
                "regexp.py"
                (file-name-directory (locate-library "visual-regexp-steroids"))))))

(provide 'profile/search)


