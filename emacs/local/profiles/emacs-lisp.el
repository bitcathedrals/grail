;; -*-no-byte-compile: t; -*-

(require 'custom-key)
(require 'borg-repl)
(require 'programming-generic)

(defconst elisp/mode-name "elisp-mode")

;;
;; global settings
;;

(setq lisp-indent-offset 4)

;;
;; search functions
;;

(defun emacs-lisp/buffer-functions ()
    "emacs-lisp/buffer-functions

   use occur to find all function definitions
  "
    (interactive)
    (occur "(defun"))

;;
;; dwim tab completion backend
;;

(defun emacs-lisp-helm-generator ()
    (lambda ()
        (let
            ((functions nil)
                (variables nil))

            (mapatoms
                (lambda (entry)
                    (if (functionp entry)
                        (setq functions (cons (symbol-name entry) functions))
                        (setq variables (cons (symbol-name entry) variables))) ))

            (list
                (dwim-complete-build-helm-from-generator "functions" functions)
                (dwim-complete-build-helm-from-generator "variables" variables)) )) )

(defun emacs-lisp/profile ()
    (programming-mode-generic 'elisp 'emacs-lisp/buffer-functions elisp/mode-name)

    (borg-repl/bind-repl
        'eshell
        'eval-last-sexp
        'eval-region
        'eval-buffer
        'eval-defun
        nil)

    (borg-repl/bind-macro-expand 'pp-macroexpand-last-sexp)

    (dwim-complete/setup-for-buffer elisp/mode-name (emacs-lisp-helm-generator))

    (turn-on-dwim-tab 'lisp-indent-line))

(add-hook 'emacs-lisp-mode-hook 'emacs-lisp/profile)

(provide 'profile/emacs-lisp)
