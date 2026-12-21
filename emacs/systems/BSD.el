;; -*-no-byte-compile: t; -*-

;;
;; *BSD configuration file
;;

;; fix the delete key
(global-set-key (kbd "C-h") 'delete-backward-char)

;; Enable loopback so that pinentry will pop up in emacs
(setq
  epg-pinentry-mode 'loopback)

(setq
  grail-font-family '("Lyth Mono" "CamingoCode" "Victor Mono" "Hack" "Cousine" "DejaVu Sans Mono" "Spleen" "Courier New")
  grail-font-size 20)
