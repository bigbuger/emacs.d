;;; init-conf.el --- conf files


;;; Commentary:
;; 

;;; Code:

(add-to-list 'auto-mode-alist '("\\.env.*$" . conf-mode))

;; cargo install taplo-cli --features lsp
;; (use-package lsp-mode
;;   :hook
;;   (conf-toml-mode . lsp-deferred))

(use-package topsy
  :hook
  (conf-toml-mode . topsy-mode))

(provide 'init-conf)

;;; init-conf.el ends here
