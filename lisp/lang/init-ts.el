;;; init-ts.el --- typescript  -*- lexical-binding: t; -*-



;;; Commentary:
;;

;;; Code:

;; fix see https://github.com/emacs-lsp/lsp-mode/issues/5099
(with-eval-after-load 'lsp-javascript
  (lsp-dependency 'typescript
                  '(:system "tsserver")
                  '(:npm :package "typescript@6"
			 :path "tsserver")))
(add-hook  'typescript-ts-mode-hook #'lsp-deferred)

(provide 'init-ts)

;;; init-ts.el ends here
