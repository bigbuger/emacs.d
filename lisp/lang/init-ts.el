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

(with-eval-after-load 'markdown-mode
  (add-to-list 'markdown-code-lang-modes '("typescript" . typescript-ts-mode-maybe))
  (add-to-list 'markdown-code-lang-modes '("ts" . typescript-ts-mode-maybe))
  (add-to-list 'markdown-code-lang-modes '("tsx" . tsx-ts-mode-maybe)))

(provide 'init-ts)

;;; init-ts.el ends here
