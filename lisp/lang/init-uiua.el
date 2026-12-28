;;; init-uiua.el --- uiua lang https://www.uiua.org/



;;; Commentary:
;;

;;; Code:

(use-package uiua-ts-mode
  :mode "\\.ua\\'"
  :ensure t
  :config
  (with-eval-after-load 'lsp-mode
    (add-to-list 'lsp-language-id-configuration '(uiua-mode    . "uiua"))
    (add-to-list 'lsp-language-id-configuration '(uiua-ts-mode . "uiua"))
    (lsp-register-client
     (make-lsp-client
      :new-connection (lsp-stdio-connection '("uiua" "lsp"))
      :activation-fn  (lsp-activate-on "uiua")
      :server-id      'uiua-lsp
      :major-modes    '(uiua-mode uiua-ts-mode))))
  (add-hook 'uiua-base-mode-hook #'lsp-deferred)


  (defun uiua-run-buffer ()
    "Save the current buffer and run it with `uiua run'.
Output appears in a `uiua-run-mode' buffer with ANSI colors rendered.
Signals a `user-error' if the buffer is not visiting a file."
    (interactive)
    (unless (buffer-file-name)
      (user-error "Buffer is not visiting a file; save it first"))
    (save-buffer)
    (compilation-start (format "%s run --no-color %s"
                               uiua-command
                               (shell-quote-argument (buffer-file-name)))
                       'uiua-run-mode)))

(use-package format-all
  :config
  (define-format-all-formatter uiua
    (:executable "uiua")
    (:install)
    (:languages "Uiua")
    (:features)
    (:format (format-all--buffer-easy executable "fmt" "--io")))

  (add-to-list 'language-id--definitions
	       '("Uiua" uiua-mode uiua-ts-mode))
  
  :hook
  (uiua-base-mode . (lambda ()
		      (setq-local format-all-formatters
				  '(("Uiua" uiua))))))

(use-package pcmpl-args
  :init
  (defalias 'pcomplete/uiua 'pcmpl-args-pcomplete-on-help))

(provide 'init-uiua)

;;; init-uiua.el ends here
