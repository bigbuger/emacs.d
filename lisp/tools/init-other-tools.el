;;; init-other-tools.el --- other tools

;;; Commentary:
;;

;;; Code:

;; 调用 rg 搜索, 我一般用 consult-rg，不过有时候它的 regex 会被各种转义, 所以留了这个
(require 'rg)
(rg-define-search my-rg-project
  :query ask
  :format regexp
  :files "everything"
  :confirm prefix
  :dir project)
(global-set-key (kbd "M-s r") #'rg-menu)
(add-hook 'rg-mode-hook #'hl-line-mode)


;; dash doc 查 dash 文档
(use-package consult-dash
  :demand t
  :bind (("M-s d" . consult-dash))
  :config
  ;; Use the symbol at point as initial search term
  (consult-customize consult-dash :initial (thing-at-point 'symbol))
  (setq dash-docs-docsets-path "~/.docset"
	dash-docs-enable-debugging nil
	dash-docs-browser-func #'browse-url)

  :init
  (setq-default consult-dash-docsets '("Redis" "MySql" "MongoDB" "SQLite")))

;; casual 菜单
(use-package casual
  :after calc
  :ensure t
  :bind (:map calc-mode-map ("C-o" . 'casual-calc-tmenu)))

(require 're-builder)
(setq reb-re-syntax 'string)
(use-package casual
  :ensure t
  :bind ( :map reb-mode-map        ("C-o" . 'casual-re-builder-tmenu)
	  :map reb-lisp-mode-map   ("C-o" . 'casual-re-builder-tmenu)
	  :map reb-subexp-mode-map ("C-o" . 'casual-re-builder-tmenu)))

(use-package casual
  :ensure t
  :bind (:map isearch-mode-map ("C-o" . 'casual-isearch-tmenu)))

(use-package isearch-mb
  :config
  (define-key isearch-mb-minibuffer-map (kbd "C-o") #'casual-isearch-tmenu))

;; EMT stands for Emacs MacOS Tokenizer.
;; This package use macOS’s built-in NLP tokenizer to tokenize and operate on CJK words in Emacs.
(use-package emt
  :load-path "~/.emacs.d/lisp/libs/emt"
  :hook (after-init . emt-mode))

(use-package format-all
  :demand t
  :bind (:map prog-mode-map
	      ("C-M-l" . my-format-region-or-buffer))
  :commands (format-all-mode format-all-region-or-buffer my-format-region-or-buffer)
  :config
  (add-hook 'prog-mode-hook #'format-all-ensure-formatter)
  (defun my-format-region-or-buffer (&optional prompt)
    "If PROMPT is non-nil, prompt interactively for formatter."
    (interactive (list (if current-prefix-arg 'always t)))
    (condition-case err
	(format-all-region-or-buffer prompt)
      (t
       (when format-all-debug
	 (message "; Falling back to indent-region."
		  (error-message-string err)))
       (if (use-region-p)
	   (indent-region (region-beginning) (region-end))
	 (indent-region (point-min) (point-max))))))
  )

(provide 'init-other-tools)

;;; init-other-tools.el ends here
