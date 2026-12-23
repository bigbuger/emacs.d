;;; init-calc.el --- emacs calc


;;; Commentary:
;;

;;; Code:

(global-set-key (kbd "C-c C-=") #'calc-embedded-update-formula)

(use-package vertico-calc
  :demand t
  :load-path "~/.emacs.d/lisp/libs/"
  :bind (("C-c q" . vertico-calc))
  :init
  (with-eval-after-load 'calc
    (setq calc-date-format '(YYYY "-" MM "-" DD (" " hh ":" mm ":" ss))))
  (defun +calc-complete (fun &rest args)
    (minibuffer-with-setup-hook
	(:append
	 (lambda ()
	   (use-local-map calc-completion-map)
	   (add-hook 'completion-at-point-functions
		     #'vertico-calc-completion-at-point nil t)))
      (apply fun args)))
  (advice-add 'quick-calc :around #'+calc-complete)

  (defun org-calc-complete-at-point ()
    (let* ((context (org-element-context))
	   (type (org-element-type context))
	   (field (save-excursion
		    (org-trim (or (org-table-get-field) ""))))
	   (src-type (car (org-babel-get-src-block-info t))))
      (when (or (org-at-TBLFM-p)
		(and (eq type 'table-cell)
		     (string-match "^:?=\\(.*[^=]\\)$" field))
		(and (eq type 'src-block)
		     (string= "calc" src-type)))
	(vertico-calc-completion-at-point))))
  (with-eval-after-load 'org
    (add-hook 'org-mode-hook (lambda ()
			       (add-hook
				'completion-at-point-functions #'org-calc-complete-at-point nil 'local))))

  (defun org-edit--capf-setup ()
    (when (string= "*Edit Formulas*" (buffer-name))
      (add-hook 'completion-at-point-functions
		#'vertico-calc-completion-at-point nil t)))
  ;; maybe `lisp-complete-symbol' is ok at formulas edit
  ;; (advice-add #'org-table-edit-formulas :after #'org-edit--capf-setup)
  )

(use-package literate-calc-mode
  :ensure t
  :demand t
  :bind
  (("C-* l" . literate-calc-minor-mode))

  :config
  (add-hook 'literate-calc-mode-hook
	    #'(lambda ()
		(add-hook 'completion-at-point-functions
			  #'vertico-calc-completion-at-point nil t)
		(setq-local company-backends
			    '((company-capf :with company-yasnippet :with company-dabbrev :with company-files))))))

(provide 'init-calc)

;;; init-calc.el ends here
