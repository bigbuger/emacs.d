;;; init-apl.el --- apl language setting  -*- lexical-binding: t; -*-



;;; Commentary:
;;

;;; Code:

(use-package gnu-apl-mode
  :config
  (setq gnu-apl-executable (if (executable-find "apl") "apl" "gnu-apl"))
  (setq gnu-apl-program-extra-args '("--noSV"))
  (setopt gnu-apl-mode-map-prefix "M-s-")
  
  (defun gnu-apl-completion-at-point ()
    "Completion-at-point for apl symbols names.
When point follows `NAME prefix, offer completions from
`apl' (defined in gnu-apl-symbols.el).  Selecting a
candidate replaces the entire `NAME sequence with the symbol."
    (require 'gnu-apl-symbols nil t)
    (when (and (boundp 'gnu-apl--symbols)
               (save-excursion
		 (re-search-backward "`[a-z/\\*!<=-][a-z>=-]*"
                                     (line-beginning-position) t)))
      (let* ((end (point))
             (start (1+ (match-beginning 0))) ; position after the backslash
             (table (append gnu-apl--symbols '(("*" "×")
					       ("-" "¯")
					       ("/" "÷")
					       ("<-" "←")
					       ("->" "→")
					       ("!=" "≠")
					       ("==" "≡")
					       ("!==" "≢")))))
	(list start end
              (mapcar #'car table)
              :annotation-function
              (lambda (name)
		(when-let ((glyph (cadr (assoc name table))))
                  (concat "  " glyph)))
              :exit-function
              (lambda (name status)
		(when (memq status '(finished exact sole))
                  (when-let ((glyph (cadr (assoc name table))))
                    ;; At this point the completed name has been inserted.
                    ;; Delete ` + name and insert the glyph.
                    (delete-region (- (point) (length name) 1) (point))
                    (insert glyph))))
              :exclusive 'no))))


  (defun gnu-apl-hook-function ()
    (when (functionp 'smartparens-mode)
      (smartparens-mode -1))
    (setq-local completion-at-point-functions '(gnu-apl-completion-at-point))
    (setq-local company-backends '((company-capf :with company-yasnippet)
				   company-yasnippet)))

  (add-hook 'gnu-apl-mode-hook #'gnu-apl-hook-function)
  (add-hook 'gnu-apl-interactive-mode-hook #'gnu-apl-hook-function))

(provide 'init-apl)

;;; init-apl.el ends here
