;;; init-shell.el ---
;;; Commentary:
;;

;;; Code:

(add-hook 'shell-mode-hook 'ansi-color-for-comint-mode-on t)


;; Ghostel is a terminal emulator for Emacs powered by libghostty-vt, the VT engine behind the Ghostty terminal.
(use-package ghostel
  :bind (("C-c t" . ghostel)
         :map ghostel-semi-char-mode-map
	 ("M-<left>"  . (lambda () (interactive) (ghostel-send-key "b" "meta")))
	 ("M-<right>" . (lambda () (interactive) (ghostel-send-key "f" "meta")))
	 ("M-<up>"    . (lambda () (interactive) (ghostel-send-key "p" "meta")))
	 ("M-<down>"  . (lambda () (interactive) (ghostel-send-key "n" "meta")))
         ("C-c l"     . consult-line)
         ("C-k"       . my/ghostel-send-C-k-and-kill)
	 ("M-0"       . delete-window)
	 ("M-1"       . delete-other-windows)
	 ("M-2"       . split-window-vertically)
	 ("M-3"       . split-window-horizontally)
	 :map ghostel-line-mode-map
	 ("<tab>"     . ghostel-line-mode-complete-or-yas-expand-next-field)
	 ("C-c ?"     . company-tldr))
  :config
  (setopt ghostel-glyph-scale-floor 1.0)
  (setopt ghostel-mouse-drag-input-mode nil)
  (setopt ghostel-term "xterm-256color") ;; terminfo not support Ghostel in default

  (defun my/ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (defun my-set-ghostel-mode-line ()
    (setq-local mode-line-misc-info
		'(:eval (when ghostel--mode-line-tag
			  (substitute-command-keys
			   "Use \\[ghostel-semi-char-mode] swith to Default mode")))))

  (add-hook 'ghostel-mode-hook #'my-set-ghostel-mode-line)

  (defun ghostel-line-mode-complete-or-yas-expand-next-field ()
    "Try to `yas-next-field' at current cursor position.
If failed try to complete with `ghostel-line-mode-complete-at-point'"
    (interactive)
    (if yas-minor-mode
	(ignore-errors
	  (let ((old-point (point))
		(old-tick (buffer-chars-modified-tick)))
            (ignore-errors (yas-next-field))
            (when (and (eq old-point (point))
                       (eq old-tick (buffer-chars-modified-tick)))
              (ghostel-line-mode-complete-at-point)))))
    (ghostel-line-mode-complete-at-point)))

(use-package vertico-posframe
  :after (vertico ghostel)
  :config
  (setf (alist-get 'ghostel-line-mode-complete-at-point vertico-multiform-commands)
        '(posframe
	  (vertico-posframe-poshandler . posframe-poshandler-point-bottom-left-corner)
	  (vertico-posframe-width . 120))))

(use-package consult-ghostel
  :hook (after-init . consult-ghostel-mode)
  :bind (:map ghostel-semi-char-mode-map
              ("M-r" . consult-ghostel-history)))

(use-package vertico-posframe
  :after (vertico consult-ghostel)
  :config
  (setf (alist-get 'consult-ghostel-history vertico-multiform-commands)
        '(posframe
	  (vertico-posframe-poshandler . posframe-poshandler-point-bottom-left-corner)
	  (vertico-posframe-width . 80))))

(defun ghostel-projectile (&optional arg)
  "Start a new Ghostel terminal in the current project's root.
The buffer name is prefixed with the project name.
If a buffer already exists for this project, switch to it.
Otherwise create a new Ghostel buffer.  ARG is passed through to
`ghostel' and accepts the same universal argument conventions.
Returns the buffer."
  (interactive "P")
  (let ((default-directory (projectile-acquire-root))
        (ghostel-buffer-name (projectile-generate-process-name "ghostel" arg)))
    (ghostel arg)))

(with-eval-after-load 'projectile
  (define-key projectile-command-map (kbd "t") 'ghostel-project))

;; pcmpl-args extends option and argument completion of shell commands read by Emacs.
;; It is intended to make shell completion in Emacs comparable to the rather excellent completion provided by both Bash and Zsh.
(use-package pcmpl-args
  :init
  (defalias 'pcomplete/rg 'pcmpl-args-pcomplete-on-help)
  (defalias 'pcomplete/jq 'pcmpl-args-pcomplete-on-help))

(defvar pcmpl-git-ref-list-cmd "git for-each-ref refs/ --format='%(refname)'"
  "The `git' command to run to get a list of refs.")

(defun pcmpl-git-get-refs (type)
  "Return a list of `git' refs filtered by TYPE."
  (with-temp-buffer
    (insert (shell-command-to-string pcmpl-git-ref-list-cmd))
    (goto-char (point-min))
    (let ((ref-list))
      (while (re-search-forward (concat "^refs/" type "/\\(.+\\)$") nil t)
        (add-to-list 'ref-list (propertize (match-string 1)
					   'pcomplete-annotation (propertize (concat "  " type) 'face font-lock-comment-face))))
      ref-list)))

(defun pcmpl-git-commands-with-annotation ()
  "Return a list of git commands."
  (mapcar (lambda (c)
	    (propertize (car c)
			'pcomplete-annotation (propertize (concat "  " (cadr c)) 'face font-lock-comment-face)))
	  pcmpl-args-git-commands))

(defun pcomplete/git ()
  "Completion for `git'."
  ;; Completion for the command argument.
  (pcomplete-here* (pcmpl-git-commands-with-annotation))
  ;; complete files/dirs forever if the command is `add' or `rm'
  (cond
   ((pcomplete-match (regexp-opt '("add" "rm")) 1)
    (while (pcomplete-here (pcomplete-entries))))
   ;; provide branch completion for the command `checkout'.
   ((pcomplete-match "checkout" 1)
    (pcomplete-here* (append (pcmpl-git-get-refs "heads")
			     (pcmpl-git-get-refs "tags")
			     (list "--ours" "--theirs" "--merge")))))
  (while (pcomplete-here (pcomplete-entries))))

(provide 'init-shell)

;;; init-shell.el ends here
