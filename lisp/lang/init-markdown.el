;;; init-markdown.el --- markdown editor

;;; Commentary:
;;

(use-package markdown-mode
  :config
  (setq markdown-fontify-code-blocks-natively t)
  (setq markdown-enable-math t)
  (add-hook 'markdown-mode-hook
	    (lambda ()
	      (toggle-truncate-lines -1))))

(use-package md-mermaid
  :vc (:url "https://github.com/ahmetus/md-mermaid" :rev :newest)
  :commands (md-mermaid-render-current md-mermaid-transient)
  ;; :hook (markdown-mode . md-mermaid-live-mode)
  )

(use-package md-mode
  :disabled
  :vc (:url "https://github.com/yibie/md-mode" :rev :newest)
  :config
  (setopt md-mode-heading-scaling-values
          '(1.6 1.4 1.2 1.0 1.0 1.0))
  (setopt md-render-image-max-width 0.8))


(modify-coding-system-alist 'file "\\.md\\'" 'utf-8)

;; npm install -g git+https://gitlab.com/matsievskiysv/math-preview
(use-package math-preview
  :config
  (setq math-preview-scale 1.3)

  :bind
  (:map markdown-mode-map
	("C-c C-p" . math-preview-at-point)))


(use-package company-math
  :init
  (add-hook 'markdown-mode-hook
            (lambda ()
	      (setq-local company-math-allow-latex-symbols-in-faces t)
	      (setq-local company-math-allow-unicode-symbols-in-faces t)
	      (setq-local company-backends
			  (cl-adjoin '(company-math-symbols-latex :with company-yasnippet) company-backends :test #'equal)))))

(use-package pele
  :after markdown-mode
  :vc (:url "https://github.com/LuciusChen/pele.el.git" :rev "8b37ebc41b4b5cd10c3fb645bd8e5d07d1f90fc8")
  :hook ((markdown-mode . pele-markdown-mode)
	 (markdown-mode . pele-replace-auto-reveal-mode))

  :config
  ;; 把「图片挂在代码块下面」改成原地替换：
  ;; 块被图片覆盖；光标进代码块时自动展开源码
  ;; by deepSeek
  (defcustom pele-replace-auto-reveal t
    "Default for whether point entering a code block reveals its source.
Buffer-local; toggle it per buffer with `pele-replace-auto-reveal-mode'.
When nil, previews stay in place while point moves, and a block shows its
source only while you are editing it."
    :type 'boolean
    :group 'pele)
  ;; `define-minor-mode' with `:variable' neither defines nor localizes the
  ;; variable, so do both here to get one buffer-local state per buffer.
  (make-variable-buffer-local 'pele-replace-auto-reveal)

  (define-minor-mode pele-replace-auto-reveal-mode
    "Reveal Mermaid source when point enters a code block with a preview.
Buffer-local; new buffers start from `pele-replace-auto-reveal'.  When
disabled, previews stay in place while point moves, and a block shows its
source only while you are editing it."
    :lighter ""
    :variable pele-replace-auto-reveal
    (when (pele-replace--active-p) (pele-replace--track)))

  (defvar-local pele-replace--edited nil
    "Non-nil when blocks changed since they were last rendered.")

  (defun pele-replace--active-p ()
    "Return non-nil when the current buffer previews Markdown blocks."
    (and (bound-and-true-p pele--inline-blocks-function)
         (eq pele--inline-blocks-function #'pele-markdown--blocks)))

  (defun pele-replace--span (overlay)
    "Return the region of OVERLAY's code block as (BEGIN . END).
pele parks its preview overlay zero-width at the end of the block, so the
block starts at the `pele-begin' marker and ends at the overlay start."
    (let ((marker (overlay-get overlay 'pele-begin))
          (end (overlay-start overlay)))
      (when (and (overlay-buffer overlay) (markerp marker) end)
        (let ((begin (marker-position marker)))
          (when (< begin end) (cons begin end))))))

  (defun pele-replace--covering-p (span &optional at-end)
    "Return non-nil when point is in SPAN, or at its end if AT-END."
    (and span
         (<= (car span) (point))
         (if at-end (<= (point) (cdr span)) (< (point) (cdr span)))))

  (defun pele-replace--overlay-at-point ()
    "Return the preview overlay whose block contains point."
    (seq-find (lambda (overlay)
                (pele-replace--covering-p (pele-replace--span overlay) t))
              pele--inline-overlays))

  (defun pele-replace--display (overlay &optional width height)
    "Show OVERLAY's image over its block, or under it while its source shows.
Fitting WIDTH and HEIGHT defaults to the available window size."
    (when-let* ((result (overlay-get overlay 'pele-result))
                (span (pele-replace--span overlay))
                (buffer (overlay-buffer overlay))
                (shield (or (overlay-get overlay 'pele-shield)
                            (let ((new (make-overlay (car span) (cdr span)
                                                     buffer nil t)))
                              (overlay-put overlay 'pele-shield new)
                              new)))
                (size (cons (or width (pele--window-width))
                            (or height (pele--window-height))))
                (image (if (equal size (overlay-get overlay 'pele-size))
                           (overlay-get overlay 'pele-image)
                         (pele--image result (car size) (cdr size)))))
      (unless (equal size (overlay-get overlay 'pele-size))
        (overlay-put overlay 'pele-image image)
        (overlay-put overlay 'pele-size size))
      (let ((reveal (and (pele-replace--covering-p span)
                         (or pele-replace-auto-reveal pele-replace--edited))))
        (move-overlay shield (car span) (cdr span) buffer)
        (unless (eq reveal (null (overlay-get shield 'display)))
          (overlay-put shield 'display (unless reveal image)))
        ;; Source visible: keep the image below the block so the diagram can
        ;; be edited while its rendering stays in sight.  `equal' ignores
        ;; text properties, so compare the image itself, not the string.
        (let ((below (and reveal
                          (propertize (concat "\n"
                                              (propertize " " 'display image)
                                              "\n")
                                      'line-prefix "" 'wrap-prefix ""))))
          (unless (eq (and reveal image) (overlay-get overlay 'pele-below))
            (overlay-put overlay 'after-string below)
            (overlay-put overlay 'pele-below (and reveal image)))))))

  (defun pele-replace--track (&rest _)
    "Resync in-place previews after point moved or blocks changed."
    (when (pele-replace--active-p)
      ;; Once point leaves the block being edited, its preview comes back.
      (unless (pele-replace--overlay-at-point)
        (setq pele-replace--edited nil))
      (dolist (overlay pele--inline-overlays)
        (pele-replace--display overlay))))

  (defun pele-replace--note-change (&rest _)
    "Mark previews stale so editing a block reveals its source."
    (when (pele-replace--active-p) (setq pele-replace--edited t)))

  (defun pele-replace--clear (&rest _)
    "Forget the editing state of this buffer's previews."
    (setq pele-replace--edited nil))

  (defun pele-replace--drop-shield (overlay &rest _)
    "Delete OVERLAY's display overlay when pele drops the preview."
    (when-let* ((shield (overlay-get overlay 'pele-shield)))
      (delete-overlay shield)))

  (defun pele-replace--skip-focus (original &rest args)
    "Keep the below-block focus machinery out of in-place previews."
    (unless (pele-replace--active-p) (apply original args)))

  (advice-add 'pele--inline-display :override #'pele-replace--display)
  (advice-add 'pele--inline-after-command :after #'pele-replace--track)
  (advice-add 'pele--inline-disable :after #'pele-replace--clear)
  (advice-add 'pele--inline-focus :around #'pele-replace--skip-focus)
  (advice-add 'pele--inline-delete :before #'pele-replace--drop-shield)
  (advice-add 'pele--inline-schedule :before #'pele-replace--note-change))

(use-package mermaid-mode)

(provide 'init-markdown)

;;; init-markdown.el ends here
