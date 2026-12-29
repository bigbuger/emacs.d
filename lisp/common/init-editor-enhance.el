;;; init-editor-enhance.el --- 编辑增强工具

;;; Commentary:
;;

;;; Code:

(add-hook 'tabulated-list-mode-hook 'hl-line-mode)

;; 允许对选中区域进行大小写转换
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)

;; 复制后直接到新行
(setq duplicate-line-final-position -1)
(setq duplicate-region-final-position -1)
(global-set-key (kbd "s-d") #'duplicate-dwim) ;; 原来是 'isearch-repeat-backward， 直接用 C-s 就是了
(global-set-key (kbd "M-S-d") #'duplicate-dwim)

;; crux
(require 'crux)
;; (global-set-key [remap move-beginning-of-line] #'crux-move-beginning-of-line) ;; just use M-m `back-to-indentation'
(global-set-key (kbd "C-<backspace>") #'crux-kill-line-backwards)
;; end crux

(defun insert-current-file-name-at-point (&optional full-path)
  "Insert the current filename at point.
With prefix argument, use full path."
  (interactive "P")
  (let* ((buffer
	  (if (minibufferp)
	      (window-buffer
	       (minibuffer-selected-window))
	    (current-buffer)))
	 (filename (buffer-file-name buffer)))
    (if filename
	(insert (if full-path filename (file-name-nondirectory filename)))
      (error (format "Buffer %s is not visiting a file" (buffer-name buffer))))))

(global-set-key (kbd "M-o") #'insert-current-file-name-at-point)

(add-to-list 'load-path "~/.emacs.d/lisp/libs")
(require 'point-undo)
(global-set-key (kbd "s-[") #'point-undo)
(global-set-key (kbd "s-]") #'point-redo)

(use-package vundo
  :ensure t
  :bind
  (("C-x u" . vundo))
  :custom
  (vundo-glyph-alist vundo-unicode-symbols))


;; smartparens
(require 'smartparens-config)
(add-hook 'prog-mode-hook #'smartparens-mode)
(setq sp-autoinsert-pair t) ;; 自动输入匹配的括号对，有时候行为不对，例如做键盘宏的时候
(sp-pair "\"" nil :unless '(sp-point-before-word-p sp-point-after-word-p)) ;; 单词前的字符不要做自动插入引号
(sp-local-pair 'emacs-lisp-mode "'" nil :actions '(wrap))

(define-key smartparens-mode-map (kbd "C-}") 'sp-slurp-hybrid-sexp) ;; 吃掉下一个 sexp
(define-key emacs-lisp-mode-map  (kbd "C-}") 'sp-forward-slurp-sexp) ;; 吃掉一个 sexp
(define-key smartparens-mode-map (kbd "C-{") 'sp-forward-barf-sexp)
(define-key smartparens-mode-map (kbd "C-c <backspace>") 'sp-raise-sexp) ;; 去掉最高层 sexp
(define-key emacs-lisp-mode-map (kbd "C-M-a") 'sp-beginning-of-sexp)
(define-key emacs-lisp-mode-map (kbd "C-M-e") 'sp-end-of-sexp)
(define-key lisp-interaction-mode-map (kbd "C-M-a") 'sp-beginning-of-sexp)
(define-key lisp-interaction-mode-map (kbd "C-M-e") 'sp-end-of-sexp)
(define-key smartparens-mode-map (kbd "C-M-d") 'sp-clone-sexp)
(define-key smartparens-mode-map (kbd "C-M-u") 'sp-backward-up-sexp)

(setopt delete-pair-blink-delay 0.1)
(global-set-key (kbd "C-M-z") 'delete-pair)
(define-key smartparens-mode-map (kbd "C-M-z") 'sp-unwrap-sexp)

;; sexp 新开一行
(defun sp-up-sexp-and-new-line (&optional arg)
  "Jump to end of the sexp the point is in and insert newline.
ARG is pass to `sp-end-of-sexp'"
  (interactive)
  (progn
    (sp-up-sexp)
    (newline-and-indent)))
(define-key emacs-lisp-mode-map (kbd "M-<return>") 'sp-up-sexp-and-new-line)

(require 'cl-lib)
(defmacro def-pairs (pairs)
  `(progn
     ,@(cl-loop for (key . val) in pairs
		collect
		`(defun ,(read (concat
				"wrap-with-"
				(prin1-to-string key)
				"s"))
		     (&optional arg)
		   (interactive "p")
		   (sp-wrap-with-pair ,val)))))

(def-pairs ((paren . "(")
	    (bracket . "[")
	    (brace . "{")
	    (single-quote . "'")
	    (double-quote . "\"")
	    (back-quote . "`")))
(global-set-key (kbd "C-c (") 'wrap-with-parens)
(global-set-key (kbd "C-c [") 'wrap-with-brackets)
(global-set-key (kbd "C-c {") 'wrap-with-braces)
;; (global-set-key (kbd "C-c '") 'wrap-with-single-quotes)
(global-set-key (kbd "C-c \"") 'wrap-with-double-quotes)
(global-set-key (kbd "C-c `") 'wrap-with-back-quotes)

;; end smartparens


(use-package drag-stuff
  :demand t
  :bind
  (("s-<up>" . drag-stuff-up)
   ("s-<down>" . drag-stuff-down))
  :init
  (drag-stuff-global-mode 1)

  (defun indent-region-advice (&rest ignored)
    (let ((deactivate deactivate-mark))
      (if (region-active-p)
          (indent-region (region-beginning) (region-end))
	(indent-region (line-beginning-position) (line-end-position)))
      (setq deactivate-mark deactivate)))

  (advice-add 'drag-stuff-up :after 'indent-region-advice)
  (advice-add 'drag-stuff-down :after 'indent-region-advice))

;; 二次选择，用了会导致一直高亮不知道怎么去掉
(global-unset-key (kbd "<M-drag-mouse-1>"))   ; was mouse-set-secondary
(global-unset-key (kbd "<M-down-mouse-1>"))   ; was mouse-drag-secondary
(global-unset-key (kbd "<M-mouse-1>"))	  ; was mouse-start-secondary
(global-unset-key (kbd "<M-mouse-2>"))	  ; was mouse-yank-secondary
(global-unset-key (kbd "<M-mouse-3>"))	  ; was mouse-secondary-save-then-kill

;; Multiple cursors
(use-package multiple-cursors
  :demand t
  :init
  ;; multiple-cursor 不支持 isearch, 坑, phi-search 支持，但是它又没有历史记录, multiple-cursor 自动映射了按键
  (use-package phi-search :demand t)

  :commands (mc/mark-all-words-in-region mc/mark-all-symbols-in-region)
  :config
  (unbind-key (kbd "<return>") mc/keymap)

  (add-to-list 'mc--default-cmds-to-run-once    'undo-only)
  (add-to-list 'mc--default-cmds-to-run-once    'mc/vertical-align)
  (add-to-list 'mc--default-cmds-to-run-once    'mc/vertical-align-with-space)
  (add-to-list 'mc--default-cmds-to-run-for-all 'phi-search)

  (setq mc/insert-numbers-default 1)

  (setq mc/match-cursor-style t)
  (set-face-attribute 'mc/cursor-bar-face nil
		      :height 0.1 :background "red" :foreground "red")

  (defmacro mc/def-mark-thing-in-region (thing-name regex)
    (let ((func (intern (format "mc/mark-all-%ss-in-region" thing-name))))
      `(progn
	 (defun ,func (beg end)
	   ,(format "Find and mark all the %ss in the region ." thing-name)
	   (interactive "r")
	   (let ((search ,regex)
		 (case-fold-search nil))
	     (if (string= search "")
		 (message "Mark aborted")
	       (progn
		 (mc/remove-fake-cursors)
		 (goto-char beg)
		 (let ((lastmatch))
		   (while (and (< (point) end) ; can happen because of (forward-char)
			       (search-forward-regexp search end t))
		     (push-mark (match-beginning 0))
		     (mc/create-fake-cursor-at-point)
		     (setq lastmatch (point))
		     (when (= (point) (match-beginning 0))
		       (forward-char)))
		   (unless lastmatch
		     (error "Search failed for %S" search)))
		 (goto-char (match-end 0))
		 (if (< (mc/num-cursors) 3)
		     (mc/disable-multiple-cursors-mode)
		   (mc/pop-state-from-overlay (mc/furthest-cursor-before-point))
		   (multiple-cursors-mode 1))))))

	 (add-to-list 'mc--default-cmds-to-run-once ',func))))

  (mc/def-mark-thing-in-region "word" (rx-to-string '(: bow)))
  (mc/def-mark-thing-in-region "symbol" (rx-to-string '(: symbol-start)))

  :bind (("C->"           . mc/mark-next-like-this)
         ("C-<"           . mc/mark-previous-like-this)
         ("C-c C->"       . mc/mark-all-like-this)
         ("C-;"           . mc/mark-all-dwim)
         ("C-M->"         . mc/skip-to-next-like-this)
         ("C-M-<"         . mc/skip-to-previous-like-this)
         ("M-S-<mouse-1>" . mc/add-cursor-on-click)

	 :prefix-map mc/mark-map
	 :prefix "C-x m"
	 ("l" . mc/edit-lines)
	 ("w" . mc/mark-all-words-in-region)
	 ("s" . mc/mark-all-symbols-in-region)

	 :map mc/keymap
	 ("C-M-1" . mc/insert-numbers)
	 ("C-|"   . mc/vertical-align-with-space)))

(setq cua-enable-cua-keys nil)
(setq cua-auto-tabify-rectangles nil)
(global-set-key [remap rectangle-mark-mode] #'cua-rectangle-mark-mode)

;; dmacro 动态生成键盘宏
;; 重复一套操作两次后直接用 `dmacro-exec' 后就直接调用
;; 例如输入 hello he 之后调用 `dmacro-exec' 会变成 hello hello
(use-package dmacro
  :ensure t
  :bind* ("M-e" . dmacro-exec))

;; Increase selected region by semantic units
;; copy from centaur emacs
(use-package expand-region
  :functions treesit-buffer-root-node
  :bind ("C-=" . er/expand-region)
  
  :config
  (defun treesit-mark-bigger-node ()
    "Use tree-sitter to mark regions."
    (let* ((root (treesit-buffer-root-node))
           (node (treesit-node-descendant-for-range root (region-beginning) (region-end)))
           (node-start (treesit-node-start node))
           (node-end (treesit-node-end node)))
      ;; Node fits the region exactly. Try its parent node instead.
      (when (and (= (region-beginning) node-start) (= (region-end) node-end))
        (when-let* ((node (treesit-node-parent node)))
          (setq node-start (treesit-node-start node)
                node-end (treesit-node-end node))))
      (set-mark node-end)
      (goto-char node-start)))

  (add-to-list 'er/try-expand-list 'treesit-mark-bigger-node)

  (defun er/mark-same-face ()
    "Mark the contiguous text that has the same face as point."
    (interactive)
    (when-let ()
      (let* ((pos (point))
	     (beg (or (previous-single-property-change
		       (min (1+ pos) (point-max))
		       'face)
		      (point-min)))
	     (end (or (next-single-property-change
		       pos 'face)
		      (point-max))))
	(goto-char beg)
	(set-mark end))))

  (add-to-list 'er/try-expand-list 'er/mark-same-face))

;; string-inflection 驼峰/下划线/横线风格自由切换
(require 'string-inflection)
(global-set-key (kbd "M-c") 'string-inflection-lower-camelcase) ;; orig capitalize-word
(global-set-key (kbd "M-C") 'string-inflection-camelcase) ;; orig capitalize-word
(global-set-key (kbd "M-u") 'string-inflection-underscore) ;; orig upcase-word
(global-set-key (kbd "M-U") 'string-inflection-upcase) ;; orig upcase-word

(require 'transient)
(transient-define-prefix string-inflection-transient ()
  "String inflection."
  ["string inflection:"
   ("c" "lower camelcase fooVar"  string-inflection-lower-camelcase)
   ("C" "camelcase       FooBar"  string-inflection-camelcase)
   ("u" "underscore      foo_bar" string-inflection-underscore)
   ("U" "upcase          FOO_BAR" string-inflection-upcase)
   ("k" "kebab           foo-bar" string-inflection-kebab-case)
   ])
(global-set-key (kbd "C-c u") 'string-inflection-transient)
;; end string-inflection

(use-package symbol-overlay
  :hook
  (emacs-lisp-mode . symbol-overlay-mode)
  (lisp-mode . symbol-overlay-mode)
  (scheme-mode . symbol-overlay-mode))

;; 跨 windows 高亮当前选择
(use-package selection-highlight-mode
  :vc (:url "https://github.com/balloneij/selection-highlight-mode" :rev :newest)
  :commands (selection-highlight-mode))

;; transpose-xxx 加上高亮
(use-package transpose-mark
  :ensure t)

(use-package embark
  :after (transpose-mark)

  :bind (("C-x M-t" . transpose-mark-region)
	 :map embark-region-map
	 ("t" . transpose-mark-region)
	 ("T" . transpose-mark-region-abort)))

;; HighlightLibrary https://www.emacswiki.org/emacs/HighlightLibrary, 默认前缀是 C-x X , 不过被 edebug 占用了
(use-package highlight
  :ensure t
  :bind-keymap ("C-c h" . hlt-map))

;; 自动保存
(setq auto-save-visited-interval 1)
(auto-save-visited-mode t)
(setq auto-save-visited-predicate
      (lambda ()
	(and
	 (file-writable-p (buffer-file-name)) ;; 不可写文件不自动保存
	 ;; Yassnippet is not active?
         (or (not (boundp 'yas--active-snippets))
             (not yas--active-snippets))
         ;; Company is not active?
         (or (not (boundp 'company-candidates))
             (not company-candidates))
         ;; Corfu is not active?
         (or (not (boundp 'corfu--total))
             (zerop corfu--total))
         ;; Org-capture is not active?
         (not (eq (buffer-base-buffer (get-buffer (concat "CAPTURE-" (buffer-name))))
                  (current-buffer)))
	 (string-prefix-p (concat (file-truename "~") "/") (file-truename (buffer-file-name)))  ;; 家目录以外的不要自动保存
	 (not (and
	       (string-suffix-p ".gpg" (buffer-file-name))
	       (not epa-file-encrypt-to))) ;; 不知道密钥时，总是问加密密钥，老烦了)
	 (not
	  (string-prefix-p (file-truename "~/Library/") (file-truename (buffer-file-name)))) ;; Library 不要自动 保存
	 (not
	  (and (string-prefix-p (concat (file-truename "~") "/.") (file-truename (buffer-file-name)))
	       (not (string-prefix-p (file-truename "~/.emacs.d") (file-truename (buffer-file-name)))))) ;; 其它配置文件不要自动保存
	 (not
	  (tramp-tramp-file-p (buffer-file-name))) ;; tramp 模式不自动保存
	 (not
	  (file-remote-p (buffer-file-name)))
	 (not
	  (string-prefix-p "*" (buffer-file-name)))
	 (not
	  (string-prefix-p "#" (buffer-file-name))))))

(require 'dash)
(defvar auto-read-only-patterns `(,(concat (file-truename "~")  "/Library"))
  "File paths matching any pattern in list will be started in `read-only-mode'.")

(defun should-be-read-only-p (file)
  "Return t if FILE should be read-only."
  (-any? 'identity (mapcar (lambda (x) (string-match-p x file)) auto-read-only-patterns)))

(defun auto-read-only-maybe ()
  "Auto make buffer read only."
  (if (should-be-read-only-p (file-truename buffer-file-name)) (read-only-mode t)))

(add-hook 'find-file-hook 'auto-read-only-maybe)

;; end auto-save

;; visual-replace 替换可视化，替换时在原文本中预览替换后的结果
(use-package visual-replace
  :defer t
  :bind (("C-c r" . visual-replace-regexp)
	 ("C-c R" . visual-replace-thing-at-point)
         :map isearch-mode-map
         ("C-c r" . visual-replace-from-isearch)
	 :map visual-replace-mode-map
	 ("C-n" . visual-replace-next-match)
	 ("C-p" . visual-replace-prev-match)
	 ("M-<RET>" . visual-replace-apply-one))
  ;; :hook ((visual-replace-minibuffer-mode . visual-replace-toggle-query)) ;; FIXME using visual-replace-apply-one also query, I don't know why
  :config
  (setq visual-replace-default-to-full-scope t)
  (define-key visual-replace-mode-map (kbd "C-o")
	      visual-replace-secondary-mode-map)
  (define-key visual-replace-transient-map (kbd "C-n") #'visual-replace-next-match)
  (define-key visual-replace-transient-map (kbd "C-p") #'visual-replace-prev-match)

  (setq visual-replace-display-total t)
  (setq visual-replace-min-length 1))

(defun query-replace-read-to-with-completion (orign &rest args)
  (minibuffer-with-setup-hook
      (:append
       (lambda ()
	 ;; Emacs 31: prompt 以 "Query replace regexp" 开头会误触发
	 ;; minibuffer-regexp-mode，把 TO 里的 ( 标成 symbol syntax， elisp complete 没法知道当前是要补全函数
	 ;; see `minibuffer-regexp-prompts'
	 (when (fboundp 'minibuffer--regexp-exit)
	   (minibuffer--regexp-exit))
	 (when (fboundp 'company-capf)
	   (setq-local company-backends '(company-capf)
		       company-idle-delay nil)
	   (local-set-key (kbd "C-<tab>") #'company-capf))
	 (add-hook 'completion-at-point-functions
		   #'elisp-completion-at-point nil t)))
    (apply orign args)))
(advice-add 'query-replace-read-to :around #'query-replace-read-to-with-completion)

(add-hook 'visual-replace-minibuffer-mode-hook
          (lambda ()
	    (when (fboundp 'company-capf)
	      (setq-local company-backends '(company-capf)
			  company-idle-delay nil)
	      (local-set-key (kbd "C-<tab>") #'company-capf))
            (add-hook 'completion-at-point-functions
		      #'elisp-completion-at-point nil t)))
;; end visual-replace

;; 正则搜索按键和非正则换过来
(global-set-key (kbd "C-s") #'isearch-forward-regexp)
(global-set-key (kbd "C-r") #'isearch-backward-regexp)
(global-set-key (kbd "C-M-s") #'isearch-forward)
(global-set-key (kbd "C-M-r") #'isearch-backward)

;; isearch-mb 有更好的搜索体验, 可以直接按箭头移到，也不用搞 isearch 复杂的编辑按钮
(use-package isearch-mb
  :config
  (add-to-list 'isearch-mb--with-buffer #'isearch-yank-word)
  (add-to-list 'isearch-mb--after-exit #'isearch-occur)
  (add-to-list 'isearch-mb--after-exit #'visual-replace-from-isearch)
  (define-key isearch-mb-minibuffer-map (kbd "C-w") #'isearch-yank-word)
  (define-key isearch-mb-minibuffer-map (kbd "C-c r") #'visual-replace-from-isearch)
  (define-key isearch-mb-minibuffer-map (kbd "C-c C-o") #'isearch-occur)

  :init
  (isearch-mb-mode))

(add-hook 'occur-mode-hook #'hl-line-mode)

;; about indent
;; Highlight indentions
(use-package indent-bars
  :config

  (setopt
   indent-bars-defer-setup t
   indent-bars-color '(font-lock-comment-face :face-bg nil :blend 0.2)
   indent-bars-pattern "."
   indent-bars-width-frac 0.1
   indent-bars-pad-frac 0.1
   indent-bars-zigzag nil
   indent-bars-color-by-depth nil
   indent-bars-highlight-current-depth nil
   indent-bars-no-descend-string t
   indent-bars-no-descend-lists 'skip
   indent-bars-display-on-blank-lines 'least)

  :hook (prog-mode conf-mode yaml-mode yaml-ts-mode))
;; end indent

;; hideshow
(use-package hideshow
  :if (>= emacs-major-version 31)
  :config
  (setq hs-indicator-type nil) ;; Emacs 31 show at eol
  (setq hs-show-indicators t
	hs-display-lines-hidden t)
  (unbind-key "<left-fringe> <mouse-1>" hs-minor-mode-map) ;; #'hs-indicator-mouse-toggle-hiding，留给 debug 打断点用
  (unbind-key "<left-margin> <mouse-1>" hs-indicators-map)

  :bind
  (:map hs-minor-mode-map
	("S-<tab>" . hs-toggle-hiding))
  :hook
  (prog-mode . hs-minor-mode))
;; end hideshow

;; grep 分组
(setq grep-use-headings t)
(with-eval-after-load 'grep
  (add-hook 'grep-mode-hook #'hl-line-mode))

(use-package wgrep
  :bind (:map grep-mode-map
	      ("e" . wgrep-change-to-wgrep-mode)))

(use-package avy
  :config
  (setq avy-all-windows 'all-frames)
  (setq avy-style 'pre)

  :bind
  (("C-c j"	.	avy-goto-word-1)
   ("C-c y"	.	avy-copy-line)
   ("C-c M-j"	.	avy-goto-word-1)
   ("M-g w"	.	avy-goto-word-or-subword-1)
   ("M-g M-w"	.	avy-goto-word-or-subword-1)
   ("M-g l"	.	avy-goto-line)
   ("M-g M-l"	.	avy-goto-line)))

(use-package ace-pinyin
  :config
  (ace-pinyin-global-mode))

;; Kill text between the point and the character CHAR
(use-package avy-zap
  :bind (("M-z" . avy-zap-to-char-dwim) ;; ori zap-to-char
         ("M-Z" . avy-zap-up-to-char-dwim)))


(provide 'init-editor-enhance)

;;; init-editor-enhance.el ends here
