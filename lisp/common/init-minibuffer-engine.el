;;; init-1-minibuffer-engine.el --- minibuffer engine config -*- lexical-binding: t; -*-
;;;

;;; Commentary:
;;

;;; Code:

(setq enable-recursive-minibuffers t)
;; 显示递归 minibuffer 的深度，以防自己忘了，按多几次 <ESC> <ESC> <ESC>
(minibuffer-depth-indicate-mode)

(defvar my/mb-command nil)
(add-hook 'minibuffer-setup-hook
          (lambda ()
	    (setq my/mb-command (or current-minibuffer-command this-command)))
	  -99)

;; modeline line 显示递归编辑状态， 默认的 mode-line 会用方括号展示层级，比较隐患，用这个展示 @ 表示一层, doom-modeline 不展示这玩意了
(use-package recursion-indicator
  :demand t
  :config
  (setq recursion-indicator-symbols
	'((completion "" recursion-indicator-completion) ; completing-read 会到这个，烦
          (prompt     "" recursion-indicator-prompt) ;
          (suspend    "S" recursion-indicator-suspend)
          (t          "@" warning)))
  (recursion-indicator-mode))


(use-package vertico
  :bind (:map vertico-map
	      ("C-M-n" . vertico-next-group)
	      ("C-M-p" . vertico-previous-group)
	      ("M-S"   . vertico-toggle-sort)
	      ("s-j"   . vertico-quick-jump)
	      ("C-c j" . vertico-quick-jump))

  :init
  (vertico-mode)
  (vertico-multiform-mode 1)
  (vertico-mouse-mode)

  (defvar +vertico-current-arrow t)

  (cl-defmethod vertico--format-candidate :around
    (cand prefix suffix index start &context ((and +vertico-current-arrow
                                                   (not (bound-and-true-p vertico-flat-mode)))
                                              (eql t)))
    (setq cand (cl-call-next-method cand prefix suffix index start))
    (if (bound-and-true-p vertico-grid-mode)
	(if (= vertico--index index)
            (concat #("➤" 0 1 (face vertico-current)) cand)
          (concat #("_" 0 1 (display " ")) cand))
      (if (= vertico--index index)
          (concat #("➤ " 0 2 (face vertico-current)) cand)
	(concat     "  " cand))))

  (defun vertico-toggle-sort ()
    (interactive)
    (setq-local vertico-sort-override-function
		(and (not vertico-sort-override-function)
                     #'vertico-sort-alpha)
		vertico--input t))

  ;; macos 下面 man 获取补全会很慢，所以屏蔽之..
  ;; https://github.com/minad/vertico/issues/297
  (defun macos-man-completion-table-before-while (&rest _)
    "If running under macOS, do not attempt to complete manual page names,
since the whatis index is broken post-SIP."
    (not (eq system-type 'darwin)))
  (advice-add #'Man-completion-table :before-while #'macos-man-completion-table-before-while)
  )

(use-package vertico-directory
  :ensure nil ; comes with vertico
  :after vertico
  :bind (:map vertico-map
              ;; ("RET" . vertico-directory-enter) ;; 在目录按 RET 把这个目录变为当前输入候选，要加 C-u 才是打开目录，我平时用 TAB 补全到输入啦
              ;; ("DEL" . vertico-directory-delete-char) ;; 如果当前光标前是 /，就删掉签名的目录，不然就是删字符
              ("M-DEL" . vertico-directory-delete-word)) ;; 和 -delete-char 差不多，不过是删除 word 的版本
  ;; 在目录后输入 ～ 和 / ， 直接删掉前面已经输入的东西, 因为 emacs 的默认行为就是在目录后可以输入 ～ 和 / 直接到 home 或者 root
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

(use-package vertico-suspend
  :ensure nil ; comes with vertico
  :after vertico

  :bind (("C-'" . vertico-suspend)))

;; Do not allow the cursor in the minibuffer prompt
(setq minibuffer-prompt-properties
      '(read-only t cursor-intangible t face minibuffer-prompt))
(add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

(use-package orderless
  :demand t
  :config
  ;; (setq orderless-style-dispatchers (list #'orderless-kwd-dispatch ; 查询可以通过 :mod:lisp :dir:xxx 之类的命令查询 buffer
  ;;                                         #'orderless-affix-dispatch))

  (defun my-orderless-fuzzy (component)
    "abc 匹配 a\w*[_-]b\w*[_-]c"
    (orderless--separated-by '(seq (zero-or-more word) (in "-" "_"))
      (cl-loop for char across component collect `(seq bow ,char))))
  (add-to-list 'orderless-affix-dispatch-alist
	       `(?@ . ,#'my-orderless-fuzzy))

  (setq orderless-matching-styles
	'(orderless-literal		; use = to dispatch
	  orderless-regexp		;
	  ;; orderless-prefixes          ; re-re matches query-replace-regexp, recode-region and magit-remote-list-refs; f-d.t matches final-draft.txt
	  ;; orderless-literal-prefix    ; The component is treated as a literal string that must occur as a prefix of a candidate. use ^ to dispatch , 和正则开头类似？
	  ;; orderless-initialism        ; This maps abc to \<a.*\<b.*\c, use , to dispatch
	  ;; orderless-flex              ; This maps abc to a.*b.*c, use ~ to dispatch
	  ))

  ;; 中文拼音搜索
  (require 'pyim)
  (defun orderless-regex-pinyin (str)
    (pyim-cregexp-build (orderless-regexp str)))

  (orderless-define-completion-style orderless+initialism
    (orderless-matching-styles '(orderless-literal
				 orderless-regexp
				 orderless-initialism)))

  (orderless-define-completion-style orderless+initialism+pinyin
    (orderless-matching-styles '(orderless-literal
				 orderless-regex-pinyin
				 orderless-initialism)))

  (orderless-define-completion-style orderless+initialism+prefixes
    (orderless-matching-styles '(orderless-literal
				 orderless-regexp
				 orderless-prefixes
				 orderless-initialism)))

  (orderless-define-completion-style orderless+pinyin
    (orderless-matching-styles '(orderless-literal
				 orderless-regex-pinyin)))

  (setq orderless-component-separator 'orderless-escapable-split)

  (setq completion-styles '(orderless basic partial-completion))

  (setq completion-category-overrides
	'((command         (styles orderless+initialism+prefixes))
          (buffer           (styles orderless+initialism))
	  (file             (styles orderless+initialism))
	  (project          (styles orderless+initialism))
	  (project-file     (styles orderless+initialism))
	  (project-buffer   (styles orderless+initialism))
	  (bookmark         (styles orderless+initialism+pinyin))
	  (consult-location (styles orderless))))

  :init
  (with-eval-after-load 'company
    ;; We follow a suggestion by company maintainer u/hvis:
    ;; https://www.reddit.com/r/emacs/comments/nichkl/comment/gz1jr3s/
    (defun company-completion-styles (capf-fn &rest args)
      (let ((completion-styles '(basic partial-completion emacs22)))
	(apply capf-fn args)))

    (advice-add 'company-capf :around #'company-completion-styles))

  (defun using-orderless(orig_fun &rest args)
    "Using orderless for sepecial function."
    (let ((completion-styles '(orderless)))
      (apply orig_fun args))))

(use-package dl-completion
  :disabled
  ;; A fuzzy completion style for Emacs based on the Damerau-Levenshtein edit distance algorithm.
  ;; 根据编辑距离进行修正
  :after orderless
  :load-path "~/.emacs.d/lisp/libs/dl-completion"

  :config
  ;; use initialism for command, buffer and file
  (setq completion-category-overrides
	'((command         (styles orderless+initialism+prefixes dl-completion))
          (buffer           (styles orderless+initialism dl-completion))
	  (file             (styles orderless+initialism dl-completion))
	  (project          (styles orderless+initialism dl-completion))
	  (project-file     (styles orderless+initialism dl-completion))
	  (project-buffer   (styles orderless+initialism dl-completion))
	  (bookmark         (styles orderless+initialism+pinyin dl-completion))
	  (consult-location (styles orderless)))))


;; Enable rich annotations using the Marginalia package
(use-package marginalia
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle))
  
  :init
  (marginalia-mode)
  (dolist (e `((,#'projectile-find-file . project-file)
               (,#'projectile-find-dir . project-file)
	       (,#'projectile-switch-to-buffer . project-buffer)
               (,#'projectile-switch-project . project-file)))
    (add-to-list 'marginalia-command-categories e))

  (add-to-list 'marginalia-prompt-categories '("\\<buffer\\>" . buffer)))

(use-package nerd-icons-completion
  :after (marginalia)
  :config
  (nerd-icons-completion-mode)
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup)
  (setq nerd-icons-completion-category-icons (cl-delete-if
					      (lambda (x) (not (car x)))
					      nerd-icons-completion-category-icons )))

(use-package consult
  :demand t

  :config
  (setf (alist-get 'consult-line vertico-multiform-commands)
	'((vertico-cycle . t)))

  :init
  ;; Use `consult-completion-in-region' if Vertico is enabled.
  ;; Otherwise use the default `completion--in-region' function.
  ;; 支持在 minibuffer 中 调用 completion 时使用 consult-completion-in-region, 例如 `shell-command'
  (setq completion-in-region-function
	(lambda (&rest args)
          (apply (if vertico-mode
                     #'consult-completion-in-region
                   #'completion--in-region)
		 args)))


  (setq consult-narrow-key "C-+") ;; narrow 切换多个分组
  ;; (setq consult-line-start-from-top t)

  (global-set-key (kbd "C-x b") 'consult-buffer)
  (global-set-key (kbd "C-x 4 b") 'consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
  (global-set-key (kbd "C-x 5 b") 'consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
  (global-set-key (kbd "M-y") 'consult-yank-pop) ;; orig. yank-pop

  (global-set-key (kbd "C-c m") 'consult-bookmark)
  (global-set-key (kbd "C-c s") 'consult-ripgrep)
  (global-set-key (kbd "C-c f") 'consult-fd)
  (global-set-key (kbd "C-c e") 'consult-recent-file)
  (global-set-key (kbd "C-c i") 'consult-imenu)
  (global-set-key (kbd "C-c k") 'consult-kmacro)

  (global-set-key (kbd "M-g i") 'consult-imenu)	      ;; orig. imenu
  (global-set-key (kbd "M-g M-g") 'consult-goto-line) ;; orig. goto-line
  (global-set-key (kbd "M-g g") 'consult-goto-line) ;; orig. goto-line
  (global-set-key (kbd "M-g m") 'consult-global-mark)
  (global-set-key (kbd "M-g r") 'consult-grep-match)

  (global-set-key (kbd "M-s l") 'consult-line)
  (global-set-key (kbd "M-s k")  'consult-keep-lines)
  (global-set-key (kbd "M-s u")  'consult-focus-lines)
  (global-set-key (kbd "M-s e")  'consult-isearch-history)

  (global-set-key (kbd "C-h I") 'consult-info)

  (define-key minibuffer-local-map (kbd "M-r") 'consult-history)
  (with-eval-after-load 'comint
    (define-key comint-mode-map (kbd "M-r") 'consult-history))

  (with-eval-after-load 'org
    (define-key org-mode-map (kbd "C-c i") #'consult-org-heading)

    (defun my-consult-org-heading-strip-face-hight (orign &rest args)
      (let* ((height (face-attribute 'default :height))
	     (org-level-faces
	      (mapcar (lambda (face)
			(let ((new-face (intern (format "%s--no-height" face))))
			  (make-face new-face)
			  (set-face-attribute new-face nil
					      :inherit face
					      :height height) ;; make all line same height in minibuffer
			  new-face))
		      org-level-faces)))
	(apply orign args)))
    (advice-add 'consult-org--headings :around #'my-consult-org-heading-strip-face-hight))


  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
	xref-show-definitions-function #'consult-xref)

  (defun consult--get-completion-options-from-help (exec)
    "Generate exec options table vai `exec' -h."
    (when (executable-find exec)
      (let* ((-h (replace-regexp-in-string "^[[:space:]]*-" "@-" (shell-command-to-string (concat exec  " -h"))))
	     (-h-list (string-split -h "@"))
	     (doc-left-pad 30))
	(mapcan (lambda (h)
		  (let ((l (string-replace "\n" "" h)))
		    (when (string-match (rx-to-string
					 '(: bol (* space)
					     (group "-" (? "-") (+ (or alnum "-"))) (? "NUM")
					     (? ", ") (? (group "-" (? "-") (+ (or alnum "-"))))
					     (? "=" (+ (or "_" "-" alnum)))
					     (+ space)
					     (group (* any)) eol))
					l)
		      (let* ((short (match-string 1 l))
			     (long (match-string 2 l))
			     (doc (match-string 3 l))
			     (s-pad (- doc-left-pad (length short)))
			     (l-pad (when long (- doc-left-pad (length long))))
			     (s-doc (concat (make-string s-pad ?\s) doc))
			     (l-doc (when long (concat (make-string l-pad ?\s) doc))))
			(if long
			    (list `(,short . ,s-doc)
				  `(,long . ,l-doc))
			  (list `(,short . ,s-doc)))))))
		-h-list))))

  
  (defmacro def-consult-help (command exec)
    (let ((options-alist (intern (format "consult-%s-completion-options-alist" exec)))
	  (capf (intern (format "consult-%s-completion-at-point" exec)))
	  (minibuffer-hook (intern (format "consult-%s-with-completion-at-point" exec))))
      `(progn
	 (defcustom ,options-alist
	   (consult--get-completion-options-from-help ,exec)
	   ,(format "%s options alist." exec))

	 (defun ,capf ()
	   "Completion option.
This is the function to be used for the hook `completion-at-point-functions'."
	   (interactive)
	   (let* ((bds (bounds-of-thing-at-point 'symbol))
		  (start (car bds))
		  (end (cdr bds)))
	     (list start end ,options-alist
		   :annotation-function
		   (lambda (cand) (cdr (assoc cand ,options-alist))))))

	 (defun ,minibuffer-hook ()
	   (when (eq my/mb-command ,command)
	     (add-hook 'completion-at-point-functions
			    #',capf nil t)))

	 (add-hook 'minibuffer-setup-hook ',minibuffer-hook))))
  (def-consult-help 'consult-ripgrep "rg")

  :config
  (setq consult-preview-key '(:debounce 0.4 any))
  (consult-customize
   consult-ripgrep consult-git-grep consult-grep
   consult-xref
   consult-source-file-register
   consult-line
   consult-goto-line
   consult-keep-lines 			;加入 debounce 防止正则出错时中断
   consult-focus-lines

   :preview-key '(:debounce 0.4 any) ;; Option 1: Delay preview
   ;; :preview-key "M-."             ;; Option 2: Manual preview
   )

  (consult-customize
   consult-bookmark
   consult-recent-file
   consult-source-recent-file
   consult-source-project-recent-file
   consult-source-bookmark
   consult-theme
   consult-buffer
   consult-source-buffer

   :preview-key '("M-.")))

(use-package consult
  :after orderless
  :defines consult-line-literal

  :config
  ;; Use the `orderless` completion style, restricted to `orderless-literal`
  (defun consult-line-literal ()
    (interactive)
    (let ((completion-styles '(orderless))
          (orderless-matching-styles '(orderless-literal))
          (completion-category-defaults nil)
          (completion-category-overrides nil))
      (consult-line)))

  ;; 修正 "$" 匹配行结尾
  ;; https://github.com/minad/consult/wiki#orderless-style-dispatchers-ensure-that-the--regexp-works-with-consult-buffer
  (defun orderless-fix-dollar-dispatch (word &optional _index _total)
    (concat word (if (boundp 'consult--tofu-regexp)
                     (concat consult--tofu-regexp "*$")
                   "$")))

  (defun +orderless-fix-dollar (orign &rest args)
    (minibuffer-with-setup-hook
	(lambda ()
	  (setq-local orderless-affix-dispatch-alist
		      `((?% . ,#'char-fold-to-regexp)
			(?! . ,#'orderless-not)
			;; (?& . ,#'orderless-annotation)
			(?, . ,#'orderless-initialism)
			(?= . ,#'orderless-literal)
			;; (?^ . ,#'orderless-literal-prefix) ;; 正则行首，不要用来做 dispatch
			(?~ . ,#'orderless-flex)
			(?$ . orderless-fix-dollar-dispatch))))
      (apply orign args)))
  (advice-add #'consult-line :around #'+orderless-fix-dollar)

  ;; Use Orderless as pattern compiler for consult-grep/ripgrep/find
  (defun consult--orderless-regexp-compiler (input type &rest _config)
    (let ((orderless-matching-styles '(orderless-regexp)))
      (setq input (cdr (orderless-compile input)))
      (cons
       (mapcar (lambda (r) (consult--convert-regexp r type)) input)
       (lambda (str)
	 (let ((orderless-match-faces [consult-highlight-match]))
	   (orderless--highlight input t str))))))

  (defun consult--orign-regexp-compiler (input _type ignore-case)
    "不转换 input，直接当做一个 regex."
    (cons (list input)
          (when-let (regexps (seq-filter #'consult--valid-regexp-p (list input)))
            (apply-partially #'consult--highlight-regexps regexps ignore-case))))

  ;; 配置 consult-ripgrep 如果开头用 / 就直接给到 rg 作为正则。有时候 order less 和 consult 的行为太复杂了，根本就是另外一套正则语法
  (defun my-consult-regex-compiler (input type ignore-case)
    "用 / 开头时使用原始正则."
    (if (string-prefix-p "/" (minibuffer-contents))
	(consult--orign-regexp-compiler input type ignore-case)
      (consult--orderless-regexp-compiler input type ignore-case)))

  ;; globally for all consult-grep/ripgrep/find/...
  ;; (setq consult--regexp-compiler #'consult--orderless-regexp-compiler)

  (defun consult--with-orderless (&rest args)
    (minibuffer-with-setup-hook
	(lambda ()
          (setq-local consult--regexp-compiler #'my-consult-regex-compiler))
      (apply args)))
  (advice-add #'consult-ripgrep :around #'consult--with-orderless)

  ;; fd --full-path 会包含文件名，所以会导致用当前目录/项目名去搜索是有问题，这里给正则加上开头为当前目录，大部分情况可以适配掉
  (defun consult-fd--orderless-regexp-compiler (input type &rest _config)
    (let ((orderless-matching-styles '(orderless-regexp)))
      (setq input (cdr (orderless-compile input)))
      (cons
       (mapcar (lambda (r) (consult--convert-regexp (concat "^" default-directory  ".*" r) type)) input)
       (lambda (str) (orderless--highlight input t str)))))

  (defun consult-fd--with-orderless (&rest args)
    (minibuffer-with-setup-hook
	(lambda ()
          (setq-local consult--regexp-compiler #'consult-fd--orderless-regexp-compiler))
      (apply args)))
  (advice-add #'consult-fd :around #'consult-fd--with-orderless)
  (def-consult-help 'consult-fd "fd")
  )

(use-package consult
  :after projectile
  :defines consult-buffer-sources
  :config
  (projectile-load-known-projects)
  (setq my-consult-source-projectile-projects
        `(:name "Projectile projects"
                :narrow   ?p
                :category file
                :action   ,#'projectile-switch-project-by-name
                :items    ,(lambda () (projectile-known-projects))))

  (setq consult-buffer-sources '(consult-source-buffer
				 consult-source-hidden-buffer
				 consult-source-modified-buffer
				 consult-source-other-buffer
				 consult-source-recent-file
				 consult-source-buffer-register
				 ;; consult-source-file-register
				 consult-source-bookmark
				 consult-source-project-buffer-hidden
				 consult-source-project-recent-file-hidden
				 my-consult-source-projectile-projects))

  )

(use-package consult
  :commands (consult-colors-emacs consult-colors-web)
  :config
  (defvar consult-colors-history nil
    "History for `consult-colors-emacs' and `consult-colors-web'.")

  ;; No longer preloaded in Emacs 28.
  (autoload 'list-colors-duplicates "facemenu")
  ;; No preloaded in consult.el
  (autoload 'consult--read "consult")

  (defun consult-colors-emacs (color)
    "Show a list of all supported colors for a particular frame.\

You can insert the name (default), or insert or kill the hexadecimal or RGB value of the
selected color."
    (interactive
     (list (consult--read (list-colors-duplicates (defined-colors))
                          :prompt "Emacs color: "
                          :require-match t
                          :category 'color
                          :history '(:input consult-colors-history)
                          )))
    (insert color))

  ;; Adapted from counsel.el to get web colors.
  (defun counsel-colors--web-list nil
    "Return list of CSS colors for `counsult-colors-web'."
    (require 'shr-color)
    (sort (mapcar #'downcase (mapcar #'car shr-color-html-colors-alist)) #'string-lessp))

  (defun consult-colors-web (color)
    "Show a list of all CSS colors.\

You can insert the name (default), or insert or kill the hexadecimal or RGB value of the
selected color."
    (interactive
     (list (consult--read (counsel-colors--web-list)
                          :prompt "Color: "
                          :require-match t
                          :category 'color
                          :history '(:input consult-colors-history)
                          )))
    (insert color)))


(use-package embark
  :ensure t
  :demand t
  :bind
  (("C-." . embark-act)         ;; pick some comfortable binding

   :map embark-identifier-map
   ("c" . string-inflection-lower-camelcase)
   ("C" . string-inflection-camelcase)
   ("u" . string-inflection-underscore)
   ("U" . string-inflection-upcase)
   ;; ("k" . string-inflection-kebab-case)

   :map minibuffer-mode-map
   ("C-c C-o" . embark-export)
   ("C-c C-l" . embark-collect)
   ("C-c C-S-l" . embark-live)
   ("C-<return>" . embark-dwim-noquit)
   :map embark-general-map
   ("C-c C-o" . embark-export)
   ("C-c C-l" . embark-collect)
   ("C-c C-S-l" . embark-live)

   :map embark-collect-mode-map
   ("<SPC>" . embark-select)

   :map embark-consult-async-search-map
   ("f" . consult-fd)

   :map vertico-map
   ("C-<SPC>" . embark-select)
   ("M-C-<return>" . embark-act-all))

  :config
  (defvar embark-collect-smart-column-regex
    "consult-lsp-diagnostics")

  (add-hook 'embark-collect-mode-hook
	    #'(lambda ()
		(unless (string-match-p
			 embark-collect-smart-column-regex
			 (buffer-name))
		  (setq tabulated-list-format
			[("Candidate" 140 t) ("Annotation" 0 t)]))))
  (setq embark-confirm-act-all nil)
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
	       '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))

  (unbind-key "S" embark-general-map) ;; embark-collect
  (unbind-key "E" embark-general-map) ;; embark-export
  (unbind-key "L" embark-general-map) ;; embark-live

  (unbind-key "C" embark-general-map) 	;; embark-consult-search-map
  (define-key embark-general-map (kbd "C-c") 'embark-consult-search-map)
  (unbind-key "r" embark-consult-search-map) ;; #'consult-ripgrep
  (define-key embark-consult-search-map "s" #'consult-ripgrep) ;; #'consult-ripgrep

  ;; (unbind-key "e" embark-region-map) ;; #'eval-region
  (unbind-key "f" embark-region-map) ;; #'fill-region
  (unbind-key "p" embark-region-map) ;; #'fill-region-as-paragraph
  (unbind-key "$" embark-region-map) ;; #'ispell-region
  (unbind-key "o" embark-region-map) ;; #'org-table-convert-region
  (unbind-key "+" embark-region-map) ;; #'append-to-file
  (unbind-key "*" embark-region-map) ;; #'calc-grab-region
  (unbind-key ":" embark-region-map) ;; #'calc-grab-sum-down
  (unbind-key "_" embark-region-map) ;; #'calc-grab-sum-across
  (unbind-key "b" embark-region-map) ;; #'browse-url-of-region
  (unbind-key "h" embark-region-map) ;; #'shr-render-region
  (unbind-key "'" embark-region-map) ;; #'expand-region-abbrevs
  (unbind-key "v" embark-region-map) ;; #'vc-region-history
  (unbind-key "R" embark-region-map) ;; #'repunctuate-sentences

  ;; make all map use same bind, N for narrow
  ;; (unbind-key "n" embark-region-map) ;; #'narrow-to-region
  (define-key embark-region-map "N" #'narrow-to-region)

  (unbind-key "b" embark-file-map) ;; byte-compile-file
  (unbind-key "l" embark-file-map) ;; load-file

  (define-key embark-become-file+buffer-map "p" #'projectile-find-file)
  (define-key embark-become-file+buffer-map "P" #'projectile-switch-project)
  (define-key embark-become-file+buffer-map "d" #'projectile-find-dir)

  (define-key embark-file-map (kbd "R") 'find-file-read-only)
  
  :init
  (setq which-key-use-C-h-commands nil
        ;; press C-h after a prefix key, it shows all the possible key bindings and let you choose what you want
        prefix-help-command #'embark-prefix-help-command)

  ;; embark display in an bottom buffer
  ;; (setq
  ;;  embark-verbose-indicator-display-action
  ;;  '((display-buffer-at-bottom)
  ;;    (window-parameters (mode-line-format . none))
  ;;    (window-height . 230)))

  (defun embark-dwim-noquit ()
    "Run action but don't quit the minibuffer afterwards."
    (interactive)
    (let ((embark-quit-after-action nil))
      (embark-dwim)))

  (defun embark-which-key-indicator ()
    "An embark indicator that displays keymaps using which-key.
The which-key help message will show the type and value of the
current target followed by an ellipsis if there are further
targets."
    (lambda (&optional keymap targets prefix)
      (if (null keymap)
          (which-key--hide-popup-ignore-command)
	(which-key--show-keymap
	 (if (eq (plist-get (car targets) :type) 'embark-become)
             "Become"
           (format "Act on %s '%s'%s"
                   (plist-get (car targets) :type)
                   (embark--truncate-target (plist-get (car targets) :target))
                   (if (cdr targets) "…" "")))
	 (if prefix
             (pcase (lookup-key keymap prefix 'accept-default)
	       ((and (pred keymapp) km) km)
	       (_ (key-binding prefix 'accept-default)))
           keymap)
	 nil nil t (lambda (binding)
                     (not (string-suffix-p "-argument" (cdr binding))))))))

  (require 'posframe)
  (defun embark-posframe-indicators ()
    (lambda (&optional keymap targets prefix)
      (unless (or (minibufferp)
		  (null keymap)
		  (eq (lookup-key keymap [13]) #'embark-done))
	(posframe-show " *embark-indicator-posframe*"
		       :string (format "Act on %s" (plist-get (car targets) :type))
		       :position (point)
		       :background-color "LightYellow1"
		       :timeout 0.8

		       :border-color "LightYellow2"
		       :border-width 1))))

  (setq embark-indicators
	'(embark-which-key-indicator
	  embark-highlight-indicator
	  embark-isearch-highlight-indicator
	  embark-posframe-indicators))

  (defun embark-hide-which-key-indicator (fn &rest args)
    "Hide the which-key indicator immediately when using the completing-read prompter."
    (which-key--hide-popup-ignore-command)
    (let ((embark-indicators
           (remq #'embark-which-key-indicator embark-indicators)))
      (apply fn args)))

  (advice-add #'embark-completing-read-prompter
	      :around #'embark-hide-which-key-indicator))

(eval-when-compile
  (defmacro my-embark-ace-action (fn)
    `(defun ,(intern (concat "my-embark-ace-" (symbol-name fn))) ()
       (interactive)
       (with-demoted-errors "%s"

	 (require 'ace-window)
	 (let ((aw-dispatch-always t))
	   (if (length< (aw-window-list) 2)
	       (other-window-prefix)
             (aw-switch-to-window (aw-select nil)))
           (call-interactively (symbol-function ',fn)))))))

(define-key embark-file-map     (kbd "o") (my-embark-ace-action find-file))
(define-key embark-buffer-map   (kbd "o") (my-embark-ace-action switch-to-buffer))
(define-key embark-bookmark-map (kbd "o") (my-embark-ace-action bookmark-jump))

(eval-when-compile
  (defmacro my-embark-split-action (fn split-type)
    `(defun ,(intern (concat "my-embark-"
			     (symbol-name fn)
			     "-"
			     (car (last  (split-string
					  (symbol-name split-type) "-"))))) ()
       (interactive)
       (select-window (funcall #',split-type))
       (call-interactively #',fn))))

(define-key embark-file-map     (kbd "2") (my-embark-split-action find-file split-window-below))
(define-key embark-buffer-map   (kbd "2") (my-embark-split-action switch-to-buffer split-window-below))
(define-key embark-bookmark-map (kbd "2") (my-embark-split-action bookmark-jump split-window-below))

(define-key embark-file-map     (kbd "3") (my-embark-split-action find-file split-window-right))
(define-key embark-buffer-map   (kbd "3") (my-embark-split-action switch-to-buffer split-window-right))
(define-key embark-bookmark-map (kbd "3") (my-embark-split-action bookmark-jump split-window-right))

(require 'ace-window)
(defun embark-ace-insert(strings)
  "Insert `STRINGS' into select window by `ace-window'."
  (let ((mb-win (active-minibuffer-window)))
    (cond
     (mb-win (progn
	       (select-window mb-win)
	       (insert (string-join strings " "))))
     (t
      (embark-insert strings)))))
(add-to-list 'embark-multitarget-actions #'embark-ace-insert)
(define-key embark-general-map (kbd "i") #'embark-ace-insert)

(defun embark-region-next ()
  (interactive)
  (let ((str (buffer-substring-no-properties (region-beginning) (region-end)))
	end)
    (goto-char (region-end))
    (search-forward str nil t)
    (set-mark-command nil)
    (backward-char (length str))
    (setq mark-active t)))

(defun embark-region-prev ()
  (interactive)
  (let ((str (buffer-substring-no-properties (region-beginning) (region-end)))
	end)
    (goto-char (region-beginning))
    (search-backward str nil t)
    (set-mark-command nil)
    (forward-char (length str))
    (setq mark-active t)
    (exchange-point-and-mark)))

(define-key embark-region-map (kbd "n") #'embark-region-next)
(define-key embark-region-map (kbd "p") #'embark-region-prev)

(add-to-list 'embark-repeat-actions #'embark-region-next)
(add-to-list 'embark-repeat-actions #'embark-region-prev)
(add-to-list 'embark-target-injection-hooks '(embark-region-next embark--ignore-target))

(defun embark-avy-copy (str)
  "Insert `STR' below line select by `avy-goto-end-of-line."
  (interactive "s")
  (avy-goto-end-of-line)
  (insert "\n" str "\n"))
(define-key embark-general-map (kbd "y") #'embark-avy-copy)

;; i for insert
(unbind-key "i" embark-package-map) ;; #'package-install
(define-key embark-package-map "i" #'embark-ace-insert)
(define-key embark-package-map "I" #'package-install)


(defun sudo-find-file (file)
  "Open FILE as root."
  (interactive "FOpen file as root: ")
  (when (file-writable-p file)
    (user-error "File is user writeable, aborting sudo"))
  (find-file (if (file-remote-p file)
                 (concat "/" (file-remote-p file 'method) ":"
                         (file-remote-p file 'user) "@" (file-remote-p file 'host)
                         "|sudo:root@"
                         (file-remote-p file 'host) ":" (file-remote-p file 'localname))
	       (concat "/sudo:root@localhost:" file))))

(define-key embark-file-map (kbd "S") 'sudo-find-file)

(defun consult-fd-other-file ()
  "Use fd find other file which name like current `buffer' in project."
  (interactive)
  (let* ((current (file-name-nondirectory buffer-file-name))
	 (pattern (concat (replace-regexp-in-string "\\..*$" "" (file-name-base buffer-file-name)) "[^/]*?$"))
	 (consult-fd-args (append consult-fd-args (list (format "--exclude %s" current) "--type=f"))))
    ;; copy from `consult-fd', need to chanage prompt
    (pcase-let* ((`(,prompt ,paths ,dir) (consult--directory-prompt (format "Other file like %s" current) nil))
		 (default-directory dir)
		 (builder (consult--fd-make-builder paths)))
      (find-file (consult--find prompt builder pattern)))))
(global-set-key (kbd "C-c a") #'consult-fd-other-file)

;; copy from https://brainbaking.com/post/2026/02/a-note-on-file-history-in-emacs/
(defun consult-local-history ()
  "Consult Emacs backup history using diff-buff piped in consult preview."
  (interactive)
  (require 'diff)
  (let* ((filename (buffer-file-name))
	 (files (file-backup-file-names filename))
	 (candidates (mapcar (lambda (f)
			       (cons (format-time-string "%Y-%m-%d %H:%M:%S"
							 (file-attribute-modification-time (file-attributes f)))
				     f))
			     files))
	 (diff-buf-name (format "*Diff backup: %s*" filename)))

    (unless files (user-error "No backups found in %s" backup-dir))

    (consult--read
     candidates
     :prompt (format "Diff History: (%s)" filename)
     :sort nil
     :require-match t
     :lookup #'consult--lookup-cdr
     :state (lambda (action cand)
              (pcase action
		('preview
		 (when cand
                   (let ((diff-buf (diff-no-select cand filename "-u" t (get-buffer-create diff-buf-name))))
                     (display-buffer diff-buf))))
		('exit
		 (when-let* ((diff-buf (get-buffer diff-buf-name)))
                   (delete-windows-on diff-buf)
		   (kill-buffer diff-buf)))
		('return
		 (when cand
		   (when-let* ((diff-buf (or (get-buffer diff-buf-name)
					     (diff-no-select cand filename "-u" t (get-buffer-create diff-buf-name)))))
		     (display-buffer diff-buf)
		     (select-window (get-buffer-window diff-buf))))))))))

(add-to-list 'display-buffer-alist
	     '("\\*Diff backup:.*\\*"
	       display-buffer-in-side-window
	       (side . right)
	       (window-width . 0.4)))


;; Consult users will also want the embark-consult package.
(use-package embark-consult
  :ensure t ; only need to install it, embark loads it after consult if found
  :after (consult embark)
  :demand

  :init
  ;; embark-consult-export-grep 添加路径，不然在没有项目的情况下，导出 grep mode 不识别
  (defun +embark-consult-export-grep (orig-fun &rest args)
    (let* ((lines (car args))
	   (tranfar-lines (mapcar (lambda (l)
				    (concat "./" l))
				  lines)))
      (funcall orig-fun tranfar-lines)))

  (advice-add 'embark-consult-export-grep :around '+embark-consult-export-grep)

  )

(use-package vertico-posframe
  :config
  (setq vertico-posframe-truncate-lines nil))

(provide 'init-minibuffer-engine)

;;; init-minibuffer-engine.el ends here
