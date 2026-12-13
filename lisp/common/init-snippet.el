;;; init-snippet.el --- 文字模版相关工具  -*- lexical-binding: t; -*-
;;yasnippet

;;; Commentary:
;;

;;; Code:

(defvar-local my/mb-command nil)

(defcustom my/command-templates
  '((shell-command
     ("grep -rn " . "递归搜索")
     "find . -name '*' "
     "rg --colors 'path:none' --colors 'line:none' --colors 'column:none' --null --vimgrep --search-zip "
     "fd {filepattern} -X rg --colors 'path:none' --colors 'line:none' --colors 'column:none' --null --vimgrep --search-zip "
     ("git reset --soft $(git merge-base master HEAD)" . "git 合并")
     ("debugpy --listen 0.0.0.0:5678 --wait-for-client " . "python debug, 等待 attach"))
    (compile shell-command)
    (projectile-test-project shell-command)
    (projectile-run-project shell-command)
    (projectile-compile-project shell-command)
    (dired-do-shell-command
     ("(cd `?` && " . "cd 进每个选中的目录之后执行， 用 () 括起来是为了起子 shell， 保证每次都回到原来的目录")
     ("(cd $(dirname `?`) && ./$(basename `?`))" . "cd 进每个选中的文件所在目录并执行对应文件, 用 () 括起来是为了起子 shell， 保证每次都回到原来的目录"))
    (dired-do-async-shell-command dired-do-shell-command)

    (grep
     "grep -rn "
     "rg --colors 'path:none' --colors 'line:none' --colors 'column:none' --null --vimgrep --search-zip "
     "fd {filepattern} -X rg --colors 'path:none' --colors 'line:none' --colors 'column:none' --null --vimgrep --search-zip "))
  "Command templates in minibuffer.")

(defun my/command-capf ()
  "Capf for shell command templates, using in minibuffer which call by `shell' or `compile'.
This can be complete the templates in `my/command-templates'"
  (when-let* ((templates (alist-get my/mb-command my/command-templates)))
    (when (symbolp (car templates))
      (setq templates (alist-get (car templates) my/command-templates)))
    (list (point) (point) templates
	  :exclusive 'no

	  :annotation-function
	  (lambda (cand)
	    (when-let* ((annotation (cdr (assoc cand templates))))
	      (propertize (concat "   " annotation) 'face font-lock-comment-face)))
	  )))

(defcustom tldr-capf-options-style
  'long
  "Style of tldr options."
  :type '(choice
          (const :tag "long" long)
          (const :tag "short" short)))

(defconst tldr-options-regex
  (rx (: "{{[" (group (*? any)) "|" (group (*? any)) "]}}")))

(defun my/tldr-commands (cmd)
  "Parse tldr `CMD' result, and return a commands collections with doc annotation pairs."
  (when (executable-find "tldr")
    (let* ((raw (shell-command-to-string (format "tldr --raw %s" cmd)))
	   (items (cdr (split-string raw "^-" t "[ \f\t\n\r\v]+"))))
      (mapcar (lambda (item)
		(let* ((sp (split-string item "`" t "[ \f\t\n\r\v:：]+"))
		       (cmd (cadr sp))
		       (annotation (car sp))
		       (option-group (pcase tldr-options-regex
				       (long "\\2")
				       (_ "\\1"))))
		  (setq cmd (replace-regexp-in-string tldr-options-regex option-group cmd))
		  (cons cmd annotation)))
	      items))))

(defvar tldr-capf-enable-minibuffer-commands
  '(shell-command
    compile
    dired-do-shell-command
    dired-do-async-shell-command

    projectile-run-project
    projectile-test-project
    projectile-compile-project))

(defun my/tldr-capf ()
  "Capf of shell command by tldr."
  (when (memq my/mb-command tldr-capf-enable-minibuffer-commands)
    (let* ((bds (bounds-of-thing-at-point 'word))
           (start (car bds))
           (end (cdr bds))
	   (word (buffer-substring-no-properties start end)))
      (let ((cmds (my/tldr-commands word)))
	(list start end (mapcar #'car cmds)
	      :exclusive 'no

	      :annotation-function
	      (lambda (cand)
		(when-let* ((annotation (cdr (assoc cand cmds))))
		  (propertize (concat "   " annotation) 'face font-lock-comment-face))))))))

(defun my/tldr-or-templetions-completion-at-point ()
  "Use tldr to do completion or use `my/command-templates' when that is no word at point."
  (interactive)
  (let ((completion-at-point-functions
	 (if (word-at-point t)
	     #'my/tldr-capf
	   #'my/command-capf)))
    (completion-at-point)))
(define-key minibuffer-mode-map (kbd "C-c ?") #'my/tldr-or-templetions-completion-at-point)

(add-hook 'minibuffer-setup-hook
          (lambda ()
	    (setq my/mb-command (or current-minibuffer-command this-command))))

(setq yas-snippet-dirs '("~/.emacs.d/snippets"))
(require 'yasnippet)
(yas-global-mode 1)
(add-hook 'minibuffer-setup-hook 'yas-minor-mode)


(require 'warnings)
(add-to-list 'warning-suppress-types '(yasnippet backquote-change))

(require 'hippie-exp)

(defun my/he-list-beg ()
  (save-excursion
    (condition-case ()
	(progn
	  (backward-up-list 1)
	  (forward-char 1))
      (error ()))
    (point)))

(defun my/try-expand-list (old)
  "Try to complete the current beginning of a list.
The argument OLD has to be nil the first call of this function, and t
for subsequent calls (for further possible completions of the same
string).  It returns t if a new completion is found, nil otherwise."
  (let ((expansion ()))
    (if (not old)
	(progn
	  (he-init-string (my/he-list-beg) (point))
	  (set-marker he-search-loc he-string-beg)
	  (setq he-search-bw t)))

    (if (not (equal he-search-string ""))
	(save-excursion
	  (save-restriction
	    (if hippie-expand-no-restriction
		(widen))
	    ;; Try looking backward unless inhibited.
	    (if he-search-bw
		(progn
		  (goto-char he-search-loc)
		  (setq expansion (he-list-search he-search-string t))
		  (set-marker he-search-loc (point))
		  (if (not expansion)
		      (progn
			(set-marker he-search-loc he-string-end)
			(setq he-search-bw ())))))

	    (if (not expansion) ; Then look forward.
		(progn
		  (goto-char he-search-loc)
		  (setq expansion (he-list-search he-search-string nil))
		  (set-marker he-search-loc (point)))))))

    (if (not expansion)
	(progn
	  (if old (he-reset-string))
	  ())
      (progn
	(he-substitute-string expansion t)
	t))))

;; copy from https://www.emacswiki.org/emacs/HippieExpand
(defun try-expand-flexible-abbrev (old)
  "Try to complete word using flexible matching.

Flexible matching works by taking the search string and then
interspersing it with a regexp for any character. So, if you try
to do a flexible match for `foo' it will match the word
`findOtherOtter' but also `fixTheBoringOrange' and
`ifthisisboringstopreadingnow'.

The argument OLD has to be nil the first call of this function, and t
for subsequent calls (for further possible completions of the same
string).  It returns t if a new completion is found, nil otherwise."
  (if (not old)
      (progn
	(he-init-string (he-lisp-symbol-beg) (point))
	(if (not (he-string-member he-search-string he-tried-table))
	    (setq he-tried-table (cons he-search-string he-tried-table)))
	(setq he-expand-list
	      (and (not (equal he-search-string ""))
		   (he-flexible-abbrev-collect he-search-string)))))
  (while (and he-expand-list
	      (he-string-member (car he-expand-list) he-tried-table))
    (setq he-expand-list (cdr he-expand-list)))
  (if (null he-expand-list)
      (progn
	(if old (he-reset-string))
	())
    (progn
      (he-substitute-string (car he-expand-list))
      (setq he-expand-list (cdr he-expand-list))
      t)))

(defun he-flexible-abbrev-collect (str)
  "Find and collect all words that flex-matches STR.
See docstring for `try-expand-flexible-abbrev' for information
about what flexible matching means in this context."
  (let ((collection nil)
	(case-fold-search t)
        (regexp (he-flexible-abbrev-create-regexp str)))
    (save-excursion
      (goto-char (point-min))
      (while (search-forward-regexp regexp nil t)
        ;; Is there a better or quicker way than using
        ;; `thing-at-point' here?
        (setq collection (cons (match-string 0) collection))))
    collection))

(defun he-flexible-abbrev-create-regexp (str)
  "Generate regexp for flexible matching of STR.
See docstring for `try-expand-flexible-abbrev' for information
about what flexible matching means in this context."
  (concat "\\b" (mapconcat (lambda (x) (concat "\\(?:\\w\\|_\\|-\\)*" (list x))) str "")
          "\\w*" "\\b"))

(defun hippie-expand-flex ()
  "Call try-expand-flexible-abbrev."
  (interactive)
  (let ((hippie-expand-try-functions-list '(try-expand-flexible-abbrev)))
    (hippie-expand nil)))

(setq hippie-expand-try-functions-list
      '(yas-hippie-try-expand

	try-expand-dabbrev
        try-expand-dabbrev-from-kill
        try-expand-dabbrev-all-buffers

	my/try-expand-list
        try-expand-list
	try-expand-line 		;It is `C-u 7 M-/'
	try-expand-list-all-buffers
	try-expand-line-all-buffers
	))

(require 'bind-key)
(bind-key* "M-h" 'hippie-expand) ;; 原来是 mark-paragraph, 不过我不怎么用
(with-eval-after-load 'company
  (unbind-key "M-h" 'company-active-map)) ;; company-show-doc-buffer

(bind-key* "M-H" 'hippie-expand-flex)

(defun hippie-expand-line ()
  "Call try-expand-line."
  (interactive)
  (let ((hippie-expand-try-functions-list '(try-expand-line try-expand-line-all-buffers)))
    (hippie-expand nil)))
(global-set-key (kbd "M-l") 'hippie-expand-line) ; 原来是 downcase-word, 不过我不怎么用

(defun he-fix-string-parens (args)
  "remove extra paren when expanding line in smartparens."
  (let* ((str (car args))
	 (last (substring str -1)))
    (if (and smartparens-mode
	     (member last '(")" "}" "\"" "'" "`" "]"))
	     (string= last (char-to-string (char-after))))
	(list (substring str 0 -1) (cdr args))
      args)))

(advice-add 'he-substitute-string :filter-args #'he-fix-string-parens)

(require 'shell)
(dolist (hook (list
	       'term-mode-hook
	       'shell-mode-hook
	       ))
  (add-hook hook #'(lambda () (yas-minor-mode -1))))

(require 'auto-yasnippet)
(global-set-key (kbd "C-S-w") #'aya-create)
(global-set-key (kbd "C-S-y") #'aya-expand)

(require 'yatemplate)
(setq auto-insert-query nil)
(setq auto-insert-alist nil)
(yatemplate-fill-alist)
(auto-insert-mode t)

(defun smarter-yas-expand-next-field-complete ()
  "Try to `yas-expand' and `yas-next-field' at current cursor position.

If failed try to complete the common part with `company-complete-common'"
  (interactive)
  (if yas-minor-mode
      (ignore-errors
	(let ((old-point (point))
              (old-tick (buffer-chars-modified-tick)))
          (ignore-errors (yas-next-field))
          (when (and (eq old-point (point))
                     (eq old-tick (buffer-chars-modified-tick)))
            (company-complete-common)))))
  (company-complete-common))

(with-eval-after-load 'company
  (define-key company-active-map (kbd "<tab>") #'smarter-yas-expand-next-field-complete))

(add-to-list 'load-path "~/.emacs.d/lisp/libs/flash-fill.el")
(require 'flash-fill)
(global-set-key (kbd "M-L") #'flash-fill-region-or-line)

(provide 'init-snippet)

;;; init-snippet.el ends here
