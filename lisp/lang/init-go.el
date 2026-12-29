;;; init-go.el --- golang config  -*- lexical-binding: t; -*-

;;; Commentary:
;;

;;; Code:



;; go install github.com/go-delve/delve/cmd/dlv@latest
;; go install golang.org/x/tools/gopls@latest
;; go install github.com/cweill/gotests/...@latest
;; go install github.com/x-motemen/gore/cmd/gore@latest
(require 'go-ts-mode)
;; (require 'go-dlv) ;; 依赖 go-mod, just dap-dlv?
(require 'dap-dlv-go)
(require 'go-gen-test)
(require 'gorepl-mode)
(require 'gotest)

(setq treesit-language-source-alist
      (append '((go "https://github.com/nvlbg/tree-sitter-go.git" :commit "5a6af13a0a5b45bc76cac289c783b315b2b74e13")
		(gomod "https://github.com/camdencheek/tree-sitter-go-mod"))
	      treesit-language-source-alist))

(add-to-list 'major-mode-remap-alist
             '(go-mode . go-ts-mode))
(add-to-list 'major-mode-remap-alist
             '(go-dot-mod . go-mod-ts-mode))
(add-to-list 'auto-mode-alist '("\\.go\\'" . go-ts-mode))
(add-to-list 'auto-mode-alist '("/go\\.mod\\'" . go-mod-ts-mode))
;;(add-to-list 'auto-mode-alist '("/go\\.mod\\'" . go-dot-mod-mode))

(with-eval-after-load 'agent-shell
  (add-to-list 'agent-shell-markdown-language-mapping '("go" . "go-ts")))

(setq go-fontify-function-calls nil)

;;(setenv "GO111MODULE" "off")
(add-hook 'go-ts-mode-hook 'flycheck-mode)
;;(add-hook 'go-ts-mode-hook 'go-eldoc-setup)

(with-eval-after-load 'lsp-go
  (setf (lsp--client-completion-in-comments? (gethash 'gopls lsp-clients)) nil)
  (setq lsp-go-links-in-hover nil))
;; (setq lsp-go-use-placeholders nil)

(lsp-register-custom-settings
 '(("simplifycompositelit" t t)
   ("gopls.completeUnimported" t t)
   ("gopls.staticcheck" nil)
   ("gopls.vulncheck" "Imports" nil)
   ;; ("gopls.matcher" "CaseInsensitive")
   ;; ("gopls.completeFunctionCalls" nil t)

   ("gopls.hints.assignVariableTypes" nil t)
   ("gopls.hints.compositeLiteralFields" t t)
   ("gopls.hints.compositeLiteralTypes" nil t)
   ("gopls.hints.constantValues" t t)
   ("gopls.hints.functionTypeParameters" nil t)
   ("gopls.hints.parameterNames" t t)
   ("gopls.hints.rangeVariableTypes" nil t)))

(setq lsp-go-diagnostics-delay "1s")

(setq lsp-go-analyses
      '((ST1000 . :json-false) ;; Incorrect or missing package comment
	(ST1001 . :json-false) ;; dot import warning
	(ST1003 . :json-false) ;; Poorly chosen identifier
	(unusedfunc . t) ;; check for unused functions, methods, etc
	(unusedparams . t) ;; check for unused parameters of functions
	(unusedvariable . t) ;; check for unused variables and suggest fixes
	(unusedresult . t) ;; check for unused variables and suggest fixes
	))

;; 将 dap 的 outPutMode 统一设置为 remote，这样就不怕程序输出内容丢失
(defun my-set-go-output-mode-remote ()
  "Set Go DAP `outputMode' to remote."
  (dolist (template dap-debug-template-configurations)
    (let ((config (cdr template)))
      (when (equal (plist-get config :type) "go")
        (plist-put config :outputMode "remote")))))

(with-eval-after-load 'dap-dlv-go
  (my-set-go-output-mode-remote))


(add-to-list 'load-path "~/.emacs.d/lisp/libs/flycheck-golangci-lint")
(require 'flycheck-golangci-lint)
(add-to-list 'flycheck-checkers 'golangci-lint 'append)
(advice-add 'lsp-diagnostics-flycheck-enable :after
	    (lambda ()
	      (flycheck-add-next-checker 'lsp '(warning . golangci-lint))))

(defun my-treesit-go-var-name (node)
  "Return the defun name of NODE for Go node types."
  (treesit-node-text (treesit-node-child-by-field-name node "name") t))

(setq go-ts-mode-indent-offset 4)
(defun my-treesit-go-not-in-function (node)
  "REturn t if  node not in function or method"
  (let ((top-node (treesit-parent-until node
					(lambda (p)
					  (string-equal "source_file"
							(treesit-node-type (treesit-node-parent p)))))))
    (not (member (treesit-node-type top-node)
		 '("function_declaration" "method_declaration")))))

(defun my-go-ts-mode--interface-node-p (node)
  "Return t if NODE is an interface."
  (and
   (my-treesit-go-not-in-function node)
   (string-equal "type_spec" (treesit-node-type node))
   (treesit-search-subtree node "interface_type")))

(defun my-go-ts-mode--struct-node-p (node)
  "Return t if NODE is a struct."
  (and
   (my-treesit-go-not-in-function node)
   (string-equal "type_spec" (treesit-node-type node))
   (treesit-search-subtree node "struct_type")))

(defun my-go-ts-get-type-spec-name (node)
  "Return name of `type_spec'."
  (treesit-node-text
   (treesit-node-child-by-field-name node "name")))

(defun my-go-ts-get-interface-method-name (node)
  "Return name of `method_elem'."
  (let  ((method (treesit-node-text
		  (treesit-node-child-by-field-name node "name")))
	 (interface (treesit-node-text
		     (treesit-node-child-by-field-name
		      (treesit-node-parent (treesit-node-parent node))
		      "name"))))
    (concat interface "." method)))

(add-to-list 'projectile-other-file-alist
	     '("pb.go" . ("proto")))
(add-to-list 'projectile-other-file-alist
	     '("proto" . ("pb.go")))

(add-hook 'go-ts-mode-hook
	  (lambda ()
	    (setq-local tab-width 4
			flycheck--automatically-enabled-checkers '(lsp lsp-go golangci-lint)
			go-test-args "-v -count=1 -gcflags=all=-l"
			lsp-inlay-hint-enable t
			treesit-defun-tactic 'top-level)
            (setq-local treesit-simple-imenu-settings
			'(("Constant" "\\`const_spec\\'" nil my-treesit-go-var-name)
			  ("Function" "\\`function_declaration\\'" nil my-treesit-go-var-name)
			  ("Interface" "\\`type_spec\\'" my-go-ts-mode--interface-node-p my-go-ts-get-type-spec-name)
			  ("Method" "\\`method_declaration\\'" nil nil)
			  ("Interface Method" "\\`method_elem\\'" nil my-go-ts-get-interface-method-name)
			  ("New Type" "\\`type_declaration\\'" go-ts-mode--other-type-node-p nil)
			  ("Struct" "\\`type_spec\\'" my-go-ts-mode--struct-node-p my-go-ts-get-type-spec-name)
			  ("Type Alias" "\\`type_declaration\\'" go-ts-mode--alias-node-p nil)
			  ("Variable" "\\`var_spec\\'" my-treesit-go-not-in-function my-treesit-go-var-name)))
	    (setq-local lsp-enable-imenu nil)
	    (setq ff-other-file-alist 'go-other-file-alist)
	    (lsp-deferred)))

(with-eval-after-load 'consult-imenu
  (add-to-list 'consult-imenu-config
               '(go-ts-mode
                 :types ((?c "Constant" font-lock-constant-face)
                         (?f "Function" font-lock-function-name-face)
                         (?i "Interface" font-lock-type-face)
                         (?I "Interface Method" font-lock-type-face)
                         (?m "Method" font-lock-function-name-face)
                         (?t "New Type" font-lock-type-face)
                         (?s "Struct" font-lock-type-face)
                         (?a "Type Alias" font-lock-type-face)
                         (?v "Variable" font-lock-variable-name-face)))))

(add-hook 'go-mod-ts-mode-hook
	  (lambda ()
	    (setq-local tab-width 4)
	    (display-line-numbers-mode t)
	    (lsp-deferred)))
(add-hook 'go-dot-work-mode-hook
	  (lambda ()
	    (setq-local tab-width 4)
	    (display-line-numbers-mode t)
	    (lsp-deferred)))

;; (with-eval-after-load 'projectile
;;   (add-to-list 'projectile-project-root-files "go.mod"))

(with-eval-after-load 'compile
  (add-to-list 'compilation-error-regexp-alist-alist
	       '(gopanic . ("^\t\\([[:alnum:]-_/@\\\\.]+.go\\):\\([0-9]+\\)" 1 2))
	       '(gocompile . ("^\\([[:alnum:]-_/@\\\\.]+.go\\):\\([0-9]+\\)")))
  (add-to-list 'compilation-error-regexp-alist 'gopanic))

(use-package go-template-mode
  :ensure t
  :config
  (with-eval-after-load 'company
    (add-to-list 'company-keywords-alist
		 `(go-template-mode
		   ,@go-template-mode-font-lock--action-words
		   ,@go-template-mode-font-lock--constants
		   ,@go-template-mode-font-lock--predefined-functions)))

  (with-eval-after-load 'markdown-mode
    (add-to-list 'markdown-code-lang-modes
		 '("tpl" . go-template-mode))))

(use-package format-all
  :config
  ;; gof is a shell file, it run gofmt firset, goimports second
  (define-format-all-formatter gof
    (:executable "~/.emacs.d/bin/gof")
    (:install)
    (:languages "Go")
    (:features)
    (:format (format-all--buffer-easy executable)))

  :hook
  (go-ts-mode . (lambda ()
		  (setq-local format-all-formatters
			      '(("Go" goimports))))))

;; Set up before-save hooks to format buffer and add/delete imports.
;; Make sure you don't have other gofmt/goimports hooks enabled.
;; (defun lsp-go-install-save-hooks ()
;;   (add-hook 'before-save-hook #'lsp-format-buffer t t)
;;   (add-hook 'before-save-hook #'lsp-organize-imports t t))
;; (add-hook 'go-mode-hook #'lsp-go-install-save-hooks)
;;(add-hook 'before-save-hook 'gofmt-before-save)


(defvar golangci-lint-cmd "LOG_LEVEL=error golangci-lint run --issues-exit-code=0 --output.text.colors=false --output.text.print-issued-lines=false ./..."
  "Command for `consult-golangci-lint'.")

(defun consult--go-root ()
  "Find go mod root."
  (expand-file-name (string-replace "\n" "" (shell-command-to-string "dirname $(go env GOMOD)"))))

(defmacro with-go-project-root (body)
  `(let ((default-directory (or (consult--go-root)
				default-directory)))
     ,body))

(defun golangci-lint ()
  "Run golangci-lint, and diplay the result by `grep-mode'."
  (interactive)
  (with-go-project-root
   (compile golangci-lint-cmd)))

(defun go-mod-tidy ()
  "Run `go mod tidy by compile'."
  (interactive)
  (with-go-project-root
   (compile "go mod tidy")))

(defvar go-get-history nil)
(defun go-get (pkg)
  "Run `go get PKG' by compile."
  (interactive
   (let ((pkgs (mapcar (lambda (s) (car (split-string s )))
		       (process-lines "go" "list" "-m" "all"))))
     (list (completing-read "go get: "
			    pkgs
			    nil
			    nil
			    nil
			    'go-get-history))))
  (with-go-project-root
   (compile (concat "go get " pkg))))

(defun my-go-packages-go-list ()
  "Return a list of all Go packages, using `go list'."
  (process-lines "go" "list" "-e" "all"))

(defun my-go-import-add (import)
  "Add a new IMPORT to the list of imports, by call lsp.
gopls's doc https://github.com/golang/tools/blob/gopls/v0.24.0/gopls/internal/cmd/usage/execute.hlp.
This command of gopls is not a stable interface: commands may change or disappear without notice.
Not support alias."
  (interactive
   (list
    (replace-regexp-in-string "^[\"']\\|[\"']$" "" (completing-read "Package: " (my-go-packages-go-list)))))
  (save-excursion)
  (when-let ((uri (lsp--buffer-uri)))
    (lsp-request "workspace/executeCommand"
		 `( :command "gopls.add_import"
                    :arguments [( :importPath ,import
				  :uri ,uri)]))))

(defcustom go-tag-add-options "json=omitempty"
  "Add the options per given key. i.e: json=omitempty,hcl=squash")

(defun my-go-tag-add (tags transform)
  "Add field TAGS for struct fields. Require gopls v0.23.0+."
  (interactive
   (list (read-string "Tags to add: " "json")
	 (if current-prefix-arg
             (downcase (replace-regexp-in-string "[-_[:space:]]" ""
						 (completing-read "Transform style: "
								  '("snake_case" "camelCase" "lisp-case"
								    "PascalCase" "Title Case"))))
	   "snakecase")))
  (when-let ((uri (lsp--buffer-uri)))
    (let ((start (if (region-active-p) (region-beginning) (point)))
	  (end (if (region-active-p) (region-end) (point))))
      (lsp-request "workspace/executeCommand"
                   `( :command "gopls.modify_tags"
		      :arguments
		      [( :modification "add"
			 :uri ,uri
			 :range ,(lsp--range (lsp-point-to-position start)
					     (lsp-point-to-position end))
			 :add ,tags
			 :addOptions ,go-tag-add-options
			 :transform ,transform)])))))

(defun my-go-tag-remove (tags)
  "Remove field TAGS for struct fields. Require gopls v0.23.0+"
  (interactive
   (list (read-string "Tags to remove (leave empty to clear all): " "")))
  (when-let ((uri (lsp--buffer-uri)))
    (let* ((start (if (region-active-p) (region-beginning) (point)))
	   (end (if (region-active-p) (region-end) (point)))
	   (args `( :modification "remove"
		    :uri ,uri
		    :range ,(lsp--range (lsp-point-to-position start)
					(lsp-point-to-position end)))))
      (if (string-empty-p tags)
          (setq args (plist-put args :clear t))
        (setq args (plist-put args :remove tags)))
      (lsp-request "workspace/executeCommand"
                   `( :command "gopls.modify_tags"
		      :arguments [,args])))))


(defun my-go--interface-candidates (input &optional workspaces)
  "Get interface from gopls that match INPUT from WORKSPACES.  Require gopls v0.23.0+.
Use interactive/listEnum. see vscode's src for more detail:
    `https://github.com/golang/vscode-go/blob/25f1a1a36d3367aa248242440f9b3a0c2bfe35e6/extension/src/language/form.ts#L151'"
  (let* ((symbols (with-lsp-workspaces (or workspaces (lsp-workspaces))
                    (lsp--send-request
                     (lsp--make-request "interactive/listEnum"
					`(:source "workspaceSymbol"
						  :config (:kinds [11])
						  :query ,input))))))
    (mapcar (lambda (entry) (lsp-get entry :value)) symbols)))

(defun my-go-impl ()
  "Generates method stubs for implementing an interface. Require gopls v0.23.0+."
  (interactive)
  (when-let* ((workspaces (lsp-workspaces))
              (uri (lsp--buffer-uri))
	      (pos (lsp-point-to-position (point)))
              (range (lsp--range pos pos))
	      (comp-fn (lambda (input _predicate _code)
			 (my-go--interface-candidates input workspaces)))
	      (interface (completing-read "Interface: " comp-fn)))
    (lsp-request "workspace/executeCommand"
		 `( :command "gopls.implement_interface"
                    :arguments [( :location ( :uri ,uri :range ,range)
				  :interface ,interface) ]
                    :formAnswers [(:id "interface" :value ,interface)]))))



;; (with-eval-after-load 'projectile
;;   (projectile-register-project-type 'go-mod '("go.mod")
;; 				    :compile "go build ."
;; 				    :test "go test ./..."
;; 				    :run "go run ."
;; 				    :test-suffix "_test.go"))

(add-hook 'go-ts-mode-hook
	  (lambda ()
	    (when (functionp 'consult-dash)
	      (setq-local consult-dash-docsets
			  (append '("Go") consult-dash-docsets)))))


(defun smart-go-run (orig-fun &rest args)
  (if (derived-mode-p 'go-mode)
      (with-go-project-root
       (apply orig-fun args))
    (apply orig-fun args)))
(advice-add 'smart-compile :around #'smart-go-run)

(require 'rmsbolt)

(cl-defun rmsbolt--go-plan9-compile-cmd (&key src-buffer)
  "Process a compile command for go."
  (rmsbolt--with-local-files
   src-buffer
   (let* ((cmd (buffer-local-value 'rmsbolt-command src-buffer))
          (cmd (mapconcat #'identity
                          (list cmd
				"build"
				"-gcflags=-S"
                                "&>" output-filename
                                src-filename)
                          " ")))
     cmd)))

(cl-defun rmsbolt--process-go-plan9-lines (_src-buffer asm-lines)
  (let ((source-linum nil)
        (result nil))
    (dolist (line asm-lines)
      (if (not
	   (string-match (rx bol "\t"
			     (group "0x" (1+ hex))
			     (1+ " ")
			     (group (1+ digit))
			     (1+ " ")
			     "("
			     (group (0+ (not ":"))) ":"
			     (group (1+ digit))
			     ")"
			     (* any) eol)
			 line))
	  ;; just push the var with no linum
	  (push line result)
	;; Grab line numbers
	(unless (string-empty-p (match-string 4 line))
          (setq source-linum
		(string-to-number (match-string 4 line))))
	(when source-linum
          (add-text-properties 0 (length line)
                               `(rmsbolt-src-line ,source-linum) line))
	;; Add line
	(push line result)))
    (nreverse result)))


(add-hook 'go-ts-mode-hook
	  (lambda ()
	    (ignore-errors
	      (setq-local rmsbolt-default-directory
			  (projectile-acquire-root))
	      (setq-local rmsbolt-languages
			  `((go-ts-mode
			     . ,(make-rmsbolt-lang :compile-cmd "go"
						   :supports-asm t
						   :supports-disass t
						   :objdumper nil
						   :compile-cmd-function #'rmsbolt--go-plan9-compile-cmd
						   :process-asm-custom-fn #'rmsbolt--process-go-plan9-lines)))))))



(setq go-tag-args '("-transform" "camelcase" "-add-options" "json=omitempty"))
(require 'company-go-tag)
(add-hook 'go-ts-mode-hook
          (lambda ()
	    (setq-local company-backends
			(cl-adjoin 'company-go-tag company-backends :test #'equal))))

(defconst go-time-format-alist
  '(("yyyy" . "2006")	 ;; long year
    ("yy" . "06")	 ;; year
    ("MM" . "01") ;; zero month
    ("dd" . "02") ;; zero day
    ("HH" . "15") ;; hour
    ("hh" . "03") ;; zero hour 12
    ("mm" . "04") ;; zero minute
    ("ss" . "05") ;; zero second
    ("a" . "PM") ;; pm
    ))

(defun go-format-struct-comment ()
  (interactive)
  (when (region-active-p)
    (let ((start (region-beginning))
	  (end (region-end)))
      (replace-regexp-in-region (rx
				 (group bol (* space) "//" (*? nonl) "\n")
				 (group bol (* any)))
				"\\2\\1"
				start
				end)
      (flush-lines (rx bol (* space) eol)
		   start end))))

(defun convert-to-go-time-format (str &optional not-insert)
  "Convert `STR' to go time format."
  (interactive (list (read-string "Format: " "yyyy-MM-dd HH:mm:ss")))
  (let ((result str))
    (dolist (r go-time-format-alist)
      (setq result (string-replace (car r) (cdr r) result)))
    (unless not-insert
      (insert result))
    result))

(with-eval-after-load 'go-ts-mode
  (define-key go-ts-mode-map (kbd "C-c C-a") #'my-go-import-add)

  (define-key go-ts-mode-map (kbd "s-g t") #'my-go-tag-add)
  (define-key go-ts-mode-map (kbd "s-g T") #'my-go-tag-remove)
  (define-key go-ts-mode-map (kbd "s-g c") #'go-format-struct-comment)

  (define-key go-ts-mode-map (kbd "s-g l") #'golangci-lint)
  (define-key go-mod-ts-mode-map (kbd "s-g l") #'golangci-lint)
  (define-key go-work-ts-mode-map (kbd "s-g l") #'golangci-lint)

  (define-key go-ts-mode-map (kbd "s-g m t") #'go-mod-tidy)
  (define-key go-mod-ts-mode-map (kbd "s-g m t") #'go-mod-tidy)
  (define-key go-work-ts-mode-map (kbd "s-g m t") #'go-mod-tidy)

  (define-key go-ts-mode-map (kbd "s-g g") #'go-get)
  (define-key go-mod-ts-mode-map (kbd "s-g g") #'go-get)
  (define-key go-work-ts-mode-map (kbd "s-g g") #'go-get)

  (define-key go-ts-mode-map (kbd "s-g r") #'go-run)
  (define-key go-ts-mode-map (kbd "s-g s-t") #'convert-to-go-time-format))

(defconst pcmpl-go-commands
  '("build" "clean" "doc" "env" "fix" "fmt"
    "generate" "get" "install" "list" "mod" "work"
    "run" "test" "tool" "version" "vet")
  "List of `go' commands.")

;; go help build | grep "^\s*-" | awk '{print "\""$1"\""}' | uniq
(defconst pcml-go-build-flag
  '("-C" "-a" "-n" "-p"
    "-race" "-msan" "-asan"
    "-cover" "-covermode" "-coverpkg"
    "-v" "-work" "-x" "-asmflags"
    "-buildmode" "-buildvcs" "-compiler"
    "-gccgoflags" "-gcflags" "-installsuffix"
    "-ldflags" "-linkshared" "-mod"
    "-modcacherw" "-modfile" "-overlay"
    "-pgo" "-pkgdir" "-tags"
    "-trimpath" "-toolexec")
  "List of `go build' flag.")

(defun pcomplete/go ()
  "Completion for `go'."
  ;; Completion for the command argument.
  (pcomplete-here* pcmpl-go-commands)

  (let ((option-p (string-prefix-p "-" (symbol-name (symbol-at-point)))))
    (cond
     ((pcomplete-match "mod" 1)
      (pcomplete-here* '("download" "edit" "graph" "init" "tidy" "vendor" "verify" "why")))
     ((pcomplete-match "work" 1)
      (pcomplete-here* '("edit" "init" "vendor" "use" "sync")))
     ((pcomplete-match "build" 1)
      (while (pcomplete-here
	      (completion-table-merge
	       (when option-p
		 `("-o" ,@pcml-go-build-flag))
	       (pcomplete-entries)))))
     ((pcomplete-match "get" 1)
      (while (pcomplete-here
	      (completion-table-merge
	       (when option-p
		 `("-t" "-u" "-v" ,@pcml-go-build-flag))
	       (pcomplete-entries)))))
     ((pcomplete-match "install" 1)
      (while (pcomplete-here
	      (completion-table-merge
	       (when option-p
		 pcml-go-build-flag)
	       (pcomplete-entries)))))
     ((pcomplete-match "run" 1)
      (while (pcomplete-here
	      (completion-table-merge
	       (when option-p
		 pcml-go-build-flag)
	       (pcomplete-entries)))))
     ((pcomplete-match "test" 1)
      (while (pcomplete-here
	      (completion-table-merge
	       (when option-p
		 `("-args" "-c" "-exec" "-json" "-o"
		   "-benchtime"  "-cpu" "-list"
		   "-parallel" "-run" "-short"
		   "-timeout" "-failfast"
		   ,@pcml-go-build-flag))
	       (pcomplete-entries)))))
     ((pcomplete-match "clean" 1)
      (while (pcomplete-here
	      (completion-table-merge
	       (when option-p
		 `("-i" "-n" "-r" "-x" "-cache" "-testcache"
		   "-modcache" "-fuzzcache"
		   ,@pcml-go-build-flag))
	       (pcomplete-entries))))))))

(defun pcomplete/golangci-lint ()
  "Completion for `golangci-lint'."
  (pcomplete-here* '("cache" "completion" "config" "custom" "help" "linters" "run" "version"))
  (when (pcomplete-match "run" 1)
    (pcomplete-here-using-help "golangci-lint run -h")))


(use-package ob-go
  :demand t
  :init
  (with-eval-after-load 'org
    (add-to-list 'org-babel-load-languages
		 '(go . t))))

(use-package topsy
  :init
  (defun topsy--go-beginning-scope ()
    "Return the line moved to top ast parent."
    (when (> (window-start) 1)
      (save-excursion
	(goto-char (window-start))
	(let ((node (treesit-parent-until
		     (treesit-node-at (point))
		     (lambda (p)
		       (string-equal "source_file"
				     (treesit-node-type (treesit-node-parent p)))))))
	  (goto-char (treesit-node-start node))
	  (font-lock-ensure (point) (pos-eol))
	  (buffer-substring (point) (pos-eol))))))

  :config
  (setf (alist-get 'go-ts-mode  topsy-mode-functions) #'topsy--go-beginning-scope)

  (add-hook 'go-ts-mode-hook
	    (lambda ()
	      (setq-local lsp-headerline-breadcrumb-segments '(path-up-to-project file))))

  :hook
  (go-ts-mode . topsy-mode))

(require 'flash-fill)
(defun go-flash-fill-struct-from-previous-line ()
  (interactive)
  (save-excursion
    (beginning-of-line)
    (let ((start-pos (point))
	  (end-pos))
      (forward-line -1)
      (set-mark-command nil)
      (search-forward "}" nil t)
      (forward-line -1)
      (end-of-line)
      (setq end-pos (point))
      (setq mark-active t)
      (save-mark-and-excursion
	(replace-regexp (rx ":" (* any) "," eol) ":" nil start-pos end-pos))
      (flash-fill-region))))
(define-key go-ts-mode-map (kbd "C-c h") #'go-flash-fill-struct-from-previous-line)
(setq-mode-local go-ts-mode
		 flash-fill-processor-maker-list '(flash-fill-make-processor-find-column
						   flash-fill-make-processor-find-column-capitalize
						   flash-fill-make-processor-find-column-downcase
						   flash-fill-make-processor-find-column-upcase
						   flash-fill-make-processor-find-column-camel
						   flash-fill-make-processor-find-column-upper-camel
						   flash-fill-make-processor-find-column-snake
						   flash-fill-make-processor-find-column-upper-snake
						   ;; flash-fill-make-processor-find-substring
						   ))


(provide 'init-go)

;;; init-go.el ends here
