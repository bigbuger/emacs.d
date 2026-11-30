;;; init-z-llm.el --- llm ai setting



;;; Commentary:
;;

;;; Code:

(use-package agent-shell
  :defer nil
  :bind (:map agent-shell-mode-map
              ("RET"              . newline)
	      ("="                . agent-shell-image-scale-increase)
              ("C-c C-c"          . shell-maker-submit)
              ("C-c C-k"          . agent-shell-interrupt)
	      ("C-c C-t"          . agent-shell-open-transcript)
	      ("C-M-p"            . comint-previous-prompt)
	      ("C-M-n"            . comint-next-prompt)
	      ("C-<return>"       . my-find-file-at-point-with-line)
	      ("C-<down-mouse-1>" . my-find-file-at-point-with-line))

  :config
  (setq agent-shell-google-gemini-acp-command '("gemini" "--acp"))
  (setq agent-shell-activity-group-header-label-function
	#'agent-shell-activity-group-tally-label)
  (setq agent-shell-session-restore-verbosity 'full)
  (setq agent-shell-prompt-busy-frames '("▶▷▷" "▷▶▷" "▷▷▶")
	agent-shell-chat--body-indent "   "
	agent-shell-elicitation--indent "    ")

  (setopt agent-shell-show-cost-indicator t
	  agent-shell-persistent-prompt-enabled t
	  agent-shell-file-completion-enabled t
	  agent-shell-command-completion-enabled t)

  (defun my-agent-shell-imenu-index ()
    "Imenu index of agent-shell turns, from prompt text properties."
    (let (entries)
      (dolist (range (agent-shell-prompt-ranges))
	(let* ((beg (map-elt range :input-start))
               (end (min (map-elt range :input-end) (point-max)))
               (text (string-replace "\n" " ⏎ " (string-trim (buffer-substring-no-properties beg end)))))
          (unless (string-empty-p text)
            (push (cons text
                        (copy-marker beg))
                  entries))))
      (nreverse entries)))

  (add-hook 'agent-shell-mode-hook
            (lambda ()
              (setq-local imenu-create-index-function
                          #'my-agent-shell-imenu-index)))


  (defun my-agent-shell-dot-subdir (subdir)
    (let* ((cwd (string-remove-suffix "/" (agent-shell-cwd)))
           (sanitized (replace-regexp-in-string "/" ":" cwd)))
      (expand-file-name subdir (concat "~/.cache/emacs/data/agent-shell/" sanitized))))

  (setopt agent-shell-dot-subdir-function #'my-agent-shell-dot-subdir)

  (setq agent-shell-pi-environment
	(agent-shell-make-environment-variables
	 "PI_OFFLINE" "1"
	 "PI_SKIP_VERSION_CHECK" "1"
	 "PI_TELEMETRY" "0"))

  (defalias 'ag> #'agent-shell-send-dwim)
  (add-to-list 'display-buffer-alist
	       '((major-mode . agent-shell-mode)
		 display-buffer-in-direction
		 (direction . down)))

  ;; Support to display directory in buffer listings.
  (add-hook 'agent-shell-mode-hook
	    (lambda ()
	      (setq list-buffers-directory (expand-file-name default-directory))))

  ;;; 权限选项按键，有些 agent (如 pi) 没有返回 kind，另外默认支持的 kind 不多
  (defcustom my-agent-shell--permission-keys
    '(("\\`No, provide reason"	      . "X")
      ("\\`No\\'"		      . "x")
      ("both directions"              . "b")
      ("reads and writes"             . "b")
      ("\\`Yes, .*for this session"   . "!")
      ("\\`Implement here"            . "i")
      ("\\`Start fresh and implement" . "I")
      ("\\`Export plan"               . "e")
      ("\\`Save for later"            . "l")
      ("\\`Stay in Plan mode"         . "s")

      ;; start with number. just up to 5. I can'n read quick more then 5, I think.
      ("\\`1\\."         . "1")
      ("\\`2\\."         . "2")
      ("\\`3\\."         . "3")
      ("\\`4\\."         . "4")
      ("\\`5\\."         . "5"))
    "Keys for permission options that not match the agent-shell default kind."

    :type '(alist :key-type regexp :value-type string))

  (defun my-agent-shell--quoted-target-to-count (label)
    "Rewrite a single quoted grant target as `1 path'."
    (if (string-match-p "\"[^\"]+\"" label)
	(replace-regexp-in-string "\"[^\"]+\"" "1 path" label t t)
      label))

  (defun my-agent-shell--short-permission-label (name)
    "Compact pi-permission-system's session-option labels."
    (let ((case-fold-search nil))
      (if (string-match "\\`Yes, allow \\(reads and writes\\|reads\\|writes\\|access\\) to .* for this session\\'" name)
          (my-agent-shell--quoted-target-to-count name)
	name)))

  (defun my-agent-shell--permission-advice (orig &rest args)
    "Give every ACP permission option a meaning-based key and a compact label.

pi-acp tags every `select' option `allow_once', so agent-shell hands a
key to the first one only; decide the key from the label instead, and
fall back to agent-shell's own key for any other agent's wording.  Also
unify pi's two label styles (`\"<path>\"' / `N paths') into the latter."
    (let* ((action (apply orig args))
           (opt (plist-get args :acp-option))
           (name (or (map-elt opt 'name) ""))
           (char (or (cdr (seq-find (lambda (rule)
                                      (string-match-p (car rule) name))
                                    my-agent-shell--permission-keys))
                     (map-elt action :char)))
           (label (my-agent-shell--short-permission-label name)))
      (when action
	(when char
          (map-put! action :char char))
        (map-put! action :label (if char (format "%s (%s)" label char) label)))
      action))

  (advice-add 'agent-shell--make-permission-action
              :around #'my-agent-shell--permission-advice)

  ;;; agent-shell: 选项过多/过长时每项一行
  (require 'cl-lib)
  (defcustom my-agent-shell--permission-multiline-min-options 5
    "Split permission options onto separate lines when there are this many.

The diff `View' button counts as an option."
    :type 'integer)

  (defcustom my-agent-shell--permission-multiline-max-width 100
    "Split permission options onto separate lines when the row is wider.

Width is measured in columns (`string-width'), so CJK text counts
double."
    :type 'integer)

  (defun my-agent-shell--permission-dialog-filter (text)
    "Split TEXT's permission option row into one line per option when long."
    (let ((starts
           (cl-loop for i below (length text)
                    when (and (eq (get-text-property i 'button text) 'permission)
                              (or (zerop i)
                                  (not (eq (get-text-property (1- i) 'button text)
                                           'permission))))
                    collect i)))
      (when (cdr starts)
        (let* ((first (car starts))
               (beg (if (string-match "\\(?:\n[^\n]*\\)\\'" (substring text 0 first))
                        (match-beginning 0)
                      0))
               (row (substring text beg
                               (or (string-match "\n" text first)
                                   (length text)))))
          (when (or (>= (length starts) my-agent-shell--permission-multiline-min-options)
                    (> (string-width row)
                       my-agent-shell--permission-multiline-max-width))
            (dolist (start (reverse (cdr starts)))
              (let ((sep (if (eq (aref text (1- start)) ?\s) (1- start) start)))
                (setq text (concat (substring text 0 sep)
                                   "\n    "
                                   (substring text start))))))))
      text))

  (advice-add 'agent-shell--make-tool-call-permission-text
              :filter-return #'my-agent-shell--permission-dialog-filter)

  ;; 把 ```mermaid / ```pele 代码块用 pele 渲染成图，原地盖在块上。
  ;; by deepSeek
  (defvar my-agent-shell-mermaid-image-directory "mermaid"
    "Subdirectory of `my-agent-shell-dot-subdir' holding rendered diagrams.")

  (defun my-agent-shell-mermaid--image-file (source)
    "Return the cache file holding SOURCE's rendered SVG."
    (expand-file-name (concat (secure-hash 'sha1 source) ".svg")
                      (my-agent-shell-dot-subdir
                       my-agent-shell-mermaid-image-directory)))

  (defun my-agent-shell-mermaid--display (buffer range source result)
    "Show RESULT's diagram over RANGE in BUFFER, or leave the source raw."
    (when (and (plist-get result :ok) (buffer-live-p buffer))
      (with-current-buffer buffer
        ;; The body carries a `read-only' text property, which blocks
        ;; property changes too; this runs from a timer, outside the
        ;; `inhibit-read-only' binding agent-shell renders under.
        (let ((inhibit-read-only t)
              (buffer-undo-list t)
              (beg (marker-position (car range)))
              (end (min (marker-position (cdr range)) (point-max))))
          (when (and beg end (< beg end))
            (let* ((file (my-agent-shell-mermaid--image-file source))
                   (width (agent-shell-markdown--image-max-width)))
              (unless (file-exists-p file)
                (make-directory (file-name-directory file) t)
                (write-region (plist-get result :svg) nil file nil 'silent))
              (add-text-properties
               beg end
               (list 'display (create-image file nil nil :max-width width)
                     'agent-shell-markdown-image-width-ratio 'default
                     'agent-shell-markdown-image-window-width
                     (or (agent-shell-markdown--displayed-window-width) 0)))))))))

  (defun my-agent-shell-mermaid-render (context)
    "Render Mermaid fences in the current agent-shell region.
CONTEXT is the alist from `agent-shell-markdown-context'; this runs
from `agent-shell-markdown-render-functions' while the buffer is
narrowed to the streaming region.  Each block keeps its raw text: the
diagram is a `display' text property, so copying the buffer still
yields markup.  An unclosed block is held back via :watermark."
    ;; pele comes from init-markdown's `:vc' pin; without it, show the source.
    (when (require 'pele nil t)
      (let (watermark)
	(dolist (block (map-elt context :source-blocks))
	  (when (member (map-elt block :language) '("mermaid" "pele"))
	    (let* ((range (map-elt block :block))
		   (beg (marker-position (map-elt range :start)))
		   (end (marker-position (map-elt range :end)))
		   (source (map-elt block :body)))
	      (cond
	       ;; Still streaming: stop the built-in passes at the opening
	       ;; fence so the source reaches us intact on the next chunk.
	       ((not (map-elt block :complete))
		(setq watermark (min (or watermark most-positive-fixnum) beg)))
	       ;; Same source already rendered for this block: skip the redraw.
	       ((equal (get-text-property beg 'my-mermaid-source) source))
	       (t
		(add-text-properties
		 beg end (list 'my-mermaid-source source
			       'agent-shell-markdown-frozen t))
		(pele-render-async
		 source
		 (apply-partially #'my-agent-shell-mermaid--display
				  (current-buffer)
				  (cons (map-elt range :start) (map-elt range :end))
				  source)
		 (list :max-width (pele--window-width))))))))
	(when watermark (list (cons :watermark watermark))))))

  (add-hook 'agent-shell-markdown-render-functions
            #'my-agent-shell-mermaid-render)

  )

(use-package agent-shell-ediff
  :load-path "~/.emacs.d/lisp/libs/agent-shell-ediff"
  :after agent-shell
  :custom
  (agent-shell-ediff-quick-quit nil)
  :config
  (agent-shell-ediff-mode 1))

(use-package agent-shell-desktop
  :vc (:url "https://github.com/timfel/agent-shell-desktop.el")
  :after (agent-shell desktop)
  :config
  (agent-shell-desktop-mode 1))

(use-package agent-shell-fork-tree
  :load-path "~/.emacs.d/lisp/libs/agent-shell-fork-tree"
  :hook (agent-shell-mode . agent-shell-fork-tree-mode)
  :bind ("C-c C-f" . agent-shell-fork-tree)

  :custom
  (agent-shell-fork-tree-auto-rebuild nil)
  (agent-shell-fork-tree-message-truncation 80)
  (agent-shell-fork-tree-scan-concurrency 8))

(provide 'init-llm)

;;; init-llm.el ends here
