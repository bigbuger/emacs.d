;;; agent-shell-embark.el --- Embark actions for agent-shell. Writed by Deepseek  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Adds Embark target types and actions to `agent-shell-mode' buffers:
;;
;;   link    open, copy URL, open externally
;;   code    copy the fenced block body
;;   image   open, open externally
;;   table   copy the table's markdown source
;;   turn    copy the prompt, copy the reply as markdown, fork the
;;           session, open the transcript at that turn
;;   diff    open the file a hunk belongs to
;;
;; Enable with `agent-shell-embark-setup' after `embark' and
;; `agent-shell' are loaded.

;;; Code:

(require 'agent-shell)
(require 'embark)
(require 'agent-shell-diff nil t)
(require 'cl-lib)

;;; Target finders

(defun agent-shell-embark--target (type target start end)
  "Return an Embark target of TYPE with TARGET and START..END bounds.
Embark reads a finder result as (TYPE TARGET . BOUNDS)."
  (cons type (cons target (cons start end))))

(defun agent-shell-embark--property-bounds (pos property)
  "Return the (START . END) bounds of PROPERTY at POS."
  (cons (or (previous-single-property-change
             (min (1+ pos) (point-max)) property nil (point-min))
            (point-min))
        (or (next-single-property-change pos property nil (point-max))
            (point-max))))

(defun agent-shell-embark--image-target ()
  "Return the image target at point, when point is on a displayed image."
  (when-let* ((pos (agent-shell-markdown--image-position-at-point))
              (display (get-text-property pos 'display))
              ((eq (car-safe display) 'image))
              (file (image-property display :file))
              (bounds (agent-shell-markdown--image-bounds pos)))
    (agent-shell-embark--target 'agent-shell-image file
                                (car bounds) (cdr bounds))))

(defun agent-shell-embark--link-target ()
  "Return the rendered link target at point, when there is one."
  (when-let* ((url (agent-shell-markdown-link-url-at-point)))
    (let ((bounds (agent-shell-embark--property-bounds
                   (point) 'agent-shell-markdown-url)))
      (agent-shell-embark--target 'agent-shell-link url
                                  (car bounds) (cdr bounds)))))

(defun agent-shell-embark--table-target ()
  "Return the rendered table's markdown source at point, when there is one."
  (when-let* ((table (agent-shell-markdown-table-at (point)))
              (source (map-elt table :source))
              (start (map-elt table :start))
              (end (map-elt table :end)))
    (agent-shell-embark--target 'agent-shell-table source start end)))

(defun agent-shell-embark--source-block-header-p ()
  "Return non-nil when point is on a rendered source block's label."
  (or (get-text-property (point) 'agent-shell-markdown-source-block-copy)
      (let ((face (get-text-property (point) 'face)))
        (memq 'agent-shell-markdown-source-block-language
              (if (listp face) face (list face))))))

(defun agent-shell-embark--code-data ()
  "Return (BODY . (START . END)) for the rendered code block at point."
  (or (when-let* ((body (agent-shell-markdown-source-block-at-point)))
        (let ((bounds (agent-shell-embark--property-bounds
                       (point) 'agent-shell-markdown-source-block-body)))
          (cons body bounds)))
      ;; The language label is not part of the body, but it sits on the
      ;; same block; find the body that follows it.
      (when (agent-shell-embark--source-block-header-p)
        (when-let* ((start (next-single-property-change
                            (point) 'agent-shell-markdown-source-block-body))
                    ((get-text-property start 'agent-shell-markdown-source-block-body)))
          (let ((end (or (next-single-property-change
                          start 'agent-shell-markdown-source-block-body)
                         (point-max))))
            (cons (buffer-substring-no-properties start end)
                  (cons start end)))))))

(defun agent-shell-embark--code-target ()
  "Return the rendered code block target at point, when there is one."
  (when-let* ((data (agent-shell-embark--code-data)))
    (agent-shell-embark--target 'agent-shell-code (car data)
                                (cadr data) (cddr data))))

(defun agent-shell-embark-target ()
  "Return the specific agent-shell target at point, if any.
Registered with `embark-target-finders'."
  (cond
   ((derived-mode-p 'agent-shell-diff-mode)
    (when-let* ((target (agent-shell-diff--target-at-point))
                (file (map-elt target :file)))
      (agent-shell-embark--target 'agent-shell-diff file
                                  (line-beginning-position)
                                  (line-end-position))))
   ((derived-mode-p 'agent-shell-mode)
    (or (agent-shell-embark--image-target)
        (agent-shell-embark--link-target)
        (agent-shell-embark--table-target)
        (agent-shell-embark--code-target)))))

(defun agent-shell-embark--turn-index (position)
  "Return the index of the prompt turn containing POSITION, or nil."
  (cl-position-if (lambda (range)
                    (<= (map-elt range :prompt-start) position))
                  (agent-shell-prompt-ranges)
                  :from-end t))

(defun agent-shell-embark--turn-target ()
  "Return the current prompt turn at point, if any.
Registered last with `embark-target-finders', so it only wins when no
more specific target was found."
  (when (derived-mode-p 'agent-shell-mode)
    (when-let* ((ranges (agent-shell-prompt-ranges))
                (index (agent-shell-embark--turn-index (point)))
                (range (nth index ranges)))
      (let ((input-start (map-elt range :input-start))
            (input-end (map-elt range :input-end)))
        (when (and input-start input-end (< input-start input-end))
          (let ((text (string-trim
                       (buffer-substring-no-properties input-start input-end))))
            (unless (string-empty-p text)
              (agent-shell-embark--target
               'agent-shell-turn text
               (map-elt range :prompt-start)
               (if (< (1+ index) (length ranges))
                   (map-elt (nth (1+ index) ranges) :prompt-start)
                 (point-max))))))))))


;;; Link actions

(defun agent-shell-embark-open-link (target)
  "Open TARGET, a rendered link, inside Emacs."
  (with-current-buffer (embark--target-buffer)
    (agent-shell-markdown--open-link target)))

(defun agent-shell-embark-open-external (target)
  "Open TARGET, a link or file, with the operating system."
  (with-current-buffer (embark--target-buffer)
    (let* ((parsed (agent-shell-markdown--parse-local-link target))
           (file (map-elt parsed :file)))
      (cond
       ((and file (file-exists-p file))
        (agent-shell-markdown--open-externally file))
       ((string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*://" target)
        (browse-url target))
       (t (browse-url-of-file (expand-file-name target)))))))

;;; Image actions
(defun agent-shell-embark--image-position (file)
  "Return the first position in the current buffer displaying FILE."
  (save-excursion
    (goto-char (point-min))
    (catch 'found
      (let ((pos (point-min)))
        (while (< pos (point-max))
          (let ((display (get-text-property pos 'display)))
            (when (and (eq (car-safe display) 'image)
                       (equal (image-property display :file) file))
              (throw 'found pos)))
          (setq pos (or (next-single-property-change
                         pos 'display nil (point-max))
                        (point-max))))))))

(defun agent-shell-embark-open-image (target)
  "Open TARGET, an image file, inside Emacs."
  (agent-shell-markdown-visit-file :file target))

(defun agent-shell-embark--image-source (target)
  "Return the Mermaid source behind the image TARGET, when there is one."
  (with-current-buffer (embark--target-buffer)
    (when-let* ((pos (agent-shell-embark--image-position target)))
      (get-text-property pos 'mermaid-source))))

(defun agent-shell-embark-copy-image (target)
  "Copy the Mermaid source behind TARGET, else its image file path."
  (let ((source (agent-shell-embark--image-source target)))
    (if source
        (progn
          (kill-new source)
          (message "Copied Mermaid source"))
      (kill-new target)
      (message "Copied image path"))))

;;; Table action

(defun agent-shell-embark-copy-table-as-markdown (source)
  "Copy table SOURCE, the target's markdown, to the kill ring.
Unlike `agent-shell-copy-as-markdown' this does not go through the
region: the active table cell's overlay splits the region, which
would make the renderer fall back to the visible table."
  (kill-new (substring-no-properties source))
  (message "Copied as markdown"))

;;; Turn actions

(defun agent-shell-embark-copy-last-output (_target)
  "Copy the last agent output in the target buffer."
  (with-current-buffer (embark--target-buffer)
    (agent-shell-copy-last-output)))

(defun agent-shell-embark-fork (_target)
  "Fork the session of the target buffer."
  (with-current-buffer (embark--target-buffer)
    (agent-shell-fork)))

(defun agent-shell-embark--transcript-turn-position (target)
  "Return the position of TARGET's `## User' heading in the transcript."
  (let ((needle (car (split-string target "\n" t))))
    (goto-char (point-min))
    (catch 'found
      (while (re-search-forward "## User (" nil t)
        (let ((heading (match-beginning 0))
              (prompt (save-excursion
                        (forward-line 1)
                        (while (and (not (eobp)) (looking-at "^[ \t]*$"))
                          (forward-line 1))
                        (point))))
          (when (save-excursion
                  (goto-char prompt)
                  (looking-at (concat "\\(?:> \\)?[ \t]*"
                                      (regexp-quote needle))))
            (throw 'found heading)))))))

(defun agent-shell-embark-open-transcript (target)
  "Open the transcript at TARGET's turn section."
  (with-current-buffer (embark--target-buffer)
    (agent-shell-open-transcript)
    (let ((position (agent-shell-embark--transcript-turn-position target)))
      (unless position
        (user-error "Turn not found in transcript"))
      (goto-char position))))

;;; Diff action

(defun agent-shell-embark-open-diff-file (target)
  "Open TARGET, the file a diff hunk belongs to."
  (agent-shell-markdown-visit-file :file target))

;;; Action keymaps

(defvar-keymap agent-shell-embark-link-map
  :doc "Embark actions for an agent-shell link."
  :parent embark-general-map
  "m" #'agent-shell-copy-as-markdown
  "RET" #'agent-shell-embark-open-link
  "x" #'agent-shell-embark-open-external)

;; `defvar-keymap' keeps an existing keymap on reload; drop the obsolete
;; xref binding explicitly.
(keymap-unset agent-shell-embark-link-map "d")

(defvar-keymap agent-shell-embark-code-map
  :doc "Embark actions for an agent-shell code block."
  :parent embark-general-map
  "m" #'agent-shell-copy-as-markdown
  "RET" #'embark-copy-as-kill)

(defvar-keymap agent-shell-embark-table-map
  :doc "Embark actions for an agent-shell table."
  :parent embark-general-map
  "m" #'agent-shell-embark-copy-table-as-markdown
  "RET" #'embark-copy-as-kill)

(defvar-keymap agent-shell-embark-image-map
  :doc "Embark actions for an agent-shell image."
  :parent embark-general-map
  "m" #'agent-shell-copy-as-markdown
  "RET" #'agent-shell-embark-open-image
  "w" #'agent-shell-embark-copy-image
  "x" #'agent-shell-embark-open-external)

(defvar-keymap agent-shell-embark-turn-map
  :doc "Embark actions for an agent-shell turn."
  "RET" #'agent-shell-embark-open-transcript
  "t" #'agent-shell-embark-open-transcript
  "f" #'agent-shell-embark-fork
  "l" #'agent-shell-embark-copy-last-output
  "m" #'agent-shell-copy-as-markdown)

(defvar-keymap agent-shell-embark-diff-map
  :doc "Embark actions for an agent-shell diff hunk."
  :parent embark-general-map
  "m" #'agent-shell-copy-as-markdown
  "RET" #'agent-shell-embark-open-diff-file
  "o" #'agent-shell-embark-open-diff-file)

(add-to-list 'embark-keymap-alist '(agent-shell-link . agent-shell-embark-link-map))
(add-to-list 'embark-keymap-alist '(agent-shell-code . agent-shell-embark-code-map))
(add-to-list 'embark-keymap-alist '(agent-shell-table . agent-shell-embark-table-map))
(add-to-list 'embark-keymap-alist '(agent-shell-image . agent-shell-embark-image-map))
(add-to-list 'embark-keymap-alist '(agent-shell-turn . agent-shell-embark-turn-map))
(add-to-list 'embark-keymap-alist '(agent-shell-diff . agent-shell-embark-diff-map))

(add-to-list 'embark-around-action-hooks
             '(agent-shell-copy-as-markdown embark--mark-target))

;;;###autoload
(defun agent-shell-embark--add-finder (finder)
  "Add FINDER after Embark's finest-grained finders."
  (unless (memq finder embark-target-finders)
    (let* ((anchors '(embark-target-active-region
                      embark-target-identifier-at-point))
           (positions (seq-keep (lambda (anchor)
                                  (seq-position embark-target-finders anchor))
                                anchors))
           (pos (and positions (apply #'max positions))))
      (if pos
          (push finder (cdr (nthcdr pos embark-target-finders)))
        (push finder embark-target-finders)))))

;;;###autoload
(defun agent-shell-embark-setup ()
  "Install agent-shell targets and actions into Embark."
  (interactive)
  (agent-shell-embark--add-finder #'agent-shell-embark-target)
  (add-to-list 'embark-target-finders #'agent-shell-embark--turn-target t))

;;;###autoload
(defun agent-shell-embark-disable ()
  "Remove agent-shell targets and actions from Embark."
  (interactive)
  (setq embark-target-finders
        (seq-difference embark-target-finders
                        '(agent-shell-embark-target
                          agent-shell-embark--turn-target))))

(provide 'agent-shell-embark)

;;; agent-shell-embark.el ends here
