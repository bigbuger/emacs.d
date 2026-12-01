;;; agent-shell-mermaid-render.el --- agent-shell mermaid render. Display mermaid code block as svg image, via `pele'. Write by deepSeek.  -*- lexical-binding: t; -*-

;;; Commentary:
;;

(require 'agent-shell)
(require 'pele)

;;; Code:

(defvar agent-shell-mermaid-image-directory "mermaid"
  "Subdirectory of `agent-shell--dot-subdir' holding rendered diagrams.")

(defun agent-shell-mermaid--image-file (source)
  "Return the cache file holding SOURCE's rendered SVG."
  (expand-file-name (concat (secure-hash 'sha1 source) ".svg")
                    (agent-shell--dot-subdir
                     agent-shell-mermaid-image-directory)))

(defun agent-shell-mermaid--display (buffer range source result)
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
          (let* ((file (agent-shell-mermaid--image-file source))
                 (width (agent-shell-markdown--image-max-width)))
            (unless (file-exists-p file)
              (make-directory (file-name-directory file) t)
              (write-region (plist-get result :svg) nil file nil 'silent))
            (let* ((open-action
                    (lambda ()
                      (interactive)
                      ;; A deleted cache file would have `find-file' visit a
                      ;; brand-new empty buffer; refuse instead.
                      (if (file-readable-p file)
                          (agent-shell-markdown-visit-file :file file)
                        (user-error "Diagram file missing: %s" file))))
                   (open-map (agent-shell-markdown--make-ret-binding-map
                              open-action)))
              (add-text-properties
               beg end
               (list 'display (create-image file nil nil :max-width width)
                     'keymap open-map
                     'help-echo "Open image"
                     'pointer 'hand
                     'agent-shell-markdown-image-width-ratio 'default
                     'agent-shell-markdown-image-window-width
                     (or (agent-shell-markdown--displayed-window-width) 0))))))))))

;;;###autoload
(defun agent-shell-mermaid-render (context)
  "Render Mermaid fences in the current `agent-shell' region.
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
	     ((equal (get-text-property beg 'mermaid-source) source))
	     (t
	      (add-text-properties
	       beg end (list 'mermaid-source source
			     'agent-shell-markdown-frozen t))
	      (pele-render-async
	       source
	       (apply-partially #'agent-shell-mermaid--display
				(current-buffer)
				(cons (map-elt range :start) (map-elt range :end))
				source)
	       (list :max-width (pele--window-width))))))))
      (when watermark (list (cons :watermark watermark))))))

;;;###autoload
(defun agent-shell-mermaid-render-toggle ()
  "Toggle mermaid render in `agent-shell'."
  (interactive)
  (if (memq #'agent-shell-mermaid-render agent-shell-markdown-render-functions)
      (remove-hook 'agent-shell-markdown-render-functions #'agent-shell-mermaid-render)
    (add-hook 'agent-shell-markdown-render-functions #'agent-shell-mermaid-render)))
 
;;;###autoload
(defun agent-shell-mermaid-render-enable ()
  "Enable mermaid render in `agent-shell'."
  (interactive)
  (unless (memq #'agent-shell-mermaid-render agent-shell-markdown-render-functions)
    (add-hook 'agent-shell-markdown-render-functions #'agent-shell-mermaid-render)))

;;;###autoload
(defun agent-shell-mermaid-render-disable ()
  "Disable mermaid render in `agent-shell'."
  (interactive)
  (when (memq #'agent-shell-mermaid-render agent-shell-markdown-render-functions)
    (remove-hook 'agent-shell-markdown-render-functions #'agent-shell-mermaid-render)))

(provide 'agent-shell-mermaid-render)

;;; agent-shell-mermaid-render.el ends here
