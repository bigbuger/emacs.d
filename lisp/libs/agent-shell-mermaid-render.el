;;; agent-shell-mermaid-render.el --- agent-shell mermaid render. Display mermaid code block as svg image, via `pele'. Write by deepSeek.  -*- lexical-binding: t; -*-

;;; Commentary:
;;

(require 'agent-shell)
(require 'pele)

(declare-function cursor-sensor-mode "cursor-sensor" (&optional arg))

;;; Code:

(defvar agent-shell-mermaid-image-directory "mermaid"
  "Subdirectory of `agent-shell--dot-subdir' holding rendered diagrams.")

(defun agent-shell-mermaid--image-file (source)
  "Return the cache file holding SOURCE's rendered SVG."
  (expand-file-name (concat (secure-hash 'sha1 source) ".svg")
                    (agent-shell--dot-subdir
                     agent-shell-mermaid-image-directory)))

(define-icon agent-shell-mermaid-failure nil
  '((emoji "⚠️") (symbol "⚠") (text "[!]"))
  "Mark before a Mermaid block that failed to render."
  :version "29.1")

(defun agent-shell-mermaid--header-range (beg end)
  "Return the opening fence line of a block BEG..END as (START . END).
BEG sits on the newline of the blank line before the fence, so any
leading newlines are skipped.  Return nil when there is no header."
  (when (and beg end (< beg end))
    (save-excursion
      (goto-char beg)
      (skip-chars-forward "\n" end)
      (when (< (point) end)
        (cons (point) (line-end-position))))))

(defun agent-shell-mermaid--help-echo-text (text)
  "Return TEXT quoted so that `help-echo' shows it as written.
Emacs passes `help-echo' through `substitute-command-keys' before
showing it, which reads `\\[' as a key reference and turns quotes into
curved ones; a `\\=' before each backslash, backquote and apostrophe
makes it copy them literally."
  (replace-regexp-in-string "[\\`']" "\\\\=\\&" text))

(defun agent-shell-mermaid--failure-help-echo (failure)
  "Return the `help-echo' of a Mermaid block whose render FAILED.
FAILURE is the result plist `pele-render-async' passed to its callback.
The text names the failing render, gives the source position when pele
reports one, and then the error message."
  (let* ((err (plist-get failure :error))
         (message (plist-get err :message))
         (line (plist-get err :line))
         (column (plist-get err :column))
         (place (cond ((and (integerp line) (> line 0))
                       (format " (line %d%s)" line
                               (if (and (integerp column) (> column 0))
                                   (format ", column %d" column)
                                 "")))
                      ((and (integerp column) (> column 0))
                       (format " (column %d)" column))
                      (t ""))))
    (agent-shell-mermaid--help-echo-text
     (concat "Mermaid render failed" place ": "
             (if (and (stringp message) (not (string-empty-p message)))
                 message
               "unknown error")))))

(defun agent-shell-mermaid--failure-cursor-sensor (window old-pos direction)
  "Show a failed diagram's error in the echo area on cursor entry.
WINDOW is the window whose cursor moved, OLD-POS its previous point,
and DIRECTION is `entered' or `left'; only `entered' shows the message."
  (ignore window old-pos)
  (when (eq direction 'entered)
    (when-let* ((failure (get-text-property (point) 'agent-shell-mermaid-failure)))
      (let ((message-log-max nil))
        (message "%s" (substitute-command-keys
                       (agent-shell-mermaid--failure-help-echo failure)))))))

(defun agent-shell-mermaid--clear-failure (beg end)
  "Remove the Mermaid failure recorded over BEG..END, if any.
Delete the warning overlay and the failure, `help-echo', `mouse-face'
and `cursor-sensor-functions' properties that `--show-failure' added."
  (when (and beg end (< beg end))
    (let ((inhibit-read-only t))
      (with-silent-modifications
        (let* ((header (agent-shell-mermaid--header-range beg end))
               (overlays (append
                          (overlays-in (max (point-min) (1- beg))
                                       (min (point-max) (1+ end)))
                          (and header (overlays-at (car header))))))
          (dolist (ov overlays)
            (when (and (overlay-buffer ov)
                       (overlay-get ov 'agent-shell-mermaid-failure))
              (delete-overlay ov))))
        (let ((pos beg))
          (while (< pos end)
            (let ((next (or (next-single-property-change
                             pos 'agent-shell-mermaid-failure nil end)
                            end)))
              (when (get-text-property pos 'agent-shell-mermaid-failure)
                (remove-text-properties
                 pos next '(agent-shell-mermaid-failure nil
                            help-echo nil
                            mouse-face nil
                            cursor-sensor-functions nil)))
              (setq pos next))))))))

(defun agent-shell-mermaid--clear-all-failures ()
  "Remove Mermaid failure marks and warning overlays from every buffer."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (when (and (> (point-max) (point-min))
                   (text-property-not-all (point-min) (point-max)
                                          'agent-shell-mermaid-failure nil))
          (agent-shell-mermaid--clear-failure (point-min) (point-max)))))))

(defun agent-shell-mermaid--show-failure (buffer beg end failure)
  "Record FAILURE on BUFFER's block BEG..END and mark its top line.
FAILURE is the result plist `pele-render-async' passed to its callback.
Its error is stored in the `agent-shell-mermaid-failure' text property
and shown as the `help-echo' and on cursor entry.  A warning icon at
the start of the opening fence line warns in the buffer; being an
overlay, it is not part of the copied text.  Any image laid over the
block by an earlier success is removed, so the source stays visible and
unfrozen for agent-shell's own code-block styling."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (beg (if (markerp beg) (marker-position beg) beg))
            (end (if (markerp end) (marker-position end) end)))
        (when (and beg end (<= (point-min) beg) (< beg end) (<= end (point-max)))
          (agent-shell-mermaid--clear-failure beg end)
          (when-let* ((header (agent-shell-mermaid--header-range beg end)))
            (let ((help-echo (agent-shell-mermaid--failure-help-echo failure)))
              (with-silent-modifications
                (remove-text-properties
                 beg end '(display nil keymap nil pointer nil mouse-face nil
                           help-echo nil
                           agent-shell-markdown-image-width-ratio nil
                           agent-shell-markdown-image-window-width nil
                           agent-shell-markdown-frozen nil))
                (add-text-properties
                 (car header) (cdr header)
                 (list 'agent-shell-mermaid-failure failure
                       'help-echo help-echo
                       'mouse-face 'highlight
                       'cursor-sensor-functions
                       '(agent-shell-mermaid--failure-cursor-sensor))))
              (when (fboundp 'cursor-sensor-mode)
                (unless (bound-and-true-p cursor-sensor-mode)
                  (cursor-sensor-mode 1)))
              ;; Log the error once; cursor entry echoes it without logging.
              (let ((inhibit-message t))
                (message "%s" (substitute-command-keys help-echo)))
              (let ((ov (make-overlay (car header) (cdr header))))
                (overlay-put ov 'agent-shell-mermaid-failure t)
                (overlay-put ov 'evaporate t)
                (overlay-put ov 'help-echo help-echo)
                (overlay-put ov 'before-string
                             (concat (propertize
                                      (icon-string
                                       'agent-shell-mermaid-failure)
                                      'help-echo help-echo)
                                     " "))))))))))

(defun agent-shell-mermaid--display (buffer range source result)
  "Show RESULT's diagram over RANGE in BUFFER, or mark a failed render."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      ;; The body carries a `read-only' text property, which blocks
      ;; property changes too; this runs from a timer, outside the
      ;; `inhibit-read-only' binding agent-shell renders under.
      (let ((inhibit-read-only t)
            (buffer-undo-list t)
            (beg (marker-position (car range)))
            (end (min (marker-position (cdr range)) (point-max))))
        (when (and beg end (< beg end))
          (if (not (plist-get result :ok))
              (agent-shell-mermaid--show-failure buffer beg end result)
            (agent-shell-mermaid--clear-failure beg end)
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
                       'agent-shell-markdown-frozen t
                       'agent-shell-markdown-image-width-ratio 'default
                       'agent-shell-markdown-image-window-width
                       (or (agent-shell-markdown--displayed-window-width) 0)))))))))))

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
	      (agent-shell-mermaid--clear-failure beg end)
	      ;; A previous success froze this block; unfreeze it so the
	      ;; source is styled while the new rendering is in flight and
	      ;; stays highlighted if that rendering fails.
	      (remove-text-properties beg end '(agent-shell-markdown-frozen nil))
	      (add-text-properties beg end (list 'mermaid-source source))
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
      (agent-shell-mermaid-render-disable)
    (agent-shell-mermaid-render-enable)))
 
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
  (remove-hook 'agent-shell-markdown-render-functions #'agent-shell-mermaid-render)
  (agent-shell-mermaid--clear-all-failures))

(provide 'agent-shell-mermaid-render)

;;; agent-shell-mermaid-render.el ends here
