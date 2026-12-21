;;; tldr-capf.el --- Complete shell command by tldr.  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  bigbuger

;; This file is NOT part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;;; Code:


(defgroup tldr-capf nil "Group of tldr capf.")

(defcustom tldr-capf-options-style
  'long
  "Style of tldr options."
  :group 'tldr-capf
  :type '(choice
          (const :tag "long" long)
          (const :tag "short" short)))

(defcustom tldr-capf-tldr-command
  "tldr --raw"
  "Command of tldr with args.  Must return raw markdonw format."
  :group 'tldr-capf
  :type '(string))

(defconst tldr-options-regex
  (rx (: "{{[" (group (*? any)) "|" (group (*? any)) "]}}")))

(defconst tldr-placeholder-regex
  (rx (: "{{" (group (*? (not (or "[" "}")))) "}}")))

(defun tldr-commands (cmd)
  "Parse tldr `CMD' result, and return a commands collections with doc annotation pairs."
  (when (executable-find "tldr")
    (let* ((raw (shell-command-to-string (concat tldr-capf-tldr-command " " cmd)))
	   (items (cdr (split-string raw "^-" t "[ \f\t\n\r\v]+"))))
      (mapcar (lambda (item)
		(let* ((sp (split-string item "`" t "[ \f\t\n\r\v:：]+"))
		       (cmd (cadr sp))
		       (annotation (car sp))
		       (option-group (pcase tldr-capf-options-style
				       ('long "\\2")
				       (_ "\\1"))))
		  (setq cmd (replace-regexp-in-string tldr-options-regex option-group cmd))
		  (cons cmd annotation)))
	      items))))


(defun tldr-capf ()
  "Capf of shell command by tldr."
  (let* ((bds (bounds-of-thing-at-point 'word))
         (start (car bds))
         (end (cdr bds))
	 (word (buffer-substring-no-properties start end)))
    (let ((cmds (tldr-commands word)))
      (list start end (mapcar #'car cmds)
	    :exclusive 'no

	    :exit-function
	    (lambda (str _status)
	      (when (functionp 'yas-expand-snippet)
		(let* ((start
			(if (bound-and-true-p company-candidates)
			    ;; company-capf call `completion-at-point-functions' twice, and in 2nd, can not bound word
			    ;; I don't know why. Just make it happy
			    (- company-point (length company-prefix))
			  start))
		       (yas-wrap-around-region nil)
		       (yas-indent-line 'none)
		       (yas-also-auto-indent-first-line nil)
		       (snippet (concat
				 (string-trim (replace-regexp-in-string
					       tldr-placeholder-regex
					       (lambda (match)
						 (save-match-data
						   (let ((s (match-string-no-properties 1 match)))
						     (format "${%s}"
							     (if (string-search "|" s)
								 (format "$$(yas-choose-value '(%s))"
								(string-join (mapcar (lambda (c) (format "\"%s\"" c))
										     (split-string s "|"))
									     " "))
							s)))))
					       str))
				 (when (and (minibufferp) (>= (point) (point-max))) " ") ;; add space at end, if not, yasnippet will add an newline at end. Ugly
				 "$0")))
		  (yas-expand-snippet snippet start (point)))))

	    :annotation-function
	    (lambda (cand)
	      (when-let* ((annotation (cdr (assoc cand cmds))))
		(propertize (concat "   " annotation) 'face font-lock-comment-face)))))))

(defun tldr-complete ()
  "Complete shell command by tldr."
  (interactive)
  (let ((completion-at-point-functions
	 #'tldr-capf))
    (completion-at-point)))

(defun company-tldr ()
  "Complete shell command by tldr."
  (interactive)
  (let ((completion-at-point-functions #'tldr-capf))
    (call-interactively #'company-capf)))

(provide 'tldr-capf)

;;; tldr-capf.el ends here
