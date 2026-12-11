;;; init-databaseclient.el --- database client setting
;;;###autoload

;;; Commentary:
;;

;;; Code:


(use-package sql
  :defer t
  :init
  (custom-set-variables
   '(sql-mysql-login-params '(server databases port user password)))
  :init
  (setq lsp-sqls-workspace-config-path nil)
  ;; :hook
  ;; (sql-mode . lsp)
  )

(use-package sqlformat
  :ensure t)

(add-to-list 'load-path "~/.emacs.d/lisp/libs/clutch")
(add-to-list 'load-path "~/.emacs.d/lisp/libs/mysql.el")   ; only for :backend mysql
(add-to-list 'load-path "~/.emacs.d/lisp/libs/mongodb.el") ; only for :backend mongodb
(add-to-list 'load-path "~/.emacs.d/lisp/libs/redis.el")   ; only for :backend redis
(require 'clutch)
(unbind-key "TAB" clutch-mode-map)
(define-key clutch-result-mode-map (kbd "y") #'clutch-result-copy-pending-sql)
(define-key clutch-result-mode-map (kbd "e") #'clutch-result-edit-cell)
(define-key clutch-result-mode-map (kbd "E") #'clutch-result-export)

(transient-append-suffix 'clutch-result-copy-dispatch "u"
  '("y" "Pending sql" clutch-result-copy-pending-sql))

(with-eval-after-load 'flycheck
  (defun flycheck-parse-sqlfluff (output checker buffer)
    "Parse SQLFluff JSON output (nested by file) into Flycheck errors.
Output example:`
[
  {
    \"filepath\": \"test.sql\",
    \"violations\": [
      {
        \"start_line_no\": 3,
        \"start_line_pos\": 1,
        \"code\": \"PRS\",
        \"description\": \"Line 3, Position 1: Found unparsable section: 'where b=1'\",
        \"name\": \"\",
        \"warning\": false,
        \"start_file_pos\": 28,
        \"end_line_no\": 3,
        \"end_line_pos\": 10,
        \"end_file_pos\": 37
      }
    ],
    \"statistics\": {
      \"source_chars\": 39,
      \"templated_chars\": 39,
      \"segments\": 45,
      \"raw_segments\": 28
    },
    \"timings\": {
      \"templating\": 0.0018279999999999963,
      \"lexing\": 0.000623874999999996,
      \"parsing\": 0.006174459000000021,
      \"linting\": 0.0002551249999999672
    }
  }
]
'
"
    (flatten-list
     (mapcar
      (lambda (node)
	(mapcar
	 (lambda (item)
           (flycheck-error-new-at
            (gethash "start_line_no" item)
            (gethash "start_line_pos" item)
            'error
            (gethash "description" item)
            :id (gethash "code" item)
            :end-line (gethash "end_line_no" item)
            :end-column (gethash "end_line_pos" item)
            :checker checker
            :buffer buffer))
	 (gethash "violations" node)))
      (json-parse-string output))))

  (defvar sql-product->sqlfluff-dialect
    '((mysql       . "mysql")
      (postgresql  . "postgres")
      (sqlite      . "sqlite")
      (oracle      . "oracle")
      (db2         . "db2")
      (ansi        . "ansi")
      (duckdb      . "duckdb"))
    "Map Emacs `sql-product' symbols to SQLFluff dialect names.")

  (defun sqlfluff-dialect-for-buffer ()
    "Return the SQLFluff dialect string for the current buffer's `sql-product'."
    (let ((product (or sql-product 'ansi)))  ; 默认回退到 ansi
      (or (cdr (assq product sql-product->sqlfluff-dialect))
          "ansi")))

  (flycheck-define-checker sql-sqlfluff
    "A MySQL SQL checker using sqlfluff."
    :command ("sqlfluff" "lint" "--dialect" (eval (sqlfluff-dialect-for-buffer)) "--format" "json" "--exclude-rules" "all" "-")
    :standard-input t
    :error-parser flycheck-parse-sqlfluff
    :modes (sql-mode clutch-mode))

  (add-to-list 'flycheck-checkers 'sql-sqlfluff))

(defun align-sql-insert-values ()
  (interactive)
  (align-regexp (region-beginning) (region-end)
		"\\s-*\\(\\s\".*?\\s\"\\|NULL\\|[0-9]+\\|`.*?`\\|[a-zA-Z0-9_]+\\)\\(\\s-*,\\s-*\\)"
		-2 1 t))

(with-eval-after-load 'sql
  (add-to-list 'sql-product-alist
	       '(duckdb
		 :name "duckdb"
		 :font-lock sql-mode-ansi-font-lock-keywords
		 :statement sql-ansi-statement-starters)))

(use-package ob-duckdb
  :ensure t
  :after org
  :custom
  ;; Limit output to prevent Emacs freezing on large results
  (org-babel-duckdb-max-rows 200000)

  ;; Show progress for async queries
  (org-babel-duckdb-show-progress t)
  (org-babel-duckdb-progress-display 'minibuffer) ; or 'popup

  ;; Auto-show queue when multiple async queries pending
  (org-babel-duckdb-queue-display 'auto) ; or 'manual
  (org-babel-duckdb-queue-position 'bottom) ; or 'side

  :config

  (defun fix-ob-duckdb-header (result)
    "fix duckdb table `RESULT' hline."
    (if (consp result)
	`(,(car result)
	  hline
	  ,@(cdr result))
      result))
  (advice-add 'org-babel-duckdb-table-or-scalar :filter-return #'fix-ob-duckdb-header)
  
  (org-babel-do-load-languages
   'org-babel-load-languages
   (append org-babel-load-languages '((duckdb . t)))))

(provide 'init-databaseclient)

;;; init-databaseclient.el ends here
