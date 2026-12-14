;;; -*- lexical-binding: t -*-
;;--------------------------------------------------------------------
;; Emacs SQL client `ejc-sql'.
;;
(straight-use-package
 '(cider :type git :host github
         :repo "clojure-emacs/cider" :branch "master"))
(straight-use-package
 '(clomacs :type git :host github
           :repo "clojure-emacs/clomacs" :branch "master"))

(pcase system-type
  ('windows-nt
   (straight-use-package
    '(ejc-sql :type git :host github
              :repo "kostafey/ejc-sql" :branch "master")))
  ('gnu/linux
   (straight-use-package
    '(ejc-sql :type git :host nil
              :repo "git@github.com:kostafey/ejc-sql.git"
              :branch "master"))))

;; ejc-sql loads on first use, through its autoloads: `ejc-sql-mode' from
;; the `sql-mode' and `org-mode' hooks below, or `M-x ejc-connect'.

(setq nrepl-sync-request-timeout 60)
(setq clomacs-httpd-default-port 8090) ; Use a port other than 8080.
;; Allow use any CIDER nREPL not only library dedicated nREPL
;; (setq clomacs-allow-other-repl t)

;; Show results of SQL snippets evaluation in `org-mode'
;; in dedicated buffer.
(setq ejc-org-mode-show-results nil)
(setq ejc-complete-on-dot t)                  ; Complete on the dot pressed.
(setq ejc-result-table-impl 'ejc-result-mode) ; Set major-mode for results.
;; (setq ejc-result-table-impl 'orgtbl-mode)  ; Default major-mode for results.

(defun k/sql-mode-hook ()
  (ejc-sql-mode t))

(add-hook 'sql-mode-hook 'k/sql-mode-hook)

(defvar k/ejc-org-mode-keymap nil
  "`ejc-sql-mode-keymap' for `org-mode' buffers, built on loading ejc-sql.
Lacks `C-c C-c' and `C-c C-r', leaving them to `org-mode-map', and
`C-M-f', leaving it to the global `consult-ripgrep'.")

;; Enable in `org-mode' too, so `ejc-keymap-prefix' commands
;; (e.g. `C-c e c' - `ejc-connect') are at hand for SQL snippets.
;; Minor mode maps take precedence over `org-mode-map', so there
;; `ejc-sql-mode' gets `k/ejc-org-mode-keymap' instead: `C-c C-c' stays
;; `k/org-send-at-point' (evaluating SQL blocks with ejc-sql through org-babel)
;; and `C-c C-r' stays `verb-command-map'; `C-M-f' stays `consult-ripgrep'
;; (`C-M-S-f' still moves to the next SQL statement, marking it).
(defun k/ejc-org-mode-hook ()
  (ejc-sql-mode t)
  (when k/ejc-org-mode-keymap
    (setq-local minor-mode-overriding-map-alist
                (cons (cons 'ejc-sql-mode k/ejc-org-mode-keymap)
                      minor-mode-overriding-map-alist))))

(add-hook 'org-mode-hook 'k/ejc-org-mode-hook)

(defun k/ejc-result-mode-hook ()
  (display-line-numbers-mode))

(add-hook 'ejc-result-mode-hook 'k/ejc-result-mode-hook)

(defun k/ejc-sql-mode-hook ()
  ;; Enable one of the completion frontend by by default but not both.
  ;; (auto-complete-mode t)                 ; Enable `auto-complete-mode'
  ;; (ejc-ac-setup)                         ;
  ;; (company-mode t)                       ; or `company-mode'.
  (add-hook 'completion-at-point-functions  ; or `corfu-mode' via `capf'
            #'ejc-capf nil 'local)
  (ejc-eldoc-setup)      ; Setup ElDoc.
  (font-lock-warn-todo)       ; See custom/look-and-feel.el
  ;; Not in `org-mode': its syntax table makes `<', `>' parens and `"' a
  ;; string delimiter, so a stray `=>' or `"' anywhere above (e.g. in a SQL
  ;; comment) shifts the depth and paints balanced parens as unmatched.
  (unless (derived-mode-p 'org-mode)
    (rainbow-delimiters-mode t)) ; https://github.com/Fanael/rainbow-delimiters
  (idle-highlight-mode t)     ; https://github.com/nonsequitur/idle-highlight-mode
  (paredit-everywhere-mode)   ; https://github.com/purcell/paredit-everywhere
  (electric-pair-mode))

(add-hook 'ejc-sql-minor-mode-hook 'k/ejc-sql-mode-hook)

(defun k/ejc-sql-connected-hook ()
  (ejc-set-fetch-size 99)         ; Limit for the number of records to output.
  (ejc-set-max-rows 99)           ; Limit for the number of records in ResultSet.
  (ejc-set-show-too-many-rows-message t) ; Set output 'Too many rows' message.
  (ejc-set-column-width-limit 25) ; Limit for outputing the number of chars per column.
  (ejc-set-use-unicode t)         ; Use unicode symbols for grid borders.
  )

(add-hook 'ejc-sql-connected-hook 'k/ejc-sql-connected-hook)

(global-set-key (kbd "C-x <up>") 'ejc-show-last-result)
(global-set-key (kbd "C-x C-s") 'ejc-get-temp-editor-buffer)

(with-eval-after-load 'ejc-sql
  ;; Completion frontend: corfu via capf.
  (require 'ejc-capf)
  (define-key ejc-sql-mode-keymap (kbd "C-S-s-<up>")
              (lambda () (interactive) (ejc-previous-sql t)))
  (define-key ejc-sql-mode-keymap (kbd "C-S-s-<down>")
              (lambda () (interactive) (ejc-next-sql t)))
  (define-key ejc-sql-mode-keymap (kbd "C-s-<up>") 'ejc-previous-sql)
  (define-key ejc-sql-mode-keymap (kbd "C-s-<down>") 'ejc-next-sql)
  (setq k/ejc-org-mode-keymap (copy-keymap ejc-sql-mode-keymap))
  (keymap-unset k/ejc-org-mode-keymap "C-c C-c" t)
  (keymap-unset k/ejc-org-mode-keymap "C-c C-r" t)
  (keymap-unset k/ejc-org-mode-keymap "C-M-f" t)
  (global-set-key (kbd "C-M-<next>") (lambda ()
                                       (interactive)
                                       (if (equal (buffer-name)
                                                  ejc-results-buffer-name)
                                           (ejc-show-next-result))))
  (global-set-key (kbd "C-M-<prior>") (lambda ()
                                        (interactive)
                                        (if (equal (buffer-name)
                                                   ejc-results-buffer-name)
                                            (ejc-show-prev-result))))
  ;; Load file with actual connections configurations:
  ;; `ejc-create-connection' calls, and that function is not autoloaded.
  (require 'ejc-databases nil 'noerror))

(provide 'ejc-sql-conf)

;;; ejc-sql-conf.el ends here
