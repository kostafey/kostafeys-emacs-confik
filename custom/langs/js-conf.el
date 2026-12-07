;;; js-conf.el  -*- lexical-binding: t -*-

(use-package npm-mode
  :straight '(npm-mode :type git :host github
			                 :repo "mojochao/npm-mode" :branch "master")
  ;; `js-base-mode' covers js and js-ts modes.
  :hook ((js-base-mode js-json-mode json-ts-mode typescript-ts-base-mode)
         . npm-mode))
(use-package web-mode
  :straight '(web-mode :type git :host github
			                 :repo "fxbois/web-mode" :branch "master")
  :defer t)

;;------------------------------------------------------------
;; npm-mode
;;
(defconst k/npm "npm")

(defun k/npm-mode-build ()
  (interactive)
  (require 'npm-mode)
  (npm-mode--exec-process
   (format "%s run build --prefer-offline --no-audit" k/npm)))

(with-eval-after-load 'js
  (dolist (map (list js-base-mode-map js-json-mode-map))
    (define-key map (kbd "C-c C-c") 'k/npm-mode-build)))
(with-eval-after-load 'typescript-ts-mode
  (define-key typescript-ts-base-mode-map (kbd "C-c C-c") 'k/npm-mode-build))
;; `json-ts-mode' stands in for `js-json-mode', see tree-sitter-conf.el.
(with-eval-after-load 'json-ts-mode
  (define-key json-ts-mode-map (kbd "C-c C-c") 'k/npm-mode-build))

;;------------------------------------------------------------
;; Customize js-comint.el for `rhino' and `node.js'
;; M-x `run-js'
;;
(defun rhino-repl ()
  (interactive)
  (setq inferior-js-program-command "java")
  (setq inferior-js-program-arguments
        (list
         "-jar"
         (file-truename "~/.m2/repository/org/mozilla/rhino/1.7.7/rhino-1.7.7.jar")))
  (run-js inferior-js-program-command))

(defun node-repl ()
  (interactive)
  (setq inferior-js-program-command "node")
  (setq inferior-js-program-arguments '("--interactive"))
  (run-js inferior-js-program-command))

;;------------------------------------------------------------
;; tern
;;
(eval-after-load 'tern
   '(progn
      (require 'tern-auto-complete)
      (tern-ac-setup)))

;;------------------------------------------------------------
;; web-beautify
;; npm -g install js-beautify
;; M-x `web-beautify-js'

;;------------------------------------------------------------
;; JavaScript and JSX
;;
;; `js-ts-mode' replaces `js-mode', and `k/jsx-ts-mode' `js-jsx-mode', once
;; their grammars are installed, see tree-sitter-conf.el.  JSX is written
;; by hand and gets eglot; plain JavaScript is mostly what a build turns
;; out, and does not.
(setq js-indent-level 2)
(add-to-list 'auto-mode-alist '("\\.jsx\\'" . js-jsx-mode))
;; Google Apps Script.
(add-to-list 'auto-mode-alist '("\\.gs\\'" . javascript-mode))

(define-derived-mode k/jsx-ts-mode js-ts-mode "JSX"
  "`js-ts-mode' for JSX files.
A mode of its own, so that eglot announces them as javascriptreact.")

;;------------------------------------------------------------
;; Language servers
;;
;; eglot runs the servers it finds on `exec-path' and never installs
;; them: `k/npm-language-servers-install' installs those of the TypeScript
;; modes here and php-mode in php-conf.
;; typescript-language-server drives tsserver, which TypeScript 7 no
;; longer ships.
(defvar k/npm-language-servers
  '("typescript-language-server" "typescript@6" "intelephense")
  "npm packages `k/npm-language-servers-install' installs.")

(defun k/npm-language-servers-install ()
  "Install or update `k/npm-language-servers' in the background.
On Windows into npm's per-user global prefix, elsewhere into ~/.local,
whose bin directory is on PATH."
  (interactive)
  (let ((log (get-buffer-create "*npm-language-servers-install*")))
    (message "Installing %s..." (string-join k/npm-language-servers " "))
    (make-process
     :name "npm-language-servers-install"
     :buffer log
     :command `("npm" "install" "--global"
                ,@(unless (eq system-type 'windows-nt)
                    (list "--prefix" (expand-file-name "~/.local")))
                ,@k/npm-language-servers)
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (if (zerop (process-exit-status process))
             (message "Installed %s" (string-join k/npm-language-servers " "))
           (message "npm install failed, see %s" (buffer-name log))))))))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(((k/jsx-ts-mode :language-id "javascriptreact")
                  (js-jsx-mode :language-id "javascriptreact"))
                 . ("typescript-language-server" "--stdio"))))
(add-hook 'k/jsx-ts-mode-hook #'eglot-ensure)
(add-hook 'js-jsx-mode-hook #'eglot-ensure)

;; TypeScript and TSX: `auto-mode-alist' picks `typescript-ts-mode' and
;; `tsx-ts-mode' once their grammars are installed, and eglot runs
;; typescript-language-server for them by default.
(add-hook 'typescript-ts-base-mode-hook #'eglot-ensure)

;;------------------------------------------------------------
;; web-mode
(add-to-list 'auto-mode-alist '("\\.jsp\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.ftl$" . web-mode))
(setq web-mode-enable-current-element-highlight t)
(setq-default web-mode-markup-indent-offset 4)

(provide 'js-conf)
