;;; go-conf.el --- Go configuration  -*- lexical-binding: t -*-

;;---------------------
;; Environment example:
;;
;; The `GOROOT' points to the directory in which
;; golang was installed:
;;
;; Debian:
;;   export GOROOT=/usr/local/go
;; Fedora:
;;   export GOROOT=/usr/lib/golang
;;
;; export PATH="$PATH:$GOROOT/bin"
;;
;; The `GOPATH' environment variable specifies
;; the location of your workspace:
;;
;; export GOPATH=$HOME/go
;; export PATH=$PATH:$GOPATH/bin

;; --------------------
;; go-ts-mode
;;
;; The built-in `go-ts-mode' opens .go files, `go-mod-ts-mode' go.mod.
;; Go indents with tabs (gofmt): one tab per level, shown 4 columns wide.
(setq go-ts-indent-offset 4)

(defun k/go-tab-width ()
  "Show a tab as wide as one level of Go indentation."
  (setq tab-width go-ts-indent-offset))

(dolist (hook '(go-ts-mode-hook go-mod-ts-mode-hook go-work-ts-mode-hook))
  (add-hook hook #'k/go-tab-width))

;; --------
;; LSP
;; go install golang.org/x/tools/gopls@latest
;; eglot runs gopls, its default entry in `eglot-server-programs'.
(add-hook 'go-ts-mode-hook #'eglot-ensure)

;; -----------
;; Compilation
(defvar go-compile-command
  "go generate && go build -ldflags \"-s\" -v && go test -v && go vet")

(defvar go-compile-ad-hoc t)

(defun my-go-mode-hook ()
  (if (not (string-match "go" compile-command))
      (set (make-local-variable 'compile-command)
           go-compile-command)))
(add-hook 'go-ts-mode-hook 'my-go-mode-hook)

(defun go-compile ()
  (interactive)
  (compile (if go-compile-ad-hoc
               (concat "go build " (buffer-file-name))
             go-compile-command)))

(defun go-run ()
  (interactive)
  (compile
   (format "go run \"%s\""(buffer-file-name))))

(with-eval-after-load 'go-ts-mode
  (define-key go-ts-mode-map (kbd "C-c C-c") 'go-compile)
  (define-key go-ts-mode-map (kbd "C-c C-e") 'go-run)
  (define-key go-ts-mode-map (kbd "C-x C-e") 'go-run))

(provide 'go-conf)
