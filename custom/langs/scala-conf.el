;;; scala-conf.el --- Scala configuration  -*- lexical-binding: t -*-

;;; Commentary:

;; # Install `coursier'
;; https://get-coursier.io/docs/cli-installation

;; # Install `metals'
;; coursier install metals-emacs

;; C-n j (`k/scala-start-console')

;; Create console project from template:
;; sbt new scala/scala-seed.g8

;;; Code:

(require 'cl-lib)
(require 'functions)

;; Enable scala-mode and sbt-mode
(use-package scala-mode
  :straight '(scala-mode :type git :host github
			                   :repo "hvesalai/emacs-scala-mode" :branch "master")
  :mode "\\.s\\(cala\\|bt\\)$"
  :config (setq scala-indent:step 2
                scala-indent:indent-value-expression t
                scala-indent:align-parameters t
                scala-indent:align-forms t
                scala-indent:default-run-on-strategy scala-indent:reluctant-strategy))

(defun k/scala-toggle-indent:step (arg)
  "Toggle Scala indent step. When ARG is defined, set it as a step value."
  (interactive "P")
  (if arg
      (setq scala-indent:step arg)
    (if (equal scala-indent:step 2)
        (setq scala-indent:step 4)
      (setq scala-indent:step 2)))
  (message (format "set scala-indent:step %s"
                   (propertize (number-to-string scala-indent:step)
                               'face 'font-lock-keyword-face))))

;; Files written for `scala-mode' keep their indentation step in a
;; `-*- scala-indent:step: 4 -*-' line.  `scala-mode' is remapped to
;; `scala-ts-mode' (tree-sitter-conf) and never loaded, so its declaration
;; of the variable as safe is missing here; `scala-ts-mode' indents by
;; `scala-ts-indent-offset', which takes the step.
(put 'scala-indent:step 'safe-local-variable #'integerp)

(defun k/scala-ts-take-indent-step ()
  "Indent by a file-local `scala-indent:step' in `scala-ts-mode'."
  (when (and (derived-mode-p 'scala-ts-mode)
             (local-variable-p 'scala-indent:step))
    (setq-local scala-ts-indent-offset scala-indent:step)))

(add-hook 'hack-local-variables-hook #'k/scala-ts-take-indent-step)

(use-package restclient
  :straight '(restclient :type git :host github
			                   :repo "emacsmirror/restclient" :branch "master")
  :defer t)
(add-to-list 'auto-mode-alist '("\\routes$" . restclient-mode))

(use-package sbt-mode
  :straight '(sbt-mode :type git :host github
			                 :repo "hvesalai/emacs-sbt-mode" :branch "master")
  :commands sbt-start sbt-command
  :config
  ;; WORKAROUND: https://github.com/ensime/emacs-sbt-mode/issues/31
  ;; allows using SPACE when in the minibuffer
  (substitute-key-definition
   'minibuffer-complete-word
   'self-insert-command
   minibuffer-local-completion-map)
  (setq sbt:program-options
        '(;; sbt-supershell kills sbt-mode:  https://github.com/hvesalai/emacs-sbt-mode/issues/152
          "-Dsbt.supershell=false"
          ;; sbt console on windows: https://github.com/hvesalai/emacs-sbt-mode/issues/44
          "-Djline.terminal=jline.UnsupportedTerminal")))

(defun k/scala-indent-region ()
  "Indent region or current line in Scala file."
  (interactive)
  (if (not mark-active)
      (funcall indent-line-function)
    (save-excursion
      (let* ((beg (region-beginning))
             (end (region-end))
             (beg (min beg end))
             (end (max beg end)))
        (-map (lambda (line)
                (goto-line (- (+ (line-number-at-pos beg) line) 1))
                (funcall indent-line-function))
              (number-sequence 1 (count-lines beg end))))))
  (setq deactivate-mark t))

(defun k/scala-add-font-lock ()
  (font-lock-add-keywords
   'scala-mode '(("`\".*\"'" 0 'font-lock-string-face t)
                 ("`.*'" 0 'font-lock-function-name-face t))))

(defun k/scala-mode-hook ()
  (my-coding-hook)
  (k/scala-add-font-lock))

(add-hook 'scala-ts-mode-hook 'k/scala-mode-hook)
(add-hook 'scala-mode-hook 'k/scala-mode-hook)

;; Mutable variables stand out, as with `scala-font-lock:var-face' in
;; `scala-mode'.  Set as the default spec, as use-package's :custom-face
;; does, so that the `defface' in `scala-ts-mode' keeps it.
(face-spec-set 'scala-ts-mutable-variable
               '((t :inherit font-lock-warning-face))
               'face-defface-spec)

;; `scala-ts-mode' paints parameters with the face of a val declaration;
;; as in `java-ts-mode' (java-conf), parameters of methods and lambdas get
;; a face of their own, plain by default.  Class parameters stay
;; declarations: they are fields too, like Java record components.
;; Not k/: a tree-sitter query takes no "/" in a capture name.
(defface k-scala-ts-parameter-face '((t))
  "Face for the parameters of methods and lambdas in `scala-ts-mode'.")

(defun k/scala-ts-font-lock-setup ()
  "Highlight the parameters with `k-scala-ts-parameter-face'."
  (when (treesit-language-available-p 'scala)
    (setq-local treesit-font-lock-settings
                (append treesit-font-lock-settings
                        (treesit-font-lock-rules
                         :language 'scala
                         :override t
                         :feature 'function
                         '((parameter
                            name: (identifier) @k-scala-ts-parameter-face)
                           (binding
                            name: (identifier) @k-scala-ts-parameter-face)))))
    (treesit-font-lock-recompute-features)))

(add-hook 'scala-ts-mode-hook #'k/scala-ts-font-lock-setup)

;; `scala-ts-mode' puts its correction of `treesit-beginning-of-defun' in a
;; global advice, which then runs in every tree-sitter mode and fails where
;; `treesit-defun-type-regexp' is no string -- in `clojure-ts-mode',
;; `paredit-RET' signals `wrong-type-argument'.  Keep it to Scala buffers.
(defun k/scala-ts-buffer-p (&rest _)
  "Return non-nil in a `scala-ts-mode' buffer."
  (derived-mode-p 'scala-ts-mode))

(with-eval-after-load 'scala-ts-mode
  (advice-add 'scala-ts--move-out-of-indented-block :before-while
              #'k/scala-ts-buffer-p))

(defun k/scala-skip-sexp (val)
  (ignore-errors
    (while (or
            (equal (string (preceding-char)) val)
            (equal (format "%s" (preceding-sexp)) val))
      (backward-sexp))))

(defun k/scala-skip-line (val)
  (ignore-errors
    (while (or
            (equal (string (preceding-char)) val)
            (equal (format "%s" (preceding-sexp)) val))
      (backward-sexp)
      (beginning-of-line))))

(defun k/scala-check-package (pname)
  (when (equal (format "%s" (preceding-sexp)) "package")
    (k/flash-region (line-beginning-position)
                    (line-end-position))
    (sbt-send-region (concat "import " pname "._"))
    t))

(defun k/scala-eval-string (s)
  (with-current-buffer (sbt:buffer-name)
    (goto-char (point-max))
    (if (string-match "\n" s)
        (if (eq system-type 'windows-nt)
            ;; Windows
            (progn
              (comint-send-string nil s)
              (let ((comint-input-sender 'ignore)
                    (comint-input-filter-functions nil))
                (comint-send-input t t))
              (comint-send-input)
              (goto-char (process-mark (get-buffer-process (current-buffer))))
              (line-move -1)
              (right-char (length "scala> "))
              (when (and (>= (point-max) (+ (point) 3))
                         (not (equal
                               (buffer-substring (point) (+ (point) 3))
                               "res")))
                (kill-line 1))
              (comint-kill-input))
          ;; Linux
          (progn
            (comint-send-string nil ":paste\n")
            (comint-send-string nil s)
            (comint-send-string nil "\n")
            (comint-send-string nil sbt:quit-paste-command)
            (sit-for 1)))
      (progn
        (comint-send-string nil s)
        (comint-send-string nil "\n")))))

(defun k/scala-eval-region (start end)
  "Send current region to Scala interpreter."
  (interactive "r")
  (let* ((reg (trim-string
               (buffer-substring-no-properties start end)))
         (package-pos (string-match "package" reg))
         ;; remove package ... line
         (reg (if (equal package-pos 0)
                  (let* ((package-name-end-pos
                          (or
                           (string-match "\n" reg package-pos)
                           (length reg)))
                         (package-name
                          (trim-string
                           (substring reg
                                      (+ package-pos (length "package"))
                                      package-name-end-pos))))
                    (concat
                     (format "import %s._ %s" package-name
                             (if (string-match "\n" reg ) "\n" ""))
                     (substring reg package-name-end-pos)))
                reg)))
    (k/scala-eval-string reg)))

(cl-defun k/scala-get-last-scala-expr ()
  (let* ((prev-str (string (preceding-char)))
         (start (point))
         (end
          (save-excursion
            (backward-sexp 1)
            (cond ((equal "}" prev-str)
                   (ignore-errors (backward-sexp 1))
                   (beginning-of-line))
                  ((or
                    (equal ")" prev-str)
                    (equal "]" prev-str))
                   (progn
                     (if (not (= (current-column) 0))
                         (ignore-errors (backward-sexp 1)))
                     (k/scala-skip-sexp ".")
                     (k/scala-skip-sexp "new")
                     (k/scala-skip-line "=")
                     (k/scala-skip-line "case")
                     (k/scala-skip-line "class")))
                  (t
                   (progn
                     (k/scala-skip-sexp ".")
                     (k/scala-skip-sexp "import")
                     (when (k/scala-check-package
                            (buffer-substring start (point)))
                       (cl-return-from k/scala-get-last-scala-expr)))))
            (point))))
    (list start end)))

(defun k/scala-eval-last-scala-expr ()
  (interactive)
  (cl-multiple-value-bind
      (start end)
      (k/scala-get-last-scala-expr)
    (k/flash-region start end)
    (k/scala-eval-region start end)))

(defun k/scala-find-root (orig-fun &rest args)
  (setq-local sbt:buffer-project-root
              (let ((project (project-current)))
                (when project
                  (expand-file-name (project-root project))))))

(advice-add 'sbt:find-root
            :around
            #'k/scala-find-root)

(defun k/scala-start-console ()
  (interactive)
  ;; Use `test:console' instead of `console'
  ;; to access test resources.
  (sbt-command "test:console"))

(defun k/scala-switch-console ()
  (interactive)
  (switch-to-buffer-other-window (sbt:buffer-name)))

(defun k/scala-start-console-or-switch ()
  (interactive)
  (if (and (fboundp 'sbt:buffer-name)
           (bufferp (get-buffer (sbt:buffer-name))))
      (k/scala-switch-console)
    (k/scala-start-console)))

(defun k/scala-eval-buffer ()
  (interactive)
  (save-excursion
    (k/flash-region (point-max) (point-min))
    (k/scala-eval-region (point-max) (point-min))))

(defun k/scala-eval-line ()
  (interactive)
  (k/flash-region
      (line-beginning-position)
      (point))
     (k/scala-eval-region
      (line-beginning-position)
      (point)))

(defun k/scala-compile ()
  (interactive)
  (sbt-command "compile"))

(use-package eglot
  :straight t
  :defer t
  :config (progn
            (setq eglot-code-actions-display-functions nil)
            (setq eldoc-echo-area-use-multiline-p nil)
            (setq eglot-ignored-server-capabilities nil)
            (setq eglot-code-action-indications '(margin))
            (add-to-list 'eglot-server-programs
                         '(scala-mode . ("metals-emacs")))
            (add-to-list 'eglot-server-programs
                         '(scala-ts-mode . ("metals-emacs"))))
  :hook ((scala-mode . eglot-ensure)
         (scala-mode . k/scala-mode-hook)
         (scala-ts-mode . eglot-ensure)))

;;----------------------------------------------------------------------
;; Keys
;;
(defun k/scala-define-keys (map)
  "Bind the Scala commands in MAP, `scala-mode-map' or `scala-ts-mode-map'."
  (define-key map (kbd "C-n j") 'k/scala-start-console-or-switch)
  (define-key map (kbd "C-n c") 'k/scala-switch-console)
  (define-key map (kbd "M-e") 'k/scala-eval-region)
  (define-key map (kbd "C-n e b") 'k/scala-eval-buffer)
  (define-key map (kbd "C-x C-e") 'k/scala-eval-last-scala-expr)
  (define-key map (kbd "C-c C-e") 'k/scala-eval-line)
  (define-key map (kbd "C-n k") 'k/scala-compile)
  (define-key map (kbd "C-c RET") 'newline-and-indent)
  (define-key map (kbd "<tab>") 'k/scala-indent-region)
  (define-key map (kbd "C-c <tab>") 'yas-expand)
  (define-key map (kbd "C-c i") 'eglot-code-action-quickfix)
  (define-key map (kbd "C-c h") 'eldoc-doc-buffer))

(with-eval-after-load 'scala-mode
  (k/scala-define-keys scala-mode-map))
(with-eval-after-load 'scala-ts-mode
  (k/scala-define-keys scala-ts-mode-map))

(provide 'scala-conf)

;;; scala-conf.el ends here
