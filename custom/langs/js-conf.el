;;; js-conf.el  -*- lexical-binding: t -*-

(use-package npm-mode
  :straight '(npm-mode :type git :host github
			                 :repo "mojochao/npm-mode" :branch "master")
  ;; `js-base-mode' covers js and js-ts modes.
  :hook ((js-base-mode js-json-mode json-ts-mode typescript-ts-base-mode
          astro-ts-mode)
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

(defun k/treesit-tag-pair (data name-of)
  "Return the names of the tag pair in show-paren DATA, or nil.
DATA is what `treesit-show-paren-data' returns.  NAME-OF is called
with the node of each of its two ranges and returns the name node of
that tag, or nil if the node is no tag.  The result is
\((START . END) . (START . END)), as `hl-tags-context' wants it."
  (when data
    (let ((names
           (mapcar
            (lambda (range)
              (funcall name-of (treesit-node-on (car range) (cdr range))))
            (list (cons (nth 0 data) (nth 1 data))
                  (cons (nth 2 data) (nth 3 data))))))
      (and (car names) (cadr names)
           (cons (cons (treesit-node-start (car names))
                       (treesit-node-end (car names)))
                 (cons (treesit-node-start (cadr names))
                       (treesit-node-end (cadr names))))))))

(defun k/jsx-tag-name (node)
  "The name node of NODE, a JSX opening or closing tag, or nil."
  (and (member (treesit-node-type node)
               '("jsx_opening_element" "jsx_closing_element"))
       (treesit-node-child-by-field-name node "name")))

(defun k/jsx-show-paren-data ()
  "`treesit-show-paren-data', leaving JSX tag pairs to hl-tags-mode."
  (let ((data (treesit-show-paren-data)))
    (unless (k/treesit-tag-pair data #'k/jsx-tag-name)
      data)))

(defun k/jsx-tag-context ()
  "The JSX tag pair at point for `hl-tags-context-function'."
  (k/treesit-tag-pair (treesit-show-paren-data) #'k/jsx-tag-name))

(define-derived-mode k/jsx-ts-mode js-ts-mode "JSX"
  "`js-ts-mode' for JSX files.
A mode of its own, so that eglot announces them as javascriptreact.
JSX tags and attributes take the faces they have in `tsx-ts-mode', and
the tag delimiters that of the tags, as in XML.  Of a matching tag pair
only the names are highlighted, by hl-tags-mode as in XML; tags whole,
attributes and all, would often span several lines."
  (require 'typescript-ts-mode)         ; for its JSX faces
  (setq-local treesit-font-lock-settings
              (append treesit-font-lock-settings
                      (treesit-font-lock-rules
                       :language 'javascript
                       :feature 'jsx
                       :override t
                       '((jsx_opening_element
                          name: (_) @typescript-ts-jsx-tag-face)
                         (jsx_closing_element
                          name: (_) @typescript-ts-jsx-tag-face)
                         (jsx_self_closing_element
                          name: (_) @typescript-ts-jsx-tag-face)
                         ;; The tag delimiters too, as in XML.  "</" and
                         ;; "/>" are tokens of their own in the grammar.
                         (jsx_opening_element ["<" ">"]
                                              @typescript-ts-jsx-tag-face)
                         (jsx_closing_element ["</" ">"]
                                              @typescript-ts-jsx-tag-face)
                         (jsx_self_closing_element ["<" "/>"]
                                                   @typescript-ts-jsx-tag-face)
                         (jsx_attribute
                          (property_identifier)
                          @typescript-ts-jsx-attribute-face)))))
  (treesit-font-lock-recompute-features)
  (setq-local show-paren-data-function #'k/jsx-show-paren-data)
  (require 'hl-tags-mode)
  (setq-local hl-tags-context-function #'k/jsx-tag-context)
  (hl-tags-mode 1))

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
;; `tsx-ts-mode', which offer to install their grammars (tree-sitter-conf).
;; eglot starts in `tsx-ts-mode' only, with typescript-language-server, the
;; server it picks for it by default; in `.ts' files it stays off.
(add-hook 'tsx-ts-mode-hook #'eglot-ensure)

;;------------------------------------------------------------
;; Astro
;;
;; `astro-ts-mode' needs the html, astro, typescript and css grammars: the
;; frontmatter, scripts and expressions are TypeScript, the styles CSS.
;; It cannot be loaded before they are there: loading it compiles
;; TypeScript queries, and warns while the astro grammar is missing.  Its
;; autoloads, run at every start, would warn too, so straight does not
;; load them, and `.astro' files go to `k/astro-ts-mode-maybe', which
;; installs the missing grammars first.  The mode moved off GitHub, where
;; only an archive is left.
(use-package astro-ts-mode
  :straight '(astro-ts-mode
              :type git :host nil
              :repo "https://git.isincredibly.gay/srxl/astro-ts-mode.git"
              :branch "main"
              :build (:not autoloads))
  :commands astro-ts-mode)

;; The astro grammar recipe astro-ts-mode.el pins, repeated here to
;; install the grammar before that file is loaded.
(add-to-list 'treesit-language-source-alist
             '(astro "https://github.com/virchau13/tree-sitter-astro"
                     :commit "213f6e6973d9b456c6e50e86f19f66877e7ef0ee"))

(defun k/astro-ts-mode-maybe ()
  "Turn on `astro-ts-mode', installing the grammars it needs first.
They are installed as `treesit-auto-install-grammar' says; while one
is still missing, the buffer gets `fundamental-mode'."
  ;; These pin the html, css and typescript grammar recipes.
  (require 'html-ts-mode)
  (require 'css-mode)
  (require 'typescript-ts-mode)
  (if (seq-every-p #'treesit-ensure-installed '(html astro css typescript))
      (astro-ts-mode)
    (fundamental-mode)))

(add-to-list 'auto-mode-alist '("\\.astro\\'" . k/astro-ts-mode-maybe))

(defun k/astro-tag-name (node)
  "The name node of NODE, a start or end tag of Astro, or nil."
  (and (member (treesit-node-type node) '("start_tag" "end_tag"))
       (car (treesit-filter-child
             node (lambda (child)
                    (equal (treesit-node-type child) "tag_name"))))))

(defun k/astro-show-paren-data ()
  "`html-ts-mode--show-paren-data', leaving tag pairs to hl-tags-mode."
  (let ((data (html-ts-mode--show-paren-data)))
    (unless (k/treesit-tag-pair data #'k/astro-tag-name)
      data)))

(defun k/astro-tag-context ()
  "The Astro tag pair at point for `hl-tags-context-function'."
  (k/treesit-tag-pair (html-ts-mode--show-paren-data) #'k/astro-tag-name))

(defun k/astro-tags-setup ()
  "Highlight only the names of a matching tag pair, as in JSX.
`html-ts-mode', which `astro-ts-mode' derives from, matches tags whole,
attributes and all, as parens; hl-tags-mode takes them over."
  (setq-local show-paren-data-function #'k/astro-show-paren-data)
  (require 'hl-tags-mode)
  (setq-local hl-tags-context-function #'k/astro-tag-context)
  (hl-tags-mode 1))

(add-hook 'astro-ts-mode-hook #'k/astro-tags-setup)
(with-eval-after-load 'astro-ts-mode
  (define-key astro-ts-mode-map (kbd "C-c C-c") 'k/npm-mode-build))

;;------------------------------------------------------------
;; web-mode
(add-to-list 'auto-mode-alist '("\\.jsp\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.ftl$" . web-mode))
(setq web-mode-enable-current-element-highlight t)
(setq-default web-mode-markup-indent-offset 4)

(provide 'js-conf)
