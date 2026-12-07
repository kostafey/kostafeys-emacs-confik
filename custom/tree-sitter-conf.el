;;; -*- lexical-binding: t -*-
;;-------------------------------------------------------------------
;; MS Windows: C compiler for grammars
;;
;; `treesit-install-language-grammar' shells out to a C compiler, probing
;; exactly "cc", "gcc", "c99" (see `treesit--install-language-grammar-1').
;; MSYS2 provides all of them in `mingw64/bin', it's just not on PATH.
;;
;; libtree-sitter itself needs nothing: the official Emacs 31 build is
;; compiled against tree-sitter 0.25+, ships libtree-sitter-0.26.dll and
;; loads grammars of ABI 13 to 15 (`dynamic-library-alist' in w32-nt.el).
(when (eq system-type 'windows-nt)
  (let ((mingw-bin "C:/msys64/mingw64/bin"))
    (when (file-directory-p mingw-bin)
      (add-to-list 'exec-path mingw-bin)
      (setenv "PATH" (concat mingw-bin ";" (getenv "PATH"))))))
;;-------------------------------------------------------------------

(require 'treesit)
(require 'straight)

;; Check if Emacs is built with tree-sitter library
;; (treesit-available-p)

;; Grammar libs loaction: `~/.emacs.d/tree-sitter/'
;; Additional directories to look for tree-sitter language definitions:
;; `treesit-extra-load-path'

;; Install via M-x `treesit-install-language-grammar'
;; or
;; (mapc #'treesit-install-language-grammar
;;       (mapcar #'car treesit-language-source-alist))
(setq
 treesit-language-source-alist
 '((bash "https://github.com/tree-sitter/tree-sitter-bash")
   (cmake "https://github.com/uyha/tree-sitter-cmake")
   (css "https://github.com/tree-sitter/tree-sitter-css")
   (elisp "https://github.com/Wilfred/tree-sitter-elisp")
   (go "https://github.com/tree-sitter/tree-sitter-go")
   (html "https://github.com/tree-sitter/tree-sitter-html")
   (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
   (json "https://github.com/tree-sitter/tree-sitter-json")
   (make "https://github.com/alemuller/tree-sitter-make")
   ;; Block structure and inline markup are two parsers of one grammar;
   ;; zig-ts-mode highlights Markdown in doc comments with both.
   (markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
             "split_parser" "tree-sitter-markdown/src")
   (markdown-inline
    "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
    "split_parser" "tree-sitter-markdown-inline/src")
   (toml "https://github.com/tree-sitter/tree-sitter-toml")
   (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
   (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
   (yaml "https://github.com/ikatyang/tree-sitter-yaml")
   (scala "https://github.com/tree-sitter/tree-sitter-scala")))

;; Check: (treesit-language-available-p 'scala)
;; All TC modes: C-h a -ts-mode$

;; Java and Python: `java-ts-mode' and `python-ts-mode' come with Emacs,
;; which pins the grammar recipe they are written for (so the list above
;; leaves these languages out) and offers to install it when the mode is
;; turned on: run M-x java-ts-mode or M-x python-ts-mode in such a buffer
;; once.  Until the grammar is there, `java-mode' or `python-mode' stays.
(when (treesit-language-available-p 'java)
  (add-to-list 'major-mode-remap-alist '(java-mode . java-ts-mode)))
(when (treesit-language-available-p 'python)
  (add-to-list 'major-mode-remap-alist '(python-mode . python-ts-mode)))

;; JSON: until the grammar is installed (M-x treesit-install-language-grammar
;; RET json, by the recipe above), `js-json-mode' stays.
(when (treesit-language-available-p 'json)
  (add-to-list 'major-mode-remap-alist '(js-json-mode . json-ts-mode)))

;; Scala: until the grammar is installed (M-x treesit-install-language-grammar
;; RET scala, by the recipe above), `scala-mode' stays.
(straight-use-package
 `(scala-ts-mode :type git :host nil
                 :repo ,(pcase system-type
                          ('windows-nt
                           "https://github.com/KaranAhlawat/scala-ts-mode.git")
                          ('gnu/linux
                           "git@github.com:KaranAhlawat/scala-ts-mode.git"))
                 :branch "main"))
(when (treesit-language-available-p 'scala)
  (add-to-list 'major-mode-remap-alist '(scala-mode . scala-ts-mode)))

;; Clojure: `clojure-ts-mode' pins its own grammar recipes (clojure, plus
;; markdown-inline and regex for docstrings and regexps) and installs them
;; when turned on: run M-x clojure-ts-mode in a Clojure buffer once.  Until
;; the clojure grammar is there, `clojure-mode' stays.
(straight-use-package
 `(clojure-ts-mode
   :type git :host nil :branch "main"
   :repo ,(pcase system-type
            ('windows-nt
             "https://github.com/clojure-emacs/clojure-ts-mode.git")
            ('gnu/linux
             "git@github.com:clojure-emacs/clojure-ts-mode.git"))))
(when (treesit-language-available-p 'clojure)
  (dolist (remap '((clojure-mode . clojure-ts-mode)
                   (clojurescript-mode . clojure-ts-clojurescript-mode)
                   (clojurec-mode . clojure-ts-clojurec-mode)))
    (add-to-list 'major-mode-remap-alist remap)))

;; Decoration level to be used by tree-sitter fontifications.
(setq treesit-font-lock-level 4)

;; Enable/disable font-lock features:
;; (treesit-font-lock-recompute-features)

(provide 'tree-sitter-conf)
