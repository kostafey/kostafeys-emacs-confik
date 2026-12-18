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

;; The tree-sitter modes that come with Emacs pin the grammar recipe they
;; are written for in `treesit-language-source-alist' and offer to install
;; the grammar when turned on (`treesit-auto-install-grammar').  Some
;; third-party modes bring their recipes too: `clojure-ts-mode' installs
;; its grammars when turned on, `asciidoc-mode' and `zig-ts-mode' with
;; M-x `asciidoc-install-grammars' and M-x `zig-ts-install-grammars'.
;; The recipes of the other grammars are set next to their modes below.

;; Check: (treesit-language-available-p 'scala)
;; All TC modes: C-h a -ts-mode$

;; Java and Python: `java-ts-mode' and `python-ts-mode' come with Emacs,
;; which pins the grammar recipe they are written for and offers to install
;; it when the mode is turned on: run M-x java-ts-mode or M-x python-ts-mode
;; in such a buffer once.  Until the grammar is there, `java-mode' or
;; `python-mode' stays.
(when (treesit-language-available-p 'java)
  (add-to-list 'major-mode-remap-alist '(java-mode . java-ts-mode)))
(when (treesit-language-available-p 'python)
  (add-to-list 'major-mode-remap-alist '(python-mode . python-ts-mode)))

;; JavaScript: `js-ts-mode' needs the javascript and jsdoc grammars, whose
;; recipes js.el pins, and offers to install them when turned on: run M-x
;; js-ts-mode in a JavaScript buffer once.  Until both are there, `js-mode'
;; stays, and `js-jsx-mode' for JSX instead of `k/jsx-ts-mode' (js-conf).
;; `javascript-mode', the alias of `js-mode', is what `auto-mode-alist'
;; names.
(when (and (treesit-language-available-p 'javascript)
           (treesit-language-available-p 'jsdoc))
  (dolist (remap '((js-mode . js-ts-mode)
                   (javascript-mode . js-ts-mode)
                   (js-jsx-mode . k/jsx-ts-mode)))
    (add-to-list 'major-mode-remap-alist remap)))

;; JSON: `json-ts-mode' pins its grammar recipe and offers to install it
;; when turned on: run M-x json-ts-mode in a JSON buffer once.  Until the
;; grammar is there, `js-json-mode' stays.
(when (treesit-language-available-p 'json)
  (add-to-list 'major-mode-remap-alist '(js-json-mode . json-ts-mode)))

;; TypeScript: `.ts' and `.tsx' files go to `typescript-ts-mode-maybe' and
;; `tsx-ts-mode-maybe', which fall back to `fundamental-mode' while the
;; grammar is missing, unless `treesit-enabled-modes' names the mode: then
;; they turn it on, and it offers to install the grammar.  Set directly, not
;; with `customize-set-variable': the option's :set rewrites
;; `major-mode-remap-alist' and would drop the remaps above.
(unless (eq treesit-enabled-modes t)
  (dolist (mode '(typescript-ts-mode tsx-ts-mode))
    (add-to-list 'treesit-enabled-modes mode)))

;; Scala: `scala-ts-mode' brings no grammar recipe, hence the one here.
;; Until the grammar is installed (M-x treesit-install-language-grammar RET
;; scala), `scala-mode' stays.
(add-to-list 'treesit-language-source-alist
             '(scala "https://github.com/tree-sitter/tree-sitter-scala"))
(straight-use-package
 `(scala-ts-mode :type git :host nil
                 :repo ,(pcase system-type
                          ('windows-nt
                           "https://github.com/KaranAhlawat/scala-ts-mode.git")
                          ('gnu/linux
                           "git@github.com:KaranAhlawat/scala-ts-mode.git"))
                 :branch "main"
                 ;; The fork's `develop' carries the pull requests not
                 ;; merged upstream yet.  Remotes named the GitHub way, not
                 ;; straight's: `origin' is the fork, `upstream' the original.
                 :remote "upstream"
                 :fork (:repo ,(concat (if (eq system-type 'windows-nt)
                                           "https://github.com/"
                                         "git@github.com:")
                                       "kostafey/scala-ts-mode.git")
                        :branch "develop"
                        :remote "origin")))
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
