;;; -*- lexical-binding: t -*-
;;===================================================================
;; To err is human, but to really foul things up you need a computer.
;;                                                     Paul Ehrlich
;;
;; Kostafey's Emacs confik :)
;; started from 08.08.2008, 22:45:25
;;
;;    ___ _ __ ___   __ _  ___ ___
;;   / _ \ '_ ` _ \ / _` |/ __/ __|
;;  |  __/ | | | | | (_| | (__\__ \
;; (_)___|_| |_| |_|\__,_|\___|___/
;;
(server-start)
;;===================================================================
;; Elisp extensions paths
;
(defvar site-lisp-path "~/.emacs.d/") ; root extensions folder

;; Personal customization
(add-to-list 'load-path (concat site-lisp-path "custom/"))
;; Third-party *.el files (in general low-supporded, misplaced in ELPA)
;; without any patching or with tiny patches, stored in this repo.
(add-to-list 'load-path (concat site-lisp-path "artifacts/"))
;; Programming languages configs
(add-to-list 'load-path (concat site-lisp-path "custom/langs/"))
;; Reusable customization
(add-to-list 'load-path (expand-file-name "solutions" site-lisp-path))
;; (add-to-list 'load-path (expand-file-name "foreign" site-lisp-path))

;; No third-party dependencies
(require 'basic-text-editing)
(require 'basic-keys)
(require 'basic-switch-language)
(require 'basic-look-and-feel)
(require 'basic-navigation)

;; Use third-party dependencies
(require 'straight-conf)
(require 'appearance)
(require 'minibuffer-conf)
(require 'pijul-conf)
(require 'project-conf)
(require 'version-control)
(require 'rg-conf)
;;-------------------------------------------------------------------
;; auto-customized custom-set-variables
(setq custom-file (concat site-lisp-path "custom/custom.el"))
(load custom-file)
;;-------------------------------------------------------------------
;; Must precede any module loading a tree-sitter major mode: its `setq' of
;; `treesit-language-source-alist' would drop the grammar recipes such modes
;; register on load (`java-ts-mode' does).
(require 'tree-sitter-conf)
(require 'yas-conf)
(require 'completition-corfu-conf)
(require 'dict-conf)
(require 'ru-typo-conf)
(require 'shell-conf)
(require 'dired-conf)
(require 'reencoding-file)
(require 'advanced-text-editing)
(require 'advanced-navigation)
(require 'tags-conf)
(require 'key-bindings)
(require 'ide)
(require 'history-conf)
(require 'org-conf)
(require 'text-modes-conf)
(require 'docker-conf)
;; (add-to-list 'load-path (expand-file-name "foreign" site-lisp-path))
;; (require 'foreign)
(require 'perfomance-conf)
(require 'translate-conf)
(require 'llm-conf)
(require 'claude-conf)
(require 'codex-conf)
(require 'pi-conf)
(require 'tools-menu-conf)
(require 'agent-review-conf)
(require 'communications nil 'noerror)

;;-------------------------------------------------------------------
;; Programming languages configs
;;
(require 'java-conf)
(require 'scala-conf)
(require 'clojure-conf)
(require 'emacs-lisp-conf)
(require 'js-conf)
(require 'xml-conf)
(require 'go-conf)
(require 'fennel-conf)
(require 'php-conf)
;; (require 'common-lisp-conf)
;; (require 'lua-conf)
(require 'rust-conf)
(require 'zig-conf)
(require 'ejc-sql-conf nil 'noerror)

;;-------------------------------------------------------------------
;;; In praise of Emacs, The One True Editor
;;; 1.0 Aug 19, 1994
;;; 2.0 Aug 28, 1994
;;; Rather ecclesiastical, though.
;;; -elf
(defun praise-emacs()
  "In praise of emacs"
  (interactive)
  (message "Praise Emacs...")
  (sit-for 2)
  (message "Amen."))

(message "*************************")
(message "*** .emacs loaded OK. ***")
(message "*************************")
;;
;; end of .emacs
;;
;;
