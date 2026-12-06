;;; -*- lexical-binding: t -*-
;; Loaded before init.el and before the first frame is made.

;; Garbage collection: none while the config loads.  Afterwards a 64 MB
;; threshold, plus a collection whenever Emacs has been idle for 10 s, so
;; that collections fall into pauses rather than into typing.
(setq gc-cons-threshold most-positive-fixnum)

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 64 1024 1024))
            (run-with-idle-timer 10 t #'garbage-collect)))

;; Frames: no menu bar, tool bar or scroll bars, maximized.  Set here,
;; before the first frame exists, so it is made that way rather than
;; rebuilt while init.el runs.  The modes and `default-frame-alist' also
;; cover later frames, `emacsclient -t' ones included.
(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(push '(fullscreen . maximized) default-frame-alist)
