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
