;;; codex-conf.el --- Configure Codex IDE integration -*- lexical-binding: t; -*-

;; codex-ide loads on the first of these commands.
(autoload 'codex-ide "codex-ide" nil t)
(autoload 'codex-ide-send-region "codex-ide" nil t)

;; Organic Green's `organic-green' color, also used for successful tool markers.
(with-eval-after-load 'codex-ide
  (set-face-attribute 'codex-ide-working nil :foreground "#119011"))

;; Preserve the personal names used before the implementation became a package.
(when (boundp 'k/codex-cli)
  (setq codex-ide-cli (symbol-value 'k/codex-cli)))
(defvaralias 'k/codex-cli 'codex-ide-cli)
(defalias 'k/codex #'codex-ide)
(defalias 'k/codex-send-region #'codex-ide-send-region)
(defalias 'k/codex-insert-newline #'codex-ide-insert-newline)

(define-key k/tools-map (kbd "j") #'k/codex)
(define-key k/tools-map (kbd "J") #'k/codex-send-region)

(provide 'codex-conf)
;;; codex-conf.el ends here
