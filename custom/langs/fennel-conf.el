;;; fennel-conf.el  -*- lexical-binding: t -*-

(use-package fennel-mode
  :straight '(fennel-mode :type git :host github
			                    :repo "emacsmirror/fennel-mode" :branch "master")
  :defer t
  :config
  (progn
    (setq fennel-program "fennel --repl")))

(provide 'fennel-conf)
