;;; translate-conf.el  -*- lexical-binding: t -*-

(use-package google-translate
  :straight '(google-translate :type git :host github
			                         :repo "atykhonov/google-translate"
                               :branch "master")
  :bind (("C-c T" . google-translate-smooth-translate)
         ("C-c t" . google-translate-at-point))
  ;; Add translation to kill-ring after translate commands if it's `t'.
  :custom (google-translate-translation-to-kill-ring t))

(provide 'translate-conf)
