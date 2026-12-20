;;; completition-corfu-conf.el -- COmpletion in Region FUnction configuration  -*- lexical-binding: t -*-

;; fzf scoring as a C dynamic module.  The repository ships prebuilt modules
;; under bin/, Windows x86-64 included, so compilation is not necessary;
;; `fussy' loads it on first use, see `fzf-native-ensure-loaded'.
(use-package fzf-native
  :straight '(fzf-native :type git :host github
			                   :repo "dangduc/fzf-native" :branch "main"
			                   :files (:defaults "bin"))
  :defer t)

(use-package fussy
  :straight '(fussy :type git :host github
			              :repo "jojojames/fussy" :branch "main")
  :config
  ;; Filter and score with `fzf-native' rather than the Lisp `flx', which
  ;; slows down `project-find-file' in large projects when a short query
  ;; matches many file names.  This also replaces `fussy-filter-flex',
  ;; whose regexp backtracks badly as the input grows longer.
  (fussy-setup-fzf))

(use-package corfu
  :straight '(corfu :type git :host github
			              :repo "minad/corfu" :branch "main")

  :init
  ;; Recommended: Enable Corfu globally.  Recommended since many modes provide
  ;; Capfs and Dabbrev can be used globally (M-/).  See also the customization
  ;; variable `global-corfu-modes' to exclude certain modes.
  (global-corfu-mode)

  ;; Enable optional extension modes:
  (corfu-history-mode)
  (corfu-popupinfo-mode)

  ;; Enable auto completion, configure delay and quitting.
  ;; There is no trigger chars option in `corfu', a mode-specific command
  ;; bound to the trigger char is used instead, e.g. `ejc-dot-pressed'
  ;; with `ejc-complete-on-dot' set - see custom/ejc-sql-conf.el
  (setq corfu-auto t
        corfu-auto-delay 0.2
        corfu-auto-prefix 2
        corfu-quit-no-match 'separator) ;; or t

  (defun k/corfu-mode-hook ()
    ;; Settings only for Corfu
    (setq-local completion-styles '(basic substring partial-completion fussy)))
  (add-hook 'corfu-mode-hook #'k/corfu-mode-hook)

  :bind
  (:map corfu-map
   ("<prior>" . corfu-scroll-down)
   ("<next>" . corfu-scroll-up)
   ("<left>" . (lambda () (interactive) (corfu-quit) (backward-char)))
   ("<right>" . (lambda () (interactive) (corfu-quit) (forward-char))))

  :config
  ;; A candidate is taken with TAB.  RET takes one only when it was chosen
  ;; in the popup (`corfu-next', `corfu-previous', ...); while the
  ;; preselected first candidate or the prompt is current, RET is a plain
  ;; new line.  Where the filter returns nil the key falls through
  ;; `corfu-map' to the major mode's own RET, and the popup closes once
  ;; point leaves the completed region.  In `eshell-mode' RET always falls
  ;; through to `eshell-send-input': a candidate chosen in the popup is
  ;; inserted first (`corfu-preview-current'), and the command runs in the
  ;; same keystroke.
  (defun k/corfu-ret-filter (cmd)
    (and (not (derived-mode-p 'eshell-mode))
         (>= corfu--index 0)
         (/= corfu--index corfu--preselect)
         cmd))
  (define-key corfu-map (kbd "RET")
              `(menu-item "" corfu-insert :filter k/corfu-ret-filter)))

;;-------------------------------------------------------------------
;; No tags completion
;;
;; `tags-completion-at-point-function' is the stock Emacs value of
;; `completion-at-point-functions', so corfu reaches it in every buffer that
;; has no capf of its own, and it visits the tags table on the way.  Nothing
;; in this configuration builds a TAGS file, so all it ever produces is
;; "File ... does not exist" for a table left over from some old session -
;; see `history-conf.el', where `desktop' is told to stop restoring one.
;; Words in prose come from the dictionaries in `dict-conf.el' instead.
(setq-default completion-at-point-functions
              (delq 'tags-completion-at-point-function
                    (default-value 'completion-at-point-functions)))

(provide 'completition-corfu-conf)
