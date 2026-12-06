;;; basic-switch-language.el -- Use cyrillic keys for commands input.  -*- lexical-binding: t -*-

;;------------------------------------------------------------------
;; emacs version 24 or later
;; ©juri_jurta, hakubo `http://ru-emacs.livejournal.com/82428.html'

(defun reverse-input-method (input-method)
  "Build the reverse mapping of single letters from INPUT-METHOD."
  (interactive
   (list (read-input-method-name "Use input method (default current): ")))
  (if (and input-method (symbolp input-method))
      (setq input-method (symbol-name input-method)))
  (let ((current current-input-method)
        (modifiers '(nil (control) (meta) (control meta))))
    (when input-method
      (activate-input-method input-method))
    (when (and current-input-method quail-keyboard-layout)
      (setq normal-local-function-key-map (copy-keymap local-function-key-map))
      (dolist (map (cdr (quail-map)))
        (let* ((to (car map))
               (from (quail-get-translation
                      (cadr map) (char-to-string to) 1)))
          (when (and (characterp from) (characterp to))
            (dolist (mod modifiers)
              (define-key local-function-key-map
                (vector (append mod (list from)))
                (vector (append mod (list to)))))))))
    (when input-method
      (activate-input-method current))))

(reverse-input-method "cyrillic-jcuken")

(defun k/read-passwd-untranslated (orig-fun &rest args)
  "Call ORIG-FUN, `read-passwd', with ARGS and no Cyrillic key translation."
  (let ((local-function-key-map nil))
    (apply orig-fun args)))

(advice-add 'read-passwd :around #'k/read-passwd-untranslated)

(provide 'basic-switch-language)
