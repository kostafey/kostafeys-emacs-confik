;;; basic-switch-language.el -- Use cyrillic keys for commands input.  -*- lexical-binding: t -*-

;;------------------------------------------------------------------
;; emacs version 24 or later
;; ©juri_jurta, hakubo `http://ru-emacs.livejournal.com/82428.html'

(defun k/transient-reverse-key (from to)
  "A `key-translation-map' binding that reads FROM as TO in transient menus.
`function-key-map' takes a key for its Latin twin only where no keymap
binds it, and a transient menu binds every key while it reads them: there
a Cyrillic key would reach the menu as itself.  The binding returns TO
while a transient's keymap is active and binds TO but not FROM, and FROM
otherwise."
  (lambda (_prompt)
    (let ((map (bound-and-true-p transient--transient-map)))
      (if (and (keymapp map)
               (memq map overriding-terminal-local-map)
               (let ((def (lookup-key map to)))
                 (and def (not (integerp def))))
               (let ((def (lookup-key map from)))
                 (or (not def) (integerp def))))
          to
        from))))

(defun reverse-input-method (input-method)
  "Build the reverse mapping of single letters from INPUT-METHOD.
The mapping goes to `function-key-map', which every terminal's
`local-function-key-map' inherits from, so it applies to `emacsclient -t'
frames too.  `key-translation-map' gets it for transient menus, see
`k/transient-reverse-key'."
  (interactive
   (list (read-input-method-name "Use input method (default current): ")))
  (if (and input-method (symbolp input-method))
      (setq input-method (symbol-name input-method)))
  (let ((current current-input-method)
        (modifiers '(nil (control) (meta) (control meta))))
    (when input-method
      (activate-input-method input-method))
    (when (and current-input-method quail-keyboard-layout)
      (dolist (map (cdr (quail-map)))
        (let* ((to (car map))
               (from (quail-get-translation
                      (cadr map) (char-to-string to) 1)))
          (when (and (characterp from) (characterp to))
            (dolist (mod modifiers)
              (let ((from-key (vector (event-convert-list
                                       (append mod (list from)))))
                    (to-key (vector (event-convert-list
                                     (append mod (list to))))))
                (define-key function-key-map from-key to-key)
                (define-key key-translation-map from-key
                  (k/transient-reverse-key from-key to-key))))))))
    (when input-method
      (activate-input-method current))))

(reverse-input-method "cyrillic-jcuken")

(provide 'basic-switch-language)
