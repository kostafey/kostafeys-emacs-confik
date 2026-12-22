;;; -*- lexical-binding: t -*-
(require 'cl-lib)
;;-------------------------------------------------------------------
;; imenu
;;
(require 'imenu)
;; Reload methods list on any save
(setq imenu-auto-rescan 1)
(setq imenu-max-item-length 600)
(setq imenu-max-items 200)

;;-------------------------------------------------------------------
;; imenu-list - the imenu index of the current buffer in the left side
;; window, the one `dirvish-side' takes: one shows in place of the other.
;; From takaxp's fork, which has fixes since bmag's last commit in 2021.
;;
(defvar imenu-list-buffer-name)
(declare-function dirvish-side--session-visible-p "dirvish-side" ())

(defun k/outline-side ()
  "Toggle the outline of the current buffer in the left side window.
Like `k/dirvish-side': hide it from its own window, select it when it
is visible, otherwise show it in place of the side tree."
  (interactive)
  (require 'imenu-list)
  (let ((win (get-buffer-window imenu-list-buffer-name)))
    (cond ((eq win (selected-window)) (imenu-list-minor-mode -1))
          (win (select-window win))
          (t (when-let* (((fboundp 'dirvish-side--session-visible-p))
                         (side (dirvish-side--session-visible-p)))
               ;; As `dirvish-side' hides the tree from its own window.
               (select-window side)
               (dirvish-quit))
             (with-current-buffer (window-buffer (selected-window))
               (imenu-list-minor-mode 1))))))

;; An imenu submenu has no position of its own.  Eglot puts the region of
;; a symbol with children in the `imenu-region' property of the submenu's
;; name, which imenu itself jumps to.  `org-imenu-get-tree' gives a
;; heading with subheadings twice instead: a submenu of them and, right
;; after it, an item of the same name to jump to the heading.  The outline
;; shows the submenu alone, which keeps the item's position.  RET on a
;; submenu with a position jumps there (TAB still folds it) and point
;; there highlights it.
(defun k/imenu-list--merge-parents (entries)
  "Return ENTRIES with each submenu merged with the item after it.
Only an item of the same name as the submenu just before it is merged:
the submenu keeps its position in the `k/imenu-list-position' property
of its name.  ENTRIES is not modified."
  (let (result)
    (while entries
      (let ((e (pop entries)))
        (if (not (imenu--subalist-p e))
            (push e result)
          (let ((twin (car entries))
                (name (car e)))
            (when (and twin (not (imenu--subalist-p twin))
                       (string= (car twin) name))
              (pop entries)
              (setq name (propertize name 'k/imenu-list-position
                                     (cdr twin))))
            (push (cons name (k/imenu-list--merge-parents (cdr e)))
                  result)))))
    (nreverse result)))

(defun k/imenu-list--entry-position (entry)
  "Return the raw position of ENTRY, nil for a submenu without one.
A submenu has the position `k/imenu-list--merge-parents' gives it, or
the start of the `imenu-region' of its name."
  (cond ((imenu--subalist-p entry)
         (let ((name (car entry)))
           (or (get-text-property 0 'k/imenu-list-position name)
               (car (get-text-property 0 'imenu-region name)))))
        ((listp (cdr entry)) (cadr entry))  ; a special entry of imenu
        (t (cdr entry))))

(defun k/imenu-list--collect-merged (&rest _)
  "Merge the parent items of the entries just collected."
  (setq imenu-list--imenu-entries
        (k/imenu-list--merge-parents imenu-list--imenu-entries)))

(defun k/imenu-list--ret-dwim (fn)
  "Jump to a submenu with a position, else call FN."
  (let* ((entry (imenu-list--find-entry))
         (pos (and (imenu--subalist-p entry)
                   (k/imenu-list--entry-position entry))))
    (if pos
        (imenu-list--goto-entry (cons (car entry) pos))
      (funcall fn))))

;; Each line is a button, and the keymap of buttons takes keys before the
;; mode's: TAB moves to the next button instead of folding, and RET runs
;; the button's action instead of `imenu-list-ret-dwim', for a submenu
;; folding it.  The buttons get TAB back, and the action jumps.
(defvar k/imenu-list-button-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map button-map)
    (define-key map (kbd "TAB") #'hs-toggle-hiding)
    map)
  "Keymap of the buttons in the imenu-list buffer.")

(defun k/imenu-list--button-keymap (&rest _)
  "Give the buttons of the imenu-list buffer `k/imenu-list-button-map'."
  (with-current-buffer (get-buffer imenu-list-buffer-name)
    (let ((inhibit-read-only t)
          (pos (point-min))
          button)
      ;; `next-button' skips a button at POS itself.
      (while (setq button (or (button-at pos) (next-button pos)))
        (button-put button 'keymap k/imenu-list-button-map)
        (setq pos (button-end button))))))

;; A submenu line starts with "+ ", which `hs-minor-mode' takes for the
;; start of a block (see `imenu-list-install-hideshow'): it stays in the
;; buffer for TAB to fold, but does not show.
(defun k/imenu-list--hide-fold-marks (&rest _)
  "Hide the \"+ \" before the submenus of the imenu-list buffer."
  (with-current-buffer (get-buffer imenu-list-buffer-name)
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward "^\\s-*\\(\\+ \\)" nil t)
          (put-text-property (match-beginning 1) (match-end 1)
                             'display ""))))))

(defun k/imenu-list--depth-string (depth)
  "Return the indent of an entry at DEPTH: two spaces a level.
`imenu-list--depth-string' adds a third space below the top level.
Folding needs only an entry more indented than its submenu."
  (make-string (* 2 depth) ?\s))

(defun k/imenu-list--action-toggle-hs (fn event)
  "Jump to the submenu of EVENT if it has a position, else call FN."
  (let ((window (posn-window (event-end event)))
        (pos (posn-point (event-end event)))
        (ilist-buffer (get-buffer imenu-list-buffer-name)))
    (if (and (windowp window)
             (eq (window-buffer window) ilist-buffer)
             (with-current-buffer ilist-buffer
               (save-excursion
                 (goto-char pos)
                 (k/imenu-list--entry-position (imenu-list--find-entry)))))
        (progn (select-window window)
               (goto-char pos)
               (imenu-list-ret-dwim))
      (funcall fn event))))

(defun k/imenu-list--current-entry ()
  "Like `imenu-list--current-entry', counting submenus with a position."
  (let ((point-pos (point-marker))
        (offset (point-min-marker))
        (get-pos-fn (imenu-list-position-translator))
        match-entry)
    (dolist (entry imenu-list--line-entries match-entry)
      (when-let* ((raw (k/imenu-list--entry-position entry))
                  (pos (funcall get-pos-fn raw)))
        (when (imenu-list-<= offset pos point-pos)
          (setq offset pos
                match-entry entry))))))

(defun k/imenu-list--side-width (window)
  "Make WINDOW as wide as the side tree of Dirvish.
`window-width' in a display action sets the total width, fringes and
divider included; `dirvish-side' sets the width of the text area."
  (let ((width (max (or (bound-and-true-p dirvish-side-width) 35)
                    window-min-width)))
    (ignore-errors
      (window-resize window (- width (window-body-width window)) t))))

(defun k/imenu-list-setup ()
  "Set up the imenu-list buffer: no line numbers, as in the Dirvish tree."
  (display-line-numbers-mode -1))

(use-package imenu-list
  :straight '(imenu-list :type git :host github
                         :repo "takaxp/imenu-list" :branch "master")
  :defer t
  :custom
  (imenu-list-focus-after-activation t)
  :bind (("M-`" . k/outline-side)
         :map imenu-list-major-mode-map
         ("`"   . imenu-list-quit-window))
  :hook (imenu-list-major-mode . k/imenu-list-setup)
  :config
  ;; The package splits the frame root window for its buffer; take the
  ;; side window of `dirvish-side' instead, with its width and parameters.
  (setq display-buffer-alist
        (cons `(,(concat "\\`" (regexp-quote imenu-list-buffer-name) "\\'")
                display-buffer-in-side-window
                (side . left) (slot . -1)
                (window-width . k/imenu-list--side-width)
                (dedicated . t)
                (window-parameters . ((no-delete-other-windows . t))))
              (cl-remove-if (lambda (entry)
                              (and (consp (cdr entry))
                                   (eq (cadr entry) 'imenu-list-display-buffer)))
                            display-buffer-alist)))
  (advice-add 'imenu-list-collect-entries :after #'k/imenu-list--collect-merged)
  (advice-add 'imenu-list-ret-dwim :around #'k/imenu-list--ret-dwim)
  (advice-add 'imenu-list--action-toggle-hs :around
              #'k/imenu-list--action-toggle-hs)
  (advice-add 'imenu-list-insert-entries :after #'k/imenu-list--button-keymap)
  (advice-add 'imenu-list-insert-entries :after
              #'k/imenu-list--hide-fold-marks)
  (advice-add 'imenu-list--depth-string :override
              #'k/imenu-list--depth-string)
  (advice-add 'imenu-list--current-entry :override
              #'k/imenu-list--current-entry))

;; Ghostel's semi-char mode would send the key on to the program.
(with-eval-after-load 'ghostel
  (define-key ghostel-semi-char-mode-map (kbd "M-`") #'k/outline-side))

;;-------------------------------------------------------------------
;; eglot inlay hints
;;
;; Turned off, `eglot-inlay-hints-mode' keeps the region it last asked
;; the server for and the timer about to ask for the next one.  Turned
;; on again over the same text on screen, it is handed that region
;; again, takes it as done and shows no hints; the timer, left to run,
;; paints hints with the mode off.  An eglot bug, bug#82512: the mode
;; drops neither.
(defvar eglot-inlay-hints-mode)
(defvar eglot--outstanding-inlay-regions-timer)
(defvar eglot--outstanding-inlay-hints-region)
(defvar eglot--outstanding-inlay-hints-last-region)

(defun k/eglot-inlay-hints-forget ()
  "Drop the pending inlay hint region and timer once the mode is off."
  (unless eglot-inlay-hints-mode
    (when eglot--outstanding-inlay-regions-timer
      (cancel-timer eglot--outstanding-inlay-regions-timer))
    (setq eglot--outstanding-inlay-regions-timer nil
          eglot--outstanding-inlay-hints-region (cons nil nil)
          eglot--outstanding-inlay-hints-last-region nil)))

(add-hook 'eglot-inlay-hints-mode-hook #'k/eglot-inlay-hints-forget)

(provide 'ide)
