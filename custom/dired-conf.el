;;; -*- lexical-binding: t -*-
(require 'cl-lib)
(require 'project-conf)                 ; for `k/project-root'
;;-------------------------------------------------------------------

;; Keep a single dired buffer: going into a directory (RET) or up (^)
;; replaces the current one instead of adding another.
(setq dired-kill-when-opening-new-dired-buffer t)

;; dired
(setq dired-omit-files
      (rx (or (seq bol (? ".") "#")
              (seq bol "." eol))))

(add-hook 'dired-mode-hook 'dired-omit-mode)

(defun dired-home ()
  "Go to dots .. line."
  (interactive)
  (k/buffer-beginning)
  (k/char-forward)
  (k/char-forward)
  (k/line-next))

(defun dired-end ()
  "Go to the last of selectable directory items."
  (interactive)
  (k/buffer-end)
  (k/line-previous)
  (k/line-end))

(defun dired-open ()
  "Open or obtain focus of the dired buffer."
  (interactive)
  (let ((current-dir default-directory))
    (if (eframe-pop-buffer 'dired-mode)
        (progn
          (eframe-kill-buffer)
          (dired current-dir))
      (dired current-dir))))

(global-set-key (kbd "<f5>") 'dired-open)

(defun copy-to-clipboard-dired-current-directory ()
  "Copy current directory path to the clipboard."
  (interactive)
  (let ((result (kill-new (dired-current-directory))))
    (message result)
    result))

(with-eval-after-load 'dired
  (define-key dired-mode-map (kbd "DEL") 'dired-up-directory)
  (define-key dired-mode-map (kbd "M-p")
              'copy-to-clipboard-dired-current-directory)
  (define-key dired-mode-map (kbd "C-<home>") 'dired-home)
  (define-key dired-mode-map (kbd "C-<end>") 'dired-end)
  (define-key dired-mode-map (kbd "C-M-d") 'dired-find-file)
  ;; No `dired-next-subdir': the global `k/project-find-file' instead.
  (define-key dired-mode-map (kbd "C-M-n") nil))

;;-------------------------------------------------------------------
;; dirvish - Dired with expandable subtrees and a project tree in a
;; side window.  Its buffers stay in `dired-mode' and its keymap
;; inherits `dired-mode-map', so the settings above apply there too.
;;
(defun k/dirvish-quit ()
  "Quit the current Dirvish session and only its windows.
`dirvish-quit' keeps calling `quit-window' while the selected window
shows any Dirvish session, so quitting the side tree next to a Dired
window quits that Dired window too."
  (interactive)
  (when-let* ((dv (dirvish-curr))
              (ct 0)
              (max-c (length (dv-roots dv))))
    (dirvish--clear-session dv t)
    (while (and (eq (dirvish-curr) dv) (<= ct max-c))
      (cl-incf ct)
      (quit-window))))

(defun k/dirvish-side ()
  "Toggle the side tree like `dirvish-side', showing the current file.
When the tree is visible, `dirvish-side' only selects it; first move it
to the line of this buffer's file, expanding the subtrees on the way
and switching the tree to the file's project if needed.  The project
root is the one `k/project-root' finds."
  (interactive)
  (require 'dirvish-side)
  (when buffer-file-name
    (dirvish-side--auto-jump))
  (call-interactively #'dirvish-side))

;; `dirvish-side' opens the tree at `dirvish--vc-root-dir' of the buffer,
;; and `dirvish-side--auto-jump' moves the tree there for a file outside it.
;; That is `vc-root-dir', the innermost repository: a file of a repository
;; nested in the project's own -- notes kept in a "notes/" repository of
;; their own, say -- would get a tree of "notes/" alone.  The tree takes the
;; root `k/multi-magit-project-status' covers instead.  Only these two
;; functions: dirvish-peek expands `project-file' candidates against
;; `dirvish--vc-root-dir' too, and those are relative to the root of
;; `project-current'.
(defun k/dirvish-side--project-root (fn &rest args)
  "Call FN with ARGS, the project root of Dirvish being `k/project-root'."
  (cl-letf (((symbol-function 'dirvish--vc-root-dir) #'k/project-root))
    (apply fn args)))

(with-eval-after-load 'dirvish-side
  (advice-add 'dirvish-side :around #'k/dirvish-side--project-root)
  (advice-add 'dirvish-side--auto-jump
              :around #'k/dirvish-side--project-root))

(defun k/dirvish-render-deselected (window)
  "Render the line highlight of Dirvish WINDOW as unfocused.
Dirvish renders it only while one of its windows is selected, so a
window left for a non-Dirvish one keeps the focused `dirvish-hl-line'.
The window that started the active minibuffer keeps it on purpose."
  (unless (memq window (list (selected-window)
                             (minibuffer-selected-window)))
    (when (and (window-live-p window)
               (with-current-buffer (window-buffer window) (dirvish-curr)))
      (dirvish--render-attrs window (selected-window)))))

(defun k/dirvish-dired-setup ()
  "Set up a Dired buffer, which Dirvish displays.
No line numbers; the line highlight of deselected windows is
rendered as unfocused."
  (display-line-numbers-mode -1)
  (add-hook 'window-selection-change-functions
            #'k/dirvish-render-deselected nil t))

(defun k/dirvish-subtree-toggle ()
  "Expand or collapse the directory at point; do nothing on a file.
On a file `dirvish-subtree-toggle' visits it in the next window."
  (interactive)
  (let ((file (dired-get-filename nil t)))
    (when (and file (file-directory-p file))
      (dirvish-subtree-toggle))))

(defun k/dirvish-up-directory ()
  "Go to the parent directory, inside an expanded subtree to its line.
There `dired-up-directory' does not find the line of the subtree's
directory and lists the parent directory in place of the tree."
  (interactive)
  (if (and (featurep 'dirvish-subtree) (dirvish-subtree--parent))
      (dirvish-subtree-up)
    (dired-up-directory)))

(use-package dirvish
  :straight `(dirvish
              :type git :host nil
              :repo ,(pcase system-type
                       ('windows-nt
                        "https://github.com/alexluigit/dirvish.git")
                       ('gnu/linux
                        "git@github.com:alexluigit/dirvish.git"))
              :branch "main"
              :files (:defaults "extensions/*.el"))
  :demand t
  :custom
  ;; The order matters: `vc-state' and `subtree-state' go first.
  (dirvish-attributes '(vc-state subtree-state file-size))
  (dirvish-side-attributes '(vc-state subtree-state))
  ;; Directories opened by `dired' commands keep the details and the
  ;; cursor; the side tree and full-frame Dirvish hide them.
  (dirvish-hide-details '(dirvish dirvish-fd dirvish-side))
  (dirvish-hide-cursor '(dirvish dirvish-fd dirvish-side))
  ;; Without `no-other-window', so windmove (M-<arrows>) and
  ;; `other-window' reach the side tree like any other window.
  (dirvish-side-window-parameters '((no-delete-other-windows . t)))
  ;; No ".." line in each expanded subtree.
  (dirvish-subtree-listing-switches "-lA")
  :custom-face
  ;; No line highlight in a Dirvish window without focus.
  (dirvish-hl-line-inactive ((t nil)))
  :hook (dired-mode . k/dirvish-dired-setup)
  :bind (("M-`" . k/dirvish-side)
         ("M-/" . k/dirvish-side)
         ("M-<escape>" . k/dirvish-side)
         :map dirvish-mode-map
         ("`" . dirvish-quit)
         ("<escape>" . dirvish-quit)
         ("TAB" . k/dirvish-subtree-toggle)
         ("DEL" . k/dirvish-up-directory))
  :config
  (advice-add 'dirvish-quit :override #'k/dirvish-quit)
  ;; Windows takes Alt+Esc for itself unless Emacs registers it as a
  ;; hot key, which holds only while an Emacs frame has focus.
  (when (fboundp 'w32-register-hot-key)
    (w32-register-hot-key (kbd "M-<escape>")))
  (dirvish-override-dired-mode))

;; Ghostel's semi-char mode would send these keys on to the program.
(with-eval-after-load 'ghostel
  (define-key ghostel-semi-char-mode-map (kbd "M-`") #'k/dirvish-side)
  (define-key ghostel-semi-char-mode-map (kbd "M-/") #'k/dirvish-side)
  (define-key ghostel-semi-char-mode-map (kbd "M-<escape>")
              #'k/dirvish-side))

(provide 'dired-conf)

;;; dired-conf.el ends here
