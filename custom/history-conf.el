;;; -*- lexical-binding: t -*-
;;-------------------------------------------------------------------
;; History
;; To have a menu of recently opened files
(recentf-mode 1)
(setq recentf-max-saved-items 300)

(defun choose-from-recentf ()
  "Use ido to select a recently opened file from the `recentf-list'"
  (interactive)
  (find-file (completing-read "Open file: " recentf-list nil t)))

;;-------------------------------------------------------------------
;; session
;; Save session before exit
(desktop-save-mode t)
;; Save file buffer encoding
(add-to-list 'desktop-locals-to-save 'buffer-file-coding-system)

;; Do not carry a tags table across sessions.  `desktop-globals-to-save'
;; holds `tags-file-name' and `tags-table-list' by default, so a TAGS file
;; visited once is restored at every startup, long after the project it
;; belonged to is gone.  The hook clears what an already written desktop
;; file still restores.
(dolist (var '(tags-file-name tags-table-list))
  (setq desktop-globals-to-save (delq var desktop-globals-to-save)))

(add-hook 'desktop-after-read-hook
          (lambda ()
            (setq tags-file-name nil
                  tags-table-list nil)))

;; Every night at 01:00 kill the buffers no window has shown for a week.
;; Buffers with unsaved changes, a live process or a window are kept, and
;; so are *scratch* and *Messages*.  The age survives restarts: desktop
;; saves `buffer-display-time'.
(defun k/clean-buffer-list ()
  "Run `clean-buffer-list', logging one line about the buffers it killed.
`clean-buffer-list' itself logs a line about every buffer it looks at."
  (interactive)
  (let ((names (mapcar (lambda (buffer) (cons buffer (buffer-name buffer)))
                       (buffer-list))))
    (let ((inhibit-message t)
          (message-log-max nil))
      (clean-buffer-list))
    (let ((killed (delq nil (mapcar (lambda (entry)
                                      (unless (buffer-live-p (car entry))
                                        (cdr entry)))
                                    names))))
      (message "[%s] clean-buffer-list: %s"
               (format-time-string "%F %R")
               (if killed
                   (format "killed %d: %s" (length killed)
                           (string-join killed ", "))
                 "nothing to kill")))))

(setq clean-buffer-list-delay-general 7)
(setq midnight-hook '(k/clean-buffer-list))
(midnight-mode 1)

;;-------------------------------------------------------------------
;; Put autosave files (ie #foo#) and backup files (ie foo~) in /tmp/.
(setq auto-save-file-name-transforms `((".*" ,temporary-file-directory t)))
(setq backup-directory-alist `((".*" . ,temporary-file-directory)))

(provide 'history-conf)

