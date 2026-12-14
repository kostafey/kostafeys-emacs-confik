;;; file-ops.el --- Some handy file & buffer operations.  -*- lexical-binding: t -*-

;; Function that kills the current buffer and removes
;; the file it is connected to.
(defun delete-this-buffer-and-file ()
  "Removes file connected to current buffer and kills buffer."
  (interactive)
  (let ((filename (buffer-file-name))
        (buffer (current-buffer))
        (name (buffer-name)))
    (if (not (and filename (file-exists-p filename)))
        (error "Buffer '%s' is not visiting a file!" name)
      (when (yes-or-no-p "Are you sure you want to remove this file? ")
        (delete-file filename)
        (kill-buffer buffer)
        (message "File '%s' successfully removed" filename)))))

(defun rename-file-of-buffer (new-name)
  "Rename the file visited by the current buffer, and the buffer, to NEW-NAME.
Interactively, prompt with the file name, without its directory, to
edit.  A relative NEW-NAME stays in the directory of the file.  Refuse
when another buffer already has that name; ask before replacing an
existing file.  To move the file elsewhere, see `rename-visited-file'."
  (interactive
   (progn
     (unless buffer-file-name
       (user-error "Buffer `%s' is not visiting a file" (buffer-name)))
     (list (read-string "New name: "
                        (file-name-nondirectory buffer-file-name)))))
  (unless buffer-file-name
    (user-error "Buffer `%s' is not visiting a file" (buffer-name)))
  (let* ((new-file (expand-file-name new-name
                                     (file-name-directory buffer-file-name)))
         (other (get-buffer (file-name-nondirectory new-file))))
    (cond
     ((string= new-file buffer-file-name)
      (message "File name unchanged"))
     ((and other (not (eq other (current-buffer))))
      (user-error "A buffer named `%s' already exists" (buffer-name other)))
     (t
      (when (file-exists-p buffer-file-name)
        (rename-file buffer-file-name new-file 1))
      (set-visited-file-name new-file nil t)))))

;; Old name of `rename-visited-file', for M-x.
(defalias 'move-buffer-file #'rename-visited-file)

(defun k/rename-buffer (newname &optional unique)
  "Like `rename-buffer', but prompt with the current buffer name to edit.
With a prefix argument UNIQUE, make NEWNAME unique by appending <N>."
  (interactive
   (list (read-string "Rename buffer (to new name): "
                      (buffer-name) 'buffer-name-history)
         current-prefix-arg))
  (rename-buffer newname unique))

(defun file-ops-native-path (file)
  "Return FILE as the system writes paths.
On Windows with backslashes and an upper-case drive letter."
  (if (eq system-type 'windows-nt)
      (let ((uri (replace-regexp-in-string "/" "\\\\" file)))
        (concat (upcase (substring uri 0 1))
                (substring uri 1)))
    file))

(defun copy-to-clipboard-buffer-file-path ()
  "Copy current file path to the clipboard."
  (interactive)
  (let* ((value (file-ops-native-path (buffer-file-name)))
         (result (kill-new value)))
    (message "%s" value)
    result))

(defun copy-to-clipboard-buffer-file-name ()
  "Copy current file name to the clipboard."
  (interactive)
  (let* ((value (file-name-nondirectory (buffer-file-name)))
         (result (kill-new value)))
    (message "%s" value)
    result))

(defun file-ops--line-reference ()
  "Return the current line number, or \"START-END\" over an active region.

A region ending at the beginning of a line does not reach into that
line -- selecting three whole lines leaves point on the fourth -- so
that last line is dropped and the range reads 5-7 rather than 5-8.
A region inside a single line reads as that one line, not a range."
  (if (use-region-p)
      (let* ((beg (region-beginning))
             (end (region-end))
             (end (if (and (> end beg)
                           (= end (save-excursion
                                    (goto-char end)
                                    (line-beginning-position))))
                      (1- end)
                    end))
             (first (line-number-at-pos beg))
             (last (line-number-at-pos end)))
        (if (= first last)
            (number-to-string first)
          (format "%d-%d" first last)))
    (number-to-string (line-number-at-pos))))

(defun copy-file-name-and-line ()
  "Copy the current buffer's file name and line number to the clipboard.

With an active region, copy the range of lines it spans instead, as
file.java:5-10."
  (interactive)
  (if (buffer-file-name)
      (let ((formatted-string (format "%s:%s"
                                      (file-name-nondirectory (buffer-file-name))
                                      (file-ops--line-reference))))
        (kill-new formatted-string)
        (message "%s" formatted-string))
    (message "This buffer is not visiting a file.")))

(defun copy-file-path-and-line ()
  "Copy the current buffer's file path and line number to the clipboard.

With an active region, copy the range of lines it spans instead, as
/path/to/file.java:5-10."
  (interactive)
  (if (buffer-file-name)
      (let ((formatted-string (format "%s:%s"
                                      (file-ops-native-path (buffer-file-name))
                                      (file-ops--line-reference))))
        (kill-new formatted-string)
        (message "%s" formatted-string))
    (message "This buffer is not visiting a file.")))

(defun copy-to-clipboard-buffer-line-number ()
  "Copy current line number to the clipboard."
  (interactive)
  (let ((result (kill-new
                 (number-to-string
                  (line-number-at-pos (point))))))
    (message result)
    result))

(defun copy-to-clipboard-git-branch ()
  "Copy current branch name to the clipboard."
  (interactive)
  (let* ((branch (car (vc-git-branches)))
         (result (kill-new branch)))
    (message result)
    result))

(provide 'file-ops)

;;; file-ops.el ends here
