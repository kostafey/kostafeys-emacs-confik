;;; mermaid-ascii.el --- Render Mermaid diagrams in comments as text.  -*- lexical-binding: t -*-

;;; Copyright (C) 2026 Kostafey <kostafey@gmail.com>

;; This file is not part of GNU Emacs.

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 2, or (at your option)
;;; any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program; if not, write to the Free Software Foundation,
;;; Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA.  */

;;; Commentary:

;; Draws a Mermaid diagram written in a code comment as text, with the
;; mermaid-ascii tool: https://github.com/AlexanderGrooff/mermaid-ascii
;;
;;   go install github.com/AlexanderGrooff/mermaid-ascii@latest
;;
;; Write the diagram between the begin and output markers, then run
;; `mermaid-ascii-run' anywhere inside the block.  The text between the
;; output and end markers is replaced with the drawing:
;;
;; mermaid-ascii::begin
;; graph TD
;;   A[write a diagram] --> B[run mermaid-ascii-run]
;;   B --> C[get the drawing below]
;; mermaid-ascii::output
;; mermaid-ascii::end
;;
;; Each marker sits on its own line.  Whatever precedes the begin marker
;; on its line (";; ", "// ", "# ", " * " or nothing) is the line prefix:
;; it is stripped from the diagram lines before rendering and put before
;; every line of the drawing.  So the block works in any comment syntax,
;; and in plain text, without starting the buffer's major mode anywhere.

;;; Code:

(require 'subr-x)

(defgroup mermaid-ascii nil
  "Render Mermaid diagrams in comments as text."
  :group 'tools)

(defcustom mermaid-ascii-program "mermaid-ascii"
  "The mermaid-ascii executable."
  :type 'string)

(defcustom mermaid-ascii-args nil
  "Extra arguments for `mermaid-ascii-program'.
For example (\"--ascii\") draws with plain ASCII instead of box-drawing
characters."
  :type '(repeat string))

(defcustom mermaid-ascii-begin "mermaid-ascii::begin"
  "Marker of the line that starts a diagram block."
  :type 'string)

(defcustom mermaid-ascii-output "mermaid-ascii::output"
  "Marker of the line that separates the diagram from its drawing."
  :type 'string)

(defcustom mermaid-ascii-end "mermaid-ascii::end"
  "Marker of the line that ends a diagram block."
  :type 'string)

(defun mermaid-ascii--block ()
  "Return the block around point as (PREFIX SRC-BEG SRC-END OUT-BEG OUT-END).
PREFIX is the text before the begin marker on its line.  The diagram
lies between SRC-BEG and SRC-END, the drawing between OUT-BEG and
OUT-END.  Return nil when point is not inside a block."
  (save-excursion
    (let ((origin (point)))
      (end-of-line)
      (when-let* ((begin (and (search-backward mermaid-ascii-begin nil t)
                              (line-beginning-position)))
                  (prefix (buffer-substring-no-properties begin (point)))
                  (end (and (search-forward mermaid-ascii-end nil t)
                            (line-beginning-position)))
                  ((<= origin (line-end-position)))
                  (output (progn
                            (goto-char begin)
                            (and (search-forward mermaid-ascii-output end t)
                                 (line-beginning-position))))
                  (src-beg (progn (goto-char begin)
                                  (line-beginning-position 2)))
                  (out-beg (progn (goto-char output)
                                  (line-beginning-position 2)))
                  ((<= src-beg output))
                  ((<= out-beg end)))
        (list prefix src-beg output out-beg end)))))

(defun mermaid-ascii--uncomment (text prefix)
  "Strip PREFIX from the start of each line of TEXT.
A blank comment line may carry PREFIX without its trailing spaces."
  (let ((bare (string-trim-right prefix)))
    (mapconcat (lambda (line)
                 (cond ((string-prefix-p prefix line)
                        (substring line (length prefix)))
                       ((string-prefix-p bare line)
                        (substring line (length bare)))
                       (t line)))
               (split-string text "\n")
               "\n")))

(defun mermaid-ascii--comment (text prefix)
  "Put PREFIX before each line of TEXT, dropping trailing whitespace."
  (mapconcat (lambda (line)
               (concat (string-trim-right (concat prefix line)) "\n"))
             (split-string (string-trim-right text) "\n")
             ""))

(defun mermaid-ascii--render (src)
  "Return the drawing of the Mermaid diagram SRC.
Signal a `user-error' with the tool's message when it fails."
  (unless (executable-find mermaid-ascii-program)
    (user-error "%s not found, install it with: %s" mermaid-ascii-program
                "go install github.com/AlexanderGrooff/mermaid-ascii@latest"))
  (let* ((coding-system-for-read 'utf-8)
         (coding-system-for-write 'utf-8)
         (file (make-temp-file "mermaid-ascii" nil ".mermaid" src)))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process mermaid-ascii-program nil t nil
                               (append mermaid-ascii-args (list "-f" file)))))
            (unless (eql status 0)
              (user-error "%s failed: %s" mermaid-ascii-program
                          (string-trim (buffer-string))))
            (buffer-string)))
      (delete-file file))))

;;;###autoload
(defun mermaid-ascii-run ()
  "Draw the Mermaid diagram of the block around point into its output.
See the commentary of mermaid-ascii.el for the block layout."
  (interactive)
  (pcase-let ((`(,prefix ,src-beg ,src-end ,out-beg ,out-end)
               (or (mermaid-ascii--block)
                   (user-error "Not in a %s block" mermaid-ascii-begin))))
    (let ((result (mermaid-ascii--comment
                   (mermaid-ascii--render
                    (mermaid-ascii--uncomment
                     (buffer-substring-no-properties src-beg src-end) prefix))
                   prefix)))
      (save-excursion
        (delete-region out-beg out-end)
        (goto-char out-beg)
        (insert result))
      (when (fboundp 'k/flash-region)
        (k/flash-region out-beg (+ out-beg (length result))))
      (message "Rendered the Mermaid diagram."))))

(provide 'mermaid-ascii)

;;; mermaid-ascii.el ends here
