;;; graph-easy.el --- Render Graph::Easy diagrams in comments as text.  -*- lexical-binding: t -*-

;;; Copyright (C) 2019 - 2026 Kostafey <kostafey@gmail.com>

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

;; Draws a diagram written in a code comment as text, with the
;; Graph::Easy tool: https://metacpan.org/dist/Graph-Easy
;;
;;   cpanm Graph::Easy
;;
;; Write the diagram between the begin and output markers, then run
;; `graph-easy-run' anywhere inside the block.  The text between the
;; output and end markers is replaced with the drawing:
;;
;; graph-easy::begin
;; graph { flow: south; }
;; [ write a diagram ] --> [ run graph-easy-run ] -->
;; [ get the drawing below ]
;; graph-easy::output
;; graph-easy::end
;;
;; The drawing is plain ASCII, or Unicode box drawing with
;; `graph-easy-format' set to `boxart'.  The input is the Graph::Easy
;; notation; DOT works too, with ("--from=dot") in `graph-easy-args'.
;;
;; Each marker sits on its own line.  Whatever precedes the begin marker
;; on its line (";; ", "// ", "# ", " * " or nothing) is the line prefix:
;; it is stripped from the diagram lines before rendering and put before
;; every line of the drawing.  So the block works in any comment syntax,
;; and in plain text, without starting the buffer's major mode anywhere.
;;
;; In Org, a source block in the language graph-easy is drawn into its
;; #+RESULTS: when evaluated.  The header argument :format is ascii or
;; boxart (by default `graph-easy-format'), and :from dot reads the
;; block as DOT:
;;
;; #+begin_src graph-easy :format boxart
;; [ write a diagram ] --> [ C-c C-c ]
;; #+end_src

;;; Code:

(require 'subr-x)

(defgroup graph-easy nil
  "Render Graph::Easy diagrams in comments as text."
  :group 'tools)

(defcustom graph-easy-program "graph-easy"
  "The graph-easy executable."
  :type 'string)

(defcustom graph-easy-format 'ascii
  "How `graph-easy-run' draws: `ascii' or `boxart'.
`ascii' draws with +, - and |; `boxart' with Unicode box-drawing
characters."
  :type '(choice (const :tag "Plain ASCII" ascii)
                 (const :tag "Unicode box drawing" boxart)))

(defcustom graph-easy-args nil
  "Extra arguments for `graph-easy-program', before the input file.
For example (\"--from=dot\") reads the diagram as DOT.  The output
format comes from `graph-easy-format'."
  :type '(repeat string))

(defcustom graph-easy-begin "graph-easy::begin"
  "Marker of the line that starts a diagram block."
  :type 'string)

(defcustom graph-easy-output "graph-easy::output"
  "Marker of the line that separates the diagram from its drawing."
  :type 'string)

(defcustom graph-easy-end "graph-easy::end"
  "Marker of the line that ends a diagram block."
  :type 'string)

(defun graph-easy--block ()
  "Return the block around point as (PREFIX SRC-BEG SRC-END OUT-BEG OUT-END).
PREFIX is the text before the begin marker on its line.  The diagram
lies between SRC-BEG and SRC-END, the drawing between OUT-BEG and
OUT-END.  Return nil when point is not inside a block."
  (save-excursion
    (let ((origin (point)))
      (end-of-line)
      (when-let* ((begin (and (search-backward graph-easy-begin nil t)
                              (line-beginning-position)))
                  (prefix (buffer-substring-no-properties begin (point)))
                  (end (and (search-forward graph-easy-end nil t)
                            (line-beginning-position)))
                  ((<= origin (line-end-position)))
                  (output (progn
                            (goto-char begin)
                            (and (search-forward graph-easy-output end t)
                                 (line-beginning-position))))
                  (src-beg (progn (goto-char begin)
                                  (line-beginning-position 2)))
                  (out-beg (progn (goto-char output)
                                  (line-beginning-position 2)))
                  ((<= src-beg output))
                  ((<= out-beg end)))
        (list prefix src-beg output out-beg end)))))

(defun graph-easy--uncomment (text prefix)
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

(defun graph-easy--comment (text prefix)
  "Put PREFIX before each line of TEXT, dropping trailing whitespace."
  (mapconcat (lambda (line)
               (concat (string-trim-right (concat prefix line)) "\n"))
             (split-string (string-trim-right text) "\n")
             ""))

(defun graph-easy--command ()
  "Return the command that runs `graph-easy-program', as a list.
On Windows the program found is the pl2bat wrapper graph-easy.bat,
which runs `perl -x -S %0': started without cmd, %0 is the full path
and Perl searches PATH for it in vain.  Run the Perl script next to
the wrapper instead, with the perl its shebang line names: the first
perl on PATH may be another one (Git's), without Graph::Easy."
  (let ((program (or (executable-find graph-easy-program)
                     (user-error "%s not found, install it with: %s"
                                 graph-easy-program "cpanm Graph::Easy"))))
    (if-let* (((string-match-p "\\.bat\\'" program))
              (script (file-name-sans-extension program))
              ((file-exists-p script))
              (perl (or (graph-easy--shebang script)
                        (executable-find "perl"))))
        (list perl script)
      (list program))))

(defun graph-easy--shebang (script)
  "Return the interpreter the shebang line of SCRIPT names, if it exists."
  (with-temp-buffer
    (insert-file-contents script nil 0 256)
    (when-let* (((looking-at "#!\\([^ \t\n]+\\)"))
                (interpreter (match-string 1))
                ((file-executable-p interpreter)))
      interpreter)))

(defun graph-easy--render (src format)
  "Return the drawing of the diagram SRC in FORMAT, `ascii' or `boxart'.
Signal a `user-error' with the tool's message when it fails."
  (let* ((command (graph-easy--command))
         (coding-system-for-read 'utf-8)
         (coding-system-for-write 'utf-8)
         (file (make-temp-file "graph-easy" nil ".txt" src)))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process (car command) nil t nil
                               (append (cdr command)
                                       (list (format "--as=%s" format))
                                       graph-easy-args
                                       (list (concat "--input=" file))))))
            (unless (eql status 0)
              (user-error "%s failed: %s" graph-easy-program
                          (string-trim (buffer-string))))
            (buffer-string)))
      (delete-file file))))

;;;###autoload
(defun graph-easy-run ()
  "Draw the diagram of the block around point into its output.
It is drawn in `graph-easy-format'.  See the commentary of
graph-easy.el for the block layout."
  (interactive)
  (pcase-let ((`(,prefix ,src-beg ,src-end ,out-beg ,out-end)
               (or (graph-easy--block)
                   (user-error "Not in a %s block" graph-easy-begin))))
    (let ((result (graph-easy--comment
                   (graph-easy--render
                    (graph-easy--uncomment
                     (buffer-substring-no-properties src-beg src-end) prefix)
                    graph-easy-format)
                   prefix)))
      (save-excursion
        (delete-region out-beg out-end)
        (goto-char out-beg)
        (insert result))
      (when (fboundp 'k/flash-region)
        (k/flash-region out-beg (+ out-beg (length result))))
      (message "Rendered the Graph::Easy diagram."))))

;;;###autoload
(defun org-babel-execute:graph-easy (body params)
  "Draw the Graph::Easy diagram BODY of an Org source block.
Header arguments in PARAMS: :format is ascii or boxart, by default
`graph-easy-format'; :from dot reads BODY as DOT."
  (let ((graph-easy-args (if-let* ((from (cdr (assq :from params))))
                             (list (format "--from=%s" from))
                           graph-easy-args)))
    (graph-easy--render body (or (cdr (assq :format params))
                                 graph-easy-format))))

(provide 'graph-easy)

;;; graph-easy.el ends here
