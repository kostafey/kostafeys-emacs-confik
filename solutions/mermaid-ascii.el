;;; mermaid-ascii.el --- Render DOT, Graph::Easy and Mermaid diagrams as text.  -*- lexical-binding: t -*-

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
;; mermaid-ascii tool, the fork with Graph::Easy's layout:
;; https://github.com/kostafey/mermaid-ascii/tree/gridlayout
;;
;; Its binary for each system is in the release gridlayout-latest; on
;; Linux and macOS:
;;
;;   curl -sSL "https://github.com/kostafey/mermaid-ascii/releases/download/gridlayout-latest/mermaid-ascii_$(uname)_$(uname -m).tar.gz" | tar xz -C ~/.local/bin mermaid-ascii
;;
;; The diagram is a Graphviz DOT graph, Graph::Easy's own notation
;; ([ A ] -- label --> [ B ]), or Mermaid (a flowchart, an erDiagram, a
;; sequenceDiagram).  With `mermaid-ascii-from' at its default, `auto',
;; the tool tells them apart by the first line that is not blank or a
;; comment; set it to `dot', `graph-easy' or `mermaid' to name the
;; syntax.  Write the diagram between the begin and output markers,
;; then run `mermaid-ascii-run' anywhere inside the block.  The text
;; between the output and end markers is replaced with the drawing:
;;
;; mermaid-ascii::begin
;; digraph {
;;   write -> run -> drawing;
;;   write [label="write a diagram"];
;;   run [label="run mermaid-ascii-run"];
;;   drawing [label="get the drawing below"];
;; }
;; mermaid-ascii::output
;; mermaid-ascii::end
;;
;; The drawing is Unicode box drawing, or plain ASCII with
;; `mermaid-ascii-format' set to `ascii'.  Set to `dot', it is not a
;; drawing but the graph written as Graphviz DOT: a graph in Graph::Easy's
;; notation or in Mermaid converted, for Graphviz or another DOT tool.
;;
;; Each marker sits on its own line.  Whatever precedes the begin marker
;; on its line (";; ", "// ", "# ", " * " or nothing) is the line prefix:
;; it is stripped from the diagram lines before rendering and put before
;; every line of the drawing.  So the block works in any comment syntax,
;; and in plain text, without starting the buffer's major mode anywhere.
;;
;; In Org, a source block in the language mermaid-ascii, or graph-easy
;; as before, is drawn into its #+RESULTS: when evaluated.  The header
;; argument :format is ascii, boxart or dot (by default
;; `mermaid-ascii-format'), and :from is auto, dot, graph-easy or mermaid
;; (by default `mermaid-ascii-from'):
;;
;; #+begin_src graph-easy :format ascii
;; digraph { write -> "C-c C-c" }
;; #+end_src
;;
;; #+begin_src graph-easy :format dot
;; [ Bonn ] -- train --> [ Berlin ]
;; #+end_src
;;
;; The tool's warnings (a hint it could not keep, a width it could not
;; fit) are shown in the echo area.  When it cannot read the diagram, or
;; loses an edge or a label, the drawing is not changed and its message
;; says why, with the line and what to change.

;;; Code:

(require 'subr-x)

(defgroup mermaid-ascii nil
  "Render DOT, Graph::Easy and Mermaid diagrams in comments as text."
  :group 'tools)

(defcustom mermaid-ascii-program "mermaid-ascii"
  "The mermaid-ascii executable: the fork with the easy layout."
  :type 'string)

(defcustom mermaid-ascii-format 'boxart
  "How the diagrams are drawn: `boxart', `ascii' or `dot'.
`boxart' draws with Unicode box-drawing characters, `ascii' with +, -
and |.  `dot' does not draw: it writes the graph as Graphviz DOT, which
converts a graph in Graph::Easy's notation or in Mermaid to DOT.  Only
graphs can be written so, not sequence or ER diagrams."
  :type '(choice (const :tag "Unicode box drawing" boxart)
                 (const :tag "Plain ASCII" ascii)
                 (const :tag "Graphviz DOT, not drawn" dot)))

(defcustom mermaid-ascii-from 'auto
  "The syntax of the diagrams: `auto', `dot', `graph-easy' or `mermaid'.
`auto' lets the tool tell them apart by the first line that is not
blank or a comment.  An Org source block's :from header argument is
over it."
  :type '(choice (const :tag "Told by the first line" auto)
                 (const :tag "Graphviz DOT" dot)
                 (const :tag "Graph::Easy's notation" graph-easy)
                 (const :tag "Mermaid" mermaid)))

(defcustom mermaid-ascii-max-width nil
  "The widest drawing wanted, in columns, comment prefix included.
The tool narrows a graph to fit it as far as it can: smaller spacing,
node labels wrapped at spaces, left to right turned top to bottom.
nil draws at the natural width."
  :type '(choice (const :tag "No limit" nil) integer))

(defcustom mermaid-ascii-args nil
  "Extra arguments for `mermaid-ascii-program', before the input file.
For example (\"-x\" \"3\") narrows the space between nodes."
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

(defconst mermaid-ascii--download
  "https://github.com/kostafey/mermaid-ascii/releases/tag/gridlayout-latest"
  "Where the binaries of the fork are.")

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

(defun mermaid-ascii--render (src format &optional from width)
  "Return the drawing of the diagram SRC in FORMAT: `boxart', `ascii', or
`dot' for the graph written as DOT.  FROM is the syntax: auto, dot,
graph-easy or mermaid, as a symbol or a string; nil for
`mermaid-ascii-from'.  WIDTH, when given, is the widest drawing wanted;
it does not apply to DOT.  Warnings of the tool go to the echo area;
when it fails, signal a `user-error' with its messages."
  (unless (executable-find mermaid-ascii-program)
    (user-error "%s not found; download it from %s"
                mermaid-ascii-program mermaid-ascii--download))
  (let* ((coding-system-for-read 'utf-8)
         (coding-system-for-write 'utf-8)
         (file (make-temp-file "mermaid-ascii" nil ".txt" src))
         (errors (make-temp-file "mermaid-ascii-errors"))
         (args (append (pcase format
                         ('ascii '("--ascii"))
                         ('dot '("--to" "dot")))
                       (list "--from"
                             (format "%s" (or from mermaid-ascii-from)))
                       (and width (not (eq format 'dot))
                            (list "--max-width" (number-to-string width)))
                       mermaid-ascii-args
                       (list "-f" file))))
    (unwind-protect
        (with-temp-buffer
          (let* ((status (apply #'call-process mermaid-ascii-program nil
                                (list t errors) nil args))
                 (messages (string-trim
                            (with-temp-buffer
                              (insert-file-contents errors)
                              (buffer-string)))))
            (cond
             ((not (eql status 0))
              (user-error "%s failed (exit %s): %s" mermaid-ascii-program
                          status
                          (if (string-empty-p messages)
                              (string-trim (buffer-string))
                            messages)))
             ((string-match-p "^\\(warning\\|error\\):" messages)
              (message "%s" messages)))
            (buffer-string)))
      (delete-file file)
      (delete-file errors))))

;;;###autoload
(defun mermaid-ascii-run ()
  "Draw the diagram of the block around point into its output.
It is drawn in `mermaid-ascii-format', within `mermaid-ascii-max-width'.
See the commentary of mermaid-ascii.el for the block layout."
  (interactive)
  (pcase-let ((`(,prefix ,src-beg ,src-end ,out-beg ,out-end)
               (or (mermaid-ascii--block)
                   (user-error "Not in a %s block" mermaid-ascii-begin))))
    (let ((result (mermaid-ascii--comment
                   (mermaid-ascii--render
                    (mermaid-ascii--uncomment
                     (buffer-substring-no-properties src-beg src-end) prefix)
                    mermaid-ascii-format
                    nil
                    (and mermaid-ascii-max-width
                         (max 1 (- mermaid-ascii-max-width
                                   (string-width prefix)))))
                   prefix)))
      (save-excursion
        (delete-region out-beg out-end)
        (goto-char out-beg)
        (insert result))
      (when (fboundp 'k/flash-region)
        (k/flash-region out-beg (+ out-beg (length result)))))))

;;;###autoload
(defun org-babel-execute:mermaid-ascii (body params)
  "Draw the diagram BODY of an Org source block.
Header arguments in PARAMS: :format is ascii, boxart or dot (the graph
written as DOT, not drawn), by default `mermaid-ascii-format'; :from is
auto, dot, graph-easy or mermaid, by default `mermaid-ascii-from'."
  (mermaid-ascii--render body
                         (intern (format "%s" (or (cdr (assq :format params))
                                                  mermaid-ascii-format)))
                         (cdr (assq :from params))
                         mermaid-ascii-max-width))

;; Source blocks written as graph-easy before draw the same way.
;;;###autoload
(defalias 'org-babel-execute:graph-easy #'org-babel-execute:mermaid-ascii)

(provide 'mermaid-ascii)

;;; mermaid-ascii.el ends here
