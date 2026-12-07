;;; hl-tags-mode --- Highlight the current SGML tag context  -*- lexical-binding: t -*-

;; Copyright (c) 2011 Mike Spindel <deactivated@gmail.com>
;; Modified by Amit J Patel <amitp@cs.stanford.edu> for nxml-mode

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; hl-tags-mode is a minor mode for SGML and XML editing that
;; highlights the current start and end tag.
;;
;; To use hl-tags-mode, add the following to your .emacs:
;;
;;   (require 'hl-tags-mode)
;;   (add-hook 'sgml-mode-hook (lambda () (hl-tags-mode 1)))
;;   (add-hook 'nxml-mode-hook (lambda () (hl-tags-mode 1)))
          
;;; Code:

(require 'cl-lib)

(defgroup hl-tags nil
  "Highlight the current tag pair in XML and SGML modes."
  :group 'convenience)

(defface hl-tags-face
  '((t :inherit highlight))
  "Face used to highlight matching tags."
  :group 'hl-tags)


(defvar hl-tags-start-overlay nil)
(make-variable-buffer-local 'hl-tags-start-overlay)

(defvar hl-tags-end-overlay nil)
(make-variable-buffer-local 'hl-tags-end-overlay)


(defun hl-tags-sgml-get-context ()
  (save-excursion (car (last (sgml-get-context)))))

(defun hl-tags-sgml-pair (ctx)
  (if ctx (cons (sgml-tag-start ctx) (sgml-tag-end ctx))
    '(1 . 1)))

(defun hl-tags-context-sgml-mode ()
  (save-excursion
    (when (looking-at "<") (forward-char 1))
    (let* ((ctx (hl-tags-sgml-get-context))
           (boundaries
            (and ctx (cl-case (sgml-tag-type ctx)
                       (empty (cons ctx nil))
                       (close
                        (goto-char (sgml-tag-start ctx))
                        (cons (hl-tags-sgml-get-context) ctx))
                       (open
                        (goto-char (sgml-tag-start ctx))
                        (sgml-skip-tag-forward 1)
                        (backward-char 1)
                        (cons ctx (hl-tags-sgml-get-context)))))))
      (when boundaries
        (cons (hl-tags-sgml-pair (car boundaries))
              (hl-tags-sgml-pair (cdr boundaries)))))))

(defcustom hl-tags-nxml-scan-limit 50000
  "How far from point, in characters, to look for the tags in `nxml-mode'.
An element whose tags lie further away is not highlighted: the search
runs after every command, and its tags would be out of sight anyway."
  :type 'integer
  :group 'hl-tags)

(defvar xmltok-start)
(defvar xmltok-type)
(declare-function nxml-token-after "nxml-rap")

(defconst hl-tags-nxml-tag-re
  "<\\(/\\)?[^[:space:]/>]+\\(?:[^\"'>]\\|\"[^\"]*\"\\|'[^']*'\\)*?\\(/\\)?>"
  "A start, end or empty-element tag.
Group 1 matches in an end tag, group 2 in an empty element.")

(defun hl-tags-nxml-enclosing-start (pos)
  "Return (START . END) of the start tag of the element enclosing POS.
Comments, CDATA sections and processing instructions are skipped."
  (save-excursion
    (goto-char pos)
    (let ((bound (max (point-min) (- pos hl-tags-nxml-scan-limit)))
          (depth 0)
          found)
      (while (and (not found)
                  (re-search-backward "<\\|-->\\|]]>\\|\\?>" bound t))
        (cond ((looking-at "-->") (search-backward "<!--" bound 'move))
              ((looking-at "]]>") (search-backward "<![CDATA[" bound 'move))
              ((looking-at "\\?>") (search-backward "<?" bound 'move))
              ((looking-at "<[!?]"))
              ((looking-at hl-tags-nxml-tag-re)
               (cond ((match-beginning 1) (setq depth (1+ depth)))
                     ((match-beginning 2))
                     ((zerop depth) (setq found (cons (point) (match-end 0))))
                     (t (setq depth (1- depth)))))))
      found)))

(defun hl-tags-nxml-matching-end (pos)
  "Return (START . END) of the end tag of the element whose content starts
at POS.  Comments, CDATA sections and processing instructions are skipped."
  (save-excursion
    (goto-char pos)
    (let ((bound (min (point-max) (+ pos hl-tags-nxml-scan-limit)))
          (depth 0)
          found)
      (while (and (not found) (search-forward "<" bound t))
        (backward-char)
        (cond ((looking-at "<!--") (search-forward "-->" bound 'move))
              ((looking-at "<!\\[CDATA\\[") (search-forward "]]>" bound 'move))
              ((looking-at "<[!?]") (search-forward ">" bound 'move))
              ((looking-at hl-tags-nxml-tag-re)
               (goto-char (match-end 0))
               (cond ((match-beginning 2))
                     ((not (match-beginning 1)) (setq depth (1+ depth)))
                     ((zerop depth)
                      (setq found (cons (match-beginning 0) (point))))
                     (t (setq depth (1- depth)))))
              (t (forward-char))))
      found)))

(defun hl-tags-context-nxml-mode ()
  "The tags of the element at point, as for `hl-tags-context'.
The nxml tokenizer tells what point is in; the tags around it are then
found by searching the text, which, unlike `nxml-up-element', costs
next to nothing however far the element extends."
  (condition-case nil
      (save-excursion
        (let* ((end (nxml-token-after))
               (start xmltok-start))
          (pcase xmltok-type
            ('start-tag
             (cons (cons start end)
                   (or (hl-tags-nxml-matching-end end) '(1 . 1))))
            ('end-tag
             (let ((open (hl-tags-nxml-enclosing-start start)))
               (and open (cons open (cons start end)))))
            ('empty-element (cons (cons start end) '(1 . 1)))
            ((or 'comment 'cdata-section 'processing-instruction 'prolog)
             nil)
            (_
             (let ((open (hl-tags-nxml-enclosing-start (point))))
               (and open
                    (cons open (or (hl-tags-nxml-matching-end (cdr open))
                                   '(1 . 1)))))))))
    (error nil)))

(defvar-local hl-tags-context-function nil
  "Function returning the tags to highlight, or nil for the built-in ones.
It is called with no arguments and returns what `hl-tags-context' does.
Lets a mode with tags of its own, such as JSX, use hl-tags-mode.")

(defun hl-tags-context ()
  "Return a pair ((start . end) . (start . end)) containing the
boundaries of the current start and end tag , or nil."
  (cond (hl-tags-context-function (funcall hl-tags-context-function))
        ((eq major-mode 'nxml-mode) (hl-tags-context-nxml-mode))
        (t (hl-tags-context-sgml-mode))))

(defun hl-tags-update ()
  (let ((ctx (hl-tags-context)))
    (if (null ctx)
        (hl-tags-hide)
      (hl-tags-show)
      (move-overlay hl-tags-start-overlay (caar ctx) (cdar ctx))
      (move-overlay hl-tags-end-overlay (cadr ctx) (cddr ctx)))))

(defun hl-tags-show ()
  (unless hl-tags-start-overlay
    (setq hl-tags-start-overlay (make-overlay 1 1)
          hl-tags-end-overlay (make-overlay 1 1))
    (overlay-put hl-tags-start-overlay 'face 'hl-tags-face)
    (overlay-put hl-tags-end-overlay 'face 'hl-tags-face)))

(defun hl-tags-hide ()
  (when hl-tags-start-overlay
    (delete-overlay hl-tags-start-overlay)
    (delete-overlay hl-tags-end-overlay)))

(define-minor-mode hl-tags-mode
  "Toggle hl-tags-mode."
  :lighter ""
  (if hl-tags-mode
      (progn 
        (add-hook 'post-command-hook 'hl-tags-update nil t)
        (add-hook 'change-major-mode-hook 'hl-tags-hide nil t))
    (remove-hook 'post-command-hook 'hl-tags-update t)
    (remove-hook 'change-major-mode-hook 'hl-tags-hide t)
    (hl-tags-hide)))


(provide 'hl-tags-mode)
