;;; hopper.el --- simplify code navigation.  -*- lexical-binding: t -*-

;;; Commentary:

;;
;; (global-set-key (kbd "C-M-d") 'hop-at-point)
;;
;; Every hop leaves its origin in the xref history: `xref-go-back' (M-,)
;; returns there.

;;; Code:

(require 's)
(require 'xref)
(require 'basic-navigation)
(require 'clojure-conf)

(defun hop-buffer-mode (buffer-or-string)
  "Return the major mode associated with a buffer BUFFER-OR-STRING."
  (with-current-buffer buffer-or-string
    (if (and (equal 'sql-mode major-mode)
             (member 'ejc-sql-mode minor-mode-list))
        'ejc-sql-mode
      major-mode)))

(defun hop-strip-text-properties (txt)
  (set-text-properties 0 (length txt) nil txt)
      txt)

(defun hop-default-tag ()
  (let ((default (funcall (or find-tag-default-function
                              (get major-mode 'find-tag-default-function)
                              'find-tag-default))))
    (if default
        (condition-case nil
            (xref-find-definitions default)
          (error (xref-find-definitions (car (last (split-string default "/")))))))))

(defvar-local hop-arrived-via-hop nil
  "The window `hop-at-point' came to the current buffer from, or nil.
`eframe-kill-buffer' kills the buffer, selects that window and returns
to the position there with `xref-go-back'.")

(defvar hop-url-regexp
  (concat "\\s-*\\(\\w\\|\\+\\|-\\)+://\\(\\w\\|\\-\\)+\\(\\.\\w+\\)?"
          "\\(\\/\\(%[0-9a-fA-F]\\{2\\}\\|[~\\.A-Za-z_+-]*\\)*\\)*"))

(require 'cider nil 'noerror)

(defun hop--goto-file-location (arg)
  (let ((splitted-path (s-split ":" arg)))
    (cl-multiple-value-bind (path line)
        (if (equal (length (car splitted-path)) 1)
            (list (concat (car splitted-path) ":" (cadr splitted-path))
                  (string-to-number (nth 2 splitted-path)))
          (list (car splitted-path) (string-to-number (nth 1 splitted-path))))
      (find-file path)
      (forward-line line))))

(defun hop-goto-file-location (arg)
  (interactive "p")
  (hop--goto-file-location
   (if mark-active
       (buffer-substring (region-beginning) (region-end))
     (let* ((str-under-point (s-trim
                              (save-excursion
                                (buffer-substring
                                 (search-backward " " (line-beginning-position))
                                 (line-end-position)))))
            (entered-str (if (not (equal arg -1))
                             str-under-point
                           (read-string "Go to file location: "
                                        str-under-point))))
       entered-str))))

(defun hop-url-in-markdown (pos)
  "Since markdown URLs looks like: [link](http://link.com)"
  (let* ((beg (1+ (save-excursion
                    (search-backward "(" (line-beginning-position)))))
         (end (1- (save-excursion
                    (search-forward ")" (line-end-position)))))
         (browse-url (buffer-substring beg end)))
    (if (string-match hop-url-regexp browse-url)
        (browse-url browse-url))))

(defun hop-at-point (point)
  "Jump to the entity definition at POINT position."
  (interactive "d")
  (if mark-active
      (browse-url (buffer-substring (region-beginning) (region-end)))
    (progn
      (let ((mode (hop-buffer-mode (current-buffer)))
            (string-at-point (hop-strip-text-properties
                              (thing-at-point 'symbol)))
            (url (hop-strip-text-properties
                  (thing-at-point 'url))))
        (if (and url (string-match hop-url-regexp url))
            (browse-url url)
          (let ((hop-origin-buffer (current-buffer))
                (hop-origin-window (selected-window))
                (origin (point-marker)))
            (push-mark)
            (cond
             ;; emacs-lisp-mode
             ((equal 'emacs-lisp-mode mode)
              (let ((symb (read string-at-point)))
                (when symb
                  (cond
                   ((or (functionp symb) (fboundp symb)) (find-function symb))
                   (t (find-variable symb))))))
             ;; lisp-mode
             ((and (equal 'lisp-mode mode)
                   (functionp 'slime-edit-definition))
              (let ((symb string-at-point))
                (slime-edit-definition symb)))
             ;; clojure-mode, clojure-ts-mode and the modes derived from them
             ((provided-mode-derived-p mode 'clojure-mode 'clojure-ts-mode)
              ;; While connected, CIDER's xref backend runs ahead of
              ;; eglot's (`cider-xref-fn-depth').
              (if (or (k/cider-connected-p)
                      (and (boundp 'eglot--managed-mode) eglot--managed-mode))
                  (let ((xref-prompt-for-identifier nil))
                    (call-interactively 'xref-find-definitions))
                (message "Launch eglot or nREPL.")))
             ;; scala-mode
             ;; java-mode
             ((or (equal 'scala-mode mode)
                  (equal 'scala-ts-mode mode)
                  (equal 'java-mode mode)
                  (equal 'java-ts-mode mode))
              (cond
               ((and (boundp 'eglot--managed-mode) eglot--managed-mode)
                (call-interactively 'xref-find-definitions))

               ((and (boundp 'lsp-bridge-mode) (member 'lsp-bridge-mode minor-mode-list))
                (lsp-bridge-find-def))

               (t
                (let ((xref-prompt-for-identifier nil))
                  (call-interactively 'xref-find-definitions)))
               ))
             ;; go-mode
             ((equal 'go-mode mode)
              (if (and (boundp 'eglot--managed-mode) eglot--managed-mode)
                  (call-interactively 'xref-find-definitions)
                (when (functionp 'godef-jump)
                  (godef-jump point))))
             ;; rust-mode
             ((and (equal 'rust-mode mode)
                   (functionp 'racer-find-definition))
              (racer-find-definition))
             ;; shell mode assume line looks like [ERROR] ~/project/MyClass.java:123:
             ((equal 'shell-mode mode) (hop-goto-file-location point))
             ;; markdown-mode
             ((equal 'markdown-mode mode) (hop-url-in-markdown point))
             ;; org-mode: follow [[file:...]] and other links; elsewhere
             ;; fall back to tags like any other mode
             ((provided-mode-derived-p mode 'org-mode)
              (if (eq (org-element-type (org-element-context)) 'link)
                  (org-open-at-point)
                (hop-default-tag)))
             ;; ejc-sql-mode
             ((equal 'ejc-sql-mode mode)
              (apply 'ejc-describe-entity
                     (ejc-get-prompt-symbol-under-point "Describe entity")))
             ;; php-mode
             ((equal 'php-mode mode)
              (let ((xref-prompt-for-identifier nil))
                (call-interactively 'xref-find-definitions)))
             ;; JavaScript and TypeScript
             ((provided-mode-derived-p mode 'js-base-mode
                                       'typescript-ts-base-mode)
              (let ((xref-prompt-for-identifier nil))
                (call-interactively 'xref-find-definitions)))
             ;; other modes
             (t
              (if (and (functionp 'semantic-ia-fast-jump)
                       (functionp 'semantic-active-p)
                       (semantic-active-p))
                  (condition-case nil
                      (semantic-ia-fast-jump point)
                    (error (hop-default-tag)))
                (hop-default-tag))))
            ;; Let `xref-go-back' return here.  The xref commands above
            ;; record the origin themselves, and xref keeps one entry when
            ;; the same position is recorded twice.
            (unless (and (eq (current-buffer) hop-origin-buffer)
                         (= (point) origin))
              (xref-push-marker-stack origin))
            (unless (eq (current-buffer) hop-origin-buffer)
              (setq-local hop-arrived-via-hop hop-origin-window))))))))

(defun hop-at-point-other-window (point)
  "Show the definition of the entity at POINT in the other window.
The selected window keeps its buffer, and the other one goes straight to
the definition, so its buffer history does not get the selected buffer.
A single window is split first.  When the hop shows nothing, the
selected window stays selected, and a window split for it is deleted."
  (interactive "d")
  (let* ((origin (selected-window))
         (buffer (current-buffer))
         (split (one-window-p))
         (other (if split (split-window-right) (next-window)))
         (other-buffer (window-buffer other))
         (other-point (window-point other)))
    (select-window other)
    ;; `hop-at-point' reads the entity in BUFFER and shows its definition
    ;; in the selected window.
    (set-buffer buffer)
    (hop-at-point point)
    (if (and (eq (selected-window) other)
             (eq (window-buffer other) other-buffer)
             (= (window-point other) other-point))
        (progn
          (select-window origin)
          (when split
            (delete-window other)))
      (with-current-buffer (window-buffer (selected-window))
        (when hop-arrived-via-hop
          (setq-local hop-arrived-via-hop origin))))))

(provide 'hopper)

;;; hopper.el ends here
