;;; text-modes-conf.el  -*- lexical-binding: t -*-

;;-------------------------------------------------------------------
;; Wrap text with punctation or tag
(when (require 'wrap-region nil 'noerror)
  (wrap-region-global-mode t)
  (wrap-region-add-wrapper "*" "*")
  (wrap-region-add-wrapper "`" "`")
  (wrap-region-add-wrapper "~" "~")
  (wrap-region-add-wrapper "=" "="))

;;-------------------------------------------------------------------
;; htmlize: M-x htmlize-buffer, htmlize-region and htmlize-file; the HTML
;; export of Org fontifies code blocks with it too.
(use-package htmlize
  :straight `(htmlize :type git :host nil
                      :repo ,(pcase system-type
                               ('windows-nt
                                "https://github.com/hniksic/emacs-htmlize.git")
                               ('gnu/linux
                                "git@github.com:hniksic/emacs-htmlize.git"))
                      :branch "master")
  :defer t)

;;-------------------------------------------------------------------
;; XML and HTML
;;
;; XML opens in `nxml-mode', HTML in `mhtml-mode', as Emacs has them;
;; `web-mode' (js-conf.el) is kept for templates.

; This will complete the appropriate close tag after you type </
(setq nxml-slash-auto-complete-flag t)
;; No RELAX NG validation: it parses the schema on open and then
;; revalidates the buffer whenever Emacs is idle.
(setq rng-nxml-auto-validate-flag nil)

(defconst k/sgml-font-lock-keywords
  (let ((name "[_[:alpha:]][-_.:[:alnum:]]*"))
    `(;; <!DOCTYPE ...> and <?...?>; comments are fontified by syntax first.
      ("<[!?][^>]*>" 0 'nxml-prolog-keyword)
      (,(concat "\\(</?\\)\\(" name "\\)")
       (1 'nxml-tag-delimiter)
       (2 'nxml-element-local-name))
      ("/?>" 0 'nxml-tag-delimiter)
      (,(concat "\\(?:^\\|[ \t]\\)\\(" name "\\)=[\"']")
       1 'nxml-attribute-local-name)
      ("&#?[[:alnum:]]+;" 0 'nxml-entity-ref-name)))
  "Markup highlighting for `sgml-mode' and the HTML modes derived from it.
The faces are those of `nxml-mode', so that XML and HTML look alike.
Unlike `sgml-font-lock-keywords', it does not set the text inside <b>,
<h1>, <a> and the like in bold, italic or underline.")

(defun k/sgml-markup-faces ()
  "Highlight markup with `k/sgml-font-lock-keywords'."
  (require 'nxml-mode)                  ; for its faces
  (setq-local font-lock-defaults
              (cons 'k/sgml-font-lock-keywords (cdr font-lock-defaults))))

(add-hook 'sgml-mode-hook #'k/sgml-markup-faces)

(require 'hl-tags-mode)
(add-hook 'sgml-mode-hook (lambda () (hl-tags-mode 1)))
(add-hook 'nxml-mode-hook (lambda () (hl-tags-mode 1)))

;; If non-nil, make sure that the skeleton inserted ends with a newline.
;; Used in commands like `html-span'.
(setq skeleton-end-newline nil)

(define-skeleton html-li
  "HTML li tag."
  nil
  "<li>" _ "</li>")

(define-skeleton html-span
  "HTML li tag."
  nil
  "<span>" _ "</span>")

(define-skeleton html-Box
  "HTML Box tag."
  nil
  "<Box>" _ "</Box>")

;;-------------------------------------------------------------------
(use-package lorem-ipsum
  :straight '(lorem-ipsum :type git :host github
			                    :repo "jschaf/emacs-lorem-ipsum" :branch "master"))

;;-------------------------------------------------------------------
;; sh-mode
(add-to-list 'auto-mode-alist '("\\.xsessionrc$" . sh-mode))

;;------------------------------------------------------------
;; PowerShell
(use-package powershell
  :straight (powershell :type git :host github
                        :repo "jschaf/powershell.el" :branch "master")
  :config
  ;; Do not underline drive/scope prefixes (`env' in `$env:PATH',
  ;; `global:', ...): the face is hard-coded in the font-lock rules.
  (setq powershell-font-lock-keywords-3
        (cl-subst nil ''(underline) powershell-font-lock-keywords-3
                  :test #'equal)))

;;-------------------------------------------------------------------
;; Log files
;;
;; `logview' with its dependencies `datetime' and `extmap', all three
;; over ssh on Linux and https on Windows, as `organic-green-theme' in
;; appearance.el.  Each comes after what it needs (`datetime' needs
;; `extmap'): a dependency not declared yet is fetched by its MELPA recipe,
;; which then clashes with the one declared here.
(dolist (pkg '(extmap datetime logview))
  (straight-use-package
   `(,pkg :type git :host nil :branch "master"
          :repo ,(format (pcase system-type
                           ('windows-nt "https://github.com/doublep/%s.git")
                           (_ "git@github.com:doublep/%s.git"))
                         pkg))))

;; *.log and rotated *.log.N files.  The package's autoloads append the
;; same entry, which leaves *.log.1 to *.log.9 to `nroff-mode'.
(add-to-list 'auto-mode-alist
             '("\\.log\\(?:\\.[0-9-]+\\)?\\'" . logview-mode))

;; `global-so-long-mode' checks only the buffers whose mode derives from
;; one in `so-long-target-modes', and `logview-mode' derives from none:
;; without this, a log with a line over `so-long-threshold' would stay in
;; `logview-mode'.
(with-eval-after-load 'so-long
  (add-to-list 'so-long-target-modes 'logview-mode))

;; A Logback layout none of the standard submodes describe; unrecognized,
;; it is taken for syslog, which matches only the lines holding a colon.
(setq logview-additional-submodes
      '(("SLF4J, level first"
         (format . "TIMESTAMP [LEVEL] from NAME in THREAD -")
         (levels . "SLF4J"))))

;;-------------------------------------------------------------------
;; SQL, PL/SQL
(add-to-list 'auto-mode-alist '("\\.pkh\\'" . sql-mode))
(add-to-list 'auto-mode-alist '("\\.pkb\\'" . sql-mode))

;; `#' starts a single-line comment (MySQL style) for any SQL product.
;; Products with their own `#' entry in `:syntax-alist' (e.g. Oracle,
;; where it is an identifier char) still override it.
(with-eval-after-load 'sql
  (modify-syntax-entry ?# "< b" sql-mode-syntax-table))

;;-------------------------------------------------------------------
;; reStructuredText settings
;; .. -*- mode: rst -*-
(add-hook 'rst-adjust-hook 'rst-toc-update)

(setq auto-mode-alist
      (append '(("\\.txt$" . rst-mode)
                ("\\.rst$" . rst-mode)
                ("\\.rest$" . rst-mode)) auto-mode-alist))

;; C-M-a is the global menu, not `rst-backward-section'.
(with-eval-after-load 'rst
  (define-key rst-mode-map (kbd "C-M-a") nil))

;;-------------------------------------------------------------------
;; TeX & LaTeX, the built-in tex-mode
;;
;; C-j is the global `join-next-line-space-n', not `tex-handle-newline'.
(with-eval-after-load 'tex-mode
  (define-key tex-mode-map (kbd "C-j") nil))

;;-------------------------------------------------------------------
;; Markdown
(add-to-list 'auto-mode-alist '("\\.md$" . markdown-mode))
;; Markdoc: Markdown plus `{% tag %}' tags, which show as plain text.
(add-to-list 'auto-mode-alist '("\\.mdoc$" . markdown-mode))

(use-package markdown-mode
  :straight (markdown-mode :type git :host github
                           :repo "jrblevin/markdown-mode")
  :defer t
  :bind (:map markdown-mode-map
              ;; Keep the global `copy-to-clipboard-buffer-file-path'.
              ("M-p" . nil)
              ;; Plain `delete-backward-char', no outdenting by levels.
              ("DEL" . nil)
              ;; Keep the global `consult-fd'.
              ("C-c C-f" . nil)
              ("C-." . k/markdown-quote-or-unquote-this)
              ("C-c RET" . k/markdown-newline-no-fill)))

(defun k/markdown-newline-no-fill ()
  "Do what RET does, leaving the current line as it is.
Run `markdown-enter-key' with `auto-fill-function' off, so that even in
`auto-fill-mode' a line longer than `fill-column' is not broken."
  (interactive "*")
  (let ((auto-fill-function nil))
    (markdown-enter-key)))

(defun k/markdown-quote-or-unquote-this (&optional lines)
  "Quote or unquote lines as a Markdown blockquote.
Act on the lines of the active region, otherwise on the current line,
or on LINES lines from it with a numeric prefix argument.  When every
non-blank line is already quoted, remove one level of \"> \" from them.
Otherwise prefix each line with \"> \", and blank lines with \">\" alone,
so that the quote stays one block; a single blank line gets \"> \",
ready to type the quote."
  (interactive "*p")
  (let* ((region (use-region-p))
         (from (if region (region-beginning) (line-beginning-position)))
         (to (if region (region-end) (line-end-position lines)))
         (beg (save-excursion
                (goto-char (min from to))
                (line-beginning-position)))
         (end (copy-marker
               (save-excursion
                 (goto-char (max from to))
                 ;; A region ending at the start of a line leaves it out.
                 (when (and region (bolp) (> (point) beg))
                   (backward-char))
                 (line-end-position))))
         (single (save-excursion
                   (goto-char beg)
                   (>= (line-end-position) end)))
         (unquote (save-excursion
                    (and (progn (goto-char beg)
                                (re-search-forward "^[ \t]*>" end t))
                         (progn (goto-char beg)
                                (not (re-search-forward
                                      "^[ \t]*[^ \t>\n]" end t))))))
         (pos (copy-marker (point) t)))
    (goto-char beg)
    (while (progn
             (cond (unquote
                    (when (looking-at "\\([ \t]*\\)> ?")
                      (replace-match "\\1")))
                   ((looking-at "[ \t]*$")
                    (delete-region (point) (match-end 0))
                    (insert (if single "> " ">")))
                   (t (insert "> ")))
             (and (zerop (forward-line 1))
                  (bolp)
                  (<= (point) end))))
    (goto-char pos)
    (set-marker pos nil)
    (set-marker end nil)))

(defun k/markdown-yank-quote ()
  "Insert the last kill as a Markdown quote, filled to `fill-column'.
The lines of the kill are joined into one paragraph, each line of
the result starts with \"> \".  A blank line follows the quote, and
point is left after it.
In a ghostel buffer leave copy or Emacs mode first, so that the quote
goes to the program."
  (interactive)
  (when (derived-mode-p 'ghostel-mode)
    (ghostel-readonly-exit))
  ;; Not `(interactive "*")': that would refuse copy and Emacs modes,
  ;; which are read-only, before the exit above.
  (barf-if-buffer-read-only)
  (let ((text (string-trim (current-kill 0)))
        (column fill-column))
    (insert
     (with-temp-buffer
       (delay-mode-hooks (markdown-mode))
       (setq fill-column column)
       (insert "> " (replace-regexp-in-string "[ \t]*\n[ \t]*" " " text))
       (fill-paragraph)
       (insert "\n\n")
       (buffer-string)))))

(global-set-key (kbd "C-c q") 'k/markdown-yank-quote)

(use-package markdown-toc
  :straight '(markdown-toc :type git :host github
			                     :repo "ardumont/markdown-toc" :branch "master"))

;; `markdown-syntax-propertize-comments' gives up scanning the whole region as
;; soon as it meets a `<!--' that sits inside inline code or a code block, so
;; every real comment after e.g. a literal `` `<!-- x -->` `` in the text loses
;; its comment syntax.  Skip such a match and keep scanning instead.
(defun k/markdown-syntax-propertize-comments (start end)
  "Match HTML comments from the START to END."
  (let (finish)
    (goto-char start)
    (while (not finish)
      (let* ((in-comment (nth 4 (syntax-ppss)))
             (comment-begin (nth 8 (syntax-ppss))))
        (cond
         ;; Comment start
         ((and (not in-comment)
               (re-search-forward markdown-regex-comment-start end t))
          (if (or (markdown-inline-code-at-point-p)
                  (markdown-code-block-at-point-p))
              ;; Not a comment after all, look for the next one.
              (goto-char (min (match-end 0) end (point-max)))
            (let ((open-beg (match-beginning 0)))
              (put-text-property open-beg (1+ open-beg)
                                 'syntax-table (string-to-syntax "<"))
              (goto-char (min (1+ (match-end 0)) end (point-max))))))
         ;; Comment end
         ((and in-comment comment-begin
               (re-search-forward markdown-regex-comment-end end t))
          (let ((comment-end (match-end 0)))
            (put-text-property (1- comment-end) comment-end
                               'syntax-table (string-to-syntax ">"))
            ;; Remove any other text properties inside the comment
            (remove-text-properties comment-begin comment-end
                                    markdown--syntax-properties)
            (put-text-property comment-begin comment-end
                               'markdown-comment (list comment-begin comment-end))
            (goto-char (min comment-end end (point-max)))))
         ;; Nothing found
         (t (setq finish t)))))
    nil))

(with-eval-after-load 'markdown-mode
  (advice-add 'markdown-syntax-propertize-comments
              :override #'k/markdown-syntax-propertize-comments))

;; HTML comments are fontified with `markdown-comment-face' via
;; `font-lock-syntactic-face-function', but keyword fontification wins over it
;; on heading lines, so `# Title <!-- note -->' loses the comment face.
;; Re-apply the face on top of the regions markdown-mode has propertized as
;; comments.
(defun k/markdown-match-comment (last)
  "Match the next `<!-- ... -->' comment region up to LAST."
  (markdown-match-propertized-text 'markdown-comment last))

(defun k/markdown-comment-highlight-initialize ()
  (font-lock-add-keywords
   nil '((k/markdown-match-comment . (0 'markdown-comment-face t)))
   'append))

(add-hook 'markdown-mode-hook 'k/markdown-comment-highlight-initialize)

;;-------------------------------------------------------------------
;; CSV
(straight-use-package 'csv-mode)
;; M-x `csv-align-mode'

(defun k/csv-get-field-index ()
  "Extend `csv--field-index' fn - get field index & handle quotes in data.
Take into account case when CSV data can be quoted, e.g.:
Trades,Header,Currency,Symbol,Date/Time,Quantity
Trades,Data,USD,AAPL,\"2000-01-01, 09:00:00\",10
\"Trades,Data,USD,AAPL,\"\"2000-01-01, 09:00:00\"\",10"
  (let ((curr-idx (csv--field-index)))
    (if (= curr-idx 1)
        curr-idx
      (let ((bound-beg (line-beginning-position))
            (bound-end (line-end-position))
            (delta 0))
        (save-mark-and-excursion
          (while (re-search-backward "(\"|\"\").+,.+(\"|\"\")" bound-beg t)
            (setq delta (+ delta 1))))
        (when (and (save-mark-and-excursion
                     (re-search-backward "\".+,.*" bound-beg t)
                     (not (equal bound-beg (point))))
                   (save-mark-and-excursion
                     (re-search-forward "\"" bound-end t)))
          (setq delta (+ delta 1)))
        (- curr-idx delta)))))

;;-------------------------------------------------------------------
(add-to-list 'auto-mode-alist '("PKGBUILD" . shell-script-mode))
;; .xresources
(add-to-list 'auto-mode-alist '("\\.xresources$" . conf-xdefaults-mode))

;; Allow Emacs to handle the passphrase input in the minibuffer
;; instead of a separate dialog.
(setq epg-pinentry-mode 'loopback)

;;-------------------------------------------------------------------
;; graphviz-dot-mode
;;
(use-package graphviz-dot-mode
  :straight '(graphviz-dot-mode :type git :host github
			                          :repo "ppareit/graphviz-dot-mode"
                                :branch "master")
  :config
  (setq graphviz-dot-indent-width 4))

;;-------------------------------------------------------------------
;; mermaid-ascii - DOT, Graph::Easy and Mermaid diagrams in comments and
;; Org source blocks drawn as text, see solutions/mermaid-ascii.el
;;
(use-package mermaid-ascii
  :straight nil
  :bind ("C-c m" . mermaid-ascii-run)
  ;; The first evaluated mermaid-ascii source block in Org loads it.
  :commands org-babel-execute:mermaid-ascii
  :custom
  ;; `boxart' (Unicode box drawing), `ascii', or `dot' (the graph
  ;; written as Graphviz DOT instead of drawn).
  (mermaid-ascii-format 'boxart)
  ;; The syntax: `auto' (told by the first line), `dot', `graph-easy'
  ;; or `mermaid'.
  (mermaid-ascii-from 'auto))

(use-package yaml-mode
  :straight '(yaml-mode :type git :host github
			                          :repo "yoshiki/yaml-mode"
                                :branch "master"))

(use-package nginx-mode
  :straight '(nginx-mode :type git :host github
			                   :repo "ajc/nginx-mode"
                         :branch "master")
  :config
  (progn
    (setq nginx-indent-level 2)))

;; After installing the package, run:
;; M-x `asciidoc-install-grammars'
;;
;; Keep this deferred (the autoloads already claim `.adoc'/`.asciidoc').
;; Loading asciidoc-mode eagerly pulls in `flymake' while `load-path' still
;; only has the built-in one -- straight's `flymake' (an eglot dependency)
;; joins `load-path' later, in `scala-conf'.  `eglot' then greets every LSP
;; buffer with `require-with-check' => "Feature `flymake' is now provided by a
;; different file".  Deferring means the require happens after init, when
;; straight's copy is the one that gets loaded.
(use-package asciidoc-mode
  :defer t
  :straight (asciidoc-mode
             :type git :host github
             :repo "bbatsov/asciidoc-mode"
             :branch "main"))

(provide 'text-modes-conf)
