;;; key-bindings.el --- Key bindings reference  -*- lexical-binding: t -*-

;; No code here: each line names a key, its command and the file that
;; binds it.  Bindings in a mode's keymap go under a subheading saying
;; so; `nil' there means the key is unbound to leave the global command.

;;===================================================================
;; Advanced text editing
;;
;; C-S-m       mc/edit-lines                 advanced-text-editing.el
;; C->         mc/mark-next-like-this        advanced-text-editing.el
;; C-<         mc/mark-previous-like-this    advanced-text-editing.el
;; C-M->       mc/mark-all-like-this         advanced-text-editing.el
;;
;;===================================================================

;;===================================================================
;; Paragraphs
;;
;; M-q         fill-paragraph                Emacs default
;; M-Q         unfill-paragraph              basic-keys.el
;; C-c q       k/markdown-yank-quote         text-modes-conf.el
;; In markdown-mode
;; C-.         k/markdown-quote-or-unquote-this text-modes-conf.el
;; C-c RET     k/markdown-newline-no-fill    text-modes-conf.el
;;
;;===================================================================

;;===================================================================
;; Words
;;
;; M-t         transpose-words               Emacs default
;; M-T         (transpose-words -1)          basic-keys.el
;;
;;===================================================================

;;===================================================================
;; Advanced navigation
;;
;; C-<f3>      k/highlight-thing-at-point    advanced-navigation.el
;; S-<f3>      highlight-symbol-prev         advanced-navigation.el
;; M-<f3>      highlight-symbol-remove-all   advanced-navigation.el
;; C-M-<up>    highlight-symbol-prev         advanced-navigation.el
;; C-M-<down>  highlight-symbol-next         advanced-navigation.el
;; In isearch
;; C-<f3>      k/highlight-isearch-string    advanced-navigation.el
;; M-a         ace-jump-mode                 advanced-navigation.el
;; C-c M-a     ace-jump-mode-pop-mark        advanced-navigation.el
;; C-M-e       eframe-pop-emacs              advanced-navigation.el
;; C-w         eframe-kill-buffer            advanced-navigation.el
;; C-S-w       bury-buffer                   basic-keys.el
;; C-M-z       k/reopen-killed-file          basic-keys.el
;; C-<next>    next-buffer                   basic-keys.el
;; C-<prior>   previous-buffer               basic-keys.el
;; C-x C-c     temporary-persistent-switch-buffer advanced-navigation.el
;;
;;===================================================================

;;===================================================================
;; Point history
;;
;; C-x x       last-change-jump              basic-keys.el
;;
;;===================================================================

;;===================================================================
;; Search & replace
;;
;; C-c r       k/rg                          rg-conf.el
;; In the minibuffer
;; <escape>    abort-recursive-edit          basic-keys.el
;; In markdown-mode, unbound to leave the global commands
;; M-p         nil                           text-modes-conf.el
;; DEL         nil                           text-modes-conf.el
;;
;;===================================================================

;;===================================================================
;; Intellectual point jumps
;;
;; C-M-d       hop-at-point                  advanced-navigation.el
;; C-x d       hop-at-point-other-window     advanced-navigation.el
;; M-S-<left>  xref-go-back                  basic-keys.el
;; M-S-<right> xref-go-forward               basic-keys.el
;; <C-mouse-1> xref-find-definitions-at-mouse global-xref-mouse-mode
;; In ibuffer-mode
;; C-x d       ibuffer-visit-buffer-other-window basic-keys.el
;;
;;===================================================================

;;===================================================================
;; Frames & windows
;;
;; M-k f       make-frame                    basic-keys.el
;; M-m         mirror-window                 basic-keys.el
;; C-u         window-swap-states            basic-keys.el
;; M-<f2>      window-swap-states            basic-keys.el
;; M-<left>    meta-left                     basic-keys.el
;; M-<right>   meta-right                    basic-keys.el
;; s-<left>    shrink-window-horizontally    basic-keys.el
;; s-<right>   enlarge-window-horizontally   basic-keys.el
;; S-s-<left>  shrink-window-horizontally    basic-keys.el, by 20
;; S-s-<right> enlarge-window-horizontally   basic-keys.el, by 20
;; s-<down>    shrink-window                 basic-keys.el
;; s-<up>      enlarge-window                basic-keys.el
;;
;;===================================================================

;;===================================================================
;; Web browser
;;
;; C-c g       web-browse-google             basic-keys.el
;; C-c C-g     web-browse-google-query       basic-keys.el
;; C-M-w       web-browse-google-home        basic-keys.el
;; C-x u       web-browse-url                basic-keys.el
;;
;;===================================================================

;;===================================================================
;; Docker
;;
;; C-c D       docker                        docker-conf.el
;;
;;===================================================================

;;===================================================================
;; Tags
;;
;; C-c G       k/gtags-create                tags-conf.el
;;
;;===================================================================

;;===================================================================
;; Translation
;;
;; C-c t       google-translate-at-point     translate-conf.el
;; C-c T       google-translate-smooth-translate translate-conf.el
;;
;;===================================================================

;;===================================================================
;; Diagrams
;;
;; C-c m       mermaid-ascii-run             text-modes-conf.el
;;
;;===================================================================

;; C-SPC       completion-at-point           basic-keys.el

;;===================================================================
;; Function keys
;;
;; <f1>        consult-buffer                minibuffer-conf.el
;; M-<f1>      k/notes                       advanced-navigation.el
;; C-x M-<f1>  k/notes-search                advanced-navigation.el
;; C-M-n       k/project-find-file           project-conf.el
;; C-c C-f     consult-fd                    minibuffer-conf.el
;; <f2>        consult-imenu                 minibuffer-conf.el
;; <f3>        consult-bookmark              minibuffer-conf.el

;; <f4>        k/shell                       shell-conf.el
;; <f5>        dired-open                    dired-conf.el
;; M-`         k/outline-side                ide.el
;; M-/         k/dirvish-side                dired-conf.el
;; M-<escape>  k/dirvish-side                dired-conf.el
;; <f6>        k/toggle-tab-line-breadcrumb  appearance.el
;; <f7>        k/rg                          rg-conf.el
;; C-<f7>      k/rg-file                     rg-conf.el

;; <f8>        recode-buffer-rotate-ring     reencoding-file.el
;; C-<f8>      eol-buffer-rotate-ring        reencoding-file.el
;; M-<f8>      describe-coding-system        reencoding-file.el
;; <f9>        auto-fill-mode                basic-keys.el
;; <f10>       smerge-mode                   basic-keys.el
;; <f12>       flyspell-mode                 basic-keys.el
;; Russian words typed past the intended key
;; S-<f12>     k/ru-typo-mode                ru-typo-conf.el
;; C-<f12>     k/ru-typo-correct-word        ru-typo-conf.el
;; M-<f12>     k/ru-typo-accept-word         ru-typo-conf.el
;; yasnippet
;; C-y n       yas-new-snippet               yas-conf.el
;; C-y f       yas-describe-tables           yas-conf.el
;; C-y v       yas-visit-snippet-file        yas-conf.el
;; C-y r       yas-reload-all                yas-conf.el
;; C-<tab>     open-line-or-yas              yas-conf.el
;; C-S-<tab>   yas-prev-field                yas-conf.el
;;
;;===================================================================

;;=============================================================================
;; Mode keys & programming language specific keys.
;;

;;----------------------------------------------------------------------
;; Eshell
;; In eshell-mode
;; <home>      eshell-maybe-bol              eshell-conf.el
;; C-c C-e     k/eshell-emacs-mode           eshell-conf.el, toggles on
;; In k/eshell-emacs-mode, arrows by lines instead of the input history
;; <up>        k/line-previous               eshell-conf.el
;; <down>      k/line-next                   eshell-conf.el
;; <escape>    k/eshell-emacs-mode           eshell-conf.el, off, back to the prompt
;; C-g         k/eshell-emacs-mode           eshell-conf.el, off, back to the prompt
;; q           k/eshell-emacs-mode           eshell-conf.el, off, back to the prompt
;; C-c C-e     k/eshell-emacs-mode           eshell-conf.el, off, back to the prompt

;;----------------------------------------------------------------------
;; Ghostel
;; C-x g       ghostel                       ghostel-conf.el
;; C-x p m     ghostel-project               ghostel-conf.el
;; C-x p M     ghostel-project-list-buffers  ghostel-conf.el
;; C-z         k/ghostel-undo-dwim           ghostel-conf.el, the agent's undo
;; C-S-z       k/ghostel-redo-dwim           ghostel-conf.el, the agent's redo
;; In ghostel-semi-char-mode
;; C-x C-e     ghostel-emacs-mode            ghostel-conf.el
;; C-x o       k/ghostel-send-C-x-key        ghostel-conf.el, to the program
;; C-x y       k/ghostel-send-C-x-key        ghostel-conf.el, to the program
;; C-M-a       nil                           ghostel-conf.el, global menu
;; M-`         k/outline-side                ide.el
;; M-/         k/dirvish-side                dired-conf.el
;; M-<escape>  k/dirvish-side                dired-conf.el
;; In ghostel copy and Emacs modes
;; <escape>    ghostel-readonly-exit         ghostel-conf.el
;;   cheat sheet, input modes bound by ghostel itself:
;; C-c C-e     ghostel-emacs-mode            read-only, terminal live
;; C-c C-t     ghostel-copy-mode             read-only, terminal frozen
;; C-c C-j     ghostel-semi-char-mode        back to the terminal
;; C-c M-d     ghostel-char-mode             every key to the program
;; M-RET       ghostel-semi-char-mode        leave char mode
;; q           ghostel-readonly-exit         leave copy or Emacs mode

;;----------------------------------------------------------------------
;; C-M-a, a menu of the keys of k/tools-map: C-M-a KEY below
;; C-M-a       k/tools-menu                  tools-menu-conf.el
;; C-M-a q     transient-quit-one            tools-menu-conf.el, closes the menu

;;----------------------------------------------------------------------
;; Claude Code
;; C-c C-'     claude-code-ide-menu           claude-conf.el
;; C-M-a c     k/claude-code-ide              claude-conf.el
;; C-M-a M-c   claude-code-ide                claude-conf.el
;; C-M-a C     k/claude-code-ide-send-region  claude-conf.el
;; C-M-a t     k/claude-transcript            claude-conf.el
;; In k/claude-transcript-mode
;; g           k/claude-transcript-refresh    claude-conf.el
;; q           quit-window                    claude-conf.el
;; In Claude Code terminal buffers
;; S-<return>  claude-code-ide-insert-newline claude-code-ide.el
;; C-z         k/claude-prompt-undo           claude-conf.el, keeps it for redo
;; C-S-z       k/claude-prompt-redo           claude-conf.el
;; C-l         k/claude-prompt-clear          claude-conf.el, C-z brings it back

;;----------------------------------------------------------------------
;; Codex
;; C-M-a j     k/codex                       codex-conf.el
;; C-M-a J     k/codex-send-region           codex-conf.el
;; In codex-ide-input-mode
;; S-<return>  codex-ide-insert-newline      codex-ide.el
;; S-RET       codex-ide-insert-newline      codex-ide.el
;; In Codex terminal buffers
;; C-z         codex-ide-undo                codex-ide.el, F7 to Codex
;; C-S-z       codex-ide-redo                codex-ide.el, S-<f7> to Codex

;;----------------------------------------------------------------------
;; Pi
;; C-M-a p     pi-ide                        pi-conf.el
;; C-M-a P     pi-ide-send-region            pi-conf.el
;; In pi-ide-input-mode
;; S-<return>  pi-ide-insert-newline         pi-ide.el
;; S-RET       pi-ide-insert-newline         pi-ide.el
;; In Pi terminal buffers
;; C-z         pi-ide-undo                   pi-ide.el, C-- to Pi, Windows C-z
;; C-S-z       pi-ide-redo                   pi-ide.el, S-<f7> to the extension

;;----------------------------------------------------------------------
;; gptel
;; C-M-a b     k/gptel-add-file              llm-conf.el
;; C-M-a s     gptel-send                    llm-conf.el
;; C-M-a m     gptel-menu                    llm-conf.el
;; C-M-a l     k/gptel-context-print         llm-conf.el
;; C-M-a r     gptel-context-remove-all      llm-conf.el
;; C-M-a x     k/gptel-minibuffer            llm-conf.el
;; C-M-a w     k/gptel-rewrite               llm-conf.el
;; C-M-a i     k/llm-suggest                 llm-conf.el

;;----------------------------------------------------------------------
;; emacs lisp
;; In emacs-lisp-mode
;; C-c p       k/el-insert-eval-last-sexp    emacs-lisp-conf.el
;; C-c C-p     k/el-pprint-eval-last-sexp    emacs-lisp-conf.el
;; C-n e b     k/el-eval-buffer              emacs-lisp-conf.el
;; Eval Emacs Lisp in any mode
;; C-c M-e     eval-last-sexp                emacs-lisp-conf.el
;; C-c M-E     k/el-insert-eval-last-sexp    emacs-lisp-conf.el

;;----------------------------------------------------------------------
;; CIDER - Nrepl.el
;; In clojure-mode and clojure-ts-mode
;; C-n j       cider-jack-in                 clojure-conf.el
;; C-n e b     my-cider-eval-buffer          clojure-conf.el
;; C-n q       cider-quit                    clojure-conf.el
;; C-x C-e     k/clojure-eval-last-sexp      clojure-conf.el
;; C-c RET     newline-and-indent            clojure-conf.el
;; M-n         k/clojure-switch-to-current-namespace clojure-conf.el
;; In cider-mode, unbound to leave the global and clojure-mode commands
;; C-c C-f     nil                           clojure-conf.el
;; C-c C-l     nil                           clojure-conf.el
;; C-c RET     nil                           clojure-conf.el
;; C-<f5>      initialize-cljs-repl          clojure-conf.el

;;----------------------------------------------------------------------
;; Scala
;; In scala-mode and scala-ts-mode
;; C-n j       k/scala-start-console-or-switch scala-conf.el
;; C-n c       k/scala-switch-console        scala-conf.el
;; M-e         k/scala-eval-region           scala-conf.el
;; C-n e b     k/scala-eval-buffer           scala-conf.el
;; C-x C-e     k/scala-eval-last-scala-expr  scala-conf.el
;; C-c C-e     k/scala-eval-line             scala-conf.el
;; C-n k       k/scala-compile               scala-conf.el
;; C-c RET     newline-and-indent            scala-conf.el
;; <tab>       k/scala-indent-region         scala-conf.el
;; C-c <tab>   yas-expand                    scala-conf.el
;; C-c i       eglot-code-action-quickfix    scala-conf.el
;; C-c h       eldoc-doc-buffer              scala-conf.el

;;----------------------------------------------------------------------
;; Go
;; In go-ts-mode
;; C-c C-c     go-compile                    go-conf.el
;; C-c C-e     go-run                        go-conf.el
;; C-x C-e     go-run                        go-conf.el

;;----------------------------------------------------------------------
;; Zig
;; In zig-ts-mode
;; C-c C-c     zig-ts-build                  zig-conf.el
;; C-c <tab>   eglot-format-buffer           zig-conf.el
;; C-c ?       k/zig-toggle-inlay-hints      zig-conf.el
;; C-c C-r     zig-ts-run                    zig run the buffer
;; C-c C-t     zig-ts-test                   zig test the buffer
;; C-c C-b C-b zig-ts-build                  zig build
;; C-c C-b C-e zig-ts-build-exe              zig build-exe the buffer
;; C-c C-b C-l zig-ts-build-lib              zig build-lib the buffer
;; C-c C-b C-o zig-ts-build-obj              zig build-obj the buffer

;;----------------------------------------------------------------------
;; JavaScript
;; In js-mode, js-ts-mode, js-json-mode, json-ts-mode, typescript-ts-mode,
;; tsx-ts-mode and astro-ts-mode
;; C-c C-c     k/npm-mode-build              js-conf.el

;; In rst-mode, unbound to leave the global C-M-a menu
;; C-M-a       nil                           text-modes-conf.el
;; In tex-mode and latex-mode, unbound to leave the global command
;; C-j         nil                           text-modes-conf.el

;;----------------------------------------------------------------------
;; Version control
;; M-w         get-vc-status                 version-control.el
;; M-W         k/multi-magit-project-status  version-control.el
;; C-M-g <down> git-gutter:next-hunk         version-control.el
;; C-M-g <up>  git-gutter:previous-hunk      version-control.el
;; C-M-g p     git-gutter:popup-hunk         version-control.el
;; C-M-g r     git-gutter:revert-hunk        version-control.el
;; In magit-mode
;; C-w         kill-current-buffer           version-control.el
;; S-M-w       magit-copy-buffer-revision    version-control.el
;; M-w         diffview-current              version-control.el
;; C-s-<down>  magit-section-forward         version-control.el
;; C-s-<up>    magit-section-backward        version-control.el
;; ;           agent-review-comment          agent-review-conf.el
;; @           agent-review-send             agent-review-conf.el
;; C-c @       agent-review-send-to          agent-review-conf.el
;; In magit-status-mode
;; C-x d       k/magit-diff-visit-worktree-file-other-window version-control.el
;; In multi-magit-status-mode, on a repository heading
;; RET         k/multi-magit-repo-visit      version-control.el
;; In pijul-commit-mode, read-only buffers such as *pijul-record-preview*
;; q           k/pijul-commit-quit           pijul-conf.el
;; c           k/pijul-record                pijul-conf.el
;; l           k/pijul-log                   pijul-conf.el
;; d           k/pijul-commit-show-context   pijul-conf.el
;; k           k/pijul-discard               pijul-conf.el
;; TAB         k/pijul-commit-toggle-hunk    pijul-conf.el
;; <backtab>   k/pijul-commit-toggle-all-hunks pijul-conf.el
;; RET         k/pijul-commit-visit-file     pijul-conf.el
;; C-x d       k/pijul-commit-visit-file-other-window pijul-conf.el
;; ;           agent-review-comment          agent-review-conf.el
;; @           agent-review-send             agent-review-conf.el
;; C-c @       agent-review-send-to          agent-review-conf.el
;; In pijul-commit-mode, while pijul record waits on the buffer
;; C-c C-c     k/pijul-commit-finish         pijul-conf.el
;; C-c C-k     k/pijul-commit-cancel         pijul-conf.el
;; In diffview-mode, scrolling both sides
;; <next>      k/diffview-page-down          version-control.el
;; <prior>     k/diffview-page-up            version-control.el
;; C-<up>      k/diffview-scroll-down-line   version-control.el
;; C-<down>    k/diffview-scroll-up-line     version-control.el
;; <wheel-up>  k/diffview-scroll-down-line   version-control.el
;; <wheel-down> k/diffview-scroll-up-line    version-control.el
;; In smerge-mode, the smerge-command-prefix
;; C-c s       smerge-basic-map              version-control.el
;;   cheat sheet, bound by smerge-mode itself under that prefix:
;; C-c s n     smerge-next                   next conflict
;; C-c s p     smerge-prev                   previous conflict
;; C-c s RET   smerge-keep-current           keep the side at point
;; C-c s u     smerge-keep-upper             keep <<<<<<< side, also C-c s m
;; C-c s l     smerge-keep-lower             keep >>>>>>> side, also C-c s o
;; C-c s b     smerge-keep-base              keep the base (diff3 style)
;; C-c s a     smerge-keep-all               keep all sides
;; C-c s r     smerge-resolve                resolve automatically
;; C-c s C     smerge-combine-with-next      join with the next conflict
;; C-c s E     smerge-ediff                  resolve in ediff
;; C-c s R     smerge-refine                 highlight changed words
;; C-c s = <   smerge-diff-base-upper        diff base with upper
;; C-c s = >   smerge-diff-base-lower        diff base with lower
;; C-c s = =   smerge-diff-upper-lower       diff upper with lower

;;----------------------------------------------------------------------
;; dired
;; In dired-mode
;; DEL         dired-up-directory            dired-conf.el
;; M-p         copy-to-clipboard-dired-current-directory dired-conf.el
;; C-<home>    dired-home                    dired-conf.el
;; C-<end>     dired-end                     dired-conf.el
;; C-M-d       dired-find-file               dired-conf.el
;; In Dirvish buffers
;; `           dirvish-quit                  dired-conf.el
;; <escape>    dirvish-quit                  dired-conf.el
;; TAB         k/dirvish-subtree-toggle      dired-conf.el
;; <right>     k/dirvish-subtree-expand      dired-conf.el
;; <left>      k/dirvish-subtree-collapse    dired-conf.el, else to parent
;; M-f         k/dirvish-copy-file-name      dired-conf.el
;; M-p         k/dirvish-copy-file-path      dired-conf.el
;; DEL         k/dirvish-up-directory        dired-conf.el

;;----------------------------------------------------------------------
;; imenu-list
;; In imenu-list-major-mode (*Ilist*)
;; `           imenu-list-quit-window        ide.el
;; TAB         hs-toggle-hiding              ide.el, on the buttons too
;;   cheat sheet, keys bound by imenu-list itself:
;; RET         imenu-list-ret-dwim           jump, to a heading too
;; SPC         imenu-list-display-dwim       show, stay in the list
;; g           imenu-list-refresh            rebuild the list
;; q           imenu-list-quit-window        close the outline

;;----------------------------------------------------------------------
;; Org
;; In org-mode
;; C-c C-c     k/org-send-at-point           org-conf.el
;; C-c C-r     verb-command-map              org-conf.el
;; C-v         k/org-paste-dwim              org-conf.el

;;----------------------------------------------------------------------
;; Org tables
;; In orgtbl-mode, unbound to leave the global commands
;; M-<left>    nil                           basic-keys.el
;; M-<right>   nil                           basic-keys.el
;; M-<down>    nil                           basic-keys.el
;; M-<up>      nil                           basic-keys.el
;; In orgtbl-mode
;; C-M-<left>  org-table-move-column-left    basic-keys.el
;; C-M-<right> org-table-move-column-right   basic-keys.el
;; C-M-<up>    org-table-move-row-up         basic-keys.el
;; C-M-<down>  org-table-move-row-down       basic-keys.el

;;----------------------------------------------------------------------
;; Tabulated lists
;; In tabulated-list-mode and derived modes (docker.el, *Packages*, ...),
;; unbound to leave the global commands
;; M-<left>    nil                           basic-keys.el
;; M-<right>   nil                           basic-keys.el
;; In tabulated-list-mode and derived modes
;; C-<left>    tabulated-list-previous-column basic-keys.el
;; C-<right>   tabulated-list-next-column    basic-keys.el

;;----------------------------------------------------------------------
;; ejc-sql
;; Global
;; C-x <up>    ejc-show-last-result          ejc-sql-conf.el
;; C-x C-s     ejc-get-temp-editor-buffer    ejc-sql-conf.el
;; Global, acting only in the ejc-sql results buffer
;; C-M-<next>  ejc-show-next-result          ejc-sql-conf.el
;; C-M-<prior> ejc-show-prev-result          ejc-sql-conf.el
;; In ejc-sql-mode, enabled in sql-mode and org-mode
;; C-s-<up>    ejc-previous-sql              ejc-sql-conf.el
;; C-s-<down>  ejc-next-sql                  ejc-sql-conf.el
;; C-S-s-<up>  (ejc-previous-sql t)          ejc-sql-conf.el
;; C-S-s-<down> (ejc-next-sql t)              ejc-sql-conf.el
;;   cheat sheet, bound by ejc-sql-mode itself:
;; C-c C-c     ejc-eval-user-sql-at-point    eval the SQL at point
;; C-c C-r     ejc-eval-user-sql-region      eval the SQL in region
;; C-g         ejc-cancel-query              cancel the running query
;; C-h t       ejc-describe-table            describe the table
;; C-h d       ejc-describe-entity           describe the entity, also M-.
;; M-,         ejc-show-prev-result          previous result
;; C-M-b       ejc-previous-sql              previous SQL statement
;; C-M-f       ejc-next-sql                  next SQL statement
;; C-M-S-b     (ejc-previous-sql t)          previous SQL, marking it
;; C-M-S-f     (ejc-next-sql t)              next SQL, marking it
;; .           ejc-dot-pressed               insert a dot and complete
;; C-c e c     ejc-connect                   connect to a database
;; C-c e i     ejc-connect-interactive       create a connection and connect
;; C-c e <up>  ejc-show-last-result          last result
;; C-c e t     ejc-show-tables-list          tables list
;; C-c e v     ejc-show-views-list           views list
;; C-c e p     ejc-show-procedures-list      procedures list
;; C-c e T     ejc-show-user-types-list      user types list
;; C-c e s     ejc-strinp-sql-at-point       unwrap the SQL from a string literal
;; C-c e S     ejc-dress-sql-at-point        wrap the SQL into a string literal
;; C-c e f     ejc-format-sql-at-point       format the SQL at point
;; In ejc-sql-mode in org-mode, leaving the key to org-mode or global map
;; C-c C-c     nil                           ejc-sql-conf.el
;; C-c C-r     nil                           ejc-sql-conf.el
;; C-M-f       nil                           ejc-sql-conf.el

(provide 'key-bindings)

