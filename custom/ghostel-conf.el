;;; ghostel-conf.el --- ghostel terminal configuration.  -*- lexical-binding: t -*-

;; Keys taken back from cua-mode: paste, screenshots included, and undo,
;; with redo beside it.
;;
;; cua-mode keeps its CUA keys in `cua--cua-keys-keymap', published through
;; `emulation-mode-map-alists', and those maps outrank both the major mode map
;; and `ghostel-semi-char-mode-map' -- so C-v resolves to `cua-paste', C-z to
;; `undo', and a binding in ghostel's own maps would never be consulted.  Join
;; the same mechanism, in front of cua's entry, switched on per buffer.
;; (S-<insert> is absent from that keymap, which is why it can be bound the
;; ordinary way.)
(defvar-local k/ghostel-cua-override nil
  "Non-nil where `k/ghostel-cua-override-map' should take effect.")

(defvar k/ghostel-cua-override-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-v") #'k/ghostel-paste-dwim)
    (define-key map (kbd "C-z") #'k/ghostel-undo-dwim)
    (define-key map (kbd "C-S-z") #'k/ghostel-redo-dwim)
    map)
  "Keymap reclaiming cua-mode's keys inside ghostel buffers.")

(add-to-list 'emulation-mode-map-alists
             `((k/ghostel-cua-override . ,k/ghostel-cua-override-map)))

(defun k/ghostel-enable-cua-override ()
  "Let `k/ghostel-cua-override-map' win over cua-mode here."
  (setq-local k/ghostel-cua-override t))

(defun k/ghostel-ace-jump-words ()
  "Let AceJump word mode find the words inside paths in ghostel."
  (setq-local ace-jump-word-mode-syntax-table (standard-syntax-table)))

(defun k/ghostel-plain-spaces ()
  "Show non-ASCII spaces in ghostel as ordinary ones.
`nobreak-char-display' draws every Unicode horizontal space in the
`nobreak-space' face, underlined.  In a terminal such a space is
program output, not a typo to catch: the ASCII diagrams Claude Code
renders with mermaid-ascii use U+2003 in edge labels, since the edge
line is drawn over ASCII spaces."
  (face-remap-add-relative 'nobreak-space 'default))

(defun k/ghostel-clipboard-image-p ()
  "Non-nil when the clipboard holds an image rather than text.
X11 advertises what it can convert the selection to; a screenshot taken
by any of the usual tools offers `image/png' among its TARGETS.  Windows
lists raw clipboard format names instead: `BITMAP', `DIB' and `DIBV5'
for any picture, plus `PNG' from the Snipping Tool."
  (and (display-graphic-p)
       (let ((targets (ignore-errors (gui-get-selection 'CLIPBOARD 'TARGETS))))
         (and (vectorp targets)
              (seq-some (lambda (target)
                          (let ((name (symbol-name target)))
                            (or (string-prefix-p "image/" name)
                                (member name '("BITMAP" "DIB" "DIBV5" "PNG")))))
                        targets)))))

(defun k/ghostel-image-names-line (text)
  "Return TEXT, trimmed, if it is one line naming an image file.
Claude Code takes a bracketed paste of nothing but names of existing
image files -- one or several on a line, quoted or with escaped
spaces -- for files dropped onto the terminal, and attaches the
pictures in place of the text.  The same characters typed stay text.
Nil for text over several lines, which the CLI keeps as text anyway,
and for text with any other control character, which typing would
turn into a key."
  (let ((line (string-trim text))
        (case-fold-search t))
    (and (not (string-match-p "[[:cntrl:]]" line))
         (string-match-p (rx "." (or "png" "jpg" "jpeg" "gif" "webp")
                             (or eos (not alnum)))
                         line)
         line)))

(defun k/ghostel-paste-dwim ()
  "Paste the clipboard into the terminal, screenshots included.

A screenshot reaches Claude Code, Codex or Pi as a keystroke rather than
as data: the CLI answers C-v by reading the clipboard itself and
attaches the image to its prompt.  Nothing has to travel through Emacs,
which has no way to hand a picture to a PTY anyway.  On Windows Claude
Code and Pi listen for M-v instead; Codex uses C-v on every platform.

The image branch is limited to Claude Code, Codex and Pi buffers: to a shell
C-v means `quoted-insert', so sending it there would only arm the next
keystroke to be taken literally.

A line of text naming an image file is typed into Claude Code rather
than pasted, so that it arrives as the text it is: pasted, the CLI
would attach the picture instead (see `k/ghostel-image-names-line').

Everything else is a text paste through `ghostel-yank', which wraps it
in bracketed paste -- a multi-line paste then arrives as one block
instead of as a run of Return keys, which is what `cua-paste' would have
produced by inserting into the buffer and leaving ghostel's foreign-edit
forwarding to pick the text up."
  (interactive)
  (let (line)
    (cond
     ((and (k/ghostel-clipboard-image-p)
           (or (bound-and-true-p codex-ide-project-root)
               (bound-and-true-p k/codex-project-root)
               (bound-and-true-p pi-ide-project-root)
               (bound-and-true-p claude-code-ide--session)))
      (if (and (eq system-type 'windows-nt)
               (not (or (bound-and-true-p codex-ide-project-root)
                        (bound-and-true-p k/codex-project-root))))
          (ghostel-send-key "v" "meta")
        (ghostel-send-key "v" "ctrl")))
     ((and (bound-and-true-p claude-code-ide--session)
           (setq line (k/ghostel-image-names-line (current-kill 0))))
      (ghostel-send-string line))
     (t (ghostel-yank)))))

(defun k/ghostel-agent-ide-p ()
  "Non-nil in a terminal of an `agent-ide' client, such as Codex or Pi."
  (and (fboundp 'agent-ide-buffer-client) (agent-ide-buffer-client)))

(defun k/ghostel-undo-dwim ()
  "Undo the last edit of the agent's prompt.
Each agent CLI keeps an undo history of its own prompt.  Claude Code
answers `C-_' with it (the `chat:undo' action); Codex and Pi each have
a key of their own, which `agent-ide-undo' sends.  The terminal buffer
itself records no undo -- ghostel disables it -- so the `undo' cua-mode
would run there finds nothing.  Outside agent terminals C-z keeps that
`undo': to a shell it would mean suspending the foreground job."
  (interactive)
  (cond ((bound-and-true-p claude-code-ide--session)
         (ghostel-send-key "_" "ctrl"))
        ((k/ghostel-agent-ide-p) (agent-ide-undo))
        (t (call-interactively #'undo))))

(defun k/ghostel-redo-dwim ()
  "Redo the last undo in the agent's prompt.
Codex redoes its prompt itself and Pi through the pi-ide extension;
`agent-ide-redo' sends either its key.  Claude Code has no redo of its
own.  Elsewhere C-S-z keeps `undo-redo'."
  (interactive)
  (if (k/ghostel-agent-ide-p)
      (agent-ide-redo)
    (call-interactively #'undo-redo)))

(use-package ghostel
  :straight `(ghostel
              :type git :host nil
              :repo "https://github.com/dakra/ghostel"
              :branch "main"
              ;; Remotes named the GitHub way, not straight's: `origin' is
              ;; the fork, `upstream' the original.
              :remote "upstream"
              :fork (:repo ,(pcase system-type
                              ('windows-nt
                               "https://github.com/kostafey/ghostel.git")
                              ('gnu/linux
                               "git@github.com:kostafey/ghostel.git"))
                     :branch "develop"
                     :remote "origin")
              ;; Same file set as the upstream MELPA recipe: without it
              ;; straight links only `lisp/*.el' into the build directory,
              ;; ghostel finds no bundled `etc/terminfo/' and falls back to
              ;; TERM=xterm-256color (choppy redraws in Claude Code & co).
              :files (:defaults "etc" "src" "vendor"
                                "build.zig" "build.zig.zon" "symbols.map"))
  ;; Keep the native module outside the straight build directory, which is
  ;; wiped on every rebuild/update of the package.
  :custom (ghostel-module-directory
           (expand-file-name "ghostel/" user-emacs-directory))
          ;; On Windows zig's native target is MSVC-flavoured and wants a
          ;; Windows SDK (WindowsSdkNotFound without one).  Build against
          ;; MinGW instead, as upstream's Makefile and release DLLs do.
          (ghostel-module-compile-command
           (if (eq system-type 'windows-nt)
               (format "zig build --prefix %%s -Doptimize=ReleaseFast -Dcpu=baseline -Dtarget=%s-windows-gnu"
                       (if (string-match-p "\\`\\(aarch64\\|arm64\\)"
                                           system-configuration)
                           "aarch64" "x86_64"))
             "zig build --prefix %s -Doptimize=ReleaseFast -Dcpu=baseline"))
  ;; Terminal palette slot 6.  `ansi-color-cyan' is cyan3 (#00CDCD), which
  ;; barely holds together on a light background -- and it is what the Claude
  ;; Code TUI paints the option digits of its prompts with: those come as
  ;; plain SGR 36, not as a theme colour, so only the palette can reach them.
  ;; Use the Organic Green palette for ANSI diff counts and tool markers.
  :custom-face (ghostel-color-cyan ((t (:foreground "#0065CC"))))
               (ghostel-color-red ((t (:foreground "#EF2929"))))
               (ghostel-color-green ((t (:foreground "#119011"))))
               (ghostel-color-bright-black ((t (:foreground "#119011"))))
  ;; The module commands carry no autoload cookies upstream, so M-x knows
  ;; them only once `ghostel' is loaded -- yet they are what to reach for
  ;; when the module is missing or broken, i.e. before ghostel ever ran.
  :commands (ghostel-module-compile ghostel-download-module)
  :bind (("C-x g" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-f"  . isearch-forward)
         ("C-r"  . isearch-backward)
         ("M-a"  . ace-jump-mode)
         ("<f1>" . consult-buffer)
         ("<f4>" . k/shell)
         ("C-M-n" . k/project-find-file)
         ;; Only in semi-char mode: copy mode keeps M-w for
         ;; `ghostel-readonly-copy', which is what it is there for.
         ("M-w"  . get-vc-status)
         ("M-W"  . k/multi-magit-project-status)
         ("C-k"  . k/ghostel-send-C-k-and-kill)
         ("C-x C-e" . ghostel-emacs-mode)
         ;; To the program, not `other-window': C-x is in
         ;; `ghostel-keymap-exceptions', so the whole prefix would go to Emacs.
         ;; Claude Code asks for both in its permission prompt.
         ("C-x o"   . k/ghostel-send-C-x-key)
         ("C-x y"   . k/ghostel-send-C-x-key)
         ;; `ghostel-mode-map' sends C-g on to the program, and Claude Code
         ;; answers ^G by opening the prompt in $EDITOR -- a buffer here, see
         ;; claude-conf.el -- with the session parked on "Save and close
         ;; editor to continue..." until C-x # ends it.  Nothing here wants
         ;; to type ^G anyway: the interrupt is `C-c C-c' and the quit
         ;; `C-c C-\', and `C-q C-g' still sends it for the rare program that
         ;; reads it.
         ;; Copy and Emacs modes bind C-g to `ghostel-readonly-exit', char
         ;; mode goes on sending it -- both are what they should be.
         ("C-g"  . k/ghostel-keyboard-quit)
         ("M-<left>"   . meta-left)
         ("M-<right>"  . meta-right)
         ("M-<up>"     . windmove-up)
         ("M-<down>"   . windmove-down)
         ;; Use the global `mirror-window' binding instead of typing M-m.
         ("M-m"        . nil)
         ;; The global C-M-a menu (Claude Code, gptel, align) instead of
         ;; sending C-M-a to the program.
         ("C-M-a"      . nil)
         ("C-<prior>"  . previous-buffer)
         ("C-<next>"   . next-buffer)
         ;; Scrolling with the keys `basic-keys' gives it everywhere else:
         ;; a wheel notch for the program, a line for the buffer -- see
         ;; `k/ghostel-scroll'.
         ("C-<up>"     . k/ghostel-scroll-backward)
         ("C-<down>"   . k/ghostel-scroll-forward)
         ("<delete>"   . (lambda () (interactive) (ghostel-send-key "d" "ctrl")))
         ;; C-v and C-z are handled by `k/ghostel-cua-override-map' instead: a
         ;; binding here would be shadowed by cua-mode.
         ("S-<insert>" . k/ghostel-paste-dwim)
         ;; Selecting and sexp motion as in any other buffer (`basic-keys').
         ;; Semi-char mode would otherwise forward these to the program, which
         ;; has no use for them; run as Emacs commands they take the buffer
         ;; into copy mode on their own -- `ghostel-mark-activation-input-mode'
         ;; answers the mark, `ghostel-point-leave-input-mode' the bare motion
         ;; -- and there the global bindings carry on from where these leave
         ;; off, the terminal frozen while the region is picked out.
         ("S-<right>"     . (lambda () (interactive) (k/char-forward t)))
         ("S-<left>"      . (lambda () (interactive) (k/char-backward t)))
         ("S-<up>"        . (lambda () (interactive) (k/line-previous t)))
         ("S-<down>"      . (lambda () (interactive) (k/line-next t)))
         ("S-<home>"      . (lambda () (interactive) (k/line-beginning t)))
         ("S-<end>"       . (lambda () (interactive) (k/line-end t)))
         ("C-S-<right>"   . (lambda () (interactive) (k/word-forward t)))
         ("C-S-<left>"    . (lambda () (interactive) (k/word-backward t)))
         ;; Motion with no region of its own has to say so: ghostel wires
         ;; `ghostel-maybe-leave-input' into isearch and the minibuffer only,
         ;; and leaves other jumps to call it.  Without it point drifts off
         ;; the cursor and the next redraw hauls it back.
         ("C-M-<right>"   . (lambda () (interactive)
                              (k/sexp-forward) (ghostel-maybe-leave-input)))
         ("C-M-<left>"    . (lambda () (interactive)
                              (k/sexp-backward) (ghostel-maybe-leave-input)))
         ("C-M-S-<right>" . (lambda () (interactive) (k/sexp-forward t)))
         ("C-M-S-<left>"  . (lambda () (interactive) (k/sexp-backward t)))
         ("C-S-<home>"    . (lambda () (interactive) (k/buffer-beginning t)))
         ("C-S-<end>"     . (lambda () (interactive) (k/buffer-end t)))
         ;; The same scrolling in copy and Emacs modes, which share this map;
         ;; `k/ghostel-scroll' tells the two apart.
         :map ghostel-readonly-mode-map
         ("C-<up>"        . k/ghostel-scroll-backward)
         ("C-<down>"      . k/ghostel-scroll-forward)
         ;; Out of copy and Emacs modes.  Not in semi-char mode: there
         ;; Esc belongs to the program.
         ("<escape>"      . ghostel-readonly-exit)
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :hook ((ghostel-mode . k/ghostel-enable-cua-override)
         (ghostel-mode . k/ghostel-ace-jump-words)
         (ghostel-mode . k/ghostel-plain-spaces))
  :config
  ;; Copying several lines out of a full-screen TUI.
  ;;
  ;; Every copy out of a ghostel buffer runs through
  ;; `ghostel--filter-soft-wraps', which drops the newline of each row the
  ;; terminal marked as soft-wrapped -- so a shell line that spilled over the
  ;; right edge comes back as the single line it logically is.
  ;;
  ;; On the alternate screen that rule misfires.  A TUI paints the grid row by
  ;; row, and Claude Code (like anything built on Ink) ends a row that reaches
  ;; the last column by letting the terminal wrap rather than by writing the
  ;; newline itself.  Its panels are padded to the full width, so nearly every
  ;; row carries the soft-wrap flag and a copied block -- a code listing, a
  ;; diff, a command it proposes -- arrives as one long line with the padding
  ;; baked into the middle of it.
  ;;
  ;; Nothing distinguishes those rows from a genuine spillover, but on the
  ;; alternate screen the distinction does not matter: there is no scrollback
  ;; to reflow, the program has already laid the text out for this width, and
  ;; the rows on screen are the lines to copy.  Keep them, and let the trailing
  ;; whitespace trim `ghostel--clean-copy-text' does next take off the padding.
  (defun k/ghostel-keep-alt-screen-rows (filter-fn text)
    "Keep the row newlines in TEXT while the alternate screen is up.
FILTER-FN is the advised `ghostel--filter-soft-wraps', used as usual
for the main screen, where a wrapped row really is a continuation."
    (if (ghostel-alt-screen-p) text (funcall filter-fn text)))

  (advice-add 'ghostel--filter-soft-wraps :around
              #'k/ghostel-keep-alt-screen-rows)

  ;; Where an ace-jump lands.
  ;;
  ;; ghostel answers a jump out of the live input on its own only for the two
  ;; it is wired into, isearch and the minibuffer, and leaves every other one
  ;; to call `ghostel-maybe-leave-input' -- otherwise point drifts off the
  ;; cursor and the next redraw hauls it back, the same way the sexp motions
  ;; above have to say so.  `M-a' is the jump used here most.
  ;;
  ;; It goes to Emacs mode rather than to the copy mode
  ;; `ghostel-point-leave-input-mode' would pick, because the reason to jump
  ;; into a terminal is to read or copy something while the program keeps
  ;; working, and copy mode freezes exactly the output being followed.  The
  ;; buffer is read-only either way, so everything reached from there -- the
  ;; selection keys, `M-w', hyperlinks -- behaves identically.
  ;;
  ;; `ace-jump-mode-end-hook' runs only after the jump itself, on both the
  ;; single-candidate and the label-selected paths, so an aborted jump leaves
  ;; the mode alone.
  ;;
  ;; Entering Emacs mode can itself haul point back: `ghostel--enter-readonly'
  ;; shows its entry message while the input mode is still semi-char, the
  ;; message redisplays, and a pending window size change runs
  ;; `ghostel--adjust-size', which re-anchors the window and snaps point to
  ;; the terminal cursor before Emacs mode is set.  So put point back where
  ;; the jump left it; off the cursor, Emacs mode stops following the output.
  (defun k/ghostel-ace-jump-leave-input ()
    "Enter `ghostel-emacs-mode' where an ace-jump landed in a terminal.
A no-op outside ghostel buffers, and in copy and Emacs modes, which are
read-only already -- `ghostel-emacs-mode' toggles, and calling it there
would drop the jump straight back into the terminal."
    (when (and (derived-mode-p 'ghostel-mode)
               (not (memq ghostel--input-mode '(copy emacs))))
      (let ((target (point)))
        (ghostel-emacs-mode)
        (goto-char target))))

  (add-hook 'ace-jump-mode-end-hook #'k/ghostel-ace-jump-leave-input)

  (defun k/ghostel-keyboard-quit ()
    "Quit, instead of sending `C-g' to the program.
`ghostel-mode' binds `inhibit-quit' so that C-g reaches the keymap as
an ordinary key -- but reading it still raised `quit-flag', and nothing
lowers it here, so it would fire as a stray quit in the first buffer
that does not inhibit it.  `ghostel-send-C-g' clears the flag for the
same reason; do that, then quit as everywhere else."
    (interactive)
    (setq quit-flag nil)
    (keyboard-quit))

  (defun k/ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (defun k/ghostel-send-C-x-key ()
    "Send `C-x' and the key that followed it to the program.
Bound under the C-x prefix, e.g. `C-x o', which would otherwise run
`other-window'."
    (interactive)
    (ghostel-send-key "x" "ctrl")
    (ghostel-send-key (char-to-string (event-basic-type last-command-event))))

  ;; Scrolling with C-<up> / C-<down>, the keys `basic-keys' gives it
  ;; everywhere else.
  ;;
  ;; Where the scrollback lives decides what they can do.  Under a fullscreen
  ;; TUI -- Claude Code, and anything else on the alternate screen -- the
  ;; buffer holds the visible grid and nothing more: there is no history above
  ;; `point-min' to scroll to, and the transcript worth scrolling is the
  ;; program's own.  Which is why the wheel scrolls one of those and
  ;; `scroll-down-line' scrolls nothing: ghostel hands a wheel notch to the
  ;; program whenever it has asked to track the mouse.
  ;;
  ;; So these keys send the program the press a wheel notch would have sent,
  ;; through the call ghostel's own wheel intercept ends in, which encodes
  ;; whichever mouse protocol is in force.  That is for a program tracking the
  ;; mouse, in semi-char mode and in Emacs mode alike: Emacs mode keeps the
  ;; terminal live, so the program redraws the buffer under the scroll.  For a
  ;; program that ignores the mouse -- a shell, whose scrollback ghostel does
  ;; materialize into the buffer -- and in copy mode, which freezes the
  ;; terminal and leaves the buffer the only thing to scroll, the line scroll
  ;; runs instead, the one the wheel falls back to there.
  ;;
  ;; The wheel itself does not follow into Emacs mode: ghostel's intercept
  ;; forwards it in semi-char and char modes only.
  (defun k/ghostel-scroll (button count)
    "Scroll COUNT wheel notches: BUTTON 4 back, 5 forward.
Sent to the program while it tracks the mouse and the terminal is live
-- semi-char or Emacs mode -- applied to the buffer a line at a time
otherwise.  In Codex, target the transcript even when point is in the
prompt editor."
    (let ((posn (or (and (or (bound-and-true-p codex-ide-project-root)
                             (bound-and-true-p k/codex-project-root))
                         ;; Codex routes wheel events by screen position.  Aim
                         ;; inside the transcript, below its sticky prompt
                         ;; header, rather than at the composer containing the
                         ;; cursor.
                         (posn-at-x-y (* 2 (default-font-width))
                                      (* 2 (default-line-height))))
                    (posn-at-point)
                    (posn-at-x-y 0 0)))
          (scroll (if (eq button 4) #'scroll-down-line #'scroll-up-line)))
      (condition-case err
          (dotimes (_ (or count 1))
            (if (and ghostel--term
                     (memq ghostel--input-mode '(semi-char emacs))
                     (ghostel--mouse-tracking-p ghostel--term))
                (let ((cell (ghostel--posn-cell posn)))
                  (ghostel--mouse-event ghostel--term 0 button ; press
                                        (cdr cell) (car cell) 0))
              (funcall scroll 1)))
        ;; Say so rather than ding, the way `mwheel-scroll' does.
        ((beginning-of-buffer end-of-buffer)
         (message "%s" (error-message-string err))))))

  (defun k/ghostel-scroll-backward (&optional count)
    "Scroll back through the scrollback, COUNT notches (one by default)."
    (interactive "p")
    (k/ghostel-scroll 4 count))

  (defun k/ghostel-scroll-forward (&optional count)
    "Scroll forward through the scrollback, COUNT notches (one by default)."
    (interactive "p")
    (k/ghostel-scroll 5 count))

  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t)
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer))
  )

(provide 'ghostel-conf)

;;; ghostel-conf.el ends here
