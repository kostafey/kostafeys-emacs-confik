;;; claude-conf.el  -*- lexical-binding: t -*-

(require 'project-conf)                 ; for `k/project-root'

;; `web-server' is a hard dependency of claude-code-ide, but straight names
;; local repo directories after the repo basename alone, and two unrelated
;; projects share the name "emacs-web-server": eschulte's (this package) and
;; skeeto's (which is simple-httpd).  Whichever is cloned first wins the
;; directory, and here it was skeeto's, so straight built a web-server with
;; no web-server.el in it, `ws-start' stayed undefined and the MCP server
;; failed to start.  A distinct `:local-repo' keeps the two apart.
;;
;; No `:after' tie-up in the other direction: claude-code-ide requires
;; web-server itself when its HTTP server first loads, and this declaration is
;; only here to put the right one on `load-path'.
(use-package web-server
  :straight `(web-server
              :type git :host github
              :repo "eschulte/emacs-web-server"
              :local-repo "eschulte-emacs-web-server"))

(defun k/claude-code-ide--live-session-p (project-dir)
  "Non-nil when PROJECT-DIR has a Claude Code instance with a live buffer."
  (seq-some (lambda (session)
              (buffer-live-p (claude-code-ide-mcp-session-buffer session)))
            (claude-code-ide-mcp--sessions-for-project project-dir)))

;; `/exit' does not end the conversation any more: the CLI keeps it as a
;; background session, and it is still there after the terminal that ran it is
;; gone.  `claude agents --json' lists what is running -- around 150 ms, and
;; only on the path that is about to spawn a terminal anyway -- and
;; `claude attach ID' opens one of them here.
(defun k/claude-code-ide--background-session (project-dir)
  "Return the id of the newest background session in PROJECT-DIR, or nil.
`--cwd' scopes the listing to PROJECT-DIR and below, so a session started
in a subdirectory of the project counts as well.

The listing also carries the `interactive' sessions -- the ones a
terminal is already running, another Emacs, a VS Code panel, a shell of
my own -- and those have to go: `claude attach' is for the sessions no
terminal owns, and an interactive entry does not even carry an `id' to
attach by, only the `sessionId' that `attach' refuses.  Left in, the
newest of them is what the sort picks and the attach quietly never
happens.

Runs through `process-file', which puts the query on the same host as a
TRAMP project."
  (with-temp-buffer
    (let ((default-directory project-dir))
      (when (eq 0 (process-file claude-code-ide-cli-path nil t nil
                                "agents" "--json" "--cwd"
                                (file-local-name (directory-file-name project-dir))))
        (goto-char (point-min))
        (when-let* ((sessions (ignore-errors
                                (json-parse-buffer :object-type 'alist
                                                   :array-type 'list))))
          (alist-get 'id
                     (car (sort (seq-filter
                                 (lambda (session)
                                   (equal (alist-get 'kind session) "background"))
                                 sessions)
                                (lambda (a b)
                                  (> (or (alist-get 'startedAt a) 0)
                                     (or (alist-get 'startedAt b) 0)))))))))))

(defvar k/claude-code-ide--attach-id nil
  "Background session id to attach to, bound around the spawn.")

(defun k/claude-code-ide--attach-command (build &rest args)
  "Return a `claude attach' command while attaching, else BUILD with ARGS.
None of what BUILD assembles applies to an attach: the session is already
running, carrying the MCP config and system prompt it was started with,
and `attach' is a subcommand that would reject those flags anyway."
  (if k/claude-code-ide--attach-id
      (concat claude-code-ide-cli-path " attach "
              (shell-quote-argument k/claude-code-ide--attach-id))
    (apply build args)))

;; The `--mcp-config' JSON reaches the command line escaped for `sh -c' -- a
;; backslash before every quote -- and only the vterm backend, the one that
;; hands the command to a shell, ever undoes that.  ghostel and eat split the
;; same string themselves with `split-string-shell-command' and exec the
;; program directly, and on Windows that split leaves the escaping in place:
;; `shell.el' gives the parser `shell-file-name-quote-list' for its unescaping
;; rules, and that is nil here, because a backslash is a directory separator
;; rather than an escape character.  What the CLI gets is
;; `{\"mcpServers\":...}', which is not JSON, so it takes the argument for a
;; file name instead and exits: "Invalid MCP configuration: MCP config file
;; not found".
;;
;; That exit lands about a second in -- past the liveness check at the end of
;; `claude-code-ide--start-session', which is what would have reported it --
;; so the session announces itself as started and the process sentinel tears
;; the terminal down right after: no ghostel buffer, no error, nothing but the
;; "Claude Code started in ..." line left in *Messages*.
(defun k/claude-code-ide--unescape-mcp-config (parsed)
  "Undo the `sh' escaping of the `--mcp-config' argument in PARSED.
PARSED is the (PROGRAM . ARGS) cons that
`claude-code-ide--parse-command-string' returns.  One pass removing a
backslash before any character inverts both escaping steps the package
applies, the doubling of backslashes and the quoting of quotes.

Windows only: everywhere else the split has already done it, and a
second round would eat backslashes that belong to the JSON."
  (if (not (eq system-type 'windows-nt))
      parsed
    (let ((mcp-config nil))
      (cons (car parsed)
            (mapcar (lambda (arg)
                      (if mcp-config
                          (progn
                            (setq mcp-config nil)
                            (replace-regexp-in-string "\\\\\\(.\\)" "\\1" arg))
                        (setq mcp-config (equal arg "--mcp-config"))
                        arg))
                    (cdr parsed))))))

(with-eval-after-load 'claude-code-ide
  (advice-add 'claude-code-ide--build-claude-command
              :around #'k/claude-code-ide--attach-command)
  (advice-add 'claude-code-ide--parse-command-string
              :filter-return #'k/claude-code-ide--unescape-mcp-config))

;; The package announces its WebSocket server with a lockfile in
;; "~/.claude/ide/", and the CLI looks for it there to connect -- selection
;; tracking, diagnostics and the rest of the IDE side ride on that connection.
;; On Windows the two disagree on what "~" is: Emacs takes it from HOME,
;; which here is %APPDATA%, while the CLI reads %USERPROFILE%\.claude.  The
;; lockfile lands in a directory nobody reads, and the session runs without
;; ever hearing from the editor: no "N lines selected", no error either.  The
;; emacs-tools MCP server is unaffected -- it reaches the CLI through
;; `--mcp-config', not through a lockfile.
(defun k/claude-code-ide-mcp--lockfile-directory (directory)
  "Return the lockfile directory the CLI reads, in place of DIRECTORY.
Windows only: elsewhere Emacs and the CLI agree on the home directory.
Honours CLAUDE_CONFIG_DIR, which moves the CLI's configuration directory."
  (if (not (eq system-type 'windows-nt))
      directory
    (file-name-as-directory
     (expand-file-name "ide"
                       (or (getenv "CLAUDE_CONFIG_DIR")
                           (expand-file-name ".claude" (getenv "USERPROFILE")))))))

(with-eval-after-load 'claude-code-ide-mcp
  (advice-add 'claude-code-ide-mcp--lockfile-directory
              :filter-return #'k/claude-code-ide-mcp--lockfile-directory))

;; Every command of the package -- starting an instance, switching to one,
;; sending it a prompt, the menu -- learns from
;; `claude-code-ide--get-working-directory' which directory Claude Code runs
;; in, and that answers with the buffer's `project-current': the innermost
;; repository.  A file of a repository nested in the project's own -- notes
;; kept in a "notes/" repository of their own, say -- would start Claude Code
;; in "notes/", blind to the project around it, and never find the instance
;; running at the project root.  The root is the one
;; `k/multi-magit-project-status' covers instead, see `k/project-root'.
(with-eval-after-load 'claude-code-ide
  (advice-add 'claude-code-ide--get-working-directory
              :override #'k/project-root))

;; The package ties a buffer to its instances by exact project root: the
;; buffer's `project-current' has to be the very directory the session was
;; started in.  A session opened over a tree of repositories -- one in
;; "c:/workspace/", which a `.project' marker makes a project of its own --
;; never hears of the files inside them: "project/" has its own `.git',
;; so its buffers report "c:/workspace/project/" as their root, no
;; session matches it, and selection tracking quietly skips them.  No
;; "N lines selected", while a buffer of the repository the session sits in
;; reports fine.
(defun k/claude-code-ide-mcp--enclosing-session-project (project-dir)
  "Return PROJECT-DIR, or the session root enclosing the buffer.
PROJECT-DIR is what the package resolved for the current buffer.  When
no instance runs there, the deepest session root above the buffer's
file -- or its `default-directory' -- is returned instead, so a file of
a nested repository still reaches a Claude Code started higher up."
  (if (or (null claude-code-ide-mcp--sessions)
          (claude-code-ide-mcp--sessions-for-project project-dir))
      project-dir
    (let ((file (expand-file-name (or (buffer-file-name) default-directory)))
          (ignore-case (memq system-type '(windows-nt ms-dos cygwin)))
          (best nil))
      (maphash (lambda (_id session)
                 (let ((root (claude-code-ide-mcp-session-project-dir session)))
                   (when (and (string-prefix-p (file-name-as-directory
                                                (expand-file-name root))
                                               file ignore-case)
                              (> (length root) (length best)))
                     (setq best root))))
               claude-code-ide-mcp--sessions)
      (or best project-dir))))

(with-eval-after-load 'claude-code-ide-mcp
  (advice-add 'claude-code-ide-mcp--get-buffer-project
              :filter-return #'k/claude-code-ide-mcp--enclosing-session-project))

(defun k/claude-code-ide ()
  "Bring up this project's Claude Code, whatever state it is in.

An instance running in Emacs is switched to; a conversation the CLI still
has running in the background is attached to -- that is the one true
continuation, since the process never died -- and anything else starts a
fresh session.

Deliberately no `claude -c': continuing the last conversation of a
directory means resurrecting whatever was last discussed there, whole,
at a cost that grows with it -- the transcripts here run to megabytes.
`/resume' picks a conversation from inside a session instead, by name and
on purpose.

Instances are looked up in the registry by project root, so named and
numbered ones count too, not just the plain `*claude-code[PROJECT]*'
buffer.  With a prefix argument and several running,
`claude-code-ide-switch-to-buffer' asks which one to switch to."
  (interactive)
  ;; The keybinding fires before the package is loaded -- `:bind' autoloads
  ;; only the commands it binds, and everything below is internal.
  (require 'claude-code-ide)
  ;; A session outlives the terminal whose process has died; left in the
  ;; registry it would pass for a live one and send us to a dead buffer.
  (claude-code-ide--cleanup-dead-sessions)
  (let* ((project-dir (claude-code-ide--get-working-directory))
         (live (k/claude-code-ide--live-session-p project-dir))
         (background (unless live
                       (k/claude-code-ide--background-session project-dir))))
    (cond
     (live
      (call-interactively #'claude-code-ide-switch-to-buffer))
     (background
      (let ((k/claude-code-ide--attach-id background))
        (claude-code-ide)))
     (t
      (call-interactively #'claude-code-ide)))))

(defun k/claude-code-ide-send-region (beg end)
  "Send the region from BEG to END as a prompt to this project's Claude Code.
The instance is the one `claude-code-ide-send-prompt' picks for the
current buffer: with a prefix argument and several running, it asks."
  (interactive "r")
  (unless (use-region-p)
    (user-error "No active region"))
  (let ((text (buffer-substring-no-properties beg end)))
    (when (string-blank-p text)
      (user-error "Region is blank"))
    (claude-code-ide-send-prompt text)
    (deactivate-mark)))

(defun k/claude-code-ide-sessions (directory)
  "Return the live Claude Code instances run for DIRECTORY.
Each is (LABEL . SESSION), LABEL the name of the instance's buffer.  Never loads
claude-code-ide: without it, no instance can be running."
  (when (featurep 'claude-code-ide)
    (let ((directory (file-name-as-directory (expand-file-name directory)))
          (sessions nil))
      (maphash
       (lambda (_id session)
         (let ((dir (file-name-as-directory
                     (expand-file-name
                      (claude-code-ide-mcp-session-project-dir session)))))
           (when (and (or (string= dir directory)
                          (condition-case nil
                              (file-equal-p dir directory)
                            (file-error nil)))
                      (buffer-live-p
                       (claude-code-ide-mcp-session-buffer session)))
             (push (cons (buffer-name
                          (claude-code-ide-mcp-session-buffer session))
                         session)
                   sessions))))
       claude-code-ide-mcp--sessions)
      sessions)))

(defun k/claude-code-ide-send-to-session (session text)
  "Submit TEXT as a prompt to the Claude Code instance SESSION."
  (claude-code-ide-send-prompt text session))

;; The whole conversation of a session, as text to search.
;;
;; Claude Code draws on the alternate screen, so its terminal buffer holds the
;; visible grid and nothing more: `isearch' there finds only what is on
;; screen, and nothing can move the TUI to a match anyway.  The CLI writes the
;; conversation to ~/.claude/projects/<dir>/<session-id>.jsonl as it goes;
;; rendered into an org buffer, that is something to search, fold and copy
;; from.  The JSONL holds far more than the conversation -- API requests, file
;; snapshots, mode changes, thinking -- and only the prompts, the replies and
;; one line per tool call are kept.

(defun k/claude-transcript--config-dir ()
  "Return the Claude Code configuration directory.
On Windows it is under USERPROFILE, which is not where `~' leads when
HOME is set elsewhere."
  (file-name-as-directory
   (or (getenv "CLAUDE_CONFIG_DIR")
       (expand-file-name ".claude"
                         (or (and (eq system-type 'windows-nt)
                                  (getenv "USERPROFILE"))
                             "~")))))

(defun k/claude-transcript--sessions (directory)
  "Return the sessions `claude agents' lists in DIRECTORY and below.
Each is an alist with `sessionId', `name' and `startedAt'; the
background sessions carry the `sessionId' too.  The terminal backend runs
no Emacs process, so there is no pid to tell the session of a given
buffer by."
  (with-temp-buffer
    (let ((default-directory directory))
      (when (eq 0 (ignore-errors
                    (process-file (or (bound-and-true-p claude-code-ide-cli-path)
                                      "claude")
                                  nil t nil "agents" "--json" "--cwd"
                                  (file-local-name
                                   (directory-file-name directory)))))
        (goto-char (point-min))
        (seq-filter (lambda (session) (alist-get 'sessionId session))
                    (ignore-errors
                      (json-parse-buffer :object-type 'alist
                                         :array-type 'list)))))))

(defun k/claude-transcript--newest-file (directory)
  "Return the newest transcript of DIRECTORY, or nil.
The CLI names the directory of a project's transcripts after its path,
every character but a letter or a digit replaced with a dash."
  (let ((dir (expand-file-name
              (replace-regexp-in-string
               "[^[:alnum:]]" "-"
               (directory-file-name (expand-file-name directory)))
              (expand-file-name "projects" (k/claude-transcript--config-dir)))))
    (car (sort (file-expand-wildcards (expand-file-name "*.jsonl" dir))
               #'file-newer-than-file-p))))

(defun k/claude-transcript--file (directory)
  "Return (FILE . NAME), the transcript to show for DIRECTORY.
The running session there, asked which when there are several; with
none running, the newest transcript of DIRECTORY."
  (let* ((sessions (k/claude-transcript--sessions directory))
         (session
          (if (cdr sessions)
              (let ((choices
                     (mapcar (lambda (s)
                               (cons (or (alist-get 'name s)
                                         (alist-get 'sessionId s))
                                     s))
                             sessions)))
                (cdr (assoc (completing-read "Session: " choices nil t)
                            choices)))
            (car sessions)))
         (file (when session
                 (car (file-expand-wildcards
                       (expand-file-name
                        (format "projects/*/%s.jsonl"
                                (alist-get 'sessionId session))
                        (k/claude-transcript--config-dir)))))))
    (if file
        (cons file (or (alist-get 'name session)
                       (file-name-base file)))
      (let ((file (k/claude-transcript--newest-file directory)))
        (unless file
          (user-error "No Claude Code transcript for %s" directory))
        (cons file (file-name-base file))))))

(defun k/claude-transcript--tool-line (block)
  "Return the one line that stands for the tool call BLOCK."
  (let* ((input (alist-get 'input block))
         (arg (seq-some (lambda (key) (alist-get key input))
                        '(file_path command pattern description
                          url query code prompt))))
    (format "- [%s]%s" (alist-get 'name block)
            (if (stringp arg)
                (concat " " (truncate-string-to-width
                             (car (split-string arg "\n")) 100 nil nil "…"))
              ""))))

(defun k/claude-transcript--entry (entry)
  "Return (ROLE . PARTS) for the transcript line ENTRY, or nil.
ROLE is `user' or `claude'; PARTS are strings, a text or a tool line.
Meta entries, side chains and messages the CLI injects in tags --
system reminders, task notifications, slash command output -- are
not part of the conversation."
  (let ((type (alist-get 'type entry))
        (content (alist-get 'content (alist-get 'message entry))))
    (when (and (member type '("user" "assistant"))
               (not (alist-get 'isMeta entry))
               (not (alist-get 'isSidechain entry)))
      (let ((parts
             (if (stringp content)
                 (list content)
               (delq nil
                     (mapcar
                      (lambda (block)
                        (pcase (alist-get 'type block)
                          ("text" (alist-get 'text block))
                          ("tool_use" (k/claude-transcript--tool-line block))))
                      content)))))
        (setq parts (seq-remove
                     (lambda (part)
                       (or (string-blank-p part)
                           (and (equal type "user")
                                (string-match-p "\\`<[-a-z]+>" part))))
                     parts))
        (when parts
          (cons (if (equal type "user") 'user 'claude) parts))))))

(defun k/claude-transcript--render (file)
  "Insert the conversation of the transcript FILE at point.
A prompt is a top heading, with its time and first line; the replies
to it are one subheading under it."
  (let ((entries nil)
        (last-role nil)
        (last-tool nil)
        (fresh nil))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8))
        (insert-file-contents file))
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties
                     (point) (line-end-position))))
          (when-let* ((entry (ignore-errors
                               (json-parse-string line
                                                  :object-type 'alist
                                                  :array-type 'list
                                                  :null-object nil
                                                  :false-object nil))))
            (push entry entries)))
        (forward-line 1)))
    (dolist (entry (nreverse entries))
      (when-let* ((item (k/claude-transcript--entry entry)))
        (let ((role (car item)))
          (cond
           ((eq role 'user)
            (let ((time (alist-get 'timestamp entry))
                  (text (org-escape-code-in-string
                         (string-join (cdr item) "\n\n"))))
              (unless (bobp) (insert "\n"))
              (insert (format "* %s%s\n"
                              (if time
                                  (format-time-string
                                   "%Y-%m-%d %H:%M " (date-to-time time))
                                "")
                              (truncate-string-to-width
                               (car (split-string text "\n")) 70 nil nil "…"))
                      text "\n")))
           (t
            (unless (eq last-role 'claude)
              (insert "\n** Claude\n")
              (setq fresh t))
            ;; Tool lines run together as one list; a text stands apart.
            (dolist (part (cdr item))
              (let ((tool (string-prefix-p "- [" part)))
                (unless (or fresh (and tool last-tool))
                  (insert "\n"))
                (insert (if tool part (org-escape-code-in-string part)) "\n")
                (setq last-tool tool
                      fresh nil)))))
          (setq last-role role)
          (when (eq role 'user) (setq last-tool nil)))))))

(defvar-local k/claude-transcript--source nil
  "The transcript file the buffer shows.")

(defun k/claude-transcript-revert (&rest _)
  "Read the transcript again: the session goes on writing it."
  (let ((inhibit-read-only t)
        (line (line-number-at-pos))
        (at-end (eobp)))
    (erase-buffer)
    (k/claude-transcript--render k/claude-transcript--source)
    (if at-end
        (goto-char (point-max))
      (goto-char (point-min))
      (forward-line (1- line)))))

(defun k/claude-transcript-refresh ()
  "Read the transcript again and say so."
  (interactive)
  (revert-buffer)
  (message "Transcript updated"))

(defvar-keymap k/claude-transcript-mode-map
  "g" #'k/claude-transcript-refresh
  "q" #'quit-window)

(define-minor-mode k/claude-transcript-mode
  "Read-only view of a Claude Code transcript; \\`g' reads it again."
  :keymap k/claude-transcript-mode-map
  (setq-local revert-buffer-function #'k/claude-transcript-revert)
  (setq buffer-read-only t))

(defun k/claude-transcript ()
  "Show the conversation of this project's Claude Code session.
In an org buffer of its own, to search with `isearch' or `consult-line'
and to fold by prompt.  The session is the one running for the project,
asked which when there are several; with none running, the newest
transcript of the project."
  (interactive)
  (require 'org)
  (let* ((directory (k/project-root))
         (source (k/claude-transcript--file directory))
         (buffer (get-buffer-create
                  (format "*claude-transcript: %s*" (cdr source)))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'org-mode)
        (org-mode))
      (setq k/claude-transcript--source (car source))
      (k/claude-transcript-mode 1)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (k/claude-transcript--render (car source)))
      (goto-char (point-max)))
    (pop-to-buffer buffer)))

(use-package claude-code-ide
  :straight `(claude-code-ide
              :type git :host nil
              :repo "https://github.com/manzaltu/claude-code-ide.el"
              :branch "main"
              ;; The fork's `develop' carries the pull requests not merged
              ;; upstream yet.  Remotes named the GitHub way, not straight's:
              ;; `origin' is the fork, `upstream' the original.
              :remote "upstream"
              :fork (:repo ,(concat (if (eq system-type 'windows-nt)
                                        "https://github.com/"
                                      "git@github.com:")
                                    "kostafey/claude-code-ide.el.git")
                     :branch "develop"
                     :remote "origin"))
  :bind (("C-c C-'" . claude-code-ide-menu)
         :map k/tools-map
         ("c"   . k/claude-code-ide)
         ("M-c" . claude-code-ide)
         ("C"   . k/claude-code-ide-send-region)
         ("t"   . k/claude-transcript))
  :config
  ;; Of the three backends (vterm, eat, ghostel) this one renders the Claude
  ;; Code TUI with the fewest artifacts.  It wants the bundled xterm-ghostty
  ;; terminfo that `ghostel-conf' arranges for ghostel to ship.
  (setq claude-code-ide-terminal-backend 'ghostel)
  ;; The CLI draws its "In <file>" label inside the prompt row and takes the
  ;; columns for it out of the input field -- there is no layout in it that
  ;; would put the label on a line of its own, so the only way to type across
  ;; the full width is not to hand it a file.  A region still reaches Claude
  ;; while it is active, and a file can always be named in the prompt.
  (setq claude-code-ide-share-opened-file nil)
  ;; A side window is not an ordinary one: Emacs refuses to split it or to
  ;; make it the only window, so C-x 1/2/3 answer "Cannot split side window"
  ;; there, and the package dedicates it on top of that -- strongly, which is
  ;; what turns C-<prior> / C-<next> into "Window is strongly dedicated to its
  ;; buffer".  Both go with the side window: the dedication is applied under
  ;; the same condition, and a plain `display-buffer' takes over.
  (setq claude-code-ide-use-side-window nil)
  ;; Registers the session with the account, which is what lists it in the
  ;; Code section of the phone app.  Without it a session started here is a
  ;; local process and nothing off this machine knows it exists.  The flag
  ;; takes an optional name, and the package appends the extra flags ahead
  ;; of `--mcp-config', so the parser meets an option rather than a name
  ;; and leaves both alone.  A conversation resumed through `claude attach'
  ;; misses out: that path replaces the whole command, extra flags and all.
  (setq claude-code-ide-cli-extra-flags "--remote-control")
  ;; Exposes xref, imenu, project and diagnostics back to the agent, and flips
  ;; `claude-code-ide-enable-mcp-server' so the session claude-code-ide starts
  ;; brings that server up with it.
  (claude-code-ide-emacs-tools-setup))

;; The MCP tools server answers `initialize', `tools/list' and `tools/call',
;; and signals `json-rpc-error' for every other method -- a symbol the package
;; never passes to `define-error'.  Carrying no `error-conditions', it slips
;; through the `condition-case' in
;; `claude-code-ide-mcp-http-server--handle-post' and dies in the process
;; filter as "peculiar error: -32601, Method not found".  The noise in
;; *Messages* is the lesser half: the reply is never sent either, so whoever
;; asked waits for a response that will not come.  Defining the symbol hands
;; the handler back its own error path.
(define-error 'json-rpc-error "JSON-RPC error" 'error)

;; What trips it are the capability probes a client sends after `initialize'.
;; Answer them as a server holding neither resources nor prompts should, so
;; the common case does not have to travel the error path at all.
(defun k/claude-code-ide-mcp-dispatch-probes (dispatch method params)
  "Answer the MCP capability probes, leaving the rest to DISPATCH.
METHOD and PARAMS are passed through untouched."
  (pcase method
    ("resources/list" '((resources . [])))
    ("resources/templates/list" '((resourceTemplates . [])))
    ("prompts/list" '((prompts . [])))
    ;; An empty JSON object, which an empty alist would encode as `null'.
    ("ping" (make-hash-table :test 'equal))
    (_ (funcall dispatch method params))))

(with-eval-after-load 'claude-code-ide-mcp-http-server
  (advice-add 'claude-code-ide-mcp-http-server--dispatch
              :around #'k/claude-code-ide-mcp-dispatch-probes))

;; Left arrow on an empty prompt opens the agents view, and the CLI offers no
;; key binding to turn that off.  A misclick there is not harmless: the view
;; moves the conversation into a daemon-run background session, which the
;; terminal here then follows through `claude attach' -- a client that redraws
;; the screen twice a second, idle or not, so the cursor flickers and the
;; buffer lags.  `/exit' and an Emacs restart leave the daemon running, and
;; `k/claude-code-ide' attaches to it again; only `claude stop ID' ends it.
;;
;; Swallow the key where it can do nothing else: with the terminal cursor
;; right after the prompt mark and a no-break space, there is no text to its
;; left to move over.  The mark is "❯", or ">" where the CLI takes the
;; terminal for one without Unicode -- which is how it sees Windows.  An
;; editor selection shared with Claude puts a "[⧉ n lines selected]" pill
;; between the mark and the cursor; the pill is no text of the prompt, so
;; the prompt counts as empty all the same.
(defun k/ghostel-claude-left ()
  "Send <left> to the terminal, unless at the start of a Claude Code prompt."
  (interactive)
  (if (and ghostel--cursor-char-pos
           (string-match-p
            (rx bos (any "❯>") ?\u00a0
                (? "[⧉ " (+ (not (any "]\n"))) "]" (? (any " \u00a0")))
                eos)
            (save-excursion
              (goto-char ghostel--cursor-char-pos)
              (buffer-substring-no-properties (line-beginning-position)
                                              (point)))))
      (message "Left arrow ignored: it opens the agents view here")
    (ghostel--send-event)))

(with-eval-after-load 'ghostel
  (define-key ghostel-semi-char-mode-map (kbd "<left>") #'k/ghostel-claude-left))

;; ----------------------------------------------------------------------
;; Redo for the prompt.
;;
;; The CLI keeps an undo history of its prompt (`C-_', which C-z sends:
;; `k/ghostel-undo-dwim') but has no redo, and no way to hand the prompt
;; text to anyone but $EDITOR.  So Emacs keeps the redo itself.  Before each
;; undo it reads the prompt off the screen and pushes it on a redo stack;
;; redo clears the prompt and types the text back.  Once a redo has typed
;; something, the CLI's own history would take that back a keystroke at a
;; time, so for as long as the chain lasts undo restores the snapshots too.
;; Any other input ends the chain: both stacks go, as after an edit in any
;; buffer.
;;
;; Reading the prompt.  The CLI draws it as the row with the prompt mark and
;; a no-break space (see `k/ghostel-claude-left'), then one row per line
;; indented by two spaces, up to the full-width rule under it; an empty line
;; is a row of the two spaces or of nothing.  The CLI wraps a long line
;; itself, at a word boundary, within the terminal width less four columns,
;; and draws the wrapped part as a row like any other: a wrap tells itself
;; from a newline only by the next row's first word, which would have fitted
;; on the row before had the break been a newline.  A word longer than a row
;; is cut where the row ends.  Spaces at the end of a line are lost.  An
;; empty prompt shows a hint in a face of its own, while typed text has none.
;;
;; Writing it back.  No key clears a multi-line prompt and nothing else: a
;; double Esc opens the rewind menu on an empty prompt, a second C-c exits,
;; and C-l, though the CLI lists it for that, leaves the prompt as it is.
;; Delete and Backspace as many times as there are characters, plus
;; one per row for what the reading may have got wrong, empty it from any
;; cursor position; to spare ones the CLI does nothing.  The text is then
;; typed, not pasted -- a long paste would come back as "[Pasted text #1]"
;; -- and each newline sent as C-j, the CLI's newline key.  An image or a
;; paste the prompt holds comes back as the text of its placeholder.
(defvar-local k/claude-prompt-undo-stack nil
  "Prompt texts that undo restores, while a redo chain lasts.")

(defvar-local k/claude-prompt-redo-stack nil
  "Prompt texts that redo restores, most recent first.")

(defvar k/claude-prompt--replaying nil
  "Non-nil while undo or redo itself sends keys to the terminal.")

(defun k/claude-prompt--forget (&rest _)
  "End the undo/redo chain: input other than undo and redo came in.
Runs before every input ghostel sends, as advice on
`ghostel--on-user-input'."
  (unless k/claude-prompt--replaying
    (setq k/claude-prompt-undo-stack nil
          k/claude-prompt-redo-stack nil)))

(advice-add 'ghostel--on-user-input :before #'k/claude-prompt--forget)

(defun k/claude-prompt--join (rows width)
  "Join ROWS of the prompt into its text, telling wraps from newlines.
WIDTH is the number of columns the CLI wraps the text within."
  (let ((text (car rows)))
    (dolist (row (cdr rows) text)
      (let* ((prev (car (last (split-string text "\n"))))
             (word (car (split-string row " ")))
             (last-word (car (last (split-string prev " ")))))
        (setq text
              (concat text
                      (cond ((or (string-empty-p prev) (string-empty-p row)
                                 (<= (+ (length prev) 1 (length word)) width))
                             "\n")
                            ;; A word too long for a row, cut where it ended.
                            ((> (+ (length last-word) (length word)) width) "")
                            (t " "))
                      row))))))

(defun k/claude-prompt-text ()
  "Return the text of the Claude Code prompt as the screen shows it.
Nil when the terminal cursor is not in the prompt, as in a permission
dialog or a menu."
  (ghostel--redraw-now (current-buffer) t)
  (when ghostel--cursor-char-pos
    (save-excursion
      (goto-char ghostel--cursor-char-pos)
      (let ((cursor (point))
            (bound (save-excursion (forward-line -200) (point))))
        (when (re-search-backward
               (rx bol (any "❯>") ?\u00a0
                   (? "[⧉ " (+ (not (any "]\n"))) "]" (? (any " \u00a0"))))
               bound t)
          (let* ((start (match-end 0))
                 (rows (list (buffer-substring-no-properties
                              start (line-end-position)))))
            (forward-line 1)
            (while (and (not (eobp))
                        (looking-at
                         (rx bol (or "  " eol) (group (* nonl)) eol))
                        ;; The rule under the prompt: blank, full width.
                        (not (and (> (- (line-end-position) (point)) 2)
                                  (string-blank-p (match-string 0)))))
              (push (match-string-no-properties 1) rows)
              (forward-line 1))
            (setq rows (nreverse (mapcar #'string-trim-right rows)))
            (cond
             ;; The mark found belongs to something above the cursor.
             ((>= cursor (point)) nil)
             ;; The hint of an empty prompt.
             ((and (null (cdr rows)) (= cursor start)
                   (get-text-property start 'face))
              "")
             (t (k/claude-prompt--join rows (- ghostel--term-cols 4))))))))))

(defun k/claude-prompt--replace (old new)
  "Replace the prompt, which holds OLD, with NEW."
  (let ((k/claude-prompt--replaying t)
        (count (+ (length old) (length (split-string old "\n")))))
    (dotimes (_ count) (ghostel-send-key "delete"))
    (dotimes (_ count) (ghostel-send-key "backspace"))
    (let ((first t))
      (dolist (line (split-string new "\n"))
        (unless first (ghostel-send-key "j" "ctrl"))
        (setq first nil)
        (unless (string-empty-p line) (ghostel-send-string line))))))

(defun k/claude-prompt-undo ()
  "Undo the last edit of the Claude Code prompt, keeping it for redo.
Outside Claude Code buffers, run `k/ghostel-undo-dwim'."
  (interactive)
  (let ((text (and (bound-and-true-p claude-code-ide--session)
                   (k/claude-prompt-text))))
    (cond
     ((not text) (k/ghostel-undo-dwim))
     (k/claude-prompt-undo-stack
      (let ((old (pop k/claude-prompt-undo-stack)))
        (push text k/claude-prompt-redo-stack)
        (k/claude-prompt--replace text old)))
     (t
      (push text k/claude-prompt-redo-stack)
      (let ((k/claude-prompt--replaying t))
        (k/ghostel-undo-dwim))))))

(defun k/claude-prompt-redo ()
  "Redo the last undo of the Claude Code prompt.
Outside Claude Code buffers, run `k/ghostel-redo-dwim'."
  (interactive)
  (let ((text (and (bound-and-true-p claude-code-ide--session)
                   (k/claude-prompt-text))))
    (cond
     ((not (bound-and-true-p claude-code-ide--session))
      (k/ghostel-redo-dwim))
     ((not text) (user-error "The cursor is not in the prompt"))
     ((not k/claude-prompt-redo-stack) (user-error "No further redo"))
     (t
      (let ((new (pop k/claude-prompt-redo-stack)))
        (push text k/claude-prompt-undo-stack)
        (k/claude-prompt--replace text new))))))

;; ----------------------------------------------------------------------
;; Clearing the prompt.
;;
;; The screen cannot tell what to clear: a prompt taller than the CLI shows
;; is scrolled, its hidden part a "↑ N more" in the rule above it.  The one
;; way the CLI hands the whole prompt over is $EDITOR: on ^G it writes the
;; prompt to a claude-prompt-UUID.md file, runs the editor on it, and once
;; the editor exits reads the file back as an edit its own undo takes back
;; in one step, the way it does a typed one.  So sessions started here get
;; this Emacs, through emacsclient, as $EDITOR and $VISUAL, and clearing
;; sends ^G with the server set to empty the file the next emacsclient
;; brings and to send it back unvisited.  Any other ^G (`C-q C-g') opens the
;; prompt in a buffer here, and C-x # hands it back.
(defvar k/claude-prompt--clear-time nil
  "When `k/claude-prompt-clear' last sent ^G; nil once the file came.")

(defun k/claude-prompt--editor ()
  "Return a $EDITOR command line that visits files in this Emacs.
Nil when the server is not running or emacsclient is not found."
  (require 'server)
  (let ((client (or (locate-file "emacsclient" (list invocation-directory)
                                 exec-suffixes #'file-executable-p)
                    (executable-find "emacsclient"))))
    (when (and client (bound-and-true-p server-process))
      ;; The CLI runs it through a shell; quoted, a path may hold spaces.
      (mapconcat
       (lambda (arg) (concat "\"" arg "\""))
       (list client
             (if server-use-tcp
                 (concat "--server-file="
                         (expand-file-name server-name server-auth-dir))
               (concat "--socket-name="
                       (expand-file-name server-name server-socket-dir))))
       " "))))

(defun k/claude-code-ide--with-editor (orig &rest args)
  "Run ORIG with ARGS, the CLI session spawn, with this Emacs as $EDITOR.
Marks the process, so that `k/claude-prompt-clear' knows its ^G comes
here.  Around `claude-code-ide--create-terminal-session'."
  (let* ((editor (k/claude-prompt--editor))
         (process-environment
          (if editor
              (append (list (concat "EDITOR=" editor)
                            (concat "VISUAL=" editor))
                      process-environment)
            process-environment))
         (result (apply orig args)))
    (when (and editor (processp (cdr-safe result)))
      (process-put (cdr result) 'k/claude-editor t))
    result))

(advice-add 'claude-code-ide--create-terminal-session
            :around #'k/claude-code-ide--with-editor)

(defun k/claude-prompt--take-file (orig files proc &optional nowait)
  "Empty the prompt file the CLI sends for `k/claude-prompt-clear'.
Around `server-visit-files', ORIG, with FILES, PROC and NOWAIT: the
file is not visited, and a client with no other file is let go at once.
The server would let it go itself, but not on Windows: there each
client asks for a frame, which keeps an empty one waiting."
  (let ((prompt
         (and k/claude-prompt--clear-time
              (< (- (float-time) k/claude-prompt--clear-time) 2)
              (seq-find (lambda (file)
                          (string-match-p
                           (rx "claude-prompt-" (+ (any "0-9a-f-")) ".md" eos)
                           (car file)))
                        files))))
    (if (not prompt)
        (funcall orig files proc nowait)
      (setq k/claude-prompt--clear-time nil)
      (write-region "" nil (car prompt) nil 'silent)
      (if-let* ((rest (remove prompt files)))
          (funcall orig rest proc nowait)
        ;; After `server-execute' is done with the client.
        (run-at-time 0 nil #'server-delete-client proc)
        nil))))

(advice-add 'server-visit-files :around #'k/claude-prompt--take-file)

(defun k/claude-prompt-clear ()
  "Clear the Claude Code prompt; undo brings it back.
Outside Claude Code buffers, send the key to the terminal."
  (interactive)
  (let ((process (get-buffer-process (current-buffer))))
    (cond
     ((not (bound-and-true-p claude-code-ide--session))
      (ghostel--send-event))
     ((not (and process (process-get process 'k/claude-editor)))
      (user-error "This session has no Emacs as $EDITOR; restart it"))
     (t
      (setq k/claude-prompt--clear-time (float-time))
      (ghostel-send-key "g" "ctrl")))))

(with-eval-after-load 'ghostel
  (define-key ghostel-semi-char-mode-map (kbd "C-l") #'k/claude-prompt-clear))

(with-eval-after-load 'ghostel-conf
  ;; In the map that wins over cua-mode, as the base C-z and C-S-z are.
  (define-key k/ghostel-cua-override-map (kbd "C-z") #'k/claude-prompt-undo)
  (define-key k/ghostel-cua-override-map (kbd "C-S-z") #'k/claude-prompt-redo))

(provide 'claude-conf)
