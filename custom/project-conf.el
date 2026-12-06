;;; project-conf.el -- Built-in project.el custom configuration. -*- lexical-binding: t -*-

(require 'project)
(require 'rx)

(defconst k/project-file-line-regexp
  (rx bos
      (? (any "(["))
      (group (+ (not (any ":()[]" blank "\n")))  ; a bare name, or a path
             "." (+ alnum))                      ; ... ending in an extension
      ":"
      (group (+ digit)))                         ; the line number
  "Match \"FILE.EXT:LINE\" at the start of a string.
Group 1 is the file name -- a bare name or a path -- and group 2 is the
line number.  A leading paren or bracket is tolerated, and so is any
trailing text, so that grep hits and compiler errors match as well:

  filename.scala:123
  (filename.scala:123)
  src/main/filename.scala:123:45: error: ...
  /home/user/project/src/main/filename.scala:123

An extension is required, so that a plain \"word:123\" does not match.")

(defun k/project-find-file (&optional ff-variant)
  "Jump to a project's file using completion.
With FF-VARIANT set to a defun, use that instead of `find-file'.
A typical example of such a defun would be `find-file-other-window' or
`find-file-other-frame'.

Use clipboard text as an input string.  When it begins with a file name
followed by a colon and a line number -- see `k/project-file-line-regexp'
for the shapes accepted -- seed the completion with that name and jump to
that line, e.g.:
filename.scala:123
(filename.scala:123)"
  (interactive "P")
  (let* ((clipboard-contents (when kill-ring (current-kill 0)))
         (file-with-line-number-matchp
          (and clipboard-contents
               (string-match k/project-file-line-regexp clipboard-contents))))
    (if file-with-line-number-matchp
        ;; NB: read the groups first, before anything clobbers the match data.
        (let* ((file-name-s (match-string 1 clipboard-contents))
               (line-number-s (match-string 2 clipboard-contents))
               (project (project-current t))
               (root (project-root project))
               ;; The completion candidates are project-relative, so an
               ;; absolute name -- as pasted from a compiler error -- has to be
               ;; brought back to that form to match any of them.  A name from
               ;; some other tree is no use either; fall back to its base name,
               ;; which the `substring' completion style still finds.
               (seed (let ((abs-root (expand-file-name root))
                           (abs-name (expand-file-name file-name-s)))
                       (cond ((not (file-name-absolute-p file-name-s))
                              file-name-s)
                             ((string-prefix-p abs-root abs-name)
                              (file-relative-name abs-name abs-root))
                             (t (file-name-nondirectory file-name-s)))))
               (project-files-relative-names t)
               (all-files (project-files project))
               ;; `project-files-relative-names' makes `project-files' hand
               ;; back names relative to the project, but the reader below
               ;; turns them back into absolute ones against
               ;; `default-directory' -- not against the project.  Without
               ;; this binding the result points next to the current buffer,
               ;; so `find-file' opens an empty buffer on a path that does not
               ;; exist.  `project-find-file-in' binds it for the same reason.
               (default-directory root)
               (completion-ignore-case read-file-name-completion-ignore-case)
               (setup-hook (lambda () (insert seed)))
               (file
                (minibuffer-with-setup-hook setup-hook
                  (project--read-file-name
                   project                                       ; project
                   (format "Find file [%s]:"
                           (propertize line-number-s
                                       'face
                                       'font-lock-keyword-face)) ; prompt
                   all-files                                     ; all-files
                   nil                                           ; predicate
                   'file-name-history                            ; hist
                   root                                          ; mb-default
                   )))
               (ff (or ff-variant #'find-file)))
          (when file
            (funcall ff (expand-file-name file root))
            ;; Only jump when the file picked is the one the clipboard named.
            (when (equal (file-name-nondirectory file)
                         (file-name-nondirectory file-name-s))
              (goto-char (point-min))
              (forward-line (1- (string-to-number line-number-s)))
              (recenter-top-bottom))))
      (project-find-file))))

(global-set-key (kbd "C-M-n") 'k/project-find-file)

;; List of additional markers to signal project roots.
(setq project-vc-extra-root-markers '(".project"))

;; "find" on Windows is the system FIND, which searches text in files;
;; `rgrep', `find-dired', `A' and `Q' in Dired and the fallback below
;; need GNU find.  Git for Windows ships one next to the GNU grep that
;; `grep-program' already finds.  Those commands put `find-program' into
;; a shell command unquoted, so the space in "Program Files" would split
;; it: the short 8.3 name has none.  `w32-short-file-name' is nil where
;; 8.3 names are turned off, and then nothing changes.
(when (eq system-type 'windows-nt)
  (let ((gnu-find "C:/Program Files/Git/usr/bin/find.exe"))
    (when-let* (((file-executable-p gnu-find))
                (short (w32-short-file-name gnu-find))
                ((not (string-search " " short))))
      (setq find-program short))))

(defvar k/project-rg-program (executable-find "rg")
  "The ripgrep executable `k/project-files-in-directory-rg' lists with.
Nil to list with `find-program', as `project.el' does by default.")

(defun k/project-files-in-directory-rg (fn dir ignores &optional files)
  "List the files below DIR with ripgrep, honoring IGNORES.
An `:around' advice for `project--files-in-directory', FN.  That
function serves the projects with no VC backend, such as a directory
marked by `project-vc-extra-root-markers' that holds several git
repositories, and it runs `find-program'.  On Windows \"find\" is the
system FIND, which fails with \"Parameter format not correct\".

`rg --files' needs no GNU find, and it skips what the `.gitignore' of
each repository below DIR ignores, such as build output, and hidden
files.  A FILES name pattern, a remote DIR or no ripgrep at all is left
to FN."
  (if (or files (not k/project-rg-program) (file-remote-p dir))
      (funcall fn dir ignores files)
    (let* ((dir (file-name-as-directory (expand-file-name dir)))
           (default-directory dir)
           (coding-system-for-read 'utf-8)
           (args (append
                  '("--files" "--null" "--color=never" "--path-separator=/")
                  (mapcan (lambda (ignore)
                            (list "--glob"
                                  (concat "!" (string-remove-prefix
                                               "./" (directory-file-name
                                                     ignore)))))
                          ignores)))
           (names
            (with-temp-buffer
              ;; Status 2 reports an error on some entries, an unreadable
              ;; directory say, after listing the others.
              (let ((status (apply #'process-file k/project-rg-program
                                   nil '(t nil) nil args)))
                (when (and (not (memq status '(0 1)))
                           (zerop (buffer-size)))
                  (error "File listing failed: %s exited with %s"
                         k/project-rg-program status)))
              (sort (split-string (buffer-string) "\0" t) #'string<))))
      (if project-files-relative-names
          names
        (mapcar (lambda (name) (concat dir name)) names)))))

(advice-add 'project--files-in-directory :around
            #'k/project-files-in-directory-rg)

(defun k/outer-git-repository (root)
  "Return the git repository up to two levels above ROOT, or ROOT itself.
ROOT is the absolute directory name of a git repository.  Of its parent
and its grandparent, the higher one with a `.git' of its own wins, so
ROOT is among the repositories `k/git-repositories-under' finds below
it.  Nothing higher is looked at."
  (let* ((parent (file-name-directory (directory-file-name root)))
         (grandparent (file-name-directory (directory-file-name parent))))
    (cond ((and (not (equal grandparent parent))
                (file-exists-p (concat grandparent ".git")))
           grandparent)
          ((and (not (equal parent root))
                (file-exists-p (concat parent ".git")))
           parent)
          (t root))))

(defun k/marked-project-root (directory)
  "Return the nearest directory at or above DIRECTORY with a root marker.
The markers are the file names of `project-vc-extra-root-markers', such
as `.project', taken literally -- no wildcards.  Nil when there is none,
or for a remote DIRECTORY."
  (let ((markers (bound-and-true-p project-vc-extra-root-markers)))
    (when (and markers (not (file-remote-p directory)))
      (when-let* ((root (locate-dominating-file
                         directory
                         (lambda (dir)
                           (seq-some (lambda (marker)
                                       (file-exists-p
                                        (expand-file-name marker dir)))
                                     markers)))))
        (file-name-as-directory (expand-file-name root))))))

(defun k/project-root (&optional directory)
  "Return the root of the project DIRECTORY belongs to, a directory name.
DIRECTORY defaults to the directory of the buffer's file (for an
indirect buffer, its base buffer's file), or `default-directory' for a
buffer visiting no file.

The project starts from the git repository holding DIRECTORY, found by
its `.git' without running git.  A repository up to two levels above
it, see `k/outer-git-repository', is the root instead.  A directory
higher still, marked as a project root by
`project-vc-extra-root-markers' (a `.project' file, say), see
`k/marked-project-root', is the root then: it need not be a repository
itself.  Outside a repository the marked directory above DIRECTORY is
the root.  Without either DIRECTORY itself stands for the root."
  (let* ((directory
          (file-name-as-directory
           (expand-file-name
            (or directory
                (when-let* ((file (buffer-file-name (buffer-base-buffer))))
                  (file-name-directory file))
                default-directory))))
         (top (locate-dominating-file directory ".git"))
         (repository (and top
                          (k/outer-git-repository
                           (file-name-as-directory (expand-file-name top))))))
    ;; The search starts at REPOSITORY, so a marked directory is never
    ;; below it.
    (or (k/marked-project-root (or repository directory))
        repository
        directory)))

(provide 'project-conf)
