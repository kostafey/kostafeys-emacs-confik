;;; tools-menu-conf.el --- C-M-a as a menu  -*- lexical-binding: t -*-

;; The keys of C-M-a live in `k/tools-map' (basic-keys.el), each bound by
;; the module that provides its command.  Here C-M-a runs `k/tools-menu'
;; instead: a transient that reads the map every time it opens and shows its
;; keys under headings, the way magit shows its own.  Should this module fail
;; to load, C-M-a stays the plain prefix of basic-keys.el.
;;
;; A ghostel buffer leaves C-M-a to the global map (ghostel-conf.el), so the
;; menu opens there too.  The agents and the gptel context work from it as
;; from any buffer.  The commands that write into the buffer are greyed out
;; there: ghostel forwards text inserted into its buffer to the program, as
;; if typed.

(require 'transient)

(defconst k/tools-menu-rows
  '((["Claude Code"
      ("c"   "Claude Code")
      ("M-c" "New instance")
      ("C"   "Send region")
      ("t"   "Transcript")]
     ["Codex"
      ("j" "Codex")
      ("J" "Send region")]
     ["Pi"
      ("p" "Pi")
      ("P" "Send region")])
    (["gptel"
      ("m" "Menu")
      ("s" "Send"         :inapt-if-derived ghostel-mode)
      ("x" "Ask, insert"  :inapt-if-derived ghostel-mode)
      ("w" "Rewrite"      :inapt-if-derived ghostel-mode)
      ("i" "Suggest"      :inapt-if-derived ghostel-mode)]
     ["gptel context"
      ("b" "Add this file" :inapt-if-nil buffer-file-name)
      ("l" "Show")
      ("r" "Remove all")])
    (["Text" :inapt-if-derived ghostel-mode
      ("d" "Downcase region")
      ("u" "Upcase region")
      ("a" "Align regexp")
      (":" "Align by colon")
      ("'" "Align by quote")]
     ["Lines" :inapt-if-derived ghostel-mode
      ("k" "Keep lines")
      ("f" "Flush lines")
      ("n" "Number lines")]
     ["Emacs"
      ("e" "init.el")]))
  "The rows of `k/tools-menu', each a list of columns.
A column is a transient group whose suffixes give a key and its
description, then any properties, but no command: the command is the one
the key runs in `k/tools-map'.  A key with no command there is left out,
a column left with no keys too.")

(defun k/tools-menu--command (key)
  "The command KEY runs in `k/tools-map', with its package loaded; or nil.
Transient loads an autoloaded command as the menu opens.  Done here
instead, a package that fails to load costs the menu its own keys rather
than the whole menu."
  (let ((command (keymap-lookup k/tools-map key)))
    (when (and (symbolp command) (commandp command))
      (condition-case err
          (progn
            (when (autoloadp (symbol-function command))
              (autoload-do-load (symbol-function command) command))
            command)
        (error
         (message "C-M-a %s: %s" key (error-message-string err))
         nil)))))

(defun k/tools-menu--column (column)
  "COLUMN of `k/tools-menu-rows' with the commands of its keys.
Keys with no command in `k/tools-map' are left out."
  (vconcat
   (seq-keep (lambda (element)
               (pcase element
                 (`(,(and (pred stringp) key) ,description . ,properties)
                  (when-let* ((command (k/tools-menu--command key)))
                    `(,key ,description ,command ,@properties)))
                 (_ element)))
             column)))

(defun k/tools-menu--row (n)
  "The column groups of row N of `k/tools-menu-rows'."
  (transient-parse-suffixes
   'k/tools-menu
   (mapcar #'k/tools-menu--column (nth n k/tools-menu-rows))))

(defun k/tools-menu--keys ()
  "The keys bound in `k/tools-map', as `kbd' strings.
`define-key' files a meta key under ESC: those come back as M- keys."
  (let (keys)
    (map-keymap
     (lambda (event binding)
       (if (and (eq event ?\e) (keymapp binding))
           (map-keymap
            (lambda (event _)
              (push (key-description (vector event) [?\e]) keys))
            binding)
         (push (key-description (vector event)) keys)))
     k/tools-map)
    (nreverse keys)))

(defun k/tools-menu--other (_)
  "Suffixes for the keys of `k/tools-map' that no row lists.
Each is described by its command's name.  Without them such a key would
be out of reach: C-M-a no longer reads the map itself."
  (let ((listed (seq-mapcat
                 (lambda (column)
                   (seq-keep (lambda (element)
                               (and (consp element) (car element)))
                             column))
                 (apply #'append k/tools-menu-rows))))
    (transient-parse-suffixes
     'k/tools-menu
     (seq-keep (lambda (key)
                 (unless (member key listed)
                   (when-let* ((command (k/tools-menu--command key)))
                     (list key (symbol-name command) command))))
               (k/tools-menu--keys)))))

(transient-define-prefix k/tools-menu ()
  "Run a command of `k/tools-map', picked from a menu of its keys.
A prefix argument given before is passed on to the command picked, as
it was when C-M-a was a plain prefix key."
  ;; One group for each row of `k/tools-menu-rows'.
  [:class transient-columns :setup-children (lambda (_) (k/tools-menu--row 0))]
  [:class transient-columns :setup-children (lambda (_) (k/tools-menu--row 1))]
  [:class transient-columns :setup-children (lambda (_) (k/tools-menu--row 2))]
  ["Other" :class transient-column :setup-children k/tools-menu--other]
  [("q" "Quit" transient-quit-one)]
  (interactive)
  (transient-setup 'k/tools-menu)
  (setq prefix-arg current-prefix-arg))

(global-set-key (kbd "C-M-a") #'k/tools-menu)

(provide 'tools-menu-conf)
;;; tools-menu-conf.el ends here
