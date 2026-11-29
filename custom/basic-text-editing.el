;;; basic-text-editing.el --- set of misc text editing functions.  -*- lexical-binding: t -*-

;; No third-party dependencies.

(defun count-words-region (beginning end arg)
  "Counting words (chars) in the selected area.
arg - is a searching word (char)"
  (interactive "r\nMSearching word or char: ")

  (message "Counting ... ")
  (save-excursion
    (goto-char beginning)
    (let ((count 0)
          (search-word arg))

      (while (and (< (point) end)
                  (search-forward search-word end t))
        (setq count (1+ count)))

      (message
       "There is %d words in the selected area." count))))

(defun k-count-lines-region (beg end)
  "Counting lines in the selected area."
  (interactive "r")
  (message "Counting ... ")
  (save-excursion
    (goto-char beg)
    (end-of-line)
    (let ((count 1))
      (while (and (< (point) end))
        (forward-line)
        (end-of-line)
        (setq count (1+ count)))
      (message
       "There is %d lines in the selected area." count))))

;;=============================================================================
;; show ascii table
;; optained from http://www.chrislott.org/geek/emacs/dotemacs.html
(defun ascii-table ()
  "Print the ascii table. Based on a defun by Alex Schroeder <asc@bsiag.com>"
  (interactive)
  (switch-to-buffer "*ASCII*")
  (erase-buffer)
  (insert (format "ASCII characters up to number %d.\n" 254))
  (let ((i 0))
    (while (< i 254)
      (setq i (+ i 1))
      (insert (format "%4d %c\n" i i))))
  (beginning-of-buffer))

;;=============================================================================
;;;  insert current date into the buffer at point
(defun insert-date()
  "Insert a time-stamp according to locale's date and time format."
  (interactive)
  (insert (format-time-string "%c" (current-time))))

(defun insert-time()
  "Insert a time-stamp according to locale's date and time format."
  (interactive)
  (insert (format-time-string "%H:%M" (current-time))))

(defun date (arg)
  (interactive "P")
  (insert (if arg
              (format-time-string "%d.%m.%Y")
            (format-time-string "%Y-%m-%d"))))

(defun insert-mode (name)
  "Insert a `-*- mode: NAME -*-' file variable line and switch to that mode.
The line goes to the top of the buffer and is commented out according
to the new mode's syntax.  NAME is the mode name without the `-mode'
suffix, e.g. \"sql\" for `sql-mode'."
  (interactive "sEnter mode-name: ")
  (let ((mode (format "%s-mode" name)))
    (if (fboundp (intern mode))
        (save-excursion
          (goto-char (point-min))
          (insert (format "-*- mode: %s -*-\n" name))
          (line-move -1)
          (funcall (intern mode))
          (comment-or-uncomment-this))
      (message (format "Can't find %s" mode)))))

;; SQL cleanup
;; "\|\(\\n\)\|\+
(defun insert-crear-sql-regexp()
  (interactive)
  (insert "\"\\|\\(\\\\n\\)\\|\\+"))

(defun k/re-cleanup (beg end)
  "Clean (unquote) multiline RegExp."
  (interactive "r")
  (let* ((regexp (buffer-substring beg end))
         (cleaned (replace-regexp-in-string "^[ \t]*\"" "" regexp))
         (cleaned (replace-regexp-in-string "\"[ \t]*\\+?[ \t]*$" "" cleaned))
         (cleaned (replace-regexp-in-string "[\n]" "" cleaned))
         (cleaned (replace-regexp-in-string "\\\\\\\\" "\\\\" cleaned))
         (result (kill-new cleaned)))
    (message "%s" cleaned)
    result))

;;-------------------------------------------------------------------
;; Join lines
;;
(defun circle-processing (arg function)
  "Circle call FUNCTION ARG times, default - once."
  (interactive)
  (progn
    (if arg
        (setq times arg)
      (setq times 1))
    (let (counter)
      (dotimes (counter times)
        (apply function nil)))))

(defun join-next-line-space ()
  "Joins next line with current with a space between them"
  (interactive)
    (progn
      (end-of-line)
      (next-line)
      (join-line)))

(defun join-next-line ()
  "Joins next line with current without space between them"
  (interactive)
  (progn
      (join-next-line-space)
      (delete-char 1)))

(defun join-next-line-space-n (&optional arg)
  "Joins number of next lines with current with a space between them"
  (interactive "P")
  (let ((number-of-lines
         (or arg
             (if (use-region-p)
                 (prog1
                     (1- (count-lines (region-beginning)
                                      (region-end)))
                   (when (< (region-beginning) (point))
                     (cua-exchange-point-and-mark nil)))
               1))))
    (circle-processing number-of-lines 'join-next-line-space)))

(defun join-next-line-n (&optional arg)
  "Joins number of  next lines with current without space between them"
  (interactive "P")
  (circle-processing arg 'join-next-line))

;;-------------------------------------------------------------------
;; Duplicate current line
;;
(defun duplicate-line (arg)
  "Duplicate current line, leaving point in lower line."
  (interactive "*p")
  ;; save the point for undo
  (setq buffer-undo-list (cons (point) buffer-undo-list))
  ;; local variables for start and end of line
  (let ((bol (save-excursion (beginning-of-line) (point)))
        eol)
    (save-excursion
      ;; don't use forward-line for this, because you would have
      ;; to check whether you are at the end of the buffer
      (end-of-line)
      (setq eol (point))
      ;; store the line and disable the recording of undo information
      (let ((line (buffer-substring bol eol))
            (buffer-undo-list t)
            (count arg))
        ;; insert the line arg times
        (while (> count 0)
          (newline) ;; because there is no newline in 'line'
          (insert line)
          (setq count (1- count))))
      ;; create the undo information
      (setq buffer-undo-list (cons (cons eol (point)) buffer-undo-list))))
  ;; put the point in the lowest line and return
  (next-line arg))

;;-------------------------------------------------------------------
;; Comments
;;
(defun comment-or-uncomment-this (&optional lines)
  (interactive "P")
  (if mark-active
      (if (< (mark) (point))
          (comment-or-uncomment-region (mark) (point))
        (comment-or-uncomment-region (point) (mark)))
    (comment-or-uncomment-region
     (line-beginning-position)
     (line-end-position lines))))

;;=============================================================================
(defun insert-column-counter (n)
  "Insert a sequence of numbers vertically.
For example, if your text is:

a b
c d
e f

and your cursor is after “a”, then calling this function with argument
3 will change it to become:

a1 b
c2 d
e3 f

If there are not enough existing lines after the cursor
when this function is called, it aborts at the last line.

This command is conveniently used together with `kill-rectangle' and `string-rectangle'."
  (interactive "nEnter the max integer: ")
  (let ((i 1) colpos )
    (setq colpos (- (point) (line-beginning-position)))
    (while (<= i n)
      (insert (number-to-string i))
      (forward-line) (beginning-of-line) (forward-char colpos)
      (setq i (1+ i)))))

;;=============================================================================
;;; Stefan Monnier <foo at acm.org>. It is the opposite of fill-paragraph
;;; Takes a multi-line paragraph and makes it into a single line of text.
(defun unfill-paragraph ()
  (interactive)
  (let ((fill-column (point-max)))
    (fill-paragraph nil)))

;=============================================================================
(fset 'align-by-column-macro
   [?\M-x ?a ?l ?i ?g ?n ?- ?r ?e ?g ?e ?x ?p return ?\\ ?: return])

(defun align-by-column (beginning end)
  "Align declarations leveled by colon `:'
Formating from:
    xtype : 'radio',
    boxLabel : 'some label',
    name : 'some name'
to:
    xtype    : 'radio',
    boxLabel : 'some label',
    name     : 'some name'
"
  (interactive "r")
  ;;(align-regexp beginning end "\:")
  (execute-kbd-macro (symbol-function 'align-by-column-macro)))

(fset 'align-by-quote-macro
   [?\M-x ?a ?l ?i ?g ?n ?- ?r ?e ?g ?e ?x ?p return ?\' return])

(defun align-by-quote (beginning end)
  "Align declarations leveled by quote `''"
  (interactive "r")
  (execute-kbd-macro (symbol-function 'align-by-quote-macro)))


;;=============================================================================
;; Recode english to russian input
(defvar u:*en/ru-table*
     '((?q  . ?й) (?w  . ?ц) (?e  . ?у)
       (?r  . ?к) (?t  . ?е) (?y  . ?н) (?u  . ?г)
       (?i  . ?ш) (?o  . ?щ) (?p  . ?з) (?\[ . ?х)
       (?\] . ?ъ) (?a  . ?ф) (?s  . ?ы) (?d  . ?в)
       (?f  . ?а) (?g  . ?п) (?h  . ?р) (?j  . ?о)
       (?k  . ?л) (?l  . ?д) (?\; . ?ж) (?\' . ?э)
       (?z  . ?я) (?x  . ?ч) (?c  . ?с) (?v  . ?м)
       (?b  . ?и) (?n  . ?т) (?m  . ?ь) (?,  . ?б)
       (?.  . ?ю) (?/  . ?.) (?!  . ?!) (?@  . ?\")
       (?#  . ?№) (?$  . ?\;) (?%  . ?%) (?^  . ?:)
       (?&  . ??) (?*  . ?*) (?Q  . ?Й) (?W  . ?Ц)
       (?E  . ?У) (?R  . ?К) (?T  . ?Е) (?Y  . ?Н)
       (?U  . ?Г) (?I  . ?Ш) (?O  . ?Щ) (?P  . ?З)
       (?{  . ?Х) (?}  . ?Ъ) (?A  . ?Ф)
       (?S  . ?Ы) (?D  . ?В) (?F  . ?А) (?G  . ?П)
       (?H  . ?Р) (?J  . ?О) (?K  . ?Л) (?L  . ?Д)
       (?:  . ?Ж) (?\" . ?Э) (?Z  . ?Я) (?X  . ?Ч)
       (?C  . ?С) (?V  . ?М) (?B  . ?И) (?N  . ?Т)
       (?M  . ?Ь) (?<  . ?Б) (?>  . ?Ю) (?\? . ?,)))

(defun u:en/ru-recode-region (beg end &optional arg)
  "Recode the given region, that contains Russain text typed in English, into Russian.
With ARG recode from Russian o English."

  (interactive "*r\nP")
  (save-excursion
    (goto-char beg)
    (while (< (point) end)
      (let* ((en-char (char-after (point)))
             (ru-char (if arg
                          (car (rassoc en-char u:*en/ru-table*))
                        (cdr (assoc en-char u:*en/ru-table*)))))
        (delete-char 1)
        (insert (if ru-char ru-char en-char))))))

;; Copy rectangle to clipboard for use outside from emacs.
;; by Xah Lee at
;; `http://xahlee.blogspot.com/2012/06/emacs-commpand-to-copy-rectangle-to.html'
(defun copy-rectangle-to-clipboard (p1 p2)
  "Copy region as column (rectangle) to operating system's clipboard.
This command will also put the text in register 0. (see: `copy-to-register')"
  (interactive "r")
  (let ((x-select-enable-clipboard t))
    (copy-rectangle-to-register ?0 p1 p2)
    (kill-new
     (with-temp-buffer
       (insert-register ?0)
       (buffer-string)))))

;; by Xah Lee at
;; `http://code.google.com/p/ergoemacs/source/browse/ergoemacs/ergoemacs-keybindings/functions.el'
(defun toggle-letter-case ()
  "Toggle the letter case of current word or text selection.
Toggles between: “all lower”, “Init Caps”, “ALL CAPS”."
  (interactive)
  (let (p1 p2 (deactivate-mark nil) (case-fold-search nil))
    (if (region-active-p)
        (setq p1 (region-beginning) p2 (region-end))
      (let ((bds (bounds-of-thing-at-point 'word)))
        (setq p1 (car bds) p2 (cdr bds))))
    (when (not (eq last-command this-command))
      (save-excursion
        (goto-char p1)
        (cond
         ((looking-at "[[:lower:]][[:lower:]]") (put this-command 'state "all lower"))
         ((looking-at "[[:upper:]][[:upper:]]") (put this-command 'state "all caps"))
         ((looking-at "[[:upper:]][[:lower:]]") (put this-command 'state "init caps"))
         ((looking-at "[[:lower:]]") (put this-command 'state "all lower"))
         ((looking-at "[[:upper:]]") (put this-command 'state "all caps") )
         (t (put this-command 'state "all lower")))))
    (cond
     ((string= "all lower" (get this-command 'state))
      (upcase-initials-region p1 p2) (put this-command 'state "init caps"))
     ((string= "init caps" (get this-command 'state))
      (upcase-region p1 p2) (put this-command 'state "all caps"))
     ((string= "all caps" (get this-command 'state))
      (downcase-region p1 p2) (put this-command 'state "all lower")))))

(defun toggle-camelcase-underscores ()
  "Toggle between camelcase and underscore notation for the symbol at point."
  (interactive)
  (save-excursion
    (let* ((bounds (bounds-of-thing-at-point 'symbol))
           (start (car bounds))
           (end (cdr bounds))
           (currently-using-underscores-p (progn (goto-char start)
                                                 (re-search-forward "_" end t))))
      (if currently-using-underscores-p
          (progn
            (downcase-region start end)
            (replace-string "_" " " nil start end)
            (upcase-initials-region start end)
            (replace-string " " "" nil start end)
            (downcase-region start (1+ start)))
        (replace-regexp "\\([A-Z]\\)" "_\\1" nil (1+ start) end)
        (downcase-region start (cdr (bounds-of-thing-at-point 'symbol)))))))

(defun toggle-date-or-camelcase-underscores (beg end)
  "Toggle date format 01.11.2020 <-> 2022-11-01"
  (interactive "r")
  (when (use-region-p)
    (let* (;; DD.MM.YYYY
           (src-fmt1 "[[:digit:]]\\{2\\}\\.[[:digit:]]\\{2\\}.[[:digit:]]\\{4\\}")
           ;; YYYY-MM-DD
           (src-fmt2 "[[:digit:]]\\{4\\}\\-[[:digit:]]\\{2\\}-[[:digit:]]\\{2\\}")
           (text (buffer-substring beg end)))
       (cond
        ((string-match src-fmt1 text)
         (progn
           (cua-delete-region)
           (insert (let ((parts (split-string text "\\.")))
                     (format "%s-%s-%s"
                             (nth 2 parts)
                             (nth 1 parts)
                             (nth 0 parts))))))
        ((string-match src-fmt2 text)
         (progn
           (cua-delete-region)
           (insert (let ((parts (split-string text "-")))
                     (format "%s.%s.%s"
                             (nth 2 parts)
                             (nth 1 parts)
                             (nth 0 parts))))))
        (t (toggle-camelcase-underscores))))))

(defun print-elements-of-list (list)
  "Print each element of LIST on a line of its own."
  (while list
    (print (car list))
    (setq list (cdr list))))

(defun sudo-edit (&optional arg)
  "Edit currently visited file as root.

With a prefix ARG prompt for a file to visit.
Will also prompt for a file to visit if current
buffer is not visiting a file."
  (interactive "P")
  (if (or arg (not buffer-file-name))
      (find-file (concat "/sudo:root@localhost:"
                         (read-file-name "Find file(as root): ")))
    (find-alternate-file (concat "/sudo:root@localhost:" buffer-file-name))))

(defun k/find-file-sudo (&rest _)
  "Reopen the file just visited as root if necessary, after `find-file'.
A directory opens in Dired, whose buffer visits no file: leave it alone."
  (when (and buffer-file-name
             (not (file-writable-p buffer-file-name)))
    (find-alternate-file (concat "/sudo:root@localhost:" buffer-file-name))))

(advice-add 'find-file :after #'k/find-file-sudo)

(defun json-format ()
  "Pretty print json string."
  (interactive)
  (beginning-of-buffer)
  (replace-string "," ",\n")
  (js-mode)
  (mark-whole-buffer)
  (indent-for-tab-command))

(defun edn-format ()
  "Pretty print edn string."
  (interactive)
  (beginning-of-buffer)
  (replace-string "," ",\n")
  (clojure-ts-mode)
  (mark-whole-buffer)
  (indent-for-tab-command))

(defun sexp-format ()
  "Pretty print s-expressions data."
  (interactive)
  (beginning-of-buffer)
  (save-excursion
    (replace-string "(" "\n("))
  (delete-char 1)
  (save-excursion
    (replace-string "(\n" "("))
  (save-excursion
    (replace-regexp "( +(" "(("))
  (save-excursion
    (replace-regexp ") +)" "))"))
  (scheme-mode)
  (mark-whole-buffer)
  (indent-for-tab-command)
  (whitespace-cleanup))

(defun goto-char-zero (char-pos)
  "Goto char CHAR-POS where position count starts with 0.
Take into account cr-lf dos line endings."
  (interactive
   (list
    (1+ (string-to-int
         (read-from-minibuffer
          "Goto char: " nil nil nil 'goto-char-zero-history)))))
  (when (string-match "dos" (symbol-name buffer-file-coding-system))
    (beginning-of-buffer)
    (let ((cr-lf-pos 0)
          (offset 0))
      (while (and (not (eq nil cr-lf-pos)) (< cr-lf-pos char-pos))
        (setq cr-lf-pos (if (search-forward "\n" nil t)
                            (- (1+ (point)) offset)
                          nil))
        (when (and (not (eq nil cr-lf-pos)) (< cr-lf-pos char-pos))
          (decf char-pos)
          (incf offset)))))
  (goto-char char-pos))

(defvar relative-char-position 0)

(defun relative-char-position-set (position)
  (interactive "d")
  (setq relative-char-position position)
  (message "Set relative position to: %s" position))

(defun relative-char-position-get (position)
  (interactive "d")
  (message "Current relative position: %s"
           (- position relative-char-position)))

(defun slice-text-inner (chars border)
  (let* ((chars (if chars chars 1))
         (chars (if (stringp chars) (string-to-number chars) chars))
         (chars (if (> chars 0) chars 1)))
    (save-excursion
      (beginning-of-line)
      (while (< (point) (line-end-position))
        (insert border)
        (right-char (min chars (- (line-end-position) (point))))
        (if (and (= (preceding-char) 92)
                 (or (= (following-char) 34)
                     (= (following-char) 92))
                 (> chars 1))
            (left-char 1))
        (insert border)
        (newline 1)))))

(defun slice-text (chars)
  "Format string of text to square box of text with CHARS width."
  (interactive "P")
  (if (equal nil chars)
      (let ((chars (read-from-minibuffer
                    "Slice text at char: "
                    "60" nil nil 'slice-text-char-history))
            (border (read-from-minibuffer
                     "Slice text border: "
                     "\"" nil nil 'slice-text-border-history)))
        (slice-text-inner chars border))
    (slice-text-inner chars "")))

(defun generate-numbers (limit)
  (interactive "P")
  (dotimes (number limit)
    (insert (concat (int-to-string number) ", "))))

;; ------------------------------------------------------------
;; URL Percent Decode/Encode
;; by Xah Lee at
;; http://ergoemacs.org/emacs/elisp_decode_uri_percent_encoding.html
(require 'url-util)

(defun xah-html-decode-percent-encoded-url ()
  "Decode percent encoded URI of URI under cursor or selection.

Example:
    http://en.wikipedia.org/wiki/Saint_Jerome_in_His_Study_%28D%C3%BCrer%29
becomes
    http://en.wikipedia.org/wiki/Saint_Jerome_in_His_Study_(Dürer)

Example:
    http://zh.wikipedia.org/wiki/%E6%96%87%E6%9C%AC%E7%BC%96%E8%BE%91%E5%99%A8
becomes
    http://zh.wikipedia.org/wiki/文本编辑器

For string version, see `xah-html-url-percent-decode-string'.
To encode, see `xah-html-encode-percent-encoded-url'.
URL `http://ergoemacs.org/emacs/elisp_decode_uri_percent_encoding.html'
Version 2015-09-14."
  (interactive)
  (let (-boundaries -p1 -p2 -input-str)
    (if (use-region-p)
        (progn
          (setq -p1 (region-beginning))
          (setq -p2 (region-end)))
      (progn
        (setq -boundaries (bounds-of-thing-at-point 'url))
        (setq -p1 (car -boundaries))
        (setq -p2 (cdr -boundaries))))
    (setq -input-str (buffer-substring-no-properties -p1 -p2))
    (require 'url-util)
    (delete-region -p1 -p2)
    (insert (decode-coding-string (url-unhex-string -input-str) 'utf-8))))

;;;###autoload
(defun generate-random-uuid ()
  (let ((myStr (md5 (format "%s%s%s%s%s%s%s%s%s%s"
                            (user-uid)
                            (emacs-pid)
                            (system-name)
                            (user-full-name)
                            (current-time)
                            (emacs-uptime)
                            (garbage-collect)
                            (buffer-string)
                            (random)
                            (recent-keys)))))
    (format "%s-%s-4%s-%s%s-%s"
            (substring myStr 0 8)
            (substring myStr 8 12)
            (substring myStr 13 16)
            (format "%x" (+ 8 (random 4)))
            (substring myStr 17 20)
            (substring myStr 20 32))))

;;;###autoload
(defun insert-random-uuid ()
  "Insert a UUID. This uses a simple hashing of variable data.
Example of a UUID: 1df63142-a513-c850-31a3-535fc3520c3d

Note: this code uses https://en.wikipedia.org/wiki/Md5 , which is not
cryptographically safe. I'm not sure what's the implication of its use here.

Version 2015-01-30
URL `http://ergoemacs.org/emacs/elisp_generate_uuid.html'
"
  ;; by Christopher Wellons, 2011-11-18. Editted by Xah Lee.
  ;; Edited by Hideki Saito further to generate all valid variants for "N" in
  ;; xxxxxxxx-xxxx-Mxxx-Nxxx-xxxxxxxxxxxx format.
  (interactive)
  (insert (generate-random-uuid)))

;;;###autoload
(defun get-random-uuid ()
  (interactive)
  (let ((uuid (generate-random-uuid)))
    (kill-new uuid)
    (message (format "UUID copied to clipboard: %s" uuid))))

(defun spaces-to-tabs ()
  "Replace 4 spaces with a tab char."
  (interactive)
  (replace-string "    " "	" nil
                  (if (use-region-p) (region-beginning))
                  (if (use-region-p) (region-end))))

(defun toggle-indent-tabs-mode ()
  "Toggle `indent-tabs-mode'."
  (interactive)
  (let ((current-indent-tabs (not indent-tabs-mode)))
	(setq-local indent-tabs-mode current-indent-tabs)
	(message (format
			  "Use %s for intendation."
			  (propertize (if current-indent-tabs "tabs" "spaces")
						  'face 'font-lock-keyword-face)))))

(defvar sort-fold-case)

(defun sort-lines-nocase ()
  "Sort lines alphabetically in selected region case insensitive."
  (interactive)
  (let ((sort-fold-case t))
    (call-interactively 'sort-lines)))

(defun normalize-region-separators (separator)
  "Replace spaces, colons, slashes, hyphens and underscores in region with SEPARATOR.
Collapse consecutive SEPARATORs into one."
  (when (use-region-p)
    (let* ((start (region-beginning))
           (end   (region-end))
           (text  (buffer-substring-no-properties start end))
           (result (replace-regexp-in-string
                    (concat (regexp-quote separator) "\\{2,\\}") separator
                    (replace-regexp-in-string "[ :/_-]" separator text))))
      (delete-region start end)
      (insert result))))

(defun normalize-region-to-snake-case ()
  "Replace region: spaces, colons, hyphens, slashes → \"_\"; collapse consecutive underscores."
  (interactive)
  (normalize-region-separators "_"))

(defun normalize-region-to-dash-case ()
  "Replace region: spaces, colons, underscores, slashes → \"-\"; collapse consecutive hyphens."
  (interactive)
  (normalize-region-separators "-"))

;;-------------------------------------------------------------------
;; Region
(defun region-selection-length ()
  (if (not mark-active)
      0
    (let ((beg (min (region-beginning)
                    (region-end)))
          (end (max (region-beginning)
                    (region-end))))
      (- end beg))))

(defun region-selection-count-lines ()
  (if (not mark-active)
      0
    (let ((beg (min (region-beginning)
                    (region-end)))
          (end (max (region-beginning)
                    (region-end))))
      (count-lines beg end))))

(defun k/delete-region-before-insert (&rest _)
  "Delete the active region, before the insertion `hard-rewrite-mode' advises."
  (if mark-active
      (delete-region (point) (mark))))

;;;###autoload
(defun hard-rewrite-mode ()
  "Workaround for the case when selected text not replaced by insertions."
  (interactive)
  (advice-add 'cua-paste :before #'k/delete-region-before-insert)
  (advice-add 'self-insert-command :before #'k/delete-region-before-insert)
  (message (format
            "Hard %s mode enabled."
            (propertize "rewrite"
			                  'face 'font-lock-keyword-face))))

;;-------------------------------------------------------------------
;; Line operations
(defun k/kill-and-copy-whole-line ()
  "Move a whole line to the kill-ring."
  (interactive)
  (kill-region (line-beginning-position) (line-end-position))
  (delete-char 1))

(defun k/kill-whole-line ()
  "Deletes a whole line, but does not put it in the kill-ring."
  (interactive)
  (delete-region (line-beginning-position) (line-end-position))
  (delete-char 1))

(defun k/kill-line ()
  "Deletes a line, but does not put it in the kill-ring."
  (interactive)
  (delete-region (point) (line-end-position)))

;;-------------------------------------------------------------------
;; Marks & select a line
;;
(defun mark-line (&optional arg)
  "Marks a line from start of indentation to end"
  (interactive "p")
  (if (not mark-active)
      (progn
        (back-to-indentation)
        (cua-set-mark)
        (end-of-line arg))
    (progn
      (if (not (eq (line-beginning-position) (point)))
          (progn
            (setq mark-active nil)
            (beginning-of-line)
            (cua-set-mark)
            (setq mark-active t)))
      (end-of-line)
      (forward-line)
      (beginning-of-line))))

(defun copy-line (&optional arg)
  "Kills a line, not including leading indentation"
  (interactive "p")
  (save-excursion
    (mark-line arg)
    (kill-ring-save (point) (mark))))

(defun copy-simple (beg end)
  "Save the current region to the kill ring after stripping extra whitespace and new lines"
  (interactive "r")
  (if (not mark-active)
      (copy-line)
    (copy-region-as-kill beg end)
    (with-temp-buffer
      (yank)
      (goto-char 0)
      (while (looking-at "[ \t\n]")
        (delete-char 1))
      (compact-uncompact-block)
      (mark-whole-buffer)
      (kill-region (point-min) (point-max)))))

(defun compact-uncompact-block ()
  "Remove or add line ending chars on current paragraph.
This command is similar to a toggle of `fill-paragraph'.
When there is a text selection, act on the region."
  (interactive)

  ;; This command symbol has a property “'stateIsCompact-p”.
  (let (currentStateIsCompact (bigFillColumnVal 4333999) (deactivate-mark nil))

    (save-excursion
      ;; Determine whether the text is currently compact.
      (setq currentStateIsCompact
            (if (eq last-command this-command)
                (get this-command 'stateIsCompact-p)
              (if (> (- (line-end-position) (line-beginning-position)) fill-column) t nil) ) )

      (if (region-active-p)
          (if currentStateIsCompact
              (fill-region (region-beginning) (region-end))
            (let ((fill-column bigFillColumnVal))
              (fill-region (region-beginning) (region-end))) )
        (if currentStateIsCompact
            (fill-paragraph nil)
          (let ((fill-column bigFillColumnVal))
            (fill-paragraph nil)) ) )

      (put this-command 'stateIsCompact-p (if currentStateIsCompact nil t)))))

(defun copy-url (&optional arg)
  "Copy a url under the cursor"
  (interactive "p")
  (let* ((beg (save-excursion
                (search-backward " " nil t arg)
                (right-char)
                (point)))
         (end (save-excursion
                (end-of-line)
                (point)))
         (url (buffer-substring beg end)))
    (kill-new url)
    (message (concat "Copied to buffer: " url))))

;;-------------------------------------------------------------------
;; Upcase/downcase
;; Enable case changes commands
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)

(provide 'basic-text-editing)
