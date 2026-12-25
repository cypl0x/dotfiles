;;; +modeline.el -*- lexical-binding: t; -*-
;;
;; Every element of the mode line answers the mouse, and in the same way:
;;   - under the mouse it lights up, and the echo area says what it is, how it
;;     stands and what a click does;
;;   - a click does the most likely thing;
;;   - a right click opens a menu of everything else.
;;
;; doom-modeline builds an element with a function per segment.  An advice on
;; those functions marks what they return with the element's name, one help
;; function and one keymap.  All else (help, menus) is worked out when the mouse
;; asks for it, so a redisplay only pays for the marking.  The table is filled
;; with `+modeline-define'.  Dragging the mode line still resizes the window.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar doom-modeline--fn-alist)
(defvar flycheck-current-errors)
(defvar flycheck-mode)
(defvar evil-state)
(defvar org-clock-current-task)
(defvar vc-mode)

(defvar +modeline--elements (make-hash-table :test 'eq)
  "Element name → plist, see `+modeline-define'.")

(defun +modeline-define (names &rest plist)
  "Describe the elements NAMES (a symbol or a list) with PLIST.
:title  what it is, a string
:help   function returning how it stands; else the element's own help is said
:click  command of a click; without one the element's own click stays
:does   what the click does, in a few words
:menu   function returning the items of the menu, see `+modeline--popup'"
  (dolist (name (ensure-list names))
    (puthash name plist +modeline--elements)))

(defun +modeline--get (name key)
  "Return KEY of the element NAME."
  (plist-get (gethash name +modeline--elements) key))

;;;; Marking what the segments return

(defvar +modeline--map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'+modeline-click)
    (define-key map [mode-line down-mouse-3] #'+modeline-menu)
    (define-key map [mode-line mouse-3] #'ignore)
    map)
  "Keys of an element whose click is ours.")

(defvar +modeline--menu-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line down-mouse-3] #'+modeline-menu)
    (define-key map [mode-line mouse-3] #'ignore)
    map)
  "Keys of an element that keeps its own click.")

(defvar +modeline--maps (make-hash-table :test 'eq :weakness 'key)
  "An element's own keymap → the same with our menu.")

(defun +modeline--map-for (name own)
  "Return the keymap of the element NAME whose own keymap is OWN."
  (cond ((+modeline--get name :click) +modeline--map)
        ((not (keymapp own)) +modeline--menu-map)
        ((gethash own +modeline--maps))
        (t (puthash own (make-composed-keymap +modeline--menu-map own) +modeline--maps))))

(defvar +modeline-misc
  '(("\\`Mobile data\\|\\`datapass failed" . datapass)
    ("\\`[Ff]amiliar" . familiar)
    ("\\`Writing\\|well-formed" . writing)
    ("agent" . attention))
  "Regexp on the help of a part of the misc segment → its element.")

(defun +modeline--part-name (name string pos)
  "Return the element at POS of STRING, a segment called NAME."
  (let ((help (get-text-property pos 'help-echo string)))
    (pcase name
      ('misc-info
       (or (and (stringp help)
                (cdr (cl-find-if (lambda (cell) (string-match-p (car cell) help)) +modeline-misc)))
           name))
      ('buffer-info
       (cond ((< (aref string pos) #xE000) 'buffer-name)
             ((and (stringp help) (string-match-p "\\`Major" help)) 'major-mode)
             (t 'buffer-state)))
      ;; Without a search the matches show the size.
      ('matches (if (string-match-p "%[iI]" string) 'buffer-size name))
      ('buffer-position
       (cond ((string-match-p "%[iI]" string) 'buffer-size)
             ((string-match-p "%[lcC]" string) 'position)
             (t 'percent)))
      (_ name))))

(defun +modeline--mark-string (name string)
  "Return STRING, what the segment NAME shows, with its parts marked."
  (let* ((string (copy-sequence string)) (end (length string)) (pos 0))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'help-echo string end)))
        (when-let* (((not (get-text-property pos '+modeline-element string)))
                    (from (if (get-text-property pos 'display string) pos
                            (string-match-p "[^ ]" string pos)))
                    ((< from next)))
          ;; Icons and the name are one run when neither has a help of its own.
          (when (and (eq name 'buffer-info) (>= (aref string from) #xE000))
            (setq next (min next (or (string-match-p "[^ \uE000-\U0010FFFF]" string from) end))))
          (let* ((to (if (get-text-property pos 'display string) next
                       (let ((i next)) (while (eq ?\s (aref string (1- i))) (cl-decf i)) i)))
                 (part (+modeline--part-name name string from))
                 (own (or (get-text-property from 'local-map string)
                          (get-text-property from 'keymap string))))
            (when (gethash part +modeline--elements)
              (add-text-properties
               from to
               (+modeline--properties part (get-text-property from 'help-echo string) own)
               string))))
        (setq pos next)))
    string))

(defun +modeline--properties (name help own)
  "Return the text properties of the element NAME.
HELP and OWN are the help and the keymap it had."
  (list '+modeline-element name '+modeline-help help 'help-echo #'+modeline--help
        'mouse-face 'doom-modeline-highlight 'local-map (+modeline--map-for name own)))

(defun +modeline--mark-propertized (name construct)
  "Mark CONSTRUCT of the segment NAME, a :propertize form around variables."
  (let* ((inner (cadr construct)) (props (cddr construct))
         (text (if (eq name 'buffer-position) (format "%S" inner) ""))
         (part (cond ((not (eq name 'buffer-position)) name)
                     ((string-match-p "line-number-mode\\|%[lcC]" text) 'position)
                     ((string-match-p "%[iI]" text) 'buffer-size)
                     (t 'percent))))
    (if (gethash part +modeline--elements)
        `(:propertize ,inner ,@(+modeline--properties part (plist-get props 'help-echo) (plist-get props 'local-map))
                      ,@(cl-loop for (key value) on props by #'cddr
                                 unless (memq key '(help-echo mouse-face local-map)) nconc (list key value)))
      construct)))

(defun +modeline--mark (name construct)
  "Return the mode-line CONSTRUCT of the segment NAME with its parts marked."
  (cond ((stringp construct)
         (if (string-empty-p construct) construct (+modeline--mark-string name construct)))
        ((and (consp construct) (eq (car construct) :propertize))
         (+modeline--mark-propertized name construct))
        ((and (consp construct) (or (consp (car construct)) (stringp (car construct))) (proper-list-p construct))
         (mapcar (lambda (part) (+modeline--mark name part)) construct))
        (t construct)))

(defun +modeline--advice (name)
  "Return the advice that marks what the segment NAME returns."
  (lambda (construct)
    (condition-case nil (+modeline--mark name construct)
      (error construct))))

;;;; The mouse

(defun +modeline--help (window object pos)
  "Say what the element at POS of OBJECT is in WINDOW, and what clicks do."
  (when (stringp object)
    (let* ((name (get-text-property pos '+modeline-element object))
           (own (get-text-property pos '+modeline-help object))
           (own (if (functionp own) (ignore-errors (funcall own window object pos)) own))
           (state (or (when-let* ((help (+modeline--get name :help)))
                        (with-current-buffer (if (window-live-p window) (window-buffer window) (current-buffer))
                          (ignore-errors (funcall help))))
                      (and (stringp own)
                           (string-remove-prefix
                            (concat (+modeline--get name :title) ": ")
                            (string-join (seq-remove (lambda (line) (string-match-p "mouse-[0-9]" line))
                                                     (split-string own "\n" t " +"))
                                         ", ")))))
           (does (+modeline--get name :does)))
      (concat (propertize (+modeline--get name :title) 'face 'bold)
              (and state (not (string-empty-p state)) (concat ": " state))
              (propertize (concat (and does (format "   click: %s" does)) "   right click: menu")
                          'face 'shadow)))))

(defun +modeline--at (event)
  "Select the window of EVENT and return the element clicked."
  (let* ((posn (event-start event)) (string (posn-string posn)))
    (when (window-live-p (posn-window posn)) (select-window (posn-window posn)))
    (and string (get-text-property (cdr string) '+modeline-element (car string)))))

(defun +modeline-click (event)
  "Do what a click on the mode line's element does; EVENT is the click."
  (interactive "e")
  (when-let* ((command (+modeline--get (+modeline--at event) :click)))
    (setq this-command command)
    (call-interactively command)))

(defun +modeline--keymap (title items add)
  "Return a menu TITLE of ITEMS; ADD is called with each command for its id."
  (let ((map (make-sparse-keymap title)))
    (dolist (item (reverse items) map)
      (pcase item
        ("--" (define-key map (vector (gensym "line")) '(menu-item "--")))
        (`(,label :menu . ,more)
         (define-key map (vector (gensym "menu")) (list 'menu-item label (+modeline--keymap label more add))))
        ((and `(,label ,command . ,rest) (guard (commandp command)))
         (define-key map (vector (funcall add command))
                     `(menu-item ,label ,command
                                 ,@(when (plist-member rest :on)
                                     `(:button (:toggle . ,(and (plist-get rest :on) t)))))))))))

(defun +modeline--popup (event title items)
  "Show a menu TITLE of ITEMS at EVENT and return the command chosen, or nil.
An item is (LABEL COMMAND), with :on VALUE a check box, (LABEL :menu ITEM...) a
menu of its own, \"--\" a line.  Commands that do not exist are left out."
  (let* (commands
         (map (+modeline--keymap title items
                                 (lambda (command)
                                   ;; Interned: `define-key' would put an interned one in its place.
                                   (let ((id (intern (format "item-%d" (length commands)))))
                                     (push (cons id command) commands)
                                     id)))))
    (cdr (assq (car (last (x-popup-menu event map))) commands))))

(defun +modeline-menu (event)
  "Offer all that concerns the mode line's element under EVENT."
  (interactive "e")
  (when-let* ((name (+modeline--at event))
              (menu (+modeline--get name :menu))
              (command (+modeline--popup event (+modeline--get name :title) (funcall menu))))
    (setq this-command command)
    (call-interactively command)))

;;;; The elements

(defmacro +modeline--do (&rest body)
  "Return a command that runs BODY."
  `(lambda () (interactive) ,@body))

(defun +modeline-toggle-state ()
  "Go from Evil's normal state to insert state, and from any other to normal."
  (interactive)
  (if (eq (bound-and-true-p evil-state) 'normal)
      (call-interactively 'evil-insert-state)
    (call-interactively 'evil-normal-state)))

(defun +modeline-save-or-lock ()
  "Save a modified file; else switch read-only."
  (interactive)
  (if (and buffer-file-name (buffer-modified-p))
      (save-buffer)
    (call-interactively #'read-only-mode)))

(defun +modeline-customize ()
  "Open the settings of the mode line."
  (interactive)
  (customize-group 'doom-modeline))

(defun +modeline--window-items ()
  "Return what can be done with a window."
  `(("Only this one, or all again" doom/window-maximize-buffer)
    ("Same size for all" balance-windows)
    ("Swap with…" ace-swap-window) "--"
    ("Split below" split-window-below) ("Split right" split-window-right)
    ("In a frame of its own" tear-off-window) "--"
    ("Keep this buffer here" toggle-window-dedicated :on ,(window-dedicated-p))
    ("Undo the last change" winner-undo) ("Redo" winner-redo) "--"
    ("Close" delete-window)))

(defun +modeline--position-items ()
  "Return what concerns the place in the buffer and its display."
  `(("Go to line…" consult-goto-line) ("Find a line…" consult-line) ("Headings…" consult-imenu) "--"
    ("Top" beginning-of-buffer) ("Bottom" end-of-buffer) "--"
    ("Count words" count-words)
    ("Narrow or widen" doom/toggle-narrow-buffer :on ,(buffer-narrowed-p)) "--"
    ("Line numbers" display-line-numbers-mode :on ,(bound-and-true-p display-line-numbers-mode))
    ("Show" :menu
     ("Size" size-indication-mode :on ,size-indication-mode)
     ("Line" line-number-mode :on ,line-number-mode)
     ("Column" column-number-mode :on ,column-number-mode))))

(+modeline-define '(bar window-number)
                  :title "Window" :does "only this one, or all again" :click 'doom/window-maximize-buffer
                  :help (lambda () (format "%d×%d, one of %d" (window-width) (window-height) (length (window-list))))
                  :menu #'+modeline--window-items)

(+modeline-define 'window-state
                  :title "Window" :does "keep the buffer here, or not" :click 'toggle-window-dedicated
                  :menu #'+modeline--window-items)

(+modeline-define '(workspace-name persp-name)
                  :title "Workspace" :does "go to another" :click '+workspace/switch-to
                  :menu (lambda ()
                          '(("Go to…" +workspace/switch-to) ("New" +workspace/new)
                            ("Rename…" +workspace/rename) ("Save…" +workspace/save) ("Load…" +workspace/load)
                            "--" ("Delete…" +workspace/delete))))

(+modeline-define 'modals
                  :title "Evil state" :does "normal or insert" :click #'+modeline-toggle-state
                  :menu (lambda ()
                          `(("Normal" evil-normal-state) ("Insert" evil-insert-state)
                            ("Visual" evil-visual-char) ("Visual lines" evil-visual-line)
                            ("Replace" evil-replace-state) ("Emacs" evil-emacs-state) "--"
                            ("Evil in this buffer" evil-local-mode :on ,(bound-and-true-p evil-local-mode))
                            ("Keys that can follow" which-key-show-top-level))))

(+modeline-define 'matches
                  :title "Matches" :does "the next one" :click 'evil-ex-search-next
                  :menu (lambda ()
                          '(("Next" evil-ex-search-next) ("Previous" evil-ex-search-previous)
                            ("List the lines…" consult-line) ("Edit all" iedit-mode) "--"
                            ("No longer highlighted" evil-ex-nohighlight))))

(defun +modeline--buffer-items ()
  "Return what can be done with the buffer and its file."
  `(("Another buffer…" consult-buffer) ("Its directory" dired-jump) "--"
    ("Save" save-buffer) ("Read again from disk" revert-buffer)
    ("Read-only" read-only-mode :on ,buffer-read-only)
    ("Follow the file" auto-revert-mode :on ,(bound-and-true-p auto-revert-mode)) "--"
    ,@(when buffer-file-name
        '(("Copy the path" +default/yank-buffer-path)
          ("Copy the path in the project" +default/yank-buffer-path-relative-to-project)
          ("File" :menu
           ("Rename or move…" doom/move-this-file) ("Copy…" doom/copy-this-file)
           ("Open as root" doom/sudo-this-file) "--" ("Delete…" doom/delete-this-file))
          ("What was changed (strata)" strata) "--"))
    ("Close in all windows" doom/kill-this-buffer-in-all-windows)))

(+modeline-define '(buffer-name buffer-info-simple buffer-default-directory buffer-default-directory-simple)
                  :title "Buffer" :help (lambda () (abbreviate-file-name (or buffer-file-name default-directory)))
                  :does "another buffer" :click 'consult-buffer
                  :menu #'+modeline--buffer-items)

(+modeline-define 'buffer-state
                  :title "State" :does "save, or switch read-only" :click #'+modeline-save-or-lock
                  :help (lambda () (string-join (delq nil (list (if (buffer-modified-p) "not saved" "saved")
                                                                (and buffer-read-only "read-only")
                                                                (and (buffer-narrowed-p) "narrowed")))
                                                ", "))
                  :menu #'+modeline--buffer-items)

(+modeline-define '(buffer-size word-count selection-info)
                  :title "Size" :does "count words" :click 'count-words
                  :help (lambda () (format "%s characters" (buffer-size)))
                  :menu (lambda ()
                          (append (when (use-region-p)
                                    '(("Copy the selection" kill-ring-save) ("Only the selection" narrow-to-region)
                                      ("Comment it, or not" comment-or-uncomment-region)
                                      ("Ask about it…" familiar-ask) "--"))
                                  (+modeline--position-items))))

(+modeline-define 'reader-pages
                  :title "Pages" :does "go to a page" :click 'pdf-view-goto-page
                  :menu (lambda ()
                          '(("Go to page…" pdf-view-goto-page) ("Outline" pdf-outline) ("Search…" pdf-occur) "--"
                            ("First page" pdf-view-first-page) ("Last page" pdf-view-last-page) "--"
                            ("Whole page" pdf-view-fit-page-to-window) ("Full width" pdf-view-fit-width-to-window)
                            ("Dark" pdf-view-midnight-minor-mode) "--" ("Ask about the page…" +pdf-ask-page) ("Ask about the file…" +pdf-ask-file))))

(+modeline-define 'info-nodes
                  :title "Manual" :does "contents" :click 'Info-toc
                  :menu (lambda ()
                          '(("Contents" Info-toc) ("Go to…" Info-goto-node) ("Look up in the index…" Info-index)
                            ("Search…" Info-search) "--" ("Next" Info-next) ("Previous" Info-prev) ("Up" Info-up)
                            ("Back" Info-history-back) "--" ("All manuals" Info-directory))))

(+modeline-define 'git-timemachine
                  :title "Revision" :does "go to another" :click 'git-timemachine-show-revision-fuzzy
                  :menu (lambda ()
                          '(("Another…" git-timemachine-show-revision-fuzzy) ("Older" git-timemachine-show-previous-revision)
                            ("Newer" git-timemachine-show-next-revision) ("Show the commit" git-timemachine-show-commit)
                            ("Copy its hash" git-timemachine-kill-revision) "--" ("Leave" git-timemachine-quit))))

(+modeline-define '(position percent)
                  :title "Position" :does "go to a line" :click 'consult-goto-line
                  :help (lambda () (format "line %d of %d, column %d" (line-number-at-pos)
                                           (line-number-at-pos (point-max)) (current-column)))
                  :menu #'+modeline--position-items)

(+modeline-define 'vellumory-pages
                  :title "Pages" :does "go to a page" :click 'vellumory-goto-page
                  :menu (lambda ()
                          '(("Go to page…" vellumory-goto-page) ("Go to page by its label…" vellumory-goto-page-label)
                            ("Headings…" vellumory-goto-heading) ("Outline" vellumory-outline) ("Search…" vellumory-search)
                            "--" ("Next page" vellumory-next-page) ("Previous page" vellumory-previous-page)
                            "--" ("Whole page" vellumory-fit-page) ("Full width" vellumory-fit-width)
                            ("Larger" vellumory-zoom-in) ("Smaller" vellumory-zoom-out)
                            ("Colours" :menu ("Original" vellumory-theme-original) ("Tinted" vellumory-theme-tint)
                             ("Inverted" vellumory-theme-invert) ("By the theme" vellumory-theme-auto))
                            "--" ("Everything" vellumory-menu))))

(+modeline-define 'compilation
                  :title "Compilation"
                  :menu (lambda () '(("Again" recompile) ("Next error" next-error) "--" ("Stop" kill-compilation))))

(+modeline-define 'datapass
                  :title "Mobile data" :does "details" :click '+datapass/dashboard
                  :menu (lambda ()
                          `(("Dashboard" +datapass/dashboard) ("In the echo area" +datapass/show)
                            ("Analytics" +datapass/analytics) ("Report" +datapass/report) "--"
                            ("Open datapass.de" ,(+modeline--do (browse-url "https://datapass.de"))))))

(+modeline-define 'familiar
                  :title "Familiar"
                  :menu (lambda ()
                          '(("What was spent" familiar-spend) ("Go to the answer" familiar-ask-jump) "--"
                            ("Ask…" familiar-ask) ("Conversation" familiar-ask-menu) ("Everything" familiar-menu) "--"
                            ("Prompts" +prompt/analytics) ("Usage" +usage/analytics))))

(+modeline-define 'writing
                  :title "Writing" :does "report" :click 'well-formed-report
                  :menu (lambda ()
                          '(("Report" well-formed-report) ("List" well-formed-list) "--"
                            ("Next" well-formed-next) ("Previous" well-formed-previous)
                            ("Explain" well-formed-explain) ("Correct this one" well-formed-fix)
                            ("Correct all" well-formed-fix-all) "--"
                            ("Style…" well-formed-set-style) ("Goals…" well-formed-set-goals)
                            ("Everything" well-formed-menu))))

(+modeline-define 'attention
                  :title "Agents" :does "go to the one that waits" :click 'agent-shell-attention-jump
                  :menu (lambda ()
                          '(("The one that waits" agent-shell-attention-jump) ("One that is idle" agent-shell-attention-jump-idle)
                            ("All sessions" agent-shell-attention-dashboard) "--" ("New session" agent-shell))))

(+modeline-define 'misc-info
                  :title "Information"
                  :menu (lambda () '(("Describe the modes" describe-mode) ("Settings of the mode line" +modeline-customize))))

(+modeline-define 'major-mode
                  :title "Major mode" :help (lambda () (symbol-name major-mode))
                  :menu (lambda ()
                          `(("Its keys and commands" describe-mode) ("Minor modes…" consult-minor-mode-menu)
                            ("Another mode…" ,(+modeline--do (call-interactively
                                                              (intern (completing-read "Mode: " obarray
                                                                                       (lambda (s) (and (commandp s) (string-suffix-p "-mode" (symbol-name s))))
                                                                                       t)))))
                            ("Start it again" normal-mode) "--"
                            ("Larger text" text-scale-increase) ("Smaller text" text-scale-decrease)
                            ("Wrap lines" visual-line-mode :on ,(bound-and-true-p visual-line-mode)))))

(+modeline-define 'process
                  :title "Process" :does "list all" :click 'list-processes
                  :menu (lambda () '(("All processes" list-processes) ("System processes" proced))))

(+modeline-define 'vcs
                  :title "Version control" :does "status" :click 'magit-status
                  :menu (lambda ()
                          '(("Status" magit-status) ("This file…" magit-file-dispatch) "--"
                            ("Changes of this file" magit-diff-buffer-file) ("History of this file" magit-log-buffer-file)
                            ("Who wrote what" magit-blame-addition) ("Edits with authors" strata) "--"
                            ("Stage this file" magit-stage-buffer-file) ("Commit…" magit-commit)
                            ("Another branch…" magit-branch-checkout) ("Log" magit-log-current) "--"
                            ("Fetch…" magit-fetch) ("Pull…" magit-pull) ("Push…" magit-push))))

(+modeline-define 'check
                  :title "Checker" :does "list" :click 'flycheck-list-errors
                  :menu (lambda ()
                          `(("List" flycheck-list-errors) ("Next" flycheck-next-error) ("Previous" flycheck-previous-error)
                            ("Check now" flycheck-buffer) "--"
                            ("Another checker…" flycheck-select-checker) ("Does it work here?" flycheck-verify-setup)
                            ("On in this buffer" flycheck-mode :on ,(bound-and-true-p flycheck-mode)))))

(+modeline-define 'time
                  :title "Time" :does "agenda" :click 'org-agenda-list
                  :menu (lambda ()
                          `(("Agenda" org-agenda-list) ("Agenda views…" org-agenda) ("Calendar" calendar) ("New note or task…" org-capture)
                            "--" ,@(if (bound-and-true-p org-clock-current-task)
                                       '(("Stop the clock" org-clock-out) ("Go to the clocked task" org-clock-goto))
                                     '(("Start the last clock again" org-clock-in-last)))
                            "--" ("World clock" world-clock))))

(+modeline-define 'buffer-encoding
                  :title "Encoding" :does "another one for the file" :click 'set-buffer-file-coding-system
                  :help (lambda () (symbol-name buffer-file-coding-system))
                  :menu (lambda ()
                          `(("Save with…" set-buffer-file-coding-system) ("Read again as…" revert-buffer-with-coding-system) "--"
                            ("Line ends of Unix" ,(+modeline--do (set-buffer-file-coding-system 'unix)))
                            ("Line ends of Windows" ,(+modeline--do (set-buffer-file-coding-system 'dos))) "--"
                            ("Describe" describe-current-coding-system))))

(+modeline-define 'indent-info
                  :title "Indentation" :does "spaces or tabs" :click 'doom/toggle-indent-style
                  :menu (lambda ()
                          '(("Spaces or tabs" doom/toggle-indent-style) ("Width…" doom/set-indent-width) "--"
                            ("Tabs to spaces" untabify) ("Spaces to tabs" tabify))))

(+modeline-define 'input-method
                  :title "Input method" :does "on or off" :click 'toggle-input-method
                  :menu (lambda () '(("On or off" toggle-input-method) ("Another…" set-input-method)
                                     ("Describe" describe-input-method))))

;; These keep their own click, which is said by their own help.
(dolist (cell '((minor-modes . "Minor modes") (lsp . "Language server") (debug . "Debugger") (repl . "REPL")
                (mu4e . "Mail") (gnus . "News") (irc . "Chat") (irc-buffers . "Chat") (github . "GitHub")
                (battery . "Battery") (grip . "Preview") (follow . "Follow") (remote-host . "Host")
                (project-name . "Project") (spell . "Spelling") (objed-state . "Objed") (package . "Packages")
                (media-info . "Media") (helm-help . "Help")))
  (+modeline-define (car cell) :title (cdr cell)
                    :menu (lambda () '(("Minor modes…" consult-minor-mode-menu) ("Describe the modes" describe-mode)
                                       ("Settings of the mode line" +modeline-customize)))))

;;;; Switching it on

;;;###autoload
(define-minor-mode +modeline-mouse-mode
  "Every element of the mode line has help, a click and a menu."
  :global t :group 'mode-line
  (dolist (cell doom-modeline--fn-alist)
    (when (fboundp (cdr cell))
      (advice-remove (cdr cell) '+modeline-mark)
      (when (and +modeline-mouse-mode (or (memq (car cell) '(buffer-info buffer-position))
                                          (gethash (car cell) +modeline--elements)))
        (advice-add (cdr cell) :filter-return (+modeline--advice (car cell)) '((name . +modeline-mark))))))
  (force-mode-line-update t))

(with-eval-after-load 'doom-modeline
  (+modeline-mouse-mode 1))

(provide '+modeline)
;;; +modeline.el ends here
