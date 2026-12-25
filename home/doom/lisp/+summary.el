;;; lisp/+summary.el --- g?: the keys that matter here, in one line -*- lexical-binding: t; -*-
;;
;; `dired-summary' answers "what can I press here" in one line of the echo
;; area.  This gives the same to everything that is used much in this setup:
;;
;;   g?  (SPC h , and C-ß ,)  the summary of where you are; again: all of it
;;   M-x NAME-summary         that of one component, from anywhere:
;;                            org-summary, magit-summary, vertico-summary,
;;                            strata-summary, +tailscale-summary ...
;;   M-x +summary/of          choose one by name
;;
;; A summary is a list of commands with a word or two each.  The keys are not
;; written down here: they are looked up when the summary is shown, in the maps
;; that count where you are, so they are right under Evil, in every state and
;; after a rebinding.  A command without a key is left out of the line; the
;; full list has it, to be run with M-x.
;;
;; Three kinds of summary:
;;
;;   written      `+summary-define': the commands worth knowing, in order
;;   by prefix    every file lisp/+NAME.el gets `+NAME-summary' from its own
;;                commands that have a key, those you use most first
;;   by keymap    any other mode: its keymap, those you use most first
;;
;; "Use most" is what +usage counted, per mode.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function +usage--sequences "+usage" ())

(defvar +summary-table nil
  "The summaries: a list of (NAME . PLIST), in the order they were defined.
PLIST has :title, :modes (major or minor modes it belongs to), :maps (keymap
variables to look keys up in when asked from elsewhere), :items ((COMMAND
. WORDS)...), :prefix (a regexp: commands whose names match are added after
the items), :always (non-nil: it applies everywhere) and :rank (which one
`+summary' takes when several apply: the highest).")

(defvar +summary-lines 2 "How many lines of the echo area a summary may take.")

(defvar +summary-auto-most 40 "How many commands a summary made from a prefix or keymap has at most.")

(defun +summary-command (name)
  "The name of the command that shows the summary NAME."
  (let ((command (intern (format "%s-summary" name))))
    ;; Never in the place of a function that programs call.
    (if (and (fboundp command) (not (get command '+summary))
             (not (commandp (if (advice-member-p '+summary command) (advice--cd*r (symbol-function command)) command))))
        (intern (format "%s-keys-summary" name))
      command)))

(defun +summary-define (name title &rest plist)
  "Define the summary NAME, a symbol, shown under TITLE.
PLIST is as in `+summary-table'.  The command NAME-summary shows it.  A
command of that name that is another's, such as `dired-summary', is replaced
by advice.  A function of that name that is no command is left alone: the
command is NAME-keys-summary then."
  (declare (indent 2))
  ;; In the order of definition, a redefinition in its old place.
  (let ((entry (assq name +summary-table)) (value (append (list :title title) plist)))
    (if entry (setcdr entry value)
      (setq +summary-table (append +summary-table (list (cons name value))))))
  (let* ((command (+summary-command name))
         (show (lambda () (interactive) (+summary-show name))))
    (if (and (fboundp command) (not (get command '+summary)))
        (advice-add command :override show '((name . +summary)))
      (defalias command show (format "Show the keys of %s that matter, in the echo area.\nAgain: all of them, in a buffer." title))
      (put command '+summary name))
    name))

;;;; Keys

(defun +summary--plain-key (key)
  "KEY as it is typed, or nil if it can't be: a menu, the mouse, a remapping.
A key that Evil keeps under a state is given without the state."
  (let* ((events (append key nil))
         (state (and (symbolp (car events)) (string-suffix-p "-state" (symbol-name (car events))) (car events))))
    (when state (setq events (cdr events)))
    (and events
         (not (memq state '(insert-state emacs-state replace-state operator-state)))
         (cl-every (lambda (event)
                     (or (integerp event)
                         (and (symbolp event)
                              (not (memq event '(remap menu-bar tool-bar tab-bar tab-line header-line mode-line
                                                       vertical-line left-fringe right-fringe ignore)))
                              (not (string-match-p "mouse\\|wheel\\|touch\\|drag\\|pinch\\|-state\\'\\|\\`<?menu" (symbol-name event))))))
                   events)
         (vconcat events))))

(defun +summary--key-score (text)
  "How good the key TEXT is to show: the smaller the better."
  (+ (length text)
     (if (string-match-p "<" text) 8 0)
     (if (string-match-p "\\`\\(M-SPC\\|C-c l\\|<f1>\\|C-h\\)" text) 6 0)
     (if (string-match-p "\\`\\(C-x\\|C-c\\)" text) 2 0)))

(defun +summary-key (command maps here)
  "The best key of COMMAND, as text, or nil.
With HERE the maps that count in the current buffer are asked; otherwise the
keymap variables MAPS, and what is bound everywhere."
  (let* ((places (delq nil (mapcar (lambda (map) (and (boundp map) (keymapp (symbol-value map)) (symbol-value map))) maps)))
         (active (where-is-internal command nil nil t))
         (keys (append active (and places (or (not here) (null active)) (where-is-internal command places nil t))))
         best score)
    (dolist (key keys)
      (when-let* ((plain (+summary--plain-key key))
                  (text (key-description plain))
                  (this (+summary--key-score text)))
        (when (or (null score) (< this score)) (setq best text score this))))
    best))

;;;; What a summary has

(defvar +summary--usage nil "(TIME . TABLE): the counts of +usage by (MODE . COMMAND), read at TIME.")

(defun +summary--usage ()
  "The counts of +usage by (MODE . COMMAND), a hash table, or nil."
  (when (fboundp '+usage--sequences)
    (unless (and +summary--usage (< (- (float-time) (car +summary--usage)) 900))
      (setq +summary--usage (cons (float-time) (ignore-errors (cdr (+usage--sequences))))))
    (cdr +summary--usage)))

(defun +summary--used (commands modes)
  "COMMANDS, those used most in MODES first; in all modes if MODES is nil."
  (let ((usage (+summary--usage)) (counts (make-hash-table :test #'eq)))
    (when usage
      (maphash (lambda (key count)
                 (when (or (null modes) (memq (car key) modes))
                   (cl-incf (gethash (cdr key) counts 0) count)))
               usage))
    (sort (copy-sequence commands)
          (lambda (a b)
            (let ((x (gethash a counts 0)) (y (gethash b counts 0)))
              (if (= x y) (string< (symbol-name a) (symbol-name b)) (> x y)))))))

(defun +summary--words (command strip)
  "A word or two for COMMAND from its name, without what matches the regexp STRIP."
  (let* ((name (symbol-name command))
         (name (if (and strip (string-match strip name)) (substring name (match-end 0)) name))
         (name (replace-regexp-in-string "\\`[+/-]+" "" name)))
    (if (string-empty-p name) (symbol-name command) (replace-regexp-in-string "[-/]+" " " name))))

(defvar +summary-dull
  "\\`\\(self-insert-command\\|digit-argument\\|negative-argument\\|universal-argument\\|ignore\\|undefined\\|newline\\|keyboard-quit\\|.*-mouse-.*\\|mouse-.*\\|.*--.*\\|evil-\\(next\\|previous\\|forward\\|backward\\)-.*\\|\\(next\\|previous\\)-line\\|scroll-\\(up\\|down\\)-command\\|\\(beginning\\|end\\)-of-buffer\\)\\'"
  "Commands a summary made from a prefix or a keymap leaves out.")

(defun +summary--by-prefix (regexp)
  "The commands whose names match REGEXP."
  (let (commands)
    (mapatoms (lambda (symbol)
                (when (and (commandp symbol) (string-match-p regexp (symbol-name symbol))
                           (not (string-suffix-p "-summary" (symbol-name symbol)))
                           (not (string-match-p +summary-dull (symbol-name symbol)))
                           (not (get symbol 'byte-obsolete-info)))
                  (push symbol commands))))
    commands))

(defun +summary--by-keymap (keymap)
  "The commands KEYMAP has keys for, its prefixes followed three deep."
  (let (commands)
    (cl-labels ((walk (map depth)
                  (map-keymap
                   (lambda (event binding)
                     (unless (memq event '(remap menu-bar tool-bar tab-bar))
                       (cond ((and (symbolp binding) (commandp binding))
                              (unless (string-match-p +summary-dull (symbol-name binding)) (cl-pushnew binding commands)))
                             ((and (keymapp binding) (< depth 3)) (walk binding (1+ depth))))))
                   map)))
      (when (keymapp keymap) (walk keymap 0)))
    commands))

(defun +summary--mode-strip (mode)
  "A regexp for the part of a command's name that only says it is of MODE."
  (let ((name (replace-regexp-in-string "\\(-ts\\)?-mode\\'" "" (symbol-name mode))))
    (concat "\\`\\+?" (regexp-quote (replace-regexp-in-string "\\`\\+" "" name)) "[/-]+")))

(defun +summary-items (name)
  "The commands of the summary NAME with their words: ((COMMAND . WORDS)...).
Those written down first, then those found by its prefix."
  (let* ((plist (alist-get name +summary-table))
         (items (cl-remove-if-not (lambda (item) (commandp (car item))) (plist-get plist :items)))
         (prefix (plist-get plist :prefix)))
    (append items
            (when prefix
              (mapcar (lambda (command) (cons command (+summary--words command prefix)))
                      (seq-take (+summary--used (cl-remove-if (lambda (command) (assq command items)) (+summary--by-prefix prefix))
                                                (plist-get plist :modes))
                                +summary-auto-most))))))

(defun +summary--here-p (name)
  "Non-nil if the summary NAME belongs to the current buffer."
  (let ((plist (alist-get name +summary-table)))
    (or (plist-get plist :always)
        (cl-some (lambda (mode) (or (derived-mode-p mode) (and (boundp mode) (symbol-value mode) (not (eq mode major-mode))
                                                               (memq mode minor-mode-list))))
                 (plist-get plist :modes)))))

(defun +summary-here ()
  "The summaries that belong to the current buffer, the nearest first.
A mode without one gets one made from its keymap."
  (let* ((names (cl-remove-if-not #'+summary--here-p (mapcar #'car +summary-table)))
         (names (sort names (lambda (a b) (> (or (plist-get (alist-get a +summary-table) :rank) 50)
                                             (or (plist-get (alist-get b +summary-table) :rank) 50))))))
    ;; Only what is written for this very kind of buffer stands for its mode.
    (if (cl-some (lambda (name) (let ((plist (alist-get name +summary-table)))
                                  (and (not (plist-get plist :always)) (>= (or (plist-get plist :rank) 50) 50))))
                 names)
        names
      (cons major-mode names))))

(defun +summary--entries (name)
  "What the summary NAME shows now: (TITLE (KEY WORDS COMMAND)...), KEY or nil.
NAME is one of `+summary-table', or else a major mode."
  (let* ((plist (alist-get name +summary-table))
         (here (if plist (+summary--here-p name) (eq name major-mode)))
         (maps (or (plist-get plist :maps)
                   (cl-loop for mode in (or (plist-get plist :modes) (list name))
                            collect (intern (format "%s-map" mode)))))
         (items (if plist (+summary-items name)
                  (let ((strip (+summary--mode-strip name)))
                    (mapcar (lambda (command) (cons command (+summary--words command strip)))
                            (seq-take (+summary--used (+summary--by-keymap (if here (current-local-map)
                                                                              (let ((map (intern (format "%s-map" name))))
                                                                                (and (boundp map) (symbol-value map)))))
                                                      (list name))
                                      +summary-auto-most))))))
    (cons (or (plist-get plist :title)
              (capitalize (replace-regexp-in-string "-" " " (replace-regexp-in-string "\\(-ts\\)?-mode\\'" "" (symbol-name name)))))
          (mapcar (lambda (item) (list (+summary-key (car item) maps here) (cdr item) (car item))) items))))

;;;; Showing

(defun +summary--line (title entries width &optional lines room start)
  "TITLE and as many of ENTRIES, those with a key, as fit.
There are LINES lines of WIDTH columns, one if nil; ROOM columns of the last
are kept free, and START of the first are taken.  A line ends between two
entries.  The value is (TEXT SHOWN LEFT): how many are in it, and how many
are not."
  (let ((text (propertize title 'face 'bold)) (column (+ (or start 0) (string-width title)))
        (line 1) (lines (or lines 1)) (shown 0) (left 0))
    (dolist (entry entries)
      (when (car entry)
        (let* ((piece (concat (propertize (car entry) 'face 'help-key-binding) " " (cadr entry)))
               (size (string-width piece))
               (fits (lambda (column line) (<= (+ column 3 size) (- width (if (= line lines) (or room 0) 0))))))
          (cond ((> left 0) (cl-incf left))
                ((funcall fits column line)
                 (setq text (concat text (if (= shown 0) "  " (propertize " · " 'face 'shadow)) piece)
                       column (+ column 3 size) shown (1+ shown)))
                ((and (< line lines) (funcall fits 0 (1+ line)))
                 (setq text (concat text "\n" piece) column size line (1+ line) shown (1+ shown)))
                (t (cl-incf left))))))
    (list text shown left)))

(defvar +summary--last nil "(NAME . BUFFER) of the summary shown last, for asking again.")

(defun +summary--again-p (name)
  "Non-nil if the summary NAME was shown just before, by the command before."
  (and (equal +summary--last (cons name (current-buffer)))
       (symbolp last-command)
       (or (eq last-command '+summary) (string-suffix-p "-summary" (symbol-name last-command)))))

(defun +summary-show (name)
  "Show the summary NAME in the echo area; asked again at once: all, in a buffer."
  (if (+summary--again-p name)
      (+summary/all (list name))
    (pcase-let* ((`(,title . ,entries) (+summary--entries name))
                 (again (or (and (symbolp this-command) (commandp this-command) (+summary-key this-command nil t))
                            (+summary-key '+summary nil t) "again"))
                 (`(,line ,shown ,left)
                  (+summary--line title entries (max 40 (1- (frame-width))) +summary-lines (+ 14 (string-width again))
                                  ;; In a prompt it comes after what is typed.
                                  (and (minibufferp) (min 60 (+ 2 (save-excursion (goto-char (point-max)) (current-column))))))))
      (setq +summary--last (cons name (current-buffer)))
      (let ((message-log-max nil))
        (if (= shown 0)
            (message "%s: no keys here.  %s again lists its %d command%s" (propertize title 'face 'bold) again
                     (length entries) (if (= 1 (length entries)) "" "s"))
          (message "%s%s" line
                   (propertize (format "   %s%s: all" (if (> left 0) (format "+%d, " left) "") again) 'face 'shadow)))))))

;;;###autoload
(defun +summary ()
  "Show the keys that matter where you are, in the echo area.
That is the summary of the nearest thing: a mode laid over the buffer, the
buffer's own mode, or else its keymap.  Asked again at once: every summary
that belongs here, whole, in a buffer."
  (interactive)
  (let ((names (+summary-here)))
    (if (+summary--again-p (car names))
        (+summary/all names)
      (+summary-show (car names)))))

(define-derived-mode +summary-mode special-mode "Summary"
  "The summaries that belong to a buffer, whole."
  (setq truncate-lines t))

(defun +summary/all (names)
  "Show the summaries NAMES whole in a buffer: every command, with or without key."
  (interactive (list (+summary-here)))
  (let* ((sections (mapcar #'+summary--entries names))
         (buffer (get-buffer-create "*summary*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (+summary-mode)
        (dolist (section sections)
          (let* ((entries (cdr section))
                 (width (min 16 (cl-loop for entry in entries maximize (string-width (or (car entry) "M-x")))))
                 (words (min 36 (cl-loop for entry in entries maximize (string-width (cadr entry))))))
            (insert (propertize (car section) 'face '(:inherit bold :height 1.15)) "\n")
            (dolist (entry (append (cl-remove-if-not #'car entries) (cl-remove-if #'car entries)))
              (insert "  "
                      (if (car entry) (propertize (car entry) 'face 'help-key-binding) (propertize "M-x" 'face 'shadow))
                      (make-string (max 1 (- (+ 2 width) (string-width (or (car entry) "M-x")))) ?\s)
                      (truncate-string-to-width (cadr entry) words nil ?\s "…")
                      "  ")
              (insert-text-button (symbol-name (nth 2 entry)) 'face 'shadow 'follow-link t
                                  'help-echo "What this command does"
                                  'action (let ((command (nth 2 entry)))
                                            (lambda (_) (if (fboundp 'helpful-callable) (helpful-callable command)
                                                          (describe-function command)))))
              (insert "\n"))
            (insert "\n")))
        (goto-char (point-min))))
    (setq +summary--last nil)
    (pop-to-buffer buffer)))

;;;###autoload
(defun +summary/of (name)
  "Show the summary NAME, chosen by its title."
  (interactive
   (let* ((choices (mapcar (lambda (entry) (cons (format "%s  (%s)" (plist-get (cdr entry) :title) (+summary-command (car entry))) (car entry)))
                           +summary-table)))
     (list (cdr (assoc (completing-read "Summary of: " choices nil t) choices)))))
  (+summary/all (list name)))

;;;; The summaries written down

(+summary-define 'org "Org"
  :modes '(org-mode) :maps '(org-mode-map evil-org-mode-map)
  :items '((org-cycle . "fold") (org-shifttab . "fold all") (org-todo . "state") (org-ctrl-c-ctrl-c . "do what fits")
           (+org/insert-item-below . "item below") (org-insert-heading-respect-content . "heading")
           (org-metaleft . "promote") (org-metaright . "demote") (org-metaup . "move up") (org-metadown . "move down")
           (org-schedule . "schedule") (org-deadline . "deadline") (org-set-tags-command . "tags")
           (org-priority . "priority") (org-refile . "refile") (org-archive-subtree . "archive")
           (org-insert-link . "link") (org-open-at-point . "open link") (org-store-link . "store link")
           (consult-org-heading . "to a heading") (org-narrow-to-subtree . "narrow") (widen . "widen")
           (org-edit-special . "edit block") (org-export-dispatch . "export") (org-sparse-tree . "sparse tree")
           (org-clock-in . "clock in") (org-clock-out . "clock out") (org-capture . "capture") (org-agenda . "agenda")
           (org-toggle-checkbox . "checkbox") (org-set-property . "property") (org-time-stamp . "date")
           (org-babel-execute-src-block . "run block") (org-table-align . "align table") (org-sort . "sort")))

(+summary-define 'org-agenda "Agenda"
  :modes '(org-agenda-mode) :maps '(org-agenda-mode-map evil-org-agenda-mode-map)
  :items '((org-agenda-switch-to . "open") (org-agenda-goto . "show") (org-agenda-todo . "state")
           (org-agenda-schedule . "schedule") (org-agenda-deadline . "deadline") (org-agenda-set-tags . "tags")
           (org-agenda-priority . "priority") (org-agenda-refile . "refile") (org-agenda-archive . "archive")
           (org-agenda-later . "later") (org-agenda-earlier . "earlier") (org-agenda-day-view . "day")
           (org-agenda-week-view . "week") (org-agenda-goto-today . "today") (org-agenda-filter . "filter")
           (org-agenda-bulk-mark . "mark") (org-agenda-bulk-action . "act on marked") (org-agenda-clock-in . "clock in")
           (org-agenda-redo . "refresh") (org-agenda-quit . "quit")))

(+summary-define 'magit "Magit"
  :modes '(magit-mode) :maps '(magit-mode-map magit-status-mode-map)
  :items '((magit-section-toggle . "fold") (magit-stage . "stage") (magit-unstage . "unstage") (magit-discard . "discard")
           (magit-commit . "commit") (magit-push . "push") (magit-pull . "pull") (magit-fetch . "fetch")
           (magit-branch . "branch") (magit-log . "log") (magit-diff . "diff") (magit-stash . "stash")
           (magit-rebase . "rebase") (magit-merge . "merge") (magit-reset . "reset") (magit-revert . "revert")
           (magit-cherry-pick . "cherry-pick") (magit-tag . "tag") (magit-visit-thing . "visit") (magit-refresh . "refresh")
           (forge-dispatch . "forge") (magit-dispatch . "all commands") (+magit/quit . "quit") (magit-status . "status")
           (magit-blame . "blame") (magit-file-dispatch . "this file")))

(+summary-define 'dired "Dired"
  :modes '(dired-mode) :maps '(dired-mode-map dirvish-mode-map)
  :items '((dired-find-file . "open") (dired-up-directory . "up") (dired-mark . "mark") (dired-unmark . "unmark")
           (dired-toggle-marks . "toggle marks") (dired-flag-file-deletion . "flag") (dired-do-flagged-delete . "delete flagged")
           (dired-do-delete . "delete") (dired-do-rename . "rename, move") (dired-do-copy . "copy")
           (dired-create-directory . "new folder") (dired-create-empty-file . "new file")
           (wdired-change-to-wdired-mode . "edit names") (dired-do-shell-command . "shell command")
           (dired-sort-toggle-or-edit . "sort") (dired-hide-details-mode . "details") (dired-omit-mode . "hidden files")
           (dired-do-chmod . "mode") (dired-do-compress . "compress") (dirvish-dispatch . "all commands")
           (dirvish-quick-access . "places") (dirvish-history-jump . "history") (dirvish-subtree-toggle . "subtree")
           (revert-buffer . "refresh") (dirvish-quit . "quit") (quit-window . "quit")))

(+summary-define 'vertico "The prompt"
  :modes '(minibuffer-mode) :maps '(vertico-map minibuffer-local-map) :rank 90
  :items '((vertico-next . "next") (vertico-previous . "previous") (vertico-exit . "take") (vertico-exit-input . "take what is typed")
           (vertico-insert . "complete") (vertico-directory-delete-word . "folder up") (embark-act . "act on it")
           (embark-export . "to a buffer") (embark-collect . "collect") (+vertico/embark-preview . "preview")
           (marginalia-cycle . "more or less detail") (previous-history-element . "older input")
           (next-history-element . "newer input") (consult-history . "history") (vertico-scroll-up . "page down")
           (vertico-scroll-down . "page up") (vertico-quick-exit . "pick by letter") (vertico-save . "copy")
           (abort-recursive-edit . "cancel") (doom/escape . "cancel")))

(+summary-define 'corfu "Completion"
  :modes '(corfu-mode) :maps '(corfu-map corfu-mode-map) :rank 30
  :items '((completion-at-point . "complete") (+completion/dwim . "by what is here") (corfu-next . "next") (corfu-previous . "previous")
           (corfu-insert . "take") (corfu-complete . "complete") (+corfu/dismiss . "dismiss") (corfu-quit . "quit")
           (corfu-info-documentation . "docs") (corfu-info-location . "source") (+corfu/move-to-minibuffer . "to the prompt")
           (corfu-insert-separator . "separator") (corfu-popupinfo-toggle . "docs beside")))

;; Info has a summary of its own under this name, as dired has.
(+summary-define 'Info "Info"
  :modes '(Info-mode) :maps '(Info-mode-map)
  :items '((Info-follow-nearest-node . "follow") (Info-history-back . "back") (Info-history-forward . "forward")
           (Info-next . "next") (Info-prev . "previous") (Info-up . "up") (Info-forward-node . "on")
           (Info-backward-node . "back in order") (Info-menu . "menu item") (Info-index . "index") (Info-search . "search")
           (Info-goto-node . "to a node") (Info-toc . "contents") (Info-directory . "all manuals")
           (Info-top-node . "top") (Info-follow-reference . "reference") (Info-copy-current-node-name . "copy name")
           (quit-window . "quit")))

(+summary-define 'help "Help"
  :modes '(helpful-mode help-mode apropos-mode) :maps '(helpful-mode-map help-mode-map)
  :items '((push-button . "follow") (helpful-visit-reference . "follow") (help-go-back . "back") (help-go-forward . "forward")
           (helpful-update . "refresh") (helpful-callable . "a function") (helpful-variable . "a variable")
           (helpful-key . "a key") (helpful-at-point . "thing at point") (help-view-source . "source")
           (help-customize . "customize") (+lookup/documentation . "docs") (forward-button . "next link")
           (backward-button . "previous link") (quit-window . "quit")))

(+summary-define 'eww "Eww"
  :modes '(eww-mode) :maps '(eww-mode-map)
  :items '((eww . "address") (eww-follow-link . "follow") (eww-back-url . "back") (eww-forward-url . "forward")
           (eww-reload . "reload") (eww-readable . "text only") (shr-next-link . "next link") (shr-previous-link . "previous link")
           (eww-copy-page-url . "copy address") (eww-browse-with-external-browser . "in the browser")
           (eww-add-bookmark . "bookmark") (eww-list-bookmarks . "bookmarks") (eww-list-histories . "history")
           (eww-download . "download") (eww-view-source . "source") (eww-toggle-images . "images") (quit-window . "quit")))

(+summary-define 'ibuffer "Ibuffer"
  :modes '(ibuffer-mode) :maps '(ibuffer-mode-map)
  :items '((ibuffer-visit-buffer . "open") (ibuffer-mark-forward . "mark") (ibuffer-unmark-forward . "unmark")
           (ibuffer-mark-for-delete . "flag") (ibuffer-do-kill-on-deletion-marks . "kill flagged") (ibuffer-do-delete . "kill marked")
           (ibuffer-do-save . "save marked") (ibuffer-filter-by-mode . "only a mode") (ibuffer-filter-by-name . "only a name")
           (ibuffer-filter-disable . "no filter") (ibuffer-toggle-sorting-mode . "sort") (ibuffer-do-sort-by-recency . "by recency")
           (ibuffer-update . "refresh") (quit-window . "quit")))

(+summary-define 'proced "Processes"
  :modes '(proced-mode) :maps '(proced-mode-map) :prefix "\\`\\+?proced[/-]"
  :items '((proced-send-signal . "signal") (proced-mark . "mark") (proced-unmark . "unmark") (proced-filter-interactive . "filter")
           (proced-sort-interactive . "sort") (proced-toggle-tree . "tree") (proced-refine . "like this one")
           (proced-omit-processes . "hide") (proced-toggle-auto-update . "auto update") (proced-update . "refresh")
           (quit-window . "quit")))

(+summary-define 'markdown "Markdown"
  :modes '(markdown-mode) :maps '(markdown-mode-map evil-markdown-mode-map)
  :items '((markdown-cycle . "fold") (markdown-shifttab . "fold all") (markdown-insert-link . "link") (markdown-follow-thing-at-point . "follow")
           (markdown-insert-bold . "bold") (markdown-insert-italic . "italic") (markdown-insert-code . "code")
           (markdown-insert-gfm-code-block . "code block") (markdown-insert-header-dwim . "heading")
           (markdown-promote . "promote") (markdown-demote . "demote") (markdown-move-up . "move up") (markdown-move-down . "move down")
           (markdown-toggle-markup-hiding . "hide markup") (markdown-preview . "preview") (markdown-toc-generate-or-refresh-toc . "contents")
           (markdown-insert-table . "table") (markdown-do . "do what fits")))

(+summary-define 'elisp "Emacs Lisp"
  :modes '(emacs-lisp-mode lisp-interaction-mode) :maps '(emacs-lisp-mode-map)
  :items '((eval-last-sexp . "eval before point") (eval-defun . "eval this form") (+eval/buffer . "eval buffer")
           (+eval/region . "eval region") (+eval:region . "eval") (+eval/buffer-or-region . "eval") (pp-eval-last-sexp . "eval, pretty")
           (+emacs-lisp/open-repl . "repl") (macrostep-expand . "expand macro") (+lookup/definition . "definition")
           (+lookup/references . "references") (+lookup/documentation . "docs") (helpful-at-point . "help here")
           (edebug-defun . "debug this") (ert . "tests") (elisp-autofmt-buffer . "format") (find-function . "find function")
           (checkdoc . "check docs")))

(+summary-define 'code "Code"
  :modes '(prog-mode) :maps '(prog-mode-map eglot-mode-map) :rank 40
  :items '((+lookup/definition . "definition") (+lookup/references . "references") (+lookup/documentation . "docs")
           (+lookup/implementations . "implementations") (+lookup/type-definition . "type") (eglot-rename . "rename")
           (eglot-code-actions . "actions") (+format/dwim . "format") (apheleia-format-buffer . "format")
           (comment-line . "comment") (evilnc-comment-operator . "comment") (consult-imenu . "to a symbol") (consult-flymake . "problems")
           (+default/diagnostics . "problems") (flycheck-next-error . "next problem") (flycheck-previous-error . "previous problem")
           (next-error . "next problem") (previous-error . "previous problem") (+fold/toggle . "fold") (+eval/buffer-or-region . "run")
           (+default/compile . "compile") (projectile-test-project . "test") (xref-go-back . "back") (expreg-expand . "grow selection")
           (+suggest/accept-force . "take suggestion") (+suggest/next . "next suggestion")))

(+summary-define 'agent-shell "Agent shell"
  :modes '(agent-shell-mode) :maps '(agent-shell-mode-map) :prefix "\\`agent-shell-"
  :items '((comint-send-input . "send") (agent-shell-prompt-compose . "compose") (agent-shell-prompt-queue . "queue")
           (agent-shell-interrupt . "interrupt") (agent-shell-quote-region . "quote region") (agent-shell-next-item . "next item")
           (agent-shell-previous-item . "previous item") (agent-shell-ui-toggle-fragment . "fold") (agent-shell-set-session-model . "model")
           (agent-shell-set-session-mode . "mode") (agent-shell-cycle-session-mode . "next mode")
           (agent-shell-set-session-thought-level . "effort") (agent-shell-open-transcript . "transcript") (agent-shell-fork . "fork")
           (agent-shell-other-buffer . "other buffer") (agent-shell-yank-dwim . "paste, images too") (comint-previous-input . "older prompt")
           (comint-next-input . "newer prompt") (agent-shell-restart . "restart") (+agent/transient . "all commands")))

(+summary-define 'vellumory "Vellumory"
  :modes '(vellumory-mode) :maps '(vellumory-mode-map) :prefix "\\`\\+?vellumory-"
  :items '((vellumory-next-page . "next page") (vellumory-previous-page . "previous page") (vellumory-goto-page . "to a page")
           (vellumory-outline . "outline") (vellumory-consult-heading . "to a heading") (vellumory-consult-line . "search lines")
           (vellumory-occur . "all matches") (vellumory-fit-width . "fit width") (vellumory-fit-page . "fit page")
           (vellumory-highlight . "highlight") (vellumory-add-note . "note") (vellumory-annotations . "annotations")
           (vellumory-copy-selection . "copy") (vellumory-follow-link . "follow link") (vellumory-history-back . "back")
           (vellumory-history-forward . "forward") (vellumory-night-mode . "night") (vellumory-cycle-theme . "theme")
           (vellumory-cycle-spread . "two pages") (vellumory-toggle-book-view . "book view")
           (vellumory-sidebar-toggle . "sidebar") (vellumory-dispatch . "all commands") (quit-window . "quit")))

(+summary-define 'familiar "Familiar"
  :modes '(familiar-ask-mode) :maps '(familiar-ask-mode-map) :prefix "\\`familiar-"
  :items '((familiar-ask . "ask") (familiar-ask-send-follow-up . "follow up") (familiar-ask-apply . "apply") (familiar-ask-copy-answer . "copy answer")
           (familiar-ask-next-prompt . "next question") (familiar-ask-previous-prompt . "previous question")
           (familiar-ask-prompt-model . "model") (familiar-ask-prompt-effort . "effort") (familiar-ask-visit-origin . "where it was asked")
           (familiar-ask-export . "export") (familiar-ask-abort . "stop") (familiar-conversation-menu . "all commands")))

(+summary-define 'terminal "Terminal"
  :modes '(ghostel-mode vterm-mode) :maps '(ghostel-mode-map vterm-mode-map) :prefix "\\`\\(ghostel\\|vterm\\)-[a-z]"
  :items '((ghostel-copy-mode . "copy mode") (vterm-copy-mode . "copy mode") (ghostel-paste . "paste") (ghostel-yank . "paste")
           (vterm-yank . "paste") (ghostel-previous-prompt . "previous prompt") (ghostel-next-prompt . "next prompt")
           (vterm-previous-prompt . "previous prompt") (vterm-next-prompt . "next prompt") (ghostel-clear-scrollback . "clear")
           (vterm-clear-scrollback . "clear") (ghostel-send-next-key . "send next key as it is") (vterm-send-next-key . "send next key as it is")
           (ghostel-next-hyperlink . "next link") (+ghostel/toggle . "toggle") (+vterm/toggle . "toggle")))

(+summary-define 'strata "Strata"
  :modes '(strata-list-mode strata-timeline-mode) :maps '(strata-timeline-mode-map strata-list-mode-map)
  :items '((strata-timeline-next . "older") (strata-timeline-previous . "newer") (strata-next-place . "next place") (strata-previous-place . "previous place")
           (strata-go . "go there") (strata-menu-take-back . "take back") (strata-take-back . "take back") (strata-take-back-place . "only this place")
           (strata-take-back-section . "only this section") (strata-mark . "mark") (strata-diff . "diff") (strata-as-it-was . "as it was")
           (strata-time-machine . "time machine") (strata-timeline-filter . "whose turns") (strata-timeline-search . "with words")
           (strata-everywhere . "all documents") (strata-more . "further back") (strata-timeline-zoom . "cards or lines")
           (strata-help . "menu") (strata-menu . "menu") (strata-quit . "quit")))

(+summary-define 'horizon "Horizon"
  :modes '(horizon-ui-view-mode)
  :maps '(horizon-session-mode-map horizon-home-mode-map horizon-ui-view-mode-map)
  :items '((horizon-ui-next . "next part") (horizon-ui-down . "next place")
           (horizon-ui-activate . "do it") (horizon-ui-menu . "menu") (horizon-ui-dispatch . "all keys")
           (horizon-session-continue . "check, continue") (horizon-session-hint . "hint")
           (horizon-session-skip . "skip") (horizon-ask . "ask about this")
           (horizon-new-course . "new course") (horizon-session-review . "review")
           (horizon . "home") (horizon-again . "draw again")))

(+summary-define 'strata-machine "Time machine"
  :modes '(strata-machine-mode strata-machine-folder-mode) :maps '(strata-machine-mode-map strata-machine-folder-mode-map) :rank 80
  :items '((strata-machine-older . "turn before") (strata-machine-newer . "next turn") (strata-machine-older-edit . "edit back")
           (strata-machine-newer-edit . "edit on") (strata-machine-day-back . "day back") (strata-machine-day-forward . "day on")
           (strata-machine-to-time . "a time") (strata-machine-search . "when a text came") (strata-machine-place . "what changed")
           (strata-machine-restore . "bring back") (strata-machine-restore-section . "bring section back") (strata-machine-diff . "diff")
           (strata-machine-mark . "mark") (strata-machine-play . "play") (strata-machine-here-now . "this place now")
           (strata-machine-folder . "the folder then") (strata-machine-folder-open . "open") (strata-machine-folder-restore . "bring back")
           (strata-machine-folder-diff . "diff") (strata-machine-folder-day-back . "day back") (strata-machine-folder-to-time . "a time")
           (strata-machine-menu . "menu") (strata-machine-quit . "quit")))

(+summary-define 'analytics "Analytics"
  :modes '(+analytics-keys-mode) :maps '(+analytics-keys-mode-map) :rank 70 :prefix "\\`\\+analytics/"
  :items '((+analytics/range . "days") (+analytics/scope . "scope") (+analytics/refresh . "refresh") (+analytics/open . "open")
           (+analytics/ask . "ask about it") (+analytics/export . "export") (+analytics/menu . "all pages") (+analytics/close . "close")))

;; What is the same everywhere.

(+summary-define 'evil "Evil"
  :always t :rank 5 :maps '(evil-normal-state-map evil-motion-state-map)
  :items '((evil-ex . "command line") (evil-ex-search-forward . "search") (evil-ex-search-next . "next match")
           (evil-visual-char . "select") (evil-visual-line . "select lines") (evil-visual-block . "select block")
           (evil-yank . "copy") (evil-paste-after . "paste") (evil-delete . "delete") (evil-change . "change")
           (evil-undo . "undo") (evil-redo . "redo") (evil-repeat . "again") (evil-jump-item . "matching bracket")
           (evil-jump-backward . "back") (evil-jump-forward . "forward") (evil-record-macro . "record macro")
           (evil-execute-macro . "run macro") (evil-snipe-s . "to two letters") (evilnc-comment-operator . "comment")
           (evil-surround-region . "surround") (evil-goto-definition . "definition") (+lookup/definition . "definition")
           (evil-join . "join lines") (evil-indent . "indent") (evil-set-marker . "set mark") (evil-goto-mark . "to mark")))

(+summary-define 'window "Windows"
  :always t :rank 4 :maps '(evil-window-map)
  :items '((evil-window-vsplit . "split right") (evil-window-split . "split below") (evil-window-delete . "close")
           (+workspace/close-window-or-workspace . "close") (delete-other-windows . "only this") (doom/window-maximize-buffer . "maximize")
           (evil-window-left . "left") (evil-window-right . "right") (evil-window-up . "up") (evil-window-down . "down")
           (evil-window-next . "next") (other-window . "other") (ace-window . "pick") (+evil/window-move-left . "move left")
           (+evil/window-move-right . "move right") (evil-window-exchange . "swap") (balance-windows . "equal sizes")
           (winner-undo . "layout before") (winner-redo . "layout after") (+popup/toggle . "popup") (+popup/raise . "popup to window")))

(+summary-define 'workspace "Workspaces"
  :always t :rank 3 :prefix "\\`\\+workspace/"
  :items '((+workspace/switch-to . "switch") (+workspace/new . "new") (+workspace/new-named . "new, named") (+workspace/display . "show")
           (+workspace/switch-left . "left") (+workspace/switch-right . "right") (+workspace/other . "last") (+workspace/rename . "rename")
           (+workspace/kill . "delete") (+workspace/delete . "delete") (+workspace/save . "save") (+workspace/load . "load")))

(+summary-define 'buffer "Buffers and files"
  :always t :rank 2
  :items '((find-file . "open file") (projectile-find-file . "file in project") (consult-recent-file . "recent") (save-buffer . "save")
           (consult-buffer . "switch") (+vertico/switch-workspace-buffer . "switch, here") (previous-buffer . "previous")
           (next-buffer . "next") (evil-switch-to-windows-last-buffer . "last") (kill-current-buffer . "kill") (revert-buffer . "reread")
           (doom/sudo-this-file . "as root") (doom/copy-this-file . "copy file") (doom/move-this-file . "move file")
           (doom/delete-this-file . "delete file") (+default/yank-buffer-path . "copy path") (ibuffer . "all buffers")
           (projectile-switch-project . "project") (dired-jump . "its folder") (doom/open-scratch-buffer . "scratch")))

(+summary-define 'search "Search"
  :always t :rank 1
  :items '((+default/search-buffer . "this buffer") (+default/search-project . "project") (+default/search-other-project . "another project")
           (+default/search-cwd . "this folder") (+default/search-project-for-symbol-at-point . "symbol in project")
           (consult-imenu . "symbols") (consult-outline . "headings") (+lookup/online . "the web") (+lookup/dictionary-definition . "dictionary")
           (consult-info . "manuals") (+discover/anything . "everything") (evil-ex-search-word-forward . "word at point")
           (consult-locate . "locate") (+default/find-file-under-here . "file below") (consult-mark . "marks") (evil-show-jumps . "jumps")))

;;;; A summary for each file of this configuration

(defvar +summary-own-directory (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Where the files of this configuration are: each +NAME.el gets a summary.")

(defun +summary-define-own ()
  "Give every file +NAME.el of this configuration the summary +NAME.
It has the file's own commands, +NAME/... and +NAME-..., those used most
first.  A name that has a summary already keeps it."
  (dolist (file (directory-files +summary-own-directory nil "\\`\\+[a-z0-9-]+\\.el\\'"))
    (let* ((base (file-name-sans-extension file)) (name (intern base)))
      (unless (or (assq name +summary-table) (equal base "+summary"))
        (+summary-define name (capitalize (replace-regexp-in-string "-" " " (substring base 1)))
          ;; Below a mode's own summary and below its keymap.
          :rank 20
          :modes (cl-loop for suffix in '("-mode" "-report-mode" "-view-mode" "-dashboard-mode")
                          collect (intern (concat base suffix)))
          :prefix (concat "\\`" (regexp-quote base) "\\(?:[/:-]\\|\\'\\)"))))))

(+summary-define-own)

;;;; Keys

(defun +summary-bind ()
  "Bind `+summary' to g? in Evil's normal and motion state, and SPC h ,."
  (when (boundp 'evil-normal-state-map)
    (define-key (symbol-value 'evil-normal-state-map) "g?" #'+summary)
    (define-key (symbol-value 'evil-motion-state-map) "g?" #'+summary))
  (when (boundp 'help-map) (define-key help-map "," #'+summary))
  (when (boundp 'minibuffer-local-map) (define-key minibuffer-local-map (kbd "M-?") #'+summary)))

(if (featurep 'evil) (+summary-bind) (with-eval-after-load 'evil (+summary-bind)))

(with-eval-after-load '+discover
  (when (fboundp 'transient-append-suffix)
    (ignore-errors
      (transient-append-suffix '+discover/menu '(0 1 -1) '("," "The keys that matter here" +summary)))))

(provide '+summary)
;;; +summary.el ends here
