;;; lisp/+analytics.el --- One set of keys for every analytics page -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; The analytics pages (how Emacs is used, mobile data, prompts, familiar's
;; requests, a CLAUDE.md) grew one by one, each with keys of its own.  Here
;; they become one thing with eleven pages, the first (0) being the overview
;; of the others:
;;
;;   - The same key means the same on every page:
;;
;;       RET  open what is at point       r    range of time
;;       s    scope (which data)          f    another file
;;       e    export                      a    ask an agent about the figures
;;       g r  refresh (g without evil)    q    close
;;       0-9 -  the other pages           ?    every key of this page
;;
;;     A page that has no range says so; it does not do something else.
;;     What only one page can do has a capital or a key of its own there
;;     (CLAUDE.md: A apply, x dismiss, U bring back, R review).
;;
;;   - The line at the top of the window names the pages and the keys that
;;     work on this one; it stays while the page scrolls.  All of it can be
;;     clicked: a click does what the key does.
;;
;;   - `?' opens a menu with every key of the page.  `SPC o l $' (M-x
;;     +analytics) opens the page you were on last.
;;
;;   - A page has one name, +THING/analytics, as a menu is +THING/menu:
;;     +usage/analytics, +datapass/analytics, +prompt/analytics,
;;     +familiar/analytics, +claude-md/analytics, +perf/analytics,
;;     +prose/analytics, +session/analytics, +vault/analytics,
;;     +strata/analytics and +overview/analytics for all of them.  M-x analytics lists them
;;     all, M-x usage analytics finds one.  By whichever way a page is
;;     opened (its name, a key 0-9, the menu, M-x +analytics/go), it
;;     behaves the same: in this window when you are on a page, and
;;     remembered as the page `+analytics' opens next.  +analytics/ is for
;;     what belongs to all pages: the verbs (+analytics/range, …),
;;     +analytics/menu and +analytics/go; no page is called so.
;;     familiar's page is `familiar-analytics' in its package, where a `+'
;;     would be wrong; +familiar/analytics is its name here.
;;
;; A page is described once, in `+analytics-pages'; keys, the top line and
;; the menu come from there.  A new page: add it to the list.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function evil-define-key* "ext:evil-core" (state keymap key def &rest bindings))
(declare-function evil-normalize-keymaps "ext:evil-core" (&optional state))
(declare-function transient-parse-suffixes "ext:transient" (prefix suffixes))
(declare-function transient-setup "ext:transient" (&optional name layout edit &rest params))
(declare-function +analytics-ask "+analytics-ask" (&rest args))
(declare-function +analytics-export "+analytics-export" (format file))

;; Known when this file is compiled too: the commands are made from them.
(eval-and-compile
(defconst +analytics-verbs
  '((:act     "RET" "open"    "Open what is at point")
    (:range   "r"   "range"   "Range of time")
    (:scope   "s"   "scope"   "Scope: which data")
    (:file    "f"   "file"    "Another file")
    (:export  "e"   "export"  "Export")
    (:ask     "a"   "ask"     "Ask an agent about the figures")
    (:refresh "g r" "refresh" "Refresh"))
  "What every page may be able to do: (VERB KEY WORD DESCRIPTION)."))

(eval-and-compile
(defconst +analytics-pages
  '((overview
     :key "0" :name "Overview" :what "all pages at a glance, and what stands out"
     :command +overview/analytics :mode +overview-mode
     :act +overview-open :range +overview-range :refresh +overview-refresh
     :tables +overview-tables
     :more (("x" "Dismiss the suggestion (here only)" +analytics-suggest/dismiss "dismiss")
            ("U" "Bring back the dismissed" +analytics-suggest/undismiss)
            ("n" "Next suggestion" +analytics-suggest/next)
            ("p" "Previous suggestion" +analytics-suggest/previous)))
    (usage
     :key "1" :name "Usage" :what "how you use Emacs, and what you do outside it"
     :command +usage/analytics :mode +usage-analytics-mode
     :act +usage-analytics/open
     :range +usage-analytics-range :refresh +usage-analytics-refresh :ask +usage/ask
     :tables +analytics-export-usage-tables
     :more (("b" "In Emacs, or outside it: shell, desktop, browser, agents" +usage-analytics-switch "in/outside")
            ("x" "Dismiss the suggestion" +usage-analytics/dismiss "dismiss")
            ("U" "Bring back the dismissed" +usage-analytics/undismiss)
            ("n" "Next suggestion" +usage-analytics/next-suggestion)
            ("p" "Previous suggestion" +usage-analytics/previous-suggestion)
            ("S" "Suggestions across all tools" +usage/suggest-everywhere "suggest")))
    (datapass
     :key "2" :name "Data" :what "mobile data"
     :command +datapass/analytics :mode +datapass-analytics-mode
     :range +datapass-analytics--range :refresh +datapass-analytics-refresh
     :tables +analytics-export-datapass-tables :ask +datapass-analytics--ai-analyze)
    (prompts
     :key "3" :name "Prompts" :what "what you ask and what it costs"
     :command +prompt/analytics :mode +prompt-analytics-mode
     :act +prompt-analytics-act
     :range +prompt-analytics--range :scope +prompt-analytics-scope
     :refresh +prompt-analytics-refresh
     :tables +analytics-export-prompts-tables :ask +prompt-analytics--ai-ask
     :more (("b" "Your sessions, or the requests from Emacs" +prompt-analytics-switch "sessions/requests")
            ("T" "One tip for your prompts, from a model" +prompt/tip "tip")
            ("x" "Dismiss the suggestion" +analytics-suggest/dismiss "dismiss")
            ("U" "Bring back the dismissed" +analytics-suggest/undismiss)
            ("n" "Next suggestion" +analytics-suggest/next)
            ("p" "Previous suggestion" +analytics-suggest/previous)))
    (familiar
     :key "4" :name "familiar" :what "familiar's requests"
     :command familiar-analytics :mode familiar-analytics-mode
     :act familiar-analytics-visit :range familiar-analytics-range :scope familiar-analytics-scope
     :refresh familiar-analytics-refresh :tables +analytics-export-familiar-tables)
    (claude-md
     :key "5" :name "CLAUDE.md" :what "an instruction file beside your sessions"
     :command +claude-md/analytics :mode +claude-md-mode
     :act +claude-md/act :scope +claude-md/scope :file +claude-md/other-file
     :tables +analytics-export-claude-md-tables :ask +claude-md/ask :refresh +claude-md/refresh
     :more (("A" "Apply the suggestion" +claude-md/apply "apply")
            ("x" "Dismiss it" +claude-md/dismiss "dismiss")
            ("U" "Bring back the dismissed" +claude-md/undismiss)
            ("R" "Ask a model to review" +claude-md/review "review")
            ("n" "Next suggestion" +claude-md/next-suggestion)
            ("p" "Previous suggestion" +claude-md/previous-suggestion)
            ("TAB" "Next section" +claude-md/next-section)))
    (perf
     :key "6" :name "Emacs" :what "how Emacs itself is doing"
     :command +perf/analytics :mode +perf-analytics-mode
     :act +perf-analytics/open :refresh +perf-analytics-refresh :ask +perf-analytics/ask
     :tables +analytics-export-perf-tables
     :more (("m" "Watch memory, buffers and timers (or stop)" +perf-analytics/watch "watch")
            ("x" "Dismiss the suggestion" +perf-analytics/dismiss "dismiss")
            ("U" "Bring back the dismissed" +perf-analytics/undismiss)
            ("n" "Next suggestion" +perf-analytics/next-suggestion)
            ("p" "Previous suggestion" +perf-analytics/previous-suggestion)
            ("L" "Typing lags: measure 30 s, an agent looks" +perf-analytics/measure-lag)
            ("P" "Emacs is slow: profile 30 s, an agent looks" +perf-analytics/profile)))
    (prose
     :key "7" :name "Prose" :what "how a text, or everything you wrote, reads"
     :command +prose/analytics :mode +prose-analytics-mode
     :act +analytics-suggest/open :range +prose-analytics-range :scope +prose-analytics-scope
     :file +prose-analytics-file :refresh +prose-analytics-refresh :ask +prose-analytics-ask
     :tables +analytics-export-prose-tables
     :more (("x" "Dismiss the suggestion" +analytics-suggest/dismiss "dismiss")
            ("U" "Bring back the dismissed" +analytics-suggest/undismiss)
            ("n" "Next suggestion" +analytics-suggest/next)
            ("p" "Previous suggestion" +analytics-suggest/previous)
            ("T" "One tip for your writing, from a model" +prose/tip "tip")
            ("c" "Check the files that changed" +prose-analytics-check)
            ("K" "Stop that check" +prose-index-stop)))
    (session
     :key "8" :name "Session" :what "one agent session: your prompts and what they set off"
     :command +session/analytics :mode +session-analytics-mode
     :act +analytics-suggest/open :scope +session-analytics-scope
     :refresh +session-analytics-refresh :ask +session-analytics-ask
     :tables +analytics-export-session-tables
     :more (("w" "How to word the prompt at point better" +session-analytics-reword "reword")
            ("x" "Dismiss the suggestion" +analytics-suggest/dismiss "dismiss")
            ("U" "Bring back the dismissed" +analytics-suggest/undismiss)
            ("n" "Next suggestion" +analytics-suggest/next)
            ("p" "Previous suggestion" +analytics-suggest/previous)
            ("T" "One tip on prompting, from a model" +session/tip "tip")))
    (vault
     :key "9" :name "Vault" :what "how much of what your notes need is in the vault"
     :command +vault/analytics :mode +vault-contained-mode
     :act +analytics-suggest/open :refresh +vault-contained-refresh
     :tables +vault-contained-tables
     :more (("x" "Dismiss the suggestion" +analytics-suggest/dismiss "dismiss")
            ("U" "Bring back the dismissed" +analytics-suggest/undismiss)
            ("n" "Next suggestion" +analytics-suggest/next)
            ("p" "Previous suggestion" +analytics-suggest/previous)))
    (strata
     :key "-" :name "Strata" :what "who wrote what, you or an agent, and what is left of it"
     :command +strata/analytics :mode +strata-analytics-mode
     :act +strata-analytics-open :range +strata-analytics-range :scope +strata-analytics-scope
     :refresh +strata-analytics-refresh :tables +strata-analytics-tables
     :more (("x" "Dismiss the suggestion" +analytics-suggest/dismiss "dismiss")
            ("U" "Bring back the dismissed" +analytics-suggest/undismiss)
            ("n" "Next suggestion" +analytics-suggest/next)
            ("p" "Previous suggestion" +analytics-suggest/previous))))
  "The analytics pages: (ID . PLIST).
:key, :name, :what, :command (opens the page), :mode (its major mode), a
command for each verb of `+analytics-verbs' the page has, :tables (a
function that returns the page's data for `+analytics-export'), and :more, its
own keys as (KEY DESCRIPTION COMMAND [WORD]); with WORD the key is named in
the line at the top, the others only in the menu."))

(defconst +analytics--directory
  (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name
                           default-directory))
  "Where this file is: its companions are loaded from beside it.
Worked out while the file loads; later nothing says where it came from.")

(autoload '+overview/analytics (expand-file-name "+analytics-overview" +analytics--directory) nil t)
(autoload '+strata/analytics (expand-file-name "+strata-analytics" +analytics--directory) nil t)

(defvar +analytics-last 'overview "The page looked at last (an id of `+analytics-pages').")

(defun +analytics--page (&optional mode)
  "The page (ID . PLIST) of MODE, by default of the current buffer."
  (let ((mode (or mode major-mode)))
    (cl-find-if (lambda (page) (provided-mode-derived-p mode (plist-get (cdr page) :mode)))
                +analytics-pages)))

(defun +analytics--do (verb)
  "Do VERB on the current page, or say that the page has none."
  (let* ((page (or (+analytics--page) (user-error "Not an analytics page")))
         (command (plist-get (cdr page) verb))
         (word (nth 2 (assq verb +analytics-verbs))))
    (cond
     (command (call-interactively command))
     ;; Any page can be asked about: the agent is given what it shows.
     ((eq verb :ask)
      (require '+analytics-ask (expand-file-name "+analytics-ask" +analytics--directory))
      (+analytics-ask :title (format "%s analytics" (plist-get (cdr page) :name))
                      :buffer (current-buffer)))
     ;; Any page can be exported: as it is shown, and its data if it says what that is.
     ((eq verb :export)
      (require '+analytics-export (expand-file-name "+analytics-export" +analytics--directory))
      (call-interactively #'+analytics-export))
     (t (user-error "%s has no %s (? shows what it has)" (plist-get (cdr page) :name) word)))))

(defmacro +analytics--define-verbs ()
  "Define a command +analytics/WORD for each of `+analytics-verbs'."
  `(progn
     ,@(mapcar
        (pcase-lambda (`(,verb ,_key ,word ,description))
          `(defun ,(intern (format "+analytics/%s" (if (eq verb :act) "open" word))) ()
             ,(format "%s, on the analytics page you are on." description)
             (interactive)
             (+analytics--do ,verb)))
        +analytics-verbs)))
(+analytics--define-verbs)

;;;; The pages

(defun +analytics/go (id)
  "Open the analytics page ID, in this window when you are on a page."
  (interactive
   (list (let* ((rows (mapcar (lambda (page)
                                (cons (format "%-10s %s" (plist-get (cdr page) :name)
                                              (plist-get (cdr page) :what))
                                      (car page)))
                              +analytics-pages))
                (pick (completing-read "Analytics: " rows nil t)))
           (cdr (assoc pick rows)))))
  (let* ((page (or (assq id +analytics-pages) (user-error "No analytics page %s" id)))
         (command (plist-get (cdr page) :command)))
    (unless (commandp command) (user-error "%s is not available" command))
    (call-interactively command)))

;; For the name the others have: the page itself is familiar's.
(defalias '+familiar/analytics 'familiar-analytics)

;; Known when this file is compiled too: the old names are made with it.
(eval-and-compile
(defun +analytics--page-command (page)
  "The command that opens PAGE under this configuration's name for it."
  (let ((command (plist-get (cdr page) :command)))
    (if (eq command 'familiar-analytics) '+familiar/analytics command))))

;; A page opened by its own name behaves like one opened from another
;; page: there was a difference between +usage/analytics and the key 1.

(defun +analytics--open-page-a (id fn &rest args)
  "Open the page ID with FN and ARGS: in this window when on a page, and
remembered as the page looked at last."
  (let ((display-buffer-overriding-action
         (if (+analytics--page) '(display-buffer-same-window) display-buffer-overriding-action)))
    (prog1 (apply fn args)
      (setq +analytics-last id))))

(dolist (page +analytics-pages)
  (let ((name (intern (format "+analytics-page-%s" (car page)))))
    (defalias name (apply-partially #'+analytics--open-page-a (car page))
      (format "Around the command of the analytics page %s.
See `+analytics--open-page-a'." (car page)))
    (advice-add (plist-get (cdr page) :command) :around name)))

;;;###autoload
(defun +analytics ()
  "Open analytics: the page you were on last (0-9 there go to the others)."
  (interactive)
  (+analytics/go +analytics-last))

;;;; The line at the top

(defgroup +analytics nil
  "One set of keys for every analytics page."
  :group 'tools)

(defface +analytics-tab '((t :inherit shadow))
  "A page's name in the line at the top."
  :group '+analytics)
(defface +analytics-tab-current '((t :inherit (bold mode-line-emphasis)))
  "The current page's name in the line at the top."
  :group '+analytics)
(defface +analytics-key '((t :inherit help-key-binding))
  "A key in the line at the top."
  :group '+analytics)

(defface +analytics-tab-hover '((t :inherit mode-line-highlight))
  "What the mouse is on in the line at the top, when a click does something."
  :group '+analytics)

(defun +analytics--keys-here (page)
  "The keys that work on PAGE, the verbs first.
A list of (KEY WORD COMMAND DESCRIPTION)."
  (append
   (cl-loop for (verb key word description) in +analytics-verbs
            when (or (plist-get (cdr page) verb) (memq verb '(:ask :export)))
            collect (list key word (intern (format "+analytics/%s" word)) description))
   (cl-loop for (key description command word) in (plist-get (cdr page) :more)
            when word collect (list key word command description))))

(defun +analytics/click (event)
  "Do what the clicked part of the line at the top stands for.
EVENT is the click; its text carries the command."
  (interactive "e")
  (let* ((posn (event-start event))
         (text (posn-string posn))
         (command (and text (get-text-property (cdr text) '+analytics-command (car text)))))
    (when (window-live-p (posn-window posn)) (select-window (posn-window posn)))
    (when command (call-interactively command))))

(defvar +analytics-header-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] #'+analytics/click)
    map)
  "The mouse on what can be clicked in the line at the top.")

(defun +analytics--button (text command help)
  "TEXT for the line at the top: a click calls COMMAND, HELP says what it does."
  (propertize text '+analytics-command command 'help-echo help 'pointer 'hand
              'mouse-face '+analytics-tab-hover 'local-map +analytics-header-map))

(defun +analytics--tab (page current)
  "PAGE in the line at the top; CURRENT when it is the one shown."
  (let* ((key (plist-get (cdr page) :key))
         (name (plist-get (cdr page) :name))
         (what (plist-get (cdr page) :what))
         (text (concat (propertize key 'face '+analytics-key) " "
                       (propertize name 'face (if current '+analytics-tab-current
                                                '+analytics-tab)))))
    (if current
        (propertize text 'help-echo (format "%s: %s (the page you are on)" name what))
      (+analytics--button text (+analytics--page-command page)
                          (format "%s: %s\nmouse-1 or %s: go to this page" name what key)))))

(defun +analytics--header ()
  "The line at the top of an analytics page: the pages, then its keys."
  (let ((here (+analytics--page)))
    (concat
     " "
     (mapconcat (lambda (page) (+analytics--tab page (eq (car page) (car here))))
                +analytics-pages "  ")
     "   │  "
     ;; The way to all keys first: the end of the line may be cut off.
     (mapconcat (pcase-lambda (`(,key ,word ,command ,description))
                  (+analytics--button (concat (propertize key 'face '+analytics-key) " " word)
                                      command (format "%s\nmouse-1 or %s" description key)))
                (append '(("?" "all keys" +analytics/menu "Every key of this page, in a menu"))
                        (and here (+analytics--keys-here here))
                        '(("q" "close" +analytics/close "Close analytics")))
                " · "))))

;;;; The menu

(defun +analytics--menu-groups ()
  "The groups of the menu for the current page, as transient reads them."
  (let* ((page (+analytics--page))
         (verbs (cl-loop for (verb key _word description) in +analytics-verbs
                         when (or (plist-get (cdr page) verb) (memq verb '(:ask :export)))
                         collect (list (if (eq verb :refresh) "g" key) description
                                       (intern (format "+analytics/%s"
                                                       (if (eq verb :act) "open"
                                                         (nth 2 (assq verb +analytics-verbs))))))))
         (more (plist-get (cdr page) :more)))
    (delq nil
          (list (vconcat (list (format "%s analytics" (plist-get (cdr page) :name))) verbs)
                (and more (vconcat (list "Only here")
                                   (mapcar (lambda (m) (seq-take m 3)) more)))
                (vconcat (list "Pages")
                         (mapcar (lambda (p)
                                   (list (plist-get (cdr p) :key)
                                         (format "%s: %s" (plist-get (cdr p) :name)
                                                 (plist-get (cdr p) :what))
                                         (+analytics--page-command p)))
                                 +analytics-pages))))))

(defun +analytics/menu ()
  "Show every key of the analytics page you are on, and the other pages."
  (interactive)
  (unless (+analytics--page) (user-error "Not an analytics page"))
  (require 'transient)
  ;; Made anew each time: what it holds depends on the page.
  (eval `(transient-define-prefix +analytics--menu ()
           "The keys of an analytics page."
           [,@(+analytics--menu-groups)])
        t)
  (transient-setup '+analytics--menu))

;;;; Closing

(declare-function +popup-window-p "ext:popup" (&optional window))
(declare-function +popup/close "ext:popup" (&optional window force-p))

(defun +analytics/close ()
  "Close analytics: the window goes, whichever pages it has shown.
`quit-window' alone went back to the page looked at before, one q for
every page visited with 0 to 9."
  (interactive)
  (let ((window (selected-window)) (left 10))
    (if (and (fboundp '+popup-window-p) (+popup-window-p window))
        (+popup/close window t)
      (while (and (> left 0) (window-live-p window)
                  (with-current-buffer (window-buffer window) (+analytics--page)))
        (setq left (1- left))
        (quit-window nil window)))))

;;;; The keys

(defvar +analytics-keys-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'+analytics/open)
    (define-key map "r" #'+analytics/range)
    (define-key map "s" #'+analytics/scope)
    (define-key map "f" #'+analytics/file)
    (define-key map "e" #'+analytics/export)
    (define-key map "a" #'+analytics/ask)
    (define-key map "g" #'+analytics/refresh)
    (define-key map "?" #'+analytics/menu)
    (define-key map "h" #'+analytics/menu)
    (define-key map "q" #'+analytics/close)
    (dolist (page +analytics-pages)
      (define-key map (plist-get (cdr page) :key) (+analytics--page-command page)))
    map)
  "The keys every analytics page has.")

(with-eval-after-load 'evil
  (when (fboundp 'evil-define-key*)
    (evil-define-key* 'normal +analytics-keys-mode-map
      (kbd "RET") #'+analytics/open
      (kbd "<return>") #'+analytics/open
      "r" #'+analytics/range
      "s" #'+analytics/scope
      "f" #'+analytics/file
      "e" #'+analytics/export
      "a" #'+analytics/ask
      "gr" #'+analytics/refresh
      "?" #'+analytics/menu
      "q" #'+analytics/close)
    (dolist (page +analytics-pages)
      (evil-define-key* 'normal +analytics-keys-mode-map
        (plist-get (cdr page) :key) (+analytics--page-command page)))))

;; evil-snipe takes s, f and t everywhere, before a minor mode's keys: scope
;; and another file did nothing.  Nobody snipes on a page of figures.
(defvar evil-snipe-disabled-modes)
(with-eval-after-load 'evil-snipe
  (dolist (page +analytics-pages)
    (add-to-list 'evil-snipe-disabled-modes (plist-get (cdr page) :mode))))

(defun +analytics--no-snipe ()
  "Turn evil-snipe off in this buffer, if it is on already."
  (dolist (mode '(evil-snipe-local-mode evil-snipe-override-local-mode))
    (when (and (boundp mode) (symbol-value mode)) (funcall mode -1))))

(define-minor-mode +analytics-keys-mode
  "The keys and the top line every analytics page has (see +analytics.el)."
  :lighter nil :keymap +analytics-keys-mode-map :group '+analytics
  (if +analytics-keys-mode
      (progn
        (setq-local header-line-format '(:eval (+analytics--header)))
        (+analytics--no-snipe)
        ;; A page is drawn again, never edited: no undo records of the
        ;; drawing (4,657 were found in one page after a day).
        (buffer-disable-undo)
        (when-let* ((page (+analytics--page)))
          (setq +analytics-last (car page))
          ;; The page's own keys, into its own map.
          (when-let* ((map (current-local-map)))
            (pcase-dolist (`(,key ,_ ,command . ,_) (plist-get (cdr page) :more))
              (define-key map (kbd key) command)
              (when (fboundp 'evil-define-key*)
                (evil-define-key* 'normal map (kbd key) command)))))
        (when (fboundp 'evil-normalize-keymaps) (evil-normalize-keymaps)))
    (kill-local-variable 'header-line-format)))

(dolist (page +analytics-pages)
  (add-hook (intern (format "%s-hook" (plist-get (cdr page) :mode))) #'+analytics-keys-mode))

;; Pages that are open already.
(dolist (buffer (buffer-list))
  (with-current-buffer buffer
    (when (+analytics--page)
      (if +analytics-keys-mode (+analytics--no-snipe) (+analytics-keys-mode 1)))))

(provide '+analytics)
;;; +analytics.el ends here
