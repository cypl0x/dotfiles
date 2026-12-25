;;; horizon-ui-view.el --- A view in a buffer: keys, mouse, focus, state -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A tree of parts shown in a buffer and made alive.
;;
;; - What the parts hold (the option chosen, the slider's number) is the
;;   view's *state*: a table of a node's name to a value.  An action changes
;;   it, the view is drawn again, and whatever follows the value follows.
;; - Every place one can act on is reached three ways: by the mouse (it
;;   lights up, the pointer becomes a hand, the echo area says what it is
;;   and what a click does), by the keyboard (TAB walks the places, RET
;;   acts, digits choose, arrows adjust) and by a menu (right click, or `m'
;;   for the place the keyboard is on).
;; - The line at the top shows what can be done now, with its keys; every
;;   entry can be clicked.  `?' shows all of it as a menu.
;;
;; Who shows a view (a lesson, the home view) is its *host*; it is told
;; when something changed, adds entries to the line and the menus, and gets
;; the actions the view does not know itself (`emit').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui-draw)

(declare-function evil-set-initial-state "ext:evil-core")
(declare-function evil-make-overriding-map "ext:evil-core")
(declare-function evil-normalize-keymaps "ext:evil-core")
(require 'transient)
(defvar evil-snipe-disabled-modes)
(defvar evil-normal-state-cursor)
(defvar evil-emacs-state-cursor)
(defvar evil-motion-state-cursor)

(defcustom horizon-ui-max-width 96
  "How many columns a view is wide at most; it sits in the middle."
  :type 'integer :group 'horizon-ui)

(defcustom horizon-ui-frontend 'auto
  "How views are drawn: `graphical' with pictures, `terminal' with text
only, or `auto' for what the frame can show."
  :type '(choice (const auto) (const graphical) (const terminal)) :group 'horizon-ui)

(defvar-local horizon-ui--tree nil "The tree this buffer shows, checked.")
(defvar-local horizon-ui--index nil "A table of a node's name to the node.")
(defvar-local horizon-ui--values nil "The state: a table of a name to a value.")
(defvar-local horizon-ui--focus nil "(NODE . SUB): the place the keyboard is on.")
(defvar-local horizon-ui--hover nil "(NODE . SUB): the place in a picture the mouse is over.")
(defvar-local horizon-ui--spots nil "The places inside pictures: an alist of an area to its plist.")
(defvar-local horizon-ui--focus-overlay nil)
(defvar-local horizon-ui--said nil "What the echo area was last told, to say it once.")
(defvar-local horizon-ui-host nil
  "Who shows this view, a plist of functions, each optional:
:changed (called with no argument after the state changed), :emit (called
with a name and arguments for the action `emit'), :bar (returns entries for
the line at the top: lists of KEY, LABEL, WHAT and optionally words for the
echo area; WHAT is an action or a command), :menu (called with a place or
nil, returns more menu items), :title (a string for the line at the top).")

;;;; State

(defun horizon-ui-held (name &optional default)
  "What the part NAME of this buffer's view holds, or DEFAULT.
Before anything was done to it, that is its `value' property."
  (let ((value (if horizon-ui--values (gethash name horizon-ui--values 'horizon-ui--none)
                 'horizon-ui--none)))
    (if (not (eq value 'horizon-ui--none)) value
      (let* ((node (and horizon-ui--index (gethash name horizon-ui--index)))
             (first (and node (horizon-ui-prop node :value 'horizon-ui--none))))
        (if (or (null node) (eq first 'horizon-ui--none)
                (horizon-ui-expr-p first) (horizon-ui-lisp-p first))
            default
          first)))))

(defun horizon-ui-hold (name value)
  "Let the part NAME of this buffer's view hold VALUE."
  (puthash name value horizon-ui--values))

(defun horizon-ui--state-function ()
  (let ((buffer (current-buffer)))
    (lambda (name) (with-current-buffer buffer (horizon-ui-held name)))))

;;;; Actions

(horizon-ui-define-action set (name value)
  "[\"set\", NAME, VALUE]: the part NAME holds VALUE from now on."
  (horizon-ui-hold name value))

(horizon-ui-define-action toggle (name)
  "[\"toggle\", NAME]: what the part NAME holds becomes true or false, the other one."
  (horizon-ui-hold name (not (horizon-ui-held name))))

(horizon-ui-define-action add (name amount &optional low high)
  "[\"add\", NAME, AMOUNT, LOW, HIGH]: the number NAME holds grows by AMOUNT, kept between LOW and HIGH."
  (let ((value (+ (or (horizon-ui-held name) 0) amount)))
    (when (numberp low) (setq value (max low value)))
    (when (numberp high) (setq value (min high value)))
    (horizon-ui-hold name value)))

(horizon-ui-define-action say (text)
  "[\"say\", TEXT]: TEXT is shown in the echo area."
  (let ((message-log-max nil)) (message "%s" text)))

(horizon-ui-define-action open (target)
  "[\"open\", TARGET]: a web address is opened in the browser."
  (if (and (stringp target) (string-match-p "\\`https?://" target))
      (browse-url target)
    (user-error "Only web addresses can be opened: %s" target)))

(horizon-ui-define-action lisp (form)
  "[\"lisp\", FORM]: Emacs Lisp, written as a string, is run in the view.
It may use (horizon-ui-held NAME) and (horizon-ui-hold NAME VALUE)."
  (unless horizon-ui-allow-lisp (user-error "Emacs Lisp is switched off in this view"))
  (eval (if (stringp form) (car (read-from-string form)) form) t))

(horizon-ui-define-action emit (name &rest arguments)
  "[\"emit\", NAME, ...]: tells whoever shows the view; what it means is theirs."
  (when-let* ((emit (plist-get horizon-ui-host :emit)))
    (apply emit (if (stringp name) (intern name) name) arguments)))

(defun horizon-ui-run (action)
  "Do ACTION, a list of an action's name and its arguments, then draw again.
Arguments that are expressions are worked out first."
  (pcase-let* ((`(,name . ,arguments) action)
               (entry (alist-get name horizon-ui-actions))
               (view (current-buffer)))
    (unless entry (user-error "No such action: %s" name))
    (let ((context (list :state (horizon-ui--state-function))))
      (apply (plist-get entry :run)
             (mapcar (lambda (argument) (horizon-ui-compute argument context)) arguments)))
    ;; An action may have gone to another buffer (a practice buffer): what
    ;; is drawn again is the view it came from.
    (when (buffer-live-p view)
      (with-current-buffer view
        (when-let* ((changed (plist-get horizon-ui-host :changed))) (funcall changed))
        (horizon-ui-render)))))

(defun horizon-ui--do (what)
  "Do WHAT: an action, a command or a function."
  (cond ((null what) nil)
        ((commandp what) (call-interactively what))
        ((functionp what) (funcall what) (horizon-ui-render))
        ((consp what)
         (horizon-ui-run what)
         ;; What the place is now, unless the action said something itself.
         (unless (current-message) (horizon-ui--say (horizon-ui-focused) t)))))

;;;; Drawing into the buffer

(defun horizon-ui--frontend ()
  (if (eq horizon-ui-frontend 'auto)
      (if (and (display-graphic-p) (image-type-available-p 'svg)) 'graphical 'terminal)
    horizon-ui-frontend))

(defun horizon-ui--context (width spots)
  (list :width width :frontend (horizon-ui--frontend) :state (horizon-ui--state-function)
        :focus horizon-ui--focus :hover horizon-ui--hover :spots spots))

(defun horizon-ui-render ()
  "Draw this buffer's view again, where it was."
  (when horizon-ui--tree
    (let* ((window (get-buffer-window (current-buffer) t))
           (columns (if window (window-body-width window) 80))
           (width (max 30 (min horizon-ui-max-width (- columns 4))))
           (margin (make-string (max 1 (/ (- columns width) 2)) ?\s))
           (spots (list nil))
           (block (horizon-ui-draw horizon-ui--tree (horizon-ui--context width spots)))
           (top (and window (count-lines (point-min) (window-start window))))
           (line (count-lines (point-min) (line-beginning-position)))
           (column (current-column))
           (inhibit-read-only t))
      (erase-buffer)
      (insert "\n")
      (dolist (row block)
        (insert (if (string-empty-p row) "" margin) row "\n"))
      (setq horizon-ui--spots (car spots))
      (goto-char (point-min))
      (forward-line line)
      (move-to-column column)
      (when window
        (save-excursion
          (goto-char (point-min))
          (forward-line (or top 0))
          (set-window-start window (point) t)))
      (horizon-ui--show-focus)
      (horizon-ui--set-header))))

;;;; Places

(defun horizon-ui--key (place) (cons (plist-get place :node) (plist-get place :sub)))

(defun horizon-ui--places ()
  "Every place of the view in order: a list of (START END . PLACE).
A place inside a picture has the position of the picture."
  (let ((at (point-min)) places seen)
    (cl-flet ((add (start end place)
                (let ((key (horizon-ui--key place)))
                  (unless (or (plist-get place :skip) (member key seen))
                    (push key seen)
                    (push (cons start (cons end place)) places)))))
      (while (< at (point-max))
        (let ((next (or (next-property-change at) (point-max))))
          (when-let* ((place (get-text-property at 'horizon-ui-place)))
            (add at (next-single-property-change at 'horizon-ui-place nil (point-max)) place))
          (dolist (area (get-text-property at 'horizon-ui-areas))
            (when-let* ((place (cdr (assq area horizon-ui--spots))))
              (add at (1+ at) place)))
          (setq at next))))
    (nreverse places)))

(defun horizon-ui--place (key)
  "The place with KEY, a (NODE . SUB), as (START END . PLACE), or nil."
  (cl-find key (horizon-ui--places) :key (lambda (entry) (horizon-ui--key (cddr entry))) :test #'equal))

(defun horizon-ui-focused ()
  "The place the keyboard is on, a plist, or nil."
  (cddr (and horizon-ui--focus (horizon-ui--place horizon-ui--focus))))

(defun horizon-ui-within-p (key id)
  "Non-nil when the place KEY belongs to the part ID or to a part inside it."
  (when-let* ((node (and key horizon-ui--index (gethash id horizon-ui--index))))
    (let (found)
      (horizon-ui-walk node (lambda (inner) (when (equal (horizon-ui-id inner) (car key)) (setq found t))))
      found)))

(defun horizon-ui--settle-focus ()
  "A focus that names only a part goes to the first place inside that part."
  (when (and horizon-ui--focus (not (horizon-ui--place horizon-ui--focus)))
    (when-let* ((id (car horizon-ui--focus))
                (entry (cl-find-if (lambda (entry) (horizon-ui-within-p (horizon-ui--key (cddr entry)) id))
                                   (horizon-ui--places))))
      (setq horizon-ui--focus (horizon-ui--key (cddr entry))))))

(defun horizon-ui--show-focus ()
  "Mark the place the keyboard is on and put point there."
  (horizon-ui--settle-focus)
  (when horizon-ui--focus-overlay (delete-overlay horizon-ui--focus-overlay))
  (when-let* ((entry (and horizon-ui--focus (horizon-ui--place horizon-ui--focus))))
    (unless (plist-get (cddr entry) :spot)
      (setq horizon-ui--focus-overlay (make-overlay (car entry) (cadr entry)))
      (overlay-put horizon-ui--focus-overlay 'face 'horizon-ui-focus))
    (goto-char (car entry))))

(defun horizon-ui-describe (place &optional keyboard)
  "Words for the echo area about PLACE; with KEYBOARD, the keys are named."
  (let* ((node (and horizon-ui--index (gethash (plist-get place :node) horizon-ui--index)))
         (title (or (plist-get place :title)
                    (and node (capitalize (symbol-name (horizon-ui-type node))))
                    "Here"))
         (info (plist-get place :info))
         (does (plist-get place :does))
         (keys (plist-get place :keys)))
    (concat (propertize (horizon-ui-markup title) 'face 'bold)
            (and info (not (string-empty-p info)) (concat ": " (horizon-ui-markup info)))
            (propertize (concat (and does (format "   %s: %s" (if keyboard "RET" "click") does))
                                (and keyboard keys "   ←/→: change")
                                (format "   %s: menu" (if keyboard "m" "right click")))
                        'face 'shadow))))

(defun horizon-ui--say (place &optional keyboard)
  (let ((message-log-max nil))
    (if place (message "%s" (horizon-ui-describe place keyboard)) (message nil))))

(defun horizon-ui--help-echo (window object position)
  "What the echo area says about the place at POSITION of OBJECT in WINDOW."
  (when (bufferp object)
    (with-current-buffer object
      (when-let* ((place (get-text-property position 'horizon-ui-place)))
        (ignore window)
        (horizon-ui-describe place)))))

(defun horizon-ui--focus-on (key)
  "Put the keyboard on the place KEY and say what it is."
  (let ((picture (or (plist-get (horizon-ui-focused) :spot)
                     (plist-get (cddr (horizon-ui--place key)) :spot))))
    (setq horizon-ui--focus key)
    ;; A picture draws the mark itself.
    (if picture (horizon-ui-render) (horizon-ui--show-focus) (horizon-ui--set-header))
    (horizon-ui--say (horizon-ui-focused) t)))

(defun horizon-ui--step (n &optional by-part)
  "Go N places on; with BY-PART, to the first place of the next part."
  (let* ((places (let ((all (horizon-ui--places)) (here (car horizon-ui--focus)) seen)
                   (if (not by-part) all
                     ;; One place per part, and the one the keyboard is on.
                     (cl-remove-if-not
                      (lambda (entry)
                        (let ((node (plist-get (cddr entry) :node)))
                          (if (equal node here)
                              (equal (horizon-ui--key (cddr entry)) horizon-ui--focus)
                            (unless (member node seen) (push node seen)))))
                      all))))
         (keys (mapcar (lambda (entry) (horizon-ui--key (cddr entry))) places))
         (now (cl-position horizon-ui--focus keys :test #'equal)))
    (if (null keys) (message "Nothing to act on here")
      (horizon-ui--focus-on
       (nth (cond (now (mod (+ now n) (length keys)))
                  ;; From nowhere: the first place after point, or before it.
                  ((> n 0) (or (cl-position-if (lambda (entry) (>= (car entry) (point))) places) 0))
                  (t (or (cl-position-if (lambda (entry) (< (car entry) (point))) places :from-end t)
                         (1- (length keys)))))
            keys)))))

(defun horizon-ui-next () "Go to the next part one can act on." (interactive) (horizon-ui--step 1 t))
(defun horizon-ui-previous () "Go to the part before." (interactive) (horizon-ui--step -1 t))
(defun horizon-ui-next-place () "Go to the next place, inside a part too." (interactive)
       (horizon-ui--step 1))
(defun horizon-ui-previous-place () "Go to the place before, inside a part too." (interactive)
       (horizon-ui--step -1))

(defun horizon-ui-activate ()
  "Do what the place the keyboard is on does."
  (interactive)
  (let ((place (or (horizon-ui-focused) (get-text-property (point) 'horizon-ui-place))))
    (cond ((null place)
           (if-let* ((default (plist-get horizon-ui-host :default))) (horizon-ui--do (funcall default))
             (horizon-ui-next)))
          ((plist-get place :act) (horizon-ui-run (plist-get place :act)))
          (t (horizon-ui--say place t)))))

(defun horizon-ui--arrow (direction fallback)
  (let ((action (alist-get direction (plist-get (horizon-ui-focused) :keys))))
    (if action (horizon-ui--do action) (funcall fallback))))

(defun horizon-ui-left () "Less, or the place before." (interactive)
       (horizon-ui--arrow 'left #'horizon-ui-previous-place))
(defun horizon-ui-right () "More, or the next place." (interactive)
       (horizon-ui--arrow 'right #'horizon-ui-next-place))
(defun horizon-ui-up () "Up in the part, or the place before." (interactive)
       (horizon-ui--arrow 'up #'horizon-ui-previous-place))
(defun horizon-ui-down () "Down in the part, or the next place." (interactive)
       (horizon-ui--arrow 'down #'horizon-ui-next-place))

(defun horizon-ui-digit ()
  "Act on the place that has the digit typed.
The part the keyboard is on comes first, then the first one in the view."
  (interactive)
  (let* ((digit (- (logand last-command-event 255) ?0))
         (places (cl-remove-if-not (lambda (entry) (eql (plist-get (cddr entry) :digit) digit))
                                   (horizon-ui--places)))
         (entry (or (cl-find (car horizon-ui--focus) places
                             :key (lambda (entry) (plist-get (cddr entry) :node)) :test #'equal)
                    (car places))))
    (if (null entry) (message "Nothing has the key %d here" digit)
      (setq horizon-ui--focus (horizon-ui--key (cddr entry)))
      (if (plist-get (cddr entry) :act) (horizon-ui-run (plist-get (cddr entry) :act))
        (horizon-ui--show-focus)))))

;;;; The mouse

(defun horizon-ui--place-at (event)
  "The place EVENT happened at, with its window's buffer made current."
  (let* ((posn (event-start event)) (area (posn-area posn)) (point (posn-point posn)))
    (cond ((and area (assq area horizon-ui--spots)) (cdr (assq area horizon-ui--spots)))
          ((and (null area) (integerp point)) (get-text-property point 'horizon-ui-place)))))

(defmacro horizon-ui--in-window (event &rest body)
  "Run BODY in the view EVENT happened in, if it is one."
  (declare (indent 1))
  `(let ((window (posn-window (event-start ,event))))
     (when (and (windowp window) (buffer-local-value 'horizon-ui--tree (window-buffer window)))
       (with-selected-window window ,@body))))

(defun horizon-ui-click (event)
  "Do what the place clicked on does; EVENT is the click."
  (interactive "e")
  ;; A click selects the view, as a click does anywhere; what it starts may
  ;; then select another window (a practice buffer), and that holds.
  (let ((window (posn-window (event-start event))))
    (when (and (windowp window) (buffer-local-value 'horizon-ui--tree (window-buffer window)))
      (select-window window)
      (when-let* ((place (horizon-ui--place-at event)))
        ;; A place only the mouse reaches leaves the keyboard on its part.
        (setq horizon-ui--focus (if (plist-get place :skip) (list (plist-get place :node))
                                  (horizon-ui--key place)))
        (if (plist-get place :act) (horizon-ui-run (plist-get place :act))
          (horizon-ui-render)
          (horizon-ui--say place))))))

(defun horizon-ui-hover (event)
  "Light up the place in a picture the mouse is over; EVENT is the movement."
  (interactive "e")
  (horizon-ui--in-window event
    (let* ((place (horizon-ui--place-at event))
           (spot (and (plist-get place :spot) place))
           (key (and spot (horizon-ui--key spot))))
      (unless (equal key horizon-ui--hover)
        (setq horizon-ui--hover key)
        (horizon-ui-render))
      ;; Text says what it is by its help-echo; a picture's place here.
      (let ((said (and spot key)))
        (unless (equal said horizon-ui--said)
          (setq horizon-ui--said said)
          (when (or spot (null place)) (horizon-ui--say spot))))))
  (setq this-command last-command))

;;;; Menus

(defun horizon-ui--menu-items (place)
  "The items of the menu for PLACE (nil: for the view as a whole)."
  (let ((host (when-let* ((menu (plist-get horizon-ui-host :menu))) (funcall menu place)))
        (own (plist-get place :menu))
        (bar (cl-loop for entry in (horizon-ui--bar-entries)
                      unless (member (car entry) '("RET" "m"))
                      collect (cons (format "%s  (%s)" (capitalize (nth 1 entry)) (nth 0 entry))
                                    (nth 2 entry)))))
    (append (and place (plist-get place :act)
                 (list (cons (capitalize (or (plist-get place :does) "do it")) (plist-get place :act))))
            own
            (and (or own (plist-get place :act)) host (list "--"))
            host
            (and place (list "--" (cons "Copy what it says"
                                        (let ((text (or (plist-get place :text) (plist-get place :info)
                                                        (plist-get place :title) "")))
                                          (lambda () (kill-new (substring-no-properties text))
                                            (message "Copied"))))))
            (and bar (list "--"))
            bar)))

(defun horizon-ui--keymap (title items table)
  "A menu TITLE of ITEMS; what each does is put into the cell TABLE by its id."
  (let ((map (make-sparse-keymap title)))
    (dolist (item (reverse items) map)
      (pcase item
        ("--" (define-key map (vector (gensym "line")) '(menu-item "--")))
        (`(,label :menu . ,more)
         (define-key map (vector (gensym "menu"))
                     (list 'menu-item label (horizon-ui--keymap label more table))))
        (`(,label . ,what)
         (let ((id (intern (format "horizon-ui-item-%d" (length (car table))))))
           (push (cons id what) (car table))
           ;; A command of its own: for a named one the menu shows a key.
           (define-key map (vector id) (list 'menu-item label (lambda () (interactive))))))))))

(defun horizon-ui--popup (position title items)
  "Show the menu TITLE of ITEMS at POSITION and do what is chosen."
  (let* ((table (list nil))
         (map (horizon-ui--keymap title items table))
         (chosen (car (last (x-popup-menu position map)))))
    (when-let* ((what (cdr (assq chosen (car table)))))
      (horizon-ui--do what))))

(defun horizon-ui-menu (event)
  "Show what can be done with the place under the mouse; EVENT is the press."
  (interactive "e")
  (horizon-ui--in-window event
    (let ((place (horizon-ui--place-at event)))
      (when place (setq horizon-ui--focus (horizon-ui--key place)) (horizon-ui--show-focus))
      (horizon-ui--popup event (if place (substring-no-properties (horizon-ui-describe place)) "Horizon")
                         (horizon-ui--menu-items place)))))

(defun horizon-ui-menu-here ()
  "Show what can be done with the place the keyboard is on."
  (interactive)
  (let ((place (horizon-ui-focused)))
    (horizon-ui--popup (if (display-graphic-p) (posn-at-point) t)
                       (if place (plist-get place :title) "Horizon")
                       (horizon-ui--menu-items place))))

;;;; The line at the top

(defun horizon-ui--bar-entries ()
  "What can be done now: lists of KEY, LABEL, WHAT and words about it."
  (let ((place (horizon-ui-focused)))
    (append
     (when-let* ((bar (plist-get horizon-ui-host :bar))) (funcall bar))
     (and place (plist-get place :act)
          (list (list "RET" (or (plist-get place :does) "do it") #'horizon-ui-activate)))
     (and place (plist-get place :keys)
          (list (list "←/→" "change" #'horizon-ui-right)))
     (list (list "TAB" "next part" #'horizon-ui-next "go to the next part one can act on")
           (list "j/k" "next place" #'horizon-ui-next-place "go to the next place, inside a part too")
           (list "m" "menu" #'horizon-ui-menu-here "what can be done with the place the keyboard is on")
           (list "?" "all keys" #'horizon-ui-help "everything that can be done here")))))

(defun horizon-ui--bar-item (entry)
  (pcase-let* ((`(,key ,label ,what ,about) entry)
               (buffer (current-buffer))
               (map (make-sparse-keymap)))
    (define-key map [header-line mouse-1]
                (lambda () (interactive)
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer (horizon-ui--do what)))))
    (propertize (concat (propertize key 'face 'horizon-ui-key) " "
                        (string-replace "%" "%%" label))
                'mouse-face 'horizon-ui-hover
                'pointer 'hand
                'help-echo (concat (propertize (capitalize label) 'face 'bold)
                                   (and about (concat ": " about))
                                   (propertize (format "   click or %s" key) 'face 'shadow))
                'local-map map)))

(defun horizon-ui--set-header ()
  (setq header-line-format
        (list " "
              (when-let* ((title (plist-get horizon-ui-host :title)))
                (concat (propertize (string-replace "%" "%%" (if (functionp title) (funcall title) title))
                                    'face 'bold)
                        "   "))
              (mapconcat #'horizon-ui--bar-item (horizon-ui--bar-entries) "   "))))

;;;; Everything as a menu

(defvar horizon-ui--help-buffer nil "The view the menu of all keys is about.")

(defun horizon-ui--help-now (_children)
  "What can be done now in the view, as entries of the menu of all keys."
  (let ((buffer (if (buffer-live-p horizon-ui--help-buffer) horizon-ui--help-buffer (current-buffer)))
        seen)
    (transient-parse-suffixes
     'horizon-ui-dispatch
     (with-current-buffer buffer
       (cl-loop for (key label what) in (horizon-ui--bar-entries)
                ;; Pairs of keys (j/k) are in the column beside this one.
                unless (or (string-match-p "/" key) (equal key "?") (member key seen))
                collect (progn
                          (push key seen)
                          (list key (concat (upcase (substring label 0 1)) (substring label 1))
                                (lambda () (interactive)
                                  (when (buffer-live-p buffer)
                                    (with-current-buffer buffer (horizon-ui--do what)))))))))))

(transient-define-prefix horizon-ui-dispatch ()
  "Everything that can be done in this view, with its keys."
  [["Now" :class transient-column :setup-children horizon-ui--help-now]
   ["Move"
    ("j" "Next place" horizon-ui-next-place :transient t)
    ("k" "Place before" horizon-ui-previous-place :transient t)
    ("l" "More, right" horizon-ui-right :transient t)
    ("h" "Less, left" horizon-ui-left :transient t)
    ("<backtab>" "Part before" horizon-ui-previous :transient t)]
   ["View"
    ("g" "Draw again" horizon-ui-redraw)
    ("1…9" "Choose by number" ignore :inapt-if (lambda () t))]])

(defun horizon-ui-help ()
  "Show everything that can be done in this view, with its keys."
  (interactive)
  (setq horizon-ui--help-buffer (current-buffer))
  (horizon-ui-dispatch))

(defun horizon-ui-redraw () "Draw the view again." (interactive) (horizon-ui-render))

;;;; The mode

(defvar horizon-ui-view-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (dolist (binding '(("TAB" . horizon-ui-next) ("<tab>" . horizon-ui-next)
                       ("<backtab>" . horizon-ui-previous) ("S-TAB" . horizon-ui-previous)
                       ("n" . horizon-ui-next) ("p" . horizon-ui-previous)
                       ("j" . horizon-ui-down) ("k" . horizon-ui-up)
                       ("<down>" . horizon-ui-down) ("<up>" . horizon-ui-up)
                       ("h" . horizon-ui-left) ("l" . horizon-ui-right)
                       ("<left>" . horizon-ui-left) ("<right>" . horizon-ui-right)
                       ("RET" . horizon-ui-activate) ("<return>" . horizon-ui-activate)
                       ("m" . horizon-ui-menu-here) ("?" . horizon-ui-help)
                       ("g" . horizon-ui-redraw)
                       ("<mouse-1>" . horizon-ui-click) ("<mouse-2>" . horizon-ui-click)
                       ;; Nothing begins when the button goes down: a click is a
                       ;; click however the hand moves, and marks no region.
                       ("<down-mouse-1>" . ignore) ("<drag-mouse-1>" . horizon-ui-click)
                       ("<down-mouse-3>" . horizon-ui-menu) ("<mouse-3>" . ignore)
                       ("<mouse-movement>" . horizon-ui-hover)))
      (define-key map (kbd (car binding)) (cdr binding)))
    (dotimes (digit 9)
      (define-key map (kbd (number-to-string (1+ digit))) #'horizon-ui-digit))
    ;; A click inside a picture comes with the name of its place before it.
    (dotimes (n horizon-ui-spot-count)
      (let ((area (intern (format "horizon-ui-spot-%d" n))))
        (define-key map (vector area 'mouse-1) #'horizon-ui-click)
        (define-key map (vector area 'down-mouse-1) #'ignore)
        (define-key map (vector area 'drag-mouse-1) #'horizon-ui-click)
        (define-key map (vector area 'down-mouse-3) #'horizon-ui-menu)
        (define-key map (vector area 'mouse-3) #'ignore)
        (define-key map (vector area 'mouse-movement) #'horizon-ui-hover)))
    map)
  "Keys of a Horizon view.")

(define-derived-mode horizon-ui-view-mode special-mode "Horizon"
  "A view made of Horizon's parts.
\\{horizon-ui-view-mode-map}"
  ;; The place the keyboard is on keeps some lines around it in sight.
  (setq-local scroll-margin 4 scroll-conservatively 101)
  (setq-local truncate-lines t
              cursor-type nil
              cursor-in-non-selected-windows nil
              track-mouse t
              line-spacing 0.15
              show-trailing-whitespace nil
              mouse-highlight t)
  (setq-local evil-normal-state-cursor (list nil)
              evil-motion-state-cursor (list nil)
              evil-emacs-state-cursor (list nil))
  (setq horizon-ui--values (make-hash-table :test #'equal))
  ;; A line lit up under an unseen cursor says nothing.
  (setq-local hl-line-range-function (lambda () (cons (point-min) (point-min))))
  (add-hook 'window-size-change-functions #'horizon-ui--resized nil t))

(defun horizon-ui--resized (window)
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when horizon-ui--tree (horizon-ui-render)))))

(with-eval-after-load 'evil
  (evil-set-initial-state 'horizon-ui-view-mode 'normal)
  (evil-make-overriding-map horizon-ui-view-mode-map 'normal)
  (add-hook 'horizon-ui-view-mode-hook #'evil-normalize-keymaps))
(with-eval-after-load 'evil-snipe
  (add-to-list 'evil-snipe-disabled-modes 'horizon-ui-view-mode))

(defun horizon-ui-set-tree (tree)
  "Let this buffer show TREE, which is checked first.  Returns what was wrong."
  (pcase-let ((`(,checked . ,problems) (horizon-ui-check tree)))
    (setq horizon-ui--tree checked
          horizon-ui--index (make-hash-table :test #'equal)
          horizon-ui--focus nil
          horizon-ui--hover nil)
    (when checked
      (horizon-ui-walk checked (lambda (node) (puthash (horizon-ui-id node) node horizon-ui--index))))
    (horizon-ui-render)
    problems))

(defun horizon-ui-show (name tree &optional host)
  "Show TREE in the buffer NAME and return the buffer.
HOST is as `horizon-ui-host' says."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'horizon-ui-view-mode) (horizon-ui-view-mode))
      (setq horizon-ui-host host)
      (pop-to-buffer-same-window buffer)
      (horizon-ui-set-tree tree))
    buffer))

(provide 'horizon-ui-view)
;;; horizon-ui-view.el ends here
