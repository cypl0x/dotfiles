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
(declare-function evil-visual-refresh "ext:evil-states")
(declare-function evil-visual-state-p "ext:evil-states")
(declare-function evil-mouse-drag-region "ext:evil-commands")
(declare-function evil-define-key* "ext:evil-core")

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
(defvar-local horizon-ui--over nil "(NODE . SUB): the place the mouse is over, of any kind.")
(defvar horizon-ui-over-functions nil
  "Functions called when the mouse comes onto another place, or off all.
Each is called with the place, or nil, in the view's buffer.")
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

(defun horizon-ui-start (name)
  "What the part NAME holds before anything is done to it."
  (when-let* ((node (and horizon-ui--index (gethash name horizon-ui--index))))
    (let ((written (horizon-ui-prop node :value 'horizon-ui--none)))
      (if (eq written 'horizon-ui--none)
          (plist-get (cdddr (assq 'value (plist-get (horizon-ui-part (horizon-ui-type node)) :props)))
                     :default)
        written))))

(defun horizon-ui-changed-p (name)
  "Non-nil when the part NAME holds something else than at the start."
  (let ((value (if horizon-ui--values (gethash name horizon-ui--values 'horizon-ui--none)
                 'horizon-ui--none)))
    (and (not (eq value 'horizon-ui--none))
         (let ((start (horizon-ui-start name)))
           (not (if (and (numberp value) (numberp start)) (= value start) (equal value start)))))))

(defun horizon-ui-changed-inputs ()
  "The names of the parts one sets (sliders, choices) that were changed."
  (let (names)
    (when horizon-ui--index
      (maphash (lambda (name node)
                 (when (and (eq 'input (plist-get (horizon-ui-part (horizon-ui-type node)) :group))
                            (horizon-ui-changed-p name))
                   (push name names)))
               horizon-ui--index))
    names))

;;;; Actions

(horizon-ui-define-action set (name value)
  "[\"set\", NAME, VALUE]: the part NAME holds VALUE from now on."
  (horizon-ui-hold name value))

(horizon-ui-define-action reset (&rest names)
  "[\"reset\", NAME, ...]: the parts named hold again what they held at the
start.  With no name: every part one sets (slider, choice, toggle) of the view."
  (dolist (name (or names (horizon-ui-changed-inputs)))
    (remhash name horizon-ui--values)))

(defun horizon-ui-reset ()
  "Put every slider, choice and toggle of the view back to how it started."
  (interactive)
  (let ((changed (length (horizon-ui-changed-inputs))))
    (if (zerop changed) (message "Nothing here was changed")
      (horizon-ui-run '(reset))
      (message "Back to how it started%s" (if (> changed 1) (format ": %d parts" changed) "")))))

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
        :changed (let ((buffer (current-buffer)))
                   (lambda (name) (with-current-buffer buffer (horizon-ui-changed-p name))))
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
           ;; A selection is kept: its other end goes back where it was.
           (other (and (region-active-p) (mark t)
                       (save-excursion
                         (goto-char (mark t))
                         (cons (count-lines (point-min) (line-beginning-position)) (current-column)))))
           (inhibit-read-only t)
           (deactivate-mark nil))
      (erase-buffer)
      (insert "\n")
      (dolist (row block)
        (insert (if (string-empty-p row) "" margin) row "\n"))
      (setq horizon-ui--spots (car spots))
      (goto-char (point-min))
      (when other
        (forward-line (car other))
        (move-to-column (cdr other))
        (set-marker (mark-marker) (point))
        (goto-char (point-min)))
      (forward-line line)
      (move-to-column column)
      (when (and other (fboundp 'evil-visual-refresh) (bound-and-true-p evil-local-mode)
                 (evil-visual-state-p))
        (evil-visual-refresh (mark t) (point)))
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
  "Mark the place the keyboard is on and have the cursor on it.
A cursor that stands inside the place already stays where it is."
  (horizon-ui--settle-focus)
  (when horizon-ui--focus-overlay (delete-overlay horizon-ui--focus-overlay))
  (when-let* ((entry (and horizon-ui--focus (horizon-ui--place horizon-ui--focus))))
    (unless (plist-get (cddr entry) :spot)
      (setq horizon-ui--focus-overlay (make-overlay (car entry) (cadr entry)))
      (overlay-put horizon-ui--focus-overlay 'face 'horizon-ui-focus))
    ;; Nor is it taken away from a selection.
    (unless (or (region-active-p)
                (and (<= (car entry) (point)) (< (point) (cadr entry))))
      (goto-char (car entry)))))

(defun horizon-ui--key-at (position)
  "The place at POSITION as a (NODE . SUB), or nil: there is none.
On a picture it is the place in it the keyboard is on already, else its
first one."
  (let ((place (get-text-property position 'horizon-ui-place))
        (areas (get-text-property position 'horizon-ui-areas)))
    (cond ((and place (not (plist-get place :skip))) (horizon-ui--key place))
          (areas
           (let ((keys (delq nil (mapcar (lambda (area)
                                           (when-let* ((spot (cdr (assq area horizon-ui--spots))))
                                             (horizon-ui--key spot)))
                                         areas))))
             (if (member horizon-ui--focus keys) horizon-ui--focus (car keys)))))))

(defun horizon-ui--follow ()
  "The place the cursor stands on is the place the keyboard is on.
The cursor is the learner's and goes anywhere; while something is
selected nothing changes, the selection is what counts then."
  (when (and horizon-ui--tree (not (region-active-p)))
    (let ((key (and (< (point) (point-max)) (horizon-ui--key-at (point)))))
      (unless (equal key horizon-ui--focus)
        ;; A picture draws the mark itself.
        (let ((picture (or (plist-get (horizon-ui-focused) :spot)
                           (get-text-property (point) 'horizon-ui-areas))))
          (setq horizon-ui--focus key)
          (if picture (horizon-ui-render) (horizon-ui--show-focus) (horizon-ui--set-header))
          (horizon-ui--say (horizon-ui-focused) t))))))

(defun horizon-ui-part-at (position)
  "The part the text at POSITION was drawn by, as a place, or nil.
For what has no place of its own (a paragraph, a heading): it can be
asked about and copied all the same."
  (when-let* ((id (get-text-property position 'horizon-ui-part))
              (node (and horizon-ui--index (gethash id horizon-ui--index))))
    (unless (eq node horizon-ui--tree)
      (let ((line (save-excursion
                    (goto-char position)
                    (string-trim (buffer-substring-no-properties (line-beginning-position)
                                                                 (line-end-position))))))
        (list :node id :plain t
              ;; What the part itself has to offer wherever one is in it.
              :menu (when-let* ((menu (plist-get (horizon-ui-part (horizon-ui-type node)) :menu)))
                      (funcall menu node))
              :title (capitalize (symbol-name (horizon-ui-type node)))
              :info (truncate-string-to-width line 60 nil nil "…")
              :text (or (and (stringp (horizon-ui-prop node :text)) (horizon-ui-prop node :text))
                        line))))))

(defun horizon-ui-selection ()
  "The text selected in this view without its margins, or nil."
  (when (and horizon-ui--tree (use-region-p))
    (let ((text (string-join
                 (mapcar #'string-trim
                         (split-string (buffer-substring-no-properties (region-beginning) (region-end))
                                       "\n"))
                 "\n")))
      (unless (string-blank-p text) (string-trim text)))))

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
                                (and keyboard keys (format "   arrows: %s" (or (plist-get place :arrows) "change")))
                                (format "   %s: menu" (if keyboard "m" "right click")))
                        'face 'shadow))))

(defun horizon-ui--say (place &optional keyboard)
  (let ((message-log-max nil))
    (if place (message "%s" (horizon-ui-describe place keyboard)) (message nil))))

(defun horizon-ui--help-echo (window object position)
  "What the echo area says about the place at POSITION of OBJECT in WINDOW."
  (when (bufferp object)
    (with-current-buffer object
      ;; The view may have been drawn again, and shorter, since the mouse
      ;; was seen there.
      (when-let* (((<= (point-min) position (point-max)))
                  (place (get-text-property position 'horizon-ui-place)))
        (ignore window)
        (horizon-ui-describe place)))))

(defvar horizon-ui-focus-functions nil
  "Functions called with the place the keyboard went to, before it is shown.
For a part that has to bring the place into sight first.")

(defun horizon-ui--focus-on (key)
  "Put the keyboard on the place KEY and say what it is."
  (let ((picture (or (plist-get (horizon-ui-focused) :spot)
                     (plist-get (horizon-ui-focused) :lights)
                     (plist-get (cddr (horizon-ui--place key)) :spot)
                     (plist-get (cddr (horizon-ui--place key)) :lights))))
    (setq horizon-ui--focus key)
    (run-hook-with-args 'horizon-ui-focus-functions key)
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

(defun horizon-ui--act (what)
  "Do WHAT a place does: an action, or a command of Emacs."
  (if (or (commandp what) (functionp what)) (horizon-ui--do what) (horizon-ui-run what)))

(defun horizon-ui-activate ()
  "Do what the place the keyboard is on does."
  (interactive)
  (let ((place (or (horizon-ui-focused) (get-text-property (point) 'horizon-ui-place))))
    (cond ((null place)
           (if-let* ((default (plist-get horizon-ui-host :default))) (horizon-ui--do (funcall default))
             (horizon-ui-next)))
          ((plist-get place :act) (horizon-ui--act (plist-get place :act)))
          (t (horizon-ui--say place t)))))

(defun horizon-ui--arrow (direction step move)
  "What an arrow key does: the place's own change, a STEP in a picture, or MOVE.
A place with keys of its own (a slider, a list to order) takes the arrow;
inside a picture it goes STEP places on; anywhere else the cursor moves by
the command MOVE."
  (let* ((place (horizon-ui-focused))
         (action (alist-get direction (plist-get place :keys))))
    (cond (action (horizon-ui--do action))
          ((plist-get place :spot) (horizon-ui--step step))
          (t (setq this-command move) (call-interactively move)))))

(defun horizon-ui-left () "Less, the place before in a picture, or a character back."
       (interactive) (horizon-ui--arrow 'left -1 #'left-char))
(defun horizon-ui-right () "More, the next place in a picture, or a character on."
       (interactive) (horizon-ui--arrow 'right 1 #'right-char))
(defun horizon-ui-up () "Up in the part, the place before in a picture, or a line up."
       (interactive) (horizon-ui--arrow 'up -1 #'previous-line))
(defun horizon-ui-down () "Down in the part, the next place in a picture, or a line down."
       (interactive) (horizon-ui--arrow 'down 1 #'next-line))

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

(defun horizon-ui-press (event)
  "Begin a selection where the button goes down on text; EVENT is the press.
On a place nothing begins: a click there is a click however the hand
moves.  Anywhere else the mouse puts the cursor and selects, as it does
in every buffer."
  (interactive "e")
  (unless (horizon-ui--in-window event (horizon-ui--place-at event))
    (call-interactively (if (and (bound-and-true-p evil-local-mode)
                                 (fboundp 'evil-mouse-drag-region))
                            #'evil-mouse-drag-region
                          #'mouse-drag-region))
    ;; A click that selected nothing leaves nothing selected.  (Evil keeps
    ;; the mark active when the click has a command of its own, as here.)
    (when (and (region-active-p) (eql (mark t) (point)))
      (deactivate-mark))))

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
        (if (plist-get place :act) (horizon-ui--act (plist-get place :act))
          (horizon-ui-render)
          (horizon-ui--say place))))))

(defun horizon-ui--say-line-help (event)
  "Say the help of what EVENT is over in a mode line or a header line.
A view follows the mouse, so every movement is an event, and Emacs empties
the echo area for each; the help of a place is said only when it changes.
Without this the help of everything in the mode line was gone after the
first movement of the mouse on it, as long as a view was selected."
  (when-let* (((not (bound-and-true-p tooltip-mode)))
              (posn (event-start event))
              ((memq (posn-area posn) '(mode-line header-line tab-line)))
              (at (posn-string posn))
              (help (get-text-property (cdr at) 'help-echo (car at)))
              (words (if (functionp help)
                         (ignore-errors (funcall help (posn-window posn) (car at) (cdr at)))
                       help))
              ((stringp words)))
    (let ((message-log-max nil)) (message "%s" words))))

(defun horizon-ui-hover (event)
  "Light up the place in a picture the mouse is over; EVENT is the movement."
  (interactive "e")
  (horizon-ui--say-line-help event)
  (horizon-ui--in-window event
    (let* ((place (horizon-ui--place-at event))
           (spot (and (plist-get place :spot) place))
           ;; Words other parts follow the mouse on are lit like a place in
           ;; a picture: the view is drawn again when the mouse comes and goes.
           (key (cond (spot (horizon-ui--key spot))
                      ((plist-get place :lights) (horizon-ui--key place)))))
      (unless (equal key horizon-ui--hover)
        (setq horizon-ui--hover key)
        (horizon-ui-render))
      (let ((over (and place (horizon-ui--key place))))
        (unless (equal over horizon-ui--over)
          (setq horizon-ui--over over)
          (run-hook-with-args 'horizon-ui-over-functions place)))
      ;; Text says what it is by its help-echo; a picture's place here.
      ;; Said again with every movement: Emacs wipes the echo area when the
      ;; next one arrives, so words said once were gone before they were read.
      (let ((said (and spot key)))
        (cond (spot (horizon-ui--say spot))
              ((and (null place) horizon-ui--said) (horizon-ui--say nil)))
        (setq horizon-ui--said said))))
  (setq this-command last-command))

;;;; Menus

(defun horizon-ui--sentence (words)
  "WORDS with their first letter large, as a menu and a title begin."
  (if (string-empty-p words) words
    (concat (upcase (substring words 0 1)) (substring words 1))))

(defun horizon-ui--menu-items (place)
  "The items of the menu for PLACE (nil: for the view as a whole)."
  (let ((host (when-let* ((menu (plist-get horizon-ui-host :menu))) (funcall menu place)))
        (own (plist-get place :menu))
        (bar (cl-loop for entry in (horizon-ui--bar-entries)
                      unless (member (car entry) '("RET" "m"))
                      collect (cons (format "%s  (%s)" (horizon-ui--sentence (nth 1 entry)) (nth 0 entry))
                                    (nth 2 entry)))))
    (horizon-ui--tidy-menu
     (append (when-let* ((selected (horizon-ui-selection)))
              (list (cons "Copy the selection"
                          (lambda () (kill-new selected) (message "Copied the selection")))
                    "--"))
            (and place (plist-get place :act)
                 (list (cons (horizon-ui--sentence (or (plist-get place :does) "do it")) (plist-get place :act))))
            own
            (and (or own (plist-get place :act)) host (list "--"))
            host
            (and place (list "--" (cons "Copy what it says"
                                        (let ((text (or (plist-get place :text) (plist-get place :info)
                                                        (plist-get place :title) "")))
                                          (lambda () (kill-new (substring-no-properties text))
                                            (message "Copied"))))))
            (and bar (list "--"))
            bar))))

(defun horizon-ui--tidy-menu (items)
  "ITEMS of a menu without a line at its beginning or two lines in a row."
  (let (tidy)
    (dolist (item items)
      (unless (and (equal item "--") (or (null tidy) (equal (car tidy) "--")))
        (push item tidy)))
    (nreverse tidy)))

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
    (let* ((place (horizon-ui--place-at event))
           (point (posn-point (event-start event)))
           (selected (horizon-ui-selection))
           ;; Plain text is something too: the part that wrote it.
           (part (and (null place) (integerp point) (null (posn-area (event-start event)))
                      (horizon-ui-part-at point))))
      (cond (selected)
            (place (setq horizon-ui--focus (horizon-ui--key place)) (horizon-ui--show-focus))
            ((integerp point) (goto-char point)))
      (horizon-ui--popup event
                         (cond (selected "Selection")
                               ;; Its name; what it says stands in the echo area.
                               (place (substring-no-properties
                                       (horizon-ui-markup
                                        (or (plist-get place :title) (horizon-ui-describe place)))))
                               (part (plist-get part :title))
                               (t "Horizon"))
                         (horizon-ui--menu-items (or place part))))))

(defun horizon-ui-menu-here ()
  "Show what can be done with what the cursor is on, or with the selection."
  (interactive)
  (let ((place (or (horizon-ui-focused) (horizon-ui-part-at (point)))))
    ;; Where the cursor is, said as a click there: a menu takes a click or
    ;; offsets in a window, not the place alone.  Without a place in sight,
    ;; where the mouse is.
    (horizon-ui--popup (if-let* ((posn (and (display-graphic-p) (posn-at-point))))
                           (list 'mouse-3 posn)
                         t)
                       (cond ((horizon-ui-selection) "Selection")
                             (place (plist-get place :title))
                             (t "Horizon"))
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
          (list (list (if (plist-get place :arrows) "←↑↓→" "←/→") (or (plist-get place :arrows) "change")
                      #'horizon-ui-right)))
     ;; What the place brings along itself: lists of KEY, LABEL, WHAT, words.
     (and place (plist-get place :bar))
     (and (horizon-ui-changed-inputs)
          (list (list "0" "reset" #'horizon-ui-reset
                      "put every slider, choice and toggle here back to how it started")))
     (list (list "TAB" "next part" #'horizon-ui-next "go to the next part one can act on")
           (list "m" "menu" #'horizon-ui-menu-here "what can be done with what the cursor is on, or the selection")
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
                'help-echo (concat (propertize (horizon-ui--sentence label) 'face 'bold)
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
    ("h j k l" "The cursor goes anywhere" ignore :inapt-if always)
    ("<backtab>" "Part before" horizon-ui-previous :transient t)
    ("C-j" "Next place" horizon-ui-next-place :transient t)
    ("C-k" "Place before" horizon-ui-previous-place :transient t)
    ("<right>" "More, right" horizon-ui-right :transient t)
    ("<left>" "Less, left" horizon-ui-left :transient t)]
   ["Text"
    ("v" "Select, then ask (a) or copy (y)" ignore :inapt-if always)
    ("m" "Menu for it" horizon-ui-menu-here)]
   ["View"
    ("gr" "Draw again" horizon-ui-redraw)
    ("1…9" "Choose by number" ignore :inapt-if always)]])

(defun horizon-ui-help ()
  "Show everything that can be done in this view, with its keys."
  (interactive)
  (setq horizon-ui--help-buffer (current-buffer))
  (horizon-ui-dispatch))

(defun horizon-ui-redraw () "Draw the view again." (interactive) (horizon-ui-render))

(defun horizon-ui--redraw-shown ()
  "Draw every view that is in sight again: a formula's picture is ready."
  (dolist (window (window-list-1 nil 'never 'visible))
    (with-current-buffer (window-buffer window)
      (when (and (derived-mode-p 'horizon-ui-view-mode) horizon-ui--tree)
        (ignore-errors (horizon-ui-render))))))

(add-hook 'horizon-ui-math-ready-hook #'horizon-ui--redraw-shown)

;;;; The mode

(defvar horizon-ui-view-mode-map
  (let ((map (make-sparse-keymap)))
    ;; No parent: the keys of `special-mode' (h, g, <, >) would take
    ;; letters that move the cursor.
    (dolist (binding '(("q" . quit-window)
                       ("TAB" . horizon-ui-next) ("<tab>" . horizon-ui-next)
                       ("<backtab>" . horizon-ui-previous) ("S-TAB" . horizon-ui-previous)
                       ;; The letters that move the cursor, select and search
                       ;; are left to Evil and Emacs: the cursor is the
                       ;; learner's.  Arrows change what has something to
                       ;; change and move the cursor everywhere else.
                       ("C-j" . horizon-ui-next-place) ("C-k" . horizon-ui-previous-place)
                       ("<down>" . horizon-ui-down) ("<up>" . horizon-ui-up)
                       ("<left>" . horizon-ui-left) ("<right>" . horizon-ui-right)
                       ("RET" . horizon-ui-activate) ("<return>" . horizon-ui-activate)
                       ("m" . horizon-ui-menu-here) ("?" . horizon-ui-help)
                       ("g r" . horizon-ui-redraw) ("0" . horizon-ui-reset)
                       ("<mouse-1>" . horizon-ui-click) ("<mouse-2>" . horizon-ui-click)
                       ;; On a place nothing begins when the button goes down:
                       ;; a click is a click however the hand moves.  On text
                       ;; the mouse selects.
                       ("<down-mouse-1>" . horizon-ui-press) ("<drag-mouse-1>" . horizon-ui-click)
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

(define-derived-mode horizon-ui-view-mode nil "Horizon"
  "A view made of Horizon's parts.
\\{horizon-ui-view-mode-map}"
  (setq buffer-read-only t)
  ;; The place the keyboard is on keeps some lines around it in sight.
  (setq-local scroll-margin 4 scroll-conservatively 101)
  ;; The cursor is seen and goes anywhere: text is read, selected, copied
  ;; and asked about where it stands.
  (setq-local truncate-lines t
              cursor-in-non-selected-windows nil
              track-mouse t
              line-spacing 0.15
              show-trailing-whitespace nil
              mouse-highlight t)
  (setq horizon-ui--values (make-hash-table :test #'equal))
  ;; The cursor says where one is; a whole line lit up across pictures and
  ;; margins says nothing more.
  (setq-local hl-line-range-function (lambda () (cons (point-min) (point-min))))
  (add-hook 'post-command-hook #'horizon-ui--follow nil t)
  (add-hook 'window-size-change-functions #'horizon-ui--resized nil t))

(put 'horizon-ui-view-mode 'mode-class 'special)

(defun horizon-ui--resized (window)
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when horizon-ui--tree (horizon-ui-render)))))

(with-eval-after-load 'evil
  (evil-set-initial-state 'horizon-ui-view-mode 'normal)
  (evil-make-overriding-map horizon-ui-view-mode-map 'normal)
  ;; With something selected the menu is about the selection.
  (evil-define-key* 'visual horizon-ui-view-mode-map (kbd "m") #'horizon-ui-menu-here)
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

(defun horizon-ui-put-node (id node)
  "Put NODE where the node called ID is in this buffer's view, and draw it.
The rest of the view stays as it is, and where one was in it.  NODE is
checked first; it keeps the name ID.  Returns non-nil if there was such a
node and NODE could be shown."
  (when-let* ((old (and horizon-ui--index (gethash id horizon-ui--index)))
              (new (car (horizon-ui-check (plist-put (copy-sequence node) :id id)))))
    ;; In place: whoever holds the old node holds the new one.
    (setcar old (car new))
    (setcdr old (cdr new))
    (setq horizon-ui--index (make-hash-table :test #'equal))
    (horizon-ui-walk horizon-ui--tree (lambda (node) (puthash (horizon-ui-id node) node horizon-ui--index)))
    (horizon-ui-render)
    t))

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
