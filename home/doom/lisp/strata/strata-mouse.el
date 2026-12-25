;;; strata-mouse.el --- The mouse in the list of turns and the timeline -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; Whatever the mouse is over says in the echo area what it is and what a
;; click does: cards and their buttons, pauses, the legend and the strip of
;; activity above, the lines of the list, and the preview in the text.
;;
;;   left     choose; on a button: do it; twice: go to the place
;;   middle   mark a card; on a name in the legend: only this author
;;   right    a menu for what is under the mouse, also beside the cards
;;   Ctrl and wheel, or a pinch     larger or smaller, down to one line each
;;   dragged over the strip         runs through the time
;;   back and forward buttons       the same author's next and previous turn
;;
;; Loaded by strata-timeline.el, which draws.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'strata)
(require 'strata-timeline)

;;;; What is said

(defun strata-mouse--time (turn)
  "When TURN was, with its day if that isn't today."
  (let* ((system-time-locale "C") (begin (/ (strata-turn-begin turn) 1000)) (end (/ (strata-turn-end turn) 1000))
         (from (format-time-string (if (equal (format-time-string "%F" begin) (format-time-string "%F")) "%H:%M" "%a %-d %b %H:%M") begin))
         (to (format-time-string "%H:%M" end)))
    (concat from
            (if (string-suffix-p to from) "" (concat "–" to))
            (if (< (- end begin) 60) "" (format " (%s)" (strata-timeline--span (- end begin)))))))

(defun strata-mouse--fit (facts sample &rest hints)
  "FACTS, as much of SAMPLE as fits into the echo area, and one of HINTS.
That is the first with which all facts fit, else the last."
  (let* ((facts (string-join (delq nil (mapcar (lambda (fact) (and fact (not (string-empty-p fact)) fact)) facts)) "  "))
         (width (max 40 (- (frame-width) 2)))
         (hint (or (seq-find (lambda (hint) (<= (+ 3 (string-width facts) (string-width hint)) width)) hints)
                   (car (last hints))))
         (hint (if hint (propertize (concat "   " hint) 'face 'shadow) ""))
         (room (- width (string-width facts) (string-width hint) 6)))
    (when (and sample (> room 12) (not (string-blank-p sample)))
      (setq facts (concat facts "  " (propertize (concat "“" (truncate-string-to-width sample room nil nil "…") "”") 'face 'italic))))
    (when (> (+ (string-width facts) (string-width hint)) width)
      (setq facts (truncate-string-to-width facts (max 20 (- width (string-width hint))) nil nil "…")))
    (concat facts hint)))

(defun strata-mouse--sample (turn)
  "What TURN wrote, in one line."
  (string-trim (replace-regexp-in-string "[ \t\n]+" " " (or (strata-turn-sample turn) ""))))

(defun strata-mouse--facts (turn &optional timeline)
  "What there is to say about TURN, as a list of strings.
TIMELINE non-nil: also what only the timeline knows, in its buffer."
  (let* ((who (strata-turn-who turn)) (took (and timeline strata-timeline--took (gethash turn strata-timeline--took)))
         (model (plist-get who :model)))
    (list (propertize (strata--name who) 'face
                      (if timeline (list :weight 'bold :foreground (strata-timeline--colour-of turn)) 'bold))
          (and model (concat (strata-timeline-model model)
                             (if-let* ((version (plist-get who :version))) (format " (version %s)" version) "")))
          (strata-mouse--time turn)
          (string-join (delq nil (list (let ((new (strata--amount (strata-turn-new turn) "+"))) (and (not (string-empty-p new)) (propertize new 'face 'success)))
                                       (let ((gone (strata--amount (strata-turn-gone turn) "−"))) (and (not (string-empty-p gone)) (propertize gone 'face 'error)))
                                       (format "in %d edit%s" (strata-turn-count turn) (if (= 1 (strata-turn-count turn)) "" "s"))))
                       " ")
          (cond (took (format "takes back %s, %s" (strata--name (strata-turn-who took)) (strata-mouse--time took)))
                ((strata-turn-commands turn) (concat "with " (string-join (seq-take (strata-turn-commands turn) 3) ", "))))
          (and timeline
               (if strata--everywhere (string-join (strata-timeline--files turn) ", ")
                 (when-let* ((places (cdr (strata-timeline--places turn)))) (concat "§ " (string-join places " · ")))))
          (and timeline (not strata--everywhere) (strata--taken-p turn strata-timeline--pairs) (propertize "taken back" 'face 'success))
          (and (memq turn strata--marked) (propertize "marked" 'face 'warning)))))

(defun strata-mouse--about-card (turn)
  "What is said when the mouse is over the card of TURN."
  (strata-mouse--fit (strata-mouse--facts turn t) (strata-mouse--sample turn)
                     "click: show it   twice: go there   middle: mark   right: menu" "right: menu"))

(defun strata-mouse--about-button (command turn)
  "What is said when the mouse is over the button for COMMAND on TURN's card."
  (pcase-let* ((`(,key ,label ,help) (cdr (assq command strata-timeline--buttons)))
               (undone (and (eq command 'strata-timeline-take-back) (not strata--everywhere)
                            (or (gethash turn strata-timeline--took) (strata--taken-p turn strata-timeline--pairs)))))
    (when undone (setq label "Bring back" help "Bring back what was taken back here"))
    (strata-mouse--fit
     (list (propertize label 'face 'bold) (concat help ".")
           (concat (strata--name (strata-turn-who turn)) ", " (strata-mouse--time turn) ", "
                   (string-trim (concat (strata--amount (strata-turn-new turn) "+") " " (strata--amount (strata-turn-gone turn) "−")))))
     nil (format "click or %s   M-x %s" key command) (format "key %s" key))))

(defun strata-mouse--about-author (key)
  "What is said when the mouse is over the author KEY in the legend."
  (pcase-let* ((`(,_ ,count ,who ,colour) (assoc key strata-timeline--agents))
               (turns (cl-remove-if-not (lambda (turn) (equal key (strata-timeline--key turn))) strata-timeline--all)))
    (strata-mouse--fit
     (list (propertize (strata--name who) 'face (list :weight 'bold :foreground colour))
           (and (plist-get who :model) (concat (plist-get who :model) (if-let* ((version (plist-get who :version))) (format " (version %s)" version) "")))
           (format "%d turn%s" count (if (= 1 count) "" "s"))
           (concat (strata--amount (cl-reduce #'+ turns :key #'strata-turn-new) "+") " " (strata--amount (cl-reduce #'+ turns :key #'strata-turn-gone) "−"))
           (when turns (concat "last " (strata-mouse--time (car turns)))))
     nil (if (member key strata-timeline--hidden) "hidden   click: show again   right: menu"
           "click: hide   middle: only this one   right: menu"))))

(defun strata-mouse--about-gap (row)
  "What is said when the mouse is over ROW, a pause or a new day."
  (strata-mouse--fit (list (plist-get row :gap)) nil "right: menu"))

;;;; What is under the mouse

(defun strata-mouse--shown-spots ()
  "The turns in the strip of activity that aren't hidden, as (X . TURN)."
  (cl-remove-if-not (lambda (spot) (strata-timeline--shown-p (cdr spot))) (plist-get strata-timeline--head :spots)))

(defun strata-mouse--nearest (x)
  "The turn nearest to X, in pixels, in the strip of activity."
  (let ((part (/ (- x (plist-get strata-timeline--head :left)) (float (plist-get strata-timeline--head :room)))) best least)
    (pcase-dolist (`(,at . ,turn) (strata-mouse--shown-spots))
      (let ((far (abs (- at part)))) (when (or (null least) (< far least)) (setq best turn least far))))
    best))

(defun strata-mouse--head-at (event)
  "What of the head EVENT is over: (author . KEY), (turn . TURN) or nil."
  (pcase-let ((`(,x . ,y) (posn-object-x-y (event-start event))))
    (when (and x y strata-timeline--head)
      (if (> y (plist-get strata-timeline--head :split))
          (when-let* ((chip (cl-find-if (lambda (chip) (and (<= (nth 0 chip) x (nth 2 chip)) (<= (nth 1 chip) y (nth 3 chip))))
                                        (plist-get strata-timeline--head :chips))))
            (cons 'author (nth 4 chip)))
        (when-let* ((turn (strata-mouse--nearest x))) (cons 'turn turn))))))

(defun strata-mouse--in-head-p (event)
  "Non-nil if EVENT is over the head."
  (eq 'header-line (posn-area (event-start event))))

(defun strata-mouse--row (event)
  "The row EVENT is over, also beside its cards."
  (let ((point (posn-point (event-start event))))
    (when-let* (((integer-or-marker-p point)) ((not (strata-mouse--edge-p event)))
                (n (get-text-property point 'strata-row)) ((< n (length strata-timeline--rows))))
      (aref strata-timeline--rows n))))

(defun strata-mouse--edge-p (event)
  "Non-nil if EVENT is over the head or the mode line."
  (memq (posn-area (event-start event)) '(header-line mode-line left-margin right-margin)))

(defvar-local strata-mouse--said nil "What was said last, as ((WHAT) . TEXT).")

(defun strata-mouse--say (what text)
  "Show in the echo area what TEXT, a function, returns; WHAT it is about.
The text is made only when the mouse gets over something else."
  (unless (minibufferp (window-buffer (selected-window)))
    (unless (equal what (caar strata-mouse--said))
      (setq strata-mouse--said (cons (list what) (and what (funcall text)))))
    (let ((message-log-max nil))
      (if-let* ((said (cdr strata-mouse--said)))
          ;; Each command, also this one, empties the echo area before.
          (unless (equal said (current-message)) (message "%s" said))
        (when (current-message) (message nil))))))

(defun strata-mouse--light-author (key)
  "Light up the author KEY in the head, or none."
  (unless (equal key strata-timeline--chip)
    (setq strata-timeline--chip key)
    (strata-timeline--set-head)
    (force-mode-line-update)))

(defun strata-mouse-hover (event)
  "Light up the card under the mouse and say what is there; EVENT is the movement."
  (interactive "e")
  (let ((window (posn-window (event-start event))))
    (when (and (windowp window) (with-current-buffer (window-buffer window) (derived-mode-p 'strata-timeline-mode)))
      (with-current-buffer (window-buffer window)
        (if (strata-mouse--in-head-p event)
            (let ((there (strata-mouse--head-at event)))
              (strata-mouse--light nil nil)
              (strata-mouse--light-author (and (eq 'author (car there)) (cdr there)))
              (strata-mouse--say there
                                 (lambda ()
                                   (pcase there
                                     (`(author . ,key) (strata-mouse--about-author key))
                                     (`(turn . ,turn) (strata-mouse--fit (strata-mouse--facts turn t) (strata-mouse--sample turn)
                                                                         "click: go to it   drag: run through the time" "click, drag"))))))
          (let* ((now (strata-timeline--under event)) (area (and now (posn-area (event-start event))))
                 (button (and area (string-prefix-p "strata-button-" (symbol-name area)) area))
                 (row (strata-mouse--row event)))
            (strata-mouse--light-author nil)
            (strata-mouse--light now button)
            (strata-mouse--say
             (cond (now (list now button (plist-get (aref strata-timeline--rows (car now)) (cdr now))
                              (length strata--marked)))
                   ((plist-get row :gap) row))
             (lambda ()
               (if (not now) (strata-mouse--about-gap row)
                 (let ((turn (plist-get (aref strata-timeline--rows (car now)) (cdr now))))
                   (if button (strata-mouse--about-button (intern (string-remove-prefix "strata-button-" (symbol-name button))) turn)
                     (strata-mouse--about-card turn)))))))))))
  (setq this-command last-command))

(defun strata-mouse--light (card button)
  "Draw CARD, a (LINE . SIDE), and its BUTTON as under the mouse."
  (let ((old strata-timeline--hover))
    (unless (and (equal card old) (eq button strata-timeline--button))
      (setq strata-timeline--hover card strata-timeline--button button)
      (strata-timeline--redraw (car old) (car card)))))

;;;; Clicks

(defmacro strata-mouse--there (event &rest body)
  "Select the window of EVENT and do BODY."
  (declare (indent 1) (debug t))
  `(progn (select-window (posn-window (event-start ,event))) ,@body))

(defun strata-mouse-head-press (event)
  "Go to the moment under the mouse and follow it while it is dragged.
On a name in the legend: hide or show that author.  EVENT is the press."
  (interactive "e")
  (strata-mouse--there event
    (pcase (strata-mouse--head-at event)
      (`(author . ,key) (strata-timeline--toggle key))
      (`(turn . ,turn)
       (strata-timeline--to-turn turn)
       (let ((left (car (window-inside-pixel-edges))) (frame (selected-frame)) (track-mouse t) (at turn))
         (redisplay)
         (while (let ((next (read-event)))
                  (when (memq (car-safe next) '(mouse-movement switch-frame))
                    ;; Also when the mouse slips off the strip.
                    (pcase-let ((`(,on ,x . ,_) (mouse-pixel-position)))
                      (when (and x (eq on frame))
                        (let ((there (strata-mouse--nearest (- x left))))
                          (when (and there (not (eq there at)))
                            (setq at there)
                            (strata-timeline--to-turn there)
                            (let ((message-log-max nil)) (message "%s" (strata-mouse--fit (strata-mouse--facts there t) (strata-mouse--sample there))))
                            (unless (input-pending-p) (redisplay))))))
                    t)))
         (strata--moved))))))

(defun strata-mouse-mark (event)
  "Mark the card under the mouse, or no longer.
On a name in the legend: show only that author, or all again.
EVENT is the click."
  (interactive "e")
  (strata-mouse--there event
    (if (strata-mouse--in-head-p event)
        (pcase (strata-mouse--head-at event)
          (`(author . ,key) (strata-mouse--only key)))
      (if-let* ((card (strata-timeline--under event)) (turn (plist-get (aref strata-timeline--rows (car card)) (cdr card))))
          (progn
            (setq strata--marked (if (memq turn strata--marked) (remq turn strata--marked) (cons turn strata--marked)))
            (strata-timeline--redraw (car card))
            (message "%s" (if strata--marked (format "%d marked; u takes back all of them" (length strata--marked)) "None marked")))
        (message "Middle click on a card marks it")))))

(defun strata-mouse--only (key)
  "Show only the author KEY, or all if that is so already."
  (let ((others (remove key (mapcar #'car strata-timeline--agents))) (turn (get-text-property (line-beginning-position) 'strata-turn)))
    (setq strata-timeline--hidden (unless (null (cl-set-exclusive-or others strata-timeline--hidden :test #'equal)) others))
    (strata-timeline--filled turn)))

(defun strata-mouse--on-turn (event command)
  "Choose the card under EVENT, if there is one, and call COMMAND."
  (strata-mouse--there event
    (when (strata-timeline--under event) (strata-timeline-click event))
    (call-interactively command)))

(defun strata-mouse-back (event)
  "Go to the next older turn of the same author; EVENT is the click."
  (interactive "e")
  (strata-mouse--on-turn event #'strata-timeline-next-same))

(defun strata-mouse-forward (event)
  "Go to the next newer turn of the same author; EVENT is the click."
  (interactive "e")
  (strata-mouse--on-turn event #'strata-timeline-previous-same))

;;;; Menus

(defun strata-mouse--popup (event title items &optional more)
  "Show a menu with TITLE at EVENT and return the command chosen, or nil.
ITEMS are (LABEL . COMMAND), (\"--\") is a line.  MORE is (LABEL . ITEMS), a menu
of its own at the end."
  (let ((n 0) commands)
    (cl-labels ((menu (title items)
                  (let ((map (make-sparse-keymap title)))
                    (dolist (item (reverse items) map)
                      (let ((id (intern (format "item-%d" (cl-incf n)))))
                        (cond ((equal (car item) "--") (define-key map (vector id) '(menu-item "--")))
                              ((consp (cdr item)) (define-key map (vector id) (list 'menu-item (car item) (menu (car item) (cdr item)))))
                              (t (push (cons id (cdr item)) commands)
                                 (define-key map (vector id) (list 'menu-item (car item) (cdr item))))))))))
      (let ((chosen (x-popup-menu event (menu title (append items (and more (list '("--") more)))))))
        (cdr (assq (car (last chosen)) commands))))))

(defun strata-mouse--general ()
  "The items that concern the whole timeline."
  `(("Whose turns…" . strata-timeline-filter) ("Only turns with the words…" . strata-timeline-search)
    ,@(when (or strata-timeline--hidden strata-timeline--words) '(("Show all again" . strata-mouse-all)))
    (,(if strata--everywhere "Only this document" "All documents") . strata-everywhere)
    ("Look further back" . strata-more) ("Read again" . strata-refresh) ("--")
    ("Larger" . strata-timeline-larger) ("Smaller" . strata-timeline-smaller)
    (,(if strata-timeline--compact "Cards" "One line each") . strata-timeline-zoom) ("As a plain list" . strata-timeline-to-list) ("--")
    ("Versions of the whole project…" . strata-versions) ("Sort the changes into commits…" . strata-list-commit) ("--")
    ("All keys" . strata-help) ("Manual" . strata-info) ("Close" . strata-quit)))

(defun strata-mouse--of-turn (turn)
  "The items for the card of TURN."
  (append
   (mapcar (lambda (button) (cons (nth 2 button) (car button))) (strata-timeline--buttons-for turn))
   '(("--"))
   `(("Next place it changed" . strata-next-place) ("Take back only the place shown" . strata-take-back-place)
     ("Take back only this section" . strata-take-back-section)
     ("Take back all of this author since then" . strata-take-back-since)
     (,(if (memq turn strata--marked) "No longer marked" "Mark, to take back several") . strata-timeline-mark) ("--")
     ("Only this author, or all" . strata-timeline-only)
     ("This author's turn before" . strata-timeline-next-same) ("This author's turn after" . strata-timeline-previous-same)
     ("Play from here to now" . strata-timeline-play)
     ("Copy what it wrote" . strata-mouse-copy))))

(defun strata-mouse-menu (event)
  "Offer what can be done with what is under the mouse; EVENT is the press."
  (interactive "e")
  (strata-mouse--there event
		       (let* ((head (and (strata-mouse--in-head-p event) (strata-mouse--head-at event)))
			      (turn (cond ((eq 'turn (car head)) (strata-timeline--to-turn (cdr head)) (cdr head))
					  ((and (null head) (strata-timeline-click event)) (strata--turn))))
			      (general (strata-mouse--general))
			      (command
			       (cond ((eq 'author (car head))
				      (let ((key (cdr head)))
					(strata-mouse--popup
					 event (strata--name (nth 2 (assoc key strata-timeline--agents)))
					 `((,(if (member key strata-timeline--hidden) "Show" "Hide") . ,(lambda () (interactive) (strata-timeline--toggle key)))
					   ("Only this author, or all" . ,(lambda () (interactive) (strata-mouse--only key)))
					   ("Go to the newest turn" . ,(lambda () (interactive) (strata-mouse--newest key))))
					 (cons "Timeline" general))))
				     (turn (strata--moved) (redisplay)
					   (strata-mouse--popup event (concat (strata--name (strata-turn-who turn)) ", " (strata-mouse--time turn))
								(strata-mouse--of-turn turn) (cons "Timeline" general)))
				     (t (strata-mouse--popup event "Timeline" general)))))
			 (when command (call-interactively command)))))

(defun strata-mouse--newest (key)
  "Go to the newest turn of the author KEY, showing them again if hidden."
  (when (member key strata-timeline--hidden) (strata-timeline--toggle key))
  (when-let* ((turn (cl-find key strata--turns :key #'strata-timeline--key :test #'equal)))
    (strata-timeline--to-turn turn)))

(defun strata-mouse-all ()
  "Show the turns of all authors with any words again."
  (interactive nil strata-timeline-mode)
  (let ((turn (get-text-property (line-beginning-position) 'strata-turn)))
    (setq strata-timeline--hidden nil strata-timeline--words nil)
    (strata-timeline--filled turn)))

(defun strata-mouse-copy ()
  "Copy how the text this turn wrote begins."
  (interactive nil strata-list-mode)
  (kill-new (or (strata-turn-sample (strata--turn)) (user-error "It wrote nothing")))
  (message "Copied: %s" (truncate-string-to-width (strata-mouse--sample (strata--turn)) 60 nil nil "…")))

;;;; Larger and smaller

(defvar-local strata-mouse--turned 0 "How far the wheel turned since the last step.")
(defvar-local strata-mouse--pinched 1.0 "How far the fingers were apart at the last step.")

(defun strata-mouse--zoom (event step)
  "Zoom by STEP and keep the row under EVENT where it is."
  (strata-mouse--there event
		       (let* ((posn (event-start event)) (point (posn-point posn)) (y (or (cdr (posn-x-y posn)) 0))
			      (row (and (integer-or-marker-p point) (line-number-at-pos point))))
			 (when (and (strata-timeline--zoom-by step) row (display-graphic-p))
			   (save-excursion
			     (goto-char (point-min))
			     (forward-line (max 0 (- row 1 (floor y (strata-timeline--height)))))
			     (set-window-start nil (point) t))))))

(defun strata-mouse-wheel (event)
  "Make the timeline larger or smaller; EVENT is the turn of the wheel."
  (interactive "e")
  (with-current-buffer (window-buffer (posn-window (event-start event)))
    (let ((way (if (eq 'wheel-up (event-basic-type event)) 1 -1)) (pixels (cdr-safe (nth 4 event))))
      ;; Some wheels and all touchpads send many small steps.
      (setq strata-mouse--turned (if pixels (+ pixels (if (> (* way strata-mouse--turned) 0) strata-mouse--turned 0)) (* way 60)))
      (when (>= (abs strata-mouse--turned) 60)
        (setq strata-mouse--turned 0)
        (strata-mouse--zoom event way)))))

(defun strata-mouse-pinch (event)
  "Make the timeline larger or smaller as two fingers move; EVENT says how far."
  (interactive "e")
  (with-current-buffer (window-buffer (posn-window (event-start event)))
    (when-let* ((scale (nth 4 event)))
      ;; A new pinch begins at 1.
      (when (< (abs (- scale 1)) 0.02) (setq strata-mouse--pinched 1.0))
      (let ((ratio (/ scale strata-mouse--pinched)))
        (when (or (> ratio 1.2) (< ratio 0.83))
          (setq strata-mouse--pinched scale)
          (strata-mouse--zoom event (if (> ratio 1) 1 -1)))))))

;;;; The plain list, and the preview in the text

(defun strata-mouse-list-menu (event)
  "Offer what can be done with the turn under the mouse; EVENT is the press."
  (interactive "e")
  (strata-mouse--there event
		       (when (integer-or-marker-p (posn-point (event-start event))) (goto-char (posn-point (event-start event))) (forward-line 0))
		       (let ((turn (get-text-property (line-beginning-position) 'strata-turn)))
			 (when turn (strata--moved) (when (fboundp 'hl-line-highlight) (hl-line-highlight)) (redisplay))
			 (when-let* ((general
				      `((,(if strata--everywhere "Only this document" "All documents") . strata-everywhere) ("Look further back" . strata-more)
					("As a timeline" . strata-list-timeline) ("Versions of the whole project…" . strata-versions)
					("Sort the changes into commits…" . strata-list-commit) ("--")
					("All keys" . strata-help) ("Manual" . strata-info) ("Close" . strata-quit)))
				     (command
				      (if (not turn) (strata-mouse--popup event "strata" general)
					(strata-mouse--popup
					 event (concat (strata--name (strata-turn-who turn)) ", " (strata-mouse--time turn))
					 '(("Go there" . strata-go) ("Take back" . strata-take-back) ("Only the place shown" . strata-take-back-place)
					   ("Only this section" . strata-take-back-section) ("All of this author since then" . strata-take-back-since)
					   ("Mark, or not" . strata-mark) ("--") ("The text as it was then" . strata-as-it-was) ("Diff" . strata-diff)
					   ("Copy what it wrote" . strata-mouse-copy))
					 (cons "List" general)))))
			   (call-interactively command)))))

(defun strata-mouse-list-mark (event)
  "Mark the turn under the mouse, or no longer; EVENT is the click."
  (interactive "e")
  (strata-mouse--there event
		       (goto-char (posn-point (event-start event)))
		       (strata-mark)
		       (forward-line -1)))

(defun strata-mouse-list-go (event)
  "Go to where the turn under the mouse wrote; EVENT is the double click."
  (interactive "e")
  (strata-mouse--there event
		       (goto-char (posn-point (event-start event)))
		       (strata--moved)
		       (strata-go)))

(defun strata-mouse-help-line (_window object position)
  "What is said of the line at POSITION in OBJECT, the list."
  (when-let* (((bufferp object)) (turn (get-text-property position 'strata-turn object)))
    (with-current-buffer object
      (strata-mouse--fit (strata-mouse--facts turn) (strata-mouse--sample turn)
                         "click: show it   twice: go there   middle: mark   right: menu" "right: menu"))))

;;;; Keys

(pcase-dolist (`(,key . ,command)
               '(("<down-mouse-3>" . strata-mouse-list-menu) ("<mouse-3>" . ignore)
                 ("<mouse-2>" . strata-mouse-list-mark) ("<double-mouse-1>" . strata-mouse-list-go)))
  (define-key strata-list-mode-map (kbd key) command))

(pcase-dolist (`(,key . ,command)
               '(("<mouse-movement>" . strata-mouse-hover) ("<down-mouse-3>" . strata-mouse-menu) ("<mouse-3>" . ignore)
                 ("<mouse-2>" . strata-mouse-mark) ("<down-mouse-2>" . ignore) ("<double-mouse-1>" . ignore)
                 ("<mouse-8>" . strata-mouse-back) ("<mouse-9>" . strata-mouse-forward)
                 ("C-<wheel-up>" . strata-mouse-wheel) ("C-<wheel-down>" . strata-mouse-wheel) ("<pinch>" . strata-mouse-pinch)))
  (define-key strata-timeline-mode-map (kbd key) command)
  ;; Each part of a picture has a name of its own, which comes before the event.
  (dolist (area (append '(strata-card-left strata-card-right)
                        (mapcar (lambda (button) (intern (format "strata-button-%s" (car button)))) strata-timeline--buttons)))
    (unless (equal key "<double-mouse-1>")
      (define-key strata-timeline-mode-map (vconcat (vector area) (kbd key)) command))))

(pcase-dolist (`(,key . ,command)
               '(("<mouse-movement>" . strata-mouse-hover) ("<down-mouse-1>" . strata-mouse-head-press) ("<mouse-1>" . ignore) ("<drag-mouse-1>" . ignore)
                 ("<mouse-2>" . strata-mouse-mark) ("<down-mouse-2>" . ignore) ("<down-mouse-3>" . strata-mouse-menu) ("<mouse-3>" . ignore)
                 ("C-<wheel-up>" . strata-mouse-wheel) ("C-<wheel-down>" . strata-mouse-wheel)))
  (define-key strata-timeline-mode-map (vconcat [header-line] (kbd key)) command))

(provide 'strata-mouse)
;;; strata-mouse.el ends here
