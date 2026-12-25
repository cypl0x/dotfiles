;;; horizon-indicator.el --- What Horizon does in the background, in the mode line -*- lexical-binding: t; -*-

;;; Commentary:

;; Horizon asks the model beside your work: a course is planned, its lessons
;; are composed one after the other, an icon is drawn, the tutor answers.
;; This shows it wherever you are, in the mode line (where Emacs says what
;; goes on in the background; a header would cost a line in every window,
;; something floating would lie on your text):
;;
;;   a small sun on its horizon     nothing is being made
;;   one arc that goes round        one request, with what it is for
;;   several arcs and their number  several at once
;;   a check for a moment           the last one came back
;;   a mark that stays              one failed; it goes when you looked
;;
;; The mouse on it says all of it in detail, a click shows the view with
;; every request, its time and its tokens (`horizon-progress'), the right
;; button has a menu.  In a terminal it is a letter that goes round.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-author)
(require 'horizon-ui-figure)

(declare-function horizon-progress "horizon-views")
(declare-function horizon-usage "horizon-usage")
(declare-function horizon-select-model "horizon-views" (model))
(declare-function horizon-select-effort "horizon-views" (effort))
(declare-function horizon "horizon")

(defcustom horizon-indicator 'always
  "When the mode line shows what Horizon does in the background.
`always', `busy' (only while something is being made, and when something
failed) or nil."
  :type '(choice (const always) (const busy) (const :tag "Never" nil)) :group 'horizon)

(defvar horizon-indicator--timer nil "The timer that lets the indicator go round.")
(defvar horizon-indicator--tick 0 "How often that timer ran.")
(defvar horizon-indicator--ended nil "When the last request came back, while that is shown.")
(defvar horizon-indicator--failed nil "Non-nil: a request failed and nobody looked yet.")

(defun horizon-indicator--flying ()
  "The requests that wait for the model now, oldest first."
  (reverse (seq-filter (lambda (request) (eq (plist-get request :state) 'flying)) horizon-author--requests)))

(defun horizon-indicator-state ()
  "What there is to show: a cons of a word and how many requests wait.
The word is `idle', `one', `many', `done' or `failed'."
  (let ((count (length (horizon-indicator--flying))))
    (cons (cond ((> count 1) 'many)
                ((= count 1) 'one)
                (horizon-indicator--failed 'failed)
                (horizon-indicator--ended 'done)
                (t 'idle))
          count)))

;;;; How it looks

(defun horizon-indicator--arc (from sweep radius)
  "An SVG path for an arc of RADIUS around the middle.
It begins at the angle FROM and goes over SWEEP degrees."
  (cl-flet ((at (angle) (format "%.2f %.2f"
                                (+ 12 (* radius (cos (degrees-to-radians angle))))
                                (+ 12 (* radius (sin (degrees-to-radians angle)))))))
    (format "<path d=\"M%s A%s %s 0 0 1 %s\"/>" (at from) radius radius (at (+ from sweep)))))

(defun horizon-indicator--svg (state count tick size)
  "The picture for STATE with COUNT requests at TICK, SIZE pixels large."
  (let* ((front (horizon-ui--front)) (faint (horizon-ui--muted))
         (accent (horizon-ui-series-colour 0))
         (good (horizon-ui-colour 'success :foreground "#4f8a4f"))
         (bad (horizon-ui-colour 'error :foreground "#c0392b"))
         (turn (* 30 (mod tick 12)))
         (body
          (pcase state
            ('idle (format "<g stroke=\"%s\"><path d=\"M6.5 15a5.5 5.5 0 0 1 11 0\"/><path d=\"M3 18.5h18 M12 5v2 M5.6 8.6l1.4 1.4 M18.4 8.6l-1.4 1.4\"/></g>" faint))
            ('done (format "<circle cx=\"12\" cy=\"12\" r=\"8.5\" stroke=\"%s\" stroke-opacity=\"0.35\"/><path stroke=\"%s\" stroke-width=\"2.4\" d=\"M7.8 12.4l2.9 2.9 5.6-6.2\"/>" good good))
            ('failed (format "<circle cx=\"12\" cy=\"12\" r=\"8.5\" stroke=\"%s\"/><path stroke=\"%s\" stroke-width=\"2.4\" d=\"M12 7v6 M12 16.4v.4\"/>" bad bad))
            (_ (let* ((arcs (max 1 (min 4 count)))
                      (sweep (/ 250.0 arcs))
                      ;; It breathes: the arcs grow and shrink while they turn.
                      (long (* sweep (+ 0.55 (* 0.35 (sin (degrees-to-radians (* 15 tick))))))))
                 (concat
                  (format "<circle cx=\"12\" cy=\"12\" r=\"8.5\" stroke=\"%s\" stroke-opacity=\"0.3\"/>" front)
                  (format "<g stroke=\"%s\" stroke-width=\"2.6\">%s</g>" accent
                          (mapconcat (lambda (n) (horizon-indicator--arc (+ turn (* n (/ 360.0 arcs))) long 8.5))
                                     (number-sequence 0 (1- arcs)) ""))
                  (format "<circle cx=\"12\" cy=\"12\" r=\"%.1f\" fill=\"%s\" stroke=\"none\"/>"
                          (+ 2.0 (* 0.7 (sin (degrees-to-radians (* 30 tick))))) accent)))))))
    (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" viewBox=\"0 0 24 24\"><g fill=\"none\" stroke-width=\"1.8\" stroke-linecap=\"round\" stroke-linejoin=\"round\">%s</g></svg>"
            size size body)))

(defun horizon-indicator--glyph (state count tick)
  "The indicator for STATE with COUNT requests at TICK, as a string."
  (if (and (display-graphic-p) (image-type-available-p 'svg))
      (propertize "*" 'display (create-image (horizon-indicator--svg state count tick (max 12 (- (frame-char-height) 2)))
                                             'svg t :ascent 'center :scale 1))
    (pcase state
      ('idle "☼")
      ('done (propertize "✓" 'face 'success))
      ('failed (propertize "!" 'face 'error))
      (_ (propertize (string (aref "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏" (mod tick 10))) 'face 'horizon-ui-accent)))))

(defun horizon-indicator--age (request)
  (let ((seconds (- (float-time) (plist-get request :started))))
    (if (< seconds 90) (format "%d s" seconds) (format "%d min" (round seconds 60)))))

(defun horizon-indicator-words ()
  "All of it in words: what waits, how far the courses are, what it took."
  (let* ((flying (horizon-indicator--flying))
         (usage (horizon-author-usage))
         (lines nil))
    (push (pcase (length flying)
            (0 "Horizon: nothing is being made")
            (1 "Horizon: one thing is being made")
            (n (format "Horizon: %d things are being made at once" n)))
          lines)
    (dolist (request flying)
      (push (format "  %s   %s   since %s" (plist-get request :what) (horizon-author-by request)
                    (horizon-indicator--age request))
            lines))
    (dolist (course (ignore-errors (horizon-courses)))
      (let ((outlook (horizon-author-outlook course)))
        (when (or (plist-get outlook :whole) (> (plist-get outlook :flying) 0) (plist-get outlook :failed))
          (push (format "\"%s\": %d of %d lessons composed%s%s"
                        (plist-get course :title) (plist-get outlook :ready) (plist-get outlook :all)
                        (if-let* ((seconds (plist-get outlook :seconds)))
                            (format ", about %d min left" (max 1 (round seconds 60)))
                          "")
                        (if-let* ((failed (plist-get outlook :failed))) (format ", %d could not be made" (length failed)) ""))
                lines))))
    (when-let* ((last (seq-find (lambda (request) (eq (plist-get request :state) 'failed)) horizon-author--requests))
                (horizon-indicator--failed))
      (push (format "Failed: %s (%s)" (plist-get last :what) (plist-get last :why)) lines))
    (when (> (plist-get usage :count) 0)
      (push (format "In this Emacs: %d requests, %s tokens in, %s out, %d min of the model"
                    (plist-get usage :count) (horizon-indicator-count (plist-get usage :input))
                    (horizon-indicator-count (plist-get usage :output)) (round (plist-get usage :seconds) 60))
            lines))
    (push "click: all of it in detail   right click: menu" lines)
    (string-join (nreverse lines) "\n")))

(defun horizon-indicator-line ()
  "The most important of `horizon-indicator-words', on one line."
  (let* ((flying (horizon-indicator--flying))
         (usage (horizon-author-usage))
         (last (seq-find (lambda (request) (eq (plist-get request :state) 'failed)) horizon-author--requests)))
    (string-join
     (delq nil
           (list (if flying
                     (concat "Horizon is making "
                             (mapconcat (lambda (request)
                                          (format "%s (%s)" (plist-get request :what) (horizon-indicator--age request)))
                                        (seq-take flying 3) ", ")
                             (and (nthcdr 3 flying) (format " and %d more" (- (length flying) 3))))
                   "Horizon: nothing is being made")
                 (and last horizon-indicator--failed (format "failed: %s" (plist-get last :what)))
                 (and (> (plist-get usage :count) 0)
                      (format "%d requests, %s tokens in, %s out" (plist-get usage :count)
                              (horizon-indicator-count (plist-get usage :input))
                              (horizon-indicator-count (plist-get usage :output))))
                 "click: all of it   right click: menu"))
     "   ·   ")))

(defun horizon-indicator-help (&rest _)
  "What the mouse on the indicator is told.
One line that fits the echo area: more lines make the echo area grow, the
mode line move away from under the mouse, the words go, and the mode line
come back, on and on.  With tooltips, all of it."
  (if (bound-and-true-p tooltip-mode) (horizon-indicator-words)
    (truncate-string-to-width (horizon-indicator-line) (max 20 (- (frame-width) 2)) nil nil "…")))

(defun horizon-indicator-count (number)
  "NUMBER of tokens as one reads it: 950, 12.4k, 1.2M."
  (cond ((< number 1000) (number-to-string number))
        ((< number 1000000) (format "%.1fk" (/ number 1000.0)))
        (t (format "%.1fM" (/ number 1000000.0)))))

;;;; What the mouse does

(defun horizon-indicator-open ()
  "Show everything Horizon is making, in detail."
  (interactive)
  (setq horizon-indicator--failed nil)
  (require 'horizon-views)
  (horizon-progress))

(defun horizon-indicator-menu (event)
  "Show what can be done about Horizon's background work; EVENT is the click."
  (interactive "e")
  (require 'horizon-views)
  (let* ((flying (horizon-indicator--flying))
         (composing (seq-filter (lambda (course) (plist-get (horizon-author-outlook course) :whole))
                                (ignore-errors (horizon-courses))))
         (menu
          (easy-menu-create-menu
           "Horizon"
           `(["All of it in detail" horizon-indicator-open]
             ["What the model took, in depth" horizon-usage]
             ["Horizon's home view" horizon]
             "--"
             ,@(if flying
                   (mapcar (lambda (request)
                             (vector (format "%s   since %s" (plist-get request :what) (horizon-indicator--age request))
                                     '(ignore) :active nil))
                           flying)
                 (list ["Nothing is being made" (ignore) :active nil]))
             ,@(mapcar (lambda (course)
                         (vector (format "Stop composing \"%s\" after the lessons under way" (plist-get course :title))
                                 (lambda () (interactive) (horizon-author-stop course))))
                       composing)
             "--"
             [,(format "The model: %s…" (horizon-model-label)) horizon-select-model]
             [,(format "How hard it thinks: %s…" (or horizon-effort "as the agent does")) horizon-select-effort]
             ("Show this"
              ["Always" (horizon-indicator-show 'always) :style radio :selected (eq horizon-indicator 'always)]
              ["Only while something is made" (horizon-indicator-show 'busy) :style radio
               :selected (eq horizon-indicator 'busy)]
              ["Never" (horizon-indicator-show nil) :style radio :selected (null horizon-indicator)])))))
    (popup-menu menu event)))

(defun horizon-indicator-show (when)
  "Show the indicator WHEN: `always', `busy' or nil; it is remembered."
  (setq horizon-indicator when)
  (horizon-set-pref :indicator (or when 'never))
  (force-mode-line-update t))

(defvar horizon-indicator-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'horizon-indicator-open)
    (define-key map [mode-line down-mouse-3] #'horizon-indicator-menu)
    (define-key map [mode-line mouse-3] #'ignore)
    (define-key map [header-line mouse-1] #'horizon-indicator-open)
    (define-key map [header-line down-mouse-3] #'horizon-indicator-menu)
    map)
  "What the mouse does on the indicator.")

(defun horizon-indicator-string ()
  "The indicator as the mode line shows it now, or the empty string."
  (pcase-let ((`(,state . ,count) (horizon-indicator-state)))
    (if (or (null horizon-indicator) (and (eq horizon-indicator 'busy) (eq state 'idle))) ""
      (let* ((flying (horizon-indicator--flying))
             (words (pcase state
                      ('one (concat " " (string-remove-prefix "a " (string-remove-prefix "an " (string-remove-prefix "the " (plist-get (car flying) :what))))))
                      ('many (format " %d" count))
                      (_ ""))))
        ;; The mark tells the configuration's mode line (`+modeline') that this
        ;; part has its own help, click and menu, so it leaves them alone.
        (concat
         " "
         (propertize (concat (horizon-indicator--glyph state count horizon-indicator--tick) words)
                     '+modeline-element 'horizon
                     'help-echo #'horizon-indicator-help
                     'mouse-face 'mode-line-highlight
                     'pointer 'hand
                     'local-map horizon-indicator-map)
         " ")))))

(put 'horizon-indicator-string 'risky-local-variable t)

;;;; Keeping it going

(defun horizon-indicator--step ()
  "Let the indicator go on by one frame; rest when nothing is left to show."
  (cl-incf horizon-indicator--tick)
  (when (and horizon-indicator--ended (> (- (float-time) horizon-indicator--ended) 3))
    (setq horizon-indicator--ended nil))
  (when (and (null (horizon-indicator--flying)) (null horizon-indicator--ended) horizon-indicator--timer)
    (cancel-timer horizon-indicator--timer)
    (setq horizon-indicator--timer nil))
  (force-mode-line-update t))

(defun horizon-indicator--note (request)
  "A REQUEST was sent or came back: show it."
  (pcase (plist-get request :state)
    ('done (setq horizon-indicator--ended (float-time)))
    ('failed (setq horizon-indicator--failed t)))
  (unless (or horizon-indicator--timer noninteractive)
    (setq horizon-indicator--timer (run-with-timer 0.15 0.15 #'horizon-indicator--step)))
  (force-mode-line-update t))

;;;###autoload
(define-minor-mode horizon-indicator-mode
  "Show in the mode line what Horizon does in the background."
  :global t :group 'horizon
  (setq global-mode-string (delete '(:eval (horizon-indicator-string)) (or global-mode-string (list ""))))
  (remove-hook 'horizon-author-request-functions #'horizon-indicator--note)
  (when horizon-indicator--timer (cancel-timer horizon-indicator--timer) (setq horizon-indicator--timer nil))
  (when horizon-indicator-mode
    (when-let* ((chosen (horizon-pref :indicator))) (setq horizon-indicator (if (eq chosen 'never) nil chosen)))
    (setq global-mode-string (append global-mode-string (list '(:eval (horizon-indicator-string)))))
    (add-hook 'horizon-author-request-functions #'horizon-indicator--note))
  (force-mode-line-update t))

(provide 'horizon-indicator)
;;; horizon-indicator.el ends here
