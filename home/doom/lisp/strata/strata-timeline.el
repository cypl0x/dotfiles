;;; strata-timeline.el --- Who edited what, along the time -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; `strata-timeline' draws the turns of a document along one line of time,
;; newest first: yours to the left, those of agents to the right.  What was
;; done at the same time stands side by side.
;;
;; Each agent has its colour; the legend at the top names its model and
;; version.  A line of that colour runs beside the time for as long as a
;; turn lasted.  A dashed line leads from a turn that took something back to
;; what it took.  The strip at the edge of a card is the document from top
;; to bottom, with a mark where the turn wrote.
;;
;; The card under the mouse, and the chosen one, show what can be done with
;; them as buttons, each with its key.  Above is the activity of the whole
;; time and the legend.  What the mouse does and says is in strata-mouse.el.
;;
;; All keys of the list of turns (strata.el) work here too.  In a terminal
;; the same is shown as text.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'color)
(require 'strata)

(declare-function org-get-heading "org" (&optional no-tags no-todo no-priority no-comment))
(declare-function add-log-current-defun "add-log")
(declare-function font-info "font.c" (name &optional frame)) ; not in an Emacs for terminals

(defcustom strata-timeline-colours
  '("#61afef" "#e5a04b" "#c678dd" "#56b6c2" "#e06c75" "#98c379" "#d3869b" "#8f9df2" "#c9b458" "#4db892")
  "Colours of the agents, in the order in which they first appear.
They are made darker on a light background."
  :type '(repeat color)
  :group 'strata)

(defface strata-timeline-user '((((background dark)) :foreground "#b8c4d6")
                                (t :foreground "#4a5a70"))
  "The colour of your turns." :group 'strata)

(defcustom strata-timeline-interval 3
  "Seconds between looks for new edits while the timeline is visible."
  :type 'number
  :group 'strata)

(defcustom strata-timeline-session-function nil
  "Shows the conversation an agent had during a turn.
Called with the author's plist, which may have :session, and the time in
seconds; nil: there is no such button."
  :type '(choice (const nil) function)
  :group 'strata)

(defcustom strata-timeline-gap 1800
  "A pause of more seconds than this is shown as one."
  :type 'natnum
  :group 'strata)

(defvar-local strata-timeline--rows nil "Vector of rows, see `strata-timeline--arrange'.")
(defvar-local strata-timeline--agents nil "List of (KEY COUNT WHO COLOUR), as they first appeared.")
(defvar-local strata-timeline--hidden nil "Keys of authors not shown.")
(defvar-local strata-timeline--words nil "Only turns that match this are shown.")
(defvar-local strata-timeline--compact nil "Non-nil: one line for each turn.")
(defvar-local strata-timeline--hover nil "What the mouse is on: (LINE . SIDE), or nil.")
(defvar-local strata-timeline--size nil "The font's size, asked for once: that is slow.")
(defconst strata-timeline--sizes '((t . 0.85) (t . 1.0) (nil . 0.85) (nil . 1.0) (nil . 1.2) (nil . 1.45) (nil . 1.75))
  "What one can zoom through: (ONE-LINE-EACH . FACTOR of the font's size).")
(defvar-local strata-timeline--factor 1.0 "The factor in use, of `strata-timeline--sizes'.")
(defvar-local strata-timeline--button nil "The button the mouse is on, or nil.")
(defvar-local strata-timeline--chosen nil "The chosen card's (LINE . SIDE).")
(defvar-local strata-timeline--all nil "All turns, also hidden ones.")
(defvar-local strata-timeline--pairs nil "What was taken back, as `strata--pairs' has it.")
(defvar-local strata-timeline--moves nil "Vector of the document's (SEQ POS GONE NEW).")
(defvar-local strata-timeline--state nil "The document and its last step when this was drawn.")
(defvar-local strata-timeline--width nil "Pixels the rows are wide.")
(defvar-local strata-timeline--timer nil)
(defvar-local strata-timeline--preparing nil "The timer that draws ahead.")
(defvar-local strata-timeline--head-timer nil "The timer that draws the head after a step.")
(defvar-local strata-timeline--took nil "Table of turn to the one it took back.")
(defvar-local strata-timeline--where nil "Table of turn to where it wrote.")

;;;; Who

(defun strata-timeline-model (model)
  "MODEL, an exact name, as one says it."
  (cond ((null model) nil)
        ((string-match "\\`claude-\\([a-z]+\\)-\\([0-9]+\\)\\(?:-\\([0-9]\\{1,2\\}\\)\\)?\\(?:-[0-9]\\{8\\}\\)?\\'" model)
         (concat (capitalize (match-string 1 model)) " " (match-string 2 model)
                 (and (match-string 3 model) (concat "." (match-string 3 model)))))
        (t model)))

(defun strata-timeline--agent-p (turn)
  "Non-nil if TURN belongs on the right side."
  (not (eq 'user (plist-get (strata-turn-who turn) :author))))

(defun strata-timeline--key (turn)
  "What tells the author of TURN from others."
  (let ((who (strata-turn-who turn)))
    (if (eq 'user (plist-get who :author)) 'user
      (if (eq 'agent (plist-get who :author))
          (list (or (plist-get who :session) (plist-get who :id) (plist-get who :name)) (plist-get who :model))
        (list (plist-get who :author) (strata--name who))))))

(defun strata-timeline--dark-p ()
  "Non-nil on a dark background."
  (eq 'dark (frame-parameter nil 'background-mode)))

(defun strata-timeline--colour (n)
  "The colour of the agent with number N."
  (let ((colour (if (< n (length strata-timeline-colours)) (nth n strata-timeline-colours)
                  ;; Further ones around the circle, far from their neighbours.
                  (apply #'color-rgb-to-hex
                         (append (color-hsl-to-rgb (mod (* n 0.618034) 1.0) 0.55 0.65) '(2))))))
    (if (strata-timeline--dark-p) colour
      ;; Two digits for each part: SVG takes longer ones for black.
      (pcase-let ((`(,h ,s ,l) (apply #'color-rgb-to-hsl (color-name-to-rgb colour))))
        (apply #'color-rgb-to-hex (append (color-hsl-to-rgb h s (* l 0.65)) '(2)))))))

(defun strata-timeline--collect (turns &optional keep)
  "Set the agents from TURNS, which are newest first.
Those in KEEP, agents as before, keep their place and colour: there are
cards drawn in it."
  (let ((agents (mapcar (lambda (entry) (list (nth 0 entry) 0 (nth 2 entry) (nth 3 entry))) keep)))
    (dolist (turn (reverse turns))
      (let* ((key (strata-timeline--key turn)) (entry (assoc key agents)))
        (if entry (progn (cl-incf (nth 1 entry) (strata-turn-count turn))
                         (setf (nth 2 entry) (strata-turn-who turn)))
          (setq agents (nconc agents (list (list key (strata-turn-count turn) (strata-turn-who turn) nil)))))))
    (let ((n (1- (cl-count-if (lambda (entry) (eq 'agent (plist-get (nth 2 entry) :author))) keep))))
      (dolist (entry (nthcdr (length keep) agents))
        (setf (nth 3 entry)
              (cond ((eq (car entry) 'user) (face-foreground 'strata-timeline-user nil t))
                    ((eq 'agent (plist-get (nth 2 entry) :author)) (strata-timeline--colour (cl-incf n)))
                    (t (face-foreground 'shadow nil t))))))
    (setq strata-timeline--agents agents)))

(defun strata-timeline--colour-of (turn)
  "The colour of TURN."
  (nth 3 (assoc (strata-timeline--key turn) strata-timeline--agents)))

;;;; Rows

(defun strata-timeline--shown-p (turn)
  "Non-nil if TURN is not filtered out."
  (and (not (member (strata-timeline--key turn) strata-timeline--hidden))
       (or (null strata-timeline--words)
           (let ((case-fold-search t))
             (string-match-p strata-timeline--words
                             (string-join (list (strata--name (strata-turn-who turn))
                                                (or (strata-turn-sample turn) "")
                                                (string-join (strata-turn-commands turn) " ")
                                                (or (plist-get (strata-turn-who turn) :model) "")
                                                (strata-timeline--files turn))
                                          " "))))))

(defun strata-timeline--arrange (turns)
  "Put TURNS, newest first, into rows: a vector of plists.
:left and :right are turns; both are there if they overlap in time.  Or
:gap is the text of a pause or a new day.  :through has the turns that
began earlier and still last here, with their lanes, :lanes that of the
row's own; :links the taking back that begins, passes and ends here."
  (let (rows day last)
    (while turns
      (let* ((turn (pop turns)) (side (if (strata-timeline--agent-p turn) :right :left)) (other (car turns))
             (row (list side turn)) (date (format-time-string "%F" (/ (strata-turn-end turn) 1000))))
        (when (and other (not (eq (strata-timeline--agent-p other) (strata-timeline--agent-p turn)))
                   (> (strata-turn-end other) (strata-turn-begin turn)))
          (pop turns)
          (setq row (append row (list (if (eq side :left) :right :left) other))))
        (cond ((not (equal date day))
               (push (list :gap (strata-timeline--day (/ (strata-turn-end turn) 1000)) :day t) rows))
              ((and last (> (- last (strata-turn-end turn)) (* 1000 strata-timeline-gap)))
               (push (list :gap (format "%s without an edit"
                                        (strata-timeline--span (/ (- last (strata-turn-end turn)) 1000))))
                     rows)))
        (setq day date
              last (apply #'min (mapcar #'strata-turn-begin (delq nil (list turn (or (plist-get row :left) turn)
                                                                            (or (plist-get row :right) turn))))))
        (push row rows)))
    (strata-timeline--lanes (vconcat (nreverse rows)))))

(defun strata-timeline--span (seconds)
  "SECONDS in words."
  (cond ((< seconds 90) (format "%d s" seconds)) ((< seconds 5400) (format "%d min" (round seconds 60)))
        (t (format "%d h %02d min" (/ seconds 3600) (/ (mod seconds 3600) 60)))))

(defun strata-timeline--day (time)
  "The day of TIME in words."
  (let ((days (- (time-to-days nil) (time-to-days time))) (system-time-locale "C"))
    (concat (pcase days (0 "Today, ") (1 "Yesterday, ") (_ ""))
            (format-time-string "%A %-d %B %Y" time))))

(defun strata-timeline--time (row)
  "The time ROW begins with at its top, or nil."
  (let ((ends (mapcar #'strata-turn-end (delq nil (list (plist-get row :left) (plist-get row :right))))))
    (and ends (apply #'max ends))))

(defun strata-timeline--lanes (rows)
  "Add to ROWS which turns go on beside them and what leads to what."
  (let ((active nil) (links nil) (index nil))
    (setq strata-timeline--took (make-hash-table :test 'eq))
    ;; Which row has a step, for what was taken back.
    (cl-loop for row across rows for i from 0 do
             (dolist (turn (delq nil (list (plist-get row :left) (plist-get row :right))))
               (dolist (part (strata-turn-parts turn))
                 (push (list (car part) (apply #'min (last (cdr part))) (cadr part) (cdr part) i turn) index))))
    (cl-loop for row across rows for i from 0 do
             ;; Beside a pause goes on what still lasts after it.
             (when-let* ((time (or (strata-timeline--time row)
                                   (and (< (1+ i) (length rows)) (strata-timeline--time (aref rows (1+ i)))))))
               (setq active (cl-remove-if (lambda (entry) (>= (strata-turn-begin (car entry)) time)) active)))
             (setf (aref rows i) (setq row (append row (list :through (copy-sequence active)))))
             (dolist (side '(:left :right))
               (when-let* ((turn (plist-get row side)))
                 (let* ((used (cl-loop for (other . lane) in active
                                       when (eq side (if (strata-timeline--agent-p other) :right :left)) collect lane))
                        (lane (cl-loop for n from 0 unless (memq n used) return n)))
                   (setf (aref rows i) (setq row (plist-put row (if (eq side :left) :left-lane :right-lane) lane)))
                   (push (cons turn lane) active))
                 (when-let* ((takes (plist-get (strata-turn-who turn) :takes))
                             (doc (caar (strata-turn-parts turn)))
                             (seq (cdar (last takes)))
                             (there (cl-loop for (of from to seqs row turn) in index
                                             when (and (eql doc of) (<= from seq to) (memq seq seqs))
                                             return (cons row turn))))
                   (puthash turn (cdr there) strata-timeline--took)
                   (when (> (car there) i)
                     (push (list i (car there) side (if (strata-timeline--agent-p (cdr there)) :right :left)) links))))))
    (cl-loop for row across rows for i from 0 do
             (when-let* ((mine (cl-loop for (from to side there) in links
                                        when (<= from i to)
                                        collect (list (cond ((= i from) 'from) ((= i to) 'to) (t 'through)) side there))))
               (setf (aref rows i) (append row (list :links mine)))))
    rows))

(defun strata-timeline--files (turn)
  "The names of the files TURN wrote in."
  (mapconcat (lambda (part)
               (let ((doc (strata-store-doc (strata--store) (car part))))
                 (or (and (nth 1 doc) (file-name-nondirectory (nth 1 doc))) (nth 0 doc) "?")))
             (strata-turn-parts turn) ", "))

;;;; Where in the document

(defun strata-timeline--now (pos seq)
  "Where POS, in the text after step SEQ, is in the text of today."
  (let* ((moves strata-timeline--moves) (low 0) (high (length moves)))
    (while (< low high)
      (let ((middle (/ (+ low high) 2)))
        (if (<= (car (aref moves middle)) seq) (setq low (1+ middle)) (setq high middle))))
    (cl-loop for i from low below (length moves)
             for (_ at gone new) = (aref moves i) do
             (cond ((>= pos (+ at gone)) (setq pos (+ pos (- new gone))))
                   ((> pos at) (setq pos at))))
    pos))

(defun strata-timeline--places (turn)
  "Where TURN wrote: (FRACTIONS . NAMES), of the document's length and of sections."
  (or (gethash turn strata-timeline--where)
      (puthash
       turn
       (if (or strata--everywhere (not (buffer-live-p strata--target))) (list nil (strata-timeline--files turn))
         (let* ((seqs (cdar (strata-turn-parts turn))) (count (length seqs)) (step (max 1 (/ count 12)))
                (at (make-hash-table)))
           (cl-loop for move across strata-timeline--moves do (puthash (car move) (nth 1 move) at))
           (let* ((places (cl-loop for seq in seqs for i from 0
                                   for pos = (gethash seq at)
                                   when (and pos (zerop (mod i step))) collect (strata-timeline--now pos seq)))
                  (names (with-current-buffer strata--target
                           (save-excursion
                             (save-restriction
                               (widen)
                               (cl-loop for pos in (seq-take places 6)
                                        for name = (strata-timeline--section (max 1 (min pos (point-max))))
                                        when name collect name))))))
             (when (and places (< (length (string-trim (or (strata-turn-sample turn) ""))) 16))
               ;; A letter alone says nothing: the line it is in now.
               (setf (strata-turn-sample turn)
                     (with-current-buffer strata--target
                       (save-excursion
                         (save-restriction
                           (widen) (goto-char (max 1 (min (car places) (point-max))))
                           (let ((from (max (line-beginning-position) (- (point) 40))))
                             (buffer-substring-no-properties from (min (line-end-position) (+ from 160)))))))))
             (cons (let ((size (float (max 1 (buffer-size strata--target)))))
                     (mapcar (lambda (pos) (max 0.0 (min 1.0 (/ pos size)))) places))
                   (delete-dups names)))))
       strata-timeline--where)))

(defun strata-timeline--section (pos)
  "What the section at POS in this buffer is called."
  (goto-char pos)
  (cond ((derived-mode-p 'org-mode)
         (end-of-line)
         (when (re-search-backward "^\\*+ " nil t)
           (substring-no-properties (or (org-get-heading t t t t) ""))))
        ((derived-mode-p 'prog-mode)
         (or (ignore-errors (add-log-current-defun)) (format "line %d" (line-number-at-pos))))
        (t (format "line %d" (line-number-at-pos)))))

;;;; Drawing

(defvar strata-timeline--mixed (make-hash-table :test 'equal) "Colours mixed before.")

(defun strata-timeline--mix (a b part)
  "The colour between A and B, PART (0 to 1) of the way."
  (let ((key (list a b part)))
    (or (gethash key strata-timeline--mixed)
        (puthash key
                 (let ((a (color-name-to-rgb a)) (b (color-name-to-rgb b)))
                   (apply #'color-rgb-to-hex
                          (append (cl-mapcar (lambda (x y) (+ (* x (- 1 part)) (* y part))) a b) '(2))))
                 strata-timeline--mixed))))

(defun strata-timeline--escape (text)
  "TEXT for use in SVG."
  (let ((text (replace-regexp-in-string "[[:cntrl:]\x80-\x9f\ud800-\udfff\ufffe\uffff]\\|[^\x0-\x10ffff]" " " text)))
    (replace-regexp-in-string "[&<>\"]" (lambda (c) (pcase c ("&" "&amp;") ("<" "&lt;") (">" "&gt;") (_ "&quot;")))
                              text t t)))

(defun strata-timeline--cut (text pixels size)
  "TEXT cut to what fits into PIXELS at font SIZE."
  (truncate-string-to-width text (max 1 (floor (/ pixels (* size (strata-timeline--advance))))) nil nil "…"))

(defun strata-timeline--advance ()
  "The width of a letter of the default font, in font sizes."
  (/ (float (frame-char-width)) (strata-timeline--base-size)))

(defun strata-timeline--font-size ()
  "The size of the letters on the cards in pixels."
  (* strata-timeline--factor (strata-timeline--base-size)))

(defun strata-timeline--base-size ()
  "The size of the default font in pixels."
  (or strata-timeline--size
      (setq strata-timeline--size
            (or (ignore-errors (aref (font-info (face-font 'default)) 2)) (round (frame-char-height) 1.35)))))

(defun strata-timeline--text (x y size colour text &rest more)
  "SVG for TEXT at X, Y (its base line) with font SIZE in COLOUR.
MORE is a string of attributes."
  (format "<text x=\"%.1f\" y=\"%.1f\" font-size=\"%.1f\" fill=\"%s\" xml:space=\"preserve\" %s>%s</text>"
          x y size colour (or (car more) "") (strata-timeline--escape text)))

(defun strata-timeline--box (x y width height radius fill &optional more)
  "SVG for a box with WIDTH, HEIGHT and RADIUS at X, Y with FILL and MORE."
  (format "<rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"%.1f\" rx=\"%.1f\" fill=\"%s\" %s/>"
          x y (max 0 width) (max 0 height) radius fill (or more "")))

(defconst strata-timeline--buttons
  '((strata-go "RET" "Go there" "Go to the place in the document, with what this turn changed marked")
    (strata-timeline-take-back "u" "Take back" "Take this turn back; what others wrote since stays")
    (strata-as-it-was "t" "As it was" "Show the whole document as it was after this turn")
    (strata-timeline-restore "r" "Restore" "Make the document again what it was after this turn")
    (strata-diff "d" "Diff" "Show as a diff what taking it back would change")
    (strata-timeline-session "o" "Conversation" "Show the agent's conversation at that time"))
  "What the buttons of a card do: (COMMAND KEY LABEL HELP).")

(defun strata-timeline--buttons-for (turn)
  "The buttons for TURN."
  (cl-remove-if (lambda (button)
                  (or (and strata--everywhere (memq (car button) '(strata-as-it-was strata-timeline-restore)))
                      (and (eq (car button) 'strata-timeline-session)
                           (not (and strata-timeline-session-function
                                     (plist-get (strata-turn-who turn) :session))))))
                strata-timeline--buttons))

(defun strata-timeline--height ()
  "The height of a row with a card in pixels."
  (let ((size (strata-timeline--font-size)))
    (round (if strata-timeline--compact (* 2.1 size) (* 6.4 size)))))

(defun strata-timeline--axis ()
  "How far below its top a row has the node, the time and the name."
  (if strata-timeline--compact (/ (strata-timeline--height) 2.0) (+ 4 (* 1.05 (strata-timeline--font-size)))))

(defun strata-timeline--geometry (width)
  "The places in a row that is WIDTH wide: a plist."
  (let* ((size (strata-timeline--font-size)) (middle (/ width 2.0)) (pill (* 2.2 size)) (gutter (* 3.0 size))
         (card (- middle pill gutter 6)))
    (list :middle middle :pill pill :card card :left 6 :right (- width card 6)
          :lane-left (- middle pill (* 0.9 size)) :lane-right (+ middle pill (* 0.9 size)) :lane (* 0.55 size))))

(defun strata-timeline--card (turn side geometry state number)
  "Draw TURN on SIDE by GEOMETRY; STATE is nil, `hover' or `chosen'.
NUMBER is the lane.  Return (SVG . AREAS)."
  (let* ((size (float (strata-timeline--font-size))) (small (* 0.82 size)) (who (strata-turn-who turn))
         (height (strata-timeline--height)) (width (plist-get geometry :card))
         (x (plist-get geometry side)) (right (eq side :right)) (colour (strata-timeline--colour-of turn))
         (back (face-background 'default nil t)) (front (face-foreground 'default nil t))
         (faint (strata-timeline--mix front back 0.42))
         (taken (and (not strata--everywhere) (strata--taken-p turn strata-timeline--pairs)))
         (marked (memq turn strata--marked))
         (fill (strata-timeline--mix back colour (pcase state ('hover 0.17) ('chosen 0.13) (_ 0.06))))
         (line (strata-timeline--mix back colour (pcase state ('nil 0.28) (_ 0.9))))
         (y 4) (h (- height 8)) (pad (* 0.75 size)) (strip (* 0.4 size))
         (lane (funcall (if right #'+ #'-) (plist-get geometry (if right :lane-right :lane-left))
                        (* number (plist-get geometry :lane))))
         (at (strata-timeline--axis)) (inner (- width pad pad strip)) (left (+ x pad (if right 0 strip)))
         (time (concat (format-time-string "%H:%M" (/ (strata-turn-begin turn) 1000))
                       (let ((end (format-time-string "%H:%M" (/ (strata-turn-end turn) 1000))))
                         (if (equal end (format-time-string "%H:%M" (/ (strata-turn-begin turn) 1000))) "" (concat "–" end)))))
         (model (strata-timeline-model (plist-get who :model)))
         (places (strata-timeline--places turn)) ; may find a better sample
         (sample (string-trim (replace-regexp-in-string "[ \t\n]+" " " (or (strata-turn-sample turn) ""))))
         (advance (strata-timeline--advance)) parts areas)
    (cl-flet ((add (svg) (push svg parts))
              (wide (text size) (* size advance (string-width text))))
      ;; From the lane to the card.
      (add (format "<path d=\"M%.1f %.1f H%.1f\" stroke=\"%s\" stroke-width=\"%s\" fill=\"none\"/>"
                   lane at (if right x (+ x width)) line (if state 2 1.4)))
      (add (strata-timeline--box x y width h (* 0.45 size) fill
                                 (format "stroke=\"%s\" stroke-width=\"%s\"" line (if state 2 1))))
      ;; The document from top to bottom, and where in it this was.
      (let ((sx (if right (+ x width (- strip) -5) (+ x 5))))
        (add (strata-timeline--box sx (+ y 5) (* 0.7 strip) (- h 10) 2 (strata-timeline--mix back front 0.1)))
        (dolist (place (car places))
          (add (strata-timeline--box sx (+ y 5 (* place (- h 13))) (* 0.7 strip) 3 1 colour))))
      (when (or taken marked) (add (format "<g opacity=\"%s\">" (if taken 0.5 1))))
      ;; Who and when.
      (let* ((badge (and model (concat " " model " "))) (badge-width (if badge (wide badge small) 0))
             (time-width (wide time small))
             (name (strata-timeline--cut (concat (and marked "✓ ") (strata--name who))
                                         (- inner badge-width time-width (* 1.5 size)) size)))
        (add (strata-timeline--text left (+ at (* 0.35 size)) size colour name "font-weight=\"bold\""))
        (when badge
          (let ((bx (+ left (wide name size) (* 0.6 size))))
            (add (strata-timeline--box bx (- at (* 0.55 size)) badge-width (* 1.15 size) (* 0.35 size)
                                       (strata-timeline--mix back colour 0.25)))
            (add (strata-timeline--text bx (+ at (* 0.28 size)) small colour badge))))
        (when strata-timeline--compact
          (let* ((cx (+ left (wide name size) (* 1.2 size) badge-width))
                 (text (string-join (delq nil (list (strata--amount (strata-turn-new turn) "+")
                                                    (strata--amount (strata-turn-gone turn) "−")
                                                    (and (cdr places) (concat "§ " (cadr places)))
                                                    sample))
                                    " "))
                 (room (- (+ left inner) time-width size cx)))
            (when (> room (* 4 size))
              (add (strata-timeline--text cx (+ at (* 0.3 size)) small faint (strata-timeline--cut text room small))))))
        (add (strata-timeline--text (- (+ left inner) time-width) (+ at (* 0.3 size)) small faint time)))
      (unless strata-timeline--compact
        ;; How much, with what, and where.
        (let* ((y2 (+ at (* 1.6 size))) (plus (strata--amount (strata-turn-new turn) "+"))
               (minus (strata--amount (strata-turn-gone turn) "−")) (cx left)
               (edits (format "%d edit%s" (strata-turn-count turn) (if (= 1 (strata-turn-count turn)) "" "s")))
               (took (gethash turn strata-timeline--took))
               (what (cond ((null took) (string-join (seq-take (strata-turn-commands turn) 2) ", "))
                           ((plist-get (strata-turn-who took) :takes) "brought back what was taken back")
                           (t (format "took back %s, %s" (strata--name (strata-turn-who took))
                                      (format-time-string "%H:%M" (/ (strata-turn-end took) 1000)))))))
          (dolist (piece (list (list plus (if (strata-timeline--dark-p) "#98c379" "#2f7d32"))
                               (list minus (if (strata-timeline--dark-p) "#e06c75" "#b3363f"))
                               (list edits front) (list what faint)))
            (unless (string-empty-p (car piece))
              (let ((text (strata-timeline--cut (car piece) (- (+ left inner) cx) small)))
                (add (strata-timeline--text cx y2 small (cadr piece) text))
                (cl-incf cx (+ (wide text small) (* 0.8 size))))))
          (add (strata-timeline--text left (+ y2 (* 1.35 size)) small front
                                      (strata-timeline--cut (concat (if (or strata--everywhere (null (cdr places))) "" "§ ") (string-join (cdr places) " · ")) inner small))))
        ;; What was written, or in its place what can be done.
        (let ((y3 (+ at (* 4.25 size))))
          (unless state
            (add (strata-timeline--text left y3 small faint (strata-timeline--cut sample inner small)
                                        "font-style=\"italic\"")))))
      (when (or taken marked) (add "</g>"))
      (when (and taken (not strata-timeline--compact))
        (let ((text " taken back "))
          (add (strata-timeline--box (- (+ left inner) (wide text small)) (+ at (* 0.95 size)) (wide text small)
                                     (* 1.15 size) (* 0.35 size) (strata-timeline--mix back (face-foreground 'success nil t) 0.25)))
          (add (strata-timeline--text (- (+ left inner) (wide text small)) (+ at (* 1.78 size)) small
                                      (face-foreground 'success nil t) text))))
      (when (and state (not strata-timeline--compact))
        (let ((bx left) (by (+ at (* 3.35 size))) (bh (* 1.3 size)))
          (pcase-dolist (`(,command ,key ,label . ,_) (strata-timeline--buttons-for turn))
            (let* ((label (if (and (or taken (gethash turn strata-timeline--took)) (eq command 'strata-timeline-take-back))
                              "Bring back" label))
                   (key-width (wide key small)) (bw (+ key-width (wide label small) (* 1.3 size))))
              (when (> (+ bx bw) (+ left inner))
                ;; Too narrow: the key alone, the echo area says the rest.
                (setq label "" bw (+ key-width (* 0.8 size))))
              (when (<= (+ bx bw) (+ left inner 2))
                (let ((under (and (eq state 'hover) (eq strata-timeline--button (intern (format "strata-button-%s" command))))))
                  (add (strata-timeline--box bx by bw bh (* 0.3 size) (strata-timeline--mix back colour (if under 0.55 0.3))
                                             (if under (format "stroke=\"%s\"" colour) ""))))
                (add (strata-timeline--text (+ bx (* 0.4 size)) (+ by (* 0.92 size)) small colour key "font-weight=\"bold\""))
                (add (strata-timeline--text (+ bx key-width (* 0.8 size)) (+ by (* 0.92 size)) small front label))
                (push (list (cons 'rect (cons (cons (round bx) (round by)) (cons (round (+ bx bw)) (round (+ by bh)))))
                            (intern (format "strata-button-%s" command))
                            '(pointer hand))
                      areas)
                (cl-incf bx (+ bw (* 0.4 size))))))))
      ;; The node, over the lane.
      (add (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"%.1f\" fill=\"%s\" stroke=\"%s\" stroke-width=\"2.5\"/>"
                   lane at (* size (if state 0.42 0.32)) (if taken back colour) (if taken colour back)))
      (cons (string-join (nreverse parts))
            (nconc (nreverse areas)
                   (list (list (cons 'rect (cons (cons (round x) y) (cons (round (+ x width)) (+ y h))))
                               (if right 'strata-card-right 'strata-card-left)
                               '(pointer hand))))))))

(defun strata-timeline--image (svg width height &optional map)
  "The image of SVG, WIDTH by HEIGHT, with the areas MAP."
  ;; Not by `create-image': given a map, it draws the picture once only to
  ;; know its size, which takes twenty times as long as all the rest here.
  (append
   (list 'image :type 'svg :scale 1 :ascent 'center :data
         (encode-coding-string
          (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" font-family=\"%s, monospace\">%s</svg>"
                  width height (strata-timeline--escape (format "%s" (face-attribute 'default :family nil t))) svg)
          'utf-8))
   (when-let* ((back (strata-timeline--background))) (list :background back))
   (and map (list :map map))))

(defun strata-timeline--background ()
  "The background this buffer has instead of the frame's, or nil."
  (cl-loop for spec in (ensure-list (cdr (assq 'default face-remapping-alist)))
           for back = (cond ((eq spec 'default) nil)
                            ((and (symbolp spec) (facep spec)) (face-background spec nil t))
                            ((consp spec) (plist-get spec :background)))
           when (stringp back) return back))

(defun strata-timeline--draw-row (row line)
  "The image for ROW, which is at LINE."
  (let* ((width strata-timeline--width) (geometry (strata-timeline--geometry width))
         (size (float (strata-timeline--font-size))) (back (face-background 'default nil t))
         (front (face-foreground 'default nil t)) (middle (plist-get geometry :middle))
         (gap (plist-get row :gap)) (height (if gap (round (* 2.2 size)) (strata-timeline--height)))
         (at (strata-timeline--axis)) (trunk (strata-timeline--mix back front 0.22)) parts areas)
    (cl-flet* ((add (svg) (push svg parts))
               (lane (side n) (funcall (if (eq side :right) #'+ #'-)
                                       (plist-get geometry (if (eq side :right) :lane-right :lane-left))
                                       (* n (plist-get geometry :lane))))
               (stroke (x from to colour) (add (format "<path d=\"M%.1f %.1f V%.1f\" stroke=\"%s\" stroke-width=\"3\" stroke-linecap=\"butt\"/>"
                                                       x from to colour))))
      (add (format "<path d=\"M%.1f 0 V%d\" stroke=\"%s\" stroke-width=\"2\"/>" middle height trunk))
      (pcase-dolist (`(,turn . ,n) (plist-get row :through))
        (stroke (lane (if (strata-timeline--agent-p turn) :right :left) n) 0
                (if (and (strata-timeline--time row)
                         (cl-loop for side in '(:left :right)
                                  for mine = (plist-get row side)
                                  never (and mine (< (strata-turn-begin turn) (strata-turn-begin mine)))))
                    (/ height 2) height)
                (strata-timeline--mix back (strata-timeline--colour-of turn) 0.65)))
      (pcase-dolist (`(,kind ,side ,there) (plist-get row :links))
        (let ((x (funcall (if (eq side :right) #'- #'+) (lane side 0) (* 0.6 size))) (green (face-foreground 'success nil t)))
          (add (format "<path d=\"%s\" stroke=\"%s\" stroke-width=\"1.6\" stroke-dasharray=\"4 3\" fill=\"none\"/>"
                       (pcase kind
                         ('from (format "M%.1f %.1f Q%.1f %.1f %.1f %.1f V%d" (lane side 0) at x at x (+ at 9) height))
                         ;; Across the middle, if it is on the other side.
                         ('to (let ((goal (lane there (or (plist-get row (if (eq there :left) :left-lane :right-lane)) 0))))
                                (format "M%.1f 0 V%.1f Q%.1f %.1f %.1f %.1f H%.1f" x (- at 9) x at
                                        (+ x (if (< goal x) -9 9)) at goal)))
                         (_ (format "M%.1f 0 V%d" x height)))
                       green))))
      (if gap
          (let* ((small (* 0.82 size)) (wide (* small (strata-timeline--advance) (+ 2 (string-width gap)))))
            (add (strata-timeline--box (- middle (/ wide 2)) (* 0.45 size) wide (* 1.3 size) (* 0.65 size)
                                       (strata-timeline--mix back front (if (plist-get row :day) 0.22 0.08))))
            (add (strata-timeline--text middle (* 1.37 size) small (if (plist-get row :day) front (strata-timeline--mix front back 0.4))
                                        gap (concat "text-anchor=\"middle\"" (if (plist-get row :day) " font-weight=\"bold\"" "")))))
        (dolist (side '(:left :right))
          (when-let* ((turn (plist-get row side)))
            (let* ((n (or (plist-get row (if (eq side :left) :left-lane :right-lane)) 0))
                   (state (cond ((equal (cons line side) strata-timeline--hover) 'hover)
                                ((equal (cons line side) strata-timeline--chosen) 'chosen)))
                   (card (strata-timeline--card turn side geometry state n)))
              ;; It goes on below if it began before what comes next.
              (when (plist-get row (if (eq side :left) :left-on :right-on))
                (stroke (lane side n) at height (strata-timeline--mix back (strata-timeline--colour-of turn) 0.65)))
              (add (car card))
              (setq areas (nconc areas (cdr card))))))
        (let* ((small (* 0.82 size)) (text (format-time-string "%H:%M" (/ (strata-timeline--time row) 1000)))
               (wide (* 2 (- (plist-get geometry :pill) (* 0.45 size)))))
          (add (strata-timeline--box (- middle (/ wide 2)) (- at (* 0.65 size)) wide (* 1.3 size) (* 0.65 size)
                                     (strata-timeline--mix back front 0.13)))
          (add (strata-timeline--text middle (+ at (* 0.28 size)) small front text "text-anchor=\"middle\"")))))
    (strata-timeline--image (string-join (nreverse parts)) width height areas)))

;;;; The head: the whole time, and the legend

(defun strata-timeline--range ()
  "The first and last moment, in milliseconds."
  (when strata-timeline--all
    (cons (cl-reduce #'min strata-timeline--all :key #'strata-turn-begin)
          (max (truncate (* 1000 (float-time))) (strata-turn-end (car strata-timeline--all))))))

(defun strata-timeline--spots ()
  "Where each turn is in the head: a list of (X . TURN), X from 0 to 1.
Long pauses are cut short: else a night would take most of the room."
  (let* ((turns (reverse strata-timeline--all)) (at 0.0) last spots)
    (dolist (turn (sort (copy-sequence turns) (lambda (a b) (< (strata-turn-end a) (strata-turn-end b)))))
      (when last (cl-incf at (min 1800.0 (/ (- (strata-turn-end turn) last) 1000.0))))
      (setq last (strata-turn-end turn))
      (push (cons at turn) spots))
    (let ((all (max 1.0 at)))
      (mapcar (lambda (spot) (cons (/ (car spot) all) (cdr spot))) spots))))

(defvar-local strata-timeline--head nil "What is where in the head: (:spots LIST :chips LIST :split Y).")

(defvar-local strata-timeline--older nil "Where the older steps begin that were not read yet, or nil.")
(defvar-local strata-timeline--reading nil "The timer that will read older steps.")
(defvar-local strata-timeline--chip nil "The author under the mouse in the head, as its key, or nil.")

(defun strata-timeline--head-image ()
  "Draw the head and note in `strata-timeline--head' what is where."
  (let* ((width strata-timeline--width) (size (float (strata-timeline--base-size))) (small (* 0.82 size))
         (back (face-background 'default nil t)) (front (face-foreground 'default nil t))
         (half (* 1.35 size)) (base (+ 4 half)) (left (* 0.8 size)) (room (- width left left))
         (spots (strata-timeline--spots)) (advance (strata-timeline--advance))
         (bins (max 20 (floor room 7))) (up (make-vector bins 0)) (down (make-vector bins nil))
         (most 1) parts chips)
    (cl-flet ((add (svg) (push svg parts)))
      (pcase-dolist (`(,x . ,turn) spots)
        (let ((bin (min (1- bins) (floor (* x (1- bins))))) (n (+ (strata-turn-new turn) (strata-turn-gone turn) 1)))
          (if (strata-timeline--agent-p turn)
              (cl-incf (alist-get (strata-timeline--colour-of turn) (aref down bin) 0 nil #'equal) n)
            (cl-incf (aref up bin) n))))
      (cl-loop for i below bins do
               (setq most (max most (aref up i) (cl-reduce #'+ (mapcar #'cdr (aref down i))))))
      (cl-flet ((high (n) (if (zerop n) 0 (max 2.0 (* half (/ (log (1+ n)) (log (1+ most))))))))
        (add (strata-timeline--box left (- base 0.5) room 1 0 (strata-timeline--mix back front 0.25)))
        (cl-loop
         for i below bins for x = (+ left (* i (/ room (float bins)))) for wide = (- (/ room (float bins)) 1.5) do
         (let ((n (aref up i)))
           (unless (zerop n)
             (add (strata-timeline--box x (- base (high n) 1) wide (high n) 1 (face-foreground 'strata-timeline-user nil t)))))
         (when-let* ((agents (aref down i)))
           (let* ((sum (cl-reduce #'+ (mapcar #'cdr agents))) (y (+ base 1)))
             (pcase-dolist (`(,colour . ,n) agents)
               (let ((h (* (high sum) (/ n (float sum)))))
                 (add (strata-timeline--box x y wide h 1 colour)) (cl-incf y h)))))))
      ;; Where the chosen one is.
      (when-let* ((turn (get-text-property (line-beginning-position) 'strata-turn)) (spot (rassq turn spots)))
        (add (strata-timeline--box (+ left (* room (- 1 (/ 1.0 bins)) (car spot)) 1) 2 3 (* 2 (+ half 2)) 1.5 front)))
      (let ((x left) (y (+ base half (* 1.55 size))))
        (pcase-dolist (`(,key ,count ,who ,colour) strata-timeline--agents)
          (let* ((hidden (member key strata-timeline--hidden)) (over (equal key strata-timeline--chip)) (model (strata-timeline-model (plist-get who :model)))
                 (text (concat (truncate-string-to-width (strata--name who) 26 nil nil "…")
                               (and model (format " · %s" model))
                               (and (plist-get who :version) (format " · v%s" (plist-get who :version)))
                               (format " · %d" count)))
                 (wide (+ (* small advance (string-width text)) (* 1.7 size))))
            (when (and (> (+ x wide) (- width left)) (> x left))
              (setq x left) (cl-incf y (* 1.6 size)))
            (add (format "<g opacity=\"%s\">" (cond ((not hidden) 1) (over 0.75) (t 0.4))))
            (add (strata-timeline--box x (- y size) wide (* 1.35 size) (* 0.65 size) (strata-timeline--mix back colour (if over 0.36 0.14))
                                       (if over (format "stroke=\"%s\" stroke-width=\"1.5\"" colour) "")))
            (add (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"%.1f\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1.5\"/>"
                         (+ x (* 0.7 size)) (- y (* 0.32 size)) (* 0.32 size) (if hidden back colour) colour))
            (add (strata-timeline--text (+ x (* 1.3 size)) y small front text
                                        (if hidden "text-decoration=\"line-through\"" "")))
            (add "</g>")
            (push (list x (- y size) (+ x wide) (+ y (* 0.35 size)) key) chips)
            (cl-incf x (+ wide (* 0.6 size)))))
        (setq strata-timeline--head (list :spots spots :chips chips :split (+ base half 3) :left left :room room))
        (strata-timeline--image (string-join (nreverse parts)) width (round (+ y (* 0.7 size))))))))

(defun strata-timeline--set-head ()
  "Draw the head anew."
  (setq header-line-format
        (if (display-graphic-p) ;; All of it can be clicked, so the pointer is a hand.
            `(:propertize " " display ,(append (strata-timeline--head-image) '(:pointer hand)))
          (concat " " (mapconcat
                       (lambda (entry)
                         (pcase-let ((`(,key ,count ,who ,colour) entry))
                           (propertize (format "● %s%s %d" (strata--name who)
                                               (if-let* ((model (strata-timeline-model (plist-get who :model)))) (concat " " model) "")
                                               count)
                                       'face (list :foreground colour :strike-through (and (member key strata-timeline--hidden) t)))))
                       strata-timeline--agents "  ")))))

;;;; The buffer

(defvar strata-timeline-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map strata-list-mode-map)
    (pcase-dolist (`(,key . ,command)
                   '(("n" . strata-timeline-next) ("p" . strata-timeline-previous)
                     ("j" . strata-timeline-next) ("k" . strata-timeline-previous)
                     ("M-n" . strata-timeline-next-same) ("M-p" . strata-timeline-previous-same)
                     ("<down>" . strata-timeline-next) ("<up>" . strata-timeline-previous)
                     ("h" . strata-timeline-left) ("l" . strata-timeline-right)
                     ("<left>" . strata-timeline-left) ("<right>" . strata-timeline-right)
                     ("J" . strata-timeline-next-same) ("K" . strata-timeline-previous-same)
                     ("u" . strata-timeline-take-back)
                     ("r" . strata-timeline-restore) ("o" . strata-timeline-session)
                     ("P" . strata-timeline-play) ("z" . strata-timeline-zoom)
                     ("/" . strata-timeline-search) ("f" . strata-timeline-filter)
                     ("m" . strata-timeline-mark) ("L" . strata-timeline-to-list)
                     ("C-=" . strata-timeline-larger) ("C-+" . strata-timeline-larger)
                     ("C--" . strata-timeline-smaller)))
      (define-key map (kbd key) command))
    (dolist (area '(strata-card-left strata-card-right))
      (define-key map (vector area 'mouse-1) #'strata-timeline-click)
      (define-key map (vector area 'double-mouse-1) #'strata-timeline-click-go))
    (dolist (button strata-timeline--buttons)
      (let ((area (intern (format "strata-button-%s" (car button)))))
        (define-key map (vector area 'mouse-1) #'strata-timeline-press)))
    map)
  "Keys in the timeline, beside those of the list of turns.
Those of the mouse are in strata-mouse.el.")

(define-derived-mode strata-timeline-mode strata-list-mode "Timeline"
  "Who edited a document, along the time.  Yours to the left, agents to the right.

\\{strata-timeline-mode-map}"
  (setq-local strata--refresh-function #'strata-timeline--refresh
              strata--newest-function (lambda () (when strata--turns (strata-timeline--to-turn (car strata--turns))))
              track-mouse t cursor-type nil
              strata-timeline--where (make-hash-table :test 'eq))
  ;; The chosen card shows where one is.
  (setq-local hl-line-range-function (lambda () (cons (point) (point))))
  (jit-lock-register #'strata-timeline--draw)
  (add-hook 'post-command-hook #'strata-timeline--moved -10 t)
  (add-hook 'post-command-hook #'strata-timeline--read-older-soon 10 t)
  (add-hook 'window-scroll-functions #'strata-timeline--scrolled nil t)
  (add-hook 'pre-command-hook #'strata-timeline--rest-now nil t)
  (add-hook 'window-size-change-functions #'strata-timeline--resized nil t)
  (add-hook 'kill-buffer-hook #'strata-timeline--stop nil t))

(defun strata-timeline--stop ()
  "End looking for new edits, and all that waits."
  (dolist (timer (list strata-timeline--timer strata--rest strata-timeline--preparing strata-timeline--head-timer))
    (when (timerp timer) (cancel-timer timer))))

(defun strata-timeline--plain (row)
  "ROW as text, for terminals."
  (if-let* ((gap (plist-get row :gap))) (propertize (format "%46s %s" "┈┈" gap) 'face 'shadow)
    (cl-flet ((half (turn)
                (if (not turn) (make-string 42 ?\s)
                  (truncate-string-to-width
                   (concat (propertize (truncate-string-to-width (strata--name (strata-turn-who turn)) 24 nil nil "…")
                                       'face (list :foreground (strata-timeline--colour-of turn)))
                           (if-let* ((model (strata-timeline-model (plist-get (strata-turn-who turn) :model)))) (concat " " model) "")
                           (format " %s %s" (strata--amount (strata-turn-new turn) "+") (strata--amount (strata-turn-gone turn) "−"))
                           (if (and (not strata--everywhere) (strata--taken-p turn strata-timeline--pairs)) " taken back" "")
                           (if (memq turn strata--marked) " *" ""))
                   42 nil ?\s))))
      (concat " " (half (plist-get row :left)) (if (plist-get row :left) "●" " ")
              (format-time-string " %H:%M " (/ (strata-timeline--time row) 1000))
              (if (plist-get row :right) "●" " ") " " (half (plist-get row :right))))))

(defun strata-timeline--draw (from to)
  "Draw the rows between FROM and TO; called as they come into sight."
  (when (and (display-graphic-p) strata-timeline--rows)
    (save-excursion
      (goto-char from)
      (forward-line 0)
      (with-silent-modifications
        (while (and (< (point) to) (not (eobp)))
          ;; Drawn ahead already, see `strata-timeline--prepare'.
          (unless (get-text-property (point) 'display) (strata-timeline--draw-line))
          (forward-line 1))))
    (strata-timeline--prepare-soon)))

(defun strata-timeline--draw-line ()
  "Draw the row at point."
  (when-let* ((n (get-text-property (point) 'strata-row)) ((< n (length strata-timeline--rows)))
              (row (aref strata-timeline--rows n)))
    (add-text-properties
     (point) (line-end-position)
     (list 'display (strata-timeline--draw-row row n) 'strata-ready nil
           ;; Emacs finds the pixels of an image again only under a face with
           ;; the colours they were made for, and what is made ahead is made
           ;; for the frame's.  A buffer with a background of its own would
           ;; have each row made twice.
           'face (list :foreground (face-foreground 'default nil t) :background (face-background 'default nil t))))))

;;;; Drawn before they come into sight

;; To turn a row into pixels takes 12 ms, most of it for its words; the head
;; takes 30.  A frame of a smooth movement has 16.  So the rows beyond both
;; edges are made ready in the pauses between two events, and while the wheel
;; turns nothing else is drawn: a card is chosen when it rests.

(defcustom strata-timeline-ahead 40
  "How many rows beyond the window's edges are drawn before they are seen.
0 draws each as it comes into sight, which makes scrolling jerk."
  :type 'natnum :group 'strata)

;; These are only in an Emacs that shows images.
(defvar image-cache-eviction-delay)
(declare-function image-size "image.c" (spec &optional pixels frame))
(declare-function pixel-scroll-precision-scroll-up "pixel-scroll" (delta))
(declare-function pixel-scroll-precision-scroll-down "pixel-scroll" (delta))

(defvar strata-timeline--gliding nil "Non-nil while the rows glide: nothing else is drawn.")

(defun strata-timeline--prepare-soon ()
  "Draw rows ahead as soon as Emacs has nothing else to do."
  (unless (or (timerp strata-timeline--preparing) (zerop strata-timeline-ahead) (not (display-graphic-p)))
    (setq strata-timeline--preparing (run-with-timer 0.004 nil #'strata-timeline--prepare (current-buffer)))))

(defun strata-timeline--ready-p (pos)
  "Non-nil if the row at POS is drawn and Emacs still has its pixels."
  (when-let* ((time (get-text-property pos 'strata-ready)))
    (or (not (numberp image-cache-eviction-delay))
        (< (- (float-time) time) (/ image-cache-eviction-delay 2.0)))))

(defun strata-timeline--next-unready (window)
  "The row nearest to the edges of WINDOW that is to be drawn, or nil."
  (let ((down (window-start window)) (up (window-start window)) (end (window-end window)) found)
    (save-excursion
      (goto-char down)
      (while (and (not found) (< (point) end) (not (eobp)))
        (if (strata-timeline--ready-p (point)) (forward-line 1) (setq found (point))))
      (setq down (point))
      (cl-loop repeat strata-timeline-ahead until found do
               (goto-char down)
               (cond ((eobp)) ((strata-timeline--ready-p (point)) (forward-line 1) (setq down (point)))
                     (t (setq found (point))))
               (goto-char up)
               (when (and (not found) (zerop (forward-line -1)))
                 (setq up (point))
                 (unless (strata-timeline--ready-p (point)) (setq found (point))))))
    found))

(defun strata-timeline--prepare-chosen ()
  "Have the pixels of the rows around the chosen one as they look when chosen."
  (when-let* ((n (car strata-timeline--chosen)) (side (cdr strata-timeline--chosen)))
    (dolist (at (list (1+ n) (1- n) (+ n 2) (- n 2)))
      (when-let* (((not (input-pending-p))) ((< -1 at (length strata-timeline--rows)))
                  (row (aref strata-timeline--rows at)) ((not (plist-get row :gap))))
        (let ((strata-timeline--chosen (cons at (if (plist-get row side) side (if (eq side :left) :right :left)))))
          (image-size (strata-timeline--draw-row row at) t))))))

(defun strata-timeline--prepare (buffer)
  "Draw rows of BUFFER ahead for a few milliseconds, and go on later."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq strata-timeline--preparing nil)
      (when-let* (((not strata-timeline--gliding))
                  (window (get-buffer-window buffer 'visible)) (stop (+ (float-time) 0.006)))
        (with-selected-frame (window-frame window)
          (let (at)
            (while (and (not (input-pending-p)) (< (float-time) stop)
                        (setq at (strata-timeline--next-unready window)))
              (save-excursion
                (goto-char at)
                (with-silent-modifications
                  (unless (get-text-property at 'display) (strata-timeline--draw-line))
                  (let ((image (get-text-property at 'display)))
                    (when (eq (car-safe image) 'image) (image-size image t)))
                  (put-text-property at (min (point-max) (1+ (line-end-position))) 'strata-ready (float-time)))))
            (if (strata-timeline--next-unready window) (strata-timeline--prepare-soon)
              (unless strata--rest (strata-timeline--prepare-chosen)))))))))

(defun strata-timeline--set-head-soon ()
  "Draw the head when no further step follows."
  (when (timerp strata-timeline--head-timer) (cancel-timer strata-timeline--head-timer))
  (setq strata-timeline--head-timer
        (run-with-timer 0.12 nil (lambda (buffer)
                                   (when (buffer-live-p buffer)
                                     (with-current-buffer buffer
                                       (setq strata-timeline--head-timer nil)
                                       (if strata-timeline--gliding (strata-timeline--set-head-soon)
                                         (strata-timeline--set-head)
                                         (force-mode-line-update)))))
                        (current-buffer))))

(defun strata-timeline--scroll-p (command)
  "Non-nil if COMMAND moves the window and not point."
  (and (symbolp command) command (string-search "scroll" (symbol-name command)) t))

(defun strata-timeline--rest-now ()
  "Choose where scrolling ended, before a command that asks for it."
  (when (and strata--rest (not (strata-timeline--scroll-p this-command)))
    (cancel-timer strata--rest)
    (setq strata--rest nil)
    (strata-timeline--moved-to)))

(defun strata-timeline--rested (buffer)
  "Choose the card point is at in BUFFER: the wheel rests."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq strata--rest nil)
      ;; Point is the window's own while another one is selected.
      (when-let* ((window (get-buffer-window buffer 'visible)))
        (with-selected-window window (strata-timeline--moved-to) (strata--moved)))
      (strata-timeline--prepare-soon))))

(defun strata-timeline--redraw (&rest lines)
  "Draw the rows LINES again, if they had been."
  (when (display-graphic-p)
    (save-excursion
      (with-silent-modifications
        (dolist (line (delete-dups (delq nil lines)))
          (goto-char (point-min))
          (when (and (zerop (forward-line line)) (get-text-property (point) 'display))
            (strata-timeline--draw-line)))))))

(defun strata-timeline--set-width ()
  "Take the width from the window, and the font anew."
  (setq strata-timeline--size nil)
  (setq strata-timeline--width
        (if-let* ((window (get-buffer-window nil t))) (max 560 (- (window-body-width window t) 2)) 1000)))

(defun strata-timeline--refresh ()
  "Read the turns again and draw them, with the same one chosen."
  (let* ((store (strata--store)) (inhibit-read-only t) (begin (get-text-property (line-beginning-position) 'strata-turn))
         (chosen (and begin (cons (strata-timeline--key begin) (strata-turn-begin begin))))
         (document (and (not strata--everywhere) (strata--document))) (doc (and document (strata-doc-id document)))
         (window (get-buffer-window nil t)) (at-top (and window (= (window-start window) (point-min)))))
    (setq strata-timeline--pairs (and doc (strata--pairs store doc))
          strata-timeline--moves (and doc (vconcat (strata-store-moves store doc strata--most)))
          strata-timeline--state (strata-timeline--state)
          strata-timeline--where (make-hash-table :test 'eq)
          strata--marked nil strata-timeline--hover nil
          strata-timeline--all (cl-remove-if (lambda (turn) (and doc (plist-get (strata-turn-who turn) :rest)
                                                                 (strata--taken-p turn strata-timeline--pairs)))
                                             (strata-turns store doc strata--most))
          strata-timeline--older strata-turns-before)
    (when (timerp strata-timeline--reading) (cancel-timer strata-timeline--reading) (setq strata-timeline--reading nil))
    (strata-timeline--collect strata-timeline--all)
    (strata-timeline--set-width)
    (strata-timeline--fill)
    (goto-char (point-min))
    ;; The same turn has got steps, if it still goes on.
    (let ((turn (or (and chosen (cl-find-if (lambda (turn) (and (equal (car chosen) (strata-timeline--key turn))
                                                                (= (cdr chosen) (strata-turn-begin turn))))
                                            strata--turns))
                    (car strata--turns))))
      (when turn (strata-timeline--to-turn turn (not at-top))))
    ;; At once: until then the head is that of the list.
    (strata-timeline--set-head)))

(defun strata-timeline--make-rows ()
  "Return the rows for `strata--turns'; the last one tells what follows."
  (let ((rows (strata-timeline--arrange strata--turns)))
    ;; Whether a turn's line goes on below its own card.
    (cl-loop for i from 0 below (1- (length rows)) do
             (let ((next (mapcar #'car (plist-get (aref rows (1+ i)) :through))) (row (aref rows i)))
               (when (memq (plist-get row :left) next) (setq row (append row '(:left-on t))))
               (when (and (plist-get row :right) (memq (plist-get row :right) next)) (setq row (append row '(:right-on t))))
               (setf (aref rows i) row)))
    (cond (strata-timeline--older (vconcat rows '((:gap "Older ones follow…"))))
          ((zerop (length rows)) rows)
          (t (vconcat rows '((:gap "The record begins here")))))))

(defun strata-timeline--insert-rows (from)
  "Write the rows from the one numbered FROM on at point."
  (cl-loop for i from from below (length strata-timeline--rows) for row = (aref strata-timeline--rows i) do
           (insert (propertize (strata-timeline--plain row) 'strata-row i
                               'strata-turn (or (plist-get row :right) (plist-get row :left)))
                   "\n")))

;; What is read at first are the newest steps; when the end comes near, the
;; next older ones are read, and only the rows that they change are written.

(defvar strata-timeline--part 5000 "How many older steps are read at a time.")
(defvar strata-timeline--piece 1250 "How many of them in one go, so that no key has to wait.")

(defun strata-timeline--near-end-p (window)
  "Non-nil if WINDOW shows one of the last rows, or almost."
  ;; Worked out anew: until the next redisplay the old value is wrong.
  (let ((seen (max (window-point window) (window-end window t))))
    (save-excursion
      (goto-char (point-max))
      (forward-line -25)
      (<= (point) seen))))

(defun strata-timeline--read-older-soon (&optional buffer)
  "Read older steps for BUFFER in a moment if the end of the rows is near then.
Not looked at now: where the window ends is known once it is drawn."
  (with-current-buffer (or buffer (current-buffer))
    (when (and strata-timeline--older (not (timerp strata-timeline--reading)))
      (setq strata-timeline--reading (run-with-timer 0.02 nil #'strata-timeline--read-older-now (current-buffer))))))

(defun strata-timeline--read-older-now (buffer)
  "Read older steps for BUFFER if its window is near the end of the rows."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq strata-timeline--reading nil)
      (when-let* ((window (get-buffer-window nil 'visible)) ((strata-timeline--near-end-p window)))
        (strata-timeline--read-older buffer)))))

(defun strata-timeline--read-older (buffer &optional done changed)
  "Read the next older steps for BUFFER, and show them a moment later.
DONE is how many were read since rows were written last, CHANGED the turns
that got longer by that."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq strata-timeline--reading nil)
      (with-demoted-errors "strata: %S"
        (when strata-timeline--older
          (let* ((store (strata--store)) (document (and (not strata--everywhere) (strata--document)))
                 (doc (and document (strata-doc-id document)))
                 (older (strata-turns store doc strata-timeline--piece strata-timeline--older)) (next strata-turns-before)
                 (done (+ (or done 0) strata-timeline--piece))
                 (joined (strata-turns-join strata-timeline--all
                                            (cl-remove-if (lambda (turn) (and doc (plist-get (strata-turn-who turn) :rest)
                                                                              (strata--taken-p turn strata-timeline--pairs)))
                                                          older))))
            (when doc
              (setq strata-timeline--moves
                    (vconcat (strata-store-moves store doc strata-timeline--piece
                                                 (and (> (length strata-timeline--moves) 0) (car (aref strata-timeline--moves 0))))
                             strata-timeline--moves)))
            (cl-incf strata--most strata-timeline--piece)
            (setq strata-timeline--all (car joined) strata-timeline--older next
                  ;; In a timer of its own: keys and the wheel go first.
                  changed (append (cdr joined) changed)
                  strata-timeline--reading
                  (if (and next (< done strata-timeline--part))
                      (run-with-timer 0.001 nil #'strata-timeline--read-older buffer done changed)
                    (run-with-timer 0.001 nil #'strata-timeline--show-older buffer changed)))))))))

(defun strata-timeline--same-row-p (a b)
  "Non-nil if the rows A and B look the same."
  (and (cl-every (lambda (key) (equal (plist-get a key) (plist-get b key)))
                 '(:gap :day :left-lane :right-lane :left-on :right-on))
       (eq (plist-get a :left) (plist-get b :left)) (eq (plist-get a :right) (plist-get b :right))
       (equal (length (plist-get a :links)) (length (plist-get b :links)))
       (let ((one (plist-get a :through)) (two (plist-get b :through)))
         (and (= (length one) (length two))
              (cl-every (lambda (x y) (and (eq (car x) (car y)) (eql (cdr x) (cdr y)))) one two)))))

(defun strata-timeline--show-older (buffer changed)
  "Write the rows of BUFFER that older steps added; the turns CHANGED got longer."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq strata-timeline--reading nil)
      (let ((old strata-timeline--rows) (inhibit-read-only t) (from 0) (window (get-buffer-window nil 'visible)))
        (dolist (turn changed) (remhash turn strata-timeline--where))
        (strata-timeline--collect strata-timeline--all strata-timeline--agents)
        (setq strata--turns (cl-remove-if-not #'strata-timeline--shown-p strata-timeline--all)
              strata-timeline--rows (strata-timeline--make-rows))
        (while (and (< from (min (length old) (length strata-timeline--rows)))
                    (let ((row (aref strata-timeline--rows from)))
                      (and (strata-timeline--same-row-p (aref old from) row)
                           (not (memq (plist-get row :left) changed)) (not (memq (plist-get row :right) changed)))))
          (cl-incf from))
        (let ((line (line-number-at-pos)) (top (and window (line-number-at-pos (window-start window))))
              (scroll (and window (window-vscroll window t))))
          (with-silent-modifications
            (goto-char (point-min)) (forward-line from)
            (delete-region (point) (point-max))
            (strata-timeline--insert-rows from))
          (goto-char (point-min)) (forward-line (1- line))
          (when window
            (set-window-point window (point))
            (when (> top from)
              (set-window-start window (save-excursion (goto-char (point-min)) (forward-line (1- top)) (point)) t)
              (set-window-vscroll window scroll t))))
        (strata-timeline--set-head-soon)
        (when (fboundp 'strata-timeline--prepare-soon) (strata-timeline--prepare-soon))
        ;; Still at the end: filtered, or gone there with one key.
        (strata-timeline--read-older-soon)))))

(defun strata-timeline--scrolled (window _start)
  "Read older steps if WINDOW comes near the end."
  (strata-timeline--read-older-soon (window-buffer window)))

(defun strata-timeline--fill ()
  "Write the rows for what is not filtered out."
  (let ((inhibit-read-only t))
    (setq strata--turns (cl-remove-if-not #'strata-timeline--shown-p strata-timeline--all)
          strata-timeline--rows (strata-timeline--make-rows)
          strata-timeline--chosen nil strata-timeline--hover nil)
    (erase-buffer)
    (strata-timeline--insert-rows 0)
    (strata-timeline--read-older-soon)
    (when (bobp)
      (insert (if strata-timeline--all "  Nothing matches.  f: show all authors  /: other words\n"
                "  Nothing changed here since strata records.  a: all documents\n")))))

(defun strata-timeline--state ()
  "What tells whether there is something new."
  (if strata--everywhere
      (let (all) (maphash (lambda (_ doc) (when (strata-doc-p doc) (push (cons (strata-doc-id doc) (strata-doc-seq doc)) all))) strata--docs) all)
    (when-let* ((doc (and (buffer-live-p strata--target) (gethash strata--target strata--docs))) ((strata-doc-p doc)))
      (strata-doc-seq doc))))

(defun strata-timeline--look (buffer)
  "Show new edits in BUFFER, if it is in sight and not in use this moment."
  (when (and (buffer-live-p buffer) (get-buffer-window buffer 'visible)
             (not (minibufferp (window-buffer (selected-window)))))
    (with-current-buffer buffer
      ;; Far down, with older steps read, new ones wait until the top is back.
      (when (and (not strata--marked) (not (equal strata-timeline--state (strata-timeline--state)))
                 (or (<= strata--most (default-value 'strata--most))
                     (= (window-start (get-buffer-window buffer 'visible)) (point-min))))
        (setq strata--most (default-value 'strata--most))
        (with-demoted-errors "strata: %S"
          (if-let* ((window (get-buffer-window buffer 'visible)))
              (with-selected-window window (strata-timeline--refresh))))))))

(defun strata-timeline--resized (window)
  "Draw anew if WINDOW has another width."
  (with-current-buffer (window-buffer window)
    (let ((old strata-timeline--width))
      (when (and (derived-mode-p 'strata-timeline-mode) old (/= old (strata-timeline--set-width)))
        (strata-timeline--redraw-all)))))

(defun strata-timeline--redraw-all ()
  "Have every row drawn anew when it is in sight."
  (with-silent-modifications (remove-text-properties (point-min) (point-max) '(display nil)))
  (jit-lock-refontify)
  (strata-timeline--set-head))

;;;; Choosing

(defun strata-timeline--choose (side)
  "Choose the card on SIDE of the row at point, or the one that is there."
  (when-let* ((n (get-text-property (line-beginning-position) 'strata-row)) (row (aref strata-timeline--rows n)))
    (let* ((side (if (plist-get row side) side (if (eq side :left) :right :left))) (turn (plist-get row side))
           (old strata-timeline--chosen))
      (setq strata-timeline--chosen (and turn (cons n side)))
      (with-silent-modifications
        (put-text-property (line-beginning-position) (line-end-position) 'strata-turn turn))
      (unless (equal old strata-timeline--chosen)
        (strata-timeline--redraw (car old) n)
        (strata-timeline--set-head-soon)
        (strata-timeline--prepare-soon)))))

(defun strata-timeline--moved ()
  "Choose the card point is at after a command; after scrolling, once it rests."
  (when (derived-mode-p 'strata-timeline-mode)
    (when strata--rest (cancel-timer strata--rest) (setq strata--rest nil))
    (if (not (strata-timeline--scroll-p this-command)) (strata-timeline--moved-to)
      (strata-timeline--prepare-soon)
      (setq strata--rest (run-with-timer 0.15 nil #'strata-timeline--rested (current-buffer))))))

(defun strata-timeline--moved-to ()
  "Choose the card in the line point is in now."
  (when (derived-mode-p 'strata-timeline-mode)
    (when (and (eobp) (bolp) (not (bobp))) (forward-line -1))
    ;; A pause always has a row below it, but the last row tells the end.
    (when-let* ((n (get-text-property (line-beginning-position) 'strata-row))
                ((plist-get (aref strata-timeline--rows n) :gap)))
      (forward-line (if (= n (1- (length strata-timeline--rows))) -1 1)))
    (let ((n (get-text-property (line-beginning-position) 'strata-row)))
      (unless (or (null n) (plist-get (aref strata-timeline--rows n) :gap) (eql n (car strata-timeline--chosen)))
        (strata-timeline--choose (or (cdr strata-timeline--chosen) :right))))))

(defcustom strata-timeline-glide 0.14
  "How many seconds the rows glide to one outside the window; 0: they jump."
  :type 'number :group 'strata)

(defun strata-timeline--pixels (from to)
  "How high the rows FROM up to, but without, TO are together."
  (save-excursion
    (goto-char (point-min))
    (forward-line from)
    (cl-loop repeat (- to from)
             unless (get-text-property (point) 'display) do (with-silent-modifications (strata-timeline--draw-line))
             sum (let ((image (get-text-property (point) 'display)))
                   (if (eq (car-safe image) 'image) (cdr (image-size image t)) (frame-char-height)))
             do (forward-line 1))))

(defun strata-timeline--away (row)
  "How many pixels to scroll until ROW is in sight as a whole: down is positive."
  (let* ((top (or (get-text-property (window-start) 'strata-row) 0)) (hidden (window-vscroll nil t))
         ;; The pause above the first belongs to it.
         (row (if (= row 1) 0 row)))
    (cond ((> (abs (- row top)) 60) 0)
          ((<= row top) (- (+ (strata-timeline--pixels row top) hidden)))
          (t (max 0 (- (strata-timeline--pixels top (1+ row)) hidden (window-body-height nil t)))))))

(defun strata-timeline--glide (row)
  "Scroll softly until ROW is in sight.  A key ends it where it is."
  (when (and (display-graphic-p) (> strata-timeline-glide 0) (eq (window-buffer) (current-buffer)))
    (require 'pixel-scroll)
    (let ((strata-timeline--gliding t) (all (strata-timeline--away row)) (begin (float-time)) (done 0))
      (when (< 0 (abs all) (* 2 (window-body-height nil t)))
        (condition-case nil
            (while (and (/= done all) (not (input-pending-p)))
              (let* ((part (min 1.0 (/ (- (float-time) begin) strata-timeline-glide)))
                     (to (round (* all (- 1 (expt (- 1 part) 3))))) (move (- to done)))
                (cond ((> move 0) (pixel-scroll-precision-scroll-down move))
                      ((< move 0) (pixel-scroll-precision-scroll-up (- move))))
                (setq done to)
                (redisplay)
                (when (< part 1.0) (sit-for 0.006 t))))
          ((beginning-of-buffer end-of-buffer) nil))))))

(defun strata-timeline--step (n test)
  "Go N rows on, over those for which TEST, called with a row, is nil."
  (let ((at (or (get-text-property (line-beginning-position) 'strata-row) 0)) (way (if (< n 0) -1 1)) found)
    (dotimes (_ (abs n))
      (when-let* ((next (cl-loop for i = (+ at way) then (+ i way) while (< -1 i (length strata-timeline--rows))
                                 when (funcall test (aref strata-timeline--rows i)) return i)))
        (setq at next found t)))
    (unless found (user-error (if (< n 0) "This is the newest" "This is the oldest (+ looks further back)")))
    ;; Chosen at once; the window comes after it.
    (save-excursion
      (goto-char (point-min))
      (forward-line at)
      (strata-timeline--moved-to))
    (strata-timeline--glide at)
    (strata-timeline--prepare-soon)
    (goto-char (point-min))
    (forward-line at)
    ;; The pause above belongs to it.
    (when (and (= 1 at) (= (window-start) (point))) (set-window-start nil (point-min)))))

(defun strata-timeline-next (&optional n)
  "Go to the next older row, or N further."
  (interactive "p" strata-timeline-mode)
  (strata-timeline--step (or n 1) (lambda (row) (not (plist-get row :gap)))))

(defun strata-timeline-previous (&optional n)
  "Go to the next newer row, or N further."
  (interactive "p" strata-timeline-mode)
  (strata-timeline-next (- (or n 1))))

(defun strata-timeline-next-same (&optional n)
  "Go to the next older turn of the same author, or N further."
  (interactive "p" strata-timeline-mode)
  (let* ((key (strata-timeline--key (strata--turn))) (side (cdr strata-timeline--chosen)))
    (strata-timeline--step (or n 1) (lambda (row) (when-let* ((turn (plist-get row side))) (equal key (strata-timeline--key turn)))))
    (strata-timeline--choose side)))

(defun strata-timeline-previous-same (&optional n)
  "Go to the next newer turn of the same author, or N further."
  (interactive "p" strata-timeline-mode)
  (strata-timeline-next-same (- (or n 1))))

(defun strata-timeline-left ()
  "Choose your turn in this row, or the next row that has one."
  (interactive nil strata-timeline-mode)
  (strata-timeline--aside :left))

(defun strata-timeline-right ()
  "Choose the agent's turn in this row, or the next row that has one."
  (interactive nil strata-timeline-mode)
  (strata-timeline--aside :right))

(defun strata-timeline--aside (side)
  "Choose the card on SIDE, here or further down."
  (unless (plist-get (aref strata-timeline--rows (or (get-text-property (line-beginning-position) 'strata-row) 0)) side)
    (strata-timeline--step 1 (lambda (row) (plist-get row side))))
  (strata-timeline--choose side))

(defun strata-timeline--to-turn (turn &optional stay)
  "Go to TURN; STAY non-nil: without scrolling it into the middle."
  (when-let* ((n (cl-position-if (lambda (row) (or (eq turn (plist-get row :left)) (eq turn (plist-get row :right)))) strata-timeline--rows)))
    (goto-char (point-min))
    (forward-line n)
    (strata-timeline--choose (if (strata-timeline--agent-p turn) :right :left))
    (when-let* ((window (get-buffer-window)))
      (set-window-point window (point))
      (cond ((<= n 1) (set-window-start window (point-min)))
            ((not stay) (with-selected-window window (recenter)))))))

;;;; The mouse

(defun strata-timeline--under (event)
  "The (LINE . SIDE) EVENT happened at, or nil."
  (let* ((posn (event-start event)) (area (posn-area posn)) (window (posn-window posn)))
    (when (and (windowp window) (eq (current-buffer) (window-buffer window)) (integer-or-marker-p (posn-point posn))
               (not (memq area '(header-line mode-line))))
      (when-let* ((n (get-text-property (posn-point posn) 'strata-row)) (row (aref strata-timeline--rows n)) ((not (plist-get row :gap))))
        (let ((side (pcase area
                      ('strata-card-left :left) ('strata-card-right :right)
                      (_ (if (< (or (car (posn-object-x-y posn)) 0) (/ strata-timeline--width 2)) :left :right)))))
          (and (or area (not (display-graphic-p))) (plist-get row side) (cons n side)))))))

(defun strata-timeline-click (event)
  "Choose the card clicked on and show its change; EVENT is the click."
  (interactive "e")
  (let ((window (posn-window (event-start event))))
    (select-window window)
    (when-let* ((card (strata-timeline--under event)))
      (goto-char (posn-point (event-start event)))
      (forward-line 0)
      (strata-timeline--choose (cdr card))
      card)))

(defun strata-timeline-click-go (event)
  "Go to where the card clicked on wrote; EVENT is the click."
  (interactive "e")
  (when (strata-timeline-click event) (strata--moved) (strata-go)))

(defun strata-timeline-press (event)
  "Do what the button says that EVENT clicked on."
  (interactive "e")
  (let ((command (intern (string-remove-prefix "strata-button-" (symbol-name (posn-area (event-start event)))))))
    (when (strata-timeline-click event)
      (strata--moved)
      (call-interactively command))))

;;;; What to show

(defun strata-timeline--toggle (key)
  "Hide or show the author KEY."
  (let ((turn (get-text-property (line-beginning-position) 'strata-turn)))
    (setq strata-timeline--hidden (if (member key strata-timeline--hidden) (remove key strata-timeline--hidden)
                                    (cons key strata-timeline--hidden)))
    (strata-timeline--filled turn)))

(defun strata-timeline--filled (turn)
  "Fill in the rows after a filter changed, and go to TURN or what is near."
  (strata-timeline--fill)
  (goto-char (point-min))
  (strata-timeline--set-head)
  (when-let* ((near (or (and turn (memq turn strata--turns) turn)
                        (and turn (cl-find-if (lambda (other) (<= (strata-turn-end other) (strata-turn-end turn))) strata--turns))
                        (car strata--turns))))
    (strata-timeline--to-turn near)))

(defun strata-timeline-only ()
  "Show only the author of the chosen turn, or all again."
  (interactive nil strata-timeline-mode)
  (let ((turn (strata--turn)))
    (setq strata-timeline--hidden
          (unless strata-timeline--hidden (remove (strata-timeline--key turn) (mapcar #'car strata-timeline--agents))))
    (strata-timeline--filled turn)))

(defun strata-timeline-filter ()
  "Choose whose turns are shown: all, yours, all agents or one."
  (interactive nil strata-timeline-mode)
  (let* ((keys (mapcar #'car strata-timeline--agents))
         (choices (append `(("everyone" . nil) (,(strata--name '(:author user)) . ,(remq 'user keys)) ("all agents" . (user)))
                          (cl-loop for (key _ who) in strata-timeline--agents unless (eq key 'user)
                                   collect (cons (string-trim (format "%s  %s %s" (strata--name who) (or (strata-timeline-model (plist-get who :model)) "")
                                                                      (or (plist-get who :version) "")))
                                                 (remove key keys)))))
         (turn (get-text-property (line-beginning-position) 'strata-turn)))
    (setq strata-timeline--hidden (cdr (assoc (completing-read "Show the turns of: " choices nil t) choices)))
    (strata-timeline--filled turn)))

(defun strata-timeline-search (words)
  "Show only turns with WORDS in their text, author, model, command or file."
  (interactive (list (read-string "Only turns with (empty: all): " strata-timeline--words)) strata-timeline-mode)
  (setq strata-timeline--words (and (not (string-blank-p words)) (regexp-quote (string-trim words))))
  (strata-timeline--filled (get-text-property (line-beginning-position) 'strata-turn)))

(defun strata-timeline-zoom ()
  "Change between cards and one line for each turn."
  (interactive nil strata-timeline-mode)
  (setq strata-timeline--compact (not strata-timeline--compact) strata-timeline--factor 1.0)
  (strata-timeline--redraw-all)
  (when (get-buffer-window) (recenter)))

(defun strata-timeline--zoom-by (step)
  "Go STEP sizes up or down; return nil if there is none."
  (let* ((at (or (cl-position (cons strata-timeline--compact strata-timeline--factor) strata-timeline--sizes :test #'equal) 3))
         (new (and (< -1 (+ at step) (length strata-timeline--sizes)) (nth (+ at step) strata-timeline--sizes))))
    (when new
      (setq strata-timeline--compact (car new) strata-timeline--factor (cdr new))
      (strata-timeline--redraw-all)
      t)))

(defun strata-timeline-larger (&optional n)
  "Make the cards larger by N sizes; from one line for each they become cards."
  (interactive "p" strata-timeline-mode)
  (unless (strata-timeline--zoom-by (or n 1)) (user-error "They don't get larger"))
  (when (get-buffer-window) (recenter)))

(defun strata-timeline-smaller (&optional n)
  "Make the cards smaller by N sizes, down to one line for each."
  (interactive "p" strata-timeline-mode)
  (unless (strata-timeline--zoom-by (- (or n 1))) (user-error "They don't get smaller"))
  (when (get-buffer-window) (recenter)))

(defun strata-timeline-mark ()
  "Mark this turn, or no longer; `u' then takes back all marked ones."
  (interactive nil strata-timeline-mode)
  (let ((turn (strata--turn)))
    (setq strata--marked (if (memq turn strata--marked) (remq turn strata--marked) (cons turn strata--marked)))
    (strata-timeline--redraw (car strata-timeline--chosen))
    (ignore-errors (strata-timeline-next))))

(defun strata-timeline-to-list ()
  "Show the same as a plain list."
  (interactive nil strata-timeline-mode)
  (let ((target strata--target) (everywhere strata--everywhere))
    (strata-quit)
    (with-current-buffer target (strata everywhere))))

;;;; Going back in time

(defun strata-timeline-take-back ()
  "Take back the chosen turn, or the marked ones; what others wrote stays.
One that is taken back already is brought back."
  (interactive nil strata-timeline-mode)
  (let* ((turn (strata--turn)) taker)
    (when (and (not strata--marked) (not strata--everywhere) (strata--taken-p turn strata-timeline--pairs))
      ;; The newest one: it may have been taken back several times.
      (setq taker (cl-find-if (lambda (other) (eq turn (gethash other strata-timeline--took))) strata--turns))
      (unless taker (user-error "What took this back is hidden or too long ago"))
      (setq strata--marked (list taker)))
    (unwind-protect (strata-take-back)
      (when taker (setq strata--marked nil)))))

(defun strata-timeline--text-after (turn)
  "The text of the target as it was after TURN."
  (let* ((doc (strata-doc-id (strata--document))) (last (cl-reduce #'max (strata--seqs (list turn) doc)))
         (now (with-current-buffer strata--target (save-restriction (widen) (buffer-substring-no-properties 1 (point-max))))))
    (car (strata--edits (strata--store) doc (1+ last) now))))

(defun strata-timeline-restore ()
  "Make the document again what it was after this turn.
All that was done since goes, whoever did it.  That is an edit like any
other: it is a turn of its own and can be taken back."
  (interactive nil strata-timeline-mode)
  (when strata--everywhere (user-error "Only in one document (a)"))
  (let* ((turn (strata--turn)) (text (strata-timeline--text-after turn)) (time (/ (strata-turn-end turn) 1000)))
    (when (y-or-n-p (format "Make %s what it was at %s?  Everything since goes, u brings it back. "
                            (buffer-name strata--target) (format-time-string "%a %H:%M" time)))
      (strata--clear)
      (with-current-buffer strata--target (strata--make-text text))
      (strata-refresh)
      (strata-timeline--to-turn (car strata--turns))
      (message "%s is as it was at %s; u here brings the rest back" (buffer-name strata--target) (format-time-string "%H:%M" time)))))

(defun strata-timeline-session ()
  "Show the conversation the agent had when it did this turn."
  (interactive nil strata-timeline-mode)
  (let ((turn (strata--turn)))
    (unless strata-timeline-session-function (user-error "`strata-timeline-session-function' is not set"))
    (unless (plist-get (strata-turn-who turn) :session) (user-error "It is not known which conversation this was"))
    (funcall strata-timeline-session-function (strata-turn-who turn) (/ (strata-turn-end turn) 1000))))

(defcustom strata-timeline-pace 0.9
  "Seconds each turn is shown for when the past is played."
  :type 'number
  :group 'strata)

(defun strata-timeline-play ()
  "Play how the document came to be, from this turn to now.
What each turn wrote is marked.  SPC pauses, any other key ends it."
  (interactive nil strata-timeline-mode)
  (when strata--everywhere (user-error "Only in one document (a)"))
  (let* ((turns (reverse (cl-loop for turn in strata--turns collect turn until (eq turn (strata--turn)))))
         (target strata--target) (list (current-buffer)) (mode (buffer-local-value 'major-mode target))
         (buffer (get-buffer-create "*strata playback*")) (first (strata--turn)) before going)
    (strata--clear)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (let ((inhibit-read-only t) (strata--busy t)) (erase-buffer) (delay-mode-hooks (funcall mode)))
            (setq buffer-read-only t))
          (let ((window (or (get-buffer-window target)
                            (display-buffer target '((display-buffer-use-some-window) (inhibit-same-window . t))))))
            (set-window-buffer window buffer)
            (setq going t)
            (while (and going turns)
              (let* ((turn (pop turns)) (text (strata-timeline--text-after turn)))
                (strata-timeline--to-turn turn t)
                (with-current-buffer buffer
                  (let ((inhibit-read-only t) (strata--busy t) (differences (and before (strata-differences before text))))
                    (remove-overlays)
                    (if (null before) (insert text)
                      (pcase-dolist (`(,pos ,del ,ins) (reverse differences))
                        (goto-char pos) (delete-region pos (+ pos (length del))) (insert ins)
                        (let ((overlay (make-overlay pos (point)))) (overlay-put overlay 'face 'strata-back))))
                    (setq before text)
                    (when differences
                      (goto-char (caar differences))
                      (set-window-point window (point))
                      (with-selected-window window (recenter (/ (window-height) 3)))))
                  (setq header-line-format
                        (format " ▶ %s  %s   SPC pauses, any other key ends" (format-time-string "%F %H:%M" (/ (strata-turn-end turn) 1000))
                                (strata--name (strata-turn-who turn)))))
                (unless (sit-for strata-timeline-pace)
                  (let ((key (read-event)))
                    (if (eq key ?\s) (progn (message "Paused; a key goes on") (read-event)) (setq going nil))))))
            (when (window-live-p window) (set-window-buffer window target))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (with-current-buffer list (when going (strata-timeline--to-turn (or (car strata--turns) first)))))))

;;;; Opening

;;;###autoload
(defun strata-timeline (&optional everywhere)
  "Show along the time who edited this document, and act on it.
Your turns are to the left, those of agents to the right.  With a prefix
argument EVERYWHERE, those in all documents."
  (interactive "P")
  (let* ((target (if (derived-mode-p 'strata-list-mode) strata--target (or (buffer-base-buffer) (current-buffer))))
         (buffer (get-buffer-create "*strata timeline*")) (directory (buffer-local-value 'default-directory target)))
    (strata--store)
    (unless (or everywhere (with-current-buffer target (strata-document)))
      (message "This buffer is not recorded; showing all documents")
      (setq everywhere t))
    (with-current-buffer buffer
      (unless (derived-mode-p 'strata-timeline-mode) (strata-timeline-mode))
      (strata--clear)
      (setq strata--target target strata--everywhere everywhere strata--opened (list (float-time) 0)
            strata-timeline--hidden nil strata-timeline--words nil default-directory directory)
      (let ((inhibit-read-only t)) (erase-buffer)))
    (select-window
     (display-buffer buffer (if (> (frame-width) 150)
                                '((display-buffer-reuse-window display-buffer-in-direction)
                                  (direction . right) (window-width . 0.55) (dedicated . t))
                              '((display-buffer-reuse-window display-buffer-below-selected)
                                (window-height . 0.6) (dedicated . t)))))
    (strata-timeline--refresh)
    (unless (timerp strata-timeline--timer)
      (setq strata-timeline--timer
            (run-with-timer strata-timeline-interval strata-timeline-interval #'strata-timeline--look buffer)))
    (strata--moved)))

(defun strata-list-timeline ()
  "Show the same as a timeline."
  (interactive nil strata-list-mode)
  (let ((target strata--target) (everywhere strata--everywhere))
    (strata-quit)
    (with-current-buffer target (strata-timeline everywhere))))

(define-key strata-list-mode-map "T" #'strata-list-timeline)
(define-key strata-timeline-mode-map "T" #'strata-timeline-to-list)

(provide 'strata-timeline)
(require 'strata-mouse)
;;; strata-timeline.el ends here
