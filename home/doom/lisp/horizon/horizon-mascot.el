;;; horizon-mascot.el --- A small figure that keeps the learner company -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; For who likes one: a figure on the home view that moves a little and
;; says, from what the learner did, what there is to do.  Off unless
;; switched on in the settings; moving, or still.
;;
;; The one that comes along is a sun over the horizon.  It has three
;; moods: glad (something was done today), waiting (something is due, or
;; nothing was done yet today) and asleep (nothing for two days and more).
;; What it says is worked out here, never asked of a model.
;;
;; The learner can have one of their own drawn by saying what it should be
;; (`horizon-mascot-make'): the model draws frames for each mood as SVG,
;; they are checked like any `drawing', and kept with the learner's state.
;; `horizon-mascot-reset' brings the sun back.  `horizon-mascot-customize'
;; changes the one there is, again by saying how.
;;
;; Every mascot that was drawn is kept in a file of its own
;; (`horizon-mascot-directory'), and strata is given it where it records:
;; one that was replaced can be worn again (`horizon-mascot-back').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui)
(require 'horizon-ui-figure)
(require 'horizon-learner)
(require 'horizon-author)
(require 'horizon-prompt)

(defconst horizon-mascot-moods '(glad waiting asleep) "The moods a mascot has.")

(defconst horizon-mascot-smooth-levels
  '((static . 0) (min . 0) (compromise . 6) (default . 6) (average . 8) (max . 16))
  "How many frames are reckoned between two drawn ones, by name.
A drawn frame stays 0.7 seconds, so N between make (N + 1) / 0.7 pictures
a second.  `static' and `min': none, the mascot jumps from frame to frame
as it was drawn.  `compromise', and `default', which is another name for
it: 10 pictures a second, where a movement begins to read as one.
`average': the middle of none and `max', 13 pictures a second, the last
before a picture more costs twice what the ones before did.  `max': 24
pictures a second, as often as the timer of the drawings wakes at all.
The numbers were measured, see the manual.")

(defconst horizon-mascot-smooth-most (cdr (assq 'max horizon-mascot-smooth-levels))
  "The most frames reckoned between two drawn frames of a mascot.")

(defcustom horizon-mascot-smooth 'default
  "How many frames Horizon reckons between two drawn frames of the mascot.
A number, 0 and up, or a name of `horizon-mascot-smooth-levels': `static'
or `min' (0: it jumps from frame to frame, as it was drawn), `compromise',
`default', `average' or `max'.  Between two frames a part that is turned,
moved or scaled goes there evenly, one that comes or goes fades halfway.
The model draws no frame more for it.  The learner's own choice, made on
the mascot or in the settings, comes before this one."
  :type '(choice (const static) (const min) (const compromise) (const default)
                 (const average) (const max) (integer :tag "Frames between two"))
  :group 'horizon)

(defun horizon-mascot--smooth-number (value)
  "VALUE, a number or the name of a level as symbol or text, as a number or nil."
  (cond ((numberp value) (max 0 (min horizon-mascot-smooth-most (round value))))
        ((and value (symbolp value)) (cdr (assq value horizon-mascot-smooth-levels)))
        ((stringp value) (cdr (assq (intern-soft (downcase (string-trim value))) horizon-mascot-smooth-levels)))))

(defun horizon-mascot-between ()
  "How many frames are reckoned between two drawn frames of the mascot now."
  (or (horizon-mascot--smooth-number (horizon-pref :mascot-smooth))
      (horizon-mascot--smooth-number horizon-mascot-smooth)
      (cdr (assq 'default horizon-mascot-smooth-levels))))

;;;; The sun that comes along

(defun horizon-mascot--sun (mood &optional doing steps)
  "The frames of the sun over the horizon in MOOD, as SVG.
DOING is nil, `hover' (the mouse is on it: it looks up) or `poke' (it was
clicked: it jumps, or wakes).  With STEPS above 1 its rays turn, and its z
rises, in so many steps from one frame to the next."
  (let* ((steps (max 1 (or steps 1)))
         ;; Every share of the way from one frame to the next, and to which.
         (shares (lambda (frames)
                   (cl-loop for n below frames
                            append (cl-loop for step below steps
                                            collect (list n (mod (1+ n) frames)
                                                          (let ((share (/ (float step) steps)))
                                                            (* share share (- 3 (* 2 share)))))))))
         (at (lambda (numbers from to share)
               (+ (nth from numbers) (* share (- (nth to numbers) (nth from numbers))))))
         (gold (horizon-ui-colour 'warning :foreground "#e5a50a"))
         (line (horizon-ui-colour 'shadow :foreground "#888888"))
         (ink (horizon-ui--back))
         (y (pcase mood ('glad 50) ('asleep 84) (_ 62)))
         (base y)
         (sun (lambda (eyes mouth turn &optional lift)
                (setq y (- base (or lift 0)))
                (concat
                 ;; What is below the horizon is not seen.
                 "<clipPath id='above'><rect x='0' y='0' width='140' height='92'/></clipPath><g clip-path='url(#above)'>"
                 ;; Rays, turned a little from frame to frame.
                 (unless (eq mood 'asleep)
                   (mapconcat
                    (lambda (n)
                      (let* ((angle (+ turn (* n (/ float-pi 4))))
                             (x1 (+ 70 (* 34 (cos angle)))) (y1 (+ y (* 34 (sin angle))))
                             (x2 (+ 70 (* 42 (cos angle)))) (y2 (+ y (* 42 (sin angle)))))
                        (format "<line x1='%.1f' y1='%.1f' x2='%.1f' y2='%.1f' stroke='%s' stroke-width='3' stroke-linecap='round'/>"
                                x1 y1 x2 y2 gold)))
                    (number-sequence 0 7) ""))
                 (format "<circle cx='70' cy='%d' r='28' fill='%s'/>" y gold)
                 (pcase eyes
                   ('open (format "<circle cx='60' cy='%d' r='3.2' fill='%s'/><circle cx='80' cy='%d' r='3.2' fill='%s'/>"
                                  (- y 6) ink (- y 6) ink))
                   ;; One eye opens: who is there?
                   ('peek (format "<circle cx='60' cy='%d' r='3.2' fill='%s'/><path d='M76 %d h8' stroke='%s' stroke-width='2.5' stroke-linecap='round'/>"
                                  (- y 6) ink (- y 6) ink))
                   (_ (format "<path d='M56 %d h8 M76 %d h8' stroke='%s' stroke-width='2.5' stroke-linecap='round'/>"
                              (- y 6) (- y 6) ink)))
                 (pcase mouth
                   ('smile (format "<path d='M58 %d q12 12 24 0' stroke='%s' stroke-width='2.5' fill='none' stroke-linecap='round'/>"
                                   (+ y 7) ink))
                   ('small (format "<path d='M62 %d q8 5 16 0' stroke='%s' stroke-width='2.5' fill='none' stroke-linecap='round'/>"
                                   (+ y 9) ink))
                   ('laugh (format "<path d='M58 %d q12 15 24 0 z' fill='%s' stroke='%s' stroke-width='2' stroke-linejoin='round'/>"
                                   (+ y 5) ink ink))
                   (_ ""))
                 "</g>"
                 (format "<line x1='6' y1='92' x2='134' y2='92' stroke='%s' stroke-width='2' stroke-linecap='round'/>" line)))))
    (pcase (cons mood doing)
      ;; Asleep it lies low: under the mouse one eye opens, a click wakes it.
      ('(asleep . hover) (list (funcall sun 'shut 'none 0 4) (funcall sun 'peek 'none 0 8)
                               (funcall sun 'peek 'none 0 10) (funcall sun 'peek 'none 0 10)
                               (funcall sun 'shut 'none 0 8)))
      ('(asleep . poke) (cl-loop for lift in '(6 16 26 32 34 34 34 34)
                                 collect (concat (funcall sun 'open 'small 0 lift)
                                                 (format "<text x='108' y='40' fill='%s' font-size='18' font-weight='bold'>!</text>" gold))))
      ;; Awake it looks up and its rays turn; a click makes it jump.
      ;; Six frames lead the rays once round to where they began; with
      ;; STEPS it is so many times six, each turned so much less.
      (`(,_ . hover) (cl-loop for n below (* 6 steps)
                              collect (funcall sun 'open 'smile (* n (/ 0.13 steps)) 4)))
      (`(,_ . poke) (cl-loop for lift in '(4 11 16 18 16 11 4 0) for turn from 0.0 by 0.2
                             collect (funcall sun (if (>= lift 11) 'shut 'open) 'laugh turn lift)))
      ('(asleep) (cl-loop for (from to share) in (funcall shares 2)
                          collect (concat (funcall sun 'shut 'none 0)
                                          (format "<text x='%.1f' y='%.1f' fill='%s' font-size='%.1f'>z</text>"
                                                  (funcall at '(104 110) from to share)
                                                  (funcall at '(70 60) from to share) line
                                                  (funcall at '(13 16) from to share)))))
      ;; The fourth frame is a blink: the eyes are shut for as long as it lasts.
      ('(glad) (cl-loop for (from to share) in (funcall shares 4)
                        collect (funcall sun (if (= from 3) 'shut 'open) 'smile
                                         (funcall at '(0.0 0.2 0.4 0.2) from to share))))
      (_ (cl-loop for (from to share) in (funcall shares 4)
                  collect (funcall sun (if (= from 3) 'shut 'open) 'small
                                   (funcall at '(0.0 0.2 0.0 0.2) from to share)))))))

;;;; What it is like now, and what it says

(defun horizon-mascot-mood (&optional today)
  "The mood now: `glad', `waiting' or `asleep'.  TODAY is the day, for tests."
  (let* ((today (or today (horizon-day)))
         (days (horizon-active-days))
         (yesterday (horizon--day-before today)))
    (cond ((member today days) 'glad)
          ((or (null days) (member yesterday days)) 'waiting)
          (t 'asleep))))

(defun horizon-mascot-words (mood due)
  "What the mascot says in MOOD with DUE things to review."
  (pcase mood
    ('glad (if (> due 0)
               (format "Good to see you today. %s still due, if you have a few minutes."
                       (if (= due 1) "One thing is" (format "%d things are" due)))
             "Good to see you today. Nothing is due: go on with a lesson, or let it rest."))
    ('asleep (if (> due 0)
                 (format "It has been a while. %s waiting; a short review brings it back."
                         (if (= due 1) "One thing is" (format "%d things are" due)))
               "It has been a while. Start anywhere: one lesson is enough."))
    (_ (cond ((> due 0)
              (format "%s due. A few minutes will do."
                      (if (= due 1) "One thing is" (format "%d things are" due))))
             (t "Nothing is due. A lesson, or a question you have been carrying around?")))))

(defun horizon-mascot--next ()
  "The course and the lesson that would come next, as a cons, or nil."
  (cl-loop for course in (horizon-courses)
           for lesson = (horizon-course-next-lesson course)
           when lesson return (cons course lesson)))

(defun horizon-mascot-remarks (mood due)
  "What the mascot can say in MOOD with DUE things to review, a list.
The first is what it says by itself; a click goes on to the next."
  (let* ((days (horizon-active-days))
         (row (horizon-streak days))
         (next (horizon-mascot--next)))
    (delq nil
          (list (horizon-mascot-words mood due)
                (when next
                  ;; Short, so that it stands beside the picture in one line.
                  (format "Next would be \"%s\"."
                          (truncate-string-to-width (plist-get (cdr next) :title) 44 nil nil "…")))
                (cond ((and (>= row 2) (horizon-streaks-p))
                       (format "%d days in a row now. One lesson today keeps it going." row))
                      (days (format "You have been here on %d day%s. Any day is a good one to go on."
                                    (length days) (if (= 1 (length days)) "" "s")))
                      (t "Nothing learned here yet. A course in your own words is one key away: o."))
                "Anything on any view can be asked about: a right click on it, or m."
                "A right click on me shows what I can do."))))

(defvar horizon-mascot--poked 0.0 "When the mascot was clicked last, as a float time.")
(defvar horizon-mascot--said 0 "Which of its remarks the mascot says, counted on by clicks.")

(defconst horizon-mascot-poke-seconds 0.9
  "How long the mascot is busy with a click before it is as it was.")

(defun horizon-mascot-poke ()
  "The mascot was clicked: it jumps, and says the next thing it has to say."
  (setq horizon-mascot--poked (float-time)
        horizon-mascot--said (1+ horizon-mascot--said)))

(defun horizon-mascot--lifted (frame lifts)
  "FRAME once for each of LIFTS, raised by so many units: a jump."
  (mapcar (lambda (lift) (format "<g transform='translate(0 %s)'>%s</g>" (- lift) frame)) lifts))

(defun horizon-mascot-node (&optional due)
  "The mascot as a node for a view, or nil when the learner wants none.
DUE is how many things are due for review.  It answers the mouse: it looks
up under it, a click makes it jump and say the next of its remarks, and
its menu has what it can do."
  (when-let* ((how (horizon-pref :mascot)))
    (let* ((mood (horizon-mascot-mood))
           (due (or due 0))
           (own (horizon-pref :mascot-own))
           (mine (plist-get (plist-get own :moods) mood))
           (still (eq how 'still))
           (between (if still 0 (horizon-mascot-between)))
           (steps (1+ between))
           (frames (if mine (horizon-mascot--smooth-frames own mood steps)
                     (horizon-mascot--sun mood nil steps)))
           ;; One round takes as long as it did frame by frame.
           (every (/ (* 0.7 (length (or mine (horizon-mascot--sun mood)))) (max 1 (length frames))))
           ;; Under the mouse the sun turns a fifth of a second a frame; with
           ;; frames between, as often as it shows a picture anyway.
           (turns (if (or mine (eq mood 'asleep)) 1 (max 1 (round (/ 0.2 every)))))
           (poked (< (- (float-time) horizon-mascot--poked) horizon-mascot-poke-seconds))
           (name (or (plist-get own :name) "The sun over the horizon"))
           (remarks (horizon-mascot-remarks mood due))
           (next (horizon-mascot--next)))
      `(:type columns :id "mascot" :props (:weights (1 4) :gap 2)
        :children
        ((:type drawing :id "mascot-picture"
          :props (:frames ,(cond (still (list (car frames)))
                                 ;; One of the learner's own jumps as it is.
                                 ((and poked mine) (horizon-mascot--lifted (car mine) '(4 10 14 15 14 10 4 0)))
                                 (poked (horizon-mascot--sun mood 'poke))
                                 (t frames))
                  ;; While it jumps it does not look up as well.
                  :hover ,(cond ((or still poked) nil)
                                ;; It goes on as it moves and bobs with it:
                                ;; up and down once from frame to frame.
                                ((and mine (> (length frames) (length mine)))
                                 (cl-loop for frame in frames for n from 0
                                          for lift = (* 4 (abs (sin (/ (* float-pi n) steps))))
                                          collect (format "<g transform='translate(0 %.1f)'>%s</g>" (- lift) frame)))
                                (mine (append (horizon-mascot--lifted (car mine) '(2 4))
                                              (horizon-mascot--lifted (or (cadr mine) (car mine)) '(4 2))))
                                (t (horizon-mascot--sun mood 'hover turns)))
                  :hover-every ,(cond ((and mine (> (length frames) (length mine))) every)
                                      (t (/ 0.2 turns)))
                  :text ,name
                  :width ,(or (plist-get own :width) 140) :height ,(or (plist-get own :height) 110)
                  :every ,(if poked 0.1 every)
                  :action (emit mascot-poke)
                  :info ,(pcase mood
                           ('glad "glad that you were here today")
                           ('asleep "it fell asleep while you were away")
                           (_ "it waits for you"))
                  :does "hear something else"
                  :menu (,@(when (> due 0)
                             `((,(format "Review what is due (%d)" due) . (emit review))))
                         ,@(when next
                             `((,(format "Go on: %s" (plist-get (cdr next) :title))
                                . (emit lesson ,(plist-get (car next) :id) ,(plist-get (cdr next) :id)))))
                         "--"
                         ,(if still '("Move again" . (emit mascot-how t))
                            '("Stand still" . (emit mascot-how still)))
                         ,@(unless still
                             `(,@(when (< between horizon-mascot-smooth-most)
                                   `((,(format "Move more smoothly (%d frames between two now)" between)
                                      . (emit mascot-smoother 2))))
                               ,@(when (> between 0)
                                   `((,(format "Move less smoothly (%d frames between two now)" between)
                                      . (emit mascot-smoother -2))))))
                         ("Have one of my own drawn…" . (emit mascot-make))
                         ,@(when own '(("Customize it, in my words…" . (emit mascot-customize))))
                         ,@(when (cdr (horizon-mascot-kept))
                             '(("Customize another one…" . (emit mascot-customize-other))))
                         ("Wear another one…" . (emit mascot-earlier))
                         ,@(when own '(("The sun again" . (emit mascot-reset))))
                         ("Go away (the settings bring it back)" . (emit mascot-how nil))
                         "--")))
         (:type text :id "mascot-words"
          :props (:tone dim :text ,(nth (mod horizon-mascot--said (length remarks)) remarks))))))))

;;;; One of the learner's own

(defconst horizon-mascot--system
  (concat "A learner describes a small figure that keeps them company in a learning environment inside Emacs. Draw it. It has three moods: glad (the learner did something today), waiting (something is due) and asleep (nothing for days). For each mood give two to four frames that differ a little (a blink, a wave, a bounce, a z rising), so that shown one after the other it lives. What lies between two frames is not yours to draw: the environment moves every part evenly from where it is in one frame to where it is in the next (turned, shifted, scaled), and lets a part that comes or goes fade; after the last frame it moves to the first again. So a frame is a pose, and two poses that differ clearly move more than four that differ hardly. "
          "Draw the figure ONCE, as named parts, and let each frame only say which parts it shows and how they are moved; so the figure is the same in every frame and mood, one character, and nothing is written twice. "
          "A part is the INSIDE of an SVG picture 140 units wide and 110 high: shapes, paths and text only; no <svg> element, no script, no image, no link, nothing from outside; under 6000 characters. Flat colours that read on a dark and on a light background; no background rectangle. Cut the parts where the figure moves or changes: what never changes as one part (or a few, if something has to lie between them), and one part for each thing that moves or comes and goes (eyes open, eyes shut, a wing, a z). "
          "A frame is a list of parts, drawn in that order, the later over the earlier. An entry is the name of a part, or the name and after a space an SVG transform for it, like \"wing rotate(-14 96 58)\" or \"body translate(0 -3)\". "
          "JSON: {\"name\": \"what it is called\", \"parts\": {\"body\": \"…\", \"eyes\": \"…\", …}, \"moods\": {\"glad\": [[\"body\", \"eyes\", \"wing\"], [\"body\", \"eyes\", \"wing rotate(-14 96 58)\"], …], \"waiting\": [ … ], \"asleep\": [ … ]}}. Only when the learner says how smoothly it should move (smoother, in more steps, rougher, jumping, as drawn), add \"smooth\": how many frames the environment reckons between two of yours, 0 (it jumps, as drawn) to "
          (number-to-string horizon-mascot-smooth-most)
          ", or one of \"static\", \"min\", \"compromise\", \"default\", \"average\", \"max\"; and when that is all they ask for, answer with {\"smooth\": N} alone. "
          horizon-author--json-only)
  "What the model is told when it draws a mascot.")

(defun horizon-mascot--frame (entries parts)
  "The frame that ENTRIES make of PARTS, as (FRAME) or (nil . WHAT-IS-WRONG).
PARTS is an alist of name and drawing.  An entry is the name of a part, or
the name, a space and an SVG transform."
  (catch 'wrong
    (cons (mapconcat
           (lambda (entry)
             (unless (stringp entry) (throw 'wrong (cons nil "has an entry that is no text")))
             (let* ((space (string-search " " entry))
                    (name (if space (substring entry 0 space) entry))
                    (move (and space (string-trim (substring entry space))))
                    (part (cdr (assoc name parts))))
               (cond ((not (stringp part))
                      (throw 'wrong (cons nil (format "names the part \"%s\", which there is not" name))))
                     ((or (null move) (string-empty-p move)) part)
                     ;; Only what a transform is made of: it is put into an attribute.
                     ((not (string-match-p "\\`[A-Za-z0-9(),. -]+\\'" move))
                      (throw 'wrong (cons nil (format "moves \"%s\" by what is no transform" name))))
                     (t (format "<g transform=\"%s\">%s</g>" move part)))))
           entries "")
          nil)))

;;;; Smooth movement: what lies between two frames is reckoned, not drawn

(defun horizon-mascot--eased (share)
  "SHARE of a way, 0 to 1, gone slowly at both ends."
  (* share share (- 3 (* 2 share))))

(defun horizon-mascot--moves (move)
  "The SVG transform MOVE as a list of (NAME NUMBER…), nil for none.
A turn has its centre, a shift and a scale both their numbers, said or not."
  (let ((at 0) found)
    (while (and move (string-match "\\([A-Za-z]+\\) *(\\([^)]*\\))" move at))
      (let* ((name (match-string 1 move))
             (inside (match-string 2 move))
             (end (match-end 0))
             (numbers (mapcar #'string-to-number (split-string inside "[ ,]+" t))))
        (setq at end)
        (push (cons name (pcase (cons name (length numbers))
                           ('("rotate" . 1) (append numbers (list 0 0)))
                           ('("translate" . 1) (append numbers (list 0)))
                           ('("scale" . 1) (append numbers numbers))
                           (_ numbers)))
              found)))
    (nreverse found)))

(defun horizon-mascot--rest (move)
  "MOVE, a (NAME NUMBER…), as the same that moves nothing."
  (cons (car move)
        (pcase (car move)
          ("rotate" (cons 0 (cddr move)))
          ("scale" (list 1 1))
          ("matrix" (list 1 0 0 1 0 0))
          (_ (make-list (length (cdr move)) 0)))))

(defun horizon-mascot--paired (from to)
  "The moves FROM and TO as pairs that go one into the other, or `unlike'.
Where one has a move the other has not, the other gets it at rest: a part
that is only turned in one frame and shifted and turned in the next is
shifted from nothing.  Moves that do not fit that way, as a turn here and
a shift there, come to rest while the others set in.  `unlike' only where
a move has other numbers than its like."
  (let ((names (lambda (moves) (mapcar #'car moves)))
        (fill (lambda (few many)
                ;; FEW within MANY, in order, or nil.
                (let ((pairs (cl-loop for one in many
                                      collect (if (equal (car one) (caar few)) (cons (pop few) one)
                                                (cons (horizon-mascot--rest one) one)))))
                  (and (null few) pairs)))))
    (let ((pairs (cond ((equal (funcall names from) (funcall names to)) (cl-mapcar #'cons from to))
                       ((and (<= (length from) (length to)) (funcall fill from to)))
                       ((and (> (length from) (length to))
                             (mapcar (lambda (pair) (cons (cdr pair) (car pair))) (funcall fill to from))))
                       (t (append (mapcar (lambda (one) (cons one (horizon-mascot--rest one))) from)
                                  (mapcar (lambda (one) (cons (horizon-mascot--rest one) one)) to))))))
      (if (cl-every (lambda (pair) (= (length (car pair)) (length (cdr pair)))) pairs) pairs 'unlike))))

(defun horizon-mascot--way (from to)
  "What happens to every part on the way from the entries FROM to the entries TO.
A list of (NAME KIND FROM-MOVE TO-MOVE PAIRS), in the order they are drawn:
KIND is `both' (PAIRS as of `horizon-mascot--paired'), `goes' or `comes'."
  (let* ((keyed (lambda (entries)
                  ;; The same part twice in a frame: told apart by its turn.
                  (let (counts)
                    (mapcar (lambda (entry)
                              (let* ((space (string-search " " entry))
                                     (name (if space (substring entry 0 space) entry))
                                     (count (cl-incf (alist-get name counts 0 nil #'equal))))
                                (list (cons name count) name (and space (string-trim (substring entry space))))))
                            entries))))
         (way (mapcar (lambda (one) (list (car one) (nth 1 one) 'goes (nth 2 one) nil nil)) (funcall keyed from)))
         last)
    (dolist (one (funcall keyed to))
      (if-let* ((there (assoc (car one) way)))
          (let ((paired (horizon-mascot--paired (horizon-mascot--moves (nth 3 there))
                                                (horizon-mascot--moves (nth 2 one)))))
            (setcdr there (list (nth 1 there) 'both (nth 3 there) (nth 2 one) paired))
            (setq last there))
        ;; What comes lies over what was before it in its own frame.
        (let ((new (list (car one) (nth 1 one) 'comes nil (nth 2 one) nil)))
          (if last (setcdr (memq last way) (cons new (cdr (memq last way))))
            (push new way))
          (setq last new))))
    (mapcar #'cdr way)))

(defun horizon-mascot--between (way share parts)
  "The frame SHARE (0 to 1) along WAY, of `horizon-mascot--way', made of PARTS."
  (mapconcat
   (pcase-lambda (`(,name ,kind ,from ,to ,pairs))
     (let* ((part (or (cdr (assoc name parts)) ""))
            ;; What comes or goes does so in the middle third of the way: eyes
            ;; that shut for a blink are not half there for the whole of it.
            (faded (max 0.0 (min 1.0 (/ (- share 0.35) 0.3))))
            (moved (lambda (move) (if (and move (not (string-empty-p move)))
                                      (format "<g transform=\"%s\">%s</g>" move part)
                                    part))))
       (pcase kind
         ('goes (cond ((>= faded 0.99) "")
                      ((<= faded 0.01) (funcall moved from))
                      (t (format "<g opacity=\"%.2f\">%s</g>" (- 1 faded) (funcall moved from)))))
         ('comes (cond ((<= faded 0.01) "")
                       ((>= faded 0.99) (funcall moved to))
                       (t (format "<g opacity=\"%.2f\">%s</g>" faded (funcall moved to)))))
         ;; Moves that do not go one into the other change in the middle.
         ((guard (eq pairs 'unlike)) (funcall moved (if (< share 0.5) from to)))
         (_ (funcall moved
                     (mapconcat
                      (lambda (pair)
                        (format "%s(%s)" (caar pair)
                                (mapconcat (lambda (number) (format "%.2f" number))
                                           (cl-mapcar (lambda (a b) (+ a (* share (- b a)))) (cdar pair) (cddr pair))
                                           " ")))
                      pairs " "))))))
   way ""))

(defvar horizon-mascot--smoothed nil
  "The frames reckoned last: a list of (PARTS POSES STEPS FRAMES), a few.")

(defun horizon-mascot--smooth-frames (mascot mood steps)
  "The frames of MASCOT in MOOD with STEPS from each drawn one to the next.
The drawn frames as they are when STEPS is 1, when there is one frame only
or when the mascot was not drawn in parts.  It goes round: after the last
frame it moves to the first again."
  (let* ((drawn (plist-get (plist-get mascot :moods) mood))
         (parts (plist-get mascot :parts))
         (poses (plist-get (plist-get mascot :made-of) mood)))
    (if (or (< steps 2) (null (cdr poses)) (null parts) (cl-some #'stringp poses))
        drawn
      (or (nth 3 (cl-find-if (lambda (kept) (and (eq (nth 0 kept) parts) (eq (nth 1 kept) poses) (eql (nth 2 kept) steps)))
                             horizon-mascot--smoothed))
          (let ((frames
                 (cl-loop for (from . more) on poses
                          for way = (horizon-mascot--way from (if more (car more) (car poses)))
                          append (cl-loop for step below steps
                                          collect (horizon-mascot--between
                                                   way (horizon-mascot--eased (/ (float step) steps)) parts)))))
            ;; A frame too long to be shown would be left out and the
            ;; movement stumble: then rather as it was drawn.
            (if (cl-some #'horizon-ui--drawing-problem frames) drawn
              (push (list parts poses steps frames) horizon-mascot--smoothed)
              (when (nthcdr 8 horizon-mascot--smoothed) (setcdr (nthcdr 7 horizon-mascot--smoothed) nil))
              frames))))))

(defun horizon-mascot-smoother (by)
  "Have BY frames more reckoned between two of the mascot's; fewer below 0.
The number it is then."
  (let ((between (max 0 (min horizon-mascot-smooth-most (+ (horizon-mascot-between) by)))))
    (horizon-set-pref :mascot-smooth between)
    (horizon-save)
    (message (if (= between 0) "Horizon: the mascot jumps from frame to frame, as it was drawn"
               "Horizon: %d frames are reckoned between two of the mascot's")
             between)
    between))

(defun horizon-mascot--from-json (json)
  "The mascot in JSON as a plist, or nil and what is wrong with it.
A frame is a list of parts (see `horizon-mascot--frame') or, as mascots
were drawn before, a whole drawing.  The plist has the frames whole in
:moods, as they are shown, and, where it was drawn in parts, :parts and
:made-of, the frames as lists, for the one who customizes it."
  (let* ((moods (horizon-author--get json 'moods))
         (name (horizon-author--get json 'name))
         (parts (cl-loop for (key . value) in (let ((given (horizon-author--get json 'parts))) (and (listp given) given))
                         collect (cons (format "%s" key) value)))
         problems made made-of)
    (cl-loop for (part . drawing) in parts
             for problem = (horizon-ui--drawing-problem drawing)
             when problem do (push (format "the part %s %s" part problem) problems))
    (dolist (mood horizon-mascot-moods)
      (let* ((given (append (cdr (assq mood moods)) nil))
             (given (cl-remove-if-not (lambda (frame) (or (stringp frame) (consp frame) (vectorp frame))) given))
             frames)
        (if (null given) (push (format "%s has no frames" mood) problems)
          (cl-loop for one in given for n from 1
                   for built = (if (stringp one) (list one) (horizon-mascot--frame (append one nil) parts))
                   for problem = (or (cdr built) (horizon-ui--drawing-problem (car built)))
                   do (if problem (push (format "%s, frame %d %s" mood n problem) problems)
                        (push (car built) frames)))
          (setq made (plist-put made mood (nreverse frames)))
          (setq made-of (plist-put made-of mood (mapcar (lambda (one) (if (stringp one) one (append one nil))) given))))))
    (if problems (cons nil (string-join (nreverse problems) "; "))
      (cons (append (list :name (if (stringp name) name "Your mascot") :moods made)
                    (and parts (list :parts parts :made-of made-of)))
            nil))))

;;;; Every mascot is kept

(declare-function strata-record-file "strata-record")
(declare-function horizon--refresh-home "horizon")

(defun horizon-mascot-directory ()
  "Where every mascot that was drawn is kept."
  (expand-file-name "mascots/" horizon-state-directory))

(defun horizon-mascot--keep (mascot)
  "Write MASCOT to a file of its own; MASCOT with :kept, when that was."
  (let* ((time (float-time))
         (mascot (plist-put (copy-sequence mascot) :kept time))
         (directory (horizon-mascot-directory))
         (file (expand-file-name (format "%s--%s.el" (format-time-string "%Y%m%dT%H%M%S" time)
                                         (horizon-slug (or (plist-get mascot :name) "mascot")))
                                 directory))
         (print-length nil) (print-level nil) (coding-system-for-write 'utf-8-unix))
    (make-directory directory t)
    (with-temp-file file (insert ";;; A mascot of Horizon, as data.  -*- lisp-data -*-\n" (prin1-to-string mascot) "\n"))
    (when (fboundp 'strata-record-file)
      (ignore-errors (strata-record-file file '(:author agent :name "horizon"))))
    mascot))

(defun horizon-mascot-kept ()
  "Every mascot that was drawn, newest first."
  (let ((directory (horizon-mascot-directory)))
    (when (file-directory-p directory)
      (sort (delq nil
                  (mapcar (lambda (file)
                            (let ((mascot (with-temp-buffer
                                            (insert-file-contents file)
                                            (ignore-errors (read (current-buffer))))))
                              (and (consp mascot) (plist-get mascot :moods) mascot)))
                          (directory-files directory t "\\.el\\'")))
            (lambda (a b) (> (or (plist-get a :kept) 0) (or (plist-get b :kept) 0)))))))

;;;; Those that come with Horizon

(defconst horizon-mascot--library-directory
  (expand-file-name "mascots/" (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "Where the mascots that come with Horizon are, each a file of data.")

(defvar horizon-mascot--library nil
  "The mascots of `horizon-mascot-library', once they were read.")

(defun horizon-mascot-library ()
  "The mascots that come with Horizon, by name: worn without the model.
Each is as one drawn for the learner, with :library, the name of its file."
  (or horizon-mascot--library
      (setq horizon-mascot--library
            (when (file-directory-p horizon-mascot--library-directory)
              (delq nil
                    (mapcar
                     (lambda (file)
                       (let* ((given (with-temp-buffer
                                       (insert-file-contents file)
                                       (ignore-errors (read (current-buffer)))))
                              (parts (plist-get given :parts))
                              (moods (cl-loop for (mood frames) on (plist-get given :made-of) by #'cddr
                                              append (list mood (delq nil (mapcar (lambda (frame)
                                                                                    (car (horizon-mascot--frame frame parts)))
                                                                                  frames))))))
                         ;; One whose frames name what is not there is left out, not shown broken.
                         (and (consp given)
                              (cl-every (lambda (mood) (plist-get moods mood)) horizon-mascot-moods)
                              (append (list :name (plist-get given :name) :moods moods
                                            :library (file-name-base file))
                                      (cl-loop for (key value) on given by #'cddr
                                               unless (eq key :name) append (list key value))))))
                     (directory-files horizon-mascot--library-directory t "\\.eld\\'")))))))

(defun horizon-mascot-wear-library (name)
  "Wear the mascot called NAME of those that come with Horizon.
Asked for by its key, you choose among them and see each while you choose,
moving, in its three moods: as with `horizon-mascot-back', which has every
mascot there ever was."
  (interactive
   (list (plist-get (horizon-mascot-read
                     "Wear: " nil
                     (or (horizon-mascot-library) (user-error "No mascots come with this Horizon")))
                    :name)))
  (let ((one (or (cl-find name (horizon-mascot-library) :key (lambda (one) (plist-get one :name)) :test #'equal)
                 (user-error "No mascot called %s comes with Horizon" name))))
    (horizon-mascot--wear one)
    (message "Horizon: %s is on the home view from now on" name)
    one))

;;;; Choosing among all there ever were

(declare-function strata-files-under "strata-record")
(declare-function strata-file-texts "strata-record")
(declare-function strata-file-text "strata-record")
(declare-function consult--read "ext:consult" (table &rest options))
(declare-function horizon-ui-view-mode "horizon-ui-view")
(declare-function horizon-ui-set-tree "horizon-ui-view")
(defvar horizon-ui-host)
(defvar strata-record-mode)

(defun horizon-mascot--from-text (text)
  "The mascot TEXT holds, written as a mascot's file is, or nil."
  (let ((mascot (ignore-errors (car (read-from-string text)))))
    (and (consp mascot) (plist-get mascot :moods) mascot)))

(defun horizon-mascot-recorded ()
  "The mascots only strata's record still has, newest first.
Those are states of a mascot's file from before it was changed by hand,
and mascots whose file is gone.  Each has :recorded, when the record took
it, and :gone when its file is.  Nil where strata does not record."
  (when (and (fboundp 'strata-files-under) (bound-and-true-p strata-record-mode))
    (let ((have (mapcar (lambda (mascot) (plist-get mascot :moods)) (horizon-mascot-kept)))
          found)
      (dolist (file (ignore-errors (strata-files-under (file-truename (horizon-mascot-directory)))))
        (dolist (entry (ignore-errors (strata-file-texts file)))
          (when-let* ((text (ignore-errors (strata-file-text (cdr entry))))
                      (mascot (horizon-mascot--from-text text))
                      ((not (member (plist-get mascot :moods) have))))
            (push (plist-get mascot :moods) have)
            (push (append (list :recorded (car entry) :gone (not (file-exists-p file))) mascot) found))))
      (sort found (lambda (a b) (> (plist-get a :recorded) (plist-get b :recorded)))))))

(defun horizon-mascot-all ()
  "Every mascot there is to choose from: the one worn first, then the kept
ones, newest first, then those only strata's record has, then those that
come with Horizon."
  (let* ((worn (plist-get (horizon-pref :mascot-own) :moods))
         (all (append (horizon-mascot-kept) (horizon-mascot-recorded) (horizon-mascot-library)))
         (is-worn (lambda (mascot) (and worn (equal worn (plist-get mascot :moods))))))
    (append (seq-filter is-worn all) (seq-remove is-worn all))))

(defun horizon-mascot--line (mascot)
  "MASCOT in one line, to choose it by."
  (let ((worn (horizon-pref :mascot-own)))
    (concat (or (plist-get mascot :name) "A mascot")
            (if-let* ((time (or (plist-get mascot :recorded) (plist-get mascot :kept))))
                (format-time-string "  %F %T" time)
              "")
            (cond ((plist-get mascot :gone) "  removed, from strata's record")
                  ((and (plist-get mascot :library) (not (plist-get mascot :kept)))
                   (if (and worn (equal (plist-get worn :moods) (plist-get mascot :moods)))
                       "  comes with Horizon, worn now"
                     "  comes with Horizon"))
                  ((plist-get mascot :recorded) "  an earlier state, from strata's record")
                  ((and worn (equal (plist-get worn :moods) (plist-get mascot :moods))) "  worn now")
                  (t ""))
            (if-let* ((from (plist-get mascot :from))) (format "  changed from %s" from) "")
            (if-let* ((wish (plist-get mascot :wish))) (concat "  \"" wish "\"") ""))))

(defun horizon-mascot--preview-tree (mascot)
  "What is shown of MASCOT while it is chosen; nil is the sun over the horizon."
  (let ((name (if mascot (or (plist-get mascot :name) "A mascot") "The sun over the horizon"))
        (known (if (null mascot) (list "The one that comes along.")
                 (delq nil
                       (list (when (and (plist-get mascot :library) (not (plist-get mascot :kept)))
                               "Comes with Horizon.")
                             (when-let* ((wish (plist-get mascot :wish))) (format "Asked for: %s." wish))
                             (when-let* ((from (plist-get mascot :from))) (format "Changed from %s." from))
                             (when-let* ((time (plist-get mascot :kept)))
                               (format-time-string "Drawn %F %R." time))
                             (cond ((plist-get mascot :gone)
                                    "Its file is gone; strata's record still has it.")
                                   ((plist-get mascot :recorded)
                                    (format-time-string
                                     "As its file was %F %R, before it was changed; from strata's record."
                                     (plist-get mascot :recorded)))))))))
    `(:type stack
      :children
      ((:type text :props (:text ,(concat "*" name "*  " (string-join known " "))))
       ;; The three moods in one picture, side by side: glad, waiting, asleep.
       ,(let* ((moods (mapcar (lambda (mood)
                                (or (plist-get (plist-get mascot :moods) mood) (horizon-mascot--sun mood)))
                              horizon-mascot-moods))
               (count (apply #'max (mapcar #'length moods))))
          `(:type drawing
            :props (:frames ,(cl-loop for n below count
                                      collect (let ((at -150))
                                                (mapconcat
                                                 (lambda (frames)
                                                   (format "<g transform='translate(%d 0)'>%s</g>"
                                                           (cl-incf at 150) (nth (mod n (length frames)) frames)))
                                                 moods "")))
                    :text ,(format "%s: glad, waiting, asleep" name)
                    :width 440 :height 110 :every 0.7)))
       (:type text :props (:tone dim :text "glad, waiting, asleep"))))))

(defconst horizon-mascot--preview-buffer "*horizon-mascot*"
  "The buffer a mascot is shown in while one is chosen.")

(defun horizon-mascot--preview (mascot)
  "Show MASCOT, or the sun for nil, in the window one chooses from.
Not beside it: the list of the mascots takes its room already, and what was
in the window is there again when one has chosen."
  (require 'horizon-ui-view)
  (let ((buffer (get-buffer-create horizon-mascot--preview-buffer))
        (window (or (minibuffer-selected-window) (selected-window))))
    (when (and (window-live-p window) (not (window-minibuffer-p window)))
      (set-window-dedicated-p window nil)
      (set-window-buffer window buffer)
      (with-selected-window window
        (unless (derived-mode-p 'horizon-ui-view-mode) (horizon-ui-view-mode))
        (setq horizon-ui-host nil)
        (horizon-ui-set-tree (horizon-mascot--preview-tree mascot))
        (set-window-start window (point-min))))))

(defun horizon-mascot-read (prompt &optional sun among)
  "Choose a mascot with PROMPT, and return it.
AMONG is the mascots to choose from; without it, all of them:
Every mascot that was drawn can be chosen, the worn one first, also the
states and the removed ones only strata's record has, and those that come
with Horizon.  With SUN the sun
over the horizon can be chosen too, and is returned as the symbol `sun'.
The one the cursor is on is shown beside, in its three moods, where
consult is there."
  (let* ((all (or among (horizon-mascot-all) (unless sun (user-error "No mascot was drawn yet"))))
         (table (append (mapcar (lambda (mascot) (cons (horizon-mascot--line mascot) mascot)) all)
                        (and sun (list (cons "The sun over the horizon  the one that comes along" 'sun)))))
         (lines (mapcar #'car table))
         (before (current-window-configuration))
         (picked
          (unwind-protect
              (if (and (require 'consult nil t) (fboundp 'consult--read))
                  (consult--read lines :prompt prompt :sort nil :require-match t
                                 :category 'horizon-mascot
                                 :state (lambda (action line)
                                          (when-let* (((eq action 'preview))
                                                      (one (cdr (assoc line table))))
                                            (horizon-mascot--preview (if (eq one 'sun) nil one)))))
                (completing-read prompt lines nil t))
            (set-window-configuration before)
            (when (get-buffer horizon-mascot--preview-buffer)
              (kill-buffer horizon-mascot--preview-buffer)))))
    (cdr (assoc picked table))))

(defun horizon-mascot--wear (mascot)
  "Let MASCOT be the one on the home view; one never kept is kept first."
  (when-let* ((worn (horizon-pref :mascot-own))
              ;; One that comes with Horizon is there anyway.
              ((not (or (plist-get worn :kept) (plist-get worn :library)))))
    ;; One from before mascots were kept is not lost by being replaced.
    (horizon-mascot--keep worn))
  (horizon-set-pref :mascot-own mascot)
  (when (and mascot (not (horizon-pref :mascot))) (horizon-set-pref :mascot t))
  (horizon-save)
  mascot)

(defun horizon-mascot--drawn (json why wish &optional from)
  "Take the mascot the model drew as JSON, or say WHY there is none.
WISH is what was asked for; FROM the name of the one it was changed from.
When the model says how smoothly it shall move, that is set; and when it
says nothing else, the mascot stays the one it is."
  (pcase-let* ((smooth (and json (horizon-author--get json 'smooth)))
               (smooth (horizon-mascot--smooth-number smooth))
               (only (and smooth (null (horizon-author--get json 'moods))))
               (`(,mascot . ,wrong) (cond (only nil) (json (horizon-mascot--from-json json)) (t (cons nil why)))))
    (when smooth (horizon-set-pref :mascot-smooth smooth) (horizon-save))
    (if (null mascot)
        (if only (progn (message (if (= smooth 0) "Horizon: the mascot jumps from frame to frame now, as it was drawn"
                                   "Horizon: %d frames are reckoned between two of the mascot's now")
                                 smooth)
                        (when (fboundp 'horizon--refresh-home) (horizon--refresh-home)))
          (message "Horizon: no mascot was drawn: %s" wrong))
      (let ((mascot (horizon-mascot--keep
                     (append mascot (list :wish wish) (and from (list :from from))))))
        (horizon-mascot--wear mascot)
        (message "Horizon: %s is on the home view from now on" (plist-get mascot :name))))))

;;;###autoload
(defvar horizon-mascot-customize-worn nil
  "Non-nil: `horizon-mascot-customize' asked for by its key changes the worn one
without asking which.  Bound by the mascot's own menu.")

(defun horizon-mascot-customize (wish &optional mascot)
  "Customize a mascot as you say in WISH; the one before is kept.
MASCOT is the one to change; without it, the one worn.  Asked for by its
key, you choose which of all that were ever drawn, also an earlier state
of one, and see each while you choose.  What comes of it is worn."
  (interactive
   (let ((which (cond (horizon-mascot-customize-worn nil)
                      ((cdr (horizon-mascot-all)) (horizon-mascot-read "Customize which mascot: "))
                      (t (car (horizon-mascot-all))))))
     (list (horizon-prompt-read (format "Customize %s (what should be different): "
                                        (or (plist-get (or which (horizon-pref :mascot-own)) :name)
                                            "the mascot")))
           which)))
  (let ((own (or mascot (horizon-pref :mascot-own)
                 (user-error "There is only the sun; have one of your own drawn first"))))
    (when (string-blank-p wish) (user-error "Nothing said about the mascot"))
    (message "Horizon: the mascot is being customized …")
    (horizon-author-ask
     (concat "The mascot as it is now:\n"
             ;; As it was drawn: in parts where it has them, which is far
             ;; less to read and to write again than every frame whole.
             (json-encode
              (let ((made-of (plist-get own :made-of)))
                `((name . ,(plist-get own :name))
                  ,@(when made-of `((parts . ,(mapcar (lambda (part) (cons (intern (car part)) (cdr part)))
                                                      (plist-get own :parts)))))
                  (moods . ,(cl-loop for (mood frames) on (or made-of (plist-get own :moods)) by #'cddr
                                     collect (cons mood (vconcat (mapcar (lambda (frame) (if (stringp frame) frame (vconcat frame)))
                                                                         frames))))))))
             (format "\n\nBetween two of its frames %d are reckoned now." (horizon-mascot-between))
             "\n\nChange it like this, and leave everything else about it as it is"
             (if (plist-get own :made-of) "" " (but give it in parts, as described)")
             ": " wish)
     horizon-mascot--system
     (lambda (json why) (horizon-mascot--drawn json why wish (plist-get own :name))))))

;;;###autoload
(defun horizon-mascot-back (mascot)
  "Wear MASCOT again: one of `horizon-mascot-all', or `sun' for the sun.
Asked for by its key, you choose among all that were ever drawn and see
each, in its three moods, while you choose.  One that only strata's
record has is kept anew, so it has a file again."
  (interactive (list (horizon-mascot-read "Wear: " t)))
  (cond ((null mascot) nil)
        ((eq mascot 'sun) (horizon-mascot-reset))
        (t (let ((mascot (if (plist-get mascot :recorded)
                             (horizon-mascot--keep
                              (cl-loop for (key value) on mascot by #'cddr
                                       unless (memq key '(:recorded :gone :kept)) append (list key value)))
                           mascot)))
             (horizon-mascot--wear mascot)
             (message (if (plist-get mascot :library) "Horizon: %s is on the home view from now on"
                        "Horizon: %s is back")
                      (plist-get mascot :name))))))

;;;###autoload
(defun horizon-mascot-make (wish)
  "Have a mascot of your own drawn, as you describe it in WISH.
It replaces the sun on the home view; `horizon-mascot-reset' brings the
sun back.  The mascot is switched on if it was off."
  (interactive (list (horizon-prompt-read "The mascot you want (what it is, how it looks): ")))
  (when (string-blank-p wish) (user-error "Nothing said about the mascot"))
  (message "Horizon: the mascot is being drawn …")
  (horizon-author-ask
   (concat "The mascot I want: " wish)
   horizon-mascot--system
   (lambda (json why) (horizon-mascot--drawn json why wish))))

;;;###autoload
(defun horizon-mascot-reset ()
  "Bring the sun over the horizon back as the mascot."
  (interactive)
  (horizon-mascot--wear nil)
  (message "Horizon: the sun is back; the one you had is kept"))

(provide 'horizon-mascot)
;;; horizon-mascot.el ends here
