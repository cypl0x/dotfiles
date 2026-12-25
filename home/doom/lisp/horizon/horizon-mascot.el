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
;; `horizon-mascot-reset' brings the sun back.  `horizon-mascot-change'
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

;;;; The sun that comes along

(defun horizon-mascot--sun (mood &optional doing)
  "The frames of the sun over the horizon in MOOD, as SVG.
DOING is nil, `hover' (the mouse is on it: it looks up) or `poke' (it was
clicked: it jumps, or wakes)."
  (let* ((gold (horizon-ui-colour 'warning :foreground "#e5a50a"))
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
      (`(,_ . hover) (cl-loop for turn in '(0.0 0.13 0.26 0.39 0.52 0.65)
                              collect (funcall sun 'open 'smile turn 4)))
      (`(,_ . poke) (cl-loop for lift in '(4 11 16 18 16 11 4 0) for turn from 0.0 by 0.2
                             collect (funcall sun (if (>= lift 11) 'shut 'open) 'laugh turn lift)))
      ('(asleep) (list (concat (funcall sun 'shut 'none 0)
                             (format "<text x='104' y='70' fill='%s' font-size='13'>z</text>" line))
                     (concat (funcall sun 'shut 'none 0)
                             (format "<text x='110' y='60' fill='%s' font-size='16'>z</text>" line))))
      ('(glad) (list (funcall sun 'open 'smile 0.0) (funcall sun 'open 'smile 0.2)
                   (funcall sun 'open 'smile 0.4) (funcall sun 'shut 'smile 0.2)))
      (_ (list (funcall sun 'open 'small 0.0) (funcall sun 'open 'small 0.2)
               (funcall sun 'open 'small 0.0) (funcall sun 'shut 'small 0.2))))))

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
                (cond ((>= row 2) (format "%d days in a row now. One lesson today keeps it going." row))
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
           (frames (or mine (horizon-mascot--sun mood)))
           (still (eq how 'still))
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
                                (mine (append (horizon-mascot--lifted (car mine) '(2 4))
                                              (horizon-mascot--lifted (or (cadr mine) (car mine)) '(4 2))))
                                (t (horizon-mascot--sun mood 'hover)))
                  :text ,name
                  :width ,(or (plist-get own :width) 140) :height ,(or (plist-get own :height) 110)
                  :every ,(if poked 0.1 0.7)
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
                         ("Have one of my own drawn…" . (emit mascot-make))
                         ,@(when own '(("Change it, in my words…" . (emit mascot-change))))
                         ,@(when (horizon-mascot-kept) '(("An earlier one…" . (emit mascot-earlier))))
                         ,@(when own '(("The sun again" . (emit mascot-reset))))
                         ("Go away (the settings bring it back)" . (emit mascot-how nil))
                         "--")))
         (:type text :id "mascot-words"
          :props (:tone dim :text ,(nth (mod horizon-mascot--said (length remarks)) remarks))))))))

;;;; One of the learner's own

(defconst horizon-mascot--system
  (concat "A learner describes a small figure that keeps them company in a learning environment inside Emacs. Draw it. It has three moods: glad (the learner did something today), waiting (something is due) and asleep (nothing for days). For each mood give two to four frames that differ a little (a blink, a wave, a bounce, a z rising), so that shown one after the other it lives. "
          "Each frame is the INSIDE of an SVG picture 140 units wide and 110 high: shapes, paths and text only; no <svg> element, no script, no image, no link, nothing from outside; under 6000 characters. Flat colours that read on a dark and on a light background; no background rectangle. Keep the figure the same in every frame and mood, so it is one character. "
          "JSON: {\"name\": \"what it is called\", \"moods\": {\"glad\": [\"frame\", …], \"waiting\": [ … ], \"asleep\": [ … ]}}. "
          horizon-author--json-only)
  "What the model is told when it draws a mascot.")

(defun horizon-mascot--from-json (json)
  "The mascot in JSON as a plist, or nil and what is wrong with it."
  (let* ((moods (horizon-author--get json 'moods))
         (name (horizon-author--get json 'name))
         problems made)
    (dolist (mood horizon-mascot-moods)
      (let ((frames (cl-remove-if-not #'stringp (cdr (assq mood moods)))))
        (if (null frames) (push (format "%s has no frames" mood) problems)
          (cl-loop for frame in frames for n from 1
                   for problem = (horizon-ui--drawing-problem frame)
                   when problem do (push (format "%s, frame %d %s" mood n problem) problems))
          (setq made (plist-put made mood frames)))))
    (if problems (cons nil (string-join (nreverse problems) "; "))
      (cons (list :name (if (stringp name) name "Your mascot") :moods made) nil))))

;;;; Every mascot is kept

(declare-function strata-record-file "strata-record")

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

(defun horizon-mascot--wear (mascot)
  "Let MASCOT be the one on the home view; one never kept is kept first."
  (when-let* ((worn (horizon-pref :mascot-own))
              ((not (plist-get worn :kept))))
    ;; One from before mascots were kept is not lost by being replaced.
    (horizon-mascot--keep worn))
  (horizon-set-pref :mascot-own mascot)
  (when (and mascot (not (horizon-pref :mascot))) (horizon-set-pref :mascot t))
  (horizon-save)
  mascot)

(defun horizon-mascot--drawn (json why wish &optional from)
  "Take the mascot the model drew as JSON, or say WHY there is none.
WISH is what was asked for; FROM the name of the one it was changed from."
  (pcase-let ((`(,mascot . ,wrong) (if json (horizon-mascot--from-json json) (cons nil why))))
    (if (null mascot) (message "Horizon: no mascot was drawn: %s" wrong)
      (let ((mascot (horizon-mascot--keep
                     (append mascot (list :wish wish) (and from (list :from from))))))
        (horizon-mascot--wear mascot)
        (message "Horizon: %s is on the home view from now on" (plist-get mascot :name))))))

;;;###autoload
(defun horizon-mascot-change (wish)
  "Change the mascot you have as you say in WISH; the one before is kept."
  (interactive (list (horizon-prompt-read "Change the mascot (what should be different): ")))
  (let ((own (or (horizon-pref :mascot-own) (user-error "There is only the sun; have one of your own drawn first"))))
    (when (string-blank-p wish) (user-error "Nothing said about the mascot"))
    (message "Horizon: the mascot is being changed …")
    (horizon-author-ask
     (concat "The mascot as it is now:\n"
             (json-encode `((name . ,(plist-get own :name))
                            (moods . ,(cl-loop for (mood frames) on (plist-get own :moods) by #'cddr
                                               collect (cons mood (vconcat frames))))))
             "\n\nChange it like this, and leave everything else about it as it is: " wish)
     horizon-mascot--system
     (lambda (json why) (horizon-mascot--drawn json why wish (plist-get own :name))))))

;;;###autoload
(defun horizon-mascot-back (mascot)
  "Wear MASCOT, one of `horizon-mascot-kept', again."
  (interactive
   (let* ((kept (or (horizon-mascot-kept) (user-error "No mascot was kept")))
          (names (mapcar (lambda (one)
                           (cons (format "%s  (%s)%s" (plist-get one :name)
                                         (format-time-string "%F %R" (plist-get one :kept))
                                         (if (plist-get one :wish) (concat "  " (plist-get one :wish)) ""))
                                 one))
                         kept)))
     (list (cdr (assoc (completing-read "Wear again: " names nil t) names)))))
  (horizon-mascot--wear mascot)
  (message "Horizon: %s is back" (plist-get mascot :name)))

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
