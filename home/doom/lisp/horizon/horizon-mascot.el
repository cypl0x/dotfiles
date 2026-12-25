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
;; `horizon-mascot-reset' brings the sun back.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui)
(require 'horizon-ui-figure)
(require 'horizon-learner)
(require 'horizon-author)

(defconst horizon-mascot-moods '(glad waiting asleep) "The moods a mascot has.")

;;;; The sun that comes along

(defun horizon-mascot--sun (mood)
  "The frames of the sun over the horizon in MOOD, as SVG."
  (let* ((gold (horizon-ui-colour 'warning :foreground "#e5a50a"))
         (line (horizon-ui-colour 'shadow :foreground "#888888"))
         (ink (horizon-ui--back))
         (y (pcase mood ('glad 50) ('asleep 84) (_ 62)))
         (sun (lambda (eyes mouth turn)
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
                   (_ (format "<path d='M56 %d h8 M76 %d h8' stroke='%s' stroke-width='2.5' stroke-linecap='round'/>"
                              (- y 6) (- y 6) ink)))
                 (pcase mouth
                   ('smile (format "<path d='M58 %d q12 12 24 0' stroke='%s' stroke-width='2.5' fill='none' stroke-linecap='round'/>"
                                   (+ y 7) ink))
                   ('small (format "<path d='M62 %d q8 5 16 0' stroke='%s' stroke-width='2.5' fill='none' stroke-linecap='round'/>"
                                   (+ y 9) ink))
                   (_ ""))
                 "</g>"
                 (format "<line x1='6' y1='92' x2='134' y2='92' stroke='%s' stroke-width='2' stroke-linecap='round'/>" line)))))
    (pcase mood
      ('asleep (list (concat (funcall sun 'shut 'none 0)
                             (format "<text x='104' y='70' fill='%s' font-size='13'>z</text>" line))
                     (concat (funcall sun 'shut 'none 0)
                             (format "<text x='110' y='60' fill='%s' font-size='16'>z</text>" line))))
      ('glad (list (funcall sun 'open 'smile 0.0) (funcall sun 'open 'smile 0.2)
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

(defun horizon-mascot-node (&optional due)
  "The mascot as a node for a view, or nil when the learner wants none.
DUE is how many things are due for review."
  (when-let* ((how (horizon-pref :mascot)))
    (let* ((mood (horizon-mascot-mood))
           (own (horizon-pref :mascot-own))
           (frames (or (plist-get (plist-get own :moods) mood)
                       (horizon-mascot--sun mood)))
           (name (or (plist-get own :name) "The sun over the horizon")))
      `(:type columns :id "mascot" :props (:weights (1 4) :gap 2)
        :children
        ((:type drawing :id "mascot-picture"
          :props (:frames ,(if (eq how 'still) (list (car frames)) frames)
                  :text ,(format "%s, %s" name mood)
                  :width ,(or (plist-get own :width) 140) :height ,(or (plist-get own :height) 110)
                  :every 0.7))
         (:type text :id "mascot-words"
          :props (:tone dim :text ,(horizon-mascot-words mood (or due 0)))))))))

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

;;;###autoload
(defun horizon-mascot-make (wish)
  "Have a mascot of your own drawn, as you describe it in WISH.
It replaces the sun on the home view; `horizon-mascot-reset' brings the
sun back.  The mascot is switched on if it was off."
  (interactive (list (read-string "The mascot you want (what it is, how it looks): ")))
  (when (string-blank-p wish) (user-error "Nothing said about the mascot"))
  (message "Horizon: the mascot is being drawn …")
  (horizon-author-ask
   (concat "The mascot I want: " wish)
   horizon-mascot--system
   (lambda (json why)
     (pcase-let ((`(,mascot . ,wrong) (if json (horizon-mascot--from-json json) (cons nil why))))
       (if (null mascot) (message "Horizon: no mascot was drawn: %s" wrong)
         (horizon-set-pref :mascot-own mascot)
         (unless (horizon-pref :mascot) (horizon-set-pref :mascot t))
         (horizon-save)
         (message "Horizon: %s is on the home view from now on" (plist-get mascot :name)))))))

;;;###autoload
(defun horizon-mascot-reset ()
  "Bring the sun over the horizon back as the mascot."
  (interactive)
  (horizon-set-pref :mascot-own nil)
  (horizon-save)
  (message "Horizon: the sun is back"))

(provide 'horizon-mascot)
;;; horizon-mascot.el ends here
