;;; horizon-ui-days.el --- The part days: a calendar of how much was done -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; `days' shows a number per day over the last weeks as a calendar: a
;; column per week, a square per day, the darker the more.  Every square is
;; a place: under the mouse it says its day and its number, a click chooses
;; it and the part says under the calendar what was on that day.  Without
;; pictures the squares are characters, and still places.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui)
(require 'horizon-ui-draw)
(require 'horizon-ui-figure)

(defun horizon-ui-days--time (day)
  "Noon of DAY, written as 2026-12-25, as a time; nil if it is none."
  (when (and (stringp day)
             (string-match "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)\\'" day))
    (encode-time (list 0 0 12 (string-to-number (match-string 3 day))
                       (string-to-number (match-string 2 day))
                       (string-to-number (match-string 1 day)) nil -1 nil))))

(defun horizon-ui-days--day (time) (format-time-string "%Y-%m-%d" time))

(defun horizon-ui-days--weeks (until weeks)
  "The days of WEEKS weeks up to the week of UNTIL: a list of weeks.
A week is seven day strings from Monday on, nil for the days after UNTIL."
  (let* ((end (or (horizon-ui-days--time until) (current-time)))
         (weekday (mod (1- (string-to-number (format-time-string "%u" end))) 7))
         (monday (time-subtract end (* 86400 weekday)))
         (last (horizon-ui-days--day end)))
    (cl-loop for week from (1- weeks) downto 0
             collect (cl-loop for n below 7
                              for day = (horizon-ui-days--day
                                         (time-add (time-subtract monday (* 86400 7 week)) (* 86400 n)))
                              collect (and (not (string< last day)) day)))))

(defun horizon-ui-days--level (value high)
  "Which of five shades VALUE gets when HIGH is the most: 0 for nothing."
  (cond ((or (not (numberp value)) (<= value 0)) 0)
        ((<= high 0) 0)
        (t (max 1 (min 4 (ceiling (* 4 (/ (float value) high))))))))

(defun horizon-ui-days--shade (level ink)
  "The colour of the shade LEVEL of INK."
  (if (zerop level) (horizon-ui--faint)
    (horizon-ui-mix (horizon-ui--back) ink (nth level '(0 0.3 0.52 0.76 1.0)))))

(defun horizon-ui-days--words (day)
  "DAY as words: Fri 25 Dec 2026."
  ;; In English like the rest of the part, whatever the system's language.
  (if-let* ((time (horizon-ui-days--time day)))
      (let ((system-time-locale "C")) (format-time-string "%a %e %b %Y" time))
    day))

(defun horizon-ui-days--told (entry unit)
  "What the day ENTRY, a plist, holds, in words, counted in UNIT."
  (let ((value (or (plist-get entry :value) 0)))
    (concat (if (and (numberp value) (> value 0))
                (format "%s%s" (horizon-ui-number value) (if (string-empty-p unit) "" (concat " " unit)))
              (if (string-empty-p unit) "nothing" (concat "no " unit)))
            (if-let* ((info (plist-get entry :info))) (concat " · " info) ""))))

(horizon-ui-define days
    "A calendar of how much was done on each day of the last weeks: a column
per week, a square per day, the darker the more.  For showing regularity,
gaps and streaks at a glance.  Every square says its day and its number
under the mouse; a click chooses the day, and the part says below what was
on it.  The part holds the chosen day, as 2026-12-25."
  :group figure
  :props ((title string "Words above it." :live t)
          (days (list (object (day string "The day, as 2026-12-25." :required t)
                              (value number "How much was done on it." :required t)
                              (info string "What else to say of the day.")))
                "The days that have something; all others count as nothing." :required t :live t)
          (weeks integer "How many weeks back it shows." :default 20)
          (until string "The last day shown, as 2026-12-25; today without.")
          (unit string "What the numbers count, in the plural: points, minutes." :default "")
          (hue integer "Its colour, 0 to 5 among the colours of the theme." :default 1))
  :example (:type days :id "practice"
            :props (:title "Minutes practised" :unit "minutes" :weeks 8 :until "2026-03-29"
                    :days ((:day "2026-03-02" :value 10) (:day "2026-03-03" :value 25)
                           (:day "2026-03-05" :value 15) (:day "2026-03-10" :value 40 :info "a long session")
                           (:day "2026-03-11" :value 5) (:day "2026-03-17" :value 20)
                           (:day "2026-03-24" :value 30) (:day "2026-03-25" :value 30)
                           (:day "2026-03-26" :value 12) (:day "2026-03-28" :value 45))))
  :draw (lambda (node context)
          (let* ((id (horizon-ui-id node))
                 (entries (cl-remove-if-not (lambda (entry) (and (listp entry) (stringp (plist-get entry :day))))
                                            (horizon-ui-value node :days context)))
                 (table (let ((table (make-hash-table :test #'equal)))
                          (dolist (entry entries table) (puthash (plist-get entry :day) entry table))))
                 (count (max 1 (min 40 (let ((n (horizon-ui-prop node :weeks 20))) (if (integerp n) n 20)))))
                 (weeks (horizon-ui-days--weeks (horizon-ui-prop node :until) count))
                 (unit (format "%s" (horizon-ui-prop node :unit "")))
                 (shown (delq nil (apply #'append weeks)))
                 (high (apply #'max 0 (mapcar (lambda (day)
                                                (let ((value (plist-get (gethash day table) :value)))
                                                  (if (numberp value) value 0)))
                                              shown)))
                 (ink (horizon-ui-series-colour (let ((hue (horizon-ui-prop node :hue 1))) (if (integerp hue) hue 1))))
                 (chosen (horizon-ui-state context id))
                 (chosen (and (stringp chosen) (member chosen shown) chosen))
                 (place (lambda (day)
                          (list :sub day :act (list 'set id day)
                                :title (horizon-ui-days--words day)
                                :info (horizon-ui-days--told (gethash day table) unit)
                                :does "choose this day")))
                 (caption
                  (if chosen
                      (horizon-ui-wrap
                       (concat (propertize (horizon-ui-days--words chosen) 'face 'horizon-ui-accent)
                               "  " (horizon-ui-days--told (gethash chosen table) unit))
                       (plist-get context :width))
                    (list (propertize "Point at a day, or click one." 'face 'horizon-ui-dim)))))
            (append
             (horizon-ui--title-lines node context)
             (if (not (horizon-ui--graphical-p context))
                 ;; Without pictures: a line per weekday, a character per week.
                 (cl-loop for n below 7
                          for name in '("Mon" "   " "Wed" "   " "Fri" "   " "Sun")
                          collect
                          (concat (propertize name 'face 'horizon-ui-dim) " "
                                  (mapconcat
                                   (lambda (week)
                                     (let ((day (nth n week)))
                                       (if (null day) " "
                                         (let ((level (horizon-ui-days--level
                                                       (plist-get (gethash day table) :value) high)))
                                           (apply #'horizon-ui-live
                                                  (propertize (nth level '("·" "░" "▒" "▓" "█"))
                                                              'face (if (equal day chosen) 'horizon-ui-accent
                                                                      'horizon-ui-dim))
                                                  node :skip (zerop level) (funcall place day))))))
                                   weeks "")))
               (let* ((cell 15) (gap 3) (step (+ cell gap)) (left 34) (top 18)
                      (width (+ left (* step count) 4))
                      (height (+ top (* step 7) 22))
                      (front (horizon-ui--front)) (muted (horizon-ui--muted))
                      parts areas month)
                 (cl-loop for name in '("Mon" nil "Wed" nil "Fri" nil "Sun") for n from 0
                          when name
                          do (push (horizon-ui--text (- left 6) (+ top (* step n) 11) name muted "end" 10) parts))
                 (cl-loop
                  for week in weeks for w from 0
                  do (let ((first (car week)))
                       ;; A month is named over the first week that begins in it.
                       (when-let* ((time (and first (horizon-ui-days--time first)))
                                   (name (let ((system-time-locale "C")) (format-time-string "%b" time)))
                                   ((not (equal name month))))
                         (when (or month (<= (string-to-number (substring first 8)) 7))
                           (push (horizon-ui--text (+ left (* step w)) 11 name muted "start" 10) parts))
                         (setq month name)))
                  (cl-loop
                   for day in week for n from 0
                   when day
                   do (let* ((x (+ left (* step w))) (y (+ top (* step n)))
                             (level (horizon-ui-days--level (plist-get (gethash day table) :value) high))
                             (lit (or (horizon-ui-lit-p node context day) (equal day chosen))))
                        (push (format "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" rx=\"3\" fill=\"%s\"%s/>"
                                      x y cell cell (horizon-ui-days--shade level ink)
                                      (if lit (format " stroke=\"%s\" stroke-width=\"2\"" front) ""))
                              parts)
                        (when-let* ((area (apply #'horizon-ui-spot context node (funcall place day))))
                          (setq areas (append (horizon-ui--area x y (+ x cell) (+ y cell) area) areas))))))
                 ;; Which shade is how much.
                 (let ((x (- width (* 5 step) 44)) (y (+ top (* step 7) 6)))
                   (push (horizon-ui--text (- x 6) (+ y 11) "less" muted "end" 10) parts)
                   (dotimes (level 5)
                     (push (format "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" rx=\"3\" fill=\"%s\"/>"
                                   (+ x (* step level)) y cell cell (horizon-ui-days--shade level ink))
                           parts))
                   (push (horizon-ui--text (+ x (* step 5) 2) (+ y 11) "more" muted "start" 10) parts))
                 (list (horizon-ui-picture (string-join (nreverse parts)) width height areas context))))
             caption))))

(provide 'horizon-ui-days)
;;; horizon-ui-days.el ends here
