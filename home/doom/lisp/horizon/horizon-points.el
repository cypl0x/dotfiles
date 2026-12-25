;;; horizon-points.el --- Points and level, looked at closely -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; For who likes to see it: how the points came about.  `horizon-points'
;; shows the level and what is missing to the next, a calendar of the
;; points of every day, the weeks side by side, on which weekdays and at
;; which hours most is done, the days in a row now and at most, the best
;; day, the last days as a table, and what follows from all that, worked
;; out here and never asked of a model.
;;
;; Nothing new is recorded for it.  Points are given once per key
;; (`horizon-award'); a key holds its day, a lesson's its time in the state,
;; so the points of a day can be told afterwards.  Answers come from the log.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-learner)

(declare-function horizon-views--show "horizon-views")

(defun horizon-points--by-day ()
  "The points of every day they were given on: a table of day to points."
  (let* ((state (horizon-state))
         (lessons (plist-get state :lessons))
         (days (make-hash-table :test #'equal)))
    (maphash
     (lambda (key points)
       (when-let* ((day (cond ((not (stringp key)) nil)
                              ((string-match "@\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)\\'" key)
                               (match-string 1 key))
                              ((string-prefix-p "lesson:" key)
                               (when-let* ((time (and (hash-table-p lessons)
                                                      (gethash (substring key 7) lessons))))
                                 (and (numberp time) (horizon-day time)))))))
         (puthash day (+ (if (numberp points) points 0) (gethash day days 0)) days)))
     (or (plist-get state :awards) (make-hash-table)))
    days))

(defun horizon-points--longest (days)
  "The most days in a row among DAYS, a list of day strings."
  (let ((most 0))
    (dolist (day days most)
      ;; Counted from the last day of each run only.
      (unless (member (format-time-string "%F" (time-add (horizon-points--noon day) 86400)) days)
        (let ((n 0) (at day))
          (while (member at days) (setq n (1+ n) at (horizon--day-before at)))
          (setq most (max most n)))))))

(defun horizon-points--noon (day)
  "Noon of DAY, a day string, as a time."
  (pcase-let ((`(,y ,m ,d) (mapcar #'string-to-number (split-string day "-"))))
    (encode-time 0 0 12 d m y)))

(defun horizon-points-report (&optional today)
  "What the points and the log say up to TODAY (a day string; so without).
A plist: :xp, :level (LEVEL INTO NEEDED), :days (a list of (DAY POINTS
ANSWERS RIGHT), oldest first), :streak, :longest, :active, :best (DAY .
POINTS), :weekdays (points on Monday to Sunday), :hours (answers per hour),
:weeks (the last twelve, (LABEL . POINTS)), :pace (points a day over the
last fourteen days), :to-next (days to the next level at that pace, or
nil) and :suggestions, sentences."
  (let* ((today (or today (horizon-day)))
         (xp (or (plist-get (horizon-state) :xp) 0))
         (level (horizon-level xp))
         (points (horizon-points--by-day))
         (answers (make-hash-table :test #'equal))
         (right (make-hash-table :test #'equal))
         (hours (make-list 24 0))
         (weekdays (make-list 7 0)))
    (dolist (event (horizon-log-events))
      (when (eq (plist-get event :what) 'answer)
        (let ((day (horizon-day (plist-get event :time))))
          (puthash day (1+ (gethash day answers 0)) answers)
          (when (>= (or (plist-get event :credit) 0) 1) (puthash day (1+ (gethash day right 0)) right))
          (cl-incf (nth (string-to-number (format-time-string "%H" (plist-get event :time))) hours)))))
    (let* ((all (sort (delete-dups (append (hash-table-keys points) (hash-table-keys answers))) #'string<))
           (active (horizon-active-days))
           (rows (mapcar (lambda (day)
                           (list day (gethash day points 0) (gethash day answers 0) (gethash day right 0)))
                         all))
           (best (car (sort (copy-sequence rows) (lambda (a b) (> (nth 1 a) (nth 1 b))))))
           (recent (cl-loop with day = today repeat 14
                            sum (gethash day points 0)
                            do (setq day (horizon--day-before day))))
           (pace (/ recent 14.0))
           (missing (- (nth 2 level) (nth 1 level)))
           (to-next (and (> pace 0) (ceiling (/ missing pace))))
           (weeks (let* ((noon (horizon-points--noon today))
                         (weekday (mod (1- (string-to-number (format-time-string "%u" noon))) 7))
                         (monday (time-subtract noon (* 86400 weekday))))
                    (cl-loop for back from 11 downto 0
                             for start = (time-subtract monday (* 86400 7 back))
                             ;; The month is named where it begins, and at the left end.
                             collect (cons (let ((system-time-locale "C"))
                                             (string-trim
                                              (format-time-string
                                               (if (or (= back 11)
                                                       (<= (string-to-number (format-time-string "%d" start)) 7))
                                                   "%e %b" "%e")
                                               start)))
                                           (cl-loop for n below 7
                                                    sum (gethash (format-time-string "%F" (time-add start (* 86400 n)))
                                                                 points 0))))))
           (streak (horizon-streak active today))
           (longest (max streak (horizon-points--longest active)))
           (names '("Mondays" "Tuesdays" "Wednesdays" "Thursdays" "Fridays" "Saturdays" "Sundays"))
           suggestions)
      (dolist (row rows)
        (cl-incf (nth (mod (1- (string-to-number (format-time-string "%u" (horizon-points--noon (car row))))) 7)
                      weekdays)
                 (nth 1 row)))
      ;; What follows from it, the most pressing first.
      (cond ((and (> streak 0) (not (member today active)))
             (push (format "You have %d %s in a row. Something done today keeps it."
                           streak (if (= streak 1) "day" "days"))
                   suggestions))
            ((and (zerop streak) all)
             (push "The row of days is broken. One review today starts a new one." suggestions)))
      (when to-next
        (push (format "At the pace of the last two weeks (%.0f points a day) level %d is %s away."
                      pace (1+ (car level))
                      (if (= to-next 1) "a day" (format "about %d days" to-next)))
              suggestions))
      (when (and all (zerop pace))
        (push (format "Nothing in the last two weeks. %d points are missing to level %d: a lesson gives 20, a right answer 10."
                      missing (1+ (car level)))
              suggestions))
      (when (> (apply #'max weekdays) 0)
        (let ((most (cl-position (apply #'max weekdays) weekdays))
              (least (cl-position (apply #'min weekdays) weekdays)))
          (push (format "Most is done on %s%s." (nth most names)
                        (if (/= most least) (format ", least on %s" (nth least names)) ""))
                suggestions)))
      (when (> (apply #'max hours) 0)
        (push (format "Your hour is %d o'clock: most answers were given then."
                      (cl-position (apply #'max hours) hours))
              suggestions))
      (when (and (> longest streak) (> streak 0))
        (push (format "Your longest row was %d days; %d more to match it." longest (- longest streak))
              suggestions))
      (list :xp xp :level level :days rows :streak streak :longest longest :active (length active)
            :best (and best (> (nth 1 best) 0) (cons (car best) (nth 1 best)))
            :weekdays weekdays :hours hours :weeks weeks :pace pace :to-next to-next
            :suggestions (nreverse suggestions)))))

;;;###autoload
(defun horizon-points ()
  "Show the points and the level closely: how they came about, and what follows."
  (interactive)
  (require 'horizon-views)
  (let* ((report (horizon-points-report))
         (level (plist-get report :level))
         (days (plist-get report :days))
         (best (plist-get report :best)))
    (horizon-views--show
     "Points and level" #'horizon-points
     `((:type row :children
        ((:type stat :props (:label "Level" :value ,(car level)
                             :note ,(format "%d of %d points to the next" (nth 1 level) (nth 2 level))))
         (:type stat :props (:label "Points" :value ,(plist-get report :xp)
                             :note ,(format "%.0f a day lately" (plist-get report :pace))))
         ,@(unless (eq (horizon-pref :streaks) 'off)
             `((:type stat :props (:label "Days in a row" :value ,(plist-get report :streak)
                                   :note ,(format "%d at most" (plist-get report :longest))))))
         (:type stat :props (:label "Days with something done" :value ,(plist-get report :active)
                             :note ,(if best (format "best: %s, %d points" (car best) (cdr best)) "none yet")))))
       (:type progress
        :props (:label ,(format "To level %d" (1+ (car level))) :value ,(nth 1 level) :max ,(nth 2 level)
                :info ,(if-let* ((to-next (plist-get report :to-next)))
                           (format "%d points missing; about %d days at the pace of the last two weeks"
                                   (- (nth 2 level) (nth 1 level)) to-next)
                         (format "%d points missing" (- (nth 2 level) (nth 1 level))))))
       ,@(when-let* ((sentences (plist-get report :suggestions)))
           `((:type card :props (:title "What follows from it")
              :children ,(mapcar (lambda (sentence) `(:type text :props (:text ,(concat "• " sentence))))
                                 sentences))))
       (:type days :id "horizon-points-days"
        :props (:title "Points, day by day" :unit "points" :weeks 20
                :days ,(mapcar (lambda (row)
                                 (list :day (car row) :value (nth 1 row)
                                       :info (format "%d answers, %d right" (nth 2 row) (nth 3 row))))
                               days)))
       (:type chart
        :props (:title "Points a week, the last twelve" :kind bar
                :labels ,(mapcar #'car (plist-get report :weeks))
                :series ((:name "points" :values ,(mapcar #'cdr (plist-get report :weeks))))))
       (:type chart
        :props (:title "Points by weekday" :kind bar
                :labels ("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")
                :series ((:name "points" :values ,(plist-get report :weekdays)))))
       (:type chart
        :props (:title "Answers by hour of the day" :kind bar
                :labels ,(mapcar #'number-to-string (number-sequence 0 23))
                :series ((:name "answers" :values ,(plist-get report :hours)))))
       ,@(when days
           `((:type heading :props (:level 2 :text "The last days"))
             (:type table
              :props (:columns ("Day" "Points" "Answers" "Right")
                      :rows ,(mapcar (lambda (row)
                                       (list (car row) (nth 1 row) (nth 2 row)
                                             (if (> (nth 2 row) 0)
                                                 (format "%d %%" (round (* 100.0 (/ (float (nth 3 row)) (nth 2 row)))))
                                               "")))
                                     (seq-take (reverse days) 14))))))))))

(provide 'horizon-points)
;;; horizon-points.el ends here
